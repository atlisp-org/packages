#!/usr/bin/env python3
"""IFC 设计质量审查（确定性规则，只读）。

用途：给 AI 辅助设计 / BIM 模型交付做统一质量门禁。输入一个 IFC 文件和可选
DWG↔IFC 映射表，输出 P0/P1/P2 规则结果、证据与可读报告。

用法:
    python3 ifc_quality_audit.py models/arch.ifc
    python3 ifc_quality_audit.py models/arch.ifc --json
    python3 ifc_quality_audit.py models/arch.ifc --map ifc-dwg-map.json --json
    python3 ifc_quality_audit.py models/arch-mep.ifc --schema-validate --json
    python3 ifc_quality_audit.py models/arch-mep.ifc --express-rules --json
    python3 ifc_quality_audit.py models/arch.ifc --manifest manifest-drawing.json
    python3 ifc_quality_audit.py models/arch.ifc --report-section ifc-section.md

规则:
    IFC-SCHEMA-01   P0  IFC schema / EXPRESS 校验无错误
    IFC-GUID-01     P0  产品 GlobalId 非空且唯一
    IFC-SPATIAL-01  P1  构件均有楼层/空间归属
    IFC-STOREY-01   P1  楼层标高有效、每层有构件
    IFC-SLAB-01     P1  每层存在楼地面 IfcSlab，且板顶/面积自洽
    IFC-SPACE-01    P1  房间名称与面积完整（无 ?? 占位）
    IFC-OPENING-01  P1  门窗/洞口关系完整（voids/fills 成对）
    IFC-MAP-01      P1  DWG↔IFC 映射完整（未链接项仅为预期类别）
    IFC-MAP-02      P2  映射表中的源句柄覆盖（可选）
"""
from __future__ import annotations

import argparse
import collections
import contextlib
import copy
import datetime
import io
import json
import math
import os
import sys

# ifcopenshell 在部分环境 import 时向 stdout 打一行 "_sqlite3" 提示；
# 会污染 --json 输出，这里静默导入。
with contextlib.redirect_stdout(io.StringIO()):
    import ifcopenshell
    import ifcopenshell.geom as geom
    import ifcopenshell.util.placement as placement
    import ifcopenshell.util.unit as unit
    import ifcopenshell.validate

SPATIAL_TYPES = (
    'IfcProject', 'IfcSite', 'IfcBuilding', 'IfcBuildingStorey', 'IfcSpace',
)
EXPECTED_UNLINKED = {
    'IfcSlab', 'IfcBuildingStorey', 'IfcBuilding', 'IfcSite', 'IfcWall',
}
BAD_ROOM_NAME = ('', '?', '??', '???', '????', '?3')


def raw(value):
    if value is None:
        return None
    for attr in ('wrappedValue', '_representationValue', '_internalValue'):
        if hasattr(value, attr):
            return getattr(value, attr)
    return value


def prop_map(prod):
    out = {}
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if not rel.is_a('IfcRelDefinesByProperties'):
            continue
        pd = rel.RelatingPropertyDefinition
        if pd.is_a('IfcPropertySet'):
            for q in pd.HasProperties or []:
                v = raw(getattr(q, 'NominalValue', None))
                if v is not None:
                    out[q.Name] = v
        elif pd.is_a('IfcElementQuantity'):
            for q in pd.Quantities or []:
                n = getattr(q, 'Name', None)
                if not n:
                    continue
                for attr in ('AreaValue', 'VolumeValue', 'LengthValue', 'CountValue'):
                    v = raw(getattr(q, attr, None))
                    if v is not None:
                        out[n] = v
                        break
    return out


def storey_of(model):
    out = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        st = rel.RelatingStructure
        if not st.is_a('IfcBuildingStorey'):
            continue
        for obj in rel.RelatedElements or []:
            out[obj.id()] = st
    for rel in model.by_type('IfcRelAggregates'):
        if rel.RelatingObject.is_a('IfcBuildingStorey'):
            for obj in rel.RelatedObjects or []:
                out[obj.id()] = rel.RelatingObject
    return out


class Audit:
    def __init__(self, ifc_path):
        self.ifc_path = ifc_path
        self.rules = []
        self.model = None

    def add(self, rid, severity, category, title, status, evidence):
        self.rules.append({
            'id': rid, 'severity': severity, 'category': category,
            'title': title, 'status': status, 'evidence': str(evidence),
        })

    def run(self, map_path=None, express_rules=False, schema_validate=False):
        path = self.ifc_path
        try:
            self.model = ifcopenshell.open(path)
        except Exception as e:
            self.add('IFC-SCHEMA-01', 'P0', 'IFC 可读', 'IFC 文件可被解析',
                     'FAIL', f'IfcOpenShell 打开失败: {e}')
            return self.result({})

        m = self.model
        # 1) schema / EXPRESS
        if not schema_validate and not express_rules:
            self.add('IFC-SCHEMA-01', 'P0', 'IFC 可读',
                     'IFC 文件可被 IfcOpenShell 解析（schema 全量校验未启用）',
                     'PASS',
                     f'fast_parse=ok schema={m.schema} entities={len(list(m))} '
                     '; 可用 --schema-validate 做全量 schema/EXPRESS 校验')
        else:
            try:
                logger = ifcopenshell.validate.json_logger()
                ifcopenshell.validate.validate(m, logger,
                                               express_rules=bool(express_rules))
                errs = len(logger.statements)
                sample = '; '.join(str(s)[:200] for s in logger.statements[:3])
                self.add('IFC-SCHEMA-01', 'P0', 'IFC 可读',
                         'IFC schema / EXPRESS 校验无错误',
                         'PASS' if errs == 0 else 'FAIL',
                         f'errors={errs} schema={m.schema}'
                         + (f'; {sample}' if sample else ''))
            except Exception as e:
                self.add('IFC-SCHEMA-01', 'P0', 'IFC 可读',
                         'IFC schema / EXPRESS 校验无错误', 'FAIL',
                         f'校验异常: {e}')

        # 2) GlobalId
        products = [p for p in m.by_type('IfcProduct')]
        gids = collections.Counter(
            getattr(p, 'GlobalId', None) or '' for p in products)
        missing = sum(1 for v in gids if v == '' for _ in range(gids[v]))
        bad_len = sum(1 for v in gids if v and len(v) != 22 for _ in range(gids[v]))
        dup = sum(1 for v, c in gids.items() if v and c > 1)
        self.add('IFC-GUID-01', 'P0', '标识',
                 '产品 GlobalId 非空且唯一',
                 'PASS' if (missing == 0 and dup == 0 and bad_len == 0) else 'FAIL',
                 f'products={len(products)} missing={missing} '
                 f'bad_length={bad_len} duplicate_ids={dup}')

        # 3) spatial containment
        contained = set()
        for rel in m.by_type('IfcRelContainedInSpatialStructure'):
            for obj in rel.RelatedElements or []:
                contained.add(obj.id())
        for rel in m.by_type('IfcRelAggregates'):
            if rel.RelatingObject.is_a('IfcBuildingStorey'):
                for obj in rel.RelatedObjects or []:
                    contained.add(obj.id())
        elems = [p for p in products
                 if not any(p.is_a(t) for t in SPATIAL_TYPES)]
        orphans = [p for p in elems if p.id() not in contained]
        self.add('IFC-SPATIAL-01', 'P1', '空间归属',
                 '构件均有楼层/空间归属',
                 'PASS' if not orphans else 'FAIL',
                 f'elements={len(elems)} uncontained={len(orphans)}'
                 + (f'; sample={",".join(getattr(x, "Name", "") or x.is_a() for x in orphans[:5])}'
                    if orphans else ''))

        # 4) storeys
        storeys = m.by_type('IfcBuildingStorey')
        smap = storey_of(m)
        per_st = collections.Counter()
        for p in elems:
            st = smap.get(p.id())
            if st:
                per_st[st.id()] += 1
        elev_bad = []
        empty_st = []
        for st in storeys:
            el = st.Elevation
            if el is None or not math.isfinite(float(el)):
                elev_bad.append(getattr(st, 'Name', '?') or f'#{st.id()}')
            if per_st.get(st.id(), 0) == 0:
                empty_st.append(getattr(st, 'Name', '?') or f'#{st.id()}')
        elevs = [float(s.Elevation) for s in storeys
                 if s.Elevation is not None]
        distinct = len(set(round(x, 4) for x in elevs)) == len(elevs)
        ok_storey = bool(storeys) and not elev_bad and not empty_st and distinct
        self.add('IFC-STOREY-01', 'P1', '楼层',
                 '楼层标高有效且每层有构件',
                 'PASS' if ok_storey else 'FAIL',
                 f'storeys={len(storeys)} bad_elevation={len(elev_bad)} '
                 f'empty={len(empty_st)} distinct_elevations={distinct}; '
                 + ','.join(f'{s.Name or "#"+str(s.id())}:{per_st.get(s.id(), 0)}'
                            for s in storeys))

        # 5) slabs
        slabs = m.by_type('IfcSlab')
        if not slabs:
            self.add('IFC-SLAB-01', 'P1', '楼地面',
                     '每层存在楼地面 IfcSlab 且板顶/面积自洽', 'FAIL',
                     '模型没有 IfcSlab')
        else:
            scale = unit.calculate_unit_scale(m)
            settings = geom.settings()
            settings.set('use-world-coords', True)
            settings.set('weld-vertices', False)
            slab_rows = collections.defaultdict(list)
            total_pset = 0.0
            total_geom = 0.0
            bad_top = []
            bad_area = []
            missing_pset = []
            for sh in geom.iterator(settings, m, include=slabs):
                s = sh.product
                st = smap.get(s.id())
                lv = st.Name if st else '(none)'
                v = sh.geometry.verts
                f = sh.geometry.faces
                xs = [v[i] for i in range(0, len(v), 3)]
                ys = [v[i + 1] for i in range(0, len(v), 3)]
                zs = [v[i + 2] for i in range(0, len(v), 3)]
                z_top = max(zs) if zs else None
                # 顶/底面投影面积（正反各一次）取一半，近似多边形面积。
                area2 = 0.0
                for i in range(0, len(f), 3):
                    a, b, c = f[i], f[i + 1], f[i + 2]
                    p0 = (v[a * 3], v[a * 3 + 1])
                    p1 = (v[b * 3], v[b * 3 + 1])
                    p2 = (v[c * 3], v[c * 3 + 1])
                    area2 += abs((p1[0] - p0[0]) * (p2[1] - p0[1])
                                 - (p2[0] - p0[0]) * (p1[1] - p0[1])) / 2.0
                g_area = area2 / 2.0
                pm = prop_map(s)
                p_area = pm.get('Area') or pm.get('GrossArea')
                try:
                    p_area = float(p_area) if p_area is not None else None
                except Exception:
                    p_area = None
                if p_area is None:
                    missing_pset.append(s.Name or f'#{s.id()}')
                else:
                    total_pset += p_area
                    if p_area > 0 and abs(p_area - g_area) > max(2.0, 0.03 * p_area):
                        bad_area.append(f'{s.Name}({p_area:.1f}/{g_area:.1f})')
                total_geom += g_area
                if st is not None and z_top is not None \
                        and st.Elevation is not None:
                    if abs(float(z_top) - float(st.Elevation) * scale) > 0.12:
                        bad_top.append(
                            f'{s.Name}(z={z_top:.2f}/{st.Elevation:.2f})')
                slab_rows[lv].append(s)
            no_slab_levels = [s.Name for s in storeys
                              if per_st.get(s.id(), 0) > 0
                              and len(slab_rows.get(s.Name, [])) == 0]
            # 非建筑模型（如纯 MEP 拆分件）没有楼地面属预期：若模型有墙
            # 或柱但没有板，判失败；若连墙柱都没有，判 UNKNOWN。
            arch_bearing = bool(m.by_type('IfcWall') or m.by_type('IfcColumn'))
            if not arch_bearing:
                self.add('IFC-SLAB-01', 'P1', '楼地面',
                         '每层存在楼地面 IfcSlab 且板顶/面积自洽',
                         'UNKNOWN', '非建筑模型（无墙/柱），不要求楼地面')
            else:
                ok_slab = (not bad_top and not bad_area and not missing_pset
                           and not no_slab_levels and total_pset > 0)
                self.add('IFC-SLAB-01', 'P1', '楼地面',
                         '每层存在楼地面 IfcSlab 且板顶/面积自洽',
                         'PASS' if ok_slab else 'FAIL',
                         f'slabs={len(slabs)} pset_area={total_pset:.2f}m2 '
                         f'geom_area={total_geom:.2f}m2 '
                         f'missing_pset={len(missing_pset)} '
                         f'bad_top={len(bad_top)} bad_area={len(bad_area)} '
                         f'levels_without_slab={len(no_slab_levels)}'
                         + (f'; bad_top={bad_top[:3]}' if bad_top else '')
                         + (f'; bad_area={bad_area[:3]}' if bad_area else '')
                         + (f'; levels={no_slab_levels[:5]}'
                            if no_slab_levels else ''))

        # 6) spaces
        spaces = m.by_type('IfcSpace')
        if not spaces:
            self.add('IFC-SPACE-01', 'P1', '房间',
                     '房间名称与面积完整（无 ?? 占位）', 'FAIL',
                     '模型没有 IfcSpace')
        else:
            bad_names = []
            bad_areas = []
            for sp in spaces:
                pm = prop_map(sp)
                name = str(pm.get('RoomName')
                           or getattr(sp, 'LongName', None)
                           or getattr(sp, 'Name', None) or '').strip()
                if name in BAD_ROOM_NAME or set(name) <= {'?'}:
                    bad_names.append(getattr(sp, 'Name', f'#{sp.id()}'))
                area = pm.get('RoomArea') or pm.get('NetFloorArea') \
                    or pm.get('Area')
                try:
                    area = float(area) if area is not None else None
                except Exception:
                    area = None
                if area is None or not math.isfinite(area) or area <= 0:
                    bad_areas.append(getattr(sp, 'Name', f'#{sp.id()}'))
            self.add('IFC-SPACE-01', 'P1', '房间',
                     '房间名称与面积完整（无 ?? 占位）',
                     'PASS' if not bad_names and not bad_areas else 'FAIL',
                     f'spaces={len(spaces)} bad_name={len(bad_names)} '
                     f'bad_area={len(bad_areas)}'
                     + (f'; names={bad_names[:5]}' if bad_names else '')
                     + (f'; areas={bad_areas[:5]}' if bad_areas else ''))

        # 7) doors/windows/openings
        doors = m.by_type('IfcDoor')
        windows = m.by_type('IfcWindow')
        openings = m.by_type('IfcOpeningElement')
        fills = m.by_type('IfcRelFillsElement')
        voids = m.by_type('IfcRelVoidsElement')
        if not (doors or windows or openings):
            self.add('IFC-OPENING-01', 'P1', '门窗洞口',
                     '门窗/洞口关系完整（voids/fills 成对）', 'UNKNOWN',
                     '模型没有门窗/洞口')
        else:
            fill_op = {r.RelatingOpeningElement.id() for r in fills}
            fill_el = {r.RelatedBuildingElement.id() for r in fills}
            void_op = {r.RelatedOpeningElement.id() for r in voids}
            void_el = {r.RelatingBuildingElement.id() for r in voids}
            no_open = [p.Name or f'#{p.id()}' for p in doors + windows
                       if p.id() not in fill_el]
            no_void = [p.Name or f'#{p.id()}' for p in openings
                       if p.id() not in void_op]
            no_el = [p.Name or f'#{p.id()}' for p in openings
                     if p.id() not in fill_op]
            ok = (not no_open and not no_void and not no_el
                  and len(openings) == len(doors) + len(windows))
            self.add('IFC-OPENING-01', 'P1', '门窗洞口',
                     '门窗/洞口关系完整（voids/fills 成对）',
                     'PASS' if ok else 'FAIL',
                     f'doors={len(doors)} windows={len(windows)} '
                     f'openings={len(openings)} voids={len(voids)} '
                     f'fills={len(fills)} no_open={len(no_open)} '
                     f'no_void={len(no_void)} unfilled={len(no_el)}'
                     + (f'; sample={no_open[:3]}' if no_open else '')
                     + (f'; sample={no_void[:3]}' if no_void else ''))

        # 8) map
        if not map_path:
            self.add('IFC-MAP-01', 'P1', 'DWG 映射',
                     'DWG↔IFC 映射完整（未链接项仅为预期类别）', 'UNKNOWN',
                     '未提供 --map 映射表')
            self.add('IFC-MAP-02', 'P2', 'DWG 映射',
                     '映射源句柄覆盖', 'UNKNOWN', '未提供 --map 映射表')
        else:
            self.audit_map(map_path)

        extra = {'products': len(products), 'slabs': len(m.by_type('IfcSlab')),
                 'spaces': len(m.by_type('IfcSpace')),
                 'doors': len(m.by_type('IfcDoor')),
                 'windows': len(m.by_type('IfcWindow')),
                 'openings': len(m.by_type('IfcOpeningElement'))}
        return self.result(extra)

    def audit_map(self, map_path):
        try:
            data = json.load(open(map_path, encoding='utf-8'))
            rows = data.get('links', data) if isinstance(data, dict) else data
        except Exception as e:
            self.add('IFC-MAP-01', 'P1', 'DWG 映射',
                     'DWG↔IFC 映射完整（未链接项仅为预期类别）', 'FAIL',
                     f'映射表读取失败: {e}')
            self.add('IFC-MAP-02', 'P2', 'DWG 映射',
                     '映射源句柄覆盖', 'UNKNOWN', '映射表不可读')
            return
        base = os.path.basename(self.ifc_path)
        mine = [r for r in rows if r.get('ifc_file') == base]
        if not mine:
            self.add('IFC-MAP-01', 'P1', 'DWG 映射',
                     'DWG↔IFC 映射完整（未链接项仅为预期类别）', 'UNKNOWN',
                     f'映射表没有 {base} 的记录')
            self.add('IFC-MAP-02', 'P2', 'DWG 映射',
                     '映射源句柄覆盖', 'UNKNOWN', '无当前模型记录')
            return
        linked = [r for r in mine if r.get('linked')]
        unlinked = [r for r in mine if not r.get('linked')]
        unexpected = [r for r in unlinked
                      if r.get('ifc_class') not in EXPECTED_UNLINKED]
        handles = set()
        for r in linked:
            for h in str(r.get('dwg_handles') or r.get('dwg_handle')
                         or '').split(','):
                h = h.strip().upper()
                if h:
                    handles.add((r.get('dwg_file') or '', h))
        self.add('IFC-MAP-01', 'P1', 'DWG 映射',
                 'DWG↔IFC 映射完整（未链接项仅为预期类别）',
                 'PASS' if not unexpected else 'FAIL',
                 f'model_rows={len(mine)} linked={len(linked)} '
                 f'unlinked={len(unlinked)} unexpected_unlinked={len(unexpected)}'
                 + (f'; unexpected={collections.Counter(r.get("ifc_class") for r in unexpected)}'
                    if unexpected else ''))
        self.add('IFC-MAP-02', 'P2', 'DWG 映射',
                 '映射源句柄覆盖',
                 'PASS' if linked else 'FAIL',
                 f'linked_rows={len(linked)} unique_source_handles={len(handles)}')

    def result(self, extra):
        failed = collections.Counter(
            r['status'] for r in self.rules)
        p01_fail = sum(1 for r in self.rules
                       if r['severity'] in ('P0', 'P1')
                       and r['status'] == 'FAIL')
        out = {
            'format': 'at-bim-ifc-audit-v1',
            'ifc': self.ifc_path,
            'ok': p01_fail == 0,
            'summary': {
                'passed': failed.get('PASS', 0),
                'failed': failed.get('FAIL', 0),
                'unknown': failed.get('UNKNOWN', 0),
                'p0_p1_fail': p01_fail,
                **extra,
            },
            'rules': self.rules,
            'issues': [r for r in self.rules if r['status'] == 'FAIL'],
            'manual_unknown': [r for r in self.rules
                               if r['status'] == 'UNKNOWN'],
        }
        out['report'] = format_report(out)
        return out


def format_report(result):
    s = result['summary']
    head = (f"## IFC 质量审查 · {os.path.basename(result['ifc'])}\n\n"
            f"- 结论：{'满足当前基线' if result['ok'] else '存在 P0/P1 未通过项'}\n"
            f"- 规则：PASS {s.get('passed', 0)} / FAIL {s.get('failed', 0)}"
            f" / UNKNOWN {s.get('unknown', 0)}\n"
            f"- 产品：{s.get('products', '?')} 个（Slab {s.get('slabs', '?')}"
            f" / Space {s.get('spaces', '?')} / Door {s.get('doors', '?')}"
            f" / Window {s.get('windows', '?')} / Opening {s.get('openings', '?')}）\n\n")
    lines = []
    for r in result['rules']:
        icon = {'PASS': '✅', 'FAIL': '❌', 'UNKNOWN': '⚠️'}.get(r['status'], '?')
        lines.append(f"- {icon} [{r['severity']}] {r['id']} {r['title']}"
                     f" — {r['status']}：{r['evidence']}")
    unk = result.get('manual_unknown') or []
    tail = ''
    if unk:
        tail = ('\n\n需人工确认：' +
                '、'.join(f"{r['id']}({r['title']})" for r in unk))
    return head + '\n'.join(lines) + tail + '\n'


SEVERITY_TO_FINDING = {'P0': 'high', 'P1': 'medium', 'P2': 'low'}


def _suggestion_for(rule):
    rid = str((rule or {}).get('id') or '')
    table = {
        'IFC-SCHEMA-01': '修复 IFC 语法/实体属性或重新导出模型，再运行完整 schema 校验。',
        'IFC-GUID-01': '重新生成重复或缺失的 GlobalId 后重新导出。',
        'IFC-SPATIAL-01': '把未归属构件放入对应 IfcBuildingStorey 的 ContainedInStructure 关系。',
        'IFC-STOREY-01': '检查楼层 Elevation 与 RelContainedInSpatialStructure 是否缺失。',
        'IFC-SLAB-01': '检查楼地面厚度、顶标高与 Pset_AtBim Area，必要时重建楼地面。',
        'IFC-SPACE-01': '补齐房间名称/面积，替换 ?? 占位名称。',
        'IFC-OPENING-01': '补齐 IfcRelVoidsElement / IfcRelFillsElement，使门窗与洞口成对。',
        'IFC-MAP-01': '检查未链接项是否属于预期类别，必要时补回 DWG 源句柄映射。',
        'IFC-MAP-02': '检查 DWG↔IFC 映射表是否覆盖已链接构件。',
    }
    return table.get(rid, '按证据修复后重新导出/校验。')


def build_findings(result):
    """把 IFC 审查未通过规则转成与 drawing-analyst 一致的 findings。"""
    issues = result.get('issues')
    if not isinstance(issues, list):
        issues = [r for r in result.get('rules', [])
                  if isinstance(r, dict) and r.get('status') == 'FAIL']
    ifc_path = result.get('ifc') or ''
    findings = []
    for r in issues:
        if not isinstance(r, dict):
            continue
        severity = SEVERITY_TO_FINDING.get(r.get('severity'), 'low')
        desc = ' '.join(x for x in (r.get('id'), r.get('title')) if x)
        evidence = str(r.get('evidence') or '').strip()
        if evidence:
            desc = f'{desc}：{evidence}'
        findings.append({
            'category': r.get('category') or 'IFC 质量',
            'severity': severity,
            'description': desc.strip(),
            'affected': ifc_path,
            'suggestion': _suggestion_for(r),
        })
    return findings


def build_ifc_audit_block(result):
    """生成可写入施工图 manifest 的确定性 IFC 审查区块。"""
    result = result if isinstance(result, dict) else {}
    return {
        'format': result.get('format') or 'at-bim-ifc-audit-v1',
        'ifc': result.get('ifc') or '',
        'ok': bool(result.get('ok')),
        'summary': copy.deepcopy(result.get('summary') or {}),
        'rules': copy.deepcopy(result.get('rules') or []),
        'issues': copy.deepcopy(result.get('issues') or []),
        'manual_unknown': copy.deepcopy(result.get('manual_unknown') or []),
        'findings': build_findings(result),
        'report': result.get('report') or '',
    }


def _manifest_check(rule):
    return {
        'id': rule.get('id') or '',
        'severity': rule.get('severity') or '',
        'category': rule.get('category') or '',
        'title': rule.get('title') or '',
        'status': rule.get('status') or '',
        'detail': rule.get('evidence') or '',
    }


def _manifest_issue(rule):
    return {
        'id': rule.get('id') or '',
        'severity': rule.get('severity') or '',
        'title': rule.get('title') or '',
        'detail': rule.get('evidence') or '',
    }


def _now_iso():
    now = datetime.datetime.now(datetime.timezone.utc)
    return now.isoformat(timespec='milliseconds').replace('+00:00', 'Z')


def merge_ifc_audit_manifest(manifest, result, generated_at=None):
    """把 IFC 审查结果合并进 drawing-analyst 施工图 manifest（幂等）。

    - manifest 为空时按施工图 manifest schemaVersion=1 新建；
    - 已有 manifest 的原字段保留，仅替换/追加 IFC-* checks/issues/unknown
      与顶层 `ifcAudit`；
    - 顶层 `ok` 与 `auditStatus` 综合图纸审查与 IFC 审查结果，不冒充通过。
    """
    audit = build_ifc_audit_block(result)
    rules = [r for r in audit['rules'] if isinstance(r, dict)]
    if manifest is None:
        base = {
            'schemaVersion': 1,
            'generatedAt': generated_at or _now_iso(),
            'discipline': 'bim',
            'sheetType': 'model',
            'supported': True,
            'ok': audit['ok'],
            'auditStatus': 'passed' if audit['ok'] else 'issues',
            'project': {'name': '', 'code': '', 'stage': '', 'discipline': ''},
            'drawing': {
                'name': os.path.basename(audit['ifc']),
                'path': audit['ifc'],
                'file': audit['ifc'],
                'layout': '',
                'units': None,
                'dwgTitle': None,
            },
            'summary': {},
            'sheets': [],
            'declaredSheets': [],
            'missingSheets': [],
            'checks': [],
            'issues': [],
            'unknown': [],
        }
    else:
        base = copy.deepcopy(manifest)
        if 'schemaVersion' not in base:
            base['schemaVersion'] = 1
        if 'generatedAt' not in base:
            base['generatedAt'] = generated_at or _now_iso()
    for key in ('checks', 'issues', 'unknown'):
        if not isinstance(base.get(key), list):
            base[key] = []
    prior_audit = base.get('ifcAudit') if isinstance(base.get('ifcAudit'), dict) else {}
    ifc_ids = {r.get('id') for r in rules if r.get('id')}
    ifc_ids.update(
        r.get('id') for r in prior_audit.get('rules', [])
        if isinstance(r, dict) and r.get('id')
    )

    base['checks'] = [c for c in base['checks']
                      if not (isinstance(c, dict) and c.get('id') in ifc_ids)]
    base['checks'].extend(_manifest_check(r) for r in rules)
    base['issues'] = [i for i in base['issues']
                      if not (isinstance(i, dict) and i.get('id') in ifc_ids)]
    failed_rules = [r for r in rules if r.get('status') == 'FAIL']
    base['issues'].extend(_manifest_issue(r) for r in failed_rules)
    base['unknown'] = [u for u in base['unknown']
                       if not (isinstance(u, dict) and u.get('id') in ifc_ids)]
    unknown_rules = [r for r in rules if r.get('status') == 'UNKNOWN']
    base['unknown'].extend(_manifest_issue(r) for r in unknown_rules)
    base['ifcAudit'] = audit

    if manifest is None:
        base['ok'] = audit['ok']
    else:
        base['ok'] = bool(manifest.get('ok')) and audit['ok']
    if base.get('supported') is False:
        base['auditStatus'] = 'unknown'
    elif base['ok']:
        prev_status = manifest.get('auditStatus') if isinstance(manifest, dict) else None
        base['auditStatus'] = prev_status if prev_status in ('passed', 'issues') else 'passed'
    else:
        base['auditStatus'] = 'issues'
    return base


def format_deep_audit_section(result, manifest_path=None):
    """生成可并入 drawing-analyst 深度审查报告的 Markdown 片段。"""
    report = (result.get('report') or format_report(result)).strip()
    findings = build_findings(result)
    lines = [report, '']
    if findings:
        lines.extend(['### IFC 审查问题清单', ''])
        for f in findings:
            lines.append(
                f"- [{f['severity']}] {f['description']} → {f['suggestion']}")
        lines.append('')
    if manifest_path:
        lines.append(f"IFC 审查 manifest：{manifest_path}")
    return '\n'.join(lines).rstrip() + '\n'


def _write_text_atomic(path, text):
    target = os.path.abspath(path)
    parent = os.path.dirname(target)
    if parent:
        os.makedirs(parent, exist_ok=True)
    tmp = f'{target}.tmp'
    try:
        with open(tmp, 'w', encoding='utf-8', newline='\n') as f:
            f.write(text)
        os.replace(tmp, target)
    except Exception:
        try:
            os.remove(tmp)
        except OSError:
            pass
        raise


def _write_manifest_atomic(path, manifest):
    text = json.dumps(manifest, ensure_ascii=False, indent=2) + '\n'
    _write_text_atomic(path, text)


def main(argv=None):
    ap = argparse.ArgumentParser(description='IFC 设计质量确定性审查')
    ap.add_argument('ifc', help='IFC 文件路径')
    ap.add_argument('--map', dest='map_path', help='DWG↔IFC 映射 JSON')
    ap.add_argument('--schema-validate', action='store_true',
                    help='启用 IfcOpenShell 全量 schema 校验（大模型很慢）')
    ap.add_argument('--express-rules', action='store_true',
                    help='启用 EXPRESS 规则校验（隐含全量 schema 校验，较慢）')
    ap.add_argument('--json', action='store_true', help='输出 JSON')
    ap.add_argument('--strict', action='store_true',
                    help='有 P0/P1 FAIL 时退出码 1')
    ap.add_argument('--manifest', dest='manifest_path',
                    help='写入/合并 drawing-analyst 施工图 manifest JSON'
                         '（文件存在时合并，保留原字段）')
    ap.add_argument('--report-section', dest='report_section_path',
                    help='输出可并入 drawing-analyst 深度审查报告的 Markdown')
    args = ap.parse_args(argv)
    result = Audit(args.ifc).run(
        map_path=args.map_path,
        express_rules=args.express_rules,
        schema_validate=args.schema_validate)
    if args.manifest_path:
        existing = None
        if os.path.exists(args.manifest_path):
            try:
                with open(args.manifest_path, encoding='utf-8') as f:
                    existing = json.load(f)
            except Exception as e:
                print(f'读取已有 manifest 失败: {e}', file=sys.stderr)
                return 1
        merged = merge_ifc_audit_manifest(existing, result)
        _write_manifest_atomic(args.manifest_path, merged)
    if args.report_section_path:
        _write_text_atomic(
            args.report_section_path,
            format_deep_audit_section(
                result,
                args.manifest_path if args.manifest_path else None))
    if args.json:
        print(json.dumps(result, ensure_ascii=False, indent=2))
    else:
        print(result['report'])
    return 1 if (args.strict and not result['ok']) else 0


if __name__ == '__main__':
    raise SystemExit(main())
