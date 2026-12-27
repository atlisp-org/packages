#!/usr/bin/env python3
"""补齐竖向 T3 墙上的 TCH_OPENING：生成 IfcOpeningElement + IfcDoor/IfcWindow。

背景
----
旧导入只把 TCH_OPENING 匹配到水平 TCH_WALL，共生成 479 处门窗/洞口；
当前 `1-建筑.dwg` 主楼另有 279 个 TCH_OPENING 位于竖向 T3 墙（含 5 个
东南角 45° 斜墙、1 个 TCH 水平墙上的窗口），缺门窗对象。

T3 竖向墙在旧模型中按双线墙拆成多个墙片，门窗位置通常正好是两片墙之间
的空隙（T3 墙片已经让开洞口）。本脚本：
  1. 解析当前 TCH DXF 的 758 个主楼 TCH_OPENING，按现有 IFC 的
     TianzhengHandle 排除已生成的 479 个；
  2. 提取 IFC 墙的 2D 中心线（米）；按洞口中心/法向匹配墙片：
     - inside：洞口落在连续墙段内；
     - gap：洞口位于相邻墙片之间的空隙（T3 墙片已断开）；
     - nearest：墙片不完整/缺失时挂到最近墙；
  3. 生成与现有 479 个完全同构的：
     IfcOpeningElement + IfcDoor/IfcWindow + Pset_AtBim +
     IfcRelVoidsElement + IfcRelFillsElement，并挂到所在楼层；
  4. 洞口盒：宽 = TCH 宽度，厚 = 墙厚 + 20mm，高 = TCH 高度，
     板顶位于楼面；窗默认窗台 900mm（同旧导入规则），门窗台 0。
     几何由 IfcExtrudedAreaSolid 竖向拉伸，原点在楼层放置原点 +
     (0,0,sill)，与旧对象一致。

用法
----
python3 scripts/attach_tch_openings.py \
  --ifc ../../3d-viewer/models/arch.ifc \
        ../../3d-viewer/models/architecture.ifc \
        ../../3d-viewer/models/arch-mep.ifc \
  --tch-dxf /tmp/opencode/current_dwg/arch_current_tch.dxf \
  --align-points arch-align-points.json \
  --backup-dir /tmp/opencode/models-backup-openings-$(date +%Y%m%d)

新洞口写回后，如需墙实体几何也真实扣洞（下游只读墙 Body、不处理
IfcRelVoidsElement 时），再运行 `scripts/cut_wall_openings.py`：
  python3 scripts/cut_wall_openings.py --ifc ../../3d-viewer/models/arch.ifc \
    --backup-dir /tmp/opencode/models-backup-cut-$(date +%Y%m%d)

依赖：ifcopenshell, shapely, numpy, ezdxf；同级 enrich_ifc_from_dwg.py 的 DXF 解析函数。
"""
from __future__ import annotations

import argparse
import collections
import json
import math
import os
import shutil
import sys
import tempfile

import ifcopenshell
import ifcopenshell.api.pset as pset_api
import ifcopenshell.geom as geom
import ifcopenshell.guid
import ifcopenshell.util.placement as placement
from ifcopenshell.util.representation import get_context
from shapely.geometry import Polygon
from shapely.ops import unary_union

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import enrich_ifc_from_dwg as E

LEVELS = ['B1', 'L1', 'L2', 'L3', 'L4', 'L5', 'RF']
TW_DEFAULT = (5144.6325973, -611.9572374)
DEFAULT_DWG_FILE = '1-建筑.dwg'


def props(prod):
    out = {}
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if not rel.is_a('IfcRelDefinesByProperties'):
            continue
        pd = rel.RelatingPropertyDefinition
        if not pd.is_a('IfcPropertySet'):
            continue
        for q in pd.HasProperties:
            v = getattr(q, 'NominalValue', None)
            if v is not None:
                out[q.Name] = str(v.wrappedValue)
    return out


def parse_tch_openings(dxf_path, align_points, align_world):
    """解析主楼 TCH_OPENING 并变换到 IFC 世界坐标（m）。"""
    ents = E.read_pairs(dxf_path)
    walls_s, cols, ops, sps = [], [], [], []
    for e in ents:
        if not e:
            continue
        t = e[0][1]
        if t == 'TCH_WALL':
            w = E.parse_wall(e)
            if (w and math.hypot(w['x2'] - w['x1'], w['y2'] - w['y1']) > 1
                    and w['x1'] >= 5100000 and w['x2'] >= 5100000):
                walls_s.append(w)
        elif t == 'TCH_COLUMN':
            c = E.parse_column(e)
            if c and c['cx'] >= 5100000:
                cols.append(c)
        elif t == 'TCH_OPENING':
            o = E.parse_opening(e)
            if o and o['x'] >= 5100000:
                ops.append(o)
        elif t == 'TCH_SPACE':
            s = E.parse_space(e)
            if s and s['x'] >= 5100000:
                sps.append(s)
    ys = ([w['y1'] for w in walls_s] + [c['cy'] for c in cols]
          + [o['y'] for o in ops] + [s['y'] for s in sps])
    bands = []
    for y in sorted(ys):
        if not bands or y - bands[-1][1] > 10000:
            bands.append([y, y])
        else:
            bands[-1][1] = y
    if len(bands) != len(LEVELS):
        raise RuntimeError(f'TCH 主楼 Y 带数量 {len(bands)} != {len(LEVELS)}: {bands}')
    band_levels = list(zip(bands, LEVELS))

    def level_of(y):
        for (y0, y1), lv in band_levels:
            if y0 <= y <= y1:
                return lv
        return None

    tw_x, tw_y = align_world
    out = {}
    for o in ops:
        lv = level_of(o['y'])
        if not lv:
            continue
        ax, ay = align_points[lv]
        o['lv'] = lv
        o['world'] = (tw_x + (o['x'] - ax) / 1000.0,
                      tw_y + (o['y'] - ay) / 1000.0)
        out[o['handle']] = o
    return out


def extract_walls(model):
    """提取墙的 2D 轮廓与中心线（世界坐标 m），加上 Z 范围。"""
    prod_st = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        if not rel.RelatingStructure.is_a('IfcBuildingStorey'):
            continue
        for obj in rel.RelatedElements or []:
            prod_st[obj.id()] = rel.RelatingStructure.Name
    settings = geom.settings()
    settings.set('use-world-coords', True)
    settings.set('weld-vertices', False)
    walls = collections.defaultdict(list)
    for sh in geom.iterator(settings, model, include=model.by_type('IfcWall')):
        w = sh.product
        lv = prod_st.get(w.id())
        if lv not in LEVELS:
            continue
        v = sh.geometry.verts
        f = sh.geometry.faces
        tris = []
        for i in range(0, len(f), 3):
            a, b, c = f[i], f[i + 1], f[i + 2]
            p = [(v[a * 3], v[a * 3 + 1]), (v[b * 3], v[b * 3 + 1]),
                 (v[c * 3], v[c * 3 + 1])]
            if abs((p[1][0] - p[0][0]) * (p[2][1] - p[0][1])
                   - (p[2][0] - p[0][0]) * (p[1][1] - p[0][1])) / 2.0 > 1e-10:
                tris.append(Polygon(p))
        if not tris:
            continue
        poly = unary_union(tris)
        r = poly.minimum_rotated_rectangle
        co = list(r.exterior.coords)[:4]
        edges = [(co[i], co[(i + 1) % 4]) for i in range(4)]
        lens = [math.hypot(b[0] - a[0], b[1] - a[1]) for a, b in edges]
        i = max(range(4), key=lambda k: lens[k])
        p0, p1 = co[i], co[(i + 1) % 4]
        p2, p3 = co[(i + 2) % 4], co[(i + 3) % 4]
        c0 = ((p1[0] + p2[0]) / 2.0, (p1[1] + p2[1]) / 2.0)
        c1 = ((p3[0] + p0[0]) / 2.0, (p3[1] + p0[1]) / 2.0)
        t = ((p1[0] - p0[0]) / lens[i], (p1[1] - p0[1]) / lens[i])
        # 统一方向（+x 优先），方便同一墙线上的区间比较。
        if t[0] < -1e-6 or (abs(t[0]) <= 1e-6 and t[1] < 0):
            t = (-t[0], -t[1])
            c0, c1 = c1, c0
        # 确保 c1 = c0 + t*len
        if ((c1[0] - c0[0]) * t[0] + (c1[1] - c0[1]) * t[1]) < 0:
            c0, c1 = c1, c0
        zs = [v[k] for k in range(2, len(v), 3)]
        walls[lv].append({
            'entity': w,
            'name': w.Name,
            'lv': lv,
            'c0': c0,
            'c1': c1,
            't': t,
            'wn': (-t[1], t[0]),
            'len': lens[i],
            'thick': lens[(i + 1) % 4],
            'depth': max(zs) - min(zs),
            'zmin': min(zs),
            'zmax': max(zs),
            'src': props(w).get('Source'),
            'handle': props(w).get('DWGHandle') or props(w).get('TianzhengHandle'),
        })
    return walls


def wall_point_dist(p, w):
    """点到墙中心线段的距离、垂距、参数 t、沿线投影 s。"""
    px, py = p[0] - w['c0'][0], p[1] - w['c0'][1]
    tx, ty = w['t']
    s = px * tx + py * ty
    dn = px * w['wn'][0] + py * w['wn'][1]
    tt = max(0.0, min(w['len'], s))
    qx, qy = w['c0'][0] + tx * tt, w['c0'][1] + ty * tt
    return math.hypot(p[0] - qx, p[1] - qy), abs(dn), s


def match_openings(src_openings, existing_handles, walls_by_lv):
    unmatched = [o for h, o in src_openings.items() if h not in existing_handles]
    results = []
    for o in unmatched:
        mag = math.hypot(o['dx'], o['dy'])
        n = (o['dx'] / mag, o['dy'] / mag) if mag else (0.0, 1.0)
        w_m = o['w'] / 1000.0
        cands = []
        for w in walls_by_lv.get(o['lv'], []):
            _, dn, s = wall_point_dist(o['world'], w)
            if dn > w['thick'] / 2.0 + 0.12:
                continue
            dot = abs(n[0] * w['wn'][0] + n[1] * w['wn'][1])
            ang = math.degrees(math.acos(min(1.0, dot)))
            if ang > 35.0:
                continue
            lo, hi = s - w_m / 2.0, s + w_m / 2.0
            L = w['len']
            overlap = max(0.0, min(hi, L) - max(lo, 0.0))
            gap = max(0.0, lo - L, -hi)
            cands.append({
                'w': w, 'dn': dn, 's': s, 'ang': ang,
                'lo': lo, 'hi': hi, 'overlap': overlap, 'gap': gap,
            })
        chosen = None
        mode = None
        if cands:
            # 完全落在连续墙段内（洞口宽度不超出墙长）。
            inside = [c for c in cands
                      if c['overlap'] >= 0.9 * w_m and w_m <= c['w']['len'] + 0.03]
            if inside:
                inside.sort(key=lambda c: (c['dn'], c['ang']))
                chosen, mode = inside[0], 'inside'
            else:
                cands.sort(key=lambda c: (c['gap'], -c['w']['len'], c['dn'], c['ang']))
                chosen, mode = cands[0], 'gap'
        else:
            # 墙片缺失/方向偏移：挂到同层最近墙。
            best = None
            for w in walls_by_lv.get(o['lv'], []):
                d, dn, s = wall_point_dist(o['world'], w)
                if best is None or d < best[0]:
                    best = (d, dn, s, w)
            if best is None:
                continue
            d, dn, s, w = best
            chosen = {'w': w, 'dn': dn, 's': s, 'ang': 90.0,
                      'lo': s - w_m / 2.0, 'hi': s + w_m / 2.0,
                      'overlap': 0.0, 'gap': d}
            mode = 'nearest'

        w = chosen['w']
        # 洞口朝向：常规洞口沿墙轴线；nearest 且墙向与洞口法向近垂直
        # （如卫生间蹲位门，墙片不是门所在平面）时保留 TCH 洞口朝向。
        dot = abs(n[0] * w['wn'][0] + n[1] * w['wn'][1])
        ang = math.degrees(math.acos(min(1.0, dot)))
        if mode == 'nearest' and ang > 45.0:
            use_t = (-n[1], n[0])
            use_wn = n
        else:
            use_t = w['t']
            use_wn = w['wn']
        # 洞口中心投影到墙中心线（沿墙方向取洞口中心，法向居中墙厚）。
        s = chosen['s']
        center = (w['c0'][0] + w['t'][0] * s, w['c0'][1] + w['t'][1] * s)
        result = dict(o)
        result.update({
            'wall_name': w['name'],
            'mode': mode,
            'match_dn': chosen['dn'],
            'match_gap': chosen['gap'],
            'wall_depth': w['depth'],
            'wall_thick': w['thick'],
            'center': center,
            'axis': use_t,
            'normal': use_wn,
        })
        results.append(result)
    return results


def next_name_state(model):
    mx = 0
    for typ in ('IfcDoor', 'IfcWindow', 'IfcOpeningElement'):
        for p in model.by_type(typ):
            name = getattr(p, 'Name', '') or ''
            tail = name.rsplit('-', 1)[-1]
            if tail.isdigit():
                mx = max(mx, int(tail))
    return mx


def rect_profile_points(center, axis, normal, width_m, thick_m):
    hw, ht = width_m / 2.0, thick_m / 2.0
    tx, ty = axis
    nx, ny = normal
    return [
        (center[0] - tx * hw - nx * ht, center[1] - ty * hw - ny * ht),
        (center[0] + tx * hw - nx * ht, center[1] + ty * hw - ny * ht),
        (center[0] + tx * hw + nx * ht, center[1] + ty * hw + ny * ht),
        (center[0] - tx * hw + nx * ht, center[1] - ty * hw + ny * ht),
    ]


def make_placement(model, storey):
    return model.create_entity(
        'IfcLocalPlacement',
        PlacementRelTo=storey.ObjectPlacement,
        RelativePlacement=model.create_entity(
            'IfcAxis2Placement3D',
            Location=model.create_entity('IfcCartesianPoint',
                                         (0.0, 0.0, 0.0))))


def rebuild_ifc(path, plans, dry_run, backup_dir):
    print(f'→ {path}', flush=True)
    model = ifcopenshell.open(path)
    storeys = {s.Name: s for s in model.by_type('IfcBuildingStorey')}
    owner = model.by_type('IfcOwnerHistory')[0]
    ctx = get_context(model, 'Model', 'Body', 'MODEL_VIEW')
    if ctx is None:
        ctx = next(c for c in model.by_type('IfcGeometricRepresentationContext')
                   if c.ContextType == 'Model')
    # 墙实体按 Name 映射（三模型墙名/几何一致）。
    wall_by_name = {}
    for w in model.by_type('IfcWall'):
        wall_by_name.setdefault(w.Name, w)
    contained_rel = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        if rel.RelatingStructure.is_a('IfcBuildingStorey'):
            contained_rel[rel.RelatingStructure.id()] = rel

    storey_origin = {}
    for lv, st in storeys.items():
        M = placement.get_local_placement(st.ObjectPlacement)
        storey_origin[lv] = (float(M[0, 3]), float(M[1, 3]), float(M[2, 3]))

    created = []
    for plan in plans:
        o = plan
        lv = o['lv']
        st = storeys[lv]
        wall = wall_by_name.get(o['wall_name'])
        if wall is None:
            print(f'  跳过 {o["handle"]}: 找不到墙 {o["wall_name"]}')
            continue
        name = o['name']
        w_m = o['w'] / 1000.0
        h_m = o['h'] / 1000.0
        thick = o['wall_thick'] + 0.02
        sill_m = o['sill_m']
        pts_world = rect_profile_points(o['center'], o['axis'], o['normal'],
                                        w_m, thick)
        ox, oy, _ = storey_origin[lv]
        pts_local = [(x - ox, y - oy) for x, y in pts_world]

        if dry_run:
            created.append((lv, name, o['kind'], o['wall_name'], o['mode'],
                            o['handle']))
            continue

        def build_geometry(prod_name):
            curve_pts = [model.create_entity(
                'IfcCartesianPoint',
                (round(float(x), 6), round(float(y), 6))) for x, y in pts_local]
            curve_pts.append(curve_pts[0])
            curve = model.create_entity('IfcPolyline', curve_pts)
            profile = model.create_entity(
                'IfcArbitraryClosedProfileDef', ProfileType='AREA',
                ProfileName=prod_name, OuterCurve=curve)
            pos_pt = model.create_entity('IfcCartesianPoint', (0.0, 0.0, 0.0))
            position = model.create_entity('IfcAxis2Placement3D',
                                           Location=pos_pt)
            direction = model.create_entity('IfcDirection', (0.0, 0.0, 1.0))
            extrusion = model.create_entity(
                'IfcExtrudedAreaSolid', SweptArea=profile, Position=position,
                ExtrudedDirection=direction, Depth=h_m)
            rep = model.create_entity(
                'IfcShapeRepresentation', ContextOfItems=ctx,
                RepresentationIdentifier='Body', RepresentationType='SweptSolid',
                Items=[extrusion])
            shape = model.create_entity('IfcProductDefinitionShape',
                                        Representations=[rep])
            placement_pt = model.create_entity(
                'IfcCartesianPoint', (0.0, 0.0, round(sill_m, 6)))
            axis = model.create_entity('IfcAxis2Placement3D',
                                       Location=placement_pt)
            loc = model.create_entity('IfcLocalPlacement',
                                      PlacementRelTo=st.ObjectPlacement,
                                      RelativePlacement=axis)
            return shape, loc

        op_shape, op_place = build_geometry(name)
        opening = model.create_entity(
            'IfcOpeningElement',
            GlobalId=ifcopenshell.guid.new(),
            OwnerHistory=owner,
            Name=name,
            ObjectPlacement=op_place,
            Representation=op_shape,
            PredefinedType='OPENING')
        fill_shape, fill_place = build_geometry(name)
        if o['kind'] == 'WINDOW':
            fill = model.create_entity(
                'IfcWindow',
                GlobalId=ifcopenshell.guid.new(),
                OwnerHistory=owner,
                Name=name,
                ObjectPlacement=fill_place,
                Representation=fill_shape,
                OverallHeight=round(h_m, 6),
                OverallWidth=round(w_m, 6),
                PredefinedType='WINDOW')
        else:
            fill = model.create_entity(
                'IfcDoor',
                GlobalId=ifcopenshell.guid.new(),
                OwnerHistory=owner,
                Name=name,
                ObjectPlacement=fill_place,
                Representation=fill_shape,
                OverallHeight=round(h_m, 6),
                OverallWidth=round(w_m, 6),
                PredefinedType='DOOR')
        model.create_entity(
            'IfcRelVoidsElement',
            GlobalId=ifcopenshell.guid.new(),
            OwnerHistory=owner,
            RelatingBuildingElement=wall,
            RelatedOpeningElement=opening)
        model.create_entity(
            'IfcRelFillsElement',
            GlobalId=ifcopenshell.guid.new(),
            OwnerHistory=owner,
            RelatingOpeningElement=opening,
            RelatedBuildingElement=fill)
        rel = contained_rel.get(st.id())
        if rel is None:
            rel = model.create_entity(
                'IfcRelContainedInSpatialStructure',
                GlobalId=ifcopenshell.guid.new(),
                OwnerHistory=owner,
                RelatingStructure=st,
                RelatedElements=[opening, fill])
            contained_rel[st.id()] = rel
        else:
            rel.RelatedElements = tuple(rel.RelatedElements or ()) + (opening, fill)

        common = {
            'Width': float(o['w']),
            'Height': float(o['h']),
            'TianzhengHandle': o['handle'],
            'DWGFile': o['dwg_file'],
            'DWGLayer': o['layer'],
            'DWGType': 'TCH_OPENING',
        }
        if o['label']:
            common['TypeMark'] = o['label']
        if 'FM' in (o['label'] or '').upper():
            common['FireRating'] = 'FIRE'
        op_pset = pset_api.add_pset(model, product=opening, name='Pset_AtBim')
        pset_api.edit_pset(model, pset=op_pset, properties=dict(common))
        fill_props = dict(common)
        if o.get('block'):
            fill_props['BlockName'] = o['block']
        fill_pset = pset_api.add_pset(model, product=fill, name='Pset_AtBim')
        pset_api.edit_pset(model, pset=fill_pset, properties=fill_props)
        created.append((lv, name, o['kind'], o['wall_name'], o['mode'],
                        o['handle']))

    if dry_run:
        return created

    if backup_dir:
        os.makedirs(backup_dir, exist_ok=True)
        bak = os.path.join(backup_dir, os.path.basename(path))
        if not os.path.exists(bak):
            shutil.copy2(path, bak)
            print(f'  备份 → {bak}', flush=True)
    fd, tmp = tempfile.mkstemp(prefix='.openings-', suffix='.ifc',
                               dir=os.path.dirname(os.path.abspath(path)))
    os.close(fd)
    try:
        model.write(tmp)
        os.replace(tmp, path)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)
    print(f'  已写入 {path}（新增 {len(created)} 套洞口/门窗）', flush=True)
    return created


def main(argv=None):
    ap = argparse.ArgumentParser(description='补齐竖向墙 TCH_OPENING 门窗/洞口')
    ap.add_argument('--ifc', nargs='+', required=True)
    ap.add_argument('--tch-dxf', required=True)
    ap.add_argument('--align-points', required=True)
    ap.add_argument('--align-world', nargs=2, type=float, default=TW_DEFAULT)
    ap.add_argument('--backup-dir')
    ap.add_argument('--dry-run', action='store_true')
    args = ap.parse_args(argv)

    align_points = {k: v for k, v in json.load(
        open(args.align_points, encoding='utf-8')).items()
        if not k.startswith('_')}
    print('[1/4] 解析 TCH_OPENING…', flush=True)
    src = parse_tch_openings(args.tch_dxf, align_points, tuple(args.align_world))
    print(f'  主楼 TCH_OPENING: {len(src)}', flush=True)

    print('[2/4] 读取现有 IFC 墙与已有洞口…', flush=True)
    m0 = ifcopenshell.open(args.ifc[0])
    existing = set()
    for typ in ('IfcOpeningElement', 'IfcDoor', 'IfcWindow'):
        for p in m0.by_type(typ):
            h = props(p).get('TianzhengHandle')
            if h:
                existing.add(h)
    print(f'  已有 TianzhengHandle: {len(existing)}', flush=True)
    walls = extract_walls(m0)
    print(f'  墙: {sum(len(v) for v in walls.values())}', flush=True)

    plans = match_openings(src, existing, walls)
    print(f'[3/4] 匹配: {len(plans)} / {len(src) - len(existing)} 个待补洞口', flush=True)
    modes = collections.Counter(p['mode'] for p in plans)
    for k, v in modes.most_common():
        print(f'  mode {k}: {v}')
    print('  按楼层/类型:', collections.Counter(
        (p['lv'], p['kind']) for p in plans).most_common())
    print('  父墙来源:', collections.Counter(
        next((w['src'] for w in walls[p['lv']] if w['name'] == p['wall_name']), '?')
        for p in plans).most_common())

    # 窗台/高度规则与旧导入一致：window 且 h <= 墙高-900 → 窗台 900，否则 0。
    level = ord('A') - 1
    next_seq = next_name_state(m0) + 1
    seq = next_seq
    for p in plans:
        depth = p['wall_depth']
        h_m = p['h'] / 1000.0
        sill_m = 0.0
        if p['kind'] == 'WINDOW' and h_m <= depth - 0.9:
            sill_m = 0.9
        if h_m + sill_m > depth + 0.05:
            if p['kind'] == 'WINDOW' and h_m <= depth + 0.05:
                sill_m = 0.0
            else:
                print(f'  WARN 高出墙 {p["handle"]} {p["lv"]} h={h_m} '
                      f'sill={sill_m} wall={p["wall_name"]} depth={depth:.2f}')
        p['sill_m'] = sill_m
        p['name'] = f'O-{p["lv"]}-{seq}'
        p['dwg_file'] = DEFAULT_DWG_FILE
        seq += 1
    print('  洞口名称示例:', [p['name'] for p in plans[:3]])
    print('  sill 分布:', collections.Counter(
        (p['kind'], round(p['sill_m'], 2)) for p in plans).most_common())
    print('  nearest 明细:')
    for p in plans:
        if p['mode'] == 'nearest':
            print(f'    {p["handle"]} {p["lv"]} {p["kind"]} {p["w"]}x{p["h"]} '
                  f'label={p["label"]!r} -> {p["wall_name"]} '
                  f'(gap={p["match_gap"]:.2f} dn={p["match_dn"]:.2f})')
    if args.dry_run:
        print(f'DRY-RUN: 可新增 {len(plans)} 套洞口/门窗')
        return 0
    print('[4/4] 写入 IFC…', flush=True)
    for path in args.ifc:
        rebuild_ifc(path, plans, args.dry_run, args.backup_dir)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
