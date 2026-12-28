#!/usr/bin/env python3
"""给目录中程序生成的 W-Lx-SE45 5 面 45° 斜墙回填 T3 双线源句柄。

背景
----
`fix_se_corner_wall.py` 把 L1-L5 东南角直角封口墙替换为程序生成的
`W-L1-SE45` … `W-L5-SE45`。这些墙没有 TCH 单个实体句柄，但 `1-建筑_t3.dwg`
的 T3 双线平面里仍有围合斜墙的两条长边墙线（按门窗/交点断开成多段）。
旧 `backfill_t3_wall_handles.py` 只处理 `Source=T3` 的轴对齐墙，且匹配逻辑
按包围盒横竖线判断，无法匹配 45° 斜线，导致 5 面 `SE45` 墙一直无源句柄。

本脚本复用同一套对齐点/世界坐标约定，对任意方向墙（含 45° 斜墙）：
  1. 用墙实体世界坐标顶点求 2D 凸包，取两条长边作为墙面基线；
  2. 在 T3 源 LINE 中筛选与墙面方向平行、到长边垂距在容差内且沿墙投影
     有足够重合的墙线；
  3. 写入 `Pset_AtBim` 的 `DWGWFile/DWGHandle/DWGHandles/DWGLayer/DWGType`
     （与 `backfill_t3_wall_handles.py` 字段完全一致），保留原 `Source`。

用法
----
python3 scripts/backfill_se45_handles.py \
  --t3-dxf /tmp/opencode/current_dwg/1-建筑_t3.dxf \
  --align-points arch-align-points.json \
  ../../3d-viewer/models/arch.ifc \
  ../../3d-viewer/models/architecture.ifc \
  ../../3d-viewer/models/arch-mep.ifc

只读检查（缺句柄时退出码 1）：
python3 scripts/backfill_se45_handles.py --check \
  ../../3d-viewer/models/arch.ifc
"""
from __future__ import annotations

import argparse
import collections
import json
import math
import os
import sys

TARGET = (5144.6325973, -611.9572374)
BANDS = [('B1', -612032, -564869), ('L1', -545768, -508607),
         ('L2', -486368, -451056), ('L3', -428606, -391656),
         ('L4', -369206, -332256), ('L5', -309806, -272893),
         ('RF', -232878, -219816)]
T3_WALL_LAYERS = ('WALL', 'PUB_WALL', 'DOOR_FIRE', 'CURTWALL')
LAYER_ORDER = {'WALL': 0, 'PUB_WALL': 1, 'DOOR_FIRE': 2, 'CURTWALL': 3}


def convex_hull(points):
    """Andrew 单调链求 2D 凸包（逆时针，去除重复点）。"""
    pts = sorted({(round(float(x), 6), round(float(y), 6)) for x, y in points})
    if len(pts) <= 2:
        return pts
    def cross(o, a, b):
        return ((a[0] - o[0]) * (b[1] - o[1])
                - (a[1] - o[1]) * (b[0] - o[0]))
    lower = []
    for p in pts:
        while len(lower) >= 2 and cross(lower[-2], lower[-1], p) <= 1e-9:
            lower.pop()
        lower.append(p)
    upper = []
    for p in reversed(pts):
        while len(upper) >= 2 and cross(upper[-2], upper[-1], p) <= 1e-9:
            upper.pop()
        upper.append(p)
    return lower[:-1] + upper[:-1]


def wall_long_edges(verts):
    """从世界坐标三角网顶点提取墙 2D 凸包的两条长边。"""
    pts = [(verts[i], verts[i + 1]) for i in range(0, len(verts), 3)]
    hull = convex_hull(pts)
    if len(hull) < 3:
        return [], None
    edges = []
    for i in range(len(hull)):
        a = hull[i]
        b = hull[(i + 1) % len(hull)]
        dx = b[0] - a[0]
        dy = b[1] - a[1]
        length = math.hypot(dx, dy)
        if length > 1e-6:
            edges.append((a, b, dx / length, dy / length, length))
    if not edges:
        return [], None
    max_len = max(e[4] for e in edges)
    # 矩形/斜墙都有两条长边；短边（墙厚）明显短于长边。
    long_edges = [e for e in edges if e[4] >= max_len * 0.5 - 1e-6]
    cx = sum(p[0] for p in hull) / len(hull)
    cy = sum(p[1] for p in hull) / len(hull)
    return long_edges, (cx, cy)


def match_wall_lines(verts, lines, edge_tol=0.08, angle_sin=0.035,
                     overlap_ratio=0.5, gap=0.03):
    """返回与墙长边平行的源线列表（按图层/距墙心/句柄排序）。

    参数:
      verts: 世界坐标三角网顶点 [x0,y0,z0,x1,...]
      lines: [{'handle','layer','x1','y1','x2','y2','length'}, ...] 世界坐标
    """
    long_edges, center = wall_long_edges(verts)
    if not long_edges or center is None:
        return []
    matched = []
    seen = set()
    for line in lines:
        handle = str(line.get('handle') or '').strip()
        if not handle or handle.upper() in seen:
            continue
        x1, y1 = float(line['x1']), float(line['y1'])
        x2, y2 = float(line['x2']), float(line['y2'])
        llen = float(line.get('length') or math.hypot(x2 - x1, y2 - y1))
        if llen < 0.05:
            continue
        ldx, ldy = (x2 - x1) / llen, (y2 - y1) / llen
        mx, my = (x1 + x2) / 2.0, (y1 + y2) / 2.0
        ok = False
        for a, b, ux, uy, elen in long_edges:
            if abs(ux * ldy - uy * ldx) > angle_sin:
                continue
            # 线中点到长边的垂距（长边有限段）
            evx, evy = mx - a[0], my - a[1]
            perp = abs(ux * evy - uy * evx)
            if perp > edge_tol:
                continue
            t1 = (x1 - a[0]) * ux + (y1 - a[1]) * uy
            t2 = (x2 - a[0]) * ux + (y2 - a[1]) * uy
            lo, hi = min(t1, t2), max(t1, t2)
            ov = min(hi, elen) - max(lo, 0.0)
            if ov < overlap_ratio * min(llen, elen) - gap:
                continue
            ok = True
            break
        if not ok:
            continue
        seen.add(handle.upper())
        dist = math.hypot(mx - center[0], my - center[1])
        matched.append((LAYER_ORDER.get(str(line.get('layer') or ''), 9),
                        dist, handle, line))
    matched.sort(key=lambda item: (item[0], item[1], item[2]))
    return [item[3] for item in matched]


def load_t3_lines(path, align_points, world=TARGET, bands=None):
    """读取 T3 DXF 的墙 LINE，按楼层对齐点变换到 IFC 世界坐标（米）。"""
    import ezdxf
    doc = ezdxf.readfile(path)
    msp = doc.modelspace()
    bands = bands or BANDS
    out = collections.defaultdict(list)
    for e in msp:
        try:
            if e.dxftype() != 'LINE':
                continue
            layer = e.dxf.layer
        except Exception:
            continue
        if layer not in T3_WALL_LAYERS:
            continue
        p1, p2 = e.dxf.start, e.dxf.end
        if min(p1.x, p2.x) < 5100000:
            continue
        ym = (p1.y + p2.y) / 2.0
        lv = None
        for name, y0, y1 in bands:
            if y0 <= ym <= y1:
                lv = name
                break
        if not lv or lv not in align_points:
            continue
        ax, ay = align_points[lv]
        wx1 = world[0] + (p1.x - ax) / 1000.0
        wy1 = world[1] + (p1.y - ay) / 1000.0
        wx2 = world[0] + (p2.x - ax) / 1000.0
        wy2 = world[1] + (p2.y - ay) / 1000.0
        out[lv].append({
            'handle': e.dxf.handle, 'layer': layer,
            'x1': wx1, 'y1': wy1, 'x2': wx2, 'y2': wy2,
            'length': math.hypot(wx2 - wx1, wy2 - wy1),
        })
    return out


def pset_values(prod, names=None):
    out = {}
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if not rel.is_a('IfcRelDefinesByProperties'):
            continue
        pd = rel.RelatingPropertyDefinition
        if not pd.is_a('IfcPropertySet'):
            continue
        if names and pd.Name not in names:
            continue
        for prop in pd.HasProperties:
            val = getattr(prop, 'NominalValue', None)
            if val is not None:
                out[prop.Name] = str(val.wrappedValue)
    return out


def is_se45_wall(prod):
    name = getattr(prod, 'Name', '') or ''
    if name.startswith('W-') and name.endswith('-SE45'):
        return True
    vals = pset_values(prod, names=('Pset_AtBim', 'AT_BIM'))
    return vals.get('Source') == 'SE45Corner'


def ensure_se45_pset(model, prod, props):
    """优先更新已有 Source=SE45Corner 的 PSet（兼容 Pset_AtBim / AT_BIM）。"""
    import ifcopenshell.api.pset as pset_api
    ps = None
    fallback = None
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if not rel.is_a('IfcRelDefinesByProperties'):
            continue
        pd = rel.RelatingPropertyDefinition
        if not pd.is_a('IfcPropertySet'):
            continue
        if pd.Name == 'Pset_AtBim':
            fallback = pd
        for prop in pd.HasProperties:
            val = getattr(prop, 'NominalValue', None)
            if prop.Name == 'Source' and val is not None \
                     and str(val.wrappedValue) == 'SE45Corner':
                ps = pd
                break
        if ps is not None:
            break
    if ps is None:
        ps = fallback
    if ps is None:
        ps = pset_api.add_pset(model, product=prod, name='Pset_AtBim')
    pset_api.edit_pset(model, pset=ps, properties=props)
    return ps


def check_models(paths):
    """只读检查 SE45 墙是否都已写入 DWGHandle，返回缺失清单。"""
    import ifcopenshell
    missing = []
    for path in paths:
        model = ifcopenshell.open(path)
        walls = [w for w in model.by_type('IfcWall') if is_se45_wall(w)]
        linked = 0
        for w in walls:
            vals = pset_values(w, names=('Pset_AtBim', 'AT_BIM'))
            if vals.get('DWGHandle'):
                linked += 1
            else:
                missing.append((path, w.Name))
        print(f'{os.path.basename(path)}: SE45 walls={len(walls)} '
              f'linked={linked}', flush=True)
    return missing


def run_model(path, src_lines, write=True):
    import ifcopenshell
    import ifcopenshell.geom as g
    model = ifcopenshell.open(path)
    prod_storey = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        st = rel.RelatingStructure.Name
        for p in rel.RelatedElements or []:
            prod_storey[p.id()] = st
    walls = [w for w in model.by_type('IfcWall') if is_se45_wall(w)]
    settings = g.settings()
    settings.set('use-world-coords', True)
    targets = {}
    for sh in g.iterator(settings, model, include=walls):
        p = sh.product
        if sh.geometry.verts:
            targets[p.id()] = sh.geometry.verts
    stats = {'walls': len(walls), 'matched': 0, 'handles': 0, 'missed': []}
    for w in walls:
        lv = prod_storey.get(w.id())
        verts = targets.get(w.id())
        if not verts:
            stats['missed'].append(w.Name)
            continue
        hits = match_wall_lines(verts, src_lines.get(lv, []))
        if not hits:
            stats['missed'].append(w.Name)
            continue
        handles = []
        for h in hits:
            if h['handle'] not in handles:
                handles.append(h['handle'])
        props = {
            'DWGFile': '1-建筑_t3.dwg',
            'DWGHandle': handles[0],
            'DWGHandles': ','.join(handles),
            'DWGLayer': hits[0]['layer'],
            'DWGType': 'T3_WALL_LINE',
        }
        ensure_se45_pset(model, w, props)
        stats['matched'] += 1
        stats['handles'] += len(handles)
    if write and stats['matched']:
        model.write(path)
    print(f'{os.path.basename(path)}: SE45 walls={stats["walls"]} '
          f'matched={stats["matched"]} handles={stats["handles"]} '
          f'missed={stats["missed"]}', flush=True)
    return stats


def main():
    ap = argparse.ArgumentParser(description='回填 W-Lx-SE45 斜墙的 T3 双线句柄')
    ap.add_argument('--t3-dxf', help='1-建筑_t3.dxf（T3 双线源图）')
    ap.add_argument('--align-points', help='arch-align-points.json')
    ap.add_argument('--world', nargs=2, type=float, default=list(TARGET))
    ap.add_argument('--check', action='store_true',
                    help='只检查模型是否已有 SE45 句柄，不写回')
    ap.add_argument('ifcs', nargs='+')
    args = ap.parse_args()
    if args.check:
        missing = check_models(args.ifcs)
        if missing:
            print('缺少 SE45 源句柄:', missing, flush=True)
            raise SystemExit(1)
        return
    if not args.t3_dxf or not args.align_points:
        ap.error('需要 --t3-dxf 和 --align-points（或使用 --check）')
    apoints = json.load(open(args.align_points, encoding='utf-8'))
    src = load_t3_lines(args.t3_dxf, apoints, world=tuple(args.world))
    print('T3 墙线:', {k: len(v) for k, v in sorted(src.items())}, flush=True)
    failed = []
    for path in args.ifcs:
        stats = run_model(path, src)
        if stats['matched'] != stats['walls']:
            failed.append(path)
    if failed:
        raise SystemExit(1)


if __name__ == '__main__':
    main()
