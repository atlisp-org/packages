#!/usr/bin/env python3
"""用 1-建筑.dwg 的天正柱网校正 IFC 楼层上下对齐。

源：arch.dxf（由 1-建筑.dwg 导出，保留 TCH_COLUMN）
目标：architecture / arch-mep / 分专业 IFC

做法：
1. 从 arch.dxf 解析 TCH_COLUMN，按 Y 带分出 B1/L1..L5/RF；
2. 从 IFC 每层提取 IfcColumn 几何中心；
3. 用源柱网局部坐标匹配 IFC 柱网，求每层 (dx,dy)；
4. 直接平移 IfcBuildingStorey.ObjectPlacement，整层墙/柱/门窗/房间一起移动。
"""
import argparse, math, collections, json, os, sys
import ifcopenshell, ifcopenshell.geom as g, ifcopenshell.util.placement as placement

LEVELS = ['B1', 'L1', 'L2', 'L3', 'L4', 'L5', 'RF']


def pairs(path):
    with open(path, encoding='utf-8', errors='ignore') as f:
        while True:
            a = f.readline(); b = f.readline()
            if not a or not b:
                break
            try:
                code = int(a.strip())
            except ValueError:
                continue
            yield code, b.rstrip('\r\n')


def read_tch_columns(path):
    ents, cur = [], None
    for code, value in pairs(path):
        if code == 0:
            if cur and cur['type'] == 'TCH_COLUMN':
                ents.append(cur)
            cur = {'type': value, 'vals': []}
        elif cur is not None:
            cur['vals'].append((code, value))
    if cur and cur['type'] == 'TCH_COLUMN':
        ents.append(cur)
    cols = []
    for e in ents:
        xs = [float(v) for c, v in e['vals'] if c == 10]
        ys = [float(v) for c, v in e['vals'] if c == 20]
        if xs and ys:
            cols.append((sum(xs) / len(xs), sum(ys) / len(ys)))
    return cols


def source_grid(ref, origin_x):
    cols = read_tch_columns(ref)
    ys = sorted(set(round(y, 0) for _, y in cols))
    bands = []
    for y in ys:
        if not bands or y - bands[-1][1] > 10000:
            bands.append([y, y])
        else:
            bands[-1][1] = y
    if len(bands) != len(LEVELS):
        raise RuntimeError(f'柱网 Y 带数量 {len(bands)}，期望 {len(LEVELS)}')
    out = {}
    for name, (y0, y1) in zip(LEVELS, bands):
        out[name] = [(x / 1000.0 - origin_x, y / 1000.0 - y0 / 1000.0)
                     for x, y in cols if y0 <= y <= y1]
    return out


def ifc_columns(model, storey, settings):
    prods = []
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        if rel.RelatingStructure == storey:
            prods += rel.RelatedElements
    cols = [p for p in prods if p.is_a('IfcColumn')]
    M = placement.get_local_placement(storey.ObjectPlacement)
    ox, oy = M[0, 3], M[1, 3]
    out = []
    for sh in g.iterator(settings, model, include=cols):
        v = sh.geometry.verts
        if not v:
            continue
        xs = [v[i] for i in range(0, len(v), 3)]
        ys = [v[i + 1] for i in range(0, len(v), 3)]
        out.append((sum(xs) / len(xs) - ox, sum(ys) / len(ys) - oy))
    return out


def best_offset(ifc_pts, src_pts):
    diffs = collections.Counter()
    for x, y in ifc_pts:
        for rx, ry in src_pts:
            dx, dy = rx - x, ry - y
            if abs(dx) < 20 and abs(dy) < 20:
                diffs[(round(dx, 2), round(dy, 2))] += 1
    if not diffs:
        return (0.0, 0.0), 0
    (dx, dy), n = diffs.most_common(1)[0]
    return (float(dx), float(dy)), n


def compute_offsets(ref, ifc_path):
    m = ifcopenshell.open(ifc_path)
    s = g.settings(); s.set('use-world-coords', True)
    st = [x for x in m.by_type('IfcBuildingStorey') if x.Name == 'B1']
    if not st:
        raise RuntimeError('IFC 没有 B1 楼层')
    origin_x = placement.get_local_placement(st[0].ObjectPlacement)[0, 3]
    src = source_grid(ref, origin_x)
    offsets = {}
    for storey in m.by_type('IfcBuildingStorey'):
        name = storey.Name
        if name not in src:
            continue
        ic = ifc_columns(m, storey, s)
        if not ic:
            continue
        off, n = best_offset(ic, src[name])
        offsets[name] = off
        print(f'{name}: dx={off[0]:+.3f} dy={off[1]:+.3f} matched={n}/{len(ic)}', flush=True)
    return offsets


def apply_offsets(path, offsets):
    m = ifcopenshell.open(path)
    changed = 0
    for storey in m.by_type('IfcBuildingStorey'):
        dx, dy = offsets.get(storey.Name, (0.0, 0.0))
        if abs(dx) < 1e-9 and abs(dy) < 1e-9:
            continue
        lp = storey.ObjectPlacement
        if not lp:
            continue
        loc = lp.RelativePlacement.Location
        c = list(loc.Coordinates)
        loc.Coordinates = [float(c[0] + dx), float(c[1] + dy), float(c[2])]
        changed += 1
    m.write(path)
    return changed


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--ref', required=True, help='1-建筑.dwg 导出的 TCH DXF（含 TCH_COLUMN）')
    ap.add_argument('--source-ifc', required=True, help='用于计算偏移的原始 IFC（通常是 arch.ifc）')
    ap.add_argument('--ifc', nargs='+', required=True, help='需要平移的 IFC 文件')
    ap.add_argument('--offsets-out')
    args = ap.parse_args()
    offsets = compute_offsets(args.ref, args.source_ifc)
    if args.offsets_out:
        json.dump(offsets, open(args.offsets_out, 'w', encoding='utf-8'), indent=2)
    for path in args.ifc:
        n = apply_offsets(path, offsets)
        print(f'applied {path}: {n} storeys', flush=True)


if __name__ == '__main__':
    main()
