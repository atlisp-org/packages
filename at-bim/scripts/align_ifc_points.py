#!/usr/bin/env python3
"""按 1-建筑.dwg 每层平面里的「IFC对齐点」块校正 IFC 楼层。

1-建筑.dwg 的每层平面都插入了同名块 `对齐点`（圆 + 文字「IFC对齐点」），
块插入点就是该层的对齐基准。本脚本读取一个 JSON（层名 -> 源图坐标 mm），
再用源图柱网与 IFC 柱心的匹配关系，把该源图坐标换算成当前 IFC 世界坐标；
最后平移 IfcBuildingStorey，使所有层的对齐点落到同一个目标点。

这里不直接假设 DXF 楼层带的 y0；楼层带的 y0 在历史导入中可能因
墙/柱/洞口的取舍不同而差几十毫米。柱网匹配得到的是实际楼层 placement
与源图坐标的平移量，精度与柱心匹配一致。

用法：
  python3 scripts/align_ifc_points.py \
    --points /path/points51.json \
    --ref-dxf arch.dxf \
    --ref-level L1 \
    --ifc models/arch.ifc models/arch-mep.ifc \
          models/architecture.ifc models/plumbing.ifc \
          models/hvac.ifc models/electrical.ifc
"""
import argparse
import json
import math

import ifcopenshell
import ifcopenshell.geom as g
import ifcopenshell.util.placement as placement

from align_architecture_storeys import (
    LEVELS,
    best_offset,
    ifc_columns,
    read_tch_columns,
    source_grid,
)


def column_band_origins(ref):
    """返回每层源图柱网带的下界 y0（与 align_architecture_storeys.source_grid 一致）。"""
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
    return {name: y0 for name, (y0, _) in zip(LEVELS, bands)}


def storey_map(model):
    return {st.Name: st for st in model.by_type('IfcBuildingStorey')}


def abs_origin(storey):
    M = placement.get_local_placement(storey.ObjectPlacement)
    return float(M[0, 3]), float(M[1, 3]), float(M[2, 3])


def apply_offsets(model, offsets):
    """按世界坐标 dx/dy 平移楼层；父节点只有平移，直接写相对坐标即可。"""
    n = 0
    for name, st in storey_map(model).items():
        if name not in offsets:
            continue
        dx, dy = offsets[name]
        if abs(dx) < 1e-9 and abs(dy) < 1e-9:
            continue
        lp = st.ObjectPlacement
        loc = lp.RelativePlacement.Location
        c = list(loc.Coordinates)
        loc.Coordinates = [float(c[0] + dx), float(c[1] + dy), float(c[2])]
        n += 1
    return n


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--points', required=True, help='JSON: 层名 -> [源图 x, 源图 y]（mm）')
    ap.add_argument('--ref-dxf', required=True, help='1-建筑.dwg 导出的 TCH DXF（含 TCH_COLUMN）')
    ap.add_argument('--ifc', nargs='+', required=True, help='要平移的 IFC 文件')
    ap.add_argument('--ref-level', default='L1', choices=LEVELS,
                    help='目标点取哪一层的当前对齐点（默认 L1）')
    ap.add_argument('--dry-run', action='store_true', help='只打印偏移，不写文件')
    ap.add_argument('--offsets-out', help='输出 offsets JSON')
    args = ap.parse_args()

    points = json.load(open(args.points, encoding='utf-8'))
    missing = [n for n in LEVELS if n not in points]
    if missing:
        raise RuntimeError(f'points JSON 缺少层: {missing}')

    # 缓存每层源图柱网局部坐标；y0 只用于把柱网局部坐标换回世界坐标。
    ref = ifcopenshell.open(args.ifc[0])
    ref_st = storey_map(ref).get('B1')
    if ref_st is None:
        raise RuntimeError('参考 IFC 没有 B1 楼层')
    origin_x = abs_origin(ref_st)[0]
    grids = source_grid(args.ref_dxf, origin_x)
    y0s = column_band_origins(args.ref_dxf)
    settings = g.settings()
    settings.set('use-world-coords', True)

    cur = {}
    for name, st in storey_map(ref).items():
        if name not in points:
            continue
        ic = ifc_columns(ref, st, settings)
        if not ic:
            continue
        (dx, dy), n = best_offset(ic, grids[name])
        if n < 4:
            raise RuntimeError(f'{name}: 柱网匹配点不足 ({n})，不能按 IFC 对齐点换算')
        ox, oy, _ = abs_origin(st)
        tx = ox - origin_x - dx
        ty = oy - y0s[name] / 1000.0 - dy
        px, py = points[name]
        cur[name] = (px / 1000.0 + tx, py / 1000.0 + ty)
        print(f'{name}: 柱网匹配 {n}/{len(ic)}  t=({tx:.3f}, {ty:.3f})  '
              f'对齐点世界=({cur[name][0]:.3f}, {cur[name][1]:.3f})')

    if args.ref_level not in cur:
        raise RuntimeError(f'参考层 {args.ref_level} 不在 IFC 中')
    tx, ty = cur[args.ref_level]
    offsets = {name: (tx - x, ty - y) for name, (x, y) in cur.items()}

    print(f'\n参考层={args.ref_level}  目标=({tx:.3f}, {ty:.3f})')
    for name in LEVELS:
        if name not in cur:
            continue
        x, y = cur[name]
        dx, dy = offsets[name]
        print(f'{name}: 当前=({x:.3f}, {y:.3f})  dx={dx:+.3f}  dy={dy:+.3f}')

    if args.offsets_out:
        json.dump({k: [round(v[0], 6), round(v[1], 6)] for k, v in offsets.items()},
                  open(args.offsets_out, 'w', encoding='utf-8'), ensure_ascii=False, indent=2)

    if args.dry_run:
        return

    for path in args.ifc:
        m = ifcopenshell.open(path)
        n = apply_offsets(m, offsets)
        m.write(path)
        # 校验：重新读文件，用同样柱网匹配算对齐点残差
        m2 = ifcopenshell.open(path)
        residual = []
        s2 = g.settings(); s2.set('use-world-coords', True)
        for name, st in storey_map(m2).items():
            if name not in points:
                continue
            ic = ifc_columns(m2, st, s2)
            if not ic:
                continue
            (dx, dy), _ = best_offset(ic, grids[name])
            ox, oy, _ = abs_origin(st)
            wx = points[name][0] / 1000.0 + ox - origin_x - dx
            wy = points[name][1] / 1000.0 + oy - y0s[name] / 1000.0 - dy
            residual.append(math.hypot(wx - tx, wy - ty))
        if residual:
            print(f'{path}: 平移 {n} 层，残差 max={max(residual):.6f} m')
        else:
            print(f'{path}: 平移 {n} 层（无柱网，按同一 offsets 平移）')
    print('OK')


if __name__ == '__main__':
    main()
