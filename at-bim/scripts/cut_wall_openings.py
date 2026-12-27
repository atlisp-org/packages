#!/usr/bin/env python3
"""在 IFC 墙实体几何上做真实布尔开洞（扣掉 IfcOpeningElement 实体）。

背景
----
天正 TCH/T3 导入与 `attach_tch_openings.py` 生成的墙/门窗模型里，每个洞口都有
`IfcOpeningElement` + `IfcRelVoidsElement` + `IfcRelFillsElement`，但墙的 Body
几何本身仍是完整拉伸体：门/窗盒（厚 = 墙厚 + 20mm）直接覆盖墙面，只有 T3 在
导入时按洞口断开的墙片天然留了缺口。部分查看器/下游工具只读墙实体几何，不做
`IfcRelVoidsElement` 扣减，于是出现门/窗与墙面重叠；旧 479 处和新增 279 处口径
一致。

本脚本直接修改墙 Body 几何（不动 IfcOpeningElement / 关系 / GlobalId）：
  1. 提取每面墙的平面足迹与 Z 范围（支持 `IfcExtrudedAreaSolid` 任意闭合轮廓，
     `IfcPolygonalFaceSet`/`IfcTriangulatedFaceSet` 棱柱网格，如 `W-Lx-SE45`）；
  2. 提取挂在该墙上的 `IfcOpeningElement` 洞口盒（经 placement 变换到墙局部坐标）；
  3. 以洞口 Z 边界为分带，在每带用 shapely 做平面多边形差集：
     墙足迹 − 该带内有效洞口盒 → 剩余多边形（可带内环，也支持被洞口切成多块）；
  4. 每个剩余多边形按该带 Z 范围重新拉伸为 `IfcExtrudedAreaSolid`，替换原墙
     Body 项；无重叠的墙/墙片原样保留（幂等：重复执行不会再次切割或膨胀）。
关系 `IfcRelVoidsElement` 仍保留（IFC 语义不变，双扣也只扣空区）；
门/窗/洞口对象本身不改，原有 GlobalId / expressID 保持不变。

用法
----
# 对模型副本/流水线产物执行（先备份再原子写入）
python3 scripts/cut_wall_openings.py \
  --ifc ../../3d-viewer/models/arch.ifc \
  --backup-dir /tmp/opencode/models-backup-cut-$(date +%Y%m%d)

# 只统计、不写文件
python3 scripts/cut_wall_openings.py --ifc model.ifc --dry-run

# 校验墙实体是否已全部开洞（未开洞时退出码 1）
python3 scripts/cut_wall_openings.py --ifc model.ifc --check

依赖：ifcopenshell, shapely, numpy。
"""
from __future__ import annotations

import argparse
import contextlib
import io
import json
import os
import shutil
import sys
import tempfile
from collections import defaultdict

import numpy as np
from shapely.affinity import affine_transform
from shapely.geometry import Polygon, box
from shapely.geometry.polygon import orient
from shapely.ops import unary_union

# ifcopenshell 在部分环境 import 时向 stdout 打一行 "_sqlite3" 提示；静默导入。
with contextlib.redirect_stdout(io.StringIO()):
    import ifcopenshell
    import ifcopenshell.util.placement as placement

Z_EPS = 1e-6
AREA_EPS = 1e-8
IDENTITY = np.eye(4)


def _matrix(entity):
    if entity is None:
        return IDENTITY
    return np.array(placement.get_axis2placement(entity), dtype=float)


def _placement_matrix(product):
    op = getattr(product, 'ObjectPlacement', None)
    if op is None:
        return IDENTITY
    return np.array(placement.get_local_placement(op), dtype=float)


def _clean(geom):
    if geom is None or geom.is_empty:
        return geom
    if not geom.is_valid:
        geom = geom.buffer(0)
    return geom


def iter_polygons(geom):
    """把 shapely 几何体拆成非空 Polygon 列表（忽略线/点）。"""
    if geom is None or geom.is_empty:
        return []
    if geom.geom_type == 'Polygon':
        return [geom] if geom.area > 0.0 else []
    if geom.geom_type in ('MultiPolygon', 'GeometryCollection'):
        out = []
        for g in geom.geoms:
            out.extend(iter_polygons(g))
        return out
    return []


def _curve_ring(curve):
    """读取闭合轮廓曲线的二维点表（不重复末点）；不支持返回 None。"""
    if curve is None:
        return None
    if curve.is_a('IfcPolyline'):
        pts = []
        for p in curve.Points or []:
            c = p.Coordinates
            if len(c) < 2:
                return None
            pts.append((float(c[0]), float(c[1])))
    elif curve.is_a('IfcIndexedPolyCurve'):
        pts = None
    else:
        return None
    if pts is None or len(pts) < 3:
        return None
    if len(pts) > 1 and abs(pts[0][0] - pts[-1][0]) < 1e-12 and \
            abs(pts[0][1] - pts[-1][1]) < 1e-12:
        pts = pts[:-1]
    return pts if len(pts) >= 3 else None


def profile_polygon(profile):
    """IfcProfileDef → shapely Polygon（支持任意闭合轮廓/带内环/矩形）。"""
    if profile is None:
        return None
    try:
        if profile.is_a('IfcRectangleProfileDef'):
            xd = float(profile.XDim)
            yd = float(profile.YDim)
            poly = box(-xd / 2.0, -yd / 2.0, xd / 2.0, yd / 2.0)
            pos = getattr(profile, 'Position', None)
            if pos is not None:
                loc = getattr(pos, 'Location', None)
                if loc is not None:
                    c = loc.Coordinates
                    poly = affine_transform(
                        poly, [1.0, 0.0, 0.0, 1.0,
                               float(c[0]), float(c[1])])
            return _clean(poly)
        if profile.is_a('IfcArbitraryClosedProfileDef'):
            outer = _curve_ring(profile.OuterCurve)
            if outer is None:
                return None
            holes = []
            if profile.is_a('IfcArbitraryProfileDefWithVoids'):
                for curve in profile.InnerCurves or []:
                    ring = _curve_ring(curve)
                    if ring:
                        holes.append(ring)
            return _clean(Polygon(outer, holes))
    except Exception:
        return None
    return None


def _pfs_region(item):
    """IfcPolygonalFaceSet / IfcTriangulatedFaceSet 棱柱网格 → (足迹, zmin, zmax)。"""
    coords = getattr(getattr(item, 'Coordinates', None), 'CoordList', None)
    if not coords:
        return None
    pn = getattr(item, 'PnIndex', None)
    faces_idx = []
    if item.is_a('IfcPolygonalFaceSet'):
        for face in item.Faces or []:
            faces_idx.append(list(face.CoordIndex))
    elif item.is_a('IfcTriangulatedFaceSet'):
        raw = item.CoordIndex or []
        if len(raw) % 3 != 0:
            return None
        faces_idx = [list(raw[i:i + 3]) for i in range(0, len(raw), 3)]
    else:
        return None
    polys = []
    zs = []
    for idx in faces_idx:
        try:
            if pn:
                idx = [pn[i - 1] for i in idx]
            pts = [coords[i - 1] for i in idx]
        except Exception:
            continue
        for p in pts:
            zs.append(float(p[2]))
        ring = [(float(p[0]), float(p[1])) for p in pts]
        if len(ring) < 3:
            continue
        try:
            pg = Polygon(ring)
        except Exception:
            continue
        if pg.area > 1e-12:
            polys.append(pg)
    if not polys or not zs:
        return None
    foot = _clean(unary_union(polys))
    if foot.is_empty or foot.area <= AREA_EPS:
        return None
    return foot, min(zs), max(zs)


def extract_item_region(item):
    """几何项 → (平面足迹, zmin, zmax)，仅支持竖向棱柱；否则返回 None。"""
    if item is None:
        return None
    if item.is_a('IfcExtrudedAreaSolid'):
        poly = profile_polygon(item.SweptArea)
        if poly is None or poly.is_empty:
            return None
        M = _matrix(getattr(item, 'Position', None))
        # 仅处理截面水平、Z 向拉伸的实体（墙/洞口均如此）。
        if (abs(M[0, 2]) > 1e-6 or abs(M[1, 2]) > 1e-6 or
                abs(M[2, 0]) > 1e-6 or abs(M[2, 1]) > 1e-6):
            return None
        poly = _clean(affine_transform(
            poly, [M[0, 0], M[0, 1], M[1, 0], M[1, 1], M[0, 3], M[1, 3]]))
        if poly.is_empty or poly.area <= AREA_EPS:
            return None
        direction = getattr(item, 'ExtrudedDirection', None)
        ratios = (direction.DirectionRatios if direction is not None
                  else (0.0, 0.0, 1.0))
        vec = np.array(ratios, dtype=float)
        norm = float(np.linalg.norm(vec))
        if norm < 1e-12:
            return None
        vec = vec / norm
        world_dir = M[:3, :3] @ vec
        if abs(world_dir[0]) > 1e-6 or abs(world_dir[1]) > 1e-6:
            return None
        depth = float(item.Depth)
        if depth <= 0.0:
            return None
        dz = float(world_dir[2])
        if abs(dz) < 1e-6:
            return None
        z_base = float(M[2, 3])
        z_end = z_base + depth * dz
        return poly, min(z_base, z_end), max(z_base, z_end)
    if item.is_a('IfcPolygonalFaceSet') or item.is_a('IfcTriangulatedFaceSet'):
        return _pfs_region(item)
    return None


def transform_region(region, M):
    """把 (足迹, zmin, zmax) 从局部坐标经仿射矩阵 M 变换到墙局部坐标。"""
    poly, z0, z1 = region
    # 只支持水平/绕 Z 旋转 + Z 平移的刚体变换（当前 IFC 墙/洞口均满足）。
    if (abs(M[0, 2]) > 1e-6 or abs(M[1, 2]) > 1e-6 or
            abs(M[2, 0]) > 1e-6 or abs(M[2, 1]) > 1e-6):
        return None
    poly2 = affine_transform(
        poly, [M[0, 0], M[0, 1], M[1, 0], M[1, 1], M[0, 3], M[1, 3]])
    za = M[2, 2] * z0 + M[2, 3]
    zb = M[2, 2] * z1 + M[2, 3]
    return _clean(poly2), min(float(za), float(zb)), max(float(za), float(zb))


def _body_reps(product):
    rep = getattr(product, 'Representation', None)
    if rep is None:
        return []
    reps = []
    for r in rep.Representations or []:
        ident = (r.RepresentationIdentifier or '').upper()
        if ident == 'BODY':
            reps.append(r)
    return reps


def collect_wall_openings(wall, voids_by_wall):
    """返回墙局部坐标系下的洞口区域列表：[(op_id, poly, z0, z1), ...]。"""
    M_wall = _placement_matrix(wall)
    try:
        M_wall_inv = np.linalg.inv(M_wall)
    except Exception:
        M_wall_inv = IDENTITY
    out = []
    for rel in voids_by_wall.get(wall.id(), []):
        op = getattr(rel, 'RelatedOpeningElement', None)
        if op is None:
            continue
        M_op = _placement_matrix(op)
        M_rel = M_wall_inv @ M_op
        for rep in _body_reps(op):
            for item in rep.Items or []:
                reg = extract_item_region(item)
                if reg is None:
                    continue
                reg2 = transform_region(reg, M_rel)
                if reg2 is None or reg2[0].is_empty or reg2[2] - reg2[1] <= Z_EPS:
                    continue
                out.append((op.id(), reg2[0], reg2[1], reg2[2]))
    return out


def subtract_region(poly, z0, z1, opening_regions):
    """墙片段区域减去洞口盒 → [(polygon, za, zb), ...]；无重叠返回 None。"""
    relevant = []
    for op_id, op_poly, oz0, oz1 in opening_regions:
        lo = max(z0, oz0)
        hi = min(z1, oz1)
        if hi - lo <= Z_EPS:
            continue
        if poly.intersection(op_poly).area <= AREA_EPS:
            continue
        relevant.append((lo, hi, op_poly))
    if not relevant:
        return None
    breaks = [z0, z1]
    for lo, hi, _ in relevant:
        breaks.extend((lo, hi))
    breaks.sort()
    uniq = []
    for z in breaks:
        if not uniq or abs(z - uniq[-1]) > Z_EPS:
            uniq.append(z)
    specs = []
    for za, zb in zip(uniq, uniq[1:]):
        if zb - za <= Z_EPS:
            continue
        active = [op_poly for lo, hi, op_poly in relevant
                  if lo <= za + Z_EPS and hi >= zb - Z_EPS]
        foot = poly
        if active:
            foot = _clean(poly.difference(unary_union(active)))
        for piece in iter_polygons(foot):
            if piece.area > AREA_EPS:
                specs.append((piece, float(za), float(zb)))
    return specs


def plan_wall(wall, voids_by_wall):
    """计算一面墙的开洞方案，不修改模型。

    返回 None（无洞口/无 Body）或 dict：
      reps: [(rep, [(item, specs_or_None), ...], changed), ...]
      changed, touched_ops, volume_before, volume_after,
      solids_before, solids_after, unsupported_items
    """
    if wall.id() not in voids_by_wall:
        return None
    reps = _body_reps(wall)
    if not reps:
        return {
            'reps': [], 'changed': False, 'touched_ops': set(),
            'volume_before': 0.0, 'volume_after': 0.0,
            'solids_before': 0, 'solids_after': 0,
            'unsupported_items': 0, 'missing_body': True,
        }
    opening_regions = collect_wall_openings(wall, voids_by_wall)
    rep_plans = []
    changed = False
    touched = set()
    vol_before = 0.0
    vol_after = 0.0
    solids_before = 0
    solids_after = 0
    unsupported = 0
    for rep in reps:
        entries = []
        rep_changed = False
        for item in rep.Items or []:
            solids_before += 1
            region = extract_item_region(item)
            if region is None:
                unsupported += 1
                entries.append((item, None))
                solids_after += 1
                continue
            poly, z0, z1 = region
            v_before = poly.area * (z1 - z0)
            vol_before += v_before
            specs = subtract_region(poly, z0, z1, opening_regions)
            if specs is None:
                entries.append((item, None))
                solids_after += 1
                vol_after += v_before
                continue
            # 记录实际发生重叠的洞口，便于报告。
            for op_id, op_poly, oz0, oz1 in opening_regions:
                if min(z1, oz1) - max(z0, oz0) > Z_EPS and \
                        poly.intersection(op_poly).area > AREA_EPS:
                    touched.add(op_id)
            entries.append((item, specs))
            rep_changed = True
            changed = True
            solids_after += len(specs)
            for piece, za, zb in specs:
                vol_after += piece.area * (zb - za)
        rep_plans.append((rep, entries, rep_changed))
    return {
        'reps': rep_plans, 'changed': changed, 'touched_ops': touched,
        'volume_before': vol_before, 'volume_after': vol_after,
        'solids_before': solids_before, 'solids_after': solids_after,
        'unsupported_items': unsupported, 'missing_body': False,
    }


def _make_polyline(model, pts):
    cart = [model.create_entity(
        'IfcCartesianPoint', (float(x), float(y))) for x, y in pts]
    return model.create_entity('IfcPolyline', cart + [cart[0]])


def _make_profile(model, name, poly):
    poly = orient(poly, sign=1.0)
    outer = [(x, y) for x, y in list(poly.exterior.coords)[:-1]]
    curve = _make_polyline(model, outer)
    holes = []
    for ring in poly.interiors:
        pts = [(x, y) for x, y in list(ring.coords)[:-1]]
        if len(pts) >= 3:
            holes.append(_make_polyline(model, pts))
    if holes:
        return model.create_entity(
            'IfcArbitraryProfileDefWithVoids',
            ProfileType='AREA', ProfileName=name,
            OuterCurve=curve, InnerCurves=holes)
    return model.create_entity(
        'IfcArbitraryClosedProfileDef',
        ProfileType='AREA', ProfileName=name, OuterCurve=curve)


def _make_solid(model, name, poly, za, zb):
    profile = _make_profile(model, name, poly)
    loc = model.create_entity(
        'IfcCartesianPoint', (0.0, 0.0, float(za)))
    pos = model.create_entity('IfcAxis2Placement3D', Location=loc)
    direction = model.create_entity('IfcDirection', (0.0, 0.0, 1.0))
    return model.create_entity(
        'IfcExtrudedAreaSolid', SweptArea=profile, Position=pos,
        ExtrudedDirection=direction, Depth=float(zb - za))


def apply_wall_plan(model, wall, plan):
    """把 plan_wall 方案写回模型；返回新增实体后的实体数变化（仅用于统计）。"""
    wall_name = wall.Name or getattr(wall, 'GlobalId', '') or 'WALL'
    for rep, entries, rep_changed in plan['reps']:
        if not rep_changed:
            continue
        new_items = []
        for item, specs in entries:
            if specs is None:
                new_items.append(item)
                continue
            for poly, za, zb in specs:
                new_items.append(_make_solid(model, wall_name, poly, za, zb))
        rep.Items = tuple(new_items)
        if all(i.is_a('IfcExtrudedAreaSolid') for i in new_items):
            rep.RepresentationType = 'SweptSolid'


def voids_mapping(model):
    out = defaultdict(list)
    for rel in model.by_type('IfcRelVoidsElement'):
        el = getattr(rel, 'RelatingBuildingElement', None)
        if el is None:
            continue
        out[el.id()].append(rel)
    return out


def process_file(path, dry_run=False, backup_dir=None, check=False,
                 logger=print):
    model = ifcopenshell.open(path)
    voids = voids_mapping(model)
    walls = list(model.by_type('IfcWall'))
    stats = {
        'ifc': path,
        'walls': len(walls),
        'walls_with_openings': 0,
        'walls_cut': 0,
        'walls_uncut': 0,
        'walls_unchanged': 0,
        'openings_overlapping': 0,
        'solids_before': 0,
        'solids_after': 0,
        'volume_before': 0.0,
        'volume_after': 0.0,
        'unsupported_items': 0,
        'missing_body': 0,
        'changed': False,
        'written': False,
    }
    plans = []
    touched = set()
    for wall in walls:
        if wall.id() not in voids:
            continue
        stats['walls_with_openings'] += 1
        plan = plan_wall(wall, voids)
        if plan is None:
            continue
        if plan.get('missing_body'):
            stats['missing_body'] += 1
            continue
        stats['solids_before'] += plan['solids_before']
        stats['volume_before'] += plan['volume_before']
        stats['volume_after'] += plan['volume_after']
        stats['unsupported_items'] += plan['unsupported_items']
        if plan['changed']:
            stats['walls_cut'] += 1
            stats['solids_after'] += plan['solids_after']
            touched.update(plan['touched_ops'])
            plans.append((wall, plan))
        else:
            stats['walls_unchanged'] += 1
            stats['solids_after'] += plan['solids_after']
    stats['openings_overlapping'] = len(touched)
    if check:
        stats['walls_uncut'] = stats['walls_cut']
        stats['walls_cut'] = 0
        stats['ok'] = stats['walls_uncut'] == 0
        return stats
    stats['changed'] = bool(plans)
    if dry_run or not plans:
        return stats
    for wall, plan in plans:
        apply_wall_plan(model, wall, plan)
    if backup_dir:
        os.makedirs(backup_dir, exist_ok=True)
        bak = os.path.join(backup_dir, os.path.basename(path))
        if not os.path.exists(bak):
            shutil.copy2(path, bak)
            logger(f'  备份 → {bak}')
    fd, tmp = tempfile.mkstemp(
        prefix='.cutwalls-', suffix='.ifc',
        dir=os.path.dirname(os.path.abspath(path)))
    os.close(fd)
    try:
        model.write(tmp)
        os.replace(tmp, path)
        stats['written'] = True
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)
    return stats


def main(argv=None):
    ap = argparse.ArgumentParser(
        description='在 IFC 墙实体几何上做真实布尔开洞（扣掉 IfcOpeningElement）')
    ap.add_argument('--ifc', nargs='+', required=True, help='IFC 文件路径')
    ap.add_argument('--backup-dir', help='写入前备份目录')
    ap.add_argument('--dry-run', action='store_true', help='只统计不写文件')
    ap.add_argument('--check', action='store_true',
                    help='校验墙实体是否已开洞（未开洞退出码 1）')
    ap.add_argument('--json', action='store_true', help='输出 JSON 摘要')
    args = ap.parse_args(argv)

    all_stats = []
    for path in args.ifc:
        if not args.json:
            print(f'→ {path}', flush=True)
        stats = process_file(path, dry_run=args.dry_run,
                             backup_dir=args.backup_dir, check=args.check)
        all_stats.append(stats)
        if not args.json:
            mode = 'check' if args.check else ('dry-run' if args.dry_run else 'cut')
            cut_label = (
                f'未开洞 {stats["walls_uncut"]}' if args.check
                else f'已切 {stats["walls_cut"]}')
            print(
                f'  [{mode}] 墙 {stats["walls"]}（带洞口 {stats["walls_with_openings"]}，'
                f'{cut_label}，未变 {stats["walls_unchanged"]}），重叠洞口 '
                f'{stats["openings_overlapping"]}，实体 '
                f'{stats["solids_before"]}→{stats["solids_after"]}，体积 '
                f'{stats["volume_before"]:.6f}→{stats["volume_after"]:.6f} m³'
                + ('，已写入' if stats['written'] else ''),
                flush=True)
            if stats['unsupported_items'] or stats['missing_body']:
                print(
                    f'  注意：不支持几何项 {stats["unsupported_items"]}'
                    f'，缺 Body 墙 {stats["missing_body"]}',
                    flush=True)
    if args.json:
        print(json.dumps(all_stats, ensure_ascii=False, indent=2))
    if args.check:
        return 0 if all(s.get('ok') for s in all_stats) else 1
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
