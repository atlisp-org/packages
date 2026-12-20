#!/usr/bin/env python3
"""按本层墙/柱外轮廓重建 IFC 楼地面（IfcSlab / .FLOOR.）。

背景
----
旧的做法是按 TCH_SPACE 的面积/周长反算轴对齐矩形，每个房间一块 IfcSlab。
TCH_SPACE 只有中心/面积/周长，没有房间多边形；房间一不规则，反算矩形就会
互相重叠、穿墙、甚至伸到建筑外，楼地面模型因此明显错误。

本脚本改为按建筑平面几何重建每层楼地面：
  1. 取模型中该层 IfcWall / IfcColumn 的世界坐标 2D 轮廓；
  2. 光栅化后用横/纵方向闭运算补齐外墙门窗洞口，填掉室内房间/井道，
     得到本层建筑外轮廓（保留室外凹口/退台，不是简单包围盒）；
  3. 若提供天正 DXF，自动识别与轮廓吻合的「建筑面积轮廓」多段线
     （广诚 B1/L1 图上的大轮廓），优先采用图上轮廓；
  4. 扣除真正的挑空/中庭洞口（广诚 L5「大厅上空」= 墙内皮围合矩形）；
  5. 生成板顶 = 楼层标高、向下厚 thickness 的 IfcSlab，写 Pset_AtBim
     （Source / Area / Thickness / ElementType=FLOOR / Level / ElementId）。

用法（广诚项目）
----------------
python3 scripts/rebuild_floor_slabs.py \
  --ifc ../../3d-viewer/models/arch.ifc \
        ../../3d-viewer/models/architecture.ifc \
        ../../3d-viewer/models/arch-mep.ifc \
  --outline-dxf /tmp/opencode/current_dwg/1-建筑_t3.dxf \
  --align-points arch-align-points.json \
  --backup-dir /tmp/opencode/models-backup-floor-$(date +%Y%m%d)

依赖：ifcopenshell, shapely, numpy, pillow, scipy, scikit-image, ezdxf。
"""
from __future__ import annotations

import argparse
import json
import math
import os
import shutil
import sys
import tempfile
from collections import defaultdict

import numpy as np
import ifcopenshell
import ifcopenshell.api.pset as pset_api
import ifcopenshell.api.root as root_api
import ifcopenshell.geom as geom
import ifcopenshell.guid
import ifcopenshell.util.placement as placement
import ifcopenshell.util.unit as unit
from ifcopenshell.util.representation import get_context
from PIL import Image, ImageDraw
from scipy.ndimage import maximum_filter1d, minimum_filter1d, binary_fill_holes
from shapely.geometry import Polygon, box
from shapely.ops import unary_union
from skimage.measure import find_contours

STOREYS = ['B1', 'L1', 'L2', 'L3', 'L4', 'L5', 'RF']

# 各层外墙闭合半径（m）：刚好跨过外墙门窗/幕墙缺口，同时不跨过建筑退台/外部空地。
CLOSE_RADIUS = {
    'B1': 1.0,
    'L1': 2.0,
    'L2': 2.0,
    'L3': 2.5,
    'L4': 2.5,
    'L5': 2.5,
    'RF': 1.5,
}
DEFAULT_CLOSE_RADIUS = 2.0

# 真实挑空洞口（世界坐标，模型单位 m）：L5「大厅上空」位于右翼西北角，
# 由 1-建筑.dwg 四周墙内皮围合：x=5212.41..5227.96，y=-600.25..-577.13，
# 内含烟道井，按整块洞口扣除（TCH 面积 356.1 m² + 烟道/墙体 3.4 m²）。
VOID_BOXES = {
    'L5': [(5212.41, -600.25, 5227.96, -577.13)],
}

GRID_RES = 0.02          # 光栅精度 20 mm
GRID_PAD = 12.0          # 光栅外扩，保证闭运算边界不受画布裁切
MIN_COMPONENT_AREA = {
    'RF': 5.0,           # 屋面层为 3 个独立的电梯机房/楼梯间，保留多块
}
DEFAULT_MIN_COMPONENT_AREA = 100.0


# ---------------------------------------------------------------- IFC 几何


def storey_of_products(model):
    """返回 product.id -> storey.Name（直接包含关系）。"""
    out = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        st = rel.RelatingStructure
        if not st.is_a('IfcBuildingStorey'):
            continue
        for obj in rel.RelatedElements or []:
            out[obj.id()] = st.Name
    return out


def extract_wall_column_polygons(model):
    """按楼层提取墙、柱的 2D 投影轮廓（世界坐标，m）。"""
    storey_of = storey_of_products(model)
    products = list(model.by_type('IfcWall')) + list(model.by_type('IfcColumn'))
    polys = defaultdict(list)
    settings = geom.settings()
    settings.set('use-world-coords', True)
    settings.set('weld-vertices', False)
    for shape in geom.iterator(settings, model, include=products):
        prod = shape.product
        lv = storey_of.get(prod.id())
        if lv not in STOREYS:
            continue
        verts = shape.geometry.verts
        faces = shape.geometry.faces
        tris = []
        for i in range(0, len(faces), 3):
            a, b, c = faces[i], faces[i + 1], faces[i + 2]
            p = [(verts[a * 3], verts[a * 3 + 1]),
                 (verts[b * 3], verts[b * 3 + 1]),
                 (verts[c * 3], verts[c * 3 + 1])]
            area2 = abs((p[1][0] - p[0][0]) * (p[2][1] - p[0][1])
                        - (p[2][0] - p[0][0]) * (p[1][1] - p[0][1]))
            if area2 > 1e-9:
                tris.append(Polygon(p))
        if tris:
            polys[lv].append(unary_union(tris))
    return polys


def raster_footprint(polys, radius, res=GRID_RES, pad=GRID_PAD, minarea=100.0,
                     keep_all=False, simplify_tol=0.10):
    """墙/柱轮廓光栅化 → 横纵闭运算 → 填洞 → 提取建筑外轮廓多边形。"""
    if not polys:
        return Polygon()
    merged = unary_union(polys)
    geoms = list(merged.geoms) if merged.geom_type == 'MultiPolygon' else [merged]
    geoms = [g for g in geoms if g.geom_type == 'Polygon' and not g.is_empty]
    if not geoms:
        return Polygon()
    xmin = min(g.bounds[0] for g in geoms) - pad
    ymin = min(g.bounds[1] for g in geoms) - pad
    xmax = max(g.bounds[2] for g in geoms) + pad
    ymax = max(g.bounds[3] for g in geoms) + pad
    w = int((xmax - xmin) / res) + 1
    h = int((ymax - ymin) / res) + 1
    img = Image.new('1', (w, h), 0)
    draw = ImageDraw.Draw(img)
    for g in geoms:
        pts = [((x - xmin) / res, (ymax - y) / res) for x, y in g.exterior.coords]
        draw.polygon(pts, fill=1)
    mask = np.array(img, dtype=bool)
    n = int(round(2 * radius / res)) | 1
    # 先横向闭运算补东西向窗洞/墙缝，再纵向闭运算补南北向缺口。
    m = maximum_filter1d(mask, size=n, axis=1, mode='constant', cval=0)
    m = minimum_filter1d(m, size=n, axis=1, mode='constant', cval=0)
    m = maximum_filter1d(m, size=n, axis=0, mode='constant', cval=0)
    m = minimum_filter1d(m, size=n, axis=0, mode='constant', cval=0)
    m = binary_fill_holes(m)

    contours = find_contours(m.astype(float), 0.5, fully_connected='low',
                             positive_orientation='low')
    parts = []
    for c in contours:
        pts = [(xmin + (col + 0.5) * res, ymax - (row + 0.5) * res)
               for row, col in c]
        if len(pts) < 4:
            continue
        p = Polygon(pts).buffer(0)
        if p.is_empty or p.area < minarea:
            continue
        if simplify_tol:
            p = p.simplify(simplify_tol, preserve_topology=True)
        if not p.is_empty and p.area >= minarea:
            parts.append(p)
    if not parts:
        return Polygon()
    if keep_all:
        return unary_union(parts)
    return max(parts, key=lambda p: p.area)


# ---------------------------------------------------------------- DXF 轮廓


def load_exact_outlines(dxf_path, align_points, align_world, raster_fps,
                        min_iou=0.85):
    """从 T3/TCH DXF 自动识别 B1/L1 等图上已有的建筑面积轮廓多段线。"""
    if not dxf_path or not os.path.exists(dxf_path) or not align_points:
        return {}
    import ezdxf
    doc = ezdxf.readfile(dxf_path)
    msp = doc.modelspace()
    ap = {k: v for k, v in align_points.items()
          if k in STOREYS and isinstance(v, (list, tuple)) and len(v) >= 2}
    tw_x, tw_y = align_world

    candidates = defaultdict(list)
    for e in msp:
        if e.dxftype() != 'LWPOLYLINE':
            continue
        try:
            layer = e.dxf.layer
        except Exception:
            continue
        if layer not in ('0', 'STAIR'):
            continue
        pts = [(float(p[0]), float(p[1])) for p in e.get_points('xy')]
        if len(pts) < 3:
            continue
        xs = [p[0] for p in pts]
        ys = [p[1] for p in pts]
        if min(xs) < 5100000 or max(xs) > 5300000:
            continue
        area = abs(sum(pts[i][0] * pts[(i + 1) % len(pts)][1]
                       - pts[(i + 1) % len(pts)][0] * pts[i][1]
                       for i in range(len(pts)))) / 2.0 / 1e6
        if area < 200:
            continue
        cy = sum(ys) / len(ys)
        lv = min(ap, key=lambda k: abs(ap[k][1] - cy))
        if abs(ap[lv][1] - cy) > 30000:
            continue
        candidates[lv].append((e.dxf.handle, layer, pts))

    chosen = {}
    for lv, cands in candidates.items():
        raster = raster_fps.get(lv)
        if raster is None or raster.is_empty:
            continue
        ax, ay = ap[lv]
        best = None
        for handle, layer, pts in cands:
            world = [(tw_x + (x - ax) / 1000.0, tw_y + (y - ay) / 1000.0)
                     for x, y in pts]
            poly = Polygon(world).buffer(0)
            if poly.is_empty:
                continue
            inter = poly.intersection(raster).area
            union = poly.union(raster).area
            iou = inter / union if union else 0.0
            if best is None or iou > best[0]:
                best = (iou, handle, layer, poly)
        if best and best[0] >= min_iou:
            iou, handle, layer, poly = best
            poly = poly.simplify(0.002, preserve_topology=True)
            chosen[lv] = poly
            print(f'  图上轮廓 {lv}: handle={handle} layer={layer} '
                  f'area={poly.area:.1f} m² IoU={iou:.4f}')
    return chosen


# ---------------------------------------------------------------- 轮廓修正


def apply_voids(footprints):
    for lv, boxes in VOID_BOXES.items():
        if lv not in footprints:
            continue
        fp = footprints[lv]
        for (x0, y0, x1, y1) in boxes:
            hole = box(x0, y0, x1, y1)
            if not fp.intersects(hole):
                continue
            fp = fp.difference(hole)
        footprints[lv] = fp
    return footprints


def build_footprints(model, args):
    print('  提取墙/柱几何…', flush=True)
    wc = extract_wall_column_polygons(model)
    raster_fps = {}
    for lv in STOREYS:
        r = args.close_radius.get(lv, DEFAULT_CLOSE_RADIUS)
        minarea = MIN_COMPONENT_AREA.get(lv, DEFAULT_MIN_COMPONENT_AREA)
        raster_fps[lv] = raster_footprint(
            wc.get(lv, []), r, res=args.res, pad=GRID_PAD, minarea=minarea,
            keep_all=(lv == 'RF'),
            simplify_tol=0.05 if lv == 'RF' else 0.10,
        )
    exact = {}
    if args.outline_dxf and args.align_points:
        align_points = json.load(open(args.align_points, encoding='utf-8'))
        exact = load_exact_outlines(
            args.outline_dxf, align_points, args.align_world, raster_fps,
            min_iou=args.outline_min_iou,
        )
    footprints = {}
    sources = {}
    for lv in STOREYS:
        if lv in exact and not exact[lv].is_empty:
            footprints[lv] = exact[lv]
            sources[lv] = 'BuildingOutline'
        else:
            footprints[lv] = raster_fps[lv]
            sources[lv] = 'WallColumnOutline'
    apply_voids(footprints)
    return footprints, sources


# ---------------------------------------------------------------- IFC 写入


def ifc_polyline(model, coords):
    pts = []
    for x, y in coords:
        pts.append(model.create_entity('IfcCartesianPoint',
                                       (round(float(x), 6), round(float(y), 6))))
    return model.create_entity('IfcPolyline', pts)


def local_xy(storey, matrix):
    inv = np.linalg.inv(matrix)

    def conv(x, y):
        p = inv @ np.array([x, y, 0.0, 1.0])
        return (float(p[0]), float(p[1]))
    return conv


def rebuild_ifc(path, footprints, sources, thickness_mm, backup_dir, dry_run):
    print(f'→ {path}', flush=True)
    model = ifcopenshell.open(path)
    scale = unit.calculate_unit_scale(model)
    if abs(scale - 1.0) > 1e-6:
        raise RuntimeError(f'{path}: 仅支持米制模型，当前 unit scale={scale}')

    storeys = {s.Name: s for s in model.by_type('IfcBuildingStorey')}
    missing = [lv for lv in STOREYS if lv not in storeys]
    if missing:
        raise RuntimeError(f'{path}: 缺少楼层 {missing}')

    # 删除旧的按房间矩形楼地面（及所属几何/PSet/包含关系引用）。
    old = [s for s in model.by_type('IfcSlab')
           if s.PredefinedType in (None, 'FLOOR')]
    if not dry_run:
        for s in old:
            root_api.remove_product(model, product=s)
    print(f'  删除旧 IfcSlab: {len(old)}', flush=True)

    owner = None
    owners = model.by_type('IfcOwnerHistory')
    if owners:
        owner = owners[0]
    ctx = get_context(model, 'Model', 'Body', 'MODEL_VIEW')
    if ctx is None:
        ctx = next((c for c in model.by_type('IfcGeometricRepresentationContext')
                    if c.ContextType == 'Model'), None)
    if ctx is None:
        raise RuntimeError(f'{path}: 找不到 Model/Body 几何上下文')

    contained_rel = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        if rel.RelatingStructure.is_a('IfcBuildingStorey'):
            contained_rel[rel.RelatingStructure.id()] = rel

    thickness_m = thickness_mm / 1000.0
    created = []
    for lv in STOREYS:
        st = storeys[lv]
        fp = footprints[lv]
        if fp is None or fp.is_empty:
            print(f'  {lv}: 空轮廓，跳过')
            continue
        parts = list(fp.geoms) if fp.geom_type == 'MultiPolygon' else [fp]
        parts = [p for p in parts if p.geom_type == 'Polygon' and p.area > 0.1]
        if lv != 'RF':
            parts = [max(parts, key=lambda p: p.area)] if parts else []
        parts.sort(key=lambda p: (-p.area, p.bounds[0]))
        matrix = placement.get_local_placement(st.ObjectPlacement)
        conv = local_xy(st, matrix)
        for idx, part in enumerate(parts, 1):
            suffix = '' if len(parts) == 1 else f'-{idx:02d}'
            name = f'FL-{lv}{suffix}'
            if dry_run:
                print(f'  {lv}: {name} area={part.area:.2f} m² '
                      f'holes={len(part.interiors)}')
                continue
            outer_world = list(part.exterior.coords)
            if outer_world[0] == outer_world[-1]:
                outer_world = outer_world[:-1]
            outer_local = [conv(x, y) for x, y in outer_world]
            outer_local.append(outer_local[0])
            outer_curve = ifc_polyline(model, outer_local)
            if part.interiors:
                inner_curves = []
                for ring in part.interiors:
                    hw = list(ring.coords)
                    if hw[0] == hw[-1]:
                        hw = hw[:-1]
                    hl = [conv(x, y) for x, y in hw]
                    hl.append(hl[0])
                    inner_curves.append(ifc_polyline(model, hl))
                profile = model.create_entity(
                    'IfcArbitraryProfileDefWithVoids', ProfileType='AREA',
                    OuterCurve=outer_curve, InnerCurves=inner_curves)
            else:
                profile = model.create_entity(
                    'IfcArbitraryClosedProfileDef', ProfileType='AREA',
                    OuterCurve=outer_curve)
            origin = model.create_entity('IfcCartesianPoint', (0.0, 0.0, 0.0))
            position = model.create_entity('IfcAxis2Placement3D', Location=origin)
            direction = model.create_entity('IfcDirection', (0.0, 0.0, -1.0))
            extrusion = model.create_entity(
                'IfcExtrudedAreaSolid', SweptArea=profile, Position=position,
                ExtrudedDirection=direction, Depth=thickness_m)
            shape_rep = model.create_entity(
                'IfcShapeRepresentation', ContextOfItems=ctx,
                RepresentationIdentifier='Body', RepresentationType='SweptSolid',
                Items=[extrusion])
            prod_shape = model.create_entity(
                'IfcProductDefinitionShape', Representations=[shape_rep])
            slab_placement = model.create_entity(
                'IfcLocalPlacement',
                PlacementRelTo=st.ObjectPlacement,
                RelativePlacement=model.create_entity(
                    'IfcAxis2Placement3D',
                    Location=model.create_entity('IfcCartesianPoint',
                                                 (0.0, 0.0, 0.0))))
            slab = model.create_entity(
                'IfcSlab',
                GlobalId=ifcopenshell.guid.new(),
                OwnerHistory=owner,
                Name=name,
                Description='楼地面（按本层墙/柱外轮廓与洞口重建）',
                ObjectPlacement=slab_placement,
                Representation=prod_shape,
                Tag=name,
                PredefinedType='FLOOR')
            rel = contained_rel.get(st.id())
            if rel is None:
                rel = model.create_entity(
                    'IfcRelContainedInSpatialStructure',
                    GlobalId=ifcopenshell.guid.new(),
                    OwnerHistory=owner,
                    RelatingStructure=st,
                    RelatedElements=[slab])
                contained_rel[st.id()] = rel
            else:
                rel.RelatedElements = tuple(rel.RelatedElements or ()) + (slab,)
            pset = pset_api.add_pset(model, product=slab, name='Pset_AtBim')
            pset_api.edit_pset(
                model, pset=pset,
                properties={
                    'Source': sources.get(lv, 'WallColumnOutline'),
                    'ElementType': 'FLOOR',
                    'Category': '楼地面',
                    'Level': lv,
                    'ElementId': name,
                    'Area': round(part.area, 3),
                    'Thickness': float(thickness_mm),
                })
            created.append((lv, name, part.area, len(part.interiors)))
            print(f'  {lv}: {name} area={part.area:.2f} m² '
                  f'holes={len(part.interiors)}', flush=True)

    if dry_run:
        return created

    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    if backup_dir:
        os.makedirs(backup_dir, exist_ok=True)
        bak = os.path.join(backup_dir, os.path.basename(path))
        if not os.path.exists(bak):
            shutil.copy2(path, bak)
            print(f'  备份 → {bak}', flush=True)
    fd, tmp = tempfile.mkstemp(prefix='.floor-', suffix='.ifc',
                               dir=os.path.dirname(os.path.abspath(path)))
    os.close(fd)
    try:
        model.write(tmp)
        os.replace(tmp, path)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)
    print(f'  已写入 {path}（新 IfcSlab {len(created)} 块）', flush=True)
    return created


def main(argv=None):
    ap = argparse.ArgumentParser(description='按墙/柱外轮廓重建 IFC 楼地面')
    ap.add_argument('--ifc', nargs='+', required=True, help='待更新的 IFC 文件')
    ap.add_argument('--outline-dxf', help='天正 T3/TCH DXF（可选：识别图上建筑轮廓）')
    ap.add_argument('--align-points', help='arch-align-points.json（与 outline-dxf 配套）')
    ap.add_argument('--align-world', nargs=2, type=float,
                    default=(5144.6325973, -611.9572374),
                    help='图上对齐点在 IFC 世界坐标中的位置（m）')
    ap.add_argument('--outline-min-iou', type=float, default=0.85,
                    help='图上轮廓与墙柱轮廓的最小 IoU（默认 0.85）')
    ap.add_argument('--thickness-mm', type=float, default=50.0)
    ap.add_argument('--res', type=float, default=GRID_RES,
                    help='光栅精度 m（默认 0.02）')
    ap.add_argument('--close-radius', default='',
                    help='覆盖闭合半径，如 "L2=2.0,L3=2.5"')
    ap.add_argument('--backup-dir', help='原 IFC 备份目录')
    ap.add_argument('--dry-run', action='store_true')
    args = ap.parse_args(argv)
    if args.outline_dxf and not args.align_points:
        ap.error('--outline-dxf 需要同时给 --align-points')

    override_text = args.__dict__.pop('close_radius', '')
    args.close_radius = dict(CLOSE_RADIUS)
    if override_text:
        for item in override_text.split(','):
            if '=' in item:
                k, v = item.split('=', 1)
                args.close_radius[k.strip()] = float(v)

    print('[1/2] 从首个 IFC 计算楼层轮廓…', flush=True)
    base_model = ifcopenshell.open(args.ifc[0])
    footprints, sources = build_footprints(base_model, args)
    print('\n楼层轮廓:')
    for lv in STOREYS:
        fp = footprints[lv]
        n = len(fp.geoms) if fp.geom_type == 'MultiPolygon' else 1
        holes = (sum(len(g.interiors) for g in fp.geoms)
                 if fp.geom_type == 'MultiPolygon'
                 else len(fp.interiors) if fp.geom_type == 'Polygon' else 0)
        print(f'  {lv}: {sources[lv]} area={fp.area:.2f} m² '
              f'parts={n} holes={holes} type={fp.geom_type}')
    print('\n[2/2] 写入 IFC…', flush=True)
    for path in args.ifc:
        rebuild_ifc(path, footprints, sources, args.thickness_mm,
                    args.backup_dir, args.dry_run)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
