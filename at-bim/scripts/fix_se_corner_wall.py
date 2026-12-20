#!/usr/bin/env python3
"""修正 1 层及以上东南角墙：把直角封口墙替换为 45° 斜墙。

从 arch.ifc 的墙体几何识别 L1-L5 东南角 (x≈5228..5234, y≈-612..-607)
的直角南墙和已有的短斜墙，替换成一根 350 厚 45° 斜墙，并保持原墙高度。
用法:
  python3 scripts/fix_se_corner_wall.py ../3d-viewer/models/arch.ifc ...
"""
import os
import sys

sys.path.insert(0, os.path.dirname(__file__))
import build_multidiscipline_ifc as B
import ifcopenshell
import ifcopenshell.api.root as root
import ifcopenshell.geom as geom
import ifcopenshell.util.placement as placement
from ifcopenshell.util.representation import get_context


LEVELS = ('L1', 'L2', 'L3', 'L4', 'L5')


def wall_bbox(model, settings, prod):
    sh = None
    for x in geom.iterator(settings, model, include=[prod]):
        sh = x
        break
    if not sh:
        return None
    v = sh.geometry.verts
    xs = v[0::3]; ys = v[1::3]; zs = v[2::3]
    return (min(xs), min(ys), max(xs), max(ys), min(zs), max(zs))


def is_corner_horizontal(bb):
    if not bb:
        return False
    x0, y0, x1, y1, z0, z1 = bb
    return (5228.0 <= x0 <= 5228.6 and 5233.2 <= x1 <= 5233.8
            and -612.5 <= y0 <= -611.8 and -612.4 <= y1 <= -611.8)


def is_short_diagonal(bb):
    if not bb:
        return False
    x0, y0, x1, y1, z0, z1 = bb
    return (5228.0 <= x0 <= 5228.5 and 5229.4 <= x1 <= 5230.0
            and -612.5 <= y0 <= -611.8 and -611.0 <= y1 <= -610.5)


def fix_file(path):
    model = ifcopenshell.open(path)
    settings = geom.settings()
    settings.set('use-world-coords', True)
    storeys = {s.Name: s for s in model.by_type('IfcBuildingStorey')}
    ctx = get_context(model, 'Model', 'Body', 'MODEL_VIEW') or get_context(model, 'Model')
    removed = 0; added = 0
    for lv in LEVELS:
        st = storeys.get(lv)
        if not st:
            continue
        rels = [r for r in model.by_type('IfcRelContainedInSpatialStructure')
                if r.RelatingStructure == st]
        walls = [p for r in rels for p in r.RelatedElements if p.is_a('IfcWall')]
        hwall = None; hbb = None; short = []
        for p in walls:
            bb = wall_bbox(model, settings, p)
            if is_corner_horizontal(bb):
                hwall = p; hbb = bb
            elif is_short_diagonal(bb):
                short.append(p)
        if not hwall:
            print(f'{path} {lv}: corner horizontal wall not found, skip', flush=True)
            continue
        x0, y0, x1, y1, zmin, zmax = hbb
        # 3228..: use existing corner endpoints: west end of horizontal wall ->
        # bottom of east vertical wall (x≈5233.5, y≈-606.85)
        p1 = (x0, (y0 + y1) / 2.0)
        p2 = (5233.535, -606.85)
        thick = 0.35
        h = zmax - zmin
        # add_product 的坐标相对 storey placement；换算成局部坐标
        M = placement.get_local_placement(st.ObjectPlacement)
        ox, oy, oz = float(M[0, 3]), float(M[1, 3]), float(M[2, 3])
        zmid = (zmin + zmax) / 2.0 - oz
        verts, faces = [], []
        B.mesh_box(verts, faces, (p1[0] - ox, p1[1] - oy, zmid),
                   (p2[0] - ox, p2[1] - oy, zmid), thick, h)
        verts, faces = B.dedupe_mesh(verts, faces)
        length = ((p2[0] - p1[0]) ** 2 + (p2[1] - p1[1]) ** 2) ** 0.5
        for p in [hwall] + short:
            root.remove_product(model, p)
            removed += 1
        pset = {
            'ElementId': f'W-{lv}-SE45', 'ElementType': 'WALL-350',
            'Level': lv, 'Source': 'SE45Corner', 'CornerAngle': 45.0,
            'Length': length * 1000.0, 'Volume': length * thick * h,
            'Area': length * thick,
            'DesignNote': '1F and above southeast corner wall 45deg',
        }
        B.add_product(model, st, ctx, 'IfcWall', f'W-{lv}-SE45',
                      verts, faces, pset, material='Concrete')
        added += 1
        print(f'{path} {lv}: replaced corner wall with 45deg '
              f'({length:.2f}m, z={zmin:.2f}..{zmax:.2f})', flush=True)
    model.write(path)
    print(f'{path}: removed={removed} added={added}', flush=True)


def main():
    if len(sys.argv) < 2:
        raise SystemExit('usage: fix_se_corner_wall.py <ifc> [...]')
    for path in sys.argv[1:]:
        fix_file(path)


if __name__ == '__main__':
    main()
