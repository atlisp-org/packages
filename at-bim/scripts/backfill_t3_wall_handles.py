#!/usr/bin/env python3
"""把现有 IFC 的 T3 双线墙匹配回源 T3 DXF 的 LINE 句柄（1-建筑_t3.dwg）。

匹配方式：按楼层对齐点把 T3 源 LINE 变换到 IFC 世界坐标，再用墙几何包围盒
内的同向墙线匹配；一个 IFC 墙可能合并了多段 T3 线，DWGHandles 记录全部句柄。
"""
import argparse, json, math, collections, os
import ifcopenshell
import ifcopenshell.geom as g
import ifcopenshell.api.pset as pset_api
import ezdxf

TARGET = (5144.6325973, -611.9572374)
BANDS = [('B1', -612032, -564869), ('L1', -545768, -508607),
         ('L2', -486368, -451056), ('L3', -428606, -391656),
         ('L4', -369206, -332256), ('L5', -309806, -272893),
         ('RF', -232878, -219816)]


def get_pset(prod):
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if rel.is_a('IfcRelDefinesByProperties'):
            pd = rel.RelatingPropertyDefinition
            if pd.is_a('IfcPropertySet'):
                for p in pd.HasProperties:
                    if p.Name == 'Source' and p.NominalValue and str(p.NominalValue.wrappedValue) == 'T3':
                        return pd
    return None


def source_lines(path, apoints):
    doc = ezdxf.readfile(path)
    msp = doc.modelspace()
    src = collections.defaultdict(list)
    for e in msp:
        try:
            lay = e.dxf.layer
        except Exception:
            continue
        if lay not in ('WALL', 'PUB_WALL', 'DOOR_FIRE', 'CURTWALL') or e.dxftype() != 'LINE':
            continue
        p1 = e.dxf.start; p2 = e.dxf.end
        if min(p1.x, p2.x) < 5100000:
            continue
        ym = (p1.y + p2.y) / 2.0
        lv = None
        for name, a, b in BANDS:
            if a <= ym <= b:
                lv = name
                break
        if not lv:
            continue
        ax, ay = apoints[lv]
        wx1 = TARGET[0] + (p1.x - ax) / 1000.0
        wy1 = TARGET[1] + (p1.y - ay) / 1000.0
        wx2 = TARGET[0] + (p2.x - ax) / 1000.0
        wy2 = TARGET[1] + (p2.y - ay) / 1000.0
        src[lv].append(dict(h=e.dxf.handle, lay=lay, x1=wx1, y1=wy1, x2=wx2, y2=wy2,
                            horiz=abs(wx2 - wx1) >= abs(wy2 - wy1),
                            midx=(wx1 + wx2) / 2.0, midy=(wy1 + wy2) / 2.0,
                            length=math.hypot(wx2 - wx1, wy2 - wy1)))
    return src


def run(path, src):
    model = ifcopenshell.open(path)
    prod_storey = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        st = rel.RelatingStructure.Name
        for p in rel.RelatedElements:
            prod_storey[p.id()] = st
    t3 = []
    for e in model.by_type('IfcWall'):
        if get_pset(e) is not None:
            t3.append(e)
    settings = g.settings(); settings.set('use-world-coords', True)
    walls = []
    for sh in g.iterator(settings, model, include=t3):
        p = sh.product; v = sh.geometry.verts
        if not v:
            continue
        xs = [v[i] for i in range(0, len(v), 3)]
        ys = [v[i + 1] for i in range(0, len(v), 3)]
        walls.append(dict(p=p, lv=prod_storey.get(p.id()),
                          x0=min(xs), x1=max(xs), y0=min(ys), y1=max(ys),
                          horiz=(max(xs) - min(xs)) >= (max(ys) - min(ys))))
    n = 0
    handled = 0
    edge_tol = 0.05
    layer_order = {'WALL': 0, 'PUB_WALL': 1, 'DOOR_FIRE': 2, 'CURTWALL': 3}
    for w in walls:
        cand = src.get(w['lv'], [])
        hs = []
        for l in cand:
            if l['horiz']:
                perp = min(abs(l['midy'] - w['y0']), abs(l['midy'] - w['y1']))
                if perp > edge_tol:
                    continue
                wl = w['x1'] - w['x0']
                ov = (min(w['x1'], max(l['x1'], l['x2'])) -
                      max(w['x0'], min(l['x1'], l['x2'])))
            else:
                perp = min(abs(l['midx'] - w['x0']), abs(l['midx'] - w['x1']))
                if perp > edge_tol:
                    continue
                wl = w['y1'] - w['y0']
                ov = (min(w['y1'], max(l['y1'], l['y2'])) -
                      max(w['y0'], min(l['y1'], l['y2'])))
            if ov < 0.5 * min(l['length'], wl) - 0.03:
                continue
            hs.append(l)
        if not hs:
            continue
        cx, cy = (w['x0'] + w['x1']) / 2.0, (w['y0'] + w['y1']) / 2.0
        hs.sort(key=lambda l: (layer_order.get(l['lay'], 9),
                               math.hypot(l['midx'] - cx, l['midy'] - cy), l['h']))
        handles = []
        for l in hs:
            if l['h'] not in handles:
                handles.append(l['h'])
        ps = get_pset(w['p'])
        props = {
            'DWGFile': '1-建筑_t3.dwg',
            'DWGHandle': handles[0],
            'DWGHandles': ','.join(handles),
            'DWGLayer': hs[0]['lay'],
            'DWGType': 'T3_WALL_LINE',
            'Source': 'T3',
        }
        if ps is None:
            ps = pset_api.add_pset(model, product=w['p'], name='Pset_AtBim')
        pset_api.edit_pset(model, pset=ps, properties=props)
        n += 1
        handled += len(handles)
    model.write(path)
    print(f'{os.path.basename(path)}: T3 walls={len(walls)} matched={n}/{len(walls)} source_handles={handled}', flush=True)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--t3-dxf', required=True)
    ap.add_argument('--align-points', required=True)
    ap.add_argument('--world', nargs=2, type=float, default=TARGET)
    ap.add_argument('ifcs', nargs='+')
    args = ap.parse_args()
    apoints = json.load(open(args.align_points, encoding='utf-8'))
    src = source_lines(args.t3_dxf, apoints)
    for p in args.ifcs:
        run(p, src)


if __name__ == '__main__':
    main()
