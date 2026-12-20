#!/usr/bin/env python3
"""把 sprinkler-plans.json 里新增的 TCH 句柄回填到已有 IFC 喷淋产品。

sprinkler-plans.json 的每条记录已扩展为：
  heads: [x, y, name, handle, layer]
  pipes: [x1, y1, x2, y2, handle, layer]
本脚本不改几何，只按现有 IFC 喷淋构件位置/端点匹配，写 AT_BIM.DWGHandle/DWGLayer。
"""
import argparse, os, sys, math, json
import ifcopenshell
import ifcopenshell.geom as g
import ifcopenshell.util.placement as placement
import ifcopenshell.api.pset as pset_api

sys.path.insert(0, os.path.dirname(__file__))
import build_multidiscipline_ifc as B


def pset_get(prod, name):
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if rel.is_a('IfcRelDefinesByProperties'):
            pd = rel.RelatingPropertyDefinition
            if pd.is_a('IfcPropertySet') and pd.Name == name:
                return pd
    return None


def pset_vals(ps):
    out = {}
    for p in ps.HasProperties:
        v = getattr(p, 'NominalValue', None)
        if v is not None:
            out[p.Name] = str(v.wrappedValue)
    return out


def world_pts(prod):
    """返回产品几何的世界坐标顶点；仅用于匹配，按需计算。"""
    sh = None
    return sh


def transform_pt(M, p):
    return (M[0, 0] * p[0] + M[0, 1] * p[1] + M[0, 2] * p[2] + M[0, 3],
            M[1, 0] * p[0] + M[1, 1] * p[1] + M[1, 2] * p[2] + M[1, 3],
            M[2, 0] * p[0] + M[2, 1] * p[1] + M[2, 2] * p[2] + M[2, 3])


def backfill(path, arch, data, align_world):
    _, targets = B.floor_targets(arch)
    axw, ayw = align_world
    for t in targets.values():
        M = placement.get_local_placement(t['storey'].ObjectPlacement)
        t['align'] = (axw - float(M[0, 3]), ayw - float(M[1, 3]))

    model = ifcopenshell.open(path)
    prod_storey = {}
    for rel in model.by_type('IfcRelContainedInSpatialStructure'):
        st = rel.RelatingStructure.Name
        for p in rel.RelatedElements:
            prod_storey[p.id()] = st

    # 头：几何中心
    heads = []
    settings = g.settings()
    settings.set('use-world-coords', True)
    head_products = []
    for p in model.by_type('IfcFireSuppressionTerminal'):
        ps = pset_get(p, 'AT_BIM')
        if ps and pset_vals(ps).get('Category') == 'SprinklerHead':
            head_products.append(p)
    for sh in g.iterator(settings, model, include=head_products):
        p = sh.product
        v = sh.geometry.verts
        if not v:
            continue
        xs = [v[i] for i in range(0, len(v), 3)]
        ys = [v[i + 1] for i in range(0, len(v), 3)]
        heads.append((p, prod_storey.get(p.id()), ((min(xs) + max(xs)) / 2.0,
                                                    (min(ys) + max(ys)) / 2.0)))

    # 管道：SweptDiskSolid 中心线端点 + 产品 placement
    pipes = []
    for p in model.by_type('IfcPipeSegment'):
        ps = pset_get(p, 'AT_BIM')
        if not ps or pset_vals(ps).get('Category') != 'SprinklerPipe':
            continue
        pts = []
        try:
            items = p.Representation.Representations[0].Items
            for it in items:
                if it.is_a('IfcSweptDiskSolid'):
                    dx = it.Directrix
                    if dx.is_a('IfcPolyline'):
                        M = placement.get_local_placement(p.ObjectPlacement)
                        for cp in dx.Points:
                            pts.append(transform_pt(M, cp.Coordinates))
        except Exception:
            pts = []
        if pts:
            pipes.append((p, prod_storey.get(p.id()), pts[0], pts[-1]))

    plans = data.get('plans', data)
    n_head = n_pipe = 0
    head_miss = pipe_miss = 0
    head_orphan = pipe_orphan = 0
    for lv, pdata in plans.items():
        if lv not in targets:
            continue
        lv_heads = [h for h in heads if h[1] == lv]
        lv_pipes = [q for q in pipes if q[1] == lv]
        head_recs = []
        pipe_recs = []
        for col, cd in pdata.items():
            if not isinstance(cd, dict) or not cd.get('align'):
                continue
            align = tuple(cd['align'])
            def f(p, align=align):
                return (axw + (float(p[0]) - align[0]) * B.MM,
                        ayw + (float(p[1]) - align[1]) * B.MM)
            for h in cd.get('heads') or []:
                if len(h) < 4 or not h[3]:
                    head_miss += 1
                    continue
                wx, wy = f((float(h[0]), float(h[1])))
                head_recs.append((h, wx, wy))
            for seg in cd.get('pipes') or []:
                if len(seg) < 5 or not seg[4]:
                    pipe_miss += 1
                    continue
                w1 = f((float(seg[0]), float(seg[1])))
                w2 = f((float(seg[2]), float(seg[3])))
                pipe_recs.append((seg, w1, w2))

        # 一号一匹配（全局按距离排序）：重叠/重合的源图元各占一个产品，避免贪婪最近邻重复命中。
        edges = []
        for ri, (_, wx, wy) in enumerate(head_recs):
            for pi, (_, _, c) in enumerate(lv_heads):
                d = math.hypot(c[0] - wx, c[1] - wy)
                if d <= 0.25:
                    edges.append((d, ri, pi))
        edges.sort()
        used_r, used_p = set(), set()
        mh = 0
        for d, ri, pi in edges:
            if ri in used_r or pi in used_p:
                continue
            used_r.add(ri)
            used_p.add(pi)
            h = head_recs[ri][0]
            prod = lv_heads[pi][0]
            ps = pset_get(prod, 'AT_BIM')
            if ps:
                hlayer = h[4] if len(h) > 4 and h[4] else 'EQUIP_喷头'
                props = {
                    'DWGHandle': h[3],
                    'DWGLayer': hlayer,
                    'SourceLayer': hlayer,
                }
                if len(h) > 5 and h[5]:
                    props['DWGType'] = h[5]
                pset_api.edit_pset(model, pset=ps, properties=props)
                n_head += 1
                mh += 1
        head_miss += len(head_recs) - mh
        head_orphan += len(lv_heads) - mh

        edges = []
        for ri, (_, w1, w2) in enumerate(pipe_recs):
            for pi, (_, _, p1, p2) in enumerate(lv_pipes):
                d1 = (math.hypot(p1[0] - w1[0], p1[1] - w1[1]) +
                      math.hypot(p2[0] - w2[0], p2[1] - w2[1]))
                d2 = (math.hypot(p1[0] - w2[0], p1[1] - w2[1]) +
                      math.hypot(p2[0] - w1[0], p2[1] - w1[1]))
                d = min(d1, d2)
                if d <= 0.10:
                    edges.append((d, ri, pi))
        edges.sort()
        used_r, used_p = set(), set()
        mp = 0
        for d, ri, pi in edges:
            if ri in used_r or pi in used_p:
                continue
            used_r.add(ri)
            used_p.add(pi)
            seg = pipe_recs[ri][0]
            prod = lv_pipes[pi][0]
            ps = pset_get(prod, 'AT_BIM')
            if ps:
                slayer = seg[5] if len(seg) > 5 and seg[5] else 'PIPE-喷淋'
                props = {
                    'DWGHandle': seg[4],
                    'DWGLayer': slayer,
                    'SourceLayer': slayer,
                    'DWGType': seg[6] if len(seg) > 6 and seg[6] else 'TCH_PIPE',
                }
                pset_api.edit_pset(model, pset=ps, properties=props)
                n_pipe += 1
                mp += 1
        pipe_miss += len(pipe_recs) - mp
        pipe_orphan += len(lv_pipes) - mp

    model.write(path)
    print(f'{os.path.basename(path)}: heads={n_head}/{n_head+head_miss} '
          f'pipes={n_pipe}/{n_pipe+pipe_miss} '
          f'orphan_products={head_orphan + pipe_orphan} -> {path}', flush=True)
    return n_head, n_pipe


def main():
    ap = argparse.ArgumentParser()
    atlisp_home = os.environ.get('ATLISP_HOME', os.path.expanduser('~/atlisp'))
    ap.add_argument('--arch', default=os.path.join(atlisp_home, '3d-viewer', 'models', 'arch.ifc'))
    ap.add_argument('--sprinkler', default=os.path.join(os.path.dirname(__file__), '..', 'sprinkler-plans.json'))
    ap.add_argument('--align-world', nargs=2, type=float, default=(5144.6325973, -611.9572374))
    ap.add_argument('ifcs', nargs='+')
    args = ap.parse_args()
    data = json.load(open(args.sprinkler, encoding='utf-8'))
    for path in args.ifcs:
        backfill(path, args.arch, data, args.align_world)


if __name__ == '__main__':
    main()
