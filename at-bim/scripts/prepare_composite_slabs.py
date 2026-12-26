#!/usr/bin/env python3
"""从 4# 叠合板施工图 DXF/JSON 生成可导入 at-bim 的叠合板面板数据。

子流程：
  DXF（可选抽取）→ 面板 PKPM-叠合板 / 构件编号 / COLU
  → 按楼层带分组
  → 用柱心匹配结构 IFC 对应楼层柱网得到平移
  → 输出模型坐标下的叠合板面板 JSON

用法：
  python3 prepare_composite_slabs.py --rules scripts/4-arch-rules.json \
      --structure-ifc /tmp/opencode/4-noz-final.ifc
"""
import argparse, json, math, sys
from collections import defaultdict
from pathlib import Path


def extract_dxf(dxf_path, panels_json, cols_json):
    import ezdxf
    print('[slab] 扫描叠合板 DXF:', dxf_path)
    doc = ezdxf.readfile(dxf_path)
    msp = doc.modelspace()
    polys, labels, cols = [], [], []
    for e in msp:
        try:
            lay, ty = e.dxf.layer, e.dxftype()
            if lay == 'PKPM-叠合板' and ty == 'LWPOLYLINE':
                pts = [[round(p[0], 1), round(p[1], 1)] for p in e.get_points('xy')]
                polys.append({'pts': pts, 'closed': e.closed})
            elif lay == '构件编号 @ 1' and ty == 'TEXT':
                p = e.dxf.insert
                labels.append([e.dxf.text, round(p.x, 1), round(p.y, 1)])
            elif lay == 'COLU':
                if ty == 'LWPOLYLINE':
                    pts = [(p[0], p[1]) for p in e.get_points('xy')]
                    xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
                    cols.append([round((min(xs) + max(xs)) / 2, 1),
                                 round((min(ys) + max(ys)) / 2, 1),
                                 round(max(xs) - min(xs), 1), round(max(ys) - min(ys), 1)])
                elif ty == 'LINE':
                    a = e.dxf.start; b = e.dxf.end
                    cols.append([round((a.x + b.x) / 2, 1), round((a.y + b.y) / 2, 1),
                                 round(abs(b.x - a.x), 1), round(abs(b.y - a.y), 1)])
        except Exception:
            pass
    json.dump({'polys': polys, 'labels': labels}, open(panels_json, 'w', encoding='utf-8'),
              ensure_ascii=False)
    json.dump({'cols': cols}, open(cols_json, 'w', encoding='utf-8'))
    print('[slab] 抽取面板', len(polys), '标签', len(labels), '柱', len(cols))


def structure_columns(ifc_path):
    import ifcopenshell
    import ifcopenshell.geom
    m = ifcopenshell.open(str(ifc_path))
    levels = {s.Name: float(s.Elevation or 0.0) for s in m.by_type('IfcBuildingStorey')}
    s = ifcopenshell.geom.settings(); s.set(s.USE_WORLD_COORDS, True)
    it = ifcopenshell.geom.iterator(s, m)
    cols = defaultdict(list)
    if it.initialize():
        while True:
            sh = it.get(); e = sh.product; v = sh.geometry.verts
            if e.is_a('IfcColumn') and e.ContainedInStructure:
                st = e.ContainedInStructure[0].RelatingStructure.Name
                x = round((min(v[0::3]) + max(v[0::3])) / 2 * 1000.0, 1)
                y = round((min(v[1::3]) + max(v[1::3])) / 2 * 1000.0, 1)
                cols[st].append((x, y))
            if not it.next():
                break
    for k in cols:
        cols[k] = sorted(set(cols[k]))
    return levels, cols


def cluster_points(points):
    out = []
    for x, y in points:
        hit = None
        for c in out:
            if math.hypot(x - c[0], y - c[1]) < 150.0:
                hit = c; break
        if hit is None:
            out.append([x, y])
    return [(x, y) for x, y in out]


def match_shift(src, dst):
    """返回 (dx,dy,matched,avg_err)；平移使 src+shift 匹配 dst。"""
    if not src or not dst:
        return 0.0, 0.0, 0, 1e9
    best = None
    for qx, qy in dst[:12]:
        for px, py in src[:12]:
            dx, dy = qx - px, qy - py
            ds = [min(math.hypot(px + dx - rx, py + dy - ry) for rx, ry in dst)
                  for px, py in src]
            matched = sum(1 for d in ds if d < 10.0)
            score = (-matched, sum(ds) / len(ds))
            if best is None or score < best[0]:
                best = (score, dx, dy)
    (negm, err), dx, dy = best
    return dx, dy, -negm, err


def point_in_poly(pt, pts):
    x, y = pt; inside = False; n = len(pts); j = n - 1
    for i in range(n):
        xi, yi = pts[i]; xj, yj = pts[j]
        if ((yi > y) != (yj > y)) and (x < (xj - xi) * (y - yi) / (yj - yi) + xi):
            inside = not inside
        j = i
    return inside


def polygon_area(pts):
    s = 0.0
    for a, b in zip(pts, pts[1:] + pts[:1]):
        s += a[0] * b[1] - b[0] * a[1]
    return abs(s) / 2.0 / 1e6


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--rules', default=str(Path(__file__).resolve().parent / '4-arch-rules.json'))
    ap.add_argument('--structure-ifc', required=False)
    ap.add_argument('--dxf', default=None)
    ap.add_argument('--panels-json', default=None)
    ap.add_argument('--columns-json', default=None)
    ap.add_argument('--out', default=None)
    args = ap.parse_args()
    rules = json.load(open(args.rules, encoding='utf-8'))
    sr = rules['slab_rules_plans']
    panels_json = Path(args.panels_json or sr['raw_panels_json'])
    cols_json = Path(args.columns_json or sr['raw_columns_json'])
    out_path = Path(args.out or sr['output_json'])
    if args.dxf or not panels_json.exists() or not cols_json.exists():
        if not args.dxf:
            raise SystemExit('缺少叠合板原始 JSON，且未提供 --dxf')
        extract_dxf(args.dxf, panels_json, cols_json)
    struct_ifc = args.structure_ifc or rules['slab_rules_plans'].get('structure_ifc')
    if not struct_ifc:
        raise SystemExit('需要 --structure-ifc 用于柱网对齐')
    levels, scols = structure_columns(struct_ifc)
    panels = json.load(open(panels_json, encoding='utf-8'))
    cols = json.load(open(cols_json, encoding='utf-8'))['cols']
    polys, labels = panels['polys'], panels['labels']
    out = {'format': 'at-bim-composite-slabs-v1',
           'precast_thickness_mm': sr.get('precast_thickness_mm', 60.0),
           'topping_thickness_mm': sr.get('topping_thickness_mm', 70.0),
           'total_thickness_mm': sr.get('total_thickness_mm', 130.0),
           'storeys': {}, 'bands': []}
    for band in sr['bands']:
        if not band.get('enabled', True):
            print('[slab] 跳过', band['id'], '->', band['target_level'])
            continue
        ya, yb = band['y_range']
        band_cols = cluster_points([(x, y) for x, y, w, h in cols if ya <= y <= yb])
        align_cols = scols.get(band['align_level'], [])
        dx, dy, matched, err = match_shift(band_cols, align_cols)
        print(f"[slab] {band['id']} -> {band['target_level']} align={band['align_level']} "
              f"cols={len(band_cols)} matched={matched} shift=({dx:.1f},{dy:.1f}) err={err:.1f}")
        items = []
        for poly in polys:
            pts0 = poly['pts']
            cy = sum(p[1] for p in pts0) / len(pts0)
            if not (ya <= cy <= yb):
                continue
            pts = [(round(p[0] + dx, 1), round(p[1] + dy, 1)) for p in pts0]
            if len(pts) >= 2 and pts[0] == pts[-1]:
                pts = pts[:-1]
            if len(pts) < 3:
                continue
            cx = sum(p[0] for p in pts) / len(pts); cy2 = sum(p[1] for p in pts) / len(pts)
            best = None
            for txt, lx, ly in labels:
                if not (ya <= ly <= yb):
                    continue
                p = (lx + dx, ly + dy)
                inside = point_in_poly(p, pts)
                d = math.hypot(p[0] - cx, p[1] - cy2)
                score = (0 if inside else 1, d)
                if best is None or score < best[0]:
                    best = (score, txt)
            pid = best[1] if best else f"PANEL-{len(items)+1}"
            area = polygon_area(pts)
            items.append({'id': pid, 'band': band['id'], 'pts': pts,
                          'area_m2': round(area, 3)})
        out['storeys'].setdefault(band['target_level'], []).extend(items)
        out['bands'].append({'id': band['id'], 'target_level': band['target_level'],
                             'align_level': band['align_level'], 'count': len(items),
                             'matched_columns': matched, 'shift_mm': [dx, dy]})
        print('   ', band['id'], '面板', len(items))
    elev_over = sr.get('level_elev_mm', {})
    for lv, items in out['storeys'].items():
        elev_mm = elev_over.get(lv)
        if elev_mm is None:
            elev_mm = levels.get(lv, 0.0) * 1000.0
        out.setdefault('levels', {})[lv] = {'count': len(items),
            'elev_mm': round(elev_mm, 1),
            'top_mm': round(elev_mm - out['topping_thickness_mm'], 1)}
    out_path.parent.mkdir(parents=True, exist_ok=True)
    json.dump(out, open(out_path, 'w', encoding='utf-8'), ensure_ascii=False)
    print('[slab] 输出', out_path, '楼层', {k: len(v) for k, v in out['storeys'].items()})


if __name__ == '__main__':
    main()
