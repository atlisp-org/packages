#!/usr/bin/env python3
"""从多图纸天正 T3 DXF 中抽取指定楼层平面，归一化并对齐后输出 at-bim 可导入的 T3 DXF。

输入：含多张平面/立面/详图的建筑 T3 DXF + 楼层裁剪配置。
输出：
  1) 一个合并 T3 DXF：每层平面沿 Y 方向按 STACK_GAP 堆叠，X/Y 已对齐到共同建筑原点；
  2) 同名 .json：楼层表、ALIGNS、每层墙/柱/门窗/房间标签数量、源图偏移。

用法：
  python3 extract_t3_plans.py --dxf 4#建筑.dxf --out 4#建筑-t3-plans.dxf \
      --config 4-arch-plans.json
"""
import argparse, json, math, re, sys
from collections import Counter
import ezdxf

STACK_GAP = 100000.0


def bbox_of_points(pts):
    xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
    return (min(xs), min(ys), max(xs), max(ys))


def rect_poly(cx, cy, sx, sy, rot_deg):
    """_FZH 单位方块（±0.5）按 scale 和 rotation 变换后的四角。"""
    a = math.radians(rot_deg)
    ca, sa = math.cos(a), math.sin(a)
    pts = []
    for lx, ly in ((-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)):
        x = lx * sx; y = ly * sy
        pts.append((cx + x * ca - y * sa, cy + x * sa + y * ca))
    return pts


def inside(x, y, crop):
    return crop[0] <= x <= crop[2] and crop[1] <= y <= crop[3]


def entity_anchor(e):
    t = e.dxftype()
    try:
        if t in ('LINE',):
            return ((e.dxf.start.x + e.dxf.end.x) / 2.0,
                    (e.dxf.start.y + e.dxf.end.y) / 2.0)
        if t == 'LWPOLYLINE':
            pts = list(e.get_points('xy'))
            if not pts:
                return None
            return (sum(p[0] for p in pts) / len(pts),
                    sum(p[1] for p in pts) / len(pts))
        if t == 'ARC':
            return (e.dxf.center.x, e.dxf.center.y)
        if t == 'INSERT':
            return (e.dxf.insert.x, e.dxf.insert.y)
        if t in ('TEXT', 'MTEXT'):
            p = e.dxf.insert if t == 'TEXT' else e.dxf.position
            return (p.x, p.y)
        if t == 'CIRCLE':
            return (e.dxf.center.x, e.dxf.center.y)
    except Exception:
        return None
    return None


def entity_bbox(e):
    t = e.dxftype()
    try:
        if t == 'LINE':
            return bbox_of_points([(e.dxf.start.x, e.dxf.start.y),
                                   (e.dxf.end.x, e.dxf.end.y)])
        if t == 'LWPOLYLINE':
            return bbox_of_points([(p[0], p[1]) for p in e.get_points('xy')])
        if t == 'CIRCLE':
            c = e.dxf.center; r = e.dxf.radius
            return (c.x - r, c.y - r, c.x + r, c.y + r)
        if t == 'ARC':
            c = e.dxf.center; r = e.dxf.radius
            return (c.x - r, c.y - r, c.x + r, c.y + r)
        if t == 'INSERT':
            p = e.dxf.insert
            return (p.x, p.y, p.x, p.y)
        if t in ('TEXT', 'MTEXT'):
            p = e.dxf.insert if t == 'TEXT' else e.dxf.position
            return (p.x, p.y, p.x, p.y)
    except Exception:
        return None
    return None


def in_crop(e, crop, margin=0.0):
    bb = entity_bbox(e)
    if not bb:
        return False
    # 中心在内，或包围盒完全在内
    ax, ay = entity_anchor(e)
    if inside(ax, ay, crop):
        return True
    return (bb[0] >= crop[0] and bb[2] <= crop[2]
            and bb[1] >= crop[1] and bb[3] <= crop[3])


def text_of(e):
    if e.dxftype() == 'TEXT':
        return e.dxf.text or ''
    if e.dxftype() == 'MTEXT':
        return e.plain_text() or ''
    return ''


def attr_mark(e):
    for a in getattr(e, 'attribs', []):
        if a.dxf.tag.upper() == 'A':
            return (a.dxf.text or '').strip()
    return ''


def digits4(mark):
    m = re.search(r'(\d{4})', mark or '')
    return m.group(1) if m else ''


def make_tag(kind, mark, sx, sy):
    """返回 at-bim 可解析的门窗编号（名称中前 4 位数字 = 宽高 dm）。"""
    mark = (mark or '').strip()
    ds = digits4(mark)
    if ds:
        return mark, int(ds[:2]) * 100, int(ds[2:]) * 100
    w = abs(sx) if abs(sx) >= 300 else (1000 if kind == 'DOOR' else 1500)
    w = max(300, int(round(w / 100.0)) * 100)
    h = 2100 if kind == 'DOOR' else 1500
    w2 = max(3, min(99, int(round(w / 100.0))))
    h2 = int(round(h / 100.0))
    prefix = 'M' if kind == 'DOOR' else 'C'
    return f'{prefix}{w2:02d}{h2:02d}', w2 * 100, h2 * 100


def collect_floor(msp, crop):
    """收集一层平面中的墙、柱、门窗、房间文字。"""
    res = {'walls': [], 'cols': [], 'cols_poly': [], 'openings': [], 'rooms': [],
           'stair_segs': []}
    for e in msp:
        lay = e.dxf.layer
        ty = e.dxftype()
        if lay == 'WALL' and ty in ('LINE', 'LWPOLYLINE', 'ARC'):
            if in_crop(e, crop):
                res['walls'].append(e)
        elif lay == 'COLUMN':
            if ty == 'INSERT' and str(e.dxf.name).upper() == '_FZH' and in_crop(e, crop):
                p = e.dxf.insert
                res['cols'].append((p.x, p.y, abs(e.dxf.xscale or 1.0),
                                    abs(e.dxf.yscale or 1.0), e.dxf.rotation or 0.0))
            elif ty == 'LWPOLYLINE' and in_crop(e, crop):
                res['cols_poly'].append(e)
        elif lay in ('WINDOW', 'DOOR_FIRE') and ty == 'INSERT':
            if in_crop(e, crop):
                res['openings'].append(e)
        elif lay == 'AD-NAME-ROOM' and ty in ('TEXT', 'MTEXT'):
            if in_crop(e, crop):
                res['rooms'].append((text_of(e), e.dxf.insert.x if ty == 'TEXT' else e.dxf.position.x,
                                     e.dxf.insert.y if ty == 'TEXT' else e.dxf.position.y))
        elif lay == 'STAIR' and ty in ('LINE', 'LWPOLYLINE'):
            if in_crop(e, crop):
                if ty == 'LINE':
                    a = e.dxf.start; b = e.dxf.end
                    res['stair_segs'].append(((a.x, a.y), (b.x, b.y)))
                else:
                    pts = [(p[0], p[1]) for p in e.get_points('xy')]
                    for a, b in zip(pts, pts[1:]):
                        res['stair_segs'].append((a, b))
    return res

def detect_stair_flights(segs, floor_height):
    """从 STAIR 图层平行踏步线识别直跑梯段。

    返回 [{'p1':[x,y], 'p2':[x,y], 'width':w, 'steps':n, 'rise':r, 'height':h}, ...]。
    """
    from collections import defaultdict
    groups = defaultdict(list)
    for a, b in segs:
        length = math.dist(a, b)
        if not (600.0 <= length <= 3000.0):
            continue
        if abs(a[1] - b[1]) < 2.0:
            x1, x2 = sorted((a[0], b[0]))
            y = (a[1] + b[1]) / 2.0
            groups[('H', round(x1 / 50.0), round(x2 / 50.0))].append((y, x1, x2))
        elif abs(a[0] - b[0]) < 2.0:
            y1, y2 = sorted((a[1], b[1]))
            x = (a[0] + b[0]) / 2.0
            groups[('V', round(y1 / 50.0), round(y2 / 50.0))].append((x, y1, y2))
    flights = []
    for key, items in groups.items():
        orient = key[0]
        vals = sorted(set(round(it[0]) for it in items))
        if len(vals) < 4:
            continue
        clusters = []
        cur = [vals[0]]
        for v in vals[1:]:
            if v - cur[-1] <= 500:
                cur.append(v)
            else:
                clusters.append(cur); cur = [v]
        clusters.append(cur)
        for cl in clusters:
            if len(cl) < 4:
                continue
            if orient == 'H':
                xmin = min(it[1] for it in items)
                xmax = max(it[2] for it in items)
                width = sorted((it[2] - it[1]) for it in items)[len(items) // 2]
                cx = (xmin + xmax) / 2.0
                p1 = [cx, float(min(cl))]
                p2 = [cx, float(max(cl))]
                run = max(cl) - min(cl)
            else:
                ymin = min(it[1] for it in items)
                ymax = max(it[2] for it in items)
                width = sorted((it[2] - it[1]) for it in items)[len(items) // 2]
                cy = (ymin + ymax) / 2.0
                p1 = [float(min(cl)), cy]
                p2 = [float(max(cl)), cy]
                run = max(cl) - min(cl)
            if width < 600.0 or run < 800.0:
                continue
            flights.append({'p1': p1, 'p2': p2, 'width': width,
                            'steps': len(cl) - 1, 'run': run})
    # 同核心筒的两跑楼梯：中心距 4m 内归为一组，两跑各承担半层层高
    n = len(flights)
    par = list(range(n))
    def find(x):
        while par[x] != x:
            par[x] = par[par[x]]; x = par[x]
        return x
    for i in range(n):
        for j in range(i + 1, n):
            ci = ((flights[i]['p1'][0] + flights[i]['p2'][0]) / 2.0,
                  (flights[i]['p1'][1] + flights[i]['p2'][1]) / 2.0)
            cj = ((flights[j]['p1'][0] + flights[j]['p2'][0]) / 2.0,
                  (flights[j]['p1'][1] + flights[j]['p2'][1]) / 2.0)
            if math.dist(ci, cj) < 4000.0:
                par[find(j)] = find(i)
    cores = {}
    for i, f in enumerate(flights):
        cores.setdefault(find(i), []).append(f)
    out = []
    for items in cores.values():
        total = floor_height / 2.0 if len(items) >= 2 else floor_height
        for f in items:
            rise = total / max(1, f['steps'])
            out.append({'p1': f['p1'], 'p2': f['p2'], 'width': f['width'],
                        'steps': f['steps'], 'rise': rise,
                        'height': total, 'run': f['run']})
    return out



def estimate_shift(floor_cols, ref_cols):
    """用柱中心匹配估计楼层平面到参考层的平移 (dx,dy)。"""
    if not floor_cols or not ref_cols:
        return (0.0, 0.0)
    fp = [(c[0], c[1]) for c in floor_cols]
    rp = [(c[0], c[1]) for c in ref_cols]
    def score(dx, dy):
        errs = []
        for x, y in fp:
            d = min(math.hypot(x + dx - rx, y + dy - ry) for rx, ry in rp)
            errs.append(d)
        return sum(errs) / len(errs), sum(1 for d in errs if d < 100.0)
    best = None
    for rx, ry in rp:
        for fx, fy in fp:
            dx, dy = rx - fx, ry - fy
            err, n = score(dx, dy)
            key = (err, -n)
            if best is None or key < best[0]:
                best = (key, dx, dy)
    _, dx, dy = best
    # 用匹配点对的中位偏移精修
    offs = []
    for x, y in fp:
        rx, ry = min(rp, key=lambda q: (x + dx - q[0]) ** 2 + (y + dy - q[1]) ** 2)
        if math.hypot(x + dx - rx, y + dy - ry) < 150.0:
            offs.append((rx - x, ry - y))
    if offs:
        offs.sort()
        dx = offs[len(offs) // 2][0]
        dy = sorted(o[1] for o in offs)[len(offs) // 2]
    return (dx, dy)


def add_simple_block(doc, name):
    if name in doc.blocks:
        return
    b = doc.blocks.new(name=name)
    b.add_lwpolyline([(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)], close=True)



def detect_rooms(wall_segs, opens, labels, res=50.0):
    """由墙线 + 门窗封口栅格化后按房间标签生成房间轮廓。

    wall_segs: (((x1,y1),(x2,y2)), ...)
    opens: ((x, y, width, rot_deg), ...)
    labels: ((name, x, y), ...)
    返回 [{'name':..., 'pts':[(x,y)...], 'area':...}, ...]，坐标为输出 DXF 坐标 mm。
    """
    import numpy as np
    from PIL import Image, ImageDraw
    from scipy import ndimage
    from shapely.geometry import Polygon, Point
    from skimage import measure

    if not wall_segs or not labels:
        return []
    xs = [p[0] for seg in wall_segs for p in seg]
    ys = [p[1] for seg in wall_segs for p in seg]
    x0 = math.floor((min(xs) - 1500.0) / res) * res
    y0 = math.floor((min(ys) - 1500.0) / res) * res
    x1 = math.ceil((max(xs) + 1500.0) / res) * res
    y1 = math.ceil((max(ys) + 1500.0) / res) * res
    W = int(round((x1 - x0) / res)) + 1
    H = int(round((y1 - y0) / res)) + 1
    img = Image.new('L', (W, H), 0)
    dr = ImageDraw.Draw(img)

    def px(p):
        return ((p[0] - x0) / res, (p[1] - y0) / res)

    lw = max(2, int(round(300.0 / res)))
    for a, b in wall_segs:
        dr.line([px(a), px(b)], fill=255, width=lw)
    # 门窗封口：按块旋转判断水平/竖向，在洞口位置画一道墙带宽度的封条
    for x, y, w, rot in opens:
        ang = (rot or 0.0) % 180.0
        horiz = ang < 45.0 or ang > 135.0
        half = w / 2.0 + 600.0
        p = (x, y)
        if horiz:
            p1, p2 = (x - half, y), (x + half, y)
        else:
            p1, p2 = (x, y - half), (x, y + half)
        dr.line([px(p1), px(p2)], fill=255,
                width=max(lw, int(round(400.0 / res))))
    arr = np.array(img)
    free = (arr == 0)
    lab, ncomp = ndimage.label(free)
    border_ids = set(np.unique(np.concatenate(
        [lab[0, :], lab[-1, :], lab[:, 0], lab[:, -1]])).tolist())

    def comp_at(x, y):
        ix = int(round((x - x0) / res))
        iy = int(round((y - y0) / res))
        if not (0 <= ix < W and 0 <= iy < H):
            return 0
        if lab[iy, ix] != 0:
            return int(lab[iy, ix])
        # 文本落在墙/封条像素上时，就近找空闲像素
        r = max(1, int(round(1500.0 / res)))
        best = None
        for dy in range(-r, r + 1):
            yy = iy + dy
            if yy < 0 or yy >= H:
                continue
            for dx in range(-r, r + 1):
                xx = ix + dx
                if xx < 0 or xx >= W:
                    continue
                if lab[yy, xx] != 0:
                    d = dx * dx + dy * dy
                    if best is None or d < best[0]:
                        best = (d, int(lab[yy, xx]))
        return best[1] if best else 0

    bycomp = {}
    for name, lx, ly in labels:
        cid = comp_at(lx, ly)
        if cid == 0 or cid in border_ids:
            continue
        bycomp.setdefault(cid, []).append((name or '').strip())

    pref_names = ('开敞办公室', '开敞办公')
    out = []
    for cid, names in bycomp.items():
        names = [s for s in names if s]
        if not names:
            continue
        cnt = Counter(names)
        name = None
        for p in pref_names:
            if cnt.get(p):
                name = p
                break
        if name is None:
            meaningful = [s for s in cnt if len(s) > 1 and not s.isdigit()]
            pool = meaningful if meaningful else list(cnt)
            name = max(pool, key=lambda s: (cnt[s], len(s)))
        mask = np.pad((lab == cid).astype(float), 1)
        contours = measure.find_contours(mask, 0.5)
        if not contours:
            continue
        contour = max(contours, key=len)
        # 取消 padding 偏移，把 (row, col) 转为 (x, y)
        pts = [(x0 + (c - 1.0) * res, y0 + (r - 1.0) * res)
               for r, c in contour]
        if math.dist(pts[0], pts[-1]) < 1e-6:
            pts = pts[:-1]
        if len(pts) < 3:
            continue
        poly = Polygon(pts)
        if not poly.is_valid:
            poly = poly.buffer(0)
            if poly.geom_type == 'MultiPolygon':
                poly = max(poly.geoms, key=lambda g: g.area)
        if poly.area < 0.5e6:
            continue
        poly = poly.simplify(50.0, preserve_topology=True)
        if poly.geom_type != 'Polygon' or poly.area < 0.5e6:
            continue
        coords = [(round(p[0], 1), round(p[1], 1)) for p in poly.exterior.coords[:-1]]
        if len(coords) < 3:
            continue
        rp = poly.representative_point()
        out.append({'name': name, 'pts': coords, 'area': float(poly.area),
                    'label_pt': (rp.x, rp.y)})
    return out


def write_floor(out_msp, doc, data, tx, ty, report, generate_rooms=False):
    room_walls = []
    room_opens = []
    room_labels = []
    # 墙线
    for e in data['walls']:
        ty_e = e.dxftype()
        if ty_e == 'LINE':
            p1 = e.dxf.start; p2 = e.dxf.end
            out_msp.add_line((p1.x + tx, p1.y + ty), (p2.x + tx, p2.y + ty),
                             dxfattribs={'layer': 'WALL'})
            room_walls.append(((p1.x + tx, p1.y + ty), (p2.x + tx, p2.y + ty)))
        elif ty_e == 'LWPOLYLINE':
            pts = []
            for p in e.get_points('xyseb'):
                pts.append((p[0] + tx, p[1] + ty, p[4]))
            out_msp.add_lwpolyline(pts, format='xyb', close=e.closed,
                                   dxfattribs={'layer': 'WALL'})
            for a, b in zip(pts, pts[1:]):
                room_walls.append(((a[0], a[1]), (b[0], b[1])))
            if e.closed and len(pts) > 1:
                room_walls.append(((pts[-1][0], pts[-1][1]), (pts[0][0], pts[0][1])))
        elif ty_e == 'ARC':
            c = e.dxf.center; r = e.dxf.radius
            out_msp.add_arc((c.x + tx, c.y + ty), r, e.dxf.start_angle, e.dxf.end_angle,
                            dxfattribs={'layer': 'WALL'})
        report['walls'] += 1
    # 柱：_FZH 插入 → 闭合多段线
    for cx, cy, sx, sy, rot in data['cols']:
        pts = rect_poly(cx + tx, cy + ty, sx, sy, rot)
        out_msp.add_lwpolyline(pts, close=True, dxfattribs={'layer': 'COLUMN'})
        report['columns'] += 1
    for e in data['cols_poly']:
        pts = [(p[0] + tx, p[1] + ty) for p in e.get_points('xy')]
        out_msp.add_lwpolyline(pts, close=e.closed, dxfattribs={'layer': 'COLUMN'})
        report['columns'] += 1
    # 门窗：按块名判断类型；名称改为带类型尺寸的编号，供 at-bim 解析
    for e in data['openings']:
        nm = str(e.dxf.name or '')
        lay = e.dxf.layer
        kind = 'DOOR' if (lay == 'DOOR_FIRE' or 'DORLIB' in nm.upper()
                          or 'DOOR' in nm.upper()) else 'WINDOW'
        mark = attr_mark(e)
        tag, w, h = make_tag(kind, mark, e.dxf.xscale or 1.0, e.dxf.yscale or 1.0)
        add_simple_block(doc, tag)
        p = e.dxf.insert
        out_lay = ('DOOR_FIRE' if lay == 'DOOR_FIRE' or kind == 'DOOR' else 'WINDOW')
        if kind == 'DOOR' and lay != 'DOOR_FIRE':
            out_lay = 'DOOR'
        out_msp.add_blockref(tag, (p.x + tx, p.y + ty),
                             dxfattribs={'layer': out_lay, 'xscale': 1.0, 'yscale': 1.0,
                                         'rotation': e.dxf.rotation or 0.0})
        room_opens.append((p.x + tx, p.y + ty, w, e.dxf.rotation or 0.0))
        report['doors' if kind == 'DOOR' else 'windows'] += 1
    # 房间名称（保留在 DXF 中；at-bim 当前不从文本生成 IfcSpace）
    for name, x, y in data['rooms']:
        out_msp.add_text(name, dxfattribs={'layer': 'AD-NAME-ROOM', 'height': 2.5,
                                           'insert': (x + tx, y + ty)})
        room_labels.append((name, x + tx, y + ty))
        report['room_labels'] += 1
    if generate_rooms:
        for rm in detect_rooms(room_walls, room_opens, room_labels):
            out_msp.add_lwpolyline(rm['pts'], close=True,
                                   dxfattribs={'layer': 'ROOM'})
            out_msp.add_text(rm['name'], dxfattribs={
                'layer': 'ROOM-LABEL', 'height': 2.5, 'insert': rm['label_pt']})
            report['rooms'] += 1


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--dxf', required=True)
    ap.add_argument('--out', required=True)
    ap.add_argument('--config', required=True)
    args = ap.parse_args()
    cfg = json.load(open(args.config, encoding='utf-8'))
    src = ezdxf.readfile(args.dxf)
    msp = src.modelspace()
    floors = cfg['floors']
    ref_id = cfg.get('reference', floors[0]['id'])
    # 收集
    data = {}
    for fl in floors:
        crop = tuple(fl['crop'])
        data[fl['id']] = collect_floor(msp, crop)
    ref_cols = data[ref_id]['cols']
    shifts = {}
    for fl in floors:
        fid = fl['id']
        shifts[fid] = (0.0, 0.0) if fid == ref_id else estimate_shift(data[fid]['cols'], ref_cols)
    # 参考坐标系下总墙 bbox → 共同原点
    allpts = []
    for fl in floors:
        fid = fl['id']; dx, dy = shifts[fid]
        for e in data[fid]['walls']:
            bb = entity_bbox(e)
            if bb:
                allpts.append((bb[0] + dx, bb[1] + dy))
                allpts.append((bb[2] + dx, bb[3] + dy))
    ox, oy, _, _ = bbox_of_points(allpts)
    # 输出
    doc = ezdxf.new(dxfversion='R2010')
    for lay in ('WALL', 'COLUMN', 'DOOR', 'DOOR_FIRE', 'WINDOW', 'STAIR',
                'AD-NAME-ROOM', 'ROOM', 'ROOM-LABEL'):
        if lay not in doc.layers:
            doc.layers.add(lay)
    out_msp = doc.modelspace()
    shift_mm = cfg.get('model_shift_mm', [0.0, 0.0])
    meta = {'source': args.dxf, 'reference': ref_id, 'origin': [ox, oy],
            'stack_gap': STACK_GAP, 'model_shift_mm': shift_mm,
            'import_origin': [0.0, 0.0] if shift_mm != [0.0, 0.0] else None,
            'levels': [], 'aligns': [], 'floors': {}}
    for i, fl in enumerate(floors):
        fid = fl['id']
        dx, dy = shifts[fid]
        tx = dx - ox
        ty = dy - oy + i * STACK_GAP
        rep = Counter()
        write_floor(out_msp, doc, data[fid], tx, ty, rep,
                    bool(cfg.get('generate_rooms', False)))
        # 楼梯：源图 STAIR 平行踏步线 -> 直跑梯段（模型局部坐标 mm）
        stair_out = [((a[0] + tx, a[1] + ty), (b[0] + tx, b[1] + ty))
                     for a, b in data[fid]['stair_segs']]
        flights = detect_stair_flights(stair_out, float(fl.get('height', 3000)))
        stairs = []
        for f in flights:
            def to_local(pt):
                return [round(pt[0] + shift_mm[0], 1),
                        round(pt[1] - i * STACK_GAP + shift_mm[1], 1)]
            stairs.append({
                'p1': to_local(f['p1']), 'p2': to_local(f['p2']),
                'width': round(f['width'], 1), 'steps': f['steps'],
                'rise': round(f['rise'], 2), 'height': round(f['height'], 1),
                'z': round(float(fl.get('elev', 0)), 1),
            })
        rep['stairs'] = len(stairs)
        meta['levels'].append([fid, fl.get('name', fid), float(fl.get('elev', 0)),
                               float(fl.get('height', 3000))])
        meta['aligns'].append([fid, -float(shift_mm[0]),
                               i * STACK_GAP - float(shift_mm[1])])
        meta['floors'][fid] = {
            'source_crop': fl['crop'], 'shift': [dx, dy],
            'translate': [tx, ty], 'counts': dict(rep),
            'elev': fl.get('elev', 0), 'height': fl.get('height', 3000),
            'name': fl.get('name', fid), 'stairs': stairs,
        }
    doc.saveas(args.out)
    meta_path = args.out.rsplit('.', 1)[0] + '.json'
    json.dump(meta, open(meta_path, 'w', encoding='utf-8'), ensure_ascii=False, indent=1)
    print('OUT', args.out)
    print('META', meta_path)
    print('origin', ox, oy)
    for fid, v in meta['floors'].items():
        print(fid, 'shift', [round(x, 1) for x in v['shift']],
              'counts', v['counts'])

if __name__ == '__main__':
    main()
