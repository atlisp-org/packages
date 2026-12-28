#!/usr/bin/env python3
"""从当前 1-建筑.dwg 的天正 DXF 提取房间/柱/墙/门窗信息，回填 IFC 属性与空间名称。

输入 DXF 必须由当前 DWG 经 CAD 的 DXFOUT 导出（保留 TCH_SPACE/TCH_COLUMN/TCH_OPENING/TCH_WALL）。
主要修复：
- 恢复 IfcSpace 的中文 RoomName / RoomNumber（旧导入时被转成 ?）
- 写入 TCH Spaces/Columns/Openings 的真实 DWG handle / layer / type
- 为门/窗/洞口补 PSet_AtBim 的 TypeMark/DWGHandle 等来源字段
- 保留原有几何/placement，只更新语义与来源属性
"""
import argparse, base64, json, math, os, collections, sys
import ifcopenshell
import ifcopenshell.geom as g
import ifcopenshell.util.placement as placement
import ifcopenshell.api.pset as pset_api

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from handle_utils import legacy_handle_props

LEVELS = ['B1', 'L1', 'L2', 'L3', 'L4', 'L5', 'RF']
TARGET_WORLD = (5144.6325973, -611.9572374)


def read_pairs(path):
    f = open(path, encoding='utf-8', errors='ignore')
    cur = None
    ents = []
    while True:
        a = f.readline(); b = f.readline()
        if not a or not b:
            break
        try:
            c = int(a.strip())
        except ValueError:
            continue
        v = b.rstrip('\r\n')
        if c == 0:
            if cur is not None:
                ents.append(cur)
            cur = [(0, v)]
        elif cur is not None:
            cur.append((c, v))
    if cur is not None:
        ents.append(cur)
    f.close()
    return ents


def val(e, c, default=None):
    for k, v in e:
        if k == c:
            return v.strip()
    return default


def valraw(e, c, default=''):
    for k, v in e:
        if k == c:
            return v
    return default


def parse_wall(e):
    raw = val(e, 300)
    if not raw:
        return None
    try:
        s = base64.b64decode(raw + '===').decode('utf-16le', 'ignore')
        nums = [float(x) for x in s.split(',')]
    except Exception:
        return None
    if len(nums) < 8:
        return None
    return {
        'x1': nums[0], 'x2': nums[1], 'y1': nums[2], 'y2': nums[3],
        'w1': nums[6], 'w2': nums[7],
        'h': float(val(e, 39, '0') or 0),
        'layer': val(e, 8, ''),
        'handle': val(e, 5, ''),
    }


def parse_column(e):
    xs = [float(v) for v in valraw_list(e, 10) if v]
    ys = [float(v) for v in valraw_list(e, 20) if v]
    if len(xs) < 3 or len(xs) != len(ys):
        return None
    return {
        'cx': (min(xs) + max(xs)) / 2.0,
        'cy': (min(ys) + max(ys)) / 2.0,
        'w': max(xs) - min(xs), 'd': max(ys) - min(ys),
        'h': float(val(e, 149, '0') or 0),
        'handle': val(e, 5, ''),
        'layer': val(e, 8, ''),
    }


def valraw_list(e, c):
    return [v.strip() for k, v in e if k == c]


def parse_opening(e):
    try:
        x = float(val(e, 10)); y = float(val(e, 20))
        x2 = float(val(e, 11)); y2 = float(val(e, 21))
        w = float(val(e, 40)); h = float(val(e, 41))
    except Exception:
        return None
    layer = val(e, 8, '')
    blk = val(e, 2, '')
    label = valraw(e, 302, '')
    win = ('WINDOW' in layer.upper() or 'WIN' in blk.upper()
           or ('窗' in layer) or ('WINDOW' in label.upper()))
    return {
        'x': x, 'y': y, 'dx': x2 - x, 'dy': y2 - y,
        'w': w, 'h': h, 'layer': layer, 'block': blk, 'label': label.strip(),
        'handle': val(e, 5, ''), 'kind': 'WINDOW' if win else 'DOOR',
    }


def parse_space(e):
    try:
        x = float(val(e, 10)); y = float(val(e, 20))
        area = float(val(e, 41)); perim = float(val(e, 42)); h = float(val(e, 40))
    except Exception:
        return None
    return {
        'x': x, 'y': y, 'area': area, 'perim': perim, 'h': h,
        'name': valraw(e, 1, '').strip(), 'num': valraw(e, 2, '').strip(),
        'handle': val(e, 5, ''), 'layer': val(e, 8, 'SPACE'),
    }


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--arch-tch', required=True, help='当前 1-建筑.dwg 经 CAD DXFOUT 导出的 TCH DXF')
    ap.add_argument('--align-points', required=True, help='arch-align-points.json')
    ap.add_argument('--ifc', nargs='+', required=True)
    ap.add_argument('--world', nargs=2, type=float, default=TARGET_WORLD)
    args = ap.parse_args()

    apoints = json.load(open(args.align_points, encoding='utf-8'))
    world_x, world_y = args.world
    ents = read_pairs(args.arch_tch)
    walls, cols, ops, spaces = [], [], [], []
    for e in ents:
        t = e[0][1]
        if t == 'TCH_WALL':
            w = parse_wall(e)
            if w and math.hypot(w['x2'] - w['x1'], w['y2'] - w['y1']) > 1:
                walls.append(w)
        elif t == 'TCH_COLUMN':
            c = parse_column(e)
            if c:
                cols.append(c)
        elif t == 'TCH_OPENING':
            o = parse_opening(e)
            if o:
                ops.append(o)
        elif t == 'TCH_SPACE':
            s = parse_space(e)
            if s:
                spaces.append(s)

    # 主楼过滤：x>=5.1e6；细节/图签/门窗表在 x<5.1e6
    walls = [w for w in walls if w['x1'] >= 5100000 and w['x2'] >= 5100000]
    cols = [c for c in cols if c['cx'] >= 5100000]
    ops = [o for o in ops if o['x'] >= 5100000]
    spaces = [s for s in spaces if s['x'] >= 5100000]

    # 楼层 Y 带：主楼 TCH 实体 y 按 >10m 间隔分组
    ys = []
    for w in walls:
        ys.append(w['y1'])
    for c in cols:
        ys.append(c['cy'])
    for o in ops:
        ys.append(o['y'])
    for s in spaces:
        ys.append(s['y'])
    bands = []
    for y in sorted(ys):
        if not bands or y - bands[-1][1] > 10000:
            bands.append([y, y])
        else:
            bands[-1][1] = y
    if len(bands) != len(LEVELS):
        raise RuntimeError(f'主楼 Y 带数量 {len(bands)}，期望 {len(LEVELS)}: {bands}')
    band_levels = list(zip(bands, LEVELS))
    print('主楼范围:', len(walls), '墙', len(cols), '柱', len(ops), '洞口', len(spaces), '房间')

    def level_of(y):
        for (y0, y1), lv in band_levels:
            if y0 <= y <= y1:
                return lv
        # 容差 1000mm
        best = min(band_levels, key=lambda b: min(abs(y - b[0][0]), abs(y - b[0][1])))
        if min(abs(y - best[0][0]), abs(y - best[0][1])) <= 1000:
            return best[1]
        return None

    def world(lv, x, y):
        ax, ay = apoints[lv]
        return (world_x + (x - ax) / 1000.0, world_y + (y - ay) / 1000.0)

    # 按楼层整理源数据
    src_walls = collections.defaultdict(list)
    src_cols = collections.defaultdict(list)
    src_ops = collections.defaultdict(list)
    src_spaces = collections.defaultdict(list)
    for w in walls:
        lv = level_of(w['y1'])
        if lv:
            src_walls[lv].append(w)
    for c in cols:
        lv = level_of(c['cy'])
        if lv:
            src_cols[lv].append(c)
    for o in ops:
        lv = level_of(o['y'])
        if lv:
            src_ops[lv].append(o)
    for s in spaces:
        lv = level_of(s['y'])
        if lv:
            src_spaces[lv].append(s)
    print('分层:', {lv: (len(src_walls[lv]), len(src_cols[lv]), len(src_ops[lv]), len(src_spaces[lv]))
                    for lv in LEVELS})

    def ensure_pset(model, prod, name, props):
        ps = None
        for rel in getattr(prod, 'IsDefinedBy', None) or []:
            if rel.is_a('IfcRelDefinesByProperties'):
                pd = rel.RelatingPropertyDefinition
                if pd.is_a('IfcPropertySet') and pd.Name == name:
                    ps = pd
                    break
        if ps is None:
            ps = pset_api.add_pset(model, product=prod, name=name)
        # 只设置/新增属性；保留已有属性
        pset_api.edit_pset(model, pset=ps, properties=props)
        return ps

    def pset_props(prod, name):
        out = {}
        for rel in getattr(prod, 'IsDefinedBy', None) or []:
            if not rel.is_a('IfcRelDefinesByProperties'):
                continue
            pd = rel.RelatingPropertyDefinition
            if not pd.is_a('IfcPropertySet') or pd.Name != name:
                continue
            for prop in pd.HasProperties:
                val = getattr(prop, 'NominalValue', None)
                if val is not None:
                    out[prop.Name] = str(val.wrappedValue)
        return out

    for path in args.ifc:
        print('\n处理', path)
        model = ifcopenshell.open(path)
        settings = g.settings()
        settings.set('use-world-coords', True)
        prod_storey = {}
        for rel in model.by_type('IfcRelContainedInSpatialStructure'):
            st = rel.RelatingStructure.Name
            for p in rel.RelatedElements:
                prod_storey[p.id()] = st
        # IfcSpace 通常通过 IfcRelAggregates 挂在楼层下
        for rel in model.by_type('IfcRelAggregates'):
            ro = rel.RelatingObject
            if ro.is_a('IfcBuildingStorey'):
                for p in rel.RelatedObjects:
                    prod_storey.setdefault(p.id(), ro.Name)

        # 空间/柱/门窗几何中心
        geom_center = {}
        geom_w = {}
        for sh in g.iterator(settings, model):
            p = sh.product
            if not (p.is_a('IfcSpace') or p.is_a('IfcColumn') or p.is_a('IfcWall')
                    or p.is_a('IfcDoor') or p.is_a('IfcWindow')):
                continue
            v = sh.geometry.verts
            if not v:
                continue
            xs = [v[i] for i in range(0, len(v), 3)]
            ys2 = [v[i + 1] for i in range(0, len(v), 3)]
            geom_center[p.id()] = ((min(xs) + max(xs)) / 2.0,
                                   (min(ys2) + max(ys2)) / 2.0)
            geom_w[p.id()] = (max(xs) - min(xs), max(ys2) - min(ys2))

        # --- 空间 ---
        n_space = 0
        for lv in LEVELS:
            src = src_spaces[lv]
            cand = [p for p in model.by_type('IfcSpace') if prod_storey.get(p.id()) == lv]
            used = set()
            for s in src:
                wx, wy = world(lv, s['x'], s['y'])
                best = None; bd = 1e9
                for p in cand:
                    if p.id() in used or p.id() not in geom_center:
                        continue
                    c = geom_center[p.id()]
                    d = math.hypot(wx - c[0], wy - c[1])
                    if d < bd:
                        bd = d; best = p
                if best is None or bd > 0.5:
                    continue
                used.add(best.id())
                best.LongName = s['name'] or None
                ensure_pset(model, best, 'Pset_AtBim', {
                    'RoomName': s['name'], 'RoomNumber': s['num'],
                    'RoomArea': round(float(s['area']), 6),
                    'RoomHeight': round(float(s['h']), 3),
                    'TianzhengHandle': s['handle'],
                    'DWGFile': '1-建筑.dwg', 'DWGLayer': 'SPACE',
                    'DWGType': 'TCH_SPACE', 'Source': 'TCH_SPACE',
                })
                n_space += 1
        print('  空间名称/来源更新:', n_space)

        # --- 柱 ---
        n_col = 0
        for lv in LEVELS:
            src = src_cols[lv]
            cand = [p for p in model.by_type('IfcColumn') if prod_storey.get(p.id()) == lv]
            used = set()
            for s in src:
                wx, wy = world(lv, s['cx'], s['cy'])
                best = None; bd = 1e9
                for p in cand:
                    if p.id() in used or p.id() not in geom_center:
                        continue
                    c = geom_center[p.id()]
                    d = math.hypot(wx - c[0], wy - c[1])
                    if d < bd:
                        bd = d; best = p
                if best is None or bd > 0.3:
                    continue
                used.add(best.id())
                ensure_pset(model, best, 'Pset_AtBim', {
                    'TianzhengHandle': s['handle'], 'DWGFile': '1-建筑.dwg',
                    'DWGLayer': s['layer'] or 'COLUMN', 'DWGType': 'TCH_COLUMN',
                    'Source': 'TCH_COLUMN',
                })
                n_col += 1
        print('  柱来源更新:', n_col)

        # --- 墙（TCH 按几何中心匹配；更新当前 DWG handle，旧 handle 仅保留在 LegacyHandle）---
        n_wall = 0
        n_legacy = 0
        for lv in LEVELS:
            src = src_walls[lv]
            cand = []
            for p in model.by_type('IfcWall'):
                if prod_storey.get(p.id()) != lv or p.id() not in geom_center:
                    continue
                src_kind = None
                for rel in getattr(p, 'IsDefinedBy', None) or []:
                    if rel.is_a('IfcRelDefinesByProperties'):
                        pd = rel.RelatingPropertyDefinition
                        if pd.is_a('IfcPropertySet') and pd.Name == 'Pset_AtBim':
                            for pr in pd.HasProperties:
                                if pr.Name == 'Source' and pr.NominalValue:
                                    src_kind = str(pr.NominalValue.wrappedValue)
                if src_kind == 'TCH_WALL':
                    cand.append(p)
            used = set()
            for w in src:
                wx1, wy1 = world(lv, w['x1'], w['y1'])
                wx2, wy2 = world(lv, w['x2'], w['y2'])
                wc = ((wx1 + wx2) / 2.0, (wy1 + wy2) / 2.0)
                best = None; bd = 1e9
                for p in cand:
                    if p.id() in used:
                        continue
                    c = geom_center[p.id()]
                    d = math.hypot(wc[0] - c[0], wc[1] - c[1])
                    if d < bd:
                        bd = d; best = p
                if best is None or bd > 0.6:
                    continue
                used.add(best.id())
                props = {
                    'TianzhengHandle': w['handle'], 'DWGFile': '1-建筑.dwg',
                    'DWGLayer': w['layer'], 'DWGType': 'TCH_WALL',
                }
                legacy = legacy_handle_props(pset_props(best, 'Pset_AtBim'),
                                             w['handle'])
                if legacy:
                    props.update(legacy)
                    n_legacy += 1
                ensure_pset(model, best, 'Pset_AtBim', props)
                n_wall += 1
        print('  TCH 墙来源更新:', n_wall, '旧句柄保留:', n_legacy)

        # --- 门窗：按楼层空间位置 + 类型/尺寸匹配 ---
        n_open = 0
        for lv in LEVELS:
            src = src_ops[lv]
            cand = [p for p in list(model.by_type('IfcDoor')) + list(model.by_type('IfcWindow'))
                    if prod_storey.get(p.id()) == lv and p.id() in geom_center]
            pairs = []
            for si, s in enumerate(src):
                wx, wy = world(lv, s['x'], s['y'])
                for pi, p in enumerate(cand):
                    c = geom_center[p.id()]
                    d = math.hypot(wx - c[0], wy - c[1])
                    if d > 3.5:
                        continue
                    same_kind = ((s['kind'] == 'WINDOW') == p.is_a('IfcWindow'))
                    gw, gd = geom_w[p.id()]
                    # 门/窗几何的平面尺寸通常接近洞宽
                    size_pen = min(abs(gw - s['w'] / 1000.0), abs(gd - s['w'] / 1000.0))
                    score = d + (0 if same_kind else 3.0) + 0.2 * size_pen
                    pairs.append((score, si, pi))
            pairs.sort()
            used_s, used_p = set(), set()
            for score, si, pi in pairs:
                if si in used_s or pi in used_p:
                    continue
                s = src[si]; p = cand[pi]
                if score > 4.0:
                    break
                used_s.add(si); used_p.add(pi)
                props = {
                    'TianzhengHandle': s['handle'], 'DWGFile': '1-建筑.dwg',
                    'DWGLayer': s['layer'], 'DWGType': 'TCH_OPENING',
                    'TypeMark': s['label'] or None,
                    'Width': float(s['w']), 'Height': float(s['h']),
                }
                if s['block']:
                    props['BlockName'] = s['block']
                ensure_pset(model, p, 'Pset_AtBim', props)
                # 同步到对应 IfcOpeningElement
                for rel in getattr(p, 'FillsVoids', None) or []:
                    op = getattr(rel, 'RelatingOpeningElement', None)
                    if op:
                        ensure_pset(model, op, 'Pset_AtBim', {
                            'TianzhengHandle': s['handle'], 'DWGFile': '1-建筑.dwg',
                            'DWGLayer': s['layer'], 'DWGType': 'TCH_OPENING',
                            'TypeMark': s['label'] or None,
                            'Width': float(s['w']), 'Height': float(s['h']),
                        })
                n_open += 1
        print('  门窗来源更新:', n_open)

        model.write(path)
        print('  已写回', path)


if __name__ == '__main__':
    main()
