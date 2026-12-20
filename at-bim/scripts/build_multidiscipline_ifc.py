#!/usr/bin/env python3
"""从建筑 IFC + 结构/给排水/暖通/电气 T3 DXF 生成多专业合并 IFC。

用法:
  python3 build_multidiscipline_ifc.py \
    --arch <atlisp>/3d-viewer/models/arch.ifc \
    --struct <输入>/2-结构_t3.dxf \
    --plumb <输入>/3-给排水_orig.dxf \
    --hvac <输入>/4-暖通_t3.dxf \
    --elec <输入>/5-电_t3.dxf \
    -o <atlisp>/3d-viewer/models/arch-mep.ifc

说明:
- 建筑模型来自 arch.ifc，楼层/坐标/空间以它为基准；
- 结构只补 BEAM（建筑 IFC 已有柱/板）；
- MEP 平面按标题/楼层行裁切，再按楼层建筑 bbox 做等比缩放+平移；
- 风管/桥架用矩形截面，水管/电缆用圆柱近似；
- 生成 IfcDuctSegment/IfcPipeSegment/IfcCableSegment/IfcCableCarrierSegment/
  IfcFurnishingElement/IfcLightFixture，并写 AT_BIM PSet。
"""
import argparse, math, re, sys, json, os, shutil
from collections import defaultdict
import ezdxf
import ifcopenshell
import ifcopenshell.guid
import ifcopenshell.api.root as root
import ifcopenshell.api.geometry as geom
import ifcopenshell.api.spatial as spatial
import ifcopenshell.api.pset as pset_api
import ifcopenshell.api.type as type_api
import ifcopenshell.api.style as style_api
import ifcopenshell.api.project as project_api
import ifcopenshell.api.unit as unit_api
import ifcopenshell.api.context as context_api
import ifcopenshell.api.aggregate as aggregate_api
import ifcopenshell.util.placement as placement
from ifcopenshell.util.representation import get_context

MM = 0.001

# ---------------------------------------------------------------- 楼层目标


def floor_targets(arch_path):
    m = ifcopenshell.open(arch_path)
    import ifcopenshell.geom as g
    s = g.settings(); s.set('use-world-coords', True)
    targets = {}
    for st in m.by_type('IfcBuildingStorey'):
        prods = []
        for rel in m.by_type('IfcRelContainedInSpatialStructure'):
            if rel.RelatingStructure == st:
                prods += rel.RelatedElements
        it = g.iterator(s, m, include=prods) if prods else []
        bb = [1e99, 1e99, 1e99, -1e99, -1e99, -1e99]
        for sh in it:
            v = sh.geometry.verts
            for i in range(0, len(v), 3):
                for k in range(3):
                    bb[k] = min(bb[k], v[i + k])
                    bb[k + 3] = max(bb[k + 3], v[i + k])
        M = placement.get_local_placement(st.ObjectPlacement)
        ox, oy, oz = M[0, 3], M[1, 3], M[2, 3]
        targets[st.Name] = {
            'storey': st,
            'elev': st.Elevation,
            'local': [bb[0] - ox, bb[1] - oy, bb[2] - oz,
                      bb[3] - ox, bb[4] - oy, bb[5] - oz],
        }
    # 所有楼层共用一个平面参考框，避免逐层 bbox 漂移
    xs0 = [v['local'][0] for v in targets.values()]
    ys0 = [v['local'][1] for v in targets.values()]
    xs1 = [v['local'][3] for v in targets.values()]
    ys1 = [v['local'][4] for v in targets.values()]
    common = [min(xs0), min(ys0), max(xs1), max(ys1)]
    common_center = ((common[0]+common[2])/2.0, (common[1]+common[3])/2.0)
    for v in targets.values():
        v['common'] = common
        v['common_center'] = common_center
    # 地下车库向外凸出一跨：北侧与上层对齐，南侧保留车库外扩。
    # B1 的 IFC bbox 含楼梯/详图等零散墙，直接用会把整层拉偏；
    # 以 L1 的主楼 x 范围/北边界作为 B1 的对齐框，南边界仍保留 B1。
    if 'B1' in targets and 'L1' in targets:
        b1 = targets['B1']['local']; l1 = targets['L1']['local']
        # 模型坐标：y 小的一侧为北。B1 北侧与 L1 齐，南侧保留 B1 自己的外凸一跨。
        b1[0] = l1[0]
        b1[3] = l1[3]
        b1[1] = l1[1]
        b1[4] = max(b1[4], l1[4])
        targets['B1']['mep_frame'] = list(b1)
        targets['B1']['mep_center'] = ((b1[0]+b1[3])/2, (b1[1]+b1[4])/2)
    for name, v in targets.items():
        if name == 'B1' and 'mep_frame' in v:
            continue
        v['mep_frame'] = list(common)
        v['mep_center'] = common_center
    return m, targets

# ---------------------------------------------------------------- DXF 实体


def entity_points(e):
    t = e.dxftype()
    try:
        if t == 'LINE':
            return [(e.dxf.start.x, e.dxf.start.y), (e.dxf.end.x, e.dxf.end.y)]
        if t == 'LWPOLYLINE':
            return [(p[0], p[1]) for p in e.get_points('xy')]
        if t == 'POLYLINE':
            return [(v.dxf.location.x, v.dxf.location.y) for v in e.vertices]
        if t == 'ARC':
            c = e.dxf.center; r = e.dxf.radius
            a0 = math.radians(e.dxf.start_angle); a1 = math.radians(e.dxf.end_angle)
            if a1 <= a0: a1 += math.tau
            return [(c.x + r * math.cos(a0 + (a1 - a0) * i / 8.0),
                     c.y + r * math.sin(a0 + (a1 - a0) * i / 8.0)) for i in range(9)]
        if t == 'CIRCLE':
            c = e.dxf.center; r = e.dxf.radius
            return [(c.x + r * math.cos(math.tau * i / 16.0),
                     c.y + r * math.sin(math.tau * i / 16.0)) for i in range(17)]
        if t == 'INSERT':
            p = e.dxf.insert
            return [(p.x, p.y)]
    except Exception:
        return []
    return []



_PIPE_SIZE_RE = re.compile(r'(?:DN|De|dn|de|Φ|φ|D)\s*(\d{2,4})')
_RECT_SIZE_RE = re.compile(r'(\d{2,4})\s*[xX×*]\s*(\d{2,4})')
_SC_SIZE_RE = re.compile(r'(?:SC|sc|JDG|jdg)\s*(\d{2,3})')


def _clean_label(s):
    s = re.sub(r'\\[A-Za-z][^;]*;', '', s or '')
    return s.replace('{', '').replace('}', '').strip()


def _text_grid(doc, cell=5000):
    grid = defaultdict(list)
    for e in doc.modelspace():
        if e.dxftype() not in ('TEXT', 'MTEXT'):
            continue
        try:
            s = e.dxf.text if e.dxftype() == 'TEXT' else e.text
            q = e.dxf.insert
        except Exception:
            continue
        s = _clean_label(s)
        if not s or not re.search(r'\d', s):
            continue
        grid[(int(math.floor(q.x / cell)), int(math.floor(q.y / cell)))].append((q.x, q.y, s))
    return grid


def _near_labels(grid, x, y, radius=5000, cell=5000):
    bx = int(math.floor(x / cell)); by = int(math.floor(y / cell))
    r = int(math.ceil(radius / cell)) + 1
    out = []
    for ix in range(bx - r, bx + r + 1):
        for iy in range(by - r, by + r + 1):
            for tx, ty, s in grid.get((ix, iy), ()):
                d = math.hypot(tx - x, ty - y)
                if d <= radius:
                    out.append((d, s))
    out.sort(key=lambda t: t[0])
    return out


def _parse_size(kind, labels):
    for d, s in labels:
        if kind == 'pipe':
            m = _PIPE_SIZE_RE.search(s)
            if m:
                v = int(m.group(1))
                if 8 <= v <= 400:
                    return {'diameter_mm': v, 'label': s, 'label_dist_mm': round(d, 1)}
        elif kind in ('duct', 'tray'):
            m = _RECT_SIZE_RE.search(s)
            if m:
                a, b = int(m.group(1)), int(m.group(2))
                if 40 <= a <= 3000 and 20 <= b <= 2000:
                    return {'width_mm': a, 'height_mm': b, 'label': s,
                            'label_dist_mm': round(d, 1)}
        elif kind == 'cable':
            m = _SC_SIZE_RE.search(s) or _PIPE_SIZE_RE.search(s)
            if m:
                v = int(m.group(1))
                if 8 <= v <= 200:
                    return {'diameter_mm': v, 'label': s, 'label_dist_mm': round(d, 1)}
    return None


def kind_of(layer):
    s = (layer or '').upper()
    if 'DUCT' in s:
        if '风口' in layer:
            return 'terminal'
        if '设备' in layer:
            return 'equipment'
        return 'duct'
    if 'VALVE' in s or '阀门' in layer:
        return 'valve'
    if 'LVTRY' in s or '洁具' in layer or 'SANITARY' in s:
        return 'fixture'
    if 'CABLETRAY' in s or 'TRAY' in s:
        return 'tray'
    if 'WIRE' in s or 'CABLE' in s:
        return 'cable'
    if 'PIPE' in s or 'VPIPE' in s or 'VRV' in s:
        return 'pipe'
    if 'LIGHT' in s or 'LAMP' in s or '照明' in layer:
        return 'light'
    if 'EQUIP' in s or s.startswith('EQ-') or 'EQ-' in s:
        return 'equipment'
    return None


def keep_mep_layer(layer):
    s = (layer or '').upper()
    if any(x in s for x in ('TEXT', 'DIM_', 'DIM-', 'DIMENSION', 'HATCH', 'LEAD', 'SYMB', 'TAG')):
        return False
    # 风管只取管/中心线/风口/阀门/设备，排除法兰/端线/标注
    if 'DUCT' in s:
        if '风口' in layer or '设备' in layer:
            return True
        return (('新风管' in layer) or ('排风管' in layer) or ('中心线' in layer)
                or ('风管' in layer)) and not any(x in layer for x in ('法兰', '阀门', '端线', '标注'))
    return kind_of(layer) is not None


def source_dwg_name(path):
    """把 DXF 文件名归一回源 DWG 名（如 orig_3-给排水.dxf / 4-暖通_t3.dxf -> 3-给排水.dwg）。"""
    b = os.path.basename(path)
    b = re.sub(r'\.dxf$', '', b, flags=re.I)
    b = re.sub(r'^orig_', '', b)
    b = re.sub(r'_(t3|t9|orig|min|r2013|current_tch)$', '', b, flags=re.I)
    return b + '.dwg'


def read_dxf(path):
    doc = ezdxf.readfile(path)
    msp = doc.modelspace()
    grid = _text_grid(doc)
    out = []
    for e in msp:
        layer = getattr(e.dxf, 'layer', '0')
        if not keep_mep_layer(layer) and layer.upper() not in ('BEAM',):
            continue
        t = e.dxftype()
        if t not in ('LINE', 'LWPOLYLINE', 'POLYLINE', 'ARC', 'CIRCLE', 'INSERT'):
            continue
        pts = entity_points(e)
        if not pts:
            continue
        xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
        kind = kind_of(layer)
        center = ((min(xs) + max(xs)) / 2.0, (min(ys) + max(ys)) / 2.0)
        rec = {
            'etype': t, 'layer': layer, 'kind': kind,
            'handle': getattr(e.dxf, 'handle', None) or '',
            'source_file': source_dwg_name(path),
            'pts': pts, 'bbox': (min(xs), min(ys), max(xs), max(ys)),
            'center': center,
            'block': getattr(e.dxf, 'name', None) if t == 'INSERT' else None,
        }
        if kind in ('pipe', 'duct', 'tray', 'cable'):
            sz = _parse_size(kind, _near_labels(grid, center[0], center[1]))
            if sz:
                rec['size'] = sz
        out.append(rec)
    return out


def floor_of_title(s):
    s = s or ''
    if re.search(r'地下一层|负一层|地下层', s):
        return 'B1'
    for n in range(1, 6):
        if f'{["一","二","三","四","五"][n-1]}层' in s:
            return f'L{n}'
    if re.search(r'设备层|机房层|屋面|屋顶', s):
        return 'RF'
    return None


def system_of_title(s, discipline):
    s = s or ''
    if discipline == 'hvac':
        if '通风' in s or '排烟' in s:
            return 'vent'
        if '空调' in s:
            return 'ac'
        if '地热' in s or '地暖' in s:
            return 'floorheat'
        if '采暖' in s:
            return 'heat'
    if discipline == 'elec':
        if '自动报警' in s or '火灾报警' in s:
            return 'firealarm'
        if '弱电' in s:
            return 'weak'
        if '照明' in s:
            return 'lighting'
        if '动力' in s or '配电' in s:
            return 'power'
    return 'general'


def load_align_points(path):
    """读取层/系统 -> [源图 x, y] 的对齐点 JSON。"""
    if not path:
        return None
    data = json.load(open(path, encoding='utf-8'))
    return {str(k): {str(sk): (float(v[0]), float(v[1])) for sk, v in sv.items()}
            for k, sv in data.items() if isinstance(sv, dict)}


def title_cells(path, discipline, entities, align_points=None):
    """按平面标题裁切。HVAC/电气平面都在标题上方。"""
    doc = ezdxf.readfile(path)
    titles = []
    for e in doc.modelspace():
        if e.dxftype() not in ('TEXT', 'MTEXT'):
            continue
        try:
            s = e.dxf.text if e.dxftype() == 'TEXT' else e.text
            q = e.dxf.insert
        except Exception:
            continue
        if not s or '平面图' not in s:
            continue
        fk = floor_of_title(s)
        if not fk:
            continue
        if discipline == 'hvac' and not re.search(r'通风|空调|采暖|地热|地暖|排烟', s):
            continue
        if discipline == 'elec' and not re.search(r'动力|配电|照明|弱电|自动报警|消防', s):
            continue
        titles.append((fk, system_of_title(s, discipline), s, q.x, q.y))
    cells = []
    for fk, sysname, s, tx, ty in titles:
        x0, x1 = tx - 70000, tx + 70000
        y0, y1 = ty + 3000, ty + 60000
        sel = []
        for e in entities:
            # 用实体中心/任一点在窗口内；用中心避免超长系统线
            cx, cy = e['center']
            if x0 <= cx <= x1 and y0 <= cy <= y1:
                sel.append(e)
        if not sel:
            continue
        xs = [p[0] for e in sel for p in e['pts']]
        ys = [p[1] for e in sel for p in e['pts']]
        bbox = (min(xs), min(ys), max(xs), max(ys))
        if abs(bbox[2] - bbox[0]) < 1000 or abs(bbox[3] - bbox[1]) < 1000:
            continue
        cells.append({'level': fk, 'system': sysname, 'title': s,
                      'source_bbox': bbox, 'ents': sel, 'discipline': discipline})
    # 同一 (楼层, 系统) 取内容最多的一张；目录/表格标题没有内容会被上面跳过
    best = {}
    for c in cells:
        k = (c['level'], c['system'])
        if k not in best or len(c['ents']) > len(best[k]['ents']):
            best[k] = c
    out = [best[k] for k in sorted(best)]
    if align_points:
        for c in out:
            p = align_points.get(c['level'], {}).get(c['system'])
            if p:
                c['align'] = (float(p[0]), float(p[1]))
    return out


def plumbing_cells(path, entities, align_points=None):
    """给排水平面：有对齐点时按 left/right 两列、逐层裁切并保留各自对齐点；
    没有对齐点时保留旧的 B1/TYP 双带兜底。"""
    if not align_points:
        plans = [('B1', -640000, -590000), ('TYP', -470000, -350000)]
        cells = []
        for tag, y0, y1 in plans:
            sel = [e for e in entities
                   if 6250000 <= e['center'][0] <= 7050000 and y0 <= e['center'][1] < y1]
            if not sel:
                continue
            xs = [p[0] for e in sel for p in e['pts']]
            ys = [p[1] for e in sel for p in e['pts']]
            bbox = (min(xs), min(ys), max(xs), max(ys))
            if abs(bbox[2] - bbox[0]) < 1000 or abs(bbox[3] - bbox[1]) < 1000:
                continue
            levels = ['B1'] if tag == 'B1' else ['L1', 'L2', 'L3', 'L4', 'L5', 'RF']
            for lv in levels:
                cells.append({'level': lv, 'system': 'plumbing', 'title': f'{lv} 给排水',
                              'source_bbox': bbox, 'ents': sel, 'discipline': 'plumbing'})
        return cells
    cells = []
    for lv, mp in align_points.items():
        if not isinstance(mp, dict):
            continue
        for key, p in sorted(mp.items()):
            if not isinstance(p, (list, tuple)) or len(p) < 2:
                continue
            px, py = float(p[0]), float(p[1])
            sel = [e for e in entities
                   if px - 10000 <= e['center'][0] <= px + 120000
                   and py - 3000 <= e['center'][1] <= py + 50000]
            if not sel:
                continue
            xs = [q[0] for e in sel for q in e['pts']]
            ys = [q[1] for e in sel for q in e['pts']]
            bbox = (min(xs), min(ys), max(xs), max(ys))
            if abs(bbox[2] - bbox[0]) < 1000 or abs(bbox[3] - bbox[1]) < 1000:
                continue
            cells.append({'level': lv, 'system': 'plumbing',
                          'title': f'{lv} 给排水 {key}', 'source_bbox': bbox,
                          'ents': sel, 'discipline': 'plumbing', 'align': (px, py)})
    return cells


def mesh_box(verts, faces, p1, p2, w, h):
    """沿 p1->p2 的矩形盒。"""
    ux, uy, uz = p2[0]-p1[0], p2[1]-p1[1], p2[2]-p1[2]
    ln = math.sqrt(ux*ux + uy*uy + uz*uz)
    if ln < 1e-6:
        return
    u = (ux/ln, uy/ln, uz/ln)
    if abs(uz) > 0.99:
        n = (1.0, 0.0, 0.0)
    else:
        nl = math.sqrt(uy*uy + ux*ux)
        n = (-uy/nl, ux/nl, 0.0)
    b = (u[1]*n[2]-u[2]*n[1], u[2]*n[0]-u[0]*n[2], u[0]*n[1]-u[1]*n[0])
    base = len(verts)
    for p in (p1, p2):
        for sn, sb in ((-1, -1), (1, -1), (1, 1), (-1, 1)):
            verts.append((p[0]+n[0]*w/2*sn+b[0]*h/2*sb,
                          p[1]+n[1]*w/2*sn+b[1]*h/2*sb,
                          p[2]+n[2]*w/2*sn+b[2]*h/2*sb))
    for f in ((0,1,2,3), (4,7,6,5), (0,4,5,1), (1,5,6,2), (2,6,7,3), (3,7,4,0)):
        faces.append(tuple(base+i for i in f))


def mesh_cylinder(verts, faces, p1, p2, radius, sides=6):
    ux, uy, uz = p2[0]-p1[0], p2[1]-p1[1], p2[2]-p1[2]
    ln = math.sqrt(ux*ux + uy*uy + uz*uz)
    if ln < 1e-6:
        return
    u = (ux/ln, uy/ln, uz/ln)
    if abs(uz) > 0.99:
        n = (1.0, 0.0, 0.0)
    else:
        nl = math.sqrt(uy*uy + ux*ux)
        n = (-uy/nl, ux/nl, 0.0)
    b = (u[1]*n[2]-u[2]*n[1], u[2]*n[0]-u[0]*n[2], u[0]*n[1]-u[1]*n[0])
    base = len(verts)
    for p in (p1, p2):
        for i in range(sides):
            a = math.tau * i / sides
            verts.append((p[0] + (n[0]*math.cos(a) + b[0]*math.sin(a))*radius,
                          p[1] + (n[1]*math.cos(a) + b[1]*math.sin(a))*radius,
                          p[2] + (n[2]*math.cos(a) + b[2]*math.sin(a))*radius))
    for i in range(sides):
        j = (i + 1) % sides
        faces.append((base+i, base+j, base+sides+j, base+sides+i))
    # caps (triangle fan)
    for i in range(1, sides - 1):
        faces.append((base, base+i, base+i+1))
        faces.append((base+sides, base+sides+i+1, base+sides+i))


def mesh_axis_box(verts, faces, cx, cy, z0, w, d, h):
    base = len(verts)
    for z in (z0, z0+h):
        for sy in (-1, 1):
            for sx in (-1, 1):
                verts.append((cx+sx*w/2, cy+sy*d/2, z))
    for f in ((0,1,3,2), (4,6,7,5), (0,2,6,4), (1,5,7,3), (0,4,5,1), (2,3,7,6)):
        faces.append(tuple(base+i for i in f))

# ---------------------------------------------------------------- IFC


def dedupe_mesh(verts, faces):
    """合并重复顶点，减小 IFC 体积。"""
    keymap = {}; nv = []; nf = []
    for v in verts:
        k = (round(v[0], 4), round(v[1], 4), round(v[2], 4))
        idx = keymap.get(k)
        if idx is None:
            idx = len(nv); keymap[k] = idx; nv.append(v)
    for f in faces:
        try:
            idx = [keymap[(round(verts[i][0], 4), round(verts[i][1], 4), round(verts[i][2], 4))] for i in f]
            if len(set(idx)) < 3:
                continue
            # Newell 法向面积，剔除退化面（web-ifc TriangulateBounds 会报错）
            nx = ny = nz = 0.0
            m = len(idx)
            for j in range(m):
                a = nv[idx[j]]; b = nv[idx[(j + 1) % m]]
                nx += (a[1] - b[1]) * (a[2] + b[2])
                ny += (a[2] - b[2]) * (a[0] + b[0])
                nz += (a[0] - b[0]) * (a[1] + b[1])
            if (nx*nx + ny*ny + nz*nz) < 1e-10:
                continue
            nf.append(tuple(idx))
        except Exception:
            pass
    return nv, nf


_DETAIL_CACHE = {}


def _typed_props(props):
    out = {}
    for k, v in (props or {}).items():
        if isinstance(v, bool):
            out[k] = bool(v)
        elif isinstance(v, (int, float)):
            out[k] = float(v)
        else:
            out[k] = str(v)
    return out


def _detail_cache(model):
    return _DETAIL_CACHE.setdefault(id(model), {'mat': {}, 'type': {}})


def _ensure_material(model, name):
    cache = _detail_cache(model)['mat']
    if name not in cache:
        cache[name] = model.createIfcMaterial(name)
    return cache[name]


def _ensure_type(model, cls, name, predefined=None):
    cache = _detail_cache(model)['type']
    key = (cls, name, predefined)
    if key not in cache:
        if predefined:
            cache[key] = root.create_entity(model, ifc_class=cls, name=name,
                                            predefined_type=predefined)
        else:
            cache[key] = root.create_entity(model, ifc_class=cls, name=name)
    return cache[key]


def _fire_red_style(model):
    cache = _detail_cache(model)
    if 'fire_red' not in cache:
        st = style_api.add_style(model, name='FirePipeRed')
        style_api.add_surface_style(
            model, style=st, ifc_class='IfcSurfaceStyleShading',
            attributes={'SurfaceColour': {'Red': 1.0, 'Green': 0.0, 'Blue': 0.0},
                        'Transparency': 0.0})
        cache['fire_red'] = st
    return cache['fire_red']


def paint_fire_pipe(model, prod):
    """给消防管道（IfcPipeSegment）加红色 IfcStyledItem 表面样式。"""
    rep_shape = getattr(prod, 'Representation', None)
    if not rep_shape:
        return
    st = _fire_red_style(model)
    for rep in getattr(rep_shape, 'Representations', []) or []:
        style_api.assign_representation_styles(
            model, shape_representation=rep, styles=[st],
            replace_previous_same_type_style=True)


def _is_fire_pipe(cell, e):
    if e.get('kind') != 'pipe' or cell.get('discipline') != 'plumbing':
        return False
    layer = e.get('layer', '')
    block = e.get('block') or ''
    return _is_fire_layer(layer, block) or ('排烟' in layer)


def _apply_product_detail(model, prod, material=None, common_psets=None,
                          qto_name=None, qto=None, type_cls=None,
                          type_name=None, predefined=None):
    if material:
        mat = _ensure_material(model, material)
        model.createIfcRelAssociatesMaterial(ifcopenshell.guid.new(), None, None,
                                             None, [prod], mat)
    if type_cls and type_name:
        t = _ensure_type(model, type_cls, type_name, predefined)
        type_api.assign_type(model, related_objects=[prod], relating_type=t)
    for pname, props in (common_psets or []):
        if not props:
            continue
        ps = pset_api.add_pset(model, product=prod, name=pname)
        pset_api.edit_pset(model, pset=ps, properties=_typed_props(props))
    if qto_name and qto:
        q = pset_api.add_qto(model, product=prod, name=qto_name)
        pset_api.edit_qto(model, qto=q, properties={k: float(v) for k, v in qto.items()})


def _polyline_length(pts):
    ln = 0.0
    for i in range(len(pts) - 1):
        a, b = pts[i], pts[i + 1]
        dx = b[0] - a[0]; dy = b[1] - a[1]
        dz = (b[2] if len(b) > 2 else 0.0) - (a[2] if len(a) > 2 else 0.0)
        ln += math.sqrt(dx * dx + dy * dy + dz * dz)
    return ln


def _default_pipe_mm(layer, discipline):
    l = layer or ''
    if '污水' in l or '废水' in l:
        return 110
    if '消防' in l:
        return 100
    if '喷淋' in l:
        return 25
    if '热给水' in l:
        return 40
    if '给水' in l:
        return 40
    if '地暖' in l:
        return 16
    if '暖供' in l or '暖回' in l:
        return 32
    if '冷凝' in l:
        return 25
    if 'VRV' in l.upper():
        return 22
    return 50 if discipline == 'plumbing' else 25


def _default_rect_mm(kind, layer):
    if kind == 'tray':
        return 200, 100
    l = layer or ''
    if '排烟' in l:
        return 800, 400
    if '新风' in l:
        return 800, 320
    if '排风' in l:
        return 630, 250
    return 800, 320


def _entity_size(e, cell):
    kind = e.get('kind')
    raw = e.get('size') or {}
    layer = e.get('layer', '')
    disc = cell.get('discipline', '')
    if kind == 'pipe':
        d = raw.get('diameter_mm') or _default_pipe_mm(layer, disc)
        return {'shape': 'round', 'diameter_mm': float(d), 'label': raw.get('label')}
    if kind in ('duct', 'tray'):
        dw, dh = _default_rect_mm(kind, layer)
        w = raw.get('width_mm') or dw
        h = raw.get('height_mm') or dh
        return {'shape': 'rect', 'width_mm': float(w), 'height_mm': float(h),
                'label': raw.get('label')}
    if kind == 'cable':
        d = raw.get('diameter_mm') or 16
        return {'shape': 'round', 'diameter_mm': float(d), 'label': raw.get('label')}
    return {}


def _material_name(kind, layer, system, discipline):
    l = layer or ''
    if kind in ('duct', 'tray'):
        return 'Galvanized Steel'
    if kind == 'cable':
        return 'Copper'
    if kind == 'pipe':
        if '污水' in l or '废水' in l:
            return 'PVC-U'
        if '消防' in l or '喷淋' in l:
            return 'Galvanized Steel'
        if '地暖' in l:
            return 'PEX'
        if '暖' in l:
            return 'Carbon Steel'
        if 'VRV' in l.upper() or '冷' in l:
            return 'Copper'
        if '给水' in l:
            return 'PPR'
        return 'PPR' if discipline == 'plumbing' else 'Carbon Steel'
    if kind == 'light':
        return 'Aluminum'
    return 'Steel'


def _box_spec(kind, e, cell):
    layer = e.get('layer', '')
    l = layer.upper()
    block = e.get('block') or ''
    disc = cell.get('discipline', '')
    if kind == 'light' or (kind == 'equipment' and disc == 'elec'
                           and ('照明' in layer or '照明' in block or 'LIGHT' in l)):
        return {'cls': 'IfcLightFixture', 'w': 0.6, 'd': 0.6, 'h': 0.12, 'z': 2.8,
                'category': 'LightingFixture', 'material': 'Aluminum',
                'hint': block or layer}
    if kind == 'fixture':
        return {'cls': 'IfcSanitaryTerminal', 'w': 0.6, 'd': 0.5, 'h': 0.8, 'z': 0.0,
                'category': 'SanitaryTerminal', 'material': 'Ceramic',
                'hint': block or layer}
    if kind == 'terminal':
        return {'cls': 'IfcFlowTerminal', 'w': 0.6, 'd': 0.6, 'h': 0.12, 'z': 2.8,
                'category': 'AirTerminal' if disc == 'hvac' else 'FlowTerminal',
                'material': 'Aluminum' if disc == 'hvac' else 'Steel',
                'hint': block or layer}
    if kind == 'valve':
        return {'cls': 'IfcValve', 'w': 0.2, 'd': 0.2, 'h': 0.2, 'z': 1.2,
                'category': 'Valve', 'material': 'Brass', 'hint': block or layer}
    if disc == 'elec':
        if '箱柜' in layer or '配电' in layer:
            return {'cls': 'IfcElectricDistributionBoard', 'w': 0.8, 'd': 0.4, 'h': 1.8,
                    'z': 0.0, 'category': 'DistributionBoard', 'material': 'Steel',
                    'hint': block or layer}
        if '插座' in layer:
            return {'cls': 'IfcOutlet', 'w': 0.12, 'd': 0.08, 'h': 0.12,
                    'z': 0.3, 'category': 'Outlet', 'material': 'PVC',
                    'hint': block or layer}
        if '消防' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.4, 'd': 0.4, 'h': 0.4,
                    'z': 2.5, 'category': 'FireDevice', 'material': 'Steel',
                    'hint': block or layer}
        if '动力' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.5, 'd': 0.5, 'h': 1.2,
                    'z': 0.0, 'category': 'PowerEquipment', 'material': 'Steel',
                    'hint': block or layer}
        if '通讯' in layer or '安防' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.4, 'd': 0.4, 'h': 0.4,
                    'z': 2.5, 'category': 'LowVoltageDevice', 'material': 'Plastic',
                    'hint': block or layer}
        return {'cls': 'IfcFurnishingElement', 'w': 0.4, 'd': 0.4, 'h': 0.8, 'z': 0.0,
                'category': 'ElectricalEquipment', 'material': 'Steel',
                'hint': block or layer}
    if disc == 'hvac':
        if '分集水器' in layer:
            return {'cls': 'IfcFurnishingElement', 'w': 0.8, 'd': 0.25, 'h': 0.8,
                    'z': 0.3, 'category': 'Manifold', 'material': 'Stainless Steel',
                    'hint': block or layer}
        if '风口' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.6, 'd': 0.6, 'h': 0.12, 'z': 2.8,
                    'category': 'AirTerminal', 'material': 'Aluminum',
                    'hint': block or layer}
        if '设备' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.8, 'd': 0.8, 'h': 0.8, 'z': 0.0,
                    'category': 'HVACEquipment', 'material': 'Steel',
                    'hint': block or layer}
        return {'cls': 'IfcFurnishingElement', 'w': 0.6, 'd': 0.6, 'h': 1.2, 'z': 0.0,
                'category': 'HVACEquipment', 'material': 'Steel',
                'hint': block or layer}
    if disc == 'plumbing':
        if '给水' in layer:
            return {'cls': 'IfcFlowTerminal', 'w': 0.6, 'd': 0.5, 'h': 0.8, 'z': 0.0,
                    'category': 'WaterEquipment', 'material': 'Stainless Steel',
                    'hint': block or layer}
        return {'cls': 'IfcFurnishingElement', 'w': 0.5, 'd': 0.5, 'h': 0.8, 'z': 0.0,
                'category': 'PlumbingEquipment', 'material': 'Steel',
                'hint': block or layer}
    return {'cls': 'IfcFurnishingElement', 'w': 0.5, 'd': 0.5, 'h': 0.8, 'z': 0.0,
            'category': 'Equipment', 'material': 'Steel', 'hint': block or layer}


def add_product(model, storey, ctx, cls, name, verts, faces, pset,
                material=None, common_psets=None, qto_name=None, qto=None,
                type_cls=None, type_name=None, predefined=None):
    prod = root.create_entity(model, ifc_class=cls, name=name)
    axis = model.createIfcAxis2Placement3D(model.createIfcCartesianPoint((0., 0., 0.)))
    prod.ObjectPlacement = model.createIfcLocalPlacement(storey.ObjectPlacement, axis)
    rep = geom.add_mesh_representation(model, context=ctx, vertices=[verts], faces=[faces])
    if getattr(rep, 'RepresentationIdentifier', None) is None:
        rep.RepresentationIdentifier = 'Body'
    geom.assign_representation(model, product=prod, representation=rep)
    spatial.assign_container(model, products=[prod], relating_structure=storey)
    if pset:
        ps = pset_api.add_pset(model, product=prod, name='AT_BIM')
        pset_api.edit_pset(model, pset=ps, properties=_typed_props(pset))
    _apply_product_detail(model, prod, material=material, common_psets=common_psets,
                          qto_name=qto_name, qto=qto, type_cls=type_cls,
                          type_name=type_name, predefined=predefined)
    return prod


def add_swept_product(model, storey, ctx, cls, name, pts, radius, pset,
                      material=None, common_psets=None, qto_name=None, qto=None,
                      type_cls=None, type_name=None, predefined=None):
    """用 IfcSweptDiskSolid 表达单根管线，体积小、可逐个选择。"""
    prod = root.create_entity(model, ifc_class=cls, name=name)
    axis = model.createIfcAxis2Placement3D(model.createIfcCartesianPoint((0., 0., 0.)))
    prod.ObjectPlacement = model.createIfcLocalPlacement(storey.ObjectPlacement, axis)
    cps = [model.createIfcCartesianPoint((float(p[0]), float(p[1]), float(p[2]))) for p in pts]
    directrix = model.createIfcPolyline(cps)
    item = model.createIfcSweptDiskSolid(directrix, float(radius), None, None, None)
    rep = model.createIfcShapeRepresentation(ctx, 'Body', 'AdvancedSweptSolid', [item])
    prod.Representation = model.createIfcProductDefinitionShape(None, None, [rep])
    spatial.assign_container(model, products=[prod], relating_structure=storey)
    if pset:
        ps = pset_api.add_pset(model, product=prod, name='AT_BIM')
        pset_api.edit_pset(model, pset=ps, properties=_typed_props(pset))
    _apply_product_detail(model, prod, material=material, common_psets=common_psets,
                          qto_name=qto_name, qto=qto, type_cls=type_cls,
                          type_name=type_name, predefined=predefined)
    return prod


def transform_cell(cell, target, scale_mode='bbox'):
    sx0, sy0, sx1, sy1 = [v * MM for v in cell['source_bbox']]
    tx0, ty0, _, tx1, ty1, _ = target['local']
    sw, sh = max(sx1-sx0, 1e-6), max(sy1-sy0, 1e-6)
    tw, th = max(tx1-tx0, 1e-6), max(ty1-ty0, 1e-6)
    if scale_mode == 'point':
        # 每张平面自己的「对齐点」是源图 1-A 轴交点；直接映射到建筑同一交点。
        if not cell.get('align') or not target.get('align'):
            raise RuntimeError(f'{cell.get("level")}/{cell.get("system")}: 缺少对齐点')
        scale = 1.0
        sax, say = cell['align']
        tax, tay = target['align']
        def fp(p):
            return (tax + p[0] * MM - sax * MM,
                    tay + p[1] * MM - say * MM)
        return fp, scale
    if scale_mode == 'fixed':
        scale = 1.0
        tcx, tcy = target.get('mep_center', ((tx0+tx1)/2, (ty0+ty1)/2))
    elif scale_mode == 'common':
        # 所有楼层使用同一个建筑参考框；B1 使用北侧对齐框
        cb = target.get('mep_frame', target.get('common', [tx0, ty0, tx1, ty1]))
        cw, ch = max(cb[2]-cb[0], 1e-6), max(cb[3]-cb[1], 1e-6)
        scale = min(cw/sw, ch/sh)
        tcx, tcy = target.get('mep_center', ((cb[0]+cb[2])/2, (cb[1]+cb[3])/2))
    else:
        scale = min(tw/sw, th/sh)
        tcx, tcy = (tx0+tx1)/2, (ty0+ty1)/2
    scx, scy = (sx0+sx1)/2, (sy0+sy1)/2
    def f(p):
        return (tcx + (p[0]*MM - scx)*scale, tcy + (p[1]*MM - scy)*scale)
    return f, scale


def make_skeleton(arch_path, targets, title):
    """建立只含项目/场地/建筑/楼层的轻量 IFC，用于按专业拆分。"""
    old = ifcopenshell.open(arch_path)
    m = project_api.create_file('IFC4')
    proj = root.create_entity(m, 'IfcProject', name=title)
    length = unit_api.add_si_unit(m, 'LENGTHUNIT')
    area = unit_api.add_si_unit(m, 'AREAUNIT')
    vol = unit_api.add_si_unit(m, 'VOLUMEUNIT')
    unit_api.assign_unit(m, units=[length, area, vol])
    ctx = context_api.add_context(m, context_type='Model',
                                  context_identifier='Body', target_view='MODEL_VIEW')
    site = root.create_entity(m, 'IfcSite', name='Site')
    bld = root.create_entity(m, 'IfcBuilding', name='Building')
    aggregate_api.assign_object(m, products=[site], relating_object=proj)
    aggregate_api.assign_object(m, products=[bld], relating_object=site)
    new_targets = {}
    for name, t in sorted(targets.items(), key=lambda kv: kv[1]['elev']):
        st = root.create_entity(m, 'IfcBuildingStorey', name=name)
        st.Elevation = t['elev']
        src_st = t['storey']
        M = placement.get_local_placement(src_st.ObjectPlacement)
        pt = m.createIfcCartesianPoint((float(M[0, 3]), float(M[1, 3]), float(M[2, 3])))
        ax = m.createIfcAxis2Placement3D(pt)
        st.ObjectPlacement = m.createIfcLocalPlacement(None, ax)
        aggregate_api.assign_object(m, products=[st], relating_object=bld)
        nt = dict(t)
        nt['storey'] = st
        new_targets[name] = nt
    return m, new_targets, ctx


def write_split_files(args, model, targets, ctx, cells, structure_entities, struct_points=None, sprinkler_data=None):
    """按专业拆分：建筑、结构、给排水、消防、暖通、通风、电气、监控。"""
    os.makedirs(args.split_dir, exist_ok=True)
    # 建筑：纯建筑（结构梁单独 structure.ifc）
    arch_out = os.path.join(args.split_dir, 'architecture.ifc')
    shutil.copyfile(args.arch, arch_out)
    am, atargets = floor_targets(arch_out)
    actx = get_context(am, 'Model', 'Body', 'MODEL_VIEW') or get_context(am, 'Model')
    enrich_architecture(am)
    am.write(arch_out)
    print('  architecture.ifc: architecture only', flush=True)
    # 结构：仅结构梁
    sm, stargets, sctx = make_skeleton(args.arch, targets, '广诚商务广场 - 结构')
    nb = add_structure_beams_detail(sm, stargets, sctx, args.struct,
                                    structure_entities, struct_points)
    sm.write(os.path.join(args.split_dir, 'structure.ifc'))
    print(f'  structure.ifc: beams={nb}', flush=True)
    # MEP 专业：每个实体只归入一个拆分专业
    split_defs = [
        ('plumbing', 'plumbing.ifc', '给排水（生活给排水）'),
        ('fire-protection', 'fire-protection.ifc', '消防（消防水/喷淋/火灾报警）'),
        ('hvac', 'hvac.ifc', '暖通（空调/采暖/地热）'),
        ('ventilation', 'ventilation.ifc', '通风/排烟'),
        ('electrical', 'electrical.ifc', '电气（强电/照明/动力）'),
        ('monitoring', 'monitoring.ifc', '监控/弱电/安防/通讯'),
    ]
    for key, fn, cn in split_defs:
        dm, dt, dctx = make_skeleton(args.arch, targets, f'广诚商务广场 - {cn}')
        n = 0
        for c in cells:
            flt = lambda cell, ent, k=key: entity_matches_split(cell, ent, k)
            n += add_mep_cell_detail(dm, dt, dctx, c, entity_filter=flt)
        if key == 'fire-protection' and sprinkler_data:
            n += add_sprinkler_system(dm, dt, dctx, sprinkler_data)
        out = os.path.join(args.split_dir, fn)
        dm.write(out)
        print(f'  {fn}: {n}', flush=True)


def mep_scale_mode(cell):
    """有 IFC 对齐点时按点平移；否则 B1 用北侧框，HVAC/电气 1:1，给排水公共框缩放。"""
    if cell.get('align'):
        return 'point'
    if cell.get('level') == 'B1':
        return 'bbox'
    return 'fixed' if cell.get('discipline') in ('hvac', 'elec') else 'common'


def add_mep_cell(model, targets, ctx, cell):
    """保留旧入口；现在统一走逐根详细生成，保证非 --detail 也有一致细节。"""
    return add_mep_cell_detail(model, targets, ctx, cell)


def add_mep_cell_detail(model, targets, ctx, cell, entity_filter=None):
    """逐根生成详细 MEP：管线按真实/默认管径圆管，风管/桥架矩形，设备按类别建模，
    并写入 AT_BIM + 标准 Pset、IfcMaterial、类型和工程量。"""
    lv = cell['level']; target = targets.get(lv)
    if not target:
        return 0
    f, scale = transform_cell(cell, target, mep_scale_mode(cell))
    st = target['storey']
    count = 0
    disc = cell.get('discipline', '')
    system = cell.get('system', '')
    for e in cell['ents']:
        if entity_filter is not None and not entity_filter(cell, e):
            continue
        kind = e.get('kind')
        if kind is None:
            continue
        if kind == 'fixture' and disc != 'plumbing':
            continue
        if kind in ('equipment', 'light', 'fixture', 'terminal', 'valve'):
            pts = e.get('pts') or []
            if not pts:
                continue
            p = f(pts[0])
            spec = _box_spec(kind, e, cell)
            verts, faces = [], []
            mesh_axis_box(verts, faces, p[0], p[1], spec['z'],
                          spec['w'], spec['d'], spec['h'])
            verts, faces = dedupe_mesh(verts, faces)
            name = f'{spec["cls"].replace("Ifc", "").lower()}-{system}-{lv}'
            pset = {
                'Discipline': disc, 'System': system, 'Level': lv,
                'SourceLayer': e.get('layer', ''), 'Approx': 'axis_box',
                'DWGFile': e.get('source_file', ''), 'DWGHandle': e.get('handle', ''),
                'DWGLayer': e.get('layer', ''), 'DWGType': e.get('etype', ''),
                'Category': spec['category'],
                'WidthM': spec['w'], 'DepthM': spec['d'], 'HeightM': spec['h'],
                'Material': spec['material'],
                'VolumeM3': spec['w'] * spec['d'] * spec['h'],
            }
            if e.get('block'):
                pset['BlockName'] = e['block']
            hint = spec.get('hint') or ''
            if hint and hint != spec['category'] and not e.get('block'):
                pset['TypeName'] = hint
            if e.get('layer'):
                pset['CategoryLayer'] = e['layer']
            add_product(model, st, ctx, spec['cls'], name, verts, faces, pset,
                        material=spec['material'])
            count += 1
            continue
        pts = [f(q) for q in (e.get('pts') or [])]
        if len(pts) < 2:
            continue
        z = {'duct': 2.6, 'pipe': 2.4, 'cable': 2.3, 'tray': 2.5}.get(kind)
        if z is None:
            continue
        if system == 'floorheat':
            z = 0.05
        elif system == 'vent':
            z = 2.7
        elif system == 'plumbing':
            z = 1.2
        pts3 = [(q[0], q[1], z) for q in pts]
        sz = _entity_size(e, cell)
        mat = _material_name(kind, e.get('layer', ''), system, disc)
        length = _polyline_length(pts3)
        if kind in ('duct', 'tray'):
            w = float(sz.get('width_mm') or (800 if kind == 'duct' else 200)) / 1000.0
            h = float(sz.get('height_mm') or (320 if kind == 'duct' else 100)) / 1000.0
            w = max(0.03, w); h = max(0.02, h)
            verts, faces = [], []
            for i in range(len(pts3) - 1):
                mesh_box(verts, faces, pts3[i], pts3[i + 1], w, h)
            verts, faces = dedupe_mesh(verts, faces)
            cls = 'IfcDuctSegment' if kind == 'duct' else 'IfcCableCarrierSegment'
            common_name = ('Pset_DuctSegmentCommon' if kind == 'duct'
                           else 'Pset_CableCarrierSegmentCommon')
            qto_name = ('Qto_DuctSegmentBaseQuantities' if kind == 'duct'
                        else 'Qto_CableCarrierSegmentBaseQuantities')
            type_cls = 'IfcDuctSegmentType' if kind == 'duct' else 'IfcCableCarrierSegmentType'
            predefined = 'RIGIDSEGMENT' if kind == 'duct' else 'CABLETRAYSEGMENT'
            type_name = f'{kind.upper()}-{int(round(w*1000))}x{int(round(h*1000))}-{mat}'
            pset = {
                'Discipline': disc, 'System': system, 'Level': lv,
                'SourceLayer': e.get('layer', ''), 'Approx': 'extruded_rect',
                'DWGFile': e.get('source_file', ''), 'DWGHandle': e.get('handle', ''),
                'DWGLayer': e.get('layer', ''), 'DWGType': e.get('etype', ''),
                'Shape': 'rect', 'WidthMM': w * 1000.0, 'HeightMM': h * 1000.0,
                'LengthM': length, 'Material': mat,
                'CrossSectionAreaM2': w * h, 'VolumeM3': length * w * h,
            }
            if sz.get('label'):
                pset['SizeLabel'] = sz['label']
            if e.get('etype'):
                pset['SourceType'] = e['etype']
            name = f'{kind}-{system}-{lv}-{int(round(w*1000))}x{int(round(h*1000))}'
            add_product(
                model, st, ctx, cls, name, verts, faces, pset,
                material=mat,
                common_psets=[(common_name, {
                    'Width': w, 'Height': h, 'Length': length, 'Material': mat})],
                qto_name=qto_name, qto={'Length': length, 'GrossVolume': length * w * h},
                type_cls=type_cls, type_name=type_name, predefined=predefined)
        else:
            diam_mm = float(sz.get('diameter_mm') or (50 if kind == 'pipe' else 16))
            radius = max(0.006, diam_mm / 2000.0)
            cls = 'IfcPipeSegment' if kind == 'pipe' else 'IfcCableSegment'
            common_name = ('Pset_PipeSegmentCommon' if kind == 'pipe'
                           else 'Pset_CableSegmentCommon')
            qto_name = ('Qto_PipeSegmentBaseQuantities' if kind == 'pipe'
                        else 'Qto_CableSegmentBaseQuantities')
            type_cls = 'IfcPipeSegmentType' if kind == 'pipe' else 'IfcCableSegmentType'
            predefined = 'RIGIDSEGMENT' if kind == 'pipe' else 'CABLE'
            type_name = f'{kind.upper()}-{mat}-{int(round(diam_mm))}mm'
            area = math.pi * radius * radius
            pset = {
                'Discipline': disc, 'System': system, 'Level': lv,
                'SourceLayer': e.get('layer', ''), 'Approx': 'swept_disk',
                'DWGFile': e.get('source_file', ''), 'DWGHandle': e.get('handle', ''),
                'DWGLayer': e.get('layer', ''), 'DWGType': e.get('etype', ''),
                'Shape': 'round', 'NominalDiameterMM': diam_mm,
                'LengthM': length, 'Material': mat,
                'CrossSectionAreaM2': area, 'VolumeM3': length * area,
            }
            if sz.get('label'):
                pset['SizeLabel'] = sz['label']
            if e.get('etype'):
                pset['SourceType'] = e['etype']
            name = f'{kind}-{system}-{lv}-{int(round(diam_mm))}mm'
            prod = add_swept_product(
                model, st, ctx, cls, name, pts3, radius, pset,
                material=mat,
                common_psets=[(common_name, {
                    'NominalDiameter': radius * 2.0, 'Material': mat, 'Length': length})],
                qto_name=qto_name, qto={'Length': length, 'GrossVolume': length * area},
                type_cls=type_cls, type_name=type_name, predefined=predefined)
            if kind == 'pipe' and _is_fire_pipe(cell, e):
                paint_fire_pipe(model, prod)
        count += 1
    return count


def _is_fire_layer(layer, block=''):
    s = (layer or '') + ' ' + (block or '')
    return any(k in s for k in ('消防', '喷淋', '报警', '防火', '消火栓'))


def _is_monitor_layer(layer, block=''):
    s = (layer or '') + ' ' + (block or '')
    return any(k in s for k in ('监控', '安防', '通讯', '弱电', '网络', '广播',
                                '电视', '电话', 'CCTV', '可视', 'BA-'))


def entity_matches_split(cell, e, split):
    """把每个 MEP 实体归入一个专业拆分文件；合模型仍保留全部。"""
    disc = cell.get('discipline', '')
    system = cell.get('system', '')
    layer = e.get('layer', '')
    block = e.get('block') or ''
    if disc == 'plumbing':
        fire = _is_fire_layer(layer, block) or ('排烟' in layer)
        if split == 'fire-protection':
            return fire
        if split == 'plumbing':
            return not fire
        return False
    if disc == 'hvac':
        if split == 'ventilation':
            return system == 'vent'
        if split == 'hvac':
            return system != 'vent'
        return False
    if disc == 'elec':
        fire = system == 'firealarm' or _is_fire_layer(layer, block)
        mon = system == 'weak' or _is_monitor_layer(layer, block)
        if split == 'fire-protection':
            return fire
        if split == 'monitoring':
            return mon and not fire
        if split == 'electrical':
            return not fire and not mon
        return False
    return False


def load_sprinkler_plans(path):
    if not path:
        return None
    return json.load(open(path, encoding='utf-8'))


def _sprinkler_pipe_dn(labels, x, y, default=25):
    best = None
    for lx, ly, text in labels or []:
        m = _PIPE_SIZE_RE.search(str(text))
        if not m:
            continue
        d = math.hypot(lx - x, ly - y)
        if d <= 5000 and (best is None or d < best[0]):
            v = int(m.group(1))
            if 15 <= v <= 300:
                best = (d, v)
    return best[1] if best else default


def add_sprinkler_system(model, targets, ctx, data):
    """从 sprinkler-plans.json 补喷淋系统：喷头 IfcFireSuppressionTerminal +
    红色 IfcPipeSegment 喷淋管。源坐标用右列各层对齐点 1:1 映射。"""
    if not data:
        return 0
    plans = data.get('plans', data)
    count = 0
    for lv, pdata in plans.items():
        target = targets.get(lv)
        if not target or not isinstance(pdata, dict):
            continue
        for col, cd in pdata.items():
            if not isinstance(cd, dict) or not cd.get('align'):
                continue
            align = tuple(cd['align'])
            cell = {'level': lv, 'discipline': 'fire-protection', 'system': 'sprinkler',
                    'align': align, 'source_bbox': (0, 0, 1, 1)}
            f, scale = transform_cell(cell, target, 'point')
            st = target['storey']
            labels = cd.get('labels') or []
            # sprinkler heads
            for h in cd.get('heads') or []:
                x, y = float(h[0]), float(h[1])
                nm = h[2] if len(h) > 2 and h[2] else '喷头'
                handle = h[3] if len(h) > 3 and h[3] else ''
                hlayer = h[4] if len(h) > 4 and h[4] else 'EQUIP_喷头'
                p = f((x, y))
                z = 2.80
                verts, faces = [], []
                mesh_axis_box(verts, faces, p[0], p[1], z - 0.04, 0.10, 0.10, 0.08)
                verts, faces = dedupe_mesh(verts, faces)
                pset = {
                    'Discipline': 'fire-protection', 'System': 'sprinkler',
                    'Level': lv, 'SourceLayer': hlayer, 'Approx': 'axis_box',
                    'DWGFile': '3-给排水.dwg', 'DWGHandle': handle, 'DWGLayer': hlayer,
                    'DWGType': h[5] if len(h) > 5 and h[5] else 'TCH_EQUIPMENT',
                    'Category': 'SprinklerHead', 'BlockName': nm,
                    'Material': 'Brass', 'WidthM': 0.10, 'DepthM': 0.10, 'HeightM': 0.08,
                    'Source': '3-给排水.dwg',
                }
                prod = add_product(model, st, ctx, 'IfcFireSuppressionTerminal',
                                   f'sprinkler-head-{lv}', verts, faces, pset,
                                   material='Brass')
                paint_fire_pipe(model, prod)
                count += 1
            # sprinkler pipes (each TCH_PIPE/LINE/LWPOLY segment)
            for seg in cd.get('pipes') or []:
                x1, y1, x2, y2 = [float(v) for v in seg[:4]]
                shandle = seg[4] if len(seg) > 4 and seg[4] else ''
                slayer = seg[5] if len(seg) > 5 and seg[5] else 'PIPE-喷淋'
                p1 = f((x1, y1)); p2 = f((x2, y2))
                pts3 = [(p1[0], p1[1], 2.80), (p2[0], p2[1], 2.80)]
                length = _polyline_length(pts3)
                dn = _sprinkler_pipe_dn(labels, (x1 + x2) / 2.0, (y1 + y2) / 2.0)
                radius = max(0.010, dn / 2000.0)
                area = math.pi * radius * radius
                pset = {
                    'Discipline': 'fire-protection', 'System': 'sprinkler',
                    'Level': lv, 'SourceLayer': slayer, 'Approx': 'swept_disk',
                    'DWGFile': '3-给排水.dwg', 'DWGHandle': shandle, 'DWGLayer': slayer,
                    'DWGType': seg[6] if len(seg) > 6 and seg[6] else 'TCH_PIPE',
                    'Shape': 'round', 'Category': 'SprinklerPipe',
                    'NominalDiameterMM': dn, 'LengthM': length,
                    'Material': 'Galvanized Steel',
                    'CrossSectionAreaM2': area, 'VolumeM3': length * area,
                    'Source': '3-给排水.dwg',
                }
                prod = add_swept_product(
                    model, st, ctx, 'IfcPipeSegment',
                    f'sprinkler-pipe-{lv}-{int(dn)}mm', pts3, radius, pset,
                    material='Galvanized Steel',
                    common_psets=[('Pset_PipeSegmentCommon', {
                        'NominalDiameter': radius * 2.0,
                        'Material': 'Galvanized Steel', 'Length': length})],
                    qto_name='Qto_PipeSegmentBaseQuantities',
                    qto={'Length': length, 'GrossVolume': length * area},
                    type_cls='IfcPipeSegmentType',
                    type_name=f'PIPE-Galvanized Steel-{int(dn)}mm',
                    predefined='RIGIDSEGMENT')
                paint_fire_pipe(model, prod)
                count += 1
    return count


def enrich_architecture(model):
    """给建筑构件补材质关联（不改变几何/placement/对齐）。"""
    for cls, mat in (('IfcWall', 'Concrete'), ('IfcColumn', 'Concrete'),
                     ('IfcSlab', 'Concrete'), ('IfcBeam', 'Concrete'),
                     ('IfcDoor', 'Wood'), ('IfcWindow', 'Glass')):
        for prod in model.by_type(cls):
            assoc = getattr(prod, 'HasAssociations', None) or []
            if any(a.is_a('IfcRelAssociatesMaterial') for a in assoc):
                continue
            _apply_product_detail(model, prod, material=mat)


def structure_beam_cells(path, entities, align_points=None):
    """按「顶梁配筋图」标题裁切各层梁线；有对齐点时只取对齐点所在楼层。
    标题窗口 ±70m 排除左侧板配筋图和右侧柱平面图。"""
    doc = ezdxf.readfile(path)
    titles = []
    for e in doc.modelspace():
        if e.dxftype() not in ('TEXT', 'MTEXT'):
            continue
        try:
            s = e.dxf.text if e.dxftype() == 'TEXT' else e.text
            q = e.dxf.insert
        except Exception:
            continue
        if s and '梁配筋图' in s:
            fk = floor_of_title(s)
            if fk:
                titles.append((fk, q.x, q.y))
    u = []; seen = set()
    for t in titles:
        if t[0] in seen: continue
        seen.add(t[0]); u.append(t)
    beam_ents = [e for e in entities if e['layer'].upper() == 'BEAM']
    cells = []
    for lv, tx, ty in u:
        ap = None
        if align_points is not None:
            ap = align_points.get(lv, {}).get('beam') if isinstance(align_points.get(lv), dict) else None
            if not ap:
                continue
        sel = [e for e in beam_ents
               if tx - 70000 <= e['center'][0] <= tx + 70000
               and ty + 3000 <= e['center'][1] <= ty + 60000]
        if not sel:
            continue
        xs = [p[0] for e in sel for p in e['pts']]
        ys = [p[1] for e in sel for p in e['pts']]
        cell = {'level': lv, 'source_bbox': (min(xs), min(ys), max(xs), max(ys)),
                'ents': sel}
        if ap:
            cell['align'] = (float(ap[0]), float(ap[1]))
        cells.append(cell)
    return cells


def add_structure_beams(model, targets, ctx, path, entities, align_points=None):
    """结构只补 BEAM；建筑 IFC 已有柱/板。按楼层合并成一根结构梁组。"""
    count = 0
    for cell in structure_beam_cells(path, entities, align_points):
        lv = cell['level']
        target = targets.get(lv)
        if not target: continue
        mode = 'point' if cell.get('align') else 'bbox'
        f, scale = transform_cell(cell, target, mode)
        st = target['storey']
        verts, faces = [], []
        for e in cell['ents']:
            pts = [f(p) for p in e['pts']]
            if len(pts) < 2: continue
            pts = [(p[0], p[1], -0.3) for p in pts]
            for i in range(len(pts)-1):
                mesh_box(verts, faces, pts[i], pts[i+1], 0.3, 0.6)
        if faces:
            verts, faces = dedupe_mesh(verts, faces)
            add_product(model, st, ctx, 'IfcBeam', f'BEAM-STRUCT-{lv}',
                        verts, faces,
                        {'Discipline': 'Structure', 'System': 'beam',
                         'SourceLayers': 'BEAM', 'Level': lv})
            count += 1
    return count


def add_structure_beams_detail(model, targets, ctx, path, entities, align_points=None):
    """逐根结构梁。"""
    count = 0
    for cell in structure_beam_cells(path, entities, align_points):
        lv = cell['level']
        target = targets.get(lv)
        if not target: continue
        mode = 'point' if cell.get('align') else 'bbox'
        f, scale = transform_cell(cell, target, mode)
        st = target['storey']
        for e in cell['ents']:
            pts = [f(p) for p in e['pts']]
            if len(pts) < 2: continue
            # 用方管表示梁，截面 0.3x0.6
            verts, faces = [], []
            pts3 = [(p[0], p[1], -0.3) for p in pts]
            for i in range(len(pts3)-1):
                mesh_box(verts, faces, pts3[i], pts3[i+1], 0.3, 0.6)
            if faces:
                length = _polyline_length(pts3)
                section_w, section_h = 0.3, 0.6
                verts, faces = dedupe_mesh(verts, faces)
                add_product(model, st, ctx, 'IfcBeam', f'BEAM-STRUCT-{lv}', verts, faces,
                            {'Discipline': 'Structure', 'System': 'beam',
                             'Level': lv, 'SourceLayer': e['layer'],
                             'DWGFile': e.get('source_file', '2-结构.dwg'),
                             'DWGHandle': e.get('handle', ''),
                             'DWGLayer': e['layer'], 'DWGType': e.get('etype', ''),
                             'SectionWidthM': section_w, 'SectionHeightM': section_h,
                             'LengthM': length, 'Material': 'Concrete',
                             'VolumeM3': length * section_w * section_h},
                            material='Concrete',
                            qto_name='Qto_BeamBaseQuantities',
                            qto={'Length': length,
                                 'GrossVolume': length * section_w * section_h},
                            type_cls='IfcBeamType', type_name='BEAM-300x600',
                            predefined='BEAM')
                count += 1
    return count


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--arch', required=True)
    ap.add_argument('--struct', required=True)
    ap.add_argument('--plumb', required=True)
    ap.add_argument('--hvac', required=True)
    ap.add_argument('--elec', required=True)
    ap.add_argument('-o', '--output', required=True)
    ap.add_argument('--detail', action='store_true', help='逐根 MEP/梁（体积较大）')
    ap.add_argument('--hvac-points', help='暖通对齐点 JSON（层/系统 -> 源图 x,y）')
    ap.add_argument('--elec-points', help='电气对齐点 JSON（层/系统 -> 源图 x,y）')
    ap.add_argument('--struct-points', help='结构对齐点 JSON（层/类型 -> 源图 x,y）')
    ap.add_argument('--plumb-points', help='给排水对齐点 JSON（层/列 -> 源图 x,y）')
    ap.add_argument('--sprinkler-json', help='喷淋系统 JSON（层/列 -> 喷头/管段/标注）')
    ap.add_argument('--align-world', nargs=2, type=float, metavar=('X', 'Y'),
                    help='建筑 1-A 对齐点的 IFC 世界坐标（m），与 *-points 配合')
    ap.add_argument('--split-dir', help='按专业输出 architecture/plumbing/hvac/electrical IFC')
    args = ap.parse_args()

    print('读取建筑 IFC...', flush=True)
    model, targets = floor_targets(args.arch)
    ctx = get_context(model, 'Model', 'Body', 'MODEL_VIEW') or get_context(model, 'Model')
    hvac_points = load_align_points(args.hvac_points)
    elec_points = load_align_points(args.elec_points)
    struct_points = load_align_points(args.struct_points)
    plumb_points = load_align_points(args.plumb_points)
    sprinkler_data = load_sprinkler_plans(args.sprinkler_json)
    if (args.hvac_points or args.elec_points or args.struct_points or args.plumb_points) and not args.align_world:
        raise RuntimeError('使用 *-points 时必须同时给 --align-world X Y')
    if args.align_world:
        axw, ayw = args.align_world
        for t in targets.values():
            M = placement.get_local_placement(t['storey'].ObjectPlacement)
            t['align'] = (axw - float(M[0, 3]), ayw - float(M[1, 3]))

    print('读取 DXF...', flush=True)
    hv = read_dxf(args.hvac)
    el = read_dxf(args.elec)
    pl = read_dxf(args.plumb)
    st = read_dxf(args.struct)
    print(f'  暖通 {len(hv)} / 电气 {len(el)} / 给排水 {len(pl)} / 结构 {len(st)} 实体', flush=True)

    cells = []
    cells += title_cells(args.hvac, 'hvac', hv, hvac_points)
    cells += title_cells(args.elec, 'elec', el, elec_points)
    cells += plumbing_cells(args.plumb, pl, plumb_points)
    print('平面单元:', [(c['level'], c['system'], len(c['ents'])) for c in cells], flush=True)

    if args.detail:
        print('写入 MEP（逐根）...', flush=True)
        n = 0
        for c in cells:
            n += add_mep_cell_detail(model, targets, ctx, c)
        print('  MEP 构件:', n, flush=True)
        print('写入结构梁（逐根）...', flush=True)
        nb = add_structure_beams_detail(model, targets, ctx, args.struct, st, struct_points)
        print('  结构梁:', nb, flush=True)
    else:
        print('写入 MEP（按系统合并）...', flush=True)
        n = 0
        for c in cells:
            n += add_mep_cell(model, targets, ctx, c)
        print('  MEP 构件:', n, flush=True)
        print('写入结构梁...', flush=True)
        nb = add_structure_beams(model, targets, ctx, args.struct, st, struct_points)
        print('  结构梁:', nb, flush=True)

    if sprinkler_data:
        ns = add_sprinkler_system(model, targets, ctx, sprinkler_data)
        print(f'  补充喷淋系统: {ns}', flush=True)
    print('补充建筑材质...', flush=True)
    enrich_architecture(model)
    print('保存...', flush=True)
    model.write(args.output)
    print('OK', args.output, flush=True)
    if args.split_dir:
        print('按专业拆分...', flush=True)
        write_split_files(args, model, targets, ctx, cells, st, struct_points, sprinkler_data)


if __name__ == '__main__':
    main()
