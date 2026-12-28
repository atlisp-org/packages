#!/usr/bin/env python3
"""联动 DXF（带 AT_BIM_IFC XDATA）→ DWG：LibreDWG 兼容清洗 + 转换 + 回读校验。

背景
----
广诚项目 `IFC_互通/linked/*.dxf` 由 `ifc_dwg_bridge.py annotate-dxf` 生成，
图元带 `AT_BIM_IFC` XDATA。直接用 LibreDWG `dxf2dwg` 会把天正 DXF 转失败：

- `POLYLINE/VERTEX` 网格带错误子类（AcDbPolygonMeshVertex）→ 转 `3DFACE`；
- 天正自定义实体 `TCH_*` LibreDWG 不识别 → 转 `ACAD_PROXY_ENTITY`，
  原 handle、图层与全部 XDATA 保留；
- `ATTDEF/ATTRIB` 的 `101 Embedded Object` 与中文 tag 触发非法组码；
- `HATCH` 关联边界的额外 `330` 组码不被支持 → 只保留实体 owner 的 330；
- `OBJECTS`（动态块 EVALUATION_GRAPH、SORTENTSTABLE 等）含重复 handle /
  LibreDWG 不解析的组码 → 清洗时置空 `OBJECTS` / `ACDSDATA` 两节
  （图纸几何、块、图层、APPID 与 XDATA 均保留）。

清洗后再调用 `dxf2dwg`，默认用 `dwg2dxf` 回读校验
`AT_BIM_IFC` XDATA 的 GlobalId 数量/集合是否保留。

用法
----
python3 scripts/linked_dxf_to_dwg.py \
  ~/广诚商务广场商业综合楼项目/IFC_互通/linked/*.dxf \
  --out-dir ~/广诚商务广场商业综合楼项目/IFC_互通/linked_dwg \
  --report /tmp/linked-dxf-to-dwg-report.json

只清洗不转换（调试）：
python3 scripts/linked_dxf_to_dwg.py --sanitize-only \
  --keep-sanitized linked.dxf -o /tmp/out
"""
from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

APPID = 'AT_BIM_IFC'
STANDARD_TYPES = set('''LINE TEXT MTEXT LWPOLYLINE POLYLINE VERTEX SEQEND
CIRCLE ARC ELLIPSE SPLINE HATCH INSERT ATTRIB ATTDEF BLOCK ENDBLK
DIMENSION LEADER POINT 3DFACE SOLID TRACE 3DSPLINE SHAPE TOLERANCE RAY
XLINE VIEWPORT IMAGE WIPEOUT MULTILEADER MLEADER MLINE REGION 3DSOLID BODY
SURFACE MESH OLE2FRAME DGNUNDERLAY DWGUNDERLAY PDFUNDERLAY POINTCLOUDEX
ACAD_TABLE XRECORD DICTIONARY LTYPE LAYER STYLE APPID DIMSTYLE UCSTABLE
VPORT VIEW BLOCK_RECORD ACAD_PROXY_ENTITY'''.split())


def read_pairs(path):
    """按 DXF 组码行读取 (code, value) 列表（容忍 CRLF/UTF-8 非法字节）。"""
    with open(path, encoding='utf-8', errors='ignore', newline='') as f:
        lines = f.read().splitlines()
    pairs = []
    for i in range(0, len(lines) - 1, 2):
        try:
            code = int(lines[i].strip())
        except ValueError:
            continue
        pairs.append((code, lines[i + 1].rstrip('\r')))
    return pairs


def group_items(pairs):
    """按 group 0 切分实体并标注所属 SECTION。"""
    raw = []
    cur = []
    for code, value in pairs:
        if code == 0:
            if cur:
                raw.append(cur)
            cur = [(code, value)]
        else:
            cur.append((code, value))
    if cur:
        raw.append(cur)
    items = []
    section = None
    for ent in raw:
        typ = ent[0][1]
        if typ == 'SECTION':
            sec = None
            for code, value in ent:
                if code == 2:
                    sec = value
                    break
            section = sec
            items.append(('#META', ent))
            continue
        if typ == 'ENDSEC':
            items.append(('#META', ent))
            section = None
            continue
        if typ == 'EOF':
            items.append(('#EOF', ent))
            continue
        items.append((section, ent))
    return items


def val(ent, code, default=None):
    for c, v in ent:
        if c == code:
            return v
    return default


def handle_int(text):
    try:
        return int(str(text).strip(), 16)
    except Exception:
        return 0


def extract_xdata(ent):
    """提取实体尾部所有 XDATA（1001 开头）。"""
    out = []
    inx = False
    for code, value in ent:
        if code == 1001:
            inx = True
        if inx:
            out.append((code, value))
    return out


def extract_globalids(path):
    """读取 DXF 中 AT_BIM_IFC XDATA 的 IFC_GLOBALID 集合（用于转换校验）。"""
    pairs = read_pairs(path)
    gids = []
    in_app = False
    for code, value in pairs:
        if code == 0:
            in_app = False
            continue
        if code == 1001:
            in_app = (value == APPID)
            continue
        if code == 1000 and in_app:
            text = str(value)
            if text.startswith('IFC_GLOBALID='):
                gids.append(text.split('=', 1)[1])
    return gids


def _strip_embedded(ent):
    """去掉 ATTDEF/ATTRIB 的 Embedded Object 段与非法组码 44-48。"""
    out = []
    embedded = False
    hits = 0
    for code, value in ent:
        if code == 101:
            embedded = True
            hits += 1
            continue
        if embedded:
            if code == 1001:
                embedded = False
            else:
                continue
        if code in (44, 45, 46, 47, 48):
            continue
        out.append((code, value))
    return out, hits


def _stitch_face(handle, owner, layer, pts, xdata=None):
    face = [(0, '3DFACE'), (5, handle)]
    if owner:
        face.append((330, owner))
    face.append((100, 'AcDbEntity'))
    if layer is not None:
        face.append((8, layer))
    face.append((100, 'AcDbFace'))
    for code, pt in ((10, pts[0]), (11, pts[1]), (12, pts[2]), (13, pts[3])):
        face += [(code, repr(pt[0])), (code + 10, repr(pt[1])),
                 (code + 20, repr(pt[2]))]
    if xdata:
        face += xdata
    return face


def _poly_xyz(vert):
    def f(code, default=0.0):
        raw = val(vert, code)
        try:
            return float(raw) if raw is not None else default
        except Exception:
            return default
    return (f(10), f(20), f(30))


def sanitize_dxf(in_path, out_path, drop_sections=('OBJECTS', 'ACDSDATA')):
    """清洗 DXF 供 LibreDWG dxf2dwg 转换；返回统计字典。"""
    pairs = read_pairs(in_path)
    items = group_items(pairs)
    drop = {name.upper() for name in drop_sections}
    max_h = 0
    for sec, ent in items:
        if sec in ('#META', '#EOF'):
            continue
        h = val(ent, 5)
        if h:
            max_h = max(max_h, handle_int(h))
    next_h = max_h + 1

    def new_handle():
        nonlocal next_h
        text = f'{next_h:X}'
        next_h += 1
        return text

    stats = {
        'custom_types': {}, 'custom_seen': 0, 'custom_entities': 0,
        'meshes': 0, 'mesh_faces': 0, 'proxies': 0, 'xdata_proxies': 0,
        'att_tags': 0, 'att_embedded': 0, 'hatch_330_stripped': 0,
        'dropped_sections': sorted(drop), 'entities': 0,
    }
    result = []
    i = 0
    while i < len(items):
        sec, ent = items[i]
        if sec in ('#META', '#EOF'):
            result.append(ent)
            i += 1
            continue
        if sec and sec.upper() in drop:
            i += 1
            continue
        typ = ent[0][1]

        # POLYLINE 网格（PolygonMesh / PolyFaceMesh）→ 3DFACE
        if typ == 'POLYLINE' and sec in ('ENTITIES', 'BLOCKS'):
            flags = int((val(ent, 70) or '0').strip() or '0')
            if flags & (16 | 64):
                verts = []
                j = i + 1
                while j < len(items):
                    s2, e2 = items[j]
                    if s2 != sec:
                        break
                    t2 = e2[0][1]
                    if t2 == 'VERTEX':
                        verts.append(e2)
                        j += 1
                    elif t2 == 'SEQEND':
                        j += 1
                        break
                    else:
                        break
                mcols = int((val(ent, 71) or '0').strip() or '0')
                nrows = int((val(ent, 72) or '0').strip() or '0')
                layer = val(ent, 8)
                owner = val(ent, 330) or '0'
                xdata = extract_xdata(ent)
                faces = []
                if flags & 16 and mcols >= 2 and nrows >= 2 and len(verts) >= mcols * nrows:
                    pts = [_poly_xyz(v) for v in verts[:mcols * nrows]]
                    for r in range(nrows - 1):
                        for c in range(mcols - 1):
                            a = pts[r * mcols + c]
                            b = pts[r * mcols + c + 1]
                            d = pts[(r + 1) * mcols + c + 1]
                            e = pts[(r + 1) * mcols + c]
                            faces.append((a, b, d, e))
                elif flags & 64:
                    coords = {}
                    face_recs = []
                    idx = 0
                    for v in verts:
                        vf = int((val(v, 70) or '0').strip() or '0')
                        if vf & (64 | 128):
                            face_recs.append(v)
                        else:
                            idx += 1
                            coords[idx] = _poly_xyz(v)
                    for v in face_recs:
                        inds = []
                        for code in (71, 72, 73, 74):
                            raw = val(v, code)
                            if raw is None:
                                continue
                            try:
                                k = int(raw.strip())
                            except Exception:
                                continue
                            if k < 0:
                                k = -k
                            if k > 0:
                                inds.append(k)
                        if len(inds) >= 3 and all(k in coords for k in inds):
                            pts = [coords[k] for k in inds]
                            while len(pts) < 4:
                                pts.append(pts[-1])
                            faces.append(tuple(pts))
                if faces:
                    stats['meshes'] += 1
                    stats['mesh_faces'] += len(faces)
                    for fi, face in enumerate(faces):
                        h = val(ent, 5) if fi == 0 else new_handle()
                        if not h:
                            h = new_handle()
                        result.append(_stitch_face(
                            h, owner, layer, face,
                            xdata if fi == 0 else None))
                else:
                    result.append(ent)
                i = j
                continue

        # ATTDEF / ATTRIB：清理 Embedded Object 与非 ASCII tag
        if typ in ('ATTDEF', 'ATTRIB'):
            cleaned, hits = _strip_embedded(ent)
            stats['att_embedded'] += hits
            out = []
            for code, value in cleaned:
                if code == 2 and any(ord(ch) > 127 for ch in value):
                    stats['att_tags'] += 1
                    value = f'TAG_{stats["att_tags"]:04d}'
                out.append((code, value))
            result.append(out)
            i += 1
            continue

        # HATCH：仅保留实体 owner 的 330（关联边界 330 不被 LibreDWG 支持）
        if typ == 'HATCH':
            out = []
            seen_330 = 0
            for code, value in ent:
                if code == 330:
                    seen_330 += 1
                    if seen_330 > 1:
                        stats['hatch_330_stripped'] += 1
                        continue
                out.append((code, value))
            result.append(out)
            i += 1
            continue

        # 天正等自定义实体 → ACAD_PROXY_ENTITY，保留句柄/图层/XDATA
        if sec in ('ENTITIES', 'BLOCKS') and typ not in STANDARD_TYPES \
                and typ not in ('SECTION', 'ENDSEC'):
            stats['custom_types'][typ] = stats['custom_types'].get(typ, 0) + 1
            stats['custom_seen'] += 1
            xdata = extract_xdata(ent)
            proxy = [(0, 'ACAD_PROXY_ENTITY'), (5, val(ent, 5, '0'))]
            owner = val(ent, 330)
            if owner:
                proxy.append((330, owner))
            proxy.append((100, 'AcDbEntity'))
            for code in (8, 6, 62, 48, 60, 370, 420, 430):
                vv = val(ent, code)
                if vv is not None:
                    proxy.append((code, vv))
            proxy.append((100, 'AcDbProxyEntity'))
            proxy += [(90, '498'), (91, '0'), (95, '0'), (70, '0'), (92, '0')]
            if xdata:
                proxy += xdata
                stats['xdata_proxies'] += 1
            stats['proxies'] += 1
            stats['custom_entities'] += 1
            result.append(proxy)
            i += 1
            continue

        result.append(ent)
        i += 1

    # 更新 HEADER $HANDSEED（HEADER 作为一个大实体，需在内部查找组码 9/5）
    for idx, ent in enumerate(result):
        if ent and ent[0][1] == 'SECTION' and val(ent, 2) == 'HEADER':
            for k, (code, value) in enumerate(ent):
                if code == 9 and value == '$HANDSEED':
                    for kk in range(k + 1, min(k + 4, len(ent))):
                        if ent[kk][0] == 5:
                            ent[kk] = (5, f'{next_h:X}')
                            break
                    break
            break

    stats['entities'] = sum(
        1 for sec, ent in items
        if sec not in ('#META', '#EOF')
        and val(ent, 5) is not None)
    with open(out_path, 'w', encoding='utf-8', newline='\n') as f:
        for ent in result:
            for code, value in ent:
                f.write(f'{code:3d}\n{value}\n')
    stats['next_handle'] = f'{next_h:X}'
    return stats


def _run(cmd, timeout):
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                          text=True, errors='replace', timeout=timeout)
    return proc.returncode, proc.stdout or ''


def _first_errors(log, limit=5):
    errs = []
    for line in log.splitlines():
        if 'ERROR' in line or 'READ ERROR' in line:
            errs.append(line.strip())
            if len(errs) >= limit:
                break
    return '; '.join(errs) if errs else log.strip()[-400:]


def convert_linked_dxf(input_path, output_path, dxf2dwg='dxf2dwg',
                       dwg2dxf='dwg2dxf', keep_sanitized=None,
                       verify=True, timeout=240, sanitize_only=False,
                       drop_sections=('OBJECTS', 'ACDSDATA')):
    """转换单个联动 DXF → DWG，返回结果字典。"""
    input_path = str(Path(input_path).resolve())
    output_path = str(Path(output_path).resolve())
    result = {'ok': False, 'input': input_path, 'output': output_path,
              'sanitize': None, 'returncode': None, 'verify': None,
              'error': None}
    tmp_dir = tempfile.mkdtemp(prefix='abim-dxf2dwg-')
    try:
        san_path = (keep_sanitized if keep_sanitized else
                    os.path.join(tmp_dir, Path(input_path).stem + '.sanitized.dxf'))
        Path(san_path).parent.mkdir(parents=True, exist_ok=True)
        stats = sanitize_dxf(input_path, san_path,
                             drop_sections=drop_sections)
        result['sanitize'] = stats
        if sanitize_only:
            result['ok'] = True
            result['output'] = san_path
            return result
        Path(output_path).parent.mkdir(parents=True, exist_ok=True)
        if os.path.exists(output_path):
            try:
                os.remove(output_path)
            except OSError:
                pass
        rc, log = _run([dxf2dwg, '-v0', '-y', '-o', output_path, san_path],
                       timeout)
        result['returncode'] = rc
        if rc != 0 or not os.path.exists(output_path) or \
                os.path.getsize(output_path) < 100:
            result['error'] = f'dxf2dwg 转换失败 (rc={rc}): {_first_errors(log)}'
            return result
        if verify:
            rt_path = os.path.join(tmp_dir, 'roundtrip.dxf')
            vrc, vlog = _run([dwg2dxf, '-v0', '-y', '-o', rt_path,
                              output_path], timeout)
            if vrc != 0 or not os.path.exists(rt_path):
                result['verify'] = {
                    'ok': False, 'returncode': vrc,
                    'error': f'dwg2dxf 回读失败: {_first_errors(vlog)}'}
                result['error'] = 'DWG 回读校验失败'
                return result
            in_gids = extract_globalids(input_path)
            out_gids = extract_globalids(rt_path)
            missing = sorted(set(in_gids) - set(out_gids))
            v_ok = len(out_gids) >= len(in_gids) and not missing
            result['verify'] = {
                'ok': v_ok, 'returncode': vrc,
                'input_annotations': len(in_gids),
                'dwg_annotations': len(out_gids),
                'missing_globalids': missing[:20],
                'dwg_bytes': os.path.getsize(output_path),
            }
            if not v_ok:
                result['error'] = (
                    f'XDATA 回读校验失败: input={len(in_gids)} '
                    f'dwg={len(out_gids)} missing={len(missing)}')
                return result
        result['ok'] = True
        return result
    except subprocess.TimeoutExpired:
        result['error'] = f'转换超时 (> {timeout}s)'
        return result
    except Exception as exc:
        result['error'] = f'{type(exc).__name__}: {exc}'
        return result
    finally:
        shutil.rmtree(tmp_dir, ignore_errors=True)


def main():
    ap = argparse.ArgumentParser(
        description='联动 DXF（AT_BIM_IFC XDATA）清洗并转 DWG（LibreDWG）')
    ap.add_argument('inputs', nargs='+', help='联动 DXF 文件')
    ap.add_argument('-o', '--out-dir', default=None,
                    help='输出目录（默认与输入同目录）')
    ap.add_argument('--out', default=None,
                    help='单个输入时的输出 DWG 完整路径')
    ap.add_argument('--report', default=None, help='输出 JSON 报告路径')
    ap.add_argument('--dxf2dwg', default='dxf2dwg')
    ap.add_argument('--dwg2dxf', default='dwg2dxf')
    ap.add_argument('--timeout', type=int, default=240,
                    help='单个外部转换命令超时秒数（默认 240）')
    ap.add_argument('--keep-sanitized', default=None,
                    help='保留清洗后 DXF 的目录')
    ap.add_argument('--sanitize-only', action='store_true',
                    help='只生成清洗后的 DXF，不调用 dxf2dwg')
    ap.add_argument('--no-verify', action='store_true',
                    help='跳过 dwg2dxf 回读 XDATA 校验')
    ap.add_argument('--drop-sections', default='OBJECTS,ACDSDATA',
                    help='清洗时置空的 DXF 节（逗号分隔，默认 OBJECTS,ACDSDATA）')
    args = ap.parse_args()
    if args.out and len(args.inputs) != 1:
        ap.error('--out 只能与单个输入一起使用')
    dxf2dwg = shutil.which(args.dxf2dwg) or args.dxf2dwg
    dwg2dxf = shutil.which(args.dwg2dxf) or args.dwg2dxf
    if not args.sanitize_only and not os.path.exists(dxf2dwg):
        raise SystemExit(f'未找到 dxf2dwg: {args.dxf2dwg}')
    results = []
    for inp in args.inputs:
        p = Path(inp)
        if args.out:
            out = args.out
        elif args.sanitize_only:
            out_dir = args.out_dir or str(p.parent)
            out = str(Path(out_dir) / (p.stem + '.sanitized.dxf'))
        else:
            out_dir = args.out_dir or str(p.parent)
            out = str(Path(out_dir) / (p.stem + '.dwg'))
        san_keep = None
        if args.keep_sanitized:
            san_keep = str(Path(args.keep_sanitized) /
                           (p.stem + '.sanitized.dxf'))
        res = convert_linked_dxf(
            inp, out, dxf2dwg=dxf2dwg, dwg2dxf=dwg2dxf,
            keep_sanitized=san_keep, verify=not args.no_verify,
            timeout=args.timeout, sanitize_only=args.sanitize_only,
            drop_sections=tuple(x for x in args.drop_sections.split(',') if x))
        results.append(res)
        if res['ok']:
            extra = ''
            if res.get('verify'):
                v = res['verify']
                extra = (f" annotations={v['input_annotations']}/"
                         f"{v['dwg_annotations']}")
            print(f"linked-dxf-to-dwg: OK {inp} -> {out}{extra}", flush=True)
        else:
            print(f"linked-dxf-to-dwg: FAIL {inp}: {res['error']}", flush=True)
    report = {
        'format': 'at-bim-linked-dxf-to-dwg-v1',
        'ok': all(r['ok'] for r in results),
        'results': results,
    }
    if args.report:
        Path(args.report).parent.mkdir(parents=True, exist_ok=True)
        with open(args.report, 'w', encoding='utf-8') as f:
            json.dump(report, f, ensure_ascii=False, indent=1)
    if not report['ok']:
        raise SystemExit(1)


if __name__ == '__main__':
    main()
