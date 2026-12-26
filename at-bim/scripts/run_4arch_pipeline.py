#!/usr/bin/env python3
"""4# 建筑 T3 抽取与校验流水线（流程规则见 docs/architecture-processing-rules.md）。

默认只执行前两步：
  1. 抽取T3 DXF（extract_t3_plans.py）
  2. 生成 CAD 建模 LISP

给 --host 时，通过 MCP 控制 CAD 自动完成：
  3. 新建文档并导入墙/柱/门窗/房间
  4. 按房间生成楼地面
  5. 生成楼梯
  6. 导出 IFC、保存 DWG
  7. 按 4-arch-rules.json 做计数/包围盒/质量审计门禁

用法：
  python3 scripts/run_4arch_pipeline.py \
      --dxf /home/vitalgg/dwg/4#建筑.dxf \
      --host 192.168.1.55:8110
"""
import argparse, json, math, shutil, subprocess, sys, time, urllib.request
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
CAD_W_PREFIX = 'W:/'


def load_json(path):
    return json.load(open(path, encoding='utf-8'))


def lisp_value(v):
    if v is None:
        return 'nil'
    if isinstance(v, bool):
        return 'T' if v else 'nil'
    if isinstance(v, (int, float)):
        return repr(float(v)) if isinstance(v, float) else str(v)
    if isinstance(v, str):
        s = v.replace('\\', '\\\\').replace('"', '\\"')
        return '"' + s + '"'
    if isinstance(v, (list, tuple)):
        return '(' + ' '.join(lisp_value(x) for x in v) + ')'
    raise TypeError(type(v))


def cad_path(path, host_root):
    p = Path(path).resolve()
    root = Path(host_root).resolve()
    try:
        rel = p.relative_to(root)
    except ValueError:
        raise SystemExit(f'CAD 路径必须在 host root {root} 下: {p}')
    return CAD_W_PREFIX + str(rel).replace('\\', '/')


def mcp_call(host, tool, arguments, timeout=25):
    url = f'http://{host}/mcp'
    payload = json.dumps({'jsonrpc': '2.0', 'id': 1, 'method': 'tools/call',
                          'params': {'name': tool, 'arguments': arguments}}).encode()
    req = urllib.request.Request(url, data=payload,
                                 headers={'Content-Type': 'application/json'})
    try:
        raw = urllib.request.urlopen(req, timeout=timeout).read().decode('utf-8', 'replace')
        data = json.loads(raw)
        res = data.get('result', {})
        content = res.get('content', [{}])
        return content[0].get('text', raw)
    except Exception as e:
        return 'ERR ' + str(e)


def build_lisp(meta, cad_pkg, cad_dxf, cad_ifc, cad_dwg, slab_th, opening_rules=None, override_files=None, slab_data=None):
    files = ('at-bim', 'geom', 'elem', 'wall', 'opening', 'recog-wall', 'recog-stru',
             'level', 'pset', 'clip', 'material', 'rebar', 'mep', 'check',
             'ifc-write', 'ifc-core', 'io', 'elev', 'json-in', 'dxf', 'dxf-t3',
             'dxf-mep', 'dwg')
    L = []
    L.append('(setq pipe-done nil pipe-load-errors nil pipe-import nil')
    L.append('      pipe-slab-count 0 pipe-slab-detail nil pipe-panel-fail 0 pipe-stair-made 0 pipe-stair-fail 0')
    L.append('      pipe-export nil pipe-save nil)')
    L.append('(setq pipe-atbim-path ' + lisp_value(cad_pkg))
    L.append("      pipe-files '(" + ' '.join(lisp_value(f) for f in files) + '))')
    L.append('(foreach pipe-f pipe-files')
    L.append('  (setq pipe-r (vl-catch-all-apply \'load')
    L.append('               (list (strcat pipe-atbim-path pipe-f ".lsp"))))')
    L.append('  (if (vl-catch-all-error-p pipe-r)')
    L.append('      (setq pipe-load-errors')
    L.append('            (cons (cons pipe-f (vl-catch-all-error-message pipe-r))')
    L.append('                  pipe-load-errors))))')
    for ov in (override_files or []):
        L.append('(setq pipe-ov (vl-catch-all-apply \'load (list ' + lisp_value(ov) + ')))')
        L.append('(if (vl-catch-all-error-p pipe-ov)')
        L.append('    (setq pipe-load-errors')
        L.append('          (cons (cons "override" (vl-catch-all-error-message pipe-ov))')
        L.append('                pipe-load-errors)))')
    L.append('(setq pipe-levels (quote ' + lisp_value(meta.get('levels', [])) + '))')
    L.append('(setq pipe-aligns (quote ' + lisp_value(meta.get('aligns', [])) + '))')
    L.append('(setq pipe-opts')
    L.append('      (list (cons "LEVELS" pipe-levels)')
    L.append('            (cons "ALIGNS" pipe-aligns)')
    if meta.get('import_origin') is not None:
        L.append('            (cons "ORIGIN" (quote ' + lisp_value(meta['import_origin']) + '))')
    L.append('            (cons "ALIGN-MODE" "NONE")')
    L.append('            (cons "INFER-OPENINGS" T)')
    L.append('            (cons "COLUMNS" T)')
    L.append('            (cons "OPENINGS" T)')
    L.append('            (cons "ROOMS" T)')
    op = opening_rules or {}
    L.append('            (cons "MAX-GAP" ' + lisp_value(float(op.get('max_gap_mm', 8000.0))) + ')')
    L.append('            (cons "GAP-OPENINGS" ' + ('T' if op.get('gap_openings', False) else 'nil') + ')')
    L.append('            (cons "INFILL-OPENINGS" ' + ('T' if op.get('infill_missing_openings', False) else 'nil') + ')')
    L.append('            (cons "MATERIAL" "C30")))')
    L.append('(setq pipe-import')
    L.append('      (vl-catch-all-apply \'at-bim:ai-import-dxf-t3')
    L.append('                           (list ' + lisp_value(cad_dxf) + ' pipe-opts)))')
    L.append('(if (not (vl-catch-all-error-p pipe-import))')
    L.append('    (progn')
    slab_storeys = (slab_data or {}).get('storeys', {}) if slab_data else {}
    panel_levels = sorted(slab_storeys.keys())
    if slab_data:
        L.append('      (setq pipe-panel-levels (quote ' + lisp_value(panel_levels) + '))')
        L.append('      (foreach lv pipe-levels')
        L.append('        (if (not (member (car lv) pipe-panel-levels))')
        L.append('            (progn')
        L.append('              (setq pipe-n')
        L.append('                    (vl-catch-all-apply \'at-bim:ai-floor-rooms')
        L.append('                                         (list (car lv) ' + lisp_value(float(slab_th))
                 + ' (list (cons "MATERIAL" "C30")))))')
        L.append('              (if (vl-catch-all-error-p pipe-n)')
        L.append('                  (setq pipe-n 0))')
        L.append('              (setq pipe-slab-count (+ pipe-slab-count pipe-n)')
        L.append('                    pipe-slab-detail (cons (cons (car lv) pipe-n) pipe-slab-detail)))))')
        rows = []
        for lv in panel_levels:
            top = slab_data.get('levels', {}).get(lv, {}).get('top_mm', 0.0)
            for it in slab_storeys.get(lv, []):
                rows.append([lv, float(slab_data.get('precast_thickness_mm', 60.0)),
                             float(top), it['pts'], it['id'], it.get('band', '')])
        L.append('      (setq pipe-panel-slabs (quote ' + lisp_value(rows) + '))')
        L.append('      (foreach ps pipe-panel-slabs')
        L.append('        (setq pipe-n')
        L.append('              (vl-catch-all-apply \'at-bim:ai-floor-pts')
        L.append('                (list (nth 3 ps) (nth 0 ps) (nth 1 ps)')
        L.append('                  (list (cons "TOP" (nth 2 ps))')
        L.append('                        (cons "PSET" (list (cons "PanelID" (nth 4 ps))')
        L.append('                                          (cons "Band" (nth 5 ps))')
        L.append('                                          (cons "PrecastThickness" (nth 1 ps))')
        L.append('                                          (cons "ToppingThickness" '
                 + lisp_value(float(slab_data.get('topping_thickness_mm', 70.0))) + ')')
        L.append('                                          (cons "TotalThickness" '
                 + lisp_value(float(slab_data.get('total_thickness_mm', 130.0))) + ')))')
        L.append('                        (cons "MATERIAL" "C30")))))')
        L.append('        (if (vl-catch-all-error-p pipe-n)')
        L.append('            (setq pipe-panel-fail (1+ pipe-panel-fail))')
        L.append('            (setq pipe-slab-count (1+ pipe-slab-count))))')
    else:
        L.append('      (foreach lv pipe-levels')
        L.append('        (setq pipe-n')
        L.append('              (vl-catch-all-apply \'at-bim:ai-floor-rooms')
        L.append('                                   (list (car lv) ' + lisp_value(float(slab_th))
                 + ' (list (cons "MATERIAL" "C30")))))')
        L.append('        (if (vl-catch-all-error-p pipe-n)')
        L.append('            (setq pipe-n 0))')
        L.append('        (setq pipe-slab-count (+ pipe-slab-count pipe-n)')
        L.append('              pipe-slab-detail (cons (cons (car lv) pipe-n) pipe-slab-detail)))')
    for fid, fv in meta.get('floors', {}).items():
        for st in fv.get('stairs', []):
            args = [list(st['p1']), list(st['p2']), float(st['width']),
                    int(st['steps']), float(st['rise']), float(st['z']),
                    [['LEVEL', fid], ['TYPE', 'STAIR']]]
            # alist 需要点对，用 list 传时改为 ((LEVEL . "F1") ...) 结构
            opt = '(list (cons "LEVEL" ' + lisp_value(fid) + ') (cons "TYPE" "STAIR"))'
            p1s = '(list ' + lisp_value(float(st['p1'][0])) + ' ' + lisp_value(float(st['p1'][1])) + ')'
            p2s = '(list ' + lisp_value(float(st['p2'][0])) + ' ' + lisp_value(float(st['p2'][1])) + ')'
            L.append('      (if (vl-catch-all-apply \'at-bim:ai-stair')
            L.append('            (list ' + p1s + ' ' + p2s + ' '
                     + lisp_value(float(st['width']))
                     + ' ' + str(int(st['steps'])) + ' ' + lisp_value(float(st['rise']))
                     + ' ' + lisp_value(float(st['z'])) + ' ' + opt + '))')
            L.append('          (setq pipe-stair-made (1+ pipe-stair-made))')
            L.append('          (setq pipe-stair-fail (1+ pipe-stair-fail)))')
    L.append('      (setq pipe-export')
    L.append('            (vl-catch-all-apply \'at-bim:ai-export-ifc (list '
             + lisp_value(cad_ifc) + ')))')
    L.append('      (setvar "FILEDIA" 0)')
    L.append('      (command "_.SAVEAS" "2018" ' + lisp_value(cad_dwg) + ')')
    L.append('      (setq pipe-save T)')
    L.append('      (setvar "FILEDIA" 1)))')
    L.append('(setq pipe-done T)')
    return '\n'.join(L) + '\n'


def run_extract(args, rules):
    out_dxf = args.work_dir / '4#建筑-t3-plans.dxf'
    cmd = [sys.executable, str(ROOT / 'scripts/extract_t3_plans.py'),
           '--dxf', str(args.dxf), '--out', str(out_dxf),
           '--config', str(args.config)]
    print('[1/4] 抽取 T3 楼层 DXF:', ' '.join(cmd))
    subprocess.run(cmd, check=True)
    meta_path = out_dxf.with_suffix('.json')
    return out_dxf, meta_path, load_json(meta_path)


def execute_cad(args, meta, cad_dxf, cad_ifc, cad_dwg, build_file):
    host = args.host
    print('[3/4] 通过 MCP 执行 CAD 建模:', host)
    r = mcp_call(host, 'new_document', {}, timeout=60)
    print('   new_document:', r.strip()[:160])
    time.sleep(4)
    for _ in range(15):
        w = mcp_call(host, 'eval_lisp_with_result',
                     {'code': '(getvar "DWGNAME")', 'encoding': 'gbk'}, timeout=15)
        if 'DWG' in w or 'Drawing' in w or '#' in w:
            break
        time.sleep(2)
    # 直接内联执行 build 脚本：避免 SMB 对新文件名的目录缓存导致找不到文件
    build_text = build_file.read_text(encoding='utf-8')
    inline = ('(progn\n(defun pipe-run ()\n' + build_text
              + '\n)\n(setq pipe-run-result (vl-catch-all-apply \'pipe-run nil))\n'
              + '(setq pipe-load-error (if (vl-catch-all-error-p pipe-run-result) '
              + 'pipe-run-result nil))\n'
              + '(setq pipe-done T))')
    res = mcp_call(host, 'eval_lisp_with_result',
                   {'code': inline, 'encoding': 'gbk'}, timeout=25)
    print('   run:', res.strip()[:200])
    done = False
    for i in range(180):
        time.sleep(5)
        poll = mcp_call(host, 'eval_lisp_with_result', {
            'code': "(if (and (boundp 'pipe-done) pipe-done) '(DONE) '(WAITING))",
            'encoding': 'gbk'}, timeout=15)
        if 'DONE' in poll and 'WAITING' not in poll:
            done = True
            break
        if i % 6 == 0:
            print('   waiting CAD...', i * 5, 's', poll.strip()[:100])
    detail = mcp_call(host, 'eval_lisp_with_result', {
        'code': "(list (if (boundp 'pipe-done) pipe-done nil) "
                "(if (and (boundp 'pipe-load-error) pipe-load-error) "
                "(if (vl-catch-all-error-p pipe-load-error) "
                "(vl-catch-all-error-message pipe-load-error) pipe-load-error) nil) "
                "(if (boundp 'pipe-load-errors) pipe-load-errors nil) "
                "(if (boundp 'pipe-import) pipe-import nil) "
                "(if (boundp 'pipe-slab-count) pipe-slab-count nil) "
                "(if (boundp 'pipe-slab-detail) pipe-slab-detail nil) "
                "(if (boundp 'pipe-stair-made) pipe-stair-made nil) "
                "(if (boundp 'pipe-stair-fail) pipe-stair-fail nil) "
                "(if (boundp 'pipe-export) pipe-export nil) "
                "(getvar \"DWGNAME\"))",
        'encoding': 'gbk'}, timeout=20)
    print('   CAD detail:', detail.strip()[:1000])
    return done, detail


def validate_model(ifc_path, rules, structure_ifc=None):
    import ifcopenshell
    import ifcopenshell.geom
    model = ifcopenshell.open(str(ifc_path))
    counts = {}
    for t in ('IfcBuildingStorey', 'IfcWall', 'IfcColumn', 'IfcDoor', 'IfcWindow',
              'IfcOpeningElement', 'IfcSpace', 'IfcSlab', 'IfcStair'):
        counts[t] = len(model.by_type(t))
    # bbox
    s = ifcopenshell.geom.settings(); s.set(s.USE_WORLD_COORDS, True)
    it = ifcopenshell.geom.iterator(s, model)
    xs, ys, zs = [], [], []
    if it.initialize():
        while True:
            v = it.get().geometry.verts
            xs.extend(v[0::3]); ys.extend(v[1::3]); zs.extend(v[2::3])
            if not it.next():
                break
    bbox = {'x': [min(xs), max(xs)], 'y': [min(ys), max(ys)], 'z': [min(zs), max(zs)]}
    vr = rules['validate']
    errors = []
    if counts['IfcBuildingStorey'] != vr['storeys']:
        errors.append(f"storeys={counts['IfcBuildingStorey']} expected {vr['storeys']}")
    if counts['IfcWall'] < vr['min_walls']:
        errors.append(f"walls={counts['IfcWall']} < {vr['min_walls']}")
    if counts['IfcColumn'] != vr['columns']:
        errors.append(f"columns={counts['IfcColumn']} expected {vr['columns']}")
    if 'openings' in vr and counts['IfcOpeningElement'] != vr['openings']:
        errors.append(f"openings={counts['IfcOpeningElement']} expected {vr['openings']}")
    if counts['IfcDoor'] < vr['min_doors']:
        errors.append(f"doors={counts['IfcDoor']} < {vr['min_doors']}")
    if counts['IfcWindow'] < vr['min_windows']:
        errors.append(f"windows={counts['IfcWindow']} < {vr['min_windows']}")
    if counts['IfcSpace'] < vr['min_spaces']:
        errors.append(f"spaces={counts['IfcSpace']} < {vr['min_spaces']}")
    if 'slabs' in vr and counts['IfcSlab'] != vr['slabs']:
        errors.append(f"slabs={counts['IfcSlab']} expected {vr['slabs']}")
    if counts['IfcSlab'] < vr['min_slabs']:
        errors.append(f"slabs={counts['IfcSlab']} < {vr['min_slabs']}")
    if counts['IfcStair'] < vr['min_stairs']:
        errors.append(f"stairs={counts['IfcStair']} < {vr['min_stairs']}")
    for axis in ('x', 'y', 'z'):
        lo, hi = vr['bbox'][axis]
        if bbox[axis][0] < lo or bbox[axis][1] > hi:
            errors.append(f"bbox {axis}={bbox[axis]} outside [{lo}, {hi}]")
    align = None
    if structure_ifc:
        def f1_cols(p):
            m = ifcopenshell.open(str(p)); st = ifcopenshell.geom.settings()
            st.set(st.USE_WORLD_COORDS, True); ii = ifcopenshell.geom.iterator(st, m)
            out = []
            if ii.initialize():
                while True:
                    sh = ii.get(); e = sh.product; v = sh.geometry.verts
                    if e.is_a('IfcColumn') and e.ContainedInStructure \
                            and e.ContainedInStructure[0].RelatingStructure.Name == 'F1':
                        out.append(((min(v[0::3]) + max(v[0::3])) / 2,
                                    (min(v[1::3]) + max(v[1::3])) / 2))
                    if not ii.next():
                        break
            return out
        A = f1_cols(ifc_path); B = f1_cols(structure_ifc)
        ds = [min(math.hypot(a[0] - b[0], a[1] - b[1]) for b in B) for a in A] if A and B else []
        align = {'arch_f1': len(A), 'struct_f1': len(B),
                 'max_dist_m': max(ds) if ds else None}
        if not ds or max(ds) > 0.001:
            errors.append(f'F1 column alignment failed: {align}')
    audit = None
    audit_path = ROOT / 'scripts/ifc_quality_audit.py'
    proc = subprocess.run([sys.executable, str(audit_path), str(ifc_path), '--json'],
                          capture_output=True, text=True)
    try:
        audit = json.loads(proc.stdout)
        summary = audit.get('summary', {})
        for r in audit.get('rules', []):
            if r.get('status') == 'FAIL' and r.get('id') not in vr.get('allow_unknown_rules', []):
                errors.append(f"audit FAIL {r.get('id')}: {r.get('evidence')}")
        if vr.get('require_audit_pass') and summary.get('p0_p1_fail', 0) > 0:
            errors.append(f"audit p0_p1_fail={summary.get('p0_p1_fail')}")
    except Exception as e:
        errors.append(f'audit parse error: {e}')
    return {'counts': counts, 'bbox': bbox, 'alignment': align,
            'audit_summary': audit.get('summary') if audit else None,
            'errors': errors}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--dxf', default=None)
    ap.add_argument('--config', default=str(ROOT / 'scripts/4-arch-plans.json'))
    ap.add_argument('--rules', default=str(ROOT / 'scripts/4-arch-rules.json'))
    ap.add_argument('--work-dir', default=None)
    ap.add_argument('--published-dir', default=None)
    ap.add_argument('--host', default=None)
    ap.add_argument('--cad-root', default='/home/vitalgg')
    ap.add_argument('--structure-ifc', default=None)
    ap.add_argument('--slabs-json', default=None)
    args = ap.parse_args()
    rules = load_json(args.rules)
    args.work_dir = Path(args.work_dir or rules['outputs']['work_dir'])
    args.work_dir.mkdir(parents=True, exist_ok=True)
    args.published_dir = Path(args.published_dir or rules['outputs']['published_dir'])
    args.config = Path(args.config)
    dxf = Path(args.dxf or rules.get('source_dxf') or '')
    if not dxf.exists():
        raise SystemExit(f'找不到 DXF: {dxf}')
    args.dxf = dxf
    out_dxf, meta_path, meta = run_extract(args, rules)
    cad_pkg = cad_path(Path(args.cad_root) / 'atlisp/packages/at-bim/', args.cad_root)
    if not cad_pkg.endswith('/'):
        cad_pkg += '/'
    # dxf.lsp/dxf-t3.lsp 是 4# 修复重点，复制到 CAD 可见的固定路径并覆盖加载，
    # 避免 SMB 对仓库路径内容缓存读到旧版本
    ov_dxf = args.work_dir / 'atbim-dxf-v3.lsp'
    ov_t3 = args.work_dir / 'atbim-dxf-t3-v3.lsp'
    shutil.copy2(ROOT / 'dxf.lsp', ov_dxf)
    shutil.copy2(ROOT / 'dxf-t3.lsp', ov_t3)
    override_files = [cad_path(ov_dxf, args.cad_root), cad_path(ov_t3, args.cad_root)]
    cad_dxf = cad_path(out_dxf, args.cad_root)
    ifc_path = args.work_dir / rules['outputs']['ifc_name']
    ifc_draft = args.work_dir / rules['outputs']['draft_ifc_name']
    dwg_path = args.work_dir / rules['outputs']['dwg_name']
    for p in (ifc_path, dwg_path):
        if p.exists():
            p.unlink()
    run_id = time.strftime('%Y%m%d%H%M%S')
    build_file = args.work_dir / ('build-4arch-' + run_id + '.lsp')
    stable_build = args.work_dir / 'build-4arch.lsp'
    # CAD 保存到唯一 DWG，避免上一轮同名 DWG 仍打开导致 SAVEAS 被锁
    dwg_run_path = args.work_dir / ('4#-arch-complete-' + run_id + '.dwg')
    slab_data = None
    slab_plans = rules.get('slab_rules_plans')
    if slab_plans:
        out_slabs = Path(args.slabs_json or slab_plans['output_json'])
        raw_panels = Path(slab_plans['raw_panels_json'])
        raw_cols = Path(slab_plans['raw_columns_json'])
        if args.structure_ifc and raw_panels.exists() and raw_cols.exists():
            subprocess.run([sys.executable, str(ROOT / 'scripts/prepare_composite_slabs.py'),
                            '--rules', str(args.rules),
                            '--structure-ifc', args.structure_ifc,
                            '--out', str(out_slabs)], check=True)
        if out_slabs.exists():
            slab_data = load_json(out_slabs)
            print('[slab] 使用叠合板面板:', {k: len(v) for k, v in slab_data.get('storeys', {}).items()})
            have_levels = {lv[0] for lv in meta.get('levels', [])}
            for lv, ld in slab_data.get('levels', {}).items():
                if lv not in have_levels:
                    meta.setdefault('levels', []).append(
                        [lv, lv, float(ld.get('elev_mm', 0.0)), 0.0])
    build_text = build_lisp(meta, cad_pkg, cad_dxf, cad_path(ifc_path, args.cad_root),
                            cad_path(dwg_run_path, args.cad_root),
                            rules['slab_rules']['thickness_mm'],
                            rules.get('opening_rules'),
                            override_files,
                            slab_data)
    build_file.write_text(build_text, encoding='utf-8')
    stable_build.write_text(build_text, encoding='utf-8')
    print('[2/4] 生成建模 LISP:', build_file)
    cad_ok = True
    cad_detail = None
    if args.host:
        cad_ok, cad_detail = execute_cad(args, meta, cad_dxf,
                                         cad_path(ifc_path, args.cad_root),
                                         cad_path(dwg_run_path, args.cad_root),
                                         build_file)
        if dwg_run_path.exists():
            shutil.copy2(dwg_run_path, dwg_path)
    else:
        print('未指定 --host，仅生成 DXF 与建模 LISP（未操作 CAD）。')
    validation = None
    if ifc_path.exists():
        print('[4/4] 校验 IFC:', ifc_path)
        validation = validate_model(ifc_path, rules, args.structure_ifc)
        print(json.dumps(validation, ensure_ascii=False, indent=1))
        if not validation['errors']:
            args.published_dir.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ifc_path, args.published_dir / rules['outputs']['ifc_name'])
            shutil.copy2(ifc_path, args.published_dir / rules['outputs']['draft_ifc_name'])
            if dwg_path.exists():
                shutil.copy2(dwg_path, args.published_dir / rules['outputs']['dwg_name'])
            print('校验通过，已复制到', args.published_dir)
        else:
            cad_ok = False
    elif args.host:
        print('CAD 未产出 IFC，跳过校验')
        cad_ok = False
    report = {'format': 'at-bim-4arch-pipeline-v1',
              'dxf': str(out_dxf), 'meta': str(meta_path),
              'build_lisp': str(build_file), 'dwg': str(dwg_path) if dwg_path.exists() else None,
              'dwg_run': str(dwg_run_path) if dwg_run_path.exists() else None,
              'cad_executed': bool(args.host),
              'cad_ok': cad_ok, 'cad_detail': cad_detail,
              'ifc': str(ifc_path) if ifc_path.exists() else None,
              'validation': validation}
    report_path = args.work_dir / '4-arch-pipeline-report.json'
    json.dump(report, open(report_path, 'w', encoding='utf-8'),
              ensure_ascii=False, indent=1)
    print('报告:', report_path)
    sys.exit(0 if cad_ok and (not args.host or (validation and not validation['errors'])) else 1)


if __name__ == '__main__':
    main()
