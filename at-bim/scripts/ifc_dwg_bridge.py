#!/usr/bin/env python3
"""DWG ↔ IFC 信息互通桥：来源映射、DWG/DXF 回写、IFC 同步。

子命令：
  export-map   --ifc file.ifc [...] --out-dir DIR
  annotate-dxf --map map.json --dxf src.dxf --out linked.dxf [--model arch-mep.ifc]
  sync-ifc     --ifc in.ifc --dxf linked.dxf --out out.ifc

XDATA 应用名：AT_BIM_IFC
  IFC_GLOBALID / IFC_MODEL / IFC_CLASS / IFC_NAME / IFC_ELEMENTID / IFC_LEVEL /
  IFC_DISCIPLINE / IFC_SYSTEM
  DWG_NOTE / DWG_NAME / DWG_STATUS  （DWG 侧可编辑回写字段）
"""
import argparse, csv, json, os, re, subprocess, sys
from collections import defaultdict
import ifcopenshell
import ifcopenshell.api.pset as pset_api

APPID = 'AT_BIM_IFC'


def source_dwg_name(path):
    b = os.path.basename(path)
    b = re.sub(r'\.(dxf|dwg)$', '', b, flags=re.I)
    b = re.sub(r'^orig_', '', b)
    # 1-建筑_t3.dxf 是独立源图 1-建筑_t3.dwg，不剥 _t3（其它专业 _t3.dxf 是当前图转换中间件）
    if b == '1-建筑_t3':
        return '1-建筑_t3.dwg'
    b = re.sub(r'_(t3|t9|orig|min|r2013|current_tch|linked)$', '', b, flags=re.I)
    if b in ('arch', 'arch_current') or b.startswith('arch-current'):
        b = '1-建筑'
    if b == '1-建筑_t3':
        return '1-建筑_t3.dwg'
    return b + '.dwg'


def prop_map(prod):
    out = {}
    for rel in getattr(prod, 'IsDefinedBy', None) or []:
        if not rel.is_a('IfcRelDefinesByProperties'):
            continue
        pd = rel.RelatingPropertyDefinition
        if not pd.is_a('IfcPropertySet'):
            continue
        for p in pd.HasProperties:
            v = getattr(p, 'NominalValue', None)
            if v is not None:
                out[p.Name] = str(v.wrappedValue)
    return out


def export_map(ifc_paths, out_dir):
    os.makedirs(out_dir, exist_ok=True)
    links = []
    for path in ifc_paths:
        model = ifcopenshell.open(path)
        base = os.path.basename(path)
        for prod in model.by_type('IfcProduct'):
            if prod.is_a('IfcOpeningElement'):
                # 洞口也有来源信息，但优先让门/窗占同一句柄；保留洞口映射供反向查找
                pass
            pm = prop_map(prod)
            handle = pm.get('DWGHandle') or pm.get('TianzhengHandle') or ''
            dwg_file = pm.get('DWGFile') or pm.get('SourceFile') or ''
            layer = pm.get('DWGLayer') or pm.get('SourceLayer') or ''
            dtype = pm.get('DWGType') or pm.get('SourceType') or pm.get('Source') or ''
            block = pm.get('DWGBlock') or pm.get('BlockName') or ''
            if not dwg_file and dtype.startswith('TCH'):
                dwg_file = '1-建筑.dwg'
            rec = {
                'ifc_file': base,
                'global_id': getattr(prod, 'GlobalId', '') or '',
                'express_id': prod.id(),
                'ifc_class': prod.is_a(),
                'name': getattr(prod, 'Name', '') or '',
                'element_id': pm.get('ElementId', '') or '',
                'level': pm.get('Level', '') or '',
                'discipline': pm.get('Discipline', '') or '',
                'system': pm.get('System', '') or '',
                'dwg_file': dwg_file,
                'dwg_handle': handle,
                'dwg_handles': pm.get('DWGHandles') or handle,
                'dwg_layer': layer,
                'dwg_type': dtype,
                'dwg_block': block,
                'linked': bool(handle and dwg_file),
            }
            links.append(rec)
    with open(os.path.join(out_dir, 'ifc-dwg-map.json'), 'w', encoding='utf-8') as f:
        json.dump({'format': 'at-bim-ifc-dwg-map-v1', 'links': links}, f,
                  ensure_ascii=False, indent=1)
    cols = ['ifc_file', 'global_id', 'express_id', 'ifc_class', 'name', 'element_id',
            'level', 'discipline', 'system', 'dwg_file', 'dwg_handle', 'dwg_handles',
            'dwg_layer', 'dwg_type', 'dwg_block', 'linked']
    with open(os.path.join(out_dir, 'ifc-dwg-map.csv'), 'w', encoding='utf-8', newline='') as f:
        w = csv.DictWriter(f, fieldnames=cols)
        w.writeheader()
        for r in links:
            w.writerow(r)
    linked = sum(1 for r in links if r['linked'])
    files = sorted(set(r['dwg_file'] for r in links if r['dwg_file']))
    print(f'export-map: {len(links)} IFC products, linked={linked}, DWG files={len(files)}')
    for lf in files:
        n = sum(1 for r in links if r['dwg_file'] == lf and r['linked'])
        print(f'  {lf}: {n}')
    return links


def load_map(path):
    data = json.load(open(path, encoding='utf-8'))
    return data.get('links', data)


def annotate_dxf(map_path, dxf_path, out_path, model_pref=None):
    links = load_map(map_path)
    target_dwg = source_dwg_name(dxf_path)
    by_handle = {}
    # 优先模型：若指定 model_pref 则只选该 IFC；否则优先 arch-mep/arch
    order = []
    if model_pref:
        order = [model_pref]
    else:
        order = ['arch-mep.ifc', 'arch.ifc', 'architecture.ifc',
                 'structure.ifc', 'fire-protection.ifc', 'plumbing.ifc',
                 'hvac.ifc', 'ventilation.ifc', 'electrical.ifc', 'monitoring.ifc']
    for pref in order:
        for r in links:
            if not r.get('linked'):
                continue
            if r.get('ifc_file') != pref:
                continue
            if target_dwg and r.get('dwg_file') and r['dwg_file'] != target_dwg:
                continue
            for hh in str(r.get('dwg_handles') or r.get('dwg_handle') or '').split(','):
                h = hh.strip().upper()
                if h and h not in by_handle:
                    by_handle[h] = r
    # 未指定模型时，允许后续任意文件补齐
    if not model_pref:
        for r in links:
            if not r.get('linked'):
                continue
            if target_dwg and r.get('dwg_file') and r['dwg_file'] != target_dwg:
                continue
            for hh in str(r.get('dwg_handles') or r.get('dwg_handle') or '').split(','):
                h = hh.strip().upper()
                if h and h not in by_handle:
                    by_handle[h] = r

    import ezdxf
    doc = ezdxf.readfile(dxf_path)
    if APPID not in doc.appids:
        doc.appids.add(APPID)
    msp = doc.modelspace()
    n = 0
    for e in msp:
        try:
            h = str(e.dxf.handle or '').upper()
        except Exception:
            continue
        r = by_handle.get(h)
        if not r:
            continue
        vals = [
            f"IFC_MODEL={r['ifc_file']}",
            f"IFC_GLOBALID={r['global_id']}",
            f"IFC_EXPRESSID={r['express_id']}",
            f"IFC_CLASS={r['ifc_class']}",
            f"IFC_NAME={r['name']}",
            f"IFC_ELEMENTID={r['element_id']}",
            f"IFC_LEVEL={r['level']}",
            f"IFC_DISCIPLINE={r['discipline']}",
            f"IFC_SYSTEM={r['system']}",
            f"DWG_FILE={r.get('dwg_file', '')}",
            f"DWG_HANDLE={r.get('dwg_handle', '')}",
            f"DWG_HANDLES={r.get('dwg_handles', r.get('dwg_handle', ''))}",
            'DWG_NOTE=',
            'DWG_NAME=',
            'DWG_STATUS=LINKED',
        ]
        e.set_xdata(APPID, [(1000, v) for v in vals])
        n += 1
    doc.saveas(out_path)
    print(f'annotate-dxf: source={os.path.basename(dxf_path)} target={target_dwg} '
          f'entities={len(list(msp))} tagged={n} -> {out_path}')
    return n


def read_xdata_kv(e):
    try:
        xd = e.get_xdata(APPID)
    except Exception:
        return None
    out = {}
    for code, val in xd:
        if code != 1000:
            continue
        s = str(val)
        if '=' in s:
            k, v = s.split('=', 1)
            out[k] = v
    return out if out.get('IFC_GLOBALID') else None


def sync_ifc(ifc_path, dxf_path, out_path):
    import ezdxf
    doc = ezdxf.readfile(dxf_path)
    records = []
    for e in doc.modelspace():
        kv = read_xdata_kv(e)
        if kv:
            records.append(kv)
    model = ifcopenshell.open(ifc_path)
    by_gid = {getattr(p, 'GlobalId', ''): p for p in model.by_type('IfcProduct')}
    n = 0
    for kv in records:
        p = by_gid.get(kv.get('IFC_GLOBALID'))
        if p is None:
            continue
        name = kv.get('DWG_NAME', '').strip()
        note = kv.get('DWG_NOTE', '').strip()
        status = kv.get('DWG_STATUS', '').strip()
        if name:
            p.Name = name
        # 写/更新 DWG_Sync 属性集
        ps = None
        for rel in getattr(p, 'IsDefinedBy', None) or []:
            if rel.is_a('IfcRelDefinesByProperties'):
                pd = rel.RelatingPropertyDefinition
                if pd.is_a('IfcPropertySet') and pd.Name == 'DWG_Sync':
                    ps = pd
                    break
        if ps is None:
            ps = pset_api.add_pset(model, product=p, name='DWG_Sync')
        props = {
            'DWGFile': kv.get('DWG_FILE', '') or os.path.basename(dxf_path),
            'DWGHandle': kv.get('DWG_HANDLE', ''),
            'IFCModel': kv.get('IFC_MODEL', ''),
            'IFCGlobalId': kv.get('IFC_GLOBALID', ''),
            'DWGName': name,
            'DWGNote': note,
            'DWGStatus': status or 'LINKED',
        }
        try:
            pset_api.edit_pset(model, pset=ps, properties=props)
        except Exception:
            pass
        n += 1
    model.write(out_path)
    print(f'sync-ifc: records={len(records)} synced={n} -> {out_path}')
    return n


def main():
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest='cmd', required=True)
    p = sub.add_parser('export-map')
    p.add_argument('--ifc', nargs='+', required=True)
    p.add_argument('--out-dir', required=True)
    p = sub.add_parser('annotate-dxf')
    p.add_argument('--map', required=True)
    p.add_argument('--dxf', required=True)
    p.add_argument('--out', required=True)
    p.add_argument('--model', default=None)
    p = sub.add_parser('sync-ifc')
    p.add_argument('--ifc', required=True)
    p.add_argument('--dxf', required=True)
    p.add_argument('--out', required=True)
    args = ap.parse_args()
    if args.cmd == 'export-map':
        export_map(args.ifc, args.out_dir)
    elif args.cmd == 'annotate-dxf':
        annotate_dxf(args.map, args.dxf, args.out, args.model)
    elif args.cmd == 'sync-ifc':
        sync_ifc(args.ifc, args.dxf, args.out)


if __name__ == '__main__':
    main()
