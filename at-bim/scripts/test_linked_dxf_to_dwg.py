#!/usr/bin/env python3
"""linked_dxf_to_dwg.py 的清洗逻辑与 LibreDWG 转换/回读单测。"""
from __future__ import annotations

import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location(
    'linked_dxf_to_dwg', SCRIPT_DIR / 'linked_dxf_to_dwg.py')
conv = importlib.util.module_from_spec(spec)
spec.loader.exec_module(conv)


def _write_pairs(path, pairs):
    with open(path, 'w', encoding='utf-8', newline='\n') as f:
        for code, value in pairs:
            f.write(f'{code:3d}\n{value}\n')


def _make_fixture(path):
    """生成带 AT_BIM_IFC XDATA 的夹具：LINE + 网格 POLYLINE + TCH_WALL + ATTDEF。"""
    import ezdxf
    doc = ezdxf.new('R2000')
    doc.appids.add('AT_BIM_IFC')
    msp = doc.modelspace()
    line = msp.add_line((0, 0), (10, 10), dxfattribs={'layer': 'WALL'})
    line.set_xdata('AT_BIM_IFC', [(1000, 'IFC_GLOBALID=GID-LINE'),
                                  (1000, 'DWG_HANDLE=TEST')])
    doc.saveas(path)

    pairs = conv.read_pairs(path)
    items = conv.group_items(pairs)
    # 取 *Model_Space 的 owner 句柄（BLOCK_RECORD 表记录）
    owner = None
    for sec, ent in items:
        if sec != 'TABLES':
            continue
        if ent[0][1] == 'BLOCK_RECORD':
            name = conv.val(ent, 2)
            if name == '*Model_Space':
                owner = conv.val(ent, 5)
                break
    owner = owner or '1F'
    extra = [
        [(0, 'POLYLINE'), (5, 'DE1001'), (330, owner),
         (100, 'AcDbEntity'), (8, '3T_BAR'), (100, 'AcDbPolygonMesh'),
         (66, ' 1'), (10, '0.0'), (20, '0.0'), (30, '0.0'),
         (70, ' 16'), (71, ' 2'), (72, ' 2')],
        [(0, 'VERTEX'), (5, 'DE1002'), (330, 'DE1001'),
         (100, 'AcDbEntity'), (8, '3T_BAR'), (100, 'AcDbVertex'),
         (100, 'AcDbPolygonMeshVertex'), (10, '0.0'), (20, '0.0'),
         (30, '0.0'), (70, ' 64')],
        [(0, 'VERTEX'), (5, 'DE1003'), (330, 'DE1001'),
         (100, 'AcDbEntity'), (8, '3T_BAR'), (100, 'AcDbVertex'),
         (100, 'AcDbPolygonMeshVertex'), (10, '1.0'), (20, '0.0'),
         (30, '0.0'), (70, ' 64')],
        [(0, 'VERTEX'), (5, 'DE1004'), (330, 'DE1001'),
         (100, 'AcDbEntity'), (8, '3T_BAR'), (100, 'AcDbVertex'),
         (100, 'AcDbPolygonMeshVertex'), (10, '1.0'), (20, '1.0'),
         (30, '1.0'), (70, ' 64')],
        [(0, 'VERTEX'), (5, 'DE1005'), (330, 'DE1001'),
         (100, 'AcDbEntity'), (8, '3T_BAR'), (100, 'AcDbVertex'),
         (100, 'AcDbPolygonMeshVertex'), (10, '0.0'), (20, '1.0'),
         (30, '1.0'), (70, ' 64')],
        [(0, 'SEQEND'), (5, 'DE1006'), (330, 'DE1001'),
         (100, 'AcDbEntity'), (8, '3T_BAR')],
        [(0, 'TCH_WALL'), (5, 'DE2001'), (330, owner),
         (100, 'AcDbEntity'), (8, 'WALL'), (100, 'TDbCurveEntity'),
         (1001, 'AT_BIM_IFC'), (1000, 'IFC_GLOBALID=GID-TCH')],
        [(0, 'ATTDEF'), (5, 'DE2002'), (330, owner),
         (100, 'AcDbEntity'), (8, 'TK'), (100, 'AcDbText'),
         (10, '0.0'), (20, '0.0'), (30, '0.0'), (40, '2.5'),
         (1, '图名'), (41, '0.75'), (100, 'AcDbAttributeDefinition'),
         (280, '0'), (3, '图名'), (2, '图名'), (70, '0'), (74, '2'),
         (280, '1'), (101, 'Embedded Object'), (10, '0.0'), (20, '0.0'),
         (30, '0.0'), (40, '0.0'), (1, ''), (2, '图名'),
         (1001, 'AT_BIM_IFC'), (1000, 'IFC_GLOBALID=GID-ATT')],
    ]
    # 将自定义实体/网格/属性定义插入 ENTITIES 的 ENDSEC 之前
    out = []
    in_entities = False
    inserted = False
    for code, value in pairs:
        if code == 0 and value == 'SECTION':
            pending_section = True
        if code == 2 and 'pending_section' in locals() and pending_section:
            in_entities = (value == 'ENTITIES')
            pending_section = False
        if in_entities and code == 0 and value == 'ENDSEC' and not inserted:
            for ent in extra:
                out += ent
            inserted = True
            in_entities = False
        out.append((code, value))
    _write_pairs(path, out)
    return path


class LinkedDxfToDwgTest(unittest.TestCase):
    def test_sanitize_proxy_mesh_attdef_hatch_and_header(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / 'in.dxf'
            dst = Path(tmp) / 'out.dxf'
            pairs = [
                (0, 'SECTION'), (2, 'HEADER'), (9, '$HANDSEED'), (5, '10'),
                (0, 'ENDSEC'),
                (0, 'SECTION'), (2, 'ENTITIES'),
                (0, 'HATCH'), (5, '20'), (330, '1F'),
                (100, 'AcDbEntity'), (8, '0'), (100, 'AcDbHatch'),
                (97, '1'), (330, '99'), (75, '0'),
                (0, 'TCH_WALL'), (5, '21'), (330, '1F'),
                (100, 'AcDbEntity'), (8, 'WALL'), (1001, 'AT_BIM_IFC'),
                (1000, 'IFC_GLOBALID=GID-TCH'), (1000, 'DWG_NOTE=x'),
                (0, 'ENDSEC'),
                (0, 'SECTION'), (2, 'OBJECTS'),
                (0, 'SORTENTSTABLE'), (5, '30'), (331, '20'), (5, '21'),
                (0, 'ENDSEC'), (0, 'EOF'),
            ]
            _write_pairs(src, pairs)
            stats = conv.sanitize_dxf(src, dst)
            out_pairs = conv.read_pairs(dst)
            texts = [v for _, v in out_pairs]
            self.assertIn('ACAD_PROXY_ENTITY', texts)
            self.assertNotIn('TCH_WALL', texts)
            self.assertNotIn('SORTENTSTABLE', texts)
            self.assertEqual(sum(1 for c, _ in out_pairs if c == 330), 2)
            self.assertIn('IFC_GLOBALID=GID-TCH', texts)
            self.assertEqual(stats['proxies'], 1)
            self.assertEqual(stats['xdata_proxies'], 1)
            self.assertEqual(stats['hatch_330_stripped'], 1)
            # HANDSEED 更新为大于最大句柄的新种子（原 10 -> 至少 22）
            seed = None
            out_items = conv.group_items(out_pairs)
            for sec, ent in out_items:
                if sec == '#META' and ent[0][1] == 'SECTION' and conv.val(ent, 2) == 'HEADER':
                    for k, (c, v) in enumerate(ent):
                        if c == 9 and v == '$HANDSEED':
                            for kk in range(k + 1, min(k + 4, len(ent))):
                                if ent[kk][0] == 5:
                                    seed = ent[kk][1]
                                    break
            self.assertIsNotNone(seed)
            self.assertGreater(int(seed, 16), 0x21)

    @unittest.skipUnless(shutil.which('dxf2dwg') and shutil.which('dwg2dxf'),
                         '需要 LibreDWG dxf2dwg/dwg2dxf')
    def test_convert_fixture_preserves_xdata_and_proxy(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / 'linked.dxf'
            out = Path(tmp) / 'linked.dwg'
            report = Path(tmp) / 'report.json'
            _make_fixture(str(src))
            res = conv.convert_linked_dxf(str(src), str(out))
            self.assertTrue(res['ok'], res.get('error'))
            self.assertTrue(out.exists() and out.stat().st_size > 100)
            self.assertGreaterEqual(res['sanitize']['mesh_faces'], 1)
            self.assertEqual(res['sanitize']['custom_types'].get('TCH_WALL'), 1)
            self.assertGreaterEqual(res['sanitize']['att_tags'], 1)
            self.assertEqual(res['verify']['input_annotations'], 3)
            self.assertEqual(res['verify']['dwg_annotations'], 3)
            self.assertEqual(res['verify']['missing_globalids'], [])
            # CLI 报告契约
            env = dict(os.environ)
            cmd = [sys.executable, str(SCRIPT_DIR / 'linked_dxf_to_dwg.py'),
                   str(src), '--out', str(out), '--report', str(report)]
            proc = subprocess.run(cmd, stdout=subprocess.PIPE,
                                  stderr=subprocess.STDOUT, text=True, env=env)
            self.assertEqual(proc.returncode, 0, proc.stdout)
            data = json.loads(report.read_text(encoding='utf-8'))
            self.assertEqual(data['format'], 'at-bim-linked-dxf-to-dwg-v1')
            self.assertTrue(data['ok'])
            self.assertEqual(len(data['results']), 1)


if __name__ == '__main__':
    unittest.main()
