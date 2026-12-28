#!/usr/bin/env python3
"""SE45 斜墙句柄匹配与 LegacyHandle 保留的纯逻辑单测（无需 IFC 模型）。"""
from __future__ import annotations

import importlib.util
import math
import unittest
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location(
    'backfill_se45_handles', SCRIPT_DIR / 'backfill_se45_handles.py')
se45 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(se45)

spec2 = importlib.util.spec_from_file_location(
    'handle_utils', SCRIPT_DIR / 'handle_utils.py')
hu = importlib.util.module_from_spec(spec2)
spec2.loader.exec_module(hu)


def prism_verts(p1, p2, thickness=0.35, height=3.0):
    """给沿 p1->p2 的墙生成 8 个三角网顶点。"""
    dx, dy = p2[0] - p1[0], p2[1] - p1[1]
    ln = math.hypot(dx, dy)
    nx, ny = -dy / ln * thickness / 2.0, dx / ln * thickness / 2.0
    pts = []
    for z in (0.0, height):
        for sx, sy in ((p1[0] + nx, p1[1] + ny), (p2[0] + nx, p2[1] + ny),
                       (p2[0] - nx, p2[1] - ny), (p1[0] - nx, p1[1] - ny)):
            pts.extend((sx, sy, z))
    return pts


def seg(handle, layer, x1, y1, x2, y2):
    return {'handle': handle, 'layer': layer, 'x1': x1, 'y1': y1,
            'x2': x2, 'y2': y2, 'length': math.hypot(x2 - x1, y2 - y1)}


class HandleBackfillTest(unittest.TestCase):
    def test_legacy_handle_preserved_when_dxf_handle_changes(self):
        # 1-建筑.dwg 重存后 W-L1-6662 旧句柄 41B6 -> 当前 DXFOUT 5175
        props = hu.legacy_handle_props({'TianzhengHandle': '41B6'}, '5175')
        self.assertEqual(props, {'LegacyHandle': '41B6'})
        self.assertEqual(hu.legacy_handle_props(
            {'TianzhengHandle': '5175', 'LegacyHandle': '41B6'}, '5175'), {})
        self.assertEqual(hu.legacy_handle_props(
            {'DWGHandle': '41B6'}, '5175'), {'LegacyHandle': '41B6'})
        self.assertEqual(hu.legacy_handle_props(
            {'TianzhengHandle': '5175', 'LegacyHandle': '41B6'}, '9999'), {})
        self.assertEqual(hu.legacy_handle_props({}, '5175'), {})
        self.assertEqual(hu.legacy_handle_props({'TianzhengHandle': '41B6'}, ''), {})

    def test_diagonal_se45_wall_matches_both_side_lines(self):
        p1, p2 = (5228.2, -612.15), (5233.535, -606.85)
        verts = prism_verts(p1, p2, thickness=0.35)
        dx, dy = p2[0] - p1[0], p2[1] - p1[1]
        ln = math.hypot(dx, dy)
        ux, uy = dx / ln, dy / ln
        nx, ny = -uy * 0.175, ux * 0.175
        lines = []
        # 两侧墙面各断成 3 段（T3 双线遇到门窗/交点断开）
        for side, sign in (('A', 1), ('B', -1)):
            for i in range(3):
                t0 = ln * i / 3.0
                t1 = ln * (i + 1) / 3.0
                x1 = p1[0] + ux * t0 + nx * sign
                y1 = p1[1] + uy * t0 + ny * sign
                x2 = p1[0] + ux * t1 + nx * sign
                y2 = p1[1] + uy * t1 + ny * sign
                lines.append(seg(f'1E{side}{i}', 'WALL', x1, y1, x2, y2))
        # 干扰线：不平行、平行但偏离过远
        lines.append(seg('BAD1', 'WALL', 5228.0, -611.0, 5233.0, -611.0))
        lines.append(seg('BAD2', 'WALL', 5228.2 + 0.9, -612.15 + 0.9,
                         5233.535 + 0.9, -606.85 + 0.9))
        hits = se45.match_wall_lines(verts, lines)
        self.assertEqual({h['handle'] for h in hits},
                         {f'1E{s}{i}' for s in 'AB' for i in range(3)})

    def test_axis_aligned_wall_still_matches(self):
        verts = prism_verts((0.0, 0.0), (5.0, 0.0), thickness=0.2)
        lines = [
            seg('H1', 'WALL', 0.0, -0.1, 2.5, -0.1),
            seg('H2', 'WALL', 2.5, -0.1, 5.0, -0.1),
            seg('H3', 'WALL', 0.0, 0.1, 5.0, 0.1),
            seg('V1', 'WALL', 2.0, -0.1, 2.0, 0.1),
            seg('FAR', 'WALL', 0.0, 0.5, 5.0, 0.5),
        ]
        hits = se45.match_wall_lines(verts, lines)
        self.assertEqual({h['handle'] for h in hits}, {'H1', 'H2', 'H3'})

    def test_polygon_mesh_conversion_geometry(self):
        # 45° 墙顶点凸包应保留 4 个平面角点（上下两层去重）
        p1, p2 = (0.0, 0.0), (10.0, 10.0)
        verts = prism_verts(p1, p2)
        edges, center = se45.wall_long_edges(verts)
        self.assertEqual(len(edges), 2)
        self.assertAlmostEqual(edges[0][4], math.hypot(10, 10), places=5)
        self.assertAlmostEqual(center[0], 5.0, places=5)
        self.assertAlmostEqual(center[1], 5.0, places=5)


if __name__ == '__main__':
    unittest.main()
