#!/usr/bin/env python3
"""Tests for scripts/import_kb_samples.py + eval_drawings --bench-dir."""
from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent


class ImportKbSamplesTest(unittest.TestCase):
    def test_import_and_eval_private_pack(self):
        with tempfile.TemporaryDirectory(prefix="kb-import-test-") as td:
            tmp = Path(td)
            ext = tmp / "extract" / "proj"
            ext.mkdir(parents=True)
            graph = tmp / "graph"
            graph.mkdir()
            meta = {
                "schema_version": "0.2",
                "producer": "ezdxf-vector",
                "source_file": "/private/Design/proj/demo.dwg",
                "layers": [
                    {"name": "WALL", "color": 7, "linetype": "Continuous", "on": True, "frozen": False},
                    {"name": "AXIS", "color": 1, "linetype": "Continuous", "on": True, "frozen": False},
                ],
                "blocks": [{"name": "M1021"}, {"name": "C1515"}],
                "texts": ["办公室", "1", "A"],
                "text_items": [
                    {"text": "办公室", "layer": "WALL", "x": 100, "y": 200},
                    {"text": "1", "layer": "AXIS", "x": 50, "y": 10},
                    {"text": "A", "layer": "AXIS", "x": 10, "y": 50},
                ],
                "layer_text_stats": {"WALL": 1, "AXIS": 2},
                "title_block": {
                    "drawing_title": "一层平面图", "drawing_no": "A-101",
                    "scale": "1:100", "date": "2024-01-02", "designer": "示例",
                },
                "extents": {"min": [0, 0], "max": [10000, 8000]},
                "entity_stats": {"LINE": 100, "LWPOLYLINE": 5, "TEXT": 3, "DIMENSION": 2, "ACAD_TABLE": 1},
                "dimensions": [
                    {"type": "32", "value": 6000.0, "text": "", "layer": "AXIS", "x": 100, "y": 0},
                    {"type": "32", "value": 4000.0, "text": "", "layer": "AXIS", "x": 0, "y": 100},
                ],
                "diagnostics": {"risk": "low", "proxy_entities": 0},
                "layouts": ["Model", "Layout1"],
                "unit": "mm",
                "scale": {"raw": "1:100", "ratio": 0.01, "kind": "metric"},
                "block_refs": [
                    {"name": "M1021", "x": 1, "y": 2, "layer": "WALL"},
                    {"name": "C1515", "x": 3, "y": 4, "layer": "WALL"},
                ],
            }
            (ext / "demo.json").write_text(json.dumps(meta, ensure_ascii=False), encoding="utf-8")
            (graph / "knowledge.json").write_text(json.dumps({
                "nodes": [{
                    "id": "x", "label": "demo", "type": "ArchitecturalDrawing",
                    "discipline": "Architecture", "source_file": "/private/Design/proj/demo.dwg",
                }],
                "edges": [],
            }, ensure_ascii=False), encoding="utf-8")
            out = tmp / "out"
            r = subprocess.run([
                sys.executable, str(HERE / "import_kb_samples.py"),
                "--graph", str(graph / "knowledge.json"),
                "--extract-dir", str(tmp / "extract"),
                "--out-dir", str(out),
                "--max-samples", "5", "--min-entities", "1",
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            manifest = json.loads((out / "manifest.json").read_text(encoding="utf-8"))
            self.assertEqual(len(manifest["cases"]), 1)
            case = manifest["cases"][0]
            self.assertEqual(case["discipline"], "arch")
            facts = json.loads((out / case["path"] / "expected.facts.json").read_text(encoding="utf-8"))
            self.assertEqual(facts["schema"], "atlisp.drawing-facts.v1")
            self.assertEqual(facts["summary"]["dimension_count"], 2)
            self.assertEqual(facts["frames"][0]["titleblock"]["number"], "A-101")
            self.assertEqual(len(facts["grids"]), 2)
            v = subprocess.run([
                sys.executable, str(HERE / "eval_drawings.py"),
                "--bench-dir", str(out), "--validate-only",
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(v.returncode, 0, v.stderr + v.stdout)
            st = subprocess.run([
                sys.executable, str(HERE / "eval_drawings.py"),
                "--bench-dir", str(out), "--self-test",
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(st.returncode, 0, st.stderr + st.stdout)
            self.assertIn("dimensions_recall", st.stdout)

    def test_public_bench_unchanged(self):
        r = subprocess.run([
            sys.executable, str(HERE / "eval_drawings.py"), "--validate-only",
        ], capture_output=True, text=True, timeout=30)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("summary:", r.stdout)


if __name__ == "__main__":
    unittest.main()
