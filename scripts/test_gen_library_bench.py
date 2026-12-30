#!/usr/bin/env python3
"""Unit tests for scripts/gen_library_bench.py (LB-P1-1)."""
import copy
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
MODULE_PATH = ROOT / "scripts" / "gen_library_bench.py"


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


gb = load_module("gen_library_bench", MODULE_PATH)
ev = load_module("eval_drawings", ROOT / "scripts" / "eval_drawings.py")
FIXTURE = ROOT / "docs" / "bench" / "drawings" / "library-fixture.json"


class GenLibraryBenchTest(unittest.TestCase):
    def test_generates_valid_schema_outputs_and_preserves_manifest(self):
        with tempfile.TemporaryDirectory(prefix="libbench-") as td:
            bench = Path(td)
            (bench / "manifest.json").write_text(
                json.dumps({"version": 1, "description": "test",
                            "cases": [{"id": "case-existing", "path": "cases/case-existing",
                                       "name": "已有基准", "discipline": "arch",
                                       "fixture_kind": "synthetic_sample"}]},
                           ensure_ascii=False, indent=2) + "\n",
                encoding="utf-8")
            files, ctx = gb.generate(FIXTURE, bench)
            gb.write_files(bench, files)

            lib = json.loads((bench / "library-samples.json").read_text(encoding="utf-8"))
            self.assertEqual(gb.schema_errors(lib, "atlisp.library-samples.v1"), [])
            self.assertEqual(lib["schema"], "atlisp.library-samples.v1")
            self.assertEqual(len(lib["samples"]), 5)
            self.assertEqual([c["id"] for c in lib["cases"]], gb.CASE_IDS)
            # 未知/未入库块名已脱敏，统计保持
            unknown = [s for s in lib["samples"] if s["status"] == "unknown"]
            self.assertEqual([s["block"] for s in unknown], ["未知块-01", "未知块-02"])
            self.assertEqual(lib["summary"]["unknown"], 2)
            self.assertEqual(lib["summary"]["failed"], 1)
            self.assertEqual(lib["summary"]["with_recommendation"], 1)
            self.assertNotIn("旧款双开门", json.dumps(lib, ensure_ascii=False))
            self.assertNotIn("自定义设备-AX9", json.dumps(lib, ensure_ascii=False))

            manifest = json.loads((bench / "manifest.json").read_text(encoding="utf-8"))
            ids = [c["id"] for c in manifest["cases"]]
            self.assertEqual(ids[0], "case-existing")
            self.assertEqual(ids[-2:], gb.CASE_IDS)

            for cid in gb.CASE_IDS:
                cdir = bench / "cases" / cid
                facts = json.loads((cdir / "expected.facts.json").read_text(encoding="utf-8"))
                self.assertEqual(gb.schema_errors(facts, "atlisp.drawing-facts.v1"), [])
                self.assertEqual(gb.schema_errors(facts["library"], "atlisp.library-samples.v1"), [])
                case = json.loads((cdir / "case.json").read_text(encoding="utf-8"))
                case["_dir"] = cdir
                self.assertEqual(ev.validate_case(case), [])
            spec = json.loads((bench / "cases" / gb.CASE_REUSE_ID / "design-spec.json")
                              .read_text(encoding="utf-8"))
            self.assertEqual(gb.schema_errors(spec, "atlisp.design-spec.v1"), [])
            refs = [e for e in spec["elements"] if e.get("library_ref")]
            self.assertTrue(refs)
            self.assertTrue(all(e.get("library_source") for e in refs))
            fallback = [e for e in spec["elements"] if e.get("fallback_reason")]
            self.assertTrue(fallback)

            report = json.loads((bench / "library-bench-report.json").read_text(encoding="utf-8"))
            self.assertIn("python3 scripts/eval_drawings.py --self-test", report["validation_commands"])
            self.assertTrue(report["unverified_scope"])

    def test_private_blocks_paths_and_local_candidates_are_redacted(self):
        raw = json.loads(FIXTURE.read_text(encoding="utf-8"))
        raw["source"]["drawing"] = "/home/alice/客户项目/私密总图.dwg"
        raw["generated"] = "2026-12-30T00:00:00+08:00"
        priv = raw["samples"][3]
        priv["block"] = "客户私密图块-XYZ"
        priv["suggestions"] = ["/home/alice/secret/lib.dwg"]
        priv["candidates"] = [{
            "source": "local", "id": "D:/secret/private-door.dwg",
            "name": "private-door", "file": "/home/alice/private.dwg", "score": 0.9,
        }, {
            "source": "library", "id": "建筑/门/双开门", "name": "双开门", "score": 0.8,
        }]
        raw["samples"][4]["block"] = "客户私有阀门-V9"
        raw["reuse"]["items"].append({"name": "客户私有阀门-V9", "count": 1,
                                      "reusable": False, "std_node": None})
        raw["summary"]["total"] = 7
        raw["reuse"]["total"] = 7
        with tempfile.TemporaryDirectory(prefix="libbench-priv-") as td:
            inp = Path(td) / "input.json"
            inp.write_text(json.dumps(raw, ensure_ascii=False), encoding="utf-8")
            bench = Path(td) / "bench"
            files, _ = gb.generate(inp, bench)
            gb.write_files(bench, files)
            blob = "\n".join(files.values())
            for leaked in ("客户私密图块-XYZ", "客户私有阀门-V9", "D:/secret",
                           "/home/alice", "private-door", "alice"):
                self.assertNotIn(leaked, blob)
            lib = json.loads((bench / "library-samples.json").read_text(encoding="utf-8"))
            self.assertEqual(lib["source"]["drawing"], "sanitized-library-sample.dwg")
            self.assertTrue(lib["source"]["privacy"]["sanitized"])
            priv_out = next(s for s in lib["samples"] if s["block"] == "未知块-01")
            self.assertEqual(priv_out["candidates"][0]["source"], "local")
            self.assertEqual(priv_out["candidates"][0]["id"], "本地候选-01")
            self.assertEqual(priv_out["candidates"][1]["id"], "建筑/门/双开门")
            self.assertNotIn("file", priv_out["candidates"][0])
            self.assertEqual(gb.schema_errors(lib, "atlisp.library-samples.v1"), [])

    def test_accepts_legacy_audit_export(self):
        audit = {
            "total": 2, "unique": 2, "standard": 0, "unknown": 1,
            "items": [
                {"name": "M1021", "count": 1, "status": "library",
                 "id": "建筑/门/单开门", "std_node": None, "suggestions": None},
                {"name": "旧门", "count": 1, "status": "unknown",
                 "id": None, "std_node": None, "suggestions": ["建筑/门/双开门"]},
            ],
        }
        with tempfile.TemporaryDirectory(prefix="libbench-audit-") as td:
            inp = Path(td) / "audit.json"
            inp.write_text(json.dumps(audit, ensure_ascii=False), encoding="utf-8")
            bench = Path(td) / "bench"
            files, ctx = gb.generate(inp, bench)
            self.assertIn("library-samples.json", files)
            lib = ctx["samples"]
            self.assertEqual(lib["summary"]["total"], 2)
            self.assertEqual(lib["summary"]["library"], 1)
            self.assertEqual(lib["summary"]["unknown"], 1)
            self.assertEqual(lib["summary"]["with_recommendation"], 1)
            self.assertEqual(lib["summary"]["failed"], 0)
            self.assertEqual(lib["samples"][1]["block"], "未知块-01")
            self.assertEqual(lib["samples"][1]["candidates"][0]["id"], "建筑/门/双开门")

    def test_cli_check_is_deterministic_and_detects_tamper(self):
        with tempfile.TemporaryDirectory(prefix="libbench-check-") as td:
            bench = Path(td)
            self.assertEqual(gb.main(["--input", str(FIXTURE), "--bench-dir", str(bench)]), 0)
            first = {p.relative_to(bench).as_posix(): p.read_bytes()
                     for p in bench.rglob("*") if p.is_file()}
            self.assertEqual(gb.main(["--input", str(FIXTURE), "--bench-dir", str(bench)]), 0)
            second = {p.relative_to(bench).as_posix(): p.read_bytes()
                      for p in bench.rglob("*") if p.is_file()}
            self.assertEqual(first, second)
            self.assertEqual(gb.main(["--input", str(FIXTURE), "--bench-dir", str(bench),
                                      "--check"]), 0)
            target = bench / "library-samples.json"
            target.write_text(target.read_text(encoding="utf-8") + " ", encoding="utf-8")
            self.assertEqual(gb.main(["--input", str(FIXTURE), "--bench-dir", str(bench),
                                      "--check"]), 1)

    def test_eval_detects_lost_library_status_and_recommendation(self):
        case_dir = ROOT / "docs" / "bench" / "drawings" / "cases" / gb.CASE_AUDIT_ID
        case = json.loads((case_dir / "case.json").read_text(encoding="utf-8"))
        case["_dir"] = case_dir
        exp = json.loads((case_dir / "expected.facts.json").read_text(encoding="utf-8"))
        ok = ev.evaluate_case(exp, exp, case)
        self.assertEqual(ok["failures"], [])
        self.assertEqual(ok["metrics"]["library_block_recall"], 1.0)
        self.assertEqual(ok["metrics"]["unknown_recommend_recall"], 1.0)
        self.assertEqual(ok["metrics"]["library_reuse_rate_match"], 1.0)

        bad = copy.deepcopy(exp)
        unknown = next(s for s in bad["library"]["samples"] if s["status"] == "unknown")
        unknown["candidates"] = []
        unknown["suggestions"] = []
        res = ev.evaluate_case(bad, exp, case)
        self.assertLess(res["metrics"]["unknown_recommend_recall"], 1.0)
        self.assertTrue(res["failures"])

        bad2 = copy.deepcopy(exp)
        bad2["library"]["samples"][0]["status"] = "unknown"
        res2 = ev.evaluate_case(bad2, exp, case)
        self.assertLess(res2["metrics"]["library_block_recall"], 1.0)


if __name__ == "__main__":
    unittest.main()
