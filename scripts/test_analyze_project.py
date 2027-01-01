#!/usr/bin/env python3
"""Unit tests for scripts/analyze_project.py.

Standard library only:
  python3 scripts/test_analyze_project.py
  python3 -m unittest scripts/test_analyze_project.py
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = Path(__file__).resolve().parent / "analyze_project.py"


def load_module():
    spec = importlib.util.spec_from_file_location("analyze_project", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ap = load_module()


def write(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def make_pkg(root: Path, name: str, *, meta_style: str = "direct",
             files: list[str] | None = None, source: str | None = None,
             readme: bool = True, plan: str | None = None,
             test: bool = False, version: str = "0.1.0") -> Path:
    d = root / name
    d.mkdir(parents=True, exist_ok=True)
    files = files if files is not None else [name]
    if meta_style == "dotlist":
        file_block = ":files . (" + " ".join(f'"{f}"' for f in files) + ")"
    else:
        file_block = ":FILES " + " ".join(f'"{f}"' for f in files)
    pkg_text = (
        "(@:def-pkg '((:NAME . \"%s\")\n"
        "  (:VERSION . \"%s\")\n"
        "  (:CATEGORY . \"测试\")\n"
        "  (:REQUIRED . \"base\")\n"
        "  (:DESCRIPTION . \"fixture package\")\n"
        "  (%s)))\n" % (name, version, file_block)
    )
    write(d / "pkg.lsp", pkg_text)
    if readme:
        write(d / "README.md", f"# {name}\n")
    if plan is not None:
        write(d / "PLAN.md", plan)
    write(d / (name + ".lsp"), source if source is not None else (
        "(defun %s:hello () \"hello\" (princ \"hi\"))\n" % name
    ))
    if test:
        write(d / "test.lsp", "; fixture test\n")
    return d


def make_docs_ok(root: Path, names: list[str]) -> None:
    docs = root / "docs"
    write(docs / "catalog.json", json.dumps({"packages": [
        {"name": n, "version": "0.1.0", "files": 1, "defuns": 1, "ai_entries": 0}
        for n in names
    ]}, ensure_ascii=False, indent=2))
    write(docs / "capability-registry.json", json.dumps({
        "meta": {"unregistered_count": 0, "maturity_counts": {"verified": 0}},
        "packages": [
            {"name": n, "version": "0.1.0", "ai_entries": 0} for n in names
        ],
        "entries": [],
        "planned_entries": [],
    }, ensure_ascii=False, indent=2))
    write(docs / "compliance-rules.json", json.dumps({
        "rules": [], "summary": {"by_status": {}},
    }, ensure_ascii=False, indent=2))
    write(docs / "bench" / "drawings" / "manifest.json", json.dumps({
        "cases": [{"id": f"c{i}"} for i in range(10)],
    }, ensure_ascii=False, indent=2))
    write(docs / "ai-work-queue.json", json.dumps({
        "meta": {"summary": {"total": 0, "by_kind": {}}}, "items": [],
    }, ensure_ascii=False, indent=2))


class ParseHelpersTest(unittest.TestCase):
    def test_extract_files_supports_both_styles_and_comments(self):
        direct = (
            '(:FILES "a" "b"\n'
            '  ;; comment with ) and "quotes" are ignored after ;\n'
            '  "c"))'
        )
        self.assertEqual(ap.extract_files(direct), ["a", "b", "c"])
        dotted = '(:files . ("x" "y.lsp"))'
        self.assertEqual(ap.extract_files(dotted), ["x", "y.lsp"])
        self.assertEqual(ap.extract_files("(:NAME . \"no-files\")"), [])

    def test_parse_meta_case_insensitive_and_numeric(self):
        text = (
            "(:name . \"demo\") (:version . \"1.2.3\")\n"
            "(:category . \"测试\") (:opensource . 0)"
        )
        meta = ap.parse_meta(text)
        self.assertEqual(meta["NAME"], "demo")
        self.assertEqual(meta["VERSION"], "1.2.3")
        self.assertEqual(meta["OPENSOURCE"], "0")
        self.assertNotIn("DESCRIPTION", meta)

    def test_file_entry_exists_accepts_lsp_shorthand(self):
        with tempfile.TemporaryDirectory(prefix="ap-helper-") as td:
            d = Path(td)
            write(d / "foo.lsp", "")
            write(d / "res.dll", "")
            self.assertTrue(ap.file_entry_exists(d, "foo"))
            self.assertTrue(ap.file_entry_exists(d, "foo.lsp"))
            self.assertTrue(ap.file_entry_exists(d, "res.dll"))
            self.assertFalse(ap.file_entry_exists(d, "missing"))


class AnalyzeProjectTest(unittest.TestCase):
    def test_scan_packages_and_findings(self):
        with tempfile.TemporaryDirectory(prefix="ap-scan-") as td:
            root = Path(td).resolve()
            make_pkg(root, "good", files=["good", "extra"], test=True,
                     plan="- [x] done\n- [ ] open item one\n",
                     source=(
                         "(defun good:ai-run (x) \"AI doc\" x)\n"
                         "; TODO: clean this up\n"
                     ))
            write(root / "good" / "extra.lsp", "(defun good:extra () T)\n")
            make_pkg(root, "dotlist", meta_style="dotlist",
                     files=["dotlist", "missing.dll"],
                     readme=False, source="(defun dotlist:ai-go () T)\n")
            write(root / "dotlist" / "stray.lsp", "(defun dotlist:stray () T)\n")
            bad = make_pkg(root, "at-bad", files=["at-bad", "absent"],
                           source="(defun at-bad:hello () T)\n")
            (bad / "broken.lsp").write_bytes(b"(defun at-bad:x () T)\n\xff")
            write(root / "orphan" / "stray.lsp", "(defun x () T)\n")
            (root / "tools").mkdir()
            make_docs_ok(root, ["good", "dotlist", "at-bad"])

            report = ap.build_report(root)
            self.assertEqual(report["schema"], "atlisp.project-analysis.v1")
            self.assertEqual(report["summary"]["packages"], 3)
            self.assertEqual(report["summary"]["tiers"]["core"], 1)
            self.assertEqual(report["summary"]["non_package_dirs"],
                             ["orphan", "tools"])
            by_pkg = {p["name"]: p for p in report["packages"]}
            self.assertEqual(by_pkg["good"]["ai_entries"], 1)
            self.assertEqual(by_pkg["good"]["unique_ai_entries"], 1)
            self.assertTrue(by_pkg["good"]["has_test"])
            self.assertEqual(by_pkg["good"]["open_plan_items"], 1)
            self.assertEqual(by_pkg["dotlist"]["listed_files"], 2)
            self.assertIn("stray", by_pkg["dotlist"]["unlisted_files"])

            ids = {f["id"]: f for f in report["findings"]}
            self.assertIn("pkg-encoding:at-bad", ids)
            self.assertEqual(ids["pkg-encoding:at-bad"]["priority"], "P0")
            self.assertIn("files-missing-source:at-bad", ids)
            self.assertIn("files-missing-resource:dotlist", ids)
            self.assertIn("unlisted-source:dotlist", ids)
            self.assertIn("missing-readme:dotlist", ids)
            self.assertIn("missing-tests:at-bad", ids)
            self.assertIn("plan-open:good", ids)
            self.assertIn("todo-debt:good", ids)
            self.assertIn("orphan-dir:orphan", ids)
            # dotlist 是 vendor 包，不产生核心包测试缺口项
            self.assertNotIn("missing-tests:dotlist", ids)
            # good 包无任何问题级 finding（仅 TODO/P2 之外的 check 不应误报）
            self.assertFalse(any(
                f["package"] == "good" and f["priority"] == "P0"
                for f in report["findings"]
            ))

    def test_artifacts_stale_invalid_and_planned(self):
        with tempfile.TemporaryDirectory(prefix="ap-art-") as td:
            root = Path(td).resolve()
            make_pkg(root, "good", files=["good"], test=True)
            write(root / "docs" / "catalog.json", json.dumps({"packages": [
                {"name": "good", "version": "9.9.9", "files": 1,
                 "defuns": 1, "ai_entries": 0},
            ]}))
            write(root / "docs" / "capability-registry.json", json.dumps({
                "meta": {"unregistered_count": 2},
                "packages": [{"name": "good", "version": "0.1.0", "ai_entries": 3}],
                "entries": [],
                "planned_entries": [{"name": "good:ai-planned"}],
            }))
            write(root / "docs" / "compliance-rules.json", json.dumps({
                "rules": [
                    {"id": "R1", "needs_mapping": True, "notes": ""},
                    {"id": "R2", "status": "example-not-verified", "notes": "ok"},
                ],
                "summary": {"by_status": {"example-not-verified": 2}},
            }))
            write(root / "docs" / "bench" / "drawings" / "manifest.json",
                  json.dumps({"cases": [{"id": "c1"}]}))
            write(root / "docs" / "ai-work-queue.json", "{not-json")

            report = ap.build_report(root)
            ids = {f["id"]: f for f in report["findings"]}
            self.assertIn("artifact-catalog:stale", ids)
            self.assertIn("artifact-registry:stale", ids)
            self.assertIn("governance-unregistered", ids)
            self.assertIn("planned-capability", ids)
            self.assertIn("compliance-pending", ids)
            self.assertIn("benchmark-coverage", ids)
            self.assertIn("artifact-workqueue:missing", ids)
            self.assertEqual(ids["artifact-workqueue:missing"]["priority"], "P1")
            self.assertEqual(report["summary"]["artifacts"]["catalog"]["status"],
                             "stale")
            self.assertEqual(report["summary"]["artifacts"]["ai_work_queue"]["status"],
                             "invalid: Expecting property name enclosed in double quotes: line 1 column 2 (char 1)")

    def test_artifacts_missing_files_are_reported_not_crash(self):
        with tempfile.TemporaryDirectory(prefix="ap-missing-") as td:
            root = Path(td).resolve()
            make_pkg(root, "good", files=["good"], test=True)
            report = ap.build_report(root)
            ids = {f["id"]: f for f in report["findings"]}
            for key in (
                "artifact-catalog:missing",
                "artifact-registry:missing",
                "artifact-compliance:missing",
                "artifact-benchmark:missing",
                "artifact-workqueue:missing",
            ):
                self.assertIn(key, ids)
                self.assertEqual(ids[key]["priority"], "P2")

    def test_deterministic_output_and_markdown(self):
        with tempfile.TemporaryDirectory(prefix="ap-md-") as td:
            root = Path(td).resolve()
            make_pkg(root, "at-x", files=["at-x"], test=True,
                     plan="- [ ] pending | pipe\n",
                     source="(defun at-x:ai-run () T)\n; FIXME: note\n")
            make_docs_ok(root, ["at-x"])
            r1 = ap.build_report(root)
            r2 = ap.build_report(root)
            cmp1 = dict(r1)
            cmp2 = dict(r2)
            cmp1.pop("generated_at")
            cmp2.pop("generated_at")
            self.assertEqual(cmp1, cmp2)
            md = ap.render_markdown(r1)
            self.assertIn("# @lisp packages 全项目分析报告", md)
            self.assertIn("## 一、总览", md)
            self.assertIn("### P1", md)
            self.assertIn("包热点排行", md)
            self.assertIn("下一步行动", md)
            self.assertIn("pending \\| pipe", md)
            json.dumps(r1, ensure_ascii=False)

    def test_baseline_diff_added_resolved_and_metric(self):
        with tempfile.TemporaryDirectory(prefix="ap-base-") as td:
            root = Path(td).resolve()
            make_pkg(root, "good", files=["good"], test=True,
                     source="(defun good:hi () T)\n; TODO: temp\n")
            make_docs_ok(root, ["good"])
            baseline = ap.build_report(root)
            base_file = root / "baseline.json"
            base_file.write_text(json.dumps(baseline, ensure_ascii=False),
                                 encoding="utf-8")

            # 解决 TODO，同时删除 README 引入新问题
            write(root / "good" / "good.lsp", "(defun good:hi () T)\n")
            (root / "good" / "README.md").unlink()
            report = ap.build_report(root, base_file)
            diff = report["baseline"]
            self.assertIn("todo-debt:good", diff["resolved_findings"])
            self.assertIn("missing-readme:good", diff["added_findings"])
            self.assertEqual(diff["metric_deltas"]["todos"], -1)
            self.assertEqual(diff["metric_deltas"]["findings_total"], 0)
            md = ap.render_markdown(report)
            self.assertIn("## 二、与基线对比", md)

    def test_cli_errors_and_outputs(self):
        with tempfile.TemporaryDirectory(prefix="ap-cli-") as td:
            root = Path(td).resolve()
            make_pkg(root, "good", files=["good"], test=True)
            make_docs_ok(root, ["good"])
            jout = root / "out" / "report.json"
            mout = root / "out" / "report.md"
            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                rc = ap.main(["--root", str(root), "--json-out", str(jout),
                              "--md-out", str(mout)])
            self.assertEqual(rc, 0)
            self.assertTrue(jout.is_file())
            self.assertTrue(mout.is_file())
            parsed = json.loads(jout.read_text(encoding="utf-8"))
            self.assertEqual(parsed["summary"]["packages"], 1)
            self.assertIn("分析完成", buf.getvalue())

            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                rc = ap.main(["--root", str(root), "--json"])
            self.assertEqual(rc, 0)
            self.assertEqual(json.loads(buf.getvalue())["schema"],
                             ap.SCHEMA)

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = ap.main(["--root", str(root / "missing")])
            self.assertEqual(rc, 2)
            self.assertIn("root 不存在", err.getvalue())

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = ap.main(["--root", str(root), "--baseline",
                              str(root / "no-baseline.json")])
            self.assertEqual(rc, 2)
            self.assertIn("baseline 文件不存在", err.getvalue())

            bad_base = root / "bad.json"
            bad_base.write_text("{broken", encoding="utf-8")
            with self.assertRaises(ValueError):
                ap.load_baseline(bad_base)


if __name__ == "__main__":
    unittest.main()
