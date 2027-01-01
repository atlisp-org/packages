#!/usr/bin/env python3
"""Unit tests for scripts/orchestrate_optimization.py.

Standard library only:
  python3 scripts/test_orchestrate_optimization.py
  python3 -m unittest scripts/test_orchestrate_optimization.py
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
SCRIPT = Path(__file__).resolve().parent / "orchestrate_optimization.py"


def load_module():
    spec = importlib.util.spec_from_file_location("orchestrate_optimization", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


oo = load_module()


def write(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def write_json(path: Path, data) -> None:
    write(path, json.dumps(data, ensure_ascii=False, indent=2))


def finding(fid: str, kind: str, priority: str = "P2", package: str = "",
            *, title: str | None = None, action: str = "修复", evidence: str = "evidence"):
    return {
        "id": fid,
        "kind": kind,
        "priority": priority,
        "package": package,
        "title": title or f"{fid} title",
        "action": action,
        "evidence": evidence,
    }


def analysis_of(*findings):
    return {
        "schema": "atlisp.project-analysis.v1",
        "generated_at": "2027-01-01T00:00:00+08:00",
        "summary": {"packages": 2, "findings": {"total": len(findings)}},
        "findings": list(findings),
        "packages": [],
    }


def make_project(root: Path) -> None:
    pkg = root / "at-demo"
    pkg.mkdir(parents=True)
    write(pkg / "pkg.lsp", (
        "(@:def-pkg '((:NAME . \"at-demo\")\n"
        "  (:VERSION . \"0.1.0\")\n"
        "  (:CATEGORY . \"测试\")\n"
        "  (:DESCRIPTION . \"fixture\")\n"
        "  (:FILES \"at-demo\")))\n"
    ))
    write(pkg / "at-demo.lsp", "(defun at-demo:hello () \"hi\" (princ \"hi\"))\n")
    write(pkg / "README.md", "# at-demo\n")
    write(pkg / "PLAN.md", "- [x] done\n")
    write(pkg / "test.lsp", "; test\n")
    docs = root / "docs"
    write_json(docs / "catalog.json", {"packages": [
        {"name": "at-demo", "version": "0.1.0", "files": 1, "defuns": 1, "ai_entries": 0}
    ]})
    write_json(docs / "capability-registry.json", {
        "meta": {"unregistered_count": 0},
        "packages": [{"name": "at-demo", "version": "0.1.0", "ai_entries": 0}],
        "entries": [], "planned_entries": [],
    })
    write_json(docs / "compliance-rules.json", {"rules": [], "summary": {"by_status": {}}})
    write_json(docs / "bench" / "drawings" / "manifest.json", {"cases": [{"id": f"c{i}"} for i in range(10)]})
    write_json(docs / "ai-work-queue.json", {"meta": {"summary": {"total": 0}}, "items": []})


class PlanBuildTest(unittest.TestCase):
    def test_tasks_dedup_sort_and_templates(self):
        analysis = analysis_of(
            finding("missing-tests:at-a", "missing-tests", "P2", "at-a"),
            finding("artifact-registry:stale", "artifact-stale", "P1", "",
                    action="运行 python3 scripts/gen_capability_registry.py 重新生成"),
            finding("artifact-registry:stale", "artifact-stale", "P1", ""),
            finding("files-missing-resource:at-a", "files-missing-resource", "P1", "at-a"),
            finding("orphan-dir:tools", "orphan-dir", "P2", "tools"),
            finding("weird:1", "unknown-kind", "bad", "at-b"),
        )
        plan = oo.build_plan(analysis, root=ROOT, max_parallel=4)
        ids = [t["finding_id"] for t in plan["tasks"]]
        self.assertEqual(len(ids), len(set(ids)))
        self.assertNotIn("artifact-registry:stale", ids[ids.index("artifact-registry:stale") + 1:])
        # P1 排在 P2 前，非法优先级归一化为 P2 并记录 awarning
        self.assertEqual(plan["tasks"][0]["priority"], "P1")
        self.assertTrue(any("重复 finding id" in w for w in plan["warnings"]))
        self.assertTrue(any("非法优先级" in w for w in plan["warnings"]))
        by_id = {t["finding_id"]: t for t in plan["tasks"]}
        reg = by_id["artifact-registry:stale"]
        self.assertIn("python3 scripts/gen_capability_registry.py --check", reg["commands"])
        self.assertIn("git diff --check", reg["commands"])
        pkg_task = by_id["missing-tests:at-a"]
        self.assertIn("./validate-all.sh at-a --no-audit", pkg_task["commands"])
        self.assertEqual(pkg_task["scope"], "packages/at-a")
        self.assertEqual(by_id["weird:1"]["priority"], "P2")

    def test_schedule_respects_priority_conflicts_and_dependencies(self):
        analysis = analysis_of(
            finding("a:1", "files-missing-resource", "P1", "at-a"),
            finding("a:2", "missing-tests", "P2", "at-a"),
            finding("b:1", "missing-tests", "P2", "at-b"),
            finding("c:1", "todo-debt", "P2", "at-c"),
            finding("artifact-registry:stale", "artifact-stale", "P1", ""),
            finding("orphan-dir:tools", "orphan-dir", "P2", "tools"),
        )
        plan = oo.build_plan(analysis, root=ROOT, max_parallel=2)
        tasks = {t["finding_id"]: t for t in plan["tasks"]}
        # 同包串行：a:2 依赖同包前序任务且不同波
        self.assertIn("opt:a:1", tasks["a:2"]["depends_on"])
        self.assertLess(tasks["a:1"]["wave"], tasks["a:2"]["wave"])
        # 共享生成物任务与包任务不并发
        self.assertNotEqual(tasks["artifact-registry:stale"]["wave"],
                            tasks["a:1"]["wave"])
        for wave in plan["waves"]:
            self.assertLessEqual(wave["count"], 2)
            pkgs = []
            for tid in wave["task_ids"]:
                t = next(x for x in plan["tasks"] if x["id"] == tid)
                if t["package"]:
                    pkgs.append(t["package"])
            self.assertEqual(len(pkgs), len(set(pkgs)))
        scheduled = sorted(tid for w in plan["waves"] for tid in w["task_ids"])
        self.assertEqual(scheduled, sorted(t["id"] for t in plan["tasks"]))
        self.assertEqual(plan["summary"]["tasks"], 6)
        self.assertEqual(plan["summary"]["waves"], len(plan["waves"]))

    def test_max_tasks_defers_low_priority_and_priority_filter(self):
        findings = [finding(f"p{i}:x", "todo-debt", "P2", f"at-{i}") for i in range(4)]
        findings.append(finding("p1:urgent", "files-missing-resource", "P1", "at-u"))
        plan = oo.build_plan(analysis_of(*findings), root=ROOT, max_parallel=4, max_tasks=2)
        self.assertEqual(plan["summary"]["tasks"], 2)
        self.assertEqual(plan["summary"]["deferred"], 3)
        self.assertEqual(plan["tasks"][0]["finding_id"], "p1:urgent")
        self.assertEqual(plan["deferred"][0]["reason"], "max_tasks")
        # P1-only 过滤时 P2 任务不出现在任务与延后列表
        plan = oo.build_plan(analysis_of(*findings), root=ROOT, max_parallel=4,
                             priorities=["P1"])
        self.assertEqual([t["finding_id"] for t in plan["tasks"]], ["p1:urgent"])

    def test_invalid_inputs_raise_or_skip_safely(self):
        with self.assertRaises(ValueError):
            oo.build_plan({"findings": "oops"}, root=ROOT)
        with self.assertRaises(ValueError):
            oo.build_plan(analysis_of(), root=ROOT, max_parallel=0)
        with self.assertRaises(ValueError):
            oo.build_plan(analysis_of(), root=ROOT, max_tasks=-1)
        with self.assertRaises(ValueError):
            oo.build_plan(analysis_of(), root=ROOT, priorities=["P9"])
        plan = oo.build_plan(
            analysis_of({"kind": "x"}, "not-a-dict", finding("../evil", "todo-debt", "P2", "../etc")),
            root=ROOT,
        )
        self.assertEqual(len(plan["tasks"]), 1)
        task = plan["tasks"][0]
        self.assertEqual(task["package"], "")
        self.assertNotIn("../etc", " ".join(task["commands"]))
        self.assertTrue(any("缺少 id" in w for w in plan["warnings"]))

    def test_deterministic_output_and_markdown_escape(self):
        analysis = analysis_of(
            finding("t:1", "todo-debt", "P2", "at-x", title="fix | pipe\nnewline"),
            finding("t:2", "missing-tests", "P1", "at-y"),
        )
        r1 = oo.build_plan(analysis, root=ROOT, max_parallel=1)
        r2 = oo.build_plan(analysis, root=ROOT, max_parallel=1)
        c1, c2 = dict(r1), dict(r2)
        c1.pop("generated_at")
        c2.pop("generated_at")
        self.assertEqual(c1, c2)
        md = oo.render_markdown(r1)
        self.assertIn("# @lisp packages 优化任务编排与执行计划", md)
        self.assertIn("## 二、执行波次安排", md)
        self.assertIn("## 三、任务清单", md)
        self.assertIn("## 四、执行说明", md)
        self.assertIn("fix \\| pipe newline", md)
        json.dumps(r1, ensure_ascii=False)

    def test_empty_findings_plan(self):
        plan = oo.build_plan(analysis_of(), root=ROOT)
        self.assertEqual(plan["summary"]["tasks"], 0)
        self.assertEqual(plan["waves"], [])
        self.assertIn("当前没有需要执行的优化任务", oo.render_markdown(plan))


class CliTest(unittest.TestCase):
    def test_cli_with_analysis_file_and_live_scan(self):
        with tempfile.TemporaryDirectory(prefix="oo-cli-") as td:
            root = Path(td).resolve()
            make_project(root)
            analysis_file = root / "analysis.json"
            write_json(analysis_file, analysis_of(
                finding("missing-tests:at-demo", "missing-tests", "P2", "at-demo")))
            jout = root / "out" / "plan.json"
            mout = root / "out" / "plan.md"
            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                rc = oo.main(["--root", str(root), "--analysis", str(analysis_file),
                              "--json-out", str(jout), "--md-out", str(mout)])
            self.assertEqual(rc, 0)
            self.assertTrue(jout.is_file() and mout.is_file())
            parsed = json.loads(jout.read_text(encoding="utf-8"))
            self.assertEqual(parsed["schema"], oo.SCHEMA)
            self.assertEqual(parsed["summary"]["tasks"], 1)
            self.assertIn("编排完成", buf.getvalue())

            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                rc = oo.main(["--root", str(root), "--json"])
            self.assertEqual(rc, 0)
            live = json.loads(buf.getvalue())
            self.assertEqual(live["schema"], oo.SCHEMA)
            self.assertGreaterEqual(live["source"]["findings"], 1)

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root / "missing")])
            self.assertEqual(rc, 2)
            self.assertIn("root 不存在", err.getvalue())

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root), "--analysis", str(root / "nope.json")])
            self.assertEqual(rc, 2)
            self.assertIn("analysis 文件不存在", err.getvalue())

            bad = root / "bad.json"
            write(bad, "{broken")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root), "--analysis", str(bad)])
            self.assertEqual(rc, 2)
            self.assertIn("analysis 不是有效 JSON", err.getvalue())

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root), "--analysis", str(analysis_file),
                              "--max-parallel", "0"])
            self.assertEqual(rc, 2)
            self.assertIn("--max-parallel", err.getvalue())

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root), "--analysis", str(analysis_file),
                              "--baseline", str(root / "missing-baseline.json"),
                              "--priorities", "P1"])
            self.assertEqual(rc, 0)

            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = oo.main(["--root", str(root), "--baseline",
                              str(root / "missing-baseline.json")])
            self.assertEqual(rc, 2)
            self.assertIn("baseline 文件不存在", err.getvalue())


if __name__ == "__main__":
    unittest.main()
