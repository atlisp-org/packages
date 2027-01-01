#!/usr/bin/env python3
"""Unit tests for docs/capability-registry.json and its generator parser.

Standard library only:
  python3 scripts/test_capability_registry.py
  python3 -m unittest scripts/test_capability_registry.py
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
REGISTRY = ROOT / "docs" / "capability-registry.json"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.capability.v1.schema.json"
EXAMPLE = ROOT / "docs" / "schemas" / "examples" / "atlisp.capability.v1.json"
SCRIPT = Path(__file__).resolve().parent / "gen_capability_registry.py"
ROUTER_SCRIPT = Path(__file__).resolve().parent / "capability_router.py"

REPRESENTATIVE_PACKAGES = {
    "at-digital", "at-validate", "at-proxy", "at-bim", "at-library",
    "at-bms", "at-site", "prefabricated-building", "at-pm", "at-hatch",
}
REPRESENTATIVE_ENTRIES = {
    "at-digital:ai-extract",
    "at-validate:ai-governance-check",
    "at-validate:ai-fire-check",
    "at-proxy:ai-risk-report",
    "at-bim:ai-clash-report",
    "at-library:ai-audit-drawing",
    "at-bms:ai-export",
    "at-site:ai-tower-crane",
    "prefabricated-building:ai-prefab-bom",
    "@pm:ai-drawing-meta",
}


def load_json(path: Path):
    return json.loads(path.read_text(encoding="utf-8"))


def load_validator():
    path = ROOT / "scripts" / "validate_schemas.py"
    spec = importlib.util.spec_from_file_location("validate_schemas", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_generator():
    sys.path.insert(0, str(SCRIPT.parent))
    spec = importlib.util.spec_from_file_location("gen_capability_registry", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_router():
    sys.path.insert(0, str(ROUTER_SCRIPT.parent))
    spec = importlib.util.spec_from_file_location("capability_router", ROUTER_SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class CapabilityRegistryTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.doc = load_json(REGISTRY)
        cls.schema = load_json(SCHEMA)
        cls._validator = load_validator()
        cls.entries_by_name = {e["name"]: e for e in cls.doc["entries"]}
        cls.packages_by_name = {p["name"]: p for p in cls.doc["packages"]}

    def test_registry_matches_schema(self):
        errors = self._validator.validate(self.doc, self.schema, "$")
        self.assertEqual(errors, [], f"registry schema errors: {errors[:10]}")

    def test_example_matches_schema(self):
        example = load_json(EXAMPLE)
        errors = self._validator.validate(example, self.schema, "$")
        self.assertEqual(errors, [], f"example schema errors: {errors[:10]}")

    def test_meta(self):
        meta = self.doc["meta"]
        self.assertEqual(meta["schema"], "atlisp.capability.v1")
        for key in ("generated", "schema", "version", "source"):
            self.assertIsInstance(meta[key], str)
            self.assertTrue(meta[key])
        self.assertEqual(meta["package_count"], len(self.doc["packages"]))
        self.assertEqual(meta["entry_count"], len(self.doc["entries"]))

    def test_entries_non_empty_and_unique(self):
        self.assertGreater(len(self.doc["packages"]), 0)
        self.assertGreater(len(self.doc["entries"]), 100)
        names = [e["name"] for e in self.doc["entries"]]
        self.assertEqual(len(names), len(set(names)), "duplicate entry names")

    def test_representative_packages_and_entries(self):
        missing_pkgs = REPRESENTATIVE_PACKAGES - set(self.packages_by_name)
        self.assertFalse(missing_pkgs, f"missing packages: {missing_pkgs}")
        missing_entries = REPRESENTATIVE_ENTRIES - set(self.entries_by_name)
        self.assertFalse(missing_entries, f"missing entries: {missing_entries}")
        for pkg in REPRESENTATIVE_PACKAGES:
            self.assertGreater(self.packages_by_name[pkg]["ai_entries"], 0, pkg)

    def test_package_counts_match_entries(self):
        counts = {}
        for e in self.doc["entries"]:
            counts[e["package"]] = counts.get(e["package"], 0) + 1
        for pkg in self.doc["packages"]:
            self.assertEqual(pkg["ai_entries"], counts.get(pkg["name"], 0), pkg["name"])
            self.assertIsInstance(pkg["version"], str)
            self.assertIsInstance(pkg["category"], str)
            self.assertIsInstance(pkg["description"], str)

    def test_entry_fields_and_source_lines(self):
        lines_cache = {}
        for e in self.doc["entries"]:
            self.assertTrue(e["local_name"].startswith("ai-"), e["name"])
            self.assertEqual(e["name"], f"{e['namespace']}:{e['local_name']}")
            self.assertIsInstance(e["params"], list)
            self.assertTrue(all(isinstance(p, str) for p in e["params"]))
            self.assertIsInstance(e["interactive"], bool)
            self.assertIsInstance(e["write"], bool)
            self.assertIn(e["origin"], ("pkg-files", "unlisted", "unknown"))
            src = ROOT / e["source_file"]
            self.assertTrue(src.is_file(), f"missing source: {e['source_file']}")
            if e["source_file"] not in lines_cache:
                lines_cache[e["source_file"]] = src.read_text(
                    encoding="utf-8", errors="ignore").splitlines()
            lines = lines_cache[e["source_file"]]
            self.assertGreaterEqual(e["line"], 1)
            self.assertLessEqual(e["line"], len(lines))
            self.assertIn("(defun", lines[e["line"] - 1])
            self.assertIn(e["local_name"], lines[e["line"] - 1])

    def test_registry_source_lines_are_validated(self):
        gen = load_generator()
        self.assertEqual(gen.validate_registry_lines(self.doc, ROOT), [])

    def test_key_entries_metadata(self):
        gov = self.entries_by_name["at-validate:ai-governance-check"]
        self.assertEqual(gov["package"], "at-validate")
        self.assertEqual(gov["params"], ["opts"])
        self.assertFalse(gov["interactive"])
        self.assertIn("ai-governance-check", gov["example"])
        self.assertIn("atlisp.governance.v1", gov["doc"])
        self.assertEqual(gov["returns"], "alist")

        extract = self.entries_by_name["at-digital:ai-extract"]
        self.assertEqual(extract["params"], ["ss", "opts"])
        self.assertFalse(extract["write"])

        # multiline parameter list in at-hatch/preview.lsp
        pat = self.entries_by_name["at-hatch:ai-pattern-table"]
        self.assertEqual(pat["params"], ["names", "pt", "cell-w", "cell-h", "cols", "scale"])

        # namespace alias (at-pm uses @pm:, never inferred from directory name)
        meta = self.entries_by_name["@pm:ai-drawing-meta"]
        self.assertEqual(meta["package"], "at-pm")
        self.assertEqual(meta["namespace"], "@pm")

    def test_flags_for_known_entries(self):
        self.assertTrue(self.entries_by_name["at-site:ai-tower-crane"]["write"])
        self.assertFalse(self.entries_by_name["at-library:ai-audit-drawing"]["write"])
        self.assertTrue(self.entries_by_name["at-validate:ai-review-walk"]["interactive"])


class GovernanceTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.gen = load_generator()
        cls.doc = load_json(REGISTRY)
        cls.ledger = load_json(ROOT / "docs" / "capability-governance.json")

    def _entry(self, **kw):
        base = {
            "name": "p:ai-demo", "package": "p", "namespace": "p",
            "local_name": "ai-demo", "params": [], "source_file": "p/a.lsp",
            "line": 1, "interactive": False, "write": False, "origin": "pkg-files",
            "maturity": "reference_only", "requires": [], "evidence": [],
            "limitations": ["未验证"], "to_verify": ["补充证据"],
            "verification_layer": [], "registered": True, "verified": False,
        }
        base.update(kw)
        return base

    def _doc(self, entry):
        return {"meta": {}, "packages": [{"name": "p"}], "entries": [entry]}

    def _gov(self):
        return {
            "meta": {"schema": "atlisp.capability-governance.v1"},
            "defaults": self.ledger["defaults"],
            "baseline": {"p": ["ai-demo"]},
            "capabilities": {},
        }

    def test_governance_fields_present_on_every_entry(self):
        allowed = {"verified", "pilot", "reference_only", "blocked"}
        for e in self.doc["entries"]:
            self.assertIn(e["maturity"], allowed, e["name"])
            self.assertTrue(e["registered"], e["name"])
            self.assertEqual(e["verified"], e["maturity"] == "verified", e["name"])
            for field in ("requires", "evidence", "limitations", "to_verify", "verification_layer"):
                self.assertIsInstance(e[field], list, f"{e['name']}.{field}")
            if e["maturity"] == "verified":
                self.assertTrue(e["evidence"], e["name"])
                self.assertTrue(e["limitations"], e["name"])
                self.assertTrue(e["verification_layer"], e["name"])
                for ev in e["evidence"]:
                    self.assertTrue((ROOT / ev["ref"]).is_file(), ev["ref"])

    def test_meta_governance_counts(self):
        meta = self.doc["meta"]
        counts = {"verified": 0, "pilot": 0, "reference_only": 0, "blocked": 0}
        for e in self.doc["entries"]:
            counts[e["maturity"]] += 1
        self.assertEqual(meta["maturity_counts"], counts)
        self.assertEqual(meta["unregistered_count"], 0)
        self.assertEqual(meta["governance"]["schema"], "atlisp.capability-governance.v1")
        self.assertEqual(meta["governance"]["default_maturity"], "reference_only")

    def test_real_registry_passes_governance_gate(self):
        errors = self.gen.validate_governance(self.doc, self.ledger, ROOT)
        self.assertEqual(errors, [])

    def test_verified_without_evidence_rejected(self):
        entry = self._entry(maturity="verified", verified=True, evidence=[],
                            limitations=["未验证"], verification_layer=[])
        errors = self.gen.validate_governance(self._doc(entry), self._gov(), ROOT)
        joined = "\n".join(errors)
        self.assertIn("无证据不得标 verified", joined)
        self.assertIn("verification_layer", joined)

    def test_verified_evidence_file_must_exist(self):
        entry = self._entry(
            maturity="verified", verified=True,
            evidence=[{"layer": "real_cad", "kind": "cad_trace", "ref": "missing/trace.json"}],
            limitations=["仅测试最小场景"], verification_layer=["real_cad"])
        errors = self.gen.validate_governance(self._doc(entry), self._gov(), ROOT)
        self.assertTrue(any("文件不存在" in e for e in errors), errors)

    def test_verified_with_existing_evidence_and_layer_passes(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "evidence.json").write_text("{}", encoding="utf-8")
            entry = self._entry(
                maturity="verified", verified=True,
                evidence=[{"layer": "real_cad", "kind": "cad_trace", "ref": "evidence.json"}],
                limitations=["仅测试最小场景"], verification_layer=["real_cad"])
            errors = self.gen.validate_governance(self._doc(entry), self._gov(), root)
            self.assertEqual(errors, [])

    def test_unregistered_capability_rejected(self):
        entry = self._entry(registered=False)
        errors = self.gen.validate_governance(self._doc(entry), self._gov(), ROOT)
        self.assertTrue(any("未在 docs/capability-governance.json 登记" in e for e in errors), errors)

    def test_baseline_and_default_maturity(self):
        gov = {
            "meta": {"schema": "atlisp.capability-governance.v1"},
            "defaults": {"maturity": "reference_only", "requires": [], "evidence": [],
                         "limitations": ["默认未验证"], "to_verify": ["待验证"],
                         "verification_layer": []},
            "baseline": {"p": ["ai-old"]},
            "capabilities": {"p:ai-old": {"maturity": "pilot", "limitations": ["离线"],
                                           "to_verify": ["真机"]}},
        }
        old = {"name": "p:ai-old", "package": "p", "local_name": "ai-old"}
        new = {"name": "p:ai-new", "package": "p", "local_name": "ai-new"}
        self.gen.apply_governance(old, gov)
        self.gen.apply_governance(new, gov)
        self.assertEqual(old["maturity"], "pilot")
        self.assertTrue(old["registered"])
        self.assertEqual(new["maturity"], "reference_only")
        self.assertFalse(new["registered"])

    def test_requires_unknown_target_rejected(self):
        entry = self._entry(requires=["p:ai-missing"])
        errors = self.gen.validate_governance(self._doc(entry), self._gov(), ROOT)
        self.assertTrue(any("requires" in e for e in errors), errors)

    def test_report_contains_commands_and_unverified_scope(self):
        report = self.gen.build_report(self.doc)
        self.assertEqual(report["status"], "pass")
        self.assertTrue(report["verification_commands"])
        self.assertIn("unverified_scope", report)
        self.assertGreater(report["unverified_scope"]["count"], 0)
        self.assertTrue(report["unverified_scope"]["entries_with_to_verify"])


class RouterTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.router = load_router()
        cls.doc = load_json(REGISTRY)
        cls.entries = {e["name"]: e for e in cls.doc["entries"]}

    def _registry(self, entries):
        return {"meta": {}, "packages": [], "entries": entries}

    def _entry(self, name, maturity, **kw):
        base = {
            "name": name, "package": "p", "local_name": name.split(":", 1)[1],
            "interactive": False, "write": False, "registered": True,
            "maturity": maturity, "requires": [], "evidence": [],
            "limitations": ["未验证"], "to_verify": [], "verification_layer": [],
        }
        base.update(kw)
        return base

    def test_verified_real_cad_allowed(self):
        d = self.router.route_capability(
            "at-edit:ai-square", self.doc, environment="real_cad", mode="execute")
        self.assertEqual(d["decision"], "allow")
        self.assertEqual(d["maturity"], "verified")
        self.assertGreater(d["evidence_count"], 0)

    def test_pilot_degrades_and_can_be_forced(self):
        d = self.router.route_capability(
            "at-site:ai-tower-crane", self.doc, environment="ci", mode="execute")
        self.assertEqual(d["decision"], "degrade")
        self.assertEqual(d["fallback"]["action"], "dry_run")
        ok = self.router.route_capability(
            "at-site:ai-tower-crane", self.doc, environment="ci", mode="execute",
            allow_pilot=True)
        self.assertEqual(ok["decision"], "allow")

    def test_reference_only_rejected_in_execute(self):
        d = self.router.route_capability(
            "@pm:ai-drawing-meta", self.doc, environment="ci", mode="execute")
        self.assertEqual(d["decision"], "reject")
        dry = self.router.route_capability(
            "@pm:ai-drawing-meta", self.doc, environment="ci", mode="dry_run")
        self.assertEqual(dry["decision"], "degrade")
        forced = self.router.route_capability(
            "@pm:ai-drawing-meta", self.doc, environment="ci", mode="execute",
            allow_reference=True)
        self.assertEqual(forced["decision"], "degrade")

    def test_blocked_rejected(self):
        d = self.router.route_capability(
            "at-library:ai-make-sld", self.doc, environment="ci", mode="execute")
        self.assertEqual(d["decision"], "reject")
        self.assertIn("阻塞", d["reason"])

    def test_requires_propagates_degrade_and_reject(self):
        reg = self._registry([
            self._entry("p:ai-base", "pilot"),
            self._entry("p:ai-parent", "verified", requires=["p:ai-base"],
                        verification_layer=["real_cad"]),
            self._entry("p:ai-blocked", "blocked", limitations=["阻塞原因"]),
            self._entry("p:ai-blocked-parent", "verified", requires=["p:ai-blocked"],
                        verification_layer=["real_cad"]),
            self._entry("p:ai-interactive", "verified", interactive=True,
                        verification_layer=["real_cad"]),
            self._entry("p:ai-unregistered", "reference_only", registered=False),
        ])
        d = self.router.route_capability("p:ai-parent", reg, environment="real_cad", mode="execute")
        self.assertEqual(d["decision"], "degrade")
        self.assertTrue(any(x["decision"] == "degrade" for x in d["dependencies"]))
        b = self.router.route_capability("p:ai-blocked-parent", reg, environment="real_cad", mode="execute")
        self.assertEqual(b["decision"], "reject")
        self.assertIn("依赖能力不可用", b["reason"])
        i = self.router.route_capability("p:ai-interactive", reg, environment="real_cad", mode="execute")
        self.assertEqual(i["decision"], "reject")
        u = self.router.route_capability("p:ai-unregistered", reg, environment="ci", mode="execute")
        self.assertEqual(u["decision"], "reject")

    def test_verified_without_real_cad_layer_degrades_on_real_cad(self):
        reg = self._registry([
            self._entry("p:ai-verified-offline", "verified", verification_layer=["offline"]),
        ])
        d = self.router.route_capability("p:ai-verified-offline", reg,
                                         environment="real_cad", mode="execute")
        self.assertEqual(d["decision"], "degrade")
        ci = self.router.route_capability("p:ai-verified-offline", reg,
                                          environment="ci", mode="execute")
        self.assertEqual(ci["decision"], "allow")

    def test_unknown_capability_rejected(self):
        d = self.router.route_capability("nope:ai-missing", self.doc, environment="ci", mode="execute")
        self.assertFalse(d["found"])
        self.assertEqual(d["decision"], "reject")

    def test_real_registry_governed_entries_route_expected(self):
        # at-site:ai-site-export (pilot) requires at-site:ai-tower-crane (pilot)
        d = self.router.route_capability("at-site:ai-site-export", self.doc,
                                         environment="ci", mode="execute")
        self.assertEqual(d["decision"], "degrade")
        allow = self.router.route_capability("at-site:ai-site-export", self.doc,
                                             environment="ci", mode="execute",
                                             allow_pilot=True)
        self.assertEqual(allow["decision"], "allow")


class ParserTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.gen = load_generator()

    def test_multiline_defun_and_escaped_docstring(self):
        src = '''
;; (defun at-fake:ai-comment-only () "no")
(setq s "(defun at-fake:ai-in-string () \\"no\\")")
(defun @block:ai-demo
  (a b
   / c d)
  "AI 入口：多行示例，参数 a/b。
示例: (@block:ai-demo \\"x\\" 1)"
  "alist 或 nil"
  "(@block:ai-demo \\"x\\" 1)"
  (entmakex (list (cons 0 "LINE"))))
(defun at-x:helper () (entmod nil))
(defun at-x:ai-indirect (p) "doc" "ret" "ex" (at-x:helper))
'''
        recs = self.gen.scan_defuns(src)
        names = {r["name"] for r in recs}
        self.assertIn("@block:ai-demo", names)
        self.assertNotIn("at-fake:ai-comment-only", names)
        self.assertNotIn("at-fake:ai-in-string", names)
        demo = next(r for r in recs if r["name"] == "@block:ai-demo")
        self.assertEqual(demo["params"], ["a", "b"])
        self.assertEqual(demo["namespace"], "@block")
        self.assertEqual(demo["local_name"], "ai-demo")
        self.assertIn("多行示例", demo["doc"])
        self.assertEqual(demo["returns"], "alist 或 nil")
        self.assertEqual(demo["example"], '(@block:ai-demo "x" 1)')
        self.assertTrue(demo["write"])
        self.gen.propagate_package_flags(recs)
        ind = next(r for r in recs if r["name"] == "at-x:ai-indirect")
        self.assertTrue(ind["write"])
        self.assertFalse(ind["interactive"])

    def test_line_number_matches_splitlines_with_unusual_separators(self):
        src = ';; comment\fcontinued\n(defun @a:ai-formfeed () "d" "r" "e" x)\n'
        recs = self.gen.scan_defuns(src)
        self.assertEqual(len(recs), 1)
        rec = recs[0]
        lines = src.splitlines()
        self.assertEqual(rec["line"], lines.index('(defun @a:ai-formfeed () "d" "r" "e" x)') + 1)
        self.assertIn("(defun", lines[rec["line"] - 1])
        self.gen.verify_entry_line(src, rec, "pkg-a/a.lsp")

    def test_verify_entry_line_requires_exact_defun_name(self):
        src = '(defun @a:ai-demo2 () "d" "r" "e" x)\n(defun @a:ai-demo () "d" "r" "e" x)\n'
        rec = {"name": "@a:ai-demo", "local_name": "ai-demo", "line": 1}
        with self.assertRaises(ValueError):
            self.gen.verify_entry_line(src, rec, "pkg-a/a.lsp")
        rec["line"] = 2
        self.gen.verify_entry_line(src, rec, "pkg-a/a.lsp")

    def test_validate_registry_lines_reports_stale_line(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "a.lsp").write_text(
                ';; shifted\n(defun @a:ai-demo () "d" "r" "e" x)\n',
                encoding="utf-8",
            )
            doc = {"entries": [{
                "name": "@a:ai-demo", "local_name": "ai-demo",
                "source_file": "a.lsp", "line": 1,
            }]}
            errors = self.gen.validate_registry_lines(doc, root)
            self.assertEqual(len(errors), 1, errors)
            self.assertIn("未指向对应 (defun 定义行", errors[0])
            doc["entries"][0]["line"] = 2
            self.assertEqual(self.gen.validate_registry_lines(doc, root), [])

    def test_registry_dedupes_entries_and_skips_whole_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            pkg = root / "pkg-a"
            pkg.mkdir()
            (pkg / "pkg.lsp").write_text(
                '(@::def-pkg \'((:NAME . "pkg-a")\n'
                '  (:VERSION . "1.0")\n'
                '  (:CATEGORY . "test")\n'
                '  (:DESCRIPTION . "demo")\n'
                '  (:FILES "main")))\n',
                encoding="utf-8",
            )
            (pkg / "main.lsp").write_text(
                '(defun @a:ai-one (x)\n'
                '  "doc" "ret" "ex"\n'
                '  x)\n',
                encoding="utf-8",
            )
            (pkg / "extra.lsp").write_text(
                '(defun @a:ai-one (x)\n'
                '  "dup" "ret" "ex"\n'
                '  x)\n'
                '(defun @a:ai-two (x)\n'
                '  "doc" "ret" "ex"\n'
                '  x)\n',
                encoding="utf-8",
            )
            (pkg / "pkg-a-whole.lsp").write_text(
                '(defun @a:ai-one (x)\n'
                '  "whole" "ret" "ex"\n'
                '  x)\n'
                '(defun @a:ai-three (x)\n'
                '  "whole" "ret" "ex"\n'
                '  x)\n',
                encoding="utf-8",
            )
            doc = self.gen.build_registry(root)
            names = [e["name"] for e in doc["entries"]]
            self.assertEqual(len(names), len(set(names)))
            self.assertEqual(set(names), {"@a:ai-one", "@a:ai-two"})
            one = next(e for e in doc["entries"] if e["name"] == "@a:ai-one")
            self.assertEqual(one["source_file"], "pkg-a/main.lsp")
            self.assertEqual(one["origin"], "pkg-files")
            two = next(e for e in doc["entries"] if e["name"] == "@a:ai-two")
            self.assertEqual(two["origin"], "unlisted")
            self.assertEqual(doc["packages"][0]["ai_entries"], 2)
            self.assertEqual(doc["meta"]["entry_count"], 2)

    def test_duplicate_unlisted_helper_does_not_taint_flags(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            pkg = root / "pkg-a"
            pkg.mkdir()
            (pkg / "pkg.lsp").write_text(
                '(@::def-pkg \'((:NAME . "pkg-a")\n'
                '  (:VERSION . "1.0")\n'
                '  (:CATEGORY . "test")\n'
                '  (:DESCRIPTION . "demo")\n'
                '  (:FILES "main")))\n',
                encoding="utf-8",
            )
            (pkg / "main.lsp").write_text(
                '(defun @a:helper (x) x)\n'
                '(defun @a:ai-call (x)\n'
                '  "doc" "ret" "ex"\n'
                '  (@a:helper x))\n',
                encoding="utf-8",
            )
            (pkg / "main-copy.lsp").write_text(
                '(defun @a:helper (x) (entmake (list (cons 0 "LINE"))))\n'
                '(defun @a:ai-call (x)\n'
                '  "copy" "ret" "ex"\n'
                '  (@a:helper x))\n',
                encoding="utf-8",
            )
            doc = self.gen.build_registry(root)
            self.assertEqual(len(doc["entries"]), 1)
            entry = doc["entries"][0]
            self.assertEqual(entry["name"], "@a:ai-call")
            self.assertEqual(entry["source_file"], "pkg-a/main.lsp")
            self.assertEqual(entry["origin"], "pkg-files")
            self.assertFalse(entry["write"])
            self.assertFalse(entry["interactive"])


if __name__ == "__main__":
    unittest.main(verbosity=2)
