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
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
REGISTRY = ROOT / "docs" / "capability-registry.json"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.capability.v1.schema.json"
EXAMPLE = ROOT / "docs" / "schemas" / "examples" / "atlisp.capability.v1.json"
SCRIPT = Path(__file__).resolve().parent / "gen_capability_registry.py"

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


if __name__ == "__main__":
    unittest.main(verbosity=2)
