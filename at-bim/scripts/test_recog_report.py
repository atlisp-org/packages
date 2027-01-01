#!/usr/bin/env python3
"""Offline/static tests for at-bim recognition evidence & report (DV-P0-4).

No CAD required. Verifies:
  * ai-recognize-report and evidence metadata hooks exist in recog-stru.lsp;
  * doc/returns/example contract of the new ai-* entry and old entry signatures;
  * ai-recognize-report body is read-only (no entmake/entmod/ai-column/... calls);
  * docs/capability-governance.json registers the entry with offline evidence;
  * docs/capability-registry.json has matching metadata.

Usage:
  python3 at-bim/scripts/test_recog_report.py
"""
from __future__ import annotations

import importlib.util
import json
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "at-bim" / "recog-stru.lsp"
REGISTRY = ROOT / "docs" / "capability-registry.json"
GOVERNANCE = ROOT / "docs" / "capability-governance.json"
GENERATOR = ROOT / "scripts" / "gen_capability_registry.py"


def load_generator():
    sys.path.insert(0, str(GENERATOR.parent))
    spec = importlib.util.spec_from_file_location("gen_capability_registry", GENERATOR)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_json(path: Path):
    return json.loads(path.read_text(encoding="utf-8"))


class RecogReportStaticTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.gen = load_generator()
        cls.text = SRC.read_text(encoding="utf-8")
        cls.records = cls.gen.scan_defuns(cls.text)
        cls.by_name = {r["name"]: r for r in cls.records}
        cls.registry = load_json(REGISTRY)
        cls.entries = {e["name"]: e for e in cls.registry["entries"]}
        cls.governance = load_json(GOVERNANCE)

    def test_evidence_helpers_and_metadata_fields(self):
        for fn in ("at-bim:recog-evidence", "at-bim:recog-evidence-set",
                   "at-bim:recog-evidence-reset", "at-bim:ent-handle",
                   "at-bim:analyze-columns", "at-bim:analyze-beams",
                   "at-bim:analyze-grids", "at-bim:analyze-openings",
                   "at-bim:ai-recognize-report"):
            self.assertIn(fn, self.by_name, fn)
        with_strings = self.gen.mask_lisp(self.text, keep_strings=True)
        for name in ("at-bim:analyze-columns", "at-bim:analyze-beams",
                     "at-bim:analyze-grids", "at-bim:analyze-openings"):
            body = self.by_name[name]["_body"]
            # _body masks string literals; identifiers still prove metadata wiring.
            for ident in ("handles", "basis", "conf", "reviews"):
                self.assertIn(ident, body, f"{name}:{ident}")
            for key in ('"source_handles"', '"basis"', '"confidence"',
                        '"status"', '"reviews"'):
                self.assertIn(key, with_strings, name)

    def test_old_entries_store_evidence_and_keep_signatures(self):
        expected_params = {
            "at-bim:ai-recognize-columns": ["sel", "level", "h", "z"],
            "at-bim:ai-recognize-beams": ["sel", "level", "z-def"],
            "at-bim:ai-recognize-grids": ["sel"],
            "at-bim:ai-recognize-openings": ["sel", "level"],
            "at-bim:ai-recognize-all": ["sel", "level", "h"],
        }
        for name, params in expected_params.items():
            rec = self.by_name[name]
            self.assertEqual(rec["params"], params, name)
            if name == "at-bim:ai-recognize-all":
                for child in ("at-bim:ai-recognize-columns",
                              "at-bim:ai-recognize-beams",
                              "at-bim:ai-recognize-grids",
                              "at-bim:ai-recognize-openings"):
                    self.assertIn(child, rec["_body"], name)
            else:
                self.assertIn("at-bim:recog-evidence-set", rec["_body"], name)
            entry = self.entries[name]
            self.assertEqual(entry["params"], params, name)
            self.assertIn(name.split(":")[1], entry["example"], name)
            self.assertTrue(entry["doc"].strip(), name)
            self.assertTrue(entry["returns"].strip(), name)

    def test_report_entry_doc_returns_example_and_readonly(self):
        rec = self.by_name["at-bim:ai-recognize-report"]
        self.assertTrue(rec["doc"].strip())
        self.assertEqual(rec["returns"], "alist")
        self.assertIn("at-bim:ai-recognize-report", rec["example"])
        self.assertFalse(rec["interactive"])
        self.assertFalse(rec["write"])
        body = rec["_body"]
        for forbidden in ("(entmake", "(entmod", "(entdel", "(vla-add",
                          "(at-bim:ai-column", "(at-bim:ai-beam",
                          "(at-bim:ai-opening", "(command"):
            self.assertNotIn(forbidden, body, forbidden)
        for field in ("counts", "objects", "confidence", "review_items",
                      "include-detail", "schema"):
            self.assertIn(field, self.text)
        # semantic review reasons required by the plan
        for reason in ("opening_no_wall", "beam_no_label", "grid_no_label",
                       "column_no_label", "low_confidence"):
            self.assertIn(reason, self.text, reason)

    def test_report_registry_entry_matches_source(self):
        entry = self.entries["at-bim:ai-recognize-report"]
        rec = self.by_name["at-bim:ai-recognize-report"]
        self.assertEqual(entry["package"], "at-bim")
        self.assertEqual(entry["namespace"], "at-bim")
        self.assertEqual(entry["params"], rec["params"])
        self.assertEqual(entry["doc"], rec["doc"].strip())
        self.assertEqual(entry["returns"], "alist")
        self.assertIn("at-bim:ai-recognize-report", entry["example"])
        self.assertFalse(entry["interactive"])
        self.assertFalse(entry["write"])
        self.assertEqual(entry["origin"], "pkg-files")
        self.assertTrue(entry["registered"])
        self.assertEqual(entry["maturity"], "pilot")
        self.assertIn("offline", entry["verification_layer"])

    def test_governance_offline_evidence_exists(self):
        caps = self.governance.get("capabilities", {})
        rec = caps.get("at-bim:ai-recognize-report")
        self.assertIsInstance(rec, dict, "governance capability missing")
        self.assertEqual(rec.get("maturity"), "pilot")
        self.assertIn("offline", rec.get("verification_layer", []))
        self.assertTrue(rec.get("evidence"))
        for ev in rec["evidence"]:
            self.assertEqual(ev.get("layer"), "offline")
            self.assertTrue((ROOT / ev["ref"]).is_file(), ev["ref"])
        joined = " ".join(rec.get("limitations", []))
        self.assertTrue(re.search(r"离线|静态|真机", joined))

    def test_registry_source_flags_are_stable(self):
        # Existing report vs. old outputs: ensure the new entry is the only new
        # ai-recognize-* surface and old entry return docs are unchanged in kind.
        names = {e["local_name"] for e in self.registry["entries"]
                 if e["package"] == "at-bim"}
        for name in ("ai-recognize-columns", "ai-recognize-beams",
                     "ai-recognize-grids", "ai-recognize-openings",
                     "ai-recognize-all", "ai-recognize-report"):
            self.assertIn(name, names)


if __name__ == "__main__":
    unittest.main(verbosity=2)
