#!/usr/bin/env python3
"""Unit tests for scripts/eval_mucad.py and MUCAD P0 fixture registry."""
from __future__ import annotations

import copy
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "eval_mucad.py"
REGISTRY = ROOT / "docs" / "capability-registry.json"
GOVERNANCE = ROOT / "docs" / "capability-governance.json"
BENCH = ROOT / "docs" / "bench" / "mucad"


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ev = load_module("eval_mucad", SCRIPT)
gen = load_module("gen_capability_registry", ROOT / "scripts" / "gen_capability_registry.py")


class MucadFixtureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.fixtures = ev.load_fixtures()
        cls.by_id = {f["id"]: f for f in cls.fixtures}
        cls.registry = json.loads(REGISTRY.read_text(encoding="utf-8"))
        cls.entries = {e["name"] for e in cls.registry["entries"]}
        cls.planned = {e["name"]: e for e in cls.registry.get("planned_entries", [])}

    def test_six_categories_present(self):
        self.assertEqual(sorted(f["category"] for f in self.fixtures),
                         sorted(ev.CATEGORIES))
        for f in self.fixtures:
            self.assertTrue(f["p0_capabilities"], f["id"])
            self.assertTrue(f["input"], f["id"])
            self.assertTrue(f["expected"]["layers"], f["id"])

    def test_validate_all_clean(self):
        items, manifest_errors, fixture_errors, _ = ev.validate_all()
        self.assertEqual(manifest_errors, [])
        self.assertEqual(fixture_errors, {})
        self.assertEqual(len(items), 6)

    def test_validate_only_cli(self):
        r = subprocess.run([sys.executable, str(SCRIPT), "--validate-only"],
                           cwd=str(ROOT), capture_output=True, text=True)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("6/6 passed", r.stdout)

    def test_self_test_cli_runs_all_fixtures_and_guards(self):
        r = subprocess.run([sys.executable, str(SCRIPT), "--self-test", "--json"],
                           cwd=str(ROOT), capture_output=True, text=True)
        self.assertEqual(r.returncode, 0, r.stderr)
        doc = json.loads(r.stdout)
        self.assertTrue(doc["pass"])
        self.assertEqual(doc["summary"]["total"], 6)
        self.assertEqual(doc["summary"]["passed"], 6)
        self.assertEqual(doc["categories"], sorted(ev.CATEGORIES))
        self.assertTrue(doc["self_test_guards"]["pass"])
        self.assertTrue(doc["validation_commands"])
        self.assertTrue(doc["unverified_scope"])
        self.assertEqual(doc["fixture_count"], 6)

    def test_expected_baseline_passes_and_perturbation_fails(self):
        for f in self.fixtures:
            res = ev.evaluate_fixture(copy.deepcopy(f["expected"]), f["expected"], f)
            self.assertTrue(res["pass"], f["id"])
        # entity drop
        plan = self.by_id["mucad-p0-plan"]
        pred = copy.deepcopy(plan["expected"])
        pred["entities"] = pred["entities"][:-1]
        self.assertFalse(ev.evaluate_fixture(pred, plan["expected"], plan)["pass"])
        # extra output caught by explicit precision threshold
        mep = self.by_id["mucad-p0-mep"]
        pred = copy.deepcopy(mep["expected"])
        pred["points"].append({"type": "多余点位", "room": "客厅", "height": 300, "count": 9})
        self.assertFalse(ev.evaluate_fixture(pred, mep["expected"], mep)["pass"])

    def test_schema_rejects_invalid_fixture(self):
        bad = copy.deepcopy(self.fixtures[0])
        del bad["input"]
        errs = ev.schema_errors(bad)
        self.assertTrue(any("input" in e for e in errs), errs)
        bad = copy.deepcopy(self.fixtures[0])
        bad["category"] = "unknown-cat"
        self.assertTrue(ev.schema_errors(bad))

    def test_derived_fixture_requires_existing_parent(self):
        bad = copy.deepcopy(self.by_id["mucad-p0-elevation"])
        bad["parent_fixture"] = "mucad-p0-missing"
        errs = ev.validate_fixture(bad, {f["id"] for f in self.fixtures},
                                   {**{n: {"kind": "entry"} for n in self.entries},
                                    **{n: {"kind": "planned", **e} for n, e in self.planned.items()}})
        self.assertTrue(any("parent_fixture" in e for e in errs), errs)

    def test_fixture_capabilities_registered_in_registry(self):
        for f in self.fixtures:
            for cap in f["p0_capabilities"]:
                self.assertTrue(cap in self.entries or cap in self.planned, cap)
                if cap in self.planned:
                    rec = self.planned[cap]
                    self.assertEqual(rec["maturity"], "reference_only", cap)
                    self.assertFalse(rec["verified"], cap)
                    self.assertTrue(rec["limitations"], cap)
                    self.assertTrue(rec["to_verify"], cap)
                    self.assertIn("verification_layer", rec)
                    self.assertTrue(rec["evidence"], cap)
                    self.assertNotIn(rec["maturity"], ("verified", "pilot"))

    def test_planned_governance_gate(self):
        gov = json.loads(GOVERNANCE.read_text(encoding="utf-8"))
        doc = json.loads(REGISTRY.read_text(encoding="utf-8"))
        self.assertEqual(gen.validate_governance(doc, gov, ROOT), [])
        # implemented name must not remain in planned
        bad_gov = copy.deepcopy(gov)
        an_entry = doc["entries"][0]["name"]
        bad_gov["planned"] = {an_entry: {
            "package": doc["entries"][0]["package"], "title": "dup",
            "maturity": "reference_only", "requires": [], "evidence": [],
            "limitations": ["x"], "to_verify": ["y"], "verification_layer": [],
        }}
        errs = gen.validate_governance(doc, bad_gov, ROOT)
        self.assertTrue(any("已实现" in e for e in errs), errs)
        # planned verified without evidence rejected
        bad_gov = copy.deepcopy(gov)
        bad_gov["planned"]["p:ai-fake"] = {
            "package": "p", "title": "fake", "maturity": "verified",
            "requires": [], "evidence": [], "limitations": ["未验证"],
            "to_verify": ["待验证"], "verification_layer": ["offline"],
        }
        errs = gen.validate_governance(doc, bad_gov, ROOT)
        self.assertTrue(any("无证据不得标 verified" in e for e in errs), errs)

    def test_eval_with_pred_file(self):
        with tempfile.TemporaryDirectory() as td:
            pred = Path(td) / "pred.json"
            pred.write_text(json.dumps(self.by_id["mucad-p0-mep"]["expected"],
                                       ensure_ascii=False), encoding="utf-8")
            r = subprocess.run([sys.executable, str(SCRIPT), "--case", "mucad-p0-mep",
                                "--pred", str(pred)], cwd=str(ROOT),
                               capture_output=True, text=True)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            bad = copy.deepcopy(self.by_id["mucad-p0-mep"]["expected"])
            bad["points"] = []
            pred.write_text(json.dumps(bad, ensure_ascii=False), encoding="utf-8")
            r = subprocess.run([sys.executable, str(SCRIPT), "--case", "mucad-p0-mep",
                                "--pred", str(pred)], cwd=str(ROOT),
                               capture_output=True, text=True)
            self.assertNotEqual(r.returncode, 0)


if __name__ == "__main__":
    unittest.main(verbosity=2)
