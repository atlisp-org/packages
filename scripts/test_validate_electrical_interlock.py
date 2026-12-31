#!/usr/bin/env python3
"""Unit tests for offline electrical interlock state machine (EQ-P2-1)."""
import copy
import json
import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "validate_electrical_interlock.py"
FIXTURE = ROOT / "tests" / "fixtures" / "interlock" / "cases.json"

spec = importlib.util.spec_from_file_location("validate_electrical_interlock", SCRIPT)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def outcome_codes(res):
    return [s["code"] for s in res["steps"]]


class InterlockStateMachineTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.fixture = json.loads(FIXTURE.read_text(encoding="utf-8"))

    def test_fixture_structure_valid(self):
        self.assertEqual(mod.validate_fixture(self.fixture), [])
        ids = {c["id"] for c in self.fixture["cases"]}
        for cid in ("normal-start-stop", "abnormal-estop-immediate-trip-latch",
                    "abnormal-leakage-trip-latch", "abnormal-overtemp-latch",
                    "abnormal-forward-reverse-interlock", "boundary-reversal-delay-exact"):
            self.assertIn(cid, ids)

    def test_all_fixture_cases_pass(self):
        report = mod.run_fixture(self.fixture)
        self.assertTrue(report["pass"], json.dumps(report, ensure_ascii=False, indent=2))
        self.assertEqual(report["failed"], 0)
        self.assertEqual(report["invalid_passed"], report["invalid_case_count"])
        cats = {c["category"] for c in report["cases"]}
        self.assertEqual(cats, {"normal", "abnormal", "boundary"})

    def test_estop_immediate_and_latch(self):
        res = mod.simulate(None, ["forward", "estop", "forward", "estop_release", "forward"])
        self.assertEqual(
            outcome_codes(res),
            ["OK", "ESTOP_TRIP", "DENIED_TRIP", "ESTOP_RELEASE", "DENIED_TRIP"])
        self.assertFalse(res["final"]["motor_fwd"])
        self.assertTrue(res["final"]["trip"])
        self.assertTrue(res["final"]["estop_latched"])
        self.assertEqual(res["violation_count"], 2)

    def test_estop_reset_requires_release_and_clear(self):
        res = mod.simulate(None, ["estop", "reset", "estop_release", "reset", "forward"])
        self.assertEqual(
            outcome_codes(res),
            ["ESTOP_TRIP", "ESTOP_PRESSED", "ESTOP_RELEASE", "RESET_OK", "OK"])
        self.assertTrue(res["final"]["motor_fwd"])
        self.assertFalse(res["final"]["trip"])

    def test_leakage_trip_and_reset_blocked_until_clear(self):
        res = mod.simulate(None, ["forward", "leakage_trip", "reset",
                                  "leakage_clear", "forward", "reset", "forward"])
        self.assertEqual(
            outcome_codes(res),
            ["OK", "LEAKAGE_TRIP", "LEAKAGE_ACTIVE", "LEAKAGE_CLEAR",
             "DENIED_TRIP", "RESET_OK", "OK"])
        self.assertTrue(res["final"]["motor_fwd"])

    def test_overtemp_latch_survives_clear_until_reset(self):
        res = mod.simulate(None, ["forward", "overtemp", "overtemp_clear", "forward"])
        self.assertEqual(
            outcome_codes(res),
            ["OK", "OVERTEMP_TRIP", "OVERTEMP_CLEAR", "DENIED_TRIP"])
        self.assertFalse(res["final"]["motor_fwd"])
        self.assertTrue(res["final"]["overtemp_latched"])
        self.assertTrue(res["final"]["trip"])
        res2 = mod.simulate(None, ["forward", "overtemp", "overtemp_clear", "reset", "forward"])
        self.assertTrue(res2["final"]["motor_fwd"])
        self.assertFalse(res2["final"]["trip"])

    def test_forward_reverse_interlock_never_both_on(self):
        res = mod.simulate(None, ["forward", "reverse", "forward", "reverse"])
        self.assertEqual(outcome_codes(res), ["OK", "INTERLOCK_REVERSAL",
                                              "OK", "INTERLOCK_REVERSAL"])
        self.assertTrue(res["final"]["motor_fwd"])
        self.assertFalse(res["final"]["motor_rev"])
        for step in res["steps"]:
            self.assertFalse(step["motor_fwd"] and step["motor_rev"])

    def test_direction_change_delay_boundary(self):
        exact = mod.simulate(None, ["forward", "stop",
                                    {"action": "tick", "ms": 200}, "reverse"])
        self.assertEqual(outcome_codes(exact), ["OK", "OK", "OK", "OK"])
        self.assertTrue(exact["final"]["motor_rev"])
        short = mod.simulate(None, ["forward", "stop",
                                    {"action": "tick", "ms": 199}, "reverse",
                                    {"action": "tick", "ms": 1}, "reverse"])
        self.assertEqual(outcome_codes(short),
                         ["OK", "OK", "OK", "INTERLOCK_DELAY", "OK", "OK"])
        self.assertTrue(short["final"]["motor_rev"])

    def test_non_latch_rule_allows_immediate_clear(self):
        res = mod.simulate({"overtemp_latch": False},
                           ["overtemp", "overtemp_clear", "forward"])
        self.assertEqual(outcome_codes(res), ["OVERTEMP_TRIP", "OVERTEMP_CLEAR", "OK"])
        self.assertFalse(res["final"]["trip"])
        self.assertTrue(res["final"]["motor_fwd"])

    def test_illegal_inputs_raise(self):
        cases = [
            (None, ["bogus"], "UNKNOWN_ACTION"),
            ({"bad_rule": 1}, ["forward"], "UNKNOWN_RULE"),
            ({"direction_change_delay_ms": -1}, ["forward"], "BAD_RULE_VALUE"),
            ({"estop_latch": "yes"}, ["forward"], "BAD_RULE_VALUE"),
            (None, [{"action": "tick"}], "BAD_ACTION_VALUE"),
            (None, [{"action": "tick", "ms": -5}], "BAD_ACTION_VALUE"),
            (None, [123], "BAD_ACTION"),
            (None, "forward", "BAD_ACTIONS"),
            ("not-a-dict", ["forward"], "BAD_RULES"),
        ]
        for rules, actions, code in cases:
            with self.subTest(code=code, rules=rules, actions=actions):
                with self.assertRaises(mod.InterlockInputError) as ctx:
                    mod.simulate(rules, actions)
                self.assertEqual(ctx.exception.code, code)
                self.assertTrue(ctx.exception.message)

    def test_tampered_fixture_expectation_fails(self):
        bad = copy.deepcopy(self.fixture)
        for c in bad["cases"]:
            if c["id"] == "normal-start-stop":
                c["expect"]["final"]["motor_fwd"] = True
        report = mod.run_fixture(bad)
        self.assertFalse(report["pass"])
        self.assertEqual(len(report["cases"]), len(self.fixture["cases"]))

    def test_validate_fixture_rejects_malformed(self):
        bad = copy.deepcopy(self.fixture)
        bad["schema"] = "wrong"
        bad["cases"] = []
        errs = mod.validate_fixture(bad)
        self.assertTrue(any("schema" in e for e in errs))
        self.assertTrue(any("cases" in e for e in errs))

    def test_self_test_guards(self):
        report = mod.self_test(FIXTURE)
        self.assertTrue(report["self_test_pass"], json.dumps(report, ensure_ascii=False))

    def test_cli_validate_and_self_test(self):
        for args in (["--validate-only"], ["--self-test"], ["--case", "normal-start-stop"]):
            with self.subTest(args=args):
                proc = subprocess.run(
                    [sys.executable, str(SCRIPT), *args],
                    cwd=str(ROOT), capture_output=True, text=True, timeout=30)
                self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_cli_invalid_inputs_error(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--fixture", "/nonexistent/interlock.json"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("fixture not found", proc.stderr)

        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--case", "no-such-case"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unknown case", proc.stderr)

    def test_cli_report_file(self):
        with tempfile.TemporaryDirectory(prefix="interlock-test-") as td:
            out = Path(td) / "report.json"
            proc = subprocess.run(
                [sys.executable, str(SCRIPT), "--self-test", "--report", str(out)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=30)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            report = json.loads(out.read_text(encoding="utf-8"))
            self.assertTrue(report["self_test_pass"])


if __name__ == "__main__":
    unittest.main()
