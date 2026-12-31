#!/usr/bin/env python3
"""Offline electrical interlock state-machine validator (EQ-P2-1).

Simulates e-stop, RCD/leakage trip, over-temperature latch and forward/reverse
interlock with direction-change delay. Rules and case fixtures use the same
string-key alist/JSON semantics as at-elec/elec-interlock.lsp.

Usage:
  python3 scripts/validate_electrical_interlock.py --validate-only
  python3 scripts/validate_electrical_interlock.py --self-test
  python3 scripts/validate_electrical_interlock.py --case normal-start-stop
  python3 scripts/validate_electrical_interlock.py --json --report /tmp/report.json
"""
from __future__ import annotations

import argparse
import copy
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_FIXTURE = ROOT / "tests" / "fixtures" / "interlock" / "cases.json"
FIXTURE_SCHEMA = "atlisp.electrical-interlock.v1"
CATEGORIES = ("normal", "abnormal", "boundary")

DEFAULT_RULES = {
    "direction_change_delay_ms": 200,
    "estop_latch": True,
    "leakage_latch": True,
    "overtemp_latch": True,
    "reset_requires_conditions_clear": True,
    "estop_reset_requires_release": True,
}
BOOL_RULES = {k for k, v in DEFAULT_RULES.items() if isinstance(v, bool)}
ACTIONS = {
    "forward", "reverse", "stop", "reset", "estop", "estop_release",
    "leakage_trip", "leakage_clear", "overtemp", "overtemp_clear", "tick",
}
STATE_BOOL_KEYS = (
    "motor_fwd", "motor_rev", "trip", "alarm", "estop_pressed",
    "estop_latched", "leakage_active", "leakage_latched",
    "overtemp_active", "overtemp_latched",
)


class InterlockInputError(ValueError):
    """Structured input error for invalid rules/actions/fixtures."""

    def __init__(self, code: str, message: str, index: int = 0, action: str = ""):
        super().__init__(message)
        self.code = code
        self.message = message
        self.index = index
        self.action = action

    def as_dict(self) -> dict:
        return {
            "code": self.code,
            "message": self.message,
            "index": self.index,
            "action": self.action,
        }


def _error(code: str, message: str, index: int = 0, action: str = "") -> dict:
    return {
        "status": "error",
        "error": {"code": code, "message": message, "index": index, "action": action},
        "steps": [],
        "violations": [],
        "violation_count": 0,
        "step_count": 0,
        "final": None,
    }


def merge_rules(rules: dict | None) -> dict:
    merged = dict(DEFAULT_RULES)
    if rules is None:
        return merged
    if not isinstance(rules, dict):
        raise InterlockInputError("BAD_RULES", "rules 必须为字符串键对象")
    for key, value in rules.items():
        if key not in DEFAULT_RULES:
            raise InterlockInputError("UNKNOWN_RULE", f"未知规则: {key}", action=str(key))
        if key in BOOL_RULES:
            if not isinstance(value, bool):
                raise InterlockInputError("BAD_RULE_VALUE", f"{key} 必须为布尔值", action=key)
        else:
            if isinstance(value, bool) or not isinstance(value, (int, float)) or value < 0:
                raise InterlockInputError(
                    "BAD_RULE_VALUE", f"{key} 必须为非负数", action=key)
        merged[key] = value
    return merged


def normalize_actions(actions) -> list[tuple[str, float | int | None]]:
    if actions is None:
        return []
    if not isinstance(actions, list):
        raise InterlockInputError("BAD_ACTIONS", "actions 必须为列表")
    out = []
    for idx, item in enumerate(actions, 1):
        if isinstance(item, str):
            action, ms = item, None
        elif isinstance(item, dict) and isinstance(item.get("action"), str):
            action, ms = item["action"], item.get("ms")
        else:
            raise InterlockInputError(
                "BAD_ACTION", "动作项必须为动作名字符串或含 action 的对象", idx)
        if action not in ACTIONS:
            raise InterlockInputError(
                "UNKNOWN_ACTION", f"未知动作: {action}", idx, action)
        if action == "tick":
            if isinstance(ms, bool) or not isinstance(ms, (int, float)) or ms < 0:
                raise InterlockInputError(
                    "BAD_ACTION_VALUE", "tick 需要非负数值 ms", idx, action)
        else:
            ms = None
        out.append((action, ms))
    return out


def _trip(estop_p, estop_l, leak_a, leak_l, over_a, over_l) -> bool:
    return bool(estop_p or estop_l or leak_a or leak_l or over_a or over_l)


def _snapshot(state: dict) -> dict:
    trip = _trip(
        state["estop_pressed"], state["estop_latched"],
        state["leakage_active"], state["leakage_latched"],
        state["overtemp_active"], state["overtemp_latched"],
    )
    snap = dict(state)
    snap["trip"] = trip
    snap["alarm"] = trip
    snap["running"] = bool(state["motor_fwd"] or state["motor_rev"])
    return {k: snap[k] for k in (
        "motor_fwd", "motor_rev", "running", "trip", "alarm",
        "estop_pressed", "estop_latched", "leakage_active", "leakage_latched",
        "overtemp_active", "overtemp_latched",
        "time_ms", "last_stop_time_ms", "last_dir",
    )}


def _initial_state(rules: dict) -> dict:
    state = {k: False for k in STATE_BOOL_KEYS}
    state.update({
        "time_ms": 0,
        "last_stop_time_ms": -1,
        "last_dir": "",
    })
    state["trip"] = False
    state["alarm"] = False
    return state


def _step(action: str, ms, state: dict, rules: dict) -> tuple[dict, dict]:
    s = dict(state)
    fwd, rev = s["motor_fwd"], s["motor_rev"]
    estop_p, estop_l = s["estop_pressed"], s["estop_latched"]
    leak_a, leak_l = s["leakage_active"], s["leakage_latched"]
    over_a, over_l = s["overtemp_active"], s["overtemp_latched"]
    tm, last_stop = s["time_ms"], s["last_stop_time_ms"]
    last_dir = s["last_dir"]
    delay = rules["direction_change_delay_ms"]
    ok, code, msg = True, "OK", ""

    if action in ("forward", "reverse"):
        if _trip(estop_p, estop_l, leak_a, leak_l, over_a, over_l):
            ok, code, msg = False, "DENIED_TRIP", "故障/急停/跳闸锁存中，禁止启动"
        elif (rev if action == "forward" else fwd):
            ok, code, msg = False, "INTERLOCK_REVERSAL", "正反转互锁：反向运行中禁止直接换向"
        elif last_dir and last_dir != action and last_stop >= 0 and (tm - last_stop) < delay:
            ok, code, msg = False, "INTERLOCK_DELAY", "换向延时未到，禁止反向启动"
        elif action == "forward":
            fwd, rev, last_dir = True, False, "forward"
        else:
            rev, fwd, last_dir = True, False, "reverse"
    elif action == "stop":
        if fwd or rev:
            last_stop = tm
        fwd = rev = False
    elif action == "estop":
        estop_p = True
        if rules["estop_latch"]:
            estop_l = True
        if fwd or rev:
            last_stop = tm
        fwd = rev = False
        code = "ESTOP_TRIP"
    elif action == "estop_release":
        estop_p = False
        if not rules["estop_latch"]:
            estop_l = False
        code = "ESTOP_RELEASE"
    elif action == "leakage_trip":
        leak_a = True
        if rules["leakage_latch"]:
            leak_l = True
        if fwd or rev:
            last_stop = tm
        fwd = rev = False
        code = "LEAKAGE_TRIP"
    elif action == "leakage_clear":
        leak_a = False
        if not rules["leakage_latch"]:
            leak_l = False
        code = "LEAKAGE_CLEAR"
    elif action == "overtemp":
        over_a = True
        if rules["overtemp_latch"]:
            over_l = True
        if fwd or rev:
            last_stop = tm
        fwd = rev = False
        code = "OVERTEMP_TRIP"
    elif action == "overtemp_clear":
        over_a = False
        if not rules["overtemp_latch"]:
            over_l = False
        code = "OVERTEMP_CLEAR"
    elif action == "tick":
        tm += ms
    elif action == "reset":
        if estop_p and rules["estop_reset_requires_release"]:
            ok, code, msg = False, "ESTOP_PRESSED", "急停按钮未复位，禁止复位故障"
        elif over_a and rules["reset_requires_conditions_clear"]:
            ok, code, msg = False, "OVERTEMP_ACTIVE", "超温条件未消除，禁止复位"
        elif leak_a and rules["reset_requires_conditions_clear"]:
            ok, code, msg = False, "LEAKAGE_ACTIVE", "漏保故障未消除，禁止复位"
        else:
            estop_l = leak_l = over_l = False
            code = "RESET_OK"
    else:  # pragma: no cover - normalize_actions already filters
        ok, code, msg = False, "UNKNOWN_ACTION", f"未知动作: {action}"

    if fwd and rev:
        ok, code, msg = False, "INTERLOCK_CONFLICT", "互锁冲突：双方向输出被强制断开"
        fwd = rev = False

    s.update({
        "motor_fwd": bool(fwd), "motor_rev": bool(rev),
        "estop_pressed": bool(estop_p), "estop_latched": bool(estop_l),
        "leakage_active": bool(leak_a), "leakage_latched": bool(leak_l),
        "overtemp_active": bool(over_a), "overtemp_latched": bool(over_l),
        "time_ms": tm, "last_stop_time_ms": last_stop, "last_dir": last_dir,
    })
    trip = _trip(estop_p, estop_l, leak_a, leak_l, over_a, over_l)
    s["trip"], s["alarm"] = trip, trip
    step = {
        "ok": ok, "code": code, "message": msg,
        "motor_fwd": s["motor_fwd"], "motor_rev": s["motor_rev"], "trip": trip,
    }
    return s, step


def simulate(rules: dict | None, actions) -> dict:
    merged_rules = merge_rules(rules)
    norm = normalize_actions(actions)
    state = _initial_state(merged_rules)
    steps, violations = [], []
    for i, (action, ms) in enumerate(norm, 1):
        state, step = _step(action, ms, state, merged_rules)
        snap = _snapshot(state)
        entry = {
            "index": i, "action": action, "ok": step["ok"], "code": step["code"],
            "message": step["message"], "motor_fwd": snap["motor_fwd"],
            "motor_rev": snap["motor_rev"], "trip": snap["trip"],
        }
        steps.append(entry)
        if not step["ok"]:
            violations.append({
                "index": i, "action": action,
                "code": step["code"], "message": step["message"],
            })
    return {
        "status": "ok",
        "error": None,
        "steps": steps,
        "violations": violations,
        "violation_count": len(violations),
        "step_count": len(steps),
        "final": _snapshot(state),
    }


def check_expect(res: dict, expect: dict | None) -> list[str]:
    if not expect:
        return []
    failures = []
    if "status" in expect and res.get("status") != expect["status"]:
        failures.append(f"status 不匹配: {res.get('status')!r} != {expect['status']!r}")
    got_outcomes = [s["code"] for s in res.get("steps") or []]
    if "outcomes" in expect and got_outcomes != expect["outcomes"]:
        failures.append(f"outcomes 不匹配: got={got_outcomes}")
    got_violations = [v["code"] for v in res.get("violations") or []]
    if "violations" in expect and got_violations != expect["violations"]:
        failures.append(f"violations 不匹配: got={got_violations}")
    if "final" in expect:
        final = res.get("final") or {}
        for key, want in (expect["final"] or {}).items():
            if key not in final:
                failures.append(f"final 缺少字段: {key}")
            elif isinstance(want, bool):
                if bool(final[key]) is not want:
                    failures.append(f"final.{key} 不匹配: {final[key]!r} != {want!r}")
            elif final[key] != want:
                failures.append(f"final.{key} 不匹配: {final[key]!r} != {want!r}")
    return failures


def run_case(case: dict, default_rules: dict | None = None) -> dict:
    if not isinstance(case, dict):
        return {
            "id": "", "category": "", "status": "error", "pass": False,
            "failures": ["用例必须为对象"],
            "error": {"code": "BAD_CASE", "message": "用例必须为对象"},
        }
    cid = case.get("id") or ""
    cat = case.get("category") or "normal"
    base_rules = dict(DEFAULT_RULES)
    if default_rules:
        base_rules.update(default_rules)
    if "rules" in case and case["rules"]:
        base_rules.update(case["rules"])
    if "actions" not in case:
        return {
            "id": cid, "category": cat, "status": "error", "pass": False,
            "failures": ["缺少 actions"],
            "error": {"code": "MISSING_ACTIONS", "message": "用例缺少 actions"},
        }
    try:
        res = simulate(base_rules, case["actions"])
    except InterlockInputError as exc:
        return {
            "id": cid, "category": cat, "status": "error", "pass": False,
            "failures": [exc.message], "error": exc.as_dict(),
        }
    failures = check_expect(res, case.get("expect"))
    return {
        "id": cid, "category": cat, "status": "ok", "pass": not failures,
        "failures": failures,
        "outcomes": [s["code"] for s in res["steps"]],
        "violations": res["violations"],
        "final": res["final"],
    }


def validate_fixture(fixture: dict) -> list[str]:
    errors = []
    if not isinstance(fixture, dict):
        return ["夹具必须为 JSON 对象"]
    if fixture.get("schema") != FIXTURE_SCHEMA:
        errors.append(f"schema 应为 {FIXTURE_SCHEMA}")
    if fixture.get("version") != 1:
        errors.append("version 应为 1")
    try:
        merge_rules(fixture.get("rules"))
    except InterlockInputError as exc:
        errors.append(f"fixture.rules: {exc.code} {exc.message}")
    cases = fixture.get("cases")
    if not isinstance(cases, list) or not cases:
        errors.append("cases 必须为非空数组")
        cases = []
    ids = []
    cats = set()
    for idx, case in enumerate(cases):
        if not isinstance(case, dict):
            errors.append(f"cases[{idx}] 必须为对象")
            continue
        cid = case.get("id")
        if not isinstance(cid, str) or not cid.strip():
            errors.append(f"cases[{idx}] 缺少 id")
        else:
            if cid in ids:
                errors.append(f"cases id 重复: {cid}")
            ids.append(cid)
        cat = case.get("category")
        if cat not in CATEGORIES:
            errors.append(f"case {cid!r} 未知 category: {cat!r}")
        else:
            cats.add(cat)
        if "actions" not in case:
            errors.append(f"case {cid!r} 缺少 actions")
        else:
            try:
                normalize_actions(case.get("actions"))
            except InterlockInputError as exc:
                errors.append(f"case {cid!r} actions 非法: {exc.code} {exc.message}")
        if "rules" in case and case["rules"] is not None:
            try:
                merge_rules(case["rules"])
            except InterlockInputError as exc:
                errors.append(f"case {cid!r} rules 非法: {exc.code} {exc.message}")
        expect = case.get("expect")
        if expect is not None and not isinstance(expect, dict):
            errors.append(f"case {cid!r} expect 必须为对象")
    for cat in CATEGORIES:
        if cat not in cats:
            errors.append(f"cases 缺少类别: {cat}")
    inv = fixture.get("invalid_cases")
    if not isinstance(inv, list) or not inv:
        errors.append("invalid_cases 必须为非空数组")
        inv = []
    for idx, case in enumerate(inv):
        if not isinstance(case, dict):
            errors.append(f"invalid_cases[{idx}] 必须为对象")
            continue
        if not case.get("id"):
            errors.append(f"invalid_cases[{idx}] 缺少 id")
        if not case.get("expect_error"):
            errors.append(f"invalid_cases[{idx}] 缺少 expect_error")
    return errors


def run_fixture(fixture: dict, case_id: str | None = None) -> dict:
    errors = validate_fixture(fixture)
    if errors:
        return {"status": "error", "errors": errors, "pass": False}
    default_rules = dict(DEFAULT_RULES)
    default_rules.update(fixture.get("rules") or {})
    cases = fixture.get("cases") or []
    if case_id:
        selected = [c for c in cases if c.get("id") == case_id]
        if not selected:
            return {"status": "error", "errors": [f"unknown case: {case_id}"], "pass": False}
        cases = selected
    results = [run_case(c, default_rules) for c in cases]
    inv_results = []
    for inv in fixture.get("invalid_cases") or []:
        rules = dict(default_rules)
        if inv.get("rules"):
            rules.update(inv["rules"])
        raised = None
        try:
            simulate(rules, inv.get("actions"))
        except InterlockInputError as exc:
            raised = exc.code
        expected = inv.get("expect_error")
        inv_results.append({
            "id": inv.get("id"), "status": "ok" if raised == expected else "fail",
            "pass": raised == expected, "expected_error": expected, "got_error": raised,
        })
    failed = [r for r in results if not r.get("pass")]
    inv_failed = [r for r in inv_results if not r.get("pass")]
    return {
        "status": "ok" if not failed and not inv_failed else "fail",
        "pass": not failed and not inv_failed,
        "schema": fixture.get("schema"),
        "case_count": len(results),
        "passed": len(results) - len(failed),
        "failed": len(failed),
        "invalid_case_count": len(inv_results),
        "invalid_passed": len(inv_results) - len(inv_failed),
        "cases": results,
        "invalid_cases": inv_results,
    }


def self_test(fixture_path: Path = DEFAULT_FIXTURE) -> dict:
    fixture = json.loads(Path(fixture_path).read_text(encoding="utf-8"))
    report = run_fixture(fixture)
    guards = []

    def guard(name, cond):
        guards.append({"name": name, "pass": bool(cond)})

    # 1) all regular + invalid cases pass
    guard("fixture cases pass", report.get("pass") is True)
    # 2) output invariant: never both directions true in any step
    invariant = True
    for case in fixture.get("cases", []):
        try:
            merged = dict(DEFAULT_RULES)
            merged.update(fixture.get("rules") or {})
            merged.update(case.get("rules") or {})
            res = simulate(merged, case.get("actions"))
        except InterlockInputError:
            invariant = False
            break
        for step in res["steps"]:
            if step["motor_fwd"] and step["motor_rev"]:
                invariant = False
        final = res["final"]
        if final["motor_fwd"] and final["motor_rev"]:
            invariant = False
    guard("forward/reverse never simultaneous", invariant)
    # 3) invalid mutations are rejected
    bad_rules = copy.deepcopy(fixture.get("rules") or {})
    bad_rules["unknown"] = 1
    try:
        simulate(bad_rules, ["forward"])
        guard("unknown rule rejected", False)
    except InterlockInputError as exc:
        guard("unknown rule rejected", exc.code == "UNKNOWN_RULE")
    try:
        simulate(None, ["forward", "bogus"])
        guard("unknown action rejected", False)
    except InterlockInputError as exc:
        guard("unknown action rejected", exc.code == "UNKNOWN_ACTION")
    try:
        simulate(None, [{"action": "tick", "ms": -1}])
        guard("negative tick rejected", False)
    except InterlockInputError as exc:
        guard("negative tick rejected", exc.code == "BAD_ACTION_VALUE")
    # 4) tampered fixture expectation is detectable
    tampered = copy.deepcopy(fixture)
    for case in tampered["cases"]:
        if case.get("id") == "normal-start-stop":
            case["expect"]["final"]["motor_fwd"] = True
    tampered_report = run_fixture(tampered)
    guard("tampered expectation detected", tampered_report.get("pass") is False)

    guards_ok = all(g["pass"] for g in guards)
    report["guards"] = guards
    report["self_test_pass"] = bool(report.get("pass") and guards_ok)
    return report


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description="电气联锁离线状态机校验（EQ-P2-1）")
    ap.add_argument("--fixture", default=str(DEFAULT_FIXTURE), help="夹具 JSON 路径")
    ap.add_argument("--case", help="只运行指定用例 id")
    ap.add_argument("--validate-only", action="store_true", help="仅校验夹具结构")
    ap.add_argument("--self-test", action="store_true", help="运行全部用例、非法输入与守卫检查")
    ap.add_argument("--json", action="store_true", help="输出 JSON 报告")
    ap.add_argument("--report", help="把 JSON 报告写到文件")
    args = ap.parse_args(argv)

    path = Path(args.fixture)
    if not path.is_file():
        print(f"ERROR: fixture not found: {path}", file=sys.stderr)
        return 2
    try:
        fixture = json.loads(path.read_text(encoding="utf-8"))
    except Exception as exc:
        print(f"ERROR: invalid fixture JSON: {exc}", file=sys.stderr)
        return 2

    if args.validate_only:
        errors = validate_fixture(fixture)
        report = {"status": "ok" if not errors else "error", "errors": errors}
        if args.json:
            print(json.dumps(report, ensure_ascii=False, indent=2))
        else:
            print(f"[{'PASS' if not errors else 'FAIL'}] fixture validate: {path}")
            for e in errors:
                print(f"  - {e}")
        return 0 if not errors else 1

    if args.self_test:
        report = self_test(path)
        if args.json:
            print(json.dumps(report, ensure_ascii=False, indent=2))
        else:
            for c in report.get("cases", []):
                print(f"[{'PASS' if c['pass'] else 'FAIL'}] {c['id']} ({c['category']})")
                for f in c.get("failures") or []:
                    print(f"    - {f}")
            for c in report.get("invalid_cases", []):
                print(f"[{'PASS' if c['pass'] else 'FAIL'}] {c['id']} (invalid -> {c['got_error']})")
            for g in report.get("guards", []):
                print(f"[{'PASS' if g['pass'] else 'FAIL'}] guard: {g['name']}")
            print(f"self-test: {'PASS' if report.get('self_test_pass') else 'FAIL'}")
        if args.report:
            Path(args.report).write_text(
                json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
        return 0 if report.get("self_test_pass") else 1

    report = run_fixture(fixture, args.case)
    if args.json:
        print(json.dumps(report, ensure_ascii=False, indent=2))
    elif report.get("status") == "error":
        print("ERROR: " + "; ".join(report.get("errors") or []), file=sys.stderr)
    else:
        for c in report.get("cases", []):
            print(f"[{'PASS' if c['pass'] else 'FAIL'}] {c['id']} ({c['category']})")
            for f in c.get("failures") or []:
                print(f"    - {f}")
        print(f"cases: {report['passed']}/{report['case_count']} passed; invalid: "
              f"{report['invalid_passed']}/{report['invalid_case_count']} rejected")
    if args.report:
        Path(args.report).write_text(
            json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    return 0 if report.get("pass") else 1


if __name__ == "__main__":
    sys.exit(main())
