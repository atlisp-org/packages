#!/usr/bin/env python3
"""Evaluate MUCAD P0 indoor benchmark fixtures (docs/bench/mucad).

6 synthetic indoor fixtures cover plan / ceiling / elevation / section / mep /
sheet. Each fixture declares its input, expected baseline, thresholds and the
P0 ai-* capabilities it exercises. Expected results are independent baselines
(never backfilled from output).

Usage:
  python3 scripts/eval_mucad.py --validate-only
  python3 scripts/eval_mucad.py --self-test            # 全量自动跑 6 套夹具 + 回归守卫
  python3 scripts/eval_mucad.py --self-test --report docs/bench/mucad/baseline-report.json
  python3 scripts/eval_mucad.py --case mucad-p0-plan --pred /tmp/pred.json
  python3 scripts/eval_mucad.py --pred-dir /tmp/preds --report /tmp/report.json

Exit 0 = all selected fixtures pass / valid; exit 1 = failures.
"""
from __future__ import annotations

import argparse
import copy
import importlib.util
import json
import sys
from collections import Counter
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
BENCH = ROOT / "docs" / "bench" / "mucad"
SCHEMAS = ROOT / "docs" / "schemas"
FIXTURE_SCHEMA = SCHEMAS / "atlisp.mucad-fixture.v1.schema.json"
REGISTRY = ROOT / "docs" / "capability-registry.json"
GOVERNANCE = ROOT / "docs" / "capability-governance.json"
CATEGORIES = ["plan", "ceiling", "elevation", "section", "mep", "sheet"]
METRICS = [
    "layers_recall", "layers_precision",
    "entities_recall", "entities_precision",
    "rooms_recall", "texts_recall",
    "points_recall", "points_precision",
    "annotations_recall",
    "sheets_recall", "sheets_precision",
]
VALIDATION_COMMANDS = [
    "python3 scripts/validate_schemas.py",
    "python3 scripts/eval_mucad.py --validate-only",
    "python3 scripts/eval_mucad.py --self-test",
    "python3 scripts/test_eval_mucad.py",
    "python3 scripts/gen_capability_registry.py --check",
    "python3 scripts/eval_drawings.py --validate-only",
    "python3 scripts/eval_drawings.py --self-test",
]
UNVERIFIED_SCOPE = [
    "6 套夹具为离线合成期望基线，P0 新 ai-* 入口（工作台/排图/点位/标注/平立剖）尚未实现，未在真机 CAD 执行生成与回读",
    "评测只校验夹具契约、期望基线自比对与输出扰动可检出，不替代专业工程师审查",
    "多 CAD 平台（AutoCAD/ZWCAD/GStarCAD/BricsCAD）与大型项目图纸性能尚未验证",
]


def _load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_validate_schemas = _load_module("validate_schemas", ROOT / "scripts" / "validate_schemas.py")
validate_schema = _validate_schemas.validate
_gen_registry = _load_module("gen_capability_registry", ROOT / "scripts" / "gen_capability_registry.py")


def load_json(path: Path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


def schema_errors(data):
    return validate_schema(data, load_json(FIXTURE_SCHEMA), "$")


def ratio(hit: int, total: int) -> float:
    return 1.0 if total == 0 else round(hit / total, 4)


def _norm(v) -> str:
    return str(v if v is not None else "").strip()


def _multiset(pred_items, exp_items, key_fn):
    pc = Counter(key_fn(x) for x in (pred_items or []))
    ec = Counter(key_fn(x) for x in (exp_items or []))
    tp = sum((ec & pc).values())
    return {
        "recall": ratio(tp, sum(ec.values())),
        "precision": ratio(tp, sum(pc.values())),
        "expected": sum(ec.values()),
        "predicted": sum(pc.values()),
        "matched": tp,
    }


def _entity_key(x):
    if not isinstance(x, dict):
        return (_norm(x), "", "", "")
    return (_norm(x.get("kind")), _norm(x.get("name")), _norm(x.get("room")), _norm(x.get("layer")))


def _room_key(x):
    if not isinstance(x, dict):
        return (_norm(x), "")
    area = x.get("area")
    return (_norm(x.get("name")), round(float(area), 2) if isinstance(area, (int, float)) else "")


def _point_key(x):
    if not isinstance(x, dict):
        return (_norm(x), "", "", "")
    h = x.get("height")
    c = x.get("count")
    return (_norm(x.get("type")), _norm(x.get("room")),
            round(float(h), 1) if isinstance(h, (int, float)) else "",
            int(c) if isinstance(c, (int, float)) else "")


def _annotation_key(x):
    if not isinstance(x, dict):
        return ("", _norm(x))
    return (_norm(x.get("kind")), _norm(x.get("text")))


def _sheet_key(x):
    if not isinstance(x, dict):
        return (_norm(x), "", "", "")
    return (_norm(x.get("number")), _norm(x.get("name")),
            _norm(x.get("scale")), _norm(x.get("layout")))


def compute_metrics(pred: dict, exp: dict) -> dict:
    pred = pred if isinstance(pred, dict) else {}
    exp = exp if isinstance(exp, dict) else {}
    metrics = {}
    m = _multiset(pred.get("layers"), exp.get("layers"), _norm)
    metrics["layers_recall"], metrics["layers_precision"] = m["recall"], m["precision"]
    for name, field, key_fn in (
        ("entities", "entities", _entity_key),
        ("points", "points", _point_key),
        ("sheets", "sheets", _sheet_key),
    ):
        m = _multiset(pred.get(field), exp.get(field), key_fn)
        metrics[f"{name}_recall"], metrics[f"{name}_precision"] = m["recall"], m["precision"]
    m = _multiset(pred.get("rooms"), exp.get("rooms"), _room_key)
    metrics["rooms_recall"] = m["recall"]
    m = _multiset(pred.get("texts"), exp.get("texts"), _norm)
    metrics["texts_recall"] = m["recall"]
    m = _multiset(pred.get("annotations"), exp.get("annotations"), _annotation_key)
    metrics["annotations_recall"] = m["recall"]
    return metrics


def evaluate_fixture(pred: dict, exp: dict, fixture: dict) -> dict:
    metrics = compute_metrics(pred, exp)
    failures = []
    for key, target in (fixture.get("thresholds") or {}).items():
        if key not in metrics:
            failures.append(f"未知阈值指标: {key}")
            continue
        if metrics[key] + 1e-9 < float(target):
            failures.append(f"{key}={metrics[key]} < 阈值 {target}")
    # Unexpected over-generation is only reported when an explicit precision
    # metric is present in metrics and expected has relevant items.
    if not pred or not isinstance(pred, dict):
        failures.append("预测结果为空或不是 JSON 对象")
    return {"metrics": metrics, "failures": failures, "pass": not failures}


def load_manifest(bench_dir: Path | None = None):
    bench = Path(bench_dir).resolve() if bench_dir else BENCH
    return bench, load_json(bench / "manifest.json")


def load_fixtures(case_id=None, bench_dir: Path | None = None):
    bench, manifest = load_manifest(bench_dir)
    out = []
    for item in manifest.get("fixtures", []):
        if case_id and item.get("id") != case_id:
            continue
        fpath = bench / item["path"]
        data = load_json(fpath)
        data["_path"] = str(fpath)
        out.append(data)
    return out


def _capability_index():
    if not REGISTRY.is_file():
        return {}
    doc = load_json(REGISTRY)
    idx = {}
    for e in doc.get("entries") or []:
        idx[e.get("name")] = {"kind": "entry", **e}
    for e in doc.get("planned_entries") or []:
        idx[e.get("name")] = {"kind": "planned", **e}
    return idx


def validate_fixture(fixture: dict, manifest_ids=None, capability_index=None):
    errors = [f"schema: {e}" for e in schema_errors(fixture)]
    if not isinstance(fixture, dict):
        return errors
    fid = _norm(fixture.get("id"))
    if manifest_ids is not None and fid not in manifest_ids:
        errors.append(f"fixture id {fid!r} 未登记 manifest.json")
    category = fixture.get("category")
    if category not in CATEGORIES:
        errors.append(f"未知夹具类别 {category!r}")
    caps = fixture.get("p0_capabilities") or []
    if not caps:
        errors.append("p0_capabilities 不能为空")
    if capability_index is not None:
        for cap in caps:
            rec = capability_index.get(cap)
            if not rec:
                errors.append(f"能力 {cap!r} 未在 docs/capability-registry.json 登记")
                continue
            if rec.get("kind") == "planned" and rec.get("maturity") == "verified":
                if not rec.get("evidence"):
                    errors.append(f"能力 {cap!r} 无证据不得标 verified")
            if rec.get("maturity") == "verified" and not rec.get("verification_layer"):
                errors.append(f"能力 {cap!r} verified 缺少 verification_layer")
    # Parent fixture must exist and derived fixtures must reference a plan.
    parent = fixture.get("parent_fixture")
    if fixture.get("source") == "derived_from_plan":
        if not parent:
            errors.append("derived_from_plan 夹具必须声明 parent_fixture")
        elif manifest_ids is not None and parent not in manifest_ids:
            errors.append(f"parent_fixture {parent!r} 不存在")
    elif parent and manifest_ids is not None and parent not in manifest_ids:
        errors.append(f"parent_fixture {parent!r} 不存在")
    expected = fixture.get("expected") or {}
    if not expected.get("layers"):
        errors.append("expected.layers 不能为空")
    if not any(expected.get(k) for k in (
            "entities", "rooms", "texts", "points", "annotations", "sheets")):
        errors.append("expected 至少需要一类实质期望结果")
    neg_ids = [_norm(n.get("id")) for n in fixture.get("negative_cases") or []
               if isinstance(n, dict)]
    if len(neg_ids) != len(set(neg_ids)):
        errors.append("negative_cases.id 存在重复")
    thresholds = fixture.get("thresholds") or {}
    for k in thresholds:
        if k not in METRICS:
            errors.append(f"thresholds 含未知指标 {k!r}")
    return errors


def validate_all(case_id=None, bench_dir=None):
    bench, manifest = load_manifest(bench_dir)
    errors = []
    if manifest.get("schema") != "atlisp.mucad-fixture.v1":
        errors.append("manifest.schema 应为 atlisp.mucad-fixture.v1")
    items = manifest.get("fixtures") or []
    ids = [i.get("id") for i in items]
    if len(ids) != len(set(ids)):
        errors.append("manifest fixtures id 重复")
    cats = {i.get("category") for i in items}
    missing = [c for c in CATEGORIES if c not in cats]
    if missing:
        errors.append(f"manifest 缺少夹具类别: {missing}")
    if len(items) < len(CATEGORIES):
        errors.append(f"夹具数量不足 {len(CATEGORIES)}，当前 {len(items)}")
    if case_id and case_id not in ids:
        errors.append(f"unknown fixture {case_id!r}")
    fixture_errors = {}
    cap_idx = _capability_index()
    for item in items:
        if case_id and item.get("id") != case_id:
            continue
        fpath = bench / item.get("path", "")
        if not fpath.is_file():
            fixture_errors[item.get("id")] = [f"missing fixture file: {item.get('path')}"]
            continue
        try:
            data = load_json(fpath)
        except Exception as e:
            fixture_errors[item.get("id")] = [f"invalid JSON: {e}"]
            continue
        errs = validate_fixture(data, set(ids), cap_idx)
        if data.get("id") != item.get("id"):
            errs.append(f"fixture id {data.get('id')!r} ≠ manifest {item.get('id')!r}")
        if data.get("category") != item.get("category"):
            errs.append(f"fixture category {data.get('category')!r} ≠ manifest {item.get('category')!r}")
        if errs:
            fixture_errors[item.get("id")] = errs
    return items, errors, fixture_errors, cap_idx


def run_self_test_guards(fixtures, cap_idx):
    guards = []

    def add(name, ok, detail):
        guards.append({"name": name, "pass": bool(ok), "detail": detail})

    # 1) all 6 categories and all fixtures self-pass
    cats = sorted({f.get("category") for f in fixtures})
    add("all_six_categories_present", cats == sorted(CATEGORIES),
        f"categories={cats}")
    bad_self = []
    for f in fixtures:
        res = evaluate_fixture(copy.deepcopy(f.get("expected")), f.get("expected"), f)
        if not res["pass"]:
            bad_self.append(f.get("id"))
    add("expected_baseline_self_pass", not bad_self,
        f"期望基线自比对失败: {bad_self}" if bad_self else "6 套夹具期望基线均通过阈值")

    # 2) each fixture must detect dropped/perturbed key output
    def detect(fid, mutate):
        fx = next((f for f in fixtures if f.get("id") == fid or f.get("category") == fid), None)
        if not fx:
            return False, f"missing fixture {fid}"
        pred = copy.deepcopy(fx.get("expected"))
        mutate(pred)
        res = evaluate_fixture(pred, fx.get("expected"), fx)
        return not res["pass"], f"{fx.get('id')} 扰动后 fail={not res['pass']}"

    def drop_entity(p):
        p["entities"] = list(p.get("entities") or [])[:-1]

    def drop_text(p):
        p["texts"] = list(p.get("texts") or [])[:-1]

    def drop_annotation(p):
        p["annotations"] = list(p.get("annotations") or [])[:-1]

    def drop_point(p):
        p["points"] = list(p.get("points") or [])[:-1]

    def drop_sheet(p):
        p["sheets"] = list(p.get("sheets") or [])[:-1]

    def drop_layer(p):
        p["layers"] = list(p.get("layers") or [])[:-1]

    checks = [
        ("plan_entity_drop_detected", "mucad-p0-plan", drop_entity),
        ("ceiling_text_drop_detected", "mucad-p0-ceiling", drop_text),
        ("elevation_annotation_drop_detected", "mucad-p0-elevation", drop_annotation),
        ("section_entity_drop_detected", "mucad-p0-section", drop_entity),
        ("mep_point_drop_detected", "mucad-p0-mep", drop_point),
        ("sheet_sheet_drop_detected", "mucad-p0-sheet", drop_sheet),
        ("layer_drop_detected", "mucad-p0-plan", drop_layer),
    ]
    for name, fid, fn in checks:
        ok, detail = detect(fid, fn)
        add(name, ok, detail)

    # 3) all fixture capabilities registered (implemented or planned)
    missing_caps = []
    for f in fixtures:
        for cap in f.get("p0_capabilities") or []:
            if cap not in cap_idx:
                missing_caps.append(cap)
    add("fixture_capabilities_registered", not missing_caps,
        f"未登记: {sorted(set(missing_caps))}" if missing_caps else "所有夹具 P0 能力均已登记（含 planned）")

    # 4) planned verified without evidence must be rejected
    gov = {
        "meta": {"schema": "atlisp.capability-governance.v1"},
        "defaults": {"maturity": "reference_only", "requires": [], "evidence": [],
                     "limitations": ["未验证"], "to_verify": ["待验证"],
                     "verification_layer": []},
        "baseline": {},
        "planned": {"p:ai-fake": {
            "package": "p", "title": "假能力", "maturity": "verified",
            "requires": [], "evidence": [], "limitations": ["未验证"],
            "to_verify": ["待验证"], "verification_layer": ["ci"],
        }},
        "capabilities": {},
    }
    doc = {"meta": {}, "packages": [{"name": "p"}], "entries": []}
    errs = _gen_registry.validate_governance(doc, gov, ROOT)
    add("planned_verified_without_evidence_rejected",
        any("无证据不得标 verified" in e for e in errs),
        f"errors={errs[:2]}")
    return {"pass": all(g["pass"] for g in guards), "guards": guards}


def attach_meta(report, fixtures):
    report["validation_commands"] = list(VALIDATION_COMMANDS)
    report["unverified_scope"] = list(UNVERIFIED_SCOPE)
    report["categories"] = sorted({f.get("category") for f in fixtures if f.get("category")})
    report["fixture_count"] = len(fixtures)
    report["capability_summary"] = {
        "referenced": sorted({c for f in fixtures for c in (f.get("p0_capabilities") or [])}),
    }
    return report


def emit(report, args):
    if args.report:
        Path(args.report).parent.mkdir(parents=True, exist_ok=True)
        Path(args.report).write_text(
            json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    if args.json:
        print(json.dumps(report, ensure_ascii=False, indent=2))
    else:
        for c in report.get("cases", []):
            state = "PASS" if c.get("pass") else "FAIL"
            print(f"[{state}] {c.get('id')} metrics={json.dumps(c.get('metrics', {}), ensure_ascii=False)}")
            for f in c.get("failures", []):
                print("   !", f)
        for g in report.get("self_test_guards", {}).get("guards", []):
            print(f"   guard {'PASS' if g.get('pass') else 'FAIL'}: {g.get('name')} - {g.get('detail')}")
        s = report.get("summary", {})
        print(f"summary: {s.get('passed', 0)}/{s.get('total', 0)} passed")
    return 0 if report.get("pass") else 1


def main(argv=None):
    ap = argparse.ArgumentParser(description="Evaluate MUCAD P0 indoor fixtures")
    ap.add_argument("--validate-only", action="store_true", help="只校验 manifest/夹具契约/能力登记")
    ap.add_argument("--self-test", action="store_true", help="全量自动跑 6 套夹具期望基线并执行回归守卫")
    ap.add_argument("--case", help="只运行指定 fixture id")
    ap.add_argument("--bench-dir", help="夹具目录（默认 docs/bench/mucad）")
    ap.add_argument("--pred", help="预测结果 JSON（单夹具）")
    ap.add_argument("--pred-dir", help="预测结果目录：<fixture-id>.json 或 <fixture-id>.result.json")
    ap.add_argument("--report", help="把 JSON 报告写入文件")
    ap.add_argument("--json", action="store_true", help="stdout 输出 JSON 报告")
    args = ap.parse_args(argv)

    bench_dir = Path(args.bench_dir) if args.bench_dir else None
    items, manifest_errors, fixture_errors, cap_idx = validate_all(args.case, bench_dir)
    report = {
        "generated": datetime.now().astimezone().isoformat(timespec="seconds"),
        "schema": "atlisp.mucad-fixture.v1",
        "mode": "validate" if args.validate_only else ("self-test" if args.self_test else "eval"),
        "cases": [],
        "pass": True,
    }
    if args.validate_only:
        for item in items:
            errs = fixture_errors.get(item.get("id"), [])
            report["cases"].append({"id": item.get("id"), "category": item.get("category"),
                                    "pass": not errs, "errors": errs})
        report["manifest_errors"] = manifest_errors
        if manifest_errors:
            report["pass"] = False
        if any(not c["pass"] for c in report["cases"]):
            report["pass"] = False
        report["summary"] = {"total": len(report["cases"]),
                             "passed": sum(1 for c in report["cases"] if c["pass"]),
                             "failed": sum(1 for c in report["cases"] if not c["pass"])}
        minimal = [{"category": i.get("category")} for i in items]
        attach_meta(report, minimal)
        return emit(report, args)

    if not args.self_test and not args.pred and not args.pred_dir:
        print("需要 --pred/--pred-dir，或使用 --validate-only / --self-test", file=sys.stderr)
        return 2

    fixtures = load_fixtures(args.case, bench_dir)
    if not fixtures:
        print("没有匹配的夹具", file=sys.stderr)
        return 1
    report["manifest_errors"] = manifest_errors
    if manifest_errors:
        report["pass"] = False
    for fx in fixtures:
        fid = fx.get("id")
        errs = fixture_errors.get(fid, [])
        if errs:
            report["cases"].append({"id": fid, "pass": False, "failures": errs,
                                    "metrics": {}})
            report["pass"] = False
            continue
        expected = fx.get("expected") or {}
        if args.self_test:
            pred = expected
        else:
            p = None
            if args.pred:
                p = Path(args.pred)
            elif args.pred_dir:
                for name in (f"{fid}.json", f"{fid}.result.json"):
                    cand = Path(args.pred_dir) / name
                    if cand.is_file():
                        p = cand
                        break
            if not p or not p.is_file():
                report["cases"].append({"id": fid, "pass": False, "metrics": {},
                                        "failures": [f"找不到预测文件: {p}"]})
                report["pass"] = False
                continue
            try:
                pred = load_json(p)
            except Exception as e:
                report["cases"].append({"id": fid, "pass": False, "metrics": {},
                                        "failures": [f"预测文件不是有效 JSON: {e}"]})
                report["pass"] = False
                continue
        res = evaluate_fixture(pred, expected, fx)
        res["id"] = fid
        res["category"] = fx.get("category")
        res["p0_capabilities"] = fx.get("p0_capabilities") or []
        res["pass"] = res["pass"] and not manifest_errors
        report["cases"].append(res)
        if not res["pass"]:
            report["pass"] = False

    if args.self_test:
        guards = run_self_test_guards(fixtures, cap_idx)
        report["self_test_guards"] = guards
        if not guards["pass"]:
            report["pass"] = False

    report["summary"] = {
        "total": len(report["cases"]),
        "passed": sum(1 for c in report["cases"] if c.get("pass")),
        "failed": sum(1 for c in report["cases"] if not c.get("pass")),
    }
    attach_meta(report, fixtures)
    return emit(report, args)


if __name__ == "__main__":
    raise SystemExit(main())
