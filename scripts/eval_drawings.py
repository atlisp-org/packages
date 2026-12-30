#!/usr/bin/env python3
"""Evaluate AI 识图/绘图 benchmark cases (docs/bench/drawings).

Usage:
  python3 scripts/eval_drawings.py --validate-only
  python3 scripts/eval_drawings.py --self-test
  python3 scripts/eval_drawings.py --case case-001-sample --pred /tmp/facts.json
  python3 scripts/eval_drawings.py --pred-dir /tmp/facts-out --report /tmp/report.json

Facts file must follow docs/schemas/atlisp.drawing-facts.v1.schema.json.
Exit 0 = all selected cases pass / valid; exit 1 = failures.
"""
from __future__ import annotations

import argparse
import importlib.util
import json
import re
import sys
from collections import Counter
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
BENCH = ROOT / "docs" / "bench" / "drawings"
SCHEMAS = ROOT / "docs" / "schemas"
FACTS_SCHEMA = SCHEMAS / "atlisp.drawing-facts.v1.schema.json"
SPEC_SCHEMA = SCHEMAS / "atlisp.design-spec.v1.schema.json"


def _load_validator():
    path = Path(__file__).resolve().parent / "validate_schemas.py"
    spec = importlib.util.spec_from_file_location("validate_schemas", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.validate


validate = _load_validator()


def load_json(path: Path):
    return json.loads(path.read_text(encoding="utf-8"))


def load_schema(path: Path):
    return load_json(path)


def schema_errors(data, schema_path: Path):
    return validate(data, load_schema(schema_path), "$")


def norm(v) -> str:
    return re.sub(r"\s+", " ", str(v if v is not None else "")).strip()


def ratio(hit: int, total: int) -> float:
    return 1.0 if total == 0 else round(hit / total, 4)


def list_key(item, keys):
    if not isinstance(item, dict):
        return norm(item)
    for k in keys:
        if item.get(k) not in (None, ""):
            return norm(item[k])
    return json.dumps(item, ensure_ascii=False, sort_keys=True)


def eval_multiset(exp_items, pred_items, keys):
    ec = Counter(list_key(x, keys) for x in (exp_items or []))
    pc = Counter(list_key(x, keys) for x in (pred_items or []))
    tp = sum((ec & pc).values())
    recall = ratio(tp, sum(ec.values()))
    precision = ratio(tp, sum(pc.values()))
    return {"recall": recall, "precision": precision, "expected": sum(ec.values()),
            "predicted": sum(pc.values()), "matched": tp}


def eval_facts(pred, exp, thresholds):
    metrics = {}
    failures = []
    warnings = []

    # summary exact comparison
    exp_sum = exp.get("summary", {})
    pred_sum = pred.get("summary", {})
    mismatched = {}
    for k, ev in exp_sum.items():
        pv = pred_sum.get(k)
        if pv != ev:
            mismatched[k] = {"expected": ev, "actual": pv}
    metrics["summary_accuracy"] = ratio(len(exp_sum) - len(mismatched), len(exp_sum))
    metrics["summary_mismatches"] = len(mismatched)
    if thresholds.get("summary_exact", True) and mismatched:
        failures.append("summary 不一致: " + json.dumps(mismatched, ensure_ascii=False))

    # layers / texts / rooms / doors / windows / issues
    layer = eval_multiset(exp.get("layers"), pred.get("layers"), ["name"])
    metrics["layers_recall"] = layer["recall"]
    metrics["layers_precision"] = layer["precision"]

    exp_texts = [norm(t.get("content")) for t in exp.get("texts", [])]
    pred_texts = Counter(norm(t.get("content")) for t in pred.get("texts", []))
    ec = Counter(exp_texts)
    tp = sum((ec & pred_texts).values())
    metrics["texts_recall"] = ratio(tp, sum(ec.values()))
    metrics["texts_precision"] = ratio(tp, sum(pred_texts.values()))

    rooms = eval_multiset(exp.get("rooms"), pred.get("rooms"), ["name", "id"])
    doors = eval_multiset(exp.get("doors"), pred.get("doors"), ["handle", "type"])
    windows = eval_multiset(exp.get("windows"), pred.get("windows"), ["handle", "type"])
    metrics["rooms_recall"] = rooms["recall"]
    metrics["rooms_precision"] = rooms["precision"]
    metrics["doors_recall"] = doors["recall"]
    metrics["doors_precision"] = doors["precision"]
    metrics["windows_recall"] = windows["recall"]
    metrics["windows_precision"] = windows["precision"]

    # dimensions: compare by layer + measured value (rounded), tolerate extractor type naming
    def dim_key(item):
        if not isinstance(item, dict):
            return norm(item)
        val = item.get("measured")
        try:
            measured = round(float(val), 2) if val is not None else None
        except (TypeError, ValueError):
            measured = None
        return (norm(item.get("layer")), measured)

    exp_dims = Counter(dim_key(x) for x in (exp.get("dimensions") or []))
    pred_dims = Counter(dim_key(x) for x in (pred.get("dimensions") or []))
    dtp = sum((exp_dims & pred_dims).values())
    metrics["dimensions_recall"] = ratio(dtp, sum(exp_dims.values()))
    metrics["dimensions_precision"] = ratio(dtp, sum(pred_dims.values()))

    # titleblock fields
    tb_total = tb_hit = 0
    pred_frames = pred.get("frames", [])
    for exp_frame in exp.get("frames", []):
        etb = exp_frame.get("titleblock") or {}
        if not etb:
            continue
        pframe = next((f for f in pred_frames if f.get("name") == exp_frame.get("name")),
                      pred_frames[0] if pred_frames else {})
        ptb = pframe.get("titleblock") or {}
        for k, v in etb.items():
            tb_total += 1
            if norm(ptb.get(k)) == norm(v):
                tb_hit += 1
            else:
                warnings.append(f"titleblock 字段 {k!r}: expected {v!r}, actual {ptb.get(k)!r}")
    if tb_total:
        metrics["titleblock_recall"] = ratio(tb_hit, tb_total)

    # tables (compare row_count/col_count + rows cells when provided)
    table_total = table_hit = 0
    for et in exp.get("tables", []):
        table_total += 1
        pt = next((t for t in pred.get("tables", []) if t.get("name") == et.get("name")
                   or t.get("handle") == et.get("handle")), None)
        if not pt:
            continue
        ok = (pt.get("row_count") == et.get("row_count")
              and pt.get("col_count") == et.get("col_count"))
        if ok and et.get("rows") is not None:
            exp_rows = [[norm(c) for c in row] for row in et.get("rows", [])]
            pred_rows = [[norm(c) for c in row] for row in pt.get("rows", [])]
            ok = exp_rows == pred_rows
        if ok:
            table_hit += 1
    if table_total:
        metrics["tables_recall"] = ratio(table_hit, table_total)

    # issues: multiset by rule_id
    issues = eval_multiset(exp.get("issues"), pred.get("issues"), ["rule_id"])
    metrics["issues_recall"] = issues["recall"]
    metrics["issues_precision"] = issues["precision"]
    metrics["issues_f1"] = (round(2 * issues["precision"] * issues["recall"]
                                  / (issues["precision"] + issues["recall"]), 4)
                            if (issues["precision"] + issues["recall"]) else 0.0)
    if issues["predicted"] > issues["matched"]:
        warnings.append(f"issues 多报 {issues['predicted'] - issues['matched']} 条（precision={issues['precision']}）")

    # thresholds: metric >= target
    for key, target in thresholds.items():
        if key == "summary_exact":
            continue
        if key in metrics and metrics[key] + 1e-9 < float(target):
            failures.append(f"{key}={metrics[key]} < 阈值 {target}")

    return {"metrics": metrics, "failures": failures, "warnings": warnings}


def load_cases(case_id=None, bench_dir: Path | None = None):
    bench = Path(bench_dir).resolve() if bench_dir else BENCH
    manifest = load_json(bench / "manifest.json")
    cases = []
    for item in manifest.get("cases", []):
        if case_id and item.get("id") != case_id:
            continue
        cdir = bench / item["path"]
        cfg = load_json(cdir / "case.json")
        cfg["_dir"] = cdir
        cases.append(cfg)
    return cases


def validate_case(case):
    errors = []
    exp_path = case["_dir"] / case.get("expected_facts", "expected.facts.json")
    if not exp_path.exists():
        errors.append(f"{case.get('id')}: missing {exp_path.name}")
    else:
        errors += [f"expected.facts: {e}" for e in schema_errors(load_json(exp_path), FACTS_SCHEMA)]
    spec_rel = case.get("design_spec")
    if spec_rel:
        sp = case["_dir"] / spec_rel
        if not sp.exists():
            errors.append(f"{case.get('id')}: missing {sp.name}")
        else:
            errors += [f"design-spec: {e}" for e in schema_errors(load_json(sp), SPEC_SCHEMA)]
    return errors


def find_pred(case, args, pred_map=None):
    if args.pred:
        return Path(args.pred)
    if pred_map and case.get("id") in pred_map:
        return pred_map[case["id"]]
    if args.pred_dir:
        d = Path(args.pred_dir)
        for name in (f"{case['id']}.json", f"{case['id']}.facts.json"):
            p = d / name
            if p.exists():
                return p
    return None


def main():
    ap = argparse.ArgumentParser(description="Evaluate drawing-facts benchmark cases")
    ap.add_argument("--validate-only", action="store_true", help="只校验 case/期望事实/spec 契约")
    ap.add_argument("--self-test", action="store_true", help="用期望事实自比对，验证脚本与契约")
    ap.add_argument("--case", help="只运行指定 case id")
    ap.add_argument("--bench-dir", help="基准集目录（默认 docs/bench/drawings；KB 私有采样可用外部目录）")
    ap.add_argument("--pred", help="预测 facts JSON（单 case 或配合 --case）")
    ap.add_argument("--pred-dir", help="预测 facts 目录：<case-id>.json 或 <case-id>.facts.json")
    ap.add_argument("--report", help="把 JSON 报告写入文件")
    ap.add_argument("--json", action="store_true", help="stdout 输出 JSON 报告")
    args = ap.parse_args()

    cases = load_cases(args.case, Path(args.bench_dir) if args.bench_dir else None)
    if not cases:
        print("没有匹配的 case", file=sys.stderr)
        return 1

    report = {"generated": datetime.now().astimezone().isoformat(timespec="seconds"),
              "mode": "validate" if args.validate_only else ("self-test" if args.self_test else "eval"),
              "cases": [], "pass": True}

    if args.validate_only:
        for case in cases:
            errs = validate_case(case)
            report["cases"].append({"id": case.get("id"), "pass": not errs, "errors": errs})
            if errs:
                report["pass"] = False
        summary = {"total": len(cases), "passed": sum(1 for c in report["cases"] if c["pass"]),
                   "failed": sum(1 for c in report["cases"] if not c["pass"])}
        report["summary"] = summary
        return emit(report, args)

    if not args.self_test and not args.pred and not args.pred_dir:
        print("需要 --pred/--pred-dir，或使用 --validate-only / --self-test", file=sys.stderr)
        return 2

    for case in cases:
        cid = case.get("id")
        errs = validate_case(case)
        if errs:
            report["cases"].append({"id": cid, "pass": False, "failures": errs,
                                    "metrics": {}, "warnings": []})
            report["pass"] = False
            continue
        exp_path = case["_dir"] / case.get("expected_facts", "expected.facts.json")
        expected = load_json(exp_path)
        if args.self_test:
            pred = expected
        else:
            p = find_pred(case, args)
            if not p or not p.exists():
                report["cases"].append({"id": cid, "pass": False,
                                        "failures": [f"找不到预测文件: {p}"],
                                        "metrics": {}, "warnings": []})
                report["pass"] = False
                continue
            pred = load_json(p)
            perrs = schema_errors(pred, FACTS_SCHEMA)
            if perrs:
                report["cases"].append({"id": cid, "pass": False,
                                        "failures": [f"facts schema: {e}" for e in perrs[:10]],
                                        "metrics": {}, "warnings": []})
                report["pass"] = False
                continue
        result = eval_facts(pred, expected, case.get("thresholds", {}))
        result["id"] = cid
        result["pass"] = not result["failures"]
        report["cases"].append(result)
        if not result["pass"]:
            report["pass"] = False

    report["summary"] = {
        "total": len(report["cases"]),
        "passed": sum(1 for c in report["cases"] if c.get("pass")),
        "failed": sum(1 for c in report["cases"] if not c.get("pass")),
    }
    return emit(report, args)


def emit(report, args):
    if args.report:
        Path(args.report).write_text(json.dumps(report, ensure_ascii=False, indent=2), encoding="utf-8")
    if args.json:
        print(json.dumps(report, ensure_ascii=False, indent=2))
    else:
        for c in report["cases"]:
            state = "PASS" if c.get("pass") else "FAIL"
            print(f"[{state}] {c.get('id')}  metrics={json.dumps(c.get('metrics', {}), ensure_ascii=False)}")
            for f in c.get("failures", []):
                print("   !", f)
            for w in c.get("warnings", []):
                print("   -", w)
        s = report.get("summary", {})
        print(f"summary: {s.get('passed', 0)}/{s.get('total', 0)} passed")
    return 0 if report.get("pass") else 1


if __name__ == "__main__":
    sys.exit(main())
