#!/usr/bin/env python3
"""Evaluate AI 识图/绘图 benchmark cases (docs/bench/drawings).

Usage:
  python3 scripts/eval_drawings.py --validate-only
  python3 scripts/eval_drawings.py --self-test
  python3 scripts/eval_drawings.py --case case-001-sample --pred /tmp/facts.json
  python3 scripts/eval_drawings.py --pred-dir /tmp/facts-out --report /tmp/report.json

Facts file must follow docs/schemas/atlisp.drawing-facts.v1.schema.json.
Complete construction drawing suites additionally follow
docs/schemas/atlisp.drawing-bench-case.v1.schema.json and declare an
independent source-dimensions file (atlisp.drawing-bench-source-dimensions.v1).
Exit 0 = all selected cases pass / valid; exit 1 = failures.
"""
from __future__ import annotations

import argparse
import copy
import hashlib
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
CASE_SCHEMA = SCHEMAS / "atlisp.drawing-bench-case.v1.schema.json"
SOURCE_DIMS_SCHEMA = SCHEMAS / "atlisp.drawing-bench-source-dimensions.v1.schema.json"
LIBRARY_SAMPLES_SCHEMA = SCHEMAS / "atlisp.library-samples.v1.schema.json"
CHECK_MATRIX = BENCH / "check-matrix.json"
FIXTURES = BENCH / "fixtures"

SUBSCORE_CATEGORIES = ["sheet", "annotation", "table", "consistency", "delivery"]
SEMANTIC_COLLECTIONS = ("rooms", "doors", "windows", "grids")
DEFAULT_LOW_CONFIDENCE = 0.7
VALIDATION_COMMANDS = [
    "python3 scripts/validate_schemas.py",
    "python3 scripts/eval_drawings.py --validate-only",
    "python3 scripts/eval_drawings.py --self-test",
]
UNVERIFIED_SCOPE = [
    "基准 case 为离线合成/脱敏期望事实，未在真机 CAD 中执行成套施工图生成、布局出图与 PDF 打印回读",
    "独立源尺寸来自合成任务书/设计规格，尚未接入外部项目任务书自动抽取",
    "评测结果仅作机器自检，不替代专业工程师审查",
]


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


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def is_complete_case(case) -> bool:
    return case.get("benchmark_kind") == "complete_construction_drawing" or "industry" in case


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


def eval_keyed_multiset(exp_items, pred_items, key_fn):
    ec = Counter(key_fn(x) for x in (exp_items or []))
    pc = Counter(key_fn(x) for x in (pred_items or []))
    tp = sum((ec & pc).values())
    return {"recall": ratio(tp, sum(ec.values())),
            "precision": ratio(tp, sum(pc.values())),
            "expected": sum(ec.values()), "predicted": sum(pc.values()), "matched": tp}


def _library_samples(doc):
    """取图库样本清单：优先 library.samples，其次从 blocks[].library 还原。"""
    lib = doc.get("library") if isinstance(doc, dict) else None
    if isinstance(lib, dict) and isinstance(lib.get("samples"), list):
        return lib["samples"]
    out = []
    for b in (doc.get("blocks") or []) if isinstance(doc, dict) else []:
        if not isinstance(b, dict) or not isinstance(b.get("library"), dict):
            continue
        info = b["library"]
        if not info.get("status"):
            continue
        s = {"block": b.get("name"), "count": b.get("count", 0)}
        s.update({k: v for k, v in info.items() if k not in ("block", "count")})
        out.append(s)
    return out


def _recommendation_pairs(samples):
    """未入库块的推荐建议对（block, recommendation），用于建议召回/精度评测。"""
    pairs = []
    for s in samples or []:
        if not isinstance(s, dict) or s.get("status") != "unknown":
            continue
        block = s.get("block")
        seen = set()
        for c in s.get("candidates") or []:
            key = c.get("id") if isinstance(c, dict) else c
            if key:
                seen.add(norm(key))
        for x in s.get("suggestions") or []:
            if x:
                seen.add(norm(x))
        for key in sorted(seen):
            pairs.append({"block": block, "recommendation": key})
    return pairs


def _has_handle(value):
    return isinstance(value, str) and bool(norm(value))


def _source_handles(item):
    raw = item.get("source_handles") if isinstance(item, dict) else None
    if not isinstance(raw, list):
        return []
    return [norm(x) for x in raw if norm(x)]


def semantic_has_provenance(item):
    """语义对象是否带证据：handle 或非空 source_handles 任一即可。"""
    if not isinstance(item, dict):
        return False
    if _has_handle(item.get("handle")):
        return True
    return bool(_source_handles(item))


def _confidence_value(item):
    if not isinstance(item, dict):
        return None
    val = item.get("confidence")
    if isinstance(val, bool) or not isinstance(val, (int, float)):
        return None
    return float(val)


def compute_semantic_metrics(pred, exp, thresholds):
    """provenance / confidence / review_items 指标（DV-P0-3）。

    只读取 facts 顶层语义对象与 review_items；不修改既有指标。
    """
    semantic_items = []
    for coll in SEMANTIC_COLLECTIONS:
        for item in pred.get(coll) or []:
            semantic_items.append(item)
    prov_hits = sum(1 for item in semantic_items if semantic_has_provenance(item))
    conf_vals = []
    covered = 0
    for item in semantic_items:
        val = _confidence_value(item)
        if val is not None:
            conf_vals.append(val)
            covered += 1
    try:
        low_threshold = float(thresholds.get("low_confidence_threshold", DEFAULT_LOW_CONFIDENCE))
    except (TypeError, ValueError):
        low_threshold = DEFAULT_LOW_CONFIDENCE
    low_count = sum(1 for val in conf_vals if val + 1e-9 < low_threshold)
    if semantic_items:
        confidence_mean = round(sum(conf_vals) / len(conf_vals), 4) if conf_vals else 0.0
    else:
        confidence_mean = 1.0
    review_eval = eval_keyed_multiset(
        exp.get("review_items") or [], pred.get("review_items") or [], review_item_key)
    review_p = review_eval["precision"]
    review_r = review_eval["recall"]
    return {
        "provenance_coverage": ratio(prov_hits, len(semantic_items)),
        "confidence_coverage": ratio(covered, len(semantic_items)),
        "confidence_mean": confidence_mean,
        "confidence_low_count": low_count,
        "confidence_stats": {
            "mean": confidence_mean,
            "low_count": low_count,
            "low_threshold": low_threshold,
            "coverage": ratio(covered, len(semantic_items)),
            "total": len(semantic_items),
            "with_confidence": covered,
        },
        "review_items_recall": review_r,
        "review_items_precision": review_p,
        "review_items_f1": (round(2 * review_p * review_r / (review_p + review_r), 4)
                            if (review_p + review_r) else 0.0),
        "review_items_expected": review_eval["expected"],
        "review_items_predicted": review_eval["predicted"],
        "review_items_matched": review_eval["matched"],
    }


def review_item_key(item):
    if not isinstance(item, dict):
        return (norm(item), "")
    handle = item.get("handle")
    if not _has_handle(handle):
        sh = _source_handles(item)
        handle = sh[0] if sh else ""
    return (norm(item.get("kind")), norm(handle))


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
        if ok and pt.get("truncated") is True:
            ok = False
            warnings.append(f"表格 {et.get('name')!r} 标记 truncated=true（疑似静默截断）")
        if ok and pt.get("rows") is not None:
            if pt.get("row_count") != len(pt.get("rows", [])):
                ok = False
                warnings.append(f"表格 {et.get('name')!r} row_count 与 rows 长度不一致")
        if ok and et.get("model_hash") is not None:
            if norm(pt.get("model_hash")) != norm(et.get("model_hash")):
                ok = False
                warnings.append(f"表格 {et.get('name')!r} model_hash 不一致（模型-图面未对齐）")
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

    # library samples: block status recognition + unknown-block recommendations
    lib = exp.get("library")
    if isinstance(lib, dict) and lib.get("samples") is not None:
        exp_samples = lib.get("samples") or []
        pred_samples = _library_samples(pred)
        blocks_eval = eval_keyed_multiset(
            exp_samples, pred_samples,
            lambda x: (norm(x.get("block")), norm(x.get("status"))) if isinstance(x, dict) else norm(x))
        metrics["library_block_recall"] = blocks_eval["recall"]
        metrics["library_block_precision"] = blocks_eval["precision"]
        rec_eval = eval_keyed_multiset(
            _recommendation_pairs(exp_samples), _recommendation_pairs(pred_samples),
            lambda x: (norm(x.get("block")), norm(x.get("recommendation"))))
        metrics["unknown_recommend_recall"] = rec_eval["recall"]
        metrics["unknown_recommend_precision"] = rec_eval["precision"]
        exp_rr = (lib.get("summary") or {}).get("reuse_rate")
        pred_rr = ((pred.get("library") or {}).get("summary") or {}).get("reuse_rate")
        if exp_rr is not None:
            ok_rr = (isinstance(pred_rr, (int, float))
                     and abs(float(pred_rr) - float(exp_rr)) <= 1e-6)
            metrics["library_reuse_rate_match"] = 1.0 if ok_rr else 0.0
            if not ok_rr:
                warnings.append(f"library.reuse_rate: expected {exp_rr!r}, actual {pred_rr!r}")

    # DV-P0-3 semantic evidence / confidence / review_items metrics
    metrics.update(compute_semantic_metrics(pred, exp, thresholds))

    # optional semantic thresholds (only enforced when declared by the case)
    min_prov = thresholds.get("min_provenance_coverage")
    if min_prov is not None and metrics["provenance_coverage"] + 1e-9 < float(min_prov):
        failures.append(f"provenance_coverage={metrics['provenance_coverage']} < 阈值 {min_prov}")
    min_conf_cov = thresholds.get("min_confidence_coverage")
    if min_conf_cov is not None and metrics["confidence_coverage"] + 1e-9 < float(min_conf_cov):
        failures.append(f"confidence_coverage={metrics['confidence_coverage']} < 阈值 {min_conf_cov}")
    min_conf_mean = thresholds.get("min_confidence_mean")
    if min_conf_mean is not None and metrics["confidence_mean"] + 1e-9 < float(min_conf_mean):
        failures.append(f"confidence_mean={metrics['confidence_mean']} < 阈值 {min_conf_mean}")
    low_max = thresholds.get("low_confidence_max")
    if low_max is not None and metrics["confidence_low_count"] > float(low_max):
        failures.append(f"confidence_low_count={metrics['confidence_low_count']} > 阈值 {low_max}")

    # thresholds: metric >= target
    for key, target in thresholds.items():
        if key in ("summary_exact", "low_confidence_threshold",
                   "min_provenance_coverage", "min_confidence_coverage",
                   "min_confidence_mean", "low_confidence_max"):
            continue
        if key in SUBSCORE_CATEGORIES:
            continue
        if key in metrics and isinstance(metrics[key], (int, float)):
            if metrics[key] + 1e-9 < float(target):
                failures.append(f"{key}={metrics[key]} < 阈值 {target}")

    return {"metrics": metrics, "failures": failures, "warnings": warnings}


# ---------------------------------------------------------------------------
# Complete construction drawing suite checks (CD-P0-1)
# ---------------------------------------------------------------------------

def _parse_dim_text(text):
    if text is None:
        return None
    s = norm(text).replace(",", "")
    if s in ("", "<>"):
        return None
    m = re.fullmatch(r"-?\d+(?:\.\d+)?", s)
    return float(m.group(0)) if m else None


def _dim_tolerance(dim):
    if dim.get("tolerance") is not None:
        return float(dim["tolerance"])
    return max(0.5, abs(float(dim.get("value", 0))) * 1e-6)


def match_source_dimensions(pred_dims, source_dims):
    missing = []
    mismatched = []
    matched = 0
    for sd in source_dims.get("dimensions", []):
        key = norm(sd.get("key"))
        val = float(sd.get("value"))
        tol = _dim_tolerance(sd)
        candidates = [d for d in (pred_dims or []) if norm(d.get("key")) == key]
        if not candidates:
            missing.append(key)
            continue
        ok_any = False
        for d in candidates:
            measured = d.get("measured")
            measured_ok = (isinstance(measured, (int, float)) and not isinstance(measured, bool)
                           and abs(float(measured) - val) <= tol + 1e-9)
            raw_text = d.get("text")
            if raw_text is None or norm(raw_text) in ("", "<>"):
                text_ok = True
            else:
                tv = _parse_dim_text(raw_text)
                text_ok = tv is not None and abs(tv - val) <= tol + 1e-9
            if measured_ok and text_ok:
                ok_any = True
                break
        if ok_any:
            matched += 1
        else:
            mismatched.append(key)
    return {"missing": missing, "mismatched": mismatched, "matched": matched,
            "total": len(source_dims.get("dimensions", []))}


def _find_sheet_frame(frames, sheet):
    num = norm(sheet.get("number"))
    return next((f for f in frames if norm((f.get("titleblock") or {}).get("图号")) == num), None)


def _find_table(pred_tables, name):
    return next((t for t in pred_tables if norm(t.get("name")) == norm(name)), None)


def _table_rows_equal(et, pt):
    if not pt:
        return False
    if pt.get("row_count") != et.get("row_count") or pt.get("col_count") != et.get("col_count"):
        return False
    if et.get("rows") is not None:
        exp_rows = [[norm(c) for c in row] for row in et.get("rows", [])]
        pred_rows = [[norm(c) for c in row] for row in pt.get("rows", [])]
        if exp_rows != pred_rows:
            return False
    return True


def compute_complete_checks(pred, exp, case, source_dims, metrics):
    checks = {}
    thresholds = case.get("thresholds", {})
    sheets = case.get("sheets", [])
    required_sheets = [s for s in sheets if s.get("required", True)]
    frames = pred.get("frames", [])
    pred_texts = pred.get("texts", [])
    text_blob = "\n".join(norm(t.get("content")) for t in pred_texts)

    def put(check_id, passed, detail):
        checks[check_id] = {"id": check_id, "category": check_id.split(".", 1)[0],
                            "pass": bool(passed), "detail": detail}

    # --- sheet checks ---
    missing_frames = []
    for s in required_sheets:
        f = _find_sheet_frame(frames, s)
        if not f:
            missing_frames.append(norm(s.get("number")))
        elif norm((f.get("titleblock") or {}).get("图名")) != norm(s.get("name")):
            missing_frames.append(f"{norm(s.get('number'))}:图名不匹配")
    put("sheet.required_present", not missing_frames,
        "全部必需图幅存在" if not missing_frames else "缺少/不匹配: " + ", ".join(missing_frames))

    tb_fail = []
    for s in required_sheets:
        f = _find_sheet_frame(frames, s)
        if not f:
            tb_fail.append(f"{s.get('number')}:缺图框")
            continue
        ptb = f.get("titleblock") or {}
        for key in ("图号", "图名", "比例"):
            if not norm(ptb.get(key)):
                tb_fail.append(f"{s.get('number')}:缺{key}")
        for k, v in (s.get("titleblock") or {}).items():
            if norm(ptb.get(k)) != norm(v):
                tb_fail.append(f"{s.get('number')}:{k}={ptb.get(k)!r}≠{v!r}")
    put("sheet.titleblock_fields", not tb_fail,
        "图签字段完整" if not tb_fail else "; ".join(tb_fail[:8]))

    nums = [norm((f.get("titleblock") or {}).get("图号")) for f in frames]
    counts = Counter(nums)
    dup = [n for n, c in counts.items() if n and c > 1]
    empty_nums = sum(1 for n in nums if not n)
    put("sheet.unique_numbers", not dup and empty_nums == 0,
        "图号唯一" if not dup and empty_nums == 0 else f"重复图号={dup}, 空图号={empty_nums}")

    layout_fail = []
    for s in required_sheets:
        f = _find_sheet_frame(frames, s)
        if not f:
            layout_fail.append(f"{s.get('number')}:缺图框")
        elif norm(f.get("layout")) != norm(s.get("layout")) or not norm(f.get("layout")):
            layout_fail.append(f"{s.get('number')}:布局 {f.get('layout')!r}≠{s.get('layout')!r}")
    put("sheet.layout_assigned", not layout_fail,
        "图幅布局与声明一致" if not layout_fail else "; ".join(layout_fail[:8]))

    # --- annotation checks ---
    src_match = match_source_dimensions(pred.get("dimensions", []), source_dims)
    ok_src = not src_match["missing"] and not src_match["mismatched"] and src_match["total"] > 0
    put("annotation.dimensions_from_source", ok_src,
        f"匹配 {src_match['matched']}/{src_match['total']}"
        + (f"; 缺 {src_match['missing']}" if src_match["missing"] else "")
        + (f"; 不一致 {src_match['mismatched']}" if src_match["mismatched"] else ""))

    text_target = float(thresholds.get("texts_recall", 1.0))
    texts_recall = metrics.get("texts_recall", 0.0)
    put("annotation.required_texts", texts_recall + 1e-9 >= text_target,
        f"texts_recall={texts_recall} (阈值 {text_target})")

    labels = case.get("required_labels", [])
    missing_labels = [lb for lb in labels if norm(lb) not in text_blob]
    put(f"annotation.{case.get('industry')}_labels", bool(labels) and not missing_labels,
        f"专业标注 {len(labels) - len(missing_labels)}/{len(labels)}"
        + (f"; 缺少 {missing_labels}" if missing_labels else ""))

    # --- table checks ---
    exp_tables = {norm(t.get("name")): t for t in exp.get("tables", [])}
    req_tables = case.get("required_tables", [])
    missing_tables = []
    for name in req_tables:
        pt = _find_table(pred.get("tables", []), name)
        et = exp_tables.get(norm(name))
        if not pt:
            missing_tables.append(f"{name}:缺失")
        elif et and not _table_rows_equal(et, pt):
            missing_tables.append(f"{name}:行列/内容不一致")
    put("table.required_present", not missing_tables,
        "必需表格完整" if not missing_tables else "; ".join(missing_tables))

    table_target = float(thresholds.get("tables_recall", 1.0))
    tables_recall = metrics.get("tables_recall", 0.0)
    put("table.rows_match", tables_recall + 1e-9 >= table_target,
        f"tables_recall={tables_recall} (阈值 {table_target})")

    schedule_fail = []
    schedules = [t for t in exp.get("tables", [])
                 if norm(t.get("name")) != "图纸目录" and "目录" not in norm(t.get("name"))]
    for et in schedules:
        name = norm(et.get("name"))
        pt = _find_table(pred.get("tables", []), name)
        if not _table_rows_equal(et, pt):
            schedule_fail.append(f"{name}:表格行不一致")
            continue
        rows = pt.get("rows") or []
        data_rows = rows[1:] if rows else []
        if name == "门窗表":
            counts = Counter()
            for d in pred.get("doors", []):
                counts[norm(d.get("type"))] += 1
            for w in pred.get("windows", []):
                counts[norm(w.get("type"))] += 1
            table_counts = Counter()
            for row in data_rows:
                if len(row) >= 2:
                    table_counts[norm(row[0])] += int(float(norm(row[-1]) or 0))
            if counts != table_counts:
                schedule_fail.append(f"门窗表数量 {dict(table_counts)} ≠ 图面门窗 {dict(counts)}")
        else:
            code_missing = []
            for row in data_rows:
                code = norm(row[0]) if row else ""
                if not code:
                    continue
                block_names = [norm(b.get("name")) for b in pred.get("blocks", [])]
                if code not in text_blob and code not in block_names:
                    code_missing.append(code)
            if code_missing:
                schedule_fail.append(f"{name}:图面缺少编号 {code_missing}")
    put("table.schedule_matches_drawing", not schedule_fail,
        "进度表与图面一致" if not schedule_fail else "; ".join(schedule_fail[:8]))

    # --- consistency checks ---
    cat_fail = []
    catalog = _find_table(pred.get("tables", []), "图纸目录")
    if not catalog:
        catalog = next((t for t in pred.get("tables", []) if "目录" in norm(t.get("name"))), None)
    if not catalog:
        cat_fail.append("缺少图纸目录表")
    else:
        rows = catalog.get("rows") or []
        if not rows:
            cat_fail.append("图纸目录表无数据")
        else:
            header = [norm(c) for c in rows[0]]
            try:
                num_i = header.index("图号")
                name_i = header.index("图名")
            except ValueError:
                num_i, name_i = 1, 2
            cat_map = {}
            for row in rows[1:]:
                if len(row) <= max(num_i, name_i):
                    cat_fail.append(f"目录行列不足: {row}")
                    continue
                num, nm = norm(row[num_i]), norm(row[name_i])
                if num in cat_map:
                    cat_fail.append(f"目录图号重复: {num}")
                cat_map[num] = nm
            for s in required_sheets:
                num, nm = norm(s.get("number")), norm(s.get("name"))
                if num not in cat_map:
                    cat_fail.append(f"目录缺图幅 {num}")
                elif cat_map[num] != nm:
                    cat_fail.append(f"目录图名不一致 {num}: {cat_map[num]!r}≠{nm!r}")
            frame_map = {}
            for f in frames:
                tb = f.get("titleblock") or {}
                num, nm = norm(tb.get("图号")), norm(tb.get("图名"))
                if num:
                    frame_map[num] = nm
            for num, nm in frame_map.items():
                if num not in cat_map:
                    cat_fail.append(f"图框 {num} 未登记目录")
                elif nm and cat_map[num] != nm:
                    cat_fail.append(f"图框/目录图名不一致 {num}")
            for num in cat_map:
                if num not in frame_map:
                    cat_fail.append(f"目录 {num} 无对应图框")
    put("consistency.catalog_titleblock", not cat_fail,
        "目录与图签一致" if not cat_fail else "; ".join(cat_fail[:8]))

    dim_text_fail = []
    for d in pred.get("dimensions", []):
        measured = d.get("measured")
        raw = d.get("text")
        if measured is None or raw is None or norm(raw) in ("", "<>"):
            continue
        tv = _parse_dim_text(raw)
        if tv is None:
            dim_text_fail.append(f"{d.get('handle')}:{raw!r} 非数值")
        elif abs(tv - float(measured)) > max(0.5, abs(float(measured)) * 1e-6) + 1e-9:
            dim_text_fail.append(f"{d.get('handle')}: text={tv}≠measured={measured}")
    if not pred.get("dimensions"):
        dim_text_fail.append("缺少 DIMENSION")
    put("consistency.dimension_text_measured", not dim_text_fail,
        "尺寸显示文字与测量值一致" if not dim_text_fail else "; ".join(dim_text_fail[:8]))

    ok_consistency_src = ok_src and len(pred.get("dimensions", [])) >= src_match["total"]
    put("consistency.source_dimensions", ok_consistency_src,
        f"独立源尺寸匹配 {src_match['matched']}/{src_match['total']}，预测尺寸数={len(pred.get('dimensions', []))}")

    # --- delivery checks ---
    issue_recall_target = float(thresholds.get("issues_recall", 1.0))
    issue_precision_target = float(thresholds.get("issues_precision", 1.0))
    issue_recall = metrics.get("issues_recall", 0.0)
    issue_precision = metrics.get("issues_precision", 0.0)
    ok_issues = (issue_recall + 1e-9 >= issue_recall_target
                 and issue_precision + 1e-9 >= issue_precision_target)
    put("delivery.issues_precision_recall", ok_issues,
        f"issues recall={issue_recall}, precision={issue_precision}")

    layout_fail2 = []
    for s in required_sheets:
        f = _find_sheet_frame(frames, s)
        layout = norm(f.get("layout")) if f else ""
        if not f or layout in ("", "Model") or layout != norm(s.get("layout")):
            layout_fail2.append(f"{s.get('number')}: 布局={layout!r}")
    put("delivery.layout_delivery", not layout_fail2,
        "布局可交付" if not layout_fail2 else "; ".join(layout_fail2[:8]))

    prov = pred.get("provenance") or {}
    src = pred.get("source") or {}
    prov_fail = []
    if not (norm(prov.get("note")) or norm(prov.get("pipeline"))):
        prov_fail.append("provenance 缺少 note/pipeline")
    for k in ("extractor", "units"):
        if not norm(src.get(k)):
            prov_fail.append(f"source 缺少 {k}")
    put("delivery.provenance", not prov_fail,
        "provenance 完整" if not prov_fail else "; ".join(prov_fail))

    put("delivery.summary_exact", metrics.get("summary_mismatches", 1) == 0,
        f"summary_mismatches={metrics.get('summary_mismatches')}")

    return checks


def subscores_from_checks(checks, required_checks):
    out = {}
    for cat in SUBSCORE_CATEGORIES:
        ids = [cid for cid in required_checks if cid.split(".", 1)[0] == cat]
        if ids:
            passed = sum(1 for cid in ids if checks.get(cid, {}).get("pass"))
            out[cat] = round(passed / len(ids), 4)
        else:
            out[cat] = 1.0
    return out


def legacy_subscores(metrics):
    sheet = metrics.get("titleblock_recall", 1.0)
    annotation = round(sum(metrics.get(k, 1.0) for k in (
        "texts_recall", "rooms_recall", "doors_recall", "windows_recall")) / 4.0, 4)
    return {
        "sheet": round(sheet, 4),
        "annotation": annotation,
        "table": round(metrics.get("tables_recall", 1.0), 4),
        "consistency": round((metrics.get("summary_accuracy", 1.0)
                              + metrics.get("issues_precision", 1.0)) / 2.0, 4),
        "delivery": round((metrics.get("layers_precision", 1.0)
                           + metrics.get("issues_recall", 1.0)) / 2.0, 4),
    }


def evaluate_case(pred, exp, case, source_dims=None):
    result = eval_facts(pred, exp, case.get("thresholds", {}))
    metrics = result["metrics"]
    failures = list(result["failures"])
    warnings = list(result["warnings"])
    checks = []
    if is_complete_case(case):
        check_map = compute_complete_checks(pred, exp, case, source_dims or {}, metrics)
        required = case.get("required_checks", [])
        for cid in required:
            rec = check_map.get(cid)
            if not rec:
                failures.append(f"缺少检查实现: {cid}")
            elif not rec["pass"]:
                failures.append(f"检查 {cid} 未通过: {rec['detail']}")
        checks = [check_map[cid] for cid in required if cid in check_map]
        subscores = subscores_from_checks(check_map, required)
    else:
        subscores = legacy_subscores(metrics)
    thresholds = case.get("thresholds", {})
    for cat in SUBSCORE_CATEGORIES:
        target = thresholds.get(cat)
        if target is not None and subscores.get(cat, 0.0) + 1e-9 < float(target):
            failures.append(f"{cat}={subscores.get(cat)} < 阈值 {target}")
    return {"metrics": metrics, "subscores": subscores, "checks": checks,
            "failures": failures, "warnings": warnings}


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
        cfg.setdefault("_manifest", item)
        cases.append(cfg)
    return cases


def load_check_matrix():
    if not CHECK_MATRIX.exists():
        return None
    return load_json(CHECK_MATRIX)


def _validate_complete_case(case, matrix):
    errors = []
    cid = case.get("id")
    errors += [f"case schema: {e}" for e in schema_errors(case, CASE_SCHEMA)]

    if matrix is None:
        errors.append("缺少 check-matrix.json")
        return errors
    if matrix.get("version") != 1:
        errors.append("check-matrix version 必须为 1")
    industries = matrix.get("industries", {})
    industry = case.get("industry")
    ind_cfg = industries.get(industry)
    if not ind_cfg:
        errors.append(f"industry {industry!r} 未在 check-matrix.json 定义")
        return errors

    common_allowed = set(matrix.get("common_allowed_checks", []))
    allowed_checks = common_allowed | set(ind_cfg.get("allowed_checks", []))
    req_checks = case.get("required_checks", [])
    if len(req_checks) != len(set(req_checks)):
        errors.append("required_checks 存在重复项")
    for check_id in req_checks:
        if check_id not in allowed_checks:
            errors.append(f"required_checks 含行业 {industry} 不允许/隔离外的检查项: {check_id}")
    for check_id in ind_cfg.get("required_checks", []):
        if check_id not in req_checks:
            errors.append(f"required_checks 缺少矩阵必选项: {check_id}")

    allowed_types = set(ind_cfg.get("allowed_drawing_types", []))
    drawing_types = case.get("drawing_types", [])
    if not drawing_types:
        errors.append("drawing_types 不能为空")
    for t in drawing_types:
        if t not in allowed_types:
            errors.append(f"drawing_types 含行业 {industry} 不允许的图种: {t}")

    sheets = case.get("sheets", [])
    if len(sheets) < 4:
        errors.append(f"完整施工图套图至少需要 4 张图，当前 {len(sheets)}")
    sids = [norm(s.get("id")) for s in sheets]
    nums = [norm(s.get("number")) for s in sheets]
    if len(sids) != len(set(sids)):
        errors.append("sheets.id 存在重复")
    if len(nums) != len(set(nums)):
        errors.append("sheets.number 存在重复")
    sheet_types = {s.get("type") for s in sheets}
    for t in ind_cfg.get("required_sheet_types", []):
        if t not in sheet_types:
            errors.append(f"套图缺少行业 {industry} 必需图种: {t}")

    labels = case.get("required_labels", [])
    if not labels:
        errors.append("complete case 必须声明非空 required_labels")
    if not case.get("required_tables"):
        errors.append("complete case 必须声明非空 required_tables")

    sd_rel = case.get("source_dimensions")
    sd_data = None
    exp = None
    exp_path = case["_dir"] / case.get("expected_facts", "expected.facts.json")
    if exp_path.exists():
        exp = load_json(exp_path)
    if not sd_rel:
        errors.append("缺少 source_dimensions 引用")
    else:
        sd_path = case["_dir"] / sd_rel
        if not sd_path.exists():
            errors.append(f"missing {sd_path.name}")
        else:
            try:
                sd_data = load_json(sd_path)
            except Exception as e:
                errors.append(f"source-dimensions: invalid JSON: {e}")
            if sd_data is not None:
                errors += [f"source-dimensions: {e}" for e in schema_errors(sd_data, SOURCE_DIMS_SCHEMA)]
                if sd_data.get("case_id") != cid:
                    errors.append(f"source-dimensions case_id {sd_data.get('case_id')!r} ≠ {cid!r}")
                dim_ids = [norm(d.get("id")) for d in sd_data.get("dimensions", [])]
                dim_keys = [norm(d.get("key")) for d in sd_data.get("dimensions", [])]
                if len(dim_ids) != len(set(dim_ids)):
                    errors.append("source-dimensions dimension id 重复")
                if len(dim_keys) != len(set(dim_keys)):
                    errors.append("source-dimensions dimension key 重复")
                if not dim_keys:
                    errors.append("source-dimensions 至少需要 1 条独立源尺寸")

    if exp is not None:
        # summary internal consistency for complete suites
        s = exp.get("summary", {})
        expected_counts = {
            "entity_count": len(exp.get("entities", [])),
            "layer_count": len(exp.get("layers", [])),
            "block_count": len(exp.get("blocks", [])),
            "frame_count": len(exp.get("frames", [])),
            "text_count": len(exp.get("texts", [])),
            "dimension_count": len(exp.get("dimensions", [])),
            "table_count": len(exp.get("tables", [])),
            "room_count": len(exp.get("rooms", [])),
            "door_count": len(exp.get("doors", [])),
            "window_count": len(exp.get("windows", [])),
            "issue_count": len(exp.get("issues", [])),
        }
        for k, v in expected_counts.items():
            if k in s and s[k] != v:
                errors.append(f"expected.facts summary.{k}={s[k]} ≠ 实际 {v}")
        frames = exp.get("frames", [])
        for sh in sheets:
            if not sh.get("required", True):
                continue
            f = _find_sheet_frame(frames, sh)
            if not f:
                errors.append(f"expected.facts 缺少图幅 {sh.get('number')} 的图框")
                continue
            ptb = f.get("titleblock") or {}
            for k, v in (sh.get("titleblock") or {}).items():
                if norm(ptb.get(k)) != norm(v):
                    errors.append(f"expected.facts 图签 {sh.get('number')}.{k} 与 sheets 不一致")
            if norm(f.get("layout")) != norm(sh.get("layout")):
                errors.append(f"expected.facts 图幅 {sh.get('number')} 布局与 sheets 不一致")
        exp_tables = {norm(t.get("name")) for t in exp.get("tables", [])}
        for name in case.get("required_tables", []):
            if norm(name) not in exp_tables:
                errors.append(f"expected.facts 缺少必需表格 {name}")
        if "图纸目录" not in exp_tables:
            errors.append("expected.facts 缺少图纸目录表")
        exp_text_blob = "\n".join(norm(t.get("content")) for t in exp.get("texts", []))
        for lb in labels:
            if norm(lb) not in exp_text_blob:
                errors.append(f"expected.facts 缺少 required_labels 标注 {lb}")
        if sd_data is not None:
            exp_dims = exp.get("dimensions", [])
            src_match = match_source_dimensions(exp_dims, sd_data)
            if src_match["missing"]:
                errors.append(f"expected.facts 缺少独立源尺寸 {src_match['missing']}")
            if src_match["mismatched"]:
                errors.append(f"expected.facts 与独立源尺寸不一致 {src_match['mismatched']}")
    return errors


def validate_case(case, matrix=None):
    errors = []
    exp_path = case["_dir"] / case.get("expected_facts", "expected.facts.json")
    if not exp_path.exists():
        errors.append(f"{case.get('id')}: missing {exp_path.name}")
    else:
        exp_data = load_json(exp_path)
        errors += [f"expected.facts: {e}" for e in schema_errors(exp_data, FACTS_SCHEMA)]
        lib = exp_data.get("library") if isinstance(exp_data, dict) else None
        if lib is not None:
            errors += [f"expected.facts.library: {e}" for e in schema_errors(lib, LIBRARY_SAMPLES_SCHEMA)]
    lib_rel = case.get("library_samples")
    if lib_rel:
        lp = (case["_dir"] / lib_rel).resolve()
        if not lp.exists():
            errors.append(f"{case.get('id')}: missing library samples {lib_rel}")
        else:
            errors += [f"library-samples: {e}" for e in schema_errors(load_json(lp), LIBRARY_SAMPLES_SCHEMA)]
    spec_rel = case.get("design_spec")
    if spec_rel:
        sp = case["_dir"] / spec_rel
        if not sp.exists():
            errors.append(f"{case.get('id')}: missing {sp.name}")
        else:
            errors += [f"design-spec: {e}" for e in schema_errors(load_json(sp), SPEC_SCHEMA)]
    if is_complete_case(case):
        if matrix is None:
            matrix = load_check_matrix()
        errors += _validate_complete_case(case, matrix)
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


NEW_METRIC_THRESHOLD_KEYS = (
    "provenance_coverage", "min_provenance_coverage",
    "confidence_coverage", "min_confidence_coverage",
    "confidence_mean", "min_confidence_mean",
    "confidence_low_count", "low_confidence_max",
    "review_items_recall", "review_items_precision",
)


def run_fixture_guards():
    """运行 docs/bench/drawings/fixtures/*/fixture.json 中的正反例回归夹具。"""
    guards = []
    if not FIXTURES.is_dir():
        return guards
    for fixture_path in sorted(FIXTURES.glob("*/fixture.json")):
        base = fixture_path.parent
        spec = load_json(fixture_path)
        fid = spec.get("id") or base.name
        case = load_json(base / spec.get("case", "case.json"))
        case["_dir"] = base
        exp = load_json(base / spec.get("expected_facts", "expected.facts.json"))
        errs = validate_case(case)
        guards.append({
            "name": f"fixture_{fid}_contract",
            "pass": not errs,
            "detail": "新增夹具契约/期望事实 schema 有效" if not errs else "; ".join(errs),
        })
        for pred_spec in spec.get("predictions", []):
            pred = load_json(base / pred_spec["file"])
            res = evaluate_case(pred, exp, case)
            expect_pass = bool(pred_spec.get("pass", True))
            problems = []
            if expect_pass and res["failures"]:
                problems.append("正例未通过: " + "; ".join(res["failures"]))
            if not expect_pass and not res["failures"]:
                problems.append("反例未扣分（应失败却通过）")
            for metric_key in pred_spec.get("failed_metrics", []):
                if not any(metric_key in f for f in res["failures"]):
                    problems.append(f"期望失败项含 {metric_key}，实际 {res['failures']}")
            for metric_key, expected_val in (pred_spec.get("expected_metrics") or {}).items():
                actual = res["metrics"].get(metric_key)
                if isinstance(expected_val, (int, float)) and not isinstance(expected_val, bool):
                    ok = (isinstance(actual, (int, float)) and not isinstance(actual, bool)
                          and abs(float(actual) - float(expected_val)) <= 1e-6)
                else:
                    ok = actual == expected_val
                if not ok:
                    problems.append(f"指标 {metric_key} 期望 {expected_val!r}，实际 {actual!r}")
            guard_name = "fixture_" + str(pred_spec.get("guard") or Path(pred_spec["file"]).stem)
            guards.append({
                "name": guard_name,
                "pass": not problems,
                "detail": (f"{fid}/{pred_spec['file']} 正反例与指标断言"
                           if not problems else "; ".join(problems)),
            })
    return guards


def run_self_test_guards(cases, matrix, require_complete=True):
    guards = []
    complete = [c for c in cases if is_complete_case(c)]
    if not complete:
        return {"pass": not require_complete,
                "guards": [{"name": "complete_cases_present", "pass": not require_complete,
                            "detail": "没有完整施工图基准 case"
                            if require_complete else "外部基准目录无完整施工图 case，跳过全套守卫"}]}
    case = complete[0]
    exp = load_json(case["_dir"] / case.get("expected_facts", "expected.facts.json"))
    sd = load_json(case["_dir"] / case["source_dimensions"])

    # guard 1: output backfill must not satisfy source-dimension consistency
    pred = copy.deepcopy(exp)
    if pred.get("dimensions"):
        pred["dimensions"][0]["measured"] = float(pred["dimensions"][0]["measured"]) + 999
        pred["dimensions"][0]["text"] = str(pred["dimensions"][0]["measured"])
    res = evaluate_case(pred, exp, case, sd)
    check_map = {c["id"]: c for c in res["checks"]}
    detected = not check_map.get("consistency.source_dimensions", {}).get("pass", True)
    guards.append({"name": "output_backfill_rejected", "pass": detected,
                   "detail": "扰动输出尺寸后 consistency.source_dimensions 必须失败"})

    # guard 2: source_dimensions marked as output backfill must be rejected by schema
    bad_sd = copy.deepcopy(sd)
    bad_sd["origin"] = "output_backfill"
    errs = schema_errors(bad_sd, SOURCE_DIMS_SCHEMA)
    guards.append({"name": "source_origin_backfill_rejected", "pass": bool(errs),
                   "detail": "source_dimensions origin 非 independent_source 必须被契约拒绝"})

    # guard 3: cross-industry check borrowing must be rejected by check matrix
    if case.get("industry") == "arch":
        bad_case = copy.deepcopy(case)
        bad_case["required_checks"] = list(case.get("required_checks", [])) + ["annotation.struct_labels"]
        errs2 = validate_case(bad_case, matrix)
        guards.append({"name": "industry_check_isolation", "pass": bool(errs2),
                       "detail": "建筑 case 借用结构专属检查必须被 check-matrix 拒绝"})

    # guard 4: every complete case declares >=4 sheets and independent source dims
    bad_counts = []
    for c in complete:
        if len(c.get("sheets", [])) < 4 or not c.get("source_dimensions"):
            bad_counts.append(c.get("id"))
    guards.append({"name": "complete_suite_minimums", "pass": not bad_counts,
                   "detail": "完整套图 case 必须 ≥4 张图且声明独立源尺寸"})

    # guard 5: library benchmark cases must detect dropped unknown-block suggestions
    lib_cases = []
    for c in cases:
        ep = c["_dir"] / c.get("expected_facts", "expected.facts.json")
        if ep.exists():
            try:
                ed = load_json(ep)
            except Exception:
                ed = None
            if isinstance(ed, dict) and isinstance(ed.get("library"), dict):
                lib_cases.append((c, ed))
    if lib_cases:
        lc, lexp = lib_cases[0]
        bad_lib = copy.deepcopy(lexp)
        unknown = [x for x in bad_lib.get("library", {}).get("samples", [])
                   if isinstance(x, dict) and x.get("status") == "unknown"]
        if unknown:
            unknown[0]["candidates"] = []
            unknown[0]["suggestions"] = []
            res_lib = evaluate_case(bad_lib, lexp, lc)
            detected_lib = (res_lib.get("metrics", {}).get("unknown_recommend_recall", 1.0) < 1.0)
        else:
            bad_lib["library"]["samples"] = []
            res_lib = evaluate_case(bad_lib, lexp, lc)
            detected_lib = (res_lib.get("metrics", {}).get("library_block_recall", 1.0) < 1.0)
        guards.append({"name": "library_suggestion_drop_detected", "pass": detected_lib,
                       "detail": "删除未入库块建议或样本后图库基准指标必须失败"})
    # guard 6: legacy case without new thresholds must still pass unchanged
    legacy = None
    legacy_exp = None
    legacy_candidates = [c for c in cases
                         if not is_complete_case(c)
                         and not any(k in c.get("thresholds", {}) for k in NEW_METRIC_THRESHOLD_KEYS)]
    for c in legacy_candidates:
        ep = c["_dir"] / c.get("expected_facts", "expected.facts.json")
        if not ep.exists():
            continue
        try:
            candidate_exp = load_json(ep)
        except Exception:
            continue
        if any(candidate_exp.get(k) for k in SEMANTIC_COLLECTIONS):
            legacy, legacy_exp = c, candidate_exp
            break
    if legacy is None and legacy_candidates:
        legacy = legacy_candidates[0]
        legacy_exp = load_json(legacy["_dir"] / legacy.get("expected_facts", "expected.facts.json"))
    if legacy is not None:
        stripped = copy.deepcopy(legacy_exp)
        for coll in SEMANTIC_COLLECTIONS:
            for item in stripped.get(coll) or []:
                if isinstance(item, dict):
                    item.pop("confidence", None)
                    item.pop("source_handles", None)
        stripped.pop("review_items", None)
        res_legacy = evaluate_case(stripped, legacy_exp, legacy)
        metrics_ok = all(k in res_legacy.get("metrics", {})
                         for k in ("provenance_coverage", "confidence_stats",
                                   "review_items_precision", "review_items_recall"))
        guards.append({
            "name": "legacy_case_unchanged_pass",
            "pass": not res_legacy["failures"] and metrics_ok,
            "detail": ("旧 case 未配置新阈值时，去掉 confidence/review_items 仍按原判定通过"
                       if not res_legacy["failures"] and metrics_ok
                       else f"旧 case 兼容性失败: {res_legacy['failures']}"),
        })
    # guard 7: negative/boundary cases with review_items must enforce provenance/confidence/review
    for boundary_case in cases:
        bp = boundary_case["_dir"] / boundary_case.get("expected_facts", "expected.facts.json")
        if not bp.exists():
            continue
        try:
            bexp = load_json(bp)
        except Exception:
            continue
        if not isinstance(bexp, dict) or not bexp.get("review_items"):
            continue
        bthresholds = boundary_case.get("thresholds", {})
        problems = []
        missing_thresholds = [k for k in (
            "min_provenance_coverage", "min_confidence_coverage",
            "review_items_recall", "review_items_precision") if k not in bthresholds]
        if missing_thresholds:
            problems.append(f"缺少阈值 {missing_thresholds}")
        semantic_items = [item for coll in SEMANTIC_COLLECTIONS
                          for item in (bexp.get(coll) or []) if isinstance(item, dict)]
        if not semantic_items:
            problems.append("缺少语义对象")
        if any(not semantic_has_provenance(item) for item in semantic_items):
            problems.append("期望语义对象存在缺 handle/source_handles 的对象")
        if any(_confidence_value(item) is None for item in semantic_items):
            problems.append("期望语义对象存在缺 confidence 的对象")
        if semantic_items:
            no_review = copy.deepcopy(bexp)
            no_review["review_items"] = []
            res_nr = evaluate_case(no_review, bexp, boundary_case)
            if not any("review_items_recall" in f for f in res_nr["failures"]):
                problems.append("删除 review_items 后未被 review_items_recall 扣分")
            no_conf = copy.deepcopy(bexp)
            first_sem = next(item for coll in SEMANTIC_COLLECTIONS
                             for item in (no_conf.get(coll) or [])
                             if isinstance(item, dict) and _confidence_value(item) is not None)
            first_sem.pop("confidence", None)
            res_nc = evaluate_case(no_conf, bexp, boundary_case)
            if not any("confidence_coverage" in f for f in res_nc["failures"]):
                problems.append("删除语义对象 confidence 后未被 confidence_coverage 扣分")
            no_prov = copy.deepcopy(bexp)
            first_prov = next(item for coll in SEMANTIC_COLLECTIONS
                              for item in (no_prov.get(coll) or [])
                              if isinstance(item, dict) and semantic_has_provenance(item))
            first_prov.pop("handle", None)
            first_prov.pop("source_handles", None)
            res_np = evaluate_case(no_prov, bexp, boundary_case)
            if not any("provenance_coverage" in f for f in res_np["failures"]):
                problems.append("删除语义对象 handle/source_handles 后未被 provenance_coverage 扣分")
        guards.append({
            "name": f"boundary_evidence_review_enforced_{boundary_case.get('id')}",
            "pass": not problems,
            "detail": (f"{boundary_case.get('id')} 期望事实证据/置信度/复核项要求可被扣分检测"
                       if not problems else "; ".join(problems)),
        })
    # fixtures: new metric positive/negative regression coverage
    guards.extend(run_fixture_guards())
    return {"pass": all(g["pass"] for g in guards), "guards": guards}


def attach_meta(report, matrix):
    report["validation_commands"] = list(VALIDATION_COMMANDS)
    report["unverified_scope"] = list(UNVERIFIED_SCOPE)
    if matrix is not None:
        report["check_matrix"] = {
            "path": str(CHECK_MATRIX.relative_to(ROOT)),
            "version": matrix.get("version"),
            "industries": sorted(matrix.get("industries", {}).keys()),
        }
    return report


def main():
    ap = argparse.ArgumentParser(description="Evaluate drawing-facts benchmark cases")
    ap.add_argument("--validate-only", action="store_true", help="只校验 case/期望事实/spec/检查矩阵契约")
    ap.add_argument("--self-test", action="store_true", help="用期望事实自比对并运行回归守卫")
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
    matrix = load_check_matrix()

    report = {"generated": datetime.now().astimezone().isoformat(timespec="seconds"),
              "mode": "validate" if args.validate_only else ("self-test" if args.self_test else "eval"),
              "cases": [], "pass": True}
    attach_meta(report, matrix)

    if args.validate_only:
        for case in cases:
            errs = validate_case(case, matrix)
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
        errs = validate_case(case, matrix)
        if errs:
            report["cases"].append({"id": cid, "pass": False, "failures": errs,
                                    "metrics": {}, "subscores": {}, "checks": [], "warnings": []})
            report["pass"] = False
            continue
        exp_path = case["_dir"] / case.get("expected_facts", "expected.facts.json")
        expected = load_json(exp_path)
        complete = is_complete_case(case)
        sd_path = (case["_dir"] / case["source_dimensions"]) if complete else None
        sd_before = sha256_file(sd_path) if sd_path and sd_path.exists() else None
        source_dims = load_json(sd_path) if sd_path and sd_path.exists() else None
        if args.self_test:
            pred = expected
        else:
            p = find_pred(case, args)
            if not p or not p.exists():
                report["cases"].append({"id": cid, "pass": False,
                                        "failures": [f"找不到预测文件: {p}"],
                                        "metrics": {}, "subscores": {}, "checks": [], "warnings": []})
                report["pass"] = False
                continue
            pred = load_json(p)
            perrs = schema_errors(pred, FACTS_SCHEMA)
            if perrs:
                report["cases"].append({"id": cid, "pass": False,
                                        "failures": [f"facts schema: {e}" for e in perrs[:10]],
                                        "metrics": {}, "subscores": {}, "checks": [], "warnings": []})
                report["pass"] = False
                continue
        result = evaluate_case(pred, expected, case, source_dims)
        sd_after = sha256_file(sd_path) if sd_path and sd_path.exists() else None
        if complete:
            source_ok = sd_before is not None and sd_before == sd_after
            if not source_ok:
                result["failures"].append("独立源尺寸文件在评测过程中被修改")
            try:
                result["source_dimensions"] = str(sd_path.relative_to(ROOT))
            except ValueError:
                result["source_dimensions"] = str(sd_path)
            result["source_dimensions_sha256"] = sd_after
            result["source_integrity"] = source_ok
        result["id"] = cid
        result["industry"] = case.get("industry", case.get("discipline"))
        result["benchmark_kind"] = case.get("benchmark_kind", "legacy_facts")
        result["pass"] = not result["failures"]
        report["cases"].append(result)
        if not result["pass"]:
            report["pass"] = False

    if args.self_test:
        guards = run_self_test_guards(cases, matrix, require_complete=not bool(args.bench_dir))
        report["self_test_guards"] = guards
        if not guards["pass"]:
            report["pass"] = False

    report["summary"] = {
        "total": len(report["cases"]),
        "passed": sum(1 for c in report["cases"] if c.get("pass")),
        "failed": sum(1 for c in report["cases"] if not c.get("pass")),
    }
    # aggregate sub-scores
    all_subs = [c.get("subscores", {}) for c in report["cases"] if c.get("subscores")]
    complete_subs = [c.get("subscores", {}) for c in report["cases"] if c.get("subscores")
                     and c.get("benchmark_kind") == "complete_construction_drawing"]
    def avg_subs(rows):
        if not rows:
            return {}
        return {cat: round(sum(float(r.get(cat, 0.0)) for r in rows) / len(rows), 4)
                for cat in SUBSCORE_CATEGORIES}
    report["subscores"] = avg_subs(all_subs)
    report["complete_suite_summary"] = {
        "total": len(complete_subs),
        "passed": sum(1 for c in report["cases"] if c.get("pass")
                      and c.get("benchmark_kind") == "complete_construction_drawing"),
        "subscores": avg_subs(complete_subs),
    }
    return emit(report, args)


def emit(report, args):
    if args.report:
        Path(args.report).write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    if args.json:
        print(json.dumps(report, ensure_ascii=False, indent=2))
    else:
        for c in report["cases"]:
            state = "PASS" if c.get("pass") else "FAIL"
            print(f"[{state}] {c.get('id')}  metrics={json.dumps(c.get('metrics', {}), ensure_ascii=False)}")
            if c.get("subscores"):
                print(f"   subscores={json.dumps(c.get('subscores'), ensure_ascii=False)}")
            for f in c.get("failures", []):
                print("   !", f)
            for w in c.get("warnings", []):
                print("   -", w)
        if report.get("self_test_guards"):
            for g in report["self_test_guards"].get("guards", []):
                print(f"   guard {'PASS' if g.get('pass') else 'FAIL'}: {g.get('name')} - {g.get('detail')}")
        s = report.get("summary", {})
        print(f"summary: {s.get('passed', 0)}/{s.get('total', 0)} passed")
        if report.get("subscores"):
            print(f"subscores: {json.dumps(report.get('subscores'), ensure_ascii=False)}")
    return 0 if report.get("pass") else 1


if __name__ == "__main__":
    sys.exit(main())
