#!/usr/bin/env python3
"""从 at-library 图库样本导出生成识图/绘图基准 case 与脱敏样本清单（LB-P1-1）。

输入（--input，默认 docs/bench/drawings/library-fixture.json）：
  - atlisp.library-samples.v1（at-library:ai-library-samples-export 产物）
  - 兼容 atlisp.library-audit.v1（at-library:ai-library-audit-export 产物）
  - 兼容 at-library:ai-audit-json 原始审查结果（total/unique/items[].status/suggestions）

输出（默认写入 docs/bench/drawings）：
  library-samples.json                  # 脱敏样本/统计清单（atlisp.library-samples.v1）
  library-bench-report.json             # 生成摘要、验证命令与未验证范围
  cases/case-018-library-block-audit/   # 图库块识别 + 未入库块建议 case
  cases/case-019-library-reuse-drawing/ # 图库优先复用绘图 Spec case
  manifest.json                         # 追加/更新 case 条目（保留已有基准）
  cases/.../expected.facts.json         # atlisp.drawing-facts.v1（含 library 评测段）

安全约定：公开输出默认脱敏——未入库块名按固定顺序替换为「未知块-NN」，本地/元数据
候选名脱敏，文件路径字段剔除；源 DWG 与私有图块本体不入库。

用法：
  python3 scripts/gen_library_bench.py
  python3 scripts/gen_library_bench.py --input /tmp/library-samples.json --bench-dir /tmp/bench-out
  python3 scripts/gen_library_bench.py --check
"""
from __future__ import annotations

import argparse
import copy
import importlib.util
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_BENCH = ROOT / "docs" / "bench" / "drawings"
DEFAULT_INPUT = DEFAULT_BENCH / "library-fixture.json"
SCHEMAS = ROOT / "docs" / "schemas"

CASE_AUDIT_ID = "case-018-library-block-audit"
CASE_REUSE_ID = "case-019-library-reuse-drawing"
GENERATED_FALLBACK = "2026-12-30T00:00:00+08:00"
VALIDATION_COMMANDS = [
    "python3 scripts/validate_schemas.py",
    "python3 scripts/eval_drawings.py --validate-only",
    "python3 scripts/eval_drawings.py --self-test",
    "python3 scripts/gen_library_bench.py --check",
    "python3 scripts/test_gen_library_bench.py",
]
UNVERIFIED_SCOPE = [
    "基准样本来自脱敏/合成导出，未在真机 CAD 中对每张真实图纸重新抽取事实",
    "在线图库检索与标准节点推荐按导出快照固化，离线生成不访问在线图库服务",
    "私有 DWG 与私有图块本体不入库，本地失败样本仅通过 at-library:ai-reuse-feedback 留存在本机",
    "评测仅作机器契约自检，不替代专业工程师对图库符号/标准节点的复核",
]
CASE_IDS = [CASE_AUDIT_ID, CASE_REUSE_ID]
PRIVATE_KEYS = {
    "file", "path", "root", "fullpath", "full_path", "source_file",
    "project", "customer", "abs_path", "dwg", "dwg_path",
}
PUBLIC_SOURCES = {"library", "online", "std-details"}


def _load_validator():
    path = Path(__file__).resolve().parent / "validate_schemas.py"
    spec = importlib.util.spec_from_file_location("validate_schemas", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.validate


validate = _load_validator()


def load_json(path: Path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


def load_schema(name: str):
    return load_json(SCHEMAS / f"{name}.schema.json")


def schema_errors(data, schema_name: str):
    return validate(data, load_schema(schema_name), "$")


def read_std_version() -> str:
    """读取 std-details 标准节点目录版本（没有则回退 0.1.0）。"""
    p = ROOT / "std-details" / "std-catalog.lsp"
    try:
        head = p.read_text(encoding="utf-8")[:2000]
        m = re.search(r'\*std-version\*\s+"([^"]+)"', head)
        if m:
            return m.group(1)
    except OSError:
        pass
    return "0.1.0"


def _norm_candidates(item):
    out = []
    seen = set()
    for c in item.get("candidates") or []:
        if isinstance(c, dict):
            src = str(c.get("source") or "library")
            cid = c.get("id") or c.get("name")
            name = c.get("name") or cid
            score = c.get("score")
        else:
            src, cid, name, score = "library", str(c), str(c), 0.5
        if not cid:
            continue
        key = (src.lower(), str(cid).lower())
        if key in seen:
            continue
        seen.add(key)
        rec = {"source": src, "id": str(cid), "name": str(name or cid)}
        if isinstance(score, (int, float)):
            rec["score"] = float(score)
        out.append(rec)
    return out


def _samples_from_audit(audit: dict, reuse: dict | None = None) -> dict:
    items = audit.get("items") if isinstance(audit, dict) else None
    if not isinstance(items, list):
        raise ValueError("输入缺少 audit.items / samples，无法生成图库基准")
    samples = []
    lib_refs = std_refs = unk_refs = with_rec = failed = 0
    for it in items:
        if not isinstance(it, dict):
            continue
        name = str(it.get("name") or it.get("block") or "")
        if not name:
            continue
        status = it.get("status") or "unknown"
        count = int(it.get("count") or 0)
        suggestions = [str(x) for x in (it.get("suggestions") or []) if x]
        cands = _norm_candidates(it)
        if not cands and suggestions:
            cands = [{"source": "library", "id": s, "name": s, "score": 0.5} for s in suggestions]
        fallback = None
        if status == "library":
            lib_refs += count
        elif status == "standard-candidate":
            std_refs += count
        else:
            status = "unknown"
            unk_refs += count
            if cands or suggestions:
                with_rec += 1
                fallback = "library_miss"
            else:
                failed += 1
                fallback = "no_candidate"
        src = "std-details" if status == "standard-candidate" else (
            "library" if status == "library" else None)
        samples.append({
            "block": name,
            "count": count,
            "status": status,
            "source": src,
            "id": it.get("id"),
            "std_node": it.get("std_node") or it.get("std_id"),
            "suggestions": suggestions,
            "candidates": cands,
            "fallback_reason": fallback,
        })
    total = sum(s["count"] for s in samples)
    unique = len(samples)
    if not isinstance(reuse, dict) or reuse.get("schema") != "atlisp.library-reuse.v1":
        reusable = sum(s["count"] for s in samples
                       if s["status"] != "unknown" or s["candidates"])
        reuse = {
            "schema": "atlisp.library-reuse.v1",
            "total": total,
            "unique": unique,
            "reusable": reusable,
            "unknown": total - reusable,
            "reuse_rate": round(reusable / total, 4) if total else 0.0,
            "items": [{"name": s["block"], "count": s["count"],
                       "reusable": bool(s["status"] != "unknown" or s["candidates"]),
                       "std_node": s["std_node"]} for s in samples],
        }
    return {
        "schema": "atlisp.library-samples.v1",
        "summary": {
            "total": total if total else int(audit.get("total") or 0),
            "unique": unique if unique else int(audit.get("unique") or 0),
            "library": lib_refs,
            "standard_candidate": std_refs,
            "unknown": unk_refs,
            "with_recommendation": with_rec,
            "failed": failed,
            "reuse_rate": float(reuse.get("reuse_rate", 0.0)),
        },
        "samples": samples,
        "reuse": reuse,
    }


def normalize_input(raw: dict) -> dict:
    """把 ai-library-samples / ai-library-audit-export / ai-audit-json 归一化为样本清单。"""
    if not isinstance(raw, dict):
        raise ValueError("输入必须是 JSON 对象")
    schema = raw.get("schema")
    if schema == "atlisp.library-samples.v1":
        data = copy.deepcopy(raw)
        # 补齐可能来自旧导出缺少的 summary 统计，保留已有字段。
        samples = data.get("samples")
        if not isinstance(samples, list):
            raise ValueError("library-samples 缺少 samples 数组")
        for s in samples:
            s["candidates"] = _norm_candidates(s)
            if s.get("status") == "unknown" and not s.get("fallback_reason"):
                s["fallback_reason"] = ("library_miss" if (s["candidates"] or s.get("suggestions")) else "no_candidate")
        data.setdefault("summary", {})
        return data
    if schema == "atlisp.library-audit.v1":
        return _samples_from_audit(raw.get("audit") or {}, raw.get("reuse"))
    if schema == "atlisp.library-reuse.v1":
        raise ValueError("仅复用报告不含块明细，请使用 ai-library-samples-export 或 ai-library-audit-export")
    if isinstance(raw.get("items"), list):
        return _samples_from_audit(raw, raw.get("reuse"))
    raise ValueError(f"不支持的图库导出格式: schema={schema!r}")


def _is_abs_path(s: str) -> bool:
    return bool(re.match(r"^(?:[A-Za-z]:[\\/]|\\\\|/home/|/tmp/|/var/|~/|/Users/)", s))


def _strip_private(obj):
    if isinstance(obj, dict):
        out = {}
        for k, v in obj.items():
            if str(k).lower() in PRIVATE_KEYS:
                continue
            out[k] = _strip_private(v)
        return out
    if isinstance(obj, list):
        return [_strip_private(x) for x in obj]
    if isinstance(obj, str) and _is_abs_path(obj):
        return "<redacted-path>"
    return obj


def sanitize_dataset(data: dict) -> dict:
    """生成可入公开仓库的脱敏样本清单：私有块名/本地候选/路径全部替换。"""
    d = copy.deepcopy(data)
    samples = d.get("samples") or []
    unknown_names = []
    public_names = set()
    for s in samples:
        name = str(s.get("block") or "")
        if s.get("status") == "unknown":
            if name and name not in unknown_names:
                unknown_names.append(name)
        else:
            public_names.add(name)
    name_map = {name: f"未知块-{i:02d}" for i, name in enumerate(unknown_names, 1)}
    extra_counter = [len(unknown_names) + 1]

    def map_name(name):
        if name in name_map:
            return name_map[name]
        if name in public_names or not name:
            return name
        # reuse.items 等位置出现的未登记私有块名
        name_map[name] = f"未知块-{extra_counter[0]:02d}"
        extra_counter[0] += 1
        return name_map[name]

    local_cand_map = {}

    def sanitize_candidate(c, idx):
        src = str(c.get("source") or "")
        if src.lower() in PUBLIC_SOURCES:
            cid = str(c.get("id") or "")
            name = str(c.get("name") or cid)
        else:
            orig = f"{src}|{c.get('id') or c.get('name') or ''}"
            if orig not in local_cand_map:
                local_cand_map[orig] = f"本地候选-{len(local_cand_map) + 1:02d}"
            cid = local_cand_map[orig]
            name = local_cand_map[orig]
        rec = {"source": src or "unknown", "id": cid, "name": name}
        if isinstance(c.get("score"), (int, float)):
            rec["score"] = float(c["score"])
        return rec

    out_samples = []
    for s in samples:
        s2 = _strip_private(s)
        s2["block"] = map_name(str(s.get("block") or ""))
        cands = []
        for i, c in enumerate(s.get("candidates") or []):
            if isinstance(c, dict):
                cands.append(sanitize_candidate(c, i))
        s2["candidates"] = cands
        sugg = []
        for x in s.get("suggestions") or []:
            xs = str(x)
            if _is_abs_path(xs):
                xs = "<redacted-path>"
            sugg.append(xs)
        s2["suggestions"] = sugg
        out_samples.append(s2)

    reuse = _strip_private(d.get("reuse") or {})
    if isinstance(reuse.get("items"), list):
        items = []
        for it in reuse["items"]:
            if not isinstance(it, dict):
                continue
            it2 = dict(it)
            if it2.get("name"):
                it2["name"] = map_name(str(it2["name"]))
            items.append(it2)
        reuse["items"] = items

    summary = d.get("summary") or {}
    out = {
        "schema": "atlisp.library-samples.v1",
        "generated": d.get("generated") or GENERATED_FALLBACK,
        "source": {
            "drawing": "sanitized-library-sample.dwg",
            "privacy": {
                "sanitized": True,
                "contains_private_blocks": False,
                "unknown_names_pseudonymized": True,
                "local_candidates_redacted": True,
            },
        },
        "summary": summary,
        "samples": out_samples,
        "reuse": reuse,
    }
    return out


def _library_ref(sample: dict) -> str | None:
    if sample.get("status") == "standard-candidate":
        return sample.get("std_node")
    if sample.get("status") == "library":
        return sample.get("id")
    for c in sample.get("candidates") or []:
        if isinstance(c, dict) and c.get("id"):
            return str(c["id"])
    return None


def build_facts(dataset: dict) -> dict:
    samples = dataset.get("samples") or []
    blocks = []
    entities = []
    for i, s in enumerate(samples, 1):
        lib_info = {
            "status": s.get("status"),
            "source": s.get("source"),
            "id": s.get("id"),
            "std_node": s.get("std_node"),
            "suggestions": s.get("suggestions") or [],
            "candidates": s.get("candidates") or [],
            "fallback_reason": s.get("fallback_reason"),
        }
        blocks.append({
            "name": s.get("block"),
            "count": int(s.get("count") or 0),
            "layer": "LIB-BLOCK",
            "has_attributes": False,
            "library": lib_info,
        })
        for j in range(int(s.get("count") or 0)):
            entities.append({
                "type": "INSERT",
                "handle": f"L{i:02d}{j + 1}",
                "layer": "LIB-BLOCK",
                "block": s.get("block"),
            })
    generated = dataset.get("generated") or GENERATED_FALLBACK
    embedded_lib = {
        "schema": "atlisp.library-samples.v1",
        "generated": generated,
        "source": dataset.get("source"),
        "summary": dataset.get("summary"),
        "samples": samples,
        "reuse": dataset.get("reuse"),
    }
    return {
        "schema": "atlisp.drawing-facts.v1",
        "generated": generated,
        "source": {
            "drawing": "synthetic-library-sample.dwg",
            "path": None,
            "units": "mm",
            "scale": None,
            "cad_platform": None,
            "cad_version": None,
            "extractor": "at-library",
            "extractor_version": "0.2.2",
            "privacy": {"sanitized": True, "synthetic": True},
        },
        "summary": {
            "entity_count": len(entities),
            "layer_count": 2,
            "block_count": len(blocks),
            "frame_count": 0,
            "text_count": 1,
            "dimension_count": 0,
            "table_count": 0,
            "room_count": 0,
            "door_count": 0,
            "window_count": 0,
            "issue_count": 0,
        },
        "frames": [],
        "layers": [
            {"name": "LIB-BLOCK", "color": 7, "linetype": "Continuous", "frozen": False, "off": False, "count": len(entities)},
            {"name": "LIB-ANNO", "color": 2, "linetype": "Continuous", "frozen": False, "off": False, "count": 1},
        ],
        "entities": entities,
        "blocks": blocks,
        "texts": [
            {"handle": "T001", "layer": "LIB-ANNO", "type": "TEXT",
             "content": "图库样本基准（脱敏）", "x": 0, "y": 0, "height": 3.5}
        ],
        "tables": [],
        "dimensions": [],
        "rooms": [],
        "doors": [],
        "windows": [],
        "issues": [],
        "library": embedded_lib,
        "provenance": {
            "note": "由 gen_library_bench.py 从 at-library 图库样本导出生成；私有块名已脱敏。",
            "pipeline": "gen_library_bench.py",
            "source_export": "at-library:ai-library-samples-export",
        },
    }


def build_design_spec(dataset: dict) -> dict:
    samples = dataset.get("samples") or []
    generated = dataset.get("generated") or GENERATED_FALLBACK
    std_ver = read_std_version()
    elements = []
    for i, s in enumerate(samples, 1):
        eid = f"lib-{i}"
        status = s.get("status")
        if status == "library":
            elements.append({
                "id": eid, "type": "library", "layer": "LIB-BLOCK",
                "library_ref": s.get("id"), "ref": s.get("id"),
                "library_source": "online", "library_version": "online-index",
                "params": {"source_block": s.get("block"), "count": s.get("count")},
            })
        elif status == "standard-candidate":
            elements.append({
                "id": eid, "type": "standard_node", "layer": "LIB-BLOCK",
                "library_ref": s.get("std_node"), "ref": s.get("std_node"),
                "library_source": "std-details", "library_version": f"std-details:{std_ver}",
                "params": {"source_block": s.get("block"), "count": s.get("count")},
            })
        else:
            cand = _library_ref(s)
            if cand:
                src = "library"
                for c in s.get("candidates") or []:
                    if isinstance(c, dict) and str(c.get("id")) == str(cand):
                        src = c.get("source") or "library"
                        break
                elements.append({
                    "id": eid, "type": "library", "layer": "LIB-BLOCK",
                    "library_ref": cand, "ref": cand,
                    "library_source": src, "library_version": "suggested-candidate",
                    "fallback_reason": s.get("fallback_reason") or "library_miss",
                    "params": {"source_block": s.get("block"), "suggestion": cand},
                })
            else:
                elements.append({
                    "id": eid, "type": "custom_symbol", "layer": "LIB-BLOCK",
                    "library_ref": None, "fallback_reason": s.get("fallback_reason") or "no_candidate",
                    "params": {"source_block": s.get("block"), "action": "self_draw_and_review"},
                })
    return {
        "schema": "atlisp.design-spec.v1",
        "generated": generated,
        "intent": "优先复用图库符号与标准节点绘制图库样本示意平面；未入库自定义块明确记录降级原因后才允许自绘。",
        "mode": "create",
        "discipline": "arch",
        "units": "mm",
        "scale": "1:100",
        "sheet": {
            "size": "A3",
            "orientation": "landscape",
            "titleblock": {"图名": "图库复用案例", "比例": "1:100"},
            "layer_map": {"library": "LIB-BLOCK", "annotation": "LIB-ANNO"},
        },
        "coordinate_system": {"origin": [0, 0], "rotation": 0},
        "layers": [
            {"name": "LIB-BLOCK", "color": 7, "linetype": "Continuous", "category": "library"},
            {"name": "LIB-ANNO", "color": 2, "linetype": "Continuous", "category": "annotation"},
        ],
        "elements": elements,
        "checks": [
            {"id": "k1", "kind": "entity_count", "params": {"layer": "LIB-BLOCK", "type": "INSERT", "min": 1}, "required": True},
            {"id": "k2", "kind": "library_ref_required", "params": {"allow_fallback_reason": ["library_miss", "no_candidate"]}, "required": True},
        ],
        "provenance": {
            "generated_by": "scripts/gen_library_bench.py",
            "prompt_version": "library-reuse-bench-v1",
            "source_request": "图库样本与复用反馈接入识图/绘图基准（脱敏合成）",
        },
    }


def build_cases(dataset: dict):
    facts = build_facts(dataset)
    spec = build_design_spec(dataset)
    thresholds = {
        "summary_exact": True,
        "layers_recall": 1.0,
        "texts_recall": 1.0,
        "library_block_recall": 1.0,
        "library_block_precision": 1.0,
        "unknown_recommend_recall": 1.0,
        "unknown_recommend_precision": 1.0,
        "library_reuse_rate_match": 1.0,
    }
    case_audit = {
        "id": CASE_AUDIT_ID,
        "name": "图库：块识别与未入库块建议（脱敏样本）",
        "discipline": "arch",
        "description": "从 at-library 图库样本导出生成：识别图库符号/标准节点候选/未入库块，并评测未入库块的图库/标准节点建议召回与精度。",
        "drawing": "input.dwg（脱敏合成样本，不入库）",
        "expected_facts": "expected.facts.json",
        "library_samples": "../../library-samples.json",
        "thresholds": thresholds,
        "notes": [
            "样本由 scripts/gen_library_bench.py 从 ai-library-samples-export 脱敏生成",
            "未入库块名已替换为「未知块-NN」，私有图块与本地路径不入库",
            "仅用于机器自检，不替代专业工程师复核",
        ],
    }
    case_reuse = {
        "id": CASE_REUSE_ID,
        "name": "图库：优先复用图库符号的绘图 Spec（脱敏样本）",
        "discipline": "arch",
        "description": "图库优先绘图复用案例：图库/标准节点元素携带 library_ref、来源与版本；图库未命中时携带 fallback_reason 才降级自绘。",
        "drawing": "input.dwg（脱敏合成样本，不入库）",
        "expected_facts": "expected.facts.json",
        "design_spec": "design-spec.json",
        "library_samples": "../../library-samples.json",
        "thresholds": thresholds,
        "notes": [
            "design-spec.json 通过 atlisp.design-spec.v1 契约校验",
            "library_ref 优先复用在线图库/标准节点；未命中记录 fallback_reason",
        ],
    }
    manifest_entries = [
        {
            "id": CASE_AUDIT_ID,
            "path": f"cases/{CASE_AUDIT_ID}",
            "name": case_audit["name"],
            "discipline": "arch",
            "fixture_kind": "synthetic_library_sample",
        },
        {
            "id": CASE_REUSE_ID,
            "path": f"cases/{CASE_REUSE_ID}",
            "name": case_reuse["name"],
            "discipline": "arch",
            "fixture_kind": "synthetic_library_sample",
        },
    ]
    return facts, spec, case_audit, case_reuse, manifest_entries


def merge_manifest(existing: dict, entries: list[dict]) -> dict:
    out = copy.deepcopy(existing) if isinstance(existing, dict) else {}
    cases = [c for c in (out.get("cases") or [])
             if isinstance(c, dict) and c.get("id") not in CASE_IDS]
    cases.extend(entries)
    out["version"] = out.get("version", 1)
    out.setdefault("description", "@lisp AI 识图/绘图基准集清单")
    out["cases"] = cases
    return out


def json_text(obj) -> str:
    return json.dumps(obj, ensure_ascii=False, indent=2) + "\n"


def generate(input_path: Path, bench_dir: Path) -> tuple[dict, dict]:
    raw = load_json(input_path)
    data = normalize_input(raw)
    sanitized = sanitize_dataset(data)
    raw_errors = schema_errors(raw, "atlisp.library-samples.v1") if raw.get("schema") == "atlisp.library-samples.v1" else []
    if raw_errors:
        raise ValueError("输入 library-samples 契约校验失败: " + "; ".join(raw_errors[:5]))
    # 计算脱敏后的派生统计需与样本一致（保留原始统计，脱敏不改变数量）
    generated = sanitized.get("generated") or GENERATED_FALLBACK
    sanitized["schema"] = "atlisp.library-samples.v1"
    sanitized["cases"] = [{"id": cid, "path": f"cases/{cid}"} for cid in CASE_IDS]
    facts, spec, case_audit, case_reuse, manifest_entries = build_cases(sanitized)

    rel_input = str(input_path)
    try:
        rel_input = input_path.resolve().relative_to(ROOT).as_posix()
    except ValueError:
        rel_input = input_path.name
    report = {
        "generated": generated,
        "mode": "library-bench-generation",
        "input": rel_input,
        "stats": sanitized.get("summary", {}),
        "reuse": {
            k: sanitized.get("reuse", {}).get(k)
            for k in ("total", "unique", "reusable", "unknown", "reuse_rate")
        },
        "cases": CASE_IDS,
        "outputs": [
            "library-samples.json",
            "library-bench-report.json",
            f"cases/{CASE_AUDIT_ID}/case.json",
            f"cases/{CASE_AUDIT_ID}/expected.facts.json",
            f"cases/{CASE_REUSE_ID}/case.json",
            f"cases/{CASE_REUSE_ID}/expected.facts.json",
            f"cases/{CASE_REUSE_ID}/design-spec.json",
            "manifest.json",
        ],
        "validation_commands": VALIDATION_COMMANDS,
        "unverified_scope": UNVERIFIED_SCOPE,
    }
    files = {
        "library-samples.json": json_text(sanitized),
        "library-bench-report.json": json_text(report),
        f"cases/{CASE_AUDIT_ID}/case.json": json_text(case_audit),
        f"cases/{CASE_AUDIT_ID}/expected.facts.json": json_text(facts),
        f"cases/{CASE_REUSE_ID}/case.json": json_text(case_reuse),
        f"cases/{CASE_REUSE_ID}/expected.facts.json": json_text(facts),
        f"cases/{CASE_REUSE_ID}/design-spec.json": json_text(build_design_spec(sanitized)),
    }
    manifest_path = bench_dir / "manifest.json"
    existing_manifest = load_json(manifest_path) if manifest_path.exists() else {}
    manifest = merge_manifest(existing_manifest, manifest_entries)
    files["manifest.json"] = json_text(manifest)
    return files, {"samples": sanitized, "report": report}


def write_files(bench_dir: Path, files: dict) -> None:
    for rel, content in files.items():
        p = bench_dir / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(content, encoding="utf-8")


def check_files(bench_dir: Path, files: dict) -> list[str]:
    diffs = []
    for rel, content in sorted(files.items()):
        p = bench_dir / rel
        if not p.exists():
            diffs.append(f"missing: {rel}")
            continue
        existing = p.read_text(encoding="utf-8")
        if existing != content:
            diffs.append(f"differs: {rel}")
    return diffs


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description="Generate library benchmark samples/cases from at-library exports")
    ap.add_argument("--input", default=str(DEFAULT_INPUT), help="图库样本导出 JSON")
    ap.add_argument("--bench-dir", default=str(DEFAULT_BENCH), help="基准目录（默认 docs/bench/drawings）")
    ap.add_argument("--check", action="store_true", help="只校验生成物是否为最新（不写文件）")
    ap.add_argument("--json", action="store_true", help="stdout 输出生成摘要 JSON")
    args = ap.parse_args(argv)

    input_path = Path(args.input)
    bench_dir = Path(args.bench_dir)
    try:
        files, ctx = generate(input_path, bench_dir)
    except Exception as e:
        print(f"FAIL: {e}", file=sys.stderr)
        return 1

    if args.check:
        diffs = check_files(bench_dir, files)
        if diffs:
            print("FAIL: 图库基准生成物不是最新:", file=sys.stderr)
            for d in diffs:
                print(" -", d, file=sys.stderr)
            return 1
        print(f"OK: library benchmark outputs up to date ({len(files)} files)")
        return 0

    write_files(bench_dir, files)
    if args.json:
        print(json.dumps(ctx["report"], ensure_ascii=False, indent=2))
    else:
        st = ctx["samples"].get("summary", {})
        print(f"OK: generated {len(files)} files in {bench_dir}")
        print(f"     samples={len(ctx['samples'].get('samples', []))} "
              f"library={st.get('library')} standard={st.get('standard_candidate')} "
              f"unknown={st.get('unknown')} failed={st.get('failed')} reuse_rate={st.get('reuse_rate')}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
