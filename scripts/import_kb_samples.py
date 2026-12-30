#!/usr/bin/env python3
"""从 atlisp-dwg-kb 的提取结果/知识图谱生成本地识图与绘图样本集。

输入：
  - atlisp-dwg-kb extract 生成的每图 JSON（含 layers/texts/dimensions/title_block/entity_stats…）
  - 可选 graph/knowledge.json（提供 discipline / drawing type，加速大语料筛图）

输出（默认写到外部本机目录，不污染 packages 仓库）：
  <out-dir>/manifest.json
  <out-dir>/cases/<case-id>/case.json
  <out-dir>/cases/<case-id>/expected.facts.json   # 映射为 atlisp.drawing-facts.v1

重要：真实 DWG 及提取内容可能含客户/项目隐私，生成目录是**本机私有基准**，默认不入库。
公开仓库只提交本脚本、说明和脱敏后的统计，不提交源 DWG 路径、图纸文字或图签原文。

用法：
  python3 scripts/import_kb_samples.py \
    --graph /var/lib/atlisp-dwg-kb/graph/knowledge.json \
    --extract-dir /var/lib/atlisp-dwg-kb/dwg-extract \
    --extract-dir /var/lib/atlisp-dwg-kb/design-history/dwg-extract \
    --out-dir /var/lib/atlisp-dwg-kb/bench-samples \
    --max-samples 60 --per-discipline 8

  python3 scripts/import_kb_samples.py --extract-dir /path/to/dwg-extract \
    --out-dir /tmp/kb-samples --max-samples 10

随后可用统一评测器跑私有基准：
  python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples --validate-only
  python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples --self-test
  python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples --pred-dir /tmp/facts-out
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import math
import os
import re
import shutil
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path, PurePosixPath

DISCIPLINE_CODE = {
    "Architecture": "arch",
    "ArchitecturalDrawing": "arch",
    "Structure": "struct",
    "StructuralDrawing": "struct",
    "Electrical": "elec",
    "ElectricalDrawing": "elec",
    "HVAC": "hvac",
    "HVACDrawing": "hvac",
    "Plumbing": "plumb",
    "Mechanical": "mech",
    "MechanicalDrawing": "mech",
    "Process": "process",
    "ProcessDrawing": "process",
    "DetailDrawing": "detail",
    "GeneralDrawing": "general",
}

DISCIPLINE_ORDER = ["arch", "struct", "elec", "hvac", "plumb", "mech", "process", "detail", "general"]

# KB 提取 JSON 的标题栏 canonical 字段 -> drawing-facts/mcp 归一化字段
TITLEBLOCK_MAP = {
    "drawing_title": "title",
    "drawing_no": "number",
    "scale": "scale",
    "date": "date",
    "designer": "designer",
    "drafter": "designer",
    "checker": "checker",
    "project_name": "project",
}

# 无图谱时的保守专业判定（与 atlisp-dwg-kb/config.py 的关键词方向一致）
NAME_HINTS = [
    ("process", ("pid", "p&id", "工艺", "流程", "管道及仪表", "设备位号", "反应器", "换热器")),
    ("mech", ("机械", "公差", "粗糙度", "配合", "齿轮", "轴承", "键槽", "形位", "零件", "装配")),
    ("hvac", ("暖通", "暖施", "空调", "通风", "采暖", "地暖", "风管", "duct")),
    ("elec", ("电气", "电施", "强电", "弱电", "照明", "配电", "电缆", "灯具", "light", "elec")),
    ("plumb", ("给排水", "给水", "排水", "消防", "喷淋", "plumb", "water", "drain")),
    ("struct", ("结构", "结施", "基础", "配筋", "框架", "struct", "beam", "rebar")),
    ("general", ("总图", "总平面", "竖向", "定位", "site")),
    ("arch", ("建筑", "建施", "平面", "立面", "剖面", "门窗", "房间", "arch")),
]
# 图层名用更明确的英文/专业词，避免“轴/柱/梁/电”这类单字误判
LAYER_HINTS = [
    ("process", ("pid", "p&id", "process", "工艺", "流程", "设备位号", "reactor")),
    ("mech", ("mech", "机械", "公差", "粗糙度", "配合", "齿轮", "轴承", "键槽", "形位")),
    ("hvac", ("duct", "hvac", "暖通", "空调", "通风", "采暖", "地暖", "风管")),
    ("elec", ("elec", "light", "power", "cable", "照明", "配电", "强电", "弱电")),
    ("plumb", ("plumb", "water", "drain", "给排水", "给水", "排水", "喷淋")),
    ("struct", ("beam", "slab", "foundation", "rebar", "concrete", "steel", "struct", "结构", "配筋", "基础")),
    ("general", ("site", "总图", "总平面", "竖向", "定位")),
    ("arch", ("wall", "column", "window", "door", "stair", "axis", "floor", "roof", "建筑", "门窗", "房间")),
]

GRID_LABEL_RE = re.compile(r"^[A-Za-z0-9]{1,4}(?:[/-][A-Za-z0-9]{1,4}){0,2}$")
AXIS_LAYER_RE = re.compile(r"(axis|grid|轴|分格)", re.I)
DEFAULT_EXCLUDE_RE = (
    r"(?i)(/standard/blocks/|/blocks/|/block/|/pkpm-models/|analyse_post|"
    r"/(?:^|/)图框[-_]|图签最新|通用图册|设计总说明|绿建得分|换人|"
    r"/标准模板/.*图集|_recover(?:\.dwg)?$)"
)
STRONG_TYPE_DISCIPLINE = {
    "HVACDrawing": "hvac",
    "ElectricalDrawing": "elec",
    "StructuralDrawing": "struct",
    "MechanicalDrawing": "mech",
    "ProcessDrawing": "process",
    "DetailDrawing": "detail",
    "GeneralDrawing": "general",
}
STRONG_DISCIPLINE = {
    "HVAC": "hvac",
    "Electrical": "elec",
    "Structure": "struct",
    "Plumbing": "plumb",
    "Mechanical": "mech",
    "Process": "process",
}


def normalize_stem(source_file: str) -> str:
    stem = Path(str(source_file).replace("\\", "/")).stem.lower()
    stem = re.sub(r"_t\d+", "", stem)
    stem = re.sub(r"\(\d+\)$", "", stem)
    stem = re.sub(r"[-_ ]?(?:副本|最终版|终版|最新|recover|bak)$", "", stem)
    stem = re.sub(r"\s+", " ", stem).strip()
    return stem or "unnamed"


def sha1_text(text: str) -> str:
    return hashlib.sha1(text.encode("utf-8", "replace")).hexdigest()


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for block in iter(lambda: fh.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def atomic_write_json(path: Path, data) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(f".{path.name}.{os.getpid()}.tmp")
    tmp.write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    tmp.replace(path)


def read_json(path: Path):
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except Exception:
        return None


def clean_num(v):
    if isinstance(v, bool) or not isinstance(v, (int, float)):
        return None
    f = float(v)
    return round(f, 4) if math.isfinite(f) else None


def infer_discipline_from_meta(meta: dict, source_file: str) -> str:
    """保守判定专业：先看文件名，再看图层名，不用正文自由文本（噪声太大）。"""
    stem = Path(str(source_file or "").replace("\\", "/")).stem.lower()
    for code, words in NAME_HINTS:
        if any(w.lower() in stem for w in words):
            return code
    layers = meta.get("layers") or []
    layer_blob = " ".join(
        str(x.get("name", "")) for x in layers if isinstance(x, dict)
    ).lower()
    for code, words in LAYER_HINTS:
        if any(w.lower() in layer_blob for w in words):
            return code
    return "arch"


def build_extract_index(extract_dirs: list[Path]) -> dict[str, list[Path]]:
    """按提取目录相对路径（不含 .json）建索引，支持用源路径后缀匹配。"""
    index: dict[str, list[Path]] = defaultdict(list)
    for root in extract_dirs:
        if not root.is_dir():
            continue
        for p in root.rglob("*.json"):
            if not p.is_file() or p.name.startswith(".") or p.name == "summary.json":
                continue
            if p.name.endswith(".verify.json"):
                continue
            rel = p.relative_to(root).with_suffix("").as_posix()
            index[rel].append(p)
    return index


def resolve_extract_path(source_file: str, index: dict[str, list[Path]]) -> Path | None:
    """用源路径的最长后缀匹配提取 JSON（兼容不同根目录前缀）。"""
    norm = str(source_file or "").replace("\\", "/")
    if not norm:
        return None
    parts = list(PurePosixPath(norm).with_suffix("").parts)
    for i in range(len(parts)):
        key = "/".join(parts[i:])
        hits = index.get(key)
        if not hits:
            continue
        # 仅一个候选直接返回；多个候选按长度/路径稳定取第一个，后续读取时再校验 source_file
        return sorted(hits, key=lambda p: (len(str(p)), str(p)))[0]
    return None


def analyze_meta(meta: dict, source_file: str, extract_path: Path, graph_node: dict | None,
                 args) -> dict | None:
    if not isinstance(meta, dict):
        return None
    if meta.get("producer") not in (None, "ezdxf-vector"):
        return None
    entity_stats = meta.get("entity_stats") or {}
    if not isinstance(entity_stats, dict):
        entity_stats = {}
    entities = sum(v for v in entity_stats.values() if isinstance(v, int) and v > 0)
    layers = meta.get("layers") or []
    blocks = meta.get("blocks") or []
    text_items = meta.get("text_items") or []
    texts_raw = meta.get("texts") or []
    text_count = len(text_items) if text_items else len(texts_raw)
    dimensions = meta.get("dimensions") or []
    title_block = meta.get("title_block") or {}
    diagnostics = meta.get("diagnostics") or {}
    risk = str(diagnostics.get("risk") or "low").lower()
    if risk == "high" and not args.include_high_risk:
        return None
    if risk == "medium" and args.low_risk_only:
        return None
    if entities < args.min_entities:
        return None
    if args.max_entities and entities > args.max_entities:
        return None
    if text_count > args.max_texts:
        return None
    if not layers:
        return None
    if not isinstance(title_block, dict):
        title_block = {}

    disc = ""
    if graph_node:
        node_type = str(graph_node.get("type") or "")
        node_disc_raw = str(graph_node.get("discipline") or "")
        if node_type in STRONG_TYPE_DISCIPLINE:
            disc = STRONG_TYPE_DISCIPLINE[node_type]
        elif node_disc_raw in STRONG_DISCIPLINE:
            disc = STRONG_DISCIPLINE[node_disc_raw]
        else:
            disc = infer_discipline_from_meta(meta, source_file)
    else:
        disc = infer_discipline_from_meta(meta, source_file)
    if not disc:
        disc = "arch"

    tags = []
    if title_block:
        tags.append("titleblock")
    if dimensions:
        tags.append("dimensions")
    if text_count:
        tags.append("texts")
    if blocks:
        tags.append("blocks")
    if meta.get("callout_count"):
        tags.append("callouts")
    if meta.get("connection_count"):
        tags.append("connections")
    if risk == "medium":
        tags.append("risk-medium")
    elif risk == "high":
        tags.append("risk-high")
    if (meta.get("diagnostics") or {}).get("proxy_entities", 0) > 0:
        tags.append("proxy")

    score = 0.0
    if title_block:
        score += 35
    if dimensions:
        score += min(25, 5 + len(dimensions) / 2)
    score += min(20, len(layers))
    score += min(15, len(blocks))
    score += min(20, text_count / 5)
    if risk == "medium":
        score -= 8
    elif risk == "high":
        score -= 20
    if entities > 10000:
        score -= 5

    return {
        "source_file": str(source_file),
        "extract_json": str(extract_path),
        "discipline": disc,
        "type": str((graph_node or {}).get("type") or ""),
        "project_key": str(Path(str(source_file).replace("\\", "/")).parent.name or "root"),
        "stem_key": normalize_stem(source_file),
        "risk": risk,
        "tags": tags,
        "score": round(score, 3),
        "stats": {
            "entity_count": entities,
            "layer_count": len(layers),
            "block_count": len(blocks),
            "text_count": text_count,
            "dimension_count": len(dimensions),
            "has_title_block": bool(title_block),
            "risk": risk,
            "json_bytes": extract_path.stat().st_size,
        },
    }


def collect_candidates(args) -> tuple[list[dict], dict]:
    extract_dirs = [Path(p).resolve() for p in args.extract_dir]
    index = build_extract_index(extract_dirs)
    exclude_re = re.compile(args.exclude_regex) if args.exclude_regex else None
    candidates: list[dict] = []
    scanned = 0
    resolved = 0
    skipped = Counter()

    graph_nodes = []
    graph_path = Path(args.graph).resolve() if args.graph else None
    if graph_path and graph_path.is_file():
        graph = read_json(graph_path) or {}
        for n in graph.get("nodes") or []:
            if isinstance(n, dict) and str(n.get("type", "")).endswith("Drawing"):
                graph_nodes.append(n)

    if graph_nodes:
        total = len(graph_nodes)
        for n in graph_nodes:
            src = str(n.get("source_file") or "")
            if exclude_re and exclude_re.search(src.replace("\\", "/")):
                skipped["excluded_pattern"] += 1
                continue
            p = resolve_extract_path(src, index)
            if not p:
                skipped["no_extract_json"] += 1
                continue
            resolved += 1
            if p.stat().st_size > args.max_json_bytes:
                skipped["too_large_json"] += 1
                continue
            meta = read_json(p)
            if not isinstance(meta, dict):
                skipped["bad_json"] += 1
                continue
            if meta.get("source_file") and str(meta.get("source_file")) != src:
                # 后缀匹配到同名不同目录：以 JSON 内 source_file 为准并接受；图谱信息仍可参考
                pass
            scanned += 1
            cand = analyze_meta(meta, meta.get("source_file") or src, p, n, args)
            if cand:
                candidates.append(cand)
            else:
                skipped["filtered"] += 1
    else:
        total = 0
        for hits in index.values():
            for p in hits:
                total += 1
                if args.max_scan_files and total > args.max_scan_files:
                    break
                if exclude_re and exclude_re.search(str(p).replace("\\", "/")):
                    skipped["excluded_pattern"] += 1
                    continue
                if p.stat().st_size > args.max_json_bytes:
                    skipped["too_large_json"] += 1
                    continue
                meta = read_json(p)
                if not isinstance(meta, dict):
                    skipped["bad_json"] += 1
                    continue
                scanned += 1
                src = str(meta.get("source_file") or p.with_suffix(".dwg"))
                cand = analyze_meta(meta, src, p, None, args)
                if cand:
                    candidates.append(cand)
                else:
                    skipped["filtered"] += 1
            if args.max_scan_files and total > args.max_scan_files:
                break

    meta_info = {
        "graph": str(graph_path) if graph_path else None,
        "extract_dirs": [str(x) for x in extract_dirs],
        "total_drawings": total,
        "resolved_extract_json": resolved,
        "scanned": scanned,
        "eligible": len(candidates),
        "skipped": dict(skipped),
    }
    return candidates, meta_info


def select_candidates(candidates: list[dict], args) -> list[dict]:
    groups: dict[str, list[dict]] = defaultdict(list)
    for c in candidates:
        groups[c["discipline"]].append(c)
    order = DISCIPLINE_ORDER + sorted(k for k in groups if k not in DISCIPLINE_ORDER)
    per_disc: dict[str, list[dict]] = {}
    for disc in order:
        pool = sorted(groups.get(disc, []), key=lambda x: (-x["score"], x["source_file"]))
        picked, projects, stems = [], Counter(), Counter()
        for c in pool:
            if len(picked) >= args.per_discipline:
                break
            if args.max_per_project and projects[c["project_key"]] >= args.max_per_project:
                continue
            if args.max_per_stem and stems[c.get("stem_key") or normalize_stem(c["source_file"])] >= args.max_per_stem:
                continue
            picked.append(c)
            projects[c["project_key"]] += 1
            stems[c.get("stem_key") or normalize_stem(c["source_file"])] += 1
        if picked:
            per_disc[disc] = picked

    selected: list[dict] = []
    cursors = {d: 0 for d in per_disc}
    while len(selected) < args.max_samples:
        progressed = False
        for disc in order:
            if disc not in per_disc:
                continue
            i = cursors[disc]
            if i < len(per_disc[disc]):
                selected.append(per_disc[disc][i])
                cursors[disc] = i + 1
                progressed = True
                if len(selected) >= args.max_samples:
                    break
        if not progressed:
            break
    return selected


def titleblock_to_facts(tb: dict) -> dict:
    out = {}
    for raw_key, val in tb.items():
        key = TITLEBLOCK_MAP.get(str(raw_key))
        if not key or key in out:
            continue
        text = str(val or "").strip()
        if text:
            out[key] = text[:300]
    return out


def scale_raw(meta: dict) -> str | None:
    s = meta.get("scale")
    if isinstance(s, dict):
        raw = s.get("raw")
        return str(raw) if raw else None
    if isinstance(s, str) and s.strip():
        return s.strip()
    return None


def kb_meta_to_facts(meta: dict, source_file: str, case_id: str) -> dict:
    entity_stats = meta.get("entity_stats") or {}
    if not isinstance(entity_stats, dict):
        entity_stats = {}
    entity_count = sum(v for v in entity_stats.values() if isinstance(v, int) and v > 0)
    layers_raw = meta.get("layers") or []
    blocks_raw = meta.get("blocks") or []
    block_refs = meta.get("block_refs") or []
    text_items = meta.get("text_items") or []
    texts_raw = meta.get("texts") or []
    dimensions_raw = meta.get("dimensions") or []
    title_block = meta.get("title_block") if isinstance(meta.get("title_block"), dict) else {}
    layer_text_stats = meta.get("layer_text_stats") if isinstance(meta.get("layer_text_stats"), dict) else {}
    extents = meta.get("extents") if isinstance(meta.get("extents"), dict) else {}
    layouts = [x for x in (meta.get("layouts") or []) if isinstance(x, str)]

    layers = []
    for item in layers_raw:
        if not isinstance(item, dict) or not item.get("name"):
            continue
        row = {"name": str(item["name"])}
        if item.get("color") is not None:
            row["color"] = item["color"] if isinstance(item["color"], (int, str)) else None
        if item.get("linetype"):
            row["linetype"] = str(item["linetype"])
        if "frozen" in item:
            row["frozen"] = bool(item["frozen"])
        if "on" in item:
            row["off"] = not bool(item["on"])
        if item.get("lineweight") is not None:
            try:
                row["lineweight"] = float(item["lineweight"])
            except (TypeError, ValueError):
                pass
        row["count"] = int(layer_text_stats.get(row["name"], 0) or 0)
        layers.append(row)

    ref_counts = Counter()
    for ref in block_refs:
        if isinstance(ref, dict) and ref.get("name"):
            ref_counts[str(ref["name"])] += 1
    blocks = []
    seen_blocks = set()
    for b in blocks_raw:
        if not isinstance(b, dict) or not b.get("name"):
            continue
        name = str(b["name"])
        if name in seen_blocks:
            continue
        seen_blocks.add(name)
        row = {"name": name, "count": int(ref_counts.get(name, 0))}
        if b.get("attributes"):
            row["has_attributes"] = True
            tags = [str(a.get("tag")) for a in b["attributes"] if isinstance(a, dict) and a.get("tag")]
            if tags:
                row["attrib_tags"] = tags[:20]
        blocks.append(row)
    for name, count in ref_counts.items():
        if name not in seen_blocks:
            blocks.append({"name": name, "count": int(count)})

    texts = []
    source_texts = text_items if text_items else [{"text": t} for t in texts_raw]
    for item in source_texts:
        if isinstance(item, dict):
            content = item.get("text")
            if content is None:
                content = item.get("content")
            if content is None:
                continue
            row = {"content": str(content)}
            if item.get("layer") is not None:
                row["layer"] = str(item["layer"])
            x, y = clean_num(item.get("x")), clean_num(item.get("y"))
            if x is not None:
                row["x"] = x
            if y is not None:
                row["y"] = y
        else:
            row = {"content": str(item)}
        texts.append(row)

    dimensions = []
    for d in dimensions_raw:
        if not isinstance(d, dict):
            continue
        row = {"type": str(d.get("type") or "DIMENSION")}
        if d.get("layer") is not None:
            row["layer"] = str(d["layer"])
        text = d.get("text")
        row["text"] = str(text) if text not in (None, "") else None
        measured = d.get("value")
        if measured is None:
            measured = d.get("value_mm")
        m = clean_num(measured)
        row["measured"] = m
        x, y = clean_num(d.get("x")), clean_num(d.get("y"))
        if x is not None:
            row["x"] = x
        if y is not None:
            row["y"] = y
        dimensions.append(row)

    frames = []
    tb = titleblock_to_facts(title_block)
    if tb:
        frame = {
            "name": "KB-TITLEBLOCK",
            "handle": "",
            "layout": next((x for x in layouts if x.lower() != "model"), layouts[0] if layouts else "Model"),
            "scale": scale_raw(meta),
            "titleblock": tb,
            "confidence": 1.0,
        }
        ext_min = extents.get("min")
        ext_max = extents.get("max")
        if (isinstance(ext_min, list) and isinstance(ext_max, list)
                and len(ext_min) >= 2 and len(ext_max) >= 2):
            try:
                frame["bbox"] = [float(ext_min[0]), float(ext_min[1]),
                                 float(ext_max[0]), float(ext_max[1])]
            except (TypeError, ValueError):
                pass
        frames.append(frame)

    grids = []
    seen_grids = set()
    for item in text_items:
        if not isinstance(item, dict):
            continue
        layer = str(item.get("layer") or "")
        label = str(item.get("text") or "").strip()
        if not AXIS_LAYER_RE.search(layer) or not label or not GRID_LABEL_RE.match(label):
            continue
        if label in seen_grids:
            continue
        seen_grids.add(label)
        grid = {"name": label, "layer": layer, "confidence": 0.6}
        if label.isdigit():
            grid["direction"] = "vertical"
            if clean_num(item.get("x")) is not None:
                grid["coordinate"] = clean_num(item.get("x"))
        elif label.isalpha():
            grid["direction"] = "horizontal"
            if clean_num(item.get("y")) is not None:
                grid["coordinate"] = clean_num(item.get("y"))
        grids.append(grid)

    table_count = int(entity_stats.get("ACAD_TABLE", 0) or 0) + int(entity_stats.get("TABLE", 0) or 0)
    schema_version = str(meta.get("schema_version") or "")
    return {
        "schema": "atlisp.drawing-facts.v1",
        "generated": dt.datetime.now().astimezone().isoformat(timespec="seconds"),
        "source": {
            "drawing": Path(str(source_file).replace("\\", "/")).name,
            "path": None,
            "units": str(meta.get("unit") or "unitless"),
            "scale": scale_raw(meta),
            "cad_platform": "ezdxf-vector",
            "cad_version": None,
            "extractor": "atlisp-dwg-kb:extract",
            "extractor_version": schema_version or "unknown",
            "privacy": {"absolute_path_omitted": True},
        },
        "summary": {
            "entity_count": entity_count,
            "layer_count": len(layers_raw),
            "block_count": len(blocks_raw),
            "frame_count": len(frames),
            "text_count": len(texts_raw) if texts_raw else len(text_items),
            "dimension_count": len(dimensions_raw),
            "table_count": table_count,
            "room_count": 0,
            "door_count": 0,
            "window_count": 0,
            "issue_count": 0,
        },
        "frames": frames,
        "layers": layers,
        "entities": [],
        "blocks": blocks,
        "texts": texts,
        "dimensions": dimensions,
        "tables": [],
        "rooms": [],
        "doors": [],
        "windows": [],
        "grids": grids,
        "issues": [],
        "provenance": {
            "pipeline": "atlisp-dwg-kb:extract(ezdxf-vector)->import_kb_samples->atlisp.drawing-facts.v1",
            "vision_used": False,
            "model": "",
            "extractor_version": schema_version or "unknown",
            "note": f"由 KB 提取结果映射的私有样本 {case_id}；期望事实为确定性元数据基线，非人工审查结论",
        },
    }


def build_case(cand: dict, meta: dict, args, index: int) -> tuple[dict, dict]:
    source_file = cand["source_file"]
    digest = sha1_text(source_file)[:8]
    cid = f"kb-{cand['discipline']}-{digest}"
    facts = kb_meta_to_facts(meta, source_file, cid)
    stem = Path(str(source_file).replace("\\", "/")).stem
    thresholds = {
        "summary_exact": False,
        "layers_recall": args.layers_threshold,
        "layers_precision": args.layers_threshold,
        "texts_recall": args.texts_threshold,
        "texts_precision": args.texts_threshold,
        "dimensions_recall": args.dimensions_threshold,
        "dimensions_precision": args.dimensions_threshold,
    }
    if facts.get("frames"):
        thresholds["titleblock_recall"] = args.titleblock_threshold
    case = {
        "id": cid,
        "name": f"KB样本：{cand['discipline']} · {stem}",
        "discipline": cand["discipline"],
        "fixture_kind": "kb_extract_derived",
        "description": "从 atlisp-dwg-kb 提取 JSON 映射生成的本地私有样本，用于识图事实基线/回归与绘图重建样本。期望事实来自 ezdxf-vector 确定性提取，非人工审查结论。",
        "drawing": facts["source"]["drawing"],
        "source_file": source_file,
        "extract_json": cand["extract_json"],
        "extract_sha256": sha256_file(Path(cand["extract_json"])),
        "source_meta": {
            "size": Path(source_file).stat().st_size if Path(source_file).is_file() else None,
            "mtime": dt.datetime.fromtimestamp(Path(source_file).stat().st_mtime).astimezone().isoformat(timespec="seconds")
            if Path(source_file).is_file() else None,
        },
        "expected_facts": "expected.facts.json",
        "thresholds": thresholds,
        "tags": cand["tags"],
        "stats": cand["stats"],
        "graph_type": cand.get("type") or None,
        "tasks": ["recognition_facts", "drawing_reconstruction"],
        "notes": [
            "本机私有样本；源路径、图纸文字和图签内容可能含项目隐私，禁止直接提交到公开仓库",
            "期望事实由 atlisp-dwg-kb 提取 JSON 映射；summary_exact=false，semantic rooms/doors/windows 暂不设阈值",
            f"建议真机验证：在 CAD 打开源 DWG 后调用 mcp-server drawing_extract_facts 输出预测 facts，再用 eval_drawings.py --bench-dir 本目录 --pred-dir 评测",
            f"绘图样本：可用 atlisp-dwg-kb render 生成 PNG/瓦片作为视觉参考，源 DWG 为本地私有输入",
        ],
    }
    return case, facts


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description="从 atlisp-dwg-kb 提取结果生成本地私有识图/绘图样本集")
    ap.add_argument("--extract-dir", action="append", required=True,
                    help="atlisp-dwg-kb 提取输出目录（可重复指定）")
    ap.add_argument("--graph", help="知识图谱 graph/knowledge.json（推荐；提供 discipline/type）")
    ap.add_argument("--out-dir", required=True, help="样本集输出目录（建议放 /var/lib 或 ~/.atlisp，不入库）")
    ap.add_argument("--max-samples", type=int, default=60)
    ap.add_argument("--per-discipline", type=int, default=8)
    ap.add_argument("--max-per-project", type=int, default=3,
                    help="同一源目录最多选几张，避免全是同一项目（0=不限）")
    ap.add_argument("--max-per-stem", type=int, default=1,
                    help="同一图纸名（忽略版本后缀）最多选几张，避免版本重复（0=不限）")
    ap.add_argument("--exclude-regex", default=DEFAULT_EXCLUDE_RE,
                    help="按源路径正则排除块/模板/模型等非整图样本（空串关闭）")
    ap.add_argument("--max-scan-files", type=int, default=0, help="无图谱时最多扫描 JSON 数（0=不限）")
    ap.add_argument("--max-json-bytes", type=int, default=400_000, help="单图提取 JSON 上限，过滤超大图")
    ap.add_argument("--min-entities", type=int, default=20)
    ap.add_argument("--max-entities", type=int, default=30_000)
    ap.add_argument("--max-texts", type=int, default=400, help="单图文字上限，避免期望事实过大")
    ap.add_argument("--include-high-risk", action="store_true", help="包含解析高风险图（失败样本候选）")
    ap.add_argument("--low-risk-only", action="store_true", help="只选 low 风险图")
    ap.add_argument("--layers-threshold", type=float, default=0.9)
    ap.add_argument("--texts-threshold", type=float, default=0.85)
    ap.add_argument("--dimensions-threshold", type=float, default=0.8)
    ap.add_argument("--titleblock-threshold", type=float, default=0.8)
    ap.add_argument("--clean", action="store_true", help="写入前清空 out-dir/cases 下旧样本")
    ap.add_argument("--render", action="store_true",
                    help="用 atlisp-dwg-kb render 为选中样本生成 PNG 视觉参考（可选，较慢）")
    ap.add_argument("--render-limit", type=int, default=20, help="最多渲染几张（配合 --render）")
    ap.add_argument("--render-timeout", type=int, default=120, help="单张渲染超时秒数")
    args = ap.parse_args(argv)

    out_dir = Path(args.out_dir).resolve()
    candidates, meta_info = collect_candidates(args)
    if not candidates:
        print("没有符合条件的样本；检查 --extract-dir/--graph/过滤参数", file=sys.stderr)
        return 1
    selected = select_candidates(candidates, args)
    if args.clean and (out_dir / "cases").is_dir():
        import shutil
        shutil.rmtree(out_dir / "cases")

    manifest_cases = []
    by_disc = Counter()
    by_tag = Counter()
    for cand in selected:
        meta = read_json(Path(cand["extract_json"]))
        if not isinstance(meta, dict):
            continue
        case, facts = build_case(cand, meta, args, len(manifest_cases) + 1)
        cdir = out_dir / "cases" / case["id"]
        atomic_write_json(cdir / "expected.facts.json", facts)
        atomic_write_json(cdir / "case.json", case)
        manifest_cases.append({
            "id": case["id"],
            "path": f"cases/{case['id']}",
            "name": case["name"],
            "discipline": case["discipline"],
            "fixture_kind": case["fixture_kind"],
            "tags": case["tags"],
            "stats": case["stats"],
        })
        by_disc[case["discipline"]] += 1
        for tag in case["tags"]:
            by_tag[tag] += 1

    rendered = 0
    if args.render and manifest_cases:
        exe = shutil.which("atlisp-dwg-kb")
        renders_dir = out_dir / "renders"
        renders_dir.mkdir(parents=True, exist_ok=True)
        for mc in manifest_cases[:max(0, args.render_limit)]:
            cdir = out_dir / mc["path"]
            case = read_json(cdir / "case.json") or {}
            src = Path(case.get("source_file") or "")
            if not src.is_file():
                mc["render_error"] = "source_not_found"
                continue
            out_png = renders_dir / f"{src.stem}.png"
            if not out_png.is_file():
                if not exe:
                    mc["render_error"] = "atlisp-dwg-kb_not_found"
                    break
                try:
                    proc = subprocess.run(
                        [exe, "render", str(src), "-f", "png", "-o", str(renders_dir), "--limit", "1"],
                        capture_output=True, text=True, timeout=args.render_timeout,
                    )
                    if proc.returncode != 0:
                        mc["render_error"] = (proc.stderr or proc.stdout or "")[-200:]
                except Exception as exc:  # noqa: BLE001
                    mc["render_error"] = str(exc)[:200]
            if out_png.is_file():
                rel = out_png.relative_to(out_dir).as_posix()
                case["render"] = rel
                case["render_kind"] = "kb_render_png"
                atomic_write_json(cdir / "case.json", case)
                mc["render"] = rel
                mc.pop("render_error", None)
                rendered += 1

    manifest = {
        "version": 1,
        "generated": dt.datetime.now().astimezone().isoformat(timespec="seconds"),
        "description": "@lisp KB 派生私有识图/绘图样本集（本机目录，不入库；源 DWG 及文字可能含隐私）",
        "source": meta_info,
        "selection": {
            "max_samples": args.max_samples,
            "per_discipline": args.per_discipline,
            "max_per_project": args.max_per_project,
            "max_per_stem": args.max_per_stem,
            "exclude_regex": args.exclude_regex,
            "max_json_bytes": args.max_json_bytes,
            "min_entities": args.min_entities,
            "max_entities": args.max_entities,
            "max_texts": args.max_texts,
            "include_high_risk": args.include_high_risk,
            "low_risk_only": args.low_risk_only,
            "render_enabled": args.render,
            "render_limit": args.render_limit,
        },
        "stats": {
            "candidates": len(candidates),
            "selected": len(manifest_cases),
            "rendered": rendered,
            "by_discipline": dict(by_disc),
            "by_tag": dict(by_tag),
            "candidate_by_discipline": dict(Counter(c["discipline"] for c in candidates)),
        },
        "cases": manifest_cases,
    }
    atomic_write_json(out_dir / "manifest.json", manifest)
    print(json.dumps({
        "out_dir": str(out_dir),
        "candidates": len(candidates),
        "selected": len(manifest_cases),
        "rendered": rendered,
        "by_discipline": dict(by_disc),
        "by_tag": dict(by_tag),
    }, ensure_ascii=False, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
