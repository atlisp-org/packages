#!/usr/bin/env python3
"""Generate machine-readable capability registry for @lisp packages.

Scans every package containing pkg.lsp and every `(defun <ns>:ai-* ...)` entry,
then writes docs/capability-registry.json (schema atlisp.capability.v1).

Usage:
  python3 scripts/gen_capability_registry.py                 # write registry
  python3 scripts/gen_capability_registry.py --check         # compare + governance gate
  python3 scripts/gen_capability_registry.py --report out.json
  python3 scripts/gen_capability_registry.py --package at-validate
  python3 scripts/gen_capability_registry.py --package at-validate --output -

Governance ledger: docs/capability-governance.json (schema
atlisp.capability-governance.v1). Every scanned ai-* entry must be registered
in that ledger (baseline or capabilities) and receives maturity/requires/
evidence/limitations/to_verify/verification_layer fields. `verified` without
traceable evidence is rejected by the governance gate.

Planned capabilities (not yet in source, e.g. MUCAD P0 entries) live under the
ledger's `planned` object and are emitted to `planned_entries`; they follow the
same maturity/evidence rules and must be moved into `capabilities` once the
matching `(defun ns:ai-*)` is implemented.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import sys
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "docs" / "capability-registry.json"
GOVERNANCE = ROOT / "docs" / "capability-governance.json"
SCHEMA_ID = "atlisp.capability.v1"
GOVERNANCE_SCHEMA_ID = "atlisp.capability-governance.v1"
REGISTRY_VERSION = "1.0.0"
MATURITIES = ("verified", "pilot", "reference_only", "blocked")
VERIFICATION_LAYERS = ("offline", "ci", "real_cad")
DEFAULT_GOVERNANCE = {
    "maturity": "reference_only",
    "requires": [],
    "evidence": [],
    "limitations": ["尚未完成可追溯验证（默认参考实现）"],
    "to_verify": ["补充离线/CI/真机证据并评审成熟度"],
    "verification_layer": [],
}
VERIFICATION_COMMANDS = [
    "python3 scripts/gen_capability_registry.py --check",
    "python3 scripts/test_capability_registry.py",
    "python3 scripts/validate_schemas.py",
    "python3 scripts/eval_drawings.py --validate-only",
    "python3 scripts/eval_drawings.py --self-test",
    "python3 scripts/eval_mucad.py --validate-only",
    "python3 scripts/eval_mucad.py --self-test",
    "python3 scripts/test_eval_mucad.py",
    "python3 scripts/capability_router.py --capability <name> --environment ci --mode execute --json",
]

DEFUN_RE = re.compile(r"\(defun[ \t\r\n]+([^\s()]+)[ \t\r\n]*\(")
DEFUN_HEADER_RE = re.compile(r"\(defun[ \t]+([^\s()]+)")

# Heuristic: an ai-* entry is interactive when its body calls interactive input APIs.
INTERACTIVE_PATTERNS = [
    r"\(getpoint\b", r"\(getdist\b", r"\(getreal\b", r"\(getint\b",
    r"\(getstring\b", r"\(entsel\b", r"\(nentsel\b", r"\(getfiled\b",
    r"\(initget\b", r"\(grread\b", r"\(load_dialog\b", r"\(new_dialog\b",
    r"\(start_dialog\b", r"\(ui:input\b", r"\(@:alert\b", r"\(ssget\s*\)",
]
INTERACTIVE_RE = re.compile("|".join(INTERACTIVE_PATTERNS))

# Heuristic: write=true when body contains mutating drawing/file/session calls.
WRITE_PATTERNS = [
    r"\(entmake\b", r"\(entmakex\b", r"\(entmod\b", r"\(entdel\b",
    r"\(entupd\b", r"\(vla-put-", r"\(vla-add", r"\(vla-delete\b",
    r"\(vla-move\b", r"\(vla-rotate\b", r"\(vla-scale", r"\(vla-mirror\b",
    r"\(vla-attach", r"\(vla-detach", r"\(command\b", r"\(vl-cmdf\b",
    r"\(write-line\b", r"\(vl-file-delete\b", r"\(vl-file-copy\b",
    r"\(vl-file-rename\b", r"\(vl-mkdir\b", r"\(setvar\b",
    r"\(@:set-config\b", r"\(@:define-config\b",
    r"\(entity:make-", r"\(entity:add-", r"\(entity:del",
    r"\(library:insert\b",
]
WRITE_RE = re.compile("|".join(WRITE_PATTERNS))
OPEN_WRITE_RE = re.compile(r'\(open\b[\s\S]{0,300}?"w"')


def mask_lisp(text: str, keep_strings: bool = False) -> str:
    """Blank comments (always) and string contents (unless keep_strings).

    Keeps offsets/newlines; quotes remain visible so `(ssget "_X")` is not
    confused with interactive `(ssget)`.
    """
    out = list(text)
    n, i = len(text), 0
    while i < n:
        c = text[i]
        if c == ";":
            if i + 1 < n and text[i + 1] == "|":
                out[i] = out[i + 1] = " "
                i += 2
                while i < n:
                    if text[i] == "|" and i + 1 < n and text[i + 1] == ";":
                        out[i] = out[i + 1] = " "
                        i += 2
                        break
                    if text[i] != "\n":
                        out[i] = " "
                    i += 1
            else:
                while i < n and text[i] != "\n":
                    out[i] = " "
                    i += 1
            continue
        if c == '"':
            i += 1
            while i < n:
                if text[i] == "\\" and i + 1 < n:
                    if not keep_strings:
                        out[i] = " "
                        if text[i + 1] != "\n":
                            out[i + 1] = " "
                    i += 2
                    continue
                if text[i] == '"':
                    i += 1
                    break
                if not keep_strings and text[i] != "\n":
                    out[i] = " "
                i += 1
            continue
        i += 1
    return "".join(out)


def match_paren(text: str, start: int) -> int:
    """Return index of matching ')' for '(' at start, skipping strings/comments."""
    n, i, depth = len(text), start, 0
    while i < n:
        c = text[i]
        if c == ";":
            if i + 1 < n and text[i + 1] == "|":
                i += 2
                while i < n and not (text[i] == "|" and i + 1 < n and text[i + 1] == ";"):
                    i += 1
                i += 2
                continue
            while i < n and text[i] != "\n":
                i += 1
            continue
        if c == '"':
            i += 1
            while i < n:
                if text[i] == "\\" and i + 1 < n:
                    i += 2
                    continue
                if text[i] == '"':
                    i += 1
                    break
                i += 1
            continue
        if c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                return i
        i += 1
    return -1


def read_lisp_string(text: str, pos: int):
    """Parse a LISP string literal starting at pos (pos must be '"')."""
    assert text[pos] == '"'
    pos += 1
    out = []
    while pos < len(text):
        c = text[pos]
        if c == "\\" and pos + 1 < len(text):
            nxt = text[pos + 1]
            out.append({'"': '"', "\\": "\\", "n": "\n", "t": "\t", "r": "\r"}.get(nxt, nxt))
            pos += 2
            continue
        if c == '"':
            return "".join(out), pos + 1
        out.append(c)
        pos += 1
    return "".join(out), pos


def skip_ws_comments(text: str, pos: int) -> int:
    n = len(text)
    while pos < n:
        if text[pos].isspace():
            pos += 1
            continue
        if text[pos] == ";":
            if pos + 1 < n and text[pos + 1] == "|":
                pos += 2
                while pos < n and not (text[pos] == "|" and pos + 1 < n and text[pos + 1] == ";"):
                    pos += 1
                pos += 2
                continue
            while pos < n and text[pos] != "\n":
                pos += 1
            continue
        break
    return pos


def parse_docstrings(text: str, pos: int):
    """Read up to 3 leading string literals (doc, returns, example)."""
    strings = []
    for _ in range(3):
        p = skip_ws_comments(text, pos)
        if p < len(text) and text[p] == '"':
            s, pos = read_lisp_string(text, p)
            strings.append(s)
        else:
            break
    end_pos = pos
    while len(strings) < 3:
        strings.append("")
    example = re.sub(r"^\s*示例\s*[:：]\s*", "", strings[2])
    return strings[0], strings[1], example, end_pos


def line_number_at(text: str, pos: int) -> int:
    """Return the 1-based line number for pos using `str.splitlines()` rules.

    Registry consumers (and test_entry_fields_and_source_lines) index source
    lines with `splitlines()`, which also splits on form-feed/vertical-tab and
    Unicode line separators. Counting only "\\n" would drift on such files.
    """
    if pos <= 0:
        return 1
    return len(text[:pos].splitlines()) + 1


def scan_defuns(text: str):
    """Return all defun records found in a LISP source string."""
    masked = mask_lisp(text)
    code_strings = mask_lisp(text, keep_strings=True)
    records = []
    for m in DEFUN_RE.finditer(masked):
        name = m.group(1)
        if ":" in name:
            ns, local = name.split(":", 1)
        else:
            ns, local = "", name
        pstart = m.end() - 1
        pend = match_paren(text, pstart)
        if pend < 0:
            continue
        param_part = masked[pstart + 1:pend].split("/", 1)[0]
        params = [t for t in param_part.split() if t and t not in ("(", ")")]
        doc, returns, example, code_start = parse_docstrings(text, pend + 1)
        end = match_paren(text, m.start())
        if end < 0:
            end = len(text) - 1
        if code_start > end:
            code_start = pend + 1
        body = masked[code_start:end + 1]
        body_text = code_strings[code_start:end + 1]
        line = line_number_at(text, m.start())
        records.append({
            "name": name,
            "namespace": ns,
            "local_name": local,
            "params": params,
            "doc": doc.strip(),
            "returns": returns.strip(),
            "example": example.strip(),
            "line": line,
            "interactive": bool(INTERACTIVE_RE.search(body)),
            "write": bool(WRITE_RE.search(body) or OPEN_WRITE_RE.search(body_text)),
            "_body": body,
        })
    return records


def scan_ai_defuns(text: str):
    """Return ai-* defun records (without package-level call propagation)."""
    return [r for r in scan_defuns(text)
            if r["namespace"] and r["local_name"].startswith("ai-")]


def verify_entry_line(text: str, rec: dict, source_file: str) -> None:
    """Ensure a record's line number points at its `(defun ... ai-*)` header.

    Registry consumers (and tests) look up the source by `line`, so a wrong
    line silently points at docstrings or other functions. Fail generation
    early with the offending file/name instead of writing a broken registry.
    """
    lines = text.splitlines()
    line_no = rec["line"]
    if not 1 <= line_no <= len(lines):
        raise ValueError(
            f"{source_file}: line {line_no} out of range for {rec['name']}"
        )
    line = lines[line_no - 1]
    header = DEFUN_HEADER_RE.search(mask_lisp(line))
    if not header or header.group(1) != rec["name"]:
        raise ValueError(
            f"{source_file}:{line_no}: expected (defun header for {rec['name']}, "
            f"got {line.strip()!r}"
        )


def validate_registry_lines(doc: dict, root: Path = ROOT):
    """Return errors for registry entries whose `line` does not point at their defun.

    Mirrors test_entry_fields_and_source_lines so `--check` reports the exact
    stale entries when a source file changed without regenerating the registry.
    """
    errors = []
    if not isinstance(doc, dict):
        return ["capability registry 必须是 JSON 对象"]
    cache = {}
    for e in doc.get("entries") or []:
        if not isinstance(e, dict):
            errors.append("entries 元素必须是对象")
            continue
        name = e.get("name", "?")
        src = e.get("source_file")
        line_no = e.get("line")
        if not isinstance(src, str) or not src.strip():
            errors.append(f"{name}: 缺少 source_file")
            continue
        src_path = Path(src)
        if src_path.is_absolute() or ".." in src_path.parts:
            errors.append(f"{name}: source_file 必须是仓库内相对路径 {src!r}")
            continue
        if src not in cache:
            try:
                cache[src] = (Path(root) / src_path).read_text(encoding="utf-8", errors="ignore")
            except OSError:
                cache[src] = None
        text = cache[src]
        if text is None:
            errors.append(f"{name}: source_file 不存在 {src!r}")
            continue
        lines = text.splitlines()
        if not isinstance(line_no, int) or isinstance(line_no, bool) or not 1 <= line_no <= len(lines):
            errors.append(f"{name}: line {line_no!r} 超出 {src} 行范围")
            continue
        line = lines[line_no - 1]
        header = DEFUN_HEADER_RE.search(mask_lisp(line))
        if not header or header.group(1) != name:
            errors.append(
                f"{name}: {src}:{line_no} 未指向对应 (defun 定义行，实际为 {line.strip()!r}"
            )
    return errors


CALL_RE = re.compile(r"\(([A-Za-z0-9_@:*?+.-]+)")


def dedupe_package_records(records):
    """Collapse duplicate defuns before flag propagation.

    Prefer the definition declared in pkg.lsp :FILES; keep the first
    deterministic occurrence otherwise. Duplicate copies in unlisted/temp files
    must not alter flags of the canonical definition.
    """
    deduped = {}
    for rec in records:
        name = rec["name"]
        prev = deduped.get(name)
        if prev is None:
            deduped[name] = rec
        elif prev.get("_origin") != "pkg-files" and rec.get("_origin") == "pkg-files":
            deduped[name] = rec
    return list(deduped.values())


def propagate_package_flags(records):
    """Propagate interactive/write flags across same-package function calls."""
    by_name = {}
    for r in records:
        n = r["name"]
        if n in by_name:
            by_name[n]["interactive"] = by_name[n]["interactive"] or r["interactive"]
            by_name[n]["write"] = by_name[n]["write"] or r["write"]
        else:
            by_name[n] = {
                "interactive": r["interactive"],
                "write": r["write"],
                "_body": r["_body"],
            }
    names = set(by_name)
    calls = {}
    for n, info in by_name.items():
        calls[n] = set(CALL_RE.findall(info["_body"])) & names
    changed = True
    while changed:
        changed = False
        for n in names:
            info = by_name[n]
            for c in calls[n]:
                ci = by_name[c]
                if ci["interactive"] and not info["interactive"]:
                    info["interactive"] = True
                    changed = True
                if ci["write"] and not info["write"]:
                    info["write"] = True
                    changed = True
    for r in records:
        info = by_name[r["name"]]
        r["interactive"] = info["interactive"]
        r["write"] = info["write"]


def unescape_lisp(s: str) -> str:
    out, i = [], 0
    while i < len(s):
        if s[i] == "\\" and i + 1 < len(s):
            nxt = s[i + 1]
            out.append({'"': '"', "\\": "\\", "n": "\n", "t": "\t", "r": "\r"}.get(nxt, nxt))
            i += 2
        else:
            out.append(s[i])
            i += 1
    return "".join(out)


def parse_pkg(path: Path):
    """Parse pkg.lsp metadata and :FILES list."""
    text = path.read_text(encoding="utf-8", errors="ignore")
    meta = {}
    for key in ("NAME", "VERSION", "CATEGORY", "DESCRIPTION", "TIER"):
        m = re.search(r":%s\s*\.\s*\"((?:[^\"\\]|\\.)*)\"" % key, text, re.I)
        if m:
            meta[key] = unescape_lisp(m.group(1))
    listed = []
    fm = re.search(r":(?:FILES|files)\b", text, re.I)
    if fm:
        pos = fm.end()
        n = len(text)
        while pos < n and text[pos].isspace():
            pos += 1
        if pos < n and text[pos] == "'":
            pos += 1
        if pos < n and text[pos] == "(":
            end = match_paren(text, pos)
            section = text[pos + 1:end] if end >= 0 else text[pos + 1:]
        else:
            nxt = re.search(r"\(\s*:[A-Za-z]", text[pos:])
            section = text[pos:pos + nxt.start()] if nxt else text[pos:]
        listed = [unescape_lisp(x) for x in re.findall(r'"((?:[^"\\]|\\.)*)"', section)]
    return meta, listed


def load_governance(path=None):
    """Load the human-maintained capability governance ledger (or None)."""
    p = Path(path) if path else GOVERNANCE
    if not p.is_file():
        return None
    try:
        data = json.loads(p.read_text(encoding="utf-8"))
    except Exception as e:
        raise ValueError(f"无法解析治理台账 {p}: {e}") from e
    return data


def apply_governance(entry: dict, governance) -> dict:
    """Attach governance fields to one registry entry.

    Explicit `capabilities[name]` overrides defaults; baseline packages/names
    mark pre-existing entries as registered without repeating full metadata.
    Unknown/new entries stay `registered=False` and default to reference_only.
    """
    defaults = {k: json.loads(json.dumps(v)) for k, v in DEFAULT_GOVERNANCE.items()}
    caps = {}
    baseline = {}
    if isinstance(governance, dict):
        d = governance.get("defaults") or {}
        if isinstance(d, dict):
            for k in defaults:
                if k in d:
                    defaults[k] = json.loads(json.dumps(d[k]))
        caps = governance.get("capabilities") or {}
        if not isinstance(caps, dict):
            caps = {}
        baseline = governance.get("baseline") or {}
    name = entry["name"]
    explicit = caps.get(name) if isinstance(caps, dict) else None
    rec = defaults
    if isinstance(explicit, dict):
        for k in defaults:
            if k in explicit:
                rec[k] = json.loads(json.dumps(explicit[k]))
    registered = isinstance(explicit, dict)
    if not registered and isinstance(baseline, dict):
        pkg_names = baseline.get(entry["package"]) or []
        registered = entry["local_name"] in pkg_names or name in pkg_names
    elif not registered and isinstance(baseline, list):
        registered = name in baseline
    entry.update({
        "maturity": rec["maturity"],
        "requires": rec["requires"],
        "evidence": rec["evidence"],
        "limitations": rec["limitations"],
        "to_verify": rec["to_verify"],
        "verification_layer": rec["verification_layer"],
        "registered": bool(registered),
        "verified": rec["maturity"] == "verified",
    })
    return entry


def _planned_entries(governance):
    """Return normalized planned-entry records from the governance ledger."""
    if not isinstance(governance, dict):
        return []
    raw = governance.get("planned")
    if not isinstance(raw, dict):
        return []
    out = []
    for name in sorted(raw):
        rec = raw.get(name)
        if not isinstance(rec, dict):
            continue
        item = json.loads(json.dumps(rec))
        item["name"] = name
        if ":" in name:
            ns, local = name.split(":", 1)
        else:
            ns, local = "", name
        item.setdefault("namespace", ns)
        item.setdefault("local_name", local)
        item["planned"] = True
        item["registered"] = True
        item.setdefault("requires", [])
        item.setdefault("evidence", [])
        item.setdefault("limitations", [])
        item.setdefault("to_verify", [])
        item.setdefault("verification_layer", [])
        item.setdefault("maturity", "reference_only")
        item["verified"] = item.get("maturity") == "verified"
        out.append(item)
    return out


def validate_planned_governance(doc: dict, governance, root: Path = ROOT):
    """Validate `planned` entries in the ledger (same evidence gate as entries)."""
    errors = []
    if not isinstance(governance, dict):
        return errors
    raw = governance.get("planned")
    if raw is None:
        return errors
    if not isinstance(raw, dict):
        return ["治理台账 planned 必须是对象"]
    entries = doc.get("entries") or []
    names = {e.get("name") for e in entries}
    planned_names = set(raw)
    packages = {p.get("name") for p in doc.get("packages") or []}
    # Future packages may only exist as planned entries; accept any declared package.
    planned_packages = {r.get("package") for r in raw.values() if isinstance(r, dict)}
    for name in sorted(planned_names):
        rec = raw.get(name)
        if not isinstance(rec, dict):
            errors.append(f"planned {name}: 必须是对象")
            continue
        if name in names:
            errors.append(
                f"planned {name}: 源码中已实现，请从 planned 移到 capabilities/baseline"
            )
        pkg = rec.get("package")
        if not isinstance(pkg, str) or not pkg.strip():
            errors.append(f"planned {name}: 缺少 package")
        elif pkg not in packages and pkg not in planned_packages:
            errors.append(f"planned {name}: package {pkg!r} 不存在")
        if not isinstance(rec.get("title"), str) or not rec.get("title", "").strip():
            errors.append(f"planned {name}: 缺少 title 说明")
        maturity = rec.get("maturity", "reference_only")
        if maturity not in MATURITIES:
            errors.append(f"planned {name}: maturity 非法 {maturity!r}")
        for field in ("requires", "limitations", "to_verify", "verification_layer"):
            if not _is_str_list(rec.get(field, [])):
                errors.append(f"planned {name}: {field} 必须是非空字符串数组")
        layers = rec.get("verification_layer") if isinstance(rec.get("verification_layer"), list) else []
        for layer in layers:
            if not isinstance(layer, str) or layer not in VERIFICATION_LAYERS:
                errors.append(f"planned {name}: verification_layer 非法 {layer!r}")
        for req in (rec.get("requires") or []):
            if not isinstance(req, str) or not req.strip():
                continue
            if ":" in req:
                if req not in names and req not in planned_names:
                    errors.append(f"planned {name}: requires 引用了未知能力 {req!r}")
            elif req not in packages and req not in names:
                errors.append(f"planned {name}: requires 引用了未知包/能力 {req!r}")
        evidence = rec.get("evidence", [])
        if not isinstance(evidence, list):
            errors.append(f"planned {name}: evidence 必须是数组")
            evidence = []
        ev_layers = set()
        for idx, ev in enumerate(evidence):
            if not isinstance(ev, dict):
                errors.append(f"planned {name}: evidence[{idx}] 必须是对象")
                continue
            layer = ev.get("layer")
            if layer not in VERIFICATION_LAYERS:
                errors.append(f"planned {name}: evidence[{idx}].layer 非法 {layer!r}")
            else:
                ev_layers.add(layer)
            if not isinstance(ev.get("kind"), str) or not ev.get("kind", "").strip():
                errors.append(f"planned {name}: evidence[{idx}].kind 缺失")
            ref = ev.get("ref")
            if not isinstance(ref, str) or not ref.strip():
                errors.append(f"planned {name}: evidence[{idx}].ref 缺失")
            else:
                ref_path = Path(ref)
                target = Path(root) / ref_path
                if ref_path.is_absolute() or ".." in ref_path.parts:
                    errors.append(f"planned {name}: evidence[{idx}].ref 必须是仓库内相对路径 {ref!r}")
                elif not target.is_file():
                    errors.append(f"planned {name}: evidence[{idx}].ref 文件不存在 {ref!r}")
        if maturity == "verified":
            if not evidence:
                errors.append(f"planned {name}: maturity=verified 必须提供 evidence（无证据不得标 verified）")
            if not layers:
                errors.append(f"planned {name}: maturity=verified 必须声明 verification_layer")
            if not (rec.get("limitations") or []):
                errors.append(f"planned {name}: maturity=verified 必须写明 limitations（验证范围/未验证项）")
            layer_set = set(layers)
            if evidence and not layer_set.issubset(ev_layers):
                errors.append(f"planned {name}: verification_layer 缺少对应 evidence: {sorted(layer_set - ev_layers)}")
            if evidence and not ev_layers.issubset(layer_set):
                errors.append(f"planned {name}: evidence.layer 未在 verification_layer 声明: {sorted(ev_layers - layer_set)}")
        if maturity == "blocked" and not (rec.get("limitations") or []):
            errors.append(f"planned {name}: maturity=blocked 必须写明 limitations 原因")
    return errors


def _is_str_list(v) -> bool:
    return isinstance(v, list) and all(isinstance(x, str) and x.strip() for x in v)


def validate_governance(doc: dict, governance, root: Path = ROOT):
    """Return a list of governance errors for a built registry document.

    Enforces: every scanned capability registered; allowed maturity/layers;
    verified requires existing evidence files, matching verification_layer and
    explicit limitations; blocked requires a reason; requires targets exist.
    """
    errors = []
    if governance is None:
        return ["缺少能力治理台账 docs/capability-governance.json"]
    if not isinstance(governance, dict):
        return ["能力治理台账必须是 JSON 对象"]
    meta = governance.get("meta") or {}
    if meta.get("schema") != GOVERNANCE_SCHEMA_ID:
        errors.append(f"治理台账 meta.schema 应为 {GOVERNANCE_SCHEMA_ID}")
    entries = doc.get("entries") or []
    packages = {p.get("name") for p in doc.get("packages") or []}
    names = {e.get("name") for e in entries}
    caps = governance.get("capabilities") or {}
    if not isinstance(caps, dict):
        errors.append("治理台账 capabilities 必须是对象")
        caps = {}
    for name in sorted(set(caps) - names):
        errors.append(f"治理台账能力 {name} 在源码中不存在（已过期记录）")
    for e in entries:
        name = e.get("name", "?")
        if not e.get("registered"):
            errors.append(
                f"能力 {name} 未在 docs/capability-governance.json 登记"
                "（新增能力先登记后实现：加入 baseline 或 capabilities）"
            )
        maturity = e.get("maturity")
        if maturity not in MATURITIES:
            errors.append(f"{name}: maturity 非法 {maturity!r}")
        for field in ("requires", "limitations", "to_verify", "verification_layer"):
            if not _is_str_list(e.get(field)):
                errors.append(f"{name}: {field} 必须是非空字符串数组")
        layers = e.get("verification_layer") if isinstance(e.get("verification_layer"), list) else []
        for layer in layers:
            if not isinstance(layer, str) or layer not in VERIFICATION_LAYERS:
                errors.append(f"{name}: verification_layer 非法 {layer!r}")
        for req in (e.get("requires") if isinstance(e.get("requires"), list) else []):
            if not isinstance(req, str) or not req.strip():
                continue
            if ":" in req:
                if req not in names:
                    errors.append(f"{name}: requires 引用了未知能力 {req!r}")
            elif req not in packages and req not in names:
                errors.append(f"{name}: requires 引用了未知包/能力 {req!r}")
        evidence = e.get("evidence")
        if not isinstance(evidence, list):
            errors.append(f"{name}: evidence 必须是数组")
            evidence = []
        ev_layers = set()
        for idx, ev in enumerate(evidence):
            if not isinstance(ev, dict):
                errors.append(f"{name}: evidence[{idx}] 必须是对象")
                continue
            layer = ev.get("layer")
            if layer not in VERIFICATION_LAYERS:
                errors.append(f"{name}: evidence[{idx}].layer 非法 {layer!r}")
            else:
                ev_layers.add(layer)
            if not isinstance(ev.get("kind"), str) or not ev.get("kind", "").strip():
                errors.append(f"{name}: evidence[{idx}].kind 缺失")
            ref = ev.get("ref")
            if not isinstance(ref, str) or not ref.strip():
                errors.append(f"{name}: evidence[{idx}].ref 缺失")
            else:
                ref_path = Path(ref)
                target = Path(root) / ref_path
                if ref_path.is_absolute() or ".." in ref_path.parts:
                    errors.append(f"{name}: evidence[{idx}].ref 必须是仓库内相对路径 {ref!r}")
                elif not target.is_file():
                    errors.append(f"{name}: evidence[{idx}].ref 文件不存在 {ref!r}")
        if maturity == "verified":
            if not evidence:
                errors.append(f"{name}: maturity=verified 必须提供 evidence（无证据不得标 verified）")
            if not layers:
                errors.append(f"{name}: maturity=verified 必须声明 verification_layer")
            if not (e.get("limitations") or []):
                errors.append(f"{name}: maturity=verified 必须写明 limitations（验证范围/未验证项）")
            layer_set = set(layers)
            if evidence and not layer_set.issubset(ev_layers):
                errors.append(f"{name}: verification_layer 缺少对应 evidence: {sorted(layer_set - ev_layers)}")
            if evidence and not ev_layers.issubset(layer_set):
                errors.append(f"{name}: evidence.layer 未在 verification_layer 声明: {sorted(ev_layers - layer_set)}")
        if maturity == "blocked" and not (e.get("limitations") or []):
            errors.append(f"{name}: maturity=blocked 必须写明 limitations 原因")
    errors.extend(validate_planned_governance(doc, governance, root))
    return errors


def build_report(doc: dict, errors=None, warnings=None, status: str = "pass") -> dict:
    """Build a verification/unverified-scope report for CLI --report."""
    entries = doc.get("entries") or []
    counts = {m: 0 for m in MATURITIES}
    layer_counts = {}
    to_verify = []
    unverified = 0
    for e in entries:
        m = e.get("maturity", "reference_only")
        counts[m] = counts.get(m, 0) + 1
        if m != "verified":
            unverified += 1
        for layer in e.get("verification_layer") or []:
            layer_counts[layer] = layer_counts.get(layer, 0) + 1
        if e.get("to_verify") and m != "reference_only":
            to_verify.append({"name": e.get("name"), "maturity": m, "to_verify": e.get("to_verify")})
    return {
        "generated": datetime.now().astimezone().isoformat(timespec="seconds"),
        "status": status,
        "schema": SCHEMA_ID,
        "registry": {
            "packages": len(doc.get("packages") or []),
            "entries": len(entries),
            "planned_entries": len(doc.get("planned_entries") or []),
            "registered": sum(1 for e in entries if e.get("registered")),
            "unregistered": sum(1 for e in entries if not e.get("registered")),
        },
        "maturity_counts": counts,
        "verification_layer_counts": layer_counts,
        "governance_errors": list(errors or []),
        "warnings": list(warnings or []),
        "verification_commands": list(VERIFICATION_COMMANDS),
        "unverified_scope": {
            "count": unverified,
            "by_maturity": {k: v for k, v in counts.items() if k != "verified"},
            "reference_only_count": counts.get("reference_only", 0),
            "entries_with_to_verify": to_verify,
            "note": "maturity != verified 的能力均视为未完成证据闭环；默认 reference_only 项见 registry 的 limitations/to_verify；能力路由会按成熟度降级或拒绝。",
        },
    }


def build_registry(root: Path = ROOT, only_package: str | None = None, governance=None):
    """Build the registry document from the packages tree."""
    if governance is None:
        gov_path = root / "docs" / "capability-governance.json"
        if gov_path.is_file():
            governance = load_governance(gov_path)
    packages = []
    entries = []
    for pkg_dir in sorted(root.iterdir()):
        if not pkg_dir.is_dir():
            continue
        pkg_file = pkg_dir / "pkg.lsp"
        if not pkg_file.is_file():
            continue
        pkg = pkg_dir.name
        if only_package and pkg != only_package:
            continue
        meta, listed = parse_pkg(pkg_file)
        listed_set = set(listed) | {os.path.splitext(x)[0] for x in listed}
        pkg_records = []
        for src in sorted(pkg_dir.glob("*.lsp")):
            if src.name == "pkg.lsp":
                continue
            # Generated aggregate files contain copies of package sources and
            # would duplicate every AI entry. They are build artifacts.
            if src.name.lower().endswith("-whole.lsp"):
                continue
            try:
                code = src.read_text(encoding="utf-8", errors="ignore")
            except OSError:
                continue
            rel = f"{pkg}/{src.name}"
            origin = "pkg-files" if (src.name in listed_set or src.stem in listed_set) else "unlisted"
            for rec in scan_defuns(code):
                if rec["namespace"] and rec["local_name"].startswith("ai-"):
                    verify_entry_line(code, rec, rel)
                rec["_source_file"] = rel
                rec["_origin"] = origin
                pkg_records.append(rec)
        pkg_records = dedupe_package_records(pkg_records)
        propagate_package_flags(pkg_records)
        for rec in pkg_records:
            if not (rec["namespace"] and rec["local_name"].startswith("ai-")):
                continue
            entry = {
                "name": rec["name"],
                "package": pkg,
                "namespace": rec["namespace"],
                "local_name": rec["local_name"],
                "params": rec["params"],
                "source_file": rec["_source_file"],
                "line": rec["line"],
                "interactive": rec["interactive"],
                "write": rec["write"],
                "origin": rec["_origin"],
            }
            if rec["doc"]:
                entry["doc"] = rec["doc"]
            if rec["returns"]:
                entry["returns"] = rec["returns"]
            if rec["example"]:
                entry["example"] = rec["example"]
            entries.append(entry)
        packages.append({
            "name": pkg,
            "version": meta.get("VERSION", ""),
            "category": meta.get("CATEGORY", ""),
            "description": meta.get("DESCRIPTION", ""),
            "ai_entries": 0,
        })

    # Entry names must be unique in the registry (schema/test contract).
    # Duplicate definitions can appear in unlisted/backup files; prefer the
    # definition from a file declared in pkg.lsp :FILES, keep the first
    # deterministic occurrence otherwise.
    deduped = {}
    for entry in entries:
        name = entry["name"]
        prev = deduped.get(name)
        if prev is None:
            deduped[name] = entry
        elif prev.get("origin") != "pkg-files" and entry.get("origin") == "pkg-files":
            deduped[name] = entry
    entries = sorted(deduped.values(), key=lambda e: (e["package"], e["name"]))
    counts = {}
    for entry in entries:
        counts[entry["package"]] = counts.get(entry["package"], 0) + 1
    for pkg_info in packages:
        pkg_info["ai_entries"] = counts.get(pkg_info["name"], 0)
    maturity_counts = {m: 0 for m in MATURITIES}
    for e in entries:
        apply_governance(e, governance)
        maturity_counts[e["maturity"]] = maturity_counts.get(e["maturity"], 0) + 1
    planned_entries = _planned_entries(governance)
    planned_counts = {m: 0 for m in MATURITIES}
    for e in planned_entries:
        planned_counts[e["maturity"]] = planned_counts.get(e["maturity"], 0) + 1
    return {
        "meta": {
            "generated": datetime.now().astimezone().isoformat(timespec="seconds"),
            "schema": SCHEMA_ID,
            "version": REGISTRY_VERSION,
            "source": "packages/*/pkg.lsp + packages/*/*.lsp (defun ns:ai-*)",
            "package_count": len(packages),
            "entry_count": len(entries),
            "maturity_counts": maturity_counts,
            "planned_entry_count": len(planned_entries),
            "planned_maturity_counts": planned_counts,
            "unregistered_count": sum(1 for e in entries if not e.get("registered")),
            "governance": {
                "ledger": "docs/capability-governance.json",
                "schema": GOVERNANCE_SCHEMA_ID if governance else "",
                "default_maturity": DEFAULT_GOVERNANCE["maturity"],
            },
        },
        "packages": packages,
        "entries": entries,
        "planned_entries": planned_entries,
    }


def dump(doc) -> str:
    return json.dumps(doc, ensure_ascii=False, indent=2) + "\n"


def filter_package(doc, package: str):
    doc = dict(doc)
    doc["packages"] = [p for p in doc["packages"] if p["name"] == package]
    doc["entries"] = [e for e in doc["entries"] if e["package"] == package]
    counts = {m: 0 for m in MATURITIES}
    for e in doc["entries"]:
        m = e.get("maturity", "reference_only")
        counts[m] = counts.get(m, 0) + 1
    planned = [e for e in (doc.get("planned_entries") or [])
               if e.get("package") == package]
    pcounts = {m: 0 for m in MATURITIES}
    for e in planned:
        pcounts[e.get("maturity", "reference_only")] = pcounts.get(e.get("maturity", "reference_only"), 0) + 1
    doc["meta"] = dict(doc["meta"], package_count=len(doc["packages"]),
                       entry_count=len(doc["entries"]),
                       maturity_counts=counts,
                       planned_entry_count=len(planned),
                       planned_maturity_counts=pcounts,
                       unregistered_count=sum(1 for e in doc["entries"]
                                              if not e.get("registered")))
    doc["planned_entries"] = planned
    return doc


def normalize_for_check(doc):
    """Drop volatile generated timestamp before comparing."""
    copy = json.loads(json.dumps(doc))
    copy.get("meta", {}).pop("generated", None)
    return copy


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description="Generate @lisp capability registry")
    ap.add_argument("--root", default=str(ROOT))
    ap.add_argument("--output", default=str(OUT), help="输出路径（- 表示 stdout）")
    ap.add_argument("--governance", default=None,
                    help="能力治理台账路径（默认 <root>/docs/capability-governance.json）")
    ap.add_argument("--report", default=None, help="把校验与未验证范围报告写入 JSON 文件")
    ap.add_argument("--check", action="store_true", help="比对现有 registry 并校验治理（过期/违规退出 1）")
    ap.add_argument("--package", help="只输出指定包（配合 --output 可写文件）")
    args = ap.parse_args(argv)

    root = Path(args.root).resolve()
    gov_path = Path(args.governance) if args.governance else (root / "docs" / "capability-governance.json")
    try:
        governance = load_governance(gov_path)
    except ValueError as e:
        print(f"FAIL: {e}", file=sys.stderr)
        return 1
    full_doc = build_registry(root, None, governance)
    doc = filter_package(full_doc, args.package) if args.package else full_doc
    errors = validate_governance(full_doc, governance, root)
    report_status = "fail" if errors else "pass"

    def write_report(status):
        if not args.report:
            return
        rp = Path(args.report)
        rp.parent.mkdir(parents=True, exist_ok=True)
        rp.write_text(dump(build_report(doc, errors, [], status)), encoding="utf-8")

    if args.check:
        out_path = Path(args.output)
        if not out_path.is_file():
            print(f"FAIL: {out_path} 不存在，请先运行 gen_capability_registry.py", file=sys.stderr)
            write_report("fail")
            return 1
        try:
            existing = json.loads(out_path.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL: 无法解析 {out_path}: {e}", file=sys.stderr)
            write_report("fail")
            return 1
        if args.package:
            existing = filter_package(existing, args.package)
        stale = normalize_for_check(existing) != normalize_for_check(doc)
        line_errors = validate_registry_lines(existing, root)
        if line_errors:
            print(f"LINES: {len(line_errors)} 条能力入口的源码行号未指向 (defun 定义行", file=sys.stderr)
            for err in line_errors[:10]:
                print(f"  ! {err}", file=sys.stderr)
            if len(line_errors) > 10:
                print(f"  ... 另有 {len(line_errors) - 10} 条", file=sys.stderr)
        if stale:
            print("STALE: docs/capability-registry.json 与源码不一致，"
                  "请重新运行 python3 scripts/gen_capability_registry.py", file=sys.stderr)
            old_e = existing.get("entries", [])
            new_e = doc["entries"]
            print(f"  existing packages={len(existing.get('packages', []))} entries={len(old_e)}", file=sys.stderr)
            print(f"  expected packages={len(doc['packages'])} entries={len(new_e)}", file=sys.stderr)
            old_names = {(e.get("package"), e.get("name")) for e in old_e}
            new_names = {(e.get("package"), e.get("name")) for e in new_e}
            for item in sorted(new_names - old_names)[:10]:
                print(f"  + {item[0]}:{item[1]}", file=sys.stderr)
            for item in sorted(old_names - new_names)[:10]:
                print(f"  - {item[0]}:{item[1]}", file=sys.stderr)
        if errors:
            print(f"GOVERNANCE FAIL: {len(errors)} 项能力治理问题", file=sys.stderr)
            for err in errors[:30]:
                print(f"  ! {err}", file=sys.stderr)
            if len(errors) > 30:
                print(f"  ... 另有 {len(errors) - 30} 项", file=sys.stderr)
        if not stale and not errors:
            print(f"OK: capability registry 与源码一致 "
                  f"({len(doc['packages'])} packages, {len(doc['entries'])} entries)")
            write_report("pass")
            return 0
        write_report("fail")
        return 1

    if errors:
        print(f"GOVERNANCE FAIL: {len(errors)} 项能力治理问题（未写入 registry）", file=sys.stderr)
        for err in errors[:30]:
            print(f"  ! {err}", file=sys.stderr)
        if len(errors) > 30:
            print(f"  ... 另有 {len(errors) - 30} 项", file=sys.stderr)
        write_report("fail")
        return 1

    content = dump(doc)
    if args.output == "-":
        sys.stdout.write(content)
    else:
        out_path = Path(args.output)
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(content, encoding="utf-8")
        print(f"wrote {out_path} ({len(doc['packages'])} packages, {len(doc['entries'])} entries)")
    write_report(report_status)
    return 0

if __name__ == "__main__":
    raise SystemExit(main())
