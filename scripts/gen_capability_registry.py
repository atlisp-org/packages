#!/usr/bin/env python3
"""Generate machine-readable capability registry for @lisp packages.

Scans every package containing pkg.lsp and every `(defun <ns>:ai-* ...)` entry,
then writes docs/capability-registry.json (schema atlisp.capability.v1).

Usage:
  python3 scripts/gen_capability_registry.py                 # write registry
  python3 scripts/gen_capability_registry.py --check         # compare (exit 1 if stale)
  python3 scripts/gen_capability_registry.py --package at-validate
  python3 scripts/gen_capability_registry.py --package at-validate --output -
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
SCHEMA_ID = "atlisp.capability.v1"
REGISTRY_VERSION = "1.0.0"

DEFUN_RE = re.compile(r"\(defun[ \t\r\n]+([^\s()]+)[ \t\r\n]*\(")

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
    return strings[0], strings[1], strings[2], end_pos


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
        line = text.count("\n", 0, m.start()) + 1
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
    if "(defun" not in line or rec["local_name"] not in line:
        raise ValueError(
            f"{source_file}:{line_no}: expected (defun header for {rec['name']}, "
            f"got {line.strip()!r}"
        )


CALL_RE = re.compile(r"\(([A-Za-z0-9_@:*?+.-]+)")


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


def build_registry(root: Path = ROOT, only_package: str | None = None):
    """Build the registry document from the packages tree."""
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
        pkg_entries = []
        pkg_records = []
        for src in sorted(pkg_dir.glob("*.lsp")):
            if src.name == "pkg.lsp":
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
            pkg_entries.append(entry)
        packages.append({
            "name": pkg,
            "version": meta.get("VERSION", ""),
            "category": meta.get("CATEGORY", ""),
            "description": meta.get("DESCRIPTION", ""),
            "ai_entries": len(pkg_entries),
        })
    entries.sort(key=lambda e: (e["package"], e["name"]))
    return {
        "meta": {
            "generated": datetime.now().astimezone().isoformat(timespec="seconds"),
            "schema": SCHEMA_ID,
            "version": REGISTRY_VERSION,
            "source": "packages/*/pkg.lsp + packages/*/*.lsp (defun ns:ai-*)",
            "package_count": len(packages),
            "entry_count": len(entries),
        },
        "packages": packages,
        "entries": entries,
    }


def dump(doc) -> str:
    return json.dumps(doc, ensure_ascii=False, indent=2) + "\n"


def filter_package(doc, package: str):
    doc = dict(doc)
    doc["packages"] = [p for p in doc["packages"] if p["name"] == package]
    doc["entries"] = [e for e in doc["entries"] if e["package"] == package]
    doc["meta"] = dict(doc["meta"], package_count=len(doc["packages"]),
                       entry_count=len(doc["entries"]))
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
    ap.add_argument("--check", action="store_true", help="比对现有 registry，过期时退出 1")
    ap.add_argument("--package", help="只输出指定包（配合 --output 可写文件）")
    args = ap.parse_args(argv)

    root = Path(args.root).resolve()
    doc = build_registry(root, args.package)
    if args.package:
        doc = filter_package(doc, args.package)

    if args.check:
        out_path = Path(args.output)
        if not out_path.is_file():
            print(f"FAIL: {out_path} 不存在，请先运行 gen_capability_registry.py", file=sys.stderr)
            return 1
        try:
            existing = json.loads(out_path.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL: 无法解析 {out_path}: {e}", file=sys.stderr)
            return 1
        if args.package:
            existing = filter_package(existing, args.package)
        if normalize_for_check(existing) == normalize_for_check(doc):
            print(f"OK: capability registry 与源码一致 "
                  f"({len(doc['packages'])} packages, {len(doc['entries'])} entries)")
            return 0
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
        return 1

    content = dump(doc)
    if args.output == "-":
        sys.stdout.write(content)
    else:
        out_path = Path(args.output)
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(content, encoding="utf-8")
        print(f"wrote {out_path} ({len(doc['packages'])} packages, {len(doc['entries'])} entries)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
