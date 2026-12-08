#!/usr/bin/env python3
"""Audit @lisp packages: manifest, duplicates, namespace, encoding, metadata.

Usage:
  python3 scripts/audit_packages.py [--root DIR] [--strict] [--json] [--no-fail]

Exit code 1 when errors are found (or warnings with --strict).
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
from collections import Counter, defaultdict

LSP_RE = re.compile(r"^\(defun\s+([^\s()]+)", re.M)
KEY_RE = r":(?:{})\s*\.?\s*"

CORE_ALIASES = {
    "at-3d": ["@3d"],
    "at-arch": ["@arch"],
    "at-block": ["@block"],
    "at-color": ["GL"],
    "at-Curve": [],
    "at-curve": ["@curve"],
    "at-cnc": ["@cnc"],
    "at-color": ["GL", "@color"],
    "at-hvac": ["hvac", "@hvac"],
    "at-interior": ["@interior", "mi"],
    "at-dim": ["@dim"],
    "at-documents": ["@doc"],
    "at-elec": ["@elec"],
    "at-lab": ["@lab"],
    "at-landscape": ["@land"],
    "at-layer": ["@layer"],
    "at-layout": ["@layout"],
    "at-math": ["@math", "@m", "@"],
    "at-nlp": ["@nlp"],
    "at-planning": ["@planning"],
    "at-plot": ["@plot"],
    "at-pm": ["@pm", "@", "string"],
    "at-purge": ["@purge", "@", "acet-"],
    "at-runtime": ["@runtime", "@"],
    "at-select": ["@select"],
    "at-session": ["@session"],
    "at-structure": ["@structure", "@", "MJ", "QYD", "concrete"],
    "at-text": ["@text", "@"],
    "at-validate": ["@validate"],
    "at-wsad": ["@wsad"],
    "dev-tools": ["@dev", "@"],
    "base": ["@"],
}

LAB_PACKAGES = {
    "aigc",
    "game-wzq",
    "helloworld",
    "networkx",
    "ocr",
    "qrencode",
    "svg2dxf",
    "youyun-plot",
    "acmecad2021",
}

RESOURCE_EXT = {
    ".dll", ".fas", ".zelx", ".shx", ".zip", ".arx", ".cuix", ".cui",
    ".mns", ".mnr", ".bmp", ".png", ".jpg", ".txt", ".csv", ".org",
    ".md", ".json", ".odcl", ".lin", ".pat", ".ini", ".xml", ".html",
}
BARE_ALLOW = {
    "at-block": {"mxm", "mxv", "trp"},
    "at-dim": {"Lsort", "getmxy", "getxx"},
    "at-documents": {"gen-base-doc"},
    "at-lab": {"array-circle", "split-dwg"},
    "at-nlp": {"dxf-pair"},
    "at-select": {"boundarypath2pts", "interself-p"},
    "at-session": {"align-str"},
    "at-text": {"getbox"},
    "at-pm": {"replace-xtsjy"},
}


def read(path: str) -> str:
    return open(path, encoding="utf-8", errors="ignore").read()


def parse_pkg(root: str, pkg: str):
    path = os.path.join(root, pkg, "pkg.lsp")
    text = read(path)
    files_match = re.search(KEY_RE.format("FILES|files"), text, re.I)
    listed = []
    if files_match:
        rest = text[files_match.end():]
        nxt = re.search(r"\(\s*:[A-Za-z]", rest)
        section = rest[: nxt.start()] if nxt else rest
        listed = re.findall(r'"([^"]+)"', section)
    meta = {}
    for key in ("NAME", "VERSION", "REQUIRED", "LOCALE", "OPENSOURCE", "TIER"):
        m = re.search(r":%s\s*\.\s*\"?([^\"()\s]+)\"?" % key, text, re.I)
        if m:
            meta[key] = m.group(1)
    return text, listed, meta


def is_listed(listed, base):
    return base in listed or base + ".lsp" in listed


def tier_of(pkg: str) -> str:
    if pkg.startswith("at-") or pkg in ("base", "dev-tools", "dim-leader", "at-validate"):
        return "core"
    if pkg in LAB_PACKAGES:
        return "lab"
    return "vendor"


def allowed_prefixes(pkg: str):
    aliases = CORE_ALIASES.get(pkg, [])
    return {pkg} | set(aliases)


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--root", default=os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    ap.add_argument("--strict", action="store_true")
    ap.add_argument("--json", action="store_true")
    ap.add_argument("--no-fail", action="store_true")
    args = ap.parse_args()
    root = os.path.abspath(args.root)

    pkgs = sorted(
        d
        for d in os.listdir(root)
        if os.path.isdir(os.path.join(root, d)) and os.path.exists(os.path.join(root, d, "pkg.lsp"))
    )
    errors = []
    warnings = []
    stats = Counter()

    for pkg in pkgs:
        pkg_dir = os.path.join(root, pkg)
        tier = tier_of(pkg)
        text, listed, meta = parse_pkg(root, pkg)
        lsp_files = [f for f in os.listdir(pkg_dir) if f.endswith(".lsp")]
        bases = [os.path.splitext(f)[0] for f in lsp_files]

        # 1. Manifest entries exist
        for item in listed:
            path = os.path.join(pkg_dir, item)
            if os.path.exists(path):
                continue
            if "." not in os.path.basename(item) and os.path.exists(path + ".lsp"):
                continue
            ext = os.path.splitext(item)[1].lower()
            msg = f"{pkg}: FILES entry missing: {item}"
            (warnings if ext in RESOURCE_EXT else errors).append(msg)

        # duplicate FILES entries
        dups = [x for x, n in Counter(listed).items() if n > 1]
        for d in dups:
            warnings.append(f"{pkg}: FILES lists '{d}' more than once")

        # 2. Defun inventory
        defs = defaultdict(list)
        for f in lsp_files:
            p = os.path.join(pkg_dir, f)
            try:
                code = read(p)
            except Exception:
                continue
            for m in LSP_RE.finditer(code):
                defs[m.group(1)].append(f)
        active = []
        latent = []
        for name, files in defs.items():
            if len(files) < 2:
                continue
            loaded = [f for f in files if is_listed(listed, os.path.splitext(f)[0])]
            if len(loaded) >= 2:
                active.append((name, sorted(set(loaded))))
            else:
                latent.append((name, files))
        stats["duplicate_active"] += len(active)
        stats["duplicate_latent"] += len(latent)
        for name, files in active:
            errors.append(f"{pkg}: active duplicate defun {name} in {', '.join(files)}")
        if latent:
            sample = ", ".join(f"{n}({', '.join(sorted(set(f))[:2])})" for n, f in latent[:5])
            warnings.append(f"{pkg}: {len(latent)} latent duplicate defun(s), e.g. {sample}")

        # 3. Namespace (core only; vendor/lab are quarantined)
        if tier == "core" and pkg != "base":
            allowed = allowed_prefixes(pkg)
            bad = []
            for name in defs:
                if name.lower().startswith("c:"):
                    continue
                if ":" not in name:
                    if name not in BARE_ALLOW.get(pkg, set()):
                        bad.append(name)
                    continue
                prefix = name.split(":", 1)[0]
                if prefix not in allowed:
                    bad.append(f"{prefix}:{name.split(':', 1)[1]}")
            stats["namespace_bad"] += len(bad)
            if bad:
                warnings.append(f"{pkg}: namespace outside {sorted(allowed)}: {', '.join(sorted(set(bad))[:8])}")

        # 4. Encoding
        for f in lsp_files:
            try:
                open(os.path.join(pkg_dir, f), encoding="utf-8").read()
            except UnicodeDecodeError:
                errors.append(f"{pkg}: non-UTF-8 file {f}")

        # 5. Metadata
        for key in ("REQUIRED", "LOCALE", "OPENSOURCE"):
            if key not in meta:
                warnings.append(f"{pkg}: pkg.lsp missing :{key}")
        loc = meta.get("LOCALE", "")
        if loc and loc not in ("CHS",):
            warnings.append(f"{pkg}: LOCALE should be CHS, got {loc}")
        if meta.get("NAME") and meta["NAME"] != pkg:
            errors.append(f"{pkg}: :NAME mismatch ({meta['NAME']})")

        # 6. Unlisted source (excluding pkg/test)
        unlisted = [
            b for b in bases
            if b != "pkg" and not b.lower().startswith("test") and not is_listed(listed, b)
        ]
        if unlisted:
            stats["unlisted_files"] += len(unlisted)
            warnings.append(f"{pkg}: {len(unlisted)} unlisted .lsp (excluded from install): {', '.join(unlisted[:6])}")

        stats["packages"] += 1
        stats[f"tier_{tier}"] += 1

    result = {
        "packages": stats["packages"],
        "tiers": {k[5:]: v for k, v in stats.items() if k.startswith("tier_")},
        "active_duplicates": stats["duplicate_active"],
        "latent_duplicates": stats["duplicate_latent"],
        "namespace_offenders": stats["namespace_bad"],
        "unlisted_files": stats["unlisted_files"],
        "errors": errors,
        "warnings": warnings,
    }

    if args.json:
        print(json.dumps(result, ensure_ascii=False, indent=2))
    else:
        print(f"packages: {result['packages']}  tiers: {result['tiers']}")
        print(f"active duplicates: {result['active_duplicates']}  latent: {result['latent_duplicates']}")
        print(f"namespace offenders: {result['namespace_offenders']}  unlisted .lsp: {result['unlisted_files']}")
        print(f"errors: {len(errors)}  warnings: {len(warnings)}")
        for e in errors[:80]:
            print("  ERROR", e)
        if len(errors) > 80:
            print(f"  ... {len(errors) - 80} more errors")
        for w in warnings[:30]:
            print("  WARN ", w)
        if len(warnings) > 30:
            print(f"  ... {len(warnings) - 30} more warnings")
    if args.no_fail:
        return 0
    if errors or (args.strict and warnings):
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
