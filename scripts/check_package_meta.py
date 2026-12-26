#!/usr/bin/env python3
"""Package metadata and release-readiness gate for @lisp packages.
Usage: python3 scripts/check_package_meta.py [pkg ...]
Default checks flagship packages. Exit 1 on error.
Checks: pkg.lsp required fields, :NAME == directory, :FILES sources exist,
README.md / PLAN.md exist, AI entry doc coverage in README, version format.
"""
import re, sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(Path(__file__).resolve().parent))
try:
    import gen_capability_registry as cap_reg
except Exception:  # pragma: no cover - keep checker usable standalone
    cap_reg = None
FLAGSHIP = ["at-digital", "at-validate", "at-proxy", "at-bim", "at-library",
            "std-details", "at-bms", "at-site", "prefabricated-building", "at-pm"]

def parse_pkg(path):
    text = path.read_text(encoding="utf-8", errors="replace")
    info = {}
    for key in ["NAME", "VERSION", "REQUIRED", "FULL-NAME", "CATEGORY", "DESCRIPTION"]:
        m = re.search(rf"\(:{key}\s*\.\s*\"([^\"]*)\"", text)
        if m: info[key] = m.group(1)
    files = []
    for m in re.finditer(r':FILES\s+((?:"[^"]*"\s*)+)\)', text, re.S):
        files += re.findall(r'"([^"]*)"', m.group(1))
    if not files:
        # multi-line list ending with ) without another field wrapper
        m = re.search(r':FILES\s+(.*?)\)\)', text, re.S)
        if m: files = re.findall(r'"([^"]*)"', m.group(1))
    info["FILES"] = files
    return info, text

def check(pkg):
    d = ROOT / pkg
    errs, warns = [], []
    if not d.is_dir():
        return [f"{pkg}: directory missing"], warns
    pkgf = d / "pkg.lsp"
    if not pkgf.is_file():
        return [f"{pkg}: pkg.lsp missing"], warns
    info, text = parse_pkg(pkgf)
    for key in ["NAME", "VERSION", "FILES", "CATEGORY", "DESCRIPTION"]:
        if not info.get(key):
            errs.append(f"{pkg}: missing :{key}")
    if info.get("NAME") and info["NAME"] != pkg:
        errs.append(f"{pkg}: :NAME {info['NAME']} != directory")
    if info.get("VERSION") and not re.match(r"^\d+\.\d+\.\d+$", info["VERSION"]):
        errs.append(f"{pkg}: bad :VERSION {info['VERSION']}")
    if not (d / "README.md").is_file():
        errs.append(f"{pkg}: README.md missing")
    if not (d / "PLAN.md").is_file() and pkg != "at-pm":
        warns.append(f"{pkg}: PLAN.md missing")
    ai_fns = set()
    missing_docs = set()
    for src in sorted(d.glob("*.lsp")):
        if src.name == "pkg.lsp": continue
        # skip resource rule profiles? all .lsp scanned
        code = src.read_text(encoding="utf-8", errors="replace")
        for m in re.finditer(r"\(defun\s+([A-Za-z0-9_@:*.-]+:ai-[A-Za-z0-9_*?+.-]+)", code):
            ai_fns.add(m.group(1))
        if cap_reg is not None:
            for rec in cap_reg.scan_ai_defuns(code):
                if not rec["doc"]:
                    missing_docs.add(rec["name"])
    for fn in sorted(missing_docs):
        warns.append(f"{pkg}: AI entry missing docstring: {fn}")
    readme = (d / "README.md").read_text(encoding="utf-8", errors="replace") if (d / "README.md").is_file() else ""
    for fn in sorted(ai_fns):
        short = fn.split(":ai-", 1)[1]
        if fn not in readme and f"ai-{short}" not in readme:
            warns.append(f"{pkg}: AI entry not documented in README: {fn}")
    # source files listed without extension must exist as .lsp or resource
    for f in info.get("FILES", []):
        fp = d / (f if f.endswith(".lsp") else f + ".lsp")
        res = d / f
        if not fp.is_file() and not res.is_file():
            errs.append(f"{pkg}: :FILES entry missing on disk: {f}")
    return errs, warns

def main(argv):
    pkgs = argv[1:] or FLAGSHIP
    total_err = 0
    for pkg in pkgs:
        errs, warns = check(pkg)
        status = "FAIL" if errs else "OK"
        print(f"[{status}] {pkg}")
        for w in warns: print(f"  warn: {w}")
        for e in errs:
            print(f"  error: {e}"); total_err += 1
    print(f"\n{len(pkgs)} packages checked, {total_err} error(s)")
    return 1 if total_err else 0

if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
