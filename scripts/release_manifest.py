#!/usr/bin/env python3
"""Generate manifest.json + SHA256SUMS for a package directory."""
import argparse, hashlib, json, os, re

def files_of(pkg_dir):
    text = open(os.path.join(pkg_dir, "pkg.lsp"), encoding="utf-8", errors="ignore").read()
    m = re.search(r":(?:FILES|files)\s*\.?\s*", text, re.I)
    if not m:
        return []
    rest = text[m.end():]
    nxt = re.search(r"\(\s*:[A-Za-z]", rest)
    items = re.findall(r'"([^"]+)"', rest[:nxt.start()] if nxt else rest)
    out = []
    for it in items:
        p = os.path.join(pkg_dir, it)
        if not os.path.exists(p) and "." not in os.path.basename(it):
            p += ".lsp"
        if os.path.exists(p):
            out.append(p)
    return sorted(set(out))

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("package")
    ap.add_argument("--out", default="dist")
    args = ap.parse_args()
    pkg = os.path.abspath(args.package)
    name = os.path.basename(pkg)
    outdir = os.path.join(pkg, args.out)
    os.makedirs(outdir, exist_ok=True)
    files = []
    sums = []
    for p in files_of(pkg):
        h = hashlib.sha256(open(p, "rb").read()).hexdigest()
        rel = os.path.relpath(p, pkg)
        files.append({"path": rel, "size": os.path.getsize(p), "sha256": h})
        sums.append(f"{h}  {rel}")
    manifest = {"name": name, "files": files}
    open(os.path.join(outdir, "manifest.json"), "w", encoding="utf-8").write(
        json.dumps(manifest, ensure_ascii=False, indent=2) + "\n")
    open(os.path.join(outdir, "SHA256SUMS.txt"), "w", encoding="utf-8").write("\n".join(sums) + "\n")
    print(f"{name}: {len(files)} files -> {outdir}")

if __name__ == "__main__":
    main()
