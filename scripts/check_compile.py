#!/usr/bin/env python3
"""Validate that every package's FILES can be resolved by atlispcc (dry-run)."""

from __future__ import annotations

import json
import os
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
COMPILER = os.path.abspath(os.path.join(ROOT, "..", "atlispcc"))


def run_project(pkg_dir):
    cmd = None
    if subprocess.call(["bash", "-lc", "command -v atlispcc >/dev/null 2>&1"]) == 0:
        cmd = ["atlispcc", "project", pkg_dir, "--dry-run", "--json"]
    elif os.path.isdir(COMPILER):
        cmd = [sys.executable, "-m", "compiler.cli", "project", pkg_dir, "--dry-run", "--json"]
    if cmd is None:
        print("atlispcc not found; skip", file=sys.stderr)
        return None
    cwd = COMPILER if cmd[0] == sys.executable else None
    out = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True)
    try:
        data = json.loads(out.stdout)
    except Exception:
        return [{"entry": "?", "status": "error", "error": out.stderr[-500:] or out.stdout[-500:]}]
    return data.get("files") or data.get("results") or []


def main():
    failed = []
    packages = [d for d in sorted(os.listdir(ROOT)) if os.path.exists(os.path.join(ROOT, d, "pkg.lsp"))]
    for pkg in packages:
        rows = run_project(os.path.join(ROOT, pkg))
        if rows is None:
            return 2
        for r in rows:
            if r.get("status") in ("failed", "error", "missing"):
                failed.append((pkg, r))
    print(f"packages: {len(packages)}, failed files: {len(failed)}")
    for pkg, r in failed[:40]:
        print(f"  {pkg}: {r.get('entry')} -> {r.get('status')} {r.get('error', '')}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
