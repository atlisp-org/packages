#!/usr/bin/env python3
"""Generate package catalog and tier report.

Outputs:
  docs/catalog.json
  docs/packages.md
  docs/plan-status.md
  scripts/package-tiers.json
"""

from __future__ import annotations

import json
import os
import re
from collections import Counter

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LSP_RE = re.compile(r"^\(defun\s+([^\s()]+)", re.M)
LAB = {"aigc", "game-wzq", "helloworld", "networkx", "ocr", "qrencode", "svg2dxf", "youyun-plot", "acmecad2021"}


def tier(pkg: str) -> str:
    if pkg.startswith("at-") or pkg in ("base", "dev-tools", "dim-leader", "at-validate"):
        return "core"
    if pkg in LAB:
        return "lab"
    return "vendor"


def main() -> None:
    pkgs = []
    for pkg in sorted(os.listdir(ROOT)):
        pdir = os.path.join(ROOT, pkg)
        pkgfile = os.path.join(pdir, "pkg.lsp")
        if not (os.path.isdir(pdir) and os.path.exists(pkgfile)):
            continue
        text = open(pkgfile, encoding="utf-8", errors="ignore").read()
        meta = {}
        for key in ("NAME", "FULL-NAME", "VERSION", "CATEGORY", "REQUIRED", "LOCALE", "OPENSOURCE", "TIER"):
            m = re.search(r":%s\s*\.\s*\"?([^\"()\s]+)\"?" % key, text, re.I)
            if m:
                meta[key] = m.group(1)
        lsp = [f for f in os.listdir(pdir) if f.endswith(".lsp")]
        defs = []
        for f in lsp:
            code = open(os.path.join(pdir, f), encoding="utf-8", errors="ignore").read()
            defs += LSP_RE.findall(code)
        ai = [d for d in defs if re.search(r"(^|:)ai-", d)]
        menus = len(re.findall(r"@:add-menu", "".join(
            open(os.path.join(pdir, f), encoding="utf-8", errors="ignore").read() for f in lsp
        )))
        namespaces = sorted({d.split(":", 1)[0] for d in defs if ":" in d and not d.lower().startswith("c:")})
        pkgs.append({
            "name": pkg,
            "tier": meta.get("TIER", tier(pkg)),
            "version": meta.get("VERSION", ""),
            "category": meta.get("CATEGORY", ""),
            "required": meta.get("REQUIRED", ""),
            "locale": meta.get("LOCALE", ""),
            "opensource": meta.get("OPENSOURCE", ""),
            "files": len(lsp),
            "defuns": len(defs),
            "ai_entries": len(ai),
            "menus": menus,
            "namespaces": namespaces[:8],
            "has_plan": os.path.exists(os.path.join(pdir, "PLAN.md")),
            "has_test": any(f.lower().startswith("test") for f in lsp),
            "dcl": len([f for f in os.listdir(pdir) if f.endswith(".dcl")]),
        })

    os.makedirs(os.path.join(ROOT, "docs"), exist_ok=True)
    with open(os.path.join(ROOT, "docs", "catalog.json"), "w", encoding="utf-8") as f:
        json.dump({"packages": pkgs}, f, ensure_ascii=False, indent=2)

    with open(os.path.join(ROOT, "docs", "packages.md"), "w", encoding="utf-8") as f:
        f.write("# @lisp 包目录（自动生成）\n\n")
        f.write("> 由 `python3 scripts/gen_catalog.py` 生成，请勿手改。\n\n")
        f.write("| 包 | 分层 | 版本 | lsp | defun | AI | 菜单 | 命名空间 | PLAN | 测试 |\n")
        f.write("|---|---|---|---:|---:|---:|---:|---|---|---|\n")
        for p in pkgs:
            ns = ", ".join(p["namespaces"][:3]) + ("…" if len(p["namespaces"]) > 3 else "")
            f.write(
                f"| {p['name']} | {p['tier']} | {p['version']} | {p['files']} | {p['defuns']} | "
                f"{p['ai_entries']} | {p['menus']} | {ns} | {'✓' if p['has_plan'] else '—'} | "
                f"{'✓' if p['has_test'] else '—'} |\n"
            )

    with open(os.path.join(ROOT, "docs", "plan-status.md"), "w", encoding="utf-8") as f:
        f.write("# PLAN 覆盖状态（自动生成）\n\n")
        missing = [p["name"] for p in pkgs if not p["has_plan"]]
        f.write(f"- 包总数：{len(pkgs)}\n- 有 PLAN：{len(pkgs) - len(missing)}\n- 缺 PLAN：{len(missing)}\n\n")
        if missing:
            f.write("缺 PLAN：" + "、".join(missing) + "\n")

    tiers = Counter(p["tier"] for p in pkgs)
    with open(os.path.join(ROOT, "scripts", "package-tiers.json"), "w", encoding="utf-8") as f:
        json.dump({p["name"]: p["tier"] for p in pkgs}, f, ensure_ascii=False, indent=2)

    print(f"catalog: {len(pkgs)} packages, tiers={dict(tiers)}")
    print(f"PLAN missing: {len([p for p in pkgs if not p['has_plan']])}")


if __name__ == "__main__":
    main()
