#!/usr/bin/env python3
"""at-bim 发布前本地预检（M5）。

在不联网、不上传的前提下，检查发布包是否就绪：
  - pkg.lsp 元数据、:FILES 完整性与未登记 .lsp
  - README 版本与 pkg.lsp 版本一致
  - atlisp-lint 单包 + 跨文件 project 检查 0 error
  - 能力注册表 / AI 工作队列 / 合规规则 / 目录 --check 一致
  - packages 审计中 at-bim 无 error/warning
  - release_manifest.py 可生成完整 manifest
  - atlispcc FILES dry-run 编译（工具可用时）

用法（在 packages 仓库根目录或任意目录）：
  python3 at-bim/scripts/release_preflight.py
  ATLISP_LINT_BIN=/path/to/atlisp-lint python3 at-bim/scripts/release_preflight.py
  python3 at-bim/scripts/release_preflight.py --lint-bin /path/to/atlisp-lint --json

退出码：0 = 全部通过（可含 SKIP）；1 = 存在 FAIL。
"""
from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def run(cmd, cwd=None, env=None):
    """Run a command, returning (rc, stdout, stderr)."""
    proc = subprocess.run(
        cmd, cwd=cwd, env=env, capture_output=True, text=True, errors="replace"
    )
    return proc.returncode, proc.stdout, proc.stderr


def parse_pkg(pkg_dir: Path):
    """Extract :NAME, :VERSION and :FILES entries from pkg.lsp."""
    text = (pkg_dir / "pkg.lsp").read_text(encoding="utf-8", errors="replace")
    meta = {}
    for key in ("NAME", "VERSION", "REQUIRED", "TIER"):
        m = re.search(r":%s\s*\.\s*\"?([^\"()\s]+)\"?" % key, text, re.I)
        if m:
            meta[key] = m.group(1)
    m = re.search(r":(?:FILES|files)\s*\.?\s*", text)
    entries = []
    if m:
        rest = text[m.end():]
        nxt = re.search(r"\(\s*:[A-Za-z]", rest)
        section = rest[: nxt.start()] if nxt else rest
        entries = re.findall(r"\"([^\"]+)\"", section)
    return meta, entries


def resolve_entry(pkg_dir: Path, entry: str):
    """Resolve a :FILES entry to a file path (bare name => .lsp)."""
    p = pkg_dir / entry
    if p.exists():
        return p
    if "." not in Path(entry).name:
        p = pkg_dir / (entry + ".lsp")
        if p.exists():
            return p
    return None


def check_manifest(pkg_dir: Path):
    meta, entries = parse_pkg(pkg_dir)
    problems = []
    if not meta.get("NAME"):
        problems.append("pkg.lsp 缺少 :NAME")
    elif meta.get("NAME") != pkg_dir.name:
        problems.append(f":NAME={meta['NAME']} 与目录名 {pkg_dir.name} 不一致")
    if not meta.get("VERSION"):
        problems.append("pkg.lsp 缺少 :VERSION")
    seen = set()
    for entry in entries:
        if entry in seen:
            problems.append(f":FILES 重复条目: {entry}")
        seen.add(entry)
        if resolve_entry(pkg_dir, entry) is None:
            problems.append(f":FILES 文件不存在: {entry}")
    listed = {resolve_entry(pkg_dir, e) for e in entries}
    listed.discard(None)
    unlisted = sorted(
        p.name
        for p in pkg_dir.glob("*.lsp")
        if p.name != "pkg.lsp" and p.resolve() not in {x.resolve() for x in listed}
    )
    if unlisted:
        problems.append("未登记到 :FILES 的 .lsp: " + ", ".join(unlisted))
    return meta, entries, problems


def check_version(pkg_dir: Path, version: str | None):
    problems = []
    readme = pkg_dir / "README.md"
    if not readme.is_file():
        return ["缺少 README.md"]
    text = readme.read_text(encoding="utf-8", errors="replace")
    found = []
    m = re.search(r"^\|\s*版本\s*\|\s*`?([^|`\s]+)`?\s*\|", text, re.M)
    if m:
        found.append(("基本信息表", m.group(1)))
    m = re.search(r"^-\s*版本[:：]\s*`?([^\s`]+)`?\s*$", text, re.M)
    if m:
        found.append(("作者段", m.group(1)))
    if not found:
        problems.append("README 未找到版本字段")
    for where, ver in found:
        if version and ver != version:
            problems.append(f"README {where} 版本 {ver} != pkg.lsp {version}")
    return problems


def find_lint(pkg_root: Path, explicit: str | None):
    candidates = []
    if explicit:
        candidates.append(Path(explicit))
    env = os.environ.get("ATLISP_LINT_BIN")
    if env:
        candidates.append(Path(env))
    here = Path(__file__).resolve()
    # packages root -> sibling repos: <repo>/atlisp-lint/bin/atlisp-lint
    pkg_ancestors = list(here.parents)
    for ancestor in pkg_ancestors[:5]:
        candidates.append(ancestor / "atlisp-lint" / "bin" / "atlisp-lint")
        candidates.append(ancestor.parent / "atlisp-lint" / "bin" / "atlisp-lint")
    which = shutil.which("atlisp-lint")
    if which:
        candidates.append(Path(which))
    for c in candidates:
        if c.is_file():
            return c
    return None


def find_atlispcc():
    candidates = []
    env = os.environ.get("ATLISPCC_DIR")
    if env:
        candidates.append(Path(env))
    here = Path(__file__).resolve()
    for ancestor in list(here.parents)[:5]:
        candidates.append(ancestor / "atlispcc")
        candidates.append(ancestor.parent / "atlispcc")
    for c in candidates:
        if (c / "compiler" / "cli.py").is_file():
            return c
    return None


def main():
    ap = argparse.ArgumentParser(description="at-bim 发布前本地预检")
    ap.add_argument("--pkg", default=None, help="包目录（默认本脚本所在包）")
    ap.add_argument("--lint-bin", default=None, help="atlisp-lint 可执行文件路径")
    ap.add_argument("--json", action="store_true", help="输出 JSON")
    args = ap.parse_args()

    pkg_dir = (
        Path(args.pkg).resolve()
        if args.pkg
        else Path(__file__).resolve().parent.parent
    )
    packages_root = pkg_dir.parent
    results = []  # (name, status, detail)

    def add(name, ok, detail, skip=False):
        results.append(
            {
                "name": name,
                "status": "SKIP" if skip else ("PASS" if ok else "FAIL"),
                "detail": detail,
            }
        )

    # 1. pkg.lsp / :FILES
    meta, entries, problems = check_manifest(pkg_dir)
    add(
        "manifest",
        not problems,
        "; ".join(problems) if problems else f"{len(entries)} files, version={meta.get('VERSION')}",
    )
    version = meta.get("VERSION")

    # 2. README version synchronization
    problems = check_version(pkg_dir, version)
    add("readme-version", not problems, "; ".join(problems) if problems else f"README 版本 = {version}")

    # 3. atlisp-lint
    lint_bin = find_lint(packages_root, args.lint_bin)
    if lint_bin is None:
        add("lint", False, "未找到 atlisp-lint（请用 --lint-bin 或 ATLISP_LINT_BIN 指定）", skip=True)
    else:
        rc, out, err = run(
            ["node", str(lint_bin), "--src", str(pkg_dir), "--project"],
            cwd=str(packages_root),
        )
        errors = [ln for ln in (out + "\n" + err).splitlines() if ln.startswith("错误:")]
        ok = rc == 0 and not errors
        detail = (
            "0 error"
            if ok
            else f"rc={rc}, errors={len(errors)}" + (": " + errors[0] if errors else "")
        )
        add("lint", ok, detail)

    # 4. generated registries / contracts
    registry_checks = [
        ("capability-registry", "gen_capability_registry.py"),
        ("ai-work-queue", "gen_ai_work_queue.py"),
        ("compliance-rules", "gen_compliance_rules.py"),
        ("catalog", "gen_catalog.py"),
    ]
    for label, script in registry_checks:
        script_path = packages_root / "scripts" / script
        if not script_path.is_file():
            add(label, False, f"缺少脚本 {script_path}", skip=True)
            continue
        rc, out, err = run(
            [sys.executable, str(script_path), "--check"],
            cwd=str(packages_root),
        )
        msg = (out + err).strip().splitlines()
        detail = msg[-1] if msg else f"rc={rc}"
        add(label, rc == 0, detail)

    # 5. packages audit (only at-bim lines matter)
    audit_script = packages_root / "scripts" / "audit_packages.py"
    if not audit_script.is_file():
        add("audit", False, "缺少 scripts/audit_packages.py", skip=True)
    else:
        rc, out, err = run(
            [sys.executable, str(audit_script), "--json"],
            cwd=str(packages_root),
        )
        try:
            report = json.loads(out)
        except Exception:
            add("audit", False, f"无法解析审计输出 (rc={rc})")
        else:
            prefix = f"{pkg_dir.name}:"
            mine = [
                x
                for x in (report.get("errors") or []) + (report.get("warnings") or [])
                if str(x).startswith(prefix)
            ]
            add("audit", not mine, "; ".join(mine) if mine else "at-bim 0 error / 0 warning")

    # 6. release manifest generation (temp output, no repo writes)
    manifest_script = packages_root / "scripts" / "release_manifest.py"
    if not manifest_script.is_file():
        add("release-manifest", False, "缺少 scripts/release_manifest.py", skip=True)
    else:
        tmp = tempfile.mkdtemp(prefix="atbim-preflight-")
        try:
            rc, out, err = run(
                [sys.executable, str(manifest_script), str(pkg_dir), "--out", tmp],
                cwd=str(packages_root),
            )
            mf = Path(tmp) / "manifest.json"
            ok = rc == 0 and mf.is_file()
            detail = (out or err).strip() or f"rc={rc}"
            if ok:
                data = json.loads(mf.read_text(encoding="utf-8"))
                detail = f"{len(data.get('files') or [])} files -> manifest.json + SHA256SUMS.txt"
                if len(data.get("files") or []) != len(entries):
                    ok = False
                    detail += f"（与 :FILES {len(entries)} 条不一致）"
            add("release-manifest", ok, detail)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    # 7. atlispcc dry-run compilation (optional)
    compiler = find_atlispcc()
    if compiler is None:
        add("compile-dry-run", False, "未找到 atlispcc（可设 ATLISPCC_DIR）", skip=True)
    else:
        rc, out, err = run(
            [sys.executable, "-m", "compiler.cli", "project", str(pkg_dir), "--dry-run", "--json"],
            cwd=str(compiler),
        )
        try:
            data = json.loads(out)
            rows = data.get("files") or data.get("results") or []
            bad = [r for r in rows if r.get("status") in ("failed", "error", "missing")]
        except Exception:
            add("compile-dry-run", False, f"无法解析 atlispcc 输出 (rc={rc})")
        else:
            add(
                "compile-dry-run",
                rc == 0 and not bad,
                f"{len(rows)} files, failed={len(bad)}"
                + (f" first={bad[0]}" if bad else ""),
            )

    failed = [r for r in results if r["status"] == "FAIL"]
    skipped = [r for r in results if r["status"] == "SKIP"]

    if args.json:
        print(
            json.dumps(
                {
                    "package": pkg_dir.name,
                    "ok": not failed,
                    "results": results,
                    "failed": len(failed),
                    "skipped": len(skipped),
                },
                ensure_ascii=False,
                indent=2,
            )
        )
    else:
        for r in results:
            print(f"{r['status']:<4} {r['name']}: {r['detail']}")
        print(
            f"release-preflight[{pkg_dir.name}]: "
            f"{'OK' if not failed else 'FAIL'} "
            f"(pass={len(results) - len(failed) - len(skipped)} "
            f"fail={len(failed)} skip={len(skipped)})"
        )
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
