#!/usr/bin/env python3
"""@lisp packages 全项目分析器。

扫描 packages 全仓（pkg.lsp 清单、全部 .lsp 源码、README/PLAN、测试入口、
TODO/FIXME、生成物一致性），产出结构化 JSON 与可读 Markdown 分析报告。
支持 `--baseline` 对比上一次分析结果，便于“继续分析”时查看新增/已解决的问题。

用法:
  python3 scripts/analyze_project.py
  python3 scripts/analyze_project.py --json
  python3 scripts/analyze_project.py --json-out /tmp/a.json --md-out /tmp/a.md
  python3 scripts/analyze_project.py --baseline docs/project-analysis-20261231.json

只依赖 Python 标准库，不调用 CAD / 网络 / 节点工具。
"""
from __future__ import annotations

import argparse
import collections
import datetime as dt
import json
import re
import sys
from pathlib import Path

SCHEMA = "atlisp.project-analysis.v1"
ROOT = Path(__file__).resolve().parent.parent
NON_PACKAGE_DIRS = {"docs", "scripts", "tests"}
LAB_PACKAGES = {
    "aigc", "game-wzq", "helloworld", "networkx", "ocr", "qrencode",
    "svg2dxf", "youyun-plot", "acmecad2021",
}
LSP_RE = re.compile(r"^\(defun\s+([^\s()]+)", re.M)
TODO_RE = re.compile(r"\b(TODO|FIXME|HACK|XXX)\b")
OPEN_CHECKBOX_RE = re.compile(r"^\s*[-*]\s*\[\s\]\s*(.*)$")
PRIORITY_ORDER = {"P0": 0, "P1": 1, "P2": 2}
PRIORITY_WEIGHT = {"P0": 100, "P1": 10, "P2": 1}
VERSION_RE = re.compile(r"^\d+\.\d+\.\d+$")


def now_iso() -> str:
    return dt.datetime.now().astimezone().isoformat(timespec="seconds")


def tier_of(pkg: str) -> str:
    """与 gen_catalog.py / audit_packages.py 保持一致的分层判定。"""
    if pkg.startswith("at-") or pkg in ("base", "dev-tools", "dim-leader", "at-validate"):
        return "core"
    if pkg in LAB_PACKAGES:
        return "lab"
    return "vendor"


def md_escape(text: object) -> str:
    return str(text).replace("|", "\\|").replace("\n", " ").strip()


def read_text(path: Path) -> tuple[str | None, str | None]:
    """读取 UTF-8 文本；返回 (text, error)。非 UTF-8 时以替换字符继续分析。"""
    try:
        raw = path.read_bytes()
    except OSError as exc:
        return None, f"读取失败: {exc}"
    try:
        return raw.decode("utf-8"), None
    except UnicodeDecodeError as exc:
        return raw.decode("utf-8", errors="replace"), f"非 UTF-8 编码: {exc}"


def parse_meta(text: str) -> dict[str, str]:
    """解析 pkg.lsp 的元数据字段（字符串与数字标量均兼容）。"""
    meta: dict[str, str] = {}
    for key in ("NAME", "FULL-NAME", "VERSION", "CATEGORY", "REQUIRED",
                "LOCALE", "OPENSOURCE", "TIER", "DESCRIPTION"):
        m = re.search(
            r":%s\s*\.\s*(?:\"([^\"]*)\"|([^\s()]+))" % re.escape(key),
            text, re.I,
        )
        if m:
            meta[key] = (m.group(1) if m.group(1) is not None else m.group(2)).strip()
    return meta


def extract_files(text: str) -> list[str]:
    """从 :FILES 列表中提取条目。

    兼容 `(:FILES "a" "b")` 与 `(:files . ("a" "b"))` 两种写法，
    跳过注释与空白，并在列表闭合括号处结束。
    """
    m = re.search(r":FILES\b", text, re.I)
    if not m:
        return []
    files: list[str] = []
    i = m.end()
    n = len(text)
    # 跳过空白，随后可选的 . 与 ( 进入列表
    while i < n and text[i].isspace():
        i += 1
    if i < n and text[i] == ".":
        i += 1
        while i < n and text[i].isspace():
            i += 1
    depth = 0
    if i < n and text[i] == "(":
        i += 1
        depth = 1
    while i < n:
        ch = text[i]
        if ch == ";":
            nl = text.find("\n", i)
            i = n if nl == -1 else nl + 1
            continue
        if ch == '"':
            j = i + 1
            buf: list[str] = []
            while j < n:
                if text[j] == "\\" and j + 1 < n:
                    buf.append(text[j + 1])
                    j += 2
                    continue
                if text[j] == '"':
                    break
                buf.append(text[j])
                j += 1
            files.append("".join(buf))
            i = j + 1
            continue
        if ch == "(":
            if depth == 0:
                break
            depth += 1
        elif ch == ")":
            if depth > 0:
                depth -= 1
                if depth == 0:
                    break
            else:
                break
        i += 1
    return files


def file_listed(listed: list[str], base: str) -> bool:
    return base in listed or base + ".lsp" in listed


def file_entry_exists(pkg_dir: Path, entry: str) -> bool:
    direct = pkg_dir / entry
    if direct.exists():
        return True
    if "." not in Path(entry).name and (pkg_dir / (entry + ".lsp")).exists():
        return True
    return False


def scan_package(pkg_dir: Path) -> dict:
    """扫描单个应用包，返回指标与 findings。"""
    pkg = pkg_dir.name
    findings: list[dict] = []
    tier = tier_of(pkg)
    pkg_file = pkg_dir / "pkg.lsp"
    pkg_text, pkg_err = read_text(pkg_file)
    if pkg_text is None:
        findings.append({
            "id": f"pkg-unreadable:{pkg}",
            "kind": "pkg-unreadable",
            "priority": "P0",
            "package": pkg,
            "title": f"{pkg}: pkg.lsp 无法读取",
            "evidence": pkg_err or "",
            "action": "检查文件权限/编码并修复 pkg.lsp",
        })
        pkg_text = ""
    meta = parse_meta(pkg_text) if pkg_text else {}
    listed = extract_files(pkg_text) if pkg_text else []
    name = meta.get("NAME", "")
    version = meta.get("VERSION", "")

    # 元数据检查
    missing_required = [k for k in ("NAME", "VERSION") if not meta.get(k)]
    if not listed:
        missing_required.append("FILES")
    if name and name != pkg:
        missing_required.append(f"NAME({name}!={pkg})")
    if missing_required:
        findings.append({
            "id": f"metadata-required:{pkg}",
            "kind": "metadata-required",
            "priority": "P0",
            "package": pkg,
            "title": f"{pkg}: pkg.lsp 关键元数据缺失或不一致",
            "evidence": "缺失/不一致: " + ", ".join(missing_required),
            "action": "补全 :NAME/:VERSION/:FILES 并确保 :NAME 与目录名一致",
        })
    incomplete = [k for k in ("CATEGORY", "DESCRIPTION") if not meta.get(k)]
    if incomplete:
        findings.append({
            "id": f"metadata-incomplete:{pkg}",
            "kind": "metadata-incomplete",
            "priority": "P2",
            "package": pkg,
            "title": f"{pkg}: pkg.lsp 缺少描述性元数据",
            "evidence": "缺少: " + ", ".join(incomplete),
            "action": "按包实际用途补充 :CATEGORY 与 :DESCRIPTION",
        })
    if version and not VERSION_RE.match(version):
        findings.append({
            "id": f"metadata-version:{pkg}",
            "kind": "metadata-version",
            "priority": "P2",
            "package": pkg,
            "title": f"{pkg}: 版本号格式不规范（{version}）",
            "evidence": "期望 x.y.z 三段数字版本",
            "action": "修正 :VERSION 为 x.y.z",
        })

    # FILES 落盘检查
    missing_sources: list[str] = []
    missing_resources: list[str] = []
    for entry in listed:
        if file_entry_exists(pkg_dir, entry):
            continue
        ext = Path(entry).suffix.lower()
        if ext and ext != ".lsp":
            missing_resources.append(entry)
        else:
            missing_sources.append(entry)
    if missing_sources:
        findings.append({
            "id": f"files-missing-source:{pkg}",
            "kind": "files-missing-source",
            "priority": "P0",
            "package": pkg,
            "title": f"{pkg}: :FILES 声明的源码文件缺失",
            "evidence": "缺失: " + ", ".join(sorted(missing_sources)[:8]),
            "action": "补齐源码文件或从 :FILES 中移除不存在条目",
        })
    if missing_resources:
        findings.append({
            "id": f"files-missing-resource:{pkg}",
            "kind": "files-missing-resource",
            "priority": "P1",
            "package": pkg,
            "title": f"{pkg}: :FILES 声明的资源文件缺失",
            "evidence": "缺失: " + ", ".join(sorted(set(missing_resources))[:8]),
            "action": "补齐资源文件或确认是否为可选外部依赖",
        })

    # 源码扫描
    lsp_files = sorted(
        (p for p in pkg_dir.iterdir() if p.is_file() and p.suffix.lower() == ".lsp"),
        key=lambda p: p.name,
    )
    bases = [p.stem for p in lsp_files]
    encoding_bad: list[str] = []
    defuns: list[str] = []
    ai_names: list[str] = []
    commands = 0
    line_total = 0
    todos: list[dict] = []
    for src in lsp_files:
        if src.name == "pkg.lsp":
            # pkg.lsp 编码问题单独记录
            if pkg_err and pkg_err.startswith("非 UTF-8"):
                encoding_bad.append(src.name)
            continue
        code, err = read_text(src)
        if code is None:
            encoding_bad.append(f"{src.name}({err})")
            continue
        if err:
            encoding_bad.append(src.name)
        lines = code.splitlines()
        line_total += len(lines)
        names = LSP_RE.findall(code)
        defuns.extend(names)
        ai_names.extend(n for n in names if re.search(r"(^|:)ai-", n))
        commands += sum(1 for n in names if n.lower().startswith("c:"))
        for lineno, line in enumerate(lines, 1):
            for m in TODO_RE.finditer(line):
                todos.append({
                    "file": src.name,
                    "line": lineno,
                    "tag": m.group(1),
                    "text": line.strip()[:120],
                })
    if encoding_bad:
        findings.append({
            "id": f"pkg-encoding:{pkg}",
            "kind": "pkg-encoding",
            "priority": "P0",
            "package": pkg,
            "title": f"{pkg}: 存在非 UTF-8 源码文件",
            "evidence": "文件: " + ", ".join(sorted(set(encoding_bad))[:8]),
            "action": "转换为 UTF-8 编码（CAD 中 GB2312/ANSI 会导致括号匹配错乱）",
        })

    # 未列入 FILES 的源码（排除 test*.lsp / pkg.lsp）
    unlisted = [
        b for b in bases
        if b != "pkg" and not b.lower().startswith("test") and not file_listed(listed, b)
    ]
    if unlisted:
        findings.append({
            "id": f"unlisted-source:{pkg}",
            "kind": "unlisted-source",
            "priority": "P2",
            "package": pkg,
            "title": f"{pkg}: {len(unlisted)} 个 .lsp 未列入 :FILES（不会随包安装）",
            "evidence": "文件: " + ", ".join(sorted(unlisted)[:8]),
            "action": "确认是否应加入 :FILES，或归档/删除无用源码",
        })

    # 文档与计划
    has_readme = (pkg_dir / "README.md").is_file() or (pkg_dir / "README.org").is_file()
    if not has_readme:
        findings.append({
            "id": f"missing-readme:{pkg}",
            "kind": "missing-readme",
            "priority": "P1",
            "package": pkg,
            "title": f"{pkg}: 缺少 README",
            "evidence": "未找到 README.md / README.org",
            "action": "补充包功能、命令与 AI 调用入口说明",
        })
    plan_path = pkg_dir / "PLAN.md"
    has_plan = plan_path.is_file()
    open_plan_items: list[str] = []
    if has_plan:
        plan_text, _ = read_text(plan_path)
        for line in (plan_text or "").splitlines():
            m = OPEN_CHECKBOX_RE.match(line)
            if m:
                open_plan_items.append(m.group(1).strip()[:100])
        if open_plan_items:
            findings.append({
                "id": f"plan-open:{pkg}",
                "kind": "plan-open",
                "priority": "P1",
                "package": pkg,
                "title": f"{pkg}: PLAN.md 有 {len(open_plan_items)} 个未完成复选框项",
                "evidence": "；".join(open_plan_items[:3]),
                "action": "逐项确认状态：完成则勾选并补测试，放弃则记录原因",
            })
    else:
        findings.append({
            "id": f"missing-plan:{pkg}",
            "kind": "missing-plan",
            "priority": "P1",
            "package": pkg,
            "title": f"{pkg}: 缺少 PLAN.md",
            "evidence": "未找到 PLAN.md",
            "action": "按其他包格式补充现状与扩展计划",
        })

    # 测试入口（与 gen_catalog 口径一致：test*.lsp 或 tests 目录）
    has_test = (
        any(p.name.lower().startswith("test") for p in lsp_files)
        or (pkg_dir / "tests").is_dir()
    )
    if not has_test and tier == "core":
        findings.append({
            "id": f"missing-tests:{pkg}",
            "kind": "missing-tests",
            "priority": "P2",
            "package": pkg,
            "title": f"{pkg}: 核心包缺少测试入口",
            "evidence": "未找到 test*.lsp 或 tests/ 目录",
            "action": "补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证",
        })

    # TODO/FIXME 技术债
    if todos:
        samples = "; ".join(
            f"{t['file']}:{t['line']} [{t['tag']}] {t['text']}" for t in todos[:3]
        )
        findings.append({
            "id": f"todo-debt:{pkg}",
            "kind": "todo-debt",
            "priority": "P2",
            "package": pkg,
            "title": f"{pkg}: {len(todos)} 处 TODO/FIXME 标记",
            "evidence": samples,
            "action": "逐项评估：实现、转 PLAN 条目或删除过时注释",
        })

    return {
        "name": pkg,
        "tier": tier,
        "version": version,
        "category": meta.get("CATEGORY", ""),
        "required": meta.get("REQUIRED", ""),
        "files": len(lsp_files),
        "lines": line_total,
        "defuns": len(defuns),
        "ai_entries": len(ai_names),
        "unique_ai_entries": len(set(ai_names)),
        "commands": commands,
        "has_readme": has_readme,
        "has_plan": has_plan,
        "open_plan_items": len(open_plan_items),
        "has_test": has_test,
        "listed_files": len(listed),
        "unlisted_files": sorted(unlisted),
        "todos": len(todos),
        "todo_samples": todos[:5],
        "findings": findings,
    }


def safe_load_json(path: Path) -> tuple[dict | None, str | None]:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return None, "missing"
    except Exception as exc:  # 包括 JSONDecodeError / UnicodeDecodeError / OSError
        return None, f"invalid: {exc}"
    if not isinstance(data, dict):
        return None, "invalid: 顶层不是 JSON 对象"
    return data, None


def analyze_artifacts(root: Path, packages: list[dict]) -> tuple[dict, list[dict]]:
    """核对生成物与源码是否一致，返回 (summary, findings)。"""
    docs = root / "docs"
    findings: list[dict] = []
    summary: dict = {}
    by_name = {p["name"]: p for p in packages}
    scanned_names = set(by_name)

    catalog_path = docs / "catalog.json"
    catalog, err = safe_load_json(catalog_path)
    if catalog is None:
        findings.append({
            "id": "artifact-catalog:missing",
            "kind": "artifact-invalid",
            "priority": "P2" if err == "missing" else "P1",
            "package": "",
            "title": "docs/catalog.json 缺失或不可读",
            "evidence": err or "",
            "action": "运行 python3 scripts/gen_catalog.py 重新生成",
        })
        summary["catalog"] = {"status": err or "missing"}
    else:
        items = catalog.get("packages")
        if not isinstance(items, list):
            findings.append({
                "id": "artifact-catalog:invalid",
                "kind": "artifact-invalid",
                "priority": "P1",
                "package": "",
                "title": "docs/catalog.json 缺少 packages 数组",
                "evidence": "packages 不是 list",
                "action": "运行 python3 scripts/gen_catalog.py 重新生成",
            })
            summary["catalog"] = {"status": "invalid"}
        else:
            cat_by_name = {
                it.get("name"): it for it in items if isinstance(it, dict) and it.get("name")
            }
            missing = sorted(scanned_names - set(cat_by_name))
            extra = sorted(set(cat_by_name) - scanned_names)
            drift: list[str] = []
            for name in sorted(scanned_names & set(cat_by_name)):
                p = by_name[name]
                c = cat_by_name[name]
                for field, actual in (
                    ("version", p["version"]),
                    ("files", p["files"]),
                    ("defuns", p["defuns"]),
                    ("ai_entries", p["ai_entries"]),
                ):
                    if c.get(field) != actual:
                        drift.append(f"{name}.{field}: {c.get(field)!r} != {actual!r}")
            if missing or extra or drift:
                findings.append({
                    "id": "artifact-catalog:stale",
                    "kind": "artifact-stale",
                    "priority": "P1",
                    "package": "",
                    "title": "docs/catalog.json 与当前源码不一致",
                    "evidence": "; ".join(
                        x for x in (
                            f"缺少包: {', '.join(missing[:6])}" if missing else "",
                            f"多出包: {', '.join(extra[:6])}" if extra else "",
                            f"字段漂移({len(drift)}): {', '.join(drift[:5])}" if drift else "",
                        ) if x
                    ),
                    "action": "运行 python3 scripts/gen_catalog.py 重新生成并复核差异",
                })
            summary["catalog"] = {
                "status": "ok" if not (missing or extra or drift) else "stale",
                "packages": len(items),
                "missing": len(missing),
                "extra": len(extra),
                "drift": len(drift),
            }

    reg_path = docs / "capability-registry.json"
    registry, err = safe_load_json(reg_path)
    if registry is None:
        findings.append({
            "id": "artifact-registry:missing",
            "kind": "artifact-invalid",
            "priority": "P2" if err == "missing" else "P1",
            "package": "",
            "title": "docs/capability-registry.json 缺失或不可读",
            "evidence": err or "",
            "action": "运行 python3 scripts/gen_capability_registry.py 重新生成",
        })
        summary["capability_registry"] = {"status": err or "missing"}
    else:
        entries = registry.get("entries")
        items = registry.get("packages")
        if not isinstance(entries, list) or not isinstance(items, list):
            findings.append({
                "id": "artifact-registry:invalid",
                "kind": "artifact-invalid",
                "priority": "P1",
                "package": "",
                "title": "docs/capability-registry.json 结构不完整",
                "evidence": "缺少 entries/packages 数组",
                "action": "运行 python3 scripts/gen_capability_registry.py 重新生成",
            })
            summary["capability_registry"] = {"status": "invalid"}
        else:
            reg_by_name = {
                it.get("name"): it for it in items if isinstance(it, dict) and it.get("name")
            }
            missing = sorted(scanned_names - set(reg_by_name))
            extra = sorted(set(reg_by_name) - scanned_names)
            drift: list[str] = []
            for name in sorted(scanned_names & set(reg_by_name)):
                p = by_name[name]
                r = reg_by_name[name]
                # registry 按唯一函数名去重，和原始 defun 计数分开比较
                for field, actual in (
                    ("version", p["version"]),
                    ("ai_entries", p["unique_ai_entries"]),
                ):
                    if r.get(field) != actual:
                        drift.append(f"{name}.{field}: {r.get(field)!r} != {actual!r}")
            if missing or extra or drift:
                findings.append({
                    "id": "artifact-registry:stale",
                    "kind": "artifact-stale",
                    "priority": "P1",
                    "package": "",
                    "title": "docs/capability-registry.json 与当前源码不一致",
                    "evidence": "; ".join(
                        x for x in (
                            f"缺少包: {', '.join(missing[:6])}" if missing else "",
                            f"多出包: {', '.join(extra[:6])}" if extra else "",
                            f"字段漂移({len(drift)}): {', '.join(drift[:5])}" if drift else "",
                        ) if x
                    ),
                    "action": "运行 python3 scripts/gen_capability_registry.py 重新生成",
                })
            meta = registry.get("meta") if isinstance(registry.get("meta"), dict) else {}
            unregistered = meta.get("unregistered_count", 0)
            if isinstance(unregistered, int) and unregistered > 0:
                findings.append({
                    "id": "governance-unregistered",
                    "kind": "governance-gap",
                    "priority": "P1",
                    "package": "",
                    "title": f"能力治理台账有 {unregistered} 个未登记的 ai-* 入口",
                    "evidence": f"meta.unregistered_count={unregistered}",
                    "action": "在 docs/capability-governance.json 登记并重新生成 registry",
                })
            planned = registry.get("planned_entries")
            planned_names = [
                e.get("name") for e in planned
                if isinstance(e, dict) and e.get("name")
            ] if isinstance(planned, list) else []
            if planned_names:
                findings.append({
                    "id": "planned-capability",
                    "kind": "planned-capability",
                    "priority": "P2",
                    "package": "",
                    "title": f"能力治理台账有 {len(planned_names)} 个已登记计划能力待实现",
                    "evidence": "计划入口: " + ", ".join(planned_names[:8]),
                    "action": "按 docs/capability-governance.json 的 to_verify 实现入口并补充离线/真机证据",
                })
            summary["capability_registry"] = {
                "status": "ok" if not (missing or extra or drift) else "stale",
                "packages": len(items),
                "entries": len(entries),
                "planned_entries": len(registry.get("planned_entries") or []),
                "register_mismatch": len(missing) + len(extra) + len(drift),
                "maturity_counts": meta.get("maturity_counts") or {},
                "registered": meta.get("unregistered_count", 0),
            }

    compliance_path = docs / "compliance-rules.json"
    compliance, err = safe_load_json(compliance_path)
    if compliance is None:
        findings.append({
            "id": "artifact-compliance:missing",
            "kind": "artifact-invalid",
            "priority": "P2" if err == "missing" else "P1",
            "package": "",
            "title": "docs/compliance-rules.json 缺失或不可读",
            "evidence": err or "",
            "action": "运行 python3 scripts/gen_compliance_rules.py 重新生成",
        })
        summary["compliance_rules"] = {"status": err or "missing"}
    else:
        rules = compliance.get("rules") if isinstance(compliance.get("rules"), list) else []
        pending = [
            r.get("id") for r in rules
            if isinstance(r, dict)
            and ((r.get("needs_mapping") and not str(r.get("notes") or "").strip())
                 or (r.get("status") == "example-not-verified"
                     and not str(r.get("notes") or "").strip()))
        ]
        if pending:
            findings.append({
                "id": "compliance-pending",
                "kind": "compliance-gap",
                "priority": "P1",
                "package": "",
                "title": f"合规规则有 {len(pending)} 条待映射/待校核",
                "evidence": "规则: " + ", ".join(str(x) for x in pending[:8]),
                "action": "补充规范条文/公式来源或标注示例，并重新生成规则资产",
            })
        summary["compliance_rules"] = {
            "status": "ok",
            "rules": len(rules),
            "pending": len(pending),
            "by_status": (compliance.get("summary") or {}).get("by_status", {}),
        }

    manifest_path = docs / "bench" / "drawings" / "manifest.json"
    manifest, err = safe_load_json(manifest_path)
    if manifest is None:
        findings.append({
            "id": "artifact-benchmark:missing",
            "kind": "artifact-invalid",
            "priority": "P2" if err == "missing" else "P1",
            "package": "",
            "title": "docs/bench/drawings/manifest.json 缺失或不可读",
            "evidence": err or "",
            "action": "恢复绘图/识图基准清单并运行 eval_drawings.py --validate-only",
        })
        summary["drawing_benchmark"] = {"status": err or "missing"}
    else:
        cases = manifest.get("cases") if isinstance(manifest.get("cases"), list) else []
        summary["drawing_benchmark"] = {"status": "ok", "cases": len(cases)}
        if len(cases) < 10:
            findings.append({
                "id": "benchmark-coverage",
                "kind": "benchmark-gap",
                "priority": "P1",
                "package": "",
                "title": f"识图/绘图基准用例不足（当前 {len(cases)} 个，目标 ≥10）",
                "evidence": f"manifest.cases={len(cases)}",
                "action": "补充脱敏合成/真实基准用例并登记 manifest",
            })

    queue_path = docs / "ai-work-queue.json"
    queue, err = safe_load_json(queue_path)
    if queue is None:
        findings.append({
            "id": "artifact-workqueue:missing",
            "kind": "artifact-invalid",
            "priority": "P2" if err == "missing" else "P1",
            "package": "",
            "title": "docs/ai-work-queue.json 缺失或不可读",
            "evidence": err or "",
            "action": "运行 python3 scripts/gen_ai_work_queue.py 重新生成",
        })
        summary["ai_work_queue"] = {"status": err or "missing"}
    else:
        qmeta = queue.get("meta") if isinstance(queue.get("meta"), dict) else {}
        qsum = qmeta.get("summary") if isinstance(qmeta.get("summary"), dict) else {}
        summary["ai_work_queue"] = {
            "status": "ok",
            "total": qsum.get("total", 0),
            "by_kind": qsum.get("by_kind", {}),
        }

    return summary, findings


def build_findings(packages: list[dict], artifact_findings: list[dict]) -> list[dict]:
    findings: list[dict] = []
    for p in packages:
        findings.extend(p["findings"])
    findings.extend(artifact_findings)
    findings.sort(key=lambda f: (
        PRIORITY_ORDER.get(f.get("priority"), 9),
        f.get("kind", ""),
        f.get("package", ""),
        f.get("id", ""),
    ))
    return findings


def summarize(root: Path, packages: list[dict], non_pkg: list[str],
              artifacts: dict, findings: list[dict]) -> dict:
    tiers = collections.Counter(p["tier"] for p in packages)
    by_priority = collections.Counter(f["priority"] for f in findings)
    by_kind = collections.Counter(f["kind"] for f in findings)
    todos = sum(p["todos"] for p in packages)
    open_plan = sum(p["open_plan_items"] for p in packages)
    with_test = sum(1 for p in packages if p["has_test"])
    unlisted = sum(len(p["unlisted_files"]) for p in packages)
    return {
        "packages": len(packages),
        "tiers": dict(sorted(tiers.items())),
        "non_package_dirs": sorted(non_pkg),
        "sources": {
            "files": sum(p["files"] for p in packages),
            "lines": sum(p["lines"] for p in packages),
            "defuns": sum(p["defuns"] for p in packages),
            "ai_entries": sum(p["ai_entries"] for p in packages),
            "commands": sum(p["commands"] for p in packages),
        },
        "docs": {
            "missing_readme": sorted(p["name"] for p in packages if not p["has_readme"]),
            "missing_plan": sorted(p["name"] for p in packages if not p["has_plan"]),
            "open_plan_packages": sum(1 for p in packages if p["open_plan_items"]),
            "open_plan_items": open_plan,
        },
        "tests": {
            "with_test": with_test,
            "without_test": len(packages) - with_test,
            "coverage_pct": round(with_test / len(packages) * 100, 1) if packages else 0.0,
        },
        "debt": {
            "todos": todos,
            "unlisted_files": unlisted,
        },
        "artifacts": artifacts,
        "findings": {
            "total": len(findings),
            "by_priority": {k: by_priority.get(k, 0) for k in ("P0", "P1", "P2")},
            "by_kind": dict(sorted(by_kind.items())),
        },
    }


def hotspot_score(p: dict) -> int:
    score = 0
    for f in p["findings"]:
        score += PRIORITY_WEIGHT.get(f["priority"], 1)
    score += p["open_plan_items"] * 3
    score += min(p["todos"], 20)
    return score


def build_report(root: Path, baseline_path: Path | None = None) -> dict:
    """扫描 root 生成完整分析文档（不含时间戳以外的外部依赖）。"""
    if not root.is_dir():
        raise ValueError(f"root 不是目录: {root}")
    pkg_dirs: list[Path] = []
    non_pkg: list[str] = []
    orphan_findings: list[dict] = []
    for d in sorted(root.iterdir(), key=lambda x: x.name):
        if not d.is_dir() or d.name.startswith(".") or d.name in NON_PACKAGE_DIRS:
            continue
        if (d / "pkg.lsp").is_file():
            pkg_dirs.append(d)
        else:
            non_pkg.append(d.name)
            if any(d.glob("*.lsp")):
                orphan_findings.append({
                    "id": f"orphan-dir:{d.name}",
                    "kind": "orphan-dir",
                    "priority": "P2",
                    "package": d.name,
                    "title": f"{d.name}: 目录含 .lsp 但没有 pkg.lsp",
                    "evidence": "非标准包目录，不会被包流程安装/审计",
                    "action": "补充 pkg.lsp 或移出 packages/",
                })

    packages = [scan_package(d) for d in pkg_dirs]
    artifacts, artifact_findings = analyze_artifacts(root, packages)
    findings = build_findings(packages, artifact_findings + orphan_findings)
    summary = summarize(root, packages, non_pkg, artifacts, findings)

    report = {
        "schema": SCHEMA,
        "generated_at": now_iso(),
        "root": str(root),
        "summary": summary,
        "findings": findings,
        "packages": sorted(packages, key=lambda p: p["name"]),
    }
    if baseline_path is not None:
        report["baseline"] = diff_baseline(report, load_baseline(baseline_path))
    return report


def load_baseline(path: Path) -> dict:
    if not path.is_file():
        raise ValueError(f"baseline 文件不存在: {path}")
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except Exception as exc:
        raise ValueError(f"baseline 不是有效 JSON: {path}: {exc}") from exc
    if not isinstance(data, dict) or not isinstance(data.get("findings"), list):
        raise ValueError(f"baseline 缺少 findings 数组: {path}")
    return data


def diff_baseline(current: dict, baseline: dict) -> dict:
    cur_findings = {f.get("id"): f for f in current.get("findings", []) if isinstance(f, dict)}
    prev_findings = {f.get("id"): f for f in baseline.get("findings", []) if isinstance(f, dict)}
    added = sorted(set(cur_findings) - set(prev_findings))
    resolved = sorted(set(prev_findings) - set(cur_findings))
    common = set(cur_findings) & set(prev_findings)
    changed_priority = [
        i for i in sorted(common)
        if cur_findings[i].get("priority") != prev_findings[i].get("priority")
    ]

    def metrics(rep: dict) -> dict:
        s = rep.get("summary") if isinstance(rep.get("summary"), dict) else {}
        src = s.get("sources") if isinstance(s.get("sources"), dict) else {}
        debt = s.get("debt") if isinstance(s.get("debt"), dict) else {}
        docs = s.get("docs") if isinstance(s.get("docs"), dict) else {}
        return {
            "packages": s.get("packages", 0),
            "sources_files": src.get("files", 0),
            "sources_defuns": src.get("defuns", 0),
            "ai_entries": src.get("ai_entries", 0),
            "todos": debt.get("todos", 0),
            "unlisted_files": debt.get("unlisted_files", 0),
            "open_plan_items": docs.get("open_plan_items", 0),
            "findings_total": len(rep.get("findings", [])),
        }

    cur_m = metrics(current)
    prev_m = metrics(baseline)
    deltas = {k: cur_m[k] - prev_m[k] for k in cur_m}
    return {
        "baseline_generated_at": baseline.get("generated_at"),
        "baseline_findings": len(baseline.get("findings", [])),
        "added_findings": added,
        "resolved_findings": resolved,
        "changed_priority": changed_priority,
        "metric_deltas": deltas,
    }


def render_markdown(report: dict, top: int = 15) -> str:
    s = report["summary"]
    out: list[str] = []
    out.append("# @lisp packages 全项目分析报告\n")
    out.append(f"- 生成时间：{report['generated_at']}")
    out.append(f"- 分析根目录：`{report['root']}`")
    out.append("- 分析范围：全部 `pkg.lsp` 包（源码/清单/README/PLAN/测试/TODO）"
               " + 生成物一致性（catalog / capability-registry / compliance / benchmark / work-queue）")
    out.append("- 生成命令：`python3 scripts/analyze_project.py`\n")

    out.append("## 一、总览\n")
    src = s["sources"]
    out.append("| 指标 | 数值 |")
    out.append("|---|---:|")
    out.append(f"| 标准包数量 | {s['packages']} |")
    out.append("| 分层 | " + "、".join(f"{k}={v}" for k, v in s["tiers"].items()) + " |")
    out.append(f"| 源码文件 / 行数 | {src['files']} / {src['lines']} |")
    out.append(f"| defun / AI 入口 / 命令 | {src['defuns']} / {src['ai_entries']} / {src['commands']} |")
    out.append(f"| 测试入口覆盖 | {s['tests']['with_test']}/{s['packages']}"
               f"（{s['tests']['coverage_pct']}%） |")
    out.append(f"| PLAN 未完成复选框项 | {s['docs']['open_plan_items']}"
               f"（涉及 {s['docs']['open_plan_packages']} 个包） |")
    out.append(f"| TODO/FIXME 标记 | {s['debt']['todos']} |")
    out.append(f"| 未列入 :FILES 的 .lsp | {s['debt']['unlisted_files']} |")
    out.append(f"| 发现总数（P0/P1/P2） | {s['findings']['total']}"
               f"（{s['findings']['by_priority'].get('P0', 0)}/"
               f"{s['findings']['by_priority'].get('P1', 0)}/"
               f"{s['findings']['by_priority'].get('P2', 0)}） |")
    out.append("")
    if s["non_package_dirs"]:
        out.append("非标准包目录（无 pkg.lsp，未按包统计）：" +
                   "、".join(f"`{x}`" for x in s["non_package_dirs"]) + "\n")

    if "baseline" in report:
        b = report["baseline"]
        out.append("## 二、与基线对比\n")
        out.append(f"- 基线生成时间：{b.get('baseline_generated_at') or '-'}"
                   f"（基线发现 {b.get('baseline_findings', 0)} 项）")
        out.append(f"- 新增发现：{len(b['added_findings'])} 项"
                   + ("（" + "、".join(f"`{x}`" for x in b["added_findings"][:10]) + "）"
                      if b["added_findings"] else ""))
        out.append(f"- 已解决：{len(b['resolved_findings'])} 项"
                   + ("（" + "、".join(f"`{x}`" for x in b["resolved_findings"][:10]) + "）"
                      if b["resolved_findings"] else ""))
        if b["changed_priority"]:
            out.append(f"- 优先级变化：{len(b['changed_priority'])} 项")
        deltas = b["metric_deltas"]
        non_zero = [f"{k}={v:+d}" for k, v in deltas.items() if v]
        out.append("- 指标变化：" + ("，".join(non_zero) if non_zero else "无变化"))
        out.append("")
        sec = "三"
    else:
        sec = "二"

    out.append(f"## {sec}、生成物一致性\n")
    out.append("| 生成物 | 状态 | 摘要 |")
    out.append("|---|---|---|")
    artifacts = s["artifacts"]
    cat = artifacts.get("catalog", {})
    out.append("| docs/catalog.json | {} | 包 {}、缺 {}、多 {}、漂移 {} |".format(
        md_escape(cat.get("status", "-")), cat.get("packages", "-"),
        cat.get("missing", "-"), cat.get("extra", "-"), cat.get("drift", "-")))
    reg = artifacts.get("capability_registry", {})
    out.append("| docs/capability-registry.json | {} | 包 {}、能力 {}、planned {}、漂移 {} |".format(
        md_escape(reg.get("status", "-")), reg.get("packages", "-"),
        reg.get("entries", "-"), reg.get("planned_entries", "-"),
        reg.get("register_mismatch", "-")))
    comp = artifacts.get("compliance_rules", {})
    out.append("| docs/compliance-rules.json | {} | 规则 {}、待校核 {} |".format(
        md_escape(comp.get("status", "-")), comp.get("rules", "-"),
        comp.get("pending", "-")))
    bench = artifacts.get("drawing_benchmark", {})
    out.append("| docs/bench/drawings/manifest.json | {} | case {} |".format(
        md_escape(bench.get("status", "-")), bench.get("cases", "-")))
    queue = artifacts.get("ai_work_queue", {})
    out.append("| docs/ai-work-queue.json | {} | 队列 {} 项 |".format(
        md_escape(queue.get("status", "-")), queue.get("total", "-")))
    out.append("")

    out.append("## {}、发现清单（按优先级）\n".format(
        "四" if "baseline" in report else "三"))
    if not report["findings"]:
        out.append("未发现需要处理的问题。\n")
    else:
        for priority in ("P0", "P1", "P2"):
            items = [f for f in report["findings"] if f.get("priority") == priority]
            if not items:
                continue
            out.append(f"### {priority}（{len(items)} 项）\n")
            if priority in ("P0", "P1"):
                for f in items:
                    out.append(f"- **`{f['id']}`** {f.get('title', '')}")
                    if f.get("evidence"):
                        out.append(f"  - 依据：{md_escape(f['evidence'])}")
                    if f.get("action"):
                        out.append(f"  - 建议：{md_escape(f['action'])}")
            else:
                out.append("| ID | 包 | 说明 |")
                out.append("|---|---|---|")
                for f in items:
                    out.append("| `{}` | {} | {} |".format(
                        md_escape(f["id"]), md_escape(f.get("package", "") or "-"),
                        md_escape(f.get("title", ""))))
            out.append("")

    out.append("## {}、包热点排行\n".format(
        "五" if "baseline" in report else "四"))
    ranked = sorted(report["packages"], key=lambda p: (-hotspot_score(p), p["name"]))
    ranked = [p for p in ranked if hotspot_score(p) > 0][:top]
    if not ranked:
        out.append("所有包当前无发现项。\n")
    else:
        out.append("| # | 包 | 分数 | 发现 | P0/P1/P2 | TODO | PLAN 未完成 | AI 入口 | 测试 |")
        out.append("|---:|---|---:|---:|---|---:|---:|---:|---|")
        for idx, p in enumerate(ranked, 1):
            cnt = collections.Counter(f["priority"] for f in p["findings"])
            out.append("| {} | {} | {} | {} | {}/{}/{} | {} | {} | {} | {} |".format(
                idx, md_escape(p["name"]), hotspot_score(p), len(p["findings"]),
                cnt.get("P0", 0), cnt.get("P1", 0), cnt.get("P2", 0),
                p["todos"], p["open_plan_items"], p["ai_entries"],
                "✓" if p["has_test"] else "—"))
        out.append("")
        out.append(f"> 共 {sum(1 for p in report['packages'] if p['findings'])} 个包有发现项，"
                   "完整指标见同目录 JSON。\n")

    out.append("## {}、下一步行动\n".format(
        "六" if "baseline" in report else "五"))
    top_findings = report["findings"][:12]
    if not top_findings:
        out.append("- [ ] 运行 `python3 scripts/analyze_project.py` 定期复查")
    else:
        for f in top_findings:
            out.append("- [ ] [{}] {}".format(f.get("priority", "?"), f.get("title", "")))
    out.append("- [ ] 修复后重新生成目录/能力注册/工作队列并运行 `make validate`")
    out.append("- [ ] 用 `--baseline` 对比本次结果，确认新增问题已收敛")
    out.append("")
    out.append("---")
    out.append("*本报告由 `scripts/analyze_project.py` 基于当前工作区实测生成*")
    return "\n".join(out) + "\n"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="@lisp packages 全项目分析器")
    ap.add_argument("--root", default=str(ROOT), help="packages 仓库根目录")
    ap.add_argument("--json", action="store_true", help="仅输出 JSON 到 stdout")
    ap.add_argument("--json-out", default=None, help="JSON 报告输出路径")
    ap.add_argument("--md-out", default=None, help="Markdown 报告输出路径")
    ap.add_argument("--baseline", default=None, help="上一次分析 JSON（用于对比进展）")
    ap.add_argument("--top", type=int, default=15, help="热点排行显示数量")
    args = ap.parse_args(argv)

    root = Path(args.root).resolve()
    if not root.is_dir():
        print(f"ERROR: root 不存在或不是目录: {root}", file=sys.stderr)
        return 2
    try:
        baseline_path = Path(args.baseline).resolve() if args.baseline else None
        report = build_report(root, baseline_path)
    except ValueError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        return 2

    json_text = json.dumps(report, ensure_ascii=False, indent=2) + "\n"
    md_text = render_markdown(report, top=max(1, args.top))

    if args.json_out:
        out = Path(args.json_out)
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json_text, encoding="utf-8")
    if args.md_out:
        out = Path(args.md_out)
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(md_text, encoding="utf-8")

    if args.json:
        sys.stdout.write(json_text)
    elif not args.md_out:
        sys.stdout.write(md_text)
    else:
        s = report["summary"]
        print("分析完成: {} 个包, {} 项发现 (P0={}, P1={}, P2={})".format(
            s["packages"], s["findings"]["total"],
            s["findings"]["by_priority"].get("P0", 0),
            s["findings"]["by_priority"].get("P1", 0),
            s["findings"]["by_priority"].get("P2", 0)))
        if args.json_out:
            print(f"JSON: {args.json_out}")
        print(f"Markdown: {args.md_out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
