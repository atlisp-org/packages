#!/usr/bin/env python3
"""@lisp packages 优化任务编排与执行排期器。

把 `analyze_project.py` 的项目分析结果（或实时扫描结果）转换为可执行、
可验收、去重的优化任务，并按并发上限、包冲突与依赖关系编排为执行波次：

  1. 分析：读取已有分析 JSON，或直接调用 analyze_project.build_report()；
  2. 编排：每个 finding 生成一个带优先级、评分、验收标准与校验命令的任务，
     重复 ID 去重，未知/缺失字段做保守归一化并记录 warnings；
  3. 排期：按优先级/评分稳定排序后分波，同一包或共享生成物不得并发，
     同包后序任务显式依赖前序任务；超 `--max-tasks` 的任务进入 deferred；
  4. 输出：结构化 JSON（atlisp.optimization-plan.v1）与可读 Markdown。

用法:
  python3 scripts/orchestrate_optimization.py
  python3 scripts/orchestrate_optimization.py --analysis docs/project-analysis-20270101.json
  python3 scripts/orchestrate_optimization.py --json --max-parallel 6 --max-tasks 20
  python3 scripts/orchestrate_optimization.py --json-out /tmp/plan.json --md-out /tmp/plan.md

只依赖 Python 标准库，不调用 CAD / 网络 / 节点工具，不修改被分析仓库。
"""
from __future__ import annotations

import argparse
import collections
import datetime as dt
import json
import os
import re
import sys
from pathlib import Path

SCHEMA = "atlisp.optimization-plan.v1"
ROOT = Path(__file__).resolve().parent.parent
PRIORITY_ORDER = {"P0": 0, "P1": 1, "P2": 2}
PRIORITY_BASE = {"P0": 1000, "P1": 500, "P2": 100}
PACKAGE_RE = re.compile(r"^[A-Za-z0-9._-]+$")

# kind -> (评分加成, 验收标准, 工作量)
KIND_TEMPLATES: dict[str, tuple[int, str, str]] = {
    "artifact-stale": (
        60,
        "重新生成对应生成物并通过一致性校验；不包含无关内容的意外漂移",
        "S",
    ),
    "artifact-invalid": (
        55,
        "恢复/重新生成损坏或缺失的生成物，并确认分析器不再报告该项",
        "S",
    ),
    "governance-gap": (
        60,
        "在能力治理台账登记缺口并重新生成 registry，--check 通过",
        "M",
    ),
    "compliance-gap": (
        50,
        "为规则补充带来源的映射/校核说明或标记为示例，合规生成物 --check 通过",
        "M",
    ),
    "planned-capability": (
        40,
        "实现已登记计划能力入口并补齐离线/真机证据，registry --check 通过",
        "L",
    ),
    "benchmark-gap": (
        35,
        "补充基准用例并登记 manifest，eval_drawings --validate-only/--self-test 通过",
        "M",
    ),
    "pkg-encoding": (
        65,
        "源码转换为 UTF-8 且括号匹配、lint 通过；不改变业务逻辑",
        "S",
    ),
    "pkg-unreadable": (
        55,
        "修复 pkg.lsp 可读性并能被目录/审计脚本正确解析",
        "S",
    ),
    "metadata-required": (
        55,
        ":NAME/:VERSION/:FILES 完整且与目录一致，audit/validate 通过",
        "S",
    ),
    "files-missing-source": (
        60,
        "补齐 :FILES 声明源码或移除不存在条目，validate 通过",
        "M",
    ),
    "files-missing-resource": (
        45,
        "补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验",
        "M",
    ),
    "metadata-incomplete": (
        25,
        "补充包描述性元数据且与包实际用途一致",
        "S",
    ),
    "metadata-version": (
        20,
        ":VERSION 修正为 x.y.z 三段数字版本",
        "S",
    ),
    "missing-readme": (
        35,
        "补充 README，说明功能、命令与 AI 调用入口",
        "M",
    ),
    "plan-open": (
        30,
        "逐项确认 PLAN 复选框：完成则勾选并补证据，放弃则记录原因",
        "M",
    ),
    "missing-plan": (
        30,
        "按既有模板补充 PLAN.md（现状/计划/验证）",
        "S",
    ),
    "missing-tests": (
        20,
        "补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过",
        "M",
    ),
    "unlisted-source": (
        20,
        "确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装",
        "S",
    ),
    "todo-debt": (
        15,
        "逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释",
        "S",
    ),
    "orphan-dir": (
        10,
        "补充 pkg.lsp 纳入包流程，或移出 packages/ 并记录影响",
        "S",
    ),
}
DEFAULT_TEMPLATE = (
    20,
    "按 finding 建议完成修复并重新运行分析器确认该项消除",
    "M",
)

SCHEMA_ARTIFACT_COMMANDS: dict[str, list[str]] = {
    "catalog": [
        "python3 scripts/gen_catalog.py",
        "python3 scripts/audit_packages.py",
    ],
    "registry": [
        "python3 scripts/gen_capability_registry.py",
        "python3 scripts/gen_capability_registry.py --check",
    ],
    "compliance": [
        "python3 scripts/gen_compliance_rules.py",
        "python3 scripts/gen_compliance_rules.py --check",
    ],
    "benchmark": [
        "python3 scripts/eval_drawings.py --validate-only",
        "python3 scripts/eval_drawings.py --self-test",
    ],
    "workqueue": [
        "python3 scripts/gen_ai_work_queue.py",
        "python3 scripts/gen_ai_work_queue.py --check",
    ],
}

SHARED_CONFLICT = "shared:artifacts"


def now_iso() -> str:
    return dt.datetime.now().astimezone().isoformat(timespec="seconds")


def md_escape(text: object) -> str:
    return str(text).replace("|", "\\|").replace("\n", " ").strip()


def safe_package(value: object) -> str:
    """只接受单段安全包目录名，避免将外部输入拼进命令。"""
    pkg = str(value or "").strip()
    if not pkg or pkg in (".", "..") or not PACKAGE_RE.match(pkg):
        return ""
    return pkg


def clean_text(value: object, limit: int = 4000) -> str:
    s = re.sub(r"[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]+", " ", str(value or ""))
    s = re.sub(r"\s+", " ", s).strip()
    return s[:limit]


def artifact_kind_of(finding: dict) -> str:
    fid = str(finding.get("id") or "")
    kind = str(finding.get("kind") or "")
    if kind in ("artifact-stale", "artifact-invalid"):
        for key in ("catalog", "registry", "compliance", "benchmark", "workqueue"):
            if key in fid:
                return key
        action = str(finding.get("action") or "")
        for key, cmd in (
            ("catalog", "gen_catalog.py"),
            ("registry", "gen_capability_registry.py"),
            ("compliance", "gen_compliance_rules.py"),
            ("benchmark", "eval_drawings.py"),
            ("workqueue", "gen_ai_work_queue.py"),
        ):
            if cmd in action:
                return key
    return ""


def commands_for(finding: dict) -> list[str]:
    kind = str(finding.get("kind") or "")
    pkg = safe_package(finding.get("package"))
    cmds: list[str] = []
    art = artifact_kind_of(finding)
    if art:
        cmds.extend(SCHEMA_ARTIFACT_COMMANDS.get(art, []))
    elif kind in ("governance-gap", "planned-capability"):
        cmds.extend([
            "python3 scripts/gen_capability_registry.py",
            "python3 scripts/gen_capability_registry.py --check",
        ])
    elif kind in ("orphan-dir",):
        cmds.append("python3 scripts/audit_packages.py")
    elif pkg:
        cmds.append(f"./validate-all.sh {pkg} --no-audit")
    elif kind:
        cmds.append("python3 scripts/analyze_project.py --json")
    if cmds and "git diff --check" not in cmds:
        cmds.append("git diff --check")
    return cmds


def package_scope(finding: dict) -> str:
    pkg = safe_package(finding.get("package"))
    if pkg:
        return f"packages/{pkg}"
    art = artifact_kind_of(finding)
    if art:
        return f"docs/{art}"
    kind = str(finding.get("kind") or "")
    if kind in ("governance-gap", "planned-capability"):
        return "docs/capability-registry.json"
    if kind == "compliance-gap":
        return "docs/compliance-rules.json"
    if kind == "benchmark-gap":
        return "docs/bench/drawings/manifest.json"
    return "docs"


def task_from_finding(finding: dict, warnings: list[str]) -> dict | None:
    if not isinstance(finding, dict):
        warnings.append("跳过非对象 finding")
        return None
    fid = clean_text(finding.get("id"), 200)
    if not fid:
        warnings.append("跳过缺少 id 的 finding")
        return None
    raw_priority = str(finding.get("priority") or "").strip().upper()
    if raw_priority not in PRIORITY_ORDER:
        if raw_priority:
            warnings.append(f"{fid}: 非法优先级 {raw_priority!r}，按 P2 处理")
        raw_priority = "P2"
    kind = clean_text(finding.get("kind"), 80) or "unknown"
    title = clean_text(finding.get("title"), 300) or fid
    action = clean_text(finding.get("action"), 500)
    evidence = clean_text(finding.get("evidence"), 1000)
    pkg = safe_package(finding.get("package"))
    bonus, acceptance, effort = KIND_TEMPLATES.get(kind, DEFAULT_TEMPLATE)
    score = PRIORITY_BASE.get(raw_priority, 100) + bonus
    # 包任务按包互斥；共享生成物任务带通配锁，不能与任何包任务并发
    conflicts = [f"pkg:{pkg}"] if pkg else [SHARED_CONFLICT, "*"]
    return {
        "id": f"opt:{fid}",
        "finding_id": fid,
        "kind": kind,
        "priority": raw_priority,
        "package": pkg,
        "scope": package_scope(finding),
        "title": title,
        "action": action,
        "evidence": evidence,
        "acceptance": acceptance,
        "effort": effort,
        "score": score,
        "commands": commands_for(finding),
        "conflicts": conflicts,
        "depends_on": [],
        "wave": 0,
        "statement": "planned",
    }


def normalize_findings(raw_findings: object, warnings: list[str]) -> list[dict]:
    if not isinstance(raw_findings, list):
        raise ValueError("分析结果缺少 findings 数组")
    findings: list[dict] = []
    seen: set[str] = set()
    for item in raw_findings:
        if not isinstance(item, dict):
            warnings.append("跳过非对象 finding")
            continue
        fid = clean_text(item.get("id"), 200)
        if not fid:
            warnings.append("跳过缺少 id 的 finding")
            continue
        if fid in seen:
            warnings.append(f"重复 finding id 已去重: {fid}")
            continue
        seen.add(fid)
        findings.append(item)
    return findings


def build_tasks(findings: list[dict], warnings: list[str]) -> list[dict]:
    tasks: list[dict] = []
    for finding in findings:
        task = task_from_finding(finding, warnings)
        if task is not None:
            tasks.append(task)
    # 同包任务按排序后顺序串行依赖，保证排期结果确定且避免并发修改同一包
    last_by_pkg: dict[str, str] = {}
    tasks.sort(key=lambda t: (PRIORITY_ORDER.get(t["priority"], 9), -t["score"], t["id"]))
    for task in tasks:
        pkg = task["package"]
        if pkg and task["kind"] != "orphan-dir":
            prev = last_by_pkg.get(pkg)
            if prev:
                task["depends_on"] = [prev]
            last_by_pkg[pkg] = task["id"]
    return tasks


def tasks_conflict(a: dict, b: dict) -> bool:
    ca = set(a.get("conflicts") or [])
    cb = set(b.get("conflicts") or [])
    if "*" in ca or "*" in cb:
        return True
    return bool(ca & cb)


def schedule_tasks(tasks: list[dict], max_parallel: int) -> list[list[dict]]:
    """按依赖与冲突把任务放入最早可执行波次。"""
    waves: list[list[dict]] = []
    wave_of: dict[str, int] = {}
    for task in tasks:
        start = 0
        for dep in task.get("depends_on") or []:
            if dep in wave_of:
                start = max(start, wave_of[dep] + 1)
        idx = start
        while True:
            while len(waves) <= idx:
                waves.append([])
            wave = waves[idx]
            if len(wave) >= max_parallel:
                idx += 1
                continue
            if any(tasks_conflict(task, other) for other in wave):
                idx += 1
                continue
            if any(task["id"] in (other.get("depends_on") or []) for other in wave):
                idx += 1
                continue
            wave.append(task)
            task["wave"] = idx + 1
            wave_of[task["id"]] = idx
            break
    return [w for w in waves if w]


def load_analysis(path: Path) -> dict:
    if not path.is_file():
        raise ValueError(f"analysis 文件不存在: {path}")
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except Exception as exc:
        raise ValueError(f"analysis 不是有效 JSON: {path}: {exc}") from exc
    if not isinstance(data, dict) or not isinstance(data.get("findings"), list):
        raise ValueError(f"analysis 缺少 findings 数组: {path}")
    return data


def run_analysis(root: Path, baseline: Path | None = None) -> dict:
    """直接复用 analyze_project 的实时扫描能力，避免两套分析口径。"""
    here = Path(__file__).resolve().parent
    if str(here) not in sys.path:
        sys.path.insert(0, str(here))
    import analyze_project  # noqa: PLC0415

    return analyze_project.build_report(root, baseline)


def build_plan(
    analysis: dict,
    *,
    root: Path,
    analysis_path: Path | None = None,
    max_parallel: int = 4,
    max_tasks: int = 0,
    priorities: list[str] | None = None,
) -> dict:
    if max_parallel < 1:
        raise ValueError("max_parallel 必须 >= 1")
    if max_tasks < 0:
        raise ValueError("max_tasks 不能为负数")
    allowed = list(priorities or ["P0", "P1", "P2"])
    for p in allowed:
        if p not in PRIORITY_ORDER:
            raise ValueError(f"未知优先级: {p}")

    warnings: list[str] = []
    findings = normalize_findings(analysis.get("findings"), warnings)

    def effective_priority(item: dict) -> str:
        p = str(item.get("priority") or "").strip().upper()
        return p if p in PRIORITY_ORDER else "P2"

    filtered = [f for f in findings if effective_priority(f) in allowed]
    tasks = build_tasks(filtered, warnings)
    deferred: list[dict] = []
    if max_tasks > 0 and len(tasks) > max_tasks:
        selected = tasks[:max_tasks]
        deferred = [
            {
                "id": t["id"],
                "finding_id": t["finding_id"],
                "priority": t["priority"],
                "package": t["package"],
                "title": t["title"],
                "reason": "max_tasks",
            }
            for t in tasks[max_tasks:]
        ]
        tasks = selected
    waves = schedule_tasks(tasks, max_parallel)
    position = 0
    for wave in waves:
        for task in wave:
            position += 1
            task["position"] = position
    tasks.sort(key=lambda t: t["position"])

    by_priority = collections.Counter(t["priority"] for t in tasks)
    by_kind = collections.Counter(t["kind"] for t in tasks)
    wave_rows = []
    for idx, wave in enumerate(waves, 1):
        wave_rows.append({
            "index": idx,
            "count": len(wave),
            "task_ids": [t["id"] for t in wave],
            "packages": sorted({t["scope"] for t in wave}),
        })

    s = analysis.get("summary") if isinstance(analysis.get("summary"), dict) else {}
    return {
        "schema": SCHEMA,
        "generated_at": now_iso(),
        "root": str(root),
        "source": {
            "analysis_schema": analysis.get("schema"),
            "analysis_generated_at": analysis.get("generated_at"),
            "analysis_path": str(analysis_path) if analysis_path else None,
            "findings": len(findings),
            "findings_scheduled_scope": len(filtered),
            "summary": {
                "packages": s.get("packages"),
                "findings_total": (s.get("findings") or {}).get("total") if isinstance(s.get("findings"), dict) else None,
            },
        },
        "policy": {
            "max_parallel": max_parallel,
            "max_tasks": max_tasks,
            "priorities": allowed,
        },
        "summary": {
            "tasks": len(tasks),
            "deferred": len(deferred),
            "waves": len(waves),
            "by_priority": {k: by_priority.get(k, 0) for k in ("P0", "P1", "P2")},
            "by_kind": dict(sorted(by_kind.items())),
            "warnings": len(warnings),
        },
        "warnings": warnings,
        "tasks": tasks,
        "waves": wave_rows,
        "deferred": deferred,
    }


def render_markdown(plan: dict, top_commands: int = 3) -> str:
    s = plan["summary"]
    src = plan["source"]
    policy = plan["policy"]
    out: list[str] = []
    out.append("# @lisp packages 优化任务编排与执行计划\n")
    out.append(f"- 生成时间：{plan['generated_at']}")
    out.append(f"- 分析根目录：`{plan['root']}`")
    if src.get("analysis_path"):
        out.append(f"- 来源分析：`{src['analysis_path']}`"
                   f"（schema={src.get('analysis_schema') or '-'}，"
                   f"生成于 {src.get('analysis_generated_at') or '-'}）")
    else:
        out.append("- 来源分析：实时扫描（analyze_project.build_report）")
    out.append(f"- 策略：max_parallel={policy['max_parallel']}、"
               f"max_tasks={policy['max_tasks'] or '不限'}、"
               f"优先级={','.join(policy['priorities'])}")
    out.append("- 生成命令：`python3 scripts/orchestrate_optimization.py`\n")

    out.append("## 一、总览\n")
    out.append("| 指标 | 数值 |")
    out.append("|---|---:|")
    out.append(f"| 分析发现数 | {src.get('findings', 0)} |")
    out.append(f"| 已编排任务 | {s['tasks']} |")
    out.append(f"| 延后任务 | {s['deferred']} |")
    out.append(f"| 执行波次 | {s['waves']} |")
    out.append(f"| P0/P1/P2 | {s['by_priority'].get('P0', 0)}/"
               f"{s['by_priority'].get('P1', 0)}/{s['by_priority'].get('P2', 0)} |")
    out.append(f"| 归一化告警 | {s['warnings']} |")
    out.append("")
    if s["by_kind"]:
        out.append("任务类型分布：" + "、".join(
            f"`{k}`={v}" for k, v in s["by_kind"].items()) + "\n")
    if plan.get("warnings"):
        out.append("### 归一化告警\n")
        for w in plan["warnings"][:20]:
            out.append(f"- {md_escape(w)}")
        out.append("")

    out.append("## 二、执行波次安排\n")
    if not plan["waves"]:
        out.append("当前没有需要执行的优化任务。\n")
    else:
        out.append("> 同一波次内任务互不冲突（不同包且不涉及共享生成物），"
                   f"可并行执行；单波并发上限 {policy['max_parallel']}。\n")
        by_id = {t["id"]: t for t in plan["tasks"]}
        for wave in plan["waves"]:
            out.append(f"### 第 {wave['index']} 波（{wave['count']} 项）\n")
            out.append("| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |")
            out.append("|---:|---|---|---|---|---|")
            for tid in wave["task_ids"]:
                t = by_id[tid]
                deps = ", ".join(f"`{d}`" for d in t.get("depends_on") or []) or "—"
                out.append("| {} | {} | {} | `{}` | `{}` | {} |".format(
                    t.get("position", 0), md_escape(t["title"]), t["priority"],
                    md_escape(t["scope"]), md_escape(t["kind"]), deps))
            out.append("")

    out.append("## 三、任务清单\n")
    if not plan["tasks"]:
        out.append("无任务。\n")
    else:
        for t in plan["tasks"]:
            out.append(f"### {t.get('position', '-')}. [{t['priority']}] {t['title']}\n")
            out.append(f"- 任务 ID：`{t['id']}`")
            out.append(f"- 范围：`{t['scope']}`（包：`{t['package'] or '-'}`，工作量：{t['effort']}，评分：{t['score']}）")
            out.append(f"- 波次：第 {t['wave']} 波")
            if t.get("action"):
                out.append(f"- 建议：{md_escape(t['action'])}")
            if t.get("evidence"):
                out.append(f"- 依据：{md_escape(t['evidence'])}")
            out.append(f"- 验收标准：{md_escape(t['acceptance'])}")
            if t.get("depends_on"):
                out.append("- 依赖：" + "、".join(f"`{d}`" for d in t["depends_on"]))
            cmds = t.get("commands") or []
            if cmds:
                out.append("- 校验命令：" + "；".join(f"`{c}`" for c in cmds[:top_commands]))
            out.append("")

    numerals = ["一", "二", "三", "四", "五", "六", "七", "八", "九", "十"]
    sec = 4
    if plan["deferred"]:
        out.append(f"## {numerals[sec - 1]}、延后任务\n")
        out.append("| 任务 | 优先级 | 范围 | 原因 |")
        out.append("|---|---|---|---|")
        for d in plan["deferred"]:
            out.append("| {} | {} | `{}` | {} |".format(
                md_escape(d["title"]), d["priority"], md_escape(d["package"] or "-"), d["reason"]))
        out.append("")
        sec += 1

    out.append(f"## {numerals[sec - 1]}、执行说明\n")
    out.append("- 按波次推进：每波内并行、波间串行；同包改动合并后再进入共享生成物任务。")
    out.append("- 每个任务完成后运行其校验命令，并用 `python3 scripts/analyze_project.py "
               "--baseline <上一次分析.json>` 确认 finding 已收敛。")
    out.append("- 完成后运行 `python3 scripts/orchestrate_optimization.py` 重新编排，"
               "确认任务从计划中消失或降级。")
    out.append("- 本计划只读生成，不自动修改仓库、不推送、不执行生产数据操作。")
    out.append("")
    out.append("---")
    out.append("*本计划由 `scripts/orchestrate_optimization.py` 生成*")
    return "\n".join(out) + "\n"


def write_text_atomic(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + f".tmp.{os.getpid()}")
    try:
        tmp.write_text(text, encoding="utf-8")
        os.replace(tmp, path)
    finally:
        if tmp.exists():
            try:
                tmp.unlink()
            except OSError:
                pass


def parse_priorities(raw: str) -> list[str]:
    values = [x.strip().upper() for x in str(raw or "").split(",") if x.strip()]
    if not values:
        return ["P0", "P1", "P2"]
    return values


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="@lisp packages 优化任务编排与执行排期器")
    ap.add_argument("--root", default=str(ROOT), help="packages 仓库根目录")
    ap.add_argument("--analysis", default=None, help="已有项目分析 JSON（省略则实时扫描）")
    ap.add_argument("--baseline", default=None, help="实时扫描时用于对比的基线分析 JSON")
    ap.add_argument("--max-parallel", type=int, default=4, help="每个波次最大并行任务数（默认 4）")
    ap.add_argument("--max-tasks", type=int, default=0, help="最多编排任务数（0=不限）")
    ap.add_argument("--priorities", default="P0,P1,P2", help="纳入编排的优先级，逗号分隔")
    ap.add_argument("--json", action="store_true", help="仅输出 JSON 到 stdout")
    ap.add_argument("--json-out", default=None, help="JSON 计划输出路径")
    ap.add_argument("--md-out", default=None, help="Markdown 计划输出路径")
    args = ap.parse_args(argv)

    root = Path(args.root).resolve()
    if not root.is_dir():
        print(f"ERROR: root 不存在或不是目录: {root}", file=sys.stderr)
        return 2
    if args.max_parallel < 1:
        print("ERROR: --max-parallel 必须 >= 1", file=sys.stderr)
        return 2
    if args.max_tasks < 0:
        print("ERROR: --max-tasks 不能为负数", file=sys.stderr)
        return 2
    try:
        priorities = parse_priorities(args.priorities)
        for p in priorities:
            if p not in PRIORITY_ORDER:
                raise ValueError(f"未知优先级: {p}")
        if args.analysis:
            analysis_path = Path(args.analysis).resolve()
            analysis = load_analysis(analysis_path)
        else:
            analysis_path = None
            baseline = Path(args.baseline).resolve() if args.baseline else None
            if baseline is not None and not baseline.is_file():
                raise ValueError(f"baseline 文件不存在: {baseline}")
            analysis = run_analysis(root, baseline)
        plan = build_plan(
            analysis,
            root=root,
            analysis_path=analysis_path,
            max_parallel=args.max_parallel,
            max_tasks=args.max_tasks,
            priorities=priorities,
        )
    except ValueError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        return 2

    json_text = json.dumps(plan, ensure_ascii=False, indent=2) + "\n"
    md_text = render_markdown(plan)

    if args.json_out:
        write_text_atomic(Path(args.json_out), json_text)
    if args.md_out:
        write_text_atomic(Path(args.md_out), md_text)

    if args.json:
        sys.stdout.write(json_text)
    elif not args.md_out:
        sys.stdout.write(md_text)
    else:
        s = plan["summary"]
        print("编排完成: {} 项任务, {} 个波次, {} 项延后 (P0={}, P1={}, P2={})".format(
            s["tasks"], s["waves"], s["deferred"],
            s["by_priority"].get("P0", 0),
            s["by_priority"].get("P1", 0),
            s["by_priority"].get("P2", 0)))
        if args.json_out:
            print(f"JSON: {args.json_out}")
        if args.md_out:
            print(f"Markdown: {args.md_out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
