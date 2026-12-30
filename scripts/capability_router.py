#!/usr/bin/env python3
"""Route @lisp AI capability calls by registry maturity/evidence.

Decision policy (see docs/capability-governance.json):
  verified       -> allow (real_cad execution degrades if real_cad layer missing)
  pilot          -> degrade to dry_run in execute mode unless --allow-pilot
  reference_only -> reject in execute mode unless --allow-reference (then dry_run)
  blocked        -> reject always
Unregistered capabilities, interactive entries in automated routes, unknown
requirements or rejected dependencies are rejected; degraded dependencies
degrade the parent capability.

Usage:
  python3 scripts/capability_router.py --capability at-edit:ai-square --environment real_cad --mode execute --json
  python3 scripts/capability_router.py --capability at-site:ai-site-export --environment ci --json
  python3 scripts/capability_router.py --capability at-library:ai-make-sld --json
Exit 0 = allow/degrade, 1 = reject.
"""
from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
REGISTRY = ROOT / "docs" / "capability-registry.json"
MATURITIES = ("verified", "pilot", "reference_only", "blocked")
ENV_ALIASES = {
    "offline": "offline", "local": "offline",
    "ci": "ci", "test": "ci",
    "real_cad": "real_cad", "realcad": "real_cad", "cad": "real_cad",
    "real": "real_cad", "production": "real_cad",
}
MODES = ("execute", "dry_run", "read")


def load_registry(path=None) -> dict:
    p = Path(path) if path else REGISTRY
    return json.loads(p.read_text(encoding="utf-8"))


def normalize_environment(environment) -> str:
    key = str(environment or "ci").strip().lower().replace("-", "_")
    return ENV_ALIASES.get(key, key)


def _entry_index(registry) -> dict:
    if isinstance(registry, dict):
        entries = registry.get("entries") or []
    elif isinstance(registry, list):
        entries = registry
    else:
        entries = []
    return {e.get("name"): e for e in entries if isinstance(e, dict) and e.get("name")}


def route_capability(capability: str, registry=None, *, environment: str = "ci",
                     mode: str = "execute", allow_pilot: bool = False,
                     allow_reference: bool = False, allow_interactive: bool = False,
                     _stack=None) -> dict:
    """Return a structured routing decision for one capability."""
    if registry is None:
        registry = load_registry()
    entries = _entry_index(registry)
    env = normalize_environment(environment)
    mode = str(mode or "execute").strip().lower().replace("-", "_")
    stack = list(_stack or [])
    if mode not in MODES:
        return {
            "capability": capability, "found": False, "decision": "reject",
            "environment": env, "mode": mode,
            "reason": f"非法执行模式 {mode!r}（允许：{', '.join(MODES)}）",
        }
    entry = entries.get(capability)
    if entry is None:
        return {
            "capability": capability, "found": False, "decision": "reject",
            "environment": env, "mode": mode,
            "reason": f"未知能力 {capability!r}（未登记于 capability registry）",
        }

    base = {
        "capability": capability,
        "found": True,
        "package": entry.get("package"),
        "maturity": entry.get("maturity", "reference_only"),
        "registered": bool(entry.get("registered", False)),
        "write": bool(entry.get("write")),
        "interactive": bool(entry.get("interactive")),
        "verification_layer": list(entry.get("verification_layer") or []),
        "requires": list(entry.get("requires") or []),
        "evidence_count": len(entry.get("evidence") or []),
        "limitations": list(entry.get("limitations") or []),
        "to_verify": list(entry.get("to_verify") or []),
        "environment": env,
        "mode": mode,
    }

    def done(decision, reason, fallback=None, dependencies=None, **extra):
        out = dict(base)
        out["decision"] = decision
        out["reason"] = reason
        if fallback is not None:
            out["fallback"] = fallback
        if dependencies is not None:
            out["dependencies"] = dependencies
        out.update(extra)
        return out

    if capability in stack:
        return done("reject", "能力依赖存在循环")
    if not entry.get("registered", False):
        return done("reject", "能力未在治理台账登记（先登记后实现）")
    maturity = entry.get("maturity", "reference_only")
    if maturity not in MATURITIES:
        return done("reject", f"未知 maturity {maturity!r}")
    if maturity == "blocked":
        reason = "; ".join(entry.get("limitations") or []) or "capability is blocked"
        return done("reject", f"能力已阻塞：{reason}")

    deps = []
    dep_degraded = []
    next_stack = stack + [capability]
    for req in entry.get("requires") or []:
        if not isinstance(req, str) or not req:
            continue
        if ":" not in req:
            # Package-level dependency (e.g. "base"): treated as present.
            deps.append({"capability": req, "decision": "allow", "reason": "package dependency"})
            continue
        sub = route_capability(
            req, registry, environment=env, mode=mode,
            allow_pilot=allow_pilot, allow_reference=allow_reference,
            allow_interactive=allow_interactive, _stack=next_stack,
        )
        deps.append({k: sub.get(k) for k in
                     ("capability", "decision", "reason", "maturity", "found") if k in sub})
        if sub.get("decision") == "reject":
            return done("reject", f"依赖能力不可用：{req}: {sub.get('reason')}",
                        dependencies=deps)
        if sub.get("decision") == "degrade":
            dep_degraded.append(req)

    if entry.get("interactive") and mode == "execute" and not allow_interactive:
        return done("reject", "交互式入口不允许用于自动执行路由", dependencies=deps)

    if maturity == "verified":
        if env == "real_cad" and "real_cad" not in (entry.get("verification_layer") or []):
            return done("degrade", "verified 但未声明 real_cad 验证层，真机执行降级为 dry_run",
                        fallback={"action": "dry_run", "capability": capability},
                        dependencies=deps)
        if dep_degraded:
            return done("degrade", f"依赖能力需降级：{', '.join(dep_degraded)}",
                        fallback={"action": "dry_run", "capability": capability},
                        dependencies=deps)
        return done("allow", "verified 且有可追溯证据", dependencies=deps)

    if maturity == "pilot":
        if mode == "execute" and not allow_pilot:
            return done("degrade", "pilot 能力默认降级为 dry_run；需显式 allow_pilot 放行",
                        fallback={"action": "dry_run", "capability": capability},
                        dependencies=deps)
        if dep_degraded:
            return done("degrade", f"依赖能力需降级：{', '.join(dep_degraded)}",
                        fallback={"action": "dry_run", "capability": capability},
                        dependencies=deps)
        return done("allow", "pilot 已按调用方策略放行/非执行模式", dependencies=deps)

    # reference_only
    if mode == "execute" and not allow_reference:
        return done("reject", "reference_only 能力无执行证据，拒绝执行；请补证据并提升 maturity",
                    dependencies=deps)
    return done("degrade", "reference_only 仅允许参考/只读/演练，降级为 dry_run",
                fallback={"action": "dry_run", "capability": capability},
                dependencies=deps)


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description="按成熟度路由 @lisp 能力")
    ap.add_argument("--capability", required=True, help="能力全名，如 at-edit:ai-square")
    ap.add_argument("--environment", default="ci", help="offline/ci/real_cad")
    ap.add_argument("--mode", default="execute", choices=MODES)
    ap.add_argument("--allow-pilot", action="store_true", help="显式允许 pilot 执行")
    ap.add_argument("--allow-reference", action="store_true", help="允许 reference_only 降级演练")
    ap.add_argument("--allow-interactive", action="store_true", help="允许交互式入口（不推荐）")
    ap.add_argument("--registry", default=str(REGISTRY))
    ap.add_argument("--json", action="store_true", help="输出 JSON 决策")
    ap.add_argument("--report", help="把路由决策 JSON 写入文件")
    args = ap.parse_args(argv)

    try:
        registry = load_registry(args.registry)
    except Exception as e:
        print(f"FAIL: 无法读取 registry: {e}", file=sys.stderr)
        return 1
    decision = route_capability(
        args.capability, registry,
        environment=args.environment, mode=args.mode,
        allow_pilot=args.allow_pilot, allow_reference=args.allow_reference,
        allow_interactive=args.allow_interactive,
    )
    if args.report:
        rp = Path(args.report)
        rp.parent.mkdir(parents=True, exist_ok=True)
        rp.write_text(json.dumps(decision, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    if args.json:
        print(json.dumps(decision, ensure_ascii=False, indent=2))
    else:
        print(f"{decision['decision'].upper()}: {args.capability} "
              f"({decision.get('maturity', 'unknown')}) - {decision.get('reason')}")
    return 0 if decision.get("decision") != "reject" else 1


if __name__ == "__main__":
    raise SystemExit(main())
