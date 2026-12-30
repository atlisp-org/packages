# MCP / Agent 标准工作流模板（C3）

每个模板给出：输入 → 工具序列（`eval_lisp_with_result` 调用）→ 期望输出 → 失败处理。
工具名以 `mcp-server` 映射为准（目前可直接调用 `eval_lisp_with_result` 执行下列 LISP）。

| 工作流 | 文件 | 涉及包 | 输出 schema |
|---|---|---|---|
| 图纸治理审查 | `drawing-governance.md` | at-validate/at-proxy/at-digital | `atlisp.governance.v1` |
| AI 识图审查（事实→规则/合规→报告） | `ai-drawing-recognition-review.md` | at-digital/at-validate/at-proxy/at-library/at-bms | `atlisp.drawing-facts.v1` + `atlisp.governance.v1` |
| AI 绘图 Spec 验证闭环 | `ai-drawing-spec-verify.md` | at-bim/at-arch/at-validate/at-digital/at-library | `atlisp.design-spec.v1` + `atlisp.drawing-facts.v1` + `atlisp.governance.v1` |
| 装配式交付 | `prefab-handover.md` | prefabricated-building/at-digital | `atlisp.prefab.v1` + `atlisp.handover.v1` |
| 数字竣工交付 | `digital-handover.md` | at-digital/at-bim/at-bms/at-site | `atlisp.handover.v1` |
| 智能建筑点位 | `bms-points.md` | at-bms | `atlisp.bms.v1` |

## MCP 工具映射清单（目标）
| 包 | 主要入口 | 对应 MCP 工具（建议/已有） |
|---|---|---|
| at-digital | `ai-extract`/`ai-export-rich`/`ai-quality-summary`/`ai-handover-build`/`ai-handover-verify`/`ai-queue-*` | `cad_eval_lisp` / `eval_lisp_with_result`；后续专用工具 `drawing_extract`、`handover_build` |
| at-validate | `ai-governance-check/json/sheet` | `governance_check`（待映射） |
| at-proxy | `ai-risk-report`/`ai-risk-json` | `proxy_risk_report`（待映射） |
| at-bim | `ai-progress-*`/`ai-clash-report`/`ai-model-diff` | `bim_clash_report`/`bim_model_diff`（待映射） |
| at-library | `ai-audit-drawing`/`ai-reuse-report` | `library_audit`（已有） |
| at-bms | `ai-point-list`/`ai-device-ledger`/`ai-export` | `bms_export`（待映射） |
| at-site | `ai-tower-crane`/`ai-site-export` | `site_export`/`cad_eval_lisp` |

## AI 识图/绘图标准工具（P0/P1）

| MCP 工具 | 用途 | 包侧对应入口 / 契约 |
|---|---|---|
| `drawing_extract_facts` | 抽取图纸事实（只读） | `at-digital:ai-extract` → `atlisp.drawing-facts.v1` |
| `drawing_check_rules` | 规则/合规检查（只读） | `at-validate:ai-governance-check/json` → `atlisp.governance.v1`；规则见 `docs/compliance-rules.json` |
| `design_spec_validate` | 校验绘图中间规格 | `scripts/validate_schemas.py` → `atlisp.design-spec.v1` |
| `design_spec_apply` | 按 Spec 执行绘图（写，需审批/事务） | at-bim/at-arch/at-library 等 `ai-*`（查 `docs/capability-registry.json`） |
| `drawing_verify` | 执行后事实/规则复核 | `drawing_extract_facts` + `drawing_check_rules` |
| `drawing_diff` | 前后事实差异与回滚判定 | 两份 `atlisp.drawing-facts.v1` 对比 |

> 可用入口、参数与写/交互标记以 `docs/capability-registry.json`（`atlisp.capability.v1`）为准。
> 能力成熟度/证据以 `docs/capability-governance.json` 为准；`scripts/capability_router.py` 按 maturity 返回 allow/degrade/reject（仅 `verified` 可直接执行）。

> 失败处理统一：先检查包版本/加载状态，再检查空图/选择集/文件存在/路径可写；
> 返回 nil 时读取 CAD 输出的 princ 原因；不要重试交互式命令（会等待输入）。
