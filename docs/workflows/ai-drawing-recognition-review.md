# 工作流：AI 识图 → 事实 → 规则/合规 → 审查报告

> 目标：把图纸识图结论、合规问题与证据串成可复核的报告；**只读**，不修改图纸。
> 结果统一标注「自检，不替代专业审查」。规则阈值参考 `docs/compliance-rules.json`，
> 能力入口来自 `docs/capability-registry.json`（schema `atlisp.capability.v1`）。

## 1. 输入

- 当前图纸（可选选择集 `ss`，默认全图）；`units`/比例等元数据由 facts 抽取。
- 可选规则来源：`profile`（`arch/struct/mep/elec/plumb`，示例值待专业校核）、
  自定义治理规则表/文件路径 `rules`、关系规则表。
- 可选 `include_proxy`（代理风险）、`include_quality`（数据质量）、
  `include_bms`（智能建筑点位校验）等附加检查。

## 2. MCP 工具序列

> 标准工具名以 `mcp-server` 为准；尚未暴露的专用工具可先用
> `eval_lisp_with_result` 执行下列对应 LISP 入口（均为无交互 `ai-*`）。

| 步骤 | MCP 工具 | 参数（建议） | 对应 LISP 回退入口 |
|---|---|---|---|
| 1. 抽取事实 | `drawing_extract_facts` | `{"ss": null, "detail": 1}` | `(at-digital:ai-extract nil nil)` / `(at-digital:ai-export-rich nil path nil)` |
| 2. 规则/合规检查 | `drawing_check_rules` | `{"profile":"arch","include_proxy":true,"include_quality":true}` | `(at-validate:ai-governance-json opts)` / `(at-validate:ai-governance-check opts)` |
| 3. 结构化问题清单（可选） | `drawing_check_rules`（同源）或 `eval_lisp_with_result` | `{"rules": null, "ss": null}` | `(at-validate:ai-review-items nil nil)` |
| 4. 关系规则/消防检查（可选） | `eval_lisp_with_result` | 规则表/参数 | `(at-validate:ai-relation-check rules nil)` / `(at-validate:ai-fire-check params)` |
| 5. 代理风险（可选） | `eval_lisp_with_result` | `{"sel": null, "opts": null}` | `(at-proxy:ai-risk-report nil nil)` / `(at-proxy:ai-risk-json nil nil)` |
| 6. 图块合规/复用（可选） | `eval_lisp_with_result` | — | `(at-library:ai-audit-drawing)` / `(at-library:ai-reuse-report nil)` |
| 7. 点位校验（可选） | `eval_lisp_with_result` | `{"ss": null, "opts": null}` | `(at-bms:ai-validation nil nil)` |

LISP 示例（完整规则/附加检查）：

```lisp
;; 1) 统一事实（写入 atlisp.drawing-facts.v1 结构）
(setq facts (at-digital:ai-extract nil '(("detail" . 1) ("quality" . T))))
;; 2) 治理/合规检查（atlisp.governance.v1，含 summary/violations/skipped）
(setq gov (at-validate:ai-governance-check
           '(("profile" . "arch") ("include-proxy" . T) ("include-quality" . T))))
;; 3) 结构化问题项（便于逐条定位/复制）
(setq items (at-validate:ai-review-items nil nil))
;; 4) 可选：代理风险与图块审查
(setq risk (at-proxy:ai-risk-report nil nil))
(setq audit (at-library:ai-audit-drawing))
```

## 3. 期望输出

- **识图事实**：`atlisp.drawing-facts.v1`
  （见 `docs/schemas/atlisp.drawing-facts.v1.schema.json`）：`summary`、`frames`、
  `layers`（含颜色/线型/开关/冻结/线宽）、`entities`（含 bbox/geometry/lineweight）、
  `blocks`、`texts`、`tables`、`dimensions`、`rooms`/`doors`/`windows`/`grids`、
  `issues[]`（每条含 `rule_id/severity/message/evidence/source/confidence`，内置图签缺字段、
  图签日期非法 `GOV-TITLE-DATE`、图层 0 图元提醒）。
- **合规报告**：`atlisp.governance.v1`
  （见 `docs/schemas/atlisp.governance.v1.schema.json`）：`summary.total/score/by_rule/by_code`、
  `violations`、可选 `proxy`/`quality`/`skipped`。
- **代理风险（可选）**：`atlisp.proxy-risk.v1`；图块审查/复用为对应 JSON/alist。
- **合并审查报告（建议）**：保留 facts 与 governance 两份原始结果 + 由 `issues[]`
  归并的审查摘要；每条问题必须能追溯到 `handle`/图层/规则 `rule_id` 与规则出处
  （`docs/compliance-rules.json` 的 `source_file`/`status`）。
- 所有报告末尾注明：「自检结果，不替代专业审查/审签；示例规则阈值须按项目与现行规范校核」。

## 4. 失败处理

- 未加载包/函数不存在：先按 `docs/capability-registry.json` 检查入口并安装/加载对应包
  （如 `install_package`）；不要调用 `C:`/交互命令（`getpoint`/`ui:input`/DCL 会挂起）。
- 空图或选择集为空：facts 返回零计数；检查前先判断 `summary.entity_count`，
  空图直接输出「无实体」而非伪造结论。
- 未知 `profile`：`at-validate:ai-governance-check` 返回默认规则并在 `skipped`/`princ`
  说明；确认可用 profile 列表 `at-validate:governance-profiles`。
- 规则文件缺失/JSON 损坏：回退内置示例规则并记录来源；不要静默当作通过。
- 代理实体解码失败/非文字代理：进入 `risk_level=high`、`review_list`（原因
  `decode-failed`/`nontext-proxy`）；报告保留待人工核对项。
- 环境/路径不可写：报告仅返回内存 JSON；写文件失败时保留原结果并提示权限/目录问题。
- 部分能力失败（proxy/quality/bms）：保留在 `skipped`，不阻塞主流程；不要无限重试。

## 5. 人工审批与自检声明

- 本工作流**只读**（`drawing_extract_facts`/`at-validate:*`/`at-proxy:*`/`at-library:ai-*`
  均不修改图纸），无需写入审批；但任何依据报告进行的**改图/替换块/修复**必须另走
  「AI 绘图 Spec → 验证」工作流并经人工确认。
- 规则问题清单仅供专业负责人复核；示例阈值（`docs/compliance-rules.json` 中
  `status=example-not-verified`、`needs_mapping=true`）不得直接作为规范强条。
- 最终输出必须带自检声明与规则来源/校核状态；涉及客户图纸时遵守本地优先与脱敏约定。
