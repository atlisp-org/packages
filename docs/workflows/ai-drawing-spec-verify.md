# 工作流：需求 → design-spec → validate → apply → verify → diff/回滚

> 目标：把自然语言绘图需求落成 `atlisp.design-spec.v1`，经校验与人工审批后由
> at-* 包执行，再用事实/规则复核并对比差异；失败可回滚，不残留半成品。
> 结果统一标注「自检，不替代专业审查」。规范规则参考 `docs/compliance-rules.json`，
> 可用能力入口参考 `docs/capability-registry.json`。

## 1. 输入

- 用户需求文本 + 专业（`discipline`：arch/struct/mep/elec/plumb/site/interior/...）。
- 图幅/比例/图层约定（可由模板或现有图纸推导）；单位（默认 mm）与坐标原点。
- 可选目标：新建图纸（`mode=create`）或修改/标注现有图纸（`modify`/`annotate`）。
- 可选规则 `profile`、输出目录、截图复核要求。
- 写操作前必须获得**人工确认**（见 §5）。

## 2. MCP 工具序列

| 步骤 | MCP 工具 | 参数（建议） | 对应 LISP/脚本回退 |
|---|---|---|---|
| 1. 生成 Spec | （agent/LLM）或 `eval_lisp_with_result` | 需求文本 → JSON | 产出 `atlisp.design-spec.v1`，禁止 LLM 直接自由写 LISP |
| 2. 校验 Spec | `design_spec_validate` | `{"spec": <design-spec JSON>}` | `python3 scripts/validate_schemas.py` 校验 schema；`atlisp-lint` 校验目标包入口 |
| 3. 审批门 | —（人工） | 展示 intent/layers/elements/checks | 未确认不进入 apply |
| 4. 执行 Spec | `design_spec_apply` | `{"spec": <design-spec JSON>, "dry_run": false}` | 按 `elements[].type` 调 `at-bim:ai-*` / `at-arch:ai-*` / `at-library:ai-*` / `at-site:ai-*` 等无交互入口；整体包在 `UNDO Begin/End` 事务中 |
| 5. 前后事实 | `drawing_extract_facts` | `{"ss": null, "detail": 1}` | `(at-digital:ai-extract nil nil)`（apply 前后各取一份） |
| 6. 验证闭环 | `drawing_verify` | `{"spec": ..., "facts": ...}` | 重新运行 `drawing_extract_facts` + `drawing_check_rules`（`(at-validate:ai-governance-check opts)`）并核对 `spec.checks` |
| 7. 差异/回滚 | `drawing_diff` | `{"before": facts0, "after": facts1}` | 比较前后 facts 的 added/removed/changed；验证失败或人工拒绝时 `_.UNDO`/恢复副本回滚 |

执行示例（agent 侧编排，实际调用由 MCP 工具完成）：

```lisp
;; apply 前记录事务与基线
(command "_.UNDO" "Begin")
(setq facts-before (at-digital:ai-extract nil nil))
;; 按 Spec 调用已登记的无交互入口，例如：
;;   (at-bim:ai-wall pts opts) / (at-arch:ai-window pts opts) / (@pm:ai-insert-tukuang "A3" '(0 0 0) 1.0)
;; apply 后重新抽取并校验
(setq facts-after (at-digital:ai-extract nil nil))
(setq gov (at-validate:ai-governance-check '(("profile" . "arch"))))
(command "_.UNDO" "End")
;; 验证失败时改用 (command "_.UNDO" "Back") 或恢复操作前另存的副本
```

> 可用入口与参数以 `docs/capability-registry.json` 为准（`entries[]` 含 `params`/`doc`/`example`/
> `interactive`/`write`；仅调用 `interactive=false` 的 `ai-*`）。写操作入口（`write=true`）
> 必须处于审批后的事务中执行。

## 3. 期望输出

- **设计规格**：`atlisp.design-spec.v1`
  （`docs/schemas/atlisp.design-spec.v1.schema.json`）：`intent/mode/discipline/sheet/layers/
  elements/constraints/checks/provenance`。
- **校验结果**：`design_spec_validate` 返回 `valid` + `errors[]`（schema/未知元素类型/参数缺失）。
- **执行结果**：`design_spec_apply` 返回每步 `op/element/status` 与生成实体 ename/失败原因；
  失败时附回滚状态 `rolled_back=true`。
- **事实与验证**：`atlisp.drawing-facts.v1`（apply 前后各一份）+
  `atlisp.governance.v1`；`drawing_verify` 返回 `checks[]`（每项 pass/actual/expected）
  与总体 `pass`。
- **差异**：`drawing_diff` 输出前后 facts 的 `added`/`removed`/`changed` 摘要
  （可归档前后两份 facts 作为原始证据；当前未单列 diff schema）。

## 4. 失败处理

- `design_spec_validate` 失败（schema 缺字段、类型错、未知 element type/check kind）：
  **不进入 apply**；让生成方修正 Spec 或由人工补充参数后重校验。
- 目标包/函数缺失：按 `docs/capability-registry.json` 确认入口不存在或未安装；提示安装/加载，
  不猜测函数名、不调用交互命令。缺资源（图框 DWG/DCL）时包会 `princ` 原因并返回 nil。
- apply 中途失败：立即回滚（`_.UNDO` 撤销事务或恢复操作前另存副本），清理临时的半成品实体，
  记录失败步骤与 CAD 报错原文。
- verify 不通过：最多有限重试（≤2 次）修正参数后重跑；仍失败则回滚并保留失败报告。
- `drawing_diff` 出现非预期差异（多删/漏建/图层错误）：按失败处理并回滚，禁止只口头解释。
- 空图/路径不可写/选择集为空：明确返回 nil 或 `princ` 原因；不弹模态框。
- 不吞掉 CAD 错误：把 `eval_lisp_with_result` 原文报错写入报告。

## 5. 人工审批与自检声明

- **审批门**：`design_spec_apply` 属写操作，执行前必须向用户展示 Spec 的 intent、图层、
  元素数量与将调用的入口，获得明确确认；建议先 `dry_run` 检查参数与目标包，再在新图/
  副本上执行并保留 `UNDO` 回滚点。
- 变更范围限制在 Spec 声明的图层/图元；不得顺带修改未声明内容；替换/删除类操作需二次确认。
- 验证结论（facts/governance/verify/diff）均标注「自检结果，不替代专业审查」；
  `status=example-not-verified`/`needs_mapping=true` 的规则阈值须由项目专业负责人校核。
- 最终交付附：design-spec JSON、前后 facts、verify 摘要、diff 摘要与回滚记录（如有）。
