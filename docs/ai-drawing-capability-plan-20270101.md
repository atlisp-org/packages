# @lisp 识图与绘图能力提升实施计划（2027-01，worker 可执行条目）

> 上位方案：`packages/docs/ai-drawing-vision-plan.md`、`packages/docs/complete-construction-drawing-plan-20261230.md`、`packages/docs/library-reuse-drawing-plan-20261230.md`、`packages/docs/electrical-qa-skill-plan-20261231.md`。
> 目标：在既有“事实契约 + 基准集 + 施工图计划”基础上，补齐下一阶段最影响识图/绘图上限的三件事：
> 1. **统一语义事实输出**：`at-digital` 不再只有实体级抽取，能输出与 `atlisp.drawing-facts.v1` 对齐的房间/门窗/轴网/问题语义对象，并带证据、置信度、待复核项；
> 2. **置信度与复核闭环**：`at-bim`/`at-validate`/`mcp-server` 前后贯通，低置信或冲突对象进入可追踪的 `review_items`，不静默编造；
> 3. **可量化回归**：`eval_drawings.py` 增加 provenance / confidence / review_items 指标与基准用例，防止能力靠演示虚增。
> 约束：确定性算法优先；LLM/视觉只做带置信度的补充；结论均为自检，不替代专业审查；所有任务以仓库现有接口兼容与离线验证为准。

## 1. 现状与核心缺口

- `mcp-server` 的 `drawing_extract_facts` 已有 rooms/doors/windows/grids 保守启发式与 confidence，但缺少统一 `source_handles`/`review_items` 证据链；
- `packages/at-digital` 的 `ai-extract` 只到图层/块/图签/标注/文字/质量统计，尚未产出一致的语义对象层；
- `packages/at-bim` 识别入口有柱/梁/轴网/门窗，但缺统一识别置信度、来源句柄与低置信复核汇总；
- `packages/at-validate` 有规则审查与结构化问题项，但还不能消费识图语义事实生成“低置信/冲突复核清单”；
- `packages/scripts/eval_drawings.py` 有语义对象与完成度指标，但缺少 provenance 覆盖率、置信度分布/阈值和 review_items 回归指标；
- 基准集以正常合成为主，缺少 exploded block、缺图层/非标准命名、低置信歧义等负向/边界样例。

## 2. 可执行计划项

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| DV-P0-1 | at-digital 语义事实抽取（rooms/doors/windows/grids + 证据与置信度） | `at-digital/extract.lsp`：在保持 `atlisp.digital.v1` 兼容前提下，新增从实体/块/文字记录保守推导 rooms/doors/windows/grids 的语义结果（含 id/name/type/handle/layer/bbox/area/room/width/confidence/source_handles），输出到抽取记录的 `semantics` 字段（或等价兼容字段）；名称取 bbox 内非数值文字、门窗按块名/属性/图层匹配并关联最小包含房间、轴网按轴网图层/轴号文字识别；不确定对象不臆造并写入 `review_items`；更新 `ai-extract` docstring/示例与 `docs/schemas/atlisp.digital.v1.schema.json` 可选字段；补充至少一个离线夹具/脚本验证语义推导与旧字段兼容 | `atlisp-lint --file at-digital/*.lsp --only-errors` 0 error；`python3 scripts/gen_capability_registry.py --check`、`python3 scripts/validate_schemas.py`、`python3 scripts/eval_drawings.py --validate-only`、`python3 scripts/eval_drawings.py --self-test` 通过；`./validate-all.sh at-digital --no-audit` 通过；输出报告说明离线验证范围 | packages |
| DV-P0-2 | mcp-server drawing facts 证据链与低置信复核项 | `mcp-server/src/handlers/review-handlers.js`（drawingExtractFacts/deriveRooms/deriveDoorsWindows/grids）：为语义对象补 `source_handles`（关联实体/文字 handle 列表，至少主 handle）与统一 `evidence`/confidence 口径；输出 facts 顶层 `review_items`（低置信 <0.7、房间缺名、门窗未归属房间、轴网缺轴号、冲突候选等，含 path/kind/handle/reason/confidence/suggestion）；保持既有 fields 与旧测试兼容；`mcp-server/src/handlers/drawing-ai-handlers.js` 的 facts 校验/verify 不把新字段当错误并补充消费；新增/更新 `mcp-server/tests/review-handlers.test.js` 与 `drawing-ai-handlers.test.js` 覆盖正常/低置信/缺字段/旧 facts 兼容 | `npx eslint src/` 通过；相关 `npx vitest run tests/review-handlers.test.js tests/drawing-ai-handlers.test.js` 通过；无视觉/无 CAD 时确定性路径可运行并在报告说明未验证范围 | mcp-server |
| DV-P0-3 | eval_drawings 增加 provenance / confidence / review_items 识图指标 | `packages/scripts/eval_drawings.py`：新增可选指标 `provenance_coverage`（rooms/doors/windows/grids 中带 handle 或 source_handles 的比例）、`confidence_stats`（均值/低置信数量，支持 case.json 可选阈值如 min_confidence_coverage/low_confidence_max）、`review_items_precision/recall`（按 kind+handle 匹配）；兼容旧 case（未配置时不改变既有分数与通过判定）；更新 `docs/bench/drawings/README.md` 指标说明与 `atlisp.drawing-bench-case.v1.schema.json` 可选阈值；在 `--self-test` 增强对应回归守卫（无 evidence 扣分、低置信/漏 review 扣分、旧 case 仍通过） | `python3 scripts/validate_schemas.py`、`python3 scripts/eval_drawings.py --validate-only`、`python3 scripts/eval_drawings.py --self-test` 通过；至少新增 1 个测试夹具覆盖新指标正反例；不改坏现有 20 个 case 基线 | packages |
| DV-P0-4 | at-bim 识别报告与低置信复核元数据 | `at-bim/`：为 `ai-recognize-columns/beams/grids/openings` 统一补充识别证据元数据（命中依据、置信度、源图元 handle）并可汇总；扩展 `ai-recognize-all` 返回或新增无交互 `at-bim:ai-recognize-report`（返回 counts/objects/confidence/review_items，不修改或可选 include-detail），低置信或冲突（如门窗未落到墙、梁无编号文字回退）进入 review_items；更新 docstring/示例、`docs/capability-governance.json` 与 `docs/capability-registry.json`（按新增入口登记，证据注明离线/静态范围）；补充离线说明/测试脚本，保持旧入口返回值兼容 | `node atlisp-lint/bin/atlisp-lint --file at-bim/*.lsp --only-errors` 0 error；`python3 docs/../scripts/gen_capability_registry.py --check`（在 packages 内运行）通过；`./validate-all.sh at-bim --no-audit` 通过；新增 `ai-*` 入口有 doc/returns/example 且 governance 登记；输出报告说明未真机回读的范围 | packages |
| DV-P0-5 | at-validate 语义事实复核清单入口 | `at-validate/`：新增无交互入口 `at-validate:ai-review-facts`（接收语义事实 alist，兼容 at-digital semantics 与 drawing-facts 字段），对 rooms/doors/windows/grids 做一致性复核：重复/空房名、门窗未关联房间、门窗宽度缺失或来自含混值、轴网缺号/重复、confidence 低于阈值、review_items 转标准问题项；返回结构化 issues/list（rule_id/severity/message/evidence/confidence/suggestion）与 summary；补充 docstring/示例与 capability 治理登记；可选与 `ai-governance-check` 结果合并但不改变旧行为 | `node atlisp-lint/bin/atlisp-lint --file at-validate/*.lsp --only-errors` 0 error；packages 内 `scripts/gen_capability_registry.py --check`、`scripts/validate_schemas.py`、`scripts/test_capability_registry.py` 通过；`./validate-all.sh at-validate --no-audit` 通过；报告说明规则覆盖与未验证范围 | packages |
| DV-P1-1 | at-layout 图框识别置信度与低置信复核 | `at-layout/sheet-plan.lsp`：`@layout:ai-sheet-plan-detect` 的每个识别图框增加 confidence 与 evidence（来源 block/text-frame/text、命中的图号/图名/比例文字或属性、handle），对缺图名/缺比例/重复图号/多候选冲突写入 `review_items`；保持 `atlisp.sheet-plan.v1` 既有字段兼容，`ai-sheet-plan-dry-run/apply` 不因新字段改变行为；更新 docstring/示例与相关 schema 可选字段说明 | `node atlisp-lint/bin/atlisp-lint --file at-layout/*.lsp --only-errors` 0 error；packages 内 schema/registry/validate-all 通过；补充离线夹具或静态验证脚本覆盖高/低置信分支 | packages |
| DV-P1-2 | at-arch 绘图规格回读校验增强（review/明细差异） | `at-arch/arch-plan.lsp`：增强 `ai-arch-plan-check`/`ai-arch-plan-facts`：支持按对象类型输出 recall/precision 以外的差异明细（缺失/多余/属性不符/证据 handle），支持置信度/来源覆盖统计，缺失源链接或低置信对象进入 review_items；保持旧返回字段兼容并可配置 threshold；更新示例/说明 | `node atlisp-lint/bin/atlisp-lint --file at-arch/*.lsp --only-errors` 0 error；packages 内 schema/registry/validate-all 通过；离线验证脚本或既有 arch 基准校验通过，报告说明未真机范围 | packages |
| DV-P1-3 | drawing_verify 语义复核与证据覆盖检查 | `mcp-server/src/handlers/drawing-ai-handlers.js`、`src/tools/`：新增确定性 check 类型或 rule_set 能力，用于校验 facts 的 review_items 是否为空/未超阈值、语义对象 provenance/source_handles 覆盖率、confidence 最低值；返回 evidence/建议且不依赖视觉提供方；补充工具 schema 说明与单测（通过/失败/缺字段/旧 facts 兼容） | `npx eslint src/` 通过；相关 vitest 测试通过；工具说明/schema 更新；无 CAD 真机依赖路径可测 | mcp-server |
| DV-P1-4 | 识图/绘图负向与边界基准集扩充 | `packages/docs/bench/drawings/`：新增至少 3 个合成脱敏基准 case（如 exploded blocks + 非标准图层门窗识别、低置信房间/缺名文字场景、冲突/重复轴网或图框场景），expected facts 体现 review_items/confidence/source_handles 要求；登记 manifest 与 check-matrix（如需要）；更新 README；不引入真实客户数据或 input.dwg | `python3 scripts/validate_schemas.py`、`eval_drawings.py --validate-only`、`eval_drawings.py --self-test` 通过；新增 case 有明确专业/场景与自洽期望；现有 case 不回归 | packages |

## 3. 排期与执行顺序

1. **W0 语义事实层**：DV-P0-1（at-digital 语义）→ DV-P0-2（mcp-server 证据/复核）→ DV-P0-3（eval_drawings 指标）；
2. **W0 复核闭环**：DV-P0-4（at-bim 识别报告）→ DV-P0-5（at-validate 事实复核）；
3. **W1 扩展**：DV-P1-1（at-layout）→ DV-P1-2（at-arch）→ DV-P1-3（mcp-server verify）→ DV-P1-4（负向基准）；
4. 每个任务独立 worktree/验证；P0 先行，P1 依次；若单项依赖 CAD 真机才能验证，完成可离线验证代码与测试并在报告写明未验证范围。

## 4. 自动排期契约

- 本文件由 `automation/improve-analyzer.py` 的 `REVIEW_PLAN_SPECS` 扫描（正则 `DV-P[0-3]-\d+[A-Z]?`）；
- 任务按最后一列「主仓」分派到 packages 或 mcp-server worktree；packages 任务遵守 `packages/AGENTS.md`，mcp-server 任务遵守 `mcp-server/AGENTS.md`；
- 只允许修改对应任务声明的范围；提交前必须运行各任务验收列出的检查；不改生产服务/数据库，不联网下载，不执行发布或安装；
- 复用已有能力：`at-digital`、`at-bim`、`at-validate`、`at-arch`、`at-layout`、`at-library`、`mcp-server` drawing-ai/review handlers、`docs/schemas`、`docs/bench/drawings`；不重复实现已有语义/规则/图库能力。
