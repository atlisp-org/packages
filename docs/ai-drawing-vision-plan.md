# @lisp AI 专业识图与绘图实施计划（2026-12-26）

> 目标：把现有 `agent`（drawing-analyst / cad-designer）+ `mcp-server` + `packages`
> （at-digital / at-validate / at-proxy / at-pm / at-bim / at-library / …）+ `server`
> 的 AI 能力，从“演示可跑”推进到**可度量、可追溯、可回滚的专业识图/绘图闭环**。
> 约定：所有识图结论带证据（handle/坐标/图层/规则/来源/置信度）；绘图必须经过
> Spec → 专业函数/模板 → 验证闭环；结果统一标注“自检，不替代专业审查”。

## 1. 五层架构

| 层 | 职责 | 复用/新增 |
|---|---|---|
| L0 感知提取 | DXF/DWG 实体、图框/图签、图层、文字/表格、标注、多视口截图、IFC/3D | `mcp-server` `drawing_audit_snapshot`/`export_bmp`/`export_svg`；`at-digital`；`at-pm` 图签；`at-bim`；`atlisp-dwg-kb` |
| L1 专业理解 | 事实归一化 + 语义对象（房间/门窗/轴网/设备）+ 规则/规范知识库 + RAG 引用 | `atlisp.drawing-facts.v1`（新增）；`at-validate` 规则/profile；`at-proxy`；`agent/drawing-analyst` |
| L2 规划决策 | 用户意图 → `atlisp.design-spec.v1`；约束、图层、图幅、缺失参数追问 | `agent/cad-designer`；新增 Spec schema/校验 |
| L3 绘图执行 | Spec → `at-*:ai-*` / lib 函数 / 标准模板；事务（UNDO/回滚）；MCP 工具标准接口 | 各包 `ai-*`；`server/api/cad.lisp /api/cad/ai-draw` 仅作补充 |
| L4 验证闭环 | 事实/几何校验 + 规则校验 + 截图视觉复核 + 差异对比 + 有限重试/回滚 | `drawing_audit_snapshot`；`at-validate`；`multimodal-processor`；`cad-designer` verify/vision |

原则：确定性提取优先、LLM/VLM 只做不确定判断并带置信度；专业绘图不自由生成 LISP；
规范/规则外置且标注来源与校核状态；基准集驱动（`docs/bench/drawings/`）。

## 2. 契约（阶段 0，已落地）

- `docs/schemas/atlisp.drawing-facts.v1.schema.json` + `examples/atlisp.drawing-facts.v1.json`
- `docs/schemas/atlisp.design-spec.v1.schema.json` + `examples/atlisp.design-spec.v1.json`
- 说明见 `docs/schemas/README.md`；校验：`python3 scripts/validate_schemas.py`

## 3. 基准与评测（阶段 0，已落地骨架）

- `docs/bench/drawings/README.md`、`manifest.json`、`cases/case-001-sample/`
- 评测脚本 `scripts/eval_drawings.py`：`--validate-only` / `--self-test` /
  `--pred <facts.json>` / `--pred-dir <dir>` / `--report`
- 指标：summary 精确比对、layers/texts/rooms/doors/windows/titleblock/tables
  召回与精确率、issues 按 `rule_id` precision/recall/F1；阈值写在各 `case.json`。

## 4. 分阶段计划

| 阶段 | 时间 | 交付 | 验收 |
|---|---|---|---|
| 0 契约与基准 | 12-26（首骨架已落） | facts/spec schema、样例、评测脚本、基准目录 | `validate_schemas.py` 通过；`eval_drawings.py --self-test` 通过 |
| 1 专业识图 MVP | 12-27 ~ 01-09 | 统一 facts 产出（抽取+NLP+VLM 线索交叉）、at-validate 规则接入、drawing-analyst 报告带证据；20~30 张基准图 | 基准集 summary 精确；语义对象与问题指标达标；CAD 真机记录 |
| 1a 事实提取工具（已落） | 12-26 | `mcp-server` 新增只读工具 `drawing_extract_facts`（v1.13.10）：复用 `drawing_audit_snapshot`，输出 `atlisp.drawing-facts.v1`（图框/图签、图层、实体、块属性、文字、表格、尺寸、几何，带 handle/layer 证据；语义/视觉/规则字段留给下游补齐） | `npm test` 1909 passed；`build` OK；`review-handlers.test.js` 7/7 |
| 1b 识图增强（已落） | 12-29 | 快照补充图层表明细（颜色/线型/开关/冻结/线宽）、实体线宽（ByLayer 回退）、INSERT 包围盒/插入点/旋转、LINE/CIRCLE/ARC 坐标与 bbox；语义推导扩展：墙/边界图层含房名的闭合轮廓可识房间、门窗按块名模数解析宽度并按位置归属房间、图签日期真实性校验（`GOV-TITLE-DATE`） | `mcp-server/tests/drawing-ai-handlers.test.js`、`review-handlers.test.js` 通过；facts schema 自检通过 |
| 2 专业绘图 MVP | 01-10 ~ 01-30 | design-spec 生成/校验；轴网/墙柱/门窗/图框/标注/图库插入模板任务；事务执行 + 验证/回滚；MCP 标准工具（`drawing_extract_facts`/`drawing_check_rules`/`design_spec_validate`/`design_spec_apply`/`drawing_verify`/`drawing_diff`） | 基准绘图任务一次通过率 ≥80%；失败可回滚不残留；双 CAD 冒烟 |
| 3 专业化与规模化 | 02 月起 | 专业规则包（建筑/结构/机电…）；模板/算例库；批量识图/审查/绘图；采纳/修改回流评测集；stable 发布 | 北极星记分板只计真机验证工作流；专业规则带来源/校核状态 |

## 5. 近期任务清单（可直接派工）

1. **事实提取统一化**：`mcp-server` 已提供只读工具 `drawing_extract_facts`（v1.13.10，
   输出 `atlisp.drawing-facts.v1`，复用 `drawing_audit_snapshot`）；下一步补齐 VLM 线索
   （`provenance.vision_used`、逐条 `confidence`）、`at-pm` 图签字段归一与 `at-validate`
   规则问题映射 `issues[]`。
2. **规则接入**：`at-validate` 规则结果映射为 `issues[]`（`rule_id/severity/evidence/source`）。
3. **基准扩充**：按 `docs/bench/drawings/README.md` 增补建筑/结构/机电/图签/表格算例；
   `case.json` 阈值先实测基线再收紧。
4. **Spec 执行器**：`cad-designer` 输出 `atlisp.design-spec.v1`，优先调用 `at-bim`
   （墙/柱/门窗/轴网/房间）、`at-arch`、`at-library`、`server` 图库等成熟 `ai-*` 入口。
5. **验证闭环**：执行后依次跑 `drawing_facts` 重新提取 → 规则 → 截图 VLM → 差异；
   失败有限重试（≤2）后 `UNDO`/回滚并记录原因。
6. **MCP/Agent 服务化**：暴露 5~6 个标准工具与 2 条工作流模板，真机跑通回填报告。
7. **安全与合规**：写操作权限确认层级、本地优先/脱敏、token 不落盘；所有结论带自检声明。
