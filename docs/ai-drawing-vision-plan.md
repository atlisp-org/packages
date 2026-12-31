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
   `case.json` 阈值先实测基线再收紧。真实图纸样板由
   `packages/scripts/import_kb_samples.py` 从 `atlisp-dwg-kb` 提取 JSON/知识图谱生成本机私有
   样本集（`atlisp.drawing-facts.v1` 期望事实 + 可选 PNG），用 `eval_drawings.py --bench-dir`
   统一评测；源 DWG 与图纸文字不入公开仓库。
4. **Spec 执行器**：`cad-designer` 输出 `atlisp.design-spec.v1`，优先调用 `at-bim`
   （墙/柱/门窗/轴网/房间）、`at-arch`、`at-library`、`server` 图库等成熟 `ai-*` 入口。
5. **验证闭环**：执行后依次跑 `drawing_facts` 重新提取 → 规则 → 截图 VLM → 差异；
   失败有限重试（≤2）后 `UNDO`/回滚并记录原因。
6. **MCP/Agent 服务化**：暴露 5~6 个标准工具与 2 条工作流模板，真机跑通回填报告。
7. **安全与合规**：写操作权限确认层级、本地优先/脱敏、token 不落盘；所有结论带自检声明。

---

## 6. 2026-12-29 专业级绘图能力与绘图深度执行计划（跨仓）

> 目标：把「能画出图元」升级为「能按专业逻辑完成可审查、可回滚、可量化验收的施工图/方案图」。
> 分工：`mcp-server` 负责 Spec 执行引擎、事实提取、事务与校验；`agent` 负责需求澄清、专业规划、Spec 生成、修复闭环；`packages`/`lib`/`kernel` 提供确定性专业能力；`atlisp-lint`/`atlispcc` 提供代码门控。
> 对应仓计划：`mcp-server/docs/PLAN-2026-11.md` §十、`agent/docs/development-plan-20261205.md` §十二。
> 完整施工图专项计划见 [`complete-construction-drawing-plan-20261230.md`](complete-construction-drawing-plan-20261230.md)。

### 6.1 目标架构

```
用户需求/已有图纸
  ↓
项目上下文 + 制图标准（INSUNITS/比例/图层/文字/标注样式/图框/已有轴网与构件）
  ↓
Agent 专业规划器：需求澄清 → Design Brief → 楼层/轴网/空间/构件/标注规划
  ↓
atlisp.design-spec.v2（专业对象 + 关系 + 约束 + 检查）
  ↓
mcp-server：Spec 校验 → dry-run 执行计划 → 能力路由
  ↓
确定性执行器：at-bim / at-arch / at-pm / at-library / at-hvac / at-elec / at-wsad / lib
  ↓
事务执行（幂等/Undo/回滚）→ 图元 handle/bbox/属性证据
  ↓
drawing_extract_facts v2（语义对象 + 关系 + 置信度）
  ↓
几何/规则/表格一致性 + screenshot/VLM 视觉复核 + drawing_diff
  ↓
Agent 最小差异修复（≤2 次）→ 失败回滚 → 输出已验证/未验证范围
```

### 6.2 关键契约

| 契约 | 内容 | 主要归属 |
|---|---|---|
| `atlisp.design-spec.v2` | 楼层/轴网/墙柱梁板/门窗洞口/房间/楼梯/设备/管线/回路/标注/图框/表格及其关系 | packages + agent + mcp-server |
| `atlisp.drawing-facts.v2` | 专业语义对象、拓扑/连接关系、证据、confidence、provenance | mcp-server |
| `atlisp.building-model.v1` | 楼层/轴网/墙柱梁板/房间/洞口/构件属性 | packages/at-bim + mcp-server |
| `atlisp.mep-system.v1` | 给排水/暖通/电气管线、设备、回路、连接关系与负荷 | packages + mcp-server |
| `atlisp.annotation-plan.v1` | 标注类型、关联对象、避让/重复/漏标约束 | agent + mcp-server |
| `atlisp.sheet-layout.v1` | 图框/图签/视口/比例/目录/表格布局 | packages/at-pm + mcp-server |
| `atlisp.drawing-evidence.v1` | 执行前/后 facts、diff、规则与视觉结果、回滚记录、验证范围 | agent + mcp-server |

### 6.3 阶段执行计划

| 阶段 | 时间建议 | 核心任务 | 出口标准 |
|---|---|---|---|
| 阶段 0 契约与基线 | 1 周 | 定义 Spec v2、Facts v2、专业能力矩阵；盘点真实 DWG 基准缺口 | schema/样例/校验器通过；基准缺口清单确认 |
| 阶段 1 专业基础闭环 | 2–4 周 | mcp `design_spec_apply` 接通墙/轴网/门窗洞口/房间/柱梁板/图框；事务/回滚；Facts 回读；Agent 规划器+Spec 生成+验证闭环 | 真实脱敏基准 ≥20；核心语义 recall/precision ≥0.9；失败回滚 100%；误报完成=0 |
| 阶段 2 标注与出图深度 | 4–8 周 | 尺寸链/轴号/房间标注/门窗编号/表格/图签/目录/布局视口；规则校验 + screenshot/VLM 视觉复核 | 基准 ≥40；标注完整/重复/避让与表格一致性达标；视觉复核闭环 |
| 阶段 3 机电与 BIM 深度 | 8–12 周 | 给排水/暖通/电气设备与管线语义/连接；碰撞、工程量、IFC/交付；多专业协同 | 基准 ≥60；四平台实机通过率 ≥90%；专业级验收报告 |

### 6.4 核心 KPI

- Top CAD 意图确定性能力覆盖率 ≥85%
- 真实 DWG 基准语义对象 recall/precision ≥0.9
- 确定性绘图一次执行通过率 ≥80%
- 失败回滚成功率 100%，误报“已完成”=0
- 核心对象类型 100% 通过确定性适配器执行；不可执行项必须有明确降级/未验证说明
- 四平台实机矩阵通过率 ≥90%，大图纸超时/取消/回滚回归通过

### 6.5 首要落地顺序

1. **先打通 Spec v2 与墙/轴网/门窗洞口/房间/柱梁板/图框执行器**
2. **同步补齐 drawing_extract_facts v2 对上述对象的回读与关系**
3. **建立事务/回滚/证据与 Agent 规划/验证闭环**
4. **再补标注/表格/图签/布局 + 视觉复核**
5. **最后扩展机电/BIM 深度与真实 DWG/四平台基准**
