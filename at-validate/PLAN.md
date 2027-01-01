
## SLdesign P1：图审规则（✅ 2026-11-30）

- 新增 `check.lsp`：文字字高上下限、图层白名单、线宽规则；只读检查，不改图。

## 住建局职责映射：施工图审查（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（职责 7「限制/禁止使用目录」、职责 12「施工图设计审查制度」）。

- ✅ **R2.1 规则引擎**：新增 `rules.lsp` + `rules-sample.lsp`；6 类规则
  （text-height / layer-whitelist / lineweight / required-layers / block-name / forbidden-text）、
  自带通配匹配、规则文件加载、报告行 + CSV 导出、AI 入口 `at-validate:ai-check`；
  `atlisp-lint` 0 error；**CAD 实测通过**（5 条规则命中 6 条违规、报告 7 行、
  CSV 415 字节、内置规则 3 条命中 3 条）。
- ✅ **R2.2 消防规则集（2026-12-07）**：新增 `fire.lsp` — 防火分区面积（vla-Area）、
  疏散距离（曲线长度）、消防车道宽度/净高/转弯半径；限值表可外置；
  违规码 `FIRE-AREA`/`FIRE-EGRESS`/`FIRE-ROAD-W`/`FIRE-ROAD-H`/`FIRE-TURN`；
  车道转弯半径可从多段线 bulge 反算（`fire-road-radius`）；
  AI 入口 `ai-fire-check`、交互 `fire-check`、CSV；`atlisp-lint` 0 error；
  **CAD 实测通过**（2400/2800 m² → 1 条面积超限；25/45 m → 1 条疏散超限；
  3.5/3.8/9 → 宽高半径 3 条；4.5/4.2/13 → 0 条；CSV 375 字节；
  半径 12000 mm / bulge 0.4142 → 12.0 m）。
- ✅ **R2.3 意见书出图（2026-12-07）**：新增 `report.lsp` — 报告行画表格、
  图框（at-pm 可用则用，否则内置 A3 框）、`plot:ai-pdf`/`plot:to-pdf` 导 PDF；
  交互 `dwg-check-sheet`、AI `ai-check-sheet`；标题固定「施工图自检意见书」；
  表格支持任意列（消防 5 列意见书复用同一套表格/图框/PDF）；
  `atlisp-lint` 0 error；**CAD 实测通过**（4 行报告 → 46 表格图元 + 10 图框图元，
  A3 420×297，PDF 16135 字节；消防 5 列 6 行 → 43 表格图元）。
- ⬜ **R2.4 兼容收口**：`check.lsp` 的 3 条配置规则与 `rules.lsp` 合并（保留旧入口，内部转规则表）。
- ✅ **R2.5 图签资质校验（规则部分，2026-12-07）**：`title-block` 规则类型 —
  `patterns` 图框块名、`required` 必填属性标签、`format` 为 `(标签 最小长度 最大长度 字符集)`；
  新增 `at-validate:attribs` / `at-validate:chars-ok`，违规代码 `TB-MISSING` /
  `TB-EMPTY` / `TB-FORMAT`；`atlisp-lint` 0 error；**CAD 实测通过**
  （无匹配图框 → TB-MISSING；属性缺 PROJ → TB-EMPTY；NUM=A-123 长度 5 < 6 → TB-FORMAT；
  合法图签 NUM=A-12345 + PROJ 有值 → 0 条违规）。
  格式采用 `(标签 最小长度 最大长度 字符集)`，字符集用 `at-validate:chars-ok` 逐字符检查，
  不依赖正则函数（本方言跨 CAD 差异大）；规则键同样用字符串。
  ⬜ 仍待项目提供图签实际标签名与证书编号格式后再补内置示例值。


## P1-3 关系型/属性数据规则（relation.lsp，✅ 2026-12-19）

- 新增 `relation.lsp`（已加入 `:FILES`，版本 0.3.2）：
  - 4 类关系规则：`attribute-required`（`ATTR-REQUIRED`）、`attribute-unique`（`ATTR-DUPLICATE`，
    空值忽略、从第 2 条起报）、`attribute-format`（`ATTR-FORMAT`，min/max 长度 + chars 字符集）、
    `attribute-ref`（`REF-MISSING`，source/target 通配 + 标签，`required` 支持空值也报）；
    别名 `duplicate-value` / `missing-reference`。
  - 入口：`at-validate:relation-check (rules ss)`、`at-validate:ai-relation-check (rules ss)`、
    `at-validate:relation-load (file)`、`at-validate:relation-help`、
    `at-validate:check-relation-rule (r rule-index ents)`。
  - 集成：`rules.lsp` 的 `check-rules` 分发新类型到 `check-relation-rule`，保持原规则序号；
    `default-rules` 与现有 6 类行为不变；`rule-note` / `rules-help` 已补充。
  - 配置：`@validate:relation-rules-file`；`rules-sample.lsp` 附带注释示例。
- 状态：`atlisp-lint` 0 error；未 CAD 实测。

## P1：引导式审查/修复（guide.lsp，✅ 2026-12-19）

- 新增 `guide.lsp`（已加入 `:FILES`，版本 0.3.3），保留现有 6 类规则与关系规则行为不变：
  - 问题项：`at-validate:ai-review-items (rules ss)` 执行 `check-rules`（关系规则自动分发），
    返回字符串键 alist 表（`index/rule/type/code/entity/ename/layer/handle/value/expected/note`）；
    `rules=nil` 读配置/默认规则，`ss=nil` 全图；无问题返回 nil。
  - 定位/高亮：`at-validate:ai-locate (item)` / `ai-locate-entity (ent)`（包围盒 + 高亮 +
    `vla-ZoomWindow` 失败回退 `_.ZOOM _O`，`vl-catch-all` 保护）；`ai-highlight-entity/item`。
  - 复制：`at-validate:ai-copy-value (item)` 把值/期望/句柄/图层/位置写剪贴板
    （lazy require `clipboard:*`，失败返回 nil）。
  - 逐条审查：`at-validate:ai-review-walk (rules ss)` / `review-walk` — N/回车、P、Z、H、C、Q，
    不弹模态框，无效输入有提示，返回问题项列表。
  - 汇总：`at-validate:ai-review-summary (items)` 分组行 alist；`ai-review-table (items pt)`
    lazy 调 `at-stat:make-table` 或 `table:make`，失败 nil；交互 `review-table` /
    `review-summary-show`。
  - 菜单「图审引导」字面量项：逐条审查 / 问题汇总表 / 打印问题汇总。
  - 未改动 `rules.lsp` / `relation.lsp` / `report.lsp`。
- 状态：`atlisp-lint` 0 error；未 CAD 实测。

## W1.3 图纸治理规则包与统一报告（governance.lsp，✅ 2026-12-25）

- 新增 `governance.lsp` + `governance-sample.lsp`（版本 0.3.3 → 0.4.0，`:FILES` 登记）：
  - `rules.lsp` 分发 5 类新规则到 `at-validate:check-governance-rule`：
    `layer-pattern` / `block-library` / `dim-style` / `title-version` / `entity-in-layer`；
    `rule-note`/`rules-help` 补违规码与说明；原规则与关系规则不变。
  - 配置 `@validate:governance-rules-file` / `@validate:governance-report-file` /
    `@validate:governance-weight-default`；菜单「图审引导」追加「图纸治理检查」「治理检查出图」。
  - `at-validate:ai-governance-check (opts)` 统一返回 `atlisp.governance.v1`
    （summary/violations/proxy/quality/skipped，score=100-Σ权重，下限 0）；
    `ai-governance-json` 内置 JSON 编码；`ai-governance-sheet` 复用 `report.lsp` 出
    「图纸治理检查意见书」；交互 `governance-check`/`governance-sheet`。
  - CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1 夹具）：5 条自定义规则分别命中
    `GOV-LAYER-NAME/GOV-LAYER-MISSING/GOV-BLOCK-UNKNOWN/GOV-DIM-STYLE/GOV-DIM-SCALE/
    GOV-TITLE-MISSING/GOV-TITLE-DATE/GOV-ENTITY-LAYER`；`include-proxy` 返回 risk alist、
    `include-quality` 返回 score=92；JSON 含 schema 与违规码；意见书 4 行 46 图元；
    旧 `ai-check`/`ai-check-sheet` 回归；lint 0 error；测试实体/文件已清理。

## DV-P0-5 语义事实复核清单（facts.lsp，✅ 2027-01-01）

- 新增 `facts.lsp`（加入 `:FILES`，版本 0.5.1）：无交互入口 `at-validate:ai-review-facts (facts opts)`，
  兼容 `at-digital` 的 `semantics` 嵌套/顶层与 `atlisp.drawing-facts.v1` 顶层字段；
  规则覆盖 `FACT-ROOM-NAME-EMPTY/DUPLICATE`、`FACT-DOOR/WINDOW-ROOM-MISSING/UNKNOWN`、
  `FACT-DOOR/WINDOW-WIDTH-MISSING/AMBIGUOUS`、`FACT-GRID-NAME-MISSING/DUPLICATE`、
  `FACT-CONFIDENCE-LOW`、`FACT-REVIEW-ITEM`；返回 `issues/summary/governance/skipped`；
  可选 `include-governance` 合并 `ai-governance-check` 违规行，不改变旧入口行为。
- 新增 `test.lsp` 纯逻辑自测；AutoCAD 24.1s 临时文档 26 项通过；lint 0 error；
  未验证 ZWCAD/GStarCAD/BricsCAD 与真实项目语义抽取链路。

## 0.5.0（2026-12-25）
- 新增 `profiles.lsp`：5 专业示例规则包 + `rules-validate`；`ai-governance-*` 支持 `profile`，
  summary 增加 `profile`；规则来源/状态字段。
- 状态：lint 0 error；CAD 实测见本次执行记录；专业参数仍需业务校核。
