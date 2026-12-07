# 下一阶段开发计划（2026-12-08 起）

> 前置：`docs/feature-plan-20261207-zhujianju.md`（住建局 13 条职责）。
> 截至 2026-12-07，13 条职责均已有可运行首版，并在 ZWCAD 24.1s + atlisp-mcp 实测；
> 本计划解决「首版之后」的完善、质量收口与论坛需求排期。
> 原则：每个切片可独立验收；AI 入口无交互；规范数值未校核前不转 stable。

## 1. 现状与缺口

| 方向 | 已落地 | 主要缺口 |
|---|---|---|
| 节能（职责 2） | `at-arch/energy.lsp`：窗墙比/体形系数、限值导入、登记表/专篇 | 限值专业校核；模板实际属性名；采光系数 |
| 图审（职责 12/13） | `at-validate`：规则引擎、图签、意见书表格/图框/PDF、消防规则 | 多页意见书；at-pm 图框联调；最短疏散路径 |
| 抗震（职责 9~11） | `at-structure/overlimit.lsp`：超限判定 + 审查表 CSV | 限值校核；at-pm/at-plot 出图；规则性判定 |
| 材料（职责 6/7） | `at-material`：目录导入、合规检查、材料表 | 目录版本；禁止项转图审规则；材料表出图 |
| 装配/绿建（职责 5/8） | `prefabricated-building/rate.lsp`、`at-green` | 图面自动统计；指标版本化；评分表/申报表出图与联动 |
| 平台与发布 | 版本/README/PLAN、CAD 实测记录 | 双 CAD 矩阵、稳定发布门禁、质量基线 |

待执行论坛计划 9 份（`plans/pending/`），按优先级纳入 P2。

## 2. 阶段路线图

| 阶段 | 时间 | 目标 | 估算 |
|---|---|---|---|
| P0 质量收口 | 12-08 ~ 12-10 | 全量验证基线、版本/文档一致、回归清单、计划卫生 | ≈8h |
| P1 住建局完善 | 12-11 ~ 12-19 | 多页意见书、最短疏散路径、装配率图面统计、绿建出表/材料联动 | ≈32h |
| P2 论坛高优先级 | 12-22 ~ 01-09 | 9 份待审批论坛计划，先 S 后 M | ≈54h |
| P3 稳定发布 | 01-12 ~ 01-23 | 数值校核签署、双 CAD 回归、稳定版发布 | ≈20h |

> 总估算 ≈114h；P1 可并行拆分给不同包维护者，P2 按论坛计划逐项批准执行。

## 3. P0 · 质量收口（12-08 ~ 12-10）

### P0-1 全量验证基线（3h）

- 对 `at-arch`、`at-structure`、`at-validate`、`at-material`、`at-green`、
  `prefabricated-building` 运行：
  - `node atlisp-lint/bin/atlisp-lint --file <pkg>/<file>.lsp`
  - `bash packages/validate-all.sh <pkg>`
- 产出 `docs/quality-baseline-20261208.md`：每包 error/warning 数、命令、日期。
- 验收：所有新增/修改文件 0 error；警告清单标注是否历史问题。

### P0-2 版本与文档一致性（2h）

- 核对 6 个包的 `pkg.lsp` 版本、README 版本、PLAN 状态、菜单项、AI 入口表。
- 统一「示例值/待校核」措辞；stable 门禁写进 README。
- 验收：`make packages-check` 通过；版本号与 README 一致。

### P0-3 CAD 回归清单（2h）

- 把 13 条职责的实测算例整理为 `docs/cad-regression-cases.md`：
  算例、调用代码、期望返回值、实测日期。
- 明确测试脚本禁止 `entsel` / `getpoint` / `ui:input`，防止 CAD 等待输入。
- 验收：每个能力至少 1 条可复现算例；含真实返回值。

### P0-4 计划与归档卫生（1h）

- `plan-manager.sh status/list` 核对；已完成的住建局计划保持 archived。
- `PLAN-INDEX.md` 增加本计划入口；清理失效链接。
- 验收：pending 计划均能读出；无重复计划。

## 4. P1 · 住建局功能完善（12-11 ~ 12-19）

### P1-1 多页意见书（≈6h，P1）

- 文件：`packages/at-validate/report.lsp`
- 新增：
  - `at-validate:ai-report-sheets (rows title pt use-pm)`：按可用高度分页，每页重复表头；
  - `at-validate:report-plot-all (sheets dir prefix)`：逐页 PDF（可选合并）。
- 保留 `ai-report-sheet` 单页行为，避免破坏现有调用。
- 验收：3 行 / 50 行 / 100 行报告分别生成 1 / 2+ 页；表格不越出图框；单页结果不变。
- 依赖：Z5 现有表格/图框；风险：分页后图框定位。

### P1-2 最短疏散路径（≈10h，P1）

- 文件：`packages/at-validate/fire.lsp`
- `params` 增加 `exits`（安全出口点表）；以走廊端点/交点建图，按曲线长度求最短路径；
  返回 `min-path` 与每条路径的实测/限值；无连通路径输出「需人工复核」。
- 验收：2 个出口 + 3 段走廊，最短 25m 满足、45m 超限；断开的路径不误判。
- 风险：端点容差、跨图元连接；先做端点距离阈值（可配置）。

### P1-3 装配率图面统计（≈8h，P1）

- 文件：`packages/prefabricated-building/rate.lsp`
- 新增 `prefabricated-building:ai-rate-from-drawing (ss params)`：
  - 按图层/块名模式区分竖向/水平/围护/内隔墙/装修；
  - 预制部分按 `PC`/`预制`/`叠合` 等模式统计面积或数量；
  - 比例 = 预制量 / 总量，调用 `ai-rate`。
- 配置：`@prefab:rate-patterns`（类别 → 总量/预制模式）。
- 验收：构造 5 类图层/块，比例与手算一致；无预制标记时 `missing` 提示。
- 风险：项目命名差异大，默认模式只作示例。

### P1-4 绿建出表与材料联动（≈8h，P1）

- 文件：`packages/at-green/green.lsp`、`packages/at-material/material.lsp`
- 新增：
  - `at-green:ai-score-sheet (answers pt pdf)`：评分表落图 + PDF；
  - `at-green:ai-material-decl-from-check (report file)`：从 at-material 检查结果生成申报表行；
  - 通用表格绘制提取到 lib（`lib/src/table/draw.lsp`）或复用 `at-stat`，避免包间硬依赖。
- 验收：评分表 11 行落图；材料申报表列名/行数与目录命中一致；PDF 可打开。
- 依赖：at-material 报告结构；风险：跨包依赖方式需先定。

### P1-5 限值校核流程（≈2h + 人工，阻塞 stable）

- 产出 `docs/numeric-review-workflow.md`：校核人、依据版本、签署字段、回填步骤；
  与现有 `energy-limits-checklist.md`、§9 校核记录打通。
- 代码侧只做导入/导出与校验，不替人填规范值。
- 验收：任一限值表可整表导入并回读；校核记录可追溯到标准编号/日期。

## 5. P2 · 论坛需求排期（12-22 ~ 01-09）

| 顺序 | 计划 ID | 需求 | 目标 | 量 | 估算 |
|---|---|---|---|---|---|
| 1 | `1796339213309571909` | 选择集永久保存 | `at-select/sets.lsp` | S | 4h |
| 2 | `1795993669483216857` | 多段线局部倒圆角 | `at-edit/pline.lsp` | S | 4h |
| 3 | `1795993683619793179` | Excel 列宽自动换算 | `at-stat/excel-import.lsp` | S | 4h |
| 4 | `1796598253987566647` | 一键管道定长 | `at-interior/pipe.lsp` | S | 4h |
| 5 | `1796598258647113643` | 单侧偏移 + 端部封口 | `at-curve` | S | 4h |
| 6 | `1795993676472045618` | 墙体洞口/孔洞切换 | `at-arch/win.lsp` | M | 8h |
| 7 | `1796598249418414788` | Excel 表格刷新联动 | `at-stat/excel-import.lsp` | M | 8h |
| 8 | `1796339217616178245` | 沿路径布图框并分图 | `at-layout/route.lsp` | M | 10h |
| 9 | `1796339221984215684` | DBX 不开图写文字并对中 | `lib/src/dbx/*` | M | 8h |

排期建议：

- 12-22 ~ 12-26：1~4（S 级快赢）；
- 12-29 ~ 01-02：5~7；
- 01-05 ~ 01-09：8~9（M 级、涉及布局/DBX，留足实测）。

每项沿用计划内的验收标准；完成后在 `plans/archive/` 标记 `completed`，并更新对应
`PLAN.md` / README / 版本号。

## 6. P3 · 稳定发布（01-12 ~ 01-23）

- 数值校核签署：节能、抗震、消防、装配率、绿建指标逐表 ✅ 后才允许 stable。
- 双 CAD 矩阵：ACAD + ZWCAD（有 GStarCAD/BricsCAD 则补）跑回归清单。
- 依赖/安装测试：`@I <包名>` 或 `@::package-install`；`at-pm`/`at-plot` 可选依赖回退。
- 发布：`at-validate 0.3.x`、`at-arch 0.1.x`、`at-structure 0.0.x`、
  `at-material 0.0.x`、`at-green 0.0.x`、`prefabricated-building 0.1.x`。
- 文档：README 状态、PLAN-INDEX、agent 提示词/菜单、性能基线。

## 7. 完成定义（DoD）

- `atlisp-lint` 目标文件 0 error；`validate-all.sh <pkg>` PASSED。
- CAD 实测记录真实返回值；禁止交互函数的测试脚本。
- AI 入口无 `getpoint`/`entsel`/模态框；失败返回 nil + `princ` 原因。
- 每个切片：接口签名、示例、README/PLAN 更新、版本号 bump。
- 数值/指标类：未完成专业校核时保留「示例值」标记，不转 stable。

## 8. 风险与决策点

1. **规范数值校核是 external blocker**：代码先完善，stable 必须等人工签署。
2. **at-pm 图框差异**：图框块版本/动态参数不同；保持内置图框回退，联调时再锁定。
3. **最短路径图模型**：走廊端点容差、跨层/跨防火分区不在本期；先做单层平面图。
4. **跨包表格复用**：优先提取到 lib；若时间不允许，先在 at-green 内复制最小实现，
   后续统一。
5. **论坛需求变更**：执行前重新读 `.plan` 验收标准，不按标题猜实现。

## 9. 执行入口

- 现有论坛计划：`plans/pending/`（上表 9 个 ID），`plan-manager.sh approve <id>`。
- 新增 P1 计划：见 `plans/pending/` 中「住建局完善」条目（P1-1 ~ P1-4），
  建议按顺序批准；P1-5 为文档/流程，可与 P1-1 并行。
- 批准后在对应子仓库提交；根仓库只更新子模块指针（如需要）。

## 10. 变更记录

- 2026-12-07：创建本计划；确认 13 条职责首版完成，9 份论坛计划待执行。
