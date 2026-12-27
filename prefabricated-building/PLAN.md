# prefabricated-building 计划

## 住建局职责映射：装配率（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（需求 Z10，职责 5「节能减排 /
建筑产业现代化」）。

- ✅ **R5.Z10 装配率计算**：新增 `rate.lsp`：五类权重（竖向/水平/围护/内隔墙/装修）、
  比例归一（0~1 或百分数）、加权得分、等级阈值、未提供类别清单、CSV 导出；
  AI 入口 `prefabricated-building:ai-rate`，交互 `rate`，菜单「装配建筑 → 装配率计算」。
  **CAD 实测通过**：0.3/0.5/0.8/0.6/0.9 → 55.5%（未达 A 级）；权重/等级覆盖生效。
- ⬜ **R5.Z10b 图层/块名自动统计**：按图层或块名识别竖向/水平/围护构件面积或数量，
  自动生成比例；本期只接受调用方传入比例。
- ⬜ **R5.Z10c 指标版本化**：权重/等级表增加标准名称、版本、生效日期。
- ✅ **R5.Z10d 出表/出图**：评分二维表 → `at-stat` / `at-table` 出图，或 `at-pm` 图框。
  新增 `prefabricated-building:ai-rate-table`（AI 无交互：接受 `ai-rate` 结果或比例
  items，优先 `at-stat:make-table`、回退 `table:make`，均为懒加载；`opts` 支持
  `"title"` / `"params"` / `"frame"` / `"with-sign"`，传入 `"frame"` 时先调
  `@pm:ai-insert-frame` 在图框内左上角出表）；交互入口
  `prefabricated-building:rate-draw` 与菜单「装配建筑 → 装配率评分表」；
  `rate-table-data` 拆分表头/数据、`rate-table-make` 出表、`rate-frame` 出图框。
  版本 0.2.0 → 0.3.0；README 补充 AI 调用说明；`atlisp-lint` 0 error。

## 命名说明

既有包使用 `prefabricated-building:` 命名空间，本期沿用，未新增 `at-prefab:` 前缀
（避免同一包出现两套命名）；计划文档中的 `at-prefab:ai-rate` 对应
`prefabricated-building:ai-rate`。

## 已知限制

- 权重与等级阈值均为示例，必须按项目适用评价标准替换并校核。
- 不做图面自动识别；比例由调用方/交互输入。
- 装配率只做数值汇总，不等同于装配式建筑评价或认定结论。

## W2.1 构件 BOM / 生产状态 / 导出（prefab-data.lsp，✅ 2026-12-25）

- 新增 `prefab-data.lsp`（版本 0.1.1 → 0.2.0，`:FILES` 登记），菜单「装配建筑」增加
  「构件BOM」「生产状态」；模型为 `atlisp.prefab.v1`。
- 配置 `@prefab:block-rules` / `@prefab:attr-aliases` / `@prefab:status-values` /
  `@prefab:regapp`；状态写入 XData（`AT-PREFAB`：1000 编号 + 1000 状态）。
- 入口：`ai-prefab-bom`（BOM/重复编号/汇总）、`ai-prefab-status-set/get`、
  `ai-prefab-export`（JSON/CSV）、交互 `prefab-bom` / `prefab-status`。
- CAD 实测（2026-12-25，AutoCAD 24.1s）：5 个 `PC-WALL-A`（含 1 个重复编号）
  BOM `count=5`、`duplicates PC-W-002×2`、总量 5/0.6/1500；状态设置 2 个并读回，
  非法状态返回 nil；JSON/CSV 导出可解析（5 行/6 行）；lint 0 error；实体已清理。
