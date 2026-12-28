# at-material 计划

## 住建局职责映射：材料设备目录（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（需求 Z9，职责 7「限制/禁止使用目录」、
职责 12「施工图设计审查制度」）。

- ✅ **R4.1 目录检查与材料表**：新增 `material.lsp` + `catalog-sample.csv`；
  CSV 目录导入（名称/类别/规格/厂商/状态/依据/单位）、块参照扫描、白名单跳过、
  允许/限制/禁止/未标注/未登记统计、报告行与材料表汇总、CSV 导出，
  AI 入口 `at-material:ai-check`（别名 `ai-report`）、`at-material:bom (ss catalog)`；
  菜单「材料设备」；**CAD 实测通过**（8 行目录 + 6 块 → 允许 2/限制 1/禁止 1/未登记 1，
  报告 6 行、材料表 4 行、CSV 379 字节）。
- ✅ **R4.2 目录版本与来源**（2026-12-19，`catalog-extra.lsp`）：目录增加版本号/生效日期/来源列（旧 CSV 兼容），新增 `at-material:catalog-version` / `catalog-save`，菜单「目录版本」。
- ⬜ **R4.3 与图审规则联动**：禁止/限制项直接转成 `at-validate` 的 `block-name` 规则，
  一次扫描同时出图审意见。
- ✅ **R4.4 材料表出图**（2026-12-28，`material-draw.lsp`）：确认仓库中无 `at-table` 包，
  表格能力由 `at-stat:make-table` / `table:make` 提供（`at-text` 仅文字工具），因此采用
  **可选懒加载**（`at-stat:make-table` → `table:make` → 内置 entmake 线+单行文字兜底），
  不增加 `pkg.lsp :REQUIRED` 硬依赖。新增 `at-material:table-draw (rows pt opts)`（通用二维表
  出图，支持 `title/height/layer/widths`）、`at-material:ai-bom-table (ss catalog pt opts)`
  （目录检查→材料表汇总→落图，无交互）、`at-material:bom-draw-interactive`（菜单「材料表出图」）；
  README 补充接口与示例，静态 lint 0 error。

## P1-2 结构化目录 / 适配 / 规则流水线（catalog-extra.lsp，2026-12-19）✅

- 新增 `catalog-extra.lsp`（加入 pkg.lsp :FILES，版本 0.0.2）：
  - 字段别名与规范化：`field-aliases` / `schema` / `canonical-key` / `field` / `catalog-normalize`。
  - 多键匹配评分 `match-score` 与 `catalog-find`（适配范围 opts：w/hole/od 等）。
  - 适配检查 `fits-p`；块属性自动填充 `auto-fill`（只改已有标签，返回修改数）。
  - 目录版本 `catalog-version`、可选 `catalog-save`；旧 `catalog-load` 支持可选新列（保持旧键兼容）。
  - 流水线材料表 `ai-bom-pipeline`（lazy require at-stat，未加载时内置汇总）。
  - 菜单：目录版本、自动填写属性、流水线材料表。
- 状态：静态 lint 0 error；未做 CAD 真机测试。

## 已知限制

- 匹配基于图块名 + 属性文本的子串，同名不同规格需在目录中写清规格，否则会漏判/误判。
- 目录示例值全部为虚构示例，使用前必须替换为项目实际目录。
- 未登记项只做提示，不自动判定违规（可能是图例、索引符号等非材料块）。
