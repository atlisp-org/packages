# @材料设备

材料设备目录导入、合规检查与材料表统计（自检辅助）。

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R4.1（需求 Z9，对应职责 7
「限制/禁止使用目录」与职责 12「施工图设计审查」）。

## 定位

- 目录由项目/单位维护，本工具只做**比对与提示**：已登记、未登记、限制、禁止。
- 不替代施工图审查、产品认证或消防/节能专项审查结论。
- 示例目录 `catalog-sample.csv` 中的厂商、规格、依据均为**示例值**，使用前必须替换。

## 依赖

- `base` 包

## 安装

```lisp
@I at-material
```

或：

```lisp
(@:package-install "at-material")
```

## 源文件

| 文件 | 说明 |
|---|---|
| `material.lsp` | 目录导入、块扫描、检查报告、材料表、CSV 导出、菜单 |
| `catalog-extra.lsp` | 结构化目录增强：字段别名/规范化、匹配评分、适配范围、目录版本、属性自动填充、流水线材料表 |
| `material-draw.lsp` | 材料表/二维表出图：at-stat:make-table / table:make / 内置 entmake 兜底 |
| `catalog-sample.csv` | 目录格式示例（8 行虚构数据，使用前替换） |

## 目录 CSV 格式

UTF-8，首行表头。必需列：`名称`；可选列：`类别`、`规格`、`厂商`、`状态`、`依据`、`单位`。
`状态` 取 `允许` / `限制` / `禁止`，空值按「未标注」统计。

```csv
类别,名称,规格,厂商,状态,依据,单位
建筑,断桥铝合金窗,65系列,示例门窗厂,允许,示例目录-待项目替换,樘
```

匹配规则：图块名 + 属性标签/值拼接后，包含目录行的「名称」或「规格」即视为已登记。
块名命中 `@material:whitelist`（默认图框/标题栏）时跳过。

## 函数

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-material:catalog-load` | `file` | 读取目录 CSV，返回字符串键 alist 行表 |
| `at-material:scan` | `ss catalog` | 扫描块参照，返回 `(ename . 目录行)` 表 |
| `at-material:ai-check` | `ss catalog` | AI 入口：合规检查，返回统计 + 明细 alist |
| `at-material:ai-report` | `ss catalog` | `ai-check` 的别名（按计划文档命名） |
| `at-material:report-rows` | `report` | 检查结果 → 报告二维表 |
| `at-material:bom-rows` | `report` | 已登记项按类别/名称/规格/厂商/单位汇总数量 |
| `at-material:csv-save` | `rows file` | 二维表写 CSV |
| `at-material:check` | — | 交互：选目录 → 选块 → 打印报告 → 按配置写 CSV |
| `at-material:bom` | `ss catalog`（省略=交互） | 统计已登记项数量；无交互时返回二维表 |
| `at-material:catalog-show` | `catalog` | 显示目录；省略参数时按配置/交互加载 |
| `at-material:table-draw` | `rows pt opts` | 二维表（首行表头）出图到图面，返回表格 ename/ename 表 |
| `at-material:ai-bom-table` | `ss catalog pt opts` | AI 入口：检查→材料表汇总→出图（无交互） |
| `at-material:bom-draw-interactive` | — | 菜单「材料表出图」：选块 + 插入点后绘制材料表 |

```lisp
(setq cat (at-material:catalog-load "catalog-sample.csv"))
(at-material:ai-check (ssget '((0 . "INSERT"))) cat)
```

## AI 调用

```lisp
;; 目录已在 CAD 可访问路径
(setq cat (at-material:catalog-load "d:/catalog.csv"))
(setq rep (at-material:ai-check (ssget "_X" '((0 . "INSERT"))) cat))
(at-material:report-rows rep)
(at-material:bom-rows rep)
```

无交互、不弹框；目录为空或文件缺失返回 `nil` 并 `princ` 原因。

```lisp
;; 材料表出图（R4.4）：pt 为表格左上角；opts 可选 (("title" . "材料表") ("layer" . "0") ("height" . 2.5))
(at-material:ai-bom-table (ssget "_X" '((0 . "INSERT"))) cat '(0 0 0) nil)
;; 通用二维表出图（如 report-rows / bom-rows）
(at-material:table-draw (at-material:bom-rows rep) '(0 0 0) '(("title" . "材料表")))
```

出图依赖均为可选懒加载：优先 `at-stat:make-table`，回退 `table:make`（表格库），
最后使用内置 entmake 线框+单行文字兜底；仓库中不存在 `at-table` 包，`at-text` 仅作
文字工具参考，不写死为 `:REQUIRED` 依赖。

## 配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@material:catalog-file` | `""` | 目录 CSV 路径；空=每次选择 |
| `@material:report-file` | `""` | 检查报告 CSV 输出路径；空=不写 |
| `@material:bom-file` | `""` | 材料表 CSV 输出路径；空=不写 |
| `@material:whitelist` | `*图框*,*标题*,*TK-*` | 跳过检查的块名模式，逗号分隔 |

## 结构化目录与适配规则（catalog-extra.lsp，2026-12-19）

在保留旧 CSV 与既有函数的基础上增强，所有入口无交互、不弹框：

- **字段别名/规范化**：`at-material:field row key`（支持规范键/中文列名/别名，大小写不敏感；规格与型号互为回退）；
  `at-material:catalog-normalize catalog` 规范化行。可选新列：`编码/名称/规格/型号/类别/厂商/供应商/状态/依据/单位/适配最小外径/适配最大外径/适配孔径/适配最小线径/适配最大线径/版本/生效日期/来源`。
  旧 `catalog-load` 已支持这些可选列，旧返回键（`category/name/spec/vendor/status/basis/unit`）保持不变。
- **匹配与适配过滤**：`at-material:match-score row text`、`at-material:catalog-find catalog query opts`
  （opts 如 `(("w" . 3.0) ("hole" . 5.0))`；适配字段缺失不排除）。
- **目录版本**：`at-material:catalog-version catalog` 返回 `version/effective-date/source/count`（并附中文键）；
  `at-material:catalog-save catalog file` 可选写回 CSV。
- **适配与属性**：`at-material:fits-p row opts`；`at-material:auto-fill ent row`
  只修改块参照**已有**属性标签（同名/别名，不新增属性定义），返回修改个数。
- **流水线材料表**：`at-material:ai-bom-pipeline ss catalog`，at-stat 已加载时 lazy require 并调用
  `at-stat:group-sum`，否则用内置汇总；返回 `category/name/spec/vendor/unit/数量` 行 alist 表。

菜单「材料设备」新增：`目录版本`、`自动填写属性`、`流水线材料表`。

```lisp
(setq cat (at-material:catalog-load "d:/catalog.csv"))
(setq cat (at-material:catalog-normalize cat))
(at-material:catalog-find cat "C65" '(("w" . 3.0) ("hole" . 5.0)))
(at-material:auto-fill (car (entsel)) (car cat))
(at-material:ai-bom-pipeline (ssget "_X" '((0 . "INSERT"))) cat)
```

## 状态

2026-12-07 CAD 实测通过（ZWCAD 24.1s + atlisp-mcp）：示例目录 8 行 + 6 个块
（含 1 个白名单块）→ 允许 2 / 限制 1 / 禁止 1 / 未登记 1；报告 6 行、材料表 4 行、
报告 CSV 379 字节；`ai-report` 别名与 `bom (ss catalog)` 非交互入口同样通过。
目录示例值与厂商信息未经专业校核，使用前必须替换。
2026-12-19 增强 `catalog-extra.lsp`（结构化目录/适配/规则流水线），静态 lint 0 error。版本 0.0.2。
2026-12-28 新增 `material-draw.lsp`（R4.4 材料表出图），版本 0.0.3，静态 lint 0 error。
