# @lisp包验证工具

运行时包验证工具：括号匹配检查、未定义函数检测、重复定义检测、依赖检查等。

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-validate
```

或：
```lisp
(@:package-install "at-validate")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-validate.lsp` | 主程序 |
| `rules.lsp` | 规则驱动图审引擎（6 类 + title-block） |
| `report.lsp` | 图审意见书出图（表格 + 图框 + PDF） |
| `fire.lsp` | 消防设计审查规则集（分区面积/疏散距离/消防车道） |
| `rules-sample.lsp` | 规则文件示例（含图签规则） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.3.1

## 许可证

请查看源码获取许可信息

## 图审规则检查（check.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-dwg-check` | `rules` | 按规则检查全图，返回 `(code ename value expected)` 表 |
| `at-validate:dwg-check` / `C:DWGCHECK` | — | 按配置检查并打印前 20 条 |

## 规则驱动图审（rules.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.1。规则与代码分离，规则表可从 `.lsp` 文件加载。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-check` | `rules` | 检查全图，返回报告行（二维表）；`rules=nil` 时读配置/内置规则 |
| `at-validate:dwg-check-rules` | — | 交互：选规则文件 → 检查 → 打印摘要 → 按配置写 CSV |
| `at-validate:rules-load` | `file` | 加载规则文件（末表达式返回规则表），失败回退内置规则 |
| `at-validate:check-rules` | `rules ss` | 底层检查，返回 `(序号 代码 ename 实测值 期望值)` |
| `at-validate:report-save` | `rows file` | 报告行写 CSV |
| `at-validate:rules-show` / `rules-help` | — | 显示当前规则 / 规则格式说明 |
| `at-validate:pat-match` | `str pat` | 自带通配匹配（`*`/`?`，不区分大小写） |
| `at-validate:attribs` | `e` | 读取块参照属性表（`(标签 . 值)`） |
| `at-validate:chars-ok` | `val chars` | 字符串字符集校验（空字符集视为通过） |

规则类型：`text-height`、`layer-whitelist`、`lineweight`、`required-layers`、
`block-name`（`mode`=allow/deny，用于限禁目录）、`forbidden-text`、`title-block`。

`title-block` 示例（图签必填项 + 格式）：

```lisp
'(("type" . "title-block")
  ("patterns" . ("*图框*" "TK-*"))
  ("required" . ("图号" "工程名称"))
  ("format" . (("图号" 6 40 "0123456789-.ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))))
```

违规代码：`TB-MISSING`（无匹配图框）、`TB-EMPTY`（必填属性为空）、
`TB-FORMAT`（长度/字符集不符）。

```lisp
(at-validate:ai-check nil)                                  ; 用配置/内置规则
(at-validate:ai-check (at-validate:rules-load "rules-sample.lsp"))
```

配置：`@validate:rules-file`（规则文件路径）、`@validate:report-file`（CSV 输出路径）。

状态：2026-12-07 CAD 实测通过（5 条规则命中 6 条违规，报告 7 行，CSV 415 字节；
内置规则命中 3 条；规则文件缺失时回退内置规则）。同日实测 `title-block`：
无匹配图框 → `TB-MISSING`，属性缺 `PROJ` → `TB-EMPTY`，`NUM=A-123`（长度 5 < 6）→ `TB-FORMAT`；
合法图签（`NUM=A-12345`、`PROJ` 有值）→ 0 条违规。


## 图审意见书出图（report.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.3（需求 Z5）。定位仍是自检意见书，
标题固定「施工图自检意见书」，不出具审查结论。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-report-table` | `rows pt widths` | 任意列二维表画成 CAD 表格（线 + 文字），返回图元表 |
| `at-validate:ai-report-sheet` | `rows title pt use-pm` | 图框 + 表体；`use-pm` 非 nil 尝试 at-pm 图框，失败用内置图框 |
| `at-validate:report-plot` | `sheet pdf` | 按图框范围导出 PDF（`plot:ai-pdf`，失败回退 `plot:to-pdf`） |
| `at-validate:ai-check-sheet` | `rules pt pdf` | 检查 → 意见书 → 可选 PDF |
| `at-validate:dwg-check-sheet` | — | 交互：检查 → 选插入点 → 意见书 → 可选 PDF |

配置：`@validate:sheet-mapsheet`（默认 A3）、`@validate:sheet-scale`、
`@validate:sheet-layer`、`@validate:sheet-title`、`@validate:table-text-height`。

状态：2026-12-07 CAD 实测通过（4 行报告 → 46 个表格图元、10 个图框图元；
A3 420×297；PDF 16135 字节）。at-pm 图框分支未在当前环境加载，已保留自动回退。

## 消防设计审查（fire.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.2（需求 Z6，职责 13）。
数值为示例，须按现行消防规范与地方细则校核；只输出提示，不改图。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-fire-check` | `params` | 检查防火分区面积/疏散距离/消防车道，返回 violations + rows |
| `at-validate:fire-check` | — | 交互：选类别、防火分区、疏散路径 → 打印 → 可选 CSV |
| `at-validate:fire-rules-load` | `file` | 加载消防限值文件（末表达式返回规则表） |
| `at-validate:fire-rules-show` | — | 显示限值表 |
| `at-validate:fire-save` | `rows file` | 检查报告写 CSV |
| `at-validate:fire-road-radius` | `e` | 从多段线圆弧 bulge 取最小转弯半径（m） |
| `at-validate:ai-fire-sheet` | `params pt pdf` | 消防检查 → 「消防设计自检意见书」→ 可选 PDF |
| `at-validate:fire-check-sheet` | — | 交互：选类别/分区/路径/车道 → 意见书 → 可选 PDF |

`params` 键：`category`（住宅/公共/地下）、`fire-areas`（闭合多段线/面域）、
`corridors`（LINE/LWPOLYLINE）、`roads`（`width/height/radius` alist 或闭合多段线）。
违规码：`FIRE-AREA`、`FIRE-EGRESS`、`FIRE-ROAD-W`、`FIRE-ROAD-H`、`FIRE-TURN`。

配置：`@validate:fire-rules-file`、`@validate:fire-report-file`、
`@validate:fire-units-per-meter`（默认 1000）、`@validate:fire-category`。

状态：2026-12-07 CAD 实测通过（2400/2800 m² 分区 → 1 条面积超限；
25/45 m 疏散 → 1 条距离超限；车道 3.5/3.8/9 → 宽/高/半径 3 条；4.5/4.2/13 → 0 条；
CSV 375 字节）。补充实测：半径 12000 mm、bulge 0.4142 的圆弧 → 12.0 m；
消防意见书 5 列 6 行 → 43 个表格图元 + 10 个图框图元。
