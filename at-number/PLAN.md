# at-number 功能扩展计划

> @lisp 编号工具（v0.0.6）。给图形（矩形、圆、图块等相同图形）自动编号，新增全能编号（点/文字/块插入点按顺序批量编号）。

## 1. 概览
- 版本 0.0.6 / 分类 Common / 依赖 base
- 菜单：`编号工具`（编号设置/图形编号/全能编号/删除编号）
- 命名空间：`at-number:`；配置前缀 `@number:`

## 2. 现状功能清单（按文件）
| 文件 | 函数 | 功能 |
|---|---|---|
| at-number.lsp | at-number:setup / number-entity / delete-number | 配置对话框、图形自动编号（质心）、删除编号 |
| xuhao.lsp（新增） | at-number:number-string / insertion-point / sort-by-x / sort-by-y / sort-by-snake / default-offset | 编号串格式化、参考点、三种排序、默认偏移 |
| | at-number:xuhao | 交互：选中点/文字/块，按 x/y/snake 顺序批量编号（前缀/后缀/起始号/步长/偏移） |
| | at-number:ai-number | AI 无交互入口，返回文字 ename 列表 |

## 3. 已知问题与扩展点

### P0
- （暂无）

### P1
- **蛇形排序容差**：`at-number:sort-by-snake` 用 `@number:fontsize` 作为同行容差，对稀疏/密集布置可能需人工调参；可加 `@number:snake-row-tol` 配置（参照 `@block:sort-by-snake` 的 rowtol/minrow 思路）。
- **编号格式扩展**：当前为「前缀 + 整数序号 + 后缀」；可扩展补齐位数（如 `01`、`001`，参照 `string:number-format`）与字母序号（A、B、…）。
- **偏移方向**：默认文字放在对象右侧（offset 距离）；可加方向配置（上/下/左/右/四角）。

### P2
- **与 at-block 排序复用**：`@block:sort-by-snake` 为 `@block:` 命名空间且带车位专用「零星块后置」逻辑，不适配通用编号，故独立实现；若通用化可上提 lib。
- **选择集释放**：`at-number:xuhao` 用 `ssget` 后未 `ssset` 释放，与既有 `number-entity` 一致。

## 4. 归属与复用
- 排序（x/y/snake）为通用原子能力，若被 ≥2 包复用可提取到 `lib/src/<ns>/<fn>.lsp`（当前仅 at-number 使用，暂留包内）。

## SLdesign 字节码复核新增 ✅ 2026-11-17

- 新增文件：`num-start.lsp`
- 能力：编号起始串 1/001/a/A/一/壹 及自定义前缀（`ss-numstr+`）
- 已在 `.55`（AutoCAD 2022 + 天正 T20）实测，lint / validate 通过。

## 2026-12 贱人工具箱数字类补缺（number-extra.lsp，已完成）

来源：贱人工具箱 6.6 菜单「中文数字/干支编号/组合凑数/随机增减」。

- `at-number:ai-chinese`：数字↔中文，支持负数与万亿；`lower`/`upper`/`number`。
- `at-number:ai-ganzhi`：年份→六十甲子。
- `at-number:ai-subset-sum`：子集求和凑数（上限 24 个数）。
- `at-number:ai-random-delta` / `ai-randomize-text`：随机序列与选中数字文字随机改写。
- `at-number:ai-text-chinese`：选中数字文字批量转中文。

菜单「编号工具1」5 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：`ai-chinese` 105→`一百零五`/`壹佰零伍`、
`一百零五`→105；`ai-ganzhi` 2024→`甲辰`；`ai-subset-sum` 1,2,3,4 凑 5→`(1 4)`；
`ai-randomize-text` 把 `100` 随机改成 95~105；`ai-text-chinese` 把 `105`/`2024`
改成 `壹佰零伍`/`贰仟零贰拾肆` 且跳过非数字文字。

实测修掉的 2 个 bug：
1. 动态作用域下局部变量 `rem` 覆盖了内置函数 `rem`，`cn-lower-n` 在 CAD 里报
   `参数类型错误: 15`；改名为 `restn`（`first` 同理改名 `isfirst`）。
2. `m:rand` 把状态 `$xn` 声明成局部变量，每次都用 `(getvar "DATE")` 重新播种，
   同一秒内连续调用返回相同值（实测 `(8.61413 8.61413 8.61413)`）。
   本包改为自带 Park-Miller LCG `at-number:rand`（全局 `*at-number:seed*` 逐次递进，
   初值混入 `CPUTICKS`），不再依赖 `m:rand`。`lib/src/m/rand.lsp` 同样问题，
   如需修复应在 lib 仓库单独提交。

## 补充二（2026-12-08）

- 新增沿线编号（等距 + 补零 + 前缀 + 文字切线角）与顶点编号；菜单「编号工具2」；CAD 实测 2/2 通过（300 长线间距 100 → 4 个编号）。

## 2026-12-19 多人绘图编号（user-number.lsp，已完成）

- 新增配置：`@number:user-prefix`（""）、`@number:user-start-char`（"A"）、
  `@number:user-step`（1）、`@number:user-id`（可选，""）。
- `at-number:ai-user-sequence (n prefix start-char step)`：生成编号序列，支持
  纯字母 A..Z、AA、AB…；字母+数字 `A1,A2…`；纯数字 `001,002…`；前缀可自定义。
- `at-number:ai-number-user-attribs (ents tag n prefix start-char step)`：
  按输入顺序给属性块已有属性写编号（复用 `block:get-attributes` /
  `block:set-attributes`，与 at-block 路线编号一致）；缺少属性的块跳过不占号；
  只修改已有属性、不新增；整体 `_.UNDO Begin/End`；返回修改的块 ename 表。
- `at-number:user-config`：读取 4 项多人编号配置。
- 支持多人绘图场景：不同用户传不同 prefix/start-char（如 `A-`/`A` 与 `B-`/`A`）。
- pkg.lsp 版本 0.0.8 → 0.0.9，`:FILES` 追加 `"user-number"`；README 补充章节；
  `atlisp-lint` 0 error。

## 2026-12-26 工程桩自动编号+坐标表联动（pile-coords.lsp，已完成）

来源：论坛《工程桩自动编号及提取坐标程序》（reports/forum-insights-20261221.md）。

- 新增 `packages/at-number/pile-coords.lsp`，`pkg.lsp` 的 `:FILES` 追加 `"pile-coords"`。
- `at-number:ai-pile-coords (ents opts)`（别名 `@at-number:ai-pile-coords`）：
  复用 `at-number:sort-by-x/y/snake`，排序后的同一份列表同时生成桩号与坐标表；
  opts 字符串键支持 `prefix/suffix/start/step/order/label-mode/coord-mode/csv/table-pt/title`。
  `label-mode` 支持 `text` 旁置文字与 `attrib` 写块已有属性（标签 `tag`，缺属性块跳过不占号）；
  `coord-mode` 支持 `insert` 插入点与 `center` 包围盒中心；CSV 表头 `点号,X,Y,Z,说明`，
  X/Y 按 `@dim:units`（默认 3 位），Z 固定 3 位；`table-pt` 非 nil 时用 `table:make` 绘表。
  返回 `(结果表 csv路径 表格ename)`，失败返回 nil 并 princ 原因。
- 交互入口 `@at-number:pile-coords`（别名 `at-number:pile-coords`），菜单「编号工具 → 桩编号+坐标」。
- `atlisp-lint` 对 pile-coords.lsp 与 pkg.lsp 0 error。
