# fonts 功能扩展计划

> @lisp 字体库：CAD 常用字体集合 + 文字样式管理。含天正、PKPM、探索者等字体，
> 自动配置 ACAD 环境变量，修复缺失字体。
> v1.0.35，文本类，独立字体包（无依赖）。

## 1. 概览

- 版本 1.0.35 / 分类 文本 / 无依赖
- 规模：9 个 .lsp（`fonts.lsp` 主程序 + `fix-font.lsp` 修复 + `style.lsp`/`font-list.lsp` +
  `unify.lsp` 字体统一 + `rebar.lsp` 钢筋符号转换 + `bigfont.lsp` 大字体检测/修复 +
  `diagnose.lsp` 字体体检/一键修复 + `inline.lsp` 行内字体检查/修复）
- 本轮 iMini 复现新增：`style_any`（字形快速设置）、`style_hz`/`style_khz`（HZ/KHZ 系列）、
  `font_list`（字体库清单）；缺失字库替换（`fix_fonts`/`use_myfonts`）已归 `at-text`，本包不重复
- 2026-12 raw/fonttools 脚本分析新增：钢筋符号转换（`rebar.lsp`，见「已实现」#6 与第 5 节）
- 2026-12-10 新增：大字体检测/修复（`bigfont.lsp`，见「已实现」#7/#8）；同时修正 `set-fonts`
  组码方向（3=主/4=大），连带修复 make-style/apply-series/ai-style-hz 等的字体写反问题
- 2026-12-10 新增：字体体检 + 一键修复（`diagnose.lsp`，见「已实现」#9/#10），统一覆盖
  缺文件/缺大字体/空主字体，解决「打开别人图纸中文变 ?」的高频场景
- 2026-12-10 新增：MTEXT 行内字体 + 块内文字检查/修复（`inline.lsp`，见「已实现」#11）；
  FONTALT/FONTMAP 兜底检查（`diagnose.lsp`，见「已实现」#12）；综合体检改用 `diagnose-all`

## 2. 已实现

| # | 命令 | 交互入口 | AI 入口 | 说明 |
|---|---|---|---|---|
| 1 | 字形快速设置 | `fonts:style-any` | `fonts:ai-style` | 创建/修改文字样式（SHX+TTF、字高、宽度系数、倾斜角） |
| 2 | HZ 字形设置 | `fonts:style-hz` | `fonts:ai-style-hz` | 批量设置 hztxt/hzdbt/hztr 样式（主字体+大字体） |
| 3 | KHZ 字形设置 | `fonts:style-khz` | `fonts:ai-style-khz` | 批量设置 kht/kdb/khtz 样式（主字体+大字体） |
| 4 | 字体库清单 | `fonts:font-list` | `fonts:ai-font-list` | 列出支持路径 SHX 文件 + 当前图文字样式 |
| 5 | 字体统一 | `fonts:unify` | `fonts:ai-unify` | 目标字体可控、仅缺失/全部、dry-run 预览、一次 U 回退（2026-11-16） |
| 6 | 钢筋符号转换 | `fonts:rebar-conv` | `fonts:ai-rebar-conv` | TSSD 代码 %%130~133 ↔ Unicode 竖线字符（U+2330~2333）双向转换，含 MTEXT `\U+` 转义、dry-run、预览确认、U 回退（2026-12-10，源自 raw/fonttools） |
| 7 | 大字体检测 | `fonts:bigfont-check` | `fonts:ai-bigfont-check` | 检测主字体为 SHX（如 Standard 用 txt）但未设大字体→中文缺字；返回问题清单，区分确定/疑似（2026-12-10） |
| 8 | 大字体修复 | `fonts:fix-bigfont` | `fonts:ai-fix-bigfont` | 为确定缺大字体的样式设置大字体（默认 hztxt.shx），保留原主字体（2026-12-10） |
| 9 | 字体体检 | `fonts:diagnose-ui` | `fonts:ai-diagnose` | 一次性诊断全图：缺字体文件 / 缺大字体 / 空主字体 / 类型待确认，按类别返回（2026-12-10） |
| 10 | 一键修复 | `fonts:auto-fix` | `fonts:ai-auto-fix` | 按体检结果自动修复：缺文件回退默认 SHX、缺大字体补 hztxt、SHX 主字体自动补大字体；unverified 不动（2026-12-10） |
| 11 | 行内字体检查/修复 | `fonts:inline-check` | `fonts:ai-inline-check` | 扫描 MTEXT 行内 f/F 字体代码（含块定义内），缺失的确定项可替换，待确认项不自动改（2026-12-10） |
| 12 | 字体兜底 | `fonts:fontalt-check` | `fonts:ai-fontalt-check` | 检查 FONTALT（缺字体替换字体）与 FONTMAP（映射文件）；FONTALT 为空/失效可自动补（2026-12-10） |

新增底层函数：`fonts:make-style`、`fonts:set-fonts`、`fonts:apply-series`、`fonts:series-hz`、
`fonts:series-khz`、`fonts:collect-shx`、`fonts:collect-styles`、`fonts:style-line`、
`fonts:support-paths`、`fonts:font-type`、`fonts:bigfont-issue`、`fonts:collect-bigfont-issues`、
`fonts:ttf-names`、`fonts:fonts-dir`、`fonts:issue-label`、`fonts:font-exists-p`、
`fonts:style-problems`、`fonts:diagnose`、`fonts:diagnose-label`、`fonts:diagnose-all`、
`fonts:fontalt-status`、`fonts:ai-fontalt-fix`、`fonts:inline-fonts`、`fonts:fix-inline-str`、
`fonts:inline-issue`、`fonts:collect-inline-issues`、`fonts:ai-fix-inline`。

## 3. 未实现（backlog）

- **P1 主字体可配置**：HZ/KHZ 系列主字体固定 `tssdeng.shx`；计划支持用户自定义主字体
  （如 `gbenor.shx`/`romans.shx`），并通过配置项或交互选择。
- **P1 缺失大字体回退**：`make-style` 直接设置 `BigFontFile`，不检查 `findfile`；当 hzdbt/hztr/
  kht/kdb/khtz 等字体未随包分发时，应回退到 `hztxt.shx` 或提示缺失。
- **P2 style_any 面板**：iMini `style_any` 为面板式（预览 + 多参数）；当前为命令行交互，
  计划 DCL/@lisp 面板。
- **P2 字体列表可视化**：`font-list` 目前仅命令行列表/写文件；计划输出表格并支持按样式/字体过滤。

## 4. 已知限制

- `fonts:make-style` 对 TTF 用 `vla-setfont`（charset 134/pitch 2，GB2312）；对 SHX 主/大字体
  改用 `fonts:set-fonts`（`entmod` 直写组码 3/4）。**2026-12-10 修正**：DXF 标准（AutoCAD
  官方 DXF 参考，2006~2026 各版本一致）为 组码 3=主字体、4=大字体；此前 v1.0.32 及更早的
  注释「4=主、3=大」有误，`set-fonts` 把 main→4、big→3 写反（主字体被写进大字体槽），已
  修正为 main→3、big→4。实测 AutoCAD 2022 的 VLA `FontFile`/`BigFontFile` 与组码映射正确
  （FontFile↔3、BigFontFile↔4），不存在「VLA 互换 bug」——此前描述为误诊。设置字体前仍未
  校验字体文件是否存在于支持路径。
- `oblique` 参数统一按「度」输入，内部 `(* pi (/ oblique 180.0))` 转弧度。
- 本方言 `and`/`or` 只返回 `T`/`nil`；`(strcat nil ...)` 会报错，字体为空时已用空串兜底
  （`fonts:style-line`、`fonts:collect-styles` 的组码 3/4 可能为 nil）。
- 本包原无菜单组；本轮新增「@lisp字体库」菜单组（`style.lsp`/`font-list.lsp` 内联
  `@:add-menu`：字形快速设置/HZ字体系列/KHZ字体系列/字体库清单）。
- `fonts:rebar-conv` 只处理顶层实体（ssget 选择集），块定义内文字（INSERT 内部的
  TEXT/ATTDEF）不转换；需要时参照 `at-text` 的 painter 走块定义入口。
- `rebar-table` 采用 raw 脚本的映射（%%130~133 ↔ U+2330~2333 竖线字符）。注意
  `at-text/chars.lsp` 的字符表把 %%130~133 标注为 Ⅰ~Ⅳ 级钢筋（不同字体族在同一代码
  位画不同字形）；若目标字体映射不同，重定义 `fonts:rebar-table` 即可。

## 5. raw/fonttools 脚本分析（2026-12-10）

对 `/media/data/Public/raw/fonttools/` 下 12 个 GBK 编码脚本逐一分析，结论：

| 脚本 | 功能 | 处理 |
|---|---|---|
| wt探索者字体换 / xmwt改tssd的钢筋符号 | TSSD 钢筋代码 ↔ Unicode 转换 | ✅ 已吸收为 `rebar.lsp`（修复原脚本 bug，见下） |
| 文字连接wzlj / Text_change交换 / tta、ttb合并分离 / WZ刷字内容 / 相同刷xts / 修改文字GT / WZJZh表字居中 / WR文字线倾斜 / CTB复制文字齐线 | 文字编辑类工具 | 已由 `at-text` 覆盖（join-in-line / transpose / split / painter / sedit / text-on-line / table-align），不重复实现 |
| 梁配筋分向（X、Y）显示 | 结构配筋平面布置 | 归结构领域（at-structure 类），与字体无关 |

原脚本 bug / 未照抄项：
- `CAI-STRING-SBUST` 的「空串 pattern」行（如 `(CAI-STRING-SBUST "%%130" "" V1)`）是
  死代码或死循环风险，未收录；
- `F/f → %%132`、`%%145 删除` 属破坏性替换（会改普通字母），未收录；
- 未处理 MTEXT `\U+2330` 转义形式与 3 位 hex 补零（本包 `fonts:rebar-escape` 已补）；
- `wcmatch` 单参形式跨 CAD 不一致（ZWCAD 只认两参），本包统一用 `vl-string-search`。
