# @lisp 字体库

CAD 常用字体集合。包含天正、PKPM、探索者等字体。自动配置 ACAD 环境变量，修复缺失字体问题。

## 典型使用场景

**打开别人的图纸，中文变 `?` 或方块**（最常见）：
1. `fonts:diagnose-ui`（菜单「字体体检」）→ 查看问题类别：缺字体文件 / 缺大字体 / 空主字体 / MTEXT 行内字体（含块内）/ FONTALT 兜底。
2. `fonts:auto-fix`（菜单「一键修复字体」）→ 缺文件回退到 `tssdeng.shx`、缺大字体补 `hztxt.shx`、行内缺失字体替换为宋体、FONTALT 为空时补 `tssdeng.shx`，回车用默认值。
3. 发图给别人需字形一致时，用 `fonts:unify` 统一到系统 TTF；钢筋符号再用 `fonts:rebar-conv` 转换。

**只想检查不想改**：`fonts:ai-diagnose` 返回问题清单，不修改图纸。
**只查行内字体**：`fonts:inline-check`（菜单「行内字体检查」）/ `fonts:ai-inline-check`。
**字体映射兜底**：`fonts:fontalt-check`（菜单「FONTALT 字体兜底」）。

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `fonts:merge` | 无 | 归并字体样式，将中文字体替换为系统 TTF 字体 |
| `fonts:merge1` | 无 | 归并字体样式（旧版实现） |
| `fonts:nulltoFonts` | `shxx shxb ttf` | 替换空字体为指定字体文件 |
| `fonts:check` | 无 | 检查字体文件是否存在，返回缺失列表 |
| `fonts:check_fontfile` | `sty ttf wid` | 检查并修复单个字体样式 |
| `fonts:fix-fonts` | `tips` | 自动修复缺失字体 |
| `fonts:use_myfonts` | 无 | 批量替换字体为用户默认字体 |
| `fonts:style-any` | 无 | 字形快速设置（创建/修改文字样式） |
| `fonts:style-hz` | 无 | 批量设置 HZ 系列文字样式 |
| `fonts:style-khz` | 无 | 批量设置 KHZ 系列文字样式 |
| `fonts:font-list` | 无 | 字体库清单（SHX 文件 + 当前图样式） |
| `fonts:unify` | 无 | 字体统一：目标字体可控、仅缺失/全部、预览后执行、U 回退 |
| `fonts:ai-unify` | `target mode dry-run` | 字体统一 AI 入口，返回变更清单 |
| `fonts:rebar-table` | 无 | 钢筋符号转换表（TSSD 代码 ↔ Unicode 字符） |
| `fonts:rebar-conv-str` | `str direction scope` | 钢筋代码 ↔ Unicode 双向字符串转换（纯函数） |
| `fonts:rebar-conv-ents` | `ents direction scope dry-run` | 对实体列表批量转换（只重写组码 1） |
| `fonts:rebar-conv` | 无 | 钢筋符号转换（交互：预览→确认→U 回退） |
| `fonts:ai-rebar-conv` | `direction scope dry-run` | 钢筋符号转换 AI 入口，返回变更清单 |
| `fonts:font-type` | `name` | 判断字体类型（`shx`/`ttf`/`unknown`） |
| `fonts:bigfont-issue` | `style-tuple` | 检测单样式是否缺大字体，返回问题类型或 nil |
| `fonts:collect-bigfont-issues` | 无 | 扫描全部样式，返回缺大字体清单 |
| `fonts:bigfont-check` | 无 | 检测并显示缺少大字体的样式（交互） |
| `fonts:fix-bigfont` | 无 | 为缺少大字体的样式设置大字体（交互，默认 hztxt.shx） |
| `fonts:ai-bigfont-check` | 无 | 检测缺大字体的 AI 入口，返回清单 |
| `fonts:ai-fix-bigfont` | `big-font` | 为缺大字体样式设大字体的 AI 入口 |
| `fonts:font-exists-p` | `name` | 判断字体文件是否存在（用于缺字体检测） |
| `fonts:style-problems` | `style-tuple` | 分类单个样式的字体问题 |
| `fonts:diagnose` | 无 | 体检文字样式，返回问题清单（缺文件/缺大字体/空字体） |
| `fonts:diagnose-all` | 无 | 综合体检：样式 + MTEXT 行内字体（含块内）+ FONTALT/FONTMAP |
| `fonts:diagnose-ui` | 无 | 综合体检并分类显示（交互） |
| `fonts:ai-diagnose` | 无 | 综合体检 AI 入口，返回清单 |
| `fonts:ai-auto-fix` | `shx-eng shx-chn` | 按体检结果修复文字样式（AI） |
| `fonts:ai-auto-fix-all` | `shx-eng shx-chn inline-font inline-mode` | 综合修复（样式 + 行内 + FONTALT） |
| `fonts:auto-fix` | 无 | 综合一键修复（交互） |
| `fonts:inline-fonts` | `str` | 提取 MTEXT 字符串中的行内字体名 |
| `fonts:fix-inline-str` | `str old new` | 替换 MTEXT 行内字体代码（纯函数） |
| `fonts:inline-issue` | `name` | 分类行内字体（missing/unverified） |
| `fonts:collect-inline-issues` | `in-blocks` | 扫描 MTEXT 行内字体问题（含块定义） |
| `fonts:inline-check` | 无 | 行内字体检查（交互） |
| `fonts:ai-inline-check` | 无 | 行内字体检查 AI 入口 |
| `fonts:ai-fix-inline` | `new-font mode` | 替换行内缺失字体（AI） |
| `fonts:inline-fix` | 无 | 替换行内缺失字体（交互） |
| `fonts:fontalt-status` | 无 | 检查 FONTALT/FONTMAP 状态 |
| `fonts:fontalt-check` | 无 | 显示 FONTALT/FONTMAP 状态（交互） |
| `fonts:ai-fontalt-check` | 无 | 检查 FONTALT/FONTMAP（AI） |
| `fonts:ai-fontalt-fix` | `font` | FONTALT 为空/缺失时设为可用字体（AI） |
| `fonts:fontalt-fix` | 无 | 设置 FONTALT 兜底字体（交互） |

## 包含字体文件

| 字体文件 | 说明 |
|----------|------|
| `gbhzfs.shx` | 国标汉字仿宋字体 |
| `China.shx` | 中文字体 |
| `Gbcbig.shx` | 国标大字体 |
| `hztxt.shx` | 汉字字体 |
| `Pkpmeng.shx` | PKPM 英文字体 |
| `romans.shx` | 罗马字体 |
| `Tssdchn.shx` | 天正汉字字体 |
| `Tssdeng.shx` | 天正等线字体 |
| `Tssdeng2.shx` | 天正等线字体 2 |
| `yjkeng.shx` | 盈建科英文字体 |
| `yjkchn.shx` | 盈建科中文字体 |
| `txt.shx` | 标准文本字体 |

## 依赖

- 无（独立字体包）

## 安装

```lisp
(@:package-install "fonts")
```

## AI 调用

以下入口**无交互**（不弹窗、不取点），可由 MCP `eval_lisp` 直接调用；
成功返回结果，失败返回 `nil` 并用 `princ` 说明原因。

| 函数 | 参数 | 说明 / 示例 |
|---|---|---|
| `fonts:ai-style` | `name shx ttf height width oblique` | 创建/修改文字样式。`shx` 可 `"主.shx,大.shx"` 组合，`ttf` 优先。`(fonts:ai-style "HZ" "tssdeng.shx,hztxt.shx" nil 0 0.8 0)` |
| `fonts:ai-style-hz` | 无 | 批量设置 HZ 系列样式（hztxt/hzdbt/hztr）。`(fonts:ai-style-hz)` |
| `fonts:ai-style-khz` | 无 | 批量设置 KHZ 系列样式（kht/kdb/khtz）。`(fonts:ai-style-khz)` |
| `fonts:ai-font-list` | `out-file` | 列出 SHX 字体与当前图样式；无 `out-file` 返回 `(shx列表 样式表)`，有则写文件并返回路径。`(fonts:ai-font-list nil)` |
| `fonts:ai-unify` | `target mode dry-run` | 统一样式字体。`target` 为 TTF 名或 `"主.shx,大.shx"`；`mode` 为 `"missing"`/`"all"`；`dry-run` 为 T 只预览。`(fonts:ai-unify "仿宋" "missing" T)` |
| `fonts:ai-rebar-conv` | `direction scope dry-run` | 转换全文钢筋符号：TSSD 代码 `%%130~%%133` ↔ Unicode 竖线字符（U+2330~2333）。`direction` 为 `"utf"`（代码→Unicode，统一字体到 TTF 后用）或 `"shx"`（Unicode→代码，改用 TSSD 字体用，含 MTEXT `\U+2330` 转义）；`scope` 为 `"rebar"`（仅 %%130~133）或 `"all"`（含 %%c/%%d/%%p）；`dry-run` 为 T 只预览。`(fonts:ai-rebar-conv "utf" "rebar" T)` |
| `fonts:ai-bigfont-check` | 无 | 检测主字体为 SHX 但未设大字体的样式（中文会缺字，典型如 Standard 用 txt）。返回 `((样式名 主字体 大字体 问题类型) ...)`，问题类型 `"shx-no-bigfont"`（确定）/`"unknown-no-bigfont"`（需确认）。`(fonts:ai-bigfont-check)` |
| `fonts:ai-fix-bigfont` | `big-font` | 为确定缺大字体的样式设置大字体（仅处理 `shx-no-bigfont`）。`(fonts:ai-fix-bigfont "hztxt.shx")` |
| `fonts:ai-diagnose` | 无 | **综合**体检：样式 + MTEXT 行内字体（含块内）+ FONTALT/FONTMAP。返回 `((类别 位置 角色 字体名) ...)`，类别 `empty`/`missing`/`no-bigfont`/`unverified`/`inline-missing`/`inline-unverified`/`fontalt-empty`/`fontalt-missing`/`fontmap-missing`。`(fonts:ai-diagnose)` |
| `fonts:ai-auto-fix` | `shx-eng shx-chn` | 按体检结果修复**文字样式**（缺省 `tssdeng.shx`/`hztxt.shx`，`unverified` 不动）。`(fonts:ai-auto-fix "tssdeng.shx" "hztxt.shx")` |
| `fonts:ai-auto-fix-all` | `shx-eng shx-chn inline-font inline-mode` | 综合修复（样式 + 行内 + FONTALT），返回 `(样式列表 行内句柄列表 FONTALT新值)`。`(fonts:ai-auto-fix-all "tssdeng.shx" "hztxt.shx" "宋体" "missing")` |
| `fonts:ai-inline-check` | 无 | 检查 MTEXT 行内字体。返回 `((类别 句柄 inline 字体名) ...)`。`(fonts:ai-inline-check)` |
| `fonts:ai-fix-inline` | `new-font mode` | 替换行内缺失字体；`mode` 为 `"missing"`（仅确定缺失）/`"all"`（含待确认）。`(fonts:ai-fix-inline "宋体" "missing")` |
| `fonts:ai-fontalt-check` | 无 | 检查 FONTALT/FONTMAP。`(fonts:ai-fontalt-check)` |
| `fonts:ai-fontalt-fix` | `font` | FONTALT 为空/缺失时设为可用字体（缺省 tssdeng.shx）。`(fonts:ai-fontalt-fix "tssdeng.shx")` |

## 源文件

| 文件 | 说明 |
|------|------|
| `fonts.lsp` | 主程序源码 |
| `fix-font.lsp` | 字体修复工具 |
| `style.lsp` | 文字样式管理（style-any/hz/khz；set-fonts 按 DXF 标准 组码3=主/4=大） |
| `font-list.lsp` | 字体库清单 |
| `unify.lsp` | 字体统一（可预览/可回退） |
| `rebar.lsp` | 钢筋符号转换（TSSD 代码 ↔ Unicode） |
| `bigfont.lsp` | 大字体检测与修复（主字体 SHX 未设大字体时中文缺字） |
| `diagnose.lsp` | 字体体检与一键修复（缺文件/缺大字体/空字体 + FONTALT/FONTMAP） |
| `inline.lsp` | MTEXT 行内字体检查/修复（含块定义内文字） |
| `*.shx` | 字体文件 |
| `pkg.lsp` | 包清单 |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 1.0.35
- **分类**: 文本
- **网站**: http://atlisp.cn
