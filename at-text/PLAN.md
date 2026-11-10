# at-text 功能扩展计划

## 2026-11 多字符串查找替换

论坛需求「一次性多字符串查找替换程序」已落地到 `misc-ext.lsp`：

- `@text:replace-pairs`：单遍扫描，按最先出现的匹配替换，替换文本不再参与
  后续匹配（`("A"."B") ("B"."C")` 对 `"A"` 只得到 `"B"`），返回逐组计数。
- `@text:ai-find-multi`：AI 入口，一次多组映射，支持 dry-run 预演和文件过滤。
- `@text:find-multi`：交互入口，读 UTF-8 映射文件（每行 `查找=替换` 或
  `查找<TAB>替换`，跳过空行和 `#`/`;` 注释），或手工逐行输入。
- 同时修复既有 `@text:ai-find` 的多处运行时问题：`vla-get-filename` /
  `vlax-vla-item` / `vl-filename-as-tstring` 在本方言不存在，改为
  `vla-get-fullname` / `vla-item`；`@text:entity-content` 末尾多余 `nil`
  导致恒返回 nil。

已知限制：CAD 脚本内 `vla-activate` 不能同步切换文档，`ssget` 始终作用于
当前图纸，因此 `ai-find` / `ai-find-multi` 只处理当前活动图纸；其他已打开
图纸需切换后分别执行。

CAD 实测（AutoCAD 24.1s）：`QQ甲QQ乙` + `QQA` 经四组映射后得到
`QQAQQB` + `QQB`（无级联）；dry-run 内容不变且计数一致。

## 2026-11 文字刷（支持块内文字）

论坛需求「文字刷-支持块内及部份天正文字」已落地到 `painter.lsp`：

- `@text:text-props` / `@text:paint-one` / `@text:text-ents`
- `@text:ai-paint-text`（无交互，返回 updated/skipped/definitions）
- `@text:paint-text`（菜单「文字工具 → 文字刷」）

已知限制：块内文字修改的是块定义，影响所有同名参照；天正只做
`TCH_TEXT`/`TCH_MTEXT` 的组码级尽力同步，其余 TCH 子类型跳过并计数。

## 2026-10 iMini 复现（文字增强）

并入自原 mini-text，共 18 个 AI 无交互入口、16 个交互命令，分 4 个文件：

| 文件 | 内容 |
|---|---|
| `text-tools.lsp` | 菜单 + 公共辅助（文字统一读取、样式设置、MTEXT 构造） |
| `text-edit.lsp` | sedit / cht / text-order / join-text / text2mtext / exp-text / tbox |
| `font-ext.lsp` | fix-fonts / use-myfonts |
| `att-ext.lsp` | att2text / text2att / match-att / att-list |
| `misc-ext.lsp` | text2clipboard / text-lib / find（多文件查找替换） |

### iMini 命令映射

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_sedit / mini_cht | `@text:ai-sedit` / `@text:ai-cht` | ✅ |
| mini_text_order / mini_exp_text / mini_join_text / mini_text2mtext | 同名 ai 入口 | ✅ |
| mini_tbox | `@text:ai-tbox` / `ai-tbox-refresh` / `ai-tbox-refresh-all` | ✅ |
| mini_text_2_clipboard | `@text:ai-text2clipboard` | ✅ |
| mini_text_lib | `@text:ai-text-lib` | ✅ |
| mini_find | `@text:ai-find` | ✅ |
| mini_fix_fonts / mini_use_myfonts | `@text:ai-fix-fonts` / `@text:ai-use-myfonts` | ✅ |
| mini_att2text / mini_text2att / mini_MatchAttribs / mini_attrib_list | `@text:ai-att2text` / `ai-text2att` / `ai-match-att` / `ai-att-list` | ✅ |

### 未实现（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P1 | mini_text2pl（文字变线） | 需要 TrueType 字形轮廓提取，LISP 层只能近似，且 iMini 用外部 text2svg |
| P1 | mini_shell_text（外部编辑器书写） | 依赖外部编辑器 + 临时文件回读 |
| P2 | mini_exedit（动态菜单编辑） | 依赖 iMini 自有数字面板机制 |
| P2 | mini_style_any/hz/khz | 已由 fonts 包 `fonts:ai-style*` 覆盖 |

### 已知限制

- 文字外框（tbox）为静态矩形，需手动或调用 `ai-tbox-refresh` 更新。
- `ai-find` 只处理已打开的文档，不遍历磁盘 dwg。
- 词库按行读取，UTF-8 无 BOM。
