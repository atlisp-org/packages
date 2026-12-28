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
| mini_shell_text | `@text:ai-shell-text` / `@text:shell-text` | ✅ |
| mini_fix_fonts / mini_use_myfonts | `@text:ai-fix-fonts` / `@text:ai-use-myfonts` | ✅ |
| mini_att2text / mini_text2att / mini_MatchAttribs / mini_attrib_list | `@text:ai-att2text` / `ai-text2att` / `ai-match-att` / `ai-att-list` | ✅ |

### 未实现（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P1 | mini_text2pl（文字变线） | 需要 TrueType 字形轮廓提取，LISP 层只能近似，且 iMini 用外部 text2svg |
| P1 | mini_shell_text（外部编辑器书写） | ✅ 2026-12-28 已完成：`shell-text.lsp` 实现 `@text:ai-shell-text` / `@text:shell-text`，外部编辑器临时文件回读为 MTEXT（详见文末）。 |
| P2 | mini_exedit（动态菜单编辑） | ✅ 2026-12-28 已完成：`exedit.lsp` 实现 `@text:ai-exedit` / `@text:exedit` / `C:EXEDIT`，动态 DCL 菜单词库单选联动编辑框（详见文末）。 |
| P2 | mini_style_any/hz/khz | 已由 fonts 包 `fonts:ai-style*` 覆盖 |

### 已知限制

- 文字外框（tbox）为静态矩形，需手动或调用 `ai-tbox-refresh` 更新。
- `ai-find` 只处理已打开的文档，不遍历磁盘 dwg。
- 词库按行读取，UTF-8 无 BOM。

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`chars.lsp`
- 新增能力：字符系统（数字/钢筋/标高/单位/符号）、屏幕选字、文字属性批量修改、沿线写字、文字箭头
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。

## SLdesign 字节码复核新增 ✅ 2026-11-17

- 新增文件：`avoid.lsp`
- 能力：文字避让（right/left/up/down/auto + 间隙），复现 SLdesign `wzbr`
- 已在 `.55`（AutoCAD 2022 + 天正 T20）实测，lint / validate 通过。

## 第三轮（2026-11-17）

- ✅ 文字匹配 6 连（`match.lsp`）：字高/样式/内容/角度/X/Y，AI 入口 `@text:ai-match-*`。
- ✅ 图元转文字（`explode.lsp`）：`@text:ai-geometry-to-text`（写 L= / A=）。
- ⚠ 文字转图元：本环境 TEXT 的 ActiveX 无 Explode 方法（报“未知名称: Explode”），
  已实现尽力而为并提示；批量文字变线需 ET 的 TXTEXP 或自绘字形，暂不实现。

## 论坛需求：词库与词典替换打通（✅ 2026-11-28）

- 重写 `word-lab.lsp`：去掉加载期全局变量/硬编码图层，改为 `@text:` 命名空间 + 4 个配置项；`C:CK` 保留。
- 新增 `word-replace.lsp`：`@text:word-map-load` / `ai-word-replace` / `word-replace` / `C:WORD-REPLACE`。
- `text-tools.lsp` 增加 `@text:tch-text-p` / `tch-get-content` / `tch-set-content`，`entity-content` / `set-content` 支持 TCH_TEXT。
- `misc-ext.lsp` 的多组替换过滤器加入 `TCH_TEXT`。
- 待 CAD 实测：单词插入/多行插入、词典预演/执行、TCH_TEXT 替换回读、普通 TEXT 不受影响。

## 公众号需求：文字互换/属性刷新/DCL 输入（✅ 2026-11-28）

- 新增 `edit-ext.lsp`：`ai-swap-text` / `ai-attr-refresh` / `ai-text-input` 与三个命令。
- 属性刷新用 `_.ATTSYNC _N <块名>`；语义是同步属性定义、保留已填值，不重置默认值。CAD 实测返回块名表且不抛错。
- DCL 输入面板只做文字+字高，确定后点取插入点。

## 2026-12 贱人工具箱文字类补缺（text-content.lsp，已完成）

来源：贱人工具箱 6.6 菜单「拆分文字/只留数字/首尾颠倒/小数补零/行列翻转」。

- `@text:ai-split` / `@text:split-text`：按字符或分隔符拆分文字，保留样式/图层/角度。
- `@text:ai-keep-only` / `@text:keep-only`：按 digit/alpha/alnum/chinese/space/punct/custom 过滤字符。
- `@text:ai-reverse` / `@text:reverse`：`string:reverse` 中文安全反转。
- `@text:ai-pad-decimal` / `@text:pad-decimal`：纯数字文字统一小数位（含四舍五入）。
- `@text:ai-transpose` / `@text:transpose`：按 rows×cols 网格把内容行列翻转。

菜单「文本3」5 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：5 个 AI 入口全部通过——
`ai-split` 拆 `AB-123-45` 为 3 段且按原宽度排开、删原文字；`ai-keep-only`
digit→`13`、chinese→`中`；`ai-reverse` `abc中南`→`南中cba`；
`ai-pad-decimal` `3.5/2/-1.257`→`3.50/2.00/-1.26`；`ai-transpose` 2×2 网格
`A B / C D`→`A C / B D`。

实测修掉的 3 个 bug：
1. `@text:ai-split` 的 `polar` 参数顺序写反（`(polar pt (* i step) ang)`），
   导致拆出的文字全部叠在原点；正确为 `(polar pt ang distance)`。
2. `@text:ai-split` 结尾多了一次 `(reverse res)`，返回顺序与位置顺序相反。
3. `@text:sort-by-position` 用 `(car (assoc 'pt x))` / `(cadr (assoc 'pt x))`
   取值，实际拿到符号 `PT` 和 x（而非 y），比较时直接报
   `用于比较的参数类型不正确: PT PT`；`@text:ai-transpose`、
   `text-edit.lsp` 的两处排序都受此影响，已一并修复（改 `(cdr (assoc 'pt x))` +
   `equal` 容差判别同一行）。

## 2026-12 文字补充第二轮（text-extra2.lsp，未 CAD 实测）

新增 9 个无交互 AI 入口 + 9 个菜单项（菜单「文本4」），全部全参数、失败返回 nil：

| AI 入口 | 能力 |
|---|---|
| `@text:ai-insert-datetime` | 当前日期时间，fmt 支持 %Y %m %d %H %M %S（CDATE 解析，不用外部库） |
| `@text:ai-random-place` | 把文字随机移到闭合多边形内（射线法；线性同余随机数） |
| `@text:ai-text-line` | 文字下方等宽线（随文字角度） |
| `@text:ai-vertical` | 单行文字逐字竖排并删原文字；MTEXT 只旋转 90° |
| `@text:ai-align-arc` | 按原顺序沿曲线均分，角度取切线（保持可读） |
| `@text:ai-text-circle` | 每个文字画外接圆（半对角线×factor） |
| `@text:ai-title-line` | 文字下方双线，第二条再下 ext×0.4 |
| `@text:ai-underline` | 文字下方单线 |
| `@text:ai-justify` | 改 72/73 组码并用 textbox 重测平移对齐点，保持显示位置 |

设计：新增 `@text:box-local`（textbox 相对基准点、随角度旋转；MTEXT 退回
`entity:getbox`）、`@text:local-pt` / `@text:set-pt`（自身坐标↔世界坐标、同改 10/11）。
未实测点：旋转文字下 `textbox` 基准点取 11 的假设、MTEXT 包围盒在 ZWCAD 的返回值、
TCH_TEXT 不参与（`@text:ents-to-infos` 只认 TEXT/MTEXT/ATTRIB）。
待办：AI 入口加 UNDO 分组（当前未用 `command`，避免 `*error*` 告警）。

## CAD 实测（2026-12-08）

- 9/9 通过：日期时间、随机布字、文字线、竖排、字对齐弧、加圆、图名线、下划线、改对正（MM 生效，参数须用 LT/LM/LB/MT/MM/MB/RT/RM/RB）。

## 补充（2026-12-08）

- 新增 `@text:ai-align-line`（文字沿基线均分并旋转）与菜单项「字对齐线」；实测 3 个文字位置 16.67/50/83.33、角度跟随基线。

## 补充二（2026-12-08）

- 新增文字镜像（组码 71 异或 2）、文字导出/导入 CSV、复制并改（复制后数字 +step/非数字加后缀）；菜单「文本6」；CAD 实测 4/4 通过。

## 补充五（2026-12-08）

- 新增文字排序（沿轴重排）、MTEXT 行距（组码 44）、递增后缀、找相同字；CAD 实测 4/4 通过。

## 补充六（2026-12-08）

- 新增多行背景（MTEXT 组码 90/45/63）。CAD 实测：组码 90/45/63 必须插在组码 1 之前才生效（附在末尾会被忽略），已验证 90=1、63=3、45=1.0。

## 补充七（2026-12-08）

- 新增 `@text:ai-table`（rows×cols 网格 + 二维表填字，行高/列宽支持数值或表），菜单「文本7」。CAD 实测 2×2 返回 6 条线、1×2 带字返回 7 个图元。
- `@text:ai-copy-modify`（递增复制）实测 1→6，`@text:ai-cht`（连续修改）实测 AA→BB；状态提升为完整实现。

## 补充八（2026-12-08）

- 新增 `@text:ai-vertical-text`（字符串逐字竖排，字头朝上），菜单「文本8」；CAD 实测「竖向文字」4 字，y 依次 -42250/-42875/-43500/-44125。

## 论坛需求：简繁一键切换（fanjian.lsp，2026-12-28）

论坛主题「繁简切换一键搞定，不用再复制出去转了」落地为离线单字简繁转换：

- 新增 `fanjian.lsp`：`@text:ai-fanjian`（无交互）、`@text:fanjian`（交互）、
  命令 `C:FANJIAN`、`@text:fanjian-convert`（单字符串转换）、
  `@text:fanjian-path` / `fanjian-load`（映射表加载与缓存）。
- 新增 `fanjian.txt`：UTF-8，每行 `繁体=简体`，由 pinyin4js
  `chinese.dict.js` 离线生成（2533 组单字），运行时不联网；`t2s` 直接读表，
  `s2t` 由表反推。
- 复用 `painter.lsp` 的 `@text:paint-ents` / `@text:def-ents` /
  `@text:paint-text-type-p` 收集文字（TEXT/MTEXT/ATTRIB/ATTDEF/TCH_TEXT/
  TCH_MTEXT，递归嵌套块、已访问块名去重）；普通文字用 `@text:set-content`
  写回，MTEXT 用 `@text:paint-content-of` / `paint-content-groups` /
  `paint-content-merge` 重排组码 1/3；MTEXT 的 `\P`、`\f...;` 等转义
  序列原样保留，只替换映射表中的汉字。
- `pkg.lsp` 的 `:FILES` 注册 `fanjian` 与 `fanjian.txt`；
  `text-tools.lsp` 的「文字工具」菜单新增「简繁切换」；README 已补充说明。

CAD 实测（2026-12-28，AutoCAD 24.1s，Drawing 空白图）：

- 准备 TEXT「简体中文ABC123」、带 `{\fArial|b0|i0;...}\P...` 格式码的
  MTEXT、325 字长 MTEXT（160×「汉字」+「结尾END」）、共享块 `FJ_MAIN`
  （块内 TEXT、ATTDEF、嵌套块 `FJ_NEST` 文字）及其两个 INSERT（各带一个
  ATTRIB）。
- `(@text:ai-fanjian ss "s2t")` 返回修改 8 个文字：TEXT→「簡體中文ABC123」，
  MTEXT→`{\fArial|b0|i0;簡體漢字}\P第二行123`（格式码与 `\P` 不变），
  两个 ATTRIB→「屬性簡體一/二」且仍可通过 `@text:attr-ents` 取出（归属原块
  参照不变），块定义与 ATTDEF/嵌套块文字均转换，共享块定义只计一次。
- 325 字 MTEXT 转换后仍为 325 字、末尾「字結尾END」完整；CAD 将长内容
  存为组码 1（75 字）+ 组码 3（1 段 250 字），未截断丢字。
- 重复执行 `s2t` 返回 nil（无修改，幂等）；随后执行 `t2s` 返回 8 个文字，
  全部内容与转换前逐一还原。
- 非法方向 `"bad"`、空 `ents` nil、空选择集 `(ssadd)` 均返回 nil 并给出提示；
  `C:FANJIAN` 命令已注册（`boundp 'c:fanjian` 为 T）。
- `cd packages && ./validate-all.sh at-text --no-audit` 通过：0 errors。

## 2026-12-28 外部编辑器书写（shell-text.lsp）✅

- 新增 `shell-text.lsp`：`@text:ai-shell-text`（无交互，多行文本转 `\P` 生成 MTEXT）、
  `@text:shell-text` / `C:SHELLTEXT`（交互：选择文字或新建 → 写临时 txt →
  启动外部编辑器 → 回车回读 → 更新/插入）、`@text:shell-edit-external` /
  `@text:shell-read-file` / `@text:shell-write-file` 辅助函数。
- 配置：`@text:shell-editor`（默认 notepad）、`@text:shell-editor-args`、
  `@text:shell-height`、`@text:shell-width`。
- 菜单「文字工具 → 外部编辑器书写」；MTEXT 直接改内容，TEXT 多行时替换为 MTEXT，
  ATTRIB/TCH 等多行压平为空格；临时文件用后删除。

## 2026-12-28 动态菜单编辑单选（exedit.lsp）✅

复现 iMini `mini_exedit`（Autoload「动态菜单编辑文字」），用本包 DCL + 词库机制
替代 iMini 自有数字面板：

- 新增 `exedit.lsp`：
  - `@text:ai-exedit`（AI 无交互）：`(ent content)` 把单个文字内容改为 content，
    支持 TEXT/MTEXT/ATTRIB/TCH_TEXT，返回 ename，无效/失败返回 nil。
  - `@text:exedit` / `C:EXEDIT`：点选单个文字 → 弹出「动态菜单编辑单选」DCL，
    词库列表（单选）点选词条实时联动「当前文字」编辑框，也可手工修改，
    确定后写回原文字；取消/空内容不改动。
  - `@text:exedit-word-files` / `@text:exedit-words`：合并内置词库
    `floor.txt`、`room.txt` 与配置 `@text:exedit-dict` 指定附加词库并去重。
- 配置：`@text:exedit-dict`（附加词库路径，默认空）。
- 菜单「文字工具 → 动态菜单编辑」；`pkg.lsp` 已加入 `exedit`。
- `atlisp-lint` 0 error；真机 AutoCAD 端点当时繁忙未能新建临时文档，DCL 交互与
  `@text:ai-exedit` / 词表读取待 CAD 实测。
