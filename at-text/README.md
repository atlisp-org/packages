# @lisp文本

@lisp常用文本操作工具。功能有文字对齐、加前后缀、多个单选文本的排版等。

## 功能特性

### 文本菜单

| 命令 | 说明 |
|------|------|
| 文本设置 | 打开文本相关配置对话框 |
| 文字排版 | 对多个乱序排列的单行文本左对齐，并按行距整齐排列 |
| 插入时间戳 | 在指定位置插入当前时间戳记 |
| 左对齐 | 调整单行文本左对齐（文本的位置不变） |
| 右对齐 | 调整单行文本右对齐（文本的位置不变） |
| 居中对齐 | 调整单行文本中对齐（文本的位置不变） |
| 属性变文本 | 将属性（ATTDEF）转化为单行文本 |
| 单行转多 | 将多个单行文字合并为多行文字（MTEXT） |
| 加前后缀 | 为选中的文本批量添加前缀和后缀 |
| 批量加序号 | 为选中文本按指定格式批量添加序号 |
| 点哪加哪 | 点选文本中的字符进行字母数字动态递增复制 |
| 绘线查找 | 选择一个文本，查找范围内相同内容的文本并连线 |
| 生成表格 | 将选中的文本按行列关系生成表格 |
| 格式数字 | 批量格式化文本中的数字（整数位、小数位、填充字符） |
| 文本转表格 | 批量将单行文本按规律分隔并绘制表格 |

### 文本2菜单

| 命令 | 说明 |
|------|------|
| 按行合并 | 合并同一行的多个单行文本为一个 |
| 文本加框 | 选择或输入文本，查找匹配文本并添加矩形或圆形框 |
| 删文本框 | 删除文本框（指定图层上的矩形或圆） |
| 重排序号 | 重新编排文字前面的序号，支持 `n.` 或 `n.n` 形式 |
| 定位重叠字 | 高亮显示有重叠的文字 |
| 文字避让 | 处理重叠的单行文本，自动避让（成功设绿色，不成功设黄色） |
| 删除重字 | 删除内容相同且重叠的文字 |
| 定位压线字 | 高亮显示压线的单行文本 |
| 翻译文本 | 翻译选中的单行或多行文本 |
| 英译中 | 翻译选中纯英文的文本至中文 |
| 移除样式 | 去除多行文本中的格式，仅保留换行 |
| 统一样式 | 统一设置文本和多行文本中的字体格式 |
| 朗读文本 | 依次朗读选中的文本内容 |

## 函数列表

| 函数 | 说明 |
|------|------|
| `@text:setup` | 打开文本配置对话框 |
| `@text:multi-text-align` | 多个乱序单行文本左对齐并按行距排列 |
| `@text:insert-time` | 插入时间戳记 |
| `@text:justify` | 调整单行文本对齐方式（位置不变） |
| `@text:justifytext-left` | 单行文本左对齐 |
| `@text:justifytext-right` | 单行文本右对齐 |
| `@text:justifytext-middle` | 单行文本居中对齐 |
| `@text:a2t` | 属性（ATTDEF）转化为单行文本 |
| `@text:to-mtext` | 单行文字合并为多行文字 |
| `@text:menu-add-prefix-or-suffix` | 菜单入口：批量添加前后缀 |
| `@text:add-prefix-suffix` | 批量添加前后缀（程序调用） |
| `@text:find-from-line` | 选择文本查找相同内容并连线 |
| `@text:menu-format-number` | 菜单入口：格式化文本中的数字 |
| `@text:text2table` | 将文本按行列关系生成表格 |
| `@text:menu-add-order` | 菜单入口：批量加序号对话框 |
| `@text:inc-word` | 点选文本中字符进行动态递增复制 |
| `@text:menu-speak` | 朗读选中的文本 |
| `@text:draw-box` | 为文本添加矩形或圆形框 |
| `@text:menu-draw-box` | 菜单入口：文本加框 |
| `@text:menu-remove-box` | 菜单入口：删除文本框 |
| `@text:translate` | 翻译选中的文本 |
| `@text:translate-from-en` | 英文翻译至中文 |
| `@text:locate-overlay-text` | 定位并高亮显示重叠文字 |
| `@text:delete-overlay-sametext` | 删除内容相同且重叠的文字 |
| `@text:handle-overlay-text` | 文字避让处理 |
| `@text:locate-overline-text` | 定位并高亮显示压线文字 |
| `@text:join-in-line` | 合并同一行的多个单行文本 |
| `@text:sort-serial-number` | 重新编排文本前的序号 |
| `@text:string-to-table` | 将文本按分隔符转换为表格 |
| `@text:remove-mtext-style` | 去除多行文本格式 |
| `@text:set-style` | 统一设置文本字体格式 |
| `@text:MText` | 创建多行文字对象（内部函数） |
| `@text:text-props` | 取文字的格式组码（样式/字高/宽度/旋转/倾斜/颜色/图层） |
| `@text:text-ents` | 列出目标文字及块内文字（递归嵌套块） |
| `@text:paint-one` | 把源格式刷到单个文字图元 |
| `@text:ai-paint-text` | 文字刷 AI 入口，返回已刷/跳过/块定义数 |
| `@text:paint-text` | 文字刷交互命令（支持块内文字） |
| `@:set-fonts` | 设置文字样式字体 |

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@text:fonts` | `tssdeng.shx,tssdchn.shx` | 文字样式 Standard 的字体文件 |
| `@text:color` | `10` | 临时绘线的颜色号，每次变化加以区别 |
| `@text:temp-layer` | `@temp@` | 临时绘线的图层 |
| `@text:order-prefix` | `""` | 批量加序号的文字前缀 |
| `@text:order-suffix` | `""` | 批量加序号的文字后缀 |
| `@text:order-startnum` | `1` | 批量加序号的起始序号 |
| `@text:target-lang` | `en` | 翻译目标语言（支持 en/zh/zht/jp/kor 等） |
| `@text:box-type` | `1` | 文本框类型：1 矩形，2 圆 |
| `@text:box-linewidth` | `0.5` | 框线宽度 |
| `@text:box-offset` | `1.0` | 框线偏移值 |
| `@text:box-color` | `1` | 框线颜色号 |
| `@text:box-layer` | `textbox` | 框线图层 |
| `@text:en-style` | `Standard` | 纯英文单行文本字体样式 |
| `@text:zh-style` | `HZ` | 中文单行文本字体样式 |
| `@text:en-font` | `Arial` | 英文字体 |
| `@text:zh-font` | `YouYuan` | 中文字体 |
| `@text:mtext-width` | `1.0` | 多行文本高宽比 |

## 依赖

- `base` 包

## 安装

在 CAD 命令行中执行：

```
@I at-text
```

或通过包管理器：

```
(@:package-install "at-text")
```

安装后会自动注册「文本」和「文本2」菜单，以及 `tts` 快捷键（朗读文本）。

## 源文件

| 文件 | 说明 |
|------|------|
| `at-text.lsp` | 核心功能：文本对齐、前后缀、属性转文本、单行转多行、绘线查找、格式化数字 |
| `inc-word.lsp` | 字母数字动态递增功能 |
| `table.lsp` | 文本生成表格功能 |
| `table-align.lsp` | 表格图元对齐（按单元格左/中/右、垂直居中） |
| `speak.lsp` | 文本朗读功能 |
| `add-order.lsp` | 批量添加序号功能 |
| `mtext.lsp` | 多行文本样式处理 |
| `menu.lsp` | 菜单注册和快捷键定义 |
| `string-to-table.lsp` | 文本按分隔符转表格功能 |
| `join-in-line.lsp` | 按行合并文本功能 |
| `sort-serial-number.lsp` | 序号重排序功能 |
| `handle-overlap-text.lsp` | 重叠文字检测、避让和删除 |
| `box.lsp` | 文本加框和删框功能 |
| `translate.lsp` | 文本翻译功能 |
| `painter.lsp` | 文字刷：格式复制、块内文字递归、天正文字尽力而为 |
| `fanjian.lsp` | 简繁一键切换：离线单字简繁转换（数据 `fanjian.txt`） |

| `exedit.lsp` | 动态菜单编辑单选：点选文字弹出词库 DCL 菜单，选择或输入后写回 |

## 文字避让（2026-11-30）

`TXT-AVOID` / `@text:ai-text-avoid` 的方向参数新增更聪明的 `"auto"`：

- 用空间网格找重叠文字，不再两两扫描；
- `auto` 在右/左/上/下 + 四个斜向中选“撞到其他文字最少”的位置
  （借鉴 AutoCAD-CS 的 PlanDrawing 标签避让）；
- 纯几何自检（不绘图）：

```lisp
(load "at-text/avoid.lsp")
(@text:avoid-selftest)   ; T 通过
```

## 作者

- **VitalGG** - vitalgg@gmail.com
- http://atlisp.cn

## 版本

1.2.3

## iMini 复现命令（文字增强，2026-10）

菜单「文字工具」。所有 `ai-` 入口无交互、不弹窗，成功返回 ename 或列表，失败返回 `nil`。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 全能文字编辑 | `@text:ai-sedit ents op arg1 arg2` | op = prefix/suffix/replace/uc/lc |
| 文字批量更改 | `@text:ai-cht ents find replace [style] [height]` | 查找替换内容，可同时改样式/字高 |
| 文字重排版 | `@text:ai-text-order ents [cols] [row-gap] [x-gap]` | 按行/列重新排列 |
| 连接多行文字 | `@text:ai-join-text ents [height]` | 多个文字合并为一个 MTEXT |
| 一组文字变多重文字 | `@text:ai-text2mtext ents` | 逐行写入一个 MTEXT |
| 文字打断 | `@text:ai-exp-text ent pt` | 在指定位置把文字断成两段 |
| 文字加外框 | `@text:ai-tbox ents [padding]` | 每个文字外套矩形框 |
| 刷新外框 | `@text:ai-tbox-refresh ent` / `@text:ai-tbox-refresh-all ents` | 文字改动后更新框大小 |
| 输出到剪贴板 | `@text:ai-text2clipboard ents [sep]` | 文字内容写入系统剪贴板 |
| 词库输入 | `@text:ai-text-lib word pt [style] [height]` | 从词库取词插入为文字 |
| 外部编辑器书写 | `@text:ai-shell-text pt content [height] [width] [layer] [style]` | 多行文本写成 MTEXT；交互命令 `@text:shell-text` 走外部编辑器临时文件回读 |
| 动态菜单编辑 | `@text:ai-exedit ent content` | 修改单个文字内容；交互命令 `@text:exedit` 弹出词库单选动态菜单 |
| 多文件查找替换 | `@text:ai-find find replace [files]` | 在当前活动 dwg 中查找替换（其他图纸切换后分别执行） |
| 多字符串查找替换 | `@text:ai-find-multi pairs [files] [dry-run]` | 一次执行多组查找→替换，逐组计数，支持预演和防级联（当前活动 dwg） |
| 替换缺失字库 | `@text:ai-fix-fonts [repl-font] [dry-run]` | 字体文件缺失的样式改为替代字体 |
| 全部用我的字库 | `@text:ai-use-myfonts font` | 所有文字样式字体统一替换 |
| 块属性转文字 | `@text:ai-att2text blocks [del-block]` | ATTRIB → 独立 TEXT |
| 文字变块属性 | `@text:ai-text2att ents blk-name` | 文字转为块属性 |
| 刷块属性 | `@text:ai-match-att src targets [attrs]` | 同名块属性值批量刷写 |
| 块属性统计表 | `@text:ai-att-list blk-name [out-file]` | 属性值分组计数，返回数据列表 |

示例：

```lisp
;; 选中的文字全部加前缀 "【终】"
(@text:ai-sedit (pickset:to-list (ssget)) "prefix" "【终】" nil)

;; 把图中所有 "旧名" 改成 "新名"
(@text:ai-cht (pickset:to-list (ssget "_X" '((0 . "TEXT,MTEXT")))) "旧名" "新名")

;; 文字内容复制到剪贴板
(@text:ai-text2clipboard (pickset:to-list (ssget)) "\n")
```

词库文件位于包根目录：`floor.txt`（楼层名）、`room.txt`（房间名）。`ai-text-lib` 的 `word` 参数可直接给词条，也可给 `文件名:行号` 形式按词库取词。

## 文字刷（支持块内文字，2026-11）

菜单「文字工具 → 文字刷」，命令 `@text:paint-text`。把源文字的样式、字高、宽度因子、旋转、倾斜、颜色、图层复制到目标文字；默认不改内容，选择 `Y` 时同时复制内容。

目标可以是顶层 TEXT/MTEXT/ATTRIB，也可以是 INSERT：先刷块参照自身可见的属性，再递归遍历块定义里的 TEXT/MTEXT/ATTRIB/ATTDEF，嵌套块同样递归。

> **注意：块内文字改的是块定义，会影响所有同名参照。** 命令结束时会提示涉及的块定义数量；如只想刷某一个参照的属性值，请使用「刷块属性」。

天正文字 `TCH_TEXT`/`TCH_MTEXT` 只做组码级尽力同步，不引入外部 DLL；
`TCH_DIMENSION` 等不支持的子类型跳过并计数。实现直接写 DXF 组码，
不调用 `_.MATCHPROP`（原生格式刷到不了块内，也无法统计数量）。

AI 无交互入口：

```lisp
(@text:ai-paint-text src targets opts)
```

| opts 键 | 说明 |
|---|---|
| `content` | 为真时复制文字内容，缺省不改内容 |
| `defs` | 为 nil 时只刷块参照可见属性，不进入块定义 |
| `style` / `height` / `width` / `rotation` / `oblique` / `color` / `layer` | 为 nil 时关闭对应格式项，缺省全部复制（`oblique` 对 MTEXT 无效） |

返回 `((updated . n) (skipped . n) (definitions . n))`。示例：

```lisp
;; 只刷格式，不改内容
(@text:ai-paint-text src (list tgt) nil)

;; 刷格式并复制内容
(@text:ai-paint-text src (ssget '((0 . "TEXT,MTEXT,INSERT")))
                     (list (cons 'content t)))
```

## AI 调用：表格对齐

| 函数 | 参数 | 说明 |
|---|---|---|
| `@text:ai-table-align` | `lines ents mode margin` | 按表格线单元格对齐图元，`mode` 为 `"L"/"C"/"R"`，返回移动个数 |

```lisp
;; 表格线 + 内容，全部居中
(@text:ai-table-align lines ents "C" 0.0)
```

## AI 调用：字符系统与文字属性（chars.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `@text:ai-char` | `cat key` | 取字符；`cat` 为 `"num"/"bar"/"elev"/"unit"/"sym"`，`key=nil` 返回键列表，`cat=nil` 返回类别 |
| `@text:ai-char-table` | — | 完整字符表 `((类别 标签 文本) ...)` |
| `@text:ai-insert-char` | `pt cat key h layer` | 在 pt 插入字符，返回 TEXT |
| `@text:ai-text-substr` | `ent start len` | 按字符（汉字算 1 个）取子串 |
| `@text:ai-char-at` | `ent pt` | 屏幕选字：按拾取位置取单个字符 |
| `@text:ai-text-props` | `ents h ang w style layer` | 批量改字高/角度/宽度/样式/图层 |
| `@text:ai-text-along` | `ent str spacing h offset` | 沿曲线逐字符排布（随切线旋转） |
| `@text:ai-text-arrow` | `ent pt len h layer` | 给文字加指向 pt 的箭头 |

```lisp
(@text:ai-char "bar" "三级")            ;; => "%%132"
(@text:ai-insert-char '(0 0) "sym" "≥" nil nil)
(@text:ai-char-at (car (entsel)) (getpoint))
(@text:ai-text-props (ssget) 250 nil 0.8 "Standard" nil)
(@text:ai-text-along (car (entsel)) "ABC" 1000 250 0)
```


## AI 调用：文字避让（avoid.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `@text:ai-text-avoid` | `ents dir gap maxpass` | 按方向错开重叠文字，`dir` = right/left/up/down/auto，返回移动个数 |
| `@text:ai-overlap-list` | `ents gap` | 列出重叠的文字对 |

```lisp
(@text:ai-overlap-list (ssget) 0)
(@text:ai-text-avoid (ssget) "down" 100 10)
```

命令 `TXT-AVOID`。

## 文字匹配 / 文字图元（match.lsp、explode.lsp，2026-11-17）

| 命令 | 作用 | AI 入口 |
|---|---|---|
| `MATCHTH` | 匹配字高 | `@text:ai-match-height` |
| `MATCHTS` | 匹配文字样式 | `@text:ai-match-style` |
| `MATCHTC` | 匹配文字内容 | `@text:ai-match-content` |
| `MATCHTA` | 匹配旋转角 | `@text:ai-match-angle` |
| `MATCHTX` / `MATCHTY` | 匹配 X / Y 坐标（保持对齐关系） | `@text:ai-match-x` / `-y` |

```lisp
(@text:ai-match-height (car (entsel)) (ssget))
(@text:ai-match-x src (ssget))
```

`explode.lsp`：
- `@text:ai-text-to-geometry`：把 TEXT/MTEXT 炸成几何图元（依赖 CAD 的 Explode 能力；
  AutoCAD 原生 TEXT 无 Explode 接口，此环境会返回 nil 并提示，装了 Express Tools 的
  可用 `TXTEXP` 手工处理）。
- `@text:ai-geometry-to-text`：反向——在线/闭合线中心写 `L=` 长度或 `A=` 面积，
  命令 `GEOM2TXT`。

## @云词库 + 词典替换（word-lab.lsp / word-replace.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@text:ai-word-insert` | `word pt style height layer` | 插入词条；`style` 为 0/1（单行/多行）或文字样式名 |
| `@text:word-dialog` / `C:CK` | — | DCL 词库：浏览/插入单行多行/添加/改图中字 |
| `@text:ai-word-replace` | `pairs ents dry-run` | 词典批量替换，返回 `(计数表 skipped表)` |
| `@text:word-replace` / `C:WORD-REPLACE` | — | 选词典 → 全图/选区 → 预演 → 执行 |
| `@text:word-map-load` | `file` | 读词典（`旧=新` 或 `旧<TAB>新`） |

```lisp
(@text:ai-word-insert "三层" '(0 0) 0 2.5 nil)
(@text:ai-word-replace '(("甲" . "A") ("乙" . "B")) nil t)  ;; 只预演
(@text:word-replace)                                        ;; 交互
```

- 配置：`@text:word-dir`（词库目录）、`@text:word-height`（默认 300）、`@text:word-style`（-宋体）、`@text:word-layer`（空=当前层）。
- 天正文字：`TCH_TEXT` 已纳入查找/替换；写回依次尝试 entmod 组码 1 → `vla-put-TextString` → `vla-put-Text`，失败计入 skipped。
- 词典文件编码应与 CAD 端文字编码一致（中文 Windows 通常为 ANSI/GBK）。

## 文字互换 / 属性刷新 / DCL 文字输入（edit-ext.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@text:ai-swap-text` | `e1 e2` | 交换两个文字内容，返回 T/nil |
| `@text:swap-text` / `C:TSWAP` | — | 点选两个文字互换 |
| `@text:ai-attr-refresh` | `ents` | 按块名 `ATTSYNC`（同步属性定义，保留已填值），返回块名表 |
| `@text:attr-refresh` / `C:ATTRREF` | — | 选块刷新属性文字 |
| `@text:ai-text-input` | `content pt height layer` | 插入单行文字 |
| `@text:text-input` / `C:TXIN` | — | DCL 输入文字与字高 |

配置：`@text:input-layer`（空=当前层）、`@text:input-height`（默认 2.5）。

## 内容批处理（text-content.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 拆分文字 | `@text:ai-split ents delim gap` | 按字符或分隔符拆成多个单行文字 |
| 只留字符 | `@text:ai-keep-only ents mode custom` | 只保留数字/字母/汉字/空格/标点/自定义字符 |
| 文字反转 | `@text:ai-reverse ents` | 内容首尾颠倒（中文安全） |
| 小数补零 | `@text:ai-pad-decimal ents n` | 纯数字文字统一到 n 位小数 |
| 行列翻转 | `@text:ai-transpose ents rows cols` | 按网格把文字内容行列转置 |

```lisp
(@text:ai-split (pickset:to-list (ssget)) nil nil)   ;; 按字符拆
(@text:ai-keep-only (pickset:to-list (ssget)) "digit" nil)
(@text:ai-reverse (pickset:to-list (ssget)))
(@text:ai-pad-decimal (pickset:to-list (ssget)) 2)
(@text:ai-transpose (pickset:to-list (ssget)) 3 4)
```

## 文字补充：日期/随机布字/线/竖排/沿弧/加圆/对正（text-extra2.lsp，2026-12-08）

菜单「文本4」9 项，全部提供无交互 AI 入口（全参数、失败返回 nil），**未 CAD 实测**。

| 菜单 | AI 入口 | 参数 | 说明 |
|---|---|---|---|
| 日期时间 | `@text:ai-insert-datetime` | `pt height layer fmt` | 插当前日期时间；fmt 支持 `%Y %m %d %H %M %S`，nil 用 `%Y-%m-%d %H:%M` |
| 随机布字 | `@text:ai-random-place` | `ents pts layer` | 把文字随机移到闭合多边形内（射线法判定） |
| 文字线 | `@text:ai-text-line` | `ents offset layer` | 文字下方等宽线（随文字角度） |
| 文字竖排 | `@text:ai-vertical` | `ents gap` | 单行文字逐字拆成竖排并删原文字；MTEXT 只旋转 90° |
| 沿弧对齐 | `@text:ai-align-arc` | `ents curve offset` | 按原顺序沿曲线均分，角度取切线方向（保持可读） |
| 文字加圆 | `@text:ai-text-circle` | `ents factor layer` | 每个文字画外接圆，半径=半对角线×factor |
| 图名线 | `@text:ai-title-line` | `ents ext layer` | 文字下方双线，第二条再下 ext×0.4 |
| 下划线 | `@text:ai-underline` | `ents offset layer` | 文字下方单线 |
| 改对正 | `@text:ai-justify` | `ents just` | just=LT/LM/LB/MT/MM/MB/RT/RM/RB，重测文字框平移对齐点保持位置 |

```lisp
(@text:ai-insert-datetime '(0 0 0) 300 nil "%Y年%m月%d日")
(@text:ai-random-place ents '((0 0) (100 0) (100 50) (0 50)) nil)
(@text:ai-text-line ents 5.0 nil)
(@text:ai-vertical ents nil)
(@text:ai-align-arc ents (car (entsel)) 0.0)
(@text:ai-text-circle ents 1.2 nil)
(@text:ai-title-line ents 10.0 nil)
(@text:ai-underline ents 2.0 nil)
(@text:ai-justify ents "MB")
```

实现要点：`@text:box-local` 用 `textbox`（TEXT/ATTRIB，相对基准点、随角度旋转）或
`entity:getbox`（MTEXT）取包围盒；`@text:local-pt` / `@text:set-pt` 负责在文字自身
坐标系与世界坐标之间换算基准点；随机数用线性同余法（不依赖外部库）。MTEXT 的
textbox 不可靠，改对正对 MTEXT 跳过。未 CAD 实测：拟合旋转文字的 `textbox` 基准点、
TCH_TEXT（不进 `@text:ents-to-infos`）不参与。

## AI 调用：表格（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@text:ai-table` | `pt rows cols row-h col-w texts layer` | 左上角起画网格并按二维表填字；行高/列宽可为数值或表 |

```lisp
(@text:ai-table '(0 0) 3 4 300 1200
  '(("项目" "数量" "单价" "金额") ("钢筋" "10" "4000" "40000")) nil)
```

## AI 调用：竖排文字（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@text:ai-vertical-text` | `pt str h layer` | 字符串逐字竖排（字头朝上），返回文字表 |

```lisp
(@text:ai-vertical-text '(0 0) "竖向文字" 5 nil)
```

## 简繁一键切换（fanjian.lsp，2026-12-28）

菜单「文字工具 → 简繁切换」，交互入口 `@text:fanjian` / 命令 `C:FANJIAN`，
无交互 AI 入口 `@text:ai-fanjian`。映射表 `fanjian.txt` 随包内置（UTF-8，
每行 `繁体=简体`，约 2500 个常用单字），运行时本地读取，不联网。

| 函数 | 参数 | 说明 |
|------|------|------|
| `@text:ai-fanjian` | `ents dir` | 批量转换，`dir` 为 `"s2t"` 简转繁 / `"t2s"` 繁转简；`ents` 支持 ename、列表或选择集；返回被修改的文字 ename 列表 |
| `@text:fanjian` | — | 交互入口：选方向后选择文字（支持块内文字） |
| `@text:fanjian-convert` | `str dir mtext-p` | 单字符串离线转换；`mtext-p` 为真时保留 MTEXT 转义序列 |

```lisp
;; 选中文字简转繁，返回修改过的文字 ename 列表
(@text:ai-fanjian (ssget) "s2t")

;; 再转回简体
(@text:ai-fanjian (ssget) "t2s")
```

覆盖 TEXT/MTEXT/ATTRIB/ATTDEF 与嵌套块内文字（含 `TCH_TEXT`/`TCH_MTEXT`），
复用 `@text:paint-ents` / `@text:def-ents` 的块遍历去重；只替换映射表中的汉字，
数字、英文、MTEXT 格式码（`\P`、`{\f...;}` 等）原样保留；长 MTEXT 按组码 1/3
重排写回，不截断内容。方向非法或空集返回 `nil` 并提示。

## 外部编辑器书写（shell-text.lsp，2026-12-28）

复现 iMini `mini_shell_text`：把多行文字写入临时 txt，用外部编辑器编辑，
保存后回读为 MTEXT（或更新已选文字）。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@text:ai-shell-text` | `pt content height width layer style` | AI 无交互入口：把多行文本（`\n` 换行）写成 MTEXT 插入 pt，返回 ename |
| `@text:shell-text` / `C:SHELLTEXT` | — | 交互入口：选择已有文字（回车新建）→ 外部编辑器编辑 → 回车回读 |
| `@text:shell-edit-external` | `content` | 写临时文件、启动外部编辑器并等待确认后回读内容 |
| `@text:shell-read-file` / `@text:shell-write-file` | `file [content]` | 文本文件读写（保留多行） |

配置：`@text:shell-editor`（默认 `notepad`，可填完整路径）、
`@text:shell-editor-args`（附加参数，默认空）、`@text:shell-height`（默认 3.5）、
`@text:shell-width`（默认 0，不限宽度）。

```lisp
(@text:ai-shell-text '(0 0) "第一行\n第二行" 3.5 0 nil nil)
(@text:shell-text)   ;; 菜单「文字工具 → 外部编辑器书写」
```

## 动态菜单编辑单选（exedit.lsp，2026-12-28）

复现 iMini `mini_exedit`：点选单个文字，弹出「动态菜单编辑单选」DCL，
词库列表单选点选后实时更新编辑框，也可手工输入新内容，确定后写回原文字。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@text:ai-exedit` | `ent content` | AI 无交互：修改单个文字内容，返回 ename 或 nil |
| `@text:exedit` / `C:EXEDIT` | — | 交互：点选单个文字 → 动态菜单选择词条或输入新内容 |
| `@text:exedit-word-files` / `@text:exedit-words` | — | 合并内置词库 `floor.txt`/`room.txt` 与附加词库去重 |

配置：`@text:exedit-dict`（附加词库文件路径，UTF-8，一行一词，默认空）。

```lisp
(@text:ai-exedit (car (entsel)) "三层")
(@text:exedit)   ;; 菜单「文字工具 → 动态菜单编辑」
```
