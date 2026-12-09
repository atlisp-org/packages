# 贱人工具箱 6.6 功能分析与复现计划

- 源文件：`/media/data/Public/raw/贱人工具箱6.6/贱人工具箱6.6.vlx`
- 分析日期：2026-12-08
- 目标：摸清功能面 → 与现有 `at-*` 包比对 → 分批补高价值缺口
- 结论：**不做整体移植**。以功能树为准，把缺口按归类并入现有应用包。
- 逐条清单：`jianren-toolbox-6.6-inventory.md`（558 项，含现状与承接/建议）
  与 `jianren-toolbox-6.6-items.csv`（机器可读）。

## 1. 源文件结构

VLX 为 `VRTLIB-1` 容器，含 2 个成员：

| 成员 | tag | 大小 | 内容 |
|---|---|---|---|
| `ZZZ_FAT_PRO_HB` | 1330 | 2,276,139 B | 主 FAS4（自定义 `;SYZ` 变体） |
| `6.6` | 1350 | 121,296 B | DCL 对话框（GBK） |

主 FAS 结构（已实测解密）：

- 魔数 `\r\n FAS4-FILE ;SYZ      \n`，随后 `<total_size>  \r\n<nsyms> $`
- seg0 1,826,499 B（代码/资源），`$` 结束
- seg1 340,193 B / 4,813 项，21 字节滚动 XOR 密钥
- 符号表 7,181 项；反编译目录可枚举 **2,350 个函数**
- 函数名被混淆为 `QQ120781998-6-6-<n>`，真实命令只有 `C:Y`、`C:CAL`
- 因此**以菜单树 + DCL 标签为功能来源**，不从混淆字节码逐函数还原

DCL：27 个对话框（`y8`、`y33`、`y52_2`、`y60_*`、`y210_*`、`y229`、`y380`、
`y398`、`y407`、`y465`、`y504`、`y567`、`y587`、`y588`、`y_face`、`y_reg` 等），
共 1,047 条唯一标签。

## 2. 功能规模与分类

菜单树 **558 项**，按出现顺序归类：

| # | 类别 | 代表功能 | 数量级 |
|---|---|---|---|
| 1 | 工程制图/通信 | 通信天线、矩形分格、链轮、齿轮、轴测图、桥位、楼梯 | ~45 |
| 2 | 选择/编组/字高字宽 | 按标样选、按文样选、选纯数字、面积选线、长度选线 | ~30 |
| 3 | 文字/数字/编号 | 拆分文字、只留数字、行列翻转、组合凑数、中文数字、干支编号 | ~45 |
| 4 | 修改/转换 | 直线变弧、圆转多边、PL 闭合、去冗余点、圆角 | ~40 |
| 5 | 系统/布局/测量/导出 | 批量打印、视口、布局、统计面积/长度、导入导出四边 | ~50 |
| 6 | 图层 | 打印开关、反向关闭/冻结/锁定、只显当前、复制层名、层前后缀、改层名字、导入图层 | ~50 |
| 7 | 坐标/标注 | 坐标标注、标高、里程桩号、标注统计/公差/引线 | ~40 |
| 8 | 块 | 块内加减/字高/字宽、属性提取、随机布块、路径布块、统计块 | ~45 |
| 9 | 图符号 | 指北针、折断线、图框、焊缝、粗糙度、箭头、树木 | ~45 |
| 10 | 选择过滤 | 按字/块/色/层/类全选、过滤、反向选择 | ~25 |
| 11 | 对象形状 | 正方形、矩形、面域、填充、多线、引线 | ~20 |
| 12 | 文字（尾部重复组） | 导入导出文字、炸碎文字、统一字体、文字竖向、双列运算 | ~20 |

第 12 类与第 3 类高度重叠，是菜单尾部按「文字/表格/运算」重排的入口。

## 3. 现有包覆盖映射

| 贱人类别 | 现有承接包 | 已覆盖 |
|---|---|---|
| 文字编辑/替换/大小写/遮罩/避让 | `at-text` | sedit、cht、mask、avoid、find、translate、att2text |
| 数字格式/序号/带圈/中文大写 | `at-number` | 编号、`cn-lower`、`number2chinese`、带圈 |
| 矩阵/求和/平均/列运算 | `at-math` | matrix、avg、sum/prod、column cal |
| 图层开关/冻结/锁定/状态/提取 | `at-layer` | 状态、隐藏、独立、锁定、合并、提取 CSV、大小写 |
| 选择同类/同层/同色/链式/触碰/区域 | `at-select` | quick/getsel/chain/touch/region/count |
| 修改类（Z 归零、PL 闭合/清理、批量线） | `at-edit` | z-zero、pline batch、close/clean、extend/trim |
| 表格/统计/导出 | `at-table`、`at-plot`、`at-layout` | 表格、批量打印、布局、视口 |
| 块属性/统计 | `at-block`、`at-text` | 属性提取/统计、块工具 |

### 明确不重复实现（已覆盖）

z 归零、PL 闭合/清理、矩阵列运算、平均数、文字求和/算式求值、
sedit 前后缀/替换/大小写/删字符、剪贴板、文字遮罩、重叠文字检测。

## 4. 缺口清单（按优先级）

### P0 — 高频、实现成本低、无现有等价命令

| 缺口 | 归属包 | 现状态 |
|---|---|---|
| 拆分文字（按字符/分隔符拆成多个单行文字） | `at-text` | 无（exp-text 是打断，不是拆字） |
| 只留数字/字母/汉字（字符过滤） | `at-text` | 无 |
| 文字反转（首尾颠倒） | `at-text` | lib 有 `string:reverse`，无命令 |
| 小数补零（统一小数位） | `at-text` | 无 |
| 文本矩阵行列翻转（转置） | `at-text` | `at-math` 只有数值矩阵 |
| 数字→中文/中文→数字/干支纪年 | `at-number` | 仅序号场景，无通用转换命令 |
| 组合凑数（子集求和） | `at-number` | 无 |
| 随机增减（生成随机偏差数） | `at-number` | 无 |
| 图层打印开关 / 关闭非打印层 | `at-layer` | 无 |
| 图层状态反向（开关/冻结/锁定） | `at-layer` | 仅 chain 内部 Z 选项 |
| 只显当前层 / 复制层名 / 层名前后缀 / 图层改名 | `at-layer` | 无 |
| 批量改层特性（颜色/线型/线宽/打印/锁定/冻结/开关） | `at-layer` | 分散，无统一入口 |
| 导入图层 CSV（配合已有导出） | `at-layer` | 只有导出 |
| 按内容选（纯数字/纯字母/汉字/正则） | `at-select` | 无 |
| 按字高/字宽范围选 | `at-select` | 无 |
| 按面积/长度范围选 | `at-select` | 只有「短线/定长线」 |

### P1 — 中等价值，已有部分基础

- ✅（2026-12-08）块内字高/字宽/加减（`at-block/block-text.lsp`）
- ✅（2026-12-08）按标注/填充/文样选（`at-select/select-extra.lsp`）
- 行列统计表、双列合并/运算（`at-table` 不存在，可考虑并入 `at-math`）
- ✅（2026-12-08）视口内反冻（`at-layout/vp-extra.lsp`；比例/锁定/正冻已有）
- ✅（2026-12-08）坐标导出/导入、坐标标注 AI 入口（`at-dim/coord-io.lsp`）
- ✅（2026-12-08）标高符号、里程桩号（`at-dim/station.lsp`）
- 图符号族（指北针/折断线/粗糙度/箭头）→ 图库 + `at-symbol`

### P2 — 低频或已有第三方替代

- 专业图形生成（齿轮、链轮、天线、桥位、河道）
- 批量图纸合并/拆分、导入导出三角/四边网格
- 图片裁剪、三维 PL、面域布尔
- 随机布块/路径布块/区域布块

## 5. 本批实现范围（P0 首批）

本批只动 4 个现有包，新增 4 个源文件，不新建 `mini-*` 目录。

### 5.1 `at-text/text-content.lsp`

| 函数 | 说明 |
|---|---|
| `@text:ai-split` | 按字符或分隔符把文字拆成多个 TEXT，保留样式/图层/角度 |
| `@text:ai-keep-only` | 只保留数字/字母/汉字/自定义字符，其余删除 |
| `@text:ai-reverse` | 内容首尾颠倒（DBCS 安全） |
| `@text:ai-pad-decimal` | 数字统一补到 N 位小数 |
| `@text:ai-transpose` | 按 rows×cols 网格把文字内容行列转置 |
| `@text:split-text` 等 | 对应交互命令 |

### 5.2 `at-number/number-extra.lsp`

| 函数 | 说明 |
|---|---|
| `at-number:ai-chinese` | 数字↔中文小写/大写，支持万亿与负数 |
| `at-number:ai-ganzhi` | 年份→干支（六十甲子） |
| `at-number:ai-subset-sum` | 从一组数中凑出目标值 |
| `at-number:ai-random-delta` | 基准值 ± 偏差的随机数序列 |
| `at-number:ai-text-chinese` | 把选中文字里的数字改成中文 |
| `at-number:cn-convert` 等 | 对应交互命令 |

### 5.3 `at-layer/layer-extra.lsp`

| 函数 | 说明 |
|---|---|
| `@layer:ai-plot-toggle` | 设置图层可打印 |
| `@layer:ai-off-nonplot` | 关闭所有非打印层 |
| `@layer:ai-invert` | 反向开关/冻结/锁定状态 |
| `@layer:ai-isolate-current` | 只显当前层 |
| `@layer:ai-copy-name` | 复制图层名到剪贴板 |
| `@layer:ai-rename` | 图层改名 |
| `@layer:ai-prefix-suffix` | 层名批量加前后缀 |
| `@layer:ai-set-props` | 批量设置层特性（字符串键 alist） |
| `@layer:ai-import-csv` | 导入 `@layer:extract` 导出的 CSV |
| `@layer:plot-toggle` 等 | 对应交互命令 |

### 5.4 `at-select/select-filter.lsp`

| 函数 | 说明 |
|---|---|
| `at-select:ai-by-content` | 按文字内容类别选（纯数字/纯字母/汉字/正则） |
| `at-select:ai-by-text-height` | 按字高范围选 TEXT/MTEXT |
| `at-select:ai-by-text-width` | 按文字显示宽度范围选 |
| `at-select:ai-by-area` | 按闭合曲线面积范围选 |
| `at-select:ai-by-length` | 按曲线长度范围选 |
| `c:sel-content` 等 | 对应交互命令 |

### 5.5 第二批（P1 块与选择）

| 文件 | 函数 | 说明 |
|---|---|---|
| `at-block/block-text.lsp` | `@block:ai-attrib-height` / `ai-attrib-width` / `ai-attrib-addsub` | 按参照改属性字高/宽度因子/数值 |
| | `@block:ai-deftext-height` / `ai-deftext-width` / `ai-deftext-addsub` | 改块定义内文字（全部参照生效） |
| | `@block:ai-attrib-list` | 列出属性（ename 标记 值 字高 字宽） |
| `at-select/select-extra.lsp` | `at-select:ai-by-hatch` | 填充边界内选图元（孔洞排除） |
| | `at-select:ai-by-dim` | 按标注类型/样式/测量值选 |
| | `at-select:ai-by-style` | 按文字样式选 |
| | `at-select:ai-by-hatch-pattern` | 按填充图案名/比例选 |

交互命令：`@block:attrib-height` 等 6 个、`@select:by-hatch` /
`@select:by-hatch-pattern` / `C:SEL-DIM` / `C:SEL-STYLE`；
菜单「块内文字」「@lisp选择3」。

### 5.6 第三批（P1 布局与坐标）

| 文件 | 函数 | 说明 |
|---|---|---|
| `at-layout/vp-extra.lsp` | `@layout:ai-vplayer-invert` | 视口图层状态整体取反后保存+应用 |
| `at-dim/coord-io.lsp` | `at-dim:ai-coord-list` / `ai-coord-export` | 坐标列表 / 导出 CSV |
| | `at-dim:ai-coord-import` | CSV 建 POINT + 说明文字 |
| | `at-dim:ai-coord-label` | 无交互坐标标注（X=/Y= 两行） |

同时修掉 at-layout 既有问题：ename 判定方式、选择集遍历恒取最后一个、
点对 length 报错、XDATA 1000 组 255 字符上限、VIEWPORT 不接受新增 xdata。

### 5.7 第四批（标高/里程桩号）

| 文件 | 函数 | 说明 |
|---|---|---|
| `at-dim/station.lsp` | `at-dim:ai-elevation` | 倒三角标高符号 + 文字 |
| | `at-dim:ai-station` | 沿曲线等距标 `K{km}+{m}` + 垂直短线 |
| | `at-dim:station-str` | 里程格式化（`1234.5` → `K1+235`） |

## 6. 约定与验证

- 方言限制：无 `let`/`let*`、无全局 `tan`、`and`/`or` 只返回 T/nil、
  alist 键用字符串、不用 `fboundp`/`startundo`、避免 `wcmatch` 跨 CAD 差异。
- 文字处理统一用 `string:s2l-ansi` / `string:l2s-ansi` / `string:length`，
  避免 DBCS 被 `vl-string->list` 拆坏。
- 每个能力都提供 `ai-` 无交互入口：全参数、失败返回 nil、只用 `princ`。
- 静态检查：

  ```bash
  node ../atlisp-lint/bin/atlisp-lint --file at-text/text-content.lsp
  node ../atlisp-lint/bin/atlisp-lint --file at-number/number-extra.lsp
  node ../atlisp-lint/bin/atlisp-lint --file at-layer/layer-extra.lsp
  node ../atlisp-lint/bin/atlisp-lint --file at-select/select-filter.lsp
  ./validate-all.sh at-text
  ```

- CAD 实测：`@I at-text` 后执行对应命令；菜单项已用字面量注册，
  服务端 `make menus` 可扫描到。

### 6.1 CAD 实测结果（2026-12-08，ZWCAD 24.1s / AutoCAD 24.1s）

| 包 | 已验证入口 |
|---|---|
| at-text | `ai-split` / `ai-keep-only` / `ai-reverse` / `ai-pad-decimal` / `ai-transpose` |
| at-number | `ai-chinese` / `ai-ganzhi` / `ai-subset-sum` / `ai-random-delta` / `ai-randomize-text` / `ai-text-chinese` |
| at-layer | `ai-plot-toggle` / `ai-off-nonplot` / `ai-invert` / `ai-isolate-current` / `ai-copy-name` / `ai-rename` / `ai-prefix-suffix` / `ai-set-props` / `ai-import-csv` |
| at-select | `ai-by-content` / `ai-by-text-height` / `ai-by-text-width` / `ai-by-area` / `ai-by-length` |

第二批（2026-12-08 同日，ZWCAD 24.1s，用 `at-block/example.dwg` + 临时填充/圆/文字）：

| 包 | 已验证入口 |
|---|---|
| at-block | `ai-attrib-height` / `ai-attrib-width` / `ai-attrib-addsub` / `ai-deftext-height` / `ai-deftext-width` / `ai-deftext-addsub` / `ai-attrib-list` |
| at-select | `ai-by-hatch`（cp/wp/过滤表）/ `ai-by-dim`（类型/样式/测量值）/ `ai-by-style` / `ai-by-hatch-pattern` |

关于带属性测试块：ZWCAD 24.1s 的 `entmake` 会剥掉 INSERT 的组码 66，单独
`entmake` ATTRIB/SEQEND 也失败，`INSERT`/`-INSERT` 在 ATTREQ=1 时也不建属性，
因此该批测试改用已有图纸里的真实属性块。

第三批（2026-12-08 同日）：

| 包 | 已验证入口 |
|---|---|
| at-layout | `ai-vplayer-invert`（77 图层全取反/查询/再取反还原） |
| at-dim | `ai-coord-list` / `ai-coord-export` / `ai-coord-import` / `ai-coord-label` |

第三批暴露并修复的既有问题：

1. `@layout:ename-p` 用 `(listp x)`/`(car x)` 判断 ename，ZWCAD 直接报错，
   视口类 AI 函数全部失效 → 改为 `(= 'ename (type x))`。
2. 多处 `(ssname ss (1- (sslength ss)))` 在循环里恒取最后一个图元
   （`@layout:vports` 返回重复句柄）→ 索引递增。
3. `@layout:ai-vplayer` 用 `length` 校验点对，ZWCAD 对点对报“列表错误”。
4. XDATA 组码 1000 上限 255 字符，图层多时保存失败 → 分段存 + 读取拼接；
   ZWCAD 的 VIEWPORT 不接受新增 xdata → 增加内存表兜底。

第四批（2026-12-08 同日）：

| 包 | 已验证入口 |
|---|---|
| at-dim | `ai-elevation` / `ai-station` / `station-str`（折线 9 桩、半圆 6 桩切线角正确） |

实测暴露并已修复的问题（明细见各包 PLAN.md）：

1. `polar` 参数顺序（`(polar pt angle dist)`）、`ai-split` 多反转一次。
2. `@text:sort-by-position` 的 `assoc` 取值方式错误（拿 `PT` 符号当坐标）。
3. 局部变量 `rem` 覆盖内置函数，CAD 报参数类型错误。
4. `m:rand` 用局部变量存状态 → 同一秒内重复值；改为包内 LCG。
5. ZWCAD 无 `vlax-curve-isCurve` 且 `vl-catch-all-apply` 兜不住 → 按 DXF 类型判断。
6. `strcase` 结果与全小写常量比较永远为假（内容类别/`re:` 前缀判断）。

## 7. 后续批次建议

1. **P1 双列运算**：`at-math` 已有 `@m:column-cal`（多列运算）和行列运算，
   如需「选两列文本→结果写第三列」的专用入口，可在 at-math 加 `ai-` 包装。
2. **P2 图符号**：把重复图形生成类需求转成图库条目 + 插入命令，
   不为每个符号单独写几何算法。
3. **缺口优先级以全清单为准**：`jianren-toolbox-6.6-inventory.md` 末尾
   「高价值缺口」列出了 at-select/at-dim/at-block/at-edit/at-text 的具体项与数量，
   以及按建议归属包统计的缺口表（140 项缺口已于 2026-12-08 全部落地：
   90 项直接可用、50 项简化/受限），可据此继续排细化与回归。
