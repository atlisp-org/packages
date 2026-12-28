# dim-leader - 圆心引线标注

对"共圆心的两个半圆弧"的圆心，用多段线引线标注其旁的文本（TEXT/MTEXT）；文本自动分层、
可多列横向错开、并可按需旋转 90°，使标注文字互不重叠，同时尽量缩短引线。

典型场景：测量图里成片的高程点标注（`161-1261.63` 这类"点号-高程"）挤在一起，
需要把文字挪开、加上引线指回原圆心。

## 包信息

| 属性 | 值 |
|------|----|
| 标识名 | `dim-leader` |
| 显示名 | 圆心引线标注 |
| 版本 | 0.0.1 |
| 分类 | 标注 |
| 语言 | CHS |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 网站 | http://atlisp.cn |
| 依赖 | `base` |
| 命令 | `DIMLEADER`、`DL` |

## 工作原理

```
① 找圆心   全图 ARC → 按圆心分组 → 按半径容差聚成各圆 → 每个圆符合配置的弧数且各跨 180° → 取其圆心（同心双圆 4 弧可识别）
② 配文本   TEXT 取对齐点(组码 11，缺失取 10)，MTEXT 取插入点(组码 10) 落在 圆心±offset 处 → 一对一贪心匹配
③ 排布局   按所选布局算法为每个标签选锚点与引线折点（MTEXT 按 71 附着点/72 绘制方向/多行估算包围盒）
④ 落图     改写 TEXT 的 10/11/50(/72/73)；MTEXT 写 10/50/方向向量 11(/71 附着点) + 逐条 entmake LWPOLYLINE 引线
```

第 ④ 步会把匹配到的文本**移动**到新位置，原始位置不再保留；未参与标注的 TEXT/MTEXT
会作为障碍物参与避让。

## 菜单

在 @lisp 面板的"圆心引线标注"分类下，按布局编号分项（免去手工改 `layout` 配置）：

| 菜单项 | 调用 | 说明 |
|--------|------|------|
| 0 本地错开 | `(dim-leader:run-layout 0)` | 在原位附近逐层/逐列找空位，引线最短 |
| 1 右侧表格 | `(dim-leader:run-layout 1)` | 全图右侧排成列×行网格，引线走行/列间隙 |
| 2 分区表格 | `(dim-leader:run-layout 2)` | 按 y 分带，每带排自己的小表格，引线比 1 短 |
| 3 二维分区 | `(dim-leader:run-layout 3)` | 先栅格化占位，再按二维分区找最近的空白矩形放表格 |
| 4 四向 | `(dim-leader:run-layout 4)` | 标签可放圆心的右/左/上/下，直线引线四向散开 |
| 5 分向轨道 | `(dim-leader:run-layout 5)` | 按重心分四向，每条引线独占一条轨道 |
| 6 芯片式左右分区 | `(dim-leader:run-layout 6)` | 左右分区 + 正交通道搜索，**大图慎用，见已知限制** |
| 7 紧凑双侧 | `(dim-leader:run-layout 7)` | 左右均衡、文字带绕点群居中、3 列交错、引线循环配色 |
| 8 通道布线 | `(dim-leader:run-layout 8)` | 四带 + 每带独占泳道，**引线零共线重叠**（推荐） |
| 参数设置… | `(dim-leader:setup)` | 打开按布局联动显隐的配置对话框改下面的配置项 |

命令行等价写法：`(dim-leader:run-layout 8)`；不带参数则用当前配置跑
`(dim-leader:run)` / `DL`。

## 9 种布局怎么选

下表的"文字重叠"是 **507 点真实图纸实测**，"引线交叉"由 `verify_layouts.py` 从落盘文件独立算出：

| 布局 | 引线特征 | 实测文字重叠 | 引线交叉 | 适用 |
|------|----------|------------:|--------:|------|
| 0 本地错开 | 3 段正交，可带绕行走廊 | 39 | 2395 | 零散点、要保持"就近" |
| 1 右侧表格 | 4 段正交，独占水平轨道 | 0 | 35899 | 整齐成表的成果表 |
| 2 分区表格 | 4 段正交 | 0 | 4257 | 纵向分布广的带状点群 |
| 3 二维分区 | 4 段正交，走无字横通道 | **370** | 21955 | 点群密集且形状不规则 |
| 4 四向 | 2 点直线 | 0 | 2675 | 希望文字向四向散开 |
| 5 分向轨道 | 4 段正交，独占轨道 | 0 | 25408 | 大范围点群 |
| 6 芯片式 | 正交通道搜索 + keepout | — | — | **实测不可用，见已知限制** |
| 7 紧凑双侧 | 3 段正交，每条独占 lane | 0 | 2959 | 兼顾紧凑与可读，配色区分引线 |
| 8 通道布线 | 4~5 段正交，四带 + 泳道 | 0 | **779** | **默认推荐**，密集点群 |

**"文字重叠 0" 不等于"引线不交叉"** —— 除了布局 8，其余布局都有数千到三万处交叉。
布局 8 是唯一压到千级以内的（779），其次是布局 0（2395）。

> 交叉数的定义：**一横一竖的相交**才算（T 形相接算，共线重叠与平行不算）。
> 早期版本只判"同向共线"、其余默认算交叉，会把两条不同高的水平引线误计，
> 数据虚高 2~5 倍 —— 详见 PLAN.md N17。`verify_layouts.py` 的 `_selftest()` 锁住了这个语义。

### 布局 8 的实测质量指标

"零共线重叠"指引线之间没有**共线重叠**（两条引线走在同一条线上）。
**交叉**（X 形相交）是另一回事。**2026-09-29 在 192.168.1.53（AutoCAD 24.1s）实测**，
507 点 `高程点图_局部.dwg`，布局耗时取 `MILLISECS`，质量指标由本机 Python 复算：

| 配置 | 布局耗时 | 平均引线 | 折点 | 引线交叉 | 引线穿文字盒 | 文字盒重叠 |
|---|---:|---:|---:|---:|---:|---:|
| `blocks=10` 旧默认 | 610 ms | 224.8 | 1328 | 13700 | 497 | 0 |
| **`blocks=0` 新默认（夹到本行范围）** | **234 ms** | 221.6 | 990 | **779（−94%）** | **19（−96%）** | **0** |

端到端复核：`(dim-leader:run-layout 8)` 全流程 1859 ms，建出 507 条 LWPOLYLINE、移动 507 个 TEXT；
把图上**实际画出的** 507 条折线与布局计算结果逐点比对，**配对失败 0、逐点误差 0**，
两条路径算出的交叉数同为 779。落图后抽查 TEXT 的 10/11/50/40/72/73，图层仍为原图层 `点图2`，引线颜色循环（组码 62）生效。

规模曲线（`blocks=0` 新默认，本机 Python）：

| 点数 | 耗时 | 平均引线 | 交叉 | 穿文字盒 | 盒重叠 |
|---:|---:|---:|---:|---:|---:|
| 100 | 1.9 ms | 42.6 | 114 | 0 | 0 |
| 200 | 4.0 ms | 108.5 | 606 | 1 | 0 |
| 507 | 11.8 ms | 221.6 | 779 | 19 | 0 |

## 配置项

通过 `(@:get-config 'dim-leader:xxx)` / `(@:set-config 'dim-leader:xxx 值)` 访问，
或用菜单里的"参数设置…"。

| 配置键 | 默认值 | 说明 |
|--------|--------|------|
| `dim-leader:layout` | `0` | 布局编号，见上表 |
| `dim-leader:layer` | `""` | 引线所在图层；为空时用文字图元原图层（见已知限制） |
| `dim-leader:offset` | `2.0` | 文本相对圆心的水平匹配距离 |
| `dim-leader:match-tol` | `0.5` | 文本匹配容差 |
| `dim-leader:arc-count` | `2` | 圆心判定：每个圆（同半径）所需半圆弧数；`0` 表示任意 ≥2 条 |
| `dim-leader:radius-tol` | `0.01` | 圆心判定：同圆心圆弧按半径归为同一圆的容差 |
| `dim-leader:gap` | `1.0` | 文字分层/分列的间隙 |
| `dim-leader:columns` | `4` | 布局 0 允许横向错开的最大列数 |
| `dim-leader:avoid-leader` | `0` | 布局 0 是否让文字避开引线（1 开，明显变慢） |
| `dim-leader:zones` | `8` | 布局 2 的分带数 |
| `dim-leader:rotate` | `1` | 是否允许把部分文本旋转 90° |
| `dim-leader:leader-width` | `nil` | 引线宽度，nil 为细线 |
| `dim-leader:side-distance` | `10.0` | 布局 7：文字带距点群边界的距离 |
| `dim-leader:leader-colors` | `"1 3 5 2 4 6 30 40"` | 引线循环颜色（ACI，空格分隔；空串不配色） |
| `dim-leader:lane-gap` | `1.0` | 布局 8：相邻平行引线的通道间距 |
| `dim-leader:channels-lines` | `0` | 布局 8：每带行/列数，0=按范围自动 |
| `dim-leader:channels-columns` | `1` | 布局 8：列位算法，1=最小位移保序（引线更短），0=等距 |
| `dim-leader:channels-blocks` | `0` | 布局 8：文本带分块数，>=2 时块间留贯穿缝隙（**不推荐**，见下） |
| `dim-leader:scope` | `0` | 选择范围：`0` 全图 / `1` 当前空间（当前布局） / `2` 当前选择集（先选中再运行） |
| `dim-leader:dry-run` | `0` | 试运行：`1` 只计算并高亮候选（不 `entmod`/`entmake`），`0` 正常写图 |

> 布局 8 早期默认 `channels-blocks=10`，靠块间缝隙让深行引线穿缝，以减少"引线穿文字盒"。
> 现已改为不分块：把每行标签夹到**该行自己**的点范围内之后，不分块路径在这两项上都大幅更优
> （507 点实测 穿文字盒 497→19、引线交叉 13700→779），分块路径反而被完全支配。

## 标注表导出（F6）

把匹配得到的 `(圆心, 文本)` 成对结果导出为 CAD 表格（`table:make`）或 CSV 文件；
导出只做圆心识别与文本匹配（`dim-leader:match-pairs`），不计算布局、不移动文字、不生成引线，非交互调用不弹模态框；CSV 表头为 `序号,圆心X,圆心Y,文本`。

| 函数 | 说明 |
|------|------|
| `(dim-leader:export-csv file scope)` | 导出 CSV（表头 `序号,圆心X,圆心Y,文本`，含逗号/引号/换行的字段按 CSV 规则转义）；`scope` 同 `dim-leader:compute`；成功返回文件路径 |
| `(dim-leader:export-table pt scope)` | 在插入点 `pt` 用 `table:make` 创建 CAD 表格；成功返回表格图元 `ename` |
| `(dim-leader:ai-export scope pt csv-file)` | AI 无交互入口：`pt`/`csv-file` 至少给一个（另一个可 `nil`）；成功返回 `count/rows/csv/table` alist |

```lisp
;; 只导出 CSV（全图）
(dim-leader:export-csv "C:/tmp/dim-leader.csv" 0)

;; 在 (0 0 0) 画 CAD 表格（当前空间）
(dim-leader:export-table '(0 0 0) 1)

;; 同时导出表格和 CSV（AI/MCP 调用）
(dim-leader:ai-export 0 '(0 0 0) "C:/tmp/dim-leader.csv")
```

## 配置对话框（F3）

菜单"参数设置…"或 `(dim-leader:setup)` 打开配置对话框：确定后写回 `dim-leader:*` 配置并保存，
取消不修改。对话框顶部可选择布局，**按布局联动显示/隐藏专属配置项**（切换布局时保留尚未保存的编辑）：

| 显示条件 | 配置项 |
|----------|--------|
| 始终显示（通用） | `layout`、`layer`、`offset`、`match-tol`、`gap`、`leader-width`、`leader-colors`、`scope`、`dry-run` |
| 仅布局 0（本地错开） | `columns`、`rotate`、`avoid-leader` |
| 仅布局 2（分区表格） | `zones` |
| 仅布局 7（紧凑双侧） | `side-distance` |
| 仅布局 8（通道布线） | `lane-gap`、`channels-lines`、`channels-columns`、`channels-blocks` |

输入值走与运行时一致的校验/钳制规则（非法值回退默认、整数钳到合法范围），
也可用 `(dim-leader:setup-kernel)`（预过滤到 `dim-leader`）退回内核通用配置对话框
查看全部配置项；对话框创建失败时也会自动退回该入口。
纯函数 `dim-leader:config-fields` / `dim-leader:layout-config-keys` / `dim-leader:config-parse-value` /
`dim-leader:config-dialog-dcl-lines` 便于离线自测。

## 函数列表

| 函数 | 文件:行 | 说明 |
|------|---------|------|
| `dim-leader:find-centers` | dim-leader.lsp:537 | 全图 ARC → 共圆心双半圆弧的圆心表 |
| `dim-leader:find-centers-from` | dim-leader.lsp | 从指定圆弧表找圆心：半径聚类 + 可配弧数 + 半圆校验 |
| `dim-leader:cluster-radii` | dim-leader.lsp | 按半径容差把同圆心圆弧聚类（纯函数） |
| `dim-leader:arc-count-ok-p` / `arc-group-valid-p` | dim-leader.lsp | 弧数规则与同半径弧组半圆校验（纯函数） |
| `dim-leader:match-texts` | dim-leader.lsp:571 | 圆心与旁侧 TEXT/MTEXT 的一对一贪心匹配 |
| `dim-leader:layout` | dim-leader.lsp:613 | 布局 0 本地错开 |
| `dim-leader:layout-table` | dim-leader.lsp:751 | 布局 1 右侧表格 |
| `dim-leader:layout-table-zone` | dim-leader.lsp:803 | 布局 2 分区表格 |
| `dim-leader:layout-zone2d` | dim-leader.lsp:867 | 布局 3 二维分区 |
| `dim-leader:layout-chip` | dim-leader.lsp:376 | 布局 6 芯片式左右分区 |
| `dim-leader:layout-4dir` | dim-leader.lsp:1005 | 布局 4 四向 |
| `dim-leader:layout-lanes` | dim-leader.lsp:1062 | 布局 5 分向轨道 |
| `dim-leader:layout-compact` | chip.lsp:58 | 布局 7 紧凑双侧 |
| `dim-leader:layout-channels` | channels.lsp:402 | 布局 8 通道布线 |
| `dim-leader:place-text` | dim-leader.lsp:1139 | 移动文本（TEXT 写 10/11/50；MTEXT 写 10/50/方向向量 11） |
| `dim-leader:place-text-j` | dim-leader.lsp:1152 | 移动文本并设对齐（TEXT 加 72/73；MTEXT 映射为附着点 71） |
| `dim-leader:make-polyline` | dim-leader.lsp:1168 | 生成 LWPOLYLINE 引线 |
| `dim-leader:compute` | dim-leader.lsp | 只计算布局（选择范围 0/1/2），返回计划 alist，不写图 |
| `dim-leader:preview` | dim-leader.lsp | 试运行预览：高亮候选文本 + `grvecs` 临时引线，不写图 |
| `dim-leader:run` | dim-leader.lsp | 主命令：按配置 scope/dry-run 执行；非试运行才提交写图 |
| `dim-leader:ai-run` | dim-leader.lsp | AI 无交互入口：`(scope dry)`，返回计划 alist |
| `dim-leader:ai-compute` | dim-leader.lsp | AI 无交互入口：只计算，不写图不高亮 |
| `dim-leader:export-csv` | dim-leader.lsp | 导出 `(圆心, 文本)` 配对结果为 CSV 文件（转义逗号/引号/换行） |
| `dim-leader:export-table` | dim-leader.lsp | 导出 `(圆心, 文本)` 配对结果为 CAD 表格（`table:make`） |
| `dim-leader:ai-export` | dim-leader.lsp | AI 无交互入口：导出表格和/或 CSV，返回结果 alist |
| `dim-leader:setup` | dim-leader.lsp | 打开按布局联动显隐的参数设置对话框（F3） |
| `dim-leader:setup-kernel` | dim-leader.lsp | 打开内核通用配置对话框（预过滤到 dim-leader） |
| `dim-leader:run-layout` | dim-leader.lsp:1267 | 按布局编号执行（菜单项调用） |
| `dim-leader:menu-items` | dim-leader.lsp:1275 | 生成菜单项表 |
| `dim-leader:add-menu` | dim-leader.lsp:1284 | 注册菜单项 |
| `dim-leader:text-box` | dim-leader.lsp:662 | 文本世界包围盒（TEXT/MTEXT） |
| `dim-leader:text-metrics` | dim-leader.lsp:641 | 文本度量 `(rx ry w h layer rot)`，各布局共用（TEXT/MTEXT） |
| `dim-leader:text-extents` | dim-leader.lsp:620 | 文本局部盒（MTEXT 多行盒 / `textbox` 兜底唯一入口） |
| `dim-leader:text-fallback-width` | dim-leader.lsp:605 | `textbox` 不可用时按字符数估算宽度 |
| `c:dimleader` / `c:dl` | dim-leader.lsp | 命令行别名 |

几何与布线工具（`box-hit-p`、`seg-rect-hit`、`eval-place`、`route-*`、`chip-*`、
`ch-left-edge`、`ch-isotonic` 等）共 40 余个，见源码。

## 纯核心自测

纯几何/布线核心可在 CAD 里离线回归（不点选、不 `entmod`/`entmake`、不修改图纸）：

```lisp
(load ".../dim-leader/test.lsp")
(dim-leader:test-run)   ;; 返回 T 全部通过 / nil 有失败，并打印通过/失败统计
```

覆盖 box / seg / route / grid / chip 与 `ch-*` 纯函数，以及 `eval-place` 与
`eval-place-grid` 的一致性；用 `push-var` / `pop-var` 保存恢复系统变量。
源码改动后先跑它，再跑 `verify_layouts.py` 做落盘回归。

## 依赖

- `base`：kernel 与配置系统（`@:define-config` / `@:get-config` / `@:add-menus` / `@::set-config`）
- `textbox`（AutoLISP 内建）：取文本真实宽度，字体度量必需
- `text:gettextwidth`（可选）：`text-fallback-width` 的首选回退

## 源文件

| 文件 | 行数 | 内容 |
|------|------|------|
| `pkg.lsp` | 13 | 包清单（文件名、分类、依赖） |
| `dim-leader.lsp` | 1295 | 配置、几何工具、识别匹配、布局 0-6、落图、菜单 |
| `chip.lsp` | 118 | 布局 7 紧凑双侧 |
| `channels.lsp` | 462 | 布局 8 通道布线 |
| `test.lsp` | 460 | 纯几何核心自测（`(dim-leader:test-run)`，不绘图） |
| `PLAN.md` | 141 | 功能扩展计划、已知缺陷与优先级 |

## 使用示例

```lisp
;; 用布局 8 跑（菜单里点"8 通道布线"等价于此）
(dim-leader:run-layout 8)

;; 让文本压引线的情况少一些：关掉 90° 旋转、加大列数
(@:set-config 'dim-leader:rotate 0)
(@:set-config 'dim-leader:columns 6)
(dim-leader:run)

;; 布局 8 换更紧凑的排布：分块 + 等距列位
(@:set-config 'dim-leader:channels-blocks 4)
(@:set-config 'dim-leader:channels-columns 0)
(dim-leader:run)

;; 只处理当前空间（当前布局），并先试运行看候选高亮：
(@:set-config 'dim-leader:scope 1)
(@:set-config 'dim-leader:dry-run 1)
(dim-leader:run)
(@:set-config 'dim-leader:dry-run 0)
(dim-leader:run)

;; 先选中若干圆弧/文本，再只对当前选择集试运行：
(@:set-config 'dim-leader:scope 2)
(dim-leader:ai-run "selection" T)

;; 非交互只计算（不写图、不高亮），返回计划 alist：
(dim-leader:ai-compute 0)
```

## AI 调用

| 函数 | 说明 |
|------|------|
| `(dim-leader:ai-run scope dry)` | 执行标注；`scope` 为 `0`/`"all"`、`1`/`"space"`、`2`/`"selection"`，`dry` 非空为试运行；返回计划 alist 或 `nil` |
| `(dim-leader:ai-compute scope)` | 只计算不写图不高亮；返回计划 alist 或 `nil` |
| `(dim-leader:ai-export scope pt csv-file)` | 导出 `(圆心, 文本)` 标注表；`pt` 为表格插入点（`nil` 不画表），`csv-file` 为 CSV 路径（`nil` 不写文件），至少给一个；返回 `count/rows/csv/table` alist 或 `nil` |

计划 alist 使用字符串键：`scope` / `centers` / `matched` / `obstacles` / `layout` / `laid` /
`layer` / `leader-width` / `palette` / `unplaced` / `chip-error`。试运行与正式运行共用
`dim-leader:compute`，因此两者布局结果逐点一致；试运行只做选择集高亮与 `grvecs`
临时预览，不调用 `entmod`/`entmake`。

`laid` 中每条布局记录统一为 **8 元素**契约：
`(圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)`。
布局 0/1/2/3 的 `水平对齐/垂直对齐` 固定为 `0 0`，写图走 `place-text`（保留文字原 72/73）；
布局 4/5/6/7/8 携带实际 `hj/vj`，写图走 `place-text-j`。写图分派按计划中的 `layout`
编号显式判断（`dim-leader:layout-align-p`），不再依赖短记录或 `(nth 7 r)` 为 `nil` 的隐式判别。

## 已知限制

| 问题 | 表现 | 说明 |
|------|------|------|
| 布局 6 大图不可用 | 507 点需数小时，且常返回"无可用正交通道" | 代价是 `标签数 × 通道候选 × (障碍盒+keepout)`，约 n^1.7 |
| 布局 0 / 4 为 O(n³) | 507 点布局 4 约 3.8 s；布局 0 单次即超 30 s | `box-hit-p` 遍历全部已放置项，缺空间索引（PLAN.md I6/R4） |
| 布局 0 找不到空位仍落位 | 507 点实测 203 处文字盒重叠 | `(> o 400)` 强行置位后仍生成 `best`（PLAN.md I2） |
| 布局 8 仍有引线交叉 | 507 点实测 779 处 | 竖臂 256 点挤在 46×176 的窄带里，行距 4 时一行只放得下 44 个 → 必须堆 6 行，深层行的引线要越过外层泳道。带越窄这个代价越大（见上表） |
| 布局 3 有文字重叠 | 507 点实测 370 处 | 二维分区的空白矩形搜索疑似没把已放置标签回填（PLAN.md N15） |
| **布局 6 芯片式实际不可用** | **只喂 5 个点也跑不完**，CAD 阻塞约 10 分钟需人工恢复 | 代价是 `标签数 × 通道候选 × (障碍盒+keepout)`，约 n^1.7 且常数极大。菜单里点错一次就要等 CAD 假死，建议先从菜单摘掉（PLAN.md N16） |
| `layer` 为空时落 CLAYER | 引线没跟着文字原图层走 | 实现里省略了组码 8（PLAN.md I3） |
| 只支持 0°/90° 旋转 | 竖排居中文字的避让盒偏半个字长 | `text-box` 忽略 72/73；已在 CAD 上实测复现（PLAN.md I4） |
| MTEXT 包围盒为估算 | 含复杂格式码/自动换行的 MTEXT 盒可能有偏差 | 已支持 MTEXT 匹配与落图（锚点取 10、附着点 71、方向 72、多行 `\\P`）；盒优先取组码 42/43，缺失时按行宽/行数估算（PLAN.md F5） |
| 角度组码按弧度 | 换 CAD 可能要改 | 本 CAD 的组码 50/51 以弧度计，`place-text` 按此写入 |

`PLAN.md` 里回滚、UNDO 组与失败计数已在 I5 实现，选择范围与试运行已在 F1 实现，配置对话框已在 F3 实现。

## 基准测试

包内带一套 AutoLISP / Python 对照工具，可在同一份输入上量各布局的执行效率
（`layouts_py.py` 是 9 种布局的 Python 逐句实现）。

### 测试资源归置（PLAN.md I15）

以下两份 dwg 是**受管测试资源**（已入库跟踪，不要当实验产物删除）：

- `高程点图_局部.dwg` —— 507 点真实测量底图，`verify_layouts.py` / `bench_src.py` 的默认输入；
- `test.dwg` —— 历史基准输入，`test_run.py` 的默认输入。

其余布局另存图、CAD 锁文件与基准中间产物（`dim-leader-L*.dwg`、`test-L*.dwg`、
`vltmp-*.dwg`、`*.dwl*`、`data*.json`、`result_L*.json` 等）均由 `.gitignore` 忽略。
运行 `python3 check_assets.py` 可离线校验该归置策略（退出码 0 为通过）。

| 脚本 | 作用 |
|------|------|
| `bench_src.py` | 用 `dwg2dxf`+`ezdxf` 从真实图纸抽圆心/文本，产出 `bench_src.json` |
| `bench_scene.py` | 在 CAD 内用 `entmakex` 重建基准场景 |
| `bench_data.py` | 从 CAD 抽取布局输入（文本宽取 CAD 的 `textbox`）到 `data.json`；`--current` 直接用当前打开的图纸 |
| `bench_ab.py` | 在 CAD 内逐布局测 AutoLISP 耗时 |
| `layouts_py.py` | 9 种布局的 Python 实现，可测耗时与规模曲线 |
| `test_run.py` | 在 CAD 上对指定 dwg 跑识别+布局计时+写图 |
| `dump_result.py` | 导出运行结果（文本盒+引线折点） |
| `verify_dwg.py` | 用 ezdxf 独立校验输出图，不依赖包内代码 |
| **`verify_layouts.py`** | **逐布局写图 + 独立校验**：跑一遍各布局 → 落盘 → 本机 `dwg2dxf`+`ezdxf` 读**文件**验几何（引线数 / 正交 / 退化 / 起点唯一 / 交叉数 / 平均引长），校验通过才落到 `dim-leader-L<N>.dwg`。`--verify-only` 只校验已有文件、完全不碰 CAD |

实测（8 个布局全部 571 TEXT + 507 LWPOLYLINE，非正交段 0，无退化折线）：

```bash
python3 verify_layouts.py --verify-only
```

```
布局   名称              TEXT  PLINE    非正交       交叉      平均引线  问题
L0   0 本地错开            571    507      0     2395      51.7  OK
L1   1 右侧表格            571    507      0    35899     250.8  OK
L2   2 分区表格            571    507      0     4257     189.6  OK
L3   3 二维分区            571    507      0    21955     229.5  OK
L4   4 四向               571    507      0     2675      44.0  OK
L5   5 分向轨道            571    507      0    25408     252.1  OK
L7   7 紧凑双侧            571    507      0     2959     299.1  OK
L8   8 通道布线            571    507      0      779     221.6  OK
```

**逐布局 CAD 实测（2026-09-29，192.168.1.53 / AutoCAD 24.1s，`高程点图_局部.dwg` 507 点）**
—— 这是当前最可信的一组数，含质量指标；上表是历史 AutoLISP/Python 耗时对照，布局 0 一行已过时：

| 布局 | n | 布局耗时 | 平均引线 | 折点 | 引线交叉 | 穿文字盒 | 文字盒重叠 |
|---|---:|---:|---:|---:|---:|---:|---:|
| 0 本地错开 | 507 | 4469 ms | 51.7 | 394 | 2395 | 2230 | 39 |
| 1 右侧表格 | 507 | 16 ms | 250.8 | 1521 | 35899 | 1180 | 0 |
| 2 分区表格 | 507 | 16 ms | 189.6 | 1521 | 4257 | 2069 | 0 |
| 3 二维分区 | 507 | 375 ms | 229.5 | 1521 | 21955 | 0 | 370 |
| 4 四向 | 507 | 594 ms | 44.0 | 0 | 2675 | 2279 | 0 |
| 5 分向轨道 | 507 | 32 ms | 252.1 | 1521 | 25408 | 0 | 0 |
| 6 芯片式 | 5 | **超时** | — | — | — | — | — |
| 7 紧凑双侧 | 507 | 156 ms | 299.1 | 1014 | 2959 | 0 | 0 |
| 8 通道布线 | 507 | 203 ms | 221.6 | 990 | 779 | 19 | 0 |

历史耗时对照（507 点 `test.dwg`，AutoLISP 为 min of 3；**布局 0 一行取自网格索引修复前，已过时**）：

| 布局 | AutoLISP | Python | 倍数 | 复杂度 |
|------|---------:|-------:|-----:|--------|
| 0 本地错开 | 未测得 ※ | 3 375 ms | — | ~n³ → 现已降到 ~n^1.5（网格索引） |
| 1 右侧表格 | 15–31 ms | 8.4 ms | 2–4× | ~n |
| 2 分区表格 | 31 ms | 7.4 ms | 4.2× | ~n |
| 3 二维分区 | 407 ms | 36 ms | 11× | ~n |
| 4 四向 | 3 813 ms | 684 ms | 5.6× | ~n³ |
| 5 分向轨道 | 15–31 ms | 6.3 ms | 2–5× | ~n |
| 7 紧凑双侧 | 140 ms | 8.9 ms | 16× | ~n |
| 8 通道布线 | 594 ms | 19.0 ms | 31× | ~n |
| 6 芯片式 | 大图不可用 | 同 | — | ~n^1.7 |

几点说明：

- **布局 0 现在 507 点只要 4.5 s**（旧记载是"单次超 30 s 测不到"）。这来自尚未提交的均匀网格索引 —— 但该改动同时带来一个 `grid-add` 漏插桶的 bug，把布局 0/4 打成"每个标签原地落位"（盒重叠 2675/2637），已修复（2675→39、2637→0），详见 PLAN.md N14。**合入前务必逐布局回归。**
- ※ 布局 0 的历史值是网格索引修复前测的；等价的 507 点合成场景（文字较窄）下曾实测 25 266 ms。
- 15–31 ms 的双值是真实抖动：这几个布局已接近 `MILLISECS` 计时与 62 ms `entget`+`textbox` 度量基线的量级，重测会跳档。
- Python 侧刻意与 LISP 逐句对照（含 `vl-sort` 保序、`fix` 截断、`cons/reverse` 顺序），**不做任何优化**。
  **但对照必须双向核对** —— 2026-09 两次发现两边不一致，且方向相反：
  - Python 的 `ch_isotonic`（PAVA）有 bug（先建好全部块再回头扫，合并只发生在末尾两块），**LISP 是对的**（PLAN.md N11）；
  - LISP 的 `grid-add` 漏插桶，**Python 是对的**（PLAN.md N14）。
  只照抄镜像结构、或只测单个布局，两次都会漏掉其中一半。
- 布局 6 的代价是 `标签数 × 通道候选 × (障碍盒+keepout)`。实测 5 个点就跑不完并阻塞 CAD 十余分钟，比旧记载的"4 个点 2.2 s"严重得多，**不要在生产图上试**。

## 许可证

VitalGG / 免费使用（`pkg.lsp` 中 `:OPENSOURCE 0`、`:FREE T`）。
