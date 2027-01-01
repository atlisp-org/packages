# at-dim - @lisp标注

标注斜率、线长、坐标标注、剖切符号、弧长等分、表面粗糙度、批量尺寸等综合标注工具包。

## 包信息

| 属性 | 值 |
|------|----|
| 标识名 | `at-dim` |
| 显示名 | @lisp标注 |
| 版本 | 0.0.42 |
| 分类 | 标注 |
| 语言 | CHS |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 网站 | http://atlisp.cn |
| 依赖 | `base` |

## 菜单

在 @lisp 面板的"标注"菜单下注册以下功能：

| 菜单项 | 调用函数 | 说明 |
|--------|----------|------|
| 标注设置 | `@dim:setup` | 打开配置对话框，设置图层、箭头、精度、单位、比例等 |
| 选线标斜率 | `at-dim:menu-dim-slope` | 选择直线或多段线，自动标注斜率（1:N格式） |
| 坐标标注 | `at-dim:menu-zbbz` | 标注选定点的坐标及标高，支持多重引线或文本+多段线两种模式 |
| 设置比例 | `at-dim:set-scale` | 快速设置当前标注比例 |
| 标等分弧长 | `at-dim:menu-dimarc-div` | 选择圆弧并输入等分数与标注距离，自动标注每段弧长 |
| 剖切符号 | `at-dim:cutting-symbol` | 绘制剖切符号，支持向视和剖视两种模式，自动编号 |
| 表面粗糙度 | `at-dim:roughness` | 动态放置 GB/T 131 表面粗糙度符号，支持基本/去除材料/不去除材料三种模式，可旋转、缩放、切换模式与改 Ra |
| 批量标注 | `at-dim:batch-dim` | 框选直线/多段线/圆弧/圆，批量出线性/对齐/半径/直径标注，统一偏移并一次 UNDO |
| 标注求和 | `@dim:sum-dim` | 选择多个标注，计算并显示标注值之和 |
| 标注求和落图 | `at-dim:sum-dim-draw` | 选择标注，可按图层/块分组求和，输出为文字或表格 |
| 标注面积 | `at-dim:area` | 选择闭合多段线，标注面积值（m²） |
| 尺寸偏差 | `at-dim:make-deviation` | 对选中尺寸统一增减指定偏差值 |
| 尺寸原值 | `at-dim:true-value` | 清除尺寸文字覆盖，显示标注的实际测量值 |
| 修复Z坐标 | `@dim:fixdims` | 全图标注/引线/直线的 Z 坐标压平到 0 |
| 切换延伸线 | `@dim:dimext` | 批量开关标注延伸线（1st/2nd/Both/None） |
| 标注换层开关 | `c:dim-auto-layer-toggle` | 开关「执行原生标注命令时自动切到标注层、结束后恢复原层」的命令反应器 |
| 炸开尺寸还原 | `at-dim:restore-exploded-dim` | 选择被 EXPLODE 的线性/对齐标注图元（含 *D 匿名块），重组为原生 DIMENSION |

## 菜单：标注增强（`dim-core.lsp` / `dim-tools-ext.lsp`）

在 @lisp 面板的"标注增强"菜单下注册以下功能（原 mini-dim 包并入）：

| 菜单项 | 交互函数 | 说明 |
|--------|----------|------|
| 标注移动 | `at-dim:dim-move` | 选标注后指定基准点与目标点，文字整体平移 |
| 文字归位 | `at-dim:dim-home` | 标注文字复位到尺寸线中点的默认位置 |
| 标注对齐 | `at-dim:dim-align` | 取两点定基线，所选标注文字垂直投影对齐到基线 |
| 合并标注 | `at-dim:dim-merge` | 同一直线上连续的多个标注合并为一个总标注 |
| 总标注 | `at-dim:dim-total` | 选一组标注取其测量点包围盒，生成总尺寸 |
| 检查标注 | `at-dim:dim-check` | 列出文字值与真实距离不符的标注（句柄/文字/实测） |
| 恢复原值 | `at-dim:dim-reassoc` | 按 13/14 点真实距离重建标注文字值 |
| 分段标注 | `at-dim:dim-devide` | 连续取点后按 X/Y 方向逐段标注（可选总标注） |
| 沿线标注 | `at-dim:dim-line` | 沿直线/多段线逐段对齐标注（可选总长） |
| 房间标注 | `at-dim:dim-room` | 房间内点一点，标注周长 + 面积（两行文字） |
| 引线对齐 | `at-dim:mleader-align` | 多个多重引线文字沿基线垂直投影对齐 |
| 引线转多引线 | `at-dim:leader2mleader` | 普通 LEADER（含标注文字）转为多重引线 |
| 块填充名 | `at-dim:bzmc` | 在块参照/填充中心标注块名或图案名 |
| 图名标注 | `at-dim:index-name` | 生成图名文字，可选矩形框或下划线 |

## AI 调用

Agent / MCP 可直接调用下列**无交互**入口（全部走形参，失败返回 nil，不弹模态框）。
带可选开关的函数位参数必须显式传入，不需要时传 `nil`。

| AI 入口 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `at-dim:ai-dim-move` | `dims newpt align` | 成功个数 | 文字移到 newpt；`align` 非 nil 时投影到各自尺寸线 |
| `at-dim:ai-dim-move-by` | `dims delta` | 成功个数 | 文字整体平移 delta |
| `at-dim:ai-dim-home` | `dims` | 成功个数 | 文字复位到尺寸线中点 |
| `at-dim:ai-dim-align` | `dims p1 p2` | 成功个数 | 文字垂直投影对齐到 p1→p2 基线 |
| `at-dim:ai-dim-merge` | `dims` | 新标注 ename 列表 | 合并共线标注为一个总标注 |
| `at-dim:ai-dim-total` | `pts basept` | ename | 点表包围盒沿较长方向出总标注，`basept` 定位置 |
| `at-dim:ai-dim-check` | `dims` | `((ename 文字 实测) ...)` | 文字值与实测不符的标注 |
| `at-dim:ai-dim-reassoc` | `dims` | 成功个数 | 按真实距离重建文字值 |
| `at-dim:ai-dim-devide` | `pts dir total` | 标注 ename 列表 | `dir` 为 `"x"`/`"y"`，`total` 非 nil 补总标 |
| `at-dim:ai-dim-line` | `pline-ent total` | 标注 ename 列表 | 沿直线/多段线逐段标注，`total` 补总长 |
| `at-dim:ai-dim-room` | `pt area-only` | MTEXT ename | 点所在闭合多段线的周长/面积，`area-only` 只标面积 |
| `at-dim:ai-mleader-align` | `mleaders p1 p2` | 成功个数 | 多重引线文字对齐到基线 |
| `at-dim:ai-leader2mleader` | `leaders` | 多重引线 ename 列表 | 转换并删除原引线 |
| `at-dim:ai-revcloud` | `ent arc-len [layer] [color]` | 云线 ename | 沿闭合多段线/圆生成修订云线 |
| `at-dim:ai-bzmc` | `ents` | TEXT ename 列表 | 块名/图案名标注 |
| `at-dim:ai-index-name` | `str pt box` | `(文字 ename)` | 图名文字，`box` 非 nil 加矩形框否则下划线 |
| `at-dim:ai-batch-dim` | `ents offset mode` | DIMENSION ename 列表 | 批量标注直线/多段线直段；`mode` 为 `auto`/`linear`/`aligned`，`offset` 为 nil 时用 6 倍字高 |
| `at-dim:ai-dim-radius` | `ent mode offset` | DIMENSION ename | ARC 默认半径、CIRCLE 默认直径；`mode` 为 `radius`/`diameter` |
| `at-dim:ai-roughness` | `pt ang scale mode ra` | INSERT ename | 插入粗糙度块；`ang` 弧度、`scale` 为文字高度倍数、`mode` 为 `basic`/`removed`/`prohibited`、`ra` 为字符串或 nil |
| `at-dim:ai-roughness-edit` | `ins ra` | t/nil | 按 `RA` 标签修改已有粗糙度块的 Ra 值 |
| `at-dim:ai-node-length-dims` | `ents opts` | DIMENSION ename 列表/nil | 为带长度属性的节点块创建真实尺寸（端点坐标优先，否则包围盒较长边） |
| `at-dim:ai-node-dim-audit` | `ents opts` | alist | 核对节点长度属性与实际标注/几何跨度，返回 total/missing/mismatch/ok |
| `at-dim:ai-sum-dim` | `ents opts` | alist | 标注求和；`opts` 支持按图层/块分组（`group`）与输出文字/表格（`mode`/`pt`），返回 count/total/groups/entity |
| `at-dim:ai-restore-exploded-dim` | `ents opts` | DIMENSION ename 列表/nil | 把炸开的线性/对齐标注图元重组为原生标注；`opts` 支持 `layer`/`keep-text` |

```lisp
;; 示例：放置“去除材料”粗糙度符号，并读取块内 RA 属性
(setq ins (at-dim:ai-roughness '(0 0 0) 0 1.0 "removed" "Ra 3.2"))
(cdr (assoc 2 (entget ins)))            ; => "AT-ROUGHNESS-REMOVED"
(block:get-attributes ins)              ; => (("RA" . "Ra 3.2"))
(at-dim:ai-roughness-edit ins "Ra 1.6") ; => T
```

```lisp
;; 示例：合并选区内的标注，并对不符的标注恢复原值
(setq dims (pickset:to-list (ssget '((0 . "DIMENSION")))))
(at-dim:ai-dim-merge dims)
(setq bad (at-dim:ai-dim-check dims))
(at-dim:ai-dim-reassoc (mapcar 'car bad))
```

```lisp
;; 示例：批量尺寸 + 零件编号 + 块统计表（复用 at-number / at-stat）
(setq ents (pickset:to-list
             (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE")))))
(setq straight (vl-remove-if
                 '(lambda (en)
                    (member (at-dim:dxf en 0) '("ARC" "CIRCLE")))
                 ents))
(setq dims (at-dim:ai-batch-dim straight 10 "auto"))  ; 直线/多段线直段
(foreach en ents                                      ; 圆弧半径、圆直径
  (if (member (at-dim:dxf en 0) '("ARC" "CIRCLE"))
    (at-dim:ai-dim-radius en nil 10)))
(setq nums (at-number:ai-number ents "M" 1 1 "x" nil))  ; 零件标号
(setq data (at-stat:ai-block-list
             (ssget "_X" '((0 . "INSERT"))) nil nil))
(at-stat:make-table "零件统计" '("块名" "数量" "尺寸(WxH)") data '(0 0 0))
```

> `at-dim:batch-dim` 会自动跳过锁定图层、零长度段和 bulge 弧段，并在命令行汇总数量；
> 共享端点按 1e-4 精度去重，不会重复出尺寸。
> 交互标注后可用 `at-number:xuhao` 给零件编号；脚本/Agent 用上面的
> `at-number:ai-number`。统计交互入口是 `at-stat:block-list`，脚本用
> `at-stat:ai-block-list`，再用 `at-stat:make-table` 落表。


## 配置项

通过 `@dim:setup` 或 `(@:get-config '@dim:xxx)` / `(@:set-config '@dim:xxx value)` 访问：

| 配置键 | 默认值 | 说明 |
|--------|--------|------|
| `@dim:layer` | `"dim-coor"` | 标注图层名，为空时使用当前图层 |
| `@dim:arrow` | `""` | 箭头样式 |
| `@dim:units` | `3` | 标注精度（小数位数） |
| `@dim:text-units` | `"m"` | 标注文字单位，`m`=米，`mm`=毫米 |
| `@dim:draw-units` | `"mm"` | 绘图单位，`m`=米，`mm`=毫米 |
| `@dim:scale` | `100.0` | 标注比例 |
| `@dim:textheight` | `2.5` | 标注文字高度 |
| `@dim:coordinate-position` | `0` | 坐标标注位置，`0`=自动，`1`=手动 |
| `@dim:coordinate-quadrant` | `0` | 自动方位：`0`=按坐标点象限，`1`=右上，`2`=左上，`3`=左下，`4`=右下 |
| `@dim:coordinate-type` | `0` | 坐标标注图元类型，`0`=多重引线，`1`=文本和多段线 |
| `@dim:prefix` | `"XY"` | 坐标前缀，可选 `XY`、`AB`、`NE` |
| `@dim:elevation` | `1` | 是否标注标高，`0`=不标注，`1`=标注 |
| `@dim:switch-xy` | `1` | XY坐标是否互换，`0`=不交换，`1`=交换 |
| `@dim:dimarc-gap` | `1000` | 弧长标注到弧线的距离 |
| `@dim:roughness-layer` | `""` | 表面粗糙度符号放置图层，为空时使用当前图层 |
| `@dim:roughness-default` | `"Ra 6.3"` | 表面粗糙度默认 Ra 值 |
| `@dim:auto-layer` | `""` | 自动换层目标层；非空优先使用，不存在自动创建 |
| `@dim:auto-layer-suffix` | `"-DIM"` | 未设显式目标层时从当前层派生：`当前层+后缀`；当前层已带该后缀则不追加 |
| `@dim:auto-layer-enabled` | `nil` | 自动换层开关默认关闭；启用为 `T`，关闭写 `""`（`@:set-config` 不能存 `nil`） |
| `@dim:slope-layer` | `"坡度标注"` | 选线标斜率环境图层名 |
| `@dim:slope-style` | `"坡度标注"` | 选线标斜率文字样式名 |
| `@dim:slope-font` | `"complex"` | 选线标斜率文字样式字体 |
| `@dim:slope-dimstyle` | `"坡度标注"` | 选线标斜率标注样式名 |
| `@dim:slope-dimstyle-template` | 默认组码字符串 | 标注样式模板（DXF 组码 alist 字符串），供样式库复用 |

## 函数列表

### 核心函数

| 函数 | 文件 | 说明 |
|------|------|------|
| `@dim:setup` | `at-dim.lsp` | 打开标注配置对话框 |
| `at-dim:set-env` | `at-dim.lsp` | 按配置创建坡度标注图层、文字样式与标注样式（`@dim:slope-*` 配置数据化） |
| `at-dim:dimstyle-template` | `at-dim.lsp` | 读取并校验标注样式模板配置，失败回退默认模板 |
| `at-dim:ensure-dimstyle` | `at-dim.lsp` | 按模板 alist 创建不存在的标注样式 |
| `at-dim:setup` | `at-dim.lsp` | `@dim:setup` 的 `at-dim:` 前缀别名 |
| `at-dim:menu-dim-slope` | `at-dim.lsp` | 菜单入口：选线标斜率 |
| `at-dim:dim-slope` | `at-dim.lsp` | 对单条线标注斜率 |
| `at-dim:set-scale` | `at-dim.lsp` | 交互设置标注比例 |

### 坐标标注

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:menu-zbbz` | `coord.lsp` | 坐标标注主函数，支持自动/手动定位、单位转换、标高标注 |

### 剖切符号

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:cutting-symbol` | `cutting-symbol.lsp` | 交互式绘制剖切符号，支持向视/剖视模式切换、自动编号、正交切换 |

### 表面粗糙度（GB/T 131）

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:roughness` | `roughness.lsp` | 命令入口：选模式 → 确认 Ra → 指定顶点 → 动态旋转/缩放/切换模式 → 左键放置 |
| `at-dim:roughness-points` | `roughness.lsp` | 返回单位几何 `(p0 p1 p2 extra)`，短边 1.4/120°、长边 2.8/60°，`extra` 描述横杠或小圆 |
| `at-dim:roughness-make-block` | `roughness.lsp` | 首次调用创建 `AT-ROUGHNESS-*` 块定义（LINE/CIRCLE + `RA` 属性定义） |
| `at-dim:roughness-insert` | `roughness.lsp` | 内部无交互入口：插入块并创建 `RA` 属性，返回 INSERT ename |
| `at-dim:ai-roughness` | `roughness.lsp` | AI 入口：插入粗糙度块，返回 INSERT ename |
| `at-dim:ai-roughness-edit` | `roughness.lsp` | AI 入口：按 `RA` 标签修改块属性，返回 t/nil |

> 双前缀兼容：`@dim:` 交互入口均提供 `at-dim:` 同名别名
> （`setup/fixdims/dimext/sum-dim/elevation/station/coord-*/auto-layer-*`）；
> 中心线命令入口为 `at-dim:centerline`（保留 `c:centerline` 与 `@dim:centerline` 兼容别名）。

三种模式对应的块名与块内实体：

| 模式 | 参数值 | 块名 | 块内实体 |
|------|--------|------|----------|
| 基本符号 | `basic` / `B` | `AT-ROUGHNESS-BASIC` | 2 条 LINE |
| 去除材料 | `removed` / `R` | `AT-ROUGHNESS-REMOVED` | 3 条 LINE（多一条横杠） |
| 不去除材料 | `prohibited` / `P` | `AT-ROUGHNESS-PROHIBITED` | 2 条 LINE + 1 个 CIRCLE（半径 0.35） |

> 块内单位几何按文字高度 1 绘制，插入比例 = `@dim:textheight × scale`，因此缩放符号时 Ra 文字同步缩放。
> Esc 取消时预览块（图层 `ROUGHNESS-PREVIEW`）会被完全删除，并恢复 `clayer` / `osmode`。

### 弧长标注

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:dimarc` | `dimarc.lsp` | 标注指定圆弧的弧长 |
| `at-dim:menu-dimarc-div` | `dimarc.lsp` | 等分标注圆弧，输入等分数与标注距离（回车用 `@dim:dimarc-gap`）后自动标注每段弧长 |

### 批量标注（批量尺寸 + 弧半径）

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:batch-dim` | `batch-dim.lsp` | 命令入口：框选 LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE，输入偏移和模式，一次 UNDO 可回退 |
| `at-dim:ai-batch-dim` | `batch-dim.lsp` | AI 入口：批量标注直线/多段线直段，返回 DIMENSION ename 列表 |
| `at-dim:ai-dim-radius` | `batch-dim.lsp` | AI 入口：ARC 半径 / CIRCLE 直径标注，返回 DIMENSION ename |
| `at-dim:lw-straight-segs` | `batch-dim.lsp` | 提取直线段 `((p1 p2) ...)`，跳过 bulge 非 0 弧段和零长度段 |
| `at-dim:batch-key` | `batch-dim.lsp` | 端点四舍五入到 1e-4、方向无关的去重键 |
| `at-dim:straight-scan` | `batch-dim.lsp` | 内部：扫描去重并统计零长度/弧段/锁定层/不支持数量 |
| `at-dim:make-dim-for-seg` | `batch-dim.lsp` | 内部：按 `auto`/`linear`/`aligned` 为单段创建标注 |

`auto` 模式对近水平/近竖直线用旋转标注、其余用对齐标注；`linear` 强制水平或竖直投影；
`aligned` 全部用对齐标注。偏移缺省为 `6 × 字高`，非正数会提示并改用默认值。

### 面积标注

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:area` | `area.lsp` | 选择闭合多段线，在其中心标注面积值（m²） |

### 标注求和

| 函数 | 文件 | 说明 |
|------|------|------|
| `@dim:sum-dim` | `sum-dim.lsp` | 选择多个标注，求和并显示结果（保持原有行为） |
| `at-dim:sum-dim-draw` | `sum-dim.lsp` | 交互：选标注、分组方式（不分组/按图层/按块）、输出方式（文字/表格）、插入点 |
| `at-dim:ai-sum-dim` | `sum-dim.lsp` | AI 无交互：对 `ents` 求和，`opts` 支持 `group`/`mode`/`pt`/`height`/`layer`/`decimals`/`title`，返回 `count/total/groups/entity` |
| `at-dim:sum-collect` / `at-dim:sum-group-rows` | `sum-dim.lsp` | 内部：收集标注求和行、按图层/块分组（可离线单测） |

`group` 取值：`nil`（不分组）、`"layer"`（按标注所在图层）、`"block"`（按标注所属块定义；模型/图纸空间归为「模型空间/图纸空间」）。
`mode` 取值：`nil`（只计算并打印）、`"text"`（MTEXT）、`"table"`（`table:make`，缺表格库时提示并返回 nil）。
表格/文字生成失败只 `princ` 提示，不弹模态框；AI 入口不改变既有标注。

### 尺寸偏差

| 函数 | 文件 | 说明 |
|------|------|------|
| `at-dim:make-deviation` | `deviation.lsp` | 对选中尺寸增减指定偏差值 |
| `at-dim:true-value` | `deviation.lsp` | 清除尺寸文字覆盖，显示实际测量值 |

### 标注合并（内部）

| 函数 | 文件 | 说明 |
|------|------|------|
| `@dim:merge-dim` | `merge-dim.lsp` | 合并多个连续标注为一个（内部辅助函数，未注册菜单） |
| `getxx` | `merge-dim.lsp` | 获取标注的方向和基线信息 |
| `getmxy` | `merge-dim.lsp` | 获取选中标注的起止点 |
| `Lsort` | `merge-dim.lsp` | 按坐标排序点列表 |

## 依赖

- **base** 包 — 必需，提供 `@:define-config`、`@:get-config`、`@:add-menu`、`entity:*`、`point:*`、`curve:*`、`string:*` 等基础函数。

## 安装

在 CAD 命令行中执行：

```lisp
@I at-dim
```

或：

```lisp
(@:package-install "at-dim")
```

## 源文件

| 文件 | 行数 | 说明 |
|------|------|------|
| `pkg.lsp` | 19 | 包定义清单 |
| `at-dim.lsp` | 97 | 主模块：配置项、菜单注册、斜率标注、比例设置 |
| `coord.lsp` | 140 | 坐标标注：支持自动/手动定位、单位转换、标高、XY互换、引线/文本两种图元类型 |
| `cutting-symbol.lsp` | 391 | 剖切符号：交互式绘制，支持向视/剖视、自动编号、正交切换、DCL设置对话框 |
| `dimarc.lsp` | 47 | 弧长标注：弧长标注及等分弧长标注 |
| `area.lsp` | 16 | 面积标注：选择闭合多段线标注面积 |
| `sum-dim.lsp` | 379 | 标注求和：命令行汇总、按图层/块分组、文字/表格落图、AI 无交互入口 |
| `deviation.lsp` | 19 | 尺寸偏差与原值：增减偏差或恢复实际测量值 |
| `merge-dim.lsp` | 71 | 标注合并（未注册菜单）：合并连续标注，内部辅助用 |
| `revcloud.lsp` | 165 | 云线批注：沿闭合多段线/圆生成修订云线 |
| `dim-core.lsp` | 529 | 标注增强核心：菜单注册 + 公共工具（dxf 读写、标注数据读取、建标注、几何运算、多段线取点、文字处理、撤销标记） |
| `dim-tools-ext.lsp` | 719 | 标注增强命令：14 个交互入口 `at-dim:xxx` + 14 个 AI 入口 `at-dim:ai-xxx` |
| `roughness.lsp` | 480 | 表面粗糙度：GB/T 131 三种模式、动态预览旋转/缩放、RA 属性块、AI 插入与改值入口 |
| `batch-dim.lsp` | 481 | 批量标注：直线段自动判向/线性/对齐、弧半径与圆直径、端点去重、锁定层与弧段跳过统计 |
| `dim-extra.lsp` | 839 | 标注附加：选字注释/多点注释/设定原点/标注外形/用字标线/下料标注 + 值改EQ/固定值/缩放值/解除关联/值加填充/值加外框/改值颜色/改值字高 |
| `dim-audit.lsp` | 359 | 漏标尺寸检查与补标、属性块长度文字标注（菜单「标注检查」） |
| `node-dims.lsp` | 480 | 节点长度真实尺寸标注与核对（长度属性/端点坐标/包围盒跨度；菜单「标注检查」） |
| `dim-restore.lsp` | 660 | 炸开尺寸还原：识别散图元/*D 匿名块，重组为原生线性/对齐 DIMENSION（失败不删除、单次 UNDO 分组） |

## 使用示例

### 斜率标注
1. 点击菜单"选线标斜率"或输入 `at-dim:menu-dim-slope`
2. 选择要标注的直线或多段线
3. 自动在每段中点标注 `1:N` 格式斜率

### 坐标标注
1. 点击菜单"坐标标注"
2. 选择基准点
3. 选择要标注的点
4. 自动标注 X、Y 坐标及标高（如配置开启）

### 弧长等分标注
1. 点击菜单"标等分弧长"
2. 选择圆弧
3. 输入等分数量
4. 自动标注每段弧长

### 剖切符号
1. 点击菜单"剖切符号"
2. 指定起始点
3. 鼠标左击放置符号，右键切换向视/剖视模式
4. 按 `S` 键可设置文字高度和箭头大小
5. 输入字母可切换编号

### 表面粗糙度
1. 点击菜单"表面粗糙度"或输入 `at-dim:roughness`
2. 选择模式：`B` 基本符号 / `R` 去除材料（默认）/ `P` 不去除材料
3. 确认 Ra 值，直接回车使用 `@dim:roughness-default`（默认 `Ra 6.3`）
4. 指定被测表面的顶点（符号顶点贴合该点）
5. 移动鼠标旋转符号；`+` / `-` 缩放；`M` 循环切换模式；`T` 修改 Ra；左键放置
6. 按 `Esc` 取消，预览图元全部删除并恢复图层/捕捉

放置结果是带 `RA` 属性的块参照，可整体移动、缩放，也可用
`at-dim:ai-roughness-edit` 或 CAD 原生属性编辑修改 Ra 值。

### 批量标注
1. 点击菜单"批量标注"或输入 `at-dim:batch-dim`
2. 框选直线、多段线、圆弧、圆（Esc 取消不会留下任何标注）
3. 输入偏移距离（回车用默认 `6 × 当前字高`）
4. 选择模式：`Auto` 自动判线性/对齐 / `Linear` 强制水平或竖直 / `Aligned` 对齐
5. 命令行汇总"直线段 n / 圆弧 n / 圆 n / 跳过 m"，一次 `UNDO` 可全部回退

## 验证记录（2026-11-07）

**AutoCAD 24.1s (LMS Tech)** — 实际返回：

```lisp
(at-dim:roughness-points "basic")
;; SHORT 1.4 / LONG 2.8 / ANGLE_DEG 60.0
;; removed  : ("bar" (-0.7 1.21244) (0.7 1.21244))，两端 y 相等
;; prohibited: ("circle" (0 0.7) 0.35)

(at-dim:ai-roughness '(0 0 0) 0.0 1.0 "removed" "Ra 3.2")
;; => INSERT，块名 AT-ROUGHNESS-REMOVED，属性 ((RA . "Ra 3.2"))
(at-dim:ai-roughness-edit ins "Ra 1.6")  ; => T
;; 块定义实体：BASIC 2 LINE + ATTDEF；REMOVED 3 LINE + ATTDEF；
;; PROHIBITED 2 LINE + 1 CIRCLE + ATTDEF
```

交互模拟（`grread` 输入：移动 → `+` → `-` → `M` → `T` → 左键）实际返回：
`RES_TYPE=INSERT`、`RES_BLOCK=AT-ROUGHNESS-PROHIBITED`、`RES_RA="Ra 2.0"`、
`PREVIEW_LEFT=NIL`、`ROUGH_CNT=1`、`CLAYER_OK=YES`、`OSMODE_OK=YES`；
Esc 分支：`ESC_RET=NIL`、`ESC_PREVIEW=NIL`、`ESC_ROUGH=NIL`，系统变量恢复。

**ZWCAD 20.0 (2026)** — 同一套测试全部通过，返回值与 AutoCAD 一致，无报错。

**静态检查**：`bash packages/validate-all.sh at-dim` → `Errors: 0`、`STATUS: PASSED`。

> 交互测试通过替换 `grread` / `getpoint` / `getkword` / `getstring` 模拟鼠标与按键；
> 真实鼠标手感仍需在 CAD 界面人工确认。

## 许可证

请查看源码获取许可信息。


## AI 调用：标注等分与尺寸公差（dim-split / tolerance）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-dim:ai-dim-divide` | `dim n keep` | 把一段标注等分成 n 段尺寸链（keep 非 nil 保留原标注） |
| `at-dim:ai-dim-chain` | `p1 p2 n offset` | 两点之间直接生成 n 段等分尺寸链 |
| `at-dim:ai-tolerance` | `size code` | 查上下偏差（H/h/js 5~12 级，≤500mm） |
| `at-dim:ai-tolerance-text` | `size code` | 返回 `H7(+0.021/0)` 形式文字 |
| `at-dim:ai-tolerance-apply` | `dim code size` | 把公差写到尺寸标注上（`<>H7(...)`） |
| `at-dim:ai-tolerance-insert` | `pt code size h layer` | 写独立公差文字 |

```lisp
(at-dim:ai-dim-divide (car (entsel)) 4 nil)
(at-dim:ai-dim-chain '(0 0) '(4000 0) 4 500)
(at-dim:ai-tolerance-text 30 "H7")      ;; => "H7(+0.021/0)"
(at-dim:ai-tolerance-apply (car (entsel)) "H7" 30)
```

命令 `DIMDF`（标注等分）、`TOL`（公差查询）。

## AI 调用：对齐标注转线性（dim-convert）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-dim:ai-dim-aligned->rotated` | `dims mode ang` | 批量转换；`mode` = `"auto"/"horizontal"/"vertical"`，`ang` 为弧度且优先；返回 `(转换数 跳过数 重建数)` |
| `at-dim:dim-aligned->rotated` | — | 交互入口：选标注 → 选方向 |
| `at-dim:dim-aligned-p` | `en` | 判断是否对齐标注（70 低 3 位 = 1） |
| `at-dim:dim-convert-angle` | `en mode ang` | 计算目标角度 |

```lisp
;; 两个对齐标注转成水平线性标注
(at-dim:ai-dim-aligned->rotated
  (pickset:to-list (ssget '((0 . "DIMENSION")))) "horizontal" nil)
```

保留图层、标注样式、颜色、线宽、文字覆盖（组码 1）与文字位置；原位 `entmod` 失败时按原 DXF 重建。
命令 `DIM2ROT`。

## 逐点/平行线/角度标注（dim-more.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-dim:ai-dim-points` | `pts offset layer` | 逐点连续标注，返回标注表 |
| `at-dim:ai-dim-parallel` | `l1 l2 offset layer` | 两条平行线间距标注 |
| `at-dim:ai-dim-angle` | `l1 l2 offset layer` | 两线夹角标注（DIMANGULAR） |
| `at-dim:ai-dim-ext` | `mode` | 设置 DIMSE1/DIMSE2（BOTH/NONE/1/2，影响后续新建标注） |
| `C:DIMM` | — | 交互入口：逐点/平行线/角度/尺寸界线 |

```lisp
(at-dim:ai-dim-points '((0 0) (1000 0) (1000 800)) 300 nil)
(at-dim:ai-dim-parallel l1 l2 200 nil)
(at-dim:ai-dim-angle l1 l2 500 nil)
```

## 坐标导出/导入/标注（coord-io.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 坐标导出 | `at-dim:ai-coord-export ents file` | 导出组码 10 坐标，表头 `点号,X,Y,Z,说明` |
| 坐标导入 | `at-dim:ai-coord-import file height layer` | 每行生成 POINT + 说明文字 |
| 坐标标注AI | `at-dim:ai-coord-label pt dx dy height layer` | 点旁标 `X=…` / `Y=…`（无交互） |
| — | `at-dim:ai-coord-list ents` | 查看 `(序号 ename x y z 说明)` |

```lisp
(at-dim:ai-coord-export (ssget) "w:/tmp/coords.csv")
(at-dim:ai-coord-import "w:/tmp/coords.csv" 1.0 "坐标")
(at-dim:ai-coord-label '(100.0 200.0 0.0) 5.0 5.0 2.5 "坐标")
```

精度/前缀/XY 互换沿用 `@dim:units`、`@dim:prefix`、`@dim:switch-xy`；
`at-dim:coord-fmt` 会临时把 DIMZIN 置 0，保证末尾 0 不被吃掉。
CSV 以 CAD 系统代码页（中文 CAD 为 GBK）写出。

## 标高与里程桩号（station.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 标高符号 | `at-dim:ai-elevation pt value height layer` | 倒三角 + 顶横线 + 文字 |
| 里程桩号 | `at-dim:ai-station curve interval height layer start` | 沿曲线等距标 K{km}+{m}，带垂直短线 |

```lisp
(at-dim:ai-elevation '(200.0 0.0 0.0) "-1.250" 2.5 "0")
(at-dim:ai-station (car (entsel)) 20.0 2.0 "0" 0.0)
(at-dim:station-str 1234.5)   ;; => "K1+235"
```

桩号沿线方向书写（切线角），文字在曲线法向 3.2 倍字高处，短线长 2 倍字高；
曲线类型支持 LINE/LWPOLYLINE/ARC/SPLINE 等 `vlax-curve-*` 可测的图元。

## 标注附加工具（dim-extra.lsp，2026-12-08）

来自贱人工具箱 6.6 的 14 个缺口。AI 入口全部无交互、参数化、失败返回 nil，
提示只用 `princ`。菜单在面板「标注2」组。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 选字注释 | `at-dim:ai-text-leader texts target-pt height layer` | 每个文字画引线到 target-pt，返回引线表 |
| 多点注释 | `at-dim:ai-multi-note pts height layer prefix` | 每点旁写 `prefix+序号`，返回文字表 |
| 设定原点 | `at-dim:ai-set-origin pt` | `_.UCS _O` 把原点设到 pt，返回 pt |
| 标注外形 | `at-dim:ai-dim-outline curve offset layer` | 包围盒外扩画矩形并标宽/高，返回图元表 |
| 用字标线 | `at-dim:ai-line-length-text lines height layer prefix` | 线中点写 `prefix+长度`，返回文字表 |
| 下料标注 | `at-dim:ai-cut-dim curves height layer prefix` | 曲线中点写 `prefix L=长度`，返回文字表 |
| 值改EQ | `at-dim:ai-dim-eq dims` | 写 1 组码 `EQ`，返回修改表 |
| 固定值 | `at-dim:ai-dim-fix dims value` | 写 1 组码（数字去尾 0），返回修改表 |
| 缩放值 | `at-dim:ai-dim-scale dims factor digits` | 测量值×factor 写 1 组码（digits 缺省 2） |
| 解除关联 | `at-dim:ai-dim-dissociate dims` | `_.DIMDISASSOCIATE` 选择集整体执行，返回存活表 |
| 值加填充 | `at-dim:ai-dim-mask dims factor layer` | 文字位置画 WIPEOUT，宽≈字数×字高×factor，高≈1.6×字高 |
| 值加外框 | `at-dim:ai-dim-frame dims factor layer` | 同一位置画 LWPOLYLINE 矩形（宽高按 textbox 实测），返回框表 |
| 改值颜色 | `at-dim:ai-dim-text-color dims color` | 写 62 组码，返回修改表 |
| 改值字高 | `at-dim:ai-dim-text-height dims height` | 对每个标注样式设 DIMTXT，返回样式名表 |

```lisp
;; 选字注释
(at-dim:ai-text-leader (ssget '((0 . "TEXT,MTEXT"))) '(500.0 0.0 0.0) 2.5 "引线")
;; 多点注释
(at-dim:ai-multi-note '((0.0 0.0) (100.0 0.0) (200.0 50.0)) 2.5 "注释" "P")
;; 设定原点
(at-dim:ai-set-origin '(1000.0 2000.0 0.0))
;; 标注外形
(at-dim:ai-dim-outline (car (entsel)) 10.0 "0")
;; 用字标线 / 下料标注
(at-dim:ai-line-length-text (ssget '((0 . "LINE"))) 2.5 "尺寸" "L=")
(at-dim:ai-cut-dim (ssget) 2.5 "下料" "C1 ")
;; 标注文字值操作
(at-dim:ai-dim-eq (ssget '((0 . "DIMENSION"))))
(at-dim:ai-dim-fix (ssget '((0 . "DIMENSION"))) 1000)
(at-dim:ai-dim-scale (ssget '((0 . "DIMENSION"))) 2.0 1)
(at-dim:ai-dim-mask (ssget '((0 . "DIMENSION"))) 1.0 "0")
(at-dim:ai-dim-frame (ssget '((0 . "DIMENSION"))) 1.2 "0")
(at-dim:ai-dim-text-color (ssget '((0 . "DIMENSION"))) 1)
(at-dim:ai-dim-text-height (ssget '((0 . "DIMENSION"))) 3.0)
```

要点：

- 文字位置优先 `vla-get-TextPosition`（封装在 `at-dim:dim-text-pt`），失败退回 11/10 组码；
  字高读标注样式 140 组码（DIMTXT），缺失用 2.5。
- 遮罩用 `entmakex` 建 WIPEOUT（10=插入点、11=U 向量、12=V 向量），失败退回
  `_.WIPEOUT` 命令；随后用 `_.DRAWORDER` 把遮罩送到底、标注提到最前，保证文字可见。
- 文字宽度按 `strlen` 估字数（中文 CAD 为 GBK，可能偏宽），因此 factor 可调。
- 标注文字颜色/字高按需求写 62 组码 / 改标注样式 DIMTXT，属于“整样式”级别影响。
- 引线起点从文字定位点向目标方向偏移 0.5 字高，避免压字。

## AI 调用：标注打断（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `at-dim:ai-dim-break` | `dims obstacles` | DIMBREAK Auto 模式，在标注线与障碍物交点处打断 |

```lisp
(at-dim:ai-dim-break (ssget '((0 . "DIMENSION"))) (ssget))
```


## 漏标尺寸检查与块长度标注（dim-audit.lsp，2026-12-19）

菜单组「标注检查」：漏标尺寸检查 / 漏标批量补标 / 块长度文字标注。

| 函数 | 参数 | 返回 | 说明 |
|------|------|------|------|
| `at-dim:dim-coverage` | `ents tol` | alist | 扫描 LINE/POLYLINE/LWPOLYLINE 直段并与全图 DIMENSION 13/14 比对；返回 `(("missing" . ((p1 p2 length) ...)) ("total" . n) ("covered" . n))`；`ents` 可为选择集/列表/nil=全图，`tol` 缺省取 `@dim:audit-tol`（1e-3） |
| `at-dim:ai-missing-dims` | `ents tol` | alist | 无交互入口，返回 `(("missing" . rows) ("count" . n))`；rows 每项 `(序号 起点 终点 长度)` 均为字符串（起点/终点如 `"(x,y)"`） |
| `at-dim:missing-dims` | — | alist/nil | 交互：选线段（空选=全图）打印前 30 条漏标 |
| `at-dim:ai-dim-missing-fix` | `ents tol offset` | ename 列表/nil | 为漏标线段批量补标（复用 `at-dim:straight-scan` / `at-dim:make-dim-for-seg`，auto 模式），跳过锁定层/重复段/弧段，置于 UNDO Begin/End |
| `at-dim:missing-dims-fix` | — | ename 列表/nil | 交互：选线段并输入偏移后批量补标 |
| `at-dim:ai-label-block-lengths` | `ents layer` | TEXT ename 列表/nil | 对含长度属性的块在包围盒中心写长度文字；标签依次查 `长度/L/LENGTH/节点长度/E1/E2`（取首个含数值的值）；`layer` nil=配置 `@dim:label-layer`，空串=当前层 |
| `at-dim:ai-block-length-dims` | `ents` | TEXT ename 列表/nil | `ai-label-block-lengths` 别名（layer=nil） |
| `at-dim:label-block-lengths` | — | TEXT ename 列表/nil | 交互：选块（空选=全图）后输入图层生成长度文字 |

配置：`@dim:audit-tol`（漏标检查端点匹配容差，默认 `1.0e-3`）、
`@dim:label-layer`（块长度文字图层，默认空=当前层）。

判定规则：线段端点与某标注 13/14 重合（含正反方向），或线段整段落在标注
13/14 测量范围内（共线），即视为已覆盖；`at-dim:straight-scan` 跳过锁定图层、
零长度段和弧段，直线段按 1e-4 精度去重。

```lisp
;; 检查并批量补标
(setq cov (at-dim:dim-coverage (ssget '((0 . "LINE"))) nil))
(setq miss (at-dim:ai-missing-dims nil nil))
(setq dims (at-dim:ai-dim-missing-fix nil nil 10))
;; 属性块长度文字
(at-dim:ai-label-block-lengths (ssget '((0 . "INSERT"))) "标注")
```

## 节点长度真实尺寸标注/核对（node-dims.lsp，2026-12-19）

菜单组「标注检查」新增：节点长度标注 / 节点长度核对。
对带长度属性的节点块创建真实 `DIMENSION`（不是文字覆盖），并可与属性值核对。

| 函数 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `at-dim:ai-node-length-dims` | `ents opts` | DIMENSION ename 列表/nil | 为带长度属性的块建真实尺寸；`ents` 为选择集/列表/nil=全图 INSERT；整体 UNDO Begin/End |
| `at-dim:ai-node-dim-audit` | `ents opts` | alist | 核对属性 L 与实际标注（或几何跨度），返回 `(("total" . n) ("missing" . rows) ("mismatch" . rows) ("ok" . n))` |
| `at-dim:node-length-dims` | — | ename 列表/nil | 交互：选块（回车全图）→ 输入偏移 → 建标注 |
| `at-dim:node-dim-audit` | — | alist | 交互：选块（回车全图）→ 打印核对统计与前 10 条明细 |

`opts` 为字符串键 alist（均可省略）：

| 键 | 说明 |
|---|---|
| `"offset"` | 标注偏移（缺省 6 倍字高） |
| `"mode"` | `"auto"`（默认）/ `"linear"` / `"aligned"` |
| `"layer"` | 标注图层（空/nil=当前层） |
| `"use-attr"` | 非 nil 时用属性 L 覆盖标注文字；默认量测真实几何 |
| `"tol"`（核对） | 比较容差，缺省 `@dim:audit-tol`（1e-3） |
| `"fix"`（核对） | 非 nil 时为缺标块自动调用 `ai-node-length-dims` 补标后再核对 |

几何规则：

- 长度属性标签兼容 `L / 长度 / LENGTH / 节点长度`（取首个含数值的值）。
- 端点坐标属性兼容 `E1X/E1Y + E2X/E2Y`、`X1/Y1 + X2/Y2`，以及合并点对属性 `E1/E2`（`"x,y"`）；
  属性坐标按块插入点/旋转/比例变换到 WCS。
- 无端点属性时用 `entity:getbox` 包围盒取水平/竖直较长边作为标注跨度。
- 核对行（rows）每项含 `ename/handle/attr/measured/expected`（`measured/expected` 为数值）；
  `missing` 为无匹配标注（`measured` 取几何跨度），`mismatch` 为标注值与属性不一致。

```lisp
;; 为选中块建真实节点尺寸
(setq dims (at-dim:ai-node-length-dims
             (ssget '((0 . "INSERT")))
             '(("offset" . 10) ("mode" . "auto") ("layer" . "DIM-NODE"))))
;; 核对（tol 用默认，可选 fix 自动补标）
(setq rep (at-dim:ai-node-dim-audit (ssget '((0 . "INSERT"))) '(("fix" . T))))
```

状态：`atlisp-lint` 0 error；未 CAD 实测。

## 标注命令自动换层（dim-layer-auto.lsp，2026-12-25）

执行 `DIMLINEAR`/`DIMALIGNED`/`DIMANGULAR`/`DIMARC`/`DIMRADIUS`/`DIMDIAMETER`/
`DIMORDINATE`/`DIMCENTER`/`DIM`/`QDIM` 时，若已启用自动换层，则临时把 `CLAYER`
切到目标标注层（`@dim:auto-layer` 非空时用它，否则 `当前层+@dim:auto-layer-suffix`，
目标层不存在自动创建），命令结束/取消/失败后恢复命令前的 `CLAYER`。

```lisp
(@dim:auto-layer-enable)              ;; 启用（T）
(@:set-config '@dim:auto-layer "DIM")  ;; 显式目标层（可选）
(@dim:auto-layer-disable)             ;; 关闭
(c:dim-auto-layer-toggle)             ;; 交互命令：切换
```

- 默认关闭；重复 enable 不重复挂反应器；命令名大小写不敏感，兼容 `_./-` 前缀；
  普通命令（如 `LINE`）不切换；命令出错/取消也会在 :vlr-commandEnded /
  :vlr-commandCancelled / :vlr-commandFailed 回调恢复原层。
- 不修改 `at-dim:ai-batch-dim` / `at-dim:batch-dim` 等显式传层入口，`@dim:layer` 保留原用途。
- CAD 实测（2026-12-25，AutoCAD 24.1s，MCP）：`WALL` 层运行 `_.DIMLINEAR` 生成 DIMENSION
  组码 8=`WALL-DIM` 且命令结束后 `CLAYER` 恢复 `WALL`、`WALL-DIM` 自动创建；显式
  `DIM-TEST` 层命中并自动建层；`LINE` 不换层；取消/结束回调切换恢复；重复
  enable/disable 与 toggle 正常；空/含空格中文层名 ensure-layer 正常、空层名返回 nil。


## 炸开尺寸还原（dim-restore.lsp，2027-01-01）

菜单「标注增强」新增「炸开尺寸还原」。把被 `_.EXPLODE` 炸开的线性/对齐标注
（LINE/LWPOLYLINE/SOLID/TRACE/小箭头 INSERT/TEXT/MTEXT，或 `*D...` 匿名块 INSERT）
识别并重组为原生 `DIMENSION`，不新建包、不改动 `dim-reassoc`/`dim-rebuild` 行为。

| 函数 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `at-dim:ai-restore-exploded-dim` | `ents opts` | DIMENSION ename 列表/nil | AI 无交互入口；`ents` 接受选择集/单个 ename/ename 列表；`opts` 为 alist，支持 `("layer" . 图层)`（缺省沿用原图层）、`("keep-text" . T)`（保留原文字显示覆盖写入组码 1） |
| `at-dim:restore-exploded-dim` | — | DIMENSION ename 列表/nil | 交互入口：`ssget` 选择炸开图元 → 调 AI 入口 → 打印恢复/跳过数量（不弹模态框） |

识别逻辑：以 TEXT/MTEXT 数值文字（文字高度为尺度参考）为线索，按图层 + 包围盒
邻近性连通分组；组内取最长 LINE/LWPOLYLINE 段作为尺寸线，找两条近似平行且与尺寸线
相交的尺寸界线，用交点作为测量点 p1/p2、文字插入点为 txtpt；近水平/垂直用
`at-dim:make-rotated-dim`（0 或 π/2），其余用 `at-dim:make-aligned`。
匿名块直接读取块定义内图元（按 INSERT 插入点/旋转/比例变换，不修改块定义），
成功还原后只删除该 INSERT。

范围限制：仅支持水平/垂直/旋转线性标注与对齐标注；角度/半径/直径/坐标标注不在
本期范围，识别不了即跳过计数且不删除任何原图元；创建失败不删除任何原图元。
成功后删除该组已消费散图元，整个流程使用 `at-dim:undo-begin`/`at-dim:undo-end`
一次 UNDO 分组。opts 的 `keep-text` 仅在原文字与实测显示不同（如 `L=100`）时写组码 1，
默认不保留时组码 1 为空、按实测值显示。

### 验证记录（2027-01-01，AutoCAD 24.1s via atlisp-mcp）

```lisp
;; 1) 线性标注：DIM-TEST 层 100 长水平标注 EXPLODE 后还原
(at-dim:ai-restore-exploded-dim ss nil)
;; => 1 个 DIMENSION，组码 42=100.0，组码 8="DIM-TEST"，原 6 个散图元已删除
;; 2) 对齐标注 30°（原文字 "L=100"）
(at-dim:ai-restore-exploded-dim ss '((keep-text . T)))
;; => 1 个 DIMENSION，42=100.0，方向 0.523599(30°)，组码 1="L=100"
(at-dim:ai-restore-exploded-dim ss nil)
;; => 1 个 DIMENSION，42=100.0，组码 1=""（默认按实测显示）
;; 3) 两个相距较远炸开线性标注 + 无关 LINE/TEXT
(at-dim:ai-restore-exploded-dim ss nil)
;; => 2 个 DIMENSION，42=(100.0 100.0)，无关 LINE/TEXT 原 ename 均存活
;; 4) 匿名块 *D3 INSERT
(at-dim:ai-restore-exploded-dim ss nil)
;; => 1 个 DIMENSION，42=100.0，组码 8="DIM-TEST"，原 INSERT 已删除
;; 空选择集 / 普通 LINE+TEXT(100) / 多段碎图元 => nil，实体数量与句柄保持不变
;; 垂直标注 + opts layer: 42=100.0，方向 1.5708，自动创建 DIM-OVR 图层
;; 回归：at-dim:ai-dim-reassoc 对完整 DIMENSION 仍返回 1 并把组码 1 恢复为 "100"
```

静态检查：`cd packages && ./validate-all.sh at-dim --no-audit` 0 error。
