# at-block

> @lisp Block - 图块操作工具包

| 属性 | 值 |
|------|-----|
| 包名 | `at-block` |
| 全名 | @lisp Block |
| 版本 | 1.1.22 |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 分类 | 图块相关 |
| 依赖 | `base` |
| 开源 | 否 |
| 免费 | 是 |
| 语言 | CHS |
| 网址 | http://atlisp.cn |

## 简介

块替换（不支持动态块）、块编号、块视图切换、外部参照管理等图块相关操作工具集。定义好块名和用于编号的属性名，即可从上到下、从左到右自动编号。

## 安装

在 CAD 命令行执行：

```
@I at-block
```

或：

```lisp
(@:package-install "at-block")
```

## 配置项

| 配置键 | 默认值 | 说明 |
|--------|--------|------|
| `@block:block-name` | 块名 | 用于排号的块名称；可填多个，用逗号/分号/空格分隔（如 `车位,车位-无障碍`），多个块名共用一条连续编号 |
| `@block:attribute-name` | 属性名 | 用于排号的块内属性的名称 |
| `@block:attribute-prefix` | `""` | 用于排号的块内属性值前缀 |
| `@block:attribute-suffix` | `""` | 用于排号的块内属性值后缀 |
| `@block:overlay-index` | `0` | 覆盖用于排号的块内属性原值；0=全覆盖；n=替换原内容以-分隔的第n部分 |
| `@block:xref-layer` | `xref-lock` | 用于放置外部参照的图层名 |
| `@block:sort-order` | `xY` | 排序规则；xyXY任意两两组合（两个轴不可重复，如 `xY`/`yX`），y在前表示y坐标优先，大X表示从右到左排序；填 `snake`（或 `S`/`蛇形`）按行蛇形排序；非法值回退默认 `xY` 并提示 |
| `@block:sort-fuzz` | `10,10` | 按位置排序时坐标的容差，逗号分隔不同轴容差 |
| `@block:snake-row-tol` | `1200` | 蛇形排序：同一排的 y 容差（取车位深度的一半左右） |
| `@block:snake-min-row` | `5` | 蛇形排序：一排数量达到该值才参与换向；不足的零星车位（墙边单列等）排在最后 |
| `@block:size` | `1000` | 用于检测块重叠时块的最大尺寸（对角线长度） |
| `@block:overlap-tol` | `0.1` | 重叠检测容差；两块包围盒重叠量小于等于该值视为不重叠（排除并排块边线相接的误判） |
| `@block:lib` | `D:/Design/standard/lib/` | 以块方式管理的图库路径 |

## 菜单

菜单名统一用 `(_ "English")` 定义，按当前 locale 通过 `at-block-chs.lang`（简体）/ `at-block-cht.lang`（繁体）本地化显示；未命中翻译或英文 locale 下显示英文键名。

### Block 菜单

| 菜单项 | 函数 | 说明 |
|--------|------|------|
| Block Config | `@block:config` | 打开块配置对话框 |
| Block Replace | `@block:subst` | 将目标块替换成源块 |
| block auto numbering | `@block:set-number` | 块自动编号 |
| Numbering by route | `@block:numbering-by-route` | 按曲线路线顺序对块递增编号（支持直线/多段线/弧段/圆/样条） |
| Anyblock numbering | `@block:set-any-block-number` | 对任意含指定属性的块编号 |
| Block numbering Config | `@block:setup` | 设置要进行编号的图块和属性 |
| Set as decomposable | `@block:explodable` | 将块设置为可分解 |
| Set as non decomposable | `@block:explode-disable` | 将块设置为不可分解 |
| Change block base point | `@block:menu-change-base` | 修改块基点 |
| Align block base point | `@block:menu-align-base` | 批量对齐块基点 |
| Insert all block | `@block:insert-all` | 将当前 dwg 中所有块按指定点和距离排列插入 |
| Select same block | `@block:select-same` | 选择一个块后选中所有同名块 |
| 统计嵌套块个数 | `@block:count-nested` | 统计指定块名的总参照个数（含嵌套） |
| 块间复制 | `@block:copy-by-blk` | 在块与块之间复制图形 |

### Block2 菜单

| 菜单项 | 函数 | 说明 |
|--------|------|------|
| 块视图切换 | `@block:outline-dialog` | 属性块大纲，快速切换块视图 |
| Positioning overlapping blocks | `@block:overblocks` | 定位相互重叠的同名块 |
| 定位任意重叠块 | `@block:overblocks2` | 定位任意重叠块（尺寸不超过设定值） |
| 一炸到底 | `@block:explode-all` | 将框选区域内所有块全部分解 |
| 写块到库 | `@block:write-file` | 将当前 dwg 中的块导出到库文件夹 |
| 炸剪裁块 | `@block:menu-explode-cliped` | 炸开带剪裁的块 |
| 属性样式刷 | `@block:match-att-style` | 将修改的属性样式刷到其它同名块引用的同名属性上 |
| 多重转普通 | `@block:minsert2insert` | 将多重插入块改为普通块 |
| 保护转块 | `@block:tchpr2insert` | 解除天正保护图块 |
| 分堆建块 | `@block:block-cluster` | 按间隙将选中对象分堆并各自建块 |
| 设置分堆间隙 | `@block:set-clustergap` | 设置分堆建块的间隙值 |
| 按线转块 | `@block:rotate-blk-by-line` | 选择块内一条直线，按该直线水平旋转块 |
| 块转Lisp源码 | `@block:block->lisp` | 选择块参照，导出可重建该块定义的 Lisp 源码 |
| 批量块转Lisp源码 | `@block:blocks->lisp` | 选择一个 dwg 或目录，批量导出其中的块定义为 Lisp 源码 |

### 块参照操作 菜单

| 菜单项 | 函数 | 命令别名 | 说明 |
|--------|------|----------|------|
| 参照归层 | `@block:xref-layer` | — | 将外部参照移至同一图层 |
| 重载选定 | `@block:XFR` | `XFR` | 重载选定外部参照文件 |
| 重载所有 | `@block:CZCZ` | `CZCZ` | 重新加载所有外部参照 |
| 卸载选定 | `@block:XFX` | `XFX` | 卸载选定外部参照文件 |
| 卸载所有 | `@block:XFXA` | `XFXA` | 卸载所有外部参照 |
| 拆离选定 | `@block:XFD` | `XFD` | 拆离选定外部参照文件 |
| 拆离所有 | `@block:XFDA` | `XFDA` | 拆离所有外部参照 |
| 绑定选定 | `@block:XFB` | `XFB` | 绑定选定外部参照文件（支持绑定/插入模式） |
| 绑定所有 | `@block:BDCZ` | `BDCZ` | 绑定所有外部参照（支持绑定/插入模式） |
| 命令提示 | `@block:help-xref-hk` | — | 显示外部参照操作命令列表 |

### 块工具2 菜单（block-extra2.lsp）

| 菜单项 | 函数 | 命令 | 说明 |
|--------|------|------|------|
| 基点加圆 | `@block:base-circle` | `blk-base-circle` | 每个块插入点画圆 |
| 参照显示/隐藏 | `@block:xref-visible` | `blk-xref-vis` | 显示或隐藏全部外部参照 |
| 清空属性值 | `@block:attrib-clear` | `blk-att-clear` | 属性值清空 |
| 查找属性 | `@block:find-attrib` | `blk-att-find` | 标记 + 值包含查找 |
| 属性颜色 | `@block:attrib-color` | `blk-att-color` | 属性颜色号 |
| 属性图层 | `@block:attrib-layer` | `blk-att-layer` | 属性图层 |
| 随机布块 | `@block:random-blocks` | `blk-random` | 包围盒内随机布块 |
| 递进布块 | `@block:step-blocks` | `blk-step` | 沿折线等距 + 比例递增 |
| 区域布块 | `@block:region-blocks` | `blk-region` | 多边形内网格布块 |
| 查找块 | `@block:find-blocks` | `blk-find` | 块名通配查找 |
| 多块连线 | `@block:blocks-connect` | `blk-connect` | 按顺序连接插入点 |
| 同名块连线 | `@block:block-connect-one` | `blk-connect1` | 同名块排序后连线 |
| 块内删除 | `@block:def-delete` | `blk-defdel` | 删除块定义内指定类型 |
| 块内添加 | `@block:def-add` | `blk-defadd` | 图形复制进块定义 |
| 块颜色 | `@block:block-color` | `blk-color` | 块参照颜色号 |
| 块图层 | `@block:block-layer` | `blk-layer` | 块参照图层 |

## 主要功能说明

### 块替换
选择源块后框选目标块，将所有目标块替换为源块（不支持动态块）。

### 块自动编号
1. 先通过 `Block numbering Config` 设置目标块名和属性名
2. 执行编号，程序自动按坐标排序（排序规则和容差可配置，xyXY 排序走纯函数 `@block:sort-by-order` / `block:sort-by-order`，稳定不丢块）
3. 输入起始编号，自动为所有匹配块填写连续编号
4. 支持前缀、后缀、覆盖模式等多种编号格式

> 块名可配置多个（逗号/分号/空格分隔，如 `车位,车位-无障碍`），多个块名在同一次编号中连续排号。

**蛇形排序（`@block:sort-order` = `snake`）**：适合车位、桩位等成排布置的对象。

- 按包围盒中心分行（`snake-row-tol`），第 1 排从左到右，整排（数量 ≥ `snake-min-row`）后换向，形成 S 形；
- 不足 `snake-min-row` 的零星车位（墙边单列等）排在最后：按列从左到右、列内自上而下；
- 比 `xY` 更符合"沿车道一路编下去"的直觉，找位不用来回折返。

**没有属性的块**：编号时若发现同名的块缺少目标属性（如 `ADFHADGHSA` 没有 `CAR-NUMBER`），
会自动跳过并提示（命令行 `princ`，同时写入 `@block:last-hint` 供 AI/脚本读取），
跳过的块不占用号，编号保持连续无空号。这类块只能改用文字编号。

### 按曲线路线编号
选择一条曲线（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE），程序沿曲线方向对相交的块进行递增编号。

- 围栏按曲线等距采样（每 50 图形单位一点），带弧段的多段线、圆弧、圆、样条也按真实路径选块，不会退化成弦漏选。
- 编号顺序按块插入点沿曲线的投影距离排序，距离相同保持原选择顺序。
- `@block:block-name` 可配置多个块名（逗号/分号/空格分隔，如 `车位,车位-无障碍`），多个块名**共用一条连续编号序列**，一次跑完。
- 编号格式与“块自动编号”一致：支持前缀/后缀，`@block:overlay-index` 非 0 时按原属性值的 `-` 分段替换。
- 沿路线未找到块时给出提示，不再弹出模态框、也不会误触发“块编号配置”。

### 块定义转 Lisp 源码

选择块参照后，把块定义里的图元 DXF 数据生成为 `(entmake '(...))` 源码，便于把符号库
打包进 Lisp 程序。支持 LINE/LWPOLYLINE/CIRCLE/ARC/TEXT/MTEXT/INSERT/ATTDEF/HATCH/
SPLINE 等常见图元，嵌套块会按依赖顺序一并生成；不支持的图元会跳过并在结果中列出。

```lisp
;; AI 入口：返回文件路径/块数/跳过类型；outfile 为 nil 时返回源码字符串
(@block:ai-block->lisp "MYBLOCK" "C:/tmp/myblock.lsp")
(@block:ai-block->lisp (car (entsel)) nil)

;; 交互入口：选择块参照并保存
(@block:block->lisp)
```

生成的文件可独立加载，用 `(at-block:embed-block "MYBLOCK")` 重建块定义。注意：目标
图纸需已存在块内使用的图层、线型、文字样式；动态块/剪裁块/复杂标注可能丢失特性。

### 批量块/目录转 Lisp 源码

`source-export.lsp` 面向**符号库封装分发**：把一个 dwg 文件或目录（顶层，不递归子目录）
里的 dwg 逐个临时插入当前图，把模型空间内容导出为同名块定义，再递归导出嵌套块，最后
生成 UTF-8 Lisp 源码。生成的文件不依赖 @lisp 内核，可直接 `(load ...)` 分发。

```lisp
;; AI 入口：dwg 文件、目录或文件列表 → .lsp；outfile 为 nil 时返回源码字符串
(@block:ai-blocks->lisp "C:/lib/doors" "C:/tmp/doors.lsp" nil)
(@block:ai-blocks->lisp "C:/lib/door.dwg" nil "MakeBlock-")

;; 交互入口：选 dwg（取消后输入目录）→ 选输出文件 → 输入函数前缀
(@block:blocks->lisp)
```

生成内容：

| 函数 | 说明 |
|---|---|
| `(MakeBlock-<块名>)` | 重建块定义；已存在则直接返回块名 |
| `(Create-<块名> pt scl rot)` | 先确保块已定义，再在 `pt` 插入一个参照，返回 ename |
| `<前缀>Ensure-Layer lay col ltype` | 内部辅助：目标图缺少图层时按原颜色/线型补建 |

规则：

- 至少支持 LINE/CIRCLE/ARC/LWPOLYLINE/TEXT/MTEXT/SOLID/POINT/INSERT；另外透传
  POLYLINE/VERTEX/SEQEND、ELLIPSE/SPLINE/HATCH/3DFACE/ATTDEF/ATTRIB 等；
- 嵌套块按依赖顺序输出（被依赖块在前），`MakeBlock-父块` 会先补建依赖块；
- 匿名块（`*U…`）、布局/视口、外部参照、DIMENSION 跳过，并在返回值的 `skipped` 中列出；
- 同名块只生成一份（先到先得），重复项在 `duplicates` 中列出；
- `MakeBlock-` 函数前缀可配置（默认 `MakeBlock-`，create 函数固定为 `Create-<块名>`）；
  块名/文件名支持中文，输出 UTF-8；
- 不生成 DCL，也不做 VLX 打包；
- 导出过程会临时插入 dwg，结束后清理临时块定义和临时文件；插入带来的新图层/
  文字样式可能保留在当前图中（不影响导出结果）；
- 建议在**空白图/临时图**中批量导出，避免当前图已有的同名块影响嵌套块解析。

### 嵌套块统计
递归统计指定块名的总参照个数，支持多级嵌套。例如块B内嵌2个A、块C内嵌3个A，可正确计算总数。

### 外部参照管理
支持对选定或所有外部参照进行重载、卸载、拆离、绑定操作，快捷键 `XFR`/`CZCZ`/`XFX`/`XFXA`/`XFD`/`XFDA`/`XFB`/`BDCZ`。

### 写块到库
将当前图纸中的选定块导出为独立 dwg 文件到配置的图库路径。

### 剪裁块操作
- **炸剪裁块**：分解带 XCLIP 的块引用，保留剪裁边界内的图形
- **剪裁图形生成块**：框选范围裁切图形

### 分堆建块
按设定的间隙值将选中对象自动分组，每组创建一个块。

### 多重插入块转普通块
将 MINSERT（多重插入块）转换为普通 INSERT 块引用。

### 天正保护转块
解除天正软件的 TCH_PR 保护块，使其可正常分解（需要以修复形式打开被加密文件）。

### 重叠块定位
按包围盒正面积重叠判定（重叠量需超过 `@block:overlap-tol` 容差），仅边线/角相接的并排块（如车位块边线重合）不算重叠。

## AI 调用

| 函数 | 说明 | 示例 |
|------|------|------|
| `@block:box-overlap?` | 判断两个包围盒是否有超过容差的正面积重叠（并排相接返回 nil） | `(@block:box-overlap? '((0 0 0) (3000 6000 0)) '((3000 0 0) (6000 6000 0)))` => nil |
| `@block:overlap-pairs` | 从 块-包围盒 列表找出所有重叠块对，返回 `((blk1 blk2) ...)` | `(@block:overlap-pairs '((e1 ((0 0 0) (3000 6000 0))) (e2 ((2900 0 0) (5900 6000 0)))) 0.1)` => `((e1 e2))` |
| `@block:ai-block-cluster` | 按间隙将图元分堆并原位建块，返回新建块参照列表；`ss` 可传选择集/图元名/图元名列表/`nil`（当前空间全部） | `(@block:ai-block-cluster (ssget) 1000)` |
| `@block:ai-number-by-route` | 沿曲线按路径顺序给属性块编号，无交互、返回按顺序的块列表；块名可用 `车位,车位-无障碍` 传多个，统一连续编号 | `(@block:ai-number-by-route (car (entsel)) "车位,车位-无障碍" "NUMBER" 1)` |
| `@block:find-on-curve` | 沿曲线按路径顺序查找指定块名的块（不写属性） | `(@block:find-on-curve (car (entsel)) "车位")` |
| `@block:sort-by-snake` | 按行列蛇形排序块（成排的走 S 形，零星车位按列排最后），返回排好的 ename 列表 | `(@block:sort-by-snake blks 1200 5)` |
| `block:sort-by-order` / `@block:sort-by-order` | 按 `xyXY` 排序规则 + fuzz 容差稳定排序块参照或点列表（小写升序/大写降序；坐标相同保持输入顺序、不丢元素）；`block:sort-by-order` 为 lib 候选纯函数 | `(@block:sort-by-order blks "xY" '(10 10))`<br>`(@block:sort-by-order '((30 40) (10 20)) "xy" 0)` => `((10 20) (30 40))` |
| `@block:ai-number-by-snake` | 按蛇形顺序给属性块连续编号（可全图或限定选择集），无交互、返回按编号顺序的块列表；全图时第 4 参数传 `nil`；没有属性的块会被跳过并提示（`princ` + 写入 `@block:last-hint`） | `(@block:ai-number-by-snake "车位" "NUMBER" 1 nil)`<br>`(@block:ai-number-by-snake "车位,车位-无障碍" "NUMBER" 101 ss)` |
| `@block:sort-order-p` | 判断排序规则是否合法（`xyXY` 不重复两轴组合或 `snake`/`S`/`蛇形`） | `(@block:sort-order-p "xY")` => T，`(@block:sort-order-p "xx")` => nil |
| `@block:normalize-sort-order` | 校验排序规则，非法值回退默认 `"xY"` 并 `princ` 提示 | `(@block:normalize-sort-order "xx")` => `"xY"` |
| `@block:set-sort-order` | 交互设置 `@block:sort-order`，用 `initget` 限定合法组合 | `(@block:set-sort-order)` |
| `@block:has-attribute-p` | 判断块是否含指定属性（标签不区分大小写） | `(@block:has-attribute-p blkref "NUMBER")` |
| `@block:missing-attribute-hint` | 对缺少属性的块打印提示并写入 `@block:last-hint`，返回跳过数量 | `(@block:missing-attribute-hint blks "NUMBER")` |
| `@block:ai-block->lisp` | 把块定义生成可重建的 Lisp 源码，支持嵌套块；返回文件路径/块数/跳过类型 | `(@block:ai-block->lisp "MYBLOCK" "C:/tmp/myblock.lsp")` |
| `@block:ai-blocks->lisp` | 批量把 dwg 文件/目录导出为可重建块定义的 Lisp 源码；返回 blocks/count/duplicates/skipped/failed，outfile 为 nil 时返回 source | `(@block:ai-blocks->lisp "C:/lib/doors" "C:/tmp/doors.lsp" nil)` |

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单文件 |
| `at-block.lsp` | 核心功能：配置、块替换、编号、基点操作、分解、嵌套统计等 |
| `sort.lsp` | 排序纯函数 `block:sort-by-order` / `@block:sort-by-order`（xyXY + fuzz，稳定归并，lib 候选） |
| `embed.lsp` | 单块定义转 Lisp 源码（clean-room，支持嵌套块） |
| `source-export.lsp` | dwg 文件/目录批量转 Lisp 源码（临时插入、嵌套块依赖排序、同名去重、UTF-8） |
| `xref.lsp` | 外部参照管理（重载/卸载/拆离/绑定） |
| `insert-all.lsp` | 插入所有块 |
| `numbering-by-route.lsp` | 按曲线路线编号 |
| `copy-to-blk.lsp` | 块间图形复制 |
| `overkill.lsp` | 重叠块检测与定位 |
| `attrib.lsp` | 属性样式刷 |
| `minsert.lsp` | 多重插入块转普通块 |
| `tch-pr.lsp` | 天正保护块转换 |
| `write-file.lsp` | 写块到库 |
| `block-cluster.lsp` | 分堆建块 |
| `explode.lsp` | 剪裁块分解 |
| `clip-to-blk.lsp` | 剪裁图形生成块 |
| `rotate-blk-by-line.lsp` | 按块内直线旋转块 |

| `blk-manage.lsp` | 块管理：重命名/改基点/替换增强/沿路径布块/多块缩放/比例调整/图库统计 |
| `block-text.lsp` | 块内文字：属性字高/字宽/加减，块定义文字批处理 |
| `block-extra2.lsp` | 块工具2：基点圆、参照显隐、属性批处理、随机/递进/区域布块、查找、连线、块定义增删 |
| `xref-tools.lsp` | 翻转与外部参照：批量翻转块/自由翻转实体/参照改相对路径/Xref 转块/批量条件图 |

## iMini 复现命令（新增）

### 块管理（blk-manage.lsp）

| 交互 | AI 入口 | 说明 |
|---|---|---|
| `@block:blk-rename` | `@block:ai-blk-rename old new` | 块定义重命名（所有引用同步更新） |
| `@block:blk-rename-batch` | `@block:ai-blk-rename-pattern pattern new-pattern` | 通配符批量重命名 |
| `@block:blk-insertion` | `@block:ai-blk-insertion blk-name new-basept ref` | 修改块插入基点 |
| `@block:blk-replace` | `@block:ai-blk-replace src dst map-attrs ss` | 块替换增强（属性按名映射） |
| `@block:blk-along-line` | `@block:ai-blk-along-line pline-ent blk-name dist rotate endp` | 沿路径等距布块 |
| `@block:multi-scale` | `@block:ai-multi-scale blks factor` | 多块以各自插入点缩放 |
| `@block:dtbl` | `@block:ai-dtbl blks op factor` | 批量调整线型/块/填充比例（op=ltype/blk/hatch） |
| `@block:block-see` | `@block:ai-block-see out-file top-n` | 图块统计：`(块名 实体数 使用次数 宽 高)` |

### 翻转与外部参照（xref-tools.lsp）

| 交互 | AI 入口 | 说明 |
|---|---|---|
| `@block:block-flipm` | `@block:ai-block-flipm blks axis strategy` | 批量翻转块；strategy=auto 时含文字块改用旋转 180° |
| `@block:block-flips` | `@block:ai-block-flips ents p1 p2 keep-src` | 实体自由翻转，文字保持可读 |
| — | `@block:ai-block-flipm-line blks p1 p2 strategy` | 按任意镜像线批量翻转块 |
| `@block:xref-repath` | `@block:ai-xref-repath xrefs base-dir` | 外部参照改相对路径 |
| `@block:xref2blk` | `@block:ai-xref2blk xref blk-name` | Xref 复制为块 |
| `@block:batch-xref` | `@block:ai-batch-xref filter out-dir prefix` | 按条件批量做 Xref 条件图 |

示例：

```lisp
;; 统计图中所有块（前 5 名）
(@block:ai-block-see nil 5)

;; 把门块沿路径布置，间距 600
(@block:ai-blk-along-line (car (entsel)) "门" 600 T T)

;; 批量翻转（上下方向）
(@block:ai-block-flipm (pickset:to-list (ssget '((0 . "INSERT")))) "x" "auto")
```


## AI 调用：组管理（group.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `@block:ai-group-make` | `ents name` | 建组，重名自动加 `-1/-2` 后缀，返回组名 |
| `@block:ai-group-rename` | `old new` | 组改名 |
| `@block:ai-group-delete` | `name` | 删组（图元保留） |
| `@block:ai-group-list` | — | 返回 `(("组名" . 图元数) ...)` |

```lisp
(@block:ai-group-make (ssget) "门窗")
(@block:ai-group-list)
```

命令 `SLMAKGROUP` / `SL-RENAMGROUP`。

## 一键包围框 / 块名引线（annotate.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@block:ai-bbox` | `ents offset layer` | 每个图元一个包围框，返回矩形表 |
| `@block:ai-name-leader` | `ents offset layer height` | 块名/类型名 + 引线 |
| `@block:bbox` / `C:BBOX` | — | 交互包围框 |
| `@block:name-leader` / `C:BLKLEAD` | — | 交互块名引线 |

配置：`@block:bbox-layer`（BBOX）、`@block:name-leader-layer`（BLOCK-NAME）、文字高度/引线长度。

## 块内文字（block-text.lsp，2026-12-08）

区分两类对象：属性（ATTRIB）属于每个块参照，可按参照单独改；块定义里的
TEXT/ATTDEF 由所有参照共享，改一次全部参照生效。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 属性字高 | `@block:ai-attrib-height blks height` | 设置块参照内属性字高 |
| 属性字宽 | `@block:ai-attrib-width blks factor` | 设置属性宽度因子 |
| 属性加减 | `@block:ai-attrib-addsub blks delta [digits]` | 数字属性值统一加/减，非数字跳过 |
| 块内字高 | `@block:ai-deftext-height names height` | 改块定义内文字字高（全部参照） |
| 块内字宽 | `@block:ai-deftext-width names factor` | 改块定义内 TEXT/ATTDEF 宽度因子 |
| 块内加减 | `@block:ai-deftext-addsub names delta [digits]` | 改块定义内数字文字（全部参照） |
| — | `@block:ai-attrib-list blks` | 查看属性：`(ename 标记 值 字高 字宽)` |

```lisp
(@block:ai-attrib-height (ssget '((0 . "INSERT"))) 2.5)
(@block:ai-attrib-addsub (ssget '((0 . "INSERT"))) 1 nil)
(@block:ai-deftext-height (list "图框") 3.0)
(@block:ai-attrib-list (ssget '((0 . "INSERT"))))
```

块名会展开为图中全部同名参照；`digits` 为 nil 时沿用原值的小数位数。

## 块工具2（block-extra2.lsp，2026-12-08）

16 个 `@block:ai-*` 无交互入口 + 对应交互命令，参数全走形参、失败返回 `nil`、
提示只用 `princ`（不弹模态框，便于 agent 通过 MCP 调用）。`blks` 参数统一接受
块参照 ename / ename 表 / 选择集 / 块名（块名展开为图中全部同名参照）。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| `blk-base-circle` | `@block:ai-base-circle blks radius layer` | 每个块参照插入点画圆 |
| `blk-xref-vis` | `@block:ai-xref-visible on` | 显示(non-nil)/隐藏(nil)全部外部参照 |
| `blk-att-clear` | `@block:ai-attrib-clear blks` | 属性值（组码 1）清成 `""` |
| `blk-att-find` | `@block:ai-find-attrib tag value [blks]` | 标记相等 + 值包含匹配；blks 为 nil 扫全图 |
| `blk-att-color` | `@block:ai-attrib-color blks color` | 属性颜色（组码 62，0=随块，256=随层） |
| `blk-att-layer` | `@block:ai-attrib-layer blks layer` | 属性图层（组码 8，不存在则新建） |
| `blk-random` | `@block:ai-random-blocks name pts count min-dist layer` | 多边形包围盒内随机插入，每块最多试 200 次 |
| `blk-step` | `@block:ai-step-blocks name pts step [scale-step] [layer]` | 沿折线等距插入，比例 `1+k*scale-step` 递增 |
| `blk-region` | `@block:ai-region-blocks name pts spacing layer` | 多边形内按网格插入（射线法判内） |
| `blk-find` | `@block:ai-find-blocks pattern` | 块名通配（`*` `?`，大小写不敏感）查找 |
| `blk-connect` | `@block:ai-blocks-connect blks layer` | 按传入顺序连接插入点 |
| `blk-connect1` | `@block:ai-block-connect-one blks layer` | 同名块按插入点（先 X 后 Y）排序后连线 |
| `blk-defdel` | `@block:ai-def-delete names types` | 删除块定义内指定类型（如 `("TEXT" "LINE")`），返回删除数 |
| `blk-defadd` | `@block:ai-def-add names ents [layer]` | 把图元复制进块定义（坐标按块基点相对，原图元保留） |
| `blk-color` | `@block:ai-block-color blks color` | 块参照颜色（组码 62） |
| `blk-layer` | `@block:ai-block-layer blks layer` | 块参照图层（组码 8） |

示例：

```lisp
;; 每个块插入点加 R=50 的圆，圆放 BLK-BASE 层
(@block:ai-base-circle (ssget '((0 . "INSERT"))) 50 "BLK-BASE")

;; 隐藏全部外部参照
(@block:ai-xref-visible nil)

;; 清空、查找、改色
(@block:ai-attrib-clear (ssget '((0 . "INSERT"))))
(@block:ai-find-attrib "NUMBER" "10" nil)
(@block:ai-attrib-color (ssget '((0 . "INSERT"))) 1)

;; 在闭合多段线包围盒内随机放 20 棵树，间距尽量 ≥2000
(@block:ai-random-blocks "树" (mapcar 'cdr (vl-remove-if-not
  '(lambda (x) (= 10 (car x))) (entget (car (entsel))))) 20 2000 "TREE")

;; 沿路径每 3000 一块，逐块放大 5%
(@block:ai-step-blocks "路灯" pts 3000 0.05 "LIGHT")

;; 多边形内 600 网格铺地砖
(@block:ai-region-blocks "地砖" pts 600 "TILE")

;; 查找并连线
(@block:ai-find-blocks "门*")
(@block:ai-block-connect-one (ssget '((0 . "INSERT"))) "CONNECT")

;; 块定义内删除文字，再把选中图形复制进去
(@block:ai-def-delete "图框" '("TEXT" "LINE"))
(@block:ai-def-add "图框" (ssget) "0")
```

设计要点：

- **区域判内**：CAD 的 `(ssget "_WP" (list pt))` 单点窗口会退化成“点选”，
  只能命中边界图元，无法判定点是否在多边形内，因此 `ai-region-blocks` 用射线法
  `@block:x2-in-poly` 按几何判内（边界点结果不定）。
- **通配匹配**：`@block:x2-glob` 自己实现 `*`/`?`（`strcase` + 递归），不依赖
  `wcmatch` 在各 CAD 上不一致的参数形式。
- **随机数**：`@block:x2-rnd` 用 16 位 LCG，种子取 `(getvar "DATE")`，避免依赖
  各 CAD 不一定有的随机函数。
- **块内添加**：先把源图元按 DXF 复制到当前空间（去掉 `-1/5/66/330/360/67/410/102`
  等宿主组码、按 `-块基点` 平移），再用 `vla-CopyObjects` 收进块记录，最后删除临时
  图元；`A` 参数为图层时临时图元与最终副本都改到该层。
- **连线顺序**：`ai-blocks-connect` 用传入 ename 表的顺序；传块名时展开顺序为
  `ssget "_X"` 的图元顺序，不保证是拾取顺序。

未 CAD 实测说明：本文件仅为静态校验（`atlisp-lint` 0 error、`validate-all.sh at-block`
PASSED），`vla-delete` 块定义内图元、`vla-CopyObjects` 入块记录、外部参照 `IsXRef`
属性在 ZWCAD/GStarCAD 的兼容性以实测为准。

## AI 调用：属性递增 / 改值 / 沿路径插块（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@block:ai-attrib-increment` | `blks tag start step` | 按块顺序把匹配标记写成 start、start+step… |
| `@block:ai-attrib-set-value` | `blks tag value` | 按标记批量改属性值（tag 空=全部） |
| `@block:ai-number-along-path` | `curve name spacing start tag layer` | 沿曲线每 spacing 插入块并写序号 |

```lisp
(@block:ai-attrib-increment (ssget '((0 . "INSERT"))) "NO" 1 1)
(@block:ai-attrib-set-value (ssget '((0 . "INSERT"))) "图号" "JS-01")
(@block:ai-number-along-path (car (entsel)) "编号块" 1000 1 "NO" nil)
```

## AI 调用：导出块 / 重定义块（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@block:ai-export-block` | `names dir` | 临时插入块参照 + VLA WBlock 导出 DWG（不弹窗） |
| `@block:ai-redefine` | `name ents clear` | 用图元重定义块（clear=T 清空旧定义），块参照自动更新 |

```lisp
(@block:ai-export-block (list "图框") "C:/blocks")
(@block:ai-redefine "图框" (pickset:to-list (ssget)) T)
```
