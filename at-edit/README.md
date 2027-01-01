# @lisp全能编辑（at-edit）

全能编辑工具：缩放/移动/复制/镜像增强、动态偏移、全能修剪、打断、多段线编辑、布尔运算、轮廓提取、遮罩等，复现 iMini 编辑类命令。

## 安装

CAD 命令行：`@I at-edit` 或 `(@:package-install "at-edit")`。

依赖 `base`（自动安装）。

## 菜单

加载后屏幕菜单「迷你编辑」中包含全部命令。

## 命令

### 变换与修剪

| 命令 | 说明 |
|---|---|
| `at-edit:exscale` | 全能缩放（文字高度同步缩放） |
| `at-edit:exmove` | 移动增强（支持块内实体） |
| `at-edit:excopy` | 复制增强（支持块内实体、多次复制） |
| `at-edit:exmirror` | 镜像增强（保留原件可选） |
| `at-edit:four-param` / `C:4PARAM` | 四参数坐标转换（转点/选中集/全图） |
| `at-edit:trans-reg` / `C:TRANSREG` | 四边形变形（源四边形 4 角点 → 目标四边形 4 角点，射影变换） |
| `at-edit:exerase` | 删除增强（支持块内实体） |
| `at-edit:mstretch` | 多窗口拉伸 |
| `at-edit:rotate-center` | 批量中心旋转（绕各自形心） |
| `at-edit:dy-offset` | 单选动态偏移 |
| `at-edit:partial-offset` | 多段线局部偏移（点选一段沿法向平移） |
| `at-edit:multi-offset` | 多选多重偏移（多个距离批量） |
| `at-edit:extrim` | 全能修剪（多边界） |
| `at-edit:clip-window` | 框选矩形裁剪（保留框内/框外，文字块填充不炸开） |
| `at-edit:break-inter` | 交点断开 |
| `at-edit:break-inter-trim` | 交点断开并删框内（全部交点打断 + 闭合围框裁剪，支持直线/弧线混合） |
| `at-edit:break-at` | 连续点打断 |
| `at-edit:extend2point` | 延长或修剪到两点连线 |
| `at-edit:fix-line` | 框选修补单线（删短线、连断线） |
| `at-edit:zoom-detail` | 局部放大（详图：复制+放大+边界/引线/标注） |

### 多段线、转换与块

| 命令 | 说明 |
|---|---|
| `at-edit:pljoin` | 连接多段线（按容差串接线/弧） |
| `at-edit:pwidth` | 多段线宽度批量修改 |
| `at-edit:polyout` / `C:MPOLYOUT` | 带宽度多段线变线框（展开宽度轮廓） |
| `at-edit:add-vertex` | 边上增加顶点 |
| `at-edit:delete-vertex` | 删除顶点 |
| `at-edit:lw-arc` | 线弧转换（弧变直 / 直变弧） |
| `at-edit:pline-batch` | 多段线批处理（连接/闭合/反转/清理/圆角） |
| `at-edit:curve2pline` | 曲线转多段线（样条/椭圆/弧/圆） |
| `at-edit:region2pline` | 面域转多段线 |
| `at-edit:circle2donut` | 圆变圆环 |
| `at-edit:donut2circle` | 圆环转圆 |
| `at-edit:pline-bool` | 多段线/填充布尔运算（并/差/交） |
| `at-edit:boundary` | 智能外轮廓 |
| `at-edit:quick-block` | 快速作块 |
| `at-edit:explode-block` | 全能炸块（递归嵌套） |
| `at-edit:wipeout` | 由边界生成遮罩 |
| `at-edit:block-wipeout` / `C:BLOCKWIPEOUT` | 给图块添加遮罩（块内闭合边界生成遮罩） |
| `at-edit:erase-wipeout` | 删除遮罩 |
| `at-edit:wipeout-frame` / `C:WIPEOUTFRAME` | 遮罩外框开关（切换 WIPEOUTFRAME） |

## AI 调用

所有 `ai-` 入口无交互、不弹窗，成功返回 ename 或列表，失败返回 `nil`。
`ents` 为 ename 列表或选择集；`pt` / `p1` / `p2` 为三维点表。

### 变换与修剪

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-exscale` | ents basept factor [scale-text] | 缩放，scale-text 缺省 T 同步缩放文字高度 |
| `at-edit:ai-exmove` | ents p1 p2 | 按向量 p1→p2 移动 |
| `at-edit:ai-excopy` | ents p1 p2 [n] | 复制，n 缺省 1 |
| `at-edit:ai-exmirror` | ents mp1 mp2 [copy] | 镜像，copy 缺省 T 保留原件 |
| `at-edit:ai-four-param` | ents src dst [mode] | 四参数转换；mode=`POINT`/`SELECT`/`ALL`，返回点或 `(处理数 跳过数)` |
| `at-edit:ai-trans-reg` | ents src dst [copy] | 四边形变形：src/dst 为四角点表（或 4 顶点多段线图元名），copy 非 nil 保留源件 |
| `at-edit:ai-exerase` | ents | 删除（含块内实体） |
| `at-edit:ai-mstretch` | ents windows disp | windows 为 `((p1 p2) ...)` 窗口对角点 |
| `at-edit:ai-rotate-center` | ents ang | 绕各实体形心旋转，角度制 |
| `at-edit:ai-dy-offset` | ent dirpt dist [side] | 向 dirpt 方向偏移 dist |
| `at-edit:ai-partial-offset` | ent pt dist [side] | 多段线点选子段局部偏移；side=1 左侧/-1 右侧，缺省按 dist 符号 |
| `at-edit:ai-multi-offset` | ents dists [side] | dists 为距离列表 |
| `at-edit:ai-extrim` | targets boundaries [extend] | 修剪目标到边界 |
| `at-edit:ai-clip-window` | ents pt1 pt2 keep-inside | 矩形框裁剪，保留框内/框外 |
| `at-edit:ai-break-inter` | ents | 实体两两在交点断开 |
| `at-edit:ai-break-inter-trim` | ents fence [opts] | 全部交点（含围框交点）打断并按闭合围框删除框内片段；fence 为闭合多段线/圆或 `(p1 p2)`，opts 缺省保留框外，`("keep" . "inside")` 保留框内 |
| `at-edit:ai-break-at` | ent pts | 沿实体在点列表处打断 |
| `at-edit:ai-extend2point` | p1 p2 targets | 以两点连线为界延长/修剪 |
| `at-edit:ai-fix-line` | corner1 corner2 [minlen] [tol] | 框内删短线并串接 |
| `at-edit:ai-zoom-detail` | p1 p2 factor insert-pt [shape] [layer] [label] [mode] | 局部放大（详图），见下方说明 |
| `at-edit:ai-scale-xy` | ents basept sx sy | X/Y 非等比缩放（块/线/多段线/点/文字等） |
| `at-edit:ai-rect-angled` | p1 p2 ang [layer] | 按参考角度生成斜矩形 |
| `at-edit:ai-rect-3pt` | p1 p2 width [layer] | 三点自由矩形，width 为带符号垂直宽度 |
| `at-edit:ai-rectang` | p1 p2 p3 chamfer fillet [layer] | 全能矩形（三点定宽），支持倒角/圆角 |

### 多段线、转换与块

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-pljoin` | ents [tol] [del] | 连接首尾相接的线弧为多段线 |
| `at-edit:ai-pwidth` | ents width [head-tail] | head-tail 为 `(头宽 尾宽)` |
| `at-edit:ai-polyout` | ents [del] [layer] | 带宽度多段线展开为闭合线框（开放 1 条、闭合 2 条），del 非 nil 删除原件 |
| `at-edit:ai-add-vertex` | ent pt | 在最接近 pt 的边上插入顶点 |
| `at-edit:ai-divide-vertex` | ent n make-3d | 每条子段等分插点（保凸度/变宽），可生成 3D 多段线 |
| `at-edit:divide-vertex` | 无 | 等分插点交互入口 |
| `at-edit:ai-delete-vertex` | ent pt [idx] | 删除顶点（pt 或 0 基索引） |
| `at-edit:ai-lw-arc` | ent mode | mode = `a2l` 弧变直 / `l2a` 直变弧 |
| `at-edit:ai-pline-batch` | ents op [arg] | op = join/close/reverse/clean/fillet |
| `at-edit:ai-curve2pline` | ents [tol] [del] | 曲线转多段线，tol 为弦高 |
| `at-edit:ai-region2pline` | ents [tol] | 面域转多段线 |
| `at-edit:ai-circle2donut` | ents width [del] | 圆变圆环 |
| `at-edit:ai-donut2circle` | ents [del] | 圆环转两个同心圆 |
| `at-edit:ai-pline-bool` | ents mode [del] | mode = union/subtract/intersect |
| `at-edit:ai-boundary` | ents [pt] [layer] | 由实体围合生成外轮廓 |
| `at-edit:ai-quick-block` | ents name basept [del-src] | 快速作块 |
| `at-edit:ai-explode-block` | ents [depth] | 递归炸块，depth 缺省 10 |
| `at-edit:ai-wipeout` | ent [del] | 封闭边界生成遮罩 |
| `at-edit:ai-block-wipeout` | blocks [del] | 给图块添加遮罩：`blocks` 为块名/INSERT/选择集/列表，按块定义内闭合边界生成遮罩并写入块定义，`del` 非 nil 删除原边界；返回新遮罩列表 |
| `at-edit:ai-erase-wipeout` | [ents] | 省略则删除全部遮罩 |
| `at-edit:ai-wipeout-frame` | [state] | 查询/设置 WIPEOUTFRAME：nil 查询，0 关，1 显示并打印，2 仅显示，T/`"ON"`/`"OFF"`/`"TOGGLE"` 切换 |

### 局部放大（详图）

`at-edit:ai-zoom-detail p1 p2 factor insert-pt [shape] [layer] [label] [mode]`

框选源区域（窗口两角 `p1`/`p2`），复制窗内图元，按 `factor` 放大并平移到
`insert-pt` 中心，同时绘制边界、引线和比例标注。

- `factor` 放大倍数，必须 `>0`，缺省 `2.0`
- `shape` 边界形式：`"circle"`（缺省，半径 = 窗口对角线 × factor / 2）或
  `"rect"`（按窗口宽高比放大的矩形）；边界以 `insert-pt` 为中心，包住放大后的
  复制图元；引线从源窗口距 `insert-pt` 最近的角点画到边界
- `layer` 可选图层名，不存在时自动创建，复制的图元、边界、引线、标注都放到该层
- `label` 可选标注文字，缺省 `"1:<factor>"`
- `mode` 选择模式：`"W"` 完全在窗内（缺省）/ `"C"` 与窗交叉

支持复制的图元：LINE / POINT / SOLID / 3DFACE / CIRCLE / ARC / TEXT / MTEXT /
LWPOLYLINE / POLYLINE / INSERT / ELLIPSE / SPLINE；其余类型（HATCH、DIMENSION、
光栅等）跳过并计入 `skipped`。

返回 `(("copies" . 新图元列表) ("boundary" . 边界) ("leader" . 引线)
("label" . 标注) ("skipped" . 跳过个数) ("factor" . 倍数) ("center" . 详图中心))`
或 `nil`。

```lisp
;; 窗口 (0,0)-(20,20)，放大 2 倍，详图中心 (100,0)
(at-edit:ai-zoom-detail '(0 0) '(20 20) 2.0 '(100 0))

;; 矩形边界 + 指定图层 + 自定义标注
(at-edit:ai-zoom-detail '(0 0) '(20 20) 2.0 '(100 0) "rect" "DETAIL" "详图A")
```

示例：

```lisp
;; 选中直线连成多段线
(at-edit:ai-pljoin (ssnamex->ents (ssget)) 1e-6 T)

;; 两个点画外轮廓
(at-edit:ai-boundary (list (car (entsel))) '(0 0 0) "轮廓")

;; 把选中曲线转成多段线
(at-edit:ai-curve2pline (list (car (entsel))) 1.0 T)
```

## 说明

- 修剪/布尔等操作依赖 `vla-IntersectWith` 与 `BOUNDARY`，仅支持二维平面实体（直线、弧、圆、多段线、面域、填充）。
- 遮罩（WIPEOUT）在不支持该命令的 CAD 上返回 `nil` 并提示。
- 局部放大（`zoom-detail`）的复制用纯 DXF 几何变换 + `entmakex` 实现（不依赖
  VLA 缩放、不使用 `command`），MCP/agent 可直接调用；不支持的图元类型跳过并
  计入 `skipped`，不会中断。
- 本包复现 iMini「全能编辑」类命令，未实现项见 `PLAN.md`。

## 制图辅助（draft.lsp，复现 SLdesign）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| `PXX` | `at-edit:ai-parallel-line p1 p2 num gap side layer` | 以两点连线为基准画 N 条平行线 |
| `DIVLIN` | `at-edit:ai-divide-line p1 p2 num tick layer` | 画线并等分，可带垂直刻度 |
| `AYPER` | `at-edit:ai-perp-curve ent pt layer` | 从点向曲线作垂线，返回 `(垂线 垂足)` |
| `2PARC` | `at-edit:ai-arc-3pt p1 p2 p3 layer` | 过三点的圆弧 |
| `M2P` | `at-edit:ai-move-to-mid ents p1 p2 base` | 移动到两点中点 |
| `C2P` | `at-edit:ai-copy-to-mid ents p1 p2 base` | 复制到两点中点 |
| `MOVEBY` | `at-edit:ai-move-by ents ang dist` | 定距移动 |
| `COPYBY` | `at-edit:ai-copy-by ents ang dist` | 定距复制 |
| `SLJF` | `at-edit:ai-join ents fuzz` | 首尾相接的线/弧连成多段线 |
| `ZZZ0` | `at-edit:ai-z0 ents` / `ai-z0-all` | Z 坐标归零（含多段线标高/顶点、递归块定义与嵌套块、ATTRIB/ATTDEF 属性文字），传 `"ALL"` 处理全图 |
| `KUA00` / `GJK` | `at-edit:ai-thin-rect p1 p2 width layer` | 带宽度的细线矩形（默认 0.45mm×比例） |

```lisp
(at-edit:ai-parallel-line '(0 0) '(1000 0) 3 500 1 nil)
(at-edit:ai-divide-line '(0 0) '(4000 0) 4 100 nil)
(at-edit:ai-move-to-mid (ssget) '(0 0) '(1000 1000) nil)
(at-edit:ai-join (ssget) 0.01)
(at-edit:ai-z0 "ALL")
(at-edit:ai-thin-rect '(0 0) '(1000 600) nil nil)
```


## 两端延伸（extend-both.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-extend-both` | `ents dist` | 直线/圆弧/开放多段线两端各延伸 dist，返回处理个数 |

```lisp
(at-edit:ai-extend-both (ssget) 100)
```

命令 `SL-EXTEND`。

## 多段线满铺 / 局部变虚 / 挖路（pline.lsp，2026-11-17）

| 命令 / 函数 | 作用 |
|---|---|
| `at-edit:ai-pline-solid` / `PLSOLID` | 闭合曲线内部做 SOLID 满铺（关联填充） |
| `at-edit:ai-pline-partial-ltype` / `PLVDASH` | 多段线两点之间的部分改为指定线型（局部变虚） |
| `at-edit:ai-pline-excavate` | 封闭多段线挖路（外轮廓减内轮廓，内部走布尔相减） |

```lisp
(at-edit:ai-pline-solid (list pl) nil nil)
(at-edit:ai-pline-partial-ltype pl '(50 0) '(200 0) "DASHED")
(at-edit:ai-pline-excavate outer (ssget))
```

## 四参数坐标转换（four-param.lsp，2026-11-28）

由两对（或更多）公共点解算 `dst = T + m·R(θ)·src`，支持转点、选中集、全图。

```lisp
;; 解算参数（m θ dx dy）
(setq params (geometry:four-param-solve
               '((0 0) (100 0)) '((1000 2000) (1000 2100))))
;; 只转一个点
(geometry:four-param-apply params '(10 0))      ;; => (1000 2010.0 0.0)
;; 转选中集（跳过锁定图层/VIEWPORT/外参块）
(at-edit:ai-four-param (pickset:to-list (ssget)) src dst "SELECT")
;; 全图
(at-edit:ai-four-param nil src dst "ALL")
```

- 逆变换：`geometry:four-param-inverse`；残差：`geometry:four-param-residual`。
- 4×4 矩阵：`geometry:four-param-matrix`（与 `matrix:translation` 布局一致）。
- 限制：标注/文字只做 `TransformBy`，不保证标注测量值自动重算；块参照整体变换一次，不展开块内图元。

## 一键转正 / 复制到当前图层（edit-ext.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-upright` | `ents mode base` | 旋到最近水平/垂直；文字只改旋转角 |
| `at-edit:upright` / `C:UPRIGHT` | — | 交互选择图元与方向 |
| `at-edit:ai-copy-to-clayer` | `ents layer` | 复制图元到指定层，返回新图元表 |
| `at-edit:copy-to-clayer` / `C:COPY2CLAYER` | — | 复制到当前图层 |

`mode`=`auto`（最近 0/90/180/270）/`horizontal`/`vertical`。

## 多段线局部倒圆角（pline.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-fillet-vertex` | `ent rad pts tol` | 只对 pts 命中的顶点倒圆角，返回图元 |
| `at-edit:fillet-vertex` / `C:FILLETVERT` | — | 选多段线 → 点转角（回车结束）→ 半径 |
| `at-edit:pl-pick-vertex` | `ent pt tol` | 点选位置解析到最近顶点索引（0 起） |
| `at-edit:pl-fillet-verts` | `ent rad idxs` | 只对 idxs 指定顶点倒圆角 |

- 只处理相邻两段均为直段（bulge=0）的转角；带弧段/变宽段的顶点自动跳过。
- 圆角放不下（短边）时该顶点跳过，其它选中顶点仍处理；一次 U 可回退。
- 旧 `at-edit:pl-fillet`（全段倒角）行为不变。

## 参数化阵列 / 镜像移动 / 相同刷 / 粘贴成块 / 比例圆（array-ext.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-array-param` | `ents rows cols dx dy` | 行列阵列复制，不含原图元 |
| `at-edit:ai-mirror-move` | `ents mp1 mp2 base to` | 镜像并平移定位 |
| `at-edit:ai-match-props` | `src ents props` | 特性刷；props 可含 height/rotation/width |
| `at-edit:ai-paste-block` | `ents pt name` | 图元转块并插入（保留原图元） |
| `at-edit:ai-scaled-circle` | `pt r layer` | 半径按 `@::draw-scale` 放大 |
| `C:ARRAYPARAM` / `C:MIRRORMOVE` / `C:MATCHPROPS` / `C:PASTEBLOCK` / `C:SCALEDCIRCLE` | — | 交互入口 |

比例圆用于“打印半径 → 图面半径”；比例取不到时按 1。

## 智能绘线（smart-line.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-smart-line` | `p1 ang len curved layer` | 按角度/长度画直线或曲线段 |
| `at-edit:smart-line` / `C:SMARTLINE` | — | 交互输入起点/角度/长度/类型 |

## 贱人工具箱几何补缺（edit-extra.lsp，2026-12-08）

菜单「编辑扩展」44 项；每个能力都有 `at-edit:ai-*` 无交互入口。

| 类别 | AI 入口 |
|---|---|
| 矩形/形状 | `ai-inset-rect` `ai-double-rect` `ai-rect-diagonals` `ai-triangle` `ai-star` `ai-centered-rect` `ai-two-point-circle` |
| 线/圆转换 | `ai-line-to-rect` `ai-line-to-circle` `ai-rect-to-circle` `ai-circle-to-polygon` `ai-circle-to-arc` `ai-arc-to-circle` `ai-arc-to-sector` `ai-pl-to-spline` |
| 中心/切线 | `ai-centerline` `ai-midline` `ai-cross` `ai-tangents` `ai-circumcircle` `ai-concentric` |
| 多段线 | `ai-pl-reverse` `ai-extrude-vertex` `ai-distort-line` `ai-vertex-circles` |
| 双线/边界 | `ai-width-line` `ai-doubleline-divide` `ai-double-line-trim` `ai-boundary-grid` `ai-sharp-corners` `ai-chamfer-corner` `ai-frame-trim` `ai-circle-clean` |
| 符号/花样 | `ai-angle-line` `ai-arc-corner` `ai-pattern-line` `ai-line-with-circles` `ai-callout` `ai-solid-circle` `ai-mline` |
| 复制 | `ai-trace-copy` `ai-direction-copy` `ai-angle-copy` `ai-inter-copy` `ai-self-break` `ai-copy-along-curve` |
| 系统/视图 | `ai-osnap` `ai-draw-angle` `ai-view-twist` `ai-start-point` |

```lisp
(at-edit:ai-inset-rect (car (entsel)) 5.0 nil)
(at-edit:ai-circle-to-polygon (car (entsel)) 6 nil)
(at-edit:ai-pl-reverse (car (entsel)))
(at-edit:ai-direction-copy (car (entsel)) '(10 0) 5 nil)
(at-edit:ai-callout '(0 0) 60 20 "说明" nil)
```

说明：`双线修剪/直线变形/描图/花样线` 仍为简化版；`圆内清理` 已支持直线与
LWPOLYLINE 逐段裁剪，`双框内剪` 已按内框矩形裁剪直线/多段线（框外保留）。
其余简化项参数与几何
已在 docstring 写明；`多线` 生成双线替代 MLINE。

## AI 调用：相同连线（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `at-edit:ai-connect-same` | `e1 e2 layer` | 两条折线对应顶点一一连线（点数不同取较小值） |

```lisp
(at-edit:ai-connect-same (car (entsel)) (car (entsel)) nil)
```

## AI 调用：沿曲线等距复制（2026-12-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-copy-along-curve` | `obj curve count spacing layer align` | 沿路径曲线按弧长等距复制源图元；`spacing` 优先于 `count`，`align` 非 nil 按切线旋转 |
| `at-edit:copy-along-curve` / `C:COPYALONGCURVE` | — | 交互入口：选对象 → 选路径曲线 → 间距（或回车改份数）→ 是否切线对齐 |

- 路径支持 LINE/ARC/CIRCLE/ELLIPSE/SPLINE/LWPOLYLINE/POLYLINE/HELIX。
- `count` 模式按整条路径等分，副本位于 `len/count .. len`；`spacing` 模式自路径起点
  每 `spacing` 复制一份，直到不超过路径长度。
- 源图元组以第一个图元的 10 组码为定位基点，整组平移；`align` 时以源图元方向为基准旋转。

```lisp
(at-edit:ai-copy-along-curve (car (entsel)) (car (entsel)) nil 100.0 nil T)
(at-edit:ai-copy-along-curve (ssget) (car (entsel)) 5 nil nil nil)
```

## AI 调用：旋转视图（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `at-edit:ai-view-twist` | `ang` | 用 UCS Z + PLAN 设置视图 twist（弧度），返回 VIEWTWIST |

```lisp
(at-edit:ai-view-twist 0.7854)   ; 旋转 45°
```

## 图元前后置（edit-extra.lsp，2026-12-28）

| 函数/命令 | 参数 | 说明 |
|------|------|------|
| `at-edit:ai-draworder` | `ents mode ref-ent` | `mode`=`front` 置顶 / `back` 置底 / `above` 置于参考图元之上 / `below` 置于参考图元之下；`above`/`below` 传参考图元 ename，`front`/`back` 第三参传 `nil`；返回处理数量，失败返回 `nil` |
| `at-edit:draworder` / `C:ZCDO` | — | 交互选择图元、模式与参考对象，执行后在命令行打印当前状态 |

菜单「编辑扩展5」→「前后置」。

- 使用 `AcDbSortentsTable` 的 `MoveToTop` / `MoveToBottom` / `MoveAbove` / `MoveBelow`，不调用
  `DRAWORDER` 命令，避免 ZWCAD 下该命令等待输入导致卡死。
- 参考图元无效、选区为空、选中集包含参考图元或图元不在同一空间/块时提示并返回 `nil`，不修改图形。
- 注意：AutoLISP 不支持省略形参，`front`/`back` 直接调用时第三个参数必须显式传 `nil`。

```lisp
(at-edit:ai-draworder (list a) "front" nil)
(at-edit:ai-draworder (list a) "above" b)   ; 命令行提示「已置于对象 B 之上」
(at-edit:ai-draworder (list a) "below" b)   ; 命令行提示「已置于对象 B 之下」
```

## 多段线局部偏移（pline.lsp，2026-12-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-partial-offset` | `ent pt dist side` | 点选多段线子段并沿该段法向平移局部段两端点；返回图元名 |
| `at-edit:partial-offset` | — | 交互入口：选多段线并点取线段 → 指定偏移方向 → 偏移距离 |

- `pt` 用于命中最近的子段（直线/圆弧段均可）；`dist` 非 0；`side` 为 `1`
  （段方向左侧）或 `-1`（右侧），省略时按 `dist` 的正负号。
- 只移动该段两个端点，相邻段随之连接；保留凸度、宽度、闭合状态与图层不变。

```lisp
(at-edit:ai-partial-offset (car (entsel)) '(5 0) 2.0 1)
```


## 带宽度多段线变线框（mini_mpolyout，edit-extra.lsp）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-polyout` | `ents del layer` | 把带全局宽度或逐段变宽的 LWPOLYLINE/POLYLINE 展开为闭合线框多段线；`del` 非 nil 删除源多段线，`layer` 为 nil 沿用源图层；返回新线框图元列表 |
| `at-edit:polyout` / `C:MPOLYOUT` | — | 交互入口：选择带宽多段线 → 是否删除原件（默认是）→ 生成线框 |

- 开放多段线生成 1 条闭合轮廓（左右偏移 + 端头封口），闭合多段线生成内外 2 条闭合环。
- 直线段斜接；等宽弧段保留真实圆弧凸度；变宽直线按首尾宽度线性偏移；变宽弧段分段近似。
- 无宽度的多段线自动跳过；弧段内偏半径小于半宽时跳过并提示。

```lisp
(at-edit:ai-polyout (ssget '((0 . "LWPOLYLINE"))) T nil)
```


## 合并重线 / 合并图层字样线型（mini_line_union / mini_multimerge，merge.lsp）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-line-union` | `ents tol policy` | 合并共线且重叠/相接的 LINE，并清理 LWPOLYLINE/POLYLINE 冗余共线顶点；`ents` 为 nil 时处理全图；`tol` 缺省 0.001；`policy`=`same`（默认，同层同色同线型）/`first`（保留最左首条属性）/`longest`（保留最长线段属性）；返回 alist `(("merged" . n) ("verts" . n) ("polylines" . n) ("deleted" . n))` |
| `at-edit:line-union` / `C:LINEUNION` | — | 交互入口：选择线段/多段线（回车=全图忽略属性差异）→ 选择属性保留策略 |
| `at-edit:ai-multimerge` | `kind pairs del` | `kind`=`layer`/`ltype`/`style`/`all`；`pairs` 为显式合并对 `((源 . 目标) ...)`，nil 按相同属性自动合并；`del` 非 nil 删除源表项定义；返回 alist `(("rewritten" . n) ("deleted" . n) ("merged" . n))` |
| `at-edit:multimerge` / `C:MULTIMERGE` | — | 交互入口：选择合并类型 → 自动同属性合并或输入源/目标名称 |

- 合并重线按属性分组；跨属性合并时按 `policy` 从合并组中挑选属性源图元，保留图层/颜色/线型/线型比例/线宽/真彩色。
- 合并定义会改写所有布局与块定义内图元引用；合并线型同步改写图层表线型引用，合并文字样式同步改写标注样式文字样式句柄；删除源表项前会切换当前图层/线型/文字样式。
- 0 / Defpoints / ByLayer / ByBlock / Continuous / Standard 等内置定义不会被删除（只改写引用）。

```lisp
(at-edit:ai-line-union (ssget) 0.001 "longest")
(at-edit:ai-line-union nil 0.001 "same")
(at-edit:ai-multimerge "layer" '(("WALL-A" . "WALL")) T)
(at-edit:ai-multimerge "ltype" nil T)
(at-edit:ai-multimerge "all" nil T)
```


## 检查闭合画圆（mini_chk_open，chk-open.lsp）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-chk-open` | `ents tol radius layer` | 检查 LINE/ARC/LWPOLYLINE/POLYLINE/SPLINE 闭合情况，在开口端点画圆标记；`tol` 缺省 0.001；`radius` 为 nil 时按开口点包围盒对角线 1% 自动取值；`layer` 为 nil 沿用源曲线图层；返回 alist `(("open" . n) ("closed" . n) ("points" . pts) ("circles" . ents))` |
| `at-edit:chk-open` / `C:CHKOPEN` | — | 交互入口：选择曲线 → 检查开口并在开口端点画圆 |

- 端点按距离容差聚类，未与其它端点相连的端点判为开口；同一位置只画一个标记圆。
- 已闭合多段线（含未勾选闭合但首尾重合）、圆和椭圆计入 `closed`，不画圆；没有可检查曲线返回 nil。

```lisp
(at-edit:ai-chk-open (ssget) 0.001 nil nil)
(at-edit:ai-chk-open (ssget '((0 . "LWPOLYLINE,LINE"))) 0.01 5.0 "MARK")
```


## 全能矩形（mini_3p_rectang，rect.lsp）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-rectang` | `p1 p2 p3 chamfer fillet layer` | 三点定矩形：`p1`/`p2` 为一边两端，`p3` 为第三点（宽度取到该边垂线的投影），也可直接传带符号数字宽度；`chamfer` 为倒角距离（数字或 `(d1 d2)`），`fillet` 为圆角半径（>0 优先于倒角）；返回闭合 LWPOLYLINE 图元，失败 nil |
| `at-edit:rectang` / `C:3PRECT` | — | 交互入口：依次拾取一边两点与第三点 → 输入圆角半径或倒角距离（回车跳过） |

- 支持任意角度与负宽度方向，倒角和圆角尺寸超过最短边时自动收缩，避免退化或自交。
- 圆角以多段线凸度表示真实圆弧；倒角以直线段切角。
- 保留原有 `at-edit:ai-rect-3pt`（三点自由矩形）与 `at-edit:ai-rect-angled`（斜矩形）。

```lisp
(at-edit:ai-rectang '(0 0) '(10 0) '(10 5) nil 1.0 "rectangle")
(at-edit:ai-rectang '(0 0) '(10 0) 5 1.0 nil nil)
```

## 交点断开并删框内（transform.lsp，2027-01-01）

来源：论坛主题《[原创]批量打断交点+删除打断后框选内的线》（thread-77519），
适合修剪井字型梁线（直线与弧线混合）。

| 命令 / 函数 | 参数 | 说明 |
|---|---|---|
| `at-edit:ai-break-inter-trim` | `ents fence opts` | 曲线两两求交并连同围框交点一次性打断，再按闭合围框删除框内（或框内保留）片段；文字/块/填充/点等非曲线原样保留，围框图元不删除，全程一次 undo |
| `at-edit:break-inter-trim` | — | 交互入口：ssget 过滤曲线 → 选闭合围框或回车用矩形两角点 → 打印保留/删除数量 |

- `fence` 支持闭合 `LWPOLYLINE`/`POLYLINE`、`CIRCLE` 图元名，或矩形两点点表 `(p1 p2)`（临时矩形在撤销组内创建并清理）。
- `opts` 为 alist，`("keep" . "outside")` 缺省保留框外、删除框内；`("keep" . "inside")` 保留框内。
- 未闭合/无效围框、空选择集返回 `nil` 并 `princ` 提示；空输入不抛未捕获错误。
- 弧线片段保留凸度（LWPOLYLINE），`at-edit:segs-mid` 对带凸度段取真实弧中点判定内外。

```lisp
;; 先选曲线与闭合围框图元名，保留框外
(at-edit:ai-break-inter-trim (list v1 v2 h1 h2) rect nil)
;; 矩形两点围框，保留框内
(at-edit:ai-break-inter-trim (ssget) '((50 -20) (150 120)) '(("keep" . "inside")))
```
