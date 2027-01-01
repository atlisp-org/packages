# at-edit 功能扩展计划

来源：iMini V8.7.1「全能编辑」类命令（`/media/data/Public/raw/iMini/`，菜单 `imini.mnu` + `iMini工具说明.txt`）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已实现 ✅

### 变换与修剪（transform.lsp，14 命令）

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_exscale | `at-edit:exscale` / `at-edit:ai-exscale` | ✅ |
| mini_exmove | `at-edit:exmove` / `at-edit:ai-exmove` | ✅ |
| mini_excopy | `at-edit:excopy` / `at-edit:ai-excopy` | ✅ |
| mini_exmirror | `at-edit:exmirror` / `at-edit:ai-exmirror` | ✅ |
| mini_exerase | `at-edit:exerase` / `at-edit:ai-exerase` | ✅ |
| mini_mstretch | `at-edit:mstretch` / `at-edit:ai-mstretch` | ✅ |
| mini_rotate_center | `at-edit:rotate-center` / `at-edit:ai-rotate-center` | ✅ |
| mini_dy_offset | `at-edit:dy-offset` / `at-edit:ai-dy-offset` | ✅ |
| mini_MOffset / mini_moffset | `at-edit:multi-offset` / `at-edit:ai-multi-offset` | ✅ |
| mini_extrim | `at-edit:extrim` / `at-edit:ai-extrim` | ✅ |
| 论坛：框选矩形裁剪 | `at-edit:clip-window` / `at-edit:ai-clip-window` | ✅ 2026-11-16 |
| mini_break_inter | `at-edit:break-inter` / `at-edit:ai-break-inter` | ✅ |
| mini_break_at | `at-edit:break-at` / `at-edit:ai-break-at` | ✅ |
| mini_extendtopoint | `at-edit:extend2point` / `at-edit:ai-extend2point` | ✅ |
| mini_fix_line | `at-edit:fix-line` / `at-edit:ai-fix-line` | ✅ |

### 多段线、转换与块（pline.lsp，16 命令）

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_pljoin | `at-edit:pljoin` / `at-edit:ai-pljoin` | ✅ |
| mini_pwidth | `at-edit:pwidth` / `at-edit:ai-pwidth` | ✅ |
| mini_add_vertex | `at-edit:add-vertex` / `at-edit:ai-add-vertex` | ✅ |
| 论坛：等分插点 | `at-edit:divide-vertex` / `at-edit:ai-divide-vertex` | ✅ 2026-11-16 |
| mini_delete_vertex | `at-edit:delete-vertex` / `at-edit:ai-delete-vertex` | ✅ |
| mini_lw_arc | `at-edit:lw-arc` / `at-edit:ai-lw-arc` | ✅ |
| mini_pline_batch | `at-edit:pline-batch` / `at-edit:ai-pline-batch` | ✅ |
| mini_curve_2_pline | `at-edit:curve2pline` / `at-edit:ai-curve2pline` | ✅ |
| mini_region_2_pline | `at-edit:region2pline` / `at-edit:ai-region2pline` | ✅ |
| mini_circle_2_donut | `at-edit:circle2donut` / `at-edit:ai-circle2donut` | ✅ |
| mini_donut_2_circle | `at-edit:donut2circle` / `at-edit:ai-donut2circle` | ✅ |
| mini_pline_booler | `at-edit:pline-bool` / `at-edit:ai-pline-bool` | ✅ |
| mini_boundary | `at-edit:boundary` / `at-edit:ai-boundary` | ✅ |
| mini_quick_block | `at-edit:quick-block` / `at-edit:ai-quick-block` | ✅ |
| mini_exp_mblk | `at-edit:explode-block` / `at-edit:ai-explode-block` | ✅ |
| mini_wipeout | `at-edit:wipeout` / `at-edit:ai-wipeout` | ✅ |
| mini_erase_wipeout | `at-edit:erase-wipeout` / `at-edit:ai-erase-wipeout` | ✅ |

### 局部放大（zoom-detail.lsp，2 命令）

来源：bbs.mjtd.com 论坛「局部放大」需求（thread 106891，clean-room 实现，
不复用其 gxl-* 私有函数）。

| 功能 | 本包函数 | 状态 |
|---|---|---|
| 局部放大（详图） | `at-edit:zoom-detail` / `at-edit:ai-zoom-detail` | 🔄 静态验证通过，CAD 实机验证中 |

实现要点：框选源区域 → 纯 DXF 几何变换（`pt' = ip + (pt-base)*factor`）+
`entmakex` 复制放大（不依赖 VLA 缩放/`command`，MCP 可直调）→ 绘制边界
（圆/矩形，lib `entity:make-circle`/`make-rectangle`）、引线（源窗口最近角 →
边界上对应点）、比例标注（lib `entity:make-text`）。支持
LINE/POINT/SOLID/3DFACE/CIRCLE/ARC/TEXT/MTEXT/LWPOLYLINE/POLYLINE/
INSERT/ELLIPSE/SPLINE，其余类型跳过并计入 `skipped`。

## 未实现（backlog）

| 优先级 | iMini 命令 | 说明 | 建议实现 |
|---|---|---|---|
| P1 | mini_patrial_stretch | 局部动态拉伸 | 用 grread 动态拖拽，AI 入口可用 mstretch 替代 |
| P1 | mini_patrial_offset | 局部动态偏移 | ✅ 已实现 `at-edit:ai-partial-offset` / `at-edit:partial-offset`（点选多段线子段沿段法向平移该段两端点，相邻段自动连接；保留凸度/宽度/闭合/图层，交互入口取方向与距离） |
| P1 | mini_patrial_ortho | 局部正交 | 选中多段线局部段强制水平/垂直 |
| P1 | mini_bo_inter | 内轮廓内偏移 | 内轮廓 + 指定偏移距离生成环 |
| P1 | mini_path | 最短路径描边 | 图论最短路（iMini 为 C++），LISP 可用 Dijkstra 近似 |
| P1 | mini_pline_divide | 按面积分封闭多段线 | 二分法求分割线位置 |
| P1 | mini_curve_div / mini_divide_sp | 加线等分 / 等弦长均分曲线 | 与 curve:* 库结合 |
| P1 | mini_trans_reg | 四边形变形 | ✅ 已实现 `at-edit:ai-trans-reg` / `at-edit:trans-reg` / `C:TRANSREG`（trans-reg.lsp：四点射影矩阵求解+图元几何点变换，支持 LINE/LWPOLYLINE/POLYLINE/POINT/TEXT/MTEXT/ATTRIB/ATTDEF/SOLID/TRACE/3DFACE；可选保留源图元） |
| P1 | mini_CopyAlongCurve | 沿路径无缝复制 | ✅ 已实现 `at-edit:ai-copy-along-curve` / `at-edit:copy-along-curve` / `C:COPYALONGCURVE`（按弧长等距复制，支持份数/间距与路径切线对齐） |
| P2 | mini_freehand | 手绘抖动效果 | 线段加随机扰动 |
| P2 | mini_mpolyout | 带宽度多段线变线框 | ✅ 已实现 `at-edit:ai-polyout` / `at-edit:polyout` / `C:MPOLYOUT`（edit-extra.lsp：按全局/逐段宽度偏移展开，开放多段线生成 1 条闭合轮廓、闭合多段线生成内外 2 条环；直线斜接、等宽弧保留凸度、变宽弧分段近似；支持删除原件） |
| P2 | mini_chk_open | 检查闭合画圆 | ✅ 已实现 `at-edit:ai-chk-open` / `at-edit:chk-open` / `C:CHKOPEN`（chk-open.lsp：端点聚类检测开口，LINE/ARC/多段线/SPLINE 均支持，在开口端点画圆标记，可指定容差/半径/图层） |
| P2 | mini_BlockWipeouts | 给块添加遮罩 | ✅ 已实现 `at-edit:ai-block-wipeout` / `at-edit:block-wipeout` / `C:BLOCKWIPEOUT`（按块定义内闭合边界生成 WIPEOUT 并写入块定义，所有块参照共享遮罩且置于块绘制顺序底层） |
| P2 | mini_blk2lay0 | 块内实体到 0 层 | 块定义内实体改层 |
| P2 | mini_exptoblay | 炸开到块层 | 炸开后继承块所在层 |
| P2 | mini_group_creat / explode | 快速建组 / 炸组 | `(command "_.GROUP")` 封装 |
| P2 | mini_wipeout_Frames | 遮罩外框开关 | ✅ 已实现 `at-edit:ai-wipeout-frame` / `at-edit:wipeout-frame` / `C:WIPEOUTFRAME`（查询/设置/切换 WIPEOUTFRAME 系统变量，菜单「遮罩外框开关」） |
| P2 | mini_3p_rectang | 全能矩形（三点/倒角/圆角） | ✅ 已实现 `at-edit:ai-rectang` / `at-edit:rectang` / `C:3PRECT`（rect.lsp：三点定矩形，支持任意方向/负宽度、四角等距或 (d1 d2) 倒角、圆角半径，尺寸超最短边自动收缩；保留斜矩形与三点矩形既有入口） |
| P2 | mini_mfillet | 两组平行线倒角 | 平行线间生成半圆/倒角 |
| P2 | mini_sxcj | 批量双线裁剪 | 双线交叉处按墙厚裁剪 |
| P2 | mini_line_union / mini_multimerge | 合并重线 / 合并图层字样线型 | ✅ 已实现 `at-edit:ai-line-union` / `at-edit:line-union` / `C:LINEUNION`（重叠/相接共线线段合并 + 多段线冗余共线顶点清理，支持 same/first/longest 属性策略）；`at-edit:ai-multimerge` / `at-edit:multimerge` / `C:MULTIMERGE`（合并图层/字样/线型，显式源→目标或同属性自动合并，改写全图与块定义内引用并删除源定义） |
| P2 | mini_line_clean | 清理短线点空字 | 已由 at-purge 的 `ai-clean-lines` 覆盖 |

## 已知限制

- 三维实体（3DSOLID/BODY）不支持修剪、布尔、轮廓提取。
- 面域布尔依赖 `vla-Boolean`，BricsCAD 部分版本返回值不同，已做兼容判断。
- WIPEOUT 生成依赖 `_.WIPEOUT` 命令，个别 CAD 版本需先 `_P`（多段线模式）。
- 未在 CAD 中实机验证（本轮为静态 lint 通过）；首次使用建议先在试验图纸上跑一遍。

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`draft.lsp`
- 新增能力：平行线、等分画线、曲线垂线、三点圆弧、移动到/复制到 2P 中心、定距移动/复制、连线成多段线、Z 坐标归零、细线矩形
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。


## SLdesign 字节码复核新增 ✅ 2026-11-17

- 新增文件：`extend-both.lsp`
- 能力：两端延伸（`sl-extend`）
- 已在 `.55`（AutoCAD 2022 + 天正 T20）实测，`atlisp-lint` / `atlispcc validate` 均通过。

## 第三轮（2026-11-17）

- ✅ 闭合线满铺 `ai-pline-solid` / PLSOLID（SOLID 关联填充）。
- ✅ 多段线局部变虚 `ai-pline-partial-ltype` / PLVDASH（两点打断+中线型）。
- ✅ 多段线挖路 `ai-pline-excavate`（布尔相减封装）。

## 论坛需求：四参数坐标转换（✅ 2026-11-28）

- lib 新增 `geometry:four-param-solve/apply/inverse/matrix/residual`（`lib/src/geometry/four-param.lsp`）。
- at-edit 新增 `four-param.lsp`：`at-edit:ai-four-param`、`at-edit:four-param`、`C:4PARAM`。
- 支持 POINT/SELECT/ALL；跳过锁定/冻结图层、VIEWPORT、外参块；块参照整体变换一次。
- 待 CAD 实测：两点解算、回代误差、逆变换回到原点、锁定图层跳过数。

## 公众号需求：一键转正 + 复制到当前图层（✅ 2026-11-28）

- 新增 `edit-ext.lsp`：`ai-upright` / `upright` / `ai-copy-to-clayer` / `copy-to-clayer`。
- 文字类只改 50 组码不移动位置；其余图元绕包围盒中心或给定基点旋转。

## 论坛需求：多段线局部倒圆角（✅ 2026-11-30）

- 新增 `pl-pick-vertex` / `pl-fillet-verts` / `ai-fillet-vertex` / `fillet-vertex`。
- 实现方式复用 `pl-corner` 的切点/凸度计算和 `pl-put-verts` 回写；只对选中顶点生成切点。
- 变宽多段线直接提示并跳过，避免回写丢 40/41 宽度。
- CAD 实测（2026-11-30）：100×100 单角 r=10 长度 395.707963；闭合多段线倒角后角点被两个切点替换，凸度落在收尾段（最后顶点），其余段为 0；对角两角长度 391.415927；短边 r=50 跳过且顶点数不变；旧 `pl-fillet` 不再报 DXF nil；一次 U 恢复。

## SLdesign P0：编辑族扩展（✅ 2026-11-30）

- 新增 `array-ext.lsp`：参数化阵列 / 镜像移动 / 相同刷 / 粘贴成块 / 比例圆。
- 粘贴成块复用 `ai-quick-block`；比例圆复用 `@::draw-scale`。
- CAD 实测（2026-11-30）：3×4 阵列 11 个新图元；镜像移动端点 (500,0)-(400,0)；相同刷图层/颜色/线型一致；比例圆 5×100=500；粘贴成块保留原图元、同名块可复用。
- `ai-paste-block` 独立实现，不复用 `ai-quick-block`（后者会把 nil del-src 归一成 T，导致源图元被删）。

## SLdesign P1：智能绘线（✅ 2026-11-30）

- 新增 `smart-line.lsp`：角度+长度绘线，curved 时用 2 点 LWPOLYLINE + 90° 凸度画弧。

## 2026-12 贱人工具箱几何补缺（edit-extra.lsp，已完成）

覆盖清单中归到 at-edit 的 48 项缺口：内偏矩形、顶点画圆、描图、加中心线、
十字线、正三角形、双层矩形、两圆切线、角度线、自断线、矩对角线、直线变形、
圆内清理、双框内剪、双线等分、批量尖角、边界分格、挤出顶点、PL转SPL、
圆转多边、直线转矩、弧转扇环、矩形转圆、直线转圆、圆转弧、弧转圆、
对象捕捉、旋转视图、绘图角度、查询起点、外接圆、中心线、中线、星形、
中心矩形、同心圆、提示框、弧切角线、实心圆、宽度线、两点画圆、花样线、
带圆线、PL反向、双线修剪、倒尖角、交点复制、角度复制、方向复制（+ 多线）。

- 菜单「编辑扩展」44 项；`atlisp-lint` 0 error。
- 简化实现已在 docstring 标注：圆内清理（只处理直线与完全在内的图元）、
  双框内剪（按包围盒）、双线修剪（两边界线之间的段）、直线变形（三点弧线）、
  描图（偏移复制）、边界分格（按包围盒）、多线（双线替代）。
- 待 CAD 实测（集中回归）。

## 完善（2026-12-08）

- 边界分格改为按闭合多段线边界裁剪（射线法判内外 + 线段与边界求交），L 形边界实测 8 段全部落在多边形内。

## 补充（2026-12-08）

- 新增 `at-edit:ai-offset-both`（VLA 双向偏移）与菜单项「双向偏移」；实测直线两侧各偏移 1 条。

## 补充三（2026-12-08）

- 新增多段线圆角（按顶点半径重建带凸度多段线）、面域（REGION 前后差集取新对象）、延伸到点、顶点复制；菜单「编辑扩展3」；CAD 实测 4/4 通过（面域生成 1 个 REGION）。

## 补充四（2026-12-08）

- 新增圆角反向（外角过渡弧，实测圆心 (-20,2180) 正确）与多块旋转（vla-rotate 绕基点）；CAD 实测 2/2 通过。

## 补充五（2026-12-08）

- 新增弧分段线、多点连线、沿线打断、直线转PL、按块复制、刷块、中垂线、垂线、正方形、半圆、短线、定距截断、改圆直径、对象转换；复制旋转/多重复制复用 angle-copy/direction-copy；旋转块复用 ai-rotate-blocks。CAD 实测 14/14 通过。

## 补充六（2026-12-08）

- 新增快捷圆角（内侧过渡弧）、样条曲线（拟合点 SPLINE）、前后置（ai-draworder）。ZWCAD 24.1s 的 DRAWORDER 在脚本中会等待输入并卡死，ai-draworder 已改用 AcDbSortentsTable（见下）；CAD 实测：快捷圆角生成 ARC 半径 15、样条生成 SPLINE，均通过；ai-draworder 改为 AcDbSortentsTable 的 MoveToTop/MoveToBottom（不发 DRAWORDER 命令），实测 front/back 返回 1~2；直接发 DRAWORDER 会卡死会话，已不再使用。

## 补充八（2026-12-08）

- 描图复制、直线变形（三点多段线）、多线（平行双线）CAD 实测通过，状态提升为完整实现；旋转视图仍受 CAD 无 VIEWTWIST 限制。

## 补充九（2026-12-08）

- 新增 `at-edit:ai-connect-same`（两条折线对应顶点一一连线），菜单「编辑扩展5」；CAD 实测 3 顶点折线生成 3 条连线。

## 补充十（2026-12-08）

- 旋转视图改为 `UCS Z + PLAN C + UCS W`（VIEWTWIST 只读、直接 setvar 会被拒绝）；CAD 实测 0.5 → VIEWTWIST 0.5，重置 0。

## 论坛需求：Z 轴归零增强（✅ 2026-12-28）

- 来源：`reports/forum-insights-20261227.md` Top 1「Z 轴归零递归覆盖块定义与属性」。
- 修改 `draft.lsp`：将 Z 归零拆为 `at-edit:z0-put`（仅修改坐标组码 Z，保留 X/Y 与其它组码）、
  `at-edit:z0-next`（跳过 POLYLINE 顶点/SEQEND 与 INSERT 属性，避免重复处理）、
  `at-edit:z0-one`（单实体处理）。新增 `ATTRIB`/`ATTDEF` 支持；`INSERT` 除组码 10 插入点
  归零外，还处理图面 `ATTRIB` 子实体，并递归进入块定义（`entnext` 至 `ENDBLK`）与嵌套块；
  用 `*at-edit:z0-blocks*` 记录已访问块名，避免循环引用和共享块重复处理，调用后恢复原值；
  无效图元捕获跳过，不删除图元。`c:zzz0` / `at-edit:ai-z0` / `at-edit:ai-z0-all` 接口与
  顶层图元计数语义保持兼容，README `ZZZ0` 条目同步更新。
- CAD 实测（2026-12-28，AutoCAD 24.1s）：块 `Z0T27C`（LINE Z=10、ATTDEF Z=5）嵌套于
  `Z0T27P`（LINE Z=10、嵌套 INSERT Z=3、ATTDEF Z=5），在 Z=3 插入并带 ATTRIB Z=5；
  执行 `(at-edit:ai-z0 (ssget "_X" '((8 . "Z0T27"))))` 返回 9：顶层 LINE/INSERT、块内
  LINE/INSERT/ATTDEF、嵌套块 LINE/ATTDEF 及 ATTRIB 的 Z 全部归 0，X/Y、图层与文字
  （`hello`/`parentdef`/`childdef`）不变；共享同一块定义的第二个 INSERT 不重复处理块定义；
  重复执行仍返回 9、无报错且坐标不变；`at-edit:ai-z0 "ALL"` 与 `at-edit:ai-z0-all` 均能
  将新增测试线 Z（6/8）归 0，`c:zzz0` 命令定义可用。
- 验证：`cd packages && ./validate-all.sh at-edit --no-audit` → 0 error（STATUS: PASSED）。

## 论坛需求：图元前后置相对对象与状态反馈（✅ 2026-12-28）

- 来源：`reports/forum-insights-20261227.md`「图元置于对象之上/之下与状态反馈」。
- 修改 `edit-extra.lsp`：`at-edit:ai-draworder` 扩展为 `(ents mode ref-ent)`，
  在 `front`/`back` 基础上新增 `above`/`below`（参考图元参数），通过
  `AcDbSortentsTable` 的 `vla-MoveAbove` / `vla-MoveBelow` 实现；仍全程不发
  `DRAWORDER` 命令，避免 ZWCAD 等待输入卡死。新增 `at-edit:draworder` / `C:ZCDO`
  交互入口（选择图元 → 选择置顶/置底/对象之上/对象之下 → 选择参考对象），执行后
  命令行 `princ` 输出状态（「已置顶/已置底/已置于对象 XXX 之上/之下」）；
  菜单「编辑扩展5」新增「前后置」。
- 校验：参考图元无效、选区为空、选中集包含参考图元、图元不在同一空间/块时提示并
  返回 `nil`，不修改图形；`front`/`back` 行为与返回处理数量保持一致。
- CAD 实测（2026-12-28，AutoCAD 24.1s）：建立 A/B/C 三条重叠 LINE，
  `(at-edit:ai-draworder (list A) "front" nil)` / `"back"` 均返回 1；
  `(at-edit:ai-draworder (list A) "above" B)` 返回 1 并打印「已置于对象 LINE(handle) 之上」，
  `"below"` 返回 1 并打印「已置于对象 LINE(handle) 之下」；无效参考 `nil`、
  空选区、选中集含参考图元 `(list A B) "above" B` 均返回 `nil` 且不修改图形；
  `c:zcdo` / `at-edit:draworder` 已定义，加载无报错，全程未触发 DRAWORDER 等待。
- 验证：`cd packages && ./validate-all.sh at-edit --no-audit` → 0 error（STATUS: PASSED）。

## 补充十一（2026-12-28）

- 新增 `trans-reg.lsp`：`at-edit:trans-reg-solve`（4 组对应点高斯消元求 3×3 射影矩阵）、`at-edit:trans-reg-apply`、`at-edit:ai-trans-reg`、`at-edit:trans-reg`、`C:TRANSREG`，菜单「编辑扩展6 > 四边形变形」。
- 支持 LINE/LWPOLYLINE/POLYLINE/POINT/TEXT/MTEXT/ATTRIB/ATTDEF/SOLID/TRACE/3DFACE 的几何点变换；`copy` 非 nil 时保留源图元，退化/共线四点返回 nil。
- CAD 实测（AutoCAD 2022）：单位方形→梯形四角回代全部吻合，LINE/LWPOLYLINE 顶点变换正确，copy 模式保留源件，共线四点返回 nil。

## 补充十二（2026-12-28）

- 落实 P2 `mini_mpolyout`（带宽度多段线变线框）：新增 `at-edit:ai-polyout`、`at-edit:polyout`、`C:MPOLYOUT`，菜单「迷你编辑 > 带宽度多段线变线框」。
- 读取 LWPOLYLINE/POLYLINE 的 43 全局宽度或 40/41 逐段宽度，按左右两侧偏移生成闭合 LWPOLYLINE 线框：开放多段线 1 条闭合轮廓（含端头封口），闭合多段线内外 2 条闭合环；直线段斜接，等宽弧段保留凸度，变宽弧段分段近似，变宽直线线性偏移；无宽度或弧内偏退化时跳过并提示。
- `atlisp-lint` 0 error。

## 补充十三（2026-12-28）

- 落实 P2 `mini_line_union` / `mini_multimerge`：新增 `merge.lsp`，菜单「编辑扩展7」。
- `mini_line_union`：`at-edit:ai-line-union` / `at-edit:line-union` / `C:LINEUNION`。合并共线且重叠/相接的 LINE，清理 LWPOLYLINE/POLYLINE 冗余共线顶点；`policy` 支持 `same`（默认，同层同色同线型）、`first`（保留最左/首条属性）、`longest`（保留最长线段属性）；变宽多段线跳过清理避免丢宽度。
- `mini_multimerge`：`at-edit:ai-multimerge` / `at-edit:multimerge` / `C:MULTIMERGE`。支持 `layer` / `ltype` / `style` / `all`，显式 `((源 . 目标) ...)` 或 nil 自动按相同属性合并；改写所有布局与块定义内图元引用（另处理图层表线型引用、标注样式文字样式句柄），可选删除源表项，保护 0/Defpoints/Continuous/Standard 等内置定义。
- `atlisp-lint` 0 error；CAD 真机环境冷却不可用，离线静态验证完成，待真机回归。

## 补充十四（2026-12-28）

- 落实 P2 `mini_chk_open`（检查闭合画圆）：新增 `chk-open.lsp`，`at-edit:ai-chk-open`、`at-edit:chk-open`、`C:CHKOPEN`，菜单「编辑扩展8 > 检查闭合画圆」。
- 支持 LINE/ARC/LWPOLYLINE/POLYLINE/SPLINE：端点按容差聚类，未与其他端点相连的端点判为开口并在该处画圆标记；已闭合（含首尾重合）多段线、圆、椭圆计为闭合不标记；同位置只画一个圆。返回 alist 含 `open`/`closed`/`points`/`circles`。
- `atlisp-lint` 0 error。

## 补充十六（2026-12-29）

- 落实 P2 `mini_3p_rectang`（全能矩形）：在 `rect.lsp` 新增 `at-edit:ai-rectang`、`at-edit:rectang`、`C:3PRECT`，菜单「迷你编辑 > 全能矩形」。
- 三点确定任意方向矩形（第三点取到一边垂线的投影，也可直接传带符号数字宽度），可选倒角（数字等距或 `(d1 d2)` 两距离）或圆角半径（>0 时优先），倒角/圆角过大自动收缩到最短边以内；返回闭合 LWPOLYLINE，支持指定图层；保留 `ai-rect-3pt` / `ai-rect-angled` 既有接口。

## 补充十五（2026-12-28）

- 落实 P2 `mini_BlockWipeouts`（给块添加遮罩）：在 `pline.lsp` 新增 `at-edit:ai-block-wipeout`、`at-edit:block-wipeout`、`C:BLOCKWIPEOUT`，菜单「迷你编辑 > 块内边界生成遮罩」。
- 输入支持块名 / 块参照图元 / 选择集 / 列表；遍历块定义内闭合 LWPOLYLINE/POLYLINE/CIRCLE/ELLIPSE/SPLINE 边界，临时复制到模型空间用 WIPEOUT 命令生成遮罩后写回块定义，并把遮罩置于块绘制顺序底层；可选删除原边界，跳过外部参照块与无闭合边界的块。
- `atlisp-lint` 0 error。

## 论坛需求：批量打断交点 + 删除框内线（✅ 2027-01-01）

- 来源：`reports/forum-3-insights-20270101.md`「交点断开并删框内线」（thread-77519）。
- 修改 `transform.lsp`：新增 `at-edit:ai-break-inter-trim (ents fence opts)`、`at-edit:break-inter-trim`，
  及内部辅助 `bt-rect-p` / `bt-fence-closed-p` / `bt-seg-lin` / `bt-segs-lin` / `bt-opt-inside` / `bt-run`；
  增加菜单项「交点断开并删框内」；`pkg.lsp` 版本 0.2.10 → 0.2.11。
- 实现：曲线两两求交并连同围框（闭合 LWPOLYLINE/POLYLINE/CIRCLE 或矩形两点临时框）交点一次性打断；
  片段用 `at-edit:segs-mid` + `at-edit:pt-inside` 判定内外，按 `opts`（缺省保留框外）保留/删除；
  非曲线图元原样保留、围框图元本身保留；一次 `undo-start/undo-end` 包裹；临时矩形在撤销组内清理。
  `at-edit:segs-mid` 更新为带凸度段取真实弧中点；`at-edit:break-or-cut` 清理 fallback 时的临时单片段。
- 静态验证：`cd packages && ./validate-all.sh at-edit --no-audit` → 0 error（STATUS: PASSED）。
- CAD 实测（2027-01-01，AutoCAD 24.1s，atlisp-mcp eval_lisp_with_result）：
  - 井字梁直线 + 闭合 LWPOLYLINE 围框：返回 16 个片段，框内中点 0 个，框外总长 1160.0（理论 1160，误差 0），围框保留；
  - 弧线混合（ARC r=80 半圆 + LINE 穿弧 + 围框）：返回 9 个片段，框内中点 0 个，带凸度段 5 个，
    总长 324.164（理论 324.164，误差 0.0）；
  - 保护：框外无交点 LINE 原 ename 保留、框内 LINE 删除、TEXT/INSERT/HATCH 原样保留、围框图元保留；
  - 回滚/异常：执行一次 U 后实体数 5→3 且原图元恢复、新片段消失；空选择集/空围框/未闭合多段线/非法点表均返回 nil 且不报错；
    矩形两点围框模式正常返回 4 片段且无临时矩形残留。
