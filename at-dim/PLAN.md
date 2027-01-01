# at-dim 功能扩展计划

> @lisp标注。斜率标注、坐标标注（XY/AB/NE + 标高 + 多引线）、等分弧长标注、剖切符号（向视/剖视交互）、尺寸偏差、标注求和/面积、标注修复（Z 坐标/延伸线）、圆弧中心线。v0.0.27，自研（部分源自 Lee Mac / Paracadd），依赖 base + lib。

## 1. 概览
- 版本 0.0.27 / 分类 标注 / 依赖 base / 自研（centerline 基于 Lee Mac Centerline v1.2 MIT，dim-tools 源自 Paracadd）
- 规模：10 个 .lsp 共约 940 行 21 个函数；**`merge-dim.lsp` 未入 `:FILES`**（孤儿文件，4 个函数多 bug）
- 12 项菜单（"标注"组）；14 项 `@:define-config` 配置
- 复用 lib：`text:box`、`group:make`、`xdata:put`、`dcl:*`（base）、`string:number-format`、`m:fix-angle`、`curve:*`

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| @dim:setup | at-dim.lsp:33 | 标注配置对话框 |
| at-dim:set-env | at-dim.lsp:36 | 建"坡度标注"层/文字样式(complex 字体)/dimstyle |
| at-dim:menu-dim-slope | at-dim.lsp:52 | 选线标斜率入口（逐段 1:n 文本 + 短引线） |
| at-dim:dim-slope | at-dim.lsp:59 | 单线逐段斜率标注（角度归一 + 中点文本） |
| at-dim:set-scale | at-dim.lsp:94 | getint 设置标注比例 |
| at-dim:cutting-symbol | cutting-symbol.lsp:1 | 剖切符号交互式绘制（grread 循环：符号模式/详图号/向视/剖视，字母键改符号，DASHED 剖线 + A-B 详图框） |
| at-dim:area | area.lsp:1 | 闭合 lwpolyline 面积标注（m²，1e-6 固定换算） |
| at-dim:menu-zbbz | coord.lsp:1 | 坐标标注（XY/AB/NE 前缀、标高、自动/手动位置、多引线或文本+引线两种形式、编组） |
| at-dim:make-deviation | deviation.lsp:1 | 尺寸偏差：DIM 42 值 ± 输入值写覆盖文本 |
| at-dim:true-value | deviation.lsp:13 | 覆盖文本置空 → 显示尺寸原值 |
| at-dim:dimarc | dimarc.lsp:2 | vla-adddimarc 弧长标注 |
| at-dim:menu-dimarc-div | dimarc.lsp:5 | 圆弧按 n 等分逐段弧长标注 |
| @dim:fixdims | dim-tools.lsp:7 | 全图 DIMENSION/LEADER/LINE 的 10-16 组 Z 坐标压平 |
| @dim:dimext | dim-tools.lsp:41 | 标注延伸线显隐切换（1st/2nd/Both/None） |
| @dim:sum-dim | sum-dim.lsp:1 | 所选尺寸实测值求和（命令行输出） |
| c:centerline | centerline.lsp:12 | 圆弧/圆/椭圆十字中心线（Lee Mac 移植，未入菜单） |
| getxx / getmxy / Lsort / @dim:merge-dim | merge-dim.lsp:1/:18/:27/:41 | 合并连续标注（**未入 :FILES，多 bug**） |

## 3. 新功能（NEW）
- **F1 尺寸链/连续标注（P1）**：沿折线自动生成连续尺寸（DIMCONTINUE/DIMCHAIN 等价，VLA 落标注 + 偏移控制），现只能手工。
- **F2 对齐标注批量（P1）**：选一组平行线 → 批量对齐标注（DIMALIGN 等价，等距分布），工程图高频需求。
- **F3 弧长标注扩展（P2）**：menu-dimarc-div 仅限 ARC；扩展到圆（整圆弧长）、椭圆弧、lwpolyline 弧段（bulge 段）。
- **F4 中心线完善（P2）**：c:centerline 入菜单 + 改 at-dim: 命名空间；支持批量（ssget）+ 长度/方向可配（现每次手动 getpoint）。
- **F5 标注求和落图（P2，✅ 已完成 2026-12-28）**：sum-dim 结果可写为文字/表格（table:make），支持按图层/块分组求和。新增 `at-dim:sum-collect`（收集 DIMENSION 所属图层/块与实测值）、`at-dim:sum-group-rows`（不分组/按图层/按块分组，保持首次出现顺序）、`at-dim:sum-table-rows`/`at-dim:sum-text-lines`（表格行与文字行）、`at-dim:sum-draw-text`/`at-dim:sum-draw-table`（MTEXT / table:make 落图，懒加载表格库，失败只 princ 返回 nil）；AI 入口 `at-dim:ai-sum-dim (ents opts)`，opts 支持 group/mode/pt/height/layer/decimals/title，返回 `(count/total/groups/entity)`；保留 `@dim:sum-dim` 原命令行求和行为并加空选保护；新增交互命令 `at-dim:sum-dim-draw` 与菜单「标注求和落图」。
- **F6 标高批量（P2）**：坐标标注的单点标高 → 批量点标高（选点集 + 前缀 ± 相对标高基准），土方图场景。
- **F7 标注样式库（P2）**：dimstyle 模板保存/应用（现 set-env 只建"坡度标注"一种，硬编码组码）。

## 4. 改进（IMPROVE）
- **I1 true-value 逻辑错误（P1，✅ 已修 2026-11-28）**：`(entity:putdxf x 1 "")` 写空覆盖文本，显示为空而不是原值（deviation.lsp:15-18）；已改为 `entity:deldxf` 删除 1 组。
- **I2 make-deviation 截断（P1，✅ 已修 2026-11-28）**：`(itoa (fix (+ ... (dxf 42))))`（deviation.lsp:8）截断小数（123.45→123），且覆盖后无 regen 提示；已改 `rtos` + `@dim:units` 精度。
- **I3 斜率除零（P1，✅ 已修 2026-11-28）**：dim-slope 对竖直线段 `(- (cadr ...) (cadr ...))=0` 除零崩溃（at-dim.lsp:73-76）；已分别输出“水平/垂直”。
- **I4 等分弧角度回绕错误（P1，✅ 已修 2026-11-28）**：menu-dimarc-div 中 `(+ pi ang-all)`（dimarc.lsp:36-37）应为 `(+ (* 2 pi) ang-all)`，跨 0° 弧的等分位置全错。
- **I5 area 单位硬编码（P1，✅ 已修 2026-11-28）**：固定 `* 1e-6`（mm→m²）忽略 `@dim:draw-units`/`@dim:text-units` 配置（area.lsp:10）；已按 `@dim:draw-units` / `@dim:text-units` 换算；文字样式仍待统一。
- **I6 merge-dim 未打包且多 bug（P1）**：未入 `:FILES`/菜单；`getxx` 接收 entget 列表而非 ename（merge-dim.lsp:47 调用处）、`getmxy` 内 `SA` 未定义（:23）、`Lsort` i=2 永远走 x 排序（:29-32）——修好并入包或整删。
- **I7 cutting-symbol 拼写 bug（P1，✅ 已修 2026-11-28）**：`curttext1`（:130-131）、`curline1`（:325）、`cuttext11`（:331-332/:357）三处拼错 → 对应分支运行时报未定义符号；结尾清理 `:vlax-false(...)`（:381）缺空格被解析为单一符号必报错。
- **I8 cutting-symbol 全局状态（P2，✅ 已完成 2026-12-28）**：CELTYPE 改为局部快照并在正常结束与 `*error*` 两条路径显式恢复；DASHED 线型加载改用局部查找的线型文件（不再直接使用全局 `*linefile*`）；`cutmode/pt0/ss/pt/r` 等状态变量改局部绑定，移除全局 `at-dim:*cut-state*`。
- **I9 坐标标注 UX（P2，✅ 已完成 2026-12-28）**：menu-zbbz 移除 `(ssget pt-b)` 二次拾取；自动方位改为按坐标点相对原点的象限确定（与旧方向规则一致），新增配置 `@dim:coordinate-quadrant`（0=按象限，1=右上/2=左上/3=左下/4=右下）；补取消保护与边界角判断。
- **I10 set-scale 精度（P2，✅ 已完成 2026-12-28）**：改 `getreal` 支持浮点比例，提示默认值用 `rtos`，只接受大于 0 的数值并写回 `@dim:scale`。
- **I11 多引线缩放（P2，✅ 已完成 2026-12-28）**：多引线 `ScaleFactor` 改为直接使用 `@dim:scale`（无效时回退 1.0），去掉 ×10 系数，与文字高度 `@dim:textheight × scale` 一致。
- **I12 数字格式化参数（P2，✅ 已完成 2026-12-28）**：新增 `at-dim:coord-value-str` 按 `@dim:units` 与 `DIMZIN=0` 统一格式化 X/Y/H 坐标值，去掉 `string:number-format ... 0 3 " 0"` 的 int-n=0 负数 repeat 隐患，三行格式一致。
- **I13 dimarc 输入健壮性（P2，✅ 已完成 2026-12-28）**：未选弧、等分数 nil 或 <1、弧角 <=0 均安全取消；`menu-dimarc-div` 交互提示“弧长标注到弧线的距离”并回写 `@dim:dimarc-gap`，同时局部化变量并补 `(princ)`。
- **I14 小遗漏（P2，✅ 已完成 2026-12-28）**：`dim-slope` 的 `i%` 与 `menu-dim-slope` 的 `ss1` 局部化；`menu-dim-slope`/`area` 补 `(princ)`（`area` 仍返回文字实体列表）；`centerline` 改为先在 WCS 取中心点、`getpoint` 转 UCS、方向点转回 WCS 后直接 entmake，规避 UCS 偏移布局偏差。

## 5. 重构（REFACTOR）
- **R1 标注文本模板（P1）**：area/dim-slope/coord 三处的 `rtos + make-text + putdxf(8/62)` 模式 → 提取 `(at-dim::label str pt height rot)`，统一样式/图层/精度（吃 `@dim:units`/`@dim:layer`）。
- **R2 cutting-symbol 状态机（P2）**：grread 大循环 280 行、cutmode 1/2/3 分支嵌套深 → 拆成 3 个模式处理函数 + 事件表分发；*error* 清理表与结尾清理表合一。
- **R3 set-env 数据化（P2，✅ 已完成 2026-12-28）**：`at-dim:set-env` 改为读取配置 `@dim:slope-layer`/`slope-style`/`slope-font`/`slope-dimstyle`/`slope-dimstyle-template`；新增 `at-dim:default-dimstyle-template`、`at-dim:dimstyle-template`（解析校验配置字符串）、`at-dim:ensure-dimstyle`（按模板建样式），默认值保持旧行为，供 F7 样式库复用。
- **R4 前缀统一（P2，✅ 已完成 2026-12-28）**：`c:centerline` 收敛为 `at-dim:centerline`（保留 `c:centerline`/`@dim:centerline` 兼容别名）；为全部 `@dim:` 交互入口补齐 `at-dim:` 别名（`setup/fixdims/dimext/sum-dim/elevation/station/coord-label/coord-export/coord-import/auto-layer-*/merge-dim`），双前缀并存。

## 6. lib 协同
- 复用（已用）：`text:box`、`group:make`、`xdata:put`、`string:number-format`、`string:from-list`、`m:fix-angle`、`curve:pline-2dpoints`/`put-points`、`point:to-ax`、`ui:input`、`table:make`（F5）
- 建议提取（≥2 包复用）：
  - `dim:make-aligned`/`dim:make-continuous`（F1/F2，at-structure/road-cross 也可能用）
  - `entity:label`（带样式/图层/精度的文本标注原语——与 at-curve PLAN 的 R2 同一候选，两包共用）

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I1 true-value | P1 | 0.3h | ✅ 已修 |
| I2 偏差截断 | P1 | 0.5h | ✅ 已修 |
| I3 斜率除零 | P1 | 0.5h | ✅ 已修 |
| I4 弧等分回绕 | P1 | 0.5h | ✅ 已修 |
| I5 area 单位 | P1 | 0.5h | ✅ 已修 |
| I6 merge-dim | P1 | 2h | 待定（需 CAD 实测，本轮未动） |
| I7 cutting 拼写 | P1 | 1h | ✅ 已修 |
| R1 文本模板 | P1 | 1.5h | — |
| F1 尺寸链 | P1 | 3h | — |
| F2 批量对齐 | P1 | 3h | — |
| F3 弧长扩展 | P2 | 2h | — |
| F4 中心线 | P2 | 1.5h | — |
| F5 求和落图 | P2 | 1.5h | ✅ 已实现 2026-12-28（文字/表格落图、按图层/块分组、AI 入口） |
| F6 批量标高 | P2 | 2h | — |
| F7 样式库 | P2 | 2.5h | — |
| R2 状态机 | P2 | 3h | — |
| R3/R4 + I8-I14 | P2 | 4h | ✅ 已实现 2026-12-28（set-env 数据化、双前缀别名、I8-I14 修复） |

合计 ≈32h

## 8. 标注增强并入（v0.0.28，原 mini-dim 包）

原 `mini-dim`（迷你标注索引）包已并入本包：`mini-dim.lsp` → `dim-core.lsp`（公共工具 + 菜单），
命令层新增 `dim-tools-ext.lsp`。命名空间统一为 `at-dim:`，菜单组名由「迷你标注」改为「标注增强」。
`mini-dim/` 目录已删除。

### 8.1 iMini 命令映射表

| iMini 命令 | 状态 | 本包实现 | 说明 |
|---|---|---|---|
| dim_move | ✅ | `at-dim:dim-move` / `at-dim:ai-dim-move` | 文字移动（可投影到尺寸线） |
| dim_home | ✅ | `at-dim:dim-home` / `at-dim:ai-dim-home` | 文字归位（尺寸线中点） |
| dim_align | ✅ | `at-dim:dim-align` / `at-dim:ai-dim-align` | 文字沿基线对齐 |
| dim_merge | ✅ | `at-dim:dim-merge` / `at-dim:ai-dim-merge` | 共线标注合并为总标注（`merge-dim.lsp` 的 `@dim:merge-dim` 为旧实现，仍有 I6 缺陷） |
| dim_total | ✅ | `at-dim:dim-total` / `at-dim:ai-dim-total` | 包围盒总尺寸 |
| dim_check | ✅ | `at-dim:dim-check` / `at-dim:ai-dim-check` | 文字值与实测比对 |
| dimreassoc / dim_update | ✅ | `at-dim:dim-reassoc` / `at-dim:ai-dim-reassoc` | 按两点真实距离重建文字值 |
| dim_devide | ✅ | `at-dim:dim-devide` / `at-dim:ai-dim-devide` | 点表沿 X/Y 逐段 + 总标 |
| dim_line | ✅ | `at-dim:dim-line` / `at-dim:ai-dim-line` | 沿直线/多段线逐段标注 |
| dim_room | ✅ | `at-dim:dim-room` / `at-dim:ai-dim-room` | 房间周长 + 面积两行文字 |
| mleader_align | ✅ | `at-dim:mleader-align` / `at-dim:ai-mleader-align` | 多重引线文字对齐（走 10 组码，本 CAD 无 `TextLocation` 属性） |
| leader_2_mleader | ✅ | `at-dim:leader2mleader` / `at-dim:ai-leader2mleader` | 普通引线转多重引线 |
| bzmc | ✅ | `at-dim:bzmc` / `at-dim:ai-bzmc` | 块名/填充图案名标注 |
| index_name | ✅ | `at-dim:index-name` / `at-dim:ai-index-name` | 图名标注（框/下划线） |
| dim_fix_text | ⬜ **backlog** | — | 修正文字内容与格式（前缀/后缀/公差样式） |
| dim_flip | ⬜ **backlog** | — | 标注文字/箭头翻转（翻转尺寸线方向） |
| dim_trim | ⬜ **backlog** | — | 按边界修剪标注延伸线 |
| dim_win | ⬜ **backlog** | — | 门窗洞口尺寸批量标注 |
| dimpoly | ⬜ **backlog** | — | 多段线逐段标注（与 dim_devide/dim_line 重叠，需按 iMini 行为对齐） |
| dim_axis | ⬜ **backlog** | — | 轴网标注（轴线编号 + 尺寸链，需与 at-arch 轴网联动） |
| dim_wall | ⬜ **backlog** | — | 墙体厚度/墙段标注 |
| qnsy | ⬜ **backlog** | — | 墙身索引（引线 + 索引符号联动） |
| match_MLeader / mleader_mirror / mleader_list | ⬜ **backlog** | — | 引线格式刷 / 镜像 / 统计（统计可先做：按样式/字数汇总） |
| sbpdx | ⬜ **backlog** | — | 索引符号（详图索引圆） |
| indexer* / index_elev | ⬜ **backlog** | — | 剖切索引、索引文本、索引椭圆、标高索引 |

### 8.2 实现要点（供后续维护）

- **标注文字位置只能用 ActiveX**：本 CAD（AutoCAD 24.1 LMS Tech）对 DIMENSION 的 11/70 组码 `entmod`
  无效（静默失败），必须 `(vla-put-TextPosition obj (vlax-3d-point pt))`；封装见
  `at-dim:set-dim-text-pt` / `at-dim:dim-text-pt`。
- **旋转标注的 50 组码必须写在 `AcDbAlignedDimension` 段内**（在 `AcDbRotatedDimension` 标记之前），
  否则被忽略为 0（曾导致竖直标注实测值为 0）。
- **`and`/`or` 只返回 T/nil**（AutoLISP 语义），不能用于取值；需要取值用 `if`，
  位运算缺省值用 `at-dim:dxf0`。
- **`ssget "_C"`/"_W"` 只对当前视图内图元生效**，跨屏幕坐标取不到 → 用 `"_X"` + 距离过滤
  （见 `at-dim:leader-text`）。
- **MULTILEADER 无 `TextLocation` 属性**：文字位置改 10 组码 + `entmod` + `entupd`。
- `at-dim:dim-dir`：仅当实体含 `AcDbRotatedDimension` 时才用 50，否则用 13→14 方向
  （aligned 标注也带 50=0，误用会把竖直标注算成 0）。


## SLdesign 字节码复核新增 ✅ 2026-11-17

- 新增文件：`dim-split.lsp / tolerance.lsp`
- 能力：标注等分（`dimdf`）、尺寸公差查询与标注（`slgc-ccao`）
- 已在 `.55`（AutoCAD 2022 + 天正 T20）实测，`atlisp-lint` / `atlispcc validate` 均通过。

## 论坛需求：对齐标注转线性（✅ 2026-11-28）

- 新增 `dim-convert.lsp`：`at-dim:ai-dim-aligned->rotated` / `dim-aligned->rotated` / `C:DIM2ROT`。
- 只处理 70 低 3 位 = 1 的对齐标注；按自动/水平/垂直重算 50；原位 entmod 失败时重建。
- 待 CAD 实测：`make-aligned` → 转换后 `dim-dir`/`vla-get-Measurement`、文字覆盖与图层样式保留。

## SLdesign P0：标注族扩展（✅ 2026-11-30）

- 新增 `dim-more.lsp`：逐点标注 / 平行线间距 / 角度标注 / 尺寸界线（DIMSE1/2 设置）。
- 角度标注用 `_.DIMANGULAR` 显式点序列；无法出标注时返回 nil，不弹模态框。
- CAD 实测（2026-11-30）：逐点 3 点出 2 个标注（1000/800）；平行线间距 500；角度用 VLA `AddDimAngular`，90°=1.57079633、45°=0.78539816；DIMSE1/2 设置 PASS。

## 2026-12 贱人工具箱坐标类补缺（coord-io.lsp，已完成）

来源：贱人工具箱 6.6 菜单「坐标导出/坐标导入/坐标标注」。

- `at-dim:ai-coord-list` / `ai-coord-export`：取组码 10 坐标，导出
  `点号,X,Y,Z,说明` CSV（说明取文字内容/块名/类型名）。
- `at-dim:ai-coord-import`：按 CSV 建 POINT + 说明文字，表头可缺。
- `at-dim:ai-coord-label`：无交互坐标标注（两条 TEXT，前缀/精度/XY 互换读配置）。
- 交互命令 `@dim:coord-export` / `@dim:coord-import` / `@dim:coord-label`，
  菜单「标注」新增 3 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：3 个图元导出得到
`1,10.000,20.000,0.000,P1` 等 3 行；导入回同一 CSV 生成 3 个 POINT + 3 个文字
（文字偏移 +2h/+h 正确）；`ai-coord-label` 在 (100,200) 输出
`X=200.000` / `Y=100.000`（默认 `@dim:switch-xy`=1 时 XY 互换）。
`at-dim:coord-fmt` 临时置 DIMZIN=0 保留末尾 0，调用后恢复原值。

## 2026-12 标高与里程桩号（station.lsp，已完成）

来源：贱人工具箱 6.6 菜单「标高/里程桩号」。

- `at-dim:ai-elevation`：画倒三角标高符号（3 条线 + 文字），值为字符串或数字。
- `at-dim:ai-station`：沿曲线按间距标注 `K{km}+{m}`，每个桩号带垂直短线，
  文字沿切线方向；`start` 可设起始里程。
- `at-dim:station-str`：里程格式化（`1234.5` → `K1+235`）。
- 交互命令 `@dim:elevation` / `@dim:station`，菜单「标注」新增 2 项；
  `atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：折线 (0,0)-(100,0)-(150,50) 间距 20
得到 9 个桩号 K0+000…K0+160，直线段角度 0、斜段 0.785/0.393；半径 50 的半圆
间距 30 得到 6 个桩号，切线角从 1.571 递增到 4.571；标高符号生成 3 线 + 1 文字。

## 2026-12 贱人工具箱标注类缺口（dim-extra.lsp，已实现，未 CAD 实测）

来源：贱人工具箱 6.6 菜单「选字注释/多点注释/设定原点/标注外形/用字标线/
下料标注/值改EQ/固定值/缩放值/解除关联/值加填充/值加外框/改值颜色/改值字高」。

- 新增 `dim-extra.lsp`：14 个 `at-dim:ai-*` 无交互入口 + 14 个交互命令，
  菜单组「标注2」。全部走形参、失败返回 nil、只用 princ 提示。
- 复用包内既有工具：`at-dim:to-ent-list`（batch-dim）、`at-dim:make-line` /
  `at-dim:curve-length` / `at-dim:curve-dir`（station）、`at-dim:dim-measure` /
  `at-dim:set-dxf` / `at-dim:dim-text-pt` / `at-dim:make-rotated-dim` /
  `at-dim:ensure-layer` / `at-dim:txt-h`（dim-core）、`at-dim:coord-fmt`（coord-io）。
- 新增内部辅助：`at-dim:extra-mktext`、`at-dim:extra-rect`、`at-dim:extra-wipeout`
  （entmake 优先，失败退回 `_.WIPEOUT` 命令）、`at-dim:extra-text-pt`、
  `at-dim:extra-style`、`at-dim:extra-dimtxt`、`at-dim:extra-measure`、
  `at-dim:extra-dim-text`、`at-dim:extra-set-dimtxt`（vla-put-TextHeight，
  失败退回 DIMSTYLE 表 140 组码）。
- `atlisp-lint` 0 error（26 warning 均为 command/entmake 风格类提示）。

待 CAD 实测（ZWCAD 24.1s / AutoCAD 2022）：

1. WIPEOUT entmake 是否被各 CAD 接受（不接受时命令回退是否生效），
   `_.DRAWORDER` 对选择集传参是否正常；
2. `_.DIMDISASSOCIATE` 传选择集后是否全部解除（该命令无逐条返回值）；
3. DIMSTYLE 表记录 `entget`+`entmod` 改 140 组码在 ZWCAD 是否生效（vla 路径通常可用）；
4. 标注 62 组码改的是尺寸线颜色还是文字颜色（需求按文字理解，需实测确认视觉结果）；
5. `_.UCS _O` 在 MCP/脚本调用下是否需要 `"_non"`（已加 `_non`）。

## CAD 实测（2026-12-08）

- 14/14 全部通过（ZWCAD 24.1s）：值 EQ/固定/缩放、颜色、字高、遮罩、外框、解除关联、设定原点、多点注释、引线、外形、下料、用字标线。

## 完善（2026-12-08）

- 遮罩/外框尺寸改为临时 TEXT + textbox 实测（复刻标注文字/样式/字高），宽高比估算更准；实测 200 宽标注得到 15.0×4.375 遮罩。

- 遮罩/外框跟随标注文字旋转角：外框按旋转矩形生成，遮罩按旋转后包围盒放大；实测 30° 旋转标注外框四角正确旋转。

## 补充二（2026-12-08）

- 新增翻转值/值居中/增减值/还原值/值对齐 5 个 ai 入口（菜单「标注3」）：翻转按 13/14 尺寸线镜像文字、居中到尺寸线中点、增减写组码 1、还原写 "<>"、值对齐按首标注 X/Y；CAD 实测 5/5 通过。

## 补充三（2026-12-08）

- 新增半径/直径/弧长标注（VLA AddDimRadial/AddDimDiametric/AddDimArc，不触发命令提示）与标坡度文字；CAD 实测 4/4 通过（三种标注对象生成、坡度文字随线旋转）。

## 补充四（2026-12-08）

- 新增微调标注（文字平移）、指定标样（组码 3）、拉线标注（线+文字）、偏距高程（偏距/高差文字）、修订框（云线多段线）；菜单「标注4」；CAD 实测 5/5 通过（指定标样 ISO-25 生效、云线生成）。

## 补充五（2026-12-08）

- 新增标注Z值、标多段线（逐段 AddDimAligned）、范围标注；引出线/引线复用 leader-note。CAD 实测 3/3 通过。

## 补充十（2026-12-08）

- 新增 `at-dim:ai-dim-break`（DIMBREAK Auto 模式，逐个障碍物执行 command-s），菜单「标注6」。CAD 实测 2 个标注均写入扩展字典（打断数据）。


## P1-3 漏标尺寸检查与块长度标注（dim-audit.lsp，✅ 2026-12-19）

- 新增 `dim-audit.lsp`（已加入 `:FILES`，版本 0.0.38）：
  - `at-dim:dim-coverage (ents tol)`：扫描 LINE/POLYLINE/LWPOLYLINE 直段，与全图
    DIMENSION 13/14 比对（端点匹配或整段落在标注区间内），返回
    `(("missing" . ((p1 p2 length) ...)) ("total" . n) ("covered" . n))`。
  - `at-dim:ai-missing-dims (ents tol)`：无交互返回 `(("missing" . rows) ("count" . n))`，
    rows 为 `(序号 起点 终点 长度)` 字符串行。
  - `at-dim:missing-dims` 交互入口（前 30 条）；容差配置 `@dim:audit-tol`（1e-3）。
  - `at-dim:ai-dim-missing-fix (ents tol offset)` / `at-dim:missing-dims-fix`：
    为漏标线段批量补标（复用 straight-scan / make-dim-for-seg），处理锁定层、去重、
    UNDO Begin/End。
  - `at-dim:ai-label-block-lengths (ents layer)`（别名 `at-dim:ai-block-length-dims`）：
    属性块长度文字（标签 `长度/L/LENGTH/节点长度/E1/E2`），在包围盒中心写 TEXT，
    图层配置 `@dim:label-layer`；交互 `at-dim:label-block-lengths`。
  - 菜单组「标注检查」加入字面量项：漏标尺寸检查 / 漏标批量补标 / 块长度文字标注。
- 状态：`atlisp-lint` 0 error；未 CAD 实测。

## P1：节点长度真实尺寸标注/核对（node-dims.lsp，✅ 2026-12-19）

- 新增 `node-dims.lsp`（已加入 `:FILES`，版本 0.0.39）：
  - `at-dim:ai-node-length-dims (ents opts)`：为带长度属性（`L/长度/LENGTH/节点长度`）的块创建真实
    `DIMENSION`；有端点坐标属性 `E1X/E1Y/E2X/E2Y`（或 `X1/Y1/X2/Y2`、合并点对 `E1/E2`）时按
    坐标（结合块插入点/旋转/比例变换）建标注，否则按 `entity:getbox` 包围盒水平/竖直较长边；
    `opts` 字符串键 `offset/mode/layer/use-attr`；整体 UNDO Begin/End；返回 ename 列表。
  - `at-dim:ai-node-dim-audit (ents opts)`：核对属性 L 与实际标注（13/14 端点匹配，或标注落在
    包围盒内且长度一致）或几何跨度，返回 `total/missing/mismatch/ok`；rows 含
    `ename/handle/attr/measured/expected`；`opts` 支持 `tol`（默认 `@dim:audit-tol`）与
    `fix`（缺标时自动补标后再核对）。
  - 交互入口：`at-dim:node-length-dims`（选块/回车全图 → 输入偏移）、`at-dim:node-dim-audit`
    （选块/回车全图 → 打印统计与明细）。
  - 菜单「标注检查」用 `@:add-menu` 追加字面量项：节点长度标注 / 节点长度核对。
  - 复用 `dim-audit.lsp`（`audit-attribs/audit-att-val/audit-attribs/audit-dims/...`）与
    `batch-dim.lsp`（`make-dim-for-seg/norm-offset/norm-mode/to-ent-list`）及 `dim-core.lsp`
    （`set-dxf/ensure-layer/undo-begin/undo-end`）。
- 状态：`atlisp-lint` 0 error；未 CAD 实测。

## 论坛需求：标注命令图层自动切换（dim-layer-auto.lsp，2026-12-25 ✅）

- 新增 `dim-layer-auto.lsp`（已加入 `:FILES`，版本 0.0.39 → 0.0.40）：
  - 配置 `@dim:auto-layer ""` / `@dim:auto-layer-suffix "-DIM"` / `@dim:auto-layer-enabled nil`。
  - `@dim:auto-layer-enable` / `disable` / `toggle` 与 `c:dim-auto-layer-on/off/toggle`；
    菜单「标注」加「标注换层开关」（`c:dim-auto-layer-toggle`）。
  - 单命令反应器同时挂 `:vlr-commandWillStart` 与 `:vlr-commandEnded` /
    `:vlr-commandCancelled` / `:vlr-commandFailed`，覆盖 DIMLINEAR/DIMALIGNED/
    DIMANGULAR/DIMARC/DIMRADIUS/DIMDIAMETER/DIMORDINATE/DIMCENTER/DIM/QDIM，
    命令名去 `_./-` 前缀并大写匹配；普通命令不切换。
  - 命令开始时保存 `CLAYER`，按 `@dim:auto-layer`（非空优先）或 `当前层+后缀`
    计算目标层（当前层已带后缀不追加），不存在时 `layer:make`/entmake 建层；
    命令结束/取消/失败恢复原层；`*at-dim:auto-switched*` 防嵌套重入。
  - `@:set-config` 不保存 nil，关闭时写入 `""`，启用状态以反应器存在/非空配置判断。
- CAD 实测（2026-12-25，AutoCAD 24.1s，MCP eval_lisp_with_result，空白 Drawing1）：
  - 默认后缀：`CLAYER=WALL` 执行 `_.DIMLINEAR` → 新 DIMENSION 组码 8=`WALL-DIM`，
    `WALL-DIM` 自动创建，命令结束后 `(getvar "CLAYER")` 恢复 `WALL`。
  - 显式层：`@dim:auto-layer="DIM-TEST"` 时 DIMENSION 落在自动创建的 `DIM-TEST`，
    命令结束 `CLAYER` 仍恢复 `WALL`。
  - 取消/结束/普通命令：直接触发 `at-dim:auto-cmd-start/end` 的 DIMLINEAR 回调
    切换 `WALL-DIM` 后恢复 `WALL`；`LINE` 回调不切换；关闭后 DIMLINEAR 落 `WALL`。
  - 重复 enable 反应器数量不增加；enable/disable/toggle 与三个交互命令存在；
    `at-dim:--target-layer` WALL→WALL-DIM、WALL-DIM→WALL-DIM、0→0-DIM；
    `at-dim:--ensure-layer` 支持空格中文层名，空层名返回 nil 不抛错。
  - 测试实体与图层已清理（当前 Drawing1 0 实体）；`./validate-all.sh at-dim --no-audit` 0 error。

## 论坛需求：炸开尺寸还原（dim-restore.lsp，2027-01-01 ✅）

来源：明经论坛新主题《炸碎尺寸还原》（thread-195805，正文未抓取，按标题最小需求落地）。

- 新增 `dim-restore.lsp`（已加入 `:FILES`，版本 0.0.41 → 0.0.42）：
  - `at-dim:ai-restore-exploded-dim (ents opts)`：AI 无交互入口，`ents` 可为选择集/单个
    ename/ename 列表；`opts` 支持 `("layer" . 图层)`、`("keep-text" . T)`；返回新
    DIMENSION ename 列表，失败/无匹配返回 nil，并 princ 汇总恢复/跳过数量。
  - `at-dim:restore-exploded-dim`：交互入口，`ssget` 选炸开图元 → 调 AI 入口 → 打印
    恢复/跳过数量；菜单「标注增强」加「炸开尺寸还原」。
  - 支持两种炸开形态：直接散图元（LINE/LWPOLYLINE/SOLID/小箭头块 INSERT/TEXT/MTEXT）
    与 `*D...` 匿名块 INSERT（读块定义图元按 INSERT 变换，不修改块定义，成功后只删
    INSERT）。
  - 识别：数值文字为线索，按图层 + 包围盒邻近性连通分组；组内最长 LINE/LWPOLYLINE 段
    为尺寸线，两条近似平行且与尺寸线相交的尺寸界线求交点得 p1/p2，文字插入点为 txtpt；
    近水平/垂直用 `at-dim:make-rotated-dim`（0 或 π/2），其余用 `at-dim:make-aligned`。
  - 属性沿用原图层/颜色/线型/文字样式（或 `layer` 覆盖并自动建层）；`keep-text` 为 T 且
    原文字与实测显示不同则写组码 1（如 `L=100`），默认组码 1 为空按实测显示。
  - 创建失败不删除任何原图元；成功后只删除已消费图元；整体走 `at-dim:undo-begin` /
    `at-dim:undo-end` 单次 UNDO 分组。
  - 范围限制：仅水平/垂直/旋转线性标注与对齐标注；角度/半径/直径/坐标标注不在本期，
    识别不了跳过计数且不删除。
- CAD 实测（2027-01-01，AutoCAD 24.1s via atlisp-mcp eval_lisp_with_result）：
  - 线性：DIM-TEST 100 水平标注 EXPLODE 后还原 1 个 DIMENSION，42=100.0、8=DIM-TEST，
    原 6 散图元删除。
  - 对齐 30° + 原文字 `L=100`：还原 42=100.0、方向 0.523599、keep-text T 时组码 1=`L=100`，
    默认组码 1 为空。
  - 多组与保护：两个相距较远线性标注 + 无关 LINE/TEXT → 返回 2 个 DIMENSION（42 均 100.0），
    无关 LINE/TEXT 原 ename 存活。
  - 匿名块 `*D3` INSERT（含 LINE/SOLID/MTEXT/POINT）→ 返回 1 个 DIMENSION、42=100.0、
    8=DIM-TEST，原 INSERT 删除，块定义未改。
  - 异常：空选择集、普通 LINE+TEXT(100)、碎图元 → nil，实体数量/句柄不变，无未捕获错误。
  - 补充：垂直标注还原 42=100.0、方向 1.5708，`layer` 覆盖自动建层 `DIM-OVR`；
    回归 `at-dim:ai-dim-reassoc` 对完整 DIMENSION 仍返回 1 并恢复组码 1 为 `100`。
- 说明：MCP 的 eval_lisp_with_result 自带外层 UNDO Begin/End 包装，无法在该通道内单独
  验证一次 `U` 的回退效果；代码按仓库既有 `at-dim:undo-begin/undo-end` 模式整体分组，
  交互命令在真实 CAD 命令行/菜单执行时一次 `U` 回退整组新建与删除。
- 状态：`./validate-all.sh at-dim --no-audit` 0 error。
