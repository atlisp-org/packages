# at-wrap PLAN

> 线束包覆材料绘制（P1，0.1.0 基础版）。参考 HTDZCX 的 PVC花缠/绒布花缠/波纹管/
> 闭口波纹管/海绵/袖套功能，抽象为通用“沿曲线包覆带”工具（独立实现）。

## 已完成（0.1.0）

- [x] **曲线几何**（`wrap-geom.lsp`）：
  - `at-wrap:curve-points (ent step)`：LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE
    按步长采样；闭合曲线不重复末点。
  - `at-wrap:curve-length (ent)`：LINE 距离、圆/弧半径角度、多段线/样条 vlax 优先、
    失败按顶点兜底（ZWCAD 兼容，不用 `vlax-curve-isCurve`）。
  - `at-wrap:sub-curve-points (ent start end step)`：按距离区间截取点表。
  - `at-wrap:offset-points (pts width side)`：折线两侧偏移 width/2，斜接限制 miter=4，
    side 支持 left/right/both。
  - `at-wrap:tangent-at` / `side-point`：局部切向与法向偏移点（纹理定位用）。
- [x] **包覆带绘制**（`wrap.lsp`）：
  - `at-wrap:ai-strip (ent width opts)`：双线边界 LWPOLYLINE + 两端封口线，
    opts 支持 layer/color/linetype/side/start/end/style/interval/width；
    side=left/right 单侧；style=tube 加中线、spiral 加斜向缠绕线。
  - `at-wrap:ai-draw (ent kind opts)`：kind 支持 pvc/cloth/corrugated/
    closed-corrugated/sponge/tube，按类型设置默认图层/颜色/线型/样式；
    pvc 交替斜线、cloth 横线、波纹管横线、闭口波纹管中线+横线、海绵双线、通用管中线；
    整体 UNDO Begin/End + vl-catch-all 保护；创建图元写入 AT-WRAP xdata 材料标记。
  - 支持沿直线、多段线、圆弧、圆、样条；start/end 截取包覆段。
- [x] **统计**（`wrap-bom.lsp`）：
  - `at-wrap:ai-length-summary (ents)`：按图层/DXF 类型汇总数量与长度（行 alist 表）。
  - `at-wrap:ai-wrap-bom (ents key-field)`：按图层/类型/线型分组计数（缺省图层）。
  - `at-wrap:ai-wrap-bom-table (ents pt key-field)`：lazy require at-stat/table 落表，
    失败返回 nil。
- [x] **菜单**：`线束包覆`（PVC花缠/绒布花缠/波纹管/闭口波纹管/海绵/袖套/通用管/包覆材料统计），
  字面量 `@:add-menus`，交互入口 `entsel/getdist/getstring`。
- [x] README / PLAN / 纯逻辑 `test.lsp`（不加入 `:FILES`）；`atlisp-lint` 0 error。

## 后续扩展

- [x] P1 交互预览：选曲线后动态显示带宽/纹理（`ui:dyndraw`），确认后生成。
  - `at-wrap:preview (ent kind opts)`：用 `at-wrap:draw-impl` 生成临时包覆带+纹理，
    交给 `ui:dyndraw` 随光标预览（左键确认返回 T、右键/ESC 取消返回 nil），
    预览结束统一删除临时图元；缺少 `ui:dyndraw` 或预览失败时跳过预览不阻塞生成。
  - `at-wrap:cmd-draw` 在输入宽度/侧向/图层/间距后先调用预览，确认后再 `ai-draw`
    在曲线上正式生成。
- [x] P1 真实闭口波纹管节距波纹：用多段圆弧/蛇形短线表现波纹节，而非直线横线。
  - `at-wrap:ripple-points` 纯逻辑生成跨带方向的蛇形点表（沿切向正弦起伏，
    幅值 `min(带宽*8%, 节距*25%)`，8 段 2 周期）；`at-wrap:ripple-lines` 按节距
    生成波纹节 LWPOLYLINE（最多 2000 条），`closed-corrugated` 纹理改用该模式，
    带边界/中线/封口/UNDO/xdata 契约不变；`test.lsp` 补充波纹点表自测。
- [x] P1 材料用量换算：按带宽/厚度/节距换算面积、重量或米数（配置材料密度/单价）。
  - 配置 `@wrap:thickness` / `@wrap:pitch` / `@wrap:density` / `@wrap:price`。
  - `at-wrap:calc-usage` 纯逻辑换算（节距 >0 按螺旋缠绕折算带材长度），
    `at-wrap:ai-material-usage` 按材料分组输出带长/米数/面积/重量/金额，
    `at-wrap:cmd-usage` 交互汇总并可插入用量统计表。
- [x] P1 支持 ELLIPSE / HELIX 曲线（采样与偏移）。
  - `at-wrap:curve-p` 支持 ELLIPSE / HELIX；`closed-p` 识别整椭圆（起止参数 0~2π）。
  - ELLIPSE 增加纯逻辑兜底：`ellipse-data`（解析中心/长短轴/参数范围）、
    `ellipse-point`（参数方程）、`ellipse-arc-length`（512 段弧长积分）、
    `ellipse-point-at-dist`（按弧长定位）；HELIX 兜底解析 AcDbHelix 之前的
    SPLINE 控制点按折线采样；vlax-curve 可用时优先使用。
  - 采样点沿用既有偏移/包覆带/纹理/统计管线，`ai-strip`/`ai-draw`/预览/用量统计
    对椭圆与螺旋线一致生效；`test.lsp` 补充椭圆取点与周长近似自测。
- [ ] P2 三维曲线：Z 变化路径的包覆带（当前偏移在 XY 平面按切向法线，Z 沿用原曲线点）。
- [x] P2 包覆带与既有图元碰撞/重叠检测（同图层重复绘制提示）。
  - 纯逻辑几何（`wrap-geom.lsp`）：`seg-intersect-p` / `pt-seg-dist` / `seg-dist` /
    `pts-box` / `boxes-hit-p` / `poly-segs` / `segs-collide-p` / `polys-collide-p` /
    `pts-near-poly-p`（包围盒粗筛 + 线段相交/距离容差 + 双侧包覆带内区域判定）。
  - 检测入口 `at-wrap:ai-overlap-check (ent kind opts)`：按待绘制包覆带边界与目标
    图层既有曲线图元比对，命中返回 `count/layer/entities` alist，无重叠返回 nil；
    `opts` 支持 `tolerance`（默认 `1e-4`）；只检测不修改图纸。
  - `at-wrap:ai-draw` / 批量包覆绘制前自动检测，命中时 `princ` 打印同图层重复绘制
    提示但不阻断（`opts "check-overlap"` 为 `off`/`0` 可关闭）；交互入口
    `at-wrap:cmd-draw` 命中时打印重叠数量并确认 `[Y/n]`（回车默认继续）。
  - `test.lsp` 补充纯逻辑碰撞几何断言与 CAD 集成断言（同图层包覆命中、远离曲线不误报）。
- [x] P2 CAD 真机实测：ARC/CIRCLE/SPLINE、闭合多段线的边界/纹理/UNDO 分组验证。
  - `test.lsp` 新增 `at-wrap:test-cad` CAD 集成自测：创建 ARC/CIRCLE/SPLINE/闭合多段线，
    校验边界数量与闭合标志/偏移半径、纹理数量、AT-WRAP xdata、单次 UNDO 撤销整组新建
    图元且源曲线保留，结束后清理临时图元。
  - 真机（Platform: AutoCAD, Version 24.1s (LMS Tech)）实测通过：纯逻辑
    `(at-wrap:test-run)` 36/0，CAD 集成 `(at-wrap:test-cad)` 22/0（ARC 11 图元 /
    CIRCLE 27 / SPLINE 9 / 闭合多段线 PVC 21、闭口波纹 22，均一次 UNDO 全部撤销）。
  - 实测顺带修复：`at-wrap:range` 区间判断反写导致绘制恒返回 nil、`ellipse-point` /
    `ellipse-arc-length` 绑定保留符号 `t` 导致加载失败、`integerp` 在目标 CAD 不可用、
    闭合曲线采样重复末点导致接缝斜接半径失真。
- [x] P2 批量包覆：一次选择多条曲线按同一配置生成，并汇总材料表。
  - 无交互入口 `at-wrap:ai-batch-draw (ents kind opts)`：选择集/ename/ename 表自动
    过滤非曲线，整体一个 UNDO 分组，共用同一配置逐条生成，返回
    `kind/drawn/skipped/curves/entities/usage` alist（`usage` 按总长度换算米数/面积/重量/金额）。
  - 交互入口 `at-wrap:cmd-batch-draw (kind)`（菜单「批量包覆」，kind 可回车选）；
    一次选择多条曲线，只输入一次宽度/偏移侧/图层/间距，生成后打印用量汇总并可插入
    「包覆材料汇总」表（`at-wrap:usage-table`，lazy 依赖 at-stat/table）。
  - `test.lsp` 的 CAD 集成自测补充双曲线批量生成、用量汇总与 UNDO 分组断言。

## 已知限制

- 偏移采用折线近似（采样步长 = 区间长度/64，最多 2000 点），圆弧/样条为近似折线；
  大半径圆弧如需精确偏移可增大采样密度（后续可加 `@wrap:sample-count` 配置）。
- `sponge` 仅双线带，无内部纹理；`corrugated` 默认线型 `DASHED` 在图纸未加载该线型时
  自动退回随层。
- `ai-wrap-bom` 统计的是图元实体数量（边界/纹理/封口各算一个），如需只统计包覆段数量，
  可按图层过滤或后续增加按 xdata 去重统计。
- 纹理线为实体 LINE，数量随曲线长度/间距增长（已限制单次最多 2000 条）。
- 表格绘制依赖 `at-stat:make-table` 或 `table:make`，均不可用时返回 nil。
