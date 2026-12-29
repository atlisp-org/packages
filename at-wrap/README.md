# at-wrap — @线束包覆

沿曲线绘制包覆材料（PVC 花缠 / 绒布花缠 / 波纹管 / 闭口波纹管 / 海绵袖套 / 通用管），
并统计包覆长度与物料数量（基础版 0.1.0）。

支持曲线：`LINE`、`LWPOLYLINE`、`POLYLINE`、`ARC`、`CIRCLE`、`SPLINE`、`ELLIPSE`、`HELIX`。
不依赖 `vlax-curve-isCurve`（ZWCAD 兼容），按 DXF 类型判断曲线。

## 菜单命令

菜单名：`线束包覆`

| 菜单项 | 函数 | 说明 |
|--------|------|------|
| PVC花缠 | `(at-wrap:cmd-draw "pvc")` | 沿曲线双线包覆 + 带内交替斜线纹理 |
| 绒布花缠 | `(at-wrap:cmd-draw "cloth")` | 沿曲线双线包覆 + 带内横向纹理 |
| 波纹管 | `(at-wrap:cmd-draw "corrugated")` | 双线 + 两端封口 + 波节横线 |
| 闭口波纹管 | `(at-wrap:cmd-draw "closed-corrugated")` | 双线 + 两端封口 + 中线 + 蛇形波纹节 |
| 海绵/袖套 | `(at-wrap:cmd-draw "sponge")` | 双线带 |
| 通用管 | `(at-wrap:cmd-draw "tube")` | 双线 + 两端封口 + 中线 |
| 批量包覆 | `(at-wrap:cmd-batch-draw nil)` | 一次选多条曲线、同一配置批量生成，并汇总材料表 |
| 包覆材料统计 | `(at-wrap:cmd-stats)` | 选择对象 → 长度汇总，可选插入物料统计表 |
| 材料用量换算 | `(at-wrap:cmd-usage)` | 选对象 → 输入带宽/厚度/节距/密度/单价 → 汇总米数/面积/重量/金额，可选插表 |

交互流程：`entsel` 选曲线 → `getdist` 输入带宽 → `getstring` 选偏移侧/图层 →
`getdist` 输入纹理间距（回车自动）→ `ui:dyndraw` 动态预览带宽/纹理
（左键确认，右键/ESC 取消）→ 确认后在曲线上正式生成。

批量包覆流程：`(at-wrap:cmd-batch-draw kind)`（kind 留空时命令行选择材料类型）→
`ssget` 一次选择多条曲线 → 只输入一次带宽/偏移侧/图层/纹理间距 →
逐条按同一配置生成（整体一个 UNDO 分组）→ 打印长度/米数/面积/重量/金额汇总，
可选指定插入点生成「包覆材料汇总」表格。

## 材料类型默认样式

| kind | 图层 | 颜色 | 默认线型 | 带内纹理 |
|------|------|------|----------|----------|
| `pvc` | `WRAP-PVC` | 1 | Continuous | 交替斜线（zigzag） |
| `cloth` | `WRAP-CLOTH` | 6 | Continuous | 横线（cross） |
| `corrugated` | `WRAP-CORR` | 4 | DASHED | 波节横线（cross） |
| `closed-corrugated` | `WRAP-CORR-CLOSED` | 4 | Continuous | 中线 + 蛇形波纹节（LWPOLYLINE） |
| `sponge` | `WRAP-SPONGE` | 3 | Continuous | 无 |
| `tube` | `WRAP-TUBE` | 7 | Continuous | 中线 |

说明：默认线型为 `DASHED` 但图纸中未加载该线型时自动省略（随层）；
图层不存在时自动创建；创建的图元写入 `AT-WRAP` xdata 材料类型标记。

## AI 调用

无交互入口（agent 通过 MCP `eval_lisp` 调用；不弹模态框，提示只用 `princ`）：

| 函数 | 参数 | 返回 | 说明 |
|------|------|------|------|
| `at-wrap:curve-points` | `ent step` | 三维点表 / nil | 按步长采样曲线（闭合曲线不重复末点） |
| `at-wrap:curve-length` | `ent` | 实数 / nil | 曲线长度（LINE 距离、圆/弧按半径角度、多段线/样条 vlax 优先） |
| `at-wrap:sub-curve-points` | `ent start end step` | 三维点表 / nil | 截取曲线上距离区间 `[start,end]` 的点表 |
| `at-wrap:offset-points` | `pts width side` | 点表 / `(左表 右表)` / nil | 折线两侧偏移 `width/2`，斜接限制 miter=4 |
| `at-wrap:ai-strip` | `ent width opts` | ename 表 / nil | 绘制双线边界 LWPOLYLINE + 两端封口线（可加中线/斜线） |
| `at-wrap:ai-draw` | `ent kind opts` | ename 表 / nil | 按材料类型绘制包覆（含纹理），整体 UNDO 分组 |
| `at-wrap:ai-batch-draw` | `ents kind opts` | 结果 alist / nil | 多条曲线按同一配置批量包覆，返回成功/跳过条数、图元表与用量汇总行 |
| `at-wrap:ai-overlap-check` | `ent kind opts` | 结果 alist / nil | 检测待绘制包覆带与同图层既有图元的碰撞/重叠（同图层重复绘制提示），命中返回 `count/layer/entities`，无重叠 nil |
| `at-wrap:preview` | `ent kind opts` | T / nil | 交互预览（`ui:dyndraw`）：左键确认 T，右键/ESC 取消 nil；缺 `ui:dyndraw` 跳过返回 T |
| `at-wrap:ai-length-summary` | `ents` | 行 alist 表 / nil | 按图层/DXF 类型汇总数量与长度 |
| `at-wrap:ai-wrap-bom` | `ents key-field` | `((值 . 计数) ...)` / nil | 按字段分组计数（缺省按图层） |
| `at-wrap:ai-wrap-bom-table` | `ents pt key-field` | 表格 ename / nil | 调用 `at-stat:make-table` / `table:make` 落表（lazy） |
| `at-wrap:calc-usage` | `length width thickness pitch density price price-unit` | alist / nil | 纯逻辑用量换算：带材长度/米数/面积/体积/重量/金额 |
| `at-wrap:ai-material-usage` | `ents opts` | 行 alist 表 / nil | 按材料分组换算米数、面积、重量、金额（opts 可覆盖带宽/厚度/节距/密度/单价/计价单位） |

材料用量配置（`@:define-config`）：`@wrap:thickness`（默认 1.0 mm）、
`@wrap:pitch`（默认 0，>0 按螺旋缠绕折算带长）、`@wrap:density`（默认 1.0 g/cm³）、
`@wrap:price`（默认 0，元/千克或按 `price-unit`）。面积 = 带材长度 × 带宽，
重量 = 面积 × 厚度 × 密度（g/cm³），单价单位支持 `kg` / `m2` / `m`。

`ents` 参数可为：选择集 / ename / ename 表。

### opts（字符串键 alist）

| 键 | 取值 | 说明 |
|----|------|------|
| `"layer"` | 图层名 | 覆盖材料默认图层（不存在自动创建） |
| `"color"` | 整型颜色号 | 覆盖默认颜色 |
| `"linetype"` | 线型名 | 线型不存在时自动省略 |
| `"side"` | `"both"` / `"left"` / `"right"` | 偏移侧；`both` 生成双线与封口 |
| `"start"` | 实数距离 | 曲线起点距离（截取包覆段） |
| `"end"` | 实数距离 | 曲线终点距离（截取包覆段） |
| `"style"` | `"wrap"` / `"tube"` / `"spiral"` | 带样式：tube 加中线，spiral 加斜向缠绕线 |
| `"interval"` | 正实数 | 纹理/波节间距；缺省取配置或带宽 |
| `"width"` | 正实数 | 包覆带宽度（`ai-strip`/`ai-draw`/交互时可用） |
| `"check-overlap"` | `"on"` / `"off"` / `0` | 绘制前是否检测同图层碰撞/重叠并提示（默认开启；仅提示不阻断，`off`/`0` 关闭） |
| `"tolerance"` | 非负实数 | 重叠检测线段距离容差（默认 `1e-4`） |

`key-field` 支持 `"layer"`（默认）、`"type"`（材料类型/DXF 类型）、`"dxftype"`、
`"linetype"`，以及中文别名 `图层`/`类型`/`材料`/`线型`。

```lisp
;; 沿直线/圆弧/样条画 PVC 花缠
(at-wrap:ai-draw (car (entsel)) "pvc" nil)

;; 截取 100~500 段画波纹管，宽 120，纹理间距 80
(at-wrap:ai-draw curve "corrugated"
                 '(("width" . 120.0) ("interval" . 80.0)
                   ("start" . 100.0) ("end" . 500.0)))

;; 只画左侧单边界
(at-wrap:ai-strip curve 80.0 '(("side" . "left") ("layer" . "WRAP-AUX")))

;; 曲线采样与截取
(at-wrap:curve-length curve)
(at-wrap:curve-points curve 50.0)
(at-wrap:sub-curve-points curve 100.0 400.0 25.0)
(at-wrap:offset-points '((0 0) (100 0)) 20 "both")

;; 统计
(at-wrap:ai-length-summary (ssget))
(at-wrap:ai-wrap-bom (ssget) "layer")
(at-wrap:ai-wrap-bom-table (ssget) '(0 0 0) "layer")

;; 材料用量换算（厚度 1.5mm，密度 1.4 g/cm³，单价 25 元/kg）
(at-wrap:ai-material-usage (ssget)
  '(("width" . 100.0) ("thickness" . 1.5) ("pitch" . 80.0)
    ("density" . 1.4) ("price" . 25.0) ("price-unit" . "kg")))
(at-wrap:calc-usage 1000.0 100.0 1.0 0.0 1.4 25.0 "kg")

;; 批量包覆：多条曲线共用配置，返回结果 alist（含 usage 汇总）
(at-wrap:ai-batch-draw (ssget) "pvc"
  '(("width" . 80.0) ("interval" . 40.0)))
```

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `@wrap:width` | `100.0` | 默认包覆带宽度（绘图单位） |
| `@wrap:layer` | `""` | 图层覆盖；空=按材料类型默认图层 |
| `@wrap:linetype` | `""` | 线型覆盖；空=按材料类型默认线型 |
| `@wrap:interval` | `0.0` | 纹理/波节间距；0=自动（取带宽） |

## 几何处理说明

- 曲线长度：`LINE` 取两端距离；`ARC`/`CIRCLE` 按半径与扫掠角计算；
  `LWPOLYLINE`/`POLYLINE`/`SPLINE`/`ELLIPSE`/`HELIX` 优先 `vlax-curve-getDistAtParam`，
  失败时退回顶点折线长度或椭圆参数弧长积分。
- 曲线取点：优先 `vlax-curve-getPointAtDist`，失败时按 DXF 数据兜底
  （直线线性插值、圆弧极坐标、椭圆参数方程弧长定位、多段线/样条/螺旋线折线行走）。
- 偏移：折线逐段求左法线，顶点用相邻法线平分线斜接，斜接长度限制为
  4 倍偏移距离（miter limit=4）；闭合曲线按闭合顶点循环斜接。
- 纹理按距起点的绝对距离步进（`interval`），沿曲线局部切向定位，
  因此圆弧/样条上的纹理随曲线转向。
- 闭口波纹管的波纹节由 `at-wrap:ripple-lines` 生成：每节为跨带方向的
  蛇形多段线（沿切向正弦起伏，8 段 2 周期，幅值取带宽 8% 与节距 25% 的较小值），
  替代直线横线；点表生成由纯逻辑 `at-wrap:ripple-points` 完成。
- 失败统一返回 `nil` 并用 `princ` 输出原因；`ai-draw` 整体包在
  `_.UNDO Begin/End` 中并用 `vl-catch-all-apply` 保护。
- 碰撞/重叠检测：绘制前按待绘制包覆带的边界线段与带内区域，与目标图层上既有
  曲线图元（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE/HELIX）做包围盒
  与线段距离比对（纯逻辑 `seg-dist` / `polys-collide-p` / `pts-near-poly-p`）。
  `ai-draw` / 批量包覆命中时打印同图层重复绘制提示但继续生成；交互式 `cmd-draw`
  命中时提示重叠数量并询问是否继续（回车默认继续）。可用 `ai-overlap-check`
  单独查询，`opts` 的 `"check-overlap"` 可关闭提示。

## 自测

纯逻辑自测（不依赖 CAD 图元/交互，不加入包 `:FILES`）：

```lisp
(load "at-wrap/test.lsp")
(at-wrap:test-run)   ; => T 全部通过
```

CAD 真机集成自测（在当前图纸创建 ARC/CIRCLE/SPLINE/闭合多段线并验证边界、纹理、
xdata 与 UNDO 分组，结束后自动清理临时图元）：

```lisp
(at-wrap:test-cad)   ; => T 全部通过
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `wrap-geom.lsp` | 曲线长度/采样/截取、法线偏移、选项读取 |
| `wrap-bom.lsp` | 长度汇总、物料分组、统计表落表、材料类型读取 |
| `wrap.lsp` | 配置、菜单、图元创建、包覆带/纹理/ai-draw、交互入口 |
| `test.lsp` | 纯逻辑自测（不加入 `:FILES`） |

## 依赖

- `base`
- `at-stat` / `table`（可选，`ai-wrap-bom-table` 时 lazy require）

## 安装

在 CAD 命令行执行：

```
@I at-wrap
```

或：

```
(@:package-install "at-wrap")
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.1.0
- **分类**: 电气
- **开源**: 否
