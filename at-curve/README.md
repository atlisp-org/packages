# @lisp curve

曲线相关工具集，提供曲线测量、优化、连接、标注等功能。

## 功能特性

### 曲线工具菜单

| 命令 | 说明 |
|------|------|
| 曲线配置 | 打开 @curve 配置对话框 |
| 双线互连 | 选择两条线，从最近端点连接成一条 |
| 优化多段线 | 优化多段线顶点，当连续多点共线或共圆时减少顶点 |
| 平滑路口 | 根据设定的转弯半径和道路转角范围，平滑道路的转角 |
| 曲线面积 | 标注闭合曲线的面积 |
| 曲线长度 | 在曲线中点标注曲线的长度 |
| 每段长度 | 标注曲线的每段长度 |
| 长度表格 | 生成曲线段号/长度/累计长表格，可按图层或块分组 |
| 垂线缺口 | 在丁字线交点处生成缺口 |
| 45° 斜接 | 在两条直线/多段线直段的交点处生成二维斜接缝，支持批量 |
| 连线端点 | 连接线端点 |
| 统计线长 | 分类汇总曲线的长度 |
| 单线变双 | 将单线双向偏移成双线 |
| 两线中线 | 选择两条近似平行曲线，按弧长采样生成中线 |
| 交点编号 | 一条曲线上与其他多段线的交点进行递增编号 |
| 排线相连 | 用水平及垂直路径线连接原物体到目标物体 |
| 样条转多段 | 将样条曲线转换为多段线 |
| lw转3D | 将二维多段线转化为三维多段线 |

### 曲线工具2菜单

| 命令 | 说明 |
|------|------|
| 检查闭合 | 检查曲线端点闭合情况 |
| 清闭合标志 | 清除闭合检查标记 |
| 按序号连点 | 按编号顺序连接点 |

## 函数列表

| 函数 | 说明 |
|------|------|
| `at-curve:setup` | 打开 @curve 配置对话框（`@curve:setup` 兼容别名保留） |
| `at-curve:join` | 选择两条线，从最近端点连接成一条 |
| `at-curve:area` | 标注闭合曲线的面积 |
| `at-curve:length` | 在曲线中点标注曲线的长度 |
| `at-curve:per-length` | 标注曲线的每段长度，可选落长度表 |
| `at-curve:length-table` | 交互生成长度表（段号/长度/累计长，可按图层或块分组） |
| `at-curve:ai-length-table` | 无交互生成长度表，返回表格 ename |
| `at-curve:notch` | 在丁字线交点处生成缺口 |
| `at-curve:miter` | 交互生成 45° 二维斜接，支持成对选择和框选批量 |
| `at-curve:ai-miter` | 无交互斜接入口，返回接缝线图元名 |
| `at-curve:link-end` | 连接线端点 |
| `at-curve:stat` | 分类汇总曲线的长度 |
| `at-curve:dualline` | 将单线双向偏移成双线 |
| `at-curve:inters-number` | 一条曲线上与其他多段线的交点进行递增编号（`@curve:inters-number` 兼容别名保留） |
| `at-curve:link-obj` | 用水平及垂直路径线连接原物体到目标物体（`@curve:link-obj` 兼容别名保留） |
| `at-curve:spline2lwpl` | 将样条曲线转换为多段线（`@curve:spline2lwpl` 兼容别名保留） |
| `at-curve:menu-lw2pl` | 将二维多段线转化为三维多段线（`@curve:menu-lw2pl` 兼容别名保留） |
| `at-curve:lw-to-3d` | 将 lwpolyline 转为 3D polyline |
| `at-curve:optimize-lwpl` | 优化多段线顶点 |
| `at-curve:fillet` | 路口圆角（内部函数） |
| `at-curve::label` | 内部标注原语：建文本、颜色 1、套用文字样式 |
| `at-curve:fillet-road` | 平滑道路的转角 |
| `at-curve:noclosed-endpt` | 检查曲线端点闭合情况 |
| `at-curve:rm-flagpts` | 清除闭合检查标记 |
| `at-curve:join-by-number` | 按编号顺序连接点 |

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@curve:types` | `*POLYLINE,circle,arc,ellipse,spline,region` | 可操作的曲线的图元类型 |
| `@curve:dualline-width` | `120.0` | 单线变双线的默认宽度 |
| `@curve:dualline-closed` | `0` | 单线变双线后封口形式，0:不封口，1:直线，2:半圆 |
| `@curve:dualline-keep-original` | `0` | 单线变双后保留原线属性，0:原线改 DASHDOT 红色，1:保留原线属性 |
| `@curve:text-style` | `""` | 面积/长度标注文字样式，空=跟随当前样式 |
| `@curve:per-length-table` | `0` | 每段长度标注后是否输出长度表：0 仅标注，1 落表不分组，2 按图层分组，3 按块分组 |
| `@curve:midline-tol` | `0.001` | 中线共线中间点剔除容差 |
| `@curve:midline-layer` | `""` | 中线图层，空=当前图层 |
| `@curve:notch-type` | `0` | 生成缺口的默认类型，0 楔形，1 圆弧 |
| `@curve:notch-width` | `80` | 生成缺口的默认宽度 |
| `@curve:notch-height` | `50` | 生成缺口的默认深度 |
| `@curve:miter-leg` | `100.0` | 45° 斜接的默认退距 |
| `@curve:miter-tol` | `0.01` | 批量斜接时判定交点落在直段上的容差 |
| `@curve:optimize-angle` | `0.001` | 可优化多段线的夹角差 |
| `@curve:radius` | `30.0` | 自动圆角的半径 |
| `@curve:maxlength-corner` | `80.0` | 自动圆角的原始倒角最大线长 |
| `@curve:max-angle` | `110.0` | 自动圆角的道路转角最大角度 |
| `@curve:min-angle` | `70.0` | 自动圆角的道路转角最小角度 |
| `@curve:gap` | `100` | 排线间距 |
| `@curve:pin-length` | `200` | 引脚长度，物体外伸的直线长度 |
| `@curve:pin-width` | `50` | 引线宽度，多段线的宽度 |

## 依赖

- `base` 包

## 安装

在 CAD 命令行输入：

```
@I at-curve
```

或执行：

```lisp
(@:package-install "at-curve")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-curve.lsp` | 主文件，菜单注册、双线互连、面积/长度标注、单线变双 |
| `midline.lsp` | 两曲线中线：弧长采样、方向归一、共线点剔除 |
| `notch.lsp` | 垂线缺口工具 |
| `miter.lsp` | 45° 二维斜接（成对/批量、裁剪或标记） |
| `optimize-lwpl.lsp` | 多段线优化 |
| `fillet-road.lsp` | 道路转角圆角 |
| `chain-line.lsp` | 连接线端点 |
| `inters-number.lsp` | 交点编号 |
| `link-obj.lsp` | 排线相连 |
| `unclosed.lsp` | 闭合检查 |
| `sp2pl.lsp` | 样条转多段线 |
| `join-by-number.lsp` | 按序号连点 |
| `lw-to-3d.lsp` | 二维多段线转三维多段线 |
| `stat.lsp` | 线长统计 |
| `pkg.lsp` | 包清单 |

## AI 调用

| 函数 | 说明 |
|------|------|
| `at-curve:ai-miter` | 在两条 LINE/LWPOLYLINE 直段交点处生成斜接缝，返回接缝线 ename，失败 nil |
| `at-curve:ai-midline` | `e1 e2 [samples]` 两条近似平行曲线 → 按归一化弧长采样取中点，返回开放 LWPOLYLINE ename；闭合曲线返回 nil |
| `at-curve:ai-length-table` | `curves pt [group-by]` 生成段号/长度/累计长表格（group-by 可为 `"layer"`/`"block"`），返回表格 ename，失败 nil |

```lisp
;; 两条 90° 直线，退距 100，裁剪原线
(setq seam (at-curve:ai-miter e1 e2 100.0 "cut"))
;; 只画接缝，不改原线
(setq seam (at-curve:ai-miter e1 e2 100.0 "mark"))
```

`leg` 为两边从交点退让的距离；非 90° 时沿角平分线对称斜接，命令行会打印实际夹角。
`LWPOLYLINE` 只处理凸度为 0 的直段，裁剪时移动距交点较近的顶点。
这是二维工程图斜接，不是三维钣金展开或激光切割路径。

## 作者

- **VitalGG** — vitalgg@gmail.com

## 版本

- **当前版本**：0.1.37
- **许可证**：免费
- **开源**：否

## 最近连线 / PL倒角（curve-extra.lsp，2026-12-08）

| AI 入口 | 参数 | 说明 |
|---|---|---|
| `at-curve:ai-connect-nearest` | `e1 e2 layer` | 连接两条曲线最近的两个端点 |
| `at-curve:ai-pl-chamfer` | `pl idx d layer` | 多段线内部顶点换成距离 d 的斜切 |

```lisp
(at-curve:ai-connect-nearest (car (entsel)) (car (entsel)) nil)
(at-curve:ai-pl-chamfer (car (entsel)) 1 20.0 nil)
```
