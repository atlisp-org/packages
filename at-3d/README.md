# at-3d - @lisp 3D 相关工具

3D 曲面、实体相关工具包，提供曲面剖切功能。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 3D相关 → 选点剖切 | `(at-3d:slice-by-pts)` | 将曲面用过多个点的平面剖切 |
| 3D相关 → 路径剖切 | `(at-3d:slice-by-route)` | 将曲面用曲线路径剖切 |
| 3D相关 → 按长度分配高差 | `(at-3d:z-by-length-ui)` | 按水平投影长度分配 3D 线高差 |

## 函数

| 函数 | 说明 |
|------|------|
| `at-3d:slice-by-pts` | 选择曲面和控制点，按选定方式（平行XY/YZ/ZX/垂直导向线）进行剖切 |
| `at-3d:slice-by-route` | 选择曲面和路径曲线，按分段数沿路径进行剖切 |
| `at-3d:z-by-length` | 按水平投影长度比例分配起末高差（支持 3D POLYLINE / LINE） |
| `at-3d:z-by-length-ui` | 交互入口：选线、输入起末 Z |

## 剖切方式

在执行剖切时，弹出多选对话框，可选择以下剖切方式（可多选）：

1. 平行于 XY 面
2. 平行于 YZ 面
3. 平行于 ZX 面
4. 垂直于导向线

## 剖面填充与标注（F4/F5）

剖切完成后自动为每个切面生成图案填充与「序号 + 位置」标注，可在配置中调整或关闭：

| 配置项 | 默认值 | 说明 |
|---|---|---|
| `at-3d:hatch-pattern` | `ANSI31` | 填充图案（CAD 标准图案名，支持 `SOLID`） |
| `at-3d:hatch-scale` | `1.0` | 填充比例 |
| `at-3d:hatch-angle` | `0.0` | 填充角度（度） |
| `at-3d:section-half-size` | `100.0` | 切面矩形半边长 |
| `at-3d:auto-hatch` | `1` | 剖切后自动填充，0 关闭 |
| `at-3d:auto-label` | `1` | 剖切后自动标注，0 关闭 |
| `at-3d:label-height` | `2.5` | 标注文字高度 |
| `at-3d:label-prefix` | `剖面` | 标注前缀 |

无交互入口（适合 AI/MCP 调用）：

| 函数 | 说明 |
|---|---|
| `at-3d:ai-hatch-section pt mode route pattern scale ang half` | 在指定切面生成矩形填充，返回 HATCH ename，失败 nil |
| `at-3d:ai-label-section pt mode route index text height` | 生成序号+位置引线标注，返回图元表，失败 nil |

```lisp
(at-3d:ai-hatch-section '(0 0 0) 1 nil "ANSI31" 1.0 0.0 100.0)
(at-3d:ai-label-section '(0 0 0) 1 nil 1 nil nil)
```

标注优先复用已加载的 `at-dim:ai-leader-note`，未加载 at-dim 时自动降级为内置 LINE+TEXT。

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-3d
```

或：

```
(@:package-install "at-3d")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-3d.lsp` | 主程序源码 |
| `three-d-extra.lsp` | 三维补强：轴测图 / 轴测深度 / 三角网（菜单「三维2」） |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.4
- 分类: Common
- 网站: http://atlisp.cn

## 三维补强（three-d-extra.lsp，2026-12-08）

参数化**简化版**，**未 CAD 实测**：

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 三维2 → 轴测图 | `(@3d:axonometric)` | `@3d:ai-axonometric ents ang scale` | 简化斜投影 `x'=x·cos(a)·scale`、`y'=y·sin(a)·scale`，z 保持；只处理 LINE / LWPOLYLINE |
| 三维2 → 轴测深度 | `(@3d:axon-depth)` | `@3d:ai-axon-depth ents depth ang` | 按 `(0,depth)`（ang=nil）或轴测方向偏移复制一条，并连接端点形成厚度 |
| 三维2 → 三角网 | `(@3d:triangulate)` | `@3d:ai-triangulate pts z` | Delaunay（Bowyer-Watson）三角化（≤200 点）生成 3DFACE，退化时退回质心扇形；所有顶点 z 取参数（nil=0） |

```lisp
(@3d:ai-axonometric (ssget) 30.0 1.0)          ;; 轴测角 30°，缩放 1
(@3d:ai-axon-depth (ssget) 20.0 nil)           ;; 厚度 20，竖直方向
(@3d:ai-triangulate '((0 0) (10 0) (10 10) (0 10)) 0.0)
```

限制：轴测不投影多段线凸度（按折线输出），圆/弧按 36/24 段采样；三角网为 Delaunay，
共线等退化情况退回质心扇形；失败均返回 nil，只用 `princ` 提示。
