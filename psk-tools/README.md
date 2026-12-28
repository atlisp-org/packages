# psk-tools - 管道求解工具

管道求解工具，用以取代鸿业 ACS10.0 的暖通空调绘图插件。

## 菜单命令

通过 `menu` 文件注册菜单（具体菜单项由 PSK 软件定义）。

## 源文件

| 文件 | 说明 |
|------|------|
| `psk-tools.lsp` | 主程序入口 |
| `menu` | 菜单定义文件 |
| `psk.fas` | PSK 核心编译模块 |
| `functions.fas` | 函数库编译模块 |
| `psk-tools.zip` | 完整安装包 |
| `command.lsp` | 命令定义 |
| `parts.lsp` / `partset.lsp` / `pipe-parts.lsp` | 管道零件定义 |
| `dialogs.dcl` / `catelogExplor.dcl` / `propertyedit.dcl` | DCL 对话框 |
| `util.lsp` / `var.lsp` | 工具函数和变量 |
| `psk.cui` / `psk.cuix` / `psk.mns` / `psk.mnr` | AutoCAD 菜单文件 |
| `setup.vbs` | 安装脚本 |
| `prop.csv` | 属性数据 |
| `psk-extra.lsp` | 管道图形补强（PL转管道/剖管符/跨越弯头） |
| `psk-graph.lsp` | 管网图算法：连通分量检查、悬空端点/孤立线段、起终点路径 |
| `psk-layer.lsp` | 图层/线型模板：按介质（冷冻水/冷凝水/冷媒等）自动取层与线型 |

## 依赖

- `base`（隐含）

## 配置

首次运行会自动解压 `psk-tools.zip` 并写入注册表。

## 安装

在 CAD 命令行执行：
```
@I psk-tools
```

## 信息

- **作者**: vectra (vitalgg@foxmail.com)
- **版本**: 0.3.5
- **分类**: 暖通
- **开源**: 否

## 管道图形补强（psk-extra.lsp，2026-12-08）

参数化**简化版**，**未 CAD 实测**；命名空间 `psk:`，菜单「管道2」。

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 管道2 → PL转管道 | `(psk:pl-to-pipe)` | `psk:ai-pl-to-pipe pl width layer` | 多段线两侧偏移 width/2 + 两端封口，返回 4 个图元 |
| 管道2 → 剖管符号 | `(psk:pipe-section)` | `psk:ai-pipe-section pt width` | 两个同心圆 + 4 条斜向剖面线（内圆半径取外圆 85%） |
| 管道2 → 跨越弯头 | `(psk:crossing-elbow)` | `psk:ai-crossing-elbow pt1 pt2 r` | 90° 弯头：两段中心线 + 圆弧倒角（拐角取 (pt2.x, pt1.y)） |

```lisp
(psk:ai-pl-to-pipe (car (entsel)) 200 "PIPE")
(psk:ai-pipe-section '(0 0 0) 200)
(psk:ai-crossing-elbow '(0 0) '(500 300) 80)
```

限制：PL转管道按折线平移（转角斜接限 5 倍），AI 入口保留原多段线（交互命令转换后删除）；
剖管符壁厚固定为外径的 7.5%，剖面线只做示意；跨越弯头只画中心线与圆弧，不生成双线管壁。

## 管网连通检查 / 路径分析（psk-graph.lsp，2026-12-19）

复用通用 `networkx` 包图算法（懒加载：`(if (null networkx:graph-build) (require 'networkx:*))`），
未安装或缺少图算法 API 时返回 nil 并把提示打印到命令行。端点按全局容差
`@psk:graph-tol`（缺省 1.0）量化成节点，边权取线段长度。

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 管道2 → 管网连通检查 | `(psk:network-check)` | `psk:ai-network-check lines` | 检查悬空端点 / 孤立线段 / 零长度线段，返回 `((code pt msg) ...)`；无问题 nil |
| — | — | `psk:ai-network-build lines` | 由线图元/ename 表/点表/线段表构建网络图（返回 networkx 图） |
| — | — | `psk:ai-network-components lines` | 连通分量统计 `(("count" . n) ("components" . ...))` |
| — | — | `psk:ai-network-path lines start end waypoints` | 起终点（可带必经点）路径，返回 `(("path" . nodes) ("length" . len) ("points" . ...))` |

```lisp
(psk:ai-network-check (pickset:to-list (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE")))))
(psk:ai-network-components lines)
(psk:ai-network-path lines '(0 0 0) '(1000 0 0) nil)
(setq @psk:graph-tol 5.0)   ; 调整端点量化容差
```

`lines` 参数接受单个线图元 ename、ename 列表、折线点表 `((x y) ...)` 或线段表
`(((x y) (x y)) ...)`；支持 LINE / LWPOLYLINE / POLYLINE（闭合多段线自动补首尾段）。

## 图层/线型模板（psk-layer.lsp）

按管道介质自动获取图层与线型。图层索引（如 `CS-PIPE`）复用 `psk-get-customlayername`
解析为配置图层名（未配置时退回索引名）；线型用内置标准定义自动创建（不依赖 `acad.lin`），
已存在的图层保持原属性不变。内置介质：冷冻水供/回水（CS/CR）、热水供/回水（HS/HR）、
冷热水供/回水（CHS/CHR）、冷却水供/回水（CTS/CTR）、冷媒（REF）、冷凝水（CD）。

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 管道2 → 按介质归层 | `(psk:layer-apply-medium)` | `psk:ai-layer-apply medium enames` | 图元归入模板图层、线型 ByLayer，返回数量 |
| 管道2 → 介质图层预设 | `(psk:layer-preset)` | `psk:ai-layer-ensure medium` | 确保图层存在并返回图层名（交互同时设为当前层） |
| — | — | `psk:ai-layer-template-get medium` | 查询介质模板（layer/color/linetype/lineweight） |
| — | — | `psk:ai-pl-to-pipe-medium pl width medium` | 按介质 PL 转管道并归层 |

```lisp
(psk:ai-layer-template-get "CS")
(psk:ai-layer-ensure "冷冻水")
(psk:ai-layer-apply "冷凝水" (pickset:to-list (ssget)))
(psk:ai-pl-to-pipe-medium (car (entsel)) 200 "冷媒")
```
