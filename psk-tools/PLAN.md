# psk-tools 功能扩展计划

> 管道求解工具（原鸿业 ACS10 替代）。本文件只记录新增/遗留项，历史说明见 `readme.org`。

## 1. 已落地：管道图形补强（psk-extra.lsp，2026-12-08）

参数化简化版（菜单「管道2」，**未 CAD 实测**）：

- **PL转管道（P1）**：`psk:ai-pl-to-pipe` — 多段线两侧偏移 + 两端封口，返回图元表。
- **剖管符号（P1）**：`psk:ai-pipe-section` — 两个同心圆 + 4 条斜剖面线。
- **跨越弯头（P1）**：`psk:ai-crossing-elbow` — 两段中心线 + 90° 圆弧倒角。

## 1b. 已落地：管网连通检查 / 路径分析（psk-graph.lsp，2026-12-19）

菜单「管道2」增加 `管网连通检查`（`psk:network-check`）；复用通用 `networkx` 新图算法
API（懒加载，缺失时返回 nil 并 princ 提示），容差 `@psk:graph-tol` 缺省 1.0：

- **建图（P2）**：`psk:ai-network-build lines` — 端点量化建节点、线长作权重。
- **连通分量（P2）**：`psk:ai-network-components lines` — `(("count" . n) ("components" . ...))`。
- **连通检查（P2）**：`psk:ai-network-check lines` — 悬空端点/孤立线段/零长度线段，
  返回 `((code pt msg) ...)` 或 nil（本函数不依赖 networkx）。
- **路径（P2）**：`psk:ai-network-path lines start end waypoints` — 起终点/必经点映射
  最近节点，返回 `(("path" . nodes) ("length" . len) ("points" . ...))`。

依赖 `networkx` 包提供 `networkx:graph-build` / `networkx:components` /
`networkx:shortest-path(-len)` / `networkx:paths-with-waypoints` 等新 API。

## 2. 后续（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P2 | 双线管壁弯头 | 当前跨越弯头只有中心线，需按管径生成内外壁圆弧 |
| P2 | 管件自动打断 | PL转管道与既有管道相交处自动断开/加连接件 |
| P2 | 图层/线型模板 ✅ | 已实现（psk-layer.lsp），按介质自动取层与线型，复用 `psk-get-customlayername` |
| P2 | 与 psk 零件系统对接 | 生成的管道转成 `psk-comp-*` 组件，参与 BOM 统计 |

## 2b. 已落地：图层/线型模板（psk-layer.lsp）✅

按介质（冷冻水供/回水 CS/CR、热水 HS/HR、冷热水 CHS/CHR、冷却水 CTS/CTR、
冷媒 REF、冷凝水 CD）自动取层与线型：图层索引复用 `psk-get-customlayername`
解析配置层名，线型用内置标准定义（Continuous/DASHED/CENTER）自动创建。
AI 入口：`psk:ai-layer-template-get`、`psk:ai-layer-ensure`、`psk:ai-layer-apply`、
`psk:ai-pl-to-pipe-medium`；菜单「管道2」增加 `按介质归层` / `介质图层预设`。

## CAD 实测（2026-12-08）

- 3/3 通过：PL 转管道、剖管符、跨越弯头（端点需构成直角，否则返回 nil）。

## 补充（2026-12-08）

- PL转管道（4）、剖管符（6）、跨越弯头（斜向 3 图元）CAD 实测通过；轴对齐两点无拐角时按设计返回 nil。状态提升为完整实现。
