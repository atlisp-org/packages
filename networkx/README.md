# networkx - 通用图/网络/路径分析

通用图结构、最短路径、必经点路径与连通分量分析（纯 AutoLISP 逻辑，不依赖 CAD 图元）。

## 图表示

图是一个字符串键 alist：

```lisp
(("adj" . ((节点 . ((邻接节点 . 权重) ...)) ...))
 ("nodes" . (节点 ...))
 ("directed" . nil))
```

- 节点用 `equal` 比较，可为字符串/数字/符号/列表。
- 边输入格式 `((a b) ...)` 或 `((a b w) ...)`，默认权重 `1.0`。
- 无向边双向加入；`networkx:graph-build` 建无向图（保留两参数契约）。
- 有向图用 `networkx:graph-build-directed nodes edges directed`（directed 非 nil）
  或 `networkx:graph-empty T` 起建；每条边只按 `a -> b` 方向加入。
  AutoLISP 不支持可选参数，`directed` 需显式传入（无向传 `nil`）。
- 最短路规则：无向图双向可走；有向图只沿边的方向走，不能逆行，
  反向不可达返回 `nil`。`shortest-path` / `shortest-path-len` /
  `bellman-ford` / `all-paths` / `path-length` 均遵循此规则。

## 快速开始

```lisp
(setq g (networkx:graph-build
         '("A" "B" "C" "D")
         '(("A" "B") ("B" "C" 2.5) ("C" "D" 1.5))))
(networkx:shortest-path g "A" "D")       ; => ("A" "B" "C" "D")
(networkx:shortest-path-len g "A" "D")   ; => (("A" "B" "C" "D") 5.0)
(networkx:path-length g '("A" "B"))      ; => 1.0
(networkx:components g)                  ; => (("A" "B" "C" "D"))

;; 有向图负权边（如方向成本差、折扣），自动走 Bellman-Ford
(setq dg (networkx:graph-build-directed
          '("A" "B" "C")
          '(("A" "B" 1.0) ("A" "C" 2.0) ("C" "B" -2.0)) T))
(networkx:bellman-ford dg "A" "B")       ; => ("A" "C" "B")
(networkx:bellman-ford-len dg "A" "B")   ; => (("A" "C" "B") 0.0)
```

## 导出 / 导入（持久化）

图可导出为字符串键 alist 供其他包（如 at-wire）持久化，再原样还原：

```lisp
(setq al (networkx:graph-to-alist g))
;; => (("format" . "networkx-graph") ("version" . 1)
;;     ("directed" . nil) ("nodes" . ("A" "B" "ISO"))
;;     ("edges" . (("A" "B" 2.5))))
(setq g2 (networkx:graph-from-alist al))   ; 还原图结构
```

- 无向图边表每条边只保留一次（不展开反向边）；有向图按方向分别保留。
- 保留节点类型（字符串/数字/符号/列表）、边权、方向标记与孤立节点。
- `graph-from-alist` 也兼容内部图结构（含 `"adj"`）及简化 alist
  （仅 `"nodes"` / `"edges"` / `"directed"`）；非法输入返回 `nil`。

## 函数

| 函数 | 参数 | 返回 | 说明 |
|------|------|------|------|
| `networkx:graph-empty` | `directed` | 图 | 创建空图（`directed` 为真建有向图） |
| `networkx:graph-build` | `nodes edges` | 图 | 按节点/边列表建无向图（兼容两参数） |
| `networkx:graph-build-directed` | `nodes edges directed` | 图 | 按节点/边列表建图，`directed` 非 nil 为有向图 |
| `networkx:graph-adj` | `g` | alist | 取邻接表 |
| `networkx:graph-nodes` | `g` | list | 取节点列表 |
| `networkx:graph-directed-p` | `g` | T/nil | 是否有向图 |
| `networkx:add-node` | `g node` | 图 | 添加节点（已存在原样返回） |
| `networkx:add-edge` | `g a b weight` | 图 | 添加边（权重缺省 1.0，端点自动建节点） |
| `networkx:neighbors` | `g node` | list | 邻接节点列表 |
| `networkx:neighbors-weights` | `g node` | alist | `((邻接 . 权重) ...)` |
| `networkx:edge-weight` | `g a b` | 实数/nil | 边权重，无边返回 nil |
| `networkx:path-length` | `g path` | 实数/nil | 路径权重和（缺边返回 nil） |
| `networkx:shortest-path` | `g start end` | list/nil | 最短路（无负权用 Dijkstra；有负权自动改用 Bellman-Ford；有向图只沿边方向不逆行；负权环影响结果时提示并返回 nil） |
| `networkx:shortest-path-len` | `g start end` | `(path len)`/nil | 最短路径及长度（有向图遵循方向） |
| `networkx:bellman-ford` | `g start end` | list/nil | Bellman-Ford 最短路径（支持负权边，有向图沿边方向，检测负权环） |
| `networkx:bellman-ford-len` | `g start end` | `(path len)`/nil | Bellman-Ford 最短路径及长度 |
| `networkx:all-paths` | `g start end max-paths` | list/nil | 全部简单路径（DFS+visited，`max-paths` 缺省 50；有向图只沿边方向） |
| `networkx:paths-with-waypoints` | `g start end waypoints max-paths` | list/nil | 按顺序经过必经点的简单路径 |
| `networkx:connected-p` | `g a b` | T/nil | 两点是否连通 |
| `networkx:components` | `g` | list | 连通分量列表 |
| `networkx:validate-edges` | `edges` | list/nil | 校验边列表，返回 `((序号 说明) ...)` |
| `networkx:graph-edges` | `g` | list | 去重边列表 `((u v w) ...)`（无向边不重复反向，供导出） |
| `networkx:graph-to-alist` | `g` | alist/nil | 导出可持久化 alist（格式/方向/节点表/边表） |
| `networkx:graph-from-alist` | `alist` | 图/nil | 从导出 alist 还原图结构，保留方向、权重、孤立节点 |
| `networkx:graph-export` | `g` | alist/nil | `graph-to-alist` 别名 |
| `networkx:graph-import` | `alist` | 图/nil | `graph-from-alist` 别名 |
| `networkx:kruskal` | `g` | list/nil | Kruskal 最小生成树/森林，返回边列表 `((u v w) ...)` |
| `networkx:prim` | `g start` | list/nil | Prim 最小生成树（从 `start` 起，缺省首节点），返回边列表 |
| `networkx:mst-weight` | `edges` | 实数 | 最小生成树边列表的权重和 |
| `networkx:max-flow` | `g source sink` | 实数/nil | Edmonds-Karp 最大流（边权作容量） |
| `networkx:min-cut` | `g source sink` | `(S T cut cap)`/nil | 最小割：源侧节点、汇侧节点、割边列表、割容量 |
| `networkx:min-cost-max-flow` | `edges source sink` | `(flow cost)`/nil | 最小费用最大流，`edges` 为 `((u v cap cost) ...)` |
| `networkx:hello` | — | nil | 兼容旧版的示例功能 |

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| networkx > 第一个功能 | `(networkx:hello)` | 显示配置项信息 |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `networkx:first` | 我是配置项 networkx:first 的值 | 配置项用途说明（兼容旧版） |

## 自测

纯逻辑自测（不需要 CAD 图元）：

```lisp
(load "networkx/test.lsp")
(networkx:test-run)   ; => T 全部通过
```

## 源文件

| 文件 | 说明 |
|------|------|
| `networkx.lsp` | 包入口、配置项、兼容函数 `networkx:hello` |
| `graph.lsp` | 图结构、最短路径、全部路径、必经点路径、连通分量 |
| `mst-flow.lsp` | 最小生成树（Kruskal/Prim）、最大流/最小割、最小费用最大流 |
| `test.lsp` | 纯逻辑自测（不加入包 `:FILES`，按需加载） |

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I networkx
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.1.0
- **分类**: Common
- **开源**: 否
