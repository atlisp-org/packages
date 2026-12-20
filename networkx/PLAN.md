# networkx PLAN

> 分层：lab
> 本文件由 2026-12-08 架构盘点生成，2026-12-19 补充 P0-1 实现记录。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.1.0。
- 包内 `.lsp`：3 个（`networkx.lsp`、`graph.lsp`、`test.lsp`），其中 2 个加入 `:FILES`。
- 分层：lab；PLAN 覆盖要求：最小。

## 已完成

- [x] **P0-1 通用图/路径库**（2026-12-19）：
  - `graph.lsp` 实现普通图结构（邻接表 alist，节点 `equal` 比较，支持字符串/数字/符号/列表节点）、
    边输入 `((a b) ...)` / `((a b w) ...)`（默认权重 1.0，无向双向加入）。
  - `graph-empty` / `graph-build` / `add-node` / `add-edge` / `neighbors` / `edge-weight` /
    `graph-nodes` / `path-length`。
  - `shortest-path`（Dijkstra 非负权，负权提示并返回 nil）、`shortest-path-len` 返回 `(path len)`。
  - `all-paths`（DFS+visited，`max-paths` 缺省 50）、`paths-with-waypoints`（按顺序经过必经点）。
  - `connected-p` / `components` / `validate-edges` 及内部 alist/邻接工具。
  - `networkx:hello` 兼容保留；`test.lsp` 纯逻辑自测 `networkx:test-run`。
  - `atlisp-lint` 0 error。

## 待办

- [ ] P1 有向图支持：`graph-build` 可选 `directed` 参数与相应最短路规则。
- [ ] P1 Bellman-Ford / 负权最短路（当前负权返回 nil 并提示）。
- [ ] P1 最小生成树（Prim/Kruskal）与网络流常用算法。
- [ ] P2 图导出/导入（边表 <-> alist），供 at-wire 等包持久化。
- [ ] P2 与 CAD 图元联动示例（点/多段线网络建图）。
