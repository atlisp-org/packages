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

- [x] P1 有向图支持：`graph-build` 可选 `directed` 参数与相应最短路规则（2026-12-29）：
  - AutoLISP 不支持可选参数（少传实参会报「参数太少」），为保留 `graph-build` 两参数
    既有契约，有向建图由 `networkx:graph-build-directed`（`nodes edges directed`）提供，
    `graph-build` 内部委托其传入 `nil` 建无向图。
  - 有向图每条边只按 `a -> b` 方向加入，不自动反向；`shortest-path` / `shortest-path-len` /
    `bellman-ford` / `all-paths` / `path-length` 均沿边方向计算，反向不可达返回 `nil`
    （`connected-p` 对有向图按从起点正向可达判断）。
  - `test.lsp` 补充有向图建图、权重/反向边、最短路、全部路径、连通性自测；README 更新说明。
- [x] P1 Bellman-Ford / 负权最短路（2026-12-29）：
  - `graph.lsp` 新增 `networkx:bellman-ford` / `networkx:bellman-ford-len`，支持负权边；
    检测到从起点可达且能到达终点的负权环时打印提示并返回 nil（不影响终点的负权环不拦截）。
  - `networkx:shortest-path` 保留 Dijkstra（非负权），存在负权边时自动改用 Bellman-Ford，
    `shortest-path-len` 同步支持负权；`test.lsp` 补充负权最短路/负权环自测。
- [x] P1 最小生成树（Prim/Kruskal）与网络流常用算法（2026-12-29）：
  - 新增 `mst-flow.lsp` 并加入 `pkg.lsp` 的 `:FILES`。
  - 最小生成树：`networkx:kruskal`（含不连通图的生成森林）、`networkx:prim`（指定起点，
    缺省首节点）、`networkx:mst-weight`（边列表权重和）。
  - 网络流：`networkx:max-flow`（Edmonds-Karp，边权作容量，支持有向/无向图）、
    `networkx:min-cut`（返回 `(源侧 汇侧 割边 割容量)`）、
    `networkx:min-cost-max-flow`（Bellman-Ford 逐次最短路，边格式 `((u v cap cost) ...)`）。
  - `test.lsp` 补充 MST、最大流/最小割、最小费用最大流自测；README 更新函数表与源文件说明。
- [x] P2 图导出/导入（边表 <-> alist），供 at-wire 等包持久化（2026-12-29）：
  - `graph.lsp` 新增 `networkx:graph-edges`（去重边列表，无向边不重复反向）、
    `networkx:graph-to-alist` / `networkx:graph-export`（导出 `format`/`version`/
    `directed`/`nodes`/`edges` 字符串键 alist，保留边权、方向与孤立节点）、
    `networkx:graph-from-alist` / `networkx:graph-import`（还原图结构，兼容内部图
    alist 与简化 alist，非法输入返回 nil）。
  - `test.lsp` 补充无向/有向图、孤立节点、空图、别名兼容与非法输入自测；README 更新。
- [ ] P2 与 CAD 图元联动示例（点/多段线网络建图）。
