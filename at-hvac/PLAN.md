# at-hvac 功能扩展计划

> 暖通空调绘图：风机盘管/设备统计、地暖盘管、管道标注。依赖 base；资源为包内 DWG。

## 1. 现状
- 主要文件：`at-hvac.lsp`（菜单/交互）、`ai.lsp`（AI 入口）、`equip.lsp`（设备）、`floor-heating.lsp`（地暖）、`dim-pipe.lsp`（管道标注）。
- 已有 AI 入口：`@hvac:ai-fengji-stat`、`@hvac:ai-fengji-list`、`@hvac:ai-fengji-info`、`@hvac:ai-equip-balance`、`@hvac:ai-equip-bom`。
- 资源：风机盘管/新风机组/通风器等 DWG 按需下载。

## 2. 已知问题
- **P0** `dim-pipe.lsp` 无统一 `*error*`/UNDO 回滚；标注失败可能留下半成品。
- **P0** 设备统计依赖块属性标签，标签缺失时只 `princ`，没有汇总 skipped。
- ✅ **P1** 地暖盘管参数（间距/管径）部分硬编码，未走配置。（2026-12-28 已完成：`@hvac:floor-heating-spacing` / `@hvac:floor-heating-pipe-diameter` 配置项 + `hvac:floor-heating-config-get/set`，绘制函数支持可选 `diameter` 并把参数写入 XData）
- **P1** `at-hvac.lsp` 与 `readme-hvac.dwg` 的版本/说明未同步。
- **P2** 设备表只输出到命令行，未接 at-stat 表格/Excel。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| P0 | 管道标注写图安全（先算后写 + UNDO + `*error*`） | `dim-pipe.lsp` |
| P1 | 设备 BOM 出 CAD 表格/CSV | `ai.lsp` + at-stat |
| ✅ P1 | 地暖盘管间距/管径配置化 | `floor-heating.lsp` |
| P2 | 风管/水管水力计算接口 | 新文件 |

## 3b. 已落地：管网连通检查与 BOM 行流水线（hvac-extra.lsp，2026-12-19）

新增 `at-hvac/hvac-extra.lsp`（已加入 `pkg.lsp` `:FILES`，菜单 `@暖通` 增加
`管网连通检查`）：

- **P2 管网连通检查**：`@hvac:ai-pipe-network-check sel tol` / `@hvac:pipe-network-check`
  — 针对 LINE/LWPOLYLINE/POLYLINE 端点量化建图；复用 `networkx:graph-build` /
  `networkx:components`（懒加载，未安装返回 nil 并 princ 提示）；返回
  `(("count" . 问题数) ("issues" . rows) ("components" . k))`，问题 code 为
  `DANGLING`/`ISOLATED`/`ZERO`；`tol` 可传 `(容差 图层名)`，或用
  `@hvac:*pipe-layer*` 过滤图层。
- **P2 设备/材料 BOM 行**：`@hvac:ai-bom-rows sel`（风机/分集水器/块统计派生，
  字段 type/name/model/qty/unit/remark）、`@hvac:ai-bom-table sel pt`
  （at-stat:make-table → table:make → 自绘文字表兜底）、
  `@hvac:ai-bom-pipeline sel`（优先 `at-stat:group-sum`，否则内部合并累加）。

## 3c. 已落地：地暖盘管间距/管径配置化（floor-heating.lsp，2026-12-28）

- 新增配置项 `@hvac:floor-heating-spacing`（默认 150.0mm）与
  `@hvac:floor-heating-pipe-diameter`（默认 20.0mm），通过 `@:define-config` 注册。
- 新增 `hvac:floor-heating-config-get` / `hvac:floor-heating-config-set`
  （正数生效、nil 保留当前值）及无交互入口 `@hvac:ai-floor-heating-config`。
- `hvac:floor-heating` / `hvac:floor-heating-spiral` /
  `hvac:floor-heating-auto` / `hvac:floor-heating-auto-snake` 均支持可选
  `diameter` 参数（既有调用签名兼容），间距/管径缺省时从配置读取；
  交互提示默认值同步读取配置，并新增管径提示 `hvac:read-diameter`。
- 生成的多段线写入 XData（应用名 `AT_HVAC_FH`，`spacing=...` / `diameter=...`），
  可由 `hvac:floor-heating-params` 回读。
- 新增无交互入口 `@hvac:ai-floor-heating` / `@hvac:ai-floor-heating-spiral`。

## 4. 验证
- `atlisp-lint` 0 error；CAD 内跑 `@hvac:ai-fengji-stat`/`ai-equip-bom`；ESC/错误后系统变量与图元可回滚。

## CD-P1-5 机电施工图基础（2026-12-30）

- 新增 `mep.lsp`：`@hvac:ai-mep-plan` 生成暖通平面（轴网/设备/风管 + AT_MEP XDATA），`@hvac:ai-mep-system` 生成系统图+设备表，`@hvac:ai-mep-drawing` 一次生成平面+系统图/设备表并回读拓扑，`@hvac:ai-mep-topology` 回读连接关系，`@hvac:ai-mep-grid-check` 校验跨专业轴网一致，`@hvac:ai-mep-selftest` 自测。
