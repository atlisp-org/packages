# 下一阶段开发计划（2026-12-08 起）

> 前置：`docs/feature-plan-20261207-zhujianju.md`（住建局 13 条职责）。
> 截至 2026-12-07，13 条职责均已有可运行首版，并在 ZWCAD 24.1s + atlisp-mcp 实测。
> 本计划覆盖：首版后的完善、疏散仿真、9 份论坛需求、质量收口与稳定发布。
> 原则：每个切片可独立验收；AI 入口无交互；规范数值未校核前不转 stable；
> 本计划不替代专业审查、性能化消防设计或疏散仿真认证。

## 1. 现状与缺口

| 方向 | 已落地 | 主要缺口 |
|---|---|---|
| 节能（职责 2） | `at-arch/energy.lsp`：窗墙比/体形系数、限值导入、登记表/专篇 | 限值专业校核；模板实际属性名；采光系数 |
| 图审（职责 12/13） | `at-validate`：规则引擎、图签、意见书表格/图框/PDF、消防规则 | 多页意见书；at-pm 图框联调；最短疏散路径 |
| 抗震（职责 9~11） | `at-structure/overlimit.lsp`：超限判定 + 审查表 CSV | 限值校核；at-pm/at-plot 出图；规则性判定 |
| 材料（职责 6/7） | `at-material`：目录导入、合规检查、材料表 | 目录版本；禁止项转图审规则；材料表出图 |
| 装配/绿建（职责 5/8） | `prefabricated-building/rate.lsp`、`at-green` | 图面自动统计；指标版本化；评分表/申报表出图与联动 |
| 消防（职责 13） | `at-validate/fire.lsp`：分区面积、疏散距离、车道宽/高/半径 | 最短路径；疏散仿真；防火分区自动识别 |
| 平台与发布 | 版本/README/PLAN、CAD 实测记录 | 双 CAD 矩阵、稳定发布门禁、质量基线 |

待执行论坛计划 9 份（`plans/pending/`）；疏散仿真为新能力，尚无代码。

## 2. 阶段路线图

| 阶段 | 时间 | 目标 | 估算 |
|---|---|---|---|
| P0 质量收口 | 12-08 ~ 12-10 | 全量验证基线、版本/文档一致、CAD 回归清单、计划卫生 | ≈8h |
| P1 住建局完善 | 12-11 ~ 12-19 | 多页意见书、最短疏散路径、装配率图面统计、绿建出表/材料联动、at-pm 联调 | ≈37h |
| P2 疏散仿真 | 12-22 ~ 01-02 | 网络+排队首版（E1）、可视化/报告（E2） | ≈22h |
| P3 论坛需求 | 01-05 ~ 01-23 | 9 份待审批论坛计划，先 S 后 M | ≈54h |
| P4 稳定发布 | 01-26 ~ 02-06 | 数值校核签署、双 CAD 回归、stable 发布 | ≈20h |

> 合计 ≈141h（不含 E3 网格/CA 可选 16h）。P1 内各切片可并行。

## 3. P0 · 质量收口（12-08 ~ 12-10）

### P0-1 全量验证基线（3h）

- 对 `at-arch`、`at-structure`、`at-validate`、`at-material`、`at-green`、
  `prefabricated-building` 运行：
  - `node atlisp-lint/bin/atlisp-lint --file <pkg>/<file>.lsp`
  - `bash packages/validate-all.sh <pkg>`
- 产出 `docs/quality-baseline-20261208.md`：每包 error/warning 数、命令、日期。
- 验收：所有新增/修改文件 0 error；警告清单标注是否历史问题。

### P0-2 版本与文档一致性（2h）

- 核对 6 个包的 `pkg.lsp` 版本、README 版本、PLAN 状态、菜单项、AI 入口表。
- 统一「示例值/待校核」措辞；stable 门禁写进 README。
- 验收：`make packages-check` 通过；版本号与 README 一致。

### P0-3 CAD 回归清单（2h）

- 把 13 条职责的实测算例整理为 `docs/cad-regression-cases.md`：
  算例、调用代码、期望返回值、实测日期。
- 明确测试脚本禁止 `entsel` / `getpoint` / `ui:input`，防止 CAD 等待输入。
- 验收：每个能力至少 1 条可复现算例；含真实返回值。

### P0-4 计划与归档卫生（1h）

- `plan-manager.sh status/list` 核对；已完成的住建局计划保持 archived。
- `PLAN-INDEX.md` 增加本计划入口；清理失效链接。
- 验收：pending 计划均能读出；无重复计划。

## 4. P1 · 住建局功能完善（12-11 ~ 12-19）

### P1-1 多页意见书（≈6h，P1）

- 文件：`packages/at-validate/report.lsp`
- 新增：
  - `at-validate:ai-report-sheets (rows title pt use-pm)`：按可用高度分页，每页重复表头；
  - `at-validate:report-plot-all (sheets dir prefix)`：逐页 PDF（可选合并）。
- 保留 `ai-report-sheet` 单页行为，避免破坏现有调用。
- 验收：3 行 / 50 行 / 100 行报告分别生成 1 / 2+ 页；表格不越出图框；单页结果不变。
- 依赖：Z5 现有表格/图框；风险：分页后图框定位。

### P1-2 最短疏散路径（≈10h，P1）

- 文件：`packages/at-validate/fire.lsp`
- `params` 增加 `exits`（安全出口点表）；以走廊端点/交点建图，按曲线长度求最短路径；
  返回 `min-path` 与每条路径的实测/限值；无连通路径输出「需人工复核」。
- 验收：2 个出口 + 3 段走廊，最短 25m 满足、45m 超限；断开的路径不误判。
- 风险：端点容差、跨图元连接；先做端点距离阈值（可配置）。

### P1-3 装配率图面统计（≈8h，P1）

- 文件：`packages/prefabricated-building/rate.lsp`
- 新增 `prefabricated-building:ai-rate-from-drawing (ss params)`：
  - 按图层/块名模式区分竖向/水平/围护/内隔墙/装修；
  - 预制部分按 `PC`/`预制`/`叠合` 等模式统计面积或数量；
  - 比例 = 预制量 / 总量，调用 `ai-rate`。
- 配置：`@prefab:rate-patterns`（类别 → 总量/预制模式）。
- 验收：构造 5 类图层/块，比例与手算一致；无预制标记时 `missing` 提示。
- 风险：项目命名差异大，默认模式只作示例。

### P1-4 绿建出表与材料联动（≈8h，P1）

- 文件：`packages/at-green/green.lsp`、`packages/at-material/material.lsp`
- 新增：
  - `at-green:ai-score-sheet (answers pt pdf)`：评分表落图 + PDF；
  - `at-green:ai-material-decl-from-check (report file)`：从 at-material 检查结果生成申报表行；
  - 通用表格绘制提取到 lib（`lib/src/table/draw.lsp`）或复用 `at-stat`，避免包间硬依赖。
- 验收：评分表 11 行落图；材料申报表列名/行数与目录命中一致；PDF 可打开。
- 依赖：at-material 报告结构；风险：跨包依赖方式需先定。

### P1-5 限值校核流程（≈2h + 人工，阻塞 stable）

- 产出 `docs/numeric-review-workflow.md`：校核人、依据版本、签署字段、回填步骤；
  与现有 `energy-limits-checklist.md`、§9 校核记录打通。
- 代码侧只做导入/导出与校验，不替人填规范值。
- 验收：任一限值表可整表导入并回读；校核记录可追溯到标准编号/日期。

### P1-6 at-pm / at-plot 联调（≈3h，P1）

- 在已安装 at-pm 的环境加载 `@pm:ai-insert-tukuang`，验证 A3/A4 图框与意见书表格适配；
  `report-plot` 优先 `plot:ai-pdf`，失败回退 `plot:to-pdf` 的路径保持有效。
- 验收：A3 图框表格不越界；图框缺失/加载失败仍回退内置框；CAD 实测记录。
- 风险：at-pm 是独立子模块，图框版本差异；只做兼容，不改 at-pm 代码。

## 5. P2 · 疏散仿真（E1/E2/E3/E4 ✅ 首版 2026-12-08）

> 完整设计（数据模型、算法、接口、算例、测试、批次）见
> [`docs/feature-plan-20261208-evacuation.md`](feature-plan-20261208-evacuation.md)。

### 5.1 定位与边界

- 目标：在 CAD 平面图上做**方案级疏散自检**，估算总疏散时间、出口负载、拥堵瓶颈。
- 不是认证模型：首版不建模烟雾、火灾增长、人员行为差异、楼梯/电梯、跨层；
  输出只作方案比较和自查，不作为消防审查结论。
- 新包 `at-evac`（命名空间 `at-evac:`），依赖 `base`；可选读取 `at-validate/fire.lsp` 的
  走廊/出口数据，不反向依赖。

### 5.2 首版模型（E1：网络 + 出口排队，事件驱动）

- 单位：图形单位/米（`@evac:units-per-meter`，默认 1000）。
- 网络：LINE / LWPOLYLINE / ARC；节点取端点/顶点；端点距离 ≤ 容差（默认 50mm）连通；
  边权 = 曲线长度；不处理墙厚、门宽（门宽可作为容量参数）。
- 出口：点表；挂到最近网络节点；每个出口有通行能力（人/s，默认 1.3）。
- 人员源：
  - 点 + 人数：`(("point" . (x y z)) ("count" . 20))`；
  - 或闭合房间 + 人数/密度：`(("room" . ename) ("count" . 50))`；
  - 缺人数时按面积 × 密度（默认 0.5 人/m²）估算，并标注「估算」。
- 参数：
  - 步行速度 `@evac:speed` 默认 1.2 m/s；
  - 预动作时间 `@evac:pre-move` 默认 60s；
  - 出口能力 `@evac:exit-capacity` 默认 1.3 人/s；
  - 最大仿真时间 `@evac:max-time` 默认 3600s；
  - 最大人数 `@evac:max-agents` 默认 1000（可视化时建议 ≤200）。
- 路径：多源 Dijkstra（从所有出口反向计算距离/下一跳）；每个人员源选择路径最短的出口。
- 排队：**事件驱动**，不跑时间步：每人到达时间 = 预动作 + 路径长度/速度；
  出口按能力顺序服务，`start=max(arrival, free)`，记录等待/清空时间。
  首版确定性，不含随机扰动；走廊边容量留到 E3。
- 输出 alist：
  `total / evacuated / evac-time / avg-time / per-exit / bottlenecks / unreachable / rows`。
- 失败/异常：无网络、无出口、无人员源返回 nil + `princ` 原因；不可达人员进入
  `unreachable`，不得静默按满足处理。

### 5.3 功能批次

| 批次 | 内容 | 估算 |
|---|---|---|
| P2-1 E1 ✅ | 新包 `at-evac`：建图、多源最短路、事件驱动排队、AI 入口、CSV | 14h |
| P2-2 E2 ✅ | 可视化（人员点/圆、按出口着色、动画）+ 汇总文字/CSV | 8h |
| P2-3 E3 ✅ | 边容量 + 时间步首版（统一边容量，无溢出传播） | 12h |
| P2-4 E4 ✅ | 网格/CA：边界/障碍、距离场、单元冲突、密度降速 | 16h |
| P2-5 E5 ✅ | 消防参数联动：corridors → 疏散仿真/CSV | 4h |
| P2-6 烟雾 ✅ | 单向烟→人：zones/时间片、能见度/CO/温度、出口封锁、火源原型 | 12h |
| P2-4 联动（可选） | `at-validate` 消防检查调用仿真，输出「最不利疏散时间」 | 4h |

### 5.4 接口

- `at-evac:ai-simulate (params)`：AI 入口，无交互，返回结果 alist。
- `at-evac:simulate`：交互选网络/出口/人员源，运行并打印。
- `at-evac:simulate-csv (params file)`：汇总 + 每人明细 CSV。
- `at-evac:build-graph (ents tol)`：内部/可测，返回节点/边。
- `at-evac:shortest-paths (graph exits sources)`：返回每个源到出口的路径与长度。
- `at-evac:draw-agents (result opts)` / `at-evac:animate`：可视化。
- `at-evac:from-fire (fire-params)`：从消防检查参数提取走廊/出口。

### 5.5 算例与验收

1. 40m 单走廊、1 人、速度 1.2、预动作 0 → 疏散时间 33.3s ±0.1。
2. 10 人、出口能力 1 人/s、无行走时间 → 最后一人 ≥10s（排队生效）。
3. 两个出口、人员居中 → 按最短路径分配；关闭一个出口后全部走另一出口。
4. 断开的人员源 → `unreachable` 含该源，不误判为已疏散。
5. 1000 人上限、200 人可视化上限：超限提示并拒绝/降级，不卡死 CAD。
6. 结果确定性：同一输入多次运行 `evac-time` 一致（E1 无随机）。
7. `atlisp-lint` 0 error；CAD 实测记录总人数/时间/各出口人数/瓶颈。

### 5.6 风险

- 输入网络质量决定结果；端点未连、门宽未建模会低估/高估。
- 出口能力、速度、预动作时间均为参数，需按项目/规范标定。
- 首版无烟雾/行为/楼梯，不能用于性能化设计论证。
- 大量人员 + 动画可能拖慢 CAD；限制可视化人数，AI 只算不画。

## 6. P3 · 论坛需求（01-05 ~ 01-23）

| 顺序 | 计划 ID | 需求 | 目标 | 量 | 估算 |
|---|---|---|---|---|---|
| 1 | `1796339213309571909` | 选择集永久保存 | `at-select/sets.lsp` | S | 4h |
| 2 | `1795993669483216857` | 多段线局部倒圆角 | `at-edit/pline.lsp` | S | 4h |
| 3 | `1795993683619793179` | Excel 列宽自动换算 | `at-stat/excel-import.lsp` | S | 4h |
| 4 | `1796598253987566647` | 一键管道定长 | `at-interior/pipe.lsp` | S | 4h |
| 5 | `1796598258647113643` | 单侧偏移 + 端部封口 | `at-curve` | S | 4h |
| 6 | `1795993676472045618` | 墙体洞口/孔洞切换 | `at-arch/win.lsp` | M | 8h |
| 7 | `1796598249418414788` | Excel 表格刷新联动 | `at-stat/excel-import.lsp` | M | 8h |
| 8 | `1796339217616178245` | 沿路径布图框并分图 | `at-layout/route.lsp` | M | 10h |
| 9 | `1796339221984215684` | DBX 不开图写文字并对中 | `lib/src/dbx/*` | M | 8h |

### 6.1 选择集永久保存（S，4h）

- 新建 `at-select/sets.lsp`；用命名对象字典 `vlax-ldata` 存句柄+类型，不存 ename。
- `save-set/load-set/list-sets/delete-set` + `c:sssave/ssload/sslist/ssdel`；
  同名覆盖；重开 DWG 可恢复；已删图元跳过并提示。
- 验收：3 条线保存/恢复 3 个 ename；重开图仍可恢复；缺失 1 个时返回 2 个并提示。

### 6.2 多段线局部倒圆角（S，4h）

- `at-edit/pline.lsp` 新增 `pl-pick-vertex` / `pl-fillet-verts` / `ai-fillet-vertex` /
  交互 `fillet-vertex`；只处理选中顶点，旧全段倒角不变。
- 变宽多段线跳过并提示；短线放不下半径跳过，其余继续。
- 验收：100×100 闭合矩形选一角 r=10 → 凸度 0.41421356，其余 0；
  选对角两角 → 两个凸度正确；一次 U 完整恢复。

### 6.3 Excel 列宽自动换算（S，4h）

- `at-stat/excel-import.lsp` 读 UsedRange.Columns 的 ColumnWidth；
  未给列宽时按 `max(2×字高, 0.7×字高×Excel列宽)` 换算，CSV 回退旧算法。
- 配置 `@stat:excel-use-colwidth`；手工列宽仍可覆盖；旧 `excel2table-data` 签名不变。
- 验收：三列 10/20/30 → 宽度比 1:2:3 ±5%；手工 12/12/12 覆盖；CSV 行为不变。

### 6.4 一键管道定长（S，3h）

- `at-interior/pipe.lsp` 的 `pi-pick` 键盘分支增加 L/数字输入长度；
  沿当前方向/角度吸附追加点；保留 S/D/F/Q/A/E 流程。
- 验收：宽 100、起点后 L=3000 → 双线管长 3000，两端封头齐全并成组；ESC 无残留。

### 6.5 单侧偏移 + 端部封口（S，4h）

- `at-curve` 新增 `ai-offset-cap` / `offset-cap` / `C:XC` / `C:XC1`；
  side=1/-1；封口 0 不封、1 直线、2 圆弧；闭合曲线不封口。
- 用 vla-offset 保证 ZWCAD 兼容；保留图层/颜色/线型；多选逐个处理。
- 验收：含弧段开放多段线偏移 50 左侧直线封口正确；闭合偏移无封口；多选 3 条生成 3 条。

### 6.6 墙体洞口/孔洞切换（M，8h）

- `at-arch/win.lsp` 新增矩形/圆形洞口：`hole-points` / `ai-hole-cut` /
  `ai-hole-mark` / `ai-hole`（MARK/CUT/BOTH）/ `ai-hole-toggle` / 交互 `hole`。
- 专用图层与填充配置；洞口/孔洞切换只改可见性，不改墙；旧 `hole-door` 不变。
- 验收：240 厚墙开 900 宽矩形洞 → 墙线断 900±1；圆 r=300 → 缺口 600±1；
  BOTH 切墙+标识；toggle 两次恢复；一次 U 完整恢复。

### 6.7 Excel 表格刷新联动（M，8h）

- `at-stat/excel-import.lsp` 给生成图元写 XData（批次 id/源文件/工作表/锚点/列宽/字高）；
  新增 `ai-excel-refresh` / `excel-refresh` / `excel-refresh-all`。
- 刷新失败保留旧表并提示；xlsx 走 COM，CSV 回退；异常路径确保 `excel:quit`。
- 验收：改单元格后刷新，文字更新且图元数不翻倍；源文件删除 → 刷新 nil、旧表保留。

### 6.8 沿路径布图框并分图（M，10h）

- 新建 `at-layout/route.lsp`：`path-samples`（弧长采样+切线角）、
  `ai-route-frames`（沿路径插块）、`ai-route-divide`（逐框建布局视口）、交互 `route-layout`。
- 复用 `layout:make-viewport`、`entity:getbox`、`block:insert`；不改旧 `divide-*`。
- 验收：100m 直线、A2/1:100、间距 40m → 3 个图框 x=0/40/80m；
  3 个布局 prefix-1..3，每布局 1 视口，CustomScale=0.01；30° 路径旋转正确；一次 U 可撤。

### 6.9 DBX 不开图写文字并对中（M，8h）

- `lib/src/dbx/` 新增 add-text / set-text-align / add-text-center / find-block-refs /
  set-att-value / set-att-center / save / ai-frame-text。
- 对齐码映射 10=MiddleCenter；先 Alignment 再 TextAlignmentPoint；MTEXT 明确不支持。
- 验收：不打开编辑器写块属性 → TITLE 值正确、Alignment=10、坐标误差 <1e-6；
  块/属性不存在返回 nil 且不保存；文档数不变。

## 7. P4 · 稳定发布（01-26 ~ 02-06）

- 数值校核签署：节能、抗震、消防、装配率、绿建指标逐表 ✅ 后才允许 stable。
- 双 CAD 矩阵：ACAD + ZWCAD（有 GStarCAD/BricsCAD 则补）跑回归清单。
- 依赖/安装测试：`@I <包名>` 或 `@::package-install`；`at-pm`/`at-plot` 可选依赖回退。
- 疏散仿真：E1/E2 完成且算例通过后才进入先行版；E3 视为后续研究，不阻塞发布。
- 发布：`at-validate 0.3.x`、`at-arch 0.1.x`、`at-structure 0.0.x`、
  `at-material 0.0.x`、`at-green 0.0.x`、`prefabricated-building 0.1.x`、
  `at-evac 0.0.x`（先行版）。
- 文档：README 状态、PLAN-INDEX、agent 提示词/菜单、性能基线。

## 8. 完成定义（DoD）

- `atlisp-lint` 目标文件 0 error；`validate-all.sh <pkg>` PASSED。
- CAD 实测记录真实返回值；禁止交互函数的测试脚本。
- AI 入口无 `getpoint`/`entsel`/模态框；失败返回 nil + `princ` 原因。
- 每个切片：接口签名、示例、README/PLAN 更新、版本号 bump。
- 数值/指标类：未完成专业校核时保留「示例值」标记，不转 stable。
- 疏散仿真：每个算例有手算/理论值对照；不可达/超限必须显式输出。

## 9. 风险与决策点

1. **规范数值校核是 external blocker**：代码先完善，stable 必须等人工签署。
2. **at-pm 图框差异**：图框块版本/动态参数不同；保持内置图框回退，联调时再锁定。
3. **最短路径图模型**：走廊端点容差、跨层/跨防火分区不在本期；先做单层平面图。
4. **疏散仿真边界**：网络+排队不是认证模型；不渲染烟雾/行为；输出必须标注假设。
5. **仿真性能**：人数上限与可视化上限分开；AI 只算不画，动画默认抽样。
6. **跨包表格复用**：优先提取到 lib；若时间不允许，先在 at-green 内复制最小实现，
   后续统一。
7. **论坛需求变更**：执行前重新读 `.plan` 验收标准，不按标题猜实现。

## 10. 执行入口

### 10.1 已有论坛计划（9 份）

`plans/pending/` 中上表 9 个 ID；`plan-manager.sh approve <id>` 批准。

### 10.2 新增 P1 计划（6 份）

| ID | 任务 |
|---|---|
| `1796639754711877920` | P1-1 多页意见书 |
| `1796639754711877921` | P1-2 消防最短疏散路径 |
| `1796639754711877922` | P1-3 装配率图面自动统计 |
| `1796639754711877923` | P1-4 绿建评分表出图 + 材料申报联动 |
| `1796640056599757748` | P1-5 数值校核流程 |
| `1796640056599757749` | P1-6 at-pm/at-plot 联调 |

### 10.3 新增疏散仿真计划（2 份）

| ID | 任务 |
|---|---|
| `1796640040623881522` | E1 网络+排队核心、AI 入口、CSV |
| `1796640040623881523` | E2 可视化、汇总表/意见书 |

### 10.4 执行顺序

1. P0（可立即开始，无需审批）；
2. P1-1 / P1-2 / P1-6（意见书与消防链路）；
3. P2-1 / P2-2（疏散仿真）；
4. P1-3 / P1-4 / P1-5；
5. P3 论坛 9 项；
6. P4 稳定发布。

## 11. 变更记录

- 2026-12-07：创建本计划；确认 13 条职责首版完成，9 份论坛计划待执行。
- 2026-12-07：补充 P1-6 at-pm 联调、P2 疏散仿真（E1/E2/E3）、9 份论坛需求细则；
  阶段调整为 P0~P4，总估算 ≈141h。
