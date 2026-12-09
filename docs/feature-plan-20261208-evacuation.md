# 疏散仿真开发计划（at-evac）

> 状态：E0~E5 首版已实现，含单向烟雾耦合；E2 动画为交互功能，E3/E4/烟雾为简化模型（2026-12-08）。
> 上游计划：`docs/feature-plan-20261208-phase2.md` P2。
> 定位：CAD 平面图上的**方案级疏散自检**，估算总疏散时间、出口负载、排队瓶颈；
> 不是消防性能化设计/疏散仿真认证模型，不替代专业软件与审查结论。

## 1. 目标与非目标

### 1.1 目标

1. 在已有建筑平面图上，用走廊/路径网络 + 出口 + 人员源，估算疏散时间。
2. 输出可解释的指标：总人数、已疏散、总疏散时间、平均/中位时间、各出口人数与清空时间、
   最大排队、瓶颈、不可达人员。
3. AI 入口无交互，可在 MCP/agent 中直接调用；交互入口只做选择与展示。
4. 结果可导出 CSV，可选落图/动画/意见书。
5. 首版算法确定、可手算复核，便于测试与建立信任。

### 1.2 非目标（本期不做）

- 烟雾、火灾增长、能见度、毒性等火灾环境耦合。
- 社会力/个体行为差异/恐慌/结伴/逆向流等微观行为。
- 楼梯、电梯、跨层、跨防火分区的三维疏散。
- 自动识别房间人数、自动生成疏散路径（由调用方提供网络/人员源）。
- 认证级验证、规范合规结论。

## 2. 使用场景

| 场景 | 输入 | 输出 |
|---|---|---|
| 方案比较 | 两个走廊布局/出口数量 | 总疏散时间、最大排队 |
| 出口校核 | 出口位置/能力、人员源 | 各出口负载、是否出现长队列 |
| 瓶颈定位 | 网络、人员源 | 排队最长的出口/路径 |
| 消防审查辅助 | 消防检查的走廊/出口 | 最不利疏散时间、不可达区域 |
| 教学/汇报 | 平面图 | 动画、汇总表、CSV |

## 3. 需求

### 3.1 功能需求

- F1 从 LINE/LWPOLYLINE/ARC 构建可步行网络。
- F2 出口点挂接网络，支持出口名称与通行能力。
- F3 人员源支持「点 + 人数」与「闭合房间 + 人数/密度」。
- F4 每个人员源选择最短路径出口；多出口按路径长度分配。
- F5 出口按通行能力服务，形成排队；计算清空时间与最大队列。
- F6 输出汇总、分出口、不可达、瓶颈、假设说明。
- F7 CSV 导出（汇总 + 每人明细）。
- F8 可选可视化（人员点/圆、按出口着色）与动画。
- F9 可选报告表/意见书/PDF。
- F10 可从消防检查参数提取网络/出口（只读 alist，不反向依赖）。

### 3.2 非功能需求

- N1 单层平面、图形单位可配置（默认 1000 单位/米）。
- N2 规模：节点 ≤500、边 ≤1000、出口 ≤50、人数 ≤1000；目标计算 <5s。
- N3 确定性：同一输入重复运行结果一致（E1 无随机）。
- N4 不修改图形（除可视化临时图元）。
- N5 无第三方依赖，仅 `base`；不依赖 at-validate/at-pm/at-plot。
- N6 方言兼容：无 `let/let*`、字符串键、禁止形参 `type`、不使用 `fboundp`/`wcmatch`。
- N7 AI 入口不调用 `entsel/getpoint/ui:input/grread`，失败返回 nil + `princ` 原因。

## 4. 总体架构

### 4.1 包结构

```
packages/at-evac/
├── pkg.lsp          ; 包清单，:FILES 分阶段登记
├── evac.lsp         ; 配置、公共 API、输入校验、编排
├── graph.lsp        ; 网络建图、挂接、最短路
├── sim.lsp          ; 事件驱动排队、指标
├── draw.lsp         ; 可视化/动画（E2）
├── report.lsp       ; 汇总表/CSV/意见书（E2）
├── test.lsp         ; 纯逻辑自测 at-evac:test-run（E1.5）
├── README.md
└── PLAN.md
```

- E1 只登记 `evac` + `graph` + `sim`；E2 再加 `draw` + `report`；
  避免包安装时引用不存在文件。
- 命名空间：`at-evac:`；全局变量按仓库约定可用 `at-evac:*...*`。

### 4.2 模块职责

| 模块 | 职责 | 不负责 |
|---|---|---|
| `evac.lsp` | 参数合并、校验、调用 graph/sim、组装结果 | 几何细节 |
| `graph.lsp` | 节点/边、容差合并、出口/源挂接、Dijkstra | 排队 |
| `sim.lsp` | 人员生成、出口事件队列、指标 | 取图元 |
| `draw.lsp` | 人员位置重建、点/圆绘制、动画 | 计算 |
| `report.lsp` | 汇总行、CSV、可选表格/PDF | 仿真 |

## 5. 数据模型

> 所有 alist 使用**字符串键**（本方言 `:key` 求值为 nil）。

### 5.1 输入 params

```lisp
(list
 (cons "network" (list e1 e2 ...))          ; LINE/LWPOLYLINE/ARC ename
 (cons "exits" (list exit1 exit2 ...))      ; 出口 alist，见 5.2
 (cons "sources" (list src1 src2 ...))      ; 人员源 alist，见 5.3
 (cons "speed" 1.2)                         ; m/s，默认 @evac:speed
 (cons "pre-move" 60.0)                      ; s
 (cons "units" 1000.0)                       ; 图形单位/米
 (cons "tol" 50.0)                           ; 节点合并容差（图形单位）
 (cons "attach-tol" 100.0)                   ; 出口/源挂接容差（图形单位）
 (cons "max-agents" 1000))
```

### 5.2 出口

```lisp
'(("name" . "E1")
  ("point" . (0.0 0.0 0.0))
  ("capacity" . 1.3))          ; 人/s
```

- `capacity` 缺省 `@evac:exit-capacity`；≤0 视为无效。
- `point` 挂到最近网络节点；超过 `attach-tol` 记为不可用并 `princ` 警告。

### 5.3 人员源

```lisp
;; 点 + 人数
'(("point" . (1000.0 0.0 0.0)) ("count" . 30))

;; 闭合房间 + 人数；无 count 时按面积 × density
'(("room" . room-ename) ("density" . 0.5))
```

- 房间面积优先 `vla-get-Area`，失败用闭合多段线点表鞋带公式。
- 缺 `count` 且无 `density` 时用 `@evac:density`（默认 0.5 人/m²），结果标记「估算」。
- 房间质心作为人员源挂接点；质心不在网络上时用最近节点 + 直线接入距离（计入路径）。

### 5.4 图结构（内部）

```lisp
(("nodes" . ((id x y) ...))
 ("edges" . ((id n1 n2 length curve) ...))
 ("adj" . ((nid ((nbr . edge-id) ...)) ...))
 ("exits" . ((exit-index node-id distance) ...)))
```

### 5.5 结果

```lisp
(("total" . 100)
 ("evacuated" . 98)
 ("unreachable" . 2)
 ("evac-time" . 212.4)
 ("avg-time" . 150.2)
 ("median-time" . 148.0)
 ("max-queue" . 17)
 ("per-exit" . (("E1" 40 120.0 17) ...))   ; 名称 人数 清空时间 最大队列
 ("bottlenecks" . (("E1" "容量不足" 17) ...))
 ("unreachable-list" . (("源序号/点" . 2) ...))
 ("assumptions" . ("预动作 60s" "速度 1.2m/s" "房间人数按 0.5 人/m² 估算"))
 ("rows" . 二维表)
 ("agents" . 每人明细))
```

## 6. 算法设计

### 6.1 建图

1. 遍历 network，取曲线端点/顶点（LWPOLYLINE 顶点、ARC 两端、LINE 两端）。
2. 节点合并：距离 ≤ `tol` 视为同一节点；保留首次坐标。
3. 边：相邻顶点/端点构成边，长度用 `vlax-curve-getDistAtParam` 或两点距离。
4. 零长度边忽略；重复边保留最短一条（可选）。
5. 返回 nodes/edges/adj。

复杂度：O(V²) 合并（V≤500 可接受），可用网格/排序优化。

### 6.2 出口挂接与多源最短路

- 每个出口挂最近节点；多个出口同节点允许。
- 多源 Dijkstra：所有出口节点距离 0，初始化 `next-hop`、`exit-id`；
  每次取未访问最小距离节点，松弛邻边；记录每个节点的「下一跳」与「最近出口」。
- 结果：每个节点到最近出口的距离、路径、出口编号。
- 不可达节点距离无穷；人员源挂到不可达节点时进入 `unreachable`。

复杂度：O(V² + E)（邻接表 + 线性找最小），V≤500。

### 6.3 人员源与出口分配

- 每个人员源挂最近节点（attach-tol 内），得到路径长度 `L`、出口 `E`。
- 房间源额外加质心到节点的直线距离。
- 每个人员 `arrival = pre-move + L / speed`（E1 常量预动作；E2 可做分布）。
- 人数超过 `max-agents` 时整体拒绝（返回 nil + 原因），不做静默截断。

### 6.4 出口排队（E1：事件驱动）

> 首版不按时间步，按到达事件排序，解析计算，速度快且可手算复核。

对每个出口：

1. 收集该出口所有人员到达时间 `arrival[]`，升序排序；同时间按源序号/生成序号稳定排序。
2. `service-interval = 1 / capacity`。
3. `free = 0`；对每个到达：
   - `start = max(arrival, free)`
   - `wait = start - arrival`
   - `free = start + service-interval`
   - 记录 `exit-time = free`
4. 出口清空时间 = 最后一个 `free`；最大队列估计 = `ceil(max(wait) / service-interval)`（或事件扫描精确值，E1 用等待/服务间隔估算并在结果中注明）。
5. 总疏散时间 = `max(所有出口清空时间)`。

边界：

- `capacity <= 0` 或 `speed <= 0`：返回 nil + 原因。
- 到达时间相同：按输入顺序稳定处理。
- 无人员：`evac-time=0`，`evacuated=0`。

### 6.5 指标

- `total`：所有源人数之和（含估算）。
- `evacuated`：有路径并完成服务的人数；`unreachable`：无路径人数。
- `evac-time`：最后一人完成时间。
- `avg-time` / `median-time`：每人的 `exit-time`（含预动作）统计。
- `per-exit`：人数、清空时间、最大队列。
- `bottlenecks`：队列 > 阈值（默认 5）或清空时间显著高于其他出口。
- `assumptions`：预动作、速度、容量、密度、单位、估算标记。

### 6.6 可视化位置重建（E2）

给定时间 t 与人员：

- `t < pre-move`：位于源点。
- `pre-move <= t < arrival`：沿路径按 `speed*(t-pre-move)` 行走。
- `arrival <= t < exit-time`：位于出口（排队）。
- `t >= exit-time`：已疏散（隐藏）。

动画：按固定帧间隔重绘；人员 ≤200；超过时抽样或只画汇总点。
实现使用 `sleep` 快照逐帧重绘；不使用 `grread`（ZWCAD/MCP 下会阻塞），Ctrl+C 中断。

### 6.7 后续扩展（E3/E4）

- E3：边容量/时间步模型，处理走廊瓶颈与拥堵传播。
- E4：网格/元胞自动机或密度模型，支持障碍物与更真实绕行。
- E5：与消防审查联动，输出「最不利疏散时间」到意见书。

## 7. 接口设计

| 函数 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `at-evac:ai-simulate` | `params` | 结果 alist / nil | AI 入口，无交互 |
| `at-evac:simulate` | — | 结果 alist / nil | 交互入口 |
| `at-evac:simulate-csv` | `params file` | 路径 / nil | 汇总+每人明细 CSV |
| `at-evac:build-graph` | `ents tol` | 图 alist / nil | 可测内部接口 |
| `at-evac:attach-points` | `graph points tol` | 挂接表 | 出口/源挂接 |
| `at-evac:dist-to-exits` | `graph exits` | 节点距离表 | 多源 Dijkstra |
| `at-evac:run-queues` | `agents exits capacity` | 结果 alist | 事件排队核心 |
| `at-evac:report-rows` | `result` | 二维表 | 汇总/分出口行 |
| `at-evac:draw-agents` | `result opts` | ename 表 | 静态可视化 |
| `at-evac:animate` | `params opts` | nil | 动画（E2） |
| `at-evac:from-fire` | `fire-params` | params | 从消防参数提取 |
| `at-evac:validate-input` | `params` | 规范化 params / nil | 校验/补默认 |
| `at-evac:test-run` | — | 通过/失败表 | 纯逻辑自测 |

参数校验规则：

- network 非空且元素为 ename；
- exits 至少 1 个，point 有效，capacity >0；
- sources 至少 1 个，count>0 或房间面积>0；
- speed/pre-move/timestep/units >0（pre-move 可为 0）；
- max-agents 超限拒绝。

## 8. 交互与菜单

菜单组「疏散仿真」：

- 疏散仿真（交互）
- 疏散动画（E2）
- 显示参数
- 导出 CSV

交互流程：

1. 选网络（LINE/LWPOLYLINE/ARC）。
2. 选出口：点选点/块插入点，或输入坐标；可循环多个。
3. 人员源：点选房间/点，输入人数；可循环。
4. 输入速度/预动作/出口能力（默认值）。
5. 运行 → 打印汇总 → 可选 CSV/动画。

## 9. 可视化设计（E2）

- 人员标记：POINT 或小圆（半径按图幅/人数自适应），按出口或状态着色。
- 状态色：行走（绿）、排队（黄）、已疏散（隐藏）、不可达（红）。
- 图例/文字：总人数、时间、各出口人数。
- 动画：帧间隔可配（人员默认 1s/帧，烟雾默认 5s/帧），人员上限 200；
  超过上限提示并抽样；用 `sleep` 快照，Ctrl+C 可中断，正常结束清理临时图元。
- 所有临时图元记录在局部表，结束/出错时删除；不修改原图。

## 10. 报告与导出

### 10.1 CSV

汇总表列：`总人数/已疏散/不可达/总疏散时间/平均/中位/最大队列`。
分出口表列：`出口/人数/清空时间/最大队列`。
每人明细列：`编号/源/出口/路径长度/到达时间/开始服务/疏散完成/等待时间`。

### 10.2 表格/意见书（可选）

- 复用 `at-validate:ai-report-table` 的通用表格（若已提取到 lib）；
  未提取时先在 at-evac 内实现最小表格。
- 标题「疏散自检报告」，不写审查结论。
- 图框可内置 A3，at-pm 可用则用；PDF 用 `plot:to-pdf` 回退。

## 11. 与消防审查集成

- `at-validate:ai-fire-check` 的 `corridors`/`exits` 可直接传给
  `at-evac:from-fire`，生成 network/exits。
- 可选：消防检查结果增加 `evac-time` 字段；仅当 at-evac 已安装/加载时调用，
  不增加 at-validate 硬依赖。
- 输出仍为自检提示，不改变消防审查口径。

## 12. 参数与配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@evac:units-per-meter` | 1000.0 | 图形单位/米 |
| `@evac:speed` | 1.2 | 步行速度 m/s |
| `@evac:pre-move` | 60.0 | 预动作时间 s |
| `@evac:exit-capacity` | 1.3 | 出口通行能力 人/s |
| `@evac:density` | 0.5 | 房间人数密度 人/m² |
| `@evac:max-agents` | 1000 | 最大人数 |
| `@evac:queue-threshold` | 5 | 瓶颈队列阈值 |
| `@evac:draw-limit` | 200 | 动画人数上限 |
| `@evac:units-mode` | "network" | E1 只支持 network |

所有默认值均为**示例**，README/PLAN 标注需按项目与规范标定。

## 13. 校验与测试

### 13.1 解析算例（E1 必须全部通过）

| 编号 | 输入 | 期望 |
|---|---|---|
| T1 | 40m 走廊，1 人，1.2m/s，pre=0，容量大 | evac-time 33.33 ±0.1 |
| T2 | 出口处 10 人，容量 1/s，行走 0 | 最后完成 10.0 ±0.01 |
| T3 | 出口处 3 人，容量 0.5/s | 完成时间 6.0 ±0.01 |
| T4 | 两出口，源距 10m/30m | 选 10m 出口；调整后切换 |
| T5 | pre-move=60，T1 | 93.33 ±0.1 |
| T6 | 网络断开/源超出 attach-tol | unreachable 计数，不误判 |
| T7 | 1000mm=1m 单位换算 | 长度/时间正确 |
| T8 | 同输入运行 2 次 | 结果完全一致 |
| T9 | 无出口/无源/容量 0 | nil + 原因 |
| T10 | 人数 > max-agents | 拒绝，不截断 |

### 13.2 边界与异常

- 零长度曲线、重复节点、重复边。
- 出口与源在同一节点。
- 房间无面积/非闭合。
- 中文字符出口名/CSV 编码。
- 大量人员（1000）性能。
- 动画超限、临时图元清理。

### 13.3 测试方式

- `at-evac:test-run`：纯逻辑（graph/sim）在 CAD 内运行，打印通过/失败表。
- CAD 实测：构造线/多段线，调用 `ai-simulate`，记录真实返回值。
- 不在测试脚本使用 `entsel/getpoint`；交互入口只人工验证。

## 14. 实施批次与任务拆解

### E0 · 设计与脚手架（2h）

- 新建包目录、pkg.lsp、README/PLAN 骨架、配置项。
- 确定返回结构、错误码/提示。
- 产出测试数据构造脚本（不依赖交互）。

### E1 · 核心（14h）

| 任务 | 估算 |
|---|---|
| 图构建（端点/顶点、容差合并、邻接表） | 4h |
| 多源 Dijkstra + 路径/出口分配 | 3h |
| 事件驱动出口排队 + 指标 | 3h |
| `ai-simulate` / `validate-input` / CSV | 2h |
| 纯逻辑测试 `test-run` + 修缺陷 | 2h |

验收：T1~T10 全部通过；lint 0 error；CAD 实测记录。

### E1.5 · 文档与校验（4h）

- README：参数表、假设、限制、示例、AI 入口。
- PLAN：批次、已知限制、后续 E2/E3。
- `docs/cad-regression-cases.md` 增加疏散算例。
- 版本 0.0.1；lint/validate。

### E2 · 可视化与报告（8h）

| 任务 | 估算 |
|---|---|
| 人员位置重建 + `draw-agents` | 2h |
| 动画/清理（≤200 人） | 2h |
| 汇总表/分出口/每人明细 CSV | 2h |
| 可选报告表/PDF + 文档 | 2h |

验收：40m 算例可视化正确；200 人动画不卡死；CSV 列名一致；lint 0 error。

### E3 · 边容量/时间步（可选，12h）

- 边容量、节点容量、排队传播；时间步模拟。
- 与 E1 结果对照；默认仍用事件模型。
- 验收：单瓶颈边导致排队；与解析解误差 <5%。

### E4 · 网格/CA（可选，16h）

- 栅格化可步行区域、障碍物、八邻域/成本场、人员移动。
- 仅在 E1/E3 验证后评估；不阻塞发布。

### E5 · 消防联动/意见书（可选，4h）

- `at-evac:from-fire`、`at-validate` 可选调用、报告表。
- 验收：消防参数直接生成仿真结果。

**必做总计：E0+E1+E1.5+E2 ≈28h；可选 E3+E4+E5 ≈32h。**

## 15. 验收标准（DoD）

- T1~T10 全部通过，且结果可手算复核。
- `atlisp-lint` 0 error；`validate-all.sh at-evac` PASSED。
- AI 入口无交互；缺参数返回 nil + 明确原因。
- 不修改原图；动画临时图元全部清理。
- README/PLAN 完整：参数、假设、限制、示例、版本。
- CAD 实测记录真实人数/时间/各出口/瓶颈。
- 结果明确标注「方案级自检，非认证模型」。

## 16. 风险与缓解

| 风险 | 影响 | 缓解 |
|---|---|---|
| 网络端点未连接 | 低估/不可达 | 容差可配；结果列出不可达；文档要求检查网络 |
| 人数/密度估算 | 结果偏差 | 显式标记估算；优先要求传入人数 |
| 出口能力/速度参数 | 结果偏差 | 参数可配；README 给标定建议 |
| 只做出口排队 | 低估走廊拥堵 | E1 文档声明；E3 增加边容量 |
| AutoLISP 性能 | 大场景慢 | 人数/节点上限；事件驱动；可视化限流 |
| 动画卡 CAD | 体验差 | 默认抽样/限 200；AI 不算动画 |
| 被误当认证模型 | 合规风险 | 全链路「自检/非认证」措辞；不写审查结论 |
| 输入数据来自不同专业 | 网络/出口不一致 | 提供 `validate-input` 清单与警告 |

## 17. 方言与兼容约束

- 无 `let/let*`；局部变量用形参/`setq`。
- alist 键一律字符串；禁止未引用 `:key`。
- 形参不得叫 `type`（用 `stype`/`shape` 等）。
- 不使用 `fboundp`；用 `(if (null fn) ...)` 或 `require`。
- 不用 `wcmatch`；模式匹配用 `vl-string-search`/显式比较。
- `and/or` 只返回 T/nil，不依赖返回值。
- `entmakex` 列表不得含 nil；可视化图元用 `vl-remove nil`。
- 避免 `entsel/getpoint` 的 AI 路径；交互入口单独隔离。
- 文件 UTF-8；行长 ≤100；docstring 说明+返回值+示例。

## 18. 开放问题

1. 默认出口能力 1.3 人/s、速度 1.2m/s、预动作 60s、密度 0.5 人/m² 是否合适？
   —— 作为示例，按项目/规范标定。
2. E1 是否加入边容量？—— 暂不，E3 再做；先保证可手算复核。
3. 可视化动画是否用 `grread`？—— 不用；改用 `sleep` 快照逐帧重绘，避免 ZWCAD/MCP 阻塞。
4. 是否把通用表格提取到 lib？—— 优先，但可先最小实现。
5. 与 at-validate 的联动是否默认开启？—— 默认关闭，显式传参。

## 19. 交付物

- `packages/at-evac/` 包（按批次）。
- `packages/docs/feature-plan-20261208-evacuation.md`（本文件）。
- `packages/at-evac/test.lsp` + CAD 实测记录。
- `plans/pending/` 中 E1/E2 执行计划。
- README/PLAN、版本、AI 入口表。

## 20. 实施记录

### 2026-12-07 · E0/E1 ✅

- 新包 `packages/at-evac`：`pkg.lsp` 0.0.1、`graph.lsp`、`sim.lsp`、`evac.lsp`、
  `test.lsp`、`README.md`、`PLAN.md`。
- 已实现：LINE/LWPOLYLINE/ARC 建图、节点容差合并、多段线 bulge 弧长、
  多源 Dijkstra、事件驱动出口排队、人员/出口挂接、房间面积/密度估算、
  `ai-simulate` / `simulate` / `simulate-csv`、汇总/分出口/瓶颈/不可达、菜单。
- **CAD 实测**：
  - 40m 走廊、1 人、1.2m/s、预动作 0 → `33.3334s`；
  - 10 人、出口能力 1 人/s → `10.0s`，最大队列 9；
  - 两出口各 10m：3 人走 E1、2 人走 E2，总时间 `8.334s`；
  - 断开人员源 5 人 → `unreachable-count 5`，evacuated 2；
  - 100m² 房间、密度 0.5 → 50 人（标注估算），evac-time 14.23s；
  - CSV（汇总+每人明细）330 字节；
  - T1~T4 纯逻辑自测 PASS。
- 静态验证：5 个 LISP 文件 0 error；`validate-all.sh at-evac` PASSED。
- 已知限制：仅出口排队、单层、网络端点必须连通；参数为示例。

### 2026-12-08 · 烟雾耦合 ✅ 首版（单向）

- `smoke.lsp`：支持 `smoke-zones`（时间区间 + 矩形 + 能见度/CO/温度）和
  `smoke`（时间片 + 二维行表）；`smoke-cell` 供 CA 读取。
- CA 集成：能见度降速、CO/温度/剂量失能、出口烟封锁等待；输出暴露/失能/烟封锁/
  最低能见度/最高 CO。
- CAD 实测：出口区 temp=80 → 0 疏散/1 未完成/1 暴露/1 烟封锁；
  全走廊能见度 3m → 17.0s 增至 55.0s；CO 1000ppm → 1 人失能。
- 原型：`smoke-source`（火源径向扩散时间片）、`draw-smoke`、`smoke-demo`；
  `smoke-demo-animate` 动态演示（20 帧、5s/帧、1.0s 间隔、约 20s、烟雾上限 40 点/帧）；
  CAD 实测 40×20m、火源 (10,2)m、20 人 → 20/20 疏散、93.0s、20 暴露、
  min-vis 2.70、max-CO 242；烟雾 197 点、人员 20、报告 14 行。
- 边界：单向、不计算烟气流场、不做动态绕烟重路由；不是认证模型。

### 2026-12-08 · E4 ✅ 首版

- `grid.lsp`：闭合边界/障碍物栅格化；可步行网格；出口距离场（chamfer 近似欧氏）；
  `grid-max-cells` 上限。
- `ca.lsp`：元胞自动机移动、单元冲突等待、密度降速、出口容量排队；
  `mode="grid"` + `boundary/obstacles/grid-size`；输出与 E1/E2 兼容。
- CAD 实测：20m×10m 边界、500mm 网格（40×20）：
  - 1 人 → 16.50s；
  - 10 人 → 25.00s、最大队列 10；
  - 完整隔墙 → unreachable 5；
  - 带缺口隔墙路径绕行且未穿越障碍；
  - 距离场采样 200 点、汇总 9 行。
- 简化：一格一人、确定性冲突、障碍按整格近似；不是认证模型。
- 增强：单元最大人数 `cell-capacity`（默认 2）、预动作离散 `pre-move-spread`；
  网格缓存键包含全部顶点，几何变化自动失效。
- 性能优化：距离场行内更新、`next` 下一跳预计算、同布局网格缓存、grid-dt=1.0；
  200×100 网格/100 人：首次约 11s，重复约 1s。
- C# 数组微基准（同规模距离场/人员循环）约 1ms/0.1ms，说明解释执行 +
  链表结构约 2~4 个数量级差距；实时大场景建议 .NET 插件，AutoLISP 侧缓存/降采样。

### 2026-12-07 · E2/E3 ✅ 首版

- `draw.lsp`：`agent-position` 时间采样、`draw-agents` 圆点、`draw-report` 汇总文字、
  `animate` / `animate-result` / `draw-last` / `animate-last`；人员上限 200，按出口着色。
  CAD 实测：3 人 t=0/10s 各 3 个标记，位置 (0,0)/(12000,0)；汇总 9 个 TEXT。
  动画改为 `sleep` 快照 + 每帧 `REGEN`（不使用 `grread`），MCP 实测 20 帧、约 22s、无卡死。
  AutoCAD 2021-2024 增加 C# 瞬态叠加层（DrawableOverrule + TransientManager）
  + WinForms Timer：LISP 一次性传入全部帧，C# 定时更新，调用立即返回；
  不可用时自动回退到同步实体+`REGEN`。
- `step.lsp`：边令牌容量 + 时间步推进 + 节点/出口排队 + 未完成统计；
  `mode="step"`、`edge-capacity>0` 启用。
  CAD 实测：10 人/10m/边容量 1 人·s⁻¹/dt=0.1 → 18.10s，最大队列 9；
  边容量 100 → 9.40s；`max-time=5` → unfinished 10。
- 简化：全网络统一边容量；无反向流/密度/溢出传播；dt 粒度影响结果；
  边级瓶颈已统计（`edge-maxq`），出口瓶颈同表输出。E4 网格/CA 仍为可选。

## 21. 变更记录

- 2026-12-07：创建疏散仿真专项计划；确定 E1 事件驱动出口排队、
  E2 可视化/报告、E3/E4 可选扩展。
- 2026-12-07：E0/E1 实现并 CAD 实测；新增 `at-evac` 包。
- 2026-12-07：E2 可视化/报告、E3 边容量/时间步首版实现并实测。
- 2026-12-08：E4 网格/CA 首版实现并实测。
- 2026-12-08：E4 多人单元/预动作离散/缓存键修正；E5 消防参数联动（`fire.lsp`）。
- 2026-12-08：简化烟雾耦合（`smoke.lsp`，单向烟→人）。
