# at-evac 计划

## 疏散仿真（2026-12-07）

来源：`docs/feature-plan-20261208-evacuation.md`。

### 已完成

- ✅ **E0 设计/脚手架**：包结构、配置、输入/结果结构、纯逻辑测试框架。
- ✅ **E1 核心（代码）**：
  - `graph.lsp`：LINE/LWPOLYLINE/ARC 建图；节点容差合并；多段线 bulge 弧长；
    多源 Dijkstra（dist/prev/exit）。
  - `sim.lsp`：事件驱动出口排队；到达/开始服务/完成/等待；平均/中位/最大队列/
    分出口/瓶颈。
  - `evac.lsp`：参数校验与默认；出口/人员源挂接；房间面积/密度估算；
    `ai-simulate` / `simulate` / `simulate-csv` / `print-result` / `help`；菜单。
  - `test.lsp`：T1~T4 纯逻辑自测（单走廊/排队/低能力/预动作）。
- ✅ **E1.5 文档**：README/PLAN；示例与限制。
- ✅ **E2 可视化/报告（代码 + 部分实测）**：
  - `draw.lsp`：`agent-position` 时间采样、`draw-agents` 圆点、`draw-report` 汇总文字、
    `animate`/`animate-result`/`draw-last`/`animate-last`；人员上限 200，按出口着色。
  - CAD 实测：3 人、t=0/10s 各 3 个标记，位置 (0,0)/(12000,0)；汇总 9 个 TEXT。
  - 动画为 `sleep` 快照，不使用 `grread`（避免 MCP 卡死）；已 MCP 实测 20 帧。
- ✅ **E3 边容量/时间步（首版）**：
  - `step.lsp`：边令牌容量、时间步推进、节点/出口排队、未完成统计；
    `mode="step"` + `edge-capacity>0` 启用。
  - CAD 实测：10 人、10m、边容量 1 人/s、dt=0.1 → 18.10s，最大队列 9；
    边容量 100 → 9.40s；`max-time=5` → unfinished 10。
  - 简化：全网络统一边容量；无反向流/密度/溢出传播；dt 粒度影响结果；
    边级瓶颈已统计（`edge-maxq`），出口瓶颈同表输出。
- ✅ **CAD 实测（2026-12-07）**：
  - 40m 走廊、1 人、1.2m/s、预动作 0 → `33.3334s`；
  - 10 人、出口能力 1 人/s → `10.0s`，最大队列 9；
  - 两出口各 10m：3 人走 E1、2 人走 E2，总时间 `8.334s`；
  - 断开的人员源 5 人 → `unreachable-count 5`，evacuated 2；
  - 100m² 房间、密度 0.5 → 50 人，结果标注「按密度估算」，evac-time 14.23s；
  - CSV（汇总+每人明细）330 字节；
  - T1~T4 纯逻辑自测全部 PASS。

### 待办

- ✅ **CAD 实测**：见上方 E1.5；测试图元与 CSV 已清理。
- ✅ **E2 可视化/报告**：人员点/圆、动画、汇总文字（PDF 意见书可选未做）。
- ✅ **E3 边容量/时间步（首版）**：令牌容量 + 时间步 + 边/出口瓶颈统计。
- ✅ **E4 网格/CA（首版）**：`grid.lsp` 栅格化边界/障碍、chamfer 距离场；
  `ca.lsp` 元胞自动机移动、单元冲突等待、密度降速、出口排队；
  `mode="grid"` + `boundary/obstacles/grid-size`。
  CAD 实测：20m×10m/500mm 网格（40×20）、1 人 → 16.50s；
  10 人 → 25.00s、最大队列 10；完整隔墙 → unreachable 5；
  带缺口隔墙路径绕行且未穿越障碍；距离场采样 200 点。
- ✅ **E4 性能优化**：距离场行内更新、每单元预计算 `next` 下一跳、
  同布局网格缓存、grid-dt 默认 1.0。200×100 网格/100 人：首次约 11s，
  重复运行约 1s；C# 数组微基准同规模约 1ms/0.1ms（2~4 个数量级差距）。
- ✅ **网格缓存正确性**：缓存键含边界/障碍物句柄 + 全部顶点 + 出口点 + 单元尺寸；
  几何修改或 `at-evac:grid-clear-cache` 后重建。
- ✅ **E4 网格/CA（首版）**：可步行栅格、障碍物、密度降速、CA 移动。
  支持单元最多 `cell-capacity` 人、密度降速、预动作离散。
  ⬜ 后续：随机冲突、障碍物半格精度；逐时历史动画已支持。
- ✅ **E5 消防联动**：`fire.lsp` — 消防检查 `corridors` + 出口/人员源 →
  网络模式仿真/CSV；CAD 实测 2 人 → 93.34s（默认预动作 60s）。
  ✅ **自动调用 at-validate**：`at-evac:ensure-validate` 按需加载 at-validate
  （可选依赖，缺失不报错）；`fire-auto-check` 自动调用
  `at-validate:ai-fire-check`；`fire-simulate`/`fire-simulate-csv` 自动触发检查
  （仿真结果附 `fire-check`，原契约不变）；`fire-eval` 自动组合并给检查结果追加
  `evac-time`/`evac-unreachable`/`evac`。
- ✅ **烟雾耦合（首版，单向烟→人）**：`smoke.lsp` — `smoke-zones`（时间区间+矩形+
  能见度/CO/温度）或 `smoke`（时间片+二维行表）；影响速度、出口可用性、CO 剂量/失能。
  CAD 实测：出口区 temp=80 → 0 疏散/1 未完成/1 暴露/1 烟封锁；
  全走廊能见度 3m → 17.0s 增至 55.0s；CO 1000ppm → 1 人失能。
  ⬜ 未做：CFD 双向耦合、动态绕烟重路由、烟气层高度。
- ✅ **烟雾原型**：`smoke-source` 火源径向扩散（时间片/速度/最大半径/falloff）、
  `draw-smoke` 烟雾网格绘制、`smoke-demo` 一键演示。
  CAD 实测：40×20m、火源 (10,2)m、20 人 → 20/20 疏散、93.0s、
  20 人暴露、min-visibility 2.70、max-CO 242；烟雾 197 点、人员 20、报告 14 行。
- ✅ **动态烟雾演示**：`smoke-demo-animate` → `animate-smoke-async`（20 帧，5s/帧、
  1.0s 间隔、约 20s，烟雾上限 40 点/帧）；人员半径 300；MCP 下 20/20 疏散、93.0s。
- ✅ **通用瞬态叠加层 + 定时器（at-runtime）**：`@runtime:overlay-*`
  （DrawableOverrule + TransientManager + WinForms Timer，AutoCAD 2021-2024/net48）；
  LISP 一次性传入全部帧，C# 定时更新瞬态圆点，调用立即返回，不建/删实体、
  不逐帧 `REGEN`。DLL 缺失或其它平台自动回退；.53 全场景实测 2.3s 返回/
  约 20s 播完，.51 缩减场景实测 0.8s 返回/17 帧完成。

### 已知限制

- 单层平面；网络端点未连接会进入不可达/低估。
- `event` 模式只有出口排队，走廊内拥堵不计；`step` 模式用统一边容量近似，
  无反向流/密度/溢出传播，结果受 dt 影响。
- 速度/预动作/出口能力/密度均为示例参数，需按项目标定。
- 不是认证模型，不输出审查结论。

### 验收算例（E1）

| 编号 | 输入 | 期望 |
|---|---|---|
| T1 | 40m 走廊，1 人，1.2m/s，预动作 0，能力 100 | 33.33s |
| T2 | 10 人，出口能力 1 人/s | 10.0s |
| T3 | 3 人，出口能力 0.5 人/s | 6.0s |
| T4 | 预动作 60 + 40m/1.2 | 93.33s |
| T5 | 两出口按距离分配 | 近出口优先 |
| T6 | 断开的人员源 | unreachable 计数 |
| T7 | 单位 1000/mm | 长度/时间正确 |
| T8 | 同输入重复运行 | 结果一致 |
| T9 | 无出口/无源/容量 0 | nil + 原因 |
| T10 | 人数 > max-agents | 拒绝，不截断 |

## 0.2.0 CAE 增强（2026-12-17）

### 已完成

- ✅ **t² 火灾 + 烟气层模型**：`cae.lsp` 新增 `at-evac:smoke-growth-slices`，
  基于 t² 火 HRR、产烟体积、排烟量计算烟气层充满度并生成时间片；`smoke-source`
  支持 `"model" "t2"`，网格 CA 自动使用该模型。
- ✅ **场景对比**：`at-evac:ai-compare` / `compare-csv`，比较总人数、疏散时间、
  平均时间、最大队列、烟雾暴露、失能、烟封锁、最低能见度、最高 CO 等。
- ✅ **HTML/SVG 报告**：`at-evac:write-html-report` / `html-report`，包含指标表、
  总疏散时间横向条形图、场景假设。
- ✅ **CAE 对比演示**：`at-evac:ai-cae-demo`（40×20m、隔墙、12 人、3 场景）与
  `at-evac:cae-demo`（报告+绘制基线烟雾/人员/汇总）；菜单增加「CAE 场景对比演示」。
- ✅ **纯逻辑自测**：T5 t² 火 HRR、T6 烟气层封顶、T7 排烟折减，共 T1~T7 通过。
- ✅ **CAD 实测**：三场景结果见 README；`smoke-growth-slices` 与 `ai-cae-demo`
  在 AutoCAD 24.1s 实测通过。

### 后续

- 烟气层模型按房间/隔间分区（多区网络）与烟羽流公式标定
- 双向耦合（烟影响路径 → 疏散反馈到烟控/排烟）
- 楼梯/电梯/跨层疏散
- HTML 报告增加逐时曲线（剩余人数、CO、能见度）
