# @疏散仿真

方案级疏散自检：在 CAD 平面图上用走廊网络/网格 + 出口 + 人员源，估算总疏散时间、
出口负载与排队瓶颈，并可叠加简化烟雾耦合原型。

> **定位**：方案比较/自检/教学演示辅助，不是消防性能化设计或疏散仿真认证模型。
> 不建模 CFD/双向耦合、人员行为差异、楼梯/电梯、跨层疏散；
> 不输出审查结论。

## 依赖

- `base` 包
- 可选：`at-runtime`（AutoCAD 2021-2024 的 .NET 定时器/叠加层）

## 安装

```lisp
@I at-evac
```

或：

```lisp
(@:package-install "at-evac")
```

## 源文件

| 文件 | 说明 |
|---|---|
| `graph.lsp` | LINE/LWPOLYLINE/ARC 建图、节点容差合并、多源 Dijkstra |
| `sim.lsp` | 事件驱动出口排队、时间/队列指标（E1） |
| `step.lsp` | 时间步 + 边容量/拥堵模拟（E3） |
| `grid.lsp` | 栅格化、障碍物、距离场（E4） |
| `ca.lsp` | 元胞自动机人员移动/冲突/密度（E4） |
| `fire.lsp` | 消防检查参数 → 疏散仿真（E5） |
| `smoke.lsp` | 简化烟雾耦合：time zones / 时间片烟场（单向） |
| `evac.lsp` | 参数校验、公共 API、CSV、交互入口 |
| `draw.lsp` | 人员标记、按时间快照、动画、汇总文字（E2） |
| `cae.lsp` | t² 火灾烟气增长、场景对比、HTML/SVG 报告、CAE 演示 |
| `test.lsp` | 纯逻辑自测 `at-evac:test-run` |

## 通用 .NET 叠加层（可选，需 at-runtime）

动画优先使用 `at-runtime` 的通用 `DrawableOverrule + TransientManager + Timer`
（AutoCAD-CS 风格）：LISP 一次性传入全部帧，C# 定时器逐帧更新瞬态图形，
`smoke-demo-animate` 立即返回，不阻塞命令队列，也不逐帧 `REGEN`。其它平台、
DLL 未加载或 at-runtime 未安装时，自动回退到同步实体+`REGEN`。

```bash
cd packages/at-runtime
./build-overlay.sh
# 产物：net/2021-2024/at-runtime-AutoCAD.dll
```

`at-evac:overlay-*` 是兼容薄壳，实际委托 `@runtime:overlay-*`；也可直接用
`(@runtime:overlay-status)`、`(@runtime:overlay-end)`。当前矩阵仅覆盖
AutoCAD 2021-2024（net48），2025+ / ZWCAD / GStarCAD / BricsCAD 走回退路径。

## 模型

- 网络：LINE / LWPOLYLINE / ARC；节点取端点/顶点，距离 ≤ `tol` 合并；
  边权为曲线长度（多段线圆弧按 bulge 弧长）。
- 出口：点 + 通行能力（人/s）；挂到最近网络节点。
- 人员源：点 + 人数，或闭合房间 + 人数/密度（缺人数时按密度估算）。
- 路径：多源 Dijkstra（所有出口距离 0），每人选最近出口。
- 排队：事件驱动。到达时间 = 预动作 + 路径长度/速度；
  出口按能力顺序服务，记录开始服务/完成/等待/清空时间。
- 模式：
  - `event`（默认）：出口排队，解析计算；
  - `step`：时间步 + 边容量（`edge-capacity`>0），可模拟走廊瓶颈；
  - `grid`：网格/元胞自动机，支持任意闭合边界、障碍物、绕行与单元冲突；
  单元最多 `cell-capacity` 人，支持密度降速与预动作离散。
- 烟雾耦合（单向，烟 → 人）：
  - `smoke-zones`：时间区间 + 矩形区域 + 能见度/CO/温度；
  - `smoke`：时间片 + 二维行表（visibility/co/temp）；
  - `smoke-source`：火源 + 径向扩散原型（slice/speed/max-radius/falloff），
    自动生成时间片；`model="t2"` 时使用 `cae.lsp` 的 t² 火灾增长 + 烟气层模型
    （alpha / peak-hrr / ceiling-height / smoke-rate / exhaust / spread-speed）；
  - 影响速度、出口可用性、CO 累计剂量/失能；不做 CFD/双向耦合。
- CAE 场景对比：同一平面上运行多个参数方案，汇总总疏散时间、已疏散、失能、
  烟雾暴露、最低能见度、最高 CO 等指标，导出 CSV 或 HTML/SVG 报告。

## 输入格式

```lisp
(setq params
      (list
       (cons "network" (list line1 polyline1))
       (cons "exits"
             (list (list (cons "name" "E1")
                         (cons "point" '(40000.0 0.0 0.0))
                         (cons "capacity" . 1.3))))
       (cons "sources"
             (list (list (cons "point" '(0.0 0.0 0.0))
                         (cons "count" . 20))))
       (cons "speed" 1.2)
       (cons "pre-move" 60.0)
       (cons "units" 1000.0)
       (cons "mode" "event")))

;; grid 模式示例（boundary/obstacles 为闭合多段线 ename）
(setq gparams
      (list (cons "boundary" (list boundary))
            (cons "obstacles" (list wall))
            (cons "exits" exits)
            (cons "sources" sources)
            (cons "mode" "grid")
            (cons "grid-size" 500.0)))
```

人员源也可以使用房间：

```lisp
(list (list (cons "room" room-ename) (cons "count" 50))
      (list (cons "room" room2) (cons "density" 0.5)))
```

## 函数

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-evac:ai-simulate` | `params` | AI 入口：仿真并返回结果 alist |
| `at-evac:simulate` | — | 交互：选网络/出口/人员源 → 运行 → 可选 CSV |
| `at-evac:simulate-csv` | `params file` | 汇总 + 每人明细 CSV |
| `at-evac:build-graph` | `ents tol` | 建图（可测接口） |
| `at-evac:dist-to-exits` | `graph exits` | 多源 Dijkstra |
| `at-evac:run-queues` | `agents exits threshold` | 出口排队核心 |
| `at-evac:report-rows` | `result` | 汇总二维表 |
| `at-evac:print-result` | `result` | 命令行打印 |
| `at-evac:csv-save` | `rows file` | 二维表写 CSV |
| `at-evac:draw-agents` | `result t opts` | 画时间 t 的人员标记 |
| `at-evac:draw-grid` | `result opts` | 网格距离场采样点 |
| `at-evac:from-fire` | `fire-params exits sources` | 消防参数 → 网络模式 params |
| `at-evac:ensure-validate` | — | 按需加载 at-validate（可选依赖），可用返回 T |
| `at-evac:fire-auto-check` | `fire-params` | 自动调用 at-validate:ai-fire-check，返回检查结果/nil |
| `at-evac:fire-simulate` | `fire-params exits sources` | 消防参数 → 仿真（自动调用 at-validate，结果附 `fire-check`） |
| `at-evac:fire-eval` | `fire-params exits sources` | 自动组合消防检查 + 仿真，返回检查结果并附 `evac-time`/`evac` |
| `at-evac:fire-simulate-csv` | `fire-params exits sources file` | 消防参数 → CSV（自动调用 at-validate，不改 CSV 格式） |
| `at-evac:smoke-at-point` | `zones pt t` | 矩形烟区取值 |
| `at-evac:smoke-cell` | `grid smoke zones t idx` | 网格单元烟雾值 |
| `at-evac:smoke-blocked-p` | `sm` | 是否因烟不可用 |
| `at-evac:smoke-speed-factor` | `sm` | 速度折减系数 |
| `at-evac:smoke-source-slices` | `grid source` | 火源 → 径向烟雾时间片 |
| `at-evac:draw-smoke` | `result t opts` | 绘制烟雾网格采样 |
| `at-evac:draw-smoke-last` | — | 绘制最近结果烟雾 |
| `at-evac:animate-smoke` | `result opts` | 同步烟雾+人员动画（叠加层不可用时回退 REGEN） |
| `at-evac:animate-smoke-last` | — | 最近结果动态演示 |
| `at-evac:smoke-demo` | — | 静态原型演示：40×20m、火源、20 人、出口 |
| `at-evac:smoke-demo-animate` | — | 定时器动态演示（20 帧，约 20s，立即返回） |
| `at-evac:ai-compare` | `scenarios` | 多场景 CAE 对比，返回 rows/results |
| `at-evac:compare-csv` | `scenarios file` | 多场景对比导出 CSV |
| `at-evac:html-report` | `title scenarios file` | 运行对比并输出 HTML/SVG 报告 |
| `at-evac:smoke-growth-slices` | `grid source` | t² 火灾 + 烟气层简化烟雾时间片 |
| `at-evac:ai-cae-demo` | `report-file` | 40×20m 三场景 CAE 演示（无交互） |
| `at-evac:cae-demo` | — | 交互 CAE 演示：对比、HTML 报告、绘制基线 |
| `at-evac:overlay-status` | — | running/paused/done/active/inactive |
| `at-evac:overlay-pause` / `resume` / `stop` | — | 暂停/继续/停止定时器动画 |
| `at-evac:overlay-end` | — | 停止并清除叠加层 |
| `at-evac:draw-report` | `result pt h` | 汇总表文字落图 |
| `at-evac:animate` | `params opts` | 运行并动画（交互） |
| `at-evac:animate-result` | `result opts` | 对已有结果动画 |
| `at-evac:draw-last` / `animate-last` | — | 最近一次结果绘制/动画 |
| `at-evac:test-run` | — | 纯逻辑自测 |
| `at-evac:help` | — | 参数/假设说明 |

## 结果字段

```lisp
(("total" . 100) ("evacuated" . 100) ("evac-time" . 212.4)
 ("avg-time" . 150.2) ("median-time" . 148.0) ("max-queue" . 17)
 ("per-exit" . (("E1" 40 120.0 17) ...))
 ("edge-maxq" . ((0 . 9) ...))
 ("bottlenecks" . (("E1" "出口排队" 17) ...))
 ("rows" . 二维表)
 ("assumptions" . (...))
 ("agents" . 每人明细))
```

## CAE 演示（t² 火灾 + 三场景对比）

`at-evac:cae-demo` 一键演示酒店中庭/大空间方案对比：

- 边界 40m×20m，两道隔墙留 6m 通道，东侧 E1 出口 / 西侧 E2 出口
- 12 人（3 个人员源），t² 火灾源位于东侧出口附近
- 场景：
  1. **基线·单出口+火灾**：仅 E1，无排烟
  2. **双出口+火灾**：E1 + E2
  3. **双出口+排烟**：E1 + E2 + 排烟量 6 m³/s
- 输出：终端对比表、HTML/SVG 报告（默认写到 DWG 所在目录 `at-evac-cae-demo.html`）、
  并在图形中绘制基线烟雾/人员和汇总表

纯逻辑入口：

```lisp
(at-evac:ai-cae-demo "d:/cae-demo.html")
(at-evac:html-report "方案对比" scenarios "d:/report.html")
(at-evac:compare-csv scenarios "d:/compare.csv")
```

自定义 `smoke-source` 使用 t² 模型：

```lisp
(list (cons "point" '(32000.0 10000.0 0.0))
      (cons "model" "t2")
      (cons "t0" 0.0) (cons "duration" 120.0) (cons "slice" 10.0)
      (cons "alpha" 0.5) (cons "peak-hrr" 5000.0)
      (cons "ceiling-height" 3.0)
      (cons "smoke-rate" 0.025)     ; m³/s per kW（演示放大值）
      (cons "exhaust" 0.0)          ; m³/s 排烟量
      (cons "spread-speed" 2.0)
      (cons "max-radius" 20000.0)
      (cons "visibility" 1.5) (cons "co" 1200.0) (cons "temp" 80.0)
      (cons "ambient-temp" 20.0) (cons "falloff" T))
```

## 假设与限制

- 单层平面；网络必须连通到出口；断开的人员源进入不可达计数。
- 速度、预动作、出口能力、密度均为**示例参数**，需按项目/规范标定。
- 房间人数按面积 × 密度时标注「估算」。
- 首版只有出口排队，不建模走廊内拥堵；结果偏乐观时需人工复核。
- 不是认证模型；不得用于性能化设计论证或审查结论。
- t² 火灾/烟气层模型为单区近似，演示用 `smoke-rate`（0.025 m³/s/kW）为放大值，
  仅用于展示场景差异；真实项目需按火灾荷载、烟羽流/排烟计算标定。
- 烟雾暴露统计目前只要进入存在烟雾时间片的单元就会计数，能见度 999 表示未受烟影响。

## 配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@evac:units-per-meter` | 1000.0 | 图形单位/米 |
| `@evac:mode` | `"event"` | event / step |
| `@evac:edge-capacity` | 0.0 | 边通行能力 人/s（step） |
| `@evac:step-dt` | 0.5 | 时间步长 s（step） |
| `@evac:max-time` | 3600 | 最大仿真时间 s |
| `@evac:grid-size` | 500.0 | E4 网格单元尺寸（图形单位） |
| `@evac:grid-max-cells` | 40000 | E4 最大网格单元数 |
| `@evac:density-limit` | 2 | E4 单元人数阈值 |
| `@evac:density-factor` | 0.6 | E4 密度降速系数 |
| `@evac:grid-dt` | 1.0 | E4 时间步长 s |
| `@evac:cache-grid` | T | E4 复用同布局网格 |
| `@evac:cell-capacity` | 2 | E4 单元最大人数 |
| `@evac:pre-move-spread` | 0.0 | 预动作离散范围 s |
| `@evac:record-history` | nil | E4 记录逐时位置（动画用） |
| `@evac:anim-step` | 5.0 | 动态演示仿真步长 s/帧 |
| `@evac:anim-delay` | 1.0 | 动态演示帧间隔 s（越大越慢） |
| `@evac:anim-limit` | 40 | 动态演示烟雾采样上限 |
| `@evac:smoke-vis-low` | 10.0 | 低能见度阈值 m |
| `@evac:smoke-vis-critical` | 5.0 | 危险能见度 m |
| `@evac:smoke-vis-block` | 2.0 | 不可用能见度 m |
| `@evac:smoke-co-limit` | 500 | CO 上限 ppm |
| `@evac:smoke-temp-limit` | 60 | 烟气温度上限 °C |
| `@evac:smoke-dose-limit` | 30000 | CO 累计剂量 ppm·s |
| `@evac:smoke-speed-low` | 0.6 | 低能见度速度系数 |
| `@evac:smoke-speed-critical` | 0.3 | 危险能见度速度系数 |
| `@evac:node-tol` | 50.0 | 节点合并容差（图形单位） |
| `@evac:attach-tol` | 5000.0 | 出口/人员源挂接容差（图形单位） |
| `@evac:speed` | 1.2 | 步行速度 m/s |
| `@evac:pre-move` | 60.0 | 预动作时间 s |
| `@evac:exit-capacity` | 1.3 | 出口通行能力 人/s |
| `@evac:density` | 0.5 | 房间人数密度 人/m² |
| `@evac:max-agents` | 1000 | 最大人数 |
| `@evac:queue-threshold` | 5 | 瓶颈队列阈值 |
| `@evac:draw-layer` | `"0"` | 可视化图层 |
| `@evac:draw-radius` | 100.0 | 人员标记半径（图形单位） |
| `@evac:draw-color` | `"1"` | 人员颜色；非数字=按出口 |
| `@evac:draw-limit` | 200 | 动画人数上限 |

## 状态

2026-12-07 E0/E1/E2/E3 首版完成并 CAD 实测：
- E1：40m/1 人 → 33.33s；10 人/出口 1/s → 10.0s（队列 9）；
  两出口各 10m → 3/2 人、8.334s；断开 5 人 → unreachable 5；CSV 330 字节。
- E2：时间 0/10s 人员标记 3 个；汇总文字 9 行；动画代码已实现（交互，未自动测试）。
- E3：10 人、10m、边容量 1 人/s → 18.10s、最大队列 9；
  边容量 100 → 9.40s；`max-time=5` → unfinished 10。
- E4：20m×10m 边界、500mm 网格（40×20）、1 人 → 16.50s；
  10 人 → 25.00s、最大队列 10（单元上限 2 时 26.00s/队列 8）；
  完整隔墙 → unreachable 5；带缺口隔墙路径绕行且不穿障碍；
  网格距离场采样 200 点。
- E5：消防 corridors + 出口/人员源 → 事件模式仿真（2 人 → 93.34s，默认预动作 60s）。
- E5 自动联动：`fire-simulate`/`fire-simulate-csv` 按需加载并自动调用
  `at-validate:ai-fire-check`；`fire-eval` 返回检查结果 + `evac-time`/`evac`；
  未安装/加载 at-validate 时保持原仿真行为（不产生硬依赖）。
- 烟雾耦合：出口区 temp=80 → 0 疏散/1 未完成/1 暴露/1 烟封锁；
  全走廊能见度 3m → 17.0s 增至 55.0s、min-visibility 3.0；
  全走廊 CO 1000ppm → 1 人失能、max-co 1000。
- 动态演示 `smoke-demo-animate`：20 帧（5s/帧、1.0s 间隔，约 20s），
  20/20 疏散、93.0s；烟雾上限 40 点/帧；人员标记半径 300。
  AutoCAD 24.x 实测走 C# 定时器 + 瞬态叠加层（`overlay-timer`），
  调用立即返回，不再阻塞命令队列，也不逐帧 `REGEN`；.53 全场景 20/20，
  .51 缩减场景 5/5、77.001s 验证通过。
- 原型演示 `at-evac:smoke-demo`：40×20m、火源 (10,2)m、20 人、出口 (40,10)m；
  **20/20 疏散、93.0s、20 人暴露、min-visibility 2.70、max-CO 242**；
  绘制烟雾 197 点、人员 20 个、汇总 14 行。
E4 为简化 CA：一格一人、确定性冲突、统一边容量参数；仍非认证模型。

### CAE 对比演示（2026-12-17，0.2.0）

- t² 火灾模型：`smoke-growth-slices` 支持 alpha/peak-hrr/ceiling-height/smoke-rate/
  exhaust/spread-speed/visibility/co/temp/falloff，时间片可直接供 grid CA 使用。
- 场景对比：`ai-compare` / `compare-csv` / `html-report`；HTML 报告含指标表、SVG 条形图、
  场景假设。
- `ai-cae-demo`（40×20m、12 人、三场景）实测结果：
  - 基线·单出口+火灾：已疏散 10/12，失能 2，总时间 49.77s，最低能见度 4.56m，最高 CO 587.81ppm
  - 双出口+火灾：已疏散 12/12，失能 0，总时间 25.77s，最低能见度 7.3m，最高 CO 39.65ppm
  - 双出口+排烟 6m³/s：已疏散 12/12，失能 0，总时间 25.77s，最低能见度 999m，最高 CO 0ppm
- 纯逻辑自测：T1~T7 通过（新增 t² HRR、烟气层封顶、排烟折减）。
- 报告文件：`w:/atlisp/packages/at-evac/_cae_demo4.html` → 已读回校验，7 行指标表；
  已删除临时文件。

性能优化：网格距离场预计算 + 每单元 `next` 下一跳 + 同布局网格缓存 + grid-dt；
200×100 网格/100 人：首次约 11s，重复运行约 1s（含缓存）。
对照 C# 数组微基准（同规模距离场/人员循环）：约 1ms/0.1ms，
说明解释执行 + 链表结构约有 2~4 个数量级差距；实时大场景建议 .NET 插件，
AutoLISP 侧优先批处理/缓存/降采样。
