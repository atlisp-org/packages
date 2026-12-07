# @疏散仿真

方案级疏散自检：在 CAD 平面图上用走廊网络 + 出口 + 人员源，估算总疏散时间、
出口负载与排队瓶颈。

> **定位**：方案比较/自检辅助，不是消防性能化设计或疏散仿真认证模型。
> 不建模烟雾、火灾增长、人员行为差异、楼梯/电梯、跨层疏散；不输出审查结论。

## 依赖

- `base` 包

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
| `sim.lsp` | 事件驱动出口排队、时间/队列指标 |
| `evac.lsp` | 参数校验、公共 API、CSV、交互入口 |
| `test.lsp` | 纯逻辑自测 `at-evac:test-run` |

## 模型

- 网络：LINE / LWPOLYLINE / ARC；节点取端点/顶点，距离 ≤ `tol` 合并；
  边权为曲线长度（多段线圆弧按 bulge 弧长）。
- 出口：点 + 通行能力（人/s）；挂到最近网络节点。
- 人员源：点 + 人数，或闭合房间 + 人数/密度（缺人数时按密度估算）。
- 路径：多源 Dijkstra（所有出口距离 0），每人选最近出口。
- 排队：事件驱动。到达时间 = 预动作 + 路径长度/速度；
  出口按能力顺序服务，记录开始服务/完成/等待/清空时间。
- 首版不建模走廊边容量；E3 再扩展。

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
       (cons "units" 1000.0)))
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
| `at-evac:test-run` | — | 纯逻辑自测 |
| `at-evac:help` | — | 参数/假设说明 |

## 结果字段

```lisp
(("total" . 100) ("evacuated" . 100) ("evac-time" . 212.4)
 ("avg-time" . 150.2) ("median-time" . 148.0) ("max-queue" . 17)
 ("per-exit" . (("E1" 40 120.0 17) ...))
 ("bottlenecks" . (("E1" "出口排队" 17) ...))
 ("rows" . 二维表)
 ("assumptions" . (...))
 ("agents" . 每人明细))
```

## 假设与限制

- 单层平面；网络必须连通到出口；断开的人员源进入不可达计数。
- 速度、预动作、出口能力、密度均为**示例参数**，需按项目/规范标定。
- 房间人数按面积 × 密度时标注「估算」。
- 首版只有出口排队，不建模走廊内拥堵；结果偏乐观时需人工复核。
- 不是认证模型；不得用于性能化设计论证或审查结论。

## 配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@evac:units-per-meter` | 1000.0 | 图形单位/米 |
| `@evac:node-tol` | 50.0 | 节点合并容差（图形单位） |
| `@evac:attach-tol` | 5000.0 | 出口/人员源挂接容差（图形单位） |
| `@evac:speed` | 1.2 | 步行速度 m/s |
| `@evac:pre-move` | 60.0 | 预动作时间 s |
| `@evac:exit-capacity` | 1.3 | 出口通行能力 人/s |
| `@evac:density` | 0.5 | 房间人数密度 人/m² |
| `@evac:max-agents` | 1000 | 最大人数 |
| `@evac:queue-threshold` | 5 | 瓶颈队列阈值 |

## 状态

2026-12-07 E0/E1 完成并 CAD 实测通过：40m 走廊/1 人 → 33.33s；
10 人/出口 1 人/s → 10.0s（队列 9）；两出口各 10m → 3/2 人、8.334s；
断开 5 人 → unreachable 5；CSV 330 字节；T1~T4 自测 PASS。
E2 可视化/报告、E3 边容量/时间步、E4 网格/CA 待做。
