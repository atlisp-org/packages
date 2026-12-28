# at-3d 功能扩展计划

> 3D 曲面剖切工具。选点剖切（过点平面，4 种切面方式）与路径剖切（沿曲线等距分段剖切）。基于 `command "slice"` 驱动。

## 1. 概览
- 版本 0.0.5 / 分类 Common / 依赖 base / 自研
- 规模：at-3d.lsp 约 300 行 4 个公开函数
- 切面方式：1 平行 xy / 2 平行 yz / 3 平行 zx / 4 垂直于导向线（取点所在直线切线的垂面）

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| at-3d:slice-by-pts | at-3d.lsp:18 | 选曲面 → 选点 → 每点按 4 方式切片；切出的 SURFACE 续加入选集迭代 |
| at-3d:slice-by-route | :115 | 选曲面 → 选路径曲线 → getint 分段数 → 等距取点切片（同 4 方式） |
| at-3d:z-by-length | 文末 | 按水平投影长度比例分配 3D 多段线/直线的起末高差（2026-11-16） |
| at-3d:z-by-length-ui | 文末 | 交互入口：选线、输入起末 Z |

## 3. 新功能（NEW）
- **F1 实体剖切（P1）**：现仅支持 `surface` 图元；扩展 `solid`（`command "slice"` 同样适用）。接口不变，ssget 过滤加 `solid`。
- **F2 自定义面剖切（P1）**：选任意 3 点/圆/多段线定面，替代固定 100 单位偏移的 4 方式。
- **F3 等距批量剖切（P1）**：沿路径按间距（而非段数）批量切，配合 F1 出"系列剖切面"（剖面图组）。
- **F4 剖面填充（P2，✅ 已完成 2026-12-28）**：切面生成后自动加剖面线（hatch pattern 配置化）。实现 `at-3d:make-section-hatch` / `at-3d:ai-hatch-section`：按切面法向构建矩形边界，entmake 生成 HATCH，图案/比例/角度/半边长走配置（`at-3d:hatch-pattern` / `hatch-scale` / `hatch-angle` / `section-half-size`），非标准图案回退 ANSI31；`slice-by-pts` / `slice-by-route` 切面结束后按 `at-3d:auto-hatch` 自动调用。
- **F5 剖面标注（P2，✅ 已完成 2026-12-28）**：每个切面自动标序号 + 位置（配合 at-dim）。实现 `at-3d:make-section-label` / `at-3d:ai-label-section`：自动生成「前缀+序号+(X,Y,Z)」文字与引线，字高/前缀可配置（`at-3d:label-height` / `label-prefix`）；已加载 at-dim 时复用 `at-dim:ai-leader-note`，否则用自带 LINE+TEXT 降级；`slice-by-pts` / `slice-by-route` 按 `at-3d:auto-label` 自动调用。

## 4. 改进（IMPROVE）
- **I1 `(in-package :cl)`（P0，✅ 已修 2026-11-28）**：at-3d.lsp:10 直接切入 `:cl` 包——后续所有符号解析到 CL 包，与 defpackage :at-3d 冲突且危险；已删除该行，并把 `::slice-by-route` 导出改为 `:slice-by-route`。
- **I2 defpackage 导出错误（P1）**：`(:export :slice-by-pts ::slice-by-route)` 双冒号=不可访问导出；菜单靠字符串调用不受影响，但规范应改为 `:slice-by-route`。
- **I3 slice 交互 hack（P1）**：`(while (> (getvar "cmdactive") 0) (command ""))` 用回车应答 slice 的后续提示（输出面选择等），行为依赖提示顺序，CAD 版本/语言不同可能错位；改 `command-s` 显式应答。
- **I4 无错误处理（P1）**：未选点/未选曲面时 `pickset:to-list` 返回 nil 后 `entity:getdxf` 报错；补空检查与 `*error*`（pop-var 恢复）。
- **I5 全局变量（P2）**：`surfaces`、`pts`、`slicesurfaces` 未声明局部。

## 5. 重构（REFACTOR）
- **R1 切片循环统一（P1）**：slice-by-pts 与 slice-by-route 的"4 方式 × command slice"段完全重复（各约 40 行）；提取 `(at-3d:slice-surface surfaces pt mode)` 单一实现，两入口只负责取点序列。
- **R2 面点计算纯化（P2）**：4 种面点生成（100 单位偏移）抽为 `(at-3d:face-pts pt mode / route)` 纯函数，偏移距离配置化。

## 6. lib 协同
- 复用：`curve:length`、`curve:point-at-dist`（vlax-curve 封装）、`pickset:*`
- 跨包：at-cnc（U 轴曲面加工）后续可共用曲面采样

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I1 in-package | P0 | 0.1h | ✅ 已修 2026-11-28 |
| F1 实体剖切 | P1 | 1h | — |
| I3 command-s | P1 | 1.5h | 需验证各版本提示序 |
| R1 统一切片 | P1 | 1.5h | — |
| F2 自定义面 | P1 | 2h | — |
| F3 等距批量 | P1 | 1.5h | — |
| I2/I4/I5 | P1/P2 | 1h | — |
| F4/F5 | P2 | 各 1.5h | ✅ 已完成 2026-12-28：配置化剖面填充 + 序号/位置标注，接入切面流程 |
| R2 | P2 | 0.5h | — |

## 8. 三维补强（three-d-extra.lsp，2026-12-08）

已落地（菜单「三维2」，均为参数化简化版，**未 CAD 实测**）：

- **F6 轴测图（P1）**：`@3d:ai-axonometric`，简化斜投影，仅 LINE/LWPOLYLINE，凸度丢失。
- **F7 轴测深度（P1）**：`@3d:ai-axon-depth`，偏移复制 + 两端连线，不生成侧面封口。
- **F8 三角网（P1）**：`@3d:ai-triangulate`，质心扇形三角化（≤200 点），非 Delaunay。

后续（P2）：真实 Delaunay（逐点插入）、正等测/斜二测可选、圆弧凸度投影、
深度方向按图元法线、三角网接曲面（SURFACE）与网格密度控制。

## CAD 实测（2026-12-08）

- 3/3 通过：轴测、轴测深度、三角网（质心扇形）。

## 完善（2026-12-08）

- 三角网由质心扇形升级为 Bowyer-Watson Delaunay，退化（共线）时自动退回扇形；6 点/4 点用例已实测。

- 轴测支持圆/弧：投影改为等轴测 X'=(x-y)cos(a)、Y'=(x+y)sin(a)，CIRCLE/ARC 采样为折线；LINE+PL+CIRCLE+ARC 四类实测各生成 1 个图元。

## 补充（2026-12-08）

- 轴测图 2 个投影图元、轴测深度 3 个图元 CAD 实测通过，状态提升为完整实现。

## F4/F5 实现补充（2026-12-28）

- 配置项：`at-3d:hatch-pattern`（默认 `ANSI31`）、`at-3d:hatch-scale`（1.0）、`at-3d:hatch-angle`（0.0）、`at-3d:section-half-size`（100.0）、`at-3d:auto-hatch`（1）、`at-3d:auto-label`（1）、`at-3d:label-height`（2.5）、`at-3d:label-prefix`（`剖面`）。
- 无交互 AI 入口：`at-3d:ai-hatch-section pt mode route pattern scale ang half`、`at-3d:ai-label-section pt mode route index text height`，均返回 ename/ename 表，失败返回 nil，仅 `princ` 提示。
- 切面流程接入：`at-3d:slice-by-pts` / `at-3d:slice-by-route` 收集实际切面后调用 `at-3d:annotate-planes`，按序号依次生成填充和标注；`auto-hatch` / `auto-label` 置 0 可恢复原行为，既有剖切接口与菜单不变。
- 验证：`atlisp-lint --only-errors` 0 error、`git diff --check` 通过；真机 CAD 因目标实例持续忙碌（RPC_E_SERVERCALL_RETRYLATER）未执行，HATCH/文字实体生成待 CAD 空闲时补测。
