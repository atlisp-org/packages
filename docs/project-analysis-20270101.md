# @lisp packages 全项目分析报告

- 生成时间：2027-01-01T17:36:38+08:00
- 分析根目录：`/home/vitalgg/atlisp/packages`
- 分析范围：全部 `pkg.lsp` 包（源码/清单/README/PLAN/测试/TODO） + 生成物一致性（catalog / capability-registry / compliance / benchmark / work-queue）
- 生成命令：`python3 scripts/analyze_project.py`

## 一、总览

| 指标 | 数值 |
|---|---:|
| 标准包数量 | 93 |
| 分层 | core=51、lab=9、vendor=33 |
| 源码文件 / 行数 | 770 / 213218 |
| defun / AI 入口 / 命令 | 9240 / 1262 / 594 |
| 测试入口覆盖 | 25/93（26.9%） |
| PLAN 未完成复选框项 | 5（涉及 3 个包） |
| TODO/FIXME 标记 | 23 |
| 未列入 :FILES 的 .lsp | 69 |
| 发现总数（P0/P1/P2） | 67（0/8/59） |

非标准包目录（无 pkg.lsp，未按包统计）：`gis-tools`

## 二、生成物一致性

| 生成物 | 状态 | 摘要 |
|---|---|---|
| docs/catalog.json | ok | 包 93、缺 0、多 0、漂移 0 |
| docs/capability-registry.json | ok | 包 93、能力 1262、planned 8、漂移 0 |
| docs/compliance-rules.json | ok | 规则 48、待校核 0 |
| docs/bench/drawings/manifest.json | ok | case 23 |
| docs/ai-work-queue.json | ok | 队列 0 项 |

## 三、发现清单（按优先级）

### P1（8 项）

- **`files-missing-resource:agan-cal`** agan-cal: :FILES 声明的资源文件缺失
  - 依据：缺失: AganCal.dll, AganCal18.dll
  - 建议：补齐资源文件或确认是否为可选外部依赖
- **`files-missing-resource:agan-vport-syn`** agan-vport-syn: :FILES 声明的资源文件缺失
  - 依据：缺失: aganvportsyn-10.dll, aganvportsyn.dll
  - 建议：补齐资源文件或确认是否为可选外部依赖
- **`files-missing-resource:game-wzq`** game-wzq: :FILES 声明的资源文件缺失
  - 依据：缺失: wzq.fas, wzq.zelx
  - 建议：补齐资源文件或确认是否为可选外部依赖
- **`files-missing-resource:psk-tools`** psk-tools: :FILES 声明的资源文件缺失
  - 依据：缺失: functions.fas, psk.fas
  - 建议：补齐资源文件或确认是否为可选外部依赖
- **`files-missing-resource:sidebar`** sidebar: :FILES 声明的资源文件缺失
  - 依据：缺失: CAD_ScreenMenu.dll
  - 建议：补齐资源文件或确认是否为可选外部依赖
- **`plan-open:at-wire`** at-wire: PLAN.md 有 3 个未完成复选框项
  - 依据：P1 护套真机测试：图元/块 entmake 在 AutoCAD/ZWCAD 真机验证与样式微调（当前无 CAD 实测）。；P1 线号连通性检查：同一线号跨多个端点/连接器的一致性校验。；P2 与 at-wire 相关的 CAD 真机实测（需真实线束图纸样本）。
  - 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因
- **`plan-open:at-wrap`** at-wrap: PLAN.md 有 1 个未完成复选框项
  - 依据：P2 三维曲线：Z 变化路径的包覆带（当前偏移在 XY 平面按切向法线，Z 沿用原曲线点）。
  - 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因
- **`plan-open:networkx`** networkx: PLAN.md 有 1 个未完成复选框项
  - 依据：P2 与 CAD 图元联动示例（点/多段线网络建图）。
  - 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因

### P2（59 项）

| ID | 包 | 说明 |
|---|---|---|
| `missing-tests:at-3d` | at-3d | at-3d: 核心包缺少测试入口 |
| `missing-tests:at-bim` | at-bim | at-bim: 核心包缺少测试入口 |
| `missing-tests:at-block` | at-block | at-block: 核心包缺少测试入口 |
| `missing-tests:at-bms` | at-bms | at-bms: 核心包缺少测试入口 |
| `missing-tests:at-color` | at-color | at-color: 核心包缺少测试入口 |
| `missing-tests:at-curve` | at-curve | at-curve: 核心包缺少测试入口 |
| `missing-tests:at-digital` | at-digital | at-digital: 核心包缺少测试入口 |
| `missing-tests:at-dim` | at-dim | at-dim: 核心包缺少测试入口 |
| `missing-tests:at-documents` | at-documents | at-documents: 核心包缺少测试入口 |
| `missing-tests:at-edit` | at-edit | at-edit: 核心包缺少测试入口 |
| `missing-tests:at-green` | at-green | at-green: 核心包缺少测试入口 |
| `missing-tests:at-hatch` | at-hatch | at-hatch: 核心包缺少测试入口 |
| `missing-tests:at-hvac` | at-hvac | at-hvac: 核心包缺少测试入口 |
| `missing-tests:at-interior` | at-interior | at-interior: 核心包缺少测试入口 |
| `missing-tests:at-landscape` | at-landscape | at-landscape: 核心包缺少测试入口 |
| `missing-tests:at-layer` | at-layer | at-layer: 核心包缺少测试入口 |
| `missing-tests:at-library` | at-library | at-library: 核心包缺少测试入口 |
| `missing-tests:at-linetype` | at-linetype | at-linetype: 核心包缺少测试入口 |
| `missing-tests:at-material` | at-material | at-material: 核心包缺少测试入口 |
| `missing-tests:at-nlp` | at-nlp | at-nlp: 核心包缺少测试入口 |
| `missing-tests:at-number` | at-number | at-number: 核心包缺少测试入口 |
| `missing-tests:at-planning` | at-planning | at-planning: 核心包缺少测试入口 |
| `missing-tests:at-plot` | at-plot | at-plot: 核心包缺少测试入口 |
| `missing-tests:at-proxy` | at-proxy | at-proxy: 核心包缺少测试入口 |
| `missing-tests:at-purge` | at-purge | at-purge: 核心包缺少测试入口 |
| `missing-tests:at-runtime` | at-runtime | at-runtime: 核心包缺少测试入口 |
| `missing-tests:at-scale` | at-scale | at-scale: 核心包缺少测试入口 |
| `missing-tests:at-select` | at-select | at-select: 核心包缺少测试入口 |
| `missing-tests:at-session` | at-session | at-session: 核心包缺少测试入口 |
| `missing-tests:at-sidebar` | at-sidebar | at-sidebar: 核心包缺少测试入口 |
| `missing-tests:at-site` | at-site | at-site: 核心包缺少测试入口 |
| `missing-tests:at-text` | at-text | at-text: 核心包缺少测试入口 |
| `missing-tests:at-wsad` | at-wsad | at-wsad: 核心包缺少测试入口 |
| `missing-tests:at-xdata` | at-xdata | at-xdata: 核心包缺少测试入口 |
| `planned-capability` | - | 能力治理台账有 8 个已登记计划能力待实现 |
| `todo-debt:at-block` | at-block | at-block: 3 处 TODO/FIXME 标记 |
| `todo-debt:at-curve` | at-curve | at-curve: 1 处 TODO/FIXME 标记 |
| `todo-debt:at-elec` | at-elec | at-elec: 1 处 TODO/FIXME 标记 |
| `todo-debt:at-sidebar` | at-sidebar | at-sidebar: 2 处 TODO/FIXME 标记 |
| `todo-debt:base` | base | base: 4 处 TODO/FIXME 标记 |
| `todo-debt:dev-tools` | dev-tools | dev-tools: 2 处 TODO/FIXME 标记 |
| `todo-debt:prefabricated-building` | prefabricated-building | prefabricated-building: 1 处 TODO/FIXME 标记 |
| `todo-debt:psk-tools` | psk-tools | psk-tools: 9 处 TODO/FIXME 标记 |
| `unlisted-source:at-arch` | at-arch | at-arch: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-cnc` | at-cnc | at-cnc: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-curve` | at-curve | at-curve: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-dim` | at-dim | at-dim: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-lab` | at-lab | at-lab: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-pm` | at-pm | at-pm: 3 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-proxy` | at-proxy | at-proxy: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-structure` | at-structure | at-structure: 3 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-text` | at-text | at-text: 2 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:at-validate` | at-validate | at-validate: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:base` | base | base: 22 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:block-view` | block-view | block-view: 1 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:dev-tools` | dev-tools | dev-tools: 6 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:networkx` | networkx | networkx: 2 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:psk-tools` | psk-tools | psk-tools: 22 个 .lsp 未列入 :FILES（不会随包安装） |
| `unlisted-source:structure-tools` | structure-tools | structure-tools: 1 个 .lsp 未列入 :FILES（不会随包安装） |

## 四、包热点排行

| # | 包 | 分数 | 发现 | P0/P1/P2 | TODO | PLAN 未完成 | AI 入口 | 测试 |
|---:|---|---:|---:|---|---:|---:|---:|---|
| 1 | psk-tools | 21 | 3 | 0/1/2 | 9 | 0 | 11 | — |
| 2 | at-wire | 19 | 1 | 0/1/0 | 0 | 3 | 31 | ✓ |
| 3 | networkx | 14 | 2 | 0/1/1 | 0 | 1 | 0 | ✓ |
| 4 | at-wrap | 13 | 1 | 0/1/0 | 0 | 1 | 8 | ✓ |
| 5 | agan-cal | 10 | 1 | 0/1/0 | 0 | 0 | 3 | — |
| 6 | agan-vport-syn | 10 | 1 | 0/1/0 | 0 | 0 | 0 | — |
| 7 | game-wzq | 10 | 1 | 0/1/0 | 0 | 0 | 0 | — |
| 8 | sidebar | 10 | 1 | 0/1/0 | 0 | 0 | 0 | — |
| 9 | base | 6 | 2 | 0/0/2 | 4 | 0 | 9 | ✓ |
| 10 | at-block | 5 | 2 | 0/0/2 | 3 | 0 | 60 | — |
| 11 | at-curve | 4 | 3 | 0/0/3 | 1 | 0 | 5 | — |
| 12 | at-sidebar | 4 | 2 | 0/0/2 | 2 | 0 | 0 | — |
| 13 | dev-tools | 4 | 2 | 0/0/2 | 2 | 0 | 0 | ✓ |
| 14 | at-dim | 2 | 2 | 0/0/2 | 0 | 0 | 77 | — |
| 15 | at-elec | 2 | 1 | 0/0/1 | 1 | 0 | 31 | ✓ |

> 共 54 个包有发现项，完整指标见同目录 JSON。

## 五、下一步行动

- [ ] [P1] agan-cal: :FILES 声明的资源文件缺失
- [ ] [P1] agan-vport-syn: :FILES 声明的资源文件缺失
- [ ] [P1] game-wzq: :FILES 声明的资源文件缺失
- [ ] [P1] psk-tools: :FILES 声明的资源文件缺失
- [ ] [P1] sidebar: :FILES 声明的资源文件缺失
- [ ] [P1] at-wire: PLAN.md 有 3 个未完成复选框项
- [ ] [P1] at-wrap: PLAN.md 有 1 个未完成复选框项
- [ ] [P1] networkx: PLAN.md 有 1 个未完成复选框项
- [ ] [P2] at-3d: 核心包缺少测试入口
- [ ] [P2] at-bim: 核心包缺少测试入口
- [ ] [P2] at-block: 核心包缺少测试入口
- [ ] [P2] at-bms: 核心包缺少测试入口
- [ ] 修复后重新生成目录/能力注册/工作队列并运行 `make validate`
- [ ] 用 `--baseline` 对比本次结果，确认新增问题已收敛

---
*本报告由 `scripts/analyze_project.py` 基于当前工作区实测生成*
