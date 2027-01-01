# @lisp packages 优化任务编排与执行计划

- 生成时间：2027-01-01T17:36:38+08:00
- 分析根目录：`/home/vitalgg/atlisp/packages`
- 来源分析：`/home/vitalgg/atlisp/packages/docs/project-analysis-20270101.json`（schema=atlisp.project-analysis.v1，生成于 2027-01-01T17:36:38+08:00）
- 策略：max_parallel=4、max_tasks=不限、优先级=P0,P1,P2
- 生成命令：`python3 scripts/orchestrate_optimization.py`

## 一、总览

| 指标 | 数值 |
|---|---:|
| 分析发现数 | 67 |
| 已编排任务 | 67 |
| 延后任务 | 0 |
| 执行波次 | 18 |
| P0/P1/P2 | 0/8/59 |
| 归一化告警 | 0 |

任务类型分布：`files-missing-resource`=5、`missing-tests`=34、`plan-open`=3、`planned-capability`=1、`todo-debt`=8、`unlisted-source`=16

## 二、执行波次安排

> 同一波次内任务互不冲突（不同包且不涉及共享生成物），可并行执行；单波并发上限 4。

### 第 1 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 1 | agan-cal: :FILES 声明的资源文件缺失 | P1 | `packages/agan-cal` | `files-missing-resource` | — |
| 2 | agan-vport-syn: :FILES 声明的资源文件缺失 | P1 | `packages/agan-vport-syn` | `files-missing-resource` | — |
| 3 | game-wzq: :FILES 声明的资源文件缺失 | P1 | `packages/game-wzq` | `files-missing-resource` | — |
| 4 | psk-tools: :FILES 声明的资源文件缺失 | P1 | `packages/psk-tools` | `files-missing-resource` | — |

### 第 2 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 5 | sidebar: :FILES 声明的资源文件缺失 | P1 | `packages/sidebar` | `files-missing-resource` | — |
| 6 | at-wire: PLAN.md 有 3 个未完成复选框项 | P1 | `packages/at-wire` | `plan-open` | — |
| 7 | at-wrap: PLAN.md 有 1 个未完成复选框项 | P1 | `packages/at-wrap` | `plan-open` | — |
| 8 | networkx: PLAN.md 有 1 个未完成复选框项 | P1 | `packages/networkx` | `plan-open` | — |

### 第 3 波（1 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 9 | 能力治理台账有 8 个已登记计划能力待实现 | P2 | `docs/capability-registry.json` | `planned-capability` | — |

### 第 4 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 10 | at-3d: 核心包缺少测试入口 | P2 | `packages/at-3d` | `missing-tests` | — |
| 11 | at-bim: 核心包缺少测试入口 | P2 | `packages/at-bim` | `missing-tests` | — |
| 12 | at-block: 核心包缺少测试入口 | P2 | `packages/at-block` | `missing-tests` | — |
| 13 | at-bms: 核心包缺少测试入口 | P2 | `packages/at-bms` | `missing-tests` | — |

### 第 5 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 14 | at-color: 核心包缺少测试入口 | P2 | `packages/at-color` | `missing-tests` | — |
| 15 | at-curve: 核心包缺少测试入口 | P2 | `packages/at-curve` | `missing-tests` | — |
| 16 | at-digital: 核心包缺少测试入口 | P2 | `packages/at-digital` | `missing-tests` | — |
| 17 | at-dim: 核心包缺少测试入口 | P2 | `packages/at-dim` | `missing-tests` | — |

### 第 6 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 18 | at-documents: 核心包缺少测试入口 | P2 | `packages/at-documents` | `missing-tests` | — |
| 19 | at-edit: 核心包缺少测试入口 | P2 | `packages/at-edit` | `missing-tests` | — |
| 20 | at-green: 核心包缺少测试入口 | P2 | `packages/at-green` | `missing-tests` | — |
| 21 | at-hatch: 核心包缺少测试入口 | P2 | `packages/at-hatch` | `missing-tests` | — |

### 第 7 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 22 | at-hvac: 核心包缺少测试入口 | P2 | `packages/at-hvac` | `missing-tests` | — |
| 23 | at-interior: 核心包缺少测试入口 | P2 | `packages/at-interior` | `missing-tests` | — |
| 24 | at-landscape: 核心包缺少测试入口 | P2 | `packages/at-landscape` | `missing-tests` | — |
| 25 | at-layer: 核心包缺少测试入口 | P2 | `packages/at-layer` | `missing-tests` | — |

### 第 8 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 26 | at-library: 核心包缺少测试入口 | P2 | `packages/at-library` | `missing-tests` | — |
| 27 | at-linetype: 核心包缺少测试入口 | P2 | `packages/at-linetype` | `missing-tests` | — |
| 28 | at-material: 核心包缺少测试入口 | P2 | `packages/at-material` | `missing-tests` | — |
| 29 | at-nlp: 核心包缺少测试入口 | P2 | `packages/at-nlp` | `missing-tests` | — |

### 第 9 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 30 | at-number: 核心包缺少测试入口 | P2 | `packages/at-number` | `missing-tests` | — |
| 31 | at-planning: 核心包缺少测试入口 | P2 | `packages/at-planning` | `missing-tests` | — |
| 32 | at-plot: 核心包缺少测试入口 | P2 | `packages/at-plot` | `missing-tests` | — |
| 33 | at-proxy: 核心包缺少测试入口 | P2 | `packages/at-proxy` | `missing-tests` | — |

### 第 10 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 34 | at-purge: 核心包缺少测试入口 | P2 | `packages/at-purge` | `missing-tests` | — |
| 35 | at-runtime: 核心包缺少测试入口 | P2 | `packages/at-runtime` | `missing-tests` | — |
| 36 | at-scale: 核心包缺少测试入口 | P2 | `packages/at-scale` | `missing-tests` | — |
| 37 | at-select: 核心包缺少测试入口 | P2 | `packages/at-select` | `missing-tests` | — |

### 第 11 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 38 | at-session: 核心包缺少测试入口 | P2 | `packages/at-session` | `missing-tests` | — |
| 39 | at-sidebar: 核心包缺少测试入口 | P2 | `packages/at-sidebar` | `missing-tests` | — |
| 40 | at-site: 核心包缺少测试入口 | P2 | `packages/at-site` | `missing-tests` | — |
| 41 | at-text: 核心包缺少测试入口 | P2 | `packages/at-text` | `missing-tests` | — |

### 第 12 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 42 | at-wsad: 核心包缺少测试入口 | P2 | `packages/at-wsad` | `missing-tests` | — |
| 43 | at-xdata: 核心包缺少测试入口 | P2 | `packages/at-xdata` | `missing-tests` | — |
| 44 | at-arch: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-arch` | `unlisted-source` | — |
| 45 | at-cnc: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-cnc` | `unlisted-source` | — |

### 第 13 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 46 | at-curve: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-curve` | `unlisted-source` | `opt:missing-tests:at-curve` |
| 47 | at-dim: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-dim` | `unlisted-source` | `opt:missing-tests:at-dim` |
| 48 | at-lab: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-lab` | `unlisted-source` | — |
| 49 | at-pm: 3 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-pm` | `unlisted-source` | — |

### 第 14 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 50 | at-proxy: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-proxy` | `unlisted-source` | `opt:missing-tests:at-proxy` |
| 51 | at-structure: 3 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-structure` | `unlisted-source` | — |
| 52 | at-text: 2 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-text` | `unlisted-source` | `opt:missing-tests:at-text` |
| 53 | at-validate: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/at-validate` | `unlisted-source` | — |

### 第 15 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 54 | base: 22 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/base` | `unlisted-source` | — |
| 55 | block-view: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/block-view` | `unlisted-source` | — |
| 56 | dev-tools: 6 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/dev-tools` | `unlisted-source` | — |
| 57 | networkx: 2 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/networkx` | `unlisted-source` | `opt:plan-open:networkx` |

### 第 16 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 58 | psk-tools: 22 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/psk-tools` | `unlisted-source` | `opt:files-missing-resource:psk-tools` |
| 59 | structure-tools: 1 个 .lsp 未列入 :FILES（不会随包安装） | P2 | `packages/structure-tools` | `unlisted-source` | — |
| 60 | at-block: 3 处 TODO/FIXME 标记 | P2 | `packages/at-block` | `todo-debt` | `opt:missing-tests:at-block` |
| 61 | at-curve: 1 处 TODO/FIXME 标记 | P2 | `packages/at-curve` | `todo-debt` | `opt:unlisted-source:at-curve` |

### 第 17 波（4 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 62 | at-elec: 1 处 TODO/FIXME 标记 | P2 | `packages/at-elec` | `todo-debt` | — |
| 63 | at-sidebar: 2 处 TODO/FIXME 标记 | P2 | `packages/at-sidebar` | `todo-debt` | `opt:missing-tests:at-sidebar` |
| 64 | base: 4 处 TODO/FIXME 标记 | P2 | `packages/base` | `todo-debt` | `opt:unlisted-source:base` |
| 65 | dev-tools: 2 处 TODO/FIXME 标记 | P2 | `packages/dev-tools` | `todo-debt` | `opt:unlisted-source:dev-tools` |

### 第 18 波（2 项）

| 顺序 | 任务 | 优先级 | 范围 | 类型 | 依赖 |
|---:|---|---|---|---|---|
| 66 | prefabricated-building: 1 处 TODO/FIXME 标记 | P2 | `packages/prefabricated-building` | `todo-debt` | — |
| 67 | psk-tools: 9 处 TODO/FIXME 标记 | P2 | `packages/psk-tools` | `todo-debt` | `opt:unlisted-source:psk-tools` |

## 三、任务清单

### 1. [P1] agan-cal: :FILES 声明的资源文件缺失

- 任务 ID：`opt:files-missing-resource:agan-cal`
- 范围：`packages/agan-cal`（包：`agan-cal`，工作量：M，评分：545）
- 波次：第 1 波
- 建议：补齐资源文件或确认是否为可选外部依赖
- 依据：缺失: AganCal.dll, AganCal18.dll
- 验收标准：补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验
- 校验命令：`./validate-all.sh agan-cal --no-audit`；`git diff --check`

### 2. [P1] agan-vport-syn: :FILES 声明的资源文件缺失

- 任务 ID：`opt:files-missing-resource:agan-vport-syn`
- 范围：`packages/agan-vport-syn`（包：`agan-vport-syn`，工作量：M，评分：545）
- 波次：第 1 波
- 建议：补齐资源文件或确认是否为可选外部依赖
- 依据：缺失: aganvportsyn-10.dll, aganvportsyn.dll
- 验收标准：补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验
- 校验命令：`./validate-all.sh agan-vport-syn --no-audit`；`git diff --check`

### 3. [P1] game-wzq: :FILES 声明的资源文件缺失

- 任务 ID：`opt:files-missing-resource:game-wzq`
- 范围：`packages/game-wzq`（包：`game-wzq`，工作量：M，评分：545）
- 波次：第 1 波
- 建议：补齐资源文件或确认是否为可选外部依赖
- 依据：缺失: wzq.fas, wzq.zelx
- 验收标准：补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验
- 校验命令：`./validate-all.sh game-wzq --no-audit`；`git diff --check`

### 4. [P1] psk-tools: :FILES 声明的资源文件缺失

- 任务 ID：`opt:files-missing-resource:psk-tools`
- 范围：`packages/psk-tools`（包：`psk-tools`，工作量：M，评分：545）
- 波次：第 1 波
- 建议：补齐资源文件或确认是否为可选外部依赖
- 依据：缺失: functions.fas, psk.fas
- 验收标准：补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验
- 校验命令：`./validate-all.sh psk-tools --no-audit`；`git diff --check`

### 5. [P1] sidebar: :FILES 声明的资源文件缺失

- 任务 ID：`opt:files-missing-resource:sidebar`
- 范围：`packages/sidebar`（包：`sidebar`，工作量：M，评分：545）
- 波次：第 2 波
- 建议：补齐资源文件或确认是否为可选外部依赖
- 依据：缺失: CAD_ScreenMenu.dll
- 验收标准：补齐缺失资源，或在 pkg.lsp/README/PLAN 中明确其为可选外部依赖并校验
- 校验命令：`./validate-all.sh sidebar --no-audit`；`git diff --check`

### 6. [P1] at-wire: PLAN.md 有 3 个未完成复选框项

- 任务 ID：`opt:plan-open:at-wire`
- 范围：`packages/at-wire`（包：`at-wire`，工作量：M，评分：530）
- 波次：第 2 波
- 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因
- 依据：P1 护套真机测试：图元/块 entmake 在 AutoCAD/ZWCAD 真机验证与样式微调（当前无 CAD 实测）。；P1 线号连通性检查：同一线号跨多个端点/连接器的一致性校验。；P2 与 at-wire 相关的 CAD 真机实测（需真实线束图纸样本）。
- 验收标准：逐项确认 PLAN 复选框：完成则勾选并补证据，放弃则记录原因
- 校验命令：`./validate-all.sh at-wire --no-audit`；`git diff --check`

### 7. [P1] at-wrap: PLAN.md 有 1 个未完成复选框项

- 任务 ID：`opt:plan-open:at-wrap`
- 范围：`packages/at-wrap`（包：`at-wrap`，工作量：M，评分：530）
- 波次：第 2 波
- 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因
- 依据：P2 三维曲线：Z 变化路径的包覆带（当前偏移在 XY 平面按切向法线，Z 沿用原曲线点）。
- 验收标准：逐项确认 PLAN 复选框：完成则勾选并补证据，放弃则记录原因
- 校验命令：`./validate-all.sh at-wrap --no-audit`；`git diff --check`

### 8. [P1] networkx: PLAN.md 有 1 个未完成复选框项

- 任务 ID：`opt:plan-open:networkx`
- 范围：`packages/networkx`（包：`networkx`，工作量：M，评分：530）
- 波次：第 2 波
- 建议：逐项确认状态：完成则勾选并补测试，放弃则记录原因
- 依据：P2 与 CAD 图元联动示例（点/多段线网络建图）。
- 验收标准：逐项确认 PLAN 复选框：完成则勾选并补证据，放弃则记录原因
- 校验命令：`./validate-all.sh networkx --no-audit`；`git diff --check`

### 9. [P2] 能力治理台账有 8 个已登记计划能力待实现

- 任务 ID：`opt:planned-capability`
- 范围：`docs/capability-registry.json`（包：`-`，工作量：L，评分：140）
- 波次：第 3 波
- 建议：按 docs/capability-governance.json 的 to_verify 实现入口并补充离线/真机证据
- 依据：计划入口: @elec:ai-place-points, @wsad:ai-place-points, at-interior:ai-annotate-sheet, at-interior:ai-elevation-from-plan, at-interior:ai-interior-cleanup, at-interior:ai-interior-plan, at-interior:ai-section-from-plan, at-workbench:ai-workbench-config
- 验收标准：实现已登记计划能力入口并补齐离线/真机证据，registry --check 通过
- 校验命令：`python3 scripts/gen_capability_registry.py`；`python3 scripts/gen_capability_registry.py --check`；`git diff --check`

### 10. [P2] at-3d: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-3d`
- 范围：`packages/at-3d`（包：`at-3d`，工作量：M，评分：120）
- 波次：第 4 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-3d --no-audit`；`git diff --check`

### 11. [P2] at-bim: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-bim`
- 范围：`packages/at-bim`（包：`at-bim`，工作量：M，评分：120）
- 波次：第 4 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-bim --no-audit`；`git diff --check`

### 12. [P2] at-block: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-block`
- 范围：`packages/at-block`（包：`at-block`，工作量：M，评分：120）
- 波次：第 4 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-block --no-audit`；`git diff --check`

### 13. [P2] at-bms: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-bms`
- 范围：`packages/at-bms`（包：`at-bms`，工作量：M，评分：120）
- 波次：第 4 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-bms --no-audit`；`git diff --check`

### 14. [P2] at-color: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-color`
- 范围：`packages/at-color`（包：`at-color`，工作量：M，评分：120）
- 波次：第 5 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-color --no-audit`；`git diff --check`

### 15. [P2] at-curve: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-curve`
- 范围：`packages/at-curve`（包：`at-curve`，工作量：M，评分：120）
- 波次：第 5 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-curve --no-audit`；`git diff --check`

### 16. [P2] at-digital: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-digital`
- 范围：`packages/at-digital`（包：`at-digital`，工作量：M，评分：120）
- 波次：第 5 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-digital --no-audit`；`git diff --check`

### 17. [P2] at-dim: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-dim`
- 范围：`packages/at-dim`（包：`at-dim`，工作量：M，评分：120）
- 波次：第 5 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-dim --no-audit`；`git diff --check`

### 18. [P2] at-documents: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-documents`
- 范围：`packages/at-documents`（包：`at-documents`，工作量：M，评分：120）
- 波次：第 6 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-documents --no-audit`；`git diff --check`

### 19. [P2] at-edit: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-edit`
- 范围：`packages/at-edit`（包：`at-edit`，工作量：M，评分：120）
- 波次：第 6 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-edit --no-audit`；`git diff --check`

### 20. [P2] at-green: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-green`
- 范围：`packages/at-green`（包：`at-green`，工作量：M，评分：120）
- 波次：第 6 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-green --no-audit`；`git diff --check`

### 21. [P2] at-hatch: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-hatch`
- 范围：`packages/at-hatch`（包：`at-hatch`，工作量：M，评分：120）
- 波次：第 6 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-hatch --no-audit`；`git diff --check`

### 22. [P2] at-hvac: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-hvac`
- 范围：`packages/at-hvac`（包：`at-hvac`，工作量：M，评分：120）
- 波次：第 7 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-hvac --no-audit`；`git diff --check`

### 23. [P2] at-interior: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-interior`
- 范围：`packages/at-interior`（包：`at-interior`，工作量：M，评分：120）
- 波次：第 7 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-interior --no-audit`；`git diff --check`

### 24. [P2] at-landscape: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-landscape`
- 范围：`packages/at-landscape`（包：`at-landscape`，工作量：M，评分：120）
- 波次：第 7 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-landscape --no-audit`；`git diff --check`

### 25. [P2] at-layer: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-layer`
- 范围：`packages/at-layer`（包：`at-layer`，工作量：M，评分：120）
- 波次：第 7 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-layer --no-audit`；`git diff --check`

### 26. [P2] at-library: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-library`
- 范围：`packages/at-library`（包：`at-library`，工作量：M，评分：120）
- 波次：第 8 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-library --no-audit`；`git diff --check`

### 27. [P2] at-linetype: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-linetype`
- 范围：`packages/at-linetype`（包：`at-linetype`，工作量：M，评分：120）
- 波次：第 8 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-linetype --no-audit`；`git diff --check`

### 28. [P2] at-material: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-material`
- 范围：`packages/at-material`（包：`at-material`，工作量：M，评分：120）
- 波次：第 8 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-material --no-audit`；`git diff --check`

### 29. [P2] at-nlp: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-nlp`
- 范围：`packages/at-nlp`（包：`at-nlp`，工作量：M，评分：120）
- 波次：第 8 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-nlp --no-audit`；`git diff --check`

### 30. [P2] at-number: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-number`
- 范围：`packages/at-number`（包：`at-number`，工作量：M，评分：120）
- 波次：第 9 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-number --no-audit`；`git diff --check`

### 31. [P2] at-planning: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-planning`
- 范围：`packages/at-planning`（包：`at-planning`，工作量：M，评分：120）
- 波次：第 9 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-planning --no-audit`；`git diff --check`

### 32. [P2] at-plot: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-plot`
- 范围：`packages/at-plot`（包：`at-plot`，工作量：M，评分：120）
- 波次：第 9 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-plot --no-audit`；`git diff --check`

### 33. [P2] at-proxy: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-proxy`
- 范围：`packages/at-proxy`（包：`at-proxy`，工作量：M，评分：120）
- 波次：第 9 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-proxy --no-audit`；`git diff --check`

### 34. [P2] at-purge: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-purge`
- 范围：`packages/at-purge`（包：`at-purge`，工作量：M，评分：120）
- 波次：第 10 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-purge --no-audit`；`git diff --check`

### 35. [P2] at-runtime: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-runtime`
- 范围：`packages/at-runtime`（包：`at-runtime`，工作量：M，评分：120）
- 波次：第 10 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-runtime --no-audit`；`git diff --check`

### 36. [P2] at-scale: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-scale`
- 范围：`packages/at-scale`（包：`at-scale`，工作量：M，评分：120）
- 波次：第 10 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-scale --no-audit`；`git diff --check`

### 37. [P2] at-select: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-select`
- 范围：`packages/at-select`（包：`at-select`，工作量：M，评分：120）
- 波次：第 10 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-select --no-audit`；`git diff --check`

### 38. [P2] at-session: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-session`
- 范围：`packages/at-session`（包：`at-session`，工作量：M，评分：120）
- 波次：第 11 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-session --no-audit`；`git diff --check`

### 39. [P2] at-sidebar: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-sidebar`
- 范围：`packages/at-sidebar`（包：`at-sidebar`，工作量：M，评分：120）
- 波次：第 11 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-sidebar --no-audit`；`git diff --check`

### 40. [P2] at-site: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-site`
- 范围：`packages/at-site`（包：`at-site`，工作量：M，评分：120）
- 波次：第 11 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-site --no-audit`；`git diff --check`

### 41. [P2] at-text: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-text`
- 范围：`packages/at-text`（包：`at-text`，工作量：M，评分：120）
- 波次：第 11 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-text --no-audit`；`git diff --check`

### 42. [P2] at-wsad: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-wsad`
- 范围：`packages/at-wsad`（包：`at-wsad`，工作量：M，评分：120）
- 波次：第 12 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-wsad --no-audit`；`git diff --check`

### 43. [P2] at-xdata: 核心包缺少测试入口

- 任务 ID：`opt:missing-tests:at-xdata`
- 范围：`packages/at-xdata`（包：`at-xdata`，工作量：M，评分：120）
- 波次：第 12 波
- 建议：补充纯逻辑自测/离线测试脚本，或在 PLAN.md 说明依赖 CAD 真机验证
- 依据：未找到 test*.lsp 或 tests/ 目录
- 验收标准：补充可离线运行的自测或说明依赖 CAD 真机验证的原因，validate 通过
- 校验命令：`./validate-all.sh at-xdata --no-audit`；`git diff --check`

### 44. [P2] at-arch: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-arch`
- 范围：`packages/at-arch`（包：`at-arch`，工作量：S，评分：120）
- 波次：第 12 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: 窗地比
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-arch --no-audit`；`git diff --check`

### 45. [P2] at-cnc: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-cnc`
- 范围：`packages/at-cnc`（包：`at-cnc`，工作量：S，评分：120）
- 波次：第 12 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: refer
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-cnc --no-audit`；`git diff --check`

### 46. [P2] at-curve: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-curve`
- 范围：`packages/at-curve`（包：`at-curve`，工作量：S，评分：120）
- 波次：第 13 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: de-chamfer
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:missing-tests:at-curve`
- 校验命令：`./validate-all.sh at-curve --no-audit`；`git diff --check`

### 47. [P2] at-dim: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-dim`
- 范围：`packages/at-dim`（包：`at-dim`，工作量：S，评分：120）
- 波次：第 13 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: merge-dim
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:missing-tests:at-dim`
- 校验命令：`./validate-all.sh at-dim --no-audit`；`git diff --check`

### 48. [P2] at-lab: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-lab`
- 范围：`packages/at-lab`（包：`at-lab`，工作量：S，评分：120）
- 波次：第 13 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: 自动生成里程文件
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-lab --no-audit`；`git diff --check`

### 49. [P2] at-pm: 3 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-pm`
- 范围：`packages/at-pm`（包：`at-pm`，工作量：S，评分：120）
- 波次：第 13 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: config, mj-req, switch-frame
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-pm --no-audit`；`git diff --check`

### 50. [P2] at-proxy: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-proxy`
- 范围：`packages/at-proxy`（包：`at-proxy`，工作量：S，评分：120）
- 波次：第 14 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: sample-height-table
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:missing-tests:at-proxy`
- 校验命令：`./validate-all.sh at-proxy --no-audit`；`git diff --check`

### 51. [P2] at-structure: 3 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-structure`
- 范围：`packages/at-structure`（包：`at-structure`，工作量：S，评分：120）
- 波次：第 14 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: Q-[ZBZL]表格框内调整V2.0, detail-steelbar, pc
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-structure --no-audit`；`git diff --check`

### 52. [P2] at-text: 2 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-text`
- 范围：`packages/at-text`（包：`at-text`，工作量：S，评分：120）
- 波次：第 14 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: rec, text-on-line
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:missing-tests:at-text`
- 校验命令：`./validate-all.sh at-text --no-audit`；`git diff --check`

### 53. [P2] at-validate: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:at-validate`
- 范围：`packages/at-validate`（包：`at-validate`，工作量：S，评分：120）
- 波次：第 14 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: profiles
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh at-validate --no-audit`；`git diff --check`

### 54. [P2] base: 22 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:base`
- 范围：`packages/base`（包：`base`，工作量：S，评分：120）
- 波次：第 15 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: 2d-paiban, block, condition-src, datetime, dcl, dcl-2, file, format-src
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh base --no-audit`；`git diff --check`

### 55. [P2] block-view: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:block-view`
- 范围：`packages/block-view`（包：`block-view`，工作量：S，评分：120）
- 波次：第 15 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: BlockView-cn
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh block-view --no-audit`；`git diff --check`

### 56. [P2] dev-tools: 6 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:dev-tools`
- 范围：`packages/dev-tools`（包：`dev-tools`，工作量：S，评分：120）
- 波次：第 15 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: dev-tools, dev-tools.zh_CN, dev-tools.zh_TW, gettext, make-compat-cl, make-constants-to-json
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh dev-tools --no-audit`；`git diff --check`

### 57. [P2] networkx: 2 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:networkx`
- 范围：`packages/networkx`（包：`networkx`，工作量：S，评分：120）
- 波次：第 15 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: point-connect, points-shortestpath
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:plan-open:networkx`
- 校验命令：`./validate-all.sh networkx --no-audit`；`git diff --check`

### 58. [P2] psk-tools: 22 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:psk-tools`
- 范围：`packages/psk-tools`（包：`psk-tools`，工作量：S，评分：120）
- 波次：第 16 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: analysis, blockmgr, bom, bst, comp, comp-fit, comp-part, comp-partset
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 依赖：`opt:files-missing-resource:psk-tools`
- 校验命令：`./validate-all.sh psk-tools --no-audit`；`git diff --check`

### 59. [P2] structure-tools: 1 个 .lsp 未列入 :FILES（不会随包安装）

- 任务 ID：`opt:unlisted-source:structure-tools`
- 范围：`packages/structure-tools`（包：`structure-tools`，工作量：S，评分：120）
- 波次：第 16 波
- 建议：确认是否应加入 :FILES，或归档/删除无用源码
- 依据：文件: structure-tools-whole
- 验收标准：确认源码是否应加入 :FILES，或归档/删除无用文件，避免漏装
- 校验命令：`./validate-all.sh structure-tools --no-audit`；`git diff --check`

### 60. [P2] at-block: 3 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:at-block`
- 范围：`packages/at-block`（包：`at-block`，工作量：S，评分：115）
- 波次：第 16 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：at-block.lsp:542 [TODO] ;; TODO: 平移已有块; at-block.lsp:579 [TODO] ;; TODO: 平移已有块; write-file.lsp:27 [TODO] ;; TODO: 可以列出选择
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:missing-tests:at-block`
- 校验命令：`./validate-all.sh at-block --no-audit`；`git diff --check`

### 61. [P2] at-curve: 1 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:at-curve`
- 范围：`packages/at-curve`（包：`at-curve`，工作量：S，评分：115）
- 波次：第 16 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：notch.lsp:6 [TODO] ;; TODO: 颜色 图层 线型，宽度 同原线
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:unlisted-source:at-curve`
- 校验命令：`./validate-all.sh at-curve --no-audit`；`git diff --check`

### 62. [P2] at-elec: 1 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:at-elec`
- 范围：`packages/at-elec`（包：`at-elec`，工作量：S，评分：115）
- 波次：第 17 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：elec-imv.lsp:600 [TODO] "TBD" "UNKNOWN" "OTHER" "TODO")
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 校验命令：`./validate-all.sh at-elec --no-audit`；`git diff --check`

### 63. [P2] at-sidebar: 2 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:at-sidebar`
- 范围：`packages/at-sidebar`（包：`at-sidebar`，工作量：S，评分：115）
- 波次：第 17 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：at-sidebar.lsp:191 [TODO] ;; TODO: 下载pat; at-sidebar.lsp:217 [TODO] ;; TODO: 下载pat
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:missing-tests:at-sidebar`
- 校验命令：`./validate-all.sh at-sidebar --no-audit`；`git diff --check`

### 64. [P2] base: 4 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:base`
- 范围：`packages/base`（包：`base`，工作量：S，评分：115）
- 波次：第 17 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：format-src.lsp:7 [TODO] ;;"TODO: X 16进制, O 8进制, B 二进制, R 任意进制。"; format-src.lsp:8 [TODO] ;;"TODO: 迭代 ~{ ~} ，条件格式化 ~[ ~] "; format.lsp:7 [TODO] ;;"TODO: X 16进制, O 8进制, B 二进制, R 任意进制。"
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:unlisted-source:base`
- 校验命令：`./validate-all.sh base --no-audit`；`git diff --check`

### 65. [P2] dev-tools: 2 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:dev-tools`
- 范围：`packages/dev-tools`（包：`dev-tools`，工作量：S，评分：115）
- 波次：第 17 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：menu.lsp:86 [TODO] ;; TODO: 这里加统计代码; project.lsp:303 [TODO] ;; TODO: 去空格转中文
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:unlisted-source:dev-tools`
- 校验命令：`./validate-all.sh dev-tools --no-audit`；`git diff --check`

### 66. [P2] prefabricated-building: 1 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:prefabricated-building`
- 范围：`packages/prefabricated-building`（包：`prefabricated-building`，工作量：S，评分：115）
- 波次：第 18 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：gen-detail.lsp:185 [TODO] ;; TODO 电箱
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 校验命令：`./validate-all.sh prefabricated-building --no-audit`；`git diff --check`

### 67. [P2] psk-tools: 9 处 TODO/FIXME 标记

- 任务 ID：`opt:todo-debt:psk-tools`
- 范围：`packages/psk-tools`（包：`psk-tools`，工作量：S，评分：115）
- 波次：第 18 波
- 建议：逐项评估：实现、转 PLAN 条目或删除过时注释
- 依据：analysis.lsp:38 [TODO] ;; TODO:; blockmgr.lsp:156 [TODO] ;; TODO: UCS下插入管口位置方向出错; comp-path.lsp:361 [TODO] $psk-angle-tolerance ;; TODO: config toler param
- 验收标准：逐项处理 TODO/FIXME：实现、转 PLAN 条目或删除过时注释
- 依赖：`opt:unlisted-source:psk-tools`
- 校验命令：`./validate-all.sh psk-tools --no-audit`；`git diff --check`

## 四、执行说明

- 按波次推进：每波内并行、波间串行；同包改动合并后再进入共享生成物任务。
- 每个任务完成后运行其校验命令，并用 `python3 scripts/analyze_project.py --baseline <上一次分析.json>` 确认 finding 已收敛。
- 完成后运行 `python3 scripts/orchestrate_optimization.py` 重新编排，确认任务从计划中消失或降级。
- 本计划只读生成，不自动修改仓库、不推送、不执行生产数据操作。

---
*本计划由 `scripts/orchestrate_optimization.py` 生成*
