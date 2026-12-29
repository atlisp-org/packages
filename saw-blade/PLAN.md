# saw-blade PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.5。
- 包内 `.lsp`：2 个（`saw-blade.lsp`、`test.lsp`），主程序函数 7 个（AI 入口 2 个：`saw-blade:ai-draw-circle` / `saw-blade:ai-draw-sawtooth`），`test.lsp` 自测/断言辅助函数 4 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 文件分工：
  - `saw-blade.lsp`：配置项（`saw-blade:outer-diameter` 等 12 项）、菜单注册与 3 个交互命令 `saw-blade:setup` / `saw-blade:draw-circle` / `saw-blade:draw-sawtooth`；核心非交互实现为 `saw-blade:draw-circle-by-params` / `saw-blade:draw-circle-ents` 与 `saw-blade:draw-sawtooth-ents`（绘制 3 个同心圆、定位孔与锯齿并返回图元名列表），圆角几何为 `saw-blade:calc-fillet-3pts` / `saw-blade:calc-fillet-pts`，多段线生成与自动圆角为 `saw-blade:sawtooth`；AI 无交互入口为 `saw-blade:ai-draw-circle` / `saw-blade:ai-draw-sawtooth`。
  - `test.lsp`：纯逻辑自测（**未列入 `pkg.lsp` 的 `:FILES`**，需手工 `load` 后运行 `(saw-blade:test-run)`）。
- 依赖：`base`（`@:define-config` / `@:get-config` / `@:add-menus` / `@::edit-config-dialog` / `@::tmp-search-str`）与内核函数库（`geometry:turn-right-p` / `curve:o2bulge` / `m:sign` / `m:fix-angle` / `list:range` / `entity:make-circle` / `entity:make-lwpline-bold`）。

## 已知问题

- **P0 首尾多生成一个重复图元**：`saw-blade:draw-circle-by-params` 用闭区间 `list:range 0 2pi (/ 2pi m)` 生成孔位、`list:range 0 2pi (/ 2pi n)` 生成齿位，`0` 与 `2pi` 重合，默认 6 孔/280 齿实际生成 7 孔/281 齿；`draw-sawtooth` 用 `(list:range 0 (fix (/ (distance pt-start pt-end) tooth-step)) 1)` 同样含两端，且起点=终点时会额外画 1 个齿。
- ✅ **P0 孔位半径硬编码**（已修复 2026-12-29）：`draw-circle-by-params` 中定位孔圆心原写死 `125.0`，现改为通过 `saw-blade:hole-dist-radius` 取 `hole-diameter / 2`，与分布圆一致，修改 `saw-blade:hole-diameter` 后孔位随分布圆同步变化。
- **P0 圆角几何依赖动态全局变量**：`saw-blade:calc-fillet-3pts` / `saw-blade:calc-fillet-pts` 内部直接引用调用方动态绑定的 `rad`，单独调用（未绑定 `rad`）会报错或得到错误结果；`saw-blade:sawtooth` 中 `pts-fillet` 未列入局部变量表，`draw-circle-by-params` 的 `2pi`、`draw-sawtooth` 的 `pt0` / `ang` 也未声明局部，会写入全局符号。
- ✅ **P1 事务与参数校验**（已修复 2026-12-29）：新增 `saw-blade:with-undo` 事务包装（`UNDO Begin/End` + 自定义 `*error*`，异常时结束 UNDO 组并 `U` 回滚、恢复原错误处理器），`draw-circle` / `draw-sawtooth` 的绘制流程均在其中执行；`draw-circle-by-params` 校验圆心 `pt-O`、定位孔数 `m`、锯齿数 `n` 均有效且 > 0，`hole-center-pts` 校验孔数 > 0，`draw-circle` / `draw-sawtooth` 入口校验孔数/齿数/齿距 > 0，`saw-blade:sawtooth` 校验点数 >= 3；失败均 `princ` 提示并返回 `nil`，不创建图元。
- ✅ **P1 角度配置存为字符串**（已修复 2026-12-30）：新增 `saw-blade:angle-value`，配置值为数值时直接按弧度使用、为字符串时经 `angtof` 解析，非法值/非正值回退默认 80°/20°；`sawtooth` 改用该函数，兼容旧字符串配置且不再因非法文本报错。
- ✅ **P1 无非交互入口/返回值**（已修复 2026-12-30）：新增 `saw-blade:ai-draw-circle` / `saw-blade:ai-draw-sawtooth` 无交互入口（全参数、不取点、不弹窗，返回图元名列表，失败 `princ` 提示并返回 `nil`），内部拆分 `draw-circle-ents` / `draw-sawtooth-ents` 收集图元并保留 `draw-circle-by-params` 返回 `T` 的既有契约；补齐 docstring、README「AI 调用」表与 `test.lsp` 非法参数回归用例。
- **P1 生成物未拆分/未闭合**：每个齿是独立的开放 LWPOLYLINE（`closed=0`），默认 280 齿会生成 281 条多段线，既多且不首尾相连；锯齿未按整圆拼成一条闭合多段线。
- **P2 样式不可配置**：`entity:make-lwpline-bold` 固定颜色（组码 62=1）、线宽（370=30）与全局宽度 0，图元绘制在当前层，无图层/颜色/线宽配置项。
- **P2 菜单未本地化**：菜单分组与命令文案为中文硬编码，未使用 `(_ "…")` + `.lang`；`saw-blade:setup` 依赖全局 `@::tmp-search-str` 调用配置对话框，无失败提示。

## 扩展点

| 优先级 | 扩展点 | 落点 | 说明 |
|---|---|---|---|
| P0 | 修正齿数/孔数首尾重复 | `saw-blade.lsp` | 用半开区间步进（`m`/`n` 个角度不含 `2pi`）替代闭区间 `list:range`，保持配置含义与命令名不变 |
| P0 | ✅ 孔位半径跟随分布圆 | `saw-blade.lsp` | 已完成（2026-12-29）：新增纯函数 `saw-blade:hole-dist-radius`（返回 `hole-diameter / 2`）与 `saw-blade:hole-center-pts`（按该半径均布孔位圆心），`draw-circle-by-params` 改用后者替代硬编码 `125.0`；`test.lsp` 新增孔位圆心分布半径回归用例 |
| P0 | ✅ 圆角半径显式化与局部变量补全 | `saw-blade.lsp` | 已完成（2026-12-29）：`calc-fillet-3pts` / `calc-fillet-pts` 新增局部 `r`，当动态 `rad` 非数值时回退 `(@::get-config 'saw-blade:radius)` 并校验半径 > 0，保持既有动态绑定可用且不污染全局；`sawtooth` 补 `pts-fillet`、`draw-circle-by-params` 补 `2pi`、`draw-sawtooth` 补 `pt0`/`ang` 局部声明；`test.lsp` 新增未绑定 `rad` 取配置半径的回归用例 |
| P1 | ✅ 事务与参数校验 | `saw-blade.lsp` | 已完成（2026-12-29）：新增 `saw-blade:with-undo`（`UNDO Begin/End` + `*error*` 异常回滚）并用于 `draw-circle` / `draw-sawtooth`；新增 `point-p` / `points-valid-p` / `positive-number-p` 校验圆心、孔数/齿数/齿距 > 0、点数 >= 3，失败 `princ` 提示并返回 `nil`；`test.lsp` 补 6 条校验回归 |
| P1 | ✅ 角度配置兼容数值/字符串 | `saw-blade.lsp` | 已完成（2026-12-30）：新增 `saw-blade:angle-value`（数值按弧度、字符串走 `angtof`、非法/非正值回退默认 80°/20°），`sawtooth` 改用它解析 `max-angle`/`min-angle`；`test.lsp` 新增 3 条回归断言 |
| P1 | ✅ 增加 AI 无交互入口 | `saw-blade.lsp` / `README.md` | 已完成（2026-12-30）：新增 `saw-blade:ai-draw-circle` / `saw-blade:ai-draw-sawtooth`（全参数、无 `getpoint`/模态框，返回图元名表，非法参数返回 `nil`），内部拆分 `draw-circle-ents` / `draw-sawtooth-ents` 并保持 `draw-circle-by-params` 返回 `T` 兼容；补 docstring 与 README「AI 调用」表，`test.lsp` 新增 3 条回归断言 |
| P2 | 锯齿合并为闭合多段线 + 样式配置 | `saw-blade.lsp` | 整圆齿合并为一条闭合 LWPOLYLINE；新增图层/颜色/线宽配置项，默认值保持现有表现 |
| P2 | 菜单多语言 | `saw-blade.lsp` | 菜单文案包 `(_ "…")` 并提供 `saw-blade-chs.lang`，命令名不变 |
| P2 | 几何/布局算法拆纯函数 | 新文件 | 把齿位/孔位角度序列与圆角点计算拆成纯函数，配 `test.lsp` 做离线回归 |

## 测试说明

### 1. 静态检查（必跑，0 error 为底线）

```bash
node ../atlisp-lint/bin/atlisp-lint --file saw-blade/saw-blade.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file saw-blade/test.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
python3 scripts/audit_packages.py --root .
```

包级审计：`make audit`（检查清单/重复定义/编码）；仅改源码/文档未改 `pkg.lsp` 时无需重生成 `docs/catalog.json`。

### 2. 纯逻辑自测（CAD 内，不绘图、不点选）

先安装/加载本包（使 `saw-blade.lsp` 已加载），再：

```lisp
(load "saw-blade/test.lsp")
(saw-blade:test-run)
```

覆盖点：8 个主要配置项可读且为数值；角度配置解析 `angle-value`（数值按弧度、字符串经 `angtof`、非法值回退 80°/20°）；`calc-fillet-3pts` 直角转角（rad=1 与 rad=2）返回的切点/圆心坐标；共线三点返回 `nil`；`calc-fillet-pts` 短中段返回 3 点且圆心到切点距离等于 `rad`；`hole-center-pts` 生成的孔位圆心距等于 `hole-diameter / 2`；点位/正数校验函数、非法孔数/齿数/圆心/齿距与点数 < 3 均返回 `nil`（不绘图）；AI 入口函数已加载且非法参数返回 `nil`（不取点、不绘图）。期望输出 `结果: 31 通过 / 0 失败` 并返回 `T`。

### 3. CAD 手工功能测试（新建临时图纸，勿在用户图纸上操作）

1. 新建临时图纸，执行 `(saw-blade:setup)` 打开配置对话框；将 `hole-number` 设为 6、`tooth-number` 设为 12、`tooth-height` 设为 10、`tooth-step` 设为 10。
2. 执行 `(saw-blade:draw-circle)` 指定圆心：应生成 3 个同心圆（半径约 50.125 / 125 / 350）、定位孔（当前实现为 6+1=7 个，末孔与首孔重合）和锯齿多段线（当前实现为 12+1=13 条开放多段线）；用 `list`/`getpropertyvalue` 检查无报错。可实测把 `hole-diameter` 改为 200 后重画，分布圆半径变为 100，定位孔位也随之落在半径 100 的分布圆上。
3. 执行 `(saw-blade:draw-sawtooth)` 依次拾取起点与终点（如距离 50、齿距 10）：应生成沿 起点→终点 方向的直排锯齿；当前实现生成 6 个齿（含闭合端）。
4. 异常分支回归：将 `hole-number` 设为 0 调用 `draw-circle`（或将 `tooth-step` 设为 0 调用 `draw-sawtooth`），应 `princ` 提示并返回 `nil`，不报除零错误且不残留半成品图元；正常绘制后执行一次 `U` 应整体回退本次绘制。
5. 测试后关闭临时图纸且不保存。

### 4. 已验证 / 未验证范围

- 本次（2026-12-29）：静态 `atlisp-lint --only-errors`（`saw-blade.lsp`、`test.lsp`）均 0 error；`scripts/audit_packages.py` 与 `git diff --check` 通过。
- 纯逻辑自测 `test.lsp` 依赖 CAD 运行时（`@::get-config` / `geometry:turn-right-p` / `m:sign` / `polar` 等），本次已按源码与几何公式静态推演期望值（直角圆角切点/圆心解析核对），未在本次环境中真机执行；几何辅助函数 `calc-fillet-pts` 的短中段用例已用等价计算核对返回 3 点及圆心距=rad。
- 圆锯片/直锯齿实际绘图与配置对话框未在本次真机验证，按第 3 节步骤回归；本次仅修复孔位半径跟随分布圆（新增 `hole-dist-radius` / `hole-center-pts` 纯函数并补 3 条回归断言），其余已知问题仅记录，不在本 PLAN 项内修改。
- 2026-12-29 事务与参数校验项：静态 `atlisp-lint --only-errors`（`saw-blade.lsp`、`test.lsp`）均 0 error；`scripts/audit_packages.py` 与 `git diff --check` 通过；真机 MCP 尝试新建临时文档时 CAD 忙（`new_document` 返回 RPC_E_SERVERCALL_RETRYLATER），未执行真机绘图回归，纯函数与失败分支逻辑已按源码静态核对。
- 2026-12-30 角度配置兼容数值/字符串项：静态 `atlisp-lint --only-errors`（`saw-blade.lsp`、`test.lsp`）均 0 error；`scripts/audit_packages.py` 与 `git diff --check` 通过；`angle-value` 解析逻辑与非法值回退已按源码静态核对，纯逻辑自测 `test.lsp` 新增 3 条断言待真机/加载后回归。
- 2026-12-30 AI 无交互入口项：静态 `atlisp-lint --only-errors`（`saw-blade.lsp`、`test.lsp`）均 0 error；`scripts/audit_packages.py` 与 `git diff --check` 通过；真机 MCP 新建临时文档仍返回 `RPC_E_SERVERCALL_RETRYLATER`（CAD 忙），未执行真机绘图回归，AI 入口参数校验与图元收集逻辑已按源码静态核对。

## 待办

- [x] ✅ P1 角度配置兼容数值/字符串：新增 `saw-blade:angle-value` 统一解析角度配置（数值按弧度、字符串走 `angtof`、非法/非正值回退默认 80°/20°），`sawtooth` 改用它，`test.lsp` 补 3 条回归断言（2026-12-30 完成）。
- [x] ✅ P1 增加 AI 无交互入口：新增 `saw-blade:ai-draw-circle` / `saw-blade:ai-draw-sawtooth`（无交互、返回图元名列表），拆分内部 `*-ents` 收集函数保持既有接口兼容，补 README「AI 调用」表与 `test.lsp` 回归断言（2026-12-30 完成）。
- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29 完成：基于源码梳理 P0/P1/P2 已知问题与扩展点表，补充静态检查/纯逻辑自测/CAD 手工测试说明及已验证范围；新增 `test.lsp` 自测入口 `(saw-blade:test-run)`，README 补充文件分工与测试说明）
