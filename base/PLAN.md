# base PLAN

> 分层：core
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 1.5.62。
- 包内 `.lsp`：32 个，函数 155 个，AI 入口 9 个。
- 分层：core；PLAN 覆盖要求：完整。

## 已落地：长任务事务包装（task.lsp，P0-3）

新增 `base/task.lsp`（已加入 `pkg.lsp` `:FILES`）：

- `(@task:begin name)` / `(@task:end result)` / `(@task:abort reason)`：
  压栈保存任务名、开始时间、系统变量快照（`CMDECHO` `OSMODE` `FILEDIA` `CLAYER`），
  开启/结束 `_.UNDO` 组（`vl-catch-all-apply` 保护，无命令环境自动降级）；
  `abort` 同样恢复状态并打印原因，不吞错误。
- `(@task:progress completed total label)`：打印 `[name] label completed/total`，
  `total` 可 nil；已加载 `at-runtime` 时顺带刷新 `@runtime:overlay-progress`。
- `(@task:checkpoint)`：更新阶段计数/计时并打印阶段耗时，返回任务总耗时。
- `(@task:elapsed)`：当前任务耗时（毫秒）。
- `(@task:active)` / `(@task:stack-depth)`：当前任务名 / 栈深度；
  任务栈为全局 `*@task-stack*`（初值 nil），支持嵌套、空栈安全。
- `(@task:with name fn)`：`vl-catch-all-apply` 执行 `fn`，自动 begin/end，
  出错时 abort 并原样返回错误对象。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `base/*.lsp` / `pkg.lsp` / `README.md` 现状补充「已知问题」「扩展点」
  「测试说明」三节；新增可执行的 `base/test.lsp` 自测入口 `(@:test-run)`
  （覆盖 T1~T10，task/state/perf），将其加入 `pkg.lsp` `:FILES`，
  并在 `README.md` 增加已知限制与测试说明。

## 已知问题

### P0
- （暂无）

### P1
- **安装清单与历史模块脱节**：`pkg.lsp` `:FILES` 只列出
  `base` / `perf` / `state` / `task` / `format` / `condition` / `foracad` /
  `plot` / `test`；目录内 `geometry` / `matrix` / `lib-cl` / `units` /
  `datetime` / `dcl*` 等 22 个历史 `.lsp` 未纳入安装（`audit_packages.py`
  报 `unlisted .lsp (excluded from install)`）。用户通过 `@I base` 安装后
  这些函数不存在，需手工 `load` 或后续整理进可选模块。
- **编译前同名副本需同步维护**：`format-src.lsp` 与 `format.lsp`、
  `condition-src.lsp` 与 `condition.lsp` 定义同名函数（`format`、`push-var`、
  `pop-var`），审计报 latent duplicate defun；只改其中一份会导致源码与安装
  文件行为不一致。
- **`push-var` 入参形态依赖 CAD 宽容度**：`condition.lsp` 入口先对参数取
  `car`，README/示例列出的单个符号写法 `(push-var 'cmdecho)` 在部分 CAD
  可能参数类型报错；稳妥写法是字符串 `"cmdecho"` 或列表 `'("clayer" "cmdecho")`。
- **旧打印接口含交互/下载副作用**：`plot:to-pdf` / `plot:to-dev` 在缺少
  `VitalPDF*` 配置时可能调用 `@::load-module`、`@::down-pkg-file`、
  `@::alert`、`sleep` 并拷贝资源到 CAD 支持目录，不适合脚本/AI 调用；
  无交互场景应使用 `plot:ai-pdf`。
- **`@:set-ctb` 写包目录并可能 `(exit)`**：会把临时 DCL 写入
  `(@:package-path "base")` 的 `ctb.dcl`，`new_dialog` 失败时直接 `(exit)`
  中断当前 LISP 求值；仅适合交互命令，无 MCP/AI 入口。
- **`plot:ai-pdf` 依赖 `-plot` 命令提示顺序**：不同 CAD 版本/语言环境下
  `-plot` 子提示（页面设置、CTB 确认、输出到文件确认）可能有差异；失败统一
  返回 nil 并删除 0 字节残留，但只打印简短 `princ`，无结构化错误码。

### P2
- **平台/路径硬编码**：`plot.lsp` 与 `ctb.dcl` 流程使用 Windows 反斜杠路径
  与 `roamablerootprefix` 下 `Plotters\\Plot Styles` / `Printstyle` /
  `PrintStyles` 目录，非 Windows 或无打印配置的环境不可用；`VitalPDF*.pc3/pmp/pc5`
  为随包资源，拷贝到支持目录可能受权限限制。
- **`task.lsp` 的 UNDO 组为尽力而为**：`command "_.UNDO" "Begin"/"End"`
  通过 `vl-catch-all-apply` 保护，无命令环境会降级；`undo-ok` 仅在抛错时置
  nil，命令静默忽略时仍记为已开启。嵌套任务各自开关一组 UNDO，跨 CAD 的组
  合并行为未逐一实测。
- **`state.lsp` 保存范围固定**：`@:*state-vars*` 为固定 18 个系统变量快照，
  恢复时逐个 `vl-catch-all-apply setvar` 静默跳过只读/不存在变量；不返回恢复
  失败清单。
- **`perf.lsp` 依赖内核可选模块**：`@:perf-available-p` / `@:support-bundle`
  在内核缺少 `@::perf-*` / `diagnose` 模块时安静降级（返回 nil 或只执行 fn），
  命令行没有缺失原因提示。
- **`:REQUIRED` 未声明**：`base` 为最底层 core 包、无依赖，`pkg.lsp` 未写
  `:REQUIRED`（`audit_packages.py` 有 WARN，属预期）。
- **自测仅覆盖无图元路径**：`(@:test-run)` 依赖 CAD 的 `getvar`/`setvar` 与
  命令环境，覆盖 task/state/perf（T1~T10），不覆盖打印、DCL、图元块函数；
  不能在纯 SBCL/无 CAD 环境运行。`readme.org` 为历史说明，内容落后于
  `README.md`。

## 扩展点

- **P1 历史模块模块化**：把 `geometry` / `matrix` / `units` / `datetime` /
  `dcl` 等按可选 `:FILES` 分组或拆子包，安装时按需加载；同时消除
  `*-src.lsp` 与编译产物双份维护（统一由构建脚本生成或加生成物标记）。
- **P1 打印平台抽象**：抽取 `plot:ctb-dir` / `plot:pdf-device` 等辅助函数统一
  各 CAD 支持目录与默认设备；`plot:ai-pdf` 用 `@:with-state` 包裹状态保护和
  `@task:with` 记录耗时，失败返回 `(nil . reason)` 风格诊断（保持现有返回文件
  路径/nil 契约不变，可另加 `plot:ai-pdf-detail`）。
- **P1 `push-var` 入参规范化**：在 `condition.lsp` 入口兼容字符串/符号/嵌套
  列表，空栈 `pop-var` 给出 `princ` 提示；补 `condition.lsp` 自测。
- **P2 任务事务增强**：`@task:checkpoint` 顺带 `(@:perf-record "task:<name>" ms)`；
  `@task:with` 增加可选结果回调或任务 tags；异常路径确保 `*@task-stack*`
  在 `(exit)` 外始终弹出。
- **P2 状态保存可配置**：提供 `@:state-restore-check` 返回无法恢复的变量清单，
  并允许调用方传入自定义变量表；`@:view-restore` 在视图恢复失败时回退
  `ZOOM Previous`。
- **P2 perf 导出**：`@:perf-report` 增加 JSON/CSV 导出与只读文件输出，
  `@:support-bundle` 缺少 diagnose 模块时打印提示而不是静默 nil。
- **P2 自测扩展与自动化**：把 `format`、`geometry`、`matrix` 的纯函数算例并入
  `@:test-run`（或拆分 `test-*.lsp`），并补充离线语法/MCP 冒烟脚本说明。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/test.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/task.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/state.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/perf.lsp --only-errors
# 包元数据 / 审计 / 生成物一致性
python3 scripts/check_package_meta.py base
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` `:NAME` 必须为 `base` 且与目录名一致，`:FILES` 每项都有
对应 `.lsp`/资源文件；源码须为 UTF-8；`test.lsp` 只定义函数，加载时不得执行
`push-var` 等有副作用的示例。

### 纯逻辑/状态自测（CAD 内，推荐临时图纸）
1. 新建临时文档（禁止使用用户当前图纸），执行 `@I base` 或
   `(@:package-install "base")` 安装/加载包（`test.lsp` 已列入 `:FILES`）。
2. 执行 `(@:test-run)`，预期打印 `T1~T10` 全部 `PASS` 并返回 10 行结果表：

| 编号 | 用例 | 预期 |
|---|---|---|
| T1 | `@task:with` 成功（fn 返回 42） | 返回 42，任务栈深度恢复基线 |
| T2 | `@task:with` 内 `(car 1)` 抛错 | 返回 vl-catch-all 错误对象，栈恢复基线 |
| T3 | 嵌套 begin outer/inner | active 为 inner、深度 +2、end 后恢复 |
| T4 | 空栈 `@task:abort` / `@task:end "keep"` | 分别返回 nil / "keep"，不报错 |
| T5 | 空栈 `@task:checkpoint` | 返回 0.0 |
| T6 | `@:with-state` 改 `CMDECHO` 后退出 | fn 返回 7，`CMDECHO` 恢复原值 |
| T7 | `@:state-save` / `@:state-restore` | 保存表非空，`CMDECHO` 恢复原值 |
| T8 | `@:perf-measure` / `@:perf-now` | 返回 "ok" / 数值（无 perf 内核降至执行 fn） |
| T9 | `@:view-save` / `@:view-restore` | 返回非空状态表且可恢复 |
| T10 | `@task:progress 1 nil "selftest"` | 无交互打印进度并返回 T |

3. 可重复执行验证幂等（任务栈不残留、`CMDECHO` 不变）；测试结束关闭临时
   文档且不保存。

### CAD 真机 / 功能验证（按需）
- **参数化打印**：在临时图纸画一个窗口范围，执行
  `(plot:ai-pdf '(0 0) '(420 297) "d:/tmp/base-test.pdf" '((paper . "A3") (orient . "L")))`，
  预期生成非空 PDF 并返回路径；缺文件/缺图幅/CTB 不存在时返回 nil 且无 0 字节
  残留，`CLAYER`/`OSMODE`/`CMDECHO`/`FILEDIA` 与布局设置恢复原值。
- **旧接口/DCL**：`@:set-ctb` 需人工交互确认，不在自动测试与 MCP 中调用；
  仅在 Windows + 对应 CAD 上手工验证 `plot:to-pdf` / `plot:to-dev`。
- 通过 MCP 验证时必须先 `new_document` 新建临时文档，结束后 `close_dwg`
  且不保存，严禁修改用户当前图纸。

> 2026-12-29 本次补充文档与 `test.lsp` 自测入口：离线静态检查见提交记录/报告；
> 真机验证范围与返回值以实际执行报告为准。
