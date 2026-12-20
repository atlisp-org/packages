# base PLAN

> 分层：core
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 1.5.62。
- 包内 `.lsp`：32 个，函数 142 个，AI 入口 9 个。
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

- [ ] P2 补充本包的已知问题、扩展点与测试说明。
