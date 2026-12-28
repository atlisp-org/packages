# at-runtime 计划

## 目标

把 AutoCAD-CS 的宿主集成能力做成 @lisp 公共运行时，避免每个包重复写 .NET
定时器/叠加层。

## 已完成

- ✅ C# 视口叠加层：`DrawableOverrule + TransientManager`
- ✅ `WinForms Timer` 帧驱动，LISP 一次性传入全部帧，调用立即返回
- ✅ 圆点帧 API：begin/frame/start/pause/resume/stop/end/status
- ✅ AutoLISP 加载器与 AutoCAD 2021-2024/net48 构建脚本
- ✅ at-evac 已迁移到 `@runtime:overlay-*`

## 待办

- ✅ `@TICK`：通用 UI 定时器；`@::runtime-timer-start/stop` 契约；
  `Application.Invoke` 内部命令转调 LISP 回调（实测 200ms×2s=10 次）
- ✅ `@BG`：HTTP GET、下载、UTF-8 文件读取、JSON POST；按 job id 并发提交，
  UI 泵逐个回调；实测两个并发任务和下载成功
- ✅ `@OVERLAY` 形状：圆点、线段、多行文字、进度条
- ✅ 生命周期：文档关闭/切换自动结束叠加层并停止动画 timer
- ✅ 诊断：`@runtime:stats`（帧数、最大帧间隔、tick 数、后台活动数）
- ✅ 版本矩阵：net48 (2021-2024) + net8 (2025-2026) 构建；net10 脚本预留
- ⬜ `@BG` 扩展：AI 专用便捷封装；持久化 job 日志
- ⬜ 叠加层扩展：矩形填充/toast/多行富文本
- ⬜ 2027/net10 实际构建；ZWCAD/GStarCAD 独立工程或回退
- ⬜ FrameDiagnostics：帧耗时、定时器抖动、丢帧、support bundle
- ✅ 文档关闭/多文档/模态窗口的自动清理：C# `DocumentToBeDestroyed` 清理叠层/
  动画 timer/通用 tick/文档绑定后台任务，`DocumentActivated` 及定时器兜底清理
  多文档切换；`IsWindowEnabled` 检测模态窗口自动清理叠层并暂停 tick/后台回调，
  模态结束后恢复；新增 `at-runtime-cleanup` / `@runtime:cleanup` 手动/AI 兜底入口，
  `@runtime:stats` 增加 `cleanups`/`last-cleanup`/`modal`/`modal-skips` 诊断。

## 系统参数读写（runtime-extra.lsp，2026-12-08）

- ✅ `@runtime:ai-sysvars`：批量读/写系统变量，返回点对表。
- ✅ `@runtime:sysvars` 交互入口 + 菜单「系统」→「系统参数」。
- `atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 系统参数读/写通过（OSMODE 读取与设置并返回旧值）。
