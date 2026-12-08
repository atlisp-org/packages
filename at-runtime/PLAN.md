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
- ✅ `@BG`：后台 HTTP GET + 下载到文件；单任务/生成号丢弃旧结果；UI 泵回传；
  实测本地 `/health` 的 GET 与文件下载（880 字节）
- ✅ `@OVERLAY` 形状：圆点、线段、单行文字
- ⬜ `@BG` 扩展：文件解析/AI 请求；multi-job 队列
- ⬜ 叠加层扩展：矩形/多行文字/进度条/toast
- ⬜ 2025-2027 / net8/net10 矩阵；ZWCAD/GStarCAD 回退或独立工程
- ⬜ FrameDiagnostics：帧耗时、定时器抖动、丢帧、support bundle
- ⬜ 文档关闭/多文档/模态窗口的自动清理
