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

- ⬜ `@TICK`：通用定时器，接入 kernel scheduler 的 runtime-tick 档
- ⬜ `@BG`：单后台线程 + 最新请求合并 + `background-done` 事件
- ⬜ 叠加层形状：折线/矩形/文字/进度条/toast
- ⬜ 2025-2027 / net8/net10 矩阵；ZWCAD/GStarCAD 回退或独立工程
- ⬜ FrameDiagnostics：帧耗时、定时器抖动、丢帧、support bundle
- ⬜ 文档关闭/多文档/模态窗口的自动清理
