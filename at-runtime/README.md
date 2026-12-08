# @运行时

通用 .NET 视口叠加层/定时器，借鉴 AutoCAD-CS 的
`DrawableOverrule + TransientManager + WinForms Timer`。

> 定位：给 @lisp 包提供非侵入式视口反馈；当前只实现 **圆点帧**
> （人员、烟雾、点位、状态点），进度条/toast/文字后续扩展。

## 依赖

- `base` 包
- 可选 .NET：AutoCAD 2021-2024 / net48

## 构建

```bash
cd packages/at-runtime
./build-overlay.sh
# 产物：net/2021-2024/at-runtime-AutoCAD.dll
```

AutoCAD 已加载旧 DLL 时无法原地替换，需重启 CAD 后再 `NETLOAD`。

## API

| 函数 | 说明 |
|---|---|
| `@runtime:overlay-available-p` | 检测并自动 `NETLOAD` |
| `@runtime:overlay-begin` | 开始/复用叠加层 |
| `@runtime:overlay-frame` | 更新一帧 `((x y r color) ...)` |
| `@runtime:overlay-lines` | 设置线段 `((x1 y1 x2 y2 color) ...)` |
| `@runtime:overlay-text` | 设置单行文字 `(x y h color text)` |
| `@runtime:overlay-start` | 定时器启动，参数 `(interval spec)` |
| `@runtime:overlay-start-circles` | 帧表 → 字符串后启动 |
| `@runtime:overlay-pause/resume/stop` | 暂停/继续/停止（stop 保留画面） |
| `@runtime:overlay-end` | 停止并清除 |
| `@runtime:overlay-status` | running/paused/done/active/inactive |
| `@runtime:tick-start` | 启动通用 UI 定时器 `(ms callback)` |
| `@runtime:tick-stop/status` | 停止/查询定时器 |
| `@runtime:bg-get` | 后台 HTTP GET，完成后回调 `(url callback)` |
| `@runtime:bg-download` | 后台下载到文件 `(url path callback)` |
| `@runtime:bg-status/cancel` | 后台任务状态/取消 |

`spec` 格式：`"interval;x y r c;x y r c;..."`；空帧用连续两个 `;`。

## 回退

DLL 未构建、非 AutoCAD 2021-2024 或 `NETLOAD` 失败时，`overlay-available-p`
返回 nil；调用方应回退到普通实体绘制。at-evac 已接好该回退。

## 后续

- `@TICK`：已实现，kernel 契约 `@::runtime-timer-start/stop`；回调经内部命令
  `C:ATRUNTIMETICK` 转调，支持符号回调。
- `@BG`：已实现 HTTP GET + 下载到文件（UI 泵回传结果，回调命令
  `C:ATRUNTIMEBGDONE`）；后续可扩展文件解析/AI 请求/多任务队列。
- `@OVERLAY`：圆点 + 线段 + 单行文字。
- 叠加层扩展：折线/矩形/文字/进度条
- 2025-2027 / ZWCAD / GStarCAD 版本矩阵
