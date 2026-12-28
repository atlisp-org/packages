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
./build-overlay.sh     # 仅 2021-2024/net48
./build-matrix.sh      # net48 + net8（net10 需 .NET 10 SDK）
# 2021-2024: net/2021-2024/at-runtime-AutoCAD.dll
# 2025-2026: net/2025-2026/at-runtime-AutoCAD.dll
```

AutoCAD 已加载旧 DLL 时无法原地替换，需重启 CAD 后再 `NETLOAD`。

## API

| 函数 | 说明 |
|---|---|
| `@runtime:overlay-available-p` | 检测并自动 `NETLOAD` |
| `@runtime:overlay-begin` | 开始/复用叠加层 |
| `@runtime:overlay-frame` | 更新一帧 `((x y r color) ...)` |
| `@runtime:overlay-lines` | 设置线段 `((x1 y1 x2 y2 color) ...)` |
| `@runtime:overlay-text` | 设置文字 `(x y h color text)`；`\n` 多行 |
| `@runtime:overlay-progress` | 进度条 `(x y w h pct color)` |
| `@runtime:stats` | 帧数/最大间隔/tick/后台任务诊断 |
| `@runtime:overlay-start` | 定时器启动，参数 `(interval spec)` |
| `@runtime:overlay-start-circles` | 帧表 → 字符串后启动 |
| `@runtime:overlay-pause/resume/stop` | 暂停/继续/停止（stop 保留画面） |
| `@runtime:overlay-end` | 停止并清除 |
| `@runtime:overlay-status` | running/paused/done/active/inactive |
| `@runtime:tick-start` | 启动通用 UI 定时器 `(ms callback)` |
| `@runtime:tick-stop/status` | 停止/查询定时器 |
| `@runtime:bg-get` | 后台 HTTP GET；返回 job id |
| `@runtime:bg-download` | 后台下载到文件；返回 job id |
| `@runtime:bg-read` | 后台读取 UTF-8 文件；返回 job id |
| `@runtime:bg-post` | 后台 JSON POST；返回 job id |
| `@runtime:bg-status/cancel` | 后台状态/取消全部 |
| `@runtime:cleanup` | 清理全部资源（叠加层/定时器/后台任务/LISP 回调），`(reason)` 可选 |

`spec` 格式：`"interval;x y r c;x y r c;..."`；空帧用连续两个 `;`。

## 回退

DLL 未构建、非 AutoCAD 2021-2024 或 `NETLOAD` 失败时，`overlay-available-p`
返回 nil；调用方应回退到普通实体绘制。at-evac 已接好该回退。

## 后续

- `@TICK`：已实现，kernel 契约 `@::runtime-timer-start/stop`；回调经内部命令
  `C:ATRUNTIMETICK` 转调，支持符号回调。
- `@BG`：HTTP GET / 下载 / UTF-8 文件读取 / JSON POST；按 job id 并发提交，
  UI 泵逐个回调（`C:ATRUNTIMEBGDONE`），支持取消和过期结果丢弃。
- `@OVERLAY`：圆点 + 线段 + 多行文字 + 进度条；文档关闭/切换自动清理；
  `@runtime:stats` 输出帧数/最大帧间隔/tick/后台活动数/清理次数/模态状态。
- 生命周期：文档关闭（`DocumentToBeDestroyed`）清理叠加层、动画/通用定时器和
  绑定到该文档的后台任务；多文档切换（`DocumentActivated` + 定时器/状态检查）
  结束旧文档叠加层与跨文档 tick；模态窗口打开时自动清理叠加层并暂停
  tick/后台完成回调（`IsWindowEnabled` 检测，退出模态后恢复泵送）；
  `@runtime:cleanup` 提供手动/AI 兜底清理入口。
- 叠加层扩展：折线/矩形/文字/进度条
- 2025-2027 / ZWCAD / GStarCAD 版本矩阵

## 系统参数（runtime-extra.lsp，2026-12-08，未 CAD 实测）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 系统参数 | `@runtime:ai-sysvars names [values]` | values=nil 读当前值，否则按位置设置并返回旧值 |

```lisp
(@runtime:ai-sysvars '("osmode" "cmdecho"))   ;; => (("osmode" . 4133) ...)
(@runtime:ai-sysvars '("cmdecho") '(0))       ;; => (("cmdecho" . 1))
```

菜单「系统」→「系统参数」（`@runtime:sysvars`，交互输入变量名/新值）。
未知变量或设置失败返回 nil / 跳过该项。**未 CAD 实测**（仅静态 lint）。
