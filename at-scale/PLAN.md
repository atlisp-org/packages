# at-scale 功能扩展计划

复现三领设计 SLdesign 的「比例系统」（`HTBL`）。状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已实现 ✅

| 能力 | 函数 | 状态 |
|---|---|---|
| 设置/查询比例 | `at-scale:ai-set` / `at-scale:get` | ✅ |
| 打印字高 ↔ 图面字高 | `at-scale:ai-h` / `at-scale:ai-mm` | ✅ |
| 应用到标注/线型/填充/文字 | `at-scale:ai-apply` | ✅ |
| 专业画法（建筑/机械/说明） | `at-scale:ai-prof` | ✅ |
| 1:1 / 1:100 快捷 | `C:HT1-1` / `C:HT1-100` | ✅ |
| 图元总长 | `at-scale:ai-total` | ✅ |

## 待实现

- ✅ 比例面板（DCL）：输入框 + 常用比例单选 + 专业画法，对齐 SLdesign
  `比例系统-模型空间.jpg` 的布局。
- ✅ 视口比例联动：布局视口内按视口比例自动换算字高（与 `at-layout` 合并）。
- ✅ 图框比例：与 `at-pm` 图框自适应结合，出图前校验比例是否一致。
- ✅ 已有标注批量改写 DIMSCALE（当前只改当前样式变量）。

## 补全 4 项（✅ 2026-11-30）

- 新增 `panel.lsp`：比例 DCL 面板、视口比例、图框比例校验、已有标注批量 DIMSCALE。
- 图框校验优先读属性「比例」，无属性时用 41 组码 ×100。

## 补充（2026-12-08）

- 动态比例核心 `at-scale:ai-set` / `ai-apply` 已实现，CAD 实测 ai-set 100 返回 100.0，状态提升为完整实现。

## 比例面板（✅ 2026-12-28）

- P1「比例面板（DCL）：输入框 + 常用比例单选 + 专业画法，对齐 SLdesign」落地：
  - `at-scale:panel` / `C:HTPANEL`（`panel.lsp`）：DCL 面板改为「绘图比例 1:N 输入框 +
    图面字高/填充基准实时预览 + 常用比例单选（1:1/1:10/1:20/1:50/1:100/1:150/1:200/1:500）
    + 专业画法单选（建筑短斜线/机械箭头/说明点标记）」。
  - `at-scale:panel-dcl` 生成 DCL 行表，`at-scale:panel-common` / `panel-prof-cur` /
    `panel-preview` / `panel-sync-radio` 拆分纯逻辑：输入框支持 `100`/`1:100` 并联动
    单选与预览；专业画法按当前 DIMBLK 初始化，仅在选择后于确定时应用；确定后沿用
    `at-scale:ai-apply` 应用到图面。

## 视口比例联动（✅ 2026-12-28）

- P1「视口比例联动：布局视口内按视口比例自动换算字高（与 `at-layout` 合并）」落地：
  - `at-scale:vp-p` / `at-scale:vp-scale`（`at-scale.lsp`）：识别布局视口（排除主视口
    DXF 69=1），按 `CustomScale` 倒数返回 1:N 比例；已加载 at-layout 时优先复用
    `@layout:vp-view`，否则读 VLA `CustomScale`，再以 DXF 41/45 兜底。
  - `at-scale:ai-h` / `at-scale:ai-mm`：在布局视口内自动改用当前视口比例，
    模型空间/图纸空间行为不变，保持既有契约。
  - `at-scale:ai-vp-get` / `at-scale:ai-vp-h` / `at-scale:ai-vp-apply`（`panel.lsp`）：
    查询视口比例、按视口比例换算字高、把视口比例联动设为绘图比例并应用到图面。

## 图框比例校验 / 已有标注批量 DIMSCALE（✅ 2026-12-28）

- P1「图框比例：与 at-pm 图框自适应结合，出图前校验比例是否一致」落地：
  - 新增 `at-scale:frame-scale`（`panel.lsp`）：优先读块属性「比例」（支持 `1:100`/`100`），
    无属性时用插入比例 41 组码 ×100 兜底，与 `@pm:frame-modify-scale` 口径一致。
  - 新增 `at-scale:frame-candidates`：已加载 at-pm 且配置了 `@pm:tukuang` 时复用
    `@pm:get-frames-backend` 只校验图框块，未加载/未配置时回退全图 INSERT。
  - `at-scale:ai-check-frame`：出图前按当前绘图比例校验，返回不一致项
    `((图框 实际 期望) ...)`，一致时返回 `nil`。
- P1「已有标注批量改写 DIMSCALE（当前只改当前样式变量）」落地：
  - 新增 `at-scale:dim-set-scale`（`panel.lsp`）：对单个 DIMENSION 写 VLA
    `ScaleFactor`（DXF 144），VLA 失败时用 `entmod` 写 144 组码兜底；跳过非标注图元。
  - `at-scale:ai-dims` 改为逐个调用上述 helper，返回实际改写数，不修改当前 DIMSCALE 变量。
