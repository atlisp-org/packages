# at-scale - @lisp 绘图比例

全图统一绘图比例（`1:n`）的集中管理：比例保存在内核配置 `@::draw-scale`，
本包提供设置、换算、应用到标注/线型/填充/文字，以及专业画法的标注箭头样式。

> 复现三领设计 SLdesign 的「比例系统」（命令 `HTBL`）。

## 安装

```lisp
(@:package-install "at-scale")
```

或 CAD 命令行 `@I at-scale`。

## 菜单

「绘图比例」组：

| 菜单项 | 命令/函数 | 说明 |
|---|---|---|
| 设置绘图比例 HTBL | `C:HTBL` / `at-scale:set-scale` | 输入 `100` 或 `1:100`，并应用标注/线型 |
| 全局按 1:1 绘图 | `C:HT1-1` | 比例置 1 |
| 全局按 1:100 绘图 | `C:HT1-100` | 比例置 100 |
| 按比例应用到标注/线型 | `at-scale:apply-all` | 可撤销 |
| 专业画法-建筑(短斜线) | `at-scale:ai-prof "arch"` | DIMBLK 用 ARCHTICK 块 |
| 专业画法-机械(箭头) | `at-scale:ai-prof "mech"` | 默认实心箭头 |
| 专业画法-说明(点标记) | `at-scale:ai-prof "note"` | 小实心点块 |

## AI 调用

全部无交互，参数缺省值在函数内补齐；失败返回 `nil` 并 `princ` 原因。

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-scale:ai-set` | `scale` | 设置比例（`nil` 只查询），返回 Real |
| `at-scale:ai-h` | `mm` | 打印高度(mm) → 图面字高；`nil` 用配置 `@scale:dim-text` |
| `at-scale:ai-mm` | `len` | 图面长度 → 打印长度(mm) |
| `at-scale:ai-apply` | `scale scope` | 设置并应用；`scope` = `nil/"dim"/"ltype"/"hatch"/"text"/"all"` |
| `at-scale:ai-prof` | `mode` | `"arch"/"mech"/"note"`，返回生效模式 |
| `at-scale:get` | — | 当前比例 |
| `at-scale:ai-total` | `ents` | 汇总图元长度（图面单位） |

```lisp
;; 1:100，标注与线型按 100 缩放
(at-scale:ai-apply 100 "dim")

;; 打印 2.5mm 字高 → 图面字高
(at-scale:ai-h 2.5)          ;; => 250.0

;; 已有文字与填充一并换到新比例
(at-scale:ai-apply 50 "all")

;; 建筑画法（短斜线）
(at-scale:ai-prof "arch")
```

## 配置项

| 配置 | 默认 | 说明 |
|---|---|---|
| `@::draw-scale` | `100` | 全局绘图比例（内核配置，本包读写） |
| `@scale:dim-text` | `2.5` | 标注文字打印高度(mm) |
| `@scale:hatch-base` | `1.0` | 填充图案基准比例 |

## 说明

- 本包**不引入第二套比例变量**：`@::draw-scale` 是唯一数据源，与 `@::scale` /
  `@scale:*` 及使用 `(@:get-config '@::draw-scale)` 的其它包保持一致。
- `ai-apply` 的 `"all"` 会修改图中已有文字字高(40)与填充比例(41)，
  按 `新比例 ÷ 旧比例` 缩放，可用于旧图统一比例；单独 `"dim"` 只改
  `DIMSCALE`、`DIMTXT`、`LTSCALE`、`CELTSCALE`，不动图元。
- 专业画法的块（`ARCHTICK`、`DIMDOT`）在首次使用时自动创建，块单位按
  `DIMSCALE` 放大，打印尺寸约 2~3mm。

## 比例面板 / 视口 / 图框校验（panel.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-scale:panel` / `C:HTPANEL` | — | DCL 面板：输入比例、常用比例、专业画法 |
| `at-scale:ai-dims` | `dims scale` | 批量改已有标注 ScaleFactor，返回修改数 |
| `at-scale:ai-viewport` | `vp scale` | 设置视口 CustomScale=1/scale（nil=当前视口） |
| `at-scale:ai-check-frame` | `frames` | 比较图框「比例」属性/ScaleFactor 与当前比例 |
