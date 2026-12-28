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
| `at-scale:ai-h` | `mm` | 打印高度(mm) → 图面字高；`nil` 用配置 `@scale:dim-text`；布局视口内自动按视口比例 |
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
| `at-scale:panel` / `C:HTPANEL` | — | DCL 面板：比例输入框（支持 `100`/`1:100`）+ 字高/填充预览 + 常用比例单选 + 专业画法单选 |
| `at-scale:panel-dcl` | — | 返回面板 DCL 行表（供测试/定制，无交互） |
| `at-scale:ai-dims` | `dims scale` | 批量改已有标注 ScaleFactor（VLA + DXF 144 兜底），返回修改数；单标注入口 `at-scale:dim-set-scale` |
| `at-scale:ai-viewport` | `vp scale` | 设置视口 CustomScale=1/scale（nil=当前视口） |
| `at-scale:ai-vp-get` | `vp` | 读取布局视口比例 N（1:N；nil=当前活动视口） |
| `at-scale:ai-vp-h` | `mm vp` | 按布局视口比例换算字高；无活动视口时回退全局比例 |
| `at-scale:ai-vp-apply` | `vp scope` | 视口比例联动：读取视口比例设为绘图比例并应用 `scope` |
| `at-scale:ai-check-frame` | `frames` | 比较图框「比例」属性/ScaleFactor 与当前比例；`frames=nil` 时已配 at-pm 则只查 `@pm:tukuang` 图框块 |

### 视口比例联动（与 at-layout 协作）

- 在布局视口内（双击进入视口，`CVPORT>1`）调用 `at-scale:ai-h` / `at-scale:ai-mm`
  会自动使用当前视口比例（`CustomScale` 的倒数，1:N 返回 N），退出视口回到模型空间或
  图纸空间时仍使用全局 `@::draw-scale`，既有模型空间契约不变。
- `at-scale:vp-scale` 内部读取视口比例时，优先复用 at-layout 的 `@layout:vp-view`
  （已加载 at-layout 时），未加载时直接读 VLA `CustomScale`，再以 DXF 41/45 兜底；
  主视口（DXF 69=1）视为非布局视口。
- 显式传视口 ename 可用 `(at-scale:ai-vp-get vp)` 查询比例、`(at-scale:ai-vp-h 2.5 vp)`
  换算字高；`(at-scale:ai-vp-apply nil "dim")` 把当前视口比例设为绘图比例并应用到图面。

### 图框比例校验与批量 DIMSCALE

- `at-scale:ai-check-frame` 的图框比例读取走 `at-scale:frame-scale`：优先块属性「比例」，
  无属性时按插入比例 41 组码 ×100；`frames` 传 `nil` 时若已加载 at-pm 且配置了
  `@pm:tukuang`，仅检查该图框块，否则检查全图 INSERT。返回不一致图框的
  `(ename 实际 期望)` 列表，全部一致返回 `nil`。
- `at-scale:ai-dims` 逐个标注写 ScaleFactor（DXF 144），VLA 写入失败时用 `entmod`
  兜底，返回成功改写的标注数量，不影响当前 `DIMSCALE` 系统变量。
