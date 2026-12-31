# @lisp布局

布局工具

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-layout
```

或：
```lisp
(@:package-install "at-layout")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-layout.lsp` | |
| `pvp.lsp` | |
| `merge.lsp` | |
| `divide-map.lsp` | |
| `stat-vp.lsp` | |
| `add-mapsheet.lsp` | |
| `lock-vp.lsp` | |
| `purge.lsp` | |
| `layout-dcl.lsp` | 通用 DCL 参数对话框（交互入口参数表单） |
| `detail.lsp` | 模型空间局部放大（详图） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 1.0.13

## 许可证

请查看源码获取许可信息

---

# 布局视口工具（原 mini-layout 并入本包）

> 复现 iMini 工具集的 16 个布局视口命令：布局改名/增减/排序、布局合并/分图、
> 布局选字重命名、局部取图、视口比例/同步对齐/模型空间外框、视口锁定、
> 视口图层状态编辑、视口选层变灰/还原、图纸空间 1:1 布图、模型空间做块布图/炸开、
> 快速局部重生成。

## 菜单

包加载后新增菜单组「布局视口工具」（与原有的「布局」「布局2」菜单并列）：

| 菜单项 | 函数 | 说明 |
|--------|------|------|
| 布局改名增减排序 | `@layout:tab-sort` | 批量重命名(图纸%s/A-{} 模式)、增/删布局、按名或倒序重排标签 |
| 布局合并 | `@layout:layout-merge` | 多个布局合并为一个，每个源布局的主视口按网格排布进目标布局，源布局删除 |
| 布局分图 | `@layout:layout-isolate` | 一个布局里的多个视口拆成多个布局（每视口一个布局），原布局删除 |
| 布局选字重命名 | `@layout:layout-rename` | 用图纸空间内一段文字的内容重命名当前布局 |
| 局部取图 | `@layout:jbqt` | 模型空间框选区域生成新布局，视口对准该区域并按 1:N 出图 |
| 局部放大（详图） | `@layout:detail` | 框选区域复制放大到目标点，可加圆/矩形/闭合多段线边界并 XCLIP |
| 编辑视口比例... | `@layout:vp-scale` | 给一组视口设置统一比例 1:N |
| 同步对齐视口 | `@layout:vp-sync` | 把一组视口按网格对齐排布（行列、间距可设，自动列数） |
| 在模型空间绘制视口外框 | `@layout:vp-outline` | 在模型空间为每个视口画带编号的外框（线+文字，可指定图层） |
| 视口锁定或解锁 | `@layout:vport-lock` | 锁定/解锁视口（DXF 70 bit 16） |
| 关闭视口显示 | `@layout:vplayer-off` | 关闭所选视口显示（Display=False，不删除视口） |
| 打开视口显示 | `@layout:vplayer-on` | 打开所选视口显示（Display=True） |
| 视口分离 | `@layout:vplayer-iso` | 打开所选视口、关闭同布局其余视口 |
| 视口图层状态编辑 | `@layout:vplayer` | 逐个视口设置 `图层=状态|...`（on/off/freeze/thaw），保存到视口 xdata 并应用 |
| 视口选层变灰 | `@layout:vport-grey` | 把视口内（或指定）图层置灰，原颜色记在 xdata 供还原 |
| 还原视口颜色 | `@layout:vport-ungrey` | 还原被置灰的图层颜色 |
| 图纸空间1：1布图 | `@layout:ps-scale` | 模型空间框选区域，图纸空间建 1:1 视口 |
| 模型空间做块布图 | `@layout:ms-scale` | 图纸空间实体打块插入模型空间（比例自动取主视口 1:N，放大后打印尺寸不变） |
| 还原炸开布图块 | `@layout:ms-exp` | 炸开做块布图生成的块 |
| 快速局部重生成 | `@layout:regen` | 框选区域，只重生成与之相交的视口 |

## AI 调用

| 函数 | 说明 | 示例 |
|------|------|------|
| `@layout:ai-tab-rename` | 按模式批量重命名全部布局（`%s`/`{}` 替换序号），返回新布局名列表 | `(@layout:ai-tab-rename "图纸%s" 1)` |
| `@layout:ai-tab-add` | 新建 n 个布局（自动去重命名），返回新布局名列表 | `(@layout:ai-tab-add 3)` |
| `@layout:ai-tab-del` | 从末尾删 n 个布局（当前布局保留），返回已删除布局名列表 | `(@layout:ai-tab-del 2)` |
| `@layout:ai-tab-sort` | 重排布局标签（`"name"` 按名/`"order"` 倒序），返回新顺序列表 | `(@layout:ai-tab-sort "name")` |
| `@layout:ai-layout-merge` | 合并多个布局到目标布局（网格排布主视口，删源布局），返回目标布局名 | `(@layout:ai-layout-merge '("布局1" "布局2") "合并布局")` |
| `@layout:ai-layout-isolate` | 一个布局的多视口拆成多个布局（删原布局），返回新布局名列表 | `(@layout:ai-layout-isolate "布局1")` |
| `@layout:ai-layout-rename` | 用图纸空间内文字（可按子串过滤，取最左一条）重命名布局，返回新布局名 | `(@layout:ai-layout-rename "布局1" "平面图")` |
| `@layout:ai-jbqt` | 模型空间两角点+比例 N 生成新布局视口，返回视口 ename | `(@layout:ai-jbqt '(0 0 0) '(10000 8000 0) 50 "一层平面图")` |
| `@layout:ai-vp-scale` | 一组视口设置比例 N（1:N；0<N<1 按 customscale），返回已改视口列表 | `(@layout:ai-vp-scale (@layout:vports) 100)` |
| `@layout:ai-vp-sync` | 一组视口按网格对齐（rows/cols=0 自动，gap 缺省 500），返回已移动视口列表 | `(@layout:ai-vp-sync (@layout:vports) 2 3 500)` |
| `@layout:ai-vp-outline` | 在模型空间为布局内视口画带编号外框（layer nil=ML_OUTLINE），返回实体列表 | `(@layout:ai-vp-outline nil nil)` |
| `@layout:ai-vport-lock` | 锁定/解锁一组视口（DXF 70 bit 16），返回已改视口列表 | `(@layout:ai-vport-lock (@layout:vports) t)` |
| `@layout:ai-vplayer-off` | 关闭一组视口显示（Display=False，跳过主视口），返回已关闭视口列表 | `(@layout:ai-vplayer-off (@layout:vports))` |
| `@layout:ai-vplayer-on` | 打开一组视口显示（Display=True，跳过主视口），返回已打开视口列表 | `(@layout:ai-vplayer-on (@layout:vports))` |
| `@layout:ai-vplayer-iso` | 视口分离：打开所选视口并关闭同布局其余视口，返回已打开所选视口列表 | `(@layout:ai-vplayer-iso (list vp))` |
| `@layout:ai-vplayer` | 设置视口图层状态并保存 xdata + 立即应用，返回已应用对列表 | `(@layout:ai-vplayer vp '(("A" . "off") ("B" . "freeze")))` |
| `@layout:ai-vplayer-query` | 读取视口上已保存的图层状态，返回对列表 | `(@layout:ai-vplayer-query vp)` |
| `@layout:ai-vplayer-apply` | 把视口上已保存的图层状态应用到图层表，返回已应用对列表 | `(@layout:ai-vplayer-apply vp)` |
| `@layout:ai-vport-grey` | 一组图层置灰（layers nil=视口视图内实体所在层；原色记 xdata），返回已置灰层名列表 | `(@layout:ai-vport-grey vp nil 8)` |
| `@layout:ai-vport-ungrey` | 还原置灰图层（layers nil=全部带标记层），返回已还原层名列表 | `(@layout:ai-vport-ungrey nil)` |
| `@layout:ai-ps-scale` | 模型空间两角点→图纸空间 1:1 视口，返回视口 ename | `(@layout:ai-ps-scale '(0 0 0) '(1000 800 0) '(10 10 0))` |
| `@layout:ai-ms-scale` | 布局图纸空间实体打块插入模型空间（scale nil=按主视口 1:N 自动），返回块 ename | `(@layout:ai-ms-scale "布局1" '(0 0 0) nil)` |
| `@layout:ai-ms-exp` | 炸开一组块插入，返回已炸开 ename 列表 | `(@layout:ai-ms-exp (@layout:ss-to-list ss))` |
| `@layout:ai-regen` | 模型空间两角点区域，重生成相交视口，返回已重生成视口列表 | `(@layout:ai-regen '(0 0 0) '(5000 5000 0))` |
| `@layout:ai-detail` | 复制源图元→以 base 放大 scale 倍→移到 dest，写「详图 A 2:1」，返回新图元列表 | `(@layout:ai-detail (ssget) '(0 0 0) 2.0 '(100 0 0) "A")` |
| `@layout:ai-detail-clip` | 带圆/矩形/闭合多段线边界的局部放大，优先块+XCLIP，返回块参照或新图元列表 | `(@layout:ai-detail-clip (ssget) '(0 0 0) 2.0 '(200 0 0) nil bnd)` |

约定：AI 入口均无交互、不弹模态框，提示走 `princ`；成功返回实体/列表，失败返回 nil。
`vp-list`/`ents` 类参数既接受 ename 列表，也接受选择集。

### 局部放大（详图）

`@layout:ai-detail ents base scale dest label`

- `ents`：源图元表或选择集（不改动源图元）
- `base`：放大基点；`scale`：放大系数（`2` 表示 2:1）
- `dest`：目标插入点（放大基点落在该点）
- `label`：详图编号，缺省 `A`；标注文字为「详图 A  2:1」

`@layout:ai-detail-clip ents base scale dest label boundary` 额外接受边界：

| 边界写法 | 说明 |
|---|---|
| 圆/闭合多段线的 ename | 按实体几何做边界 |
| `("rect" p1 p2)` | 两点矩形 |
| `("circle" 圆心 半径)` | 圆心 + 半径 |
| `("poly" 点表)` | 闭合点表 |

能裁剪时把放大件收进临时块并按边界执行 `XCLIP`，返回块参照；当前 CAD
不提供 XCLIP 或裁剪失败时，保留全部放大件并在边界上画粗线提示，返回图元列表。
`@layout:ai-detail` 返回的是新复制的图元（不含边界/标注），边界、标注、
裁剪标志和跳过数同时记录在全局 `*@layout-detail-last*`（alist）。

```lisp
;; 无边界：100x100 矩形放大 2 倍，基点在原点，插到 (200 0)
(@layout:ai-detail (ssget) '(0 0 0) 2.0 '(200 0 0) "A")

;; 圆形边界：选择窗内全部图元，以 (0 0) 为基点，放大 2 倍放到 (300 0)
(@layout:ai-detail-clip (ssget) '(0 0 0) 2.0 '(300 0 0) "B"
  (list "circle" '(0 0 0) 50.0))
```

## 入口收敛（F7，2026-12-28）

合并/分图交互入口已收敛，旧函数名保持兼容（薄封装）：

| 场景 | 规范入口 | 兼容入口 |
|------|----------|----------|
| 布局合并（主视口网格排布，删源布局） | `@layout:layout-merge` / `@layout:ai-layout-merge` | — |
| 复制布局图纸内容到首个布局（源布局保留） | — | `@layout:merge` / `@layout:merge-selelected` / `@layout:merge-next` |
| 布局分图（一个布局多视口→多个布局） | `@layout:layout-isolate` / `@layout:ai-layout-isolate` | — |
| 模型空间图元分图到布局视口 | `@layout:divide-map` / `divide-cluster` / `divide-rectangle` / `divide-insert` | — |

- 合并内核统一为 `@layout:merge-core`（`mode` = `"view"` / `"copy"`），
  位于 `merge.lsp`；旧入口委托同一内核，不再各自重复实现。
- `divide-map.lsp` 的公共放置逻辑提取为 `@layout:divide-prepare` /
  `@layout:divide-place`。
- 菜单「布局」只保留规范合并入口 `@layout:layout-merge`，旧合并函数仍可在
  LISP 中直接调用。

## 新增源文件

| 文件 | 说明 |
|------|------|
| `layout-draw.lsp` | 菜单注册 + 公共辅助（布局/视口 VLA 封装、选择集工具） |
| `layout.lsp` | 布局管理：改名增减排序/合并/分图/选字重命名/局部取图 |
| `vport.lsp` | 视口工具：比例/同步对齐/外框/锁定/图层状态/变灰还原 |
| `plot.lsp` | 布图工具：图纸空间1:1/做块布图/炸开/局部重生成 |
| `detail.lsp` | 模型空间局部放大（详图）：复制/放大/平移 + 边界/XCLIP + 比例标注 |

## DCL 参数对话框（I3，2026-12-28）

交互入口的参数输入改为 DCL 表单（`layout-dcl.lsp`，按需生成临时 .dcl 并自动清理），
点选/框选仍在命令行完成；AI 入口不变。

| 命令 | DCL 中可设置 |
|---|---|
| `@layout:tab-sort` | 操作（重命名/增加/删除/排序）、模式、起始序号、个数、排序方式 |
| `@layout:layout-merge` | 目标布局名、源布局列表 |
| `@layout:layout-isolate` | 要拆分的布局名 |
| `@layout:jbqt` | 出图比例 1:N、布局名 |
| `@layout:vp-scale` | 视口比例 1:N |
| `@layout:vp-sync` | 每列视口个数、间距 |
| `@layout:vp-outline` | 布局名、外框图层 |
| `@layout:vport-lock` | 锁定/解锁 |
| `@layout:vplayer` | 每个视口的图层状态串 |
| `@layout:vport-grey` / `vport-ungrey` | 图层名、灰色号 |
| `@layout:vplayer-invert` | 反转范围（全部/开关/冻结） |
| `@layout:ms-scale` | 源布局名、布图比例 |
| `@layout:detail` | 放大比例、边界形式 |
| `@layout:vports-grid` | 行列数、间距、单视口宽高 |
| `@layout:vport-split` | 拆分方式（2/4） |
| `@layout:vport-twist` | 视图旋转角 |
| `@layout:vport-size` | 视口宽高 |
| `@layout:align-drawing` | 图框块名 |

取消对话框不会执行命令；当前 CAD 无法加载 DCL 时自动回退到原来的命令行提示。

## 视口图层状态反转（vp-extra.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 视口内反冻 | `@layout:ai-vplayer-invert vport [what]` | `what`=on/freeze/nil，整体取反后保存+应用 |

```lisp
(@layout:ai-vplayer-invert (car (@layout:vports)) nil)   ;; 开关+冻结全部取反
(@layout:ai-vplayer-invert vp "on")                      ;; 只反开关
```

配套修复（2026-12-08，ZWCAD 24.1s 实测）：

- `@layout:ename-p` 原来用 `(listp x)` + `(car x)` 判断 ename，ZWCAD 的 ename 是
  不透明对象，直接 car 会报错；改为按 `(type x)` = `'ename` 判断，视口相关
  AI 函数（vp-scale/vport-lock/vplayer 等）随之可用。
- `@layout:vp-list` / `layout-ents` / `ss-to-list` / `vp-grey-layers` /
  `plot.lsp` 的 `(ssname ss (1- (sslength ss)))` 在循环里恒取最后一个图元，
  已改为索引递增。
- `@layout:ai-vplayer` 用 `(= 2 (length x))` 校验点对，ZWCAD 对点对调用
  `length` 会报“列表错误”；改为兼容点对与两元素表两种写法。
- 图层多时编码串会超过 XDATA 组码 1000 的 255 字符上限：改为按 200 字符分段写入，
  读取时拼接；另外 ZWCAD 的 VIEWPORT 不接受新增 xdata，故同时用
  `*layout:vplayer-store*`（按句柄）做会话内兜底，查询优先读内存表。

## 布局补强（layout-extra2.lsp，2026-12-08）

参数化**简化版**，**未 CAD 实测**；菜单「布局2」。

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 布局2 → 批量视口网格 | `(@layout:vports-grid)` | `@layout:ai-vports-grid rows cols gap size` | 当前布局按行×列建视口（VLA AddPViewport，VPORTS 命令不能指定位置/尺寸） |
| 布局2 → 视口拆分 | `(@layout:vport-split)` | `@layout:ai-vport-split vport n` | 视口按 n=2（左右）/4（田字）拆成子视口，沿用父比例 |
| 布局2 → 视口旋转 | `(@layout:vport-twist)` | `@layout:ai-vport-twist vport angle` | 设置 TwistAngle（度，归一到 0~360），返回角度 |
| 布局2 → 视口尺寸 | `(@layout:vport-size)` | `@layout:ai-vport-size vports w h` | 改组码 40/41 + VLA 宽高，返回修改表 |
| 布局2 → 关闭视口 | `(@layout:vport-close)` | `@layout:ai-vport-close vports` | 删除视口（保留图纸空间主视口 id=1），返回删除数 |
| 布局2 → 对齐图纸 | `(@layout:align-drawing)` | `@layout:ai-align-drawing ref pt` | 按插入点平移图框/块参照（ref=块名或 ename，nil=当前布局全部 INSERT） |

```lisp
(@layout:ai-vports-grid 2 3 20 '(200 150))
(@layout:ai-vport-split (cadr (@layout:vports)) 4)
(@layout:ai-vport-twist (car (@layout:vports)) 30)
(@layout:ai-vport-size (@layout:vports) 200 150)
(@layout:ai-vport-close (cdr (@layout:vports)))
(@layout:ai-align-drawing "A3" '(0 0 0))
```

限制（未 CAD 实测）：网格视口模型视图均对准原点 1:1；拆分子视口只按图纸偏移×比例
平移模型中心，不重算视图范围；图纸空间主视口(id=1)不能拆分或删除；对齐图纸只改
INSERT 插入点，不动图框内几何。

## 视口网格参数（2026-12-08）

- `@layout:ai-vports-grid-ex rows cols gap size mx my scale`：批量视口可指定模型中心与比例；
  旧 `ai-vports-grid` 等价于 mx/my=0、scale=1。
- 底层 `@layout:make-vp` 用 VLA `CustomScale` + `Target` 设置视图（ZWCAD 24.1s 无 `ViewCenter` 属性）。

## AI 调用：视口旋转（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@layout:ai-vport-twist` | `vport ang` | 设置视口 TwistAngle（度），返回归一化角度 |

```lisp
(@layout:ai-vport-twist (car (@layout:vports)) 30)
```


## MUCAD-P0-2 一键排图：识别置信度与低置信复核

`@layout:ai-sheet-plan-detect` 在保持 `atlisp.sheet-plan.v1` 既有字段兼容的前提下，
为每个识别图框附加可选字段，并在顶层返回 `review_items`：

| 字段 | 说明 |
|---|---|
| `sheets[].confidence` | 0~1 置信度：来源基础分 + 显式属性/标签证据加分，重复图号/多候选冲突扣分 |
| `sheets[].evidence` | 识别证据：`source`（block/text-frame/text/provided）、`handle`/`handles`，以及 `number`/`name`/`scale` 命中的文字或属性（`value`/`text`/`tag`/`via`/`handle`） |
| `review_items` | 低置信/需复核项：`path`/`kind`/`handle`/`reason`/`confidence`/`suggestion`；`reason` 覆盖 `missing-name`、`missing-scale`、`duplicate-number`、`candidate-conflict`、`low-confidence` |

```lisp
(setq r (@layout:ai-sheet-plan-detect nil))
(@layout:--sp-get r "review_items") ; => 低置信复核清单（无问题为 nil）
```

`@layout:ai-sheet-plan-dry-run` / `@layout:ai-sheet-plan-apply` 仍只消费既有
`number/name/scale/layout` 字段，新增字段不改变行为。

## MUCAD-P1-5 布局复制 / 视口定位 / 排图变体

| AI 入口 | 说明 |
|---|---|
| `@layout:ai-layout-copy-from-dwg src-dwg layout-name target-name` | 跨文件复制布局（图框/文字/视口/模型图元 1:1） |
| `@layout:ai-vp-locate-model vport model-pt` | 视口模型视图定位到指定模型点（不丢图元） |
| `@layout:ai-vp-pan-model vport dx dy` | 按模型坐标增量平移视口内视图（不丢图元） |
| `@layout:ai-vp-scale-match-title vport title` | 按图名块/文字中的比例设置视口比例 |
| `@layout:ai-sheet-plan-variant-dry-run variant spec rule` | 排图变体 dry-run（plan/elevation/ceiling/door/detail/cabinet） |
| `@layout:ai-sheet-plan-variant-apply variant spec rule opts` | 排图变体实际排图（复用 P0-2 引擎） |
