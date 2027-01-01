# at-layout 功能扩展计划

> 布局（图纸空间）工具包。原有 9 个文件负责布局设置/视口坐标/合并/分图/图框/清理；
> 2026-10 并入原 `mini-layout` 包（复现 iMini 布局视口命令），新增 4 个文件。

## 0. 包内组成

| 文件 | 来源 | 职责 |
|------|------|------|
| `at-layout.lsp` | 原有 | 菜单「布局」「布局2」+ 布局设置 / 布局到模型 |
| `pvp.lsp` / `merge.lsp` / `divide-map.lsp` / `stat-vp.lsp` / `add-mapsheet.lsp` / `lock-vp.lsp` / `purge.lsp` | 原有 | 视口坐标、布局合并、分图、统计、图框、锁定、清理 |
| `layout-draw.lsp` | 原 `mini-layout/mini-layout.lsp` | 菜单「布局视口工具」+ 公共辅助（布局/视口 VLA 封装） |
| `layout.lsp` | 原 `mini-layout/layout.lsp` | 布局改名增减排序/合并/分图/选字重命名/局部取图 |
| `vport.lsp` | 原 `mini-layout/vport.lsp` | 视口比例/同步对齐/外框/锁定/图层状态/变灰还原 |
| `plot.lsp` | 原 `mini-layout/plot.lsp` | 图纸空间 1:1 布图/模型空间做块布图/炸开/局部重生成 |
| `detail.lsp` | 论坛 thread-106891（重写） | 模型空间局部放大（详图）/边界 XCLIP/比例标注 |

命名空间统一为 `@layout:`（原 `mini-layout:`）。

## 1. iMini 命令映射

原 mini-layout 的实现目标就是复现下列 iMini 布局/视口命令，映射关系如下
（交互入口 + 无交互 AI 入口）：

| iMini 命令 | at-layout 交互入口 | AI 入口 | 说明 |
|---|---|---|---|
| `mini_TabSort` | `@layout:tab-sort` | `@layout:ai-tab-rename` / `ai-tab-add` / `ai-tab-del` / `ai-tab-sort` | 布局改名/增减/排序 |
| `layoutmerge` | `@layout:layout-merge` | `@layout:ai-layout-merge` | 布局合并（主视口网格排布） |
| `layout_isolate` | `@layout:layout-isolate` | `@layout:ai-layout-isolate` | 布局分图（每视口一个布局） |
| `layout_rename` | `@layout:layout-rename` | `@layout:ai-layout-rename` | 布局选字重命名 |
| `jbqt` | `@layout:jbqt` | `@layout:ai-jbqt` | 局部取图（框选区域出新布局） |
| `regen` | `@layout:regen` | `@layout:ai-regen` | 快速局部重生成 |
| `ps_scale` | `@layout:ps-scale` | `@layout:ai-ps-scale` | 图纸空间 1:1 布图 |
| `ms_scale` | `@layout:ms-scale` | `@layout:ai-ms-scale` | 模型空间做块布图 |
| `ms_exp` | `@layout:ms-exp` | `@layout:ai-ms-exp` | 还原炸开布图块 |
| `vpscale` | `@layout:vp-scale` | `@layout:ai-vp-scale` | 编辑视口比例 |
| `vpsync` | `@layout:vp-sync` | `@layout:ai-vp-sync` | 同步对齐视口（网格） |
| `vp_outline` | `@layout:vp-outline` | `@layout:ai-vp-outline` | 模型空间绘制视口外框 |
| `vplayers` | `@layout:vplayer` | `@layout:ai-vplayer` / `ai-vplayer-query` / `ai-vplayer-apply` | 视口图层状态编辑（xdata 存储） |
| `vportlock` | `@layout:vport-lock` | `@layout:ai-vport-lock` | 视口锁定或解锁 |
| `vport_grey` | `@layout:vport-grey` | `@layout:ai-vport-grey` | 视口选层变灰 |
| `vport_ungrey` | `@layout:vport-ungrey` | `@layout:ai-vport-ungrey` | 还原视口颜色 |

## 2. 新增功能（NEW，来自原 mini-layout PLAN）

- **F1 视口关闭 `mini_vplayer_off`（P1，✅ 已完成）**：选择布局上部分视口，
  `vla-put-display false` 关闭以提升显示速度（不删除视口，主视口 id=1 跳过）。
  接口：`(@layout:ai-vplayer-off vports)`，返回已关闭视口列表；交互 `@layout:vplayer-off`，菜单「关闭视口显示」。
- **F2 视口打开 `mini_vplayer_on`（P1，✅ 已完成）**：与 F1 配对，`vla-put-display true`
  打开已关闭视口。接口：`(@layout:ai-vplayer-on vports)`，返回已打开视口列表；交互 `@layout:vplayer-on`，菜单「打开视口显示」。
- **F3 视口分离 `mini_vplayer_iso`（P1，✅ 已完成）**：打开所选视口、关闭同布局其余视口
  （组合 F1+F2，主视口跳过）。接口：`(@layout:ai-vplayer-iso vports)`，返回已打开的所选视口列表；交互 `@layout:vplayer-iso`，菜单「视口分离」。
  实现位于 `vport.lsp`（`@layout:vp-display-set` / `@layout:vp-main-p` 辅助），2026-12-28 完成，静态检查 0 error。
- **F4 刷视口图层状态 `mini_vplayer_match`（P2）**：把源视口的图层状态 xdata
  复制到目标视口（复用 vplayer xdata + `ai-vplayer-apply`）。接口：
  `(@layout:ai-vplayer-match src-vp dst-vp)`。
- **F5 图层管理 `lman`（P2，依赖 ET 不实现）**：iMini 的 lman 依赖 ET(ExplorTools)
  外挂，本包不实现，仅记录。
- **F6 iMini 其余布局选项（P2）**：按需求逐个评估。
- **F7 收敛重复功能（P1，✅ 已完成）**：合并/分图入口收敛为单一内核 + 兼容封装。
  合并统一走 `merge.lsp` 的 `@layout:merge-core`：`:view`（主视口网格合并，规范入口
  `@layout:layout-merge` / `@layout:ai-layout-merge`）与 `:copy`（复制图纸空间内容，
  旧 `@layout:merge` / `@layout:merge-selelected` / `@layout:merge-next` 保留为薄封装）。
  分图提取公共辅助 `@layout:divide-prepare` / `@layout:divide-place`（`divide-map.lsp`），
  布局级拆分规范入口为 `@layout:layout-isolate`，模型空间图元分图入口为
  `@layout:divide-map` 系列。菜单去掉重复的合并项（只保留规范入口），旧函数名与行为保持兼容。
- **F8 模型空间局部放大（已完成）**：来自论坛 thread-106891（Gu_xl c:ZoomMap）。
  `detail.lsp` 提供 `@layout:ai-detail`（复制→放大→平移→比例标注）与
  `@layout:ai-detail-clip`（圆/矩形/闭合多段线边界，优先块 + XCLIP，失败时粗线
  边界提示），交互入口 `@layout:detail`。源图元不改动，AI 入口无交互。
  与 `at-edit:ai-zoom-detail` 功能重叠，后续评估是否收敛到单一入口。

## 3. 改进（IMPROVE）

- **I1 vplayer 冻结态作用域（P1）**：当前 freeze/thaw 作用于图层表（整图生效），
  非真正“每视口独立冻结”。AutoCAD 无原生每视口冻结 API；可选方案：视口激活时按
  xdata 自动应用 + 离开时还原（需事件钩子，复杂度高）。
- **I2 ms-scale 块内视口框样式（P2）**：布图块中视口目前画为 0 图层 4 条线，
  可支持按原视口框颜色/线型输出。
- **I3 交互入口统一 DCL 化（P2，✅ 已完成）**：新增 `layout-dcl.lsp` 通用参数对话框
  （`@layout:dcl-form`，支持 edit_box / popup_list / toggle，返回 alist；取消返回
  `'cancel`，DCL 不可用返回 nil）。新并入交互入口的参数输入已改为 DCL 对话框：
  布局改名增减排序/布局合并/布局分图/局部取图、编辑视口比例/同步对齐/视口外框/
  视口锁定/视口图层状态/选层变灰/还原颜色、模型空间做块布图、局部放大（详图）、
  批量视口网格/视口拆分/视口旋转/视口尺寸/对齐图纸、视口内反冻。全部保留命令行
  `getstring`/`getkword`/`getint` 回退（DCL 不可用时自动降级），AI 入口不变。
  2026-12-28 完成，静态检查 0 error。
- **I4 已知限制（P3）**：`layout-merge`/`layout-isolate` 基于“主视口”（图纸面积最大者）
  搬运模型视图，多视口布局的次要视口内容不保留；merge 前会清空目标布局已有视口。
- **I5 文档（已完成）**：README 顶部标题/包全名字段与 `pkg.lsp` 的 `:FULL-NAME`/
  `:CATEGORY`/`:DESCRIPTION`、`lock-vp.lsp` 的提示语已从 GBK 二次转码乱码修正为
  「布局/布局工具/锁定全部视口」（2026-11-12）。

## 4. 重构（REFACTOR）

- **R1 make-vp 参数校验（P2，✅ 已完成）**：`@layout:make-vp` 增加参数 guard，
  w/h 必须为正数、pt-corner 必须为含 x/y 数值的点表，校验失败直接 `princ` 提示并返回
  nil（不创建布局/不调用 `vla-addpviewport`）；mx/my 非数值回退 0.0，scale 非正数仍回退 1.0。
  2026-12-28 完成，静态检查 0 error。
- **R2 提取视口矩形计算（P2）**：`vp-model-rect` 已被 vp-outline/regen/vp-grey-layers
  三处使用，`vp-view` 的 12/40/41 解析逻辑集中于此，保持单一数据源。

## 5. lib 协同

- 已复用：`layout:*`（list/set-position）、`string:sort-by-number`、`point:mid`、
  `layer:*`（on/off/freeze）、`xdata:*`（put/remove-appid）、`pickset:*`（to-list）、
  `p:*`（picksetp）。
- 候选提取：无（均为单包使用）。

## 6. 优先级与工作量

| 条目 | 优先级 | 预估 | 依赖 |
|---|---|---|---|
| F1/F2/F3 视口开关分离系列 | P1 ✅ | 1h | — |
| F7 收敛重复合并/分图入口 | P1 ✅ | 1h | — |
| I1 vplayer 冻结作用域 | P1 | 2h（事件钩子需验证） | — |
| F4 vplayer_match | P2 | 0.5h | F1/F3 |
| I2 块内视口框样式 | P2 | 0.5h | — |
| I3 DCL 交互 | P2 ✅ | 3h | — |
| R1 make-vp 校验 | P2 ✅ | 0.2h | — |
| F5 lman | P2 | 不实现（ET 依赖） | — |
| F6 iMini 其余布局选项 | P2 | 按需 | — |
| I4/I5 文档化限制与文案 | P3 | 0.2h | — |

> P0 无；P1 为视口开关分离系列（iMini 高频命令）、vplayer 作用域改进、重复入口收敛。

## 2026-12-28 DCL 交互（I3，已完成）

- 新增 `layout-dcl.lsp`：`@layout:dcl-form` 通用表单对话框 + `dcl-get/dcl-str/dcl-num/dcl-int`
  取值辅助；edit_box / popup_list / toggle 三种控件；用户取消返回 `cancel`，
  无法创建/加载 DCL 返回 nil，调用方回退到命令行提示。
- DCL 化交互入口：
  - 布局：`@layout:tab-sort`、`@layout:layout-merge`、`@layout:layout-isolate`、`@layout:jbqt`
  - 视口：`@layout:vp-scale`、`@layout:vp-sync`、`@layout:vp-outline`、`@layout:vport-lock`、
    `@layout:vplayer`、`@layout:vport-grey`、`@layout:vport-ungrey`、`@layout:vplayer-invert`
  - 布图/详图：`@layout:ms-scale`、`@layout:detail`
  - 布局补强：`@layout:vports-grid`、`@layout:vport-split`、`@layout:vport-twist`、
    `@layout:vport-size`、`@layout:align-drawing`
- 点选/框选（`getpoint`/`getcorner`/`entsel`/`ssget`）仍走命令行，符合 CAD 交互习惯；
  所有 `@layout:ai-*` 无交互入口保持不变。
- `atlisp-lint --only-errors` 0 error；`git diff --check` 通过。

## 2026-12 视口内反冻（vp-extra.lsp，已完成）

来源：贱人工具箱 6.6 菜单「视口内反冻」。

- `@layout:ai-vplayer-invert`：把视口保存的图层状态整体取反
  （on↔off / freeze↔thaw，可按 what 只反开关或只反冻结），再保存+应用。
- 交互 `@layout:vplayer-invert`：选视口，问反开关/冻结/全部。
- `atlisp-lint` 0 error。

实测中修掉的既有 bug（ZWCAD 24.1s）：

1. `@layout:ename-p` 用 `(listp x)` + `(car x)` 判断 ename——ZWCAD 的 ename
   不能 car，导致 `@layout:vp-p` 恒假，vp-scale/vport-lock/vplayer 等一整套
   AI 函数都返回 nil。改为 `(= 'ename (type x))`。
2. `@layout:vp-list` / `layout-ents` / `ss-to-list` / `vp-grey-layers` 以及
   `plot.lsp` 的布图循环里 `(ssname ss (1- (sslength ss)))` 恒取最后一个图元
   （`@layout:vports` 会返回重复句柄），改为索引递增。
3. `@layout:ai-vplayer` 用 `(= 2 (length x))` 校验点对，ZWCAD 对点对调用 length
   报“列表错误: …”，改为兼容点对/两元素表。
4. 图层多时保存串超过 XDATA `1000` 的 255 字符上限：改为 200 字符分段写入、
   读取拼接；ZWCAD 的 VIEWPORT 不接受新增 xdata，增加
   `*layout:vplayer-store*`（按句柄）会话内兜底，查询优先读内存。

CAD 实测（2026-12-08，ZWCAD 24.1s，77 个图层 + 布局1 视口）：
`ai-vplayer-invert "on"` 第一次把 A/B/C 由全开变全关并返回 77 对；
`ai-vplayer-query` 读回 77 对（A/B/C = OFF）；再取反一次恢复全开。

## 布局补强（layout-extra2.lsp，2026-12-08）

已落地的参数化简化版（菜单「布局2」，**未 CAD 实测**）：

- **批量视口网格（P1）**：`@layout:ai-vports-grid` — 行×列建视口，VLA AddPViewport。
- **视口拆分（P1）**：`@layout:ai-vport-split` — n=2/4，沿用父视口比例。
- **视口旋转（P1）**：`@layout:ai-vport-twist` — TwistAngle，角度归一。
- **视口尺寸（P1）**：`@layout:ai-vport-size` — 组码 40/41 + VLA 宽高。
- **关闭视口（P1）**：`@layout:ai-vport-close` — 保留主视口 id=1。
- **对齐图纸（P1）**：`@layout:ai-align-drawing` — 按插入点平移 INSERT。

后续（P2）：网格视口按图幅自动排布并套用打印比例（复用 `@layout:make-vp` 的
model 视图参数）；拆分子视口重算 `view height` 而非仅平移中心；
对齐图纸支持按图框外框（包围盒）对齐；ZWCAD 下 `vla-put-Width/Height` 实测。

## CAD 实测（2026-12-08）

- 6/6 通过：批量视口 4 个、拆分 2 个、尺寸、旋转、关闭、对齐图纸。实测修掉两处 ZWCAD 兼容问题：① 无 `lnot`，新增 @layout:bit-not；② 新建视口可能缺 12/15/70 组码，@layout:make-vp 改用 @layout:set-dxf 容错。

- 新增 `@layout:ai-vports-grid-ex`（rows/cols/gap/size/mx/my/scale）；`@layout:make-vp` 改用 VLA CustomScale+Target 设置模型中心与比例（ZWCAD 无 ViewCenter 属性、直接改 12/17 组码会被重算）。实测 300×200 视口 target=(1000,500)、比例 0.02。

## 补充五（2026-12-08）

- 新增空间切换（MSPACE/PSPACE，返回 CVPORT）与详图符号（圆+直径线+上下文字）；CAD 实测 2/2 通过。

## 补充（2026-12-08）

- 视口旋转 `@layout:ai-vport-twist` 经 CAD 实测：30° → TwistAngle 0.523599，状态提升为完整实现。


## 2027-01-01 AI 识图计划 DV-P1-1 图框识别置信度与低置信复核（已完成）

- `sheet-plan.lsp`：`@layout:ai-sheet-plan-detect` 为识别图框增加 `confidence` 与
  `evidence`（来源 block/text-frame/text/provided、handle/handles、命中图号/图名/比例
  的文字或属性与方式），顶层增加 `review_items`（缺图名/缺比例/重复图号/多候选冲突/低置信），
  旧字段与 dry-run/apply 行为保持兼容。
- `docs/schemas/atlisp.sheet-plan.v1.schema.json` 补充上述可选字段说明。
- `scripts/test_layout_sheet_plan.py` 离线回归覆盖高/低置信、缺字段、冲突、重复图号与契约校验；
  `at-layout/test.lsp` 同步补充真机自测检查项。

## 2026-12-31 MUCAD-P1-5 布局视口与排图变体（已完成）

- 新增 `layout-copy.lsp`：
  - `@layout:ai-layout-copy-from-dwg src-dwg layout-name target-name`：跨文件复制布局，
    克隆图纸空间图框/文字/块实体与视口（位置/尺寸/比例/目标/旋转/锁定/显示/图层/图层状态），
    并把源模型空间以 1:1 块参照导入当前模型空间。
  - `@layout:ai-vp-locate-model` / `@layout:ai-vp-pan-model`：视口内定位/平移模型视图，
    只改 Target，不增删图元。
  - `@layout:ai-vp-scale-match-title`：按图名块属性或文字中的比例联动视口比例。
  - `@layout:vp-transfer-style`：视口样式属性复制（拆分/克隆用）。
- `@layout:ai-vport-split` 拆分子视口时继承父视口图层/锁定/显示/旋转/图层状态，失败保留父视口。
- `sheet-plan.lsp` 新增排图变体封装：`@layout:sheet-plan-variant-rule`、
  `@layout:ai-sheet-plan-variant-dry-run`、`@layout:ai-sheet-plan-variant-apply`，
  预置 plan/elevation/ceiling/door/detail/cabinet，全部复用 P0-2 引擎（dry-run/apply/幂等/回滚）。
- `at-plot/split-layout.lsp` 新增 `@plot:ai-plot-plan` 与 `@plot:ai-plot-plan-verify`，
  生成与实际拆图输出同名的批量打印计划并核对实际 PDF 列表。
- `test.lsp` 新增 `(@layout:test-p1-5)` 自测：视口定位/平移/比例匹配/拆分保属性不丢图元/变体。
