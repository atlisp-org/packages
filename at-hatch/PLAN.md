# at-hatch 功能扩展计划

> @lisp填充。填充工具包：快捷/超级填充、填充参数修改、填充移动对齐、由填充生成边界、
> 批量分离、全能裁刀、SOLID 与填充互转、图案提取/自定义、修复填充显示。
> v0.1.4，通用类，依赖 `base`，由 `mini-hatch`（半成品，28 个辅助函数、0 个命令）整理重写而来。

## 1. 概览

- 版本 0.1.9 / 分类 通用 / 依赖 base
- 规模：5 个 .lsp 共约 2900 行；17 个交互命令 + 16 个 AI 入口 + 60 余个公共辅助函数
- 2 个菜单组：「填充工具」（16 项）+「图案预览」（3 项）；8 个内置 `.pat` 资源
  （ASCII 文件名 + 中文图案名映射）
- 填充创建统一走 `entmake`（多段线路径 + 凸度），不产生临时边界图元；自定义图案把定义行写进填充，
  不依赖支持路径

## 2. 已实现（16 项）

| # | 命令 | 交互入口 | AI 入口 | 说明 |
|---|---|---|---|---|
| 1 | 快捷填充 | `at-hatch:quick-hatch` | `at-hatch:ai-hatch` | 边界图元/散线圆弧（自动链接）/点表/点表列表/区域内部点 → 填充 |
| 2 | 超级填充 | `at-hatch:superhatch` | `at-hatch:ai-superhatch` | 多区域各一个填充，孔洞按包含关系自动作内边界 |
| 3 | 选现有图案填充 | `at-hatch:hatch-select` | `at-hatch:ai-hatch-select` | 改图案/比例/角度/颜色；图案未载入时自动重建并嵌入定义行 |
| 4 | 填充移动对齐 | `at-hatch:hatch-move` | `at-hatch:ai-hatch-move` | move/rotate/scale，基点缺省取填充包围盒中心 |
| 5 | 由填充生成边界 | `at-hatch:hatch-boundary` | `at-hatch:ai-hatch-boundary` | 解析填充 DXF 边界（直线/圆弧/椭圆/样条边），生成带凸度的闭合多段线 |
| 6 | 批量分离填充 | `at-hatch:hatch-isolate` | `at-hatch:ai-hatch-isolate` | 每环一个独立填充，成功后删除原填充 |
| 7 | 全能裁刀裁填充 | `at-hatch:clip` | `at-hatch:ai-clip` | 面域布尔（0 并/1 交/2 差）裁切，保留内/外可选，图案属性继承 |
| 8 | SOLID 变填充 | `at-hatch:solid2hatch` | `at-hatch:ai-solid2hatch` | 保留图层与颜色，原 SOLID 删除 |
| 9 | SOLID 满铺多段线 | `at-hatch:pline2solid` | `at-hatch:ai-pline2solid` | 耳切三角化铺 SOLID，可选删除原边界 |
| 10 | 填充图案提取输出 | `at-hatch:hatch-out` | `at-hatch:ai-hatch-out` | 扫描图中填充图案名 + 定义行，写多图案 `.pat` |
| 11 | 自定义填充 | `at-hatch:custom-pattern` | `at-hatch:ai-custom-pattern` | 生成 `.pat`、加入支持路径、可直接用于填充 |
| 12 | 修复填充显示 | `at-hatch:fix-pattern` | `at-hatch:ai-fix-pattern` | 比例 ≤0 改比例、图案名空改实体、未载入图案补定义行或改 ANSI31 |
| 13 | 图案预览表 | `at-hatch:pattern-table` | `at-hatch:ai-pattern-table` | 内置 + 标准图案各画一个样块（边框/填充/名称），不依赖 DCL；图案不可用时画红线提示 |
| 14 | PAT 文件预览 | `at-hatch:pat-preview` / `at-hatch:pat-erase` | `at-hatch:ai-pat-preview` | 任意 `.pat` 全部图案列表 → 选序号 → 两角点/比例/角度实尺绘制到 `PAT-PREVIEW` 层；`pat-erase` 一键清除 |
| 15 | 预设填充 H | `at-hatch:preset-hatch` | `at-hatch:ai-preset-hatch` | 29 种常用预设 → 生成填充后实时切图层/颜色/角度/比例/图案/原点；Enter 保留、Esc 删除预览，UNDO 整体包住 |
| 16 | 收录填充到用户图案库 | `at-hatch:hatch-capture` / `HATC` | `at-hatch:ai-hatch-capture` | 选当前填充 → 命名 → 合并写入持久用户 `.pat`（按名去重、同名覆盖更新），自动加载目录；用户图案可被 `ensure-pattern`/`ai-hatch`/预设选择读取 |

修复记录（相对 mini-hatch）：

- `mini-hatch.lsp` 括号不平衡（行 403 多余右括号、`triangulate` 里 `if` 结构与无用构造代码）——
  `triangulate` 整体重写为耳切法，去掉 `(eval (cons 'list ...))` 之类的死代码。
- `point-in-loop` 射线法比较写反（`(< (max y1 y2) py)`）已修正。
- 原 `loop-pts`/`loops->ptlists` 依赖不存在的 `vla-get-paths`，改为解析填充 DXF 边界组码
  （`92/93/72/10/11/40/50/51/73/97`），兼容多段线路径与边路径。
- 原 `pattern-file` 用 `foreach` 复用循环变量导致结果被覆盖，改为逐项匹配 + `.pat` 直查。
- 原 `load-pat` 对 `.pat` 调 `load`（LISP 加载）无效，改为把目录加入支持搜索路径。
- 原 `make-hatch` 依赖 `entity:addhatch`（比例被固定为 40），改为 entmake 全参数可控。

### 图案预览表实测（2026-11-01，AutoCAD 24.1s / MCP）

- 指定 4 个图案（`ANSI31` / `BRICK` / `大理石1` / `PARQUET`）：
  12 个图元 = 4 边框 + 4 HATCH + 4 名称文字，全部在 `PAT-PREVIEW` 层。
- 缺省全量（8 个内置 + 28 个标准 = 36 个）：36 个 HATCH 全部生成，
  共 108 个图元，没有出现「图案不可用」的红色对角线。
- 比例 20、单元格 90×60、2 列与 6 列布局均正常。

### 任意 .pat 预览实测（2026-11-01，AutoCAD 24.1s / MCP）

- 测试文件含 2 个图案段（`P1` 两行定义、`P2` 一行定义，中间有注释与空行）：
  `at-hatch:parse-pat-all` 返回 2 项，名称 `P1`/`P2`，定义行数分别为 2/1。
- `at-hatch:ai-pat-preview` 画 `P1`（比例 1、角度 0）与 `P2`（比例 2、角度 30，角点顺序反向）
  均成功：DXF `2` = `P1`/`P2`、`8` = `PAT-PREVIEW`、`76` = 2（图案定义随填充嵌入）、
  `78` = 定义行数；无 `62` 组码（颜色随层）。
- `at-hatch:pat-erase` 返回删除数量 2，随后 `(ssget "X" '((8 . "PAT-PREVIEW")))` 为 nil。
- 回归：`at-hatch:parse-pat`（仍只取第一个图案）、`at-hatch:ai-pattern-table`
  （2 个图案 → 6 个图元）行为不变。

## 3. 未实现（backlog）

- **P1 `hatch_panel` 快捷填充面板**：非模态面板（选项按钮 + 图案预览 + 比例/角度/颜色），
  面板内切换图案直接预览在选中填充上；需要 DCL 或 @lisp 面板框架支持。
  （图案样块预览已由 `at-hatch:ai-pattern-table` / `pattern-table` 先落地，面板可复用其样块绘制）
- **P1 `hatch_key` 图案单键绑定**：把单个图案绑定到单键（如 `A` = ANSI31、`S` = SOLID），
  选填充后按键即换图案。预设填充 H 已提供 `L/C/A/S/P/R` 六类实时切换，单键直选图案仍待做。
- **P2 iMini 其余填充选项**：
  - 渐变填充（`AcDbHatch` 渐变组码 450-470）；
  - 填充边界编辑（增删边界环、孤岛检测模式 75=0/1/2 切换）；
  - 按填充面积/颜色/图层统计（可复用 `at-hatch:hatch-pattern-info`）。
  （填充图案原点对齐已由预设填充 H 的 `R` 键落地）
- **P2 点取内部点求边界**：现用 `bpoly` + 必要时缩放到该点；在超大图纸/关闭显示时仍可能失败，
  计划改为 `-BOUNDARY` 命令行 + 失败回退提示。
- **P2 图案资源编码**：内置 `.pat` 内容为 GBK，图案名由 `at-hatch:builtin-patterns` 映射为中文；
  如需支持用户自带中文名 `.pat`，要加文件名编码探测。
- **P3 单元测试**：把 15 个 AI 入口的回归脚本固化为 CAD 内脚本（当前靠 MCP 手工回归）。

## 4. 已知限制

- 填充布尔裁切依赖 `AcDbRegion`，非闭合或不共面的边界无法裁切（返回 nil 并提示）。
- `pline2solid` 按弦处理弧段（凸度不参与三角化），圆弧边界会变成直边铺满。
- `ai-hatch-move` 的 `scale` 对带嵌图定义的自定义图案同样有效（缩放填充对象本身，不改图案定义）。
- 本方言 `and`/`or` 只返回 `T`/`nil`，代码中所有取值的写法均用 `if`/`cond`。
- 本方言 `(nth n nil)` 会报 “consp nil”，凸度表等可能为空的列表取值均已加长度判断。

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`inherit.lsp`
- 新增能力：继承填充、矩形/圆 SOLID 涂黑
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。

来源：iMini 填充类命令复现（`docs/imini-reproduce-plan.md`）。

## 第三轮（2026-11-17）

- ✅ 关联填充 `assoc.lsp`：`ai-hatch-reassoc` / `ai-hatch-assoc`（拉伸边界时填充跟随）。
- 说明：本环境 Hatch 的 Associative 属性不可读（ActiveX 无该属性），
  验证以“创建时 associative=true + 绑定边界”为准。

## 论坛需求：快捷填充创建即关联（✅ 2026-11-28）

- 新增 `at-hatch:ai-hatch-assoc-create`：真实闭合边界 → `vla-AddHatch(assoc=true)` + `AppendOuterLoop/AppendInnerLoop` + `Evaluate`。
- 新增 `at-hatch:quick-hatch-assoc` / `quick-hatch-assoc-ui`：点内部点 → `bpoly` 真实边界 → 保留边界 → 关联填充。
- 新增配置 `@hatch:quick-assoc`（默认 1）与 `@hatch:retain-boundary`（默认 1）；`quick-hatch` 已接关联分支。
- 非标准图案、非闭合边界、ActiveX 失败均退回原非关联路径并 `princ` 说明，不静默降级。
- 待 CAD 实测：71/97/330 组码、移动边界后填充跟随、孔洞 97=2、面积 8400。

## SLdesign P1：动态填充比例（✅ 2026-11-30）

- 新增 `ai-ext.lsp`：批量改填充比例，改后 Evaluate，返回修改数。

## 填充按边界分层（hatch-extra.lsp，2026-12-08）

- 新增 `at-hatch:ai-hatch-to-boundary-layer` / `at-hatch:hatch-to-layer`：
  填充 → 边界实体图层。
- 点内判定支持闭合 LWPOLYLINE/POLYLINE/CIRCLE；兜底 `ssget "_CP"`。
- 菜单「填充工具2」1 项；`atlisp-lint` 0 error；**未 CAD 实测**。
- 后续：支持 REGION / 样条闭合边界，凸度弧段的多边形近似。

## CAD 实测（2026-12-08）

- 冒烟通过（无填充时返回 nil 不报错）。未用真实填充复测，避免再次触发 MCP 填充命令卡死。

## 补充六（2026-12-08）

- 新增检查填充（无边界 91=0 / 未关联 71=0）。CAD 实测：健康填充返回 nil，把 71 改成 0 后返回「未关联」。

## 论坛需求：任意填充收录到用户图案库（✅ 2026-12-28）

来源：`reports/forum-insights-20261227.md` Top 3（论坛「CAD任意填充收录成自己的」）。

- 新增 `at-hatch:ai-hatch-capture hatch-ent name`：校验 HATCH / 非 SOLID / 名称非空，
  复用 `at-hatch:src-pdefs`（回退 `at-hatch:dxf-pattern-lines`）提取完整定义行，
  复用 `at-hatch:parse-pat-all` / `at-hatch:write-pat-multi` 按图案名合并去重、
  同名覆盖更新写回，`at-hatch:load-pat` 把目录加入支持路径，返回用户 `.pat` 全路径。
- 新增交互入口 `at-hatch:hatch-capture` 与命令 `C:HATC`，菜单「填充工具」新增
  「收录填充到用户图案库」。
- 新增配置 `@hatch:user-pat`（默认空 → `@::*prefix*user/hatch/patterns.pat`，目录自动逐级创建）；
  `at-hatch:user-pat-file` / `at-hatch:user-pattern-entries` / `at-hatch:user-pattern-defs`。
- `at-hatch:pattern-file` 支持用户图案库，`at-hatch:pattern-defs` 优先读用户库，
  `at-hatch:ensure-pattern` 可定位用户图案；`at-hatch:ai-hatch` 生成新填充时嵌入完整定义行。
- 预设回归保护：29 项静态 `at-hatch:*presets*` / `at-hatch:preset-labels` 数量和行为不变；
  新增 `at-hatch:preset-user-patterns` / `preset-user-labels` / `preset-labels-with-user` /
  `preset-resolve-display` / `preset-ask-any`，预设填充 `P` 键选择时列出用户图案。
- 顺带修复两处影响定义行完整性的旧缺陷：
  1. `at-hatch:num->str` 原先会裁掉整数末尾的 0（`10 → 1`、`90 → 9`），改为仅裁剪小数部分尾随 0；
  2. `at-hatch:pat-line-dxf` 的 `dashes` 误把偏移 Y 组码（`46`）当作第一段线型写入 `49`，
     改为从第 6 个元素起取线型。
- 验证：`cd packages && ./validate-all.sh at-hatch --no-audit` → 0 error。

### CAD 实测（2026-12-28，AutoCAD 24.1s / MCP）

- 图中创建带自定义定义行 `(0,0,0,0,10,2,-1)` / `(90,0,0,0,10,2,-1)` 的 HATCH，
  执行 `(at-hatch:ai-hatch-capture ent "我的图案")` 返回
  `C:\Users\vitalgg\@lisp\user\hatch\patterns.pat`，文件可被 `parse-pat-all` 读回：
  1 个图案、名称 `我的图案`、2 条定义行，数值与源定义完全一致。
- 重复调用同名收录后 `parse-pat-all` 仍为 1 条（无重复条目）。
- 新建边界调用 `(at-hatch:ai-hatch ent2 "我的图案" 1.0 0.0 nil nil)` 成功：
  DXF 组码 `2` = `我的图案`，`78` = 2，`dxf-pattern-lines` 读回 2 条完整定义行。
- `at-hatch:ensure-pattern` 返回 T；用户图案目录已出现在 CAD 支持路径中。
- 第二图案 `SECOND` 合并后条目数 2；再次以 `second` 收录新定义后覆盖为 `(30,1,2,3,7,2,-2)` 且无重复。
- 失败分支：非 HATCH、SOLID 填充、空白名称均返回 nil。
- 预设回归：`(length (at-hatch:preset-labels))` = 29；有 2 个用户图案时
  `preset-labels-with-user` = 31，`preset-resolve-display` 可解析用户图案行。
- 测试产生的 `patterns.pat` 测试数据已清理，未遗留测试图案。
