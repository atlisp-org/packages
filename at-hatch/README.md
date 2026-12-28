# @lisp 填充（at-hatch）

填充工具包：预设填充 H（29 种常用样式，创建后实时切图层/颜色/角度/比例/图案/原点）、
快捷填充、超级填充、填充参数修改、填充移动对齐、由填充生成边界、
批量分离填充、全能裁刀裁填充、SOLID 与填充互转、图案提取与自定义图案、
一键收录当前填充到用户图案库、修复填充不显示。
复现 iMini 填充类命令。

- 包名：`at-hatch`（菜单组「填充工具」，分类：通用，依赖 `base`）
- 版本：0.1.9

## 安装

CAD 命令行：`@I at-hatch`，或

```lisp
(@:package-install "at-hatch")
```

菜单：`填充工具`（16 项）+ `图案预览`（3 项），与下表命令一一对应。

## 命令

| 命令（菜单） | 交互入口 | 说明 |
|---|---|---|
| 预设填充 H | `at-hatch:preset-hatch` | 选闭合边界 → 选 29 种常用预设 → 生成填充后实时切图层/颜色/角度/比例/图案/原点，Enter 保留、Esc 取消 |
| 快捷填充 | `at-hatch:quick-hatch` | 选边界（实体或区域内部点）→ 图案/比例/角度 → 生成填充；默认关联 |
| 快捷关联填充 | `at-hatch:quick-hatch-assoc-ui` | 点内部点 → 保留边界并创建关联填充 |
| 超级填充 | `at-hatch:superhatch` | 多个封闭区域各生成一个填充，区域内孔洞自动作内边界 |
| 选现有图案填充 | `at-hatch:hatch-select` | 选已有填充，重新指定图案/比例/角度（回车保持原值） |
| 填充移动对齐 | `at-hatch:hatch-move` | 选填充后平移 / 旋转 / 缩放（基点在提示中指定） |
| 由填充生成边界 | `at-hatch:hatch-boundary` | 由填充边界环生成闭合多段线（弧段保留凸度） |
| 批量分离填充 | `at-hatch:hatch-isolate` | 多环填充拆成每环一个独立填充 |
| 全能裁刀裁填充 | `at-hatch:clip` | 用闭合边界裁切填充（保留内/外可选），面域布尔实现 |
| SOLID 变填充 | `at-hatch:solid2hatch` | SOLID 实体转成图案填充（保留图层与颜色） |
| SOLID 满铺多段线 | `at-hatch:pline2solid` | 闭合多段线范围满铺 SOLID（耳切三角化） |
| 填充图案提取输出 | `at-hatch:hatch-out` | 扫描图中填充的图案名，把图案定义写成 `.pat` |
| 收录填充到用户图案库 | `at-hatch:hatch-capture` / `HATC` | 选当前填充 → 输入名称 → 合并写入用户图案库 `.pat`（同名覆盖去重），自动加入支持路径，后续可直接按图案名填充 |
| 自定义填充 | `at-hatch:custom-pattern` | 输入图案名与定义行，生成 `.pat` 并可直接用于填充 |
| 修复填充显示 | `at-hatch:fix-pattern` | 修复图案未载入、比例为零、图案名为空导致的不显示 |
| 图案预览表 | `at-hatch:pattern-table` | 把内置/标准图案各画一个样块并标名称，直接在当前图预览 |
| PAT 文件预览 | `at-hatch:pat-preview` | 选任意 `.pat` → 选图案 → 两角点/比例/角度，按真实尺寸画到当前视口 |
| 清除预览 | `at-hatch:pat-erase` | 删除 `PAT-PREVIEW` 图层上的全部预览图元（含预览表与 PAT 预览） |

## 内置图案

包内自带 `.pat` 图案（资源文件名为 ASCII，避免不同代码页下找不到文件），
按图案名使用即可，图案定义会随填充一起写入，不依赖支持路径：

| 图案名 | 文件 |
|---|---|
| 大理石1 | `marble1.pat` |
| 石纹2 | `stone2.pat` |
| 木地板条1 | `woodfloor1.pat` |
| 木纹面1 | `woodgrain1.pat` |
| 人字砖面1 | `herringbone1.pat` |
| 有缝标准砖 | `brickjoint.pat` |
| PARQUET | `PARQUET.PAT` |
| ENDSHAKE | `ENDSHAKE.PAT` |

标准图案（`SOLID`/`ANSI31`~`ANSI38`/`BRICK`/`CONCRETE`/`GRID`/`LINES`/`DOTS`/
`GRASS`/`CROSS`/`DENSE`/`DASHED`/`STEEL`/`INSUL`/`SAND`）无需 `.pat` 文件，可直接使用。

## 用户图案库（收录当前填充）

把图中任意带图案定义的填充一键收录成自己的图案，后续可直接按图案名使用：

- 配置 `@hatch:user-pat`：用户图案库 `.pat` 路径；留空默认
  `@::*prefix*user/hatch/patterns.pat`，目录不存在时自动逐级创建。
- 命令 `HATC` / 菜单「收录填充到用户图案库」 / `at-hatch:hatch-capture`：
  选择当前填充并输入名称（回车沿用原名）。
- AI 入口 `at-hatch:ai-hatch-capture hatch-ent name`：校验 HATCH、非 SOLID、名称非空，
  从源填充提取完整定义行；读取现有用户 `.pat`，按图案名（不区分大小写）合并去重、
  同名覆盖更新后写回，自动把目录加入 CAD 支持路径，返回用户 `.pat` 全路径。
- 收录后 `at-hatch:ensure-pattern` 可定位该图案；`at-hatch:pattern-defs` 优先读用户库，
  `at-hatch:ai-hatch` 在新边界上按图案名生成会把定义行（组码 `78` 等）嵌入填充，
  不依赖手工把图纸目录加入支持路径。
- 预设选择：29 项静态预设 `at-hatch:*presets*` 与 `at-hatch:preset-labels` 保持不变；
  用户图案另提供 `at-hatch:preset-user-patterns` / `at-hatch:preset-user-labels` /
  `at-hatch:preset-labels-with-user` / `at-hatch:preset-resolve-display` /
  `at-hatch:preset-ask-any`，预设填充中按 `P` 换图案时也会列出用户图案。

## 预设填充（29 种）

`at-hatch:preset-hatch` 内置 29 项预设（`at-hatch:*presets*`，每项
`key label pattern scale angle layer color`；`layer` 为 `nil` 表示当前图层，
`color` 为 `nil` 表示随层）：

| 分类 | key |
|---|---|
| 实体 / 金属 | `SOLID` `ANSI31` `ANSI32` `ANSI33` `ANSI34` `ANSI36` `ANSI37` `ANSI38` `STEEL` |
| 防火 / 保温 | `ANSI35` `INSUL` |
| 建筑 / 材料 | `BRICK` `CONCRETE` `GRID` `LINES` `CROSS` `DENSE` `DASHED` |
| 景观 / 土壤 | `DOTS` `SAND` `GRASS` |
| 内置 `.pat` | `MARBLE` `STONE` `WOODFLR` `WOOD` `HERRING` `BRICKJ` `PARQUET` `SHAKE` |

创建后命令不退出，直接按键实时修改（始终只更新同一个 HATCH）：

| 按键 | 作用 |
|---|---|
| `L` | 换图层（列出图中已有图层，输入名称） |
| `C` | 换颜色（1–255，`0` = 随层） |
| `A` | 改填充角度（度） |
| `S` | 改填充比例（> 0） |
| `P` | 换图案（重新从 29 项预设中选，带出该预设的比例/角度） |
| `R` | 点取新的图案原点（对齐点） |
| `Enter` | 保留填充 |
| `Esc` | 删除预览，不留残余 |

整个命令由 `_.UNDO Begin/End` 包住，一次 `U` 可整体回退。

## AI 调用

以下入口**无交互**（不弹窗、不取点），可直接由 MCP `eval_lisp` 调用；
成功返回图元名/图元表，失败返回 `nil` 并用 `princ` 说明原因。

| 函数 | 参数 | 说明 / 示例 |
|---|---|---|
| `at-hatch:ai-hatch` | `boundary pattern scale ang / layer color` | 由边界创建填充。`boundary` 可为闭合图元、图元表、选择集、点表、点表列表或区域内部点。`(at-hatch:ai-hatch (car (entsel)) "ANSI31" 2.0 45.0 nil 7)` |
| `at-hatch:ai-preset-hatch` | `boundary index layer color scale ang` | 按 29 项预设创建填充（无交互），`index` 为序号/键名/名称（缺省 ANSI31），`layer/color/scale/ang` 非 nil 时覆盖预设值，`color` 传 `0` 表示随层。`(at-hatch:ai-preset-hatch (car (entsel)) "CONCRETE" nil nil nil nil)` |
| `at-hatch:ai-superhatch` | `boundary pattern scale` | 每个封闭区域各一个填充，孔洞自动作内边界，返回填充表。`(at-hatch:ai-superhatch (pickset:to-list (ssget)) "ANSI31" 2.0)` |
| `at-hatch:ai-hatch-select` | `hatch-ent pattern scale ang` | 改已有填充的图案/比例/角度（`nil` 保持原值），返回结果填充表。`(at-hatch:ai-hatch-select (car (entsel)) "ANSI37" 4.0 15.0)` |
| `at-hatch:ai-hatch-move` | `hatch-ent op param` | `op` 为 `"move"`（位移 `(dx dy)` 或两点）/`"rotate"`（角度或 `(基点 角度)`）/`"scale"`（比例或 `(基点 比例)`）。`(at-hatch:ai-hatch-move h "rotate" '((0 0) 45.0))` |
| `at-hatch:ai-hatch-boundary` | `hatch-ent / layer` | 由填充生成闭合多段线，返回多段线表（弧段保留凸度）。`(at-hatch:ai-hatch-boundary (car (entsel)) nil)` |
| `at-hatch:ai-hatch-isolate` | `hatch-ent` | 多环填充拆成每环一个独立填充（原填充删除）。`(at-hatch:ai-hatch-isolate (car (entsel)))` |
| `at-hatch:ai-clip` | `hatch-ent clip-boundary / inside` | 面域布尔裁切，`inside` 非 nil 保留内部，返回新填充。`(at-hatch:ai-clip h (car (entsel)) t)` |
| `at-hatch:ai-solid2hatch` | `solids pattern scale` | SOLID 转图案填充（保留图层/颜色，原 SOLID 删除）。`(at-hatch:ai-solid2hatch (pickset:to-list (ssget '((0 . "SOLID")))) "ANSI31" 1.0)` |
| `at-hatch:ai-pline2solid` | `pline-ent` | 闭合多段线满铺 SOLID（耳切三角化，弧段按弦处理，保留原边界）。`(at-hatch:ai-pline2solid (car (entsel)))` |
| `at-hatch:ai-hatch-out` | `out-file` | 扫描图中填充图案名，写出 `.pat`，返回文件全路径。`(at-hatch:ai-hatch-out "C:/tmp/patterns.pat")` |
| `at-hatch:ai-hatch-capture` | `hatch-ent name` | 把当前填充的图案定义收录到用户图案库（合并去重、同名覆盖更新），返回用户 `.pat` 全路径。`(at-hatch:ai-hatch-capture (car (entsel)) "我的图案")` |
| `at-hatch:ai-custom-pattern` | `name lines / pat-file` | 生成并载入自定义图案 `.pat`；`lines` 为定义行字符串表或数值表。`(at-hatch:ai-custom-pattern "斜线" '("0,0,0,0,10,1,-1" "90,0,0,0,10,1,-1") nil)` |
| `at-hatch:ai-fix-pattern` | `hatch-ent / min-scale` | 修复不显示的填充（补图案定义行/改比例/改实体），返回修复后的填充表。`(at-hatch:ai-fix-pattern (car (entsel)) 1.0)` |
| `at-hatch:ai-pattern-table` | `names pt cell-w cell-h cols scale` | 图案样块表（边框 + 填充 + 名称），不弹 DCL。`names` 为 nil 时画全部内置 + 标准图案。`(at-hatch:ai-pattern-table nil '(0 0) 90 60 6 20)` |
| `at-hatch:ai-pat-preview` | `file pattern p1 p2 scale ang` | 任意 `.pat` 中的图案按真实尺寸画到两角点矩形内，图层固定 `PAT-PREVIEW`、颜色随层，图案定义随填充写入（不依赖支持路径）。`pattern` 为 nil 取文件第一个图案。`(at-hatch:ai-pat-preview "/tmp/t.pat" "P1" '(0 0) '(100 100) 1.0 0.0)` |

常用底层函数（可复用）：`at-hatch:make-hatch`（entmake 建填充）、
`at-hatch:hatch-recs`（读填充边界环，保留凸度）、`at-hatch:pattern-defs`（读 `.pat` 定义行）、
`at-hatch:parse-pat`（读 `.pat` 第一个图案）、`at-hatch:parse-pat-all`（读 `.pat` 全部图案段）、
`at-hatch:triangulate`（耳切三角化）、`at-hatch:boundary->loops`（各种边界输入归一）。

## 实现要点

- 填充创建走 `entmake`（多段线路径 + `42` 凸度），不需要临时边界图元，弧段不变形。
- 非标准图案把 `.pat` 定义行（`78`/`53`/`43`/`44`/`45`/`46`/`79`/`49`）随填充写入，
  即使图案未载入支持路径也能正常显示；找不到 `.pat` 定义的图案名会自动退回 `ANSI31`
  （避免生成“看不见”的填充）。
- 实体填充只写 `70 = 1` 与图案类型，不写比例/角度（部分 CAD 会判为非法 DXF）。
- 裁切用面域布尔（`0` 并集 / `1` 交集 / `2` 差集），结果面域直接作填充边界。
- 预设填充始终用 `entmod`/`entupd` 更新同一个 HATCH，不删除重建；`Esc` 由
  `vl-catch-all-apply` 接住并删除预览，`*error*` 兜底恢复，避免残留预览。
- 程序内不使用 `let`、不使用全局 `tan`，局部变量一律走形参/局部变量表。

## 文件

| 文件 | 内容 |
|---|---|
| `at-hatch.lsp` | 菜单注册 + 公共辅助（图案解析、填充 DXF 构建/读取、几何） |
| `create.lsp` | 快捷填充、超级填充、SOLID 变填充、SOLID 满铺多段线 |
| `edit.lsp` | 改填充参数、填充移动、生成边界、批量分离、裁切、修复显示 |
| `pattern.lsp` | 图案提取输出、收录当前填充到用户图案库（`HATC`）、自定义图案 |
| `preview.lsp` | 图案预览表、任意 `.pat` 实尺预览与清除 |
| `preset.lsp` | 29 种常用填充预设、`H` 连续交互、预设 AI 入口、用户图案选择入口 |
| `*.pat` | 内置图案资源 |

## 继承填充与涂黑（inherit.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-hatch:ai-inherit` | `src targets` | 把源填充的图案/比例/角度/颜色继承给目标填充 |
| `at-hatch:ai-fill-rect` | `p1 p2 color layer` | 矩形区域 SOLID 涂黑 |
| `at-hatch:ai-fill-circle` | `cen r color layer` | 圆形区域 SOLID 涂黑 |

命令：`JCTC` 继承填充、`SLTH` 选闭合对象涂黑、`TCJX` 矩形涂黑、`TCYX` 圆涂黑。

```lisp
(at-hatch:ai-inherit (car (entsel)) (ssget))
(at-hatch:ai-fill-rect '(0 0) '(1000 500) 8 nil)
```

## 关联填充（assoc.lsp，2026-11-17）

把已有填充重建为**关联填充**：与边界多段线建立关联后，用夹点拉伸边界时填充会跟着变。

| 函数 / 命令 | 参数 | 说明 |
|---|---|---|
| `at-hatch:ai-hatch-reassoc` | `hatch boundary` | 单个填充重建为关联填充（保留图案/比例/角度/颜色/图层） |
| `at-hatch:ai-hatch-assoc` | `ents` | 批量配对（填充, 边界, 填充, 边界 …） |
| `at-hatch:ai-hatch-assoc-create` | `boundary pattern scale ang layer color` | 由真实边界直接创建关联填充（非标准图案/非闭合边界自动退回非关联） |
| `at-hatch:quick-hatch-assoc` | `pt pattern scale ang layer color` | 点内部点 → 保留边界 → 关联填充 |
| `填充关联边界(随夹点拉伸)` | — | 交互入口 |

```lisp
(at-hatch:ai-hatch-reassoc (car (entsel)) (car (entsel)))
```

## 动态填充比例（ai-ext.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-hatch:ai-hatch-scale` | `ents scale` | 批量设 41 组码填充比例并 `vla-Evaluate` |
| `at-hatch:hatch-scale` / `C:HSCALE` | — | 交互入口 |

## 填充按边界分层（hatch-extra.lsp，2026-12-08，未 CAD 实测）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 填充分层 | `at-hatch:ai-hatch-to-boundary-layer hatches` | 把填充移到其边界实体所在图层 |

```lisp
(at-hatch:ai-hatch-to-boundary-layer
  (pickset:to-list (ssget '((0 . "HATCH")))))   ;; => ((填充 . 图层) ...)
```

实现：复用 `at-hatch:hatch-loops`（91/92/75 组码解析）取边界环，算填充内部一点，
在闭合多段线/圆中找包含该点且包围盒面积最小的边界实体（射线法点内判定）；
兜底用边界环做交叉窗口 `ssget "_CP"` 探测；找不到边界保持原图层。

> 限制：闭合 `LWPOLYLINE` 的凸度弧按直边处理；边界由多条线/样条组合、
> 或为 REGION 时不参与点内判定，只走兜底探测。**未 CAD 实测**。
