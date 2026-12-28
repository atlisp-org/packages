# at-stat 功能扩展计划

来源：iMini V8.7.1「统计表格」类命令（`/media/data/Public/raw/iMini/`，菜单 `imini.mnu` + `iMini工具说明.txt`）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已实现 ✅

### 原有功能（at-stat.lsp）

| 菜单项 | 本包函数 | 状态 |
|---|---|---|
| 圆心半径 | `at-stat:stat-circle` | ✅ |
| 多段线点坐标 | `at-stat:stat-lwpl`（辅助 `at-stat:get-wxh`） | ✅ |

### iMini「统计表格」映射（stat-tools / count / area / misc）

| iMini 命令 | 本包函数 | AI 入口 | 状态 |
|---|---|---|---|
| mini_text2excel | `at-stat:text2excel` | `at-stat:ai-text2excel` | ✅ |
| mini_block_clist | `at-stat:block-list` | `at-stat:ai-block-list` | ✅ |
| mini_text_list | `at-stat:text-list` | `at-stat:ai-text-list` | ✅ |
| mini_area_text | `at-stat:area-text` | `at-stat:ai-area-text` | ✅ |
| mini_area_analyze | `at-stat:area-analyze` | `at-stat:ai-area-analyze` | ✅ |
| mini_point_area | `at-stat:point-area` | `at-stat:ai-point-area` | ✅ |
| mini_wall_area | `at-stat:wall-area` | `at-stat:ai-wall-area` | ✅ |
| mini_text_Length | `at-stat:text-length` | `at-stat:ai-text-length` | ✅ |
| mini_bylayer_area | `at-stat:by-layer-area` | `at-stat:ai-by-layer-area` | ✅ |
| mini_total_Length | `at-stat:total-length` | `at-stat:ai-total-length` | ✅ |
| mini_shape_list | `at-stat:shape-list` | `at-stat:ai-shape-list` | ✅ |
| mini_cale_txt | `at-stat:cale-txt` | `at-stat:ai-cale-txt` | ✅ |
| mini_mmtj | `at-stat:mmtj` | `at-stat:ai-mmtj` | ✅ |
| 论坛需求：按填充图案统计面积 | `at-stat:hatch-area` | `at-stat:ai-hatch-area` / `ai-hatch-area-table` | ✅ |
| 论坛需求：Excel/CSV → CAD 表格 | `at-stat:excel2table` | `at-stat:ai-excel2table` | ✅ |
| 论坛需求：文字按图层/关键字筛选导出 | `at-stat:text-export` | `at-stat:ai-text-export` | ✅ |

文件分工：

| 文件 | 内容 |
|---|---|
| `stat-tools.lsp` | 菜单注册（菜单组「统计表格」）+ 公共辅助（`to-str`/`fmt`/`take`/`chunk`/`make-table`/`to-csv`/`write-xlsx`/`write-table-file`/几何判定等） |
| `count.lsp` | 计数统计（块/文字/同形状/长度分层/面积分层）+ AI 入口 |
| `area.lsp` | 面积统计（面积标注/点选标面积/墙面面积/面积分摊/苗木统计）+ AI 入口 |
| `misc.lsp` | 杂项（标注线段长度/文字输出 Excel/文字计算）+ AI 入口 |
| `hatch-area.lsp` | 填充面积统计（按图案汇总面积/数量 + 表格）+ AI 入口 |
| `excel-import.lsp` | Excel/CSV → CAD 表格（UsedRange/合并单元格/CSV 回退）+ AI 入口 |

## CAD 实测（2026-11-10，AutoCAD 24.1s / MCP）

- `at-stat:ai-text-export`：ZZPIPE/ZZPIPE2/ZZA 三图层四条文字
  `DN100`/`DN200`/`WALL`/`DN150`，图层 `("ZZPIPE")` + 关键字 `("DN")`
  → 表头 + `DN150`、`DN100`（Y 降序），2 条数据；`exclude` + 关键字 `("DN")`
  → 表头 + `WALL`；无匹配返回 nil 且不写文件。
- `at-stat:text-rows`：两条文字 Y=0/10 → `(DN200 DN100)`，排序正确。

## CAD 实测（2026-11-01，AutoCAD 24.1s / MCP）

- `at-stat:ai-hatch-area`：两个 100×100 闭合矩形分别填充 `ANSI31` / `SOLID`，
  返回 `(("SOLID" 10000.0 1) ("ANSI31" 10000.0 1))`，面积与数量正确。
- `at-stat:ai-hatch-area-table`：在 `(0 0)` 生成 `ACAD_TABLE`，系数 1e-6。
- `at-stat:ai-excel2table`（CSV）：3×3 含 `"2,2"` 引号字段 → 17 个图元
  （8 条线 + 9 个文字），`2,2` 保持为单个单元格。
- `at-stat:excel-draw` 合并单元格：`((0 0 1 2))` → 合并区只出现一次标题，
  16 个图元（8 线 + 8 文字）。
- 测试机无 Excel COM；按用户要求跳过 Excel 真机测试（xlsx COM 路径未验证）。
  同名 `.csv` 回退路径实测：
  `fallback.xlsx` + 同名 `fallback.csv` → 读取 CSV，生成 4 线 + 1 文字。
- 顺带修复 `at-stat:ext`：原实现遇到无扩展名/单点路径返回 nil，改用
  `vl-filename-extension`。
- 测试图元已清空。

## 已知限制

- 旧版本地静态检查通过；`hatch-area` 已补 CAD 实测，其余功能首次使用仍建议在试验图纸上跑一遍。
- HATCH 周长按边界路径直线段求和（忽略凸度 42 组码），为近似值。
- 面积默认换算系数 0.0001（mm²→m²），可在命令中改。
- `at-stat:ai-area-analyze` / `at-stat:ai-point-area` 采用「最内层包含边界」判定，嵌套区域需逐点选取。
- 墙面面积统计的洞口扣除：LINE/曲线取长度，INSERT 取包围盒 X 宽，均按「宽 × 层高」扣减。
- XLSX 输出依赖 Excel COM（`excel:*`），无 Excel 时 `at-stat:write-table-file` 回退为 CSV。

## 待扩展（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P1 | 统计表模板化 | 表头/列宽/文字高度可配置（现为固定 `at-stat:make-table`） |
| P1 | 结果回写图纸 | 统计结果写回为表格实体（ACAD_TABLE）而非纯文字/线 |
| P2 | 3DSOLID 面积/体积 | 需 `vla-get-Volume` / `vla-get-Area`，各 CAD 兼容性待测 |
| P2 | 面积分摊多方案 | ✅ 已支持按面积比、按户数比、自定义系数分摊（2026-12-28，见下方「P2 面积分摊多方案」） |
| P2 | 苗木统计规格分组 | ✅ 已支持按块属性（规格/胸径/自定义/全部属性）分组统计（2026-12-28，见下方「P2 苗木统计规格分组」） |
| P2 | 字段联动 | ✅ 已实现 FIELD 字段联动统计表（2026-12-28，见下方「P2 字段联动」） |

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`inspect.lsp`
- 新增能力：DXF 组码显示、实体信息、点距/线距查询
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。

## 论坛需求：Excel 列宽自动换算（✅ 2026-11-30）

- 新增 `at-stat:excel-column-widths` / `excel2table-data3`；`excel2table-data` 保留兼容签名。
- Excel 分支读 `ColumnWidth` 后换算列宽；CSV 回退旧算法；手输列宽优先。
- CAD 实测（2026-11-30）：CSV 分支、手输列宽、`data` 仍 2 元素均 PASS；Excel COM 的 `ColumnWidth` 返回 variant，已加 `at-stat:excel-number` 解 variant；该机 Excel COM 退出会阻塞 CAD，xlsx 入口标“环境不支持”，代码路径待有稳定 Excel 的环境补测。

## 三角网数据交换（stat-extra.lsp，2026-12-08）

已落地的参数化简化版（菜单「统计2」，**未 CAD 实测**）：

- **导出三角（P1）**：`at-stat:ai-export-tri` — 点表+面表写两段 CSV，返回文件路径。
- **导入三角（P1）**：`at-stat:ai-import-tri` — 读同格式 CSV 返回 `(点表 . 面表)`；
  交互入口 `at-stat:import-tri` 顺带重建 3DFACE。

后续（P2）：精度/单位参数化、支持 PLY/OBJ 互转、导入时按面法线着色、
与 at-3d 的 `@3d:ai-triangulate` 打通（点云→三角网→CSV 一条链）。

## CAD 实测（2026-12-08）

- 2/2 通过：三角网 CSV 导出/导入往返（导入依赖 excel-import.lsp 的 csv-read，包加载顺序已满足）。

## 补充三（2026-12-08）

- 新增导出多边（多段线/直线顶点 CSV）；菜单「统计3」；CAD 实测 3 顶点导出成功。

## 补充五（2026-12-08）

- 新增编号面积（序号:面积）与标注矩形（宽/高 AddDimAligned）；CAD 实测 2/2 通过。

## 补充六（2026-12-08）

- 新增挖空面积（外轮廓面积减内部闭合曲线）。CAD 实测：100×100 外框减 20×20 内框，净面积返回 9600。

## P0-2 数据整理流水线（pipeline.lsp，2026-12-19）✅

- 新增 `pipeline.lsp`（已加入 pkg.lsp :FILES，版本 0.0.12）：
  - 行数据统一字符串键 alist；二维表互转（`rows->table` / `table->rows`）；`get-field` / `set-field`。
  - 字段规范化 `normalize-rows` + 别名映射 `field-map-load`（配置 `@stat:field-map-default`，内置默认别名表）。
  - 规则过滤 `filter-rows` / 反向 `exclude-rows`（`= != > >= < <= contains startswith empty notempty in`）。
  - 分组汇总 `group-sum`（count/sum/min/max/first/unique/join）、按键合并 `merge-rows`、流水线 `run-pipeline`（normalize/filter/exclude/group/merge/sort）。
  - 剪贴板：`clipboard-rows` 解析 TSV，`clipboard2table` / `ai-clipboard2table` 检测表头/空数据/列数不一致后复用 `excel-draw` 绘制。
  - 行表绘制：`rows-to-cad-table` / `ai-rows2table`（调用 `make-table`）。
  - 菜单「数据流水线」：剪贴板转表格、示例分组统计。
- 状态：静态 lint 0 error；未做 CAD 真机交互测试（纯函数逻辑可在 CAD 中直接用 eval 调用验证）。

## 论坛需求：闭合多段线批量面积周长标注（area.lsp，2026-12-25 ✅）

- 新增 `at-stat:ai-area-perimeter (ents opts)`（`area.lsp` 末尾）：
  - `ents` 支持选择集/单个 ename/ename 列表；只处理闭合 LWPOLYLINE/POLYLINE，
    未闭合/LINE/其他跳过并计数，无有效输入返回 nil 且 princ 提示。
  - `opts` 符号/字符串键 alist：area-factor（0.0001）、len-factor（1.0）、
    layer-suffix（"-AREA"，空串/nil 不追加）、text-height（nil=自动）、
    area-prec（4）、len-prec（3）、area-unit（"m²"）、len-unit（"m"）、
    position-mode（"auto"/"centroid"）。
  - 文字两行 MTEXT `面积=...\P周长=...`（`entity:make-mtext`，组码 71=5 居中），
    源层+后缀自动建层（`layer:make`/entmake，失败回退当前层）；自动字高
    `max(scaled 2.5, min(scaled 6.0, short_side/12))`；auto 定位在凹多段线内
    退回最长边内偏/象限采样保证锚点在轮廓内。
  - 交互 `at-stat:area-perimeter`：选择→系数/后缀→`_.UNDO Begin/End` 包住调用并打印成功/跳过数；
    菜单「统计表格」新增「面积周长标注」（stat-tools.lsp）；`pkg.lsp` 版本 0.0.12 → 0.0.13。
  - 顺带修复 `at-stat:fmt`：DIMZIN=8 时 rtos 吞小数尾零（1.0000 变 1），
    改为临时 DIMZIN=0 并按精度还原，保证 `ai-area-perimeter`/旧统计输出固定小数位。
- CAD 实测（2026-12-25，AutoCAD 24.1s，MCP eval_lisp_with_result，空白 Drawing1）：
  - 两个 100×100 / 200×100 矩形（ROOM 层）：返回 2 行 `(p1 1.0 0.4 te)` /
    `(p2 2.0 0.6 te)`；文字内容含 `1.0000`/`0.400` 与 `2.0000`/`0.600`；
    MTEXT 在自动创建的 `ROOM-AREA` 层，组码 71=5，锚点 `(50 50)`/`(300 50)`
    且 `at-stat:pt-in-ent-p` 为 T；调用后 DIMZIN 仍为 8。
  - `layer-suffix` 为 `""` 或显式 nil → 文字落源层 ROOM；WALL 层矩形默认后缀 →
    `WALL-AREA` 自动创建；显式 `text-height=5.0` → 组码 40=5.0；自动字高 250.0
    与公式一致（scaled 2.5=250、maxh=600）；`position-mode="centroid"` 用形心；
    L 形凹多段线 auto 锚点 `(25 775)` 且内部判定 T。
  - 输入含未闭合多段线+LINE+闭合矩形时仅返回 1 条、跳过不报错；空/nil 输入返回 nil；
    `UNDO Begin/End` + `_.U` 可整批回退（回退前文字存在、U 后消失）。
  - 回归：`at-stat:ai-area-text`、`at-stat:mark-areas` 旧签名正常返回 3 元素行。
  - 注：CAD 缓存导致同路径 `stat-tools.lsp` 加载旧的 buggy `pline-verts`，测试时以
    当前源码函数覆盖后验证；当前 repo 源码 `at-stat:pline-verts` 正常，`atlisp-lint` 0 error。
  - 测试实体已清理（Drawing1 0 实体）；`./validate-all.sh at-stat --no-audit` 0 error。

## P2 面积分摊多方案（area.lsp，2026-12-28）✅

- 新增 `at-stat:area-mode-normalize`（分摊方式归一化，支持 `area`/`households`/`custom`
  及中文别名 `面积比`/`户数比`/`自定义系数`）、`at-stat:area-weight`（基数取值，
  缺省/非法按 1）、`at-stat:area-alloc-rows`（纯计算分配矩阵）、
  `at-stat:area-allocate-data (pts shared-area mode weights)`（按点识别区域 + 多方案分摊）。
- 分摊公式：`分摊面积 = 原面积 + 分摊面积合计 × (本区域基数 / 基数合计)`；
  按面积比时基数=面积（与旧版一致），按户数比时基数=`weights` 户数，自定义系数时基数=`weights` 系数；
  未找到区域、面积合计 0 或基数合计 0 返回 nil。
- `at-stat:area-analyze-data (pts shared-area)` 旧签名保留并转调按面积比方案，既有契约不变。
- 交互 `at-stat:area-analyze` 新增分摊方式提示（A 按面积比 / H 按户数比 / C 自定义系数），
  按户数/系数逐个输入区域值，表格标题标注所用方案。
- 新增 AI 入口 `at-stat:ai-area-allocate (zones shared-area opts)`，`opts` 支持
  `mode`/`weights`/`table`；返回矩阵仍为 `((编号 面积 分摊面积) ... 合计行)`。
- `test.lsp` 补充纯逻辑自测（面积比/户数比/中文别名/自定义系数/零基数/归一化）；
  `pkg.lsp` 版本 0.0.13 → 0.0.14，README 补充说明与示例。

## P2 字段联动（field.lsp，2026-12-28）✅

- 新增 `field.lsp`（已加入 `pkg.lsp` `:FILES`，版本 0.0.14 → 0.0.15）：
  - `at-stat:field-fmt (prec factor)` 纯函数构造字段格式码
    `%lu2%pr<prec>%ct8[<factor>]`；`at-stat:field-build (id prop fmt)` 纯函数拼接
    `%<\AcObjProp Object(%<\_ObjId ID>%).Prop \f "FMT">%`。
  - `at-stat:field-objid (ent)` 取图元 ObjectID（64 位优先 `GetObjectIdString`，
    回退 `vla-get-ObjectID`）；`at-stat:field-kind-normalize` 归一化字段类别
    （area/length/layer/text/name/radius/custom，支持中文别名）；
    `at-stat:field-prop-name` 按图元类型选属性（Area/Length/ArcLength/
    Circumference/Radius/TextString/Layer/Name）。
  - `at-stat:field-expr (ent kind opts)` 生成引用源对象的 FIELD 表达式，
    opts 支持 area-factor(0.0001)/len-factor(1.0)/area-prec(4)/len-prec(3)/
    radius-prec/radius-factor/prop/format。
  - `at-stat:field-table-data (ents opts)` 生成 5 列（编号/类型/图层/面积/长度）
    展示矩阵与字段单元格表；`at-stat:field-table-draw` 先用 `at-stat:make-table`
    绘表，再用 `vla-SetText` 把图层/面积/长度单元格改写为 FIELD 表达式并
    `vla-regen`（写入失败保留静态数值）。
  - AI 入口 `at-stat:ai-field-table (ents pt opts)`（无交互返回表格 ename）；
    交互命令 `at-stat:field-table`（菜单「统计表格 → 字段联动统计表」）。
  - `test.lsp` 补充格式码/表达式拼接/类别归一化/属性映射纯逻辑自测；
    `README.md` 补充 AI 调用表与「字段联动统计表」示例。
- 状态：静态 lint 0 error（含 `--project`）；CAD 真机测试因 MCP `new_document`
  返回 `RPC_E_SERVERCALL_RETRYLATER`（应用忙）未能执行，字段实际刷新待真机补测。

## P2 苗木统计规格分组（area.lsp，2026-12-28）✅

- 新增纯函数 `at-stat:mmtj-str-cmp`（字典序比较）、`at-stat:mmtj-tags-normalize`
  （标签参数归一化：nil / 单标签字符串 / 标签列表 / `'all` 或 `t` 自动收集全部属性）、
  `at-stat:mmtj-attr-val`（按标签取属性值，大小写不敏感、去空白、缺失返回 `""`）、
  `at-stat:mmtj-collect-tags`（收集全部属性标签）、`at-stat:mmtj-group`
  （按块名+属性值分组计数）、`at-stat:mmtj-area-row`（面积追加行按列数补齐）。
- 新增 `at-stat:mmtj-attrs`：沿 `entnext` 遍历 INSERT 的 ATTRIB 子图元读取
  `((标签 . 值) ...)`，不依赖 VLA，无属性返回 nil。
- `at-stat:mmtj-data (names tags)` 兼容旧一参调用：`tags=nil` 仍返回
  `((名称 数量) ...)`（数量降序）；`tags` 指定标签（如 `'("规格" "胸径")`）返回
  `((名称 规格... 数量) ...)`（按块名+属性值字典序）；`tags='all`/t 自动收集全部属性。
- 交互 `at-stat:mmtj` 新增提示 `按块属性分组 [不分组(N)/规格+胸径(S)/自定义(C)]<N>`，
  表头按属性列动态生成，指定面积追加行自动补齐列；`at-stat:ai-mmtj (blk-names area-ent opts)`
  新增第三参 `opts`（键 `attrs`），旧两参数调用行为不变。
- `test.lsp` 补充字典序/标签归一化/属性取值/分组/缺失属性/全属性收集/面积行补齐等
  纯逻辑自测；`pkg.lsp` 版本 0.0.15 → 0.0.16，README 补充说明与示例。
- 状态：`atlisp-lint --only-errors` 0 error；CAD 真机 `new_document` 返回
  `RPC_E_SERVERCALL_RETRYLATER`（应用忙），未执行 CAD 真机测试。
