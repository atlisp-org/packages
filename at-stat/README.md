# at-stat - 统计表格

统计图元信息并绘制表格输出。含两套命令：
- 原点坐标类统计（圆心半径、多段线点坐标）
- iMini 统计表格类命令（块/文字/面积/长度/形状统计、面积分摊、苗木表、输出 Excel、文字计算）

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 统计表格 → 圆心半径 | `(at-stat:stat-circle)` | 统计圆的圆心坐标和半径，生成表格 |
| 统计表格 → 多段线点坐标 | `(at-stat:stat-lwpl)` | 统计多段线各顶点坐标及间距，生成表格 |
| 统计表格 → 块统计表 | `(at-stat:block-list)` | 按块名汇总数量与外尺寸 |
| 统计表格 → 文字统计表 | `(at-stat:text-list)` | 按内容汇总 TEXT/MTEXT 数量、样式、字高 |
| 统计表格 → 面积标注 | `(at-stat:area-text)` | 每个封闭实体中心标注面积 |
| 统计表格 → 面积周长标注 | `(at-stat:area-perimeter)` | 闭合多段线批量标注面积+周长（两行 MTEXT，可按源图层加后缀、自动字高与内部定位） |
| 统计表格 → 点选标面积 | `(at-stat:point-area)` | 点区域内一点，自动找边界并标面积 |
| 统计表格 → 面积分层统计表 | `(at-stat:by-layer-area)` | 按图层汇总封闭实体面积（×换算系数） |
| 统计表格 → 填充面积统计表 | `(at-stat:hatch-area)` | 按填充图案名称汇总面积与数量 |
| 统计表格 → 房间墙面面积统计 | `(at-stat:wall-area)` | 周长×层高，可扣门窗洞口 |
| 统计表格 → 长度分层统计表 | `(at-stat:total-length)` | 按图层汇总线型实体长度 |
| 统计表格 → 标注线段长度 | `(at-stat:text-length)` | 每条线段中点标注长度文字 |
| 统计表格 → 同形状统计 | `(at-stat:shape-list)` | 按类型+尺寸（长度/面积）分组计数 |
| 统计表格 → 标准层面积分摊表 | `(at-stat:area-analyze)` | 各区域面积 + 按面积比/户数比/自定义系数分摊总面积 |
| 统计表格 → 文字输出Excel | `(at-stat:text2excel)` | 文字按行列排布导出 CSV/XLSX |
| 统计表格 → 文字筛选导出 | `(at-stat:text-export)` | 按图层/关键字筛选文字，导出内容/图层/样式/字高/坐标 |
| Excel表格 → 导入CAD表格 | `(at-stat:excel2table)` | 读 Excel/CSV 已用区域绘制表格（线+文字，支持合并单元格） |
| 统计表格 → 文字计算 | `(at-stat:cale-txt)` | 求文字中数值表达式的和/积 |
| 统计表格 → 苗木统计表 | `(at-stat:mmtj)` | 苗木名称/规格/数量统计表（可按块属性规格/胸径分组） |
| 统计表格 → 字段联动统计表 | `(at-stat:field-table)` | 每图元一行，图层/面积/长度单元格用 FIELD 引用源对象，改图后更新 |

## 函数

| 函数 | 说明 |
|------|------|
| `at-stat:stat-circle` | 选择所有圆，按 Y/X 蛇形排序编号，生成含 No./R/X/Y 的表格 |
| `at-stat:stat-lwpl` | 选择一条多段线，提取所有顶点坐标和相邻点间距，生成含 NO./X/Y/L 的表格 |
| `at-stat:get-wxh` | 获取多段线的宽 x 高字符串（最小包围矩形） |

### 统计工具（stat-tools / count / area / misc）

| 函数 | 说明 |
|------|------|
| `at-stat:block-data` / `at-stat:block-list` | 块数据汇总 / 交互绘制块统计表 |
| `at-stat:text-data` / `at-stat:text-list` | 文字数据汇总 / 交互绘制文字统计表 |
| `at-stat:shape-data` / `at-stat:shape-list` | 同形状数据汇总 / 交互绘制同形状统计表 |
| `at-stat:length-by-layer` / `at-stat:total-length` | 按图层长度汇总 / 长度分层统计表 |
| `at-stat:area-by-layer` / `at-stat:by-layer-area` | 按图层面积汇总 / 面积分层统计表 |
| `at-stat:mark-areas` / `at-stat:area-text` | 面积标注 |
| `at-stat:mark-point-areas` / `at-stat:point-area` | 点选标面积 |
| `at-stat:wall-area-data` / `at-stat:wall-area` | 房间墙面面积数据 / 统计表 |
| `at-stat:area-analyze-data` / `at-stat:area-analyze` | 标准层面积分摊数据（兼容旧签名，按面积比）/ 统计表（可选分摊方式） |
| `at-stat:area-allocate-data` / `at-stat:area-alloc-rows` | 面积分摊多方案数据（按面积比/户数比/自定义系数）/ 纯计算分配矩阵 |
| `at-stat:mark-lengths` / `at-stat:text-length` | 线段长度标注 |
| `at-stat:text2excel-data` / `at-stat:text2excel` | 文字矩阵提取 / 输出 CSV-XLSX |
| `at-stat:eval-txt-num` / `at-stat:cale-txt` | 文字表达式安全求值 / 批量文字计算 |
| `at-stat:mmtj-data` / `at-stat:mmtj` | 苗木统计数据（`(names tags)`，`tags` 指定属性标签按规格分组，nil 仅按块名）/ 苗木统计表（交互可选规格+胸径/自定义属性分组） |
| `at-stat:mmtj-group` / `at-stat:mmtj-attrs` / `at-stat:mmtj-area-row` | 纯函数按块名+属性值分组计数 / 读取 INSERT 属性 alist / 面积追加行按列数补齐 |
| `at-stat:excel2table-data` / `at-stat:excel-draw` / `at-stat:excel2table` | Excel/CSV 数据读取 / 表格绘制 / 交互导入 |

## AI 调用

供 agent（MCP `eval_lisp`）直接调用，全部无交互、不弹窗；参数缺省值在函数内补齐。

| AI 入口 | 参数 | 返回 |
|---|---|---|
| `at-stat:ai-block-list` | `(ss top-n out-file)` 选择集或 INSERT 列表 / 前 n / 输出文件 | `((块名 数量 WxH) ...)` |
| `at-stat:ai-text-list` | `(ss out-file)` 选择集或文字列表 / 输出文件 | `((内容 数量 样式 字高) ...)` |
| `at-stat:ai-shape-list` | `(ss tol)` 选择集或图元列表 / 分组容差 | `((类型 尺寸 数量) ...)` |
| `at-stat:ai-total-length` | `(layers out-file)` 图层名列表（nil=全部）/ 输出文件 | `((图层 长度) ...)` |
| `at-stat:ai-by-layer-area` | `(layers factor out-file)` 图层 / 换算系数（nil=0.0001）/ 输出文件 | `((图层 面积) ...)` |
| `at-stat:ai-area-text` | `(ents factor layer)` 封闭实体 / 换算系数 / 文字图层 | `((实体 面积 文字) ...)` |
| `at-stat:ai-area-perimeter` | `(ents opts)` 闭合 LWPOLYLINE/POLYLINE 选择集/单个 ename/ename 列表 / 选项 alist（area-factor/len-factor/layer-suffix/text-height/area-prec/len-prec/area-unit/len-unit/position-mode） | `((实体 面积值 周长值 文字图元) ...)`，无有效输入 nil |
| `at-stat:ai-point-area` | `(pts factor layer)` 点列表 / 换算系数 / 文字图层 | `((点 面积 边界 文字) ...)` |
| `at-stat:ai-wall-area` | `(ents height)` 房间轮廓列表 / 层高（nil=3000） | 二维矩阵（含洞口扣除/合计行） |
| `at-stat:ai-area-analyze` | `(zones shared-area table)` 区域点或图元 / 分摊面积 / 是否绘表 | 二维矩阵 |
| `at-stat:ai-area-allocate` | `(zones shared-area opts)` 区域点 / 分摊面积 / 选项 alist（mode=`area`/`households`/`custom` 或中文别名、weights 与 zones 对齐的户数或系数、table 是否绘表） | 二维矩阵（`((编号 面积 分摊面积) ... 合计行)`） |
| `at-stat:ai-text-length` | `(ents prefix suffix layer)` 线型实体 / 前后缀 / 文字图层 | `((实体 长度 文字) ...)` |
| `at-stat:ai-text2excel` | `(ents out-file rows cols)` 文字 / 输出文件 / 行列数 | 二维矩阵 |
| `at-stat:ai-text-export` | `(ss out-file layers keywords mode)` 选择集或文字列表 / 输出文件 / 图层列表 / 关键字列表 / `"include"`或`"exclude"` | 二维矩阵（内容/图层/样式/字高/X/Y） |
| `at-stat:ai-cale-txt` | `(ents op result-pt)` 文字 / `"sum"`/`"prod"` / 结果放置点 | 数值 |
| `at-stat:ai-mmtj` | `(blk-names area-ent opts)` 苗木块名列表（nil=全部）/ 面积边界（nil=不追加）/ 选项 alist（`attrs`=属性标签列表、单标签字符串或 `'all`/`t` 自动收集全部属性；nil=仅按块名） | 仅按名称 `((名称 数量) ...)`；按属性分组 `((名称 规格... 数量) ...)` |
| `at-stat:ai-hatch-area` | `(ents factor)` 填充表 / 换算系数（nil=1e-6） | `((图案 面积 数量) ...)` |
| `at-stat:ai-hatch-area-table` | `(ents pt factor)` 填充表 / 表格插入点 / 换算系数 | 表格 ename |
| `at-stat:ai-excel2table` | `(file pt sheet col-widths row-height text-height layer)` Excel/CSV 文件 / 插入点(左上角) / 工作表名（nil=第一张）/ 列宽表（nil=自动）/ 行高（nil=2×字高）/ 字高（nil=`@::scale 3.5`）/ 图层（nil=当前） | 表格图元 ename 表（线+文字）；失败 nil |
| `at-stat:ai-rows2table` | `(rows headers title pt)` 行 alist 表 / 表头 / 标题 / 插入点 | 表格 ename；失败 nil |
| `at-stat:ai-clipboard2table` | `(pt opts)` 插入点 / 选项 alist（header/text-height/row-height/layer/col-widths） | 表格图元 ename 表；剪贴板无数据失败 nil |
| `at-stat:ai-field-table` | `(ents pt opts)` 选择集或图元列表 / 插入点 / 选项 alist（title/area-factor/len-factor/area-prec/len-prec） | 字段联动统计表 ename；失败 nil |

示例：

```lisp
(at-stat:ai-block-list (ssget "x" '((0 . "INSERT"))) 10 "d:/blk.csv")
(at-stat:ai-by-layer-area nil 0.0001 nil)
(at-stat:ai-point-area (list (getvar "viewctr")) 0.0001 "STAT")
(at-stat:ai-excel2table "d:/t.xlsx" '(100 50) nil nil nil nil "TABLE")
```

## 闭合多段线批量面积+周长标注（area.lsp，2026-12-25）

菜单「统计表格 → 面积周长标注」调用 `at-stat:area-perimeter`；AI 入口为
`at-stat:ai-area-perimeter (ents opts)`，只处理闭合 `LWPOLYLINE`/`POLYLINE`，
其他图元/未闭合多段线跳过不报错，返回按输入顺序的
`((实体 面积值 周长值 文字图元) ...)`；无有效输入返回 nil。

`opts` 为 alist（符号键/字符串键均可，可 nil）：

| 键 | 默认 | 说明 |
|---|---|---|
| `area-factor` | `0.0001` | 面积换算系数（mm²→m²） |
| `len-factor` | `1.0` | 长度换算系数 |
| `layer-suffix` | `"-AREA"` | 文字图层后缀（源层+后缀）；空串/nil 不追加，沿用源层 |
| `text-height` | `nil` | 显式字高；nil 时 `max(scaled 2.5, min(scaled 6.0, short_side/12))` |
| `area-prec` / `len-prec` | `4` / `3` | 面积/周长小数位 |
| `area-unit` / `len-unit` | `"m²"` / `"m"` | 单位后缀 |
| `position-mode` | `"auto"` | `auto` 自动保证锚点在轮廓内（形心→包围盒中心→最长边内偏→象限采样）；`centroid` 用原形心 |

- 文字用 `entity:make-mtext` 生成两行 `面积=<值><单位>\P周长=<值><单位>`，居中对齐
  （组码 71=5）；目标层不存在时自动创建（`layer:make`/entmake），建层失败回退当前层并提示。
- `at-stat:fmt` 已修复 DIMZIN=8 时 `rtos` 吞尾零问题：临时置 DIMZIN=0 后恢复，确保按
  精度固定小数位输出（如 `1.0000` / `0.400`）。
- 交互入口 `at-stat:area-perimeter`：选闭合多段线 → 输入面积/长度系数与图层后缀 →
  `_.UNDO Begin/End` 包住批量标注，打印成功/跳过数量。

```lisp
(at-stat:ai-area-perimeter
  (ssget "_X" '((0 . "LWPOLYLINE")))
  '((area-factor . 0.0001) (len-factor . 0.001) (layer-suffix . "-AREA")
    (area-prec . 4) (len-prec . 3) (area-unit . "m²") (len-unit . "m")))
```

## 使用说明

- **圆心半径统计**：框选所有圆，自动按蛇形路径排序编号，点击放置表格位置
- **多段线点坐标统计**：选择一条多段线，自动编号顶点并生成坐标和间距表格
- **iMini 统计类命令**：选对象 → 输入换算系数/层高/容差 → 点表格插入点；面积类默认 0.0001（mm²→m²）

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-stat
```

或：

```
(@:package-install "at-stat")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-stat.lsp` | 主程序源码（圆统计、多段线统计） |
| `stat-tools.lsp` | 统计工具主文件：菜单注册（统计表格）+ 公共辅助（表格绘制/格式/文件输出） |
| `count.lsp` | 计数统计（块/文字/同形状/长度分层/面积分层）+ AI 入口 |
| `area.lsp` | 面积统计（面积标注/点选标面积/墙面面积/面积分摊/苗木统计）+ AI 入口 |
| `field.lsp` | 字段联动统计表（FIELD 表达式构造/字段表绘制/属性映射）+ AI 入口 |
| `misc.lsp` | 杂项（标注线段长度/文字输出 Excel/文字计算）+ AI 入口 |
| `hatch-area.lsp` | 填充面积统计（按图案汇总面积/数量 + 表格）+ AI 入口 |
| `excel-import.lsp` | Excel→CAD 表格导入（读已用区域/合并单元格 + 绘制表格 + CSV 回退）+ AI 入口 |
| `pipeline.lsp` | 数据整理流水线（行表规范化/过滤/分组汇总/合并/排序、剪贴板 TSV→表格）+ 菜单/AI 入口 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.16
- 分类: Common
- 网站: http://atlisp.cn

## AI 调用：查询（inspect.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-stat:ai-dxf` | `ent` | 返回并打印图元 DXF 组码表 |
| `at-stat:ai-entity-info` | `ent` | 类型/图层/颜色/线型/长度/面积/字高 |
| `at-stat:ai-measure` | `p1 p2` | 距离、角度、ΔX、ΔY |
| `at-stat:ai-line-gap` | `e1 e2` | 两条线/曲线的最小间距 |

```lisp
(at-stat:ai-dxf (car (entsel)))
(at-stat:ai-measure '(0 0) '(3000 4000))
(at-stat:ai-line-gap (car (entsel)) (car (entsel)))
```

## Excel 列宽自动换算（excel-import.lsp，2026-11-30）

- `at-stat:excel2table-data3` 返回 `(matrix merges widths)`；`widths` 来自 Excel `UsedRange.Columns.ColumnWidth`。
- `at-stat:ai-excel2table`：`col-widths=nil` 且 Excel 有列宽时按 `max(2×字高, 0.7×字高×列宽)` 换算；
  手输 `col-widths` 完全覆盖；CSV 无列宽信息，仍走旧“文字长度”算法。
- 配置 `@stat:excel-use-colwidth`（默认 T），置 nil 可回到旧算法。
- 旧 `at-stat:excel2table-data` 仍返回 `(matrix merges)`，不影响现有调用。

## 数据整理流水线（pipeline.lsp，2026-12-19）

菜单 `数据流水线`：`剪贴板转表格`、`示例分组统计`。

行数据统一约定为**字符串键 alist**：`(("名称" . "A") ("数量" . "2"))`。
函数均为无交互纯函数（剪贴板读取除外），失败返回 nil 并 `princ`。

| 函数 | 说明 |
|---|---|
| `at-stat:normalize-rows` | 按 `(("标准字段" "别名1" ...) ...)` 规范化行（键名大小写不敏感，未命中空串，保留未映射字段） |
| `at-stat:rows->table` / `at-stat:table->rows` | alist 行表 ↔ 二维表（首行表头）互转 |
| `at-stat:get-field` / `at-stat:set-field` | 行字段读取 / 函数式设置 |
| `at-stat:filter-rows` / `at-stat:exclude-rows` | 规则过滤 / 反向排除；规则 `((字段 运算符 值) ...)`，运算符 `= != > >= < <= contains startswith empty notempty in` |
| `at-stat:group-sum` | 分组汇总；规格支持 `count`、`sum:字段`、`min:`、`max:`、`first:`、`unique:字段`、`join:字段:分隔符`；按分组键首次出现顺序 |
| `at-stat:merge-rows` | 按键合并重复行，`sum-fields` 求和，其余取首行 |
| `at-stat:run-pipeline` | 阶段流水线 `normalize/filter/exclude/group/merge/sort`（阶段为字符串键 alist，键 `"op"`） |
| `at-stat:rows-to-cad-table` / `at-stat:ai-rows2table` | 行表 → 二维表 → 调用 `at-stat:make-table` 绘制，返回表格 ename |
| `at-stat:clipboard-rows` | 读取剪贴板（lazy `clipboard:*`）按换行/Tab 解析成二维表，去空行 |
| `at-stat:clipboard2table` / `at-stat:ai-clipboard2table` | 剪贴板 → CAD 表格（复用 `at-stat:excel-draw`）；提示表头/空数据/列数不一致；不弹模态框 |
| `at-stat:field-map-load` | 读取 LISP 字段映射文件或内置默认别名表（配置 `@stat:field-map-default`） |

```lisp
(setq rows (at-stat:clipboard-rows))
(setq res (at-stat:run-pipeline
           (at-stat:normalize-rows rows (at-stat:field-map-load nil))
           (list (list (cons "op" "filter")
                       (cons "rules" '(("数量" ">" "0"))))
                 (list (cons "op" "group")
                       (cons "key-field" "名称")
                       (cons "agg-spec" '(("合计" . "sum:数量")))))))
(at-stat:ai-rows2table res '("名称" "合计") "汇总" '(0 0 0))
(at-stat:ai-clipboard2table '(0 0) '(("layer" . "TABLE")))
```

## 字段联动统计表（field.lsp，2026-12-28）

统计表列「编号 / 类型 / 图层 / 面积 / 长度」；图层、面积、长度单元格通过
FIELD 表达式引用源对象（`Object(%<\_ObjId ...>)`），修改源图元后执行
`UPDATEFIELD`/`REGEN` 即可自动刷新，无需重新统计。

| 函数 | 说明 |
|---|---|
| `at-stat:field-build` | 纯函数：由 ObjectID + 属性名 + 格式码拼接 FIELD 表达式 |
| `at-stat:field-fmt` | 纯函数：构造 `%lu2%pr<prec>%ct8[<factor>]` 格式码 |
| `at-stat:field-objid` | 取图元 ObjectID 字符串（64 位优先 `GetObjectIdString`，回退 `vla-get-ObjectID`） |
| `at-stat:field-kind-normalize` / `field-prop-name` | 字段类别归一化（支持中文别名）/ 按图元类型选属性名 |
| `at-stat:field-expr` | 生成引用图元指定属性（area/length/layer/text/name/radius/custom）的 FIELD 表达式 |
| `at-stat:field-table-data` | 生成展示矩阵 + 字段单元格表（提前算好静态数值用于列宽/回退） |
| `at-stat:field-table-draw` | 用 `at-stat:make-table` 绘表后用 `vla-SetText` 写入 FIELD 表达式并刷新 |
| `at-stat:ai-field-table` | AI 入口：`(ents pt opts)` → 表格 ename；无交互 |
| `at-stat:field-table` | 交互命令（菜单「统计表格 → 字段联动统计表」） |

```lisp
(at-stat:ai-field-table
  (at-stat:all-closed-ents) '(0 0 0)
  '((title . "房间面积表") (area-factor . 0.0001) (area-prec . 2)))
(at-stat:field-expr (car (entsel)) "area" '((area-prec . 2)))
```

## 苗木统计规格分组（area.lsp，2026-12-28）

在原有按块名计数基础上，支持按块属性（默认 `规格` / `胸径`，也可自定义标签或自动收集全部属性）分组统计。

| 函数 | 说明 |
|---|---|
| `at-stat:mmtj-attrs` | 读取 INSERT 属性 alist `((标签 . 值) ...)`（沿 `entnext` 遍历 ATTRIB，无属性返回 nil） |
| `at-stat:mmtj-tags-normalize` | 归一化标签参数：nil / 单标签字符串 / 标签列表 / `'all` 或 `t` |
| `at-stat:mmtj-attr-val` | 按标签取属性值（大小写不敏感、去空白，缺失返回 `""`） |
| `at-stat:mmtj-group` | 纯函数：行数据 `((块名 属性alist) ...)` 按块名+所选属性值分组计数 |
| `at-stat:mmtj-area-row` | 面积追加行按实际列数补齐（首列“指定面积”、中间空串、末列面积） |
| `at-stat:mmtj-data` | `(names tags)`；`tags=nil` 保持旧输出 `((名称 数量) ...)`（数量降序）；指定标签输出 `((名称 规格... 数量) ...)`（按块名+属性值字典序） |
| `at-stat:ai-mmtj` | `(blk-names area-ent opts)`；`opts` 键 `attrs` 指定分组属性，旧两参数调用行为不变 |

```lisp
(at-stat:mmtj-data nil '("规格" "胸径"))
;; => (("香樟" "Φ10" "10" 1) ("香樟" "Φ15" "15" 2) ...)
(at-stat:ai-mmtj nil nil '((attrs . ("规格" "胸径"))))
(at-stat:ai-mmtj nil nil '((attrs . all)))   ;; 自动收集块上全部属性标签
```

交互 `at-stat:mmtj` 在统计范围选择后新增提示 `按块属性分组 [不分组(N)/规格+胸径(S)/自定义(C)]<N>`；
表头随属性列动态生成（名称 + 属性标签 + 数量）。

## 三角网数据交换（stat-extra.lsp，2026-12-08）

参数化**简化版**，**未 CAD 实测**；菜单「统计2」。

CSV 两段格式（面索引从 1 开始）：

```
点号,X,Y,Z
1,0.000,0.000,0.000
2,10.000,0.000,0.000
...
面,i1,i2,i3
1,1,2,3
...
```

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 统计2 → 三角网导出CSV | `(at-stat:export-tri)` | `at-stat:ai-export-tri pts faces file` | 点表 + 面索引表写 CSV，返回文件路径 |
| 统计2 → 三角网导入CSV | `(at-stat:import-tri)` | `at-stat:ai-import-tri file` | 读同格式 CSV，返回 `(点表 . 面表)`；交互版重建 3DFACE |

```lisp
(at-stat:ai-export-tri '((0 0 0) (10 0 0) (0 10 0)) '((1 2 3)) "d:/tri.csv")
(at-stat:ai-import-tri "d:/tri.csv")   ;; => (((0.0 0.0 0.0) ...) . ((1 2 3)))
```

限制：坐标为文本原样（3 位小数）导出，不做单位/精度换算；导入要求两段表都存在，
缺任一段返回 nil；交互导出从选中的 3DFACE 去重提取点表（容差 1e-6）。

## 面积分摊多方案（area.lsp，2026-12-28）

标准层面积分摊表支持三种分摊方式，分摊面积 = 原面积 + 分摊面积合计 × (本区域基数 / 基数合计)：

| 方式 | `mode` | 基数 | 说明 |
|---|---|---|---|
| 按面积比 | `"area"`（默认） | 各区域面积 | 与旧版 `area-analyze-data` 行为一致 |
| 按户数比 | `"households"` | `weights` 中各区域户数 | 缺省户数按 1 |
| 自定义系数 | `"custom"` | `weights` 中各区域系数 | 缺省系数按 1；基数合计为 0 返回 nil |

`mode` 也接受中文别名（`面积比`/`户数比`/`自定义系数`）。交互命令
`at-stat:area-analyze` 选点与分摊面积后询问分摊方式；AI 入口
`at-stat:ai-area-allocate (zones shared-area opts)` 示例：

```lisp
(at-stat:ai-area-allocate '((5000 4000) (9000 6000)) 20.0
                          '((mode . "households") (weights . (2 3))))
(at-stat:ai-area-allocate '((5000 4000) (9000 6000)) 20.0
                          '((mode . "custom") (weights . (1.0 2.5))))
```
