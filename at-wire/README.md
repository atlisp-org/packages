# at-wire — @线束工具

线束图纸识别、属性校验、网络建图与路径查询、物料统计、护套参数化建模、BOM 规则引擎、线号/短路点分析（0.2.0）。

设计参考线束图纸常用块名/属性约定（只借鉴设计，全部代码与资源独立实现）。

## 标准块名识别

按块名前缀/通配识别对象类型（默认规则，可用 `@wire:block-rules` 覆盖）：

| 类型 | 默认模式 |
|------|----------|
| 分支点 | `分支点*` |
| 短路点 | `短路点*` |
| 节点长度 | `节点长度*`、`长度节点*` |
| 虚拟连接器 | `虚拟连接器*` |
| 连接器 | `连接器*` |
| 护套 | `护套*` |
| 电线 | `电线*`、`导线*`、`线缆*` |
| 附件 | `附件*` |
| 管 | `管`、`管*` |
| 定位点 | `定位点*` |
| 物料 | `物料*` |
| 图框 | `图框*`、`*图框*` |

未命中的块返回 `"其他"`。

## 属性别名（大小写不敏感）

| 规范名 | 别名标签 |
|--------|----------|
| E1 | E1、端点1、起点、端1、START |
| E2 | E2、端点2、终点、端2、END |
| L | L、长度、LENGTH、线长 |
| 位置 | 位置、位置号、位号、POS、POSITION |
| 线号 | 线号、线号1、线号2、WIRE、编号、WIRENO |
| 线径 | 线径、线规、截面、截面积 |
| 规格 | 规格、型号、SPEC、MODEL |
| 名称 | 名称、NAME、品名 |
| 数量 | 数量、用量、QTY |
| 颜色 | 颜色、COLOR |
| 选项 | 选项、OPTION |
| 编码 | 编码、代码、CODE、料号 |
| 供应商 | 供应商、厂商、VENDOR |
| 端子 | 端子、TERMINAL、针脚 |
| 防水栓 | 防水栓、防水塞、SEAL |
| 孔位 | 孔位、孔数、孔号、HOLE、PIN |

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 线束工具 > 校验线束属性 | `(at-wire:check)` | 交互：选择块 → 属性校验，问题图元高亮并定位首个问题 |
| 线束工具 > 查最短路径 | `(at-wire:path)` | 交互：选择块 → 输入起终点/必经点 → 高亮路径并标注 |
| 线束工具 > 长度汇总 | `(at-wire:length-summary-show)` | 交互：节点长度/线长汇总 |
| 线束工具 > 物料分组 | `(at-wire:bom)` | 交互：按编码分组统计 |
| 线束工具 > 生成物料表 | `(at-wire:bom-show)` | 交互：选块 + 插入点 → 绘制表格 |
| 线束工具 > 导出物料表 CSV | `(at-wire:bom-csv-show)` | 交互：选块 + CSV 路径 → 按模板导出 |
| 线束工具 > 生成矩形护套 | `(at-wire:housing)` | 交互：点选左下角、排数/每行孔数/孔径/孔高 → 生成护套 |
| 线束工具 > BOM 规则统计 | `(at-wire:bom-rules-show)` | 交互：选块 → 按 BOM 规则引擎汇总并打印 |
| 线束工具 > 计算电线长度 | `(at-wire:wire-lengths-show)` | 交互：选块 → 计算电线长度并打印合计 |
| 线束工具 > 匹配补全适配属性 | `(at-wire:adapter-autofill-show)` | 交互：选连接器块 → 按目录补全已有适配属性 |
| 线束工具 > 线号分析 | `(at-wire:wire-number-show)` | 交互：选块 → 线号配对/重复/缺失/拆分分析 |
| 线束工具 > 短路点分析 | `(at-wire:short-point-show)` | 交互：选块 → 短路点行表与问题检查 |

## AI 调用

无交互入口（agent 通过 MCP `eval_lisp` 调用；不弹模态框，结果用 `princ` 输出）：

| 函数 | 参数 | 返回 | 说明 |
|------|------|------|------|
| `at-wire:ai-validate` | `sel` | 可读汇总字符串 | 属性校验（必填/空值/非法字符/重复位置号/重复孔位/电线位置号引用） |
| `at-wire:ai-path` | `ents start end waypoints` | `(路径 长度)` 或 nil | 最短路径 / 顺序经过必经点 |
| `at-wire:ai-validate-lengths` | `ents` | alist | 检查 `L` 合法性 + 节点长度/线长汇总 |
| `at-wire:ai-bom` | `ents key-field` | `((值 . 计数) ...)` | 物料按字段（默认编码）分组计数 |
| `at-wire:ai-bom-table` | `ents pt key-field` | ename 或 nil | 绘制物料统计表（lazy require at-stat/table） |
| `at-wire:ai-catalog-match` | `code catalog` | 行 alist 或 nil | 从目录 CSV/行表按编码/型号查找 |
| `at-wire:ai-autofill` | `ent catalog` | 修改/新增属性数（整数） | 按目录行补全块上为空或缺失的属性（缺失时新增 ATTRIB） |
| `at-wire:ai-housing-spec` | `rows holes-per-row` | alist | 校验护套排数/每行孔数并返回孔位行列坐标（纯逻辑） |
| `at-wire:ai-housing-generate` | `pt rows holes-per-row hole-w hole-h opts` | ename 列表或 nil | 生成矩形护套（外轮廓 + 圆/方孔 + 标注，无交互） |
| `at-wire:ai-housing-block` | `pt rows holes-per-row hole-w hole-h opts` | ename 列表或 nil | 创建护套块定义并插入到 pt |
| `at-wire:ai-bom-rules` | `rules` | 规则列表 | 返回 BOM 规则表（列表原样返回；字符串按规则描述/CSV 文件解析；nil 取 `at-wire:bom-rules`） |
| `at-wire:ai-bom-rules-parse` | `spec` | 规则列表或 nil | 解析 BOM 规则描述（CSV/字符串/规则 CSV 文件路径）为完整规则 |
| `at-wire:ai-bom-pipeline` | `ents rules` | 行 alist 列表或 nil | 图元行 → 规则过滤/补全 → 分组汇总 BOM 行（编码/名称/规格/型号/数量/单位/供应商/线长） |
| `at-wire:ai-bom-pipeline-table` | `ents rules pt` | ename 或 nil | 执行 BOM 规则引擎并按默认物料表模板落表（lazy require at-stat/table） |
| `at-wire:ai-bom-template-table` | `ents rules pt template` | ename 或 nil | 按物料表模板渲染 BOM 规则统计表 |
| `at-wire:ai-bom-template-csv` | `ents rules file template` | 文件路径或 nil | 按物料表模板导出 BOM CSV（UTF-8 无 BOM，首行表头） |
| `at-wire:ai-bom-export-csv` | `rows file template` | 文件路径或 nil | 物料行 alist 直接按模板导出 CSV |
| `at-wire:ai-wire-lengths` | `ents opts` | alist 或 nil | 计算每根电线的原始/余量/总长/裁线/绞后长度及合计 |
| `at-wire:ai-adapter-match` | `connector-ent catalog` | 行 alist 或 nil | 按连接器块编码/型号/规格/名称匹配目录行 |
| `at-wire:ai-autofill-adapters` | `connector-ent catalog` | alist 或 nil | 按目录补全块上已有且为空的适配属性（端子/防水栓/附件/卡扣/孔径/外径线径/供应商等） |
| `at-wire:ai-wire-number-analysis` | `ents opts` | alist 或 nil | 线号配对/重复/缺失/拆分/短路/绞线/屏蔽分析 |
| `at-wire:ai-wire-number-table` | `ents pt opts` | ename 或 nil | 线号分析结果落表 |
| `at-wire:ai-short-point-analysis` | `ents opts` | alist 或 nil | 短路点行表（序号/线号/线径/对应端子/剥皮/备注）及问题检查 |
| `at-wire:ai-short-point-table` | `ents pt` | ename 或 nil | 短路点分析结果落表 |
| `at-wire:ai-mark-path` | `ents path total-len opts` | alist 或 nil | 高亮路径相关图元并生成路径线/节点边标签/总长标注（无交互） |
| `at-wire:ai-highlight-path` | `ents start end waypoints opts` | alist 或 nil | 求路径后直接高亮/标注 |
| `at-wire:ai-locate-issue` | `issue opts` | alist 或 nil | 定位单个问题/图元（高亮 + 缩放，handle 回退） |
| `at-wire:ai-locate-issues` | `issues opts` | alist | 定位问题列表：高亮全部并缩放首个 |
| `at-wire:ai-validate-locate` | `sel opts` | alist | 校验并定位问题图元（结果追加 located/locate） |
| `at-wire:ai-highlight-entity` / `at-wire:ai-highlight-entities` | `ent` / `ents` | ename / 列表或 nil | 无交互高亮图元 |

`sel` / `ents` 参数可为：选择集 / ename / ename 列表 / `nil`（`nil` 扫全图 INSERT）。
需要限定扫描范围时配置 `@wire:scan-filter`（`at-wire:scan` 自动遵循），
或调用 `at-wire:scan-filtered` 传入白名单（`nil` 取配置、空串 `""` 表示显式不过滤），例如：

```lisp
(at-wire:scan-filtered nil "layer=线束*,WIRE-?;block=连接器*,节点长度*")
```

编写白名单的脚本可先用 `(at-wire:scan-filter-parse spec)` 解析，再用
`(at-wire:scan-filter-match-p layer block filter)` 离线判断图层/块名是否命中。
`at-wire:scan-info` 以及各 AI/交互入口在扫描全图时同样遵循该白名单。

```lisp
;; 校验全图线束块
(at-wire:ai-validate nil)

;; 求从头到尾的路径（A1 经 B2 到 C1）
(at-wire:ai-path nil "A1" "C1" '("B2"))

;; 长度汇总
(at-wire:ai-validate-lengths nil)

;; 物料按编码分组
(at-wire:ai-bom nil "编码")

;; 生成物料表
(at-wire:ai-bom-table nil '(0 0 0) "编码")

;; 目录补全（目录 CSV 需配置 @wire:catalog-file）
(at-wire:ai-autofill (car (entsel)) nil)

;; 护套参数化：规格校验 / 直接生成图元 / 建块插入
(at-wire:ai-housing-spec 2 '(2 3 2))
(at-wire:ai-housing-generate '(0 0 0) 2 3 6.0 0.0
                             '(("layer" . "HARNESS") ("color" . 2)
                               ("lock-pos" . "top") ("shape" . "circle")))
(at-wire:ai-housing-block '(0 0 0) 1 2 6.0 nil '(("block-name" . "护套A")))

;; BOM 规则引擎（默认规则：排除虚拟连接器 + 端子/防水栓附件）
(at-wire:ai-bom-pipeline nil nil)
(at-wire:ai-bom-pipeline-table nil nil '(0 0 0))
(at-wire:ai-bom-pipeline
 nil '((("rule" . "exclude-ids") ("ids" . "W-01"))
       (("rule" . "exclude-virtual-connector"))
       (("rule" . "add-supplier") ("map" . (("W-02" . "示例厂"))))
       (("rule" . "unit-qty") ("factor" . 2))
       (("rule" . "exclude-parent-code") ("types" . ("电线")))))

;; 电线长度计算
(at-wire:ai-wire-lengths nil nil)

;; 连接器适配匹配 / 适配属性补全
(at-wire:ai-adapter-match (car (entsel)) nil)
(at-wire:ai-autofill-adapters (car (entsel)) nil)

;; 线号分析 / 短路点分析
(at-wire:ai-wire-number-analysis nil nil)
(at-wire:ai-wire-number-table nil '(0 0 0) '(("split-sep" . "/")))
(at-wire:ai-short-point-analysis nil nil)
(at-wire:ai-short-point-table nil '(0 0 0))
```

## 纯逻辑函数

| 函数 | 说明 |
|------|------|
| `at-wire:attribs` | 读取块属性 alist `((标签 . 值) ...)` |
| `at-wire:attrib` | 按标签/别名取属性值（大小写不敏感） |
| `at-wire:type` | 对象类型字符串（标准块名分类或 DXF 类型） |
| `at-wire:entity-info` | 对象信息 alist（`type`/`dxftype`/`handle`/`name`/`layer`/`point`/`attrs`） |
| `at-wire:scan` | 选择集/ename/列表/nil → ename 列表（遵循配置白名单） |
| `at-wire:scan-filtered` | 选择集/ename/列表/nil + 白名单 → ename 列表 |
| `at-wire:scan-filter-parse` | 解析图层/块名白名单描述串或 alist（纯逻辑） |
| `at-wire:scan-filter-match-p` | 判断图层+块名是否命中白名单（纯逻辑） |
| `at-wire:scan-filter` | 读取配置 `@wire:scan-filter` 解析后的白名单 |
| `at-wire:validate` | 结构化校验结果 alist（`ok`/`count`/`checked`/`issues`/`summary`） |
| `at-wire:build-graph` | 构造 networkx 网络图（lazy require networkx） |
| `at-wire:length-summary` | 类型计数 + 节点长度/线长合计 alist |
| `at-wire:rows-from-entities` | 实体 → 标准物料行 alist（类型/编码/名称/规格/数量/供应商/位置/线号/线径/颜色/长度） |
| `at-wire:catalog-load` | 读取目录 CSV |
| `at-wire:set-attrib` | 修改已有属性值（成功 T） |
| `at-wire:add-attrib` | 写入属性：已存在改值，缺失新增 ATTRIB（成功 T） |
| `at-wire:append-attribs` | 批量给块参照追加缺失 ATTRIB，返回 INSERT ename 或 nil |
| `at-wire:autofill-plan` | 纯逻辑：属性 alist + 目录行 → 已有空值改值/缺失新增计划 |
| `at-wire:ai-housing-spec` | 护套规格校验与孔位网格坐标（纯逻辑） |
| `at-wire:housing-geometry` | 护套几何 DXF 列表生成（内部，图元/块共用） |
| `at-wire:bom-rules` | 当前 BOM 规则表（配置或内置默认） |
| `at-wire:bom-rules-parse` | 解析规则描述（规则名列表/内联串/CSV 长表/CSV 宽表）为完整规则（纯逻辑） |
| `at-wire:bom-rules-load` | 读取规则 CSV 文件并解析为完整规则 |
| `at-wire:bom-rules-from-spec` | 规则描述或规则 CSV 文件路径 → 规则列表 |
| `at-wire:apply-bom-rules` | 对行列表应用规则列表（纯逻辑） |
| `at-wire:aggregate-bom-rows` | 按字段分组汇总 BOM 行（纯逻辑） |
| `at-wire:wire-length-row` | 单根电线长度计算（纯逻辑，输入属性 alist） |
| `at-wire:wn-value-tokens` | 线号按分隔符拆分（纯逻辑） |
| `at-wire:wn-analyze-records` | 线号记录分析（纯逻辑） |
| `at-wire:short-point-analyze` | 短路点问题分析（纯逻辑） |
| `at-wire:adapter-code` | 连接器目录匹配编码提取（纯逻辑） |
| `at-wire:endpoints-from-attrs` | 属性 alist → 端点值列表（纯逻辑） |
| `at-wire:block-edges` | 线束块按建图规则 → 归一化边列表（纯逻辑） |
| `at-wire:path-segments` | 路径节点列表 → 相邻段列表（纯逻辑） |
| `at-wire:path-entity-match-p` | 判断图元（类型+属性）是否属于路径（纯逻辑） |
| `at-wire:block-path-label` | 图元命中路径的边标签，如 `A-B`（纯逻辑） |
| `at-wire:bom-template-default` | 默认物料表模板 alist（title/columns/fields/header，纯逻辑） |
| `at-wire:bom-template-parse` | 解析物料表模板描述串/模板 alist 为规范模板（纯逻辑） |
| `at-wire:bom-template` | 取物料表模板：入参优先，其次配置 `@wire:bom-template`，默认模板兜底 |
| `at-wire:bom-rows->table` | 物料行 alist + 模板 → 首行表头二维表（纯逻辑） |
| `at-wire:csv-cell` / `at-wire:csv-save` | CSV 单元格转义 / 二维表写 UTF-8 无 BOM CSV（对齐 at-material） |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `@wire:block-rules` | `""` | 块名规则覆盖，每行 `类型=模式1,模式2`；空=内置默认规则 |
| `@wire:required-rules` | `""` | 必填属性规则覆盖，每行 `类型=字段1,字段2`（分号或换行分隔）；空=内置默认 |
| `@wire:scan-filter` | `""` | 扫描范围白名单：`layer=模式1,模式2` / `block=模式1,模式2`（分号/换行/`|` 分隔，支持 `* ?`；图层与块名同时配置需同时满足；空=不过滤） |
| `@wire:catalog-file` | `""` | 物料目录 CSV 路径（含编码/型号/名称/规格/供应商等列）；空=未配置 |
| `@wire:housing-opts` | `""` | 护套默认选项覆盖，每行 `key=value`（width/height/margin/col-gap/row-gap/layer/color/text-height/shape/lock-pos/hole-direction/block-name） |
| `@wire:housing-layer` | `"0"` | 护套图元默认图层（opts `layer`/`图层` 可覆盖） |
| `@wire:bom-rules` | `""` | BOM 规则覆盖：规则名列表（逗号/分号分隔），或完整规则描述（CSV 长表 `rule,key,value`、CSV 宽表 `rule,选项列...`、内联串 `rule=类型;key=value` 每行/`|` 一条），或规则 CSV 文件路径（`.csv`）；空=内置默认 |
| `@wire:bom-file` | `""` | 物料表 CSV 输出路径；空=导出时需传入 `file` |
| `@wire:bom-template` | `""` | 物料表模板：列逗号分隔（`字段=表头` 可重命名，`title=标题` 设标题）；空=内置默认（编码/名称/规格/型号/数量/单位/供应商/线长） |

内置必填规则：

- `节点长度`：`E1`、`E2`、`L`（且 `L` 必须为正数）
- `短路点`：`E1`、`E2`
- `电线`：`位置`、`线号`

## 校验项说明

`at-wire:validate` 的 `issues` 中每条为字符串键 alist（`code`/`ent`/`handle`/`type`/`msg`）：

| code | 说明 |
|------|------|
| `missing` | 缺少必填属性 |
| `empty` | 必填属性值为空 |
| `illegal` | 属性值含非法控制字符（换行/回车/制表符） |
| `bad-length` | 节点长度 `L` 不是正数 |
| `duplicate-pos` | 位置号重复（连接器/虚拟连接器/护套/节点长度） |
| `duplicate-hole` | 同一位置号下孔位重复（连接器/虚拟连接器） |
| `wire-pos-ref` | 电线位置号未在节点长度/连接器类块属性值中出现 |

校验定位：`at-wire:ai-locate-issue(s)` 可按问题项 `ent`（失效时用 `handle` 回退）高亮并缩放视图；
`at-wire:check` 交互校验发现问题时会自动高亮全部问题图元并定位首个问题。
`at-wire:ai-validate-locate` 一次完成校验 + 定位，返回结果在 validate 基础上追加 `located`/`locate`。

## 图形交互增强

- 路径高亮/标注：`at-wire:ai-mark-path (ents path total-len opts)` 匹配路径涉及图元并高亮，
  同时生成路径线（LWPOLYLINE）、各图元边标签（如 `A-B`）、首点路径汇总文本（含长度）。
  `opts` 可选 `layer`（默认 `HARNESS-PATH`）、`color`（默认 2）、`text-height`（默认 2.5）、
  `annotate`/`highlight`/`polyline`（默认 T）。
- `at-wire:ai-highlight-path (ents start end waypoints opts)`：求路径 + 高亮/标注一步完成。
- 交互 `at-wire:path` 求到路径后自动执行高亮/标注，返回契约不变（`(路径 长度)`）。
- 校验结果定位到图元：`at-wire:ai-locate-issue` / `at-wire:ai-locate-issues` /
  `at-wire:ai-validate-locate`，见上。

## 网络建图规则

`at-wire:build-graph`：

- `节点长度`：`E1`-`E2` 边，权重 = `L`（解析为实数，非法按 0.0）。
- `短路点`：`E1`-`E2` 0 权边。
- `分支点`：`E1` 分别连 `E2`、`E3`…（0 权）。
- `连接器` / `虚拟连接器`：有 `位置` 时建立 `位置` 节点并连到各端点 `E1`…（0 权）；无位置时首端点连其余端点（0 权）。
- 其余类型不参与建图；无任何节点/边返回 nil。
- 依赖 `networkx` 包：`(if (null networkx:graph-build) (require 'networkx:*))` lazy 加载。

## 护套参数化建模（wire-housing.lsp）

- `at-wire:ai-housing-spec (rows holes-per-row)` 校验排数/每行孔数并返回孔位网格：
  - `holes-per-row` 可为整数或列表（混合型，如 `'(2 3 2)`；长度需等于排数或为 1 表示每排相同）。
  - 返回 `(("ok" . T/nil) ("error" . "") ("rows" . n) ("holes" . 总孔数) ("per-row" . (...)) ("positions" . (孔位 alist...)))`。
  - 孔位 alist 含 `"row"`（1-based 排）、`"col"`（1-based 列）、`"index"`（序号）、`"label"`（如 `"R1C1"`）。
- `at-wire:ai-housing-generate (pt rows holes-per-row hole-w hole-h opts)`：
  - 在 `pt`（左下角点）直接生成矩形护套图元：外轮廓 LWPOLYLINE、按排/孔位生成圆孔（`hole-h` 为 0/nil 或等于 `hole-w`）或方孔（`hole-h > 0` 且与 `hole-w` 不同，或 `opts "shape" . "rect"`）、孔位编号、排号、排数/孔总数标注、锁紧标记。
  - `opts` 可选字符串键 alist：`width/height`（外形尺寸，不足按所需尺寸）、`margin` 边距、`col-gap` 列间距、`row-gap` 排间距、`shape`（circle/rect）、`layer`/`图层`、`color`/`颜色`、`text-height`/`字高`、`lock-pos`/`锁紧位置`（top/bottom/left/right/none）、`hole-direction`/`孔位方向`（lr/rl/tb/bt，影响编号）、`block-name`/`块名`。
  - 返回创建图元的 ename 列表；`opts` 含 `block-name`/`块名` 时自动走块模式；失败返回 nil 并 princ 原因。
- `at-wire:ai-housing-block (pt rows holes-per-row hole-w hole-h opts)`：创建块定义（重名自动追加 `_2`/`_3`）并插入到 `pt`，返回 INSERT ename 列表。
- 交互入口 `at-wire:housing`（菜单「生成矩形护套」）：getpoint/getint/getstring/getreal 后调用生成入口。

## 线束 BOM 规则引擎（wire-rules.lsp）

规则为字符串键 alist 列表，默认规则由 `at-wire:bom-rules` 提供（配置 `@wire:bom-rules` 可覆盖）：

```lisp
(("rule" . "exclude-virtual-connector"))
(("rule" . "exclude-terminal-seal-accessory"))
```

每条规则支持 `"types"` 类型过滤、`where-field`/`where-equals`/`where-in`/`where-contains`/`where-nonempty`
条件过滤、`"field-map"`（逻辑名 → 实际行字段）或 `"<逻辑名>-field"`（如 `"code-field"`）字段映射。

### 规则配置化（CSV / 字符串描述完整规则）

配置 `@wire:bom-rules` 或调用 `at-wire:bom-rules-parse` / `at-wire:ai-bom-rules` 支持以下写法：

```text
; 1) 规则名列表（兼容旧配置）
exclude-virtual-connector,exclude-terminal-seal-accessory

; 2) 内联串：每条规则 rule=类型;key=value，换行或 | 分隔；可省略 rule= 直接写 类型;key=value
rule=exclude-ids;ids=C1,W2;fields=编码,名称|unit-qty;factor=3
exclude-ids;ids=C1

; 3) CSV 长表：首行 rule,key,value（第二列表头可为 key/option/param/选项/参数/键），同规则名连续行合并
rule,key,value
exclude-ids,ids,C1;W2
exclude-ids,fields,编码;名称
unit-qty,factor,3

; 4) CSV 宽表：首行 rule,选项列名...
rule,types,ids,fields
unit-qty,电线,,
exclude-ids,,W1;W2,编码
```

- 列表型选项（`ids`/`fields`/`types`/`keywords`/`parent-codes`/`assemblies`/`assembly-types`/
  `where-equals`/`where-in`/`group-by`）用 `,;、|` 分隔；`map`/`field-map` 用 `键:值;键:值` 或 `键=值;键=值`；
  布尔选项接受 `是/否/true/false/1/0`。
- 配置值以 `.csv` 结尾且非内联描述时按规则 CSV 文件读取（`at-wire:bom-rules-load`），失败回退内置默认。

| rule | 说明 / 主要选项 |
|------|-----------------|
| `exclude-parent-code` | 按父编码/编码关系排除物料（默认 `types` = `("电线")`）；`parent-field` 默认 `父编码`、`code-field` 默认 `编码`、`parent-codes` 显式列表、`mode` = `child`（默认）/`parent` |
| `exclude-virtual-connector` | 虚拟连接器位置也是级联时排除；`position-field` 默认 `位置`、`cascade-field` 默认 `级联`、`types` 默认 `("虚拟连接器")` |
| `exclude-small-assembly` | 统计小总成时排除小总成下物料；`assembly-field` 默认 `小总成`、`assembly-types` 默认 `("小总成" "总成")`、`assemblies`、`parent-field`、`keep-children`、`via-parent` |
| `exclude-ids` | 排除指定 ID（匹配行序号/handle/编码/名称/位置/线号）；`ids`/`id`、`fields` |
| `exclude-terminal-seal-accessory` | 排除端子/防水栓附件；`types`、`keywords`、`fields` |
| `add-supplier` | 按编码从目录/映射补供应商/供方编码/ERP 编码（只改行数据，不写图元）；`catalog`、`map`（`code -> 供应商` 或 `code -> 行 alist` 或目录行表）、`fields`、`overwrite` |
| `unit-qty` / `unit-usage` | 按单位数量/单件用量换算数量；`field` 默认 `数量`、`source-field`、`factor`/`value`/`usage`、`mode` = `multiply`（默认）/`set`/`add`、`round` 默认 3 |
| `set-field` | 按条件设置字段；`field`、`value` 或 `source-field` |
| `rename-field` | 重命名字段；`from`/`old-field`、`to`/`new-field` |
| `filter` | 按字段过滤行；`field`、`contains`/`equals`/`in`、`mode` = `keep`（默认）/`exclude` |
| `group-by` | 指定汇总分组字段；`fields`（或在任意规则上用 `"group-by"` 选项）；默认 `("编码" "规格" "型号" "单位")` |

- `at-wire:ai-bom-pipeline (ents rules)`：`ents` 图元行 → 规则链过滤/归一化/补全 → 按分组字段汇总，输出标准 BOM 行
  （`编码/名称/规格/型号/数量/单位/供应商/线长` 等，数量与线长求和）；无数据返回 nil 并 princ。
- `at-wire:ai-bom-pipeline-table (ents rules pt)`：执行 pipeline 并按默认物料表模板调用 `at-wire:table-make`（lazy require at-stat/table）落表。
- 物料表模板与 CSV 导出（对齐 at-stat / at-material 格式）：
  - 模板：`at-wire:bom-template (spec)` 支持 alist（`title`/`columns`/`fields`/`header`）、列列表或描述串
    `"title=采购BOM,编码=料号,名称,数量"`（逗号/换行分隔，`字段=表头` 重命名）；`nil` 取 `@wire:bom-template`，
    默认列 `编码/名称/规格/型号/数量/单位/供应商/线长`、标题「线束BOM统计」。
  - 二维表：`at-wire:bom-rows->table (rows template)` 返回首行表头的二维表（与 at-material:bom-rows 同形）。
  - CSV：`at-wire:csv-save (rows file)` 写 UTF-8 无 BOM CSV（首行表头、逗号分隔、单元格转义对齐
    `at-material:csv-save`）；`at-wire:ai-bom-template-csv (ents rules file template)` 一步完成
    pipeline → 模板 → CSV，`file` 为空时取 `@wire:bom-file`；`at-wire:ai-bom-export-csv (rows file template)`
    可直接导出已有物料行。
- `at-wire:ai-wire-lengths (ents opts)`：
  - 读取电线属性：`L/长度`、`左端余量/左余量`、`右端余量/右余量`、`比例余量/比例`、`允许`、`裁线模式`、`线号` 等（大小写/中英文兼容）。
  - 总长 = `原始长度 + 左余量 + 右余量 + 比例余量`（比例默认按百分比：`原始长度 × 比例 / 100`，`opts "ratio-mode"` 可为 `multiplier`/`absolute`）。
  - `允许` 为否定值时左右/比例余量按 0；`裁线模式` 为否定值（如 `不裁线`）时裁线长度为 0；绞后长度 = 总长 × 绞合系数（`opts "twist-factor"` 或属性 `绞合系数/TWIST-FACTOR`，默认 1.0）。
  - `opts` 可覆盖字段名：`length-field`/`left-field`/`right-field`/`ratio-field`/`allow-field`/`cut-mode-field`/`twist-field`/`wire-field`；数值覆盖：`left-margin`/`right-margin`/`ratio`；`types` 默认为 `("电线")`。
  - 返回 alist：`ok/count/total-length/total-cut/total-twisted/rows/totals`（`rows` 数值为实数；`totals` 含 `count/total-length/total-cut/total-twisted/total-base`）。
- `at-wire:ai-adapter-match (connector-ent catalog)`：按连接器块 `编码/型号/规格/名称` 匹配目录行（目录可为行表/CSV 路径/nil 读 `@wire:catalog-file`）。
- `at-wire:ai-autofill (ent catalog)`：匹配目录行后补全块属性，**已有为空**的属性改值、**缺失**的属性新增 ATTRIB（不修改块定义；ActiveX 不可用时重建块参照，旧 ename 失效）
- `at-wire:ai-autofill-adapters (connector-ent catalog)`：匹配目录行后补全块上**已有且为空**的适配属性
  （端子/防水栓/附件/卡扣/适配孔径/最小最大外径线径/供应商/供方编码/ERP编码 等；支持多值字段如 `端子` 的 `端子1/端子2` 编号属性）；
  返回 `(("ok" . T) ("count" . 修改数) ("row" . 匹配行) ("changes" . (变更...)))`，无匹配返回 nil。

## 线号与短路点分析（wire-number.lsp）

- `at-wire:ai-wire-number-analysis (ents opts)`：
  - 读取电线/连接器/虚拟连接器/短路点属性中的线号（`左端线号/左线号/线号1/LINE1`、`右端线号/右线号/线号2/LINE2`、`线号/WIRE/WIRENO` 等）。
  - 线号含 `/`（可用 `opts "split-sep"`/`"separator"` 覆盖）时按两个线号拆分为左右配对并记入 `splits`。
  - 返回 alist：`ok/pairs/duplicates/missing/splits/short/twisted/shielded/items/counts`；
    - `pairs`：左右端配对 alist（left/right/pair/type/handle）
    - `duplicates`：重复线号（wire/count，按对象去重计次）
    - `missing`：缺少线号的对象（handle/type/msg）
    - `splits`：拆分记录（handle/type/raw/left/right/numbers）
    - `short` / `twisted` / `shielded`：短路线号/绞线号/屏蔽线号列表
    - `items`：每个线号统计（线号/次数/重复/短路/绞线/屏蔽）
    - `counts`：records/pairs/numbers/duplicates/missing/splits/short/twisted/shielded
  - `opts "types"` 默认 `("电线" "连接器" "虚拟连接器" "短路点")`。
- `at-wire:ai-wire-number-table (ents pt opts)`：线号分析落表（表头 线号/出现次数/重复/短路/绞线/屏蔽）。
- `at-wire:ai-short-point-analysis (ents opts)`：
  - 读取短路点块属性：`序号`、`线号`、`线径`、`对应端子/端子`、`剥皮/剥皮长度/剥线`、`备注`，返回 alist：
    `ok/count/rows/problems/problem-count`；行 alist 含 `序号/线号/线径/对应端子/剥皮/备注`（及 handle/ent/type）。
  - 问题类型：`missing-wire`（缺线号）、`missing-terminal`（缺对应端子）、`missing-diameter`（缺线径）、
    `diameter-mismatch`（与电线线径不匹配）、`duplicate-sn`（序号重复）。
- `at-wire:ai-short-point-table (ents pt)`：短路点行表落表（列 序号/线号/线径/对应端子/剥皮/备注）。

## 自测

纯逻辑自测（不需要 CAD 图元/交互）：

```lisp
(load "at-wire/test.lsp")
(at-wire:test-run)   ; => T 全部通过
```

## 源文件

| 文件 | 说明 |
|------|------|
| `wire.lsp` | 块名识别、属性别名/读取、扫描、校验、建图、路径、长度汇总、菜单 |
| `wire-bom.lsp` | 物料行、分组汇总、表格绘制、目录 CSV、自动补全 |
| `wire-housing.lsp` | 护套参数化建模（规格校验、几何 DXF、图元/块生成、交互入口） |
| `wire-rules.lsp` | BOM 规则引擎、分组汇总、电线长度计算、适配匹配与补全 |
| `wire-number.lsp` | 线号分析（配对/重复/缺失/拆分/短路/绞线/屏蔽）、短路点分析 |
| `test.lsp` | 纯逻辑自测（不加入包 `:FILES`，按需加载） |

## 依赖

- `base`
- `networkx`（可选，建图/路径时 lazy require）
- `at-stat` / `table`（可选，绘制表格时 lazy require）

## 安装

在 CAD 命令行执行：

```
@I at-wire
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.2.0
- **分类**: 电气
- **开源**: 否
