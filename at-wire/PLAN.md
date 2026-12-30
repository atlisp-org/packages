# at-wire PLAN

> 线束领域包（P1-1，0.2.0 P0 领域闭环版）。设计参考已分析的线束图纸工具（只借鉴设计，不复制代码/资源）。

## 已完成（0.2.0 — P0 领域闭环）

- [x] **护套参数化建模（wire-housing.lsp）**：
  - `at-wire:ai-housing-spec (rows holes-per-row)`：排数/每行孔数（整数或混合列表）校验，
    返回孔位行列坐标/错误原因 alist，总孔数 = 各排孔数之和。
  - `at-wire:ai-housing-generate (pt rows holes-per-row hole-w hole-h opts)`：
    矩形外轮廓 + 圆孔/方孔 + 孔位编号/排号/排数孔数标注 + 锁紧标记；
    opts 支持宽高/边距/间距/图层/颜色/字高/锁紧位置/孔位方向/形状/块名；无 UI 交互。
  - `at-wire:ai-housing-block`：创建块定义（重名自动编号）并插入；`at-wire:housing` 交互入口。
  - 配置 `@wire:housing-opts` / `@wire:housing-layer`；菜单新增「生成矩形护套」。
- [x] **线束 BOM 规则引擎（wire-rules.lsp）**：
  - 规则表 `at-wire:bom-rules` / `at-wire:ai-bom-rules`（配置 `@wire:bom-rules`）。
  - 规则类型：`exclude-parent-code`、`exclude-virtual-connector`、`exclude-small-assembly`、
    `exclude-ids`、`exclude-terminal-seal-accessory`、`add-supplier`、`unit-qty`/`unit-usage`、
    `set-field`、`rename-field`、`filter`、`group-by`；支持 `field-map`/`<逻辑名>-field`、
    `types`、`where-*` 过滤。
  - `at-wire:ai-bom-pipeline (ents rules)` 分组汇总标准 BOM 行
    （编码/名称/规格/型号/数量/单位/供应商/线长）；`at-wire:ai-bom-pipeline-table (ents rules pt)` 落表。
  - `at-wire:ai-wire-lengths (ents opts)`：原始长度/左右余量/比例余量/总长/裁线长度/绞后长度
    及合计（`count/total-length/total-cut/total-twisted/total-base`）。
  - `at-wire:ai-adapter-match` / `at-wire:ai-autofill-adapters`：按编码/型号匹配连接器目录行，
    补全块上已有且为空的适配属性（端子/防水栓/附件/卡扣/适配孔径/外径线径/供应商等，支持子项编号属性）。
  - 菜单新增「BOM 规则统计」「计算电线长度」「匹配补全适配属性」。
- [x] **线号与短路点分析（wire-number.lsp）**：
  - `at-wire:ai-wire-number-analysis (ents opts)`：线号左右端配对、重复、缺失、斜杠拆分、
    短路线号、绞线号、屏蔽线号、items/counts；`at-wire:ai-wire-number-table (ents pt opts)` 落表。
  - `at-wire:ai-short-point-analysis (ents opts)`：短路点行表（序号/线号/线径/对应端子/剥皮/备注）
    与问题列表（缺线号/缺端子/缺线径/线径不匹配/序号重复）；`at-wire:ai-short-point-table (ents pt)` 落表。
  - 菜单新增「线号分析」「短路点分析」。
- [x] `test.lsp` 增补纯逻辑自测（护套规格、规则引擎、线长、线号分析、短路点问题）；
  `pkg.lsp` 版本 0.2.0，`:FILES` 加入三个新文件；`atlisp-lint` 0 error（各文件）。

## 已完成（0.1.0）

- [x] **P1-1 基础线束工具包**：
  - `wire.lsp`：标准块名识别（分支点/短路点/节点长度*/连接器/虚拟连接器/护套/电线*/
    附件*/管/定位点*/物料/图框），规则可配置 `@wire:block-rules`。
  - 属性读取 `at-wire:attribs` / `at-wire:attrib`（大小写不敏感 + 常见别名：
    E1/端点1/起点、E2/端点2/终点、L/长度、位置/位置号、线号/线号1/线号2、线径、
    颜色、选项、编码、供应商、端子、防水栓、孔位/孔数 等）。
  - 对象类型 `at-wire:type`、信息 `at-wire:entity-info`、扫描 `at-wire:scan`
    （选择集/ename/列表/nil 扫全图 INSERT）。
  - 校验 `at-wire:validate` + `at-wire:ai-validate`（必填字段可配置、重复位置号、
    重复孔位、电线位置号引用、非法字符/空值、节点长度正数）。
  - 网络建图 `at-wire:build-graph`（lazy require `networkx`），路径 `at-wire:ai-path`
    / `at-wire:path`（最短 / 顺序经过必经点），长度汇总 `at-wire:length-summary`
    / `at-wire:ai-validate-lengths` / `at-wire:length-summary-show`。
  - `wire-bom.lsp`：`at-wire:rows-from-entities`（标准行 alist）、`at-wire:ai-bom`
    分组计数、`at-wire:ai-bom-table`（lazy require at-stat/table）、目录 CSV
    `at-wire:catalog-load` / `at-wire:ai-catalog-match` / `at-wire:ai-autofill`
    （配置 `@wire:catalog-file`）。
  - 菜单「线束工具」字面量 `(@:add-menus ...)`；`test.lsp` 纯逻辑自测 `at-wire:test-run`。
  - `atlisp-lint` 0 error。

## 待办

- [x] **P1 图形交互增强：路径高亮/标注、校验结果定位到图元**：
  - `at-wire:ai-mark-path` / `at-wire:ai-highlight-path`：按路径匹配涉及图元并高亮，生成路径线、
    图元边标签与路径总长标注（图层/颜色/字高可配，无交互）；交互 `at-wire:path` 求路径后自动调用。
  - `at-wire:ai-locate-issue` / `at-wire:ai-locate-issues` / `at-wire:ai-validate-locate`：
    按问题项 `ent`/`handle` 定位图元并高亮+缩放视图；交互 `at-wire:check` 校验后自动高亮问题并定位首个。
  - 纯逻辑辅助 `block-edges`/`path-segments`/`path-entity-match-p`/`block-path-label`，
    `test.lsp` 增补离线自测。
- [ ] P1 护套真机测试：图元/块 entmake 在 AutoCAD/ZWCAD 真机验证与样式微调（当前无 CAD 实测）。
- [x] **P1 BOM 规则配置化：从 CSV/字符串描述完整规则**：
  - 新增 `at-wire:bom-rules-parse`（纯逻辑）/`at-wire:bom-rules-load`/`at-wire:bom-rules-from-spec`/
    `at-wire:ai-bom-rules-parse`：支持规则名列表（兼容旧配置）、内联串
    `rule=类型;key=value`（换行/`|` 分规则，可省略 `rule=`）、CSV 长表 `rule,key,value`（同规则连续行合并）、
    CSV 宽表 `rule,选项列...`，以及规则 CSV 文件路径（`.csv`）。
  - 选项值按键类型解析：列表选项（`types/ids/fields/keywords/parent-codes/assemblies/where-equals/where-in/group-by`）、
    `map`/`field-map` 键值对、布尔选项；`@wire:bom-rules` 与 `at-wire:ai-bom-rules` 均支持上述描述/文件。
  - `test.lsp` 增补规则描述解析/应用离线自测（规则名、内联、CSV 长表/宽表、map/field-map、ai-bom-rules）；
    README 更新格式说明。
- [x] **P1 属性新增/写入：`ai-autofill` 缺属性时支持新增 ATTRIB**：
  - 新增 `at-wire:autofill-plan`（纯逻辑，按属性 alist + 目录行区分已有空值改值与缺失新增）、
    `at-wire:add-attrib`（已存在改值，缺失新增 ATTRIB）、`at-wire:append-attribs`
    （批量追加缺失 ATTRIB：优先 ActiveX `AddAttribute`，失败回退 entmake 重建块参照保留原属性并追加，
    新属性置于已有属性下方，不修改块定义）。
  - `at-wire:ai-autofill` 改为按计划先改已有空属性再批量新增缺失属性，返回值仍为变更属性数；
    `set-attrib` 原契约不变（只改已有）。`test.lsp` 增补 `autofill-plan` 离线自测，README 更新。
- [ ] P1 线号连通性检查：同一线号跨多个端点/连接器的一致性校验。
- [x] **P2 支持按图层/块名白名单过滤扫描范围**：
  - 配置 `@wire:scan-filter`（`layer=模式1,模式2` / `block=模式1,模式2`，分号/换行/`|` 分隔，
    支持 `* ?` 通配、不区分大小写；键名兼容 `图层`/`层`/`块名`/`块`；图层与块名同时配置需同时满足）。
  - 新增 `at-wire:scan-filtered (sel filter)`（`nil` 取配置、空串显式不过滤），对选择集/ename/列表/
    全图扫描结果统一过滤；`at-wire:scan` 保持单参兼容并自动遵循配置，`at-wire:scan-info` 及各 AI/交互入口自动生效。
  - 纯逻辑辅助 `at-wire:scan-filter-parse` / `at-wire:scan-filter-match-p` / `at-wire:scan-filter`；
    `test.lsp` 增补白名单解析/命中/空配置离线自测，README 更新配置与示例。
- [x] **P2 物料表模板与 CSV 导出（对齐 at-stat / at-material 格式）**：
  - 物料表模板：`at-wire:bom-template-default` / `at-wire:bom-template-parse (spec)` /
    `at-wire:bom-template (spec)`，支持模板 alist（`title`/`columns`/`fields`/`header`）、列列表与描述串
    （逗号/换行分隔，`字段=表头` 重命名，`title=标题`），配置 `@wire:bom-template`；
    默认列 编码/名称/规格/型号/数量/单位/供应商/线长，标题「线束BOM统计」。
  - 二维表与 CSV：`at-wire:bom-rows->table (rows template)` 输出首行表头的二维表（对齐
    at-material:bom-rows / at-stat 行转表格式）；`at-wire:csv-cell` / `at-wire:csv-save (rows file)`
    写 UTF-8 无 BOM CSV（首行表头，逗号分隔，单元格转义对齐 at-material:csv-save）。
  - AI 入口：`at-wire:ai-bom-template-table (ents rules pt template)`、
    `at-wire:ai-bom-template-csv (ents rules file template)`（file 空取配置 `@wire:bom-file`）、
    `at-wire:ai-bom-export-csv (rows file template)`；`at-wire:ai-bom-pipeline-table` 改用默认模板；
    交互入口 `at-wire:bom-csv-show`（菜单「导出物料表 CSV」）。
  - `test.lsp` 增补模板解析/二维表/CSV 转义离线自测；README 更新接口、配置与示例；`atlisp-lint` 0 error。
- [ ] P2 与 at-wire 相关的 CAD 真机实测（需真实线束图纸样本）。

## 已知限制

- `at-wire:set-attrib` 只修改已有属性；`at-wire:ai-autofill` / `at-wire:add-attrib` 在属性缺失时
  新增 ATTRIB（不修改块定义）。ActiveX `AddAttribute` 不可用时回退 entmake 重建块参照，
  旧 INSERT ename 会失效（调用方需使用函数返回的新 ename 或重新扫描）。
- 块名识别为前缀通配，未命中的块归类为 `"其他"`，不参与校验/建图/物料统计。
- 建图以 `E1/E2/...` 端点值和连接器 `位置` 为节点，节点标识统一去空白转大写。
- 多块并行边按 `networkx:graph-build` 简单图语义处理（后写入覆盖前值）。
- 表格绘制依赖 `at-stat:make-table` 或 `table:make`，不可用时返回 nil。
- 护套建模新增能力为纯 AutoLISP entmake/entmakex 生成（LWPOLYLINE/CIRCLE/TEXT/INSERT），
  尚未在 CAD 真机实测；块定义重名自动追加 `_2`/`_3`，不覆盖已有块。
- 规则引擎只修改行数据（`add-supplier` 等不写回图元属性）；`ai-autofill-adapters` 只修改块上
  已有且为空的属性（不新增属性标签）。
- 线号拆分默认按 `/`；线号含 `/` 的业务含义需结合图纸约定，拆分结果同时保留在 `splits` 与配对/统计中。
- 电线长度公式与比例含义（默认百分比）可按 opts 覆盖；不同 CAD 属性命名差异通过字段标签列表兼容。
