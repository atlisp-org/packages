# @lisp包验证工具

运行时包验证工具：括号匹配检查、未定义函数检测、重复定义检测、依赖检查等。

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-validate
```

或：
```lisp
(@:package-install "at-validate")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-validate.lsp` | 主程序 |
| `rules.lsp` | 规则驱动图审引擎（6 类 + title-block + 关系规则分发） |
| `relation.lsp` | 关系型/属性数据规则引擎（attribute-required/unique/format/ref） |
| `report.lsp` | 图审意见书出图（表格 + 图框 + PDF） |
| `fire.lsp` | 消防设计审查规则集（分区面积/疏散距离/消防车道） |
| `guide.lsp` | 引导式图审：结构化问题项、逐条审查、定位/高亮、复制、汇总表 |
| `rules-sample.lsp` | 规则文件示例（含图签规则） |
| `governance.lsp` | 图纸治理规则包（图层命名/块库/标注样式/图签版本/实体图层）+ 统一 JSON/意见书报告 |
| `governance-sample.lsp` | 图纸治理规则示例（数据文件） |
| `facts.lsp` | 语义事实复核清单（rooms/doors/windows/grids + review_items 一致性复核） |
| `test.lsp` | 语义事实复核纯逻辑自测（不绘图，运行 `(at-validate:test-run)`） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.5.1

## 许可证

请查看源码获取许可信息

## 图审规则检查（check.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-dwg-check` | `rules` | 按规则检查全图，返回 `(code ename value expected)` 表 |
| `at-validate:dwg-check` / `C:DWGCHECK` | — | 按配置检查并打印前 20 条 |

## 规则驱动图审（rules.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.1。规则与代码分离，规则表可从 `.lsp` 文件加载。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-check` | `rules` | 检查全图，返回报告行（二维表）；`rules=nil` 时读配置/内置规则 |
| `at-validate:dwg-check-rules` | — | 交互：选规则文件 → 检查 → 打印摘要 → 按配置写 CSV |
| `at-validate:rules-load` | `file` | 加载规则文件（末表达式返回规则表），失败回退内置规则 |
| `at-validate:check-rules` | `rules ss` | 底层检查，返回 `(序号 代码 ename 实测值 期望值)` |
| `at-validate:report-save` | `rows file` | 报告行写 CSV |
| `at-validate:rules-show` / `rules-help` | — | 显示当前规则 / 规则格式说明 |
| `at-validate:pat-match` | `str pat` | 自带通配匹配（`*`/`?`，不区分大小写） |
| `at-validate:attribs` | `e` | 读取块参照属性表（`(标签 . 值)`） |
| `at-validate:chars-ok` | `val chars` | 字符串字符集校验（空字符集视为通过） |

规则类型：`text-height`、`layer-whitelist`、`lineweight`、`required-layers`、
`block-name`（`mode`=allow/deny，用于限禁目录）、`forbidden-text`、`title-block`。

`title-block` 示例（图签必填项 + 格式）：

```lisp
'(("type" . "title-block")
  ("patterns" . ("*图框*" "TK-*"))
  ("required" . ("图号" "工程名称"))
  ("format" . (("图号" 6 40 "0123456789-.ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))))
```

违规代码：`TB-MISSING`（无匹配图框）、`TB-EMPTY`（必填属性为空）、
`TB-FORMAT`（长度/字符集不符）。

```lisp
(at-validate:ai-check nil)                                  ; 用配置/内置规则
(at-validate:ai-check (at-validate:rules-load "rules-sample.lsp"))
```

配置：`@validate:rules-file`（规则文件路径）、`@validate:report-file`（CSV 输出路径）。

状态：2026-12-07 CAD 实测通过（5 条规则命中 6 条违规，报告 7 行，CSV 415 字节；
内置规则命中 3 条；规则文件缺失时回退内置规则）。同日实测 `title-block`：
无匹配图框 → `TB-MISSING`，属性缺 `PROJ` → `TB-EMPTY`，`NUM=A-123`（长度 5 < 6）→ `TB-FORMAT`；
合法图签（`NUM=A-12345`、`PROJ` 有值）→ 0 条违规。


## 图审意见书出图（report.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.3（需求 Z5）。定位仍是自检意见书，
标题固定「施工图自检意见书」，不出具审查结论。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-report-table` | `rows pt widths` | 任意列二维表画成 CAD 表格（线 + 文字），返回图元表 |
| `at-validate:ai-report-sheet` | `rows title pt use-pm` | 图框 + 表体；`use-pm` 非 nil 尝试 at-pm 图框，失败用内置图框 |
| `at-validate:report-plot` | `sheet pdf` | 按图框范围导出 PDF（`plot:ai-pdf`，失败回退 `plot:to-pdf`） |
| `at-validate:ai-check-sheet` | `rules pt pdf` | 检查 → 意见书 → 可选 PDF |
| `at-validate:dwg-check-sheet` | — | 交互：检查 → 选插入点 → 意见书 → 可选 PDF |

配置：`@validate:sheet-mapsheet`（默认 A3）、`@validate:sheet-scale`、
`@validate:sheet-layer`、`@validate:sheet-title`、`@validate:table-text-height`。

状态：2026-12-07 CAD 实测通过（4 行报告 → 46 个表格图元、10 个图框图元；
A3 420×297；PDF 16135 字节）。at-pm 图框分支未在当前环境加载，已保留自动回退。

## 消防设计审查（fire.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.2（需求 Z6，职责 13）。
数值为示例，须按现行消防规范与地方细则校核；只输出提示，不改图。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-fire-check` | `params` | 检查防火分区面积/疏散距离/消防车道，返回 violations + rows |
| `at-validate:fire-check` | — | 交互：选类别、防火分区、疏散路径 → 打印 → 可选 CSV |
| `at-validate:fire-rules-load` | `file` | 加载消防限值文件（末表达式返回规则表） |
| `at-validate:fire-rules-show` | — | 显示限值表 |
| `at-validate:fire-save` | `rows file` | 检查报告写 CSV |
| `at-validate:fire-road-radius` | `e` | 从多段线圆弧 bulge 取最小转弯半径（m） |
| `at-validate:ai-fire-sheet` | `params pt pdf` | 消防检查 → 「消防设计自检意见书」→ 可选 PDF |
| `at-validate:fire-check-sheet` | — | 交互：选类别/分区/路径/车道 → 意见书 → 可选 PDF |

`params` 键：`category`（住宅/公共/地下）、`fire-areas`（闭合多段线/面域）、
`corridors`（LINE/LWPOLYLINE）、`roads`（`width/height/radius` alist 或闭合多段线）。
违规码：`FIRE-AREA`、`FIRE-EGRESS`、`FIRE-ROAD-W`、`FIRE-ROAD-H`、`FIRE-TURN`。

配置：`@validate:fire-rules-file`、`@validate:fire-report-file`、
`@validate:fire-units-per-meter`（默认 1000）、`@validate:fire-category`。

状态：2026-12-07 CAD 实测通过（2400/2800 m² 分区 → 1 条面积超限；
25/45 m 疏散 → 1 条距离超限；车道 3.5/3.8/9 → 宽/高/半径 3 条；4.5/4.2/13 → 0 条；
CSV 375 字节）。补充实测：半径 12000 mm、bulge 0.4142 的圆弧 → 12.0 m；
消防意见书 5 列 6 行 → 43 个表格图元 + 10 个图框图元。


## 关系型/属性数据规则（relation.lsp，2026-12-19）

与 `check-rules` 兼容的通用关系规则引擎：`check-rules` 遇到
`attribute-required` / `attribute-unique` / `attribute-format` / `attribute-ref`
（及别名 `duplicate-value` / `missing-reference`）时调用
`at-validate:check-relation-rule (r rule-index ents)`，保持原规则序号。

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-validate:relation-check` | `rules ss` | 按关系规则检查，返回 `((序号 代码 ename 实测值 期望值) ...)`；`rules` 也可为单条规则；`ss` 为选择集/ename/列表/nil=全图 |
| `at-validate:ai-relation-check` | `rules ss` | AI 入口：返回报告行二维表（首行表头）；`rules=nil` 时读 `@validate:relation-rules-file` |
| `at-validate:relation-load` | `file` | 从 `.lsp` 加载关系规则表（末表达式返回规则表） |
| `at-validate:relation-help` | — | 打印关系规则格式说明 |
| `at-validate:check-relation-rule` | `r rule-index ents` | 单条规则分发（供 `check-rules` 调用） |

规则类型（字符串键 alist）：

| 类型 | 键 | 违规码 | 说明 |
|---|---|---|---|
| `attribute-required` | `patterns` `required` | `ATTR-REQUIRED` | 匹配块必填属性缺失或为空 |
| `attribute-unique` | `patterns` `tags`/`tag` | `ATTR-DUPLICATE` | 同标签值在匹配块中重复；空值忽略；从第 2 条起报（每条重复报一次） |
| `attribute-format` | `patterns` `tag` `min` `max` `chars` | `ATTR-FORMAT` | 字符长度上下限（0=不限）与字符集校验 |
| `attribute-ref` | `source-patterns` `source-tag` `target-patterns` `target-tag` `required` | `REF-MISSING` | 源块属性值须出现在目标块集合；`target-tag` 缺省同 `source-tag`；`required` 非 nil 时空值也报 |

`patterns` 为块名通配表（复用 `at-validate:pat-match`），nil/空=全部 INSERT；
别名：`duplicate-value` = `attribute-unique`，`missing-reference` = `attribute-ref`。

```lisp
(setq rel-rules
      (list '(("type" . "attribute-required")
              ("patterns" . ("M-*"))
              ("required" . ("编号" "型号")))
            '(("type" . "attribute-unique")
              ("patterns" . ("M-*"))
              ("tags" . ("编号")))
            '(("type" . "attribute-format")
              ("patterns" . ("M-*")) ("tag" . "编号")
              ("min" . 4) ("max" . 12) ("chars" . "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ-")))
            '(("type" . "attribute-ref")
              ("source-patterns" . ("M-*")) ("source-tag" . "回路号")
              ("target-patterns" . ("WL-*")) ("target-tag" . "编号")
              ("required" . T))))
(at-validate:relation-check rel-rules (ssget "_X"))
(at-validate:ai-relation-check rel-rules nil)   ; => 报告行
```

配置：`@validate:relation-rules-file`（关系规则文件路径，空=不加载）。
`at-validate:rule-note` 已支持 `ATTR-REQUIRED` / `ATTR-DUPLICATE` / `ATTR-FORMAT` / `REF-MISSING`。

状态：`atlisp-lint` 0 error；未 CAD 实测。

## 引导式图审/修复（guide.lsp，2026-12-19）

把 `at-validate:check-rules` 的违规表转成结构化问题项（字符串键 alist），
支持逐条审查（命令行键盘输入，不弹模态框）、无交互定位/高亮、复制问题值和汇总表。
现有 6 类规则与关系规则行为不变。

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-review-items` | `rules ss` | AI 入口：执行规则检查，返回问题项 alist 表；`rules=nil` 读配置/默认规则，`ss=nil` 全图；无问题返回 nil |
| `at-validate:ai-locate` | `item` | 按问题项定位图元（高亮 + 缩放视图），返回包围盒，失败 nil |
| `at-validate:ai-locate-entity` | `ent` | 按 ename 定位图元（高亮 + 缩放），nil/非图元返回 nil |
| `at-validate:ai-highlight-entity` / `ai-highlight-item` | `ent` / `item` | 仅高亮（redraw 3 + HIGHLIGHT=1），不缩放 |
| `at-validate:ai-copy-value` | `item` | 把问题值/期望/句柄/图层/位置写入剪贴板（lazy require `clipboard:*`），成功返回文本 |
| `at-validate:ai-review-walk` | `rules ss` | 交互逐条审查：N/回车下一条、P 上一条、Z 定位、H 高亮、C 复制、Q 退出；返回问题项列表 |
| `at-validate:review-walk` | — | 无参包装（`rules=nil ss=nil`） |
| `at-validate:ai-review-summary` | `items` | 按代码/规则分组统计，返回行 alist 表（`code/rule/count/note`） |
| `at-validate:ai-review-table` | `items pt` | 输出问题汇总表（优先 `at-stat:make-table`，其次 `table:make`），失败 nil |
| `at-validate:review-table` / `review-summary-show` | — | 交互：取插入点输出汇总表 / 打印汇总 |

问题项键：`index`（序号）、`rule`（规则号）、`type`（规则类型）、`code`（违规码）、
`entity`（图元类型）、`ename`、`layer`、`handle`、`value`、`expected`、`note`。

```lisp
;; AI 调用
(setq items (at-validate:ai-review-items nil nil))
(at-validate:ai-locate (car items))
(at-validate:ai-copy-value (car items))
(at-validate:ai-review-summary items)
(at-validate:ai-review-table items '(0 0 0))
```

## 语义事实复核清单（facts.lsp，0.5.1）

无交互只读入口 `at-validate:ai-review-facts (facts opts)`，接收语义事实 alist，
兼容 `at-digital` 的 `semantics` 子对象（或顶层字段）以及 `atlisp.drawing-facts.v1`
顶层 `rooms/doors/windows/grids/review_items`；键可用字符串或符号，集合元素为字符串键 alist。

| 规则 | rule_id | 说明 |
|---|---|---|
| 房间 | `FACT-ROOM-NAME-EMPTY` / `FACT-ROOM-NAME-DUPLICATE` | 空房名、重复房名（记录首次出现位置） |
| 门 | `FACT-DOOR-ROOM-MISSING` / `FACT-DOOR-ROOM-UNKNOWN` / `FACT-DOOR-WIDTH-MISSING` / `FACT-DOOR-WIDTH-AMBIGUOUS` | 门未关联房间/关联未知房间/宽度缺失或非法/宽度来源含混（如 `block_name`/guess） |
| 窗 | `FACT-WINDOW-ROOM-MISSING` / `FACT-WINDOW-ROOM-UNKNOWN` / `FACT-WINDOW-WIDTH-MISSING` / `FACT-WINDOW-WIDTH-AMBIGUOUS` | 同门 |
| 轴网 | `FACT-GRID-NAME-MISSING` / `FACT-GRID-NAME-DUPLICATE` | 轴号缺失、重复轴号 |
| 置信度 | `FACT-CONFIDENCE-LOW` | 任一集合对象 `confidence` 低于阈值（默认 0.7，可 opts 覆盖） |
| 复核项 | `FACT-REVIEW-ITEM` | `review_items[]` 转为标准问题项（保留 kind/reason/handle/path/suggestion） |

每条 issue 带 `rule_id/severity/message/evidence/confidence/suggestion`；返回
`schema=atlisp.facts-review.v1`、`issues`、`summary`（`total/issue_count/threshold/by_severity/by_rule/counts/governance_merged/governance_issue_count`）、`governance`、`skipped`。
`opts` 可为数值（直接作为阈值）或 alist：`threshold`、`include-governance`（非 nil 时
懒调用 `at-validate:ai-governance-check` 并把 violations 合并为 issues）、`governance-opts`
（透传治理检查 opts）；不改变原治理检查入口行为。`facts` 为空或非 alist 返回 nil。

```lisp
(setq facts '((("rooms" . ((("name" . "办公室") ("confidence" . 0.95))
                           (("name" . "") ("handle" . "A2"))))
               ("doors" . ((("room" . "") ("width" . nil)))))))
(at-validate:ai-review-facts facts nil)
(at-validate:ai-review-facts facts '((("threshold" . 0.8))
                                     ("include-governance" . T)))
```

自测：CAD 中加载 `at-validate/test.lsp` 后执行 `(at-validate:test-run)`
（不绘图，覆盖各规则/阈值/空输入/治理合并；AutoCAD 24.1s 临时文档 26 项通过）。
未验证：ZWCAD/GStarCAD/BricsCAD 与其他真实项目语义事实抽取链路。

## AI 调用（at-validate）

| 函数 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `at-validate:ai-check` | `rules` | 报告行二维表 | 规则检查（rules.lsp） |
| `at-validate:ai-dwg-check` | `rules` | 违规表 | 旧配置规则检查（check.lsp） |
| `at-validate:ai-relation-check` | `rules ss` | 报告行二维表 | 关系规则检查（relation.lsp） |
| `at-validate:ai-check-sheet` | `rules pt pdf` | 意见书 alist | 检查并出意见书（report.lsp） |
| `at-validate:ai-fire-check` | `params` | violations + rows | 消防检查（fire.lsp） |
| `at-validate:ai-review-items` | `rules ss` | 问题项 alist 表 | 结构化问题项（guide.lsp） |
| `at-validate:ai-review-summary` | `items` | 分组行 alist 表 | 按代码/规则汇总 |
| `at-validate:ai-review-table` | `items pt` | 表格 ename | 问题汇总表 |
| `at-validate:ai-locate` / `ai-locate-entity` | `item` / `ent` | 包围盒 | 无交互定位/高亮 |
| `at-validate:ai-copy-value` | `item` | 文本 | 复制问题值到剪贴板 |
| `at-validate:ai-review-facts` | `facts opts` | issues + summary alist | 语义事实一致性复核（facts.lsp） |

菜单「图审引导」：逐条审查 / 问题汇总表 / 打印问题汇总。

状态：`atlisp-lint` 0 error；未 CAD 实测。

## 图纸治理规则包（governance.lsp，2026-12-25 ✅）

在现有规则引擎上扩展 5 类治理规则（由 `check-rules` 分发到
`at-validate:check-governance-rule`），保持原有 6 类 + 关系规则行为不变：

| 规则 type | 违规码 | 键 | 说明 |
|---|---|---|---|
| `layer-pattern` | `GOV-LAYER-NAME` / `GOV-LAYER-MISSING` | `patterns` `required` | 图层名需命中模式；必需图层需存在 |
| `block-library` | `GOV-BLOCK-UNKNOWN` | `patterns` `allow` `use-library` | 块名不在 allow/图库/标准节点（`use-library` 且已加载 `at-library` 时） |
| `dim-style` | `GOV-DIM-STYLE` / `GOV-DIM-SCALE` | `styles` `scale` | 标注样式允许清单 + `DIMSCALE` 检查 |
| `title-version` | `GOV-TITLE-MISSING` / `GOV-TITLE-VERSION` / `GOV-TITLE-DATE` | `patterns` `required` `version-chars` `version-tag` `date-tag` | 图签必填字段/版次字符集/日期 `YYYYMMDD` 或 `YYYY-MM-DD` |
| `entity-in-layer` | `GOV-ENTITY-LAYER` | `types` `layers` | 指定类型图元必须在允许图层 |

| 函数/命令 | 说明 |
|---|---|
| `at-validate:ai-governance-check (opts)` | opts 字符串键：`rules`（规则表/文件路径）、`ss`（选择集/nil=全图）、`include-proxy`（懒加载 `at-proxy:ai-risk-report`）、`include-quality`（懒加载 `at-digital:ai-quality-summary`）；返回 `schema=atlisp.governance.v1` + `summary(total/score/by_rule/by_code)` + `violations` + `proxy` + `quality` + `skipped` |
| `at-validate:ai-governance-json (opts)` | 同上 JSON 字符串（内置编码器） |
| `at-validate:ai-governance-sheet (opts pt pdf)` | 复用 `report.lsp` 表格/图框/PDF 出「图纸治理检查意见书」 |
| `at-validate:governance-check` | 交互：打印摘要，配置 `@validate:governance-report-file` 非空时写 JSON |
| `at-validate:governance-sheet` | 交互：取插入点出治理意见书（可选 PDF） |
| `at-validate:governance-rules-load (file)` | 加载规则（nil/空读 `@validate:governance-rules-file`，空用内置示例） |

评分：`score = max(0, 100 - Σ 权重)`，规则 `"weight"` 缺省取
`@validate:governance-weight-default`（默认 1）；示例规则见 `governance-sample.lsp`，
数值仅为示例不冒充规范强条。菜单「图审引导」新增「图纸治理检查」「治理检查出图」。

CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1 临时夹具）：
- 自定义 5 条规则命中 `GOV-LAYER-NAME`、`GOV-LAYER-MISSING`、`GOV-BLOCK-UNKNOWN`
  （`UNKNOWN-BLK`）、`GOV-DIM-STYLE`（ISO-25）、`GOV-DIM-SCALE`（1 vs 100）、
  `GOV-TITLE-MISSING`（缺子项名称）、`GOV-TITLE-DATE`（`2026/13/40`）、`GOV-ENTITY-LAYER`；
- `include-proxy=T` 返回 `atlisp.proxy-risk.v1`（total=0/low），
  `include-quality=T` 返回质量摘要（score=92）；
- `ai-governance-json` 含 schema/违规码；`ai-governance-sheet` 生成意见书
  （4 行表、46 个表格图元）；旧规则/意见书回归保留；lint 0 error。

## 专业治理规则包（profiles.lsp，0.5.0）
- `at-validate:governance-profiles` → `("arch" "struct" "mep" "elec" "plumb")`；
  `at-validate:governance-profile-rules name` 返回该专业示例规则表（建筑/结构/暖通/电气/给排水，
  每条含 `source`/`status=example-not-verified`）。
- `at-validate:ai-governance-check '(("profile" . "arch") ...)` 与 `ai-governance-json`/
  `ai-governance-sheet` 均支持 `profile`（与 `rules` 同时给时 `rules` 优先）。
- `at-validate:rules-validate rules` 校验规则表结构；规则数值为示例，须专业负责人校核。
