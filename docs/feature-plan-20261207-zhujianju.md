# 住建局职责映射开发计划（2026-12-07 版）

> 来源：`/home/vitalgg/atlisp/住建局.org`（「建筑节能与科技科」13 条职责）。
> 目标：把行政职责条文转成 @lisp 可计算、可检查、可出表的开发条目，按本仓库既有机制
> （`PLAN.md` / `plans/pending/*.plan` / worker `ai-execute-plan`）落地。
> 口径：本文件是**计划 + 执行记录**，不是规范条文汇编；所有限值数值均标注来源与校核状态。

## 0. 执行摘要

- 13 条职责里 **5 条**已有部分代码基础（节能、技术推广、装配式/BIM、抗震、图审），
  **4 条完全空白**（材料设备目录、绿建评价、超限高层审查、消防设计审查），
  **4 条没有 CAD 落点**（政策拟订、课题管理、资质审批、行政审查流程），不做成包。
- 分 6 批推进，总量 ≈154h：R0 立项 → R1 节能/绿建 → R2 图审引擎 → R3 抗震/超限 →
  R4 材料设备目录 → R5 装配率与绿建评价。
- 2026-12-07 已落地 R0 全部、R1.1（窗墙比/体形系数）+ Z2 限值表导入支撑、
  R2.1（规则引擎）+ 图签规则（Z12）、R3.1（超限判定）+ R3.2 审查表 CSV、
  R4.1（`at-material` 目录检查与材料表）、R5.1（`at-green` 评分表 + 绿色建材申报表）、
  R1.2（节能登记表/专篇）、R5.Z10（装配率）、R2.2（消防规则）、R2.3（意见书出图），
  并在 ZWCAD 24.1s + atlisp-mcp 上实测通过
  （算例与返回值见 §8）；规范限值表标注为「示例值，待专业校核」，
  校核是各批转 stable 的前置条件。

## 1. 来源解读：三类职责，三种处理

| 类别 | 职责 | 处理方式 | 原因 |
|---|---|---|---|
| A 有图面落点（可计算/可校验） | 建筑节能、绿建、抗震设防、施工图审查、消防设计审查、材料设备使用、技术推广、装配式 | 做成计算函数/规则引擎/出表，按批实施 | 有明确输入（图元、数值、规则）与输出（报告、标注、表格） |
| B 间接落点（数据/文档层） | 行业信息化规划、科技成果推广、勘察设计资质（图签信息） | 数据目录、图纸信息校验、白皮书类文稿 | 不改变图面，只做提取与核对 |
| C 无落点 | 政策拟订、重大课题立项管理、行政审批流程、处罚 | **不做** | 强行做成包只会变成菜单占位，违背「完整任务才归包」 |

判定依据：`docs/@lisp/库与包归属规则.md`。

## 2. 能力矩阵（代码证据核对，2026-12-07）

| # | 职责（行号） | 可计算对象 | 现有能力（文件:位置） | 缺口 | 落点 |
|---|---|---|---|---|---|
| 1 | 科技/信息化规划（2） | — | `at-bim`（IFC/PSet）、`mcp-server`、`vscode` | 规划类无代码形态 | 不做（可选文稿） |
| 2 | 建筑节能（2） | 体形系数、窗墙面积比、传热系数、能耗限值 | `at-arch/窗地比.lsp`（采光窗地比）、`河北省…节能设计审查备案登记表.dwg`（模板插入）、`绿建专篇.dwg` | 无窗墙比/体形系数计算、无限值表、无登记表自动填充 | `at-arch/energy.lsp` |
| 3 | 重大科技课题（3） | — | — | 项目管理非图面 | 不做 |
| 4 | 新技术/新产品推广（4） | 产品/图块目录 | `at-library`（24699 符号）、`at-block`（块→源码） | 无产品目录维度（厂商/规格/认证） | `at-library` 数据源扩展 |
| 5 | 节能减排/绿建/产业现代化（5） | 装配率、绿建得分 | `prefabricated-building`（7 文件）、`at-bim/material.lsp` | 装配率已补（示例权重），绿建评分已补 | `prefabricated-building` + `at-green` |
| 6 | 材料设备使用管理（6） | 图内块名/属性 vs 目录 | **零覆盖** | 目录导入、合规检查、材料表 | 新包 `at-material` |
| 7 | 限制/禁用目录发布（7） | 禁用清单命中 | `at-validate/check.lsp` 只有字高/图层/线宽 | 无块名/材料名黑名单 | `at-validate/rules.lsp` 的 `block-name` 规则 |
| 8 | 绿建评价、绿建建材标识（8） | 评分表、标识申报表 | **零覆盖** | 评分表已补（示例指标），待校核 | `at-green`（复用 `at-stat` 出表） |
| 9 | 勘察设计规划/防灾减灾监督（9-10） | 设防参数、规则检查 | `at-structure/seismic.lsp`（amax/特征周期/防震缝） | 审查表已补（CSV），未出图 | `at-structure/overlimit.lsp` |
| 10 | 抗震规范监督（10） | 同上 | 同上 | 同上 | 同上 |
| 11 | 超限高层专项审查（11） | 高度、高宽比、规则性 | **零覆盖** | 超限判定表 | `at-structure/overlimit.lsp` |
| 12 | 施工图设计审查制度（12） | 字高/图层/线宽/强条/意见书 | `at-validate/check.lsp`（3 条硬编码规则） | 规则不可配置、无意见书、无定位 | `at-validate/rules.lsp` |
| 13 | 资质管理、消防设计审查（13） | 图签资质信息；防火分区面积/疏散距离/消防车道 | **零覆盖**（现有「消防」命中是风管/填充图案，非审查） | 消防规则集 + 图签校验已补（示例值） | `at-validate/fire.lsp`（R2.2） |

## 3. 需求池（按优先级）

| ID | 需求 | 职责 | 落点 | 工作量 | 优先级 |
|---|---|---|---|---|---|
| Z1 | 窗墙面积比（分朝向）与体形系数计算 + 限值判定 | 2 | `at-arch/energy.lsp` | M | P0 |
| Z2 | 地区限值表（河北/天津/GB55015）校核与配置化 | 2/5 | `at-arch/energy.lsp` 数据段 + `docs/` 校核记录 | S | P0（发布前置） |
| Z3 | 节能审查登记表自动填充 + 节能专篇自动生成 | 2 | `at-arch/energy.lsp` + `at-pm` 图框 | M | P1 |
| Z4 | 规则驱动图审引擎（规则文件 + 引擎 + 意见书 CSV） | 12/7 | `at-validate/rules.lsp` | M | P0 |
| Z5 | 图审意见书出图（意见表 → 图框 → PDF） | 12 | `at-validate/rules.lsp` + `at-pm` + `at-plot` | M | P1 |
| Z6 | 消防设计审查规则集（防火分区面积/疏散距离/消防车道） | 13 | `at-validate/fire.lsp` | L | P1 |
| Z7 | 超限高层判定（A 级高度 + 高宽比） | 11 | `at-structure/overlimit.lsp` | S | P0 |
| Z8 | 抗震设防专项审查表出图 | 9-11 | `at-structure/overlimit.lsp` | S | P2 |
| Z9 | 材料设备目录包（CSV 导入 + 合规检查 + 材料表） | 6/7 | 新包 `at-material` | M | P1 |
| Z10 | 装配率计算 | 5 | `prefabricated-building` | M | P2 |
| Z11 | 绿色建筑评分表 + 绿色建材标识申报表 | 8 | 新包 `at-green` | L | P2 |
| Z12 | 图签资质信息校验（单位名称/证书编号/注册人员） | 13 | `at-validate/rules.lsp` 扩展 | S | P2 |

## 4. 分批计划与任务细则

> 每批都按「一个可独立验收的最小切片」切分；任务编号用于 `plans/pending/<id>.plan` 关联。

### R0 · 立项与口径（✅ 2026-12-07，≈4h）

- [x] R0.1 本文件：职责矩阵、需求池、批次、DoD、风险。
- [x] R0.2 `packages/PLAN-INDEX.md` 增加「住建局职责映射」索引。
- [x] R0.3 `at-arch` / `at-validate` / `at-structure` 的 `PLAN.md` 增加职责映射节。
- [x] R0.4 生成 `plans/pending/*.plan`（Z2/Z3/Z5/Z6/Z8/Z9/Z10/Z11/Z12）。
- 验收：文档链接可点、PLAN-INDEX 无断链、pending 计划能被 `plan-manager.sh list` 读出。

### R1 · 节能与绿建计算（Z1 ✅ / Z2 待校核 / Z3 待做，≈44h）

**R1.1 窗墙比与体形系数（✅ 2026-12-07，≈8h）**

- 文件：`packages/at-arch/energy.lsp`；`:FILES` 增加 `"energy"`；菜单组「@建筑节能」。
- 接口：
  - `at-arch:energy-angle->orient (ang)` → `"东"/"北"/"西"/"南"`（90° = 北）。
  - `at-arch:energy-segments (e)` → `((p1 p2) ...)`，支持 LINE/LWPOLYLINE（顶点折线，忽略 bulge）。
  - `at-arch:energy-wall-areas (ss height)` → `(("东" . 面积) ...)`。
  - `at-arch:energy-window-areas (ss wallsegs)` → 同结构；外窗归属按「到最近墙段距离」。
  - `at-arch:shape-coefficient (perimeter area height)` → `(1/H + P/A)`，单一地上体量。
  - `at-arch:ai-energy-check (walls windows height storeys region)` → 报告 alist（无交互）。
  - `at-arch:energy-check` → 交互命令；超限朝向的外窗按 `@arch:energy-mark` 上色。
- 算例（验收用）：
  - 矩形 20×10、层高 3、5 层：P=60、A=200 → S=1/3+60/200=0.633。
  - 南墙 20×3=60，南窗 4 个 1.5×1.5=9 → 窗墙比 0.15；
    改 1 个窗为 3×2=6（合计 12.75）→ 0.2125；再放大到 27.75 → 0.4625 应判超限（限值 0.45）。
  - 东/西墙各 10×3=30，窗 3×2=6 → 0.20。
- 待办：Z2 限值校核（河北 75%、天津 DB29-1、GB55015），校核前 stable 不发布。

**R1.1b 限值表结构化与导入（✅ 2026-12-07，≈3h，Z2 的代码部分）**

- `at-arch:energy-limits-valid-p (data)`：校验 shape/wwr 数值结构。
- `at-arch:energy-limits-set (region data)`：设置/替换单地区限值（字符串键点对表）。
- `at-arch:energy-limits-file (file)`：从 `.lsp` 文件导入 `((地区 . 数据) ...)`，返回导入数。
- `at-arch:energy-limits-import`：交互选文件导入，菜单「@建筑节能 → 导入地区限值表」。
- 校核表格与流程：`packages/docs/energy-limits-checklist.md`（逐项填来源/结论）。
- **仍待办**：把上表数值按现行标准逐项校核（Z2 的转 stable 前置条件）。

**R1.2 登记表/专篇自动填充（✅ 2026-12-07，≈8h）**

- 新增 `at-arch:ai-energy-form (values tmpl-block)`：按属性标签关键词把 9 个字段
  （地区/层数/体形系数/体形系数限值/四向窗墙比/结论）写入登记表图块；未匹配字段返回
  `missing` 并提示。`at-arch:energy-form-values` 负责结果 → 字段表。
- 新增 `at-arch:ai-energy-brochure (res)`：生成 10 行专篇文本；
  `at-arch:energy-brochure-write (lines pt h)` 用单行 TEXT 落图；
  交互 `energy-form` / `energy-brochure` 复用最近一次检查结果（`at-arch:*energy-last*`）。
- 菜单「@建筑节能」增加「填写节能登记表」「生成节能专篇（文本）」。
- **CAD 实测**：9 字段全部写入、`missing` 空；专篇 10 行、写入 10 个 TEXT；
  `atlisp-lint` 0 error。模板实际标签名需按项目登记表图块调整。

### R2 · 施工图审查引擎（Z4 ✅ / Z5 / Z6，≈40h）

**R2.1 规则引擎（✅ 2026-12-07，≈10h）**

- 文件：`packages/at-validate/rules.lsp`，样本规则 `at-validate/rules-sample.lsp`。
- 规则结构（alist，字符串键，值为点对）：`(("type" . ...) ("layers" . ...) ("min" . ...)
  ("max" . ...) ("value" . ...) ("patterns" . ...) ("mode" . ...) ("words" . ...))`。
  ⚠ 不要用 `:key` 关键字：本方言下 `:key` 求值为 nil（2026-12-07 CAD 实测），
  alist 键必须用字符串或引用符号。
- 支持类型：`text-height`、`layer-whitelist`、`lineweight`、`required-layers`、`block-name`
  （allow/deny，用于限禁目录）、`forbidden-text`、`title-block`（图签属性必填/格式，
  Z12；`required` 必填标签、`format` 为 `(标签 最小长度 最大长度 字符集)`）。
- 接口：
  - `at-validate:pat-match (str pat)` / `at-validate:any-pat-match`：自带 `*`/`?` 通配匹配
    （不用 `wcmatch`，规避 ZWCAD 参数差异）。
  - `at-validate:rules-load (file)` → 规则表（文件最后表达式）。
  - `at-validate:check-rules (rules ss)` → `((规则序号 代码 ename 实际值 期望值) ...)`。
  - `at-validate:report-lines (violations rules)` → 中文意见行表。
  - `at-validate:report-save (lines file)` → CSV（UTF-8，带 BOM）。
  - `at-validate:ai-check (rules)` / `at-validate:dwg-check-rules`（交互）。
- 算例：
  - 图中 `A-TEXT` 层字高 2.0，规则 `text-height min=2.5` → 1 条 `TEXT-MIN`；
  - 图层 `TEMP` 不在白名单 → `LAYER` 命中；块 `禁用阀门` 命中 deny → `BLOCK-DENY`；
  - 文字含「待定」→ `TEXT-FORBIDDEN`；期望 `required-layers` 缺层 → `LAYER-MISSING`。

**R2.2 消防审查规则集（✅ 2026-12-07，≈10h）**

- 新增 `at-validate/fire.lsp`：防火分区面积（闭合多段线/面域 `vla-Area`）、
  疏散距离（曲线累计长度）、消防车道宽度（闭合图元包围盒短边或显式参数）/
  净高/转弯半径（显式参数）；限值表可外置。
- 违规码：`FIRE-AREA`、`FIRE-EGRESS`、`FIRE-ROAD-W`、`FIRE-ROAD-H`、`FIRE-TURN`；
  AI 入口 `ai-fire-check`、交互 `fire-check`、CSV；单位按「图形单位/米」配置换算。
- **CAD 实测**：2400/2800 m² 分区 → 1 条面积超限；25/45 m 疏散 → 1 条距离超限；
  车道 3.5/3.8/9 → 宽/高/半径 3 条；4.5/4.2/13 → 0 条；CSV 375 字节；
  半径 12000 mm / bulge 0.4142 的圆弧 → 12.0 m。
- 车道转弯半径可从 LWPOLYLINE 的 bulge 反算（`fire-road-radius`）；
  新增 `ai-fire-sheet` / `fire-check-sheet`，消防检查结果可直接出「消防设计自检意见书」。
- 未做：最短疏散路径自动搜索、防火分区自动识别。

**R2.3 意见书出图（✅ 2026-12-07，≈10h）**

- 新增 `at-validate/report.lsp`：报告行 → CAD 表格（线 + 文字，支持任意列）→ 图框 → PDF；
  `ai-report-table` / `ai-report-sheet` / `report-plot` / `ai-check-sheet` /
  `dwg-check-sheet`；标题固定「施工图自检意见书」。
- 图框优先尝试 `@pm:ai-insert-tukuang`，不可用/失败时用内置 A3 图框；
  PDF 优先 `plot:ai-pdf`，失败回退 `plot:to-pdf`。
- **CAD 实测**：4 行报告 → 46 个表格图元 + 10 个图框图元；A3 420×297；
  PDF 16135 字节。消防 5 列 6 行意见书 → 43 个表格图元 + 10 个图框图元。
  at-pm 图框分支当前环境未加载，已保留自动回退。

### R3 · 抗震与超限（Z7 ✅ / Z8，≈18h）

**R3.1 超限判定（✅ 2026-12-07，≈6h）**

- 文件：`packages/at-structure/overlimit.lsp`；`at-structure:overlimit-check` 返回
  高度/高宽比双项判定 + 违规说明；`at-structure:ai-overlimit` 无交互入口；
  菜单挂「结构抗震」组。
- 数据：`at-structure:height-limits` / `at-structure:ratio-limits` 可 `setq` 覆盖。

**R3.2 抗震设防审查表（🔄 2026-12-07 表 + CSV 完成，出图待做，≈12h）**

- 新增 `at-structure:seismic-sheet-rows (params)`：8 列审查表（表头 + 1 行：烈度/场地/
  分组/体系/高度/宽度/超限项/结论），结论列含 amax/Tg 与「不含扭转/刚度比」说明；
  `at-structure:ai-seismic-sheet` 无交互入口；
  `at-structure:seismic-sheet-save (rows file)` 直接写 CSV；交互命令
  `at-structure:seismic-sheet`，菜单「结构抗震 → 抗震设防审查表」。
- 复用 `seismic:amax` / `seismic:period-of-ground-motion`；参数缺失给默认值
  （场地 II、第一组），无效场地/分组自动回退。
- ⬜ 未做：`at-pm` 图框 + `at-plot` 出 PDF（后续 Z5 一起做）。

### R4 · 材料设备目录（Z9，≈20h）✅ 首版完成 2026-12-07

- 新包 `at-material`：`:REQUIRED "base"`，`material.lsp` + `catalog-sample.csv`。
- 接口：`at-material:catalog-load (file)`（CSV：类别,名称,规格,厂商,状态,依据,单位）、
  `at-material:scan (ss catalog)`（块名 + 属性文本，名称/规格子串匹配）、
  `at-material:ai-check (ss catalog)`（允许/限制/禁止/未标注/未登记统计 + 明细）、
  `at-material:report-rows` / `at-material:bom-rows` / `at-material:csv-save`、
  交互 `at-material:check` / `at-material:bom`、菜单「材料设备」；白名单跳过图框/标题栏。
- 验收：示例目录 8 行 + 6 个块（含 1 个白名单块）→ 允许 2 / 限制 1 / 禁止 1 /
  未登记 1，报告 6 行、材料表 4 行（断桥铝合金窗合并 2 樘）、CSV 379 字节。
- ⬜ 未做：目录版本/生效日期字段、禁止项自动转图审规则、材料表出图。

### R5 · 装配率与绿建评价（Z11 ✅ / Z10 ✅ 首版，≈32h）

- ✅ **R5.1 绿色建筑评分（2026-12-07，≈10h）**：新包 `at-green`（`green.lsp`）；
  控制项/评分项/加分项三级示例指标、控制项不满足总分归零 + `missing`、
  超满分截断、等级阈值、CSV 导出；`at-green:ai-score` / `score-sheet` 无交互入口；
  指标可用 `@green:criteria-file` 整表替换（`criteria-load` 校验）；
  `at-green:ai-material-decl` 生成绿色建材标识申报表；菜单「绿色建筑」。
  **CAD 实测**：满填 85/110 → 二星级（阈值 75）；G1 不满足 → 0 分/不合格/missing G1；
  G3=25、G4=-5 → 25 截断为 20、负数记 0，总分 75；CSV 561 字节；
  申报表 2 行数据、CSV 78 字节；外置指标文件 2 项 → 7/10。
- ⬜ **R5.2 指标版本化**：指标表增加标准名称/版本/生效日期，报告注明版本。
- ⬜ **R5.3 与 at-material 联动**：目录命中项直接生成申报表行。
- ⬜ **R5.4 评分表出图**：二维表 → `at-table` / `at-text` 落图，或 `at-pm` 图框 + PDF。
- ✅ **R5.Z10 装配率（2026-12-07，≈8h）**：`prefabricated-building/rate.lsp`：
  五类权重（竖向/水平/围护/内隔墙/装修）、比例归一（0~1 或百分数）、加权得分、
  等级阈值、未提供类别清单、CSV；`prefabricated-building:ai-rate` / `rate` / `rate-csv`；
  权重/等级可用 `.lsp` 文件整表替换；菜单「装配建筑 → 装配率计算」。
  **CAD 实测**：0.3/0.5/0.8/0.6/0.9 → 55.5%（未达 A 级）；百分数输入同为 55.5%；
  权重覆盖（竖向 1.0、其余 0）→ 50.0%；等级覆盖阈值 50 → 50.0% 判「合格」；
  CSV 155 字节。`atlisp-lint` 0 error。
- ⬜ **R5.Z10b 图层/块名自动统计**：按图层或块名识别构件并自动生成比例。
- ⬜ **R5.2 指标版本化**：指标表增加标准名称/版本/生效日期，报告注明版本。

## 5. 排期与最小切片

| 周 | 批次 | 交付 |
|---|---|---|
| 12-08 ~ 12-12 | R1 收尾 + R2.1 CAD 实测 | 限值校核记录、规则引擎实测 |
| 12-15 ~ 12-19 | R2.3 意见书 + R3.2 审查表 | 一条「检查→意见→出图」链路 |
| 12-22 ~ 12-26 | R4 目录包 | `at-material` 先行版 |
| 12-29 ~ 01-09 | R2.2 消防规则集 | 防火分区/疏散距离 |
| 01-12 ~ 01-16 | R5 装配率/绿建评分 | 先行版 |

最小切片原则：每批先做「一个算例能跑通 + 一条命令能出结果」，再补菜单/出图/文档。

## 6. 完成定义（DoD）

代码：

- [ ] `node atlisp-lint/bin/atlisp-lint --file <pkg>/<f>.lsp` 退出码 0；
- [ ] `bash packages/validate-all.sh <pkg>` 0 error；
- [ ] `--sbcl` 语法校验通过（有 SBCL 时）；
- [ ] 方言红线自查：无 `let/let*`、无 `fboundp`、`wcmatch` 两参、`and/or` 只取 T/nil、
      `entmakex` 无 nil；
- [ ] AI 入口无交互（不 `getpoint`、不弹模态框），失败返回 nil + `princ` 原因；
- [ ] 每个函数三段 docstring + 至少一个可复现示例。

功能与数据：

- [ ] 至少一条真实算例对照手算/规范算例（限值类必须有）；
- [ ] 规则/限值数据与代码分离，可配置、可覆盖；
- [ ] CAD 实测记录（ACAD + ZWCAD 至少各一），真实返回值写进 PLAN 执行记录；
- [ ] 未实测项明确标注「待 CAD 实测」，不写「已验证」。

发布：

- [ ] `pkg.lsp` 版本号 + `README` 命令/AI 入口表更新；
- [ ] 规范数值校核完成（见 §7）后才允许转 stable。

## 7. 风险与决策点

1. **规范数值必须校核**（阻塞发布）。本计划中的体形系数、窗墙比、A 级高度、高宽比
   默认值均为**参考示例**，不同气候区/地方标准（河北 75%、天津 DB29-1、GB55015）
   差异大。处理：数值集中在 `at-arch:energy-limits` / `at-structure:height-limits` /
   `at-structure:ratio-limits`，结构上可整表替换；校核记录写在本文件「9. 校核记录」，
   未校核前 README 只写「示例值」。
2. **「审查」措辞边界**。产品定位为**自检/预审辅助**，输出「提示/建议/不符合项」，
   不出具审查结论；与 `at-validate` 既有口径一致。
3. **条文版权**。只录入数值限值、计算式、规范编号（事实性数据），不整段复制条文。
4. **异形平面窗归属**。当前按「最近外墙段」判定朝向，L 形/圆弧平面可能误判；
   AI 入口允许传 `region` 但不支持逐窗指定，需在 README 说明限制与手工复核方式。
5. **数据来源**。材料设备目录、绿建指标须来自用户/主管部门提供的清单，仓库不内置
   厂商数据；`catalog-sample.csv` 仅为格式示例。
6. **不做清单**：政策拟订、课题立项、资质行政审批、处罚流程——没有图面对象，
   如需要只出文稿/表格模板。

## 8. 执行记录

### 2026-12-07 · R0 ✅

- 新增本文件；`PLAN-INDEX.md` 增加索引；三个包 `PLAN.md` 增加职责映射节；
  生成 9 份 `plans/pending/*.plan`（Z2/Z3/Z5/Z6/Z8/Z9/Z10/Z11/Z12）。

### 2026-12-07 · R1.1 ✅（代码 + CAD 实测）

- 新增 `packages/at-arch/energy.lsp`：朝向换算、墙段/面积统计、窗归属、体形系数、
  窗墙比限值判定、AI 入口、交互命令与超限外窗上色；`at-arch/pkg.lsp` 0.1.2 → 0.1.3。
- 静态验证：`atlisp-lint` 0 error。
- **CAD 实测**（ZWCAD 24.1s via atlisp-mcp `eval_lisp_with_result`，20×10 闭合外墙 +
  4×6 外窗，层高 3、5 层、hebei）：
  - 体形系数 `0.633333`，限值 `0.33`（超限）；
  - 分朝向墙面积 `东 60 / 北 30 / 西 60 / 南 30`；
  - 分朝向窗墙比 `东 0.4 / 北 0 / 西 0 / 南 0`（东向超 0.35）；
  - 违规 2 条（窗墙比 + 体形系数）；超限外窗上色 1 个，组码 62 = 1。
- 实测发现并已修：`:key` 关键字在本方言求值为 nil（改字符串键）、限值表要用点对而非
  多一层列表、形参不能叫 `type`（详见 `packages/AGENTS.md` 方言限制）。
- **待办**：限值表校核（Z2）。

### 2026-12-07 · R2.1 ✅（代码 + CAD 实测）

- 新增 `packages/at-validate/rules.lsp` + `rules-sample.lsp`：6 类规则、自带通配匹配、
  规则文件加载、违规表、中文意见行、CSV 导出、AI 入口与交互命令；
  `at-validate/pkg.lsp` 0.1.1 → 0.2.0。
- 静态验证：`atlisp-lint` 0 error。
- **CAD 实测**（同一环境，构造 2 个 TEXT + LINE + 禁用块）：
  - 5 条规则命中 6 条违规：`TEXT-MIN`、`LAYER`、`LAYER-MISSING`×2（A-WALL 与
    NO-SUCH-LAYER 均不存在）、`BLOCK-DENY`、`TEXT-FORBIDDEN`；
  - `report-rows` 7 行（表头 + 6），列名与内容正确；
  - CSV 写入 415 字节，路径/文件存在性校验通过；
  - 内置规则 `ai-check nil` → 4 行（表头 + TEXT-MIN/BLOCK-DENY/TEXT-FORBIDDEN）；
  - 规则文件不存在 → 回退内置 3 条并 `princ` 提示。
- **待办**：与 `check.lsp` 的配置合并（`check.lsp` 保留兼容）、意见书出图（Z5）。

### 2026-12-07 · R3.1 ✅（代码 + CAD 实测）

- 新增 `packages/at-structure/overlimit.lsp`：A 级高度表、高宽比表、双项判定、
  违规说明、AI 入口、交互命令；`at-structure/pkg.lsp` 0.0.25 → 0.0.26。
- 静态验证：`atlisp-lint` 0 error。
- **CAD 实测**（同一环境）：
  - 框架结构 7 度 55m/15m → A 级限高 `50`，高度超限；高宽比 `3.667 ≤ 6`，超限项 1 条；
  - 框架-剪力墙 7 度 110m/20m → 高度、高宽比均满足，0 条；
  - 8.5 度框架结构 → 限高 `35`；全角「框架－剪力墙」归一后限高 `120`；
  - 7.5 度键归一为 `7`。
- 实测发现并已修：限值表条目要用点对（`("框架结构" . (...))`），否则 `assoc` 取不到值；
  形参 `type` 改名 `stype`。
- **待办**：表值校核、8 度 0.2g/0.3g 区分（当前用 8/8.5 两档）。

### 2026-12-07 · 第二批（Z2 代码 / Z12 / R3.2 / R4.1，代码 + CAD 实测）

**Z2 限值表导入（`at-arch`）**

- 新增 `at-arch:energy-limits-valid-p` / `-set` / `-file` / `-import`，菜单加「导入地区限值表」；
  校核清单 `packages/docs/energy-limits-checklist.md`；`atlisp-lint` 0 error；
  `at-arch/pkg.lsp` 0.1.3 → 0.1.4。
- **CAD 实测**：临时限值文件（demo：3 层 0.55、8 层 0.35、99 层 0.31；南 0.50）
  → 导入返回 `1`，南向窗墙比 `0.5`，5 层体形系数限值 `0.35`；
  非法结构 `(("shape" . (("x" . 1))))` 设置返回 `nil`；河北省原值 `0.45` 不受影响；
  文件 157 字节。导入后清理临时文件。

**Z12 图签规则（`at-validate:rules.lsp`）**

- 新增 `title-block` 规则类型与 `at-validate:attribs` / `at-validate:chars-ok`；
  违规代码 `TB-MISSING` / `TB-EMPTY` / `TB-FORMAT`；样例规则与 README 补充；
  `atlisp-lint` 0 error；`at-validate/pkg.lsp` 0.2.0 → 0.2.1。
- **CAD 实测**：无匹配图框 → `((1 TB-MISSING nil NO-SUCH-* nil))`；
  构造带 ATTDEF 的 `TEST-TK`（NUM=A-123、PROJ 空）→
  `attribs = ((NUM . A-123))`，违规 `TB-EMPTY`（PROJ）+ `TB-FORMAT`（NUM=A-123，长度 5 < 6）；
  合法图签（NUM=A-12345、PROJ=测试工程）→ 0 条违规；
  测试块与插入已清理（PURGE 成功）。

**R3.2 抗震设防审查表（`at-structure`）**

- 新增 `at-structure:seismic-sheet-rows` / `ai-seismic-sheet` / `seismic-sheet-save` /
  交互命令与菜单项；复用 `seismic:amax` / `seismic:period-of-ground-motion`；
  `atlisp-lint` 0 error；`at-structure/pkg.lsp` 0.0.26 → 0.0.27。
- **CAD 实测**：框架 7 度 55/15、场地 II、第一组 → 表头 + 1 行 × 8 列；
  超限项「高度 55 m > A 级限值 50 m」、结论含 `amax=0.08`、`Tg=0.35s`、
  「存在超限项，需按规定进行专项论证」；
  框剪 7 度 110/20 → 「未发现高度/高宽比超限」；CSV 223 字节。临时 CSV 已清理。
- 同日验证 `at-structure:overlimit-csv` 一步判定 + 写 CSV：返回路径，文件 223 字节。

**R4.1 材料设备目录（新包 `at-material`）**

- 新包：`pkg.lsp` 0.0.1、`material.lsp`、`catalog-sample.csv`、`README.md`、`PLAN.md`；
  CSV 目录导入、块名+属性文本匹配、白名单跳过、允许/限制/禁止/未标注/未登记统计、
  报告行、材料表汇总、CSV 导出、AI 入口 `at-material:ai-check`、菜单「材料设备」；
  `atlisp-lint` 0 error。
- **CAD 实测**：示例目录 8 行 + 6 个块（TK-A3 命中白名单被跳过）→
  允许 2 / 限制 1 / 禁止 1 / 未登记 1，命中 4，报告 6 行，材料表 4 行
  （断桥铝合金窗按目录行合并 2 樘），CSV（报告）379 字节；测试块与插入已清理。
  另测 `at-material:ai-report`（别名）与 `at-material:bom (ss catalog)` 非交互入口：
  禁止 1 条、材料表 2 行（数量 1）。

**R5.1 绿色建筑评分（新包 `at-green`）**

- 新包：`pkg.lsp` 0.0.1、`green.lsp`、`README.md`、`PLAN.md`；
  示例指标 10 项（控制 2 / 评分 7 / 加分 1，满分 100 + 加分 10）、等级阈值 60/75/90；
  `at-green:ai-score` / `score-sheet` / `ai-material-decl` / `criteria-load`；
  菜单「绿色建筑」；`atlisp-lint` 0 error、0 warning。
- **CAD 实测**：满填答案 → `85.0 / 110.0`、二星级、阈值 75、missing 空；
  `G1` 置 nil → `0.0`、不合格、missing `(G1)`；
  `G3=25`、`G4=-5` → 截断 20、负数 0，总分 `75.0`；
  评分 CSV 561 字节、申报表 CSV 78 字节；外置指标文件（2 项）→ `7.0/10.0`。
  临时文件已清理。

**R1.2 节能登记表/专篇（`at-arch`）**

- 新增 `at-arch:ai-energy-form` / `energy-form-values` / `ai-energy-brochure` /
  `energy-brochure-write`，交互 `energy-form` / `energy-brochure`，菜单两项；
  `at-arch/pkg.lsp` 0.1.4 → 0.1.5；`atlisp-lint` 0 error。
- **CAD 实测**：构造 9 属性登记表块（地区/层数/体形系数/限值/四向窗墙比/结论）→
  `written 9`、`missing nil`，属性回读值正确（0.633 / 0.33 / 0.4 / 0.1 / 0.2 / 0.2）；
  专篇 10 行，落图 10 个 TEXT（字高 3.0）；测试块与文字已清理。

**R5.Z10 装配率（`prefabricated-building`）**

- 新增 `rate.lsp`、`PLAN.md`；`pkg.lsp` 0.1.0 → 0.1.1、`:FILES` 加 `"rate"`；
  菜单「装配建筑」加「装配率计算」「装配率权重/等级」；`atlisp-lint` 0 error。
- **CAD 实测**：默认权重 0.3/0.5/0.8/0.6/0.9 → `55.5%`（未达 A 级），明细 7 行；
  百分数输入 30/50/80/60/90 → 同样 `55.5%`；
  权重覆盖（竖向 1.0、其余 0）+ 竖向 0.5 → `50.0%`；
  等级覆盖阈值 50 → `50.0%` 判「合格」；CSV 155 字节；临时文件已清理。

**R2.2 消防规则集（`at-validate/fire.lsp`）**

- 新增 `fire.lsp`；`pkg.lsp` 0.2.1 → 0.3.0、`:FILES` 加 `"report" "fire"`；
  菜单「消防审查」；`atlisp-lint` 0 error。
- **CAD 实测**：2400/2800 m² 防火分区 → 1 条 `FIRE-AREA`；25/45 m 疏散 →
  1 条 `FIRE-EGRESS`；车道 3.5/3.8/9 → `FIRE-ROAD-W`/`H`/`TURN` 3 条；
  4.5/4.2/13 → 0 条；闭合车道包围盒宽度 4.5/3.5 m 识别正确；CSV 375 字节；
  测试图元与临时文件已清理。

**R2.3 意见书出图（`at-validate/report.lsp`）**

- 新增 `report.lsp`；菜单加「意见书出图」；`atlisp-lint` 0 error。
- **CAD 实测**：4 行报告（表头 + 3 违规）→ 表格 46 个图元、内置 A3 图框 10 个图元，
  范围 420×297；`plot:ai-pdf` 在当前环境报错后自动回退 `plot:to-pdf`，
  PDF 16135 字节；测试图元与 PDF 已清理。
- 注意：测试中误用 `entsel` 导致 CAD 进入等待输入，最终用 `send_esc`/`cad_kill`
  重建文档；后续 CAD 测试脚本禁止使用 `entsel`/`getpoint` 等交互函数。

**2026-12-07 · Z5/Z6 完善**

- 表格支持任意列（不再写死 8 列），消防 5 列意见书可复用同一套表格/图框/PDF。
- `at-validate:fire-road-radius`：从 LWPOLYLINE 的 bulge 反算最小转弯半径；
  半径 12000 mm / bulge 0.4142 → `12.0 m`。
- 新增 `at-validate:ai-fire-sheet` / `fire-check-sheet`：消防检查 → 消防设计自检意见书
  → 可选 PDF；菜单「消防审查 → 消防意见书」。
- **CAD 实测**：5 列 6 行消防意见书 → 43 个表格图元 + 10 个图框图元，范围 420×297；
  测试图元已清理。`at-validate` 版本 0.3.0 → 0.3.1。

## 9. 校核记录（规范数值）

| 表 | 当前值来源 | 状态 | 校核人/日期 |
|---|---|---|---|
| `at-arch:energy-limits` 体形系数 | JGJ26-2018 常用档（≤3/4-8/≥9 层） | ⬜ 待校核 | — |
| `at-arch:energy-limits` 窗墙比 | 南北东西分向常用档（南 0.45/北 0.30/东西 0.35） | ⬜ 待校核 | — |
| `at-structure:height-limits` A 级高度 | GB50011 现浇结构常用档 | ⬜ 待校核 | — |
| `at-structure:ratio-limits` 高宽比 | GB50011 常用档 | ⬜ 待校核 | — |
| `prefabricated-building:rate-weights` 五类权重 | 行业常用权重（30/30/15/10/15） | ⬜ 待校核 | — |
| `prefabricated-building:rate-levels` 等级阈值 | 示例 60/75/90 | ⬜ 待校核 | — |
| `at-green:criteria` 指标/分值/阈值 | 示例 10 项、满分 100+10、60/75/90 | ⬜ 待校核 | — |
| `at-validate:fire-rules` 分区/疏散 | 示例 2500/2500/1000 m²、40/40/30 m | ⬜ 待校核 | — |
| `at-validate:fire-rules` 消防车道 | 示例 4.0 m / 4.0 m / 12 m | ⬜ 待校核 | — |

校核方式：对照现行标准原文逐项填表 → 在本表记「✅ 日期/依据版本」→ 同步更新函数 docstring
与 README，去掉「示例」字样。

## 附：与现有计划的关系

- 本计划是**领域驱动**（住建局职责），与论坛需求驱动（`ai-forum`）、产品复现驱动
  （iMini/SLdesign）、平台化（`feature-plan-20261130.md`）并列，不互相替代。
- 冲突时优先级：P0 缺陷修复 > 本计划 P0（Z1/Z4/Z7）> 论坛 S 级 > 本计划 P1 > P2。
- 所有条目通过 `plans/pending/*.plan` 进入 worker，不手工改 `automation/schedule.json`。
