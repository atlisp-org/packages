# 好逐易官网对齐开发计划（2026-12-25 制定）

> 来源：`/home/vitalgg/www/haozhuyi.ltd/`
> （`index.html`、`smart-building.html`、`smart-construction.html`、`README.md`、
> `worker/topics.json`、`worker/solutions.json`、`worker/README.md`、
> `web/insights/` 已发布 32 页含 4 个分类、`web/solutions/` 已发布 19 页含 4 个分类）。
> 对象：`~/atlisp/packages`（@lisp 应用包仓库）。
> 时间：2026-12-26 ~ 2027-02-27（9 周），总量约 185h；P0/P1 优先，P2 可顺延。
> 口径：本计划把官网对外表达的**服务能力 / 知识库产品 / 三类案例 / 两条业务线 /
> 内容选题**翻译成 CAD 包侧可验收的开发条目；不是官网文案修改计划，不替代
> `agent` / `mcp-server` / `server` / `atlisp-dwg-kb` 的平台侧计划。

---

## 0. 执行摘要

官网的主线是：

> **图纸数据（DWG/BIM）→ 结构化治理 → 审图/合规/知识库 → 数字交付与业务系统**；
> 两条业务线（智能建筑、智能建造）共用 CAD 数据底座；三类案例分别落在
> 装配式深化数据、PLM/交付流程、AI+CAD 合规分析。

`packages` 当前已有相当基础：`at-bim`（2D→3D/IFC）、`at-digital`（JSON 交付）、
`at-validate`（规则/关系/意见书/消防/引导审查）、`at-proxy`（天正代理还原）、
`at-library`+`std-details`（图库/标准节点/合规审查）、`at-elec/hvac/wsad/arch/
interior/hotel`（专业绘图）、`prefabricated-building`（装配式详图/装配率）。
但与官网对外能力的缺口在四个方向：

| 方向 | 官网表述 | 当前状态 | 本轮补法 |
|---|---|---|---|
| 图纸治理与 AI 审图 | DWG 深度解析、图层/图块/文字/标注/图签/外部参照、解析风险诊断、双轨校验 | `at-digital` 只导出浅层图元；`at-proxy` 只统计/还原文字；`at-validate` 规则偏开发自检 | **P0** `at-digital` 深度抽取+质量、`at-proxy` 风险报告、`at-validate` 治理规则包 |
| 图纸知识库数据供给 | 图纸元数据、知识图谱、自然语言找图、MCP/REST | 图谱/本体核心在 `atlisp-dwg-kb/server/agent`，包侧缺稳定、可版本化的抽取契约 | **P0** 固化 JSON schema 与字段口径，给 KB/MCP/REST 提供 CAD 侧数据入口，不重做图谱 |
| BIM / 智能建造 / 数字交付 | BIM 施工深化、碰撞、4D、场地布置、竣工交付、设备台账 | `at-bim` 有 3D/IFC/碰撞骨架但无进度/4D；`at-digital` 无交付包；`prefabricated-building` 无生产 BOM/状态 | **P1** `at-bim` 进度+碰撞报告、`prefabricated-building` BOM/状态、`at-digital` 交付包、P2 `at-site` |
| 智能建筑 / 版本 / 案例 | 家庭楼宇小区办公点位、设备台账、场景联动；图纸版本/复用；三类案例可演示 | 专业图纸包多，但无智能建筑点位/台账包；`at-pm` 有图签属性能力但无版本审计输出 | **P1** 新包 `at-bms`、`at-pm` 版本元数据、案例演示脚本与回归 |

**本轮硬优先级**：

1. **P0（12-26 ~ 01-16）**：`at-digital` 深度抽取/批量/质量 → `at-proxy` 风险诊断 →
   `at-validate` 治理规则包 → `at-library/std-details` 复用与标准节点元数据。
2. **P1（01-19 ~ 02-13）**：`prefabricated-building` BOM/状态 → `at-bim` 4D/碰撞报告 →
   `at-digital` 数字交付包 → 新包 `at-bms` 智能建筑点位/设备台账。
3. **P1/P2（02-09 ~ 02-27）**：`at-pm` 版本审计 → `at-site` 施工总平面（P2 最小切片）→
   三类官网案例脚本/演示与双 CAD 回归。

**明确不做（保持包/平台边界）**：

- 不在 `packages` 重做 OWL/RDF/SPARQL 图谱、Web 知识库、企业权限审计、云平台接口：
  分别归 `atlisp-dwg-kb`、`server`、`agent`、`mcp-server`、`kb-semantic`。
- 不做施工机器人硬件选型/调度、智慧工地视频/IoT/环境监测、楼宇自控控制器协议对接：
  这是官网服务与平台层能力，包侧只提供 CAD 点位/台账/数据导出。
- 不重复造通用绘图工具和既有 `at-*` 能力；新包必须满足「完整任务 + 菜单/资源/
  AI 无交互入口」的归属规则（`docs/@lisp/库与包归属规则.md`）。

---

## 1. 官网内容分析

### 1.1 页面与对外主张

| 页面/栏目 | 关键表述（摘要） | 对 packages 的启示 |
|---|---|---|
| 首页 · 三个方向 | 智改数转网联 / 研发设计 / 人工智能；设计数据走出图纸进入生产采购运营 | 交付数据必须能结构化导出到平台/外部系统，不能只停在图面 |
| 首页 · 四项能力 | 建筑 EPC 及 BIM；传统图纸梳理与 AI 化；CAD/PLM 二次开发；AI+CAD 智能体 | BIM/图纸治理/插件开发/AI 入口四条线都要有可调用能力 |
| 首页 · 图纸知识库面板 | DWG 深度解析（图层/图块/文字/尺寸/图签/Xref）、图纸知识图谱、自然语言找图、双轨智能校验、解析风险诊断、MCP/REST | 包侧必须输出稳定的抽取/风险/审计 JSON；图谱/API 在外部仓库 |
| 首页 · 案例 01 | 装配式构件深化提取与生产管理软件 | `prefabricated-building` 补构件 BOM、生产状态、交付数据 |
| 首页 · 案例 02 | PLM 关键环节自动化执行 | `at-pm` + `at-digital` 提供图纸元数据/版本/交付数据接口 |
| 首页 · 案例 03 | C 端 AI+CAD 智能体：绘图辅助 + 自动合规分析 | `at-validate` 规则/意见书 + `at-proxy` 风险 + 所有 `ai-*` 无交互入口 |
| 智能建筑页 | 家庭/楼宇/小区/办公；需求梳理、点位设计、系统集成、运维、能耗/空间分析；BIM 点位对齐 | 新包 `at-bms`：从 CAD 块/属性提取点位表、设备台账、场景矩阵 |
| 智能建造页 | BIM 施工深化、碰撞、场地布置、4D、工程量；智慧工地；施工机器人；数字化竣工交付 | `at-bim` 补进度/碰撞/4D 元数据；`at-site` 做场地布置；`at-digital` 做交付包 |
| Worker 内容 | 洞察选题 21 条（智能建造 7、CAD 与 AI 5、企业数字化 5、智能建筑 4）；解决方案选题 21 条（智能建造 7、智能建筑 6、CAD 与 AI 5、企业数字化 3） | 内容选题即市场教育方向；对应包能力应优先覆盖 CAD 与 AI / 智能建造 / 智能建筑 |
| Worker 发布状态 | 已发布洞察 32 页、解决方案 19 页（各含 4 个分类页） | 官网可持续产出方案页；包侧应提供可演示、可复现的 CAD 能力，不只做文档 |

### 1.2 从官网提炼的 10 个 CAD 包侧需求

| 编号 | 需求 | 主要对应包 | 优先级 |
|---|---|---|---|
| D1 | DWG 深度结构化抽取（图层、块/外部参照、文字、标注、图签、代理摘要） | `at-digital` | P0 |
| D2 | 图纸数据质量检查与评分（空属性/重复块/图层规范/命名规范） | `at-digital` / `at-validate` | P0 |
| D3 | 解析风险诊断（天正代理、未知实体、可还原比例、待审清单） | `at-proxy` | P0 |
| D4 | 图纸治理规则包（图层、块名、字高、标注样式、图签/版本）与结构化报告 | `at-validate` | P0 |
| D5 | 图纸知识库数据契约（版本化 JSON、批量导出、离线队列、来源/哈希） | `at-digital` | P0/P1 |
| D6 | 标准图库/标准详图的重复识别、推荐、审查状态与版本元数据 | `at-library` / `std-details` | P1 |
| D7 | 装配式构件深化 BOM、生产状态、交付导出 | `prefabricated-building` | P1 |
| D8 | BIM 4D/进度元数据、碰撞报告、施工总平面布置（P2） | `at-bim` / 新 `at-site` | P1/P2 |
| D9 | 数字化竣工交付包（图纸 JSON + IFC + BOM + 审查报告 + 清单/哈希） | `at-digital` / `at-bim` | P1 |
| D10 | 智能建筑点位表/设备台账/场景联动矩阵；图纸版本/修订审计 | 新 `at-bms` / `at-pm` | P1 |

---

## 2. 现状能力矩阵（代码证据，2026-12-25）

| 官网能力 | 现有代码证据 | 已有程度 | 主要缺口 | 计划条目 |
|---|---|---|---|---|
| DWG 深度解析 | `at-digital`：`entity-record`/`drawing-record`/`ai-export`/`ai-push`（含内置 JSON 兜底编码器）；`at-validate:attribs` | 浅层图元级 | 缺图层表/块定义/Xref/标注样式/图签/外部参照；缺批量与质量评分 | W1.1 |
| 解析风险诊断 | `at-proxy`：`class-summary`/`class-report`、`ai-convert`、`ai-purge`、205 条代理实测 203 条还原 | 统计+文字还原 | 缺风险分级、类别中文名、未知实体/失败原因清单、JSON 报告 | W1.2 |
| 双轨智能校验/审图 | `at-validate`：规则引擎 6 类 + 关系规则 4 类 + 图签 + 消防 + 意见书 PDF + 引导审查 | 规则底座完整 | 缺图纸治理规则包（图层/块/标注/版本）与统一 JSON 报告；视觉模型轨在外部 | W1.3 |
| 图纸知识库数据源 | `at-digital` JSON + `server` `/api/digital/deliver` 规划；`mcp-server` library/audit/BIM 工具；`atlisp-dwg-kb` | 有接口雏形 | schema 字段口径未版本化；缺批量/离线/哈希；图谱本体不在 packages | W1.1/W2.3 |
| 标准件/详图复用 | `at-library`：24,699 在线符号、多根目录、元数据、采集、`audit.lsp` 合规审查/一键替换；`std-details` 标准节点库 | 检索/插入/审计 | 缺重复块识别、复用推荐、企业库版本；标准节点缺 review/version 元数据 | W1.4 |
| EPC/BIM 技术服务 | `at-bim` v0.6.0：墙柱梁板门窗楼梯、楼层、PSet、工程量、JSON、IFC4、天正 DXF 导入、批 DWG→IFC、碰撞骨架；`at-arch/at-structure/at-stat` | 建模/导入/IFC 强 | 无进度/4D 元数据；碰撞无结构化报告；无施工场地布置；无 IFC 回读 | W2.2/W2.4 |
| 装配式生产管理 | `prefabricated-building`：详图/梁板/装配率/提料表；`at-bim` PSet/IFC | 二维详图+计算 | 无构件 BOM/唯一编号/生产状态/发运/交付 JSON | W2.1 |
| 数字化竣工交付 | `at-digital`：实体 JSON 导出/上传；`at-bim:ai-export-twin` 孪生 JSON；`at-pm` 图签/签名/打印 | 单点导出 | 无交付包 manifest/清单/哈希/校验/离线队列；无设备台账/质量记录接口 | W2.3 |
| CAD/PLM 自动化 | `at-pm`（子模块）：图框/目录/签名/批量打印；`at-digital` 可作 PLM/平台数据入口；`base`/`dev-tools` 工具链 | 图纸管理 | 图签版本/修订字段无统一抽取与审计；PLM 连接器在 `server` | W3.2 + 外部 |
| 智能建筑点位/台账 | `at-elec`（回路/负荷/设备统计）、`at-hvac`、`at-wsad`、`at-arch`、`at-interior`、`at-hotel` | 专业绘图与统计 | 无智能建筑点位表/设备台账/场景矩阵/能耗点位汇总 | W3.1 |
| AI+CAD 智能体 | 既有大量 `ai-*` 无交互入口（`at-bim`/`at-validate`/`at-proxy`/`at-library`/`at-select` 等）；`mcp-server` 330+ 工具 | AI 入口较广 | 新功能需统一补齐 docstring/README/AI 表；治理/交付 schema 未给 agent 专用入口 | W0.2 + 各 W |

---

## 3. 开发原则与跨仓边界

1. **一条主线**：所有新功能都服务于「图纸数据可计算 → 可审查 → 可交付 → 可复用」；
   每个任务至少给出一个 `ai-*` 无交互入口 + 一个菜单/命令入口（需要交互时）。
2. **契约先行**：对 KB/平台/agent 暴露的 JSON 一律**向后兼容、字段可增不可改**；
   版本字段写入顶层（如 `schema`/`schema_version`/`generated`），新增字段在本文档
   与对应包 README 中登记。跨仓消费者：`server/api/digital`、`agent`、`mcp-server`、
   `atlisp-dwg-kb`、`3d-viewer`。
3. **不重复造**：通用原子函数进 `lib/src`；包只做完整任务；跨包调用用懒加载
   `(if (null at-x:fn) (require 'at-x:*))`，不形成硬依赖环。
4. **方言与兼容**：遵守 `AGENTS.md` 方言限制（无 `let`、无 `fboundp`、按键名/通配符
   跨 CAD 兼容、`@:set-config` 不存 nil 等）；ActiveX/命令用 `vl-catch-all-apply` 保护；
   不弹模态框、不阻塞命令行。
5. **数据安全**：默认只写本地文件；上传必须显式传 URL/token 或配置；
   不打印 token/敏感属性；交付包记录来源、时间、文件哈希。
6. **验收方式**：`atlisp-lint` 0 error；`./validate-all.sh <pkg> --no-audit`；
   每个新入口在 CAD 中真机 eval 验证（MCP `eval_lisp_with_result`），测试图元/图层清理干净；
   至少覆盖 AutoCAD 24.1s 与 ZWCAD（跨 CAD 回归放各阶段末）。
7. **跨仓分工**：
   - `packages`：CAD 侧抽取、审查、建模、交付打包、智能建筑/施工数据入口。
   - `lib`：通用 JSON/HTTP/表/几何/事务等原子函数（经审查再提取）。
   - `server`：`/api/digital/deliver`、交付查询、知识库/平台接口。
   - `agent`/`mcp-server`：把新 `ai-*` 暴露为 MCP 工具与智能体工具。
   - `atlisp-dwg-kb`/`kb-semantic`：OWL/RDF/SPARQL、向量检索、自然语言找图、权限。
   - `3d-viewer`：孪生/进度/交付可视化。

---

## 4. 阶段路线图

| 阶段 | 时间 | 目标 | 条目 | 估算 |
|---|---|---|---|---:|
| P0 基线与契约 | 12-26 ~ 12-31 | 能力矩阵、AI/JSON 契约、案例验收基线 | W0.1~W0.3 | 8h |
| P1 图纸治理与审图 | 01-02 ~ 01-16 | 深度抽取、风险诊断、治理规则、图库复用 | W1.1~W1.4 | 48h |
| P2 BIM/装配式/交付 | 01-19 ~ 02-06 | BOM/状态、4D/碰撞、交付包、场地布置 | W2.1~W2.4 | 56h |
| P3 智能建筑与案例收口 | 02-09 ~ 02-27 | `at-bms`、版本审计、三类案例演示与回归 | W3.1~W3.3 | 36h |
| P4 后续池 | 02-27 之后 | 城市体检适配、KB 安全过滤、PLM 深连接、IFC 回读等 | 见 §8 | 按需 |

> 总估算约 148h（W2.4 `at-site` 为 P2 最小切片；若裁剪 P2 则约 134h）。
> 各条目可并行，但 W1.1 的 schema 是 W2.3/W3.3 的前置；W1.3 依赖 W0.2 的规则口径。

---

## 5. 任务明细

### W0 · 基线与契约（12-26 ~ 12-31，≈8h）

**W0.1 计划落地与索引（2h，P0）**
- 产出：本文件 `docs/feature-plan-20261225-haozhuyi.md`；`PLAN-INDEX.md` 增加入口。
- 验收：链接可点；不改变既有 `PLAN.md`/`plans/pending` 状态。

**W0.2 AI 入口与 JSON 契约盘点（4h，P0）**
- 范围：`at-bim`、`at-digital`、`at-validate`、`at-proxy`、`at-library`、`std-details`、
  `prefabricated-building`、`at-pm`、`at-elec`、`at-hvac`、`at-wsad`。
- 产出：`docs/haozhuyi-ai-contract-20261225.md`：列出已有 `ai-*` 函数、参数、返回、
  README 是否登记、lint 状态；列出 JSON schema 字段/版本与消费方。
- 验收：每包至少 1 个可被 MCP 调用的无交互入口；缺 README/AI 表的列成 W1~W3 子项。

**W0.3 三类案例验收算例基线（2h，P0）**
- 产出：`docs/haozhuyi-demo-cases.md` 初稿：案例 01 装配式、案例 02 PLM/交付、
  案例 03 AI 审图；每例给出输入图元/文件、调用代码、期望返回值。
- 验收：算例不依赖交互式 `entsel/getpoint`；可被 W3.3 脚本复用。

### W1 · 图纸治理与 AI 审图（01-02 ~ 01-16，≈48h）

**W1.1 `at-digital` 深度抽取 + 数据质量（16h，P0）**
- 官网对应：知识库面板「DWG 深度解析」、能力 02「传统图纸梳理与 AI 化」、解决方案
  `cad-drawing-knowledge-base` / `dwg-data-governance`、洞察 `dwg-knowledge-base`。
- 文件：`at-digital/digital.lsp`（保留现有 `ai-export`/`ai-push`/`summary`），新增
  `extract.lsp`、`quality.lsp`、`batch.lsp`（或按最终规模合并；`:FILES` 登记）。
- 新增接口（建议）：
  - `at-digital:ai-extract (ss opts)`：返回 enriched alist，保留现有顶层字段
    `schema/generated/drawing/count/summary/entities`，追加：
    - `drawing_meta`: DWGNAME/DWGPREFIX/ACADVER/当前图层/单位/日期；
    - `layers`: 图层名、颜色、线型、线宽、冻结/锁定/开关；
    - `blocks`: 块定义名、块内图元数、是否外部参照、块参照计数；
    - `xrefs`: 外部参照名、路径、状态；
    - `title`: 图签块名与属性（工程名/图号/版次/日期/专业，按属性标签关键词匹配）；
    - `dimensions`: DIMENSION 样式/类型/测量值/文字覆盖汇总；
    - `text_stats`: TEXT/MTEXT 内容/样式/字高统计（可选详细列表）；
    - `quality`: 空属性数、重复块名、未知块/代理摘要、图层命名异常、质量分 0~100。
  - `at-digital:ai-export-rich (ss path)`：导出 `atlisp.digital.v1` 兼容 JSON；
  - `at-digital:ai-export-dir (dir out-dir opts)`：目录批量 DWG→JSON（复用
    `at-bim` 批处理/AccoreConsole 模式；无外部执行器时返回失败清单，不静默成功）；
  - `at-digital:ai-quality-summary (ss)`：只返回质量检查摘要/问题列表；
  - `at-digital:quality-check` 交互入口 + 菜单「数字化交付 → 数据质量检查」。
- 验收：
  - 构造含 2 图层（1 个命名异常）、2 块定义/1 外部参照、文字/标注/图签的图纸，
    `ai-extract` 返回上述字段且 JSON 可解析；旧 `ai-export` JSON 字段不消失；
  - 批量 2 个 DWG 输出 2 个 JSON；不存在的目录/输入返回 nil + princ 原因；
  - `ai-quality-summary` 对空图/异常图不报错；`vl-load-com`/无 `json:encode` 环境仍可用兜底编码器；
  - lint 0 error；CAD 实测记录写入 PLAN/README。
- 风险：字段过多影响性能 → 提供 `opts` 裁剪（如 `detail` 开关）；大图分批 `sslength`。

**W1.2 `at-proxy` 解析风险诊断（10h，P0）**
- 官网对应：知识库面板「解析风险诊断：天正代理对象与未知实体，输出风险等级与待审清单」。
- 文件：`at-proxy/at-proxy.lsp`、`menus.lsp`；版本 0.1.1 → 0.2.0。
- 新增：
  - 配置 `@proxy:class-names`：常见 90/91/94 类别 → 中文名/说明（如单行文字、多行/块内、
    图框/表格等，按已知实测表整理，未知显示原始编号）；
  - `at-proxy:ai-risk-report (opts)`：扫描全图/选择集，返回 alist：
    `total / by_class(类别 名 数量 可还原 失败) / reconstructable / failed /
    unknown_entities(类型 数量 建议) / risk_level(low/medium/high) / review_list(句柄 类别 原因 建议)`；
  - `at-proxy:ai-risk-json (opts)`：同上 JSON 串（供 KB/MCP）；
  - `at-proxy:risk-report` 交互命令 + 菜单「代理图形 → 解析风险诊断」；
  - 未知实体识别：对代理之外的非常规/未入库实体类型按白名单统计（白名单可配置，
    默认覆盖常用 LINE/ARC/CIRCLE/LWPOLYLINE/POLYLINE/TEXT/MTEXT/DIMENSION/INSERT/
    HATCH/SPLINE/ELLIPSE/SOLID/3DFACE/VIEWPORT 等），输出数量和句柄示例。
- 验收：
  - 用已有代理样本图/合成图验证：无代理返回 `total=0`、`risk_level="low"`；
    有代理按类别统计正确；`reconstructable + failed = total`；
  - JSON 可解析；`review_list` 不超过配置上限（默认 100）并截断提示；
  - 现有 `ai-convert`/`ai-purge`/`class-report` 行为不变；lint 0 error；CAD 实测。

**W1.3 `at-validate` 图纸治理规则包与统一报告（12h，P0）**
- 官网对应：双轨智能校验的结构化证据侧、AI 辅助审图方案、DWG 数据治理方案、
  AI 审图洞察；案例 03「自动合规分析」。
- 文件：新增 `at-validate/governance.lsp`（`:FILES` 登记），版本 0.3.3 → 0.4.0；
  复用 `rules.lsp`/`relation.lsp`/`report.lsp`，不改现有默认规则行为。
- 新增：
  - 规则类型扩展（在 `rules.lsp` 分发，字符串键规则文件）：
    `layer-pattern`（命名/前缀/大小写/必含层）、`block-library`（块名必须命中
    `at-library` 图库/标准节点或允许清单）、`dim-style`/`dim-scale`、`text-height` 已有、
    `title-version`（图签版次/日期/图号）、`entity-in-layer`、`empty-attribute` 等；
  - `at-validate:ai-governance-check (opts)`：`opts` 支持 `rules`（规则表/路径）、
    `ss`（选择集）、`include-proxy`、`include-quality`；返回
    `(("summary" . ...) ("violations" . rows) ("score" . n) ("by_rule" . ...))`；
    `include-proxy` 时懒加载 `at-proxy:ai-risk-report`，`include-quality` 懒加载
    `at-digital:ai-quality-summary`，未安装则跳过并标注；
  - `at-validate:ai-governance-json (opts)`：JSON 串（供 KB/MCP/报告）；
  - `at-validate:ai-governance-sheet (opts pt pdf)`：复用现有意见书表格/图框/PDF 出图；
    修复/补齐多页意见书若当前只有单页，则按 `ai-report-sheet` 能力分批；
  - 交互 `at-validate:governance-check` + 菜单「图审引导 → 图纸治理检查」；
  - 内置示例规则 `governance-sample.lsp`（图层命名、图签必填、字高、块名规则示例，
    数值仅示例，不冒充规范强条）。
- 验收：
  - 构造 4 类违规：异常图层名、未入库块、字高超限、图签缺版次/日期非法；规则逐条命中；
    `score` 单调下降；`include-proxy` 在无代理图不报错；JSON 可解析；
  - `ai-check`/`ai-relation-check`/`ai-fire-check`/`ai-check-sheet` 回归不变；
  - CAD 实测；lint 0 error。

**W1.4 `at-library` 复用推荐与 `std-details` 节点元数据（10h，P1）**
- 官网对应：图纸复用与标准详图库方案、多项目图纸复用洞察；现有 `at-library`
  24,699 符号/本地库/元数据/合规审查与 `std-details` 标准节点库。
- 文件：`at-library/audit.lsp`（或新增 `reuse.lsp`）、`at-library/catalog.lsp`；
  `std-details/std-catalog.lsp`、`std-details/std-details.lsp`；版本小步递增。
- 新增：
  - `at-library:ai-duplicate-blocks (ss tol)`：按块名规范化 + 包围盒/图元签名/属性
    统计重复/近似块（返回 `((名1 名2 相似度 依据) ...)`）；`at-library:ai-recommend-block (name)`
    返回本地/元数据/标准节点建议（含 `standard-candidate` 标注）；
  - `at-library:ai-reuse-report (ss)`：当前图块使用 TopN、未入库/可替换/复用率；
  - `std-details`：目录项增加可选元数据（`review-status` candidate/reviewed/approved、
    `version`、`source`、`keywords`），`std:search` 支持按状态/关键词过滤；
    `std:export-catalog (path)` 输出 JSON/CSV 供图库/知识库；保持旧目录行兼容。
- 验收：
  - 两个同名不同几何/同几何不同名块能识别为候选；`ai-reuse-report` 对空图返回 nil；
  - `std:list/std:find/std:insert` 旧调用兼容；状态过滤命中正确；
  - CAD 实测；lint 0 error。

### W2 · BIM / 智能建造 / 数字交付（01-19 ~ 02-06，≈56h）

**W2.1 `prefabricated-building` 构件 BOM 与生产状态（12h，P1）**
- 官网对应：案例 01「装配式构件深化提取与生产管理软件」、解决方案
  `prefab-data-collaboration`、洞察 `prefab-component-data`。
- 文件：新增 `prefabricated-building/prefab-data.lsp`（`:FILES` 登记），版本 0.1.1 → 0.2.0。
- 新增：
  - `prefabricated-building:ai-prefab-bom (ss opts)`：按块/图层/属性约定提取构件记录：
    `构件编号/类型/规格/楼层/区域/数量/体积或面积/重量/备注`；去重/编号唯一性检查；
    无有效构件返回 nil；
  - `prefabricated-building:ai-prefab-status-set (ents status)` 与 `ai-prefab-status-get (ents)`：
    把生产状态（待产/在生产/已检/入库/发运等，可配置）写入 XData/属性并读回；
  - `prefabricated-building:ai-prefab-export (path)`：导出 `atlisp.prefab.v1` JSON/CSV
    （含构件 BOM + 状态 + 汇总），可被 W2.3 交付包引用；
  - 交互 `prefab-bom` / `prefab-status` + 菜单「装配式 → 构件BOM/生产状态」。
- 验收：
  - 构造 5 个构件（含 1 个重复编号）返回 5 行并报重复；`status-set` 后 `get` 读回一致，
    重新打开/重生成图元不丢（XData）；导出 JSON 可解析、汇总数量/重量与手算一致；
  - 旧 `rate.lsp`/`gen-detail.lsp` 行为不变；CAD 实测；lint 0 error。

**W2.2 `at-bim` 进度/4D 元数据与碰撞报告（16h，P1）**
- 官网对应：智能建造页「BIM 施工深化、场地布置、4D 进度、工程量」；解决方案
  `bim-construction-deepening` / `bim4d-solution`；`at-bim` 现有 3D/PSet/IFC/check。
- 文件：`at-bim/io.lsp`、`check.lsp`、`pset.lsp`、`ifc-write.lsp`、`ifc-core.lsp`
  （或新增 `progress.lsp`、`clash-report.lsp`）；版本 0.6.0 → 0.7.0。
- 新增：
  - 进度字段：`at-bim:ai-progress-set (id fields)` / `ai-progress-get (id)` /
    `ai-progress-list (filter)`：把 `phase`（施工阶段/分区）、`planned-start/end`、
    `status`（未开始/进行中/完成）、`percent` 写入构件语义（LData/PSet），并在 JSON
    导出中包含；IFC 导出写 `Pset_ConstructionProgress`（或扩展 PSet）且保持 IFC
    schema/EXPRESS 校验 0 error；提供按状态/阶段统计的 `ai-progress-report`；
  - 碰撞报告：在现有 `at-bim:ai-clash` 数据基础上新增
    `at-bim:ai-clash-report (level opts)`，返回/导出结构化行（构件 A/B、楼层、重叠体积/
    包围盒、建议动作）为 JSON/CSV（可选 HTML 简单清单），不修改模型；
  - 交互入口 + 菜单「BIM → 进度设置/碰撞报告」。
- 验收：
  - 两个重叠构件与两个不重叠构件：`ai-clash-report` 只报 1 对并含 handle/楼层层/体积；
    JSON/CSV 可解析；
  - `progress-set` 后 `progress-get/list` 读回一致，JSON 导出含字段；
    `at-bim:ai-ifc-selftest` / IfcOpenShell 校验仍 0 error；旧接口回归；
  - CAD 实测；lint 0 error；跨 CAD（AutoCAD/ZWCAD）至少冒烟一次。

**W2.3 `at-digital` 数字化竣工交付包（14h，P1）**
- 官网对应：智能建造页「数字化竣工交付：竣工模型、设备台账、质量记录、运维数据交接」；
  解决方案 `digital-handover`；`at-digital` backlog 的批量/离线/统一编码。
- 文件：新增 `at-digital/handover.lsp`、`at-digital/queue.lsp`（`:FILES` 登记）；
  `pkg.lsp` 版本 0.1.x；与 `server/api/digital` 约定 manifest schema。
- 新增 schema `atlisp.handover.v1`：
  - `manifest.json` 字段：`schema`、`generated`、`project`、`drawings[]`
    （dwg、discipline、revision、digital_json、ifc、hash）、`artifacts[]`
    （type/path/hash）、`reports[]`（审查/风险/质量）、`bom[]`、`summary`；
  - `at-digital:ai-handover-build (opts dir)`：收集/生成交付包（lazy 调 `at-bim`
    IFC、`at-validate` 报告、`prefabricated-building` BOM；未安装项记入 `skipped` 并在
    manifest 标注，不静默成功）；写 manifest + 文件 SHA256（LISP 内实现或复用 lib）；
  - `at-digital:ai-handover-verify (dir)`：校验文件存在/哈希/必填字段，返回报告；
  - `at-digital:ai-queue-add (payload)` / `ai-queue-flush (url token)`：本地离线队列
    （导出目录下 JSONL/单文件队列，记录 last error；上传成功出队，失败保留）；
  - `at-digital:handover-build`/`handover-verify` 交互 + 菜单「数字化交付 → 竣工交付包」。
- 验收：
  - 构造含 1 图层/2 构件的图，生成交付目录：manifest JSON 可解析，列出 digital JSON/
    IFC（若 at-bim 可用）/报告/BOM（若有），`verify` 返回 OK；篡改任一文件后 `verify`
    返回失败及差异；无 `at-bim` 时跳过 IFC 并标注；
  - 离线队列：断网/无效 URL 入队并保留；恢复后 flush 成功出队；
  - 旧 `ai-export/ai-push` 行为不变；CAD 实测；lint 0 error。

**W2.4 新包 `at-site` 施工总平面布置（P2 最小切片，14h，可顺延）**
- 官网对应：智能建造页「场地布置与 4D 进度模拟」、施工总平面/智慧工地数据底座。
- 定位：完整施工总平面布置任务（菜单/配置/出图/统计/AI 入口），不依赖 BIM 深度数据；
  与 `at-bim`/`at-plot` 软集成。包名 `at-site`，命名空间 `at-site:`，依赖 `base`。
- 最小切片：
  - 配置 `@site:*`：塔吊图层/颜色、道路/围挡/临建/堆场图层、默认线宽/字高；
  - `at-site:ai-tower-crane (pt radius opts)`：塔吊位置、回转半径、覆盖范围圆/弧、
    臂长/编号标注、基础/附着示意；`at-site:ai-site-road (pts width opts)` 道路双线；
    `at-site:ai-site-fence (pts opts)` 围挡；`at-site:ai-site-temp-area (pt w h kind)` 临建/堆场；
  - `at-site:ai-site-quantities (ss opts)`：按图层/类型统计长度/面积/数量并出表；
  - `at-site:ai-site-export (path)`：场地要素 JSON（供 `at-digital` 交付包/平台）；
  - 交互命令 + 菜单「@施工场地」；示例/测试用例。
- 验收：构造一个塔吊 + 道路 + 围挡 + 临建，覆盖半径/标注/图层正确；统计数量/长度一致；
  JSON 可解析；CAD 实测；lint 0 error。

### W3 · 智能建筑、版本审计与案例收口（02-09 ~ 02-27，≈36h）

**W3.1 新包 `at-bms` 智能建筑点位/设备台账/场景矩阵（18h，P1）**
- 官网对应：智能建筑页「家庭/楼宇/小区/办公；点位设计、设备选型、场景联动、能耗与
  空间分析」；解决方案 `building-automation-energy` / `smart-community` / `smart-office` /
  `smart-home-integration` / `parking-solution` / `facility-solution`。
- 定位：CAD 侧智能建筑数据包，不接控制器协议；通过块名/属性约定从平面图提取点位、
  设备、房间、场景，生成表格与交付 JSON。包名 `at-bms`，命名空间 `at-bms:`，依赖 `base`。
- 最小切片：
  - 配置 `@bms:block-rules`（块名前缀/属性标签 → 设备类型/点位类型，如 照明/空调/
    门禁/摄像头/传感器/面板/网关）、`@bms:room-rules`（房间边界文字/属性）、
    `@bms:scene-rules`（场景表文本或 CSV 导入：场景名/触发条件/联动设备/楼层）；
  - `at-bms:ai-point-list (ss opts)`：从 INSERT 属性提取点位表
    `设备编号/类型/楼层/房间/控制方式/协议/点位/备注`，可配显示列；
  - `at-bms:ai-device-ledger (ss opts)`：按设备类型/型号/楼层汇总台账与数量；
  - `at-bms:ai-scene-matrix (opts)`：解析场景配置/表格生成场景联动矩阵
    （场景 × 设备/区域，标记联动动作）；
  - `at-bms:ai-energy-points (ss opts)`：能耗计量点位/回路汇总（表计编号/区域/类型）；
  - `at-bms:ai-export (path)`：`atlisp.bms.v1` JSON（点位+台账+场景+能耗点），
    可被 W2.3 交付包/平台引用；
  - 交互命令：点位表、设备台账、场景矩阵、能耗点位；菜单「@智能建筑」；
    示例块/属性约定样例文档。
- 验收：
  - 构造 6 个点位块（照明/空调/门禁/摄像头/传感器/面板，含属性）+ 2 个房间，
    `ai-point-list` 返回 6 行且房间归属正确；`ai-device-ledger` 按类型汇总数量正确；
    场景 CSV（2 场景 × 3 设备）矩阵正确；`ai-energy-points` 汇总表计数量；
    JSON 可解析；无块/空选择返回 nil + princ；CAD 实测；lint 0 error。

**W3.2 `at-pm` 图纸版本/修订元数据与审计（10h，P1/P2）**
- 官网对应：图纸版本管理与变更追溯方案、设计院图纸版本管理洞察、PLM 自动化案例。
- 文件：`at-pm`（独立子模块，改动在子模块内完成，再升级 `packages` 指针）；
  新增 `at-pm/version.lsp`（`:FILES` 登记），版本按子模块规范递增。
- 新增：
  - `at-pm:ai-drawing-meta (ss opts)`：从图签块属性（工程名称/子项/图号/版次/日期/
    专业/设计人/审核人等，标签可配置）提取结构化元数据；
  - `at-pm:ai-revision-audit (ss opts)`：检查图号唯一、版次格式、日期合法且递增、
    必填字段缺失、重复图号/版次，返回 summary/rows；
  - `at-pm:ai-meta-json (ss opts)`：输出 JSON（供 `at-digital` 交付包/KB/PLM）；
  - 交互 `drawing-meta` / `revision-audit` + 菜单「工程管理 → 图纸信息/版本审计」。
- 验收：构造 3 个图框块（1 个缺版次、1 个日期非法、1 个重复图号）准确报出；
  全部合法时 0 违规；JSON 可解析；旧 `at-pm` 功能回归；lint 0 error + CAD 实测；
  注意子模块单独 commit 后再升级 packages 指针。

**W3.3 三类案例演示脚本与回归收口（8h，P1）**
- 官网对应：首页 3 个案例 + 知识库面板 + 两条业务线；同时为 Worker 内容提供真实
  可复现的画面/脚本素材。
- 产出：
  - `docs/haozhuyi-demo-cases.md` 定稿（W0.3 初稿 + 实测返回值）；
  - `packages/docs/demo/README.md` + 3 个可复制执行的 LISP 片段/脚本：
    ① 装配式：生成示例构件 → `ai-prefab-bom` → 状态设置 → `ai-prefab-export` →
       `at-digital:ai-handover-build`；
    ② PLM/交付：图签/版本元数据 → `at-digital:ai-export-rich` + `ai-handover-verify`；
    ③ AI 审图：`at-validate:ai-governance-check` + `at-proxy:ai-risk-report` +
       `at-library:ai-audit-drawing` + 意见书 PDF/JSON；
  - 各包 README/PLAN 同步版本、AI 表、限制与实测记录；`validate-all.sh` 全通过；
    至少 AutoCAD 24.1s + ZWCAD 双 CAD 冒烟；测试实体清理。
- 验收：脚本可在空白图/示例数据上跑通并输出预期 JSON/表格/文件；三例均能对应官网
  能力表述；演示脚本不依赖模态框、不遗留实体。

---

## 6. 优先级、依赖与排期

| 编号 | 任务 | 优先级 | 估算 | 前置 | 主要验证 |
|---|---|---|---:|---|---|
| W0.1 | 计划/索引 | P0 | 2h | — | 文档链接 |
| W0.2 | AI/JSON 契约盘点 | P0 | 4h | — | 清单文档 |
| W0.3 | 案例验收算例初稿 | P0 | 2h | — | 文档 |
| W1.1 | at-digital 深度抽取+质量+批量 | P0 | 16h | W0.2 | JSON/CAD 实测 |
| W1.2 | at-proxy 风险诊断 | P0 | 10h | W0.2 | 代理样本/CAD 实测 |
| W1.3 | at-validate 治理规则包+报告 | P0 | 12h | W0.2/W1.2/W1.1 可选 | 规则算例/CAD 实测 |
| W1.4 | at-library/std-details 复用元数据 | P1 | 10h | W0.2 | 重复块/CAD 实测 |
| W2.1 | prefabricated-building BOM/状态 | P1 | 12h | W1.1 schema | JSON/CAD 实测 |
| W2.2 | at-bim 进度/4D + 碰撞报告 | P1 | 16h | — | IFC 校验/CAD 实测 |
| W2.3 | at-digital 交付包+离线队列 | P1 | 14h | W1.1/W2.1/W2.2 | manifest/verify/CAD |
| W2.4 | at-site 施工总平面（P2 最小） | P2 | 14h | — | CAD 实测 |
| W3.1 | at-bms 智能建筑点位/台账/场景 | P1 | 18h | W1.1 schema 参考 | CAD 实测/JSON |
| W3.2 | at-pm 版本元数据/审计 | P1/P2 | 10h | 子模块流程 | CAD 实测 |
| W3.3 | 三案例演示+回归收口 | P1 | 8h | W1~W3 主要条目 | 脚本/双 CAD |

**里程碑门禁**：
- 01-16：W1 全部完成，`at-digital`/`at-proxy`/`at-validate` 可独立支撑「知识库数据供给 +
  解析风险 + 审图报告」演示；
- 02-06：W2 完成（W2.4 可顺延），案例 01/02 可跑通；
- 02-27：W3 完成，案例 03 + 智能建筑点位演示可跑通，双 CAD 回归通过。

---

## 7. 验收总则（DoD）

每个条目合并前必须满足：

1. **代码**：UTF-8、无 `let`/保护符号冲突等方言问题；函数/变量命名符合 `AGENTS.md`；
   行长尽量 ≤100；所有新 defun 有说明/返回值/示例 docstring；异常用
   `vl-catch-all-apply` 保护；不弹 `alert`/DCL 模态框；交互命令只做选择/提示。
2. **入口**：有 `at-*:ai-*` 无交互入口（参数走形参、缺省内置、失败 nil+princ）；
   README 增「AI 调用」表与示例；需要交互的加菜单/命令并在 `@:add-menus` 字面量注册
   （可被服务端菜单扫描）。
3. **兼容**：旧 API/旧 JSON 字段/旧菜单行为不破坏；跨包调用用懒加载，缺依赖时降级并提示；
   不把平台/图谱逻辑塞进包。
4. **测试**：`node atlisp-lint ... --file` 0 error；`./validate-all.sh <pkg> --no-audit`
   通过；CAD 真机 MCP `eval_lisp_with_result` 记录真实返回值/报错；测试图元/图层/文件清理；
   JSON 结果实际解析校验（Python/Node）；正反例（空输入、失败、跳过、回退）覆盖。
5. **文档**：对应包 `README.md`/`PLAN.md` 同步版本与状态；本计划 §6 门禁回填实际日期；
   对外能力表述避免绝对化/虚构数字（与官网 Worker 内容校验口径一致）。

---

## 8. 后续池（P4，02-27 之后按需）

| 项目 | 落点 | 说明 |
|---|---|---|
| 城市体检数据底座适配 | `at-digital` / `at-arch` / `at-green` | 对齐官网最新洞察/方案 `urban-physical-exam`：从 CAD/竣工模型抽取体检指标（建筑年代/结构/层数/面积/设施），输出 CSV/JSON；需先明确指标口径与样本 |
| 企业图纸知识库权限/安全导出 | `at-digital` + `agent/server` | 包侧按分级/密级过滤导出字段、脱敏、水印标识；权限审计/访问控制归平台 |
| PLM 深度连接器 | `server` / `at-digital` / `at-pm` | 图纸/物料/变更/签署数据与 PLM 双向同步；包侧只负责元数据与交付 JSON |
| IFC 回读与模型比对 | `at-bim` | 现有 IFC 导出闭环；回读/版本比对/差异报告需评估 parser 与性能 |
| 智能建造现场数据接口 | `at-digital`/`at-site` + 外部平台 | 智慧工地进度/质量/安全记录作为交付包附件；硬件/IoT 接入不在包侧 |
| 施工机器人工艺点位导出 | `at-site`/`at-bms`（数据） | 只导出测量放线/喷涂/地坪等工序点位/区域 JSON，设备选型/调度归平台 |
| 标准节点审查工作流 | `std-details` + `at-library` | candidate→reviewed→approved 的审核责任记录/导出；规范专业复核仍由人签署 |
| 多 CAD 全矩阵回归 | 全相关包 | AutoCAD/ZWCAD/GStarCAD/BricsCAD 兼容性矩阵与失败清单 |

---

## 9. 风险与对策

| 风险 | 影响 | 对策 |
|---|---|---|
| schema 与外部仓库（server/agent/kb）不一致 | 知识库/平台消费失败 | W0.2 先定契约；只增字段不改旧字段；版本号+示例 JSON；跨仓联调用真实 JSON 解析 |
| 官网声称的图谱/API/机器人/物联网不在 packages 范围 | 计划越界、承诺无法交付 | 本计划明确边界；包侧只做 CAD 抽取/检查/交付/点位数据接口；平台侧单独立项 |
| CAD 方言/双 CAD 差异（COM/AccoreConsole/编码） | 功能只在单平台可用 | 遵循 AGENTS 方言限制；ActiveX 全部 catch；关键路径提供 command/DXF 降级；阶段末双 CAD 冒烟 |
| 大图/批量性能 | 抽取/检查超时 | W1.1 提供 opts 裁剪、分批遍历；质量检查基于选择集/统计汇总，默认不输出全量明细；批处理限制数量并给进度/失败清单 |
| 用户图元/图层被修改 | 数据风险 | 所有检查默认只读；写操作支持 UNDO Begin/End、失败回滚；测试后清理 |
| `at-pm`/`dev-tools` 是子模块 | 提交/指针不同步 | 子模块内提交后再在 packages 升级指针；改动前读子模块 AGENTS |
| 没有真实客户图纸/规范样本 | 规则值失真 | 内置规则只作示例并标注「待专业校核」；提供可导入规则文件；用合成算例做回归，收集真实样本后回填 |
| 时间不足/需求漂移 | P2 条目挤压 P0/P1 | 按 W0→W1→W2→W3 顺序；W2.4/W3.2 可顺延到 P4；每两周按门禁复核一次 |

---

## 10. 立即可执行的下一步

1. 完成 W0.1（提交本文档并在 `PLAN-INDEX.md` 加索引）。
2. 执行 W0.2 盘点（重点核对 `at-bim`/`at-digital`/`at-validate`/`at-proxy`/`at-library`/
   `std-details`/`prefabricated-building`/`at-pm`/`at-elec`/`at-hvac`/`at-wsad` 的 AI 入口）。
3. 按 W1.1 → W1.2 → W1.3 → W1.4 顺序落地 P0/P1；每完成一项在对应包 `PLAN.md`
   增加实测记录并勾选 §6 排期。
4. 涉及 worker 自动执行的条目可从本文档拆出 `plans/pending/<id>.plan`（按现有 S/M/L
   与验收口径），经批准后由 `ai-execute-plan` 执行。

---

## 11. 详细实施规格（逐任务可执行版）

> 本节把 §5 的任务拆到「文件 / 函数签名 / 数据结构 / 配置 / 菜单 / 算例 /
> 验收命令 / 边界错误」级别，是实现与验收的直接依据。
> 通例：所有内部辅助函数以 `--` 开头并有 docstring；所有对外入口有
> 说明/返回值/示例；JSON 字符串键用 ASCII 英文（中文只放值，避免编码/消费者差异）。

### 11.1 W0 详细规格

#### W0.1 文档与索引（2h）
- 文件：`docs/feature-plan-20261225-haozhuyi.md`、`PLAN-INDEX.md`（已完成初版）。
- 执行要点：开工前确认 `git status --short` 只包含本文档/索引改动；
  `at-library`、`std-details` 等用户在建文件不混入提交。
- 验收：`grep -n "feature-plan-20261225-haozhuyi" PLAN-INDEX.md` 命中；链接目标存在。

#### W0.2 AI 入口与 JSON 契约盘点（4h）
- 逐包执行：
  ```bash
  grep -n "^(defun .*:ai-" <pkg>/*.lsp
  grep -n ":ai-" <pkg>/README.md
  node ../atlisp-lint/bin/atlisp-lint --src <pkg> --project
  ```
- 盘点表列：包、函数、参数、返回值、是否无交互（不调用 `ssget/getstring/getpoint/
  entsel/dcl/alert`）、README 是否登记、lint 状态、建议补充项。
- 已有重点函数（基线，不重复造）：
  - `at-digital:ai-export/ai-push`（`digital.lsp`，内置 JSON 编码器）；
  - `at-validate:ai-check/ai-fire-check/ai-relation-check/ai-review-items/ai-report-sheet`；
  - `at-proxy:ai-convert/ai-purge`；`at-library:ai-audit-drawing/ai-audit-json`；
  - `at-bim:ai-import-dxf/ai-dwg-to-ifc/ai-batch-to-ifc/ai-export-ifc/ai-export-json/
    ai-export-twin/ai-clash/ai-pset-*`；
  - `prefabricated-building:ai-rate/ai-mmtj`；`@elec:ai-load-stat/ai-equip-stat` 等。
- 产出：`docs/haozhuyi-ai-contract-20261225.md`（新增），并与本文 §3/§5 对齐。
- 验收：每包至少 1 个可被 MCP 调用的无交互入口；缺口直接映射到对应 W 条目。

#### W0.3 三类案例验收算例基线（2h）
- 产出：`docs/haozhuyi-demo-cases.md` 初稿；每例含：数据构造代码、调用序列、
  期望输出（精确数值/字段）、清理代码、测试 CAD 版本与日期。
- 约束：算例不得调用交互式选择器；不写真实客户敏感数据。
- 验收：W3.3 可直接把初稿转成可运行脚本。

---

### 11.2 W1.1 `at-digital` 详细规格

**版本与文件**
- `pkg.lsp`：`:VERSION "0.1.0" → "0.2.0"`；`:FILES` 在 `digital` 后追加
  `"extract"`、`"quality"`、`"batch"`；`:DESCRIPTION` 补「深度抽取/质量评分/批量导出」。
- 新增：`extract.lsp`（表/块/Xref/图签/标注/文字统计）、`quality.lsp`（质量规则+评分）、
  `batch.lsp`（目录批处理）。
- 修改：`digital.lsp` 仅追加可选的 `schema_minor`/`capabilities` 导出参数，
  不改变旧 `ai-export/ai-push/drawing-record` 行为；内置 `at-digital:json-encode`
  已验证可把「对象数组」（list of string-key alist）编码为数组，需在单测中覆盖。
- 配置（`@:define-config`）：
  - `@digital:title-block-patterns` 默认 `"*图框*,TK-*,TITLE-*"`（分号分隔）；
  - `@digital:title-tags` 默认 `"工程名称;子项名称;图名;图号;版次;日期;专业"`；
  - `@digital:layer-name-pattern` 默认 `"^[A-Z0-9_-]+$"`（计划不引入正则依赖时，
    用自身字符集规则实现，见下）；
  - `@digital:quality-weights` 默认 `"layer=5;empty-attr=3;unknown-block=2;proxy=1"`；
  - `@digital:batch-max` 默认 `200`（批处理单次最多文件数，超出报错不静默截断）。
- 内部实现约束：
  - 图层/块表用 `tblnext` 顺序遍历，**不要**在大循环里 `ssget` 全图；
  - 图签属性用现有 `at-digital:attribs` 或 `at-validate:attribs` 懒加载；
  - 外部参照用 `tblsearch "BLOCK"` 的组码 `1` 判断路径 + 组码 `70` 位 4/8/16/32
    （外部依赖/解析/参照位）分类，避免依赖 `vla-*`；失败返回 `[]` 并记录 issue；
  - 标注统计用 `entget` 的组码 `3`（样式）/`70`（类型）/`1`（文字覆盖），
    测量值取 `42`；不修改图元。

**函数签名与返回**

| 函数 | 参数 | 返回 |
|---|---|---|
| `at-digital:layer-records ()` | 无 | `((("name" . "0") ("color" . 7) ...) ...)` 全部图层（含 0/Defpoints） |
| `at-digital:block-records ()` | 无 | 块定义记录：`name/entity_count/xref/path/flag/inserts`（排除 `*Model_Space`/`*Paper_Space*`，匿名块保留但加 `"anonymous" . T`） |
| `at-digital:xref-records ()` | 无 | 外部参照记录：`name/path/status`（`loaded/unloaded/unresolved`，按 flag 推断） |
| `at-digital:title-record (opts)` | `opts` alist | `(("block" . 名) ("fields" . ((标签 . 值) ...)) ("missing" . (...)))`；无匹配返回 nil |
| `at-digital:dimension-stats (ss)` | 选择集/nil=全图 | `(("count" . n) ("by_style" . ((样式 . n) ...)) ("overrides" . n) ("types" . ((类型码 . n) ...)))` |
| `at-digital:text-stats (ss)` | 同上 | `(("count" . n) ("by_style" . ...) ("min_height" . x) ("max_height" . y))` |
| `at-digital:quality-summary (ss opts)` | 同 `ai-extract` | `(("score" . n) ("issues" . rows) ("counts" . ((code . n) ...)))` |
| `at-digital:ai-extract (ss opts)` | `ss` nil=全图；`opts` 字符串键：`detail`（0/1 是否含 entities 全量）、`title-tags`、`quality`（默认 T）、`layer-pattern` | 完整 alist（见下 schema） |
| `at-digital:ai-export-rich (ss path opts)` | 同上 + path | 文件路径或 nil；写出 `ai-extract` JSON |
| `at-digital:ai-quality-summary (ss opts)` | 同上 | 仅 `quality` alist |
| `at-digital:ai-export-dir (dir out-dir opts)` | 目录字符串 | `(("ok" . n) ("failed" . (("file" . p) ("error" . msg) ...)) ("skipped" . (...)) ("manifest" . 路径))`；目录无效返回 nil+princ |
| `at-digital:quality-check` | 交互 | 打印摘要/问题前 N 条，返回 quality alist |
| `at-digital:batch-export` | 交互 | 选目录→选输出目录→打印成功/失败 |

**`ai-extract` 输出 schema（`atlisp.digital.v1` 增字段，旧字段保持）**

```json
{
  "schema": "atlisp.digital.v1",
  "schema_minor": 1,
  "generated": "2026-12-25T15:30:00",
  "drawing": "A-101.dwg",
  "drawing_meta": {
    "dwgname": "A-101.dwg", "dwgprefix": "D:/proj/", "acadver": "24.1s (LMS Tech)",
    "clayer": "0", "units": 4, "insunits": 4, "expert": 0
  },
  "count": 16,
  "summary": [["LINE", 3], ["INSERT", 2]],
  "layers": [
    {"name": "0", "color": 7, "linetype": "Continuous", "lineweight": -3,
     "flags": 0, "frozen": false, "locked": false, "on": true}
  ],
  "blocks": [
    {"name": "DOOR-01", "entity_count": 4, "xref": false, "path": "",
     "flag": 0, "inserts": 2, "anonymous": false}
  ],
  "xrefs": [],
  "title": {"block": "TK-A3", "fields": {"工程名称": "示例工程", "图号": "A-101",
           "版次": "1", "日期": "2026-12-25"}, "missing": []},
  "dimensions": {"count": 1, "by_style": [["Standard", 1]], "overrides": 0,
                 "types": [[0, 1]]},
  "text_stats": {"count": 2, "by_style": [["Standard", 2]],
                 "min_height": 2.5, "max_height": 5.0},
  "quality": {"score": 92, "counts": [["LAYER-NAME", 1], ["EMPTY-ATTR", 1]],
              "issues": [
                {"code": "LAYER-NAME", "value": "墙", "entity": "",
                 "message": "图层名不符合命名规则"}
              ]},
  "entities": [{"handle": "1A", "type": "LINE", "layer": "0", "start": [0,0,0], "end": [10,0,0]}]
}
```

> 注：列表中的 `summary` 建议编码为 `[[类型, 数量], ...]` 或继续保留对象数组；
> 实现时以 `at-digital:alist-p` 的语义为准并补单测，避免 `nil` 空数组被编成 `null`
> 的消费者歧义（文档约定：`null` 与 `[]` 均按空处理，`count` 为权威计数）。

**质量规则与确定性评分（quality.lsp）**

| 代码 | 判定 | 默认扣分/上限 |
|---|---|---:|
| `LAYER-NAME` | 图层名不符合 `@digital:layer-name-pattern`（用字符集实现：大写字母/数字/`_`/`-`，不含中文/空格）或空名 | 5 / 单类最多 20 |
| `EMPTY-ATTR` | INSERT 属性值为空串或缺失（可配置忽略标签） | 3 / 单类最多 20 |
| `UNKNOWN-BLOCK` | 块名既不在图库（`at-library` 可用时懒加载审查）也未命中标准节点 ID | 2 / 单类最多 20 |
| `PROXY` | 存在 `ACAD_PROXY_ENTITY` 或块内代理 | 1 / 单类最多 20 |
| `DUP-BLOCK` | 块参照计数最高的块重复率 > 阈值（默认不扣分，只提示） | 0 / 提示 |

- `score = max(0, 100 - sum(每类 min(count*weight, cap)))`，上例 1 个 `LAYER-NAME`
  + 1 个 `EMPTY-ATTR` = 100-5-3 = 92；无问题时 `score=100, issues=[]`。
- `opts` 可传 `"quality" nil` 跳过质量部分（避免大图慢）；`ai-extract` 默认计算。

**批量导出（batch.lsp）**
- 流程：校验 `dir` 存在、`out-dir` 不存在则创建；收集 `.dwg`（大小写不敏感），
  超过 `@digital:batch-max` 返回 `failed` 说明；逐个 DWG：
  - 当前图：直接 `ai-extract/ai-export-rich`；
  - 外部图：复用 `at-bim:find-accoreconsole`/`at-bim:run-accoreconsole` 风格，
    生成临时 `.scr`（`(load "w:/atlisp/packages/at-digital/digital.lsp")` 等）导出；
    AccoreConsole 不存在或失败 → 该文件记入 `failed`，不伪装成功；
  - 写 `out-dir/index.json`（请求文件/成功/失败/跳过/时间/版本）。
- 所有临时文件清理；系统变量（FILEDIA/CMDECHO 等）恢复。

**CAD 验收算例（W1.1）**
1. 构造（空白图，测试后清理）：
   - 图层 `0`、`A-WALL`、`墙`（异常名）；
   - 块定义 `BLK-A`（圆 r=10）、`BLK-B`（矩形 100×50 + ATTDEF `NO`）、
     `TK-A3`（属性：工程名称/图号/版次/日期/专业）；
   - 插入 `BLK-A` 1 个、`BLK-B` 2 个（属性 `NO` 一个=`A-01`，另一个空）；
   - `TK-A3` 1 个（属性齐全）；1 条 LINE、1 个 TEXT（h=2.5）、1 个 MTEXT、1 个 DIMENSION。
2. 调用：
   ```lisp
   (setq r (at-digital:ai-extract nil nil))
   (at-digital:ai-export-rich nil "d:/out/a.json" nil)
   (at-digital:ai-quality-summary nil nil)
   ```
3. 期望：
   - `layers` 含 `0`/`A-WALL`/`墙`；`blocks` 含 `BLK-A`/`BLK-B`/`TK-A3` 且
     `BLK-B.inserts=2`；`title.fields["图号"]="A-101"`；`dimensions.count=1`；
     `text_stats.count=2`、`min_height=2.5`、`max_height>=...`；
   - `quality.counts` 含 `LAYER-NAME` >=1、`EMPTY-ATTR` >=1，`score` 按上式为 92
     （若图库懒加载把 `BLK-A/BLK-B` 判为 unknown，则按公式加扣 2×2=4 → 88；
     验收固定使用关闭图库的 `opts` 或把块加入 allow 清单，期望值在测试记录中写明）；
   - JSON 用 Python `json.loads` 成功，旧字段 `schema/generated/drawing/count/summary/entities` 均在；
   - 批量：对含 2 个 DWG 的测试目录返回 `ok=2`（有 AccoreConsole 环境）或
     `failed` 列表含 2 项且原因含 `accoreconsole`（无环境），不得 `ok=0` 且无失败项；
   - 回归：旧 `ai-export` JSON 解析同旧结构；`ai-push` 测试用 mock URL 失败仍返回 nil；
   - lint 0 error + CAD 实测记录。

---

### 11.3 W1.2 `at-proxy` 详细规格

**版本与文件**
- `pkg.lsp`：0.1.1 → 0.2.0；`:DESCRIPTION` 补「解析风险诊断」；`menus.lsp` 增加菜单项
  `("解析风险诊断" "(at-proxy:risk-report)")`；`README/PLAN` 更新。
- 配置：
  - `@proxy:class-names` 默认字符串（分号/换行分隔 `键=中文名` 或内置表）：
    `498/522=单行文字;498/530=多行/块内文字;498/541=图框/表格;`（未知类别显示原始
    `90/91/94` 键）；
  - `@proxy:known-types` 默认常用实体白名单字符串
    `"LINE,ARC,CIRCLE,LWPOLYLINE,POLYLINE,TEXT,MTEXT,ATTRIB,ATTDEF,DIMENSION,INSERT,
    HATCH,SPLINE,ELLIPSE,SOLID,3DFACE,REGION,VIEWPORT,POLYLINE,VECTOR,POINT,XLINE,RAY,
    LEADER,MLEADER"`；
  - `@proxy:review-max` 默认 `100`（待审清单上限）。
- 内部函数：
  - `at-proxy:class-name (key / tab)`：按配置返回中文名/原键；
  - `at-proxy:unknown-types (ss opts)`：遍历 `entget` 统计不在白名单的实体类型
    （`TCH_*`、`ACAD_*`、`*` 等均算未知，白名单大小写不敏感），返回
    `((("type" . "ACAD_TABLE") ("count" . 2) ("handles" . ("1A" "1B"))) ...)`；
  - `at-proxy:proxy-analysis (ss / ...)`：返回每个代理的
    `class/name/handle/status(reconstructable|failed|empty)/reason`；
    优先复用现有 `at-proxy:decode-text`/`mtext-text`/`gv`，**不创建/删除任何实体**；
  - `at-proxy:risk-level (total failed unknown-count)`：确定性规则：
    `total=0 & unknown=0 → "low"`；`failed=0 & unknown=0 → "low"`；
    `failed>0 & failed/total <= 0.2 & unknown=0 → "medium"`；其余有失败或未知 → `"high"`。
- 对外函数：

| 函数 | 返回 |
|---|---|
| `at-proxy:ai-risk-report (sel opts)` | `((schema . "atlisp.proxy-risk.v1") (generated . "...") (drawing . "...") (total . n) (reconstructable . n) (failed . n) (by_class . rows) (unknown_entities . rows) (risk_level . "low/medium/high") (review_list . rows) (truncated . T/nil))` |
| `at-proxy:ai-risk-json (sel opts)` | 同上 JSON 字符串（内置编码器，不依赖 `json:encode`） |
| `at-proxy:risk-report` | 交互：打印摘要+前 20 条待审；返回同 alist |
| `at-proxy:risk-report-ui` | 可选的带选择集交互入口 |

- `review_list` 行：`("handle" . h) ("class" . key) ("name" . 中文) ("reason" . "decode-failed|empty|unknown-type|proxy-class") ("suggestion" . 文本)`；
  按 `handle` 去重，最多 `@proxy:review-max` 条，超出 `truncated=T` 并 princ 提示。
- 菜单：`代理图形 → 解析风险诊断`；可选 `统计代理并导出JSON`。

**验收算例**
1. 无代理空白图（或只画 LINE/TEXT/CIRCLE）：
   `(at-proxy:ai-risk-report nil nil)` → `total=0`、`reconstructable=0`、`failed=0`、
   `risk_level="low"`、`review_list=nil`、`unknown_entities` 为空；
   `ai-risk-json` 用 Python `json.loads` 可解析。
2. 代理样本图（沿用 `at-proxy` 已有 205 条代理测试样本）：
   - `total=205`，`reconstructable+failed=205`；`by_class` 计数总和=205；
   - `by_class` 每项带中文名或原始键；失败句柄进入 `review_list`；
   - `ai-convert`/`ai-purge`/`class-report` 回归结果不变；`total=0` 图调用 `ai-risk-json`
     不报错；lint 0 error；CAD 实测记录。
3. 未知实体：在样本图加入一个 `ACAD_TABLE` 或 `WIPEOUT`（若 CAD 支持），
   `unknown_entities` 计数 >=1、`risk_level="high"`；删除后恢复。测试后清理图元。

---

### 11.4 W1.3 `at-validate` 详细规格

**版本与文件**
- `pkg.lsp`：0.3.3 → 0.4.0；`:FILES` 追加 `"governance"`、`"governance-sample.lsp"`。
- 新增 `governance.lsp`：不改现有规则引擎语义；新增规则类型在 `rules.lsp` 的
  `check-rules` 加分发分支，新增错误码在 `rule-note` 补说明。
- 新规则格式（全部字符串键，兼容现有规则加载器）：

```lisp
;; 示例规则（governance-sample.lsp）
'(("type" . "layer-pattern") ("patterns" . ("0" "A-*" "DIM-*" "TEXT-*"))
  ("required" . ("A-WALL")) ("weight" . 1))
'(("type" . "block-library") ("patterns" . ("*")) ("allow" . ("A-*" "D-*" "TK-*"))
  ("use-library" . T))
'(("type" . "dim-style") ("styles" . ("Standard" "DIM-*")) ("scale" . 100))
'(("type" . "title-version") ("patterns" . ("*图框*" "TK-*"))
  ("required" . ("工程名称" "图号" "版次" "日期"))
  ("version-chars" . "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ-")
  ("date-min" . 8) ("date-max" . 10))
'(("type" . "entity-in-layer") ("types" . ("TEXT" "MTEXT"))
  ("layers" . ("A-*" "TEXT-*" "0")))
'(("type" . "text-height") ("min" . 2.5) ("max" . 5.0))
```

| 新规则 | 违规码 | 判定要点 |
|---|---|---|
| `layer-pattern` | `GOV-LAYER-NAME` / `GOV-LAYER-MISSING` | 所有图层名必须命中 `patterns`（空 pattern=不限）；`required` 中每个模式必须存在匹配图层；只读 |
| `block-library` | `GOV-BLOCK-UNKNOWN` | INSERT 块名不在 `allow`；`use-library=T` 且 `at-library:ai-audit-drawing` 可用时以 `standard-candidate`/`library` 为允许；未加载 `at-library` 时按 allow 判并 princ |
| `dim-style` | `GOV-DIM-STYLE` / `GOV-DIM-SCALE` | DIMENSION 组码 3 命中 `styles`；`scale` 检查 `DIMSCALE` 系统变量/标注覆盖；只读 |
| `title-version` | `GOV-TITLE-MISSING` / `GOV-TITLE-VERSION` / `GOV-TITLE-DATE` | 匹配图框的必填属性非空；版次字符集/长度受 `version-chars` 限；日期长度 `8~10` 且前 4 位数字/第 5~8 位数字（支持 `YYYYMMDD`/`YYYY-MM-DD`）；不实际解析闰年 |
| `entity-in-layer` | `GOV-ENTITY-LAYER` | 指定类型图元必须位于 `layers` 允许模式；`types` 为空表示所有类型 |
| 现有 `text-height/layer-whitelist/lineweight/required-layers/block-name/forbidden-text/title-block` + relation | 原代码 | 保留，不改写现有实现 |

**入口与返回**

| 函数 | 说明 |
|---|---|
| `at-validate:ai-governance-check (opts)` | `opts` alist：`rules`（规则表/文件路径，nil 读 `@validate:governance-rules-file` 或内置 `governance-sample`）、`ss`（选择集/nil=全图）、`include-proxy`（懒加载 `at-proxy:ai-risk-report`）、`include-quality`（懒加载 `at-digital:ai-quality-summary`）。返回 `((schema . "atlisp.governance.v1") (generated . ts) (summary . ((total . n) (by_rule . ((rule . n) ...)) (by_code . ((code . n) ...)) (score . n))) (violations . rows) (proxy . alist/nil) (quality . alist/nil) (skipped . (("proxy" . "...") ...)))` |
| `at-validate:ai-governance-json (opts)` | 同上 JSON（内置编码器） |
| `at-validate:ai-governance-sheet (opts pt pdf)` | 复用 `report.lsp`/`at-pm` 出图；rows 列：序号/规则/代码/图层/句柄/实测/期望/说明；返回结果/PDF 路径或 nil |
| `at-validate:governance-check` | 交互入口：打印摘要/违规模板/前 20 条，可选导出 CSV/JSON/出图 |
| `at-validate:governance-rules-load/show` | 读/显示规则，沿用 `rules.lsp` 风格 |

- 评分：每条违规权重取规则 `"weight"`（默认 1），`score = max(0, 100 - Σweight)`；
  规则可配 `"weight" . 0` 只提示不扣分；`by_code` 按 code 计数（确定性顺序按首次出现）。
- 配置：`@validate:governance-rules-file ""`、`@validate:governance-report-file ""`、
  `@validate:governance-weight-default 1`。
- 菜单「图审引导」追加字面量项：「图纸治理检查」「治理检查出图」。

**验收算例**
1. 规则文件 `governance-sample` 下构造违规：
   - 图层 `墙线` + 缺少必需层 `A-WALL` → `GOV-LAYER-NAME`/`GOV-LAYER-MISSING`；
   - 块 `UNKNOWN-BLK` → `GOV-BLOCK-UNKNOWN`（`use-library` 关闭时按 allow）；
   - TEXT 字高 7.0 → `TEXT-MAX`；
   - 图框块 `TK-A3`（属性：工程名称有、图号有、版次空、日期 `2026/13/40`）→
     `GOV-TITLE-MISSING`、`GOV-TITLE-DATE`（`版次` 空触发 MISSING；日期不合法）；
   - 总违规 >=4；`by_code` 与手工计数一致；`score=100-Σweight`（例如 weight 各 1 → <=96）。
2. `include-proxy=T`：无代理图 `proxy.total=0` 不报错；`include-quality=T` 且未加载
   `at-digital` 时 `skipped` 含 `("quality" . "...")` 且不崩溃。
3. 回归：现有 `at-validate:ai-check` 默认规则结果、`ai-relation-check`、`ai-fire-check`、
   `ai-check-sheet` 与修改前一致；lint 0 error；CAD 实测。

---

### 11.5 W1.4 `at-library` / `std-details` 详细规格

**`at-library`（复用/重复）**
- 文件：新增 `at-library/reuse.lsp`（`:FILES` 登记，`pkg.lsp` 0.1.9 → 0.2.0；若
  `audit.lsp` 仍未提交/未合并则先取用户在建版本，不改其行为）。
- 配置：`@library:dup-tol 0.1`（尺寸容差相对值/绝对值取小？定义：尺寸差 ≤ `max(0.1, 0.1%)`）、
  `@library:dup-min-entities 1`。
- 算法（确定性、无 COM）：
  - `at-library:--ent-signature (ent)`：递归读取块定义图元，生成
    `((type . count) ...)` + bbox 尺寸（保留 1 位小数）+ 属性标签排序；
  - `at-library:ai-duplicate-blocks (scope tol)`：`scope` 为块名表/nil=当前图纸所有
    块定义（排除 `*Model_Space` 等匿名系统块）；两两比较，输出
    `(("block-a" . a) ("block-b" . b) ("similarity" . 1.0/0.7) ("basis" . "geometry+bbox"|"bbox") ("inserts" . (a插入数 b插入数)))`
    （相似度 1.0=签名一致；0.7=仅 bbox 尺寸一致）；按相似度降序、块名升序排序；
  - `at-library:ai-recommend-block (name)`：依次查本地元数据/图库/标准节点，
    返回 `(("source" . "library|std|local") ("id" . id) ("name" . name) ("score" . n) ("standard" . T/nil))`；
  - `at-library:ai-reuse-report (ss)`：`total/unique/unknown/reusable/reuse-rate`，
    返回 alist + `items`；
  - 交互 `at-library:reuse-report` + 菜单「@图库 → 复用分析」；`ai-*` 无交互。
- 验收：
  - 建 3 个块：`DUP-A` 与 `DUP-B` 几何相同、名异；`DUP-C` 仅 bbox 同但图元结构不同；
    插入各 1 个。`ai-duplicate-blocks nil nil` 返回 `DUP-A/DUP-B similarity=1.0`
    与 `DUP-A/DUP-C similarity=0.7`（或按 tol 不命中时仅前者，tol 可调）；
  - `ai-recommend-block "DUP-A"` 不报错并返回列表/nil；`ai-reuse-report` 计数一致；
  - 旧 `ai-audit-drawing`/`ai-audit-json`/`ai-replace-block` 回归；lint 0 error；CAD 实测。

**`std-details`（标准节点元数据）**
- 文件：新增 `std-details/std-meta.lsp`（`pkg.lsp` 0.1.0 → 0.2.0，`:FILES` 追加
  `"std-meta"`；加载顺序：`std-details`、`std-catalog`、`std-meta`、`std-geometry`）。
- 数据结构（向后兼容，不动 `*std-catalog*` 8 元组）：
  `*std-meta*` alist：`(id . (("review-status" . "candidate") ("version" . "0.1.0") ("keywords" . (...)) ("source" . "...") ("reviewed-by" . "") ("reviewed-at" . "")))`；
  未登记的 ID 默认 `candidate` / 当前 `*std-version*`。
- 函数：`std:meta-get (id)`、`std:meta-set (id alist)`、`std:meta-filter (kw status)`、
  `std:ai-search (kw opts)`（`opts`: `status`/`limit`）、`std:export-catalog (path)`
  （JSON CSV；由现有目录+meta 合成）；`std:search/info/insert` 旧调用保持，`std:info`
  增打印状态/版本（值缺省时不报错）。
- 验收：`std:ai-search "" '(("status" . "candidate"))` 返回所有节点；设置一个节点
  `reviewed` 后过滤只命中它；`std:export-catalog` 文件存在且 Python/CSV 可解析；
  `STDINSERT`/`std:insert` 同前；lint 0 error；CAD 实测；测试后恢复 meta。

---

### 11.6 W2.1 `prefabricated-building` 详细规格

**版本与文件**
- `pkg.lsp`：0.1.1 → 0.2.0；`:FILES` 追加 `"prefab-data"`；`:DESCRIPTION` 补
  「构件 BOM/生产状态/交付导出」；`menus.lsp` 增加菜单项。
- 新增 `prefab-data.lsp`：
  - 配置：
    - `@prefab:block-rules` 默认分号串：
      `"PC-WALL*:墙板;PC-SLAB*:叠合板;PC-STAIR*:楼梯;PC-BEAM*:梁;PC-COLUMN*:柱;PC-BALCONY*:阳台板;*预制*:*"`；
    - `@prefab:attr-aliases` 默认分号串：`"id=编号,ID,构件编号;type=类型,TYPE;spec=规格,型号;floor=楼层,FLOOR;zone=区域,分区;volume=体积,VOLUME;weight=重量,WEIGHT;qty=数量,QTY;status=状态,STATUS"`；
    - `@prefab:status-values` 默认 `"待产;在生产;已检;入库;发运"`；
    - `@prefab:regapp` 默认 `"AT-PREFAB"`。
  - 辅助：`prefab:--rules` 解析规则，`prefab:--attr` 按别名取属性（普通 ATTRIB + 动态块属性，用现有 `block:get-attributes`/`block:get-properties`，失败降级），`prefab:--xdata-get/set` 读写 XData（组码 1001/1000；regapp 不存在先 `regapp`）。
  - 对外：
    - `prefabricated-building:ai-prefab-bom (ss opts)`：返回
      `(("schema" . "atlisp.prefab.v1") ("generated" . ts) ("count" . n) ("rows" . rows) ("duplicates" . rows) ("summary" . (("by-type" . ((type . n) ...)) ("total-volume" . x) ("total-weight" . y) ("total-qty" . n))))`；
      row：`(("id" . "PC-W-001") ("type" . "墙板") ("spec" . "3000x2000x200") ("floor" . "2F") ("zone" . "A") ("qty" . 1) ("volume" . 0.12) ("weight" . 300.0) ("status" . "待产") ("handle" . "1A"))`；
      数量缺省 1；体积/重量缺省 0.0；重复 id 非 nil 且 `duplicates` 记录 `(("id" . id) ("count" . n) ("handles" . (...)))`；
      无有效块返回 nil + princ「未找到构件」；
    - `prefabricated-building:ai-prefab-status-set (sel status)`：`sel` 选择集/ename/列表，`status` 必须属于 `@prefab:status-values`（不合法返回 nil+princ）；写 XData，返回更新数量；
    - `prefabricated-building:ai-prefab-status-get (sel)`：返回 `((handle . ...) (id . ...) (status . ...) ...)` 行；无状态默认 `待产`；
    - `prefabricated-building:ai-prefab-export (path opts)`：`.json` 写 JSON（同上 BOM）；`.csv` 表头 `构件编号,类型,规格,楼层,区域,数量,体积,重量,状态,句柄`；其他扩展名自动补 `.json`；返回实际路径或 nil；
    - `prefabricated-building:prefab-bom` / `prefab-status` 交互 + 菜单「装配建筑 → 构件BOM / 生产状态」。
- 验收算例：
  - 建块 `PC-WALL-A`（含 ATTDEF `构件编号/类型/规格/楼层/区域/体积/重量`）并插入 5 个：
    编号 `PC-W-001..005`，其中 `PC-W-002` 出现两次用于重复检测；属性体积 0.12、重量 300.0；
    调用 `ai-prefab-bom nil nil` → `rows` 5 行、`duplicates` 1 条 `PC-W-002`、
    `summary.total-qty=5`、`total-volume=0.60`、`total-weight=1500.0`；
  - `status-set` 对其中 2 个设 `"在生产"` → 返回 2；`status-get` 读回 2 个状态，另 3 个 `"待产"`；
    非法状态 `"乱写"` 返回 nil；
  - `ai-prefab-export "d:/tmp/prefab.json"` 与 `.csv` 文件存在、JSON `json.loads` 通过、
    CSV 行数 6（表头+5）；
  - 旧 `rate`/`gen-detail`/`beam`/`slab` 回归；lint 0 error；CAD 实测；测试后清理块/图元/文件。

---

### 11.7 W2.2 `at-bim` 详细规格

**版本与文件**
- `pkg.lsp`：0.6.0 → 0.7.0；`:FILES` 追加 `"progress"`、`"clash-report"`；
  `README/PLAN` 更新。
- `progress.lsp`：
  - 数据结构：在构件 LData 顶层增加 `"PROGRESS"` 子 alist（字符串键）：
    `(("phase" . "主体/1F") ("status" . "未开始/进行中/完成") ("percent" . 0.0) ("start" . "2026-12-26") ("end" . "2027-01-10"))`；
  - 函数：
    - `at-bim:ai-progress-set (sel fields)`：`sel` 选择集/ename/列表/ID 字符串，
      `fields` alist（可只传要改的键；`percent` 0~100 钳制；`status` 枚举校验，不合法返回 nil+princ）；
      返回更新数量；内部 `at-bim:get-data/set-data`；
    - `at-bim:ai-progress-get (sel)`：返回 `(("id" . x) ("handle" . h) ("phase" . ...) ...)`；
    - `at-bim:ai-progress-list (phase status)`：按过滤返回行（nil=全部）；
    - `at-bim:ai-progress-report ()`：返回 `(("total" . n) ("by-phase" . ((phase (总 完成 进行中 未开始 平均percent)) ...)) ("by-status" . ...))`；
    - `at-bim:progress-set` / `progress-report` 交互 + 菜单「BIM → 进度设置/进度汇总」。
  - 修改 `io.lsp:at-bim:ai-export-json`：每个 element 增加 `"progress"` 字段
    （无进度时 nil/省略均可，建议省略以保持旧 JSON 兼容）；`at-bim:pset-of`
    在存在 `"PROGRESS"` 时追加导出属性名：
    `ProgressPhase/ProgressStatus/ProgressPercent/ProgressStart/ProgressEnd`（若 IFC
    写入器把 PSet 名固定为 `Pset_AtBim`，则先写在该 PSet；如需独立
    `Pset_ConstructionProgress`，在 `ifc-write` 增加 pset 名参数但保持旧调用兼容）。
- `clash-report.lsp`：
  - `at-bim:clash-pairs (level)`：复用 `elem-bbox`/交集判断，返回
    `((idA classA enameA idB classB enameB (x0 y0 z0 x1 y1 z1) overlap-volume) ...)`，
    按 `idA/idB` 字典序稳定排序；不排除 SPACE 以外保持现有 `ai-clash` 同规则；
  - `at-bim:ai-clash-report (level opts)`：返回
    `(("schema" . "atlisp.bim-clash.v1") ("generated" . ts) ("level" . level-or-nil) ("total" . n) ("pairs" . rows))`；
    rows 字符串键：`"id-a"/"handle-a"/"class-a"/"id-b"/"handle-b"/"class-b"/"level"/"overlap-volume"/"bbox"`；
    `opts` 可 `"min-volume"` 过滤微小重叠；
  - `at-bim:ai-clash-export (path level opts)`：JSON/CSV；返回路径或 nil；
  - 保留 `at-bim:ai-clash` 返回字符串行为不变；交互菜单「BIM → 碰撞报告」。
- 验收算例（都需 CAD 实测）：
  1. 用 `at-bim:ai-column`/`ai-beam`/`ai-slab` 或 `ai-space` 造 2 个重叠构件
     （如 box A 0..1000³、box B 500..1000³）与 1 个远离构件；
     `ai-clash-report nil nil` → `total=1`、`pairs[0]` 含两个 ID/句柄/`overlap-volume=125000000`
     （若单位 mm³，125000000）；`ai-clash` 旧字符串仍含「碰撞对=1」；
  2. `ai-progress-set` 对 A 设 `phase="主体" status="进行中" percent=50 start="2026-12-26" end="2027-01-10"`，
     B 设 `status="完成" percent=100`；`ai-progress-get` 读回一致，`ai-progress-report`
     `by-status` 计数正确，`percent` 超 150 被钳为 100，非法 status 返回 nil；
  3. `ai-export-json` 输出 JSON 含 `progress`；`at-bim:ai-ifc-selftest`/IfcOpenShell
     校验 0 error；无进度旧构件导出字段兼容；
  4. lint 0 error；CAD 实测；测试后清理临时模型（`at-bim:ai-clear-model`）与文件。

---

### 11.8 W2.3 `at-digital` 交付包详细规格

**版本与文件**
- `pkg.lsp`：0.2.0 → 0.3.0（若 W1.1 未完成则以当前 0.1.x 递增）；`:FILES` 追加
  `"handover"`、`"queue"`；`README/PLAN` 更新。
- `handover.lsp`：
  - 生成器 `at-digital:--file-digest (path)`：本地读取文件二进制/逐字符计算
    **32-bit FNV-1a**（十六进制 8 位）+ 文件字节数，返回 `(("algorithm" . "fnv1a32") ("size" . n) ("value" . "a1b2c3d4"))`；
    （不依赖 `crypto:md5` 网络接口；算法字段明示，后续可替换 SHA-256）
  - `at-digital:--ensure-dir (dir)` 创建目录（vl-mkdir 递归）；
  - `at-digital:ai-handover-build (opts dir)`：
    - `opts` 字符串键：`project`、`drawing`、`discipline`、`revision`、`ss`
      （默认全图）、`include-ifc`（默认 T，懒加载 `at-bim:ai-export-ifc`）、
      `include-check`（`at-validate:ai-governance-check`）、`include-prefab`
      （`prefabricated-building:ai-prefab-bom`）、`include-digital`（默认 T）；
    - 目录约定：`dir/manifest.json`、`dir/drawing.digital.json`、`dir/model.ifc`、
      `dir/bom.json`、`dir/check.json`、`dir/files/`（可选附件）；
    - manifest `atlisp.handover.v1` 示例：
      ```json
      {
        "schema": "atlisp.handover.v1",
        "generated": "2026-12-25T16:00:00",
        "project": "示例工程",
        "drawing": {"name": "A-101.dwg", "discipline": "建筑", "revision": "1",
                    "digital": "drawing.digital.json", "ifc": "model.ifc"},
        "artifacts": [
          {"type": "digital", "path": "drawing.digital.json", "size": 1234,
           "hash": {"algorithm": "fnv1a32", "value": "a1b2c3d4"}},
          {"type": "ifc", "path": "model.ifc", "size": 5678,
           "hash": {"algorithm": "fnv1a32", "value": "e5f6a7b8"}}
        ],
        "reports": [{"type": "governance", "path": "check.json",
                     "score": 92, "violations": 4}],
        "bom": {"count": 5, "total-weight": 1500.0, "path": "bom.json"},
        "skipped": [{"capability": "ifc", "reason": "at-bim not loaded"}],
        "summary": {"artifacts": 4, "reports": 1, "skipped": 1}
      }
      ```
    - 返回值：成功路径（manifest）或 nil+princ；写入失败/依赖缺失记录 `skipped` 不崩；
  - `at-digital:ai-handover-verify (dir / manifest)`：
    读取 manifest，逐项校验：JSON 可解析、artifact 文件存在、大小和 FNV 哈希一致、
    必填字段（schema/project/drawing/artifacts/generated）；返回
    `(("ok" . T/nil) ("checked" . n) ("errors" . (("path" . p) ("reason" . "...") ...)))`；
  - 交互 `at-digital:handover-build` / `handover-verify` + 菜单「数字化交付 → 竣工交付包/校验交付包」。
- `queue.lsp`：
  - 配置 `@digital:queue-file` 默认 `""`（空=图纸目录下 `.atlisp-digital-queue.jsonl`）；
  - `at-digital:ai-queue-add (ss url token)`：尝试 push；失败则把 `{"time":..., "url":..., "body":...}`
    追加到队列文件（token 不落盘！），返回 `(("queued" . T) ("count" . n))` 或 push 成功 response；
  - `at-digital:ai-queue-list ()` 返回队列条数/摘要；
  - `at-digital:ai-queue-flush (url token)`：逐条 POST（用 `net:http-request`），成功出队，
    失败保留并记录 last error，返回 `(("sent" . n) ("remaining" . m) ("failed" . k))`；
  - 队列文件格式：每行一个 JSON 对象（字符串正确转义，用内置编码器），空行忽略；
  - 交互 `digital-queue` 菜单可选。
- 验收算例：
  - 在空白图造 1 图层/2 个图元，`(at-digital:ai-handover-build '((("project" . "T1"))) "d:/tmp/ho1")`
    （注意 opts 为 alist 字符串键）→ manifest 存在、`digital` 文件存在、若 `at-bim` 可用则
    IFC 存在；`ai-handover-verify` 返回 `ok=T`；修改 `drawing.digital.json` 一个字节后
    `verify` 返回 `ok=nil` 且 `errors` 含该文件 hash/size 失配；删除 manifest 返回 nil；
  - 未加载 `at-bim` 时 manifest `skipped` 含 `ifc`，`verify` 仍 `ok=T`（skipped 不算失败）；
  - 离线队列：`ai-queue-add` 用无效 URL `http://127.0.0.1:9/x` → 入队，`queue-list` count=1；
    再用 mock/无效 URL flush → `remaining=1`、`failed=1`；成功 URL 场景可用本地文件/模拟验证
    或至少验证移除逻辑通过注入；队列文件不含 token；旧 `ai-export/ai-push` 回归；
    lint 0 error；CAD 实测；测试后清理目录/队列。

---

### 11.9 W2.4 新包 `at-site` 详细规格（P2 可顺延）

**包骨架**
- `at-site/pkg.lsp`：`@::def-pkg`，`:NAME "at-site"`、`:FULL-NAME "施工场地布置"`、
  `:VERSION "0.1.0"`、`:CATEGORY "建筑工程"`、`:REQUIRED "base"`、`:FILES` 按实现拆分；
- 文件建议：`at-site.lsp`（配置/菜单/公共）、`crane.lsp`（塔吊）、`site.lsp`（道路/围挡/
  临建/堆场）、`stats.lsp`（统计/导出）；命名空间 `at-site:`；配置 `@site:`。
- 配置：`@site:layer-crane "SITE-CRANE"`、`@site:layer-road "SITE-ROAD"`、
  `@site:layer-fence "SITE-FENCE"`、`@site:layer-temp "SITE-TEMP"`、`@site:text-height 2.5`。
- 函数：

| 函数 | 参数 | 返回/说明 |
|---|---|---|
| `at-site:ai-tower-crane (pt radius opts)` | pt 塔吊中心、radius 臂长(mm)、opts `arm-angle`/`id`/`layer`/`block-size` | 返回图元表 `(("base" . e) ("circle" . e) ("arm" . e) ("label" . e))`；画基础矩形/塔身+覆盖圆或弧+臂线+编号文字；半径<=0 返回 nil |
| `at-site:ai-site-road (pts width opts)` | 道路中心线点表、宽度、opts `layer`/`closed` | 生成双线路缘/中心线/文字；返回图元表 |
| `at-site:ai-site-fence (pts opts)` | 围挡折线点表、opts `layer`/`height-label` | 双线/虚线围挡+可选长度标注；返回图元表 |
| `at-site:ai-site-temp-area (pt w h kind opts)` | 左下角点、w/h、kind `临建/堆场/加工棚/办公` | 矩形+填充/文字，返回图元表 |
| `at-site:ai-site-quantities (ss opts)` | 选择集/nil=全图 | `(("crane" . n) ("road-length" . l) ("fence-length" . l) ("temp-area" . a))`，只统计本包图层 |
| `at-site:ai-site-export (path)` | 输出 JSON `atlisp.site.v1` | 场地要素列表+统计；失败 nil |
| 交互 | `at-site:tower-crane`/`site-road`/`site-fence`/`site-temp`/`site-stats` | 选择/点输入 + 菜单「@施工场地」 |

- 验收：空白图构造塔吊 `(at-site:ai-tower-crane '(0 0 0) 50000 nil)` + 道路 + 围挡 +
  临建，检查图层/文字/圆半径 50000/数量统计；JSON 可解析；菜单/命令存在；
  lint 0 error；CAD 实测；测试后清理图元/图层（保留 0 层）。

---

### 11.10 W3.1 新包 `at-bms` 详细规格

**包骨架与约定**
- `at-bms/pkg.lsp`：`:NAME "at-bms"`、`:FULL-NAME "@lisp智能建筑"`、`:VERSION "0.1.0"`、
  `:CATEGORY "建筑工程"`、`:REQUIRED "base"`、`:FILES "bms" "points" "ledger" "scene" "energy" "menus"`。
- 定位：智能建筑 **CAD 数据层**（点位/设备/场景/能耗点位），不做控制器/协议通信；
  与 `at-elec`/`at-hvac`/`at-wsad` 可软集成（不反向依赖）。
- 配置：
  - `@bms:block-rules`（或外部文件 `@bms:rules-file`）默认内置规则表：
    `LIGHT*|灯*|照明* → 照明；AC*|空调*|HVAC* → 空调；ACS*|门禁* → 门禁；
    CCTV*|CAM*|摄像* → 摄像头；SENSOR*|传感* → 传感器；PANEL*|面板* → 面板；
    METER*|电表*|水表* → 计量表计`；
  - `@bms:attr-aliases`：`id=编号,ID,设备编号,位号;type=类型,TYPE;floor=楼层,FLOOR;
    room=房间,ROOM;protocol=协议,PROTOCOL;point=点位,POINT;remark=备注,REMARK;
    model=型号,MODEL;qty=数量,QTY;energy=能耗类型,ENERGY`；
  - `@bms:room-layer "ROOM"`（房间边界图层，供点位归属）；
  - `@bms:scene-file ""`（场景 CSV/LSP 路径）；
  - `@bms:layer-point "BMS-POINT"`、`@bms:layer-table "BMS-TABLE"`（出表图层可选）。
- 函数：

| 函数 | 说明 |
|---|---|
| `at-bms:--rules`/`--attr`/`--room-at (pt)` | 规则解析/属性别名读取/点所在房间（用 `ssget` 房间边界 `at-stat` 风格，无 at-stat 时用自实现点在内判定） |
| `at-bms:ai-point-list (ss opts)` | 遍历 INSERT，按规则匹配设备类型，取属性；返回行 `(("id" . "L1-LIGHT-01") ("type" . "照明") ("block" . "LIGHT") ("floor" . "1F") ("room" . "L1-101") ("protocol" . "DALI") ("point" . "开关/调光") ("model" . "X") ("remark" . ""))`；`opts` 含 `"rules"`, `"rooms"`, `"include-unmatched"`；空/无匹配返回 nil+princ |
| `at-bms:ai-device-ledger (ss opts)` | 按 `type/model/floor` 汇总：`(("type" . "照明") ("model" . "X") ("floor" . "1F") ("count" . 2))`；同时返回 `total` |
| `at-bms:ai-scene-matrix (opts)` | 读 `scene-file` 或 `opts` 的 `"rows"`（CSV 行 `(场景 触发 设备编号 动作 备注)`）；返回 `(("scenes" . ("回家" "离家")) ("sql" . nil) ("rows" . (("scene" . "回家") ("device" . "L1-LIGHT-01") ("action" . "ON") ...)) ("matrix" . (("回家" . ("L1-LIGHT-01" "ON")) ...)))`；文件不存在/空返回 nil+princ |
| `at-bms:ai-energy-points (ss opts)` | 过滤计量表计/能耗点位，汇总 `(("meter" . id) ("type" . 电表) ("floor" . ...) ("room" . ...))` + 按类型计数 |
| `at-bms:ai-export (path opts)` | `atlisp.bms.v1` JSON：`points/ledger/scenes/energy/summary`；返回路径/nil |
| 交互命令 | `at-bms:point-table`/`device-ledger`/`scene-matrix`/`energy-points`，`at-stat:make-table` 或 `table:make` 懒加载出表；菜单「@智能建筑」 |

- 场景 CSV 示例（放 `at-bms/scene-sample.csv` 并在 README 说明）：
  ```
  场景,触发条件,设备编号,动作,备注
  回家,门锁开门,L1-LIGHT-01,ON,玄关灯
  回家,门锁开门,L1-AC-01,26℃,客厅空调
  离家,一键离家,L1-LIGHT-01,OFF,
  ```
- `atlisp.bms.v1` JSON 示例：
  ```json
  {"schema": "atlisp.bms.v1", "generated": "2026-12-25T16:10:00",
   "project": "示例办公",
   "points": [{"id": "L1-LIGHT-01", "type": "照明", "block": "LIGHT-01",
               "floor": "1F", "room": "L1-101", "protocol": "DALI",
               "point": "开关/调光", "model": "X", "remark": ""}],
   "ledger": [{"type": "照明", "model": "X", "floor": "1F", "count": 2}],
   "scenes": [{"scene": "回家", "device": "L1-LIGHT-01", "action": "ON"}],
   "energy": [{"meter": "M-01", "type": "电表", "floor": "1F", "room": "L1-101"}],
   "summary": {"points": 6, "devices": 6, "scenes": 2, "energy": 1}}
  ```
- 验收算例：
  - 图层 `ROOM` 画两个闭合矩形 `(0 0)-(5000 5000)` 作为 `L1-101`、`(6000 0)-(11000 5000)`
    作为 `L1-102`；插入 6 个块（`LIGHT-01`×2、`AC-01`、`ACS-01`、`CCTV-01`、`PANEL-01`），
    分别放在两个房间内/外，带属性 `编号/楼层/协议/点位/型号`；
    `ai-point-list nil nil` → 6 行，`room` 归属与坐标一致（放房外的记录 room=""）；
  - `ai-device-ledger nil nil` 按类型汇总总数 6；`scene-sample.csv` 2 场景 3 行 →
    `ai-scene-matrix` matrix 2 场景、rows 3；`ai-energy-points` 对无计量块返回 nil/空；
    加 `METER-01` 后返回 1；`ai-export` JSON `json.loads` 通过且 summary 计数；
  - 旧 `at-elec`/`at-hvac`/`at-wsad` 不回归（未改动）；lint 0 error；CAD 实测；清理测试图元/文件。

---

### 11.11 W3.2 `at-pm` 版本/修订元数据详细规格

- 子模块：`at-pm/` 独立 git 仓库；先读 `at-pm/AGENTS.md`（如有）与根 `AGENTS.md` 子模块规则。
- 文件：新增 `at-pm/version.lsp`，在 `at-pm/pkg.lsp` `:FILES` 追加 `"version"`；
  版本按子模块递增；主仓库只升级 `at-pm` 指针（提交信息 `sync sub`）。
- 依赖：`@pm:ai-title-read` / `@pm:ai-title-fields`（`title-extra.lsp` 已存在）与
  `@pm:title-canonical` 别名；无图框块时返回 nil+princ。
- 配置：`@pm:revision-fields` 默认 `"工程名称;子项名称;图名;图号;专业;版次;日期"`；
  `@pm:revision-required` 默认 `"工程名称;图号;图名;版次;日期"`；
  `@pm:revision-date-format` 默认 `"YYYY-MM-DD"`（接受 `YYYYMMDD` 与 `YYYY-MM-DD`）；
  `@pm:revision-version-chars` 默认 `"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ-abc"`。
- 函数：

| 函数 | 说明 |
|---|---|
| `@pm:ai-drawing-meta (ss opts)` | `ss` 选择集/图框块列表/nil=全图 INSERT；匹配图框块（`@pm:tukuang` 或模式 `*图框*,TK-*`，可 opts `"patterns"`）；返回行 `(("handle" . h) ("block" . name) ("工程名称" . "...") ("图号" . "...") ("版次" . "...") ("日期" . "...") ...)`；无匹配返回 nil+princ |
| `@pm:ai-revision-audit (ss opts)` | 对每个图框及跨图框检查：`META-MISSING`（必填空）、`REV-FORMAT`（版次空/字符非法/长度>8）、`DATE-FORMAT`（非 8/10 位数字日期格式）、`DRAWING-NO-DUP`（图号重复）、`REV-ORDER`（同图号版次重复为 `REV-DUP`）；返回 `(("schema" . "atlisp.drawing-meta.v1") ("total" . n) ("rows" . meta-rows) ("violations" . rows) ("summary" . ((by-code . ...) ...)))` |
| `@pm:ai-meta-json (ss opts)` | 返回上述 JSON 字符串（内置编码器） |
| `@pm:drawing-meta` / `@pm:revision-audit` | 交互命令打印前 N 条；菜单「工程管理 → 图纸信息 / 版本审计」 |

- 验收算例：
  - 构造 3 个图框块 `TK-A3`：`TK1` 信息全合法（图号 A-101、版次 1、日期 2026-12-25）；
    `TK2` 缺版次、日期 `2026/13/40`；`TK3` 图号 A-101（与 TK1 重复）、版次 `1`；
    `@pm:ai-drawing-meta nil nil` 返回 3 行且字段正确；
    `@pm:ai-revision-audit nil nil` 命中 `META-MISSING`/`DATE-FORMAT`/`DRAWING-NO-DUP`
    （若 TK3 与 TK1 版次相同可同时 `REV-DUP`），合法图框 0 违规；
  - `ai-meta-json` JSON 可解析；旧 `@pm:ai-title-read/ai-title-write` 回归；lint 0 error；
    CAD 实测；子模块提交 + packages 指针同步；测试后清理图块。

---

### 11.12 W3.3 案例演示与回归详细规格

**脚本文件（`docs/demo/`，新增）**
- `docs/demo/README.md`：前置（@lisp 环境、加载包、测试 CAD）、每个脚本的输入/输出/清理、
  对应官网页面与案例编号。
- `docs/demo/haozhuyi-case01-prefab.lsp`：
  - 建 2 个构件块（或使用 `prefabricated-building` 示例块）→ `ai-prefab-bom` →
    `ai-prefab-status-set` → `ai-prefab-export` → `at-digital:ai-handover-build` →
    `at-digital:ai-handover-verify`；
  - 打印/返回摘要：BOM 行数、重复数、状态数、manifest 路径、verify OK。
- `docs/demo/haozhuyi-case02-plm-handover.lsp`：
  - 建图框块含图签属性 → `@pm:ai-drawing-meta` → `@pm:ai-revision-audit` →
    `at-digital:ai-export-rich` → `at-digital:ai-handover-build`（含 check）→ `verify`；
  - 演示 `at-digital:ai-queue-add` 无效 URL 入队/清点；
- `docs/demo/haozhuyi-case03-ai-review.lsp`：
  - 建违规图元/块/图签 → `at-validate:ai-governance-check`（include-proxy/quality）→
    `at-validate:ai-governance-json` / `ai-governance-sheet` → `at-proxy:ai-risk-report` →
    `at-library:ai-audit-drawing` → 汇总输出；
- 每个脚本末尾可选清理函数（删除本脚本创建的图元/块/图层/临时文件），支持参数
  `cleanup=T/nil` 或在 README 提供清理片段；演示脚本不得调用 `entsel/getpoint`。

**回归矩阵**
- 每包：`atlisp-lint --file` 修改文件 0 error；`./validate-all.sh <pkg> --no-audit` PASSED。
- CAD：AutoCAD 24.1s（.53/.55 任一）+ ZWCAD（可用时 `.51` 或测试机）；每个 W 条目
  至少 1 条 `eval_lisp_with_result` 记录（返回真实值），大型/批处理记录耗时；
  失败/边界用例同样记录。
- 清理检查：空白图 `(if (setq s (ssget "_X")) (sslength s) 0)` 返回 0（或恢复原数）；
  临时文件删除；系统变量（DIMZIN/FILEDIA/CMDECHO/CLAYER/OSMODE）恢复。
- 文档：每个包 README/PLAN 增加「好逐易官网能力映射」小段或链接本计划；`PLAN-INDEX.md`
  回填各 W 完成状态/日期；版本号一致性检查。

---

## 12. 文件改动清单（按任务）

| 任务 | 新增文件 | 修改文件 | 版本变化 |
|---|---|---|---|
| W1.1 | `at-digital/extract.lsp` `quality.lsp` `batch.lsp` | `at-digital/digital.lsp` `pkg.lsp` `README.md` `PLAN.md` | 0.1.0→0.2.0 |
| W1.2 | — | `at-proxy/at-proxy.lsp` `menus.lsp` `pkg.lsp` `README.md` `PLAN.md` | 0.1.1→0.2.0 |
| W1.3 | `at-validate/governance.lsp` `governance-sample.lsp` | `at-validate/rules.lsp` `pkg.lsp` `README.md` `PLAN.md` | 0.3.3→0.4.0 |
| W1.4 | `at-library/reuse.lsp`；`std-details/std-meta.lsp` | `at-library/pkg.lsp` `README.md` `PLAN.md`（及 `audit.lsp` 现有接入）；`std-details/std-details.lsp` `pkg.lsp` `README.md` | at-library 0.1.9→0.2.0；std-details 0.1.0→0.2.0 |
| W2.1 | `prefabricated-building/prefab-data.lsp` | `prefabricated-building/menus.lsp` `pkg.lsp` `README.md` `PLAN.md` | 0.1.1→0.2.0 |
| W2.2 | `at-bim/progress.lsp` `clash-report.lsp` | `at-bim/check.lsp` `pset.lsp` `io.lsp` `ifc-write.lsp`（并 PSet）`pkg.lsp` `README.md` `PLAN.md` | 0.6.0→0.7.0 |
| W2.3 | `at-digital/handover.lsp` `queue.lsp` | `at-digital/pkg.lsp` `README.md` `PLAN.md` | 0.2.0→0.3.0 |
| W2.4 | 新包 `at-site/*`（pkg/源码/README/PLAN） | — | 0.1.0 |
| W3.1 | 新包 `at-bms/*`（pkg/源码/README/PLAN/scene-sample.csv） | — | 0.1.0 |
| W3.2 | `at-pm/version.lsp` | `at-pm/pkg.lsp` `README.md` `PLAN.md`；`packages` 子模块指针 | 子模块版本递增 |
| W3.3 | `docs/demo/README.md` `docs/demo/haozhuyi-case0*.lsp` `docs/haozhuyi-demo-cases.md` | 各相关包 README/PLAN、`PLAN-INDEX.md`、本计划执行记录 | — |

> 注：`at-library/audit.lsp`、`std-details/` 当前在工作区可能属于用户在建内容（未跟踪/
> 未提交）。W1.4 落地前先与用户确认其提交口径，不覆盖/不混提交；若尚未提交，以
> `git add` 只纳入本次 W1.4 相关文件，或请用户先提交基线。

---

## 13. 周计划（9 周）

| 周 | 日期（2026-12-26 起） | 主要任务 | 交付/门禁 |
|---|---|---|---|
| 第 1 周 | 12-26 ~ 12-31 | W0.1 / W0.2 / W0.3；W1.1 规格与夹具设计 | 本文档 + 契约清单 + 案例算例初稿；W1.1 设计冻结 |
| 第 2 周 | 01-01 ~ 01-09 | W1.1（16h）；W1.2 启动 | `at-digital` 深度抽取/质量/批量 CAD 实测通过；提交 1 |
| 第 3 周 | 01-10 ~ 01-16 | W1.2 收尾 + W1.3（12h）+ W1.4（10h） | **W1 门禁**：风险诊断/治理规则/图库复用演示通过；提交 2~3 |
| 第 4 周 | 01-17 ~ 01-23 | W2.1（12h）+ W2.2 进度部分 | 装配式 BOM/状态导出实测；BIM 进度字段落库 |
| 第 5 周 | 01-24 ~ 01-30 | W2.2 碰撞报告 + W2.3（14h） | 4D/碰撞报告 + 交付包/校验/离线队列实测；提交 4~5 |
| 第 6 周 | 01-31 ~ 02-06 | W2.4（P2，14h，可顺延）+ W2 回归测试 | **W2 门禁**：案例 01/02 演示通过；提交 6 |
| 第 7 周 | 02-07 ~ 02-13 | W3.1（18h，前 12h）+ W3.2 启动 | `at-bms` 点位/台账 CAD 实测；`at-pm` 版本抽取 |
| 第 8 周 | 02-14 ~ 02-20 | W3.1 收尾 + W3.2 收尾 + W3.3 脚本 | 智能建筑演示 + 版本审计 + 三案例脚本可运行；提交 7~8 |
| 第 9 周 | 02-21 ~ 02-27 | W3.3 双 CAD 回归、文档同步、问题修复 | **阶段门禁**：全部验收、案例 03/双 CAD 通过；提交 9 + 计划回填 |

> 估算以单人/单会话约 18h/周为基准；W2.4、W3.2 为 P2 可延后；若某周未达标，
> 优先保住 W1/W2 的 P0/P1 能力与 CAD 实测，不削减验收质量。

---

## 14. 测试夹具与验证命令模板

### 14.1 通用命令

```bash
cd /home/vitalgg/atlisp/packages
# 单文件 lint
node ../atlisp-lint/bin/atlisp-lint --file <pkg>/<file>.lsp
# 包级验证（lint + project + 跨文件；不跑全仓审计加快速度）
./validate-all.sh <pkg> --no-audit
# JSON 校验（示例）
python3 -c "import json;d=json.load(open('d:/out/a.json'));assert d['schema']=='atlisp.digital.v1'"
```

### 14.2 CAD 真机调用模板（MCP `eval_lisp_with_result`）

```lisp
;; 1) 加载当前修改文件（远程路径 w:/atlisp/packages/...；新文件可避免 .lsp 缓存）
(load "w:/atlisp/packages/<pkg>/<file>.lsp")
;; 2) 构造夹具（entmakex/entmake 或 vla-InsertBlock）
;; 3) 调用 AI 入口并收集结构化结果
(setq r (vl-catch-all-apply 'at-xxx:ai-yyy (list ...)))
(list (vl-catch-all-error-p r)
      (if (vl-catch-all-error-p r) (vl-catch-all-error-message r) r))
;; 4) 清理（删除测试图元/块/图层/文件，恢复系统变量）
```

> 禁止在 eval 中调用 `entsel/getstring/getpoint/command` 等待输入（会触发 CAD stall）；
> 交互命令的存在性只检查 `(type c:xxx)` 或静态检查，交互流程用其调用的 AI 入口/直接回调
> 验证；如必须用 `command`，确保所有提示都有参数、结束后确认 `cmdactive=0`。
> 远程测试改完同名 .lsp 后若加载旧内容（CAD 文件缓存），复制为新文件名或直接
> 用 `load` 新路径验证，测试后删除临时副本；SMB 新文件可见性延迟时等待/用已有文件。

### 14.3 各任务核心断言清单（摘要）

| 任务 | 必测正例 | 必测反例/边界 | 回归 |
|---|---|---|---|
| W1.1 | 全字段 JSON、质量分、批量 2 文件 | 空图/空选择、无 AccoreConsole、非法目录、空属性/坏图层 | 旧 `ai-export`/`ai-push` |
| W1.2 | 代理样本统计/风险等级/JSON | 0 代理、未知实体、失败预览超上限 | `ai-convert`/`ai-purge`/`class-report` |
| W1.3 | 5 类新规则逐条命中、score、JSON/PDF | 空规则/空图、依赖缺失（at-proxy/at-digital 未加载） | 旧 `ai-check`/`ai-relation-check`/`ai-fire-check`/`ai-check-sheet` |
| W1.4 | 重复块相似度、推荐、复用率；std meta 过滤/导出 | 空选择、无 meta、无库、未知 ID | `ai-audit-*`/`ai-replace-block`；`std:insert/search/info` |
| W2.1 | 5 构件 BOM/汇总/重复/状态/JSON/CSV | 空选择、非法状态、非构件图元、无属性 | `rate`/`gen-detail`/`beam`/`slab` |
| W2.2 | 进度 set/get/report、碰撞 1 对/体积/JSON | 非法 status/percent、无进度、空层、无碰撞 | `ai-clash`、`ai-export-json`、IFC 自检 0 error |
| W2.3 | manifest、verify OK、offline queue | 篡改文件、缺依赖 skipped、无效 URL | 旧 `ai-export`/`ai-push` |
| W2.4 | 塔吊/道路/围挡/临建/统计/JSON | 半径<=0、空点表、空选择 | 菜单/命令存在 |
| W3.1 | 6 点位/台账/场景矩阵/能耗/JSON | 无块、无房间、无 CSV、未知块 | 不破坏其他专业包 |
| W3.2 | 3 图框图元/元数据/审计/JSON | 无图框、缺属性、重复图号、坏日期 | `@pm:ai-title-read/write` |
| W3.3 | 3 案例脚本端到端 | 清理/缺包降级 | 全包 `validate-all` + 双 CAD 冒烟 |

---

## 15. 需求追踪矩阵（官网 → 任务 → 验收证据）

| 官网页面/内容 | 任务 | 验收证据（产出） |
|---|---|---|
| 首页「DWG 深度解析 / 传统图纸梳理与 AI 化」 | W1.1 | `at-digital:ai-extract/ai-quality-summary/ai-export-dir` 实测 JSON + PLAN 记录 |
| 首页「解析风险诊断：代理对象与未知实体」 | W1.2 | `at-proxy:ai-risk-report/ai-risk-json` 样本实测 + PLAN |
| 首页「双轨智能校验 / AI 辅助审图方案」 | W1.3 | `at-validate:ai-governance-check/json/sheet` 算例 + PDF/JSON |
| 首页「知识库 MCP/REST」数据供给 | W1.1 + W2.3 | schema 契约文档 + manifest/verify 脚本输出 |
| 洞察/方案「图纸复用与标准详图库」 | W1.4 | 重复块/复用率算例 + `std:export-catalog` |
| 案例 01「装配式构件深化数据与生产管理」 | W2.1 + W2.3 | `ai-prefab-bom/status/export` + 交付包 manifest |
| 案例 02「PLM 流程自动化 / 图纸版本」 | W2.3 + W3.2 | 图签/版本审计 JSON + `ai-handover-build/verify` |
| 案例 03「AI + CAD 智能体合规分析」 | W1.2 + W1.3 + W3.3 | 治理检查/风险/图库审查报告 + case03 脚本 |
| 智能建筑页「点位设计 / 设备台账 / 场景联动 / 能耗」 | W3.1 | `at-bms:ai-point-list/device-ledger/scene-matrix/energy-points/export` |
| 智能建造页「BIM 施工深化 / 碰撞 / 4D / 场地布置 / 数字交付」 | W2.2 + W2.3 + W2.4 | 碰撞报告 JSON/CSV、进度字段、交付包、`at-site` 实测 |
| Worker 21+21 选题与已发布 32+19 页 | 全部 | `docs/haozhuyi-demo-cases.md` + 各包 README/PLAN + 双 CAD 回归 |

---

## 16. 执行记录（落地时回填）

| 日期 | 任务 | 提交 | 验证摘要 | 状态 |
|---|---|---|---|---|
| 2026-12-25 | 本文档/索引 | `fb2e946` / `7ea40a2` | 文档初版→详细版 | ✅ |
| | W0.2 | | | ⬜ |
| | W0.3 | | | ⬜ |
| | W1.1 | `8e2d637` | at-digital 0.2.0：深抽/质量(score=92)/UTF-8 JSON/批量失败清单；lint+CAD 实测 | ✅ |
| | W1.2 | `42a3810` | at-proxy 0.2.0：风险报告/未知实体/JSON/菜单；无代理 total=0/low；lint+CAD 实测 | ✅ |
| | W1.3 | `1614b21` | at-validate 0.4.0：5 类治理规则/JSON/意见书；8 种违规码命中；lint+CAD 实测 | ✅ |
| | W1.4 | | | ⬜ |
| | W2.1 | `7d91c9f` | prefabricated-building 0.2.0：BOM/状态 XData/JSON/CSV；5 构件/重复/状态实测 | ✅ |
| | W2.2 | `1571f4e` | at-bim 0.7.0：进度/4D PSet+JSON/碰撞报告 JSON/CSV；三构件实测 | ✅ |
| | W2.3 | `3cf0309` | at-digital 0.3.0：manifest/交付包/校验/离线队列；篡改校验与队列实测 | ✅ |
| | W2.4 | | | ⬜ |
| | W3.1 | | | ⬜ |
| | W3.2 | | | ⬜ |
| | W3.3 | | | ⬜ |

---

## 17. 开放问题（开工前/各阶段前确认）

1. `at-digital` 深度抽取字段是否与 `server` `/api/digital/deliver`、`agent`/`atlisp-dwg-kb`
   已有消费字段冲突？W0.2 盘点后与外部仓库对齐一次（只增不改）。
2. 交付包文件校验算法：先用本地 FNV-1a 32（无网络/无额外库依赖）；若客户/平台要求
   SHA-256/MD5，是否允许在 `lib` 新增纯 LISP 实现或要求服务端计算？
3. `at-pm` 图框块/属性标签在各项目差异大：`@pm:title-fields` 与别名表需以项目实际
   图签为准确认；W3.2 内置规则只作示例，不做强条格式。
4. 智能建筑点位/场景的块名与属性约定：是否有现成的企业/项目块库可提供样例？
   若没有，W3.1 先按本文档 `@bms:block-rules` 样例落地，实际项目再导入覆盖。
5. 施工总平面 `at-site` 的图元约定/出图标准（图层、颜色、文字、图例）待项目样本；
   P2 可按最小切片先行，不阻塞 P0/P1。
6. 测试机 AccoreConsole / 双 CAD 环境可用性：W1.1 批处理与 W3.3 双 CAD 冒烟需确认
   测试机有 AutoCAD 与 ZWCAD；若只有单 CAD，记录缺口并标为待补。
7. 规范限值/示例数据口径：`at-validate` 治理规则与 `prefabricated-building` 重量/体积
   默认值均为示例，正式对外不作为审查/计价结论，需专业校核签署。
