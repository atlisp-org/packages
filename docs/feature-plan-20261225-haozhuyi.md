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
