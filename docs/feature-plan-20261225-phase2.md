# @lisp 应用包下一阶段开发计划（2026-12-26 ~ 2027-12-31）

> 上位文档：[`strategy-20261225.md`](strategy-20261225.md)（12 个月战略目标）。
> 第一波详细计划：[`feature-plan-20261225-haozhuyi.md`](feature-plan-20261225-haozhuyi.md)
> （2026-12-26 ~ 2027-02-27，W0~W3；截至 2026-12-25 已完成 W1.1/W1.2/W1.3/W2.1/W2.2/W2.3）。
> 本文件承接战略目标，给出：
> - **Part A**：Q1 剩余任务（W1.4、W2.4、W3.1~W3.3）与硬化收口；
> - **Part B**：2027-Q2 行业化/深化开发计划；
> - **Part C**：2027-Q3 平台化/生态化开发计划；
> - **Part D**：2027-Q4 规模化/商业闭环计划。
> 约定：CAD 功能验收一律真机（MCP `eval_lisp_with_result`）；lint 0 error；不弹模态框；
> schema 向后兼容；跨仓接口先在 `docs/ai-contract`/schema 中登记。

---

## 0. 现状基线与总体路线

### 0.1 已完成（可直接复用的基础）

| 能力 | 包/版本 | 关键入口 | 状态 |
|---|---|---|---|
| 深度抽取/质量/批量/交付包/离线队列 | `at-digital 0.3.0` | `ai-extract`/`ai-quality-summary`/`ai-export-dir`/`ai-handover-build`/`ai-handover-verify`/`ai-queue-*` | ✅ |
| 代理风险诊断 | `at-proxy 0.2.0` | `ai-risk-report`/`ai-risk-json`/`risk-report` | ✅ |
| 图纸治理规则包 | `at-validate 0.4.0` | `ai-governance-check`/`ai-governance-json`/`ai-governance-sheet` | ✅ |
| 装配式 BOM/状态/导出 | `prefabricated-building 0.2.0` | `ai-prefab-bom`/`ai-prefab-status-set/get`/`ai-prefab-export` | ✅ |
| BIM 进度/4D + 碰撞报告 | `at-bim 0.7.0` | `ai-progress-*`/`ai-clash-report`/`ai-clash-export` | ✅ |
| 基础构建/建模/审图/图库/专业包 | `base`、`at-library`、`at-validate`、`at-arch`、`at-elec`、`at-hvac`、`at-wsad`、`at-interior`、`at-hotel`、`at-evac` 等 | 各自菜单/`ai-*` | ✅ 既有 |

### 0.2 尚未完成（本计划覆盖）

- Q1 剩余：`W1.4` 图库复用/标准节点元数据（受用户在建 `at-library`/`std-details` 文件口径影响，需先确认提交基线）；`W2.4` `at-site`；`W3.1` `at-bms`；`W3.2` `at-pm` 版本审计；`W3.3` 三案例演示与双 CAD 回归。
- Q2~Q4：专业规则包、性能/大图、IFC/模型比对、企业图库/复用、脱敏与分级、平台化/发布链路、MCP/agent 工作流模板、案例与规模化。

### 0.3 全年阶段总览

| 阶段 | 时间 | 主题 | 主要战略支柱 | 估算（粗） |
|---|---|---|---|---:|
| **Part A Q1 收口** | 2026-12-26 ~ 2027-02-27 | 补齐官网对齐 W1.4/W2.4/W3 + 硬化 | S1/S2/S3/S4/S5 | ≈72h |
| **Part B Q2 深化** | 2027-03-01 ~ 2027-06-30 | 行业化规则包/性能/模型比对/智能建筑深化/安全分级 | S1/S2/S3/S4/S5 | ≈180h |
| **Part C Q3 平台化** | 2027-07-01 ~ 2027-09-30 | schema/SDK/工作流模板/发布与生态 | S1/S5 | ≈140h |
| **Part D Q4 规模化** | 2027-10-01 ~ 2027-12-31 | stable 矩阵/案例库/培训/年度复盘 | S3/S4/S5 | ≈100h |

---

## 1. Part A：Q1 收口（2026-12-26 ~ 2027-02-27，≈72h）

> 详细字段/JSON 示例/Schema 见 `feature-plan-20261225-haozhuyi.md` §11，本节补充
> 执行顺序、前置条件、验收口径与收口任务。

### A1. W1.4 `at-library` 复用与 `std-details` 节点元数据（10h，P1）

- **前置条件（必须先做）**：当前工作区存在未提交/用户在建的
  `at-library/audit.lsp`、`at-library/pkg.lsp` 等修改以及整个 `std-details/`（未跟踪）。
  开工前确认并固化基线（建议由用户或单独提交 `chore: 纳入 at-library audit/std-details 基线`），
  之后 W1.4 单独提交；不得覆盖/丢失已有 `audit.lsp` 与 `std-details` 功能。
- 文件：
  - `at-library/reuse.lsp`（新增，`:FILES` 登记，版本 0.1.x → 0.2.0）：重复块检测、
    图块推荐、复用报告；复用 `audit.lsp`/`catalog.lsp`/`library.obj` 现有接口。
  - `std-details/std-meta.lsp`（新增，`:FILES` 登记，0.1.0 → 0.2.0）：
    `*std-meta*` 与 `std:meta-get/set/filter`、`std:ai-search`、`std:export-catalog`；
    不改 `*std-catalog*` 8 元组结构，旧 `std:search/info/insert` 行为保持。
- 关键实现点：
  - `at-library:ai-duplicate-blocks (scope tol)`：按块定义图元签名（类型计数+bbox 尺寸+属性标签）
    识别完全相同（similarity=1.0）与仅 bbox 相同（0.7）；结果按确定性顺序；
  - `at-library:ai-recommend-block (name)`：本地元数据/图库/标准节点建议；
  - `at-library:ai-reuse-report (ss)`：`total/unique/unknown/reusable/reuse-rate`；
  - `std:ai-search (kw opts)` 支持 `status`（candidate/reviewed/approved）/limit；
  - JSON/CSV 导出 UTF-8；不触发联网安装。
- 验收：同名异几何/同几何异名块候选识别；`std` 状态过滤与导出可解析；旧接口回归；
  `./validate-all.sh at-library --no-audit`、`std-details` 全通过；CAD 实测并清理。
- 风险：用户在建文件未提交前不要强行合并；若暂无法确认，先做 `std-details/std-meta.lsp`
  独立文件并把 `at-library/reuse.lsp` 作为待提交分支/补丁保存，不阻塞 A2/A3。

### A2. W2.4 新包 `at-site` 施工总平面布置（14h，P2 可顺延）

- 文件：新包 `at-site/`：`pkg.lsp`、`at-site.lsp`、`crane.lsp`、`site.lsp`、`stats.lsp`、
  `menus.lsp`、`README.md`、`PLAN.md`；命名空间 `at-site:`，配置 `@site:`。
- 最小切片（按 `feature-plan-20261225-haozhuyi.md` §11.9）：
  `ai-tower-crane`（基础/臂/覆盖圆/编号）、`ai-site-road`、`ai-site-fence`、
  `ai-site-temp-area`、`ai-site-quantities`、`ai-site-export`（`atlisp.site.v1`）；
  菜单「@施工场地」；不在本切片做复杂规范校验。
- 验收：1 塔吊 + 道路 + 围挡 + 临建；图层/标注/半径/统计/JSON 正确；CAD 实测；
  lint 0 error；测试后清理。若 Q1 排期满，可在 A1/A3/A4 后顺延到 Q2 初。

### A3. W3.1 新包 `at-bms` 智能建筑数据层（18h，P1）

- 文件：新包 `at-bms/`：`pkg.lsp`、`bms.lsp`、`points.lsp`、`ledger.lsp`、`scene.lsp`、
  `energy.lsp`、`menus.lsp`、`scene-sample.csv`、`README.md`、`PLAN.md`。
- 最小切片（按 `haozhuyi` §11.10）：
  `ai-point-list`（点位/设备/房间归属）、`ai-device-ledger`、`ai-scene-matrix`（CSV 行）、
  `ai-energy-points`、`ai-export`（`atlisp.bms.v1`）；菜单「@智能建筑」；
  配置 `@bms:block-rules` / `@bms:attr-aliases` / `@bms:room-layer` / `@bms:scene-file`。
- 验收：6 点位块 + 2 房间 → 6 行点位/房间归属正确；台账汇总 6；场景样例 2 场景 3 行；
  JSON 可解析；空输入/无块返回 nil+princ；CAD 实测；lint 0 error；测试清理。

### A4. W3.2 `at-pm` 图纸版本/修订元数据与审计（10h，P1/P2）

- 前置：`at-pm` 是独立子模块，先读 `at-pm/AGENTS.md`（如有）并单独提交，再在 `packages`
  升级指针（提交信息 `sync sub`）。
- 文件：`at-pm/version.lsp`（`pkg.lsp` 登记）：`@pm:ai-drawing-meta`、
  `@pm:ai-revision-audit`、`@pm:ai-meta-json`、交互 `drawing-meta`/`revision-audit`；
  复用 `@pm:ai-title-read`/`@pm:title-canonical`。
- 验收：3 图框（1 合法、1 缺版次+坏日期、1 重复图号）准确命中 `META-MISSING`/`DATE-FORMAT`/
  `DRAWING-NO-DUP`；JSON 可解析；旧 `@pm:ai-title-*` 回归；lint/CAD 实测；子模块+指针同步。

### A5. W3.3 三案例演示与回归收口（8h，P1）

- 产出：`docs/haozhuyi-demo-cases.md` 定稿、`docs/demo/README.md`、
  `docs/demo/haozhuyi-case01-prefab.lsp`、`case02-plm-handover.lsp`、`case03-ai-review.lsp`；
  每个脚本用真实包函数串起端到端流程，不在脚本里调用交互输入；末尾清理可选。
- 验收：三脚本在空白图/夹具上跑通并输出预期 JSON/表格/意见书/交付包；至少
  AutoCAD 24.1s + ZWCAD 冒烟；全相关包 `validate-all.sh` 通过；实测记录回填计划表。

### A6. Q1 硬化收口（12h，P1）

| 任务 | 内容 | 验收 |
|---|---|---|
| A6.1 完整环境 IFC/PSet 验证 | 在完整 `at-bim` 环境补跑 `ai-ifc-selftest`/IfcOpenShell 校验，确认 W2.2 进度 PSet 导出不破坏 IFC4 schema/EXPRESS | 0 error；记录进程/版本/日期 |
| A6.2 批量外部 DWG 导出可行性 | 调查 AccoreConsole 无 @lisp 初始化导致 `ai-export-dir` 外部文件失败的问题：评估安装/启动脚本加载 kernel 的可行性，或明确写入 README 限制与替代方案（如由 `server`/批处理调用 CAD 实例） | 产出 `docs/batch-export-notes.md`；若可行则脚本/加载器实现并实测 |
| A6.3 合同/schema 清单 | 汇总 W1/W2 新增 JSON schema 与消费方，产出 `docs/schemas/README.md`（字段/版本/示例/验证命令） | 所有 schema 有示例与解析校验；后续 Q2/Q3 复用 |
| A6.4 文档与索引 | 各包 README/PLAN/AI 表/版本一致；`PLAN-INDEX.md`/战略文档状态同步 | 一致性检查脚本或人工清单通过 |

---

## 2. Part B：2027-Q2 行业化与深化（2027-03-01 ~ 2027-06-30，≈180h）

目标：从「核心流程可跑」进入「按行业/专业可落地、性能与安全可交付」。

### B1. 专业治理规则包体系（≈40h，P1，S2）

- 落点：`at-validate`（主）+ `at-material`/`at-arch`/`at-structure` 可选规则数据。
- 交付：
  - 规则包文件：`rules-profiles/arch.lsp`、`struct.lsp`、`mep.lsp`、`elec.lsp`、
    `plumb.lsp`（建筑/结构/暖通/电气/给排水），每条规则标注适用范围/示例值/校核状态；
  - `at-validate:governance-rules-load` 支持 `profile`（字符串/路径）与多文件合并；
    `ai-governance-check` opts 增加 `"profile"`；`by_rule` 输出 profile；
  - 规则包模板/校验：`at-validate:rules-validate (rules)` 返回规则结构与冲突问题；
  - 与 `at-material` 目录、`at-library` 图库、`at-validate` 消防/图签/关系规则联动的
    组合 profile（可配置 `"include"`）。
- 验收：每个专业 profile 可用导入；各至少 5 条可执行规则与 1 组 CAD 夹具；
  `ai-governance-check` 对 profile 命中正确；JSON/意见书正常；文档与示例更新；
  不把示例值标成规范强条（强制 `status/source` 字段）。
- 风险：规范值需专业校核；规则参数外置，内置只作示例。

### B2. 大图性能与标准契约 v2（≈30h，P1，S1）

- 落点：`at-digital`（主）、`lib`（如共享 JSON/表格/流式工具）、测试夹具脚本。
- 交付：
  - 10k/50k 图元基准脚本（`docs/bench/extract-bench.lsp` 或 Python 生成 DXF 夹具），
    记录 `ai-extract`/`ai-quality-summary` 各 `opts` 耗时、内存/命令耗时；
  - 优化：一次性遍历、`detail`/`quality`/`text-detail` 开关、避免重复 `entget`/`ssget`；
    目标 10k 图元 `ai-extract (detail 0)` ≤5s、完整 ≤10s（按实测基线调整）；
  - 契约 v2 提案：`docs/schemas/atlisp.digital.v1.1.md` / 字段兼容说明；
    可选的 `schema_minor` 2 字段（如 `blocks` 细化、`xrefs` 等）；
  - 共享 JSON 编码器/解析器若被 ≥2 包重复实现（at-digital/at-proxy/at-validate/
    prefab/bim），评审后提取纯 LISP 函数到 `lib/src/json/`，包侧 lazy fallback。
- 验收：基准前后对比数据；10k 目标达标或给出瓶颈报告；旧 schema 字段/调用不变；
  `json` 通用函数有 CAD 实测；lint 0 error；文档记录。

### B3. 模型比对与 IFC/JSON 联动（≈30h，P1，S3）

- 落点：`at-bim`（主）、`scripts/`（可选 Python IFC 校验）、`at-digital` 交付包。
- 交付：
  - `at-bim:ai-model-diff (file1 file2 opts)`：基于现有 JSON 导入/导出的模型差异
    （新增/删除/参数变化/楼层变化），返回 `atlisp.bim-diff.v1` alist + JSON/CSV；
  - `at-bim:ai-ifc-parity (json opts)` 或 `scripts/ifc_quality_audit.py` 扩展：
    对导出的 IFC 与 JSON 构件数/PSet/进度字段做一致性检查（复用现有 IfcOpenShell 审计）；
  - `at-digital:ai-handover-build` 支持 artifact `twin`/`clash`/`model-diff` 可选附件；
  - `at-bim:ai-export-twin` 确认含进度/PSet。
- 验收：两个模型 JSON 差异准确（新增/删除/修改各至少 1 个）；IFC parity 审计 0 error；
  交付包含 twin/clash 附件时 verify 通过；CAD/脚本实测记录。

### B4. 智能建筑 `at-bms` 深化与 MEP 联动（≈28h，P1，S4）

- 落点：`at-bms`（主）、`at-elec`/`at-hvac`/`at-wsad`（软依赖/示例）、`at-digital`。
- 交付：
  - 点位/台账输出到 CAD 表格（`at-stat:make-table` 或 `table:make` lazy）；
  - `at-bms:ai-import-rules (file)` / `ai-export-rules (path)`，支持企业块规则文件；
  - `at-bms:ai-scene-table (opts pt)` 场景矩阵出表；
  - `at-bms:ai-validation (opts)` 检查点位缺属性/无房间/重复编号/协议缺失；
  - 与 `at-elec` 回路/负荷统计结果合并生成设备台账的演示脚本；
  - `at-digital:ai-handover-build` 可选 include-bms 生成 `bms.json`。
- 验收：表格可出图；规则导入导出一致；校验命中 4 类问题；BMS+电气体量数据
  交付包 verify 通过；CAD 实测；文档更新。

### B5. 企业图库/标准节点与复用运营（≈24h，P2，S1）

- 落点：`at-library`、`std-details`、`at-pm`。
- 交付：
  - `at-library:ai-local-scan-diff (roots)`：增量扫描（新增/删除/变更）与缓存清单
    （文件大小/时间/摘要），用于企业库同步；失败不清空旧数据；
  - `at-library:ai-library-audit-export (path)` 输出库健康报告（重复/缺元数据/未分类）；
  - `std-details` 审核工作流：`std:meta-set` 支持 reviewed-by/reviewed-at/version/source，
    `std:ai-export-review (path)` 导出审核清单；candidate→reviewed→approved 约束；
  - `at-library:ai-recommend-block` 增加按属性/尺寸匹配排序（可选）。
- 验收：增量扫描夹具（新增/删除/修改各 1）正确；审核状态过滤/导出可解析；
  旧接口回归；CAD 实测；文档。

### B6. 数据安全与分级脱敏导出（≈20h，P1，S5）

- 落点：`at-digital`（主）、`at-validate`（报告脱敏选项）。
- 交付：
  - `at-digital` 配置/opts：`security-level`（public/internal/confidential）、
    `redact-tags`（属性标签）、`redact-layers`（图层模式）、`redact-text`（是否脱敏文本）；
  - `ai-extract/ai-handover-build` 按级别过滤/脱敏：confidential 默认不含 text/attributes
    或仅保留白名单；manifest 记录 `security` 字段；
  - 上传/离线队列 token 安全复核（不落盘/不打印/日志不含 header）；
  - `docs/security-export.md` 口径说明（与 server/kb 权限分工）。
- 验收：构造含手机号/邮箱/敏感属性的图元，按 public/internal/confidential 导出字段差异正确；
  token 不出现在队列/日志；verify 通过；CAD 实测。

### B7. 研究与原型：城市体检 / 施工场地后续（≈16h，P2，S4/S3）

- 交付：
  - 调研文档 `docs/research-urban-exam-2027Q2.md`：官网 `urban-physical-exam` 方案/洞察
    的指标与 CAD 数据映射、样本需求、边界（不臆造指标）；
  - `at-site` 增强评估：塔吊覆盖/场地道路/围挡统计与 `at-digital` 交付集成；
  - 如确认需求，提交 Q3 原型 backlog，不在 Q2 强行扩包。
- 验收：文档有来源/范围/待确认问题；不编造客户数据；不立无验收新包。

---

## 3. Part C：2027-Q3 平台化与生态化（2027-07-01 ~ 2027-09-30，≈140h）

目标：把旗舰能力变成可复用平台资产：标准 schema、SDK/工作流模板、发布与质量流水线。

### C1. 标准 Schema 与校验库（≈30h，P1，S1/S5）

- 交付：`docs/schemas/` 下为所有 `atlisp.*.v1` schema 编写 machine-readable
  JSON Schema（或结构化校验脚本）：`digital`、`proxy-risk`、`governance`、`prefab`、
  `bim-clash`、`handover`、`bms`、`site`、`drawing-meta`；Python 校验脚本
  `scripts/validate_schemas.py` 使用标准库或 `jsonschema`（有则用）；
  CI/lint 相关样例 JSON；版本兼容规则文档。
- 验收：示例 JSON 全通过，故意缺字段/类型错误能报错；包侧导出与 schema 同源校验；
  文档给出消费方接入指引。

### C2. 包元数据与发布流水线（≈30h，P1，S5）

- 落点：`packages` + `dev-tools`（子模块）+ `atlisp-lint`/CI 协调。
- 交付：
  - 包元数据规范 v1：`pkg.lsp` 字段约束（`:NAME`=目录、`:VERSION`、`:REQUIRED`、
    `:FILES`、`:DESCRIPTION`、`:CATEGORY`、`:TIER`、可选 `:SCHEMAS`/`:AI-ENTRIES`）；
  - `scripts/check_package_meta.py`（或扩展现有 audit）校验字段/版本/README/PLAN/AI 表；
  - stable 门禁清单：lint 0 error、CAD 实测记录、README/PLAN、schema 验证、版本 bump；
  - 发布流程文档 `docs/release-process.md`（与 `publish-atlisp` skill/dev-tools 对齐）。
- 验收：对 `at-digital/at-bim/at-validate/at-proxy/at-bms/at-site/prefabricated-building`
  执行元数据+发布门禁全通过；报告可读；不破坏现有 `pkg.lsp` 加载。

### C3. MCP/Agent 工作流模板与 AI 入口全覆盖（≈28h，P1，S5）

- 落点：`packages/docs/workflows/` + `mcp-server`/`agent` 协作（外部仓库改动单列）。
- 交付：
  - 旗舰包 `ai-*` 覆盖率审计与补齐（每个旗舰包至少 1 个端到端 `ai-*` 链）；
  - `docs/workflows/*.md/json`：图纸治理审查、装配式交付、数字竣工交付、智能建筑点位
    4 条标准工作流（输入→工具序列→期望输出→失败处理），供 agent 直接复用；
  - MCP 工具映射清单：`at-digital`/`at-validate`/`at-proxy`/`at-bim`/`at-library`/
    `at-bms` 对应工具与参数；与 `mcp-server` 同步工具描述；
  - 在测试 CAD 用 MCP 完整执行至少 2 条工作流并回填记录。
- 验收：工作流文档可照做复现；MCP 调用真实返回；异常路径（缺包/空图/断网/坏文件）有说明。

### C4. 数字孪生/交付联动与示例库（≈26h，P2，S3/S4）

- 交付：
  - `at-bim:ai-export-twin` + `at-digital:ai-handover-build` 支持 twin/进度/碰撞附件；
    与 `3d-viewer` 孪生清单字段核对（`Pset.AssetID` 等）；
  - `at-site` 场地数据并入 `at-digital` handover 可选 artifact（`site.json`）；
  - 示例库 `docs/demo/` 扩充：智能建筑点位（case04）、施工场地（case05）；
  - 交付包包含 `README/deliverable-index` 可读清单。
- 验收：孪生 JSON 与交付 manifest 可交叉验证；样例可跑通；文档更新。

### C5. 开发者体验与模板（≈26h，P2，S5）

- 交付：
  - 新包脚手架模板（文档+可选脚本，保持与 `dev-tools` 一致）：`pkg.lsp` 模板、
    `README/PLAN` 模板、`ai-*` docstring 模板、CAD 实测记录模板；
  - `atlisp-lint` 规则/配置建议（与 lint 仓库协作），方言坑自查脚本纳入仓库；
  - 常见问题 FAQ：CAD 文件缓存、SMB 新文件延迟、`@:set-config` 不存 nil、交互命令测试禁忌等；
  - 包分类/目录更新脚本（catalog/plan-status）接入。
- 验收：按模板新建一个示例/演练包并通过 lint+validate；开发者能按文档完成
  「实现→测试→提交→发布」全流程（演练记录）。

---

## 4. Part D：2027-Q4 规模化与商业闭环（2027-10-01 ~ 2027-12-31，≈100h）

目标：把能力沉淀为可售、可交付、可复制的稳定版本与案例库；为 2028 战略复盘提供数据。

### D1. 核心包 stable/1.0 矩阵（≈36h，P1，S3/S4/S5）

- 候选：`at-digital`、`at-validate`、`at-proxy`、`at-bim`、`prefabricated-building`、
  `at-bms`、`at-site`、`at-library`/`std-details`、`at-pm`（子模块）。
- 交付：
  - 版本语义与兼容承诺（1.0 后 schema/接口只增不改，破坏性变更升 2.0）；
  - 每个核心包达标：lint 0 error、CAD 矩阵（AutoCAD + ZWCAD，核心再做 GStarCAD/BricsCAD
    冒烟）、文档/示例/限制/安全声明齐全、已知问题清单；
  - 迁移指南（0.x → 1.0）与变更日志；
  - `docs/release-matrix-2027Q4.md` 记录版本/平台/验收日期。
- 验收：核心包 stable 发布清单；回归测试通过；无阻断问题。

### D2. 案例库与培训交付物（≈28h，P1，S3/S4）

- 交付：
  - 5 个正式案例文档（官网 3 案例 + 智能建筑点位 + 施工场地/交付）；
    每个含背景/输入夹具/脚本/输出/实测记录/限制；
  - 培训材料：快速上手（安装/菜单/AI 调用）、包开发规范、常见问题；
  - 对外可公开的能力矩阵（与官网页面/方案页对齐，避免夸大/绝对化用语）。
- 验收：案例脚本可复现；文档审核通过；明确标注示例/自检性质的数据边界。

### D3. 客户反馈与支持闭环（≈20h，P2，S5）

- 交付：
  - 问题分级与响应 SLA（内部约定）、issue/需求模板、版本反馈渠道；
  - 缺陷修复回归用例沉淀（CAD 算例库）；常见报错信息规范化（princ 提示含原因/下一步）；
  - 关键包监控/日志/诊断包说明（与 `base:perf`/`at-sidebar` 等协作）。
- 验收：模拟 bug 单从复现到修复回归闭环；提示文本审查完成；文档更新。

### D4. 年度战略复盘与 2028 规划（≈16h，P1，S5）

- 交付：
  - 北极星指标/KPI 实际值与偏差分析（按 `strategy-20261225.md` §5/§10 模板）；
  - 2028 战略目标草案（基于客户反馈、技术趋势、跨仓协作数据）；
  - backlog 清理：落地/放弃/推迟清单与依据。
- 验收：复盘文档评审通过；2028 战略文档发布并在 `PLAN-INDEX.md` 索引。

---

## 5. 季度排期（周级粗排）

### 5.1 Q1 剩余（2026-12-26 ~ 2027-02-27）

| 周 | 任务 | 交付/门禁 |
|---|---|---|
| 第 1 周（12-26~12-31） | W1.4 前置确认 + `std-details/std-meta.lsp`；W2.4 设计 | W1.4 基线确认；std-meta 可测 |
| 第 2 周（01-01~01-09） | W1.4 完成；W2.4 `at-site` 骨架/塔吊/道路 | 图库复用/节点元数据 CAD 实测 |
| 第 3 周（01-10~01-16） | W2.4 收尾；W3.1 `at-bms` 点位/台账 | `at-site`/`at-bms` 核心入口通过 |
| 第 4 周（01-17~01-23） | W3.1 场景/能耗/导出；W3.2 `at-pm` version 启动 | `at-bms` 全链路 CAD 实测 |
| 第 5 周（01-24~01-30） | W3.2 完成；W3.3 三案例脚本 | 版本审计 + case01/02 通过 |
| 第 6 周（01-31~02-06） | W3.3 case03/双 CAD 回归；A6.1 IFC/PSet 完整验证 | **Q1 门禁**：三案例可复现 |
| 第 7~9 周（02-07~02-27） | A6.2 批处理调查、A6.3 schema 清单、A6.4 文档收口；缓冲 | 全部 W/Q1 任务关闭或明确顺延 |

### 5.2 Q2（2027-03 ~ 2027-06，按双周迭代）

| 双周 | 重点 | 里程碑 |
|---|---|---|
| 3 月上 | B1 规则包框架 + arch/struct profile | arch/struct profile 测通 |
| 3 月下 | B1 mep/elec/plumb + 规则校验/模板 | 5 专业 profile 完成 |
| 4 月上 | B2 基准脚本 + 性能优化第一批 | 10k 基线报告 |
| 4 月下 | B2 契约 v2 + JSON 提取评审/实施 | schema v1.1 文档 + 性能达标 |
| 5 月上 | B3 model-diff + IFC parity + handover 附件 | 模型比对/交付联动通过 |
| 5 月下 | B4 at-bms 深化 + 出表 + 规则导入 | BMS 出表/交付通过 |
| 6 月上 | B5 图库复用深化 + B6 安全分级/脱敏 | 安全导出/图库增量通过 |
| 6 月下 | B7 调研原型 + Q2 回归/复盘 | **Q2 门禁**：行业化可演示 |

### 5.3 Q3（2027-07 ~ 2027-09）

| 双周 | 重点 | 里程碑 |
|---|---|---|
| 7 月上 | C1 schema 校验库（digital/governance/handover/prefab） | 第一批 schema 通过 |
| 7 月下 | C1 其余 schema + C2 包元数据规范/脚本 | 全 schema + 元数据门禁 |
| 8 月上 | C2 发布流程/stable 脚本；C3 AI 入口审计 | 发布门禁可在旗舰包跑通 |
| 8 月下 | C3 工作流模板 2 条 + MCP 映射 | 2 条 MCP 工作流实测 |
| 9 月上 | C4 孪生/交付联动 + 示例库扩展 | twin/handover 交叉验证 |
| 9 月下 | C5 开发者模板/FAQ + Q3 回归复盘 | **Q3 门禁**：生态可复用 |

### 5.4 Q4（2027-10 ~ 2027-12）

| 双周 | 重点 | 里程碑 |
|---|---|---|
| 10 月上 | D1 stable 候选评估/兼容承诺/迁移指南 | 版本冻结计划 |
| 10 月下 | D1 双 CAD 回归与发布 | 第一批 core stable |
| 11 月上 | D2 5 案例/培训材料 | 案例库评审 |
| 11 月下 | D4 KPI 复盘/2028 草案 | 复盘初稿 |
| 12 月上 | D3 支持闭环/提示规范；D1 剩余发布 | 支持流程/剩余 stable |
| 12 月下 | D4 定稿 + 年度归档 | **年度门禁**：2028 战略发布 |

---

## 6. 跨阶段质量门禁（DoD）

1. **功能**：每个条目有明确输入/输出/边界；`ai-*` 无交互、失败 nil+princ；菜单/命令按需注册；
   不破坏旧接口/schema（向后兼容测试）。
2. **质量**：修改/新增文件 `atlisp-lint` 0 error；`./validate-all.sh <pkg> --no-audit` 通过；
   CAD 真机 MCP 实测记录（含真实返回值/异常值）；双 CAD 冒烟按阶段要求；测试夹具清理。
3. **文档**：包 README（功能/AI 表/配置/限制/实测）、`PLAN.md` 更新、版本/`:FILES` 同步、
   `PLAN-INDEX.md` 更新；schema 文档与消费方对齐。
4. **数据安全/合规**：无 token/密钥打印/落盘；默认本地处理；分级导出按约定；
   示例数值/规则标注待校核，不做专业审查/认证结论。
5. **跨仓**：对外 schema 变更先在 `docs/schemas/` 与 `ai-contract` 登记、下游解析验证；
   `at-pm`/`dev-tools` 子模块遵循各自提交与指针同步规则。

---

## 7. 风险、依赖与开放问题

| 风险/依赖 | 影响 | 应对 |
|---|---|---|
| 用户在建 `at-library`/`std-details` 未提交 | W1.4 无法安全合并 | A1 前置确认；先做 `std-details/std-meta.lsp`，at-library 侧等基线或独立补丁 |
| AccoreConsole 无 @lisp 环境 | 外部 DWG 批量导出一致失败 | A6.2 调查 kernel 加载/改用外部 CAD 实例方案；文档明确限制，不静默成功 |
| Q2 规范规则包专业校核缺人 | 规则值不可用于生产 | 外置规则文件+来源/状态字段；内置示例；邀请专业负责人校核签署 |
| 跨仓 schema 变更不同步 | 平台/KB/agent 解析失败 | C1 schema+校验脚本；下游契约测试；只增不改 |
| CAD 多平台差异/环境 | 实测/发布阻塞 | 方言清单+降级+双 CAD 矩阵；标准测试夹具；远程测试操作规范 |
| 时间/人员投入不足 | 计划延期 | Part A 保底；Q2-Q4 按季度重排；每两周评审，可裁剪低优先级 B7/C4/C5 |
| 数据安全/客户隐私 | 商业与合规风险 | B6 分级脱敏；默认本地；不落 token；案例数据脱敏/合成 |

**开放问题（进入对应阶段前确认）**：
1. B1 专业规则包是否由内部专业负责人提供样例/校核，还是先出「示例包」等待客户提供？
2. B2 10k 性能目标与测试机 CAD/硬件基线；JSON 通用函数是否允许进 `lib` 并同步发布？
3. B3 IFC parity 是否依赖本机 Python/IfcOpenShell（已有 `at-bim/scripts` 环境）？
4. B6 分级脱敏字段口径与 `server`/`atlisp-dwg-kb` 权限模型是否一致？
5. Q3 平台化是否改动 `dev-tools`/`mcp-server`/`agent` 子模块，需排期与跨仓提交窗口。

---

## 8. 最近两周可执行 backlog（直接排入开发）

1. **A1 前置**：确认 `at-library/audit.lsp` + `std-details/` 基线提交口径；新增 `std-details/std-meta.lsp` + 测试。
2. **A1 实现**：`at-library/reuse.lsp` 重复块/推荐/复用报告 + CAD 夹具。
3. **A2 启动**：新建 `at-site` 包骨架（pkg/README/PLAN/menus）+ 塔吊/道路/围挡/临建最小入口。
4. **A3 启动**：新建 `at-bms` 包骨架 + 点位/台账/场景/能耗导出测试夹具。
5. **A4 准备**：读 `at-pm` 子模块规范，设计 `version.lsp` 图签字段与审计码。
6. **A5 准备**：把 `docs/haozhuyi-demo-cases.md` 初稿转为 3 个可运行演示脚本。
7. **A6 启动**：跑完整环境 `at-bim` IFC 自检；写 `docs/batch-export-notes.md` 调查结论。

---

## 9. 执行记录（2026-12-25，Part A~D 首轮实现）

| 任务 | 交付 | 状态/验证 |
|---|---|---|
| A1 W1.4 | `at-library/reuse.lsp`（重复块/推荐/复用报告/B5 增量扫描/审计导出）；`std-details/std-meta.lsp`（元数据/审核/检索/CSV+JSON 导出） | ✅ lint 0 error；CAD 实测重复块、元数据审核/导出 JSON；图库增量扫描见复用逻辑（待真实多 DWG 样本回归） |
| A2 W2.4 | 新包 `at-site`（`at-site.lsp`/`crane.lsp`/`site.lsp`/`stats.lsp`/`menus.lsp` + README/PLAN） | ✅ CAD 实测塔吊/道路/围挡/临建/统计/JSON（`atlisp.site.v1`） |
| A3 W3.1 | 新包 `at-bms`（`bms.lsp`/`points.lsp`/`ledger.lsp`/`scene.lsp`/`energy.lsp`/`export.lsp`/`extend.lsp`/`menus.lsp` + 场景 CSV + README/PLAN） | ✅ CAD 实测 4 点位/房间归属/台账/2 场景 3 行/表计/JSON；场景矩阵/导出可解析 |
| A4 W3.2 | `at-pm/version.lsp`（`@pm:ai-drawing-meta`/`ai-revision-audit`/`ai-meta-json` + 菜单/README/PLAN；子模块提交 `941535c`） | ✅ CAD 实测元数据/审计命中 5 类码、JSON 可解析；packages 指针已同步 |
| A5 W3.3 | `docs/demo/haozhuyi-case01~05.lsp`、`docs/demo/README.md`、`docs/haozhuyi-demo-cases.md` | ✅ 脚本 lint 通过；核心包函数已局部 CAD 实测；完整双 CAD 回归待补 |
| A6 硬化 | `docs/batch-export-notes.md`、`docs/schemas/README.md`、schem 校验脚本；文档同步 | ✅ 文档/脚本落地；A6.1 完整环境 IFC/PSet 实测待补 |
| B1 专业规则包 | `at-validate/profiles.lsp`（arch/struct/mep/elec/plumb 各 6 条示例规则 + `rules-validate`）；`ai-governance-*` 支持 `profile`；版本 0.5.0 | ✅ CAD 实测 5 个 profile 加载/校验 valid；完整规则执行/意见书回归待跑 |
| B2 性能/契约 | `docs/bench/extract-bench.lsp`、`docs/bench/README.md`、`docs/schemas/atlisp.digital.v1.1.md` | ✅ 基准脚本/兼容说明；10k 实测基线与进一步优化待跑 |
| B3 模型比对/IFC | `at-bim/model-diff.lsp`（`ai-model-diff/-json/-export`，`atlisp.bim-diff.v1`）；twin 交付附件 | ✅ CAD 实测 added/removed/changed；IFC parity 脚本/完整环境 IFC 校验待补 |
| B4 智能建筑深化 | `at-bms/export.lsp`（`ai-export`/规则导入导出）、`extend.lsp`（`ai-validation`/`ai-scene-table`/`ai-handover-fragment`）；`at-digital` 支持 `include-bms` | ✅ `ai-validation` CAD 实测；出表/规则导入导出待样本回归 |
| B5 图库复用 | `ai-local-scan-diff`、`ai-library-audit-export`；`std` 审核状态/导出 | ✅ lint/编译通过；真实企业库样本待验证 |
| B6 安全分级 | `at-digital/privacy.lsp`（`security-level`/`redact-text/tags/layers`、manifest `security`） | ✅ CAD 实测 confidential 下文本 `***`、敏感图层脱敏，`privacy` 字段正确 |
| B7 调研 | `docs/research-urban-exam-2027Q2.md` | ✅ 调研/映射/边界记录；需业务确认后再立项 |
| C1 Schema | `docs/schemas/*.schema.json`（13 个）+ `examples/` + `scripts/validate_schemas.py` | ✅ 校验通过（13 schema / 13 examples） |
| C2 元数据/发布 | `scripts/check_package_meta.py`、`docs/release-process.md` | ✅ 10 个旗舰包 0 error；文档化门禁 |
| C3 工作流/MCP | `docs/workflows/README.md` + 4 个工作流模板 + MCP 映射清单 | ✅ 文档落地；MCP 专用工具映射需 mcp-server 协作 |
| C4 孪生/交付/示例 | `at-digital` 可选 `include-site`/`include-twin`；demo case04/05；交付附件 | ✅ 代码/lint；孪生/交付交叉验证待完整模型样本 |
| C5 开发者 | `docs/dev-guide.md`、`docs/package-template/*` | ✅ 模板/FAQ 落地 |
| D1 stable 矩阵 | `docs/release-matrix-2027Q4.md`、迁移说明 | ✅ 计划/门禁清单；stable 实测发布待 Q4 |
| D2 案例/培训 | `docs/haozhuyi-demo-cases.md`、`docs/training/quickstart.md` | ✅ 文档落地；完整案例复现记录待填 |
| D3 支持闭环 | `docs/support.md` | ✅ 问题分级/模板/回归约定 |
| D4 年度复盘 | `docs/annual-review-2027.md`、`docs/strategy-2028-draft.md` | ✅ 模板/草案；2027-Q4 用真实数据定稿 |

> 说明：本轮为 Part A~D **首轮实现**；标注“待补/待跑”的项目依赖完整包环境、双 CAD 测试机、
> 真实企业库/IFC 样本或跨仓协作，不冒充已完成验证。后续按各包 PLAN 与发布门禁补齐。
