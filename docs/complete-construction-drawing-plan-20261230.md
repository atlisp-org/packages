# CAD 完整施工图能力提升开发计划（2026-12-30）

> 目标：把 @lisp AI 绘图能力从“能画平面图/能生成图元”升级为**能交付一套完整、一致、可审查的施工图**：
> 需求 → 施工图策划 → 专业模型/Spec → 平立剖与详图 → 标注/表格/图签 → 布局出图 → 事实回读 → 规则/视觉复核 → 差异修复。
>
> 范围：`packages`（at-arch / at-structure / at-pm / at-hvac / at-elec / at-wsad / at-library / at-bim）、
> `mcp-server`（drawing-ai-handlers / review-handlers / 布局与打印能力）、`agent`（cad-designer / verify）、
> `lib`/`kernel` 公共能力。对应上层计划：`packages/docs/ai-drawing-vision-plan.md` §6、
> `mcp-server/docs/PLAN-2026-11.md` §十、`agent/docs/development-plan-20261205.md` §十二。
>
> 免责声明：AI 产物统一标注“自检，不替代专业工程师审查”；规范、标准图集与项目要求必须带来源。

---

## 0. 借鉴 DraftSeal 的工程化原则（2026-12-30 分析结论）

DraftSeal 的绘图函数不是重点，真正值得吸收的是其**工程化交付闭环**。本计划引入以下设计原则：

| 原则 | DraftSeal 做法 | 本计划适配 |
|---|---|---|
| 单一数据源 | `shared-project.json` 一份模型驱动平面/立面/剖面/图册；图页与对象 ID 关联 | Spec v2 增加 `project_model` + `sheets` + `references` + `revision/changes`；每个图元可回溯对象 ID |
| Manifest 与指纹 | `project-manifest.json` 绑定 model hash、sheet content hash、实体 handle、尺寸显示 hash、文件 SHA256 | 每次生成/修订输出 manifest；回读时重新计算投影与 manifest 对比 |
| 暂存修订与回滚 | staging + `.pending.json` + 备份 + 原子替换 + 失败恢复；未通过验证不动旧图册 | 执行器遵循 stage → verify → atomic publish；失败回滚、删除残留、保留 `stale_files` |
| 修订范围保护 | 新 revision 必须不同且显式 changes；过期 revision/非法输入拒绝；范围外对象不变 | Agent 修复携带 baseline hash + expected_revision + allowed_objects；修改后核对范围外对象与标注显示 |
| 独立交付复核 | 冻结任务书/原图 hash，逐需求编号，独立 reviewer 与报告绑定最终文件 hash，文件改动后旧报告失效 | 新增交付契约与独立复核门禁；工具 ok / 机器检查 / 独立复核 / 专业批准四层分离 |
| 能力单一真源 | `capabilities.yaml` 记录 verified/pilot/reference_only/blocked、evidence、limitations、to_verify、L1/L2/L3 验证层 | `capability-registry.json` 补充成熟度、证据路径、限制、待验证项与验证环境 |
| 行业/图种/检查矩阵 | `industry-delivery.json` 为每个行业/图种定义 required_checks、标准隔离与专业复核 | 基准 case 带 `required_checks[]`；不同专业不能借用检查项或默认线宽/标注 |
| 可测量验收 | 物理纸面比例 PDF、线重继承解析、原生 DIMENSION 定义点/测量值/显示块检查、中文 font+typeface 检查 | 纳入 `drawing_verify` 规则与施工图回归基准 |
| 操作授权与并发 | edit/open/save/close/export 分离授权，claim/amend/release，跨实例绑定，旧证据失效 | worker/CAD 任务按操作授权；测试/修复不自动保存、导出或覆盖用户图纸 |
| 默认不导出/不新建 | 用户未明确要求不 PDF、不另存、不新建；检查预览不算交付文件 | CAD 自动化与 Agent 修复默认只改当前任务临时图，交付动作需显式授权 |

> 说明：DraftSeal 自身将“完整 interdependent 施工图集”标为 L4 探索级，且其房间图册不含完整 19 类施工图/机电拓扑；我们借鉴其契约与证据链，不照搬其范围声明或 Python/ezdxf 技术栈。

---

## 1. “完整施工图”的定义与验收对象

一套可交付施工图至少包含以下图纸与关系，而不是单张平面图：

| 组成 | 内容 | 当前缺口 |
|---|---|---|
| 图纸集 | 封面、图纸目录、设计说明、图例、专业平面/立面/剖面/详图/系统图 | 缺少统一 Sheet Set 数据模型与目录生成闭环 |
| 图框与图签 | 图号、图名、专业、比例、日期、版本、设计/审核/校审栏 | at-pm 有图框/目录函数，但 AI 还不能稳定编排整套图 |
| 轴网与定位 | 纵横轴号、轴距尺寸链、标高、指北针、指北/定位关系 | 单点能力已有，缺少跨图一致性与自动标注 |
| 专业图形 | 建筑墙/柱/门窗/房间/楼梯/电梯；结构梁/板/柱/基础/配筋；机电设备/管线/回路 | 已有局部 `ai-*`，缺少施工图级组合与系统图 |
| 标注体系 | 尺寸链、房间名/面积、门窗编号、设备编号、标高、索引/剖切、引线、重复/避让 | 缺少标注规划与避让引擎 |
| 图表与说明 | 门窗表、房间表、材料表、设备表、负荷表、配筋表、设计说明、图例 | 表格零散，缺“从图纸事实自动生成并反向校验” |
| 平立剖/详图 | 平面、立面、剖面、楼梯/节点大样、门窗立面、标准节点 | 施工图级剖面/详图/索引关系薄弱 |
| 布局与出图 | 模型/布局、视口比例、页面设置、打印样式、PDF/DWG 批次输出 | 缺自动布局与成套出图验证 |
| 一致性与版本 | 图号唯一、目录与图签名一致、表图一致、版本/修改记录 | 缺跨图一致性校验与证据链 |

**验收口径**：一套图不仅“图元存在”，还要同时满足：

1. 必需图纸/视图/表格齐全；2. 关键对象语义与几何正确；3. 跨图/图表/图签一致；4. 标注完整且无明显重叠；
5. 布局比例与图框正确；6. 可回读 facts 并生成证据报告；7. 失败可回滚，未验证项明确标注。

---

## 2. 当前基线（2026-12-30）

已具备的基础能力：

- **识图与契约**：`atlisp.drawing-facts.v1`、`atlisp.design-spec.v1`、`packages/docs/schemas/`；
  `drawing_extract_facts` 已支持图层/实体/块/文字/表格/尺寸/图框/门窗模数/房间归属/图签日期等。
- **基准骨架**：`docs/bench/drawings/` 已有 12 个 case（建筑/结构/给排水/暖通/电气识图样例），
  `eval_drawings.py` 具备 `--validate-only` / `--self-test` / `--pred-dir` / `--report`。
- **建筑与结构包**：`at-arch` 已有轴网、墙、柱、梁、门窗、楼梯、电梯、房间命名/面积汇总、门窗表、窗地比；
  `at-structure` 已有配筋、钢筋表、钢构件、框架表、大样、工程量；`at-pm` 已有图框、图纸目录、批量打印基础；
  `at-library` 提供图块/标准图库。
- **MCP 执行与验证**：`design_spec_validate` / `design_spec_apply` / `drawing_verify` / `drawing_diff` /
  `drawing_check_rules` / `drawing_extract_facts` 工具链已存在；但 `design_spec_apply` 仍以基础图元为主，
  专业对象多数返回 `unsupported`；`drawing_verify` 的 screenshot/VLM 与施工图级规则仍不完整。

主要瓶颈：

1. Spec v1 缺少“图纸集/视图/标注/表格/详图/图框/关系”表达，无法描述完整施工图。
2. 专业对象执行器未形成“建筑/结构/机电”确定性能力矩阵，AI 仍会退回自由 LISP。
3. 标注、表格、图签、布局出图能力分散，缺统一规划与跨图同步。
4. 缺“完整施工图”基准：现有 case 偏识图事实，缺成套图纸生成与完整性评测。
5. 缺跨图一致性（目录/图签/表/图）与施工图规则检查；视觉复核未成为必选层。

---

## 3. 目标架构与数据流

```
用户需求 / 已有图纸
  ↓
项目上下文与制图标准 Profile
（INSUNITS、比例、图层表、文字/标注样式、图框模板、设计说明/图例、CAD 平台）
  ↓
施工图策划（Agent cad-designer）
  建筑/结构/机电模型 → 施工图交付清单（图纸集 Sheet Set）
  ↓
atlisp.design-spec.v2
  项目 → 楼层 → 轴网/空间/构件/设备/管线
  → 视图（平面/立面/剖面/详图/系统图）
  → 标注计划/表格计划/图框图签/布局视口
  → 关系（host/room/system/sheet-view-table）
  ↓
mcp-server 执行引擎
  Spec 校验 → dry-run 计划 → 能力路由（packages/lib 确定性函数）
  → 事务执行（UNDO/幂等/回滚）
  ↓
施工图事实回读（atlisp.drawing-facts.v2 / sheet-graph）
  ↓
完整性规则 + 跨图一致性 + 截图/VLM 视觉复核 + drawing_diff
  ↓
Agent 最小修复（≤2 次）→ 失败回滚 → 输出已验证/未验证范围与证据
```

核心原则：

- **模型先行**：先生成建筑/结构/机电语义模型与图纸关系，再生成图元和标注。
- **确定性执行**：优先调用包内 `ai-*`/lib/MCP 能力；没有能力时显式降级，不静默自由生成。
- **图纸即数据**：每张图、每个视图、每个表格、每个图签字段都有 ID、来源和与其他对象的关联。
- **证据闭环**：任何“已完成”必须有 facts、规则、视觉或 diff 证据；不可验证项必须标注。

---

## 4. 可执行计划项

> 说明：下表最后列为该计划项的**主仓**（worker 排期时目标 worktree 仓库）；跨仓协同项拆成 A/B 两个可独立验收的任务，避免单任务跨仓库无法验证。

### P0：完整施工图最小闭环（先做“一套完整图能生成、能验证”）

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| CD-P0-1 | 建立“完整施工图”基准、检查矩阵与评测 | `packages/docs/bench/drawings/` 新增成套施工图 case（建筑平面/立面/剖面/门窗表/图签/目录/布局），每个 case 声明行业/图种/`required_checks[]`/独立源尺寸；扩展 `packages/scripts/eval_drawings.py` 输出 sheet/annotation/table/consistency/delivery 分项 | 首批 ≥6 套（每套 ≥4 张图）基准；`--validate-only`/`--self-test` 通过；有基线得分报告；独立源尺寸与输出反填严格分离 | packages |
| CD-P0-2 | 定义项目模型 / Sheet Set / 关系 / manifest 契约 | `atlisp.design-spec.v2` + `atlisp.sheet-graph.v1` + `atlisp.project-manifest.v1`：唯一 `project_model`、`sheets/views/titleblock/table/annotation/relation/references/revision/changes`；manifest 绑定 model hash、sheet content hash、实体 handle、文件 SHA256 | schema/example/validate_schemas.py 通过；样例覆盖封面/目录/平面/立面/剖面/表格/图框；缺失字段可定位；manifest 可校验篡改 | packages |
| CD-P0-3A | 图框/目录/打印确定性执行（包侧） | `at-pm` 图框/图签/目录/批量打印函数补齐无交互 `ai-*` 入口与 dry-run 计划；`at-library` 标准图框；`table:make`；输出实体带 project/owner/sheet/key 来源标签 | 可按 Spec 创建图框、回填图签字段、生成图纸目录并输出批量打印计划；失败回滚不残留；图签/目录与项目模型一致 | packages |
| CD-P0-3B | 布局/视口/页面设置/图签回填 MCP 工具与事务 | `mcp-server/src/handlers/drawing-ai-handlers.js` / `mcp-tools.js`：布局、视口比例、页面设置、图签属性回填、批量 PDF dry-run + 执行；增加 operation_id 幂等、begin/commit/rollback、stage/atomic publish、stale_files | MCP 可按 Spec 创建布局、按比例放置视口、回填图签字段；operation 幂等/失败回滚/崩溃恢复通过测试；旧图页删除后 `stale_files` 可见；dry-run 列出缺失能力 | mcp-server |
| CD-P0-4A | 建筑平面施工图组合（包侧） | `at-arch` 轴网/墙/门窗/房间/楼梯 + 标注能力串成无交互组合入口：轴号、尺寸链、房间名/面积、门窗编号、指北针、门窗表；实体写 XDATA 来源链接 | 给定轴网/房间/门窗参数生成完整平面图；facts 回读核心语义 recall/precision ≥0.9；跨视图尺寸一致；补测试 | packages |
| CD-P0-4B | MCP 专业对象适配器接通 design_spec_apply | `drawing-ai-handlers.js` `designSpecApply`：墙/轴网/门窗洞口/房间/柱梁板/图框可执行；结构化操作而非任意 LISP；返回 pre/post facts、handle/bbox、缺失能力降级 | 专业对象不再返回 unsupported；执行具幂等/前后快照/回滚；不支持的项返回可解释降级而非静默跳过；单测覆盖 | mcp-server |
| CD-P0-5 | 施工图完整性与跨图一致性校验 | `drawing-ai-handlers.js` / `review-handlers.js` / `at-validate` 映射：缺图/缺标注/图表不一致/图号重复/目录图签不一致/比例错误/开口归属/跨视图尺寸不一致/实体来源链接/SHA 篡改/尺寸显示 hash/中文 font+typeface/线宽继承/DXF audit；结果区分机器检查与待专业复核 | 规则命中带证据和修复建议；基准集合成错误 100% 检出；误报率有记录；drawing_verify 返回分项结果且不从输出反推期望 | mcp-server |
| CD-P0-6 | 能力注册表成熟度与证据治理 | `packages/docs/capability-registry.json` + `packages/scripts/gen_capability_registry.py`：补充 maturity（verified/pilot/reference_only/blocked）、requires、evidence、limitations、to_verify、verification_layer（离线/CI/真机） | registry 生成/`--check` 通过；新增能力先登记后实现；无证据不得标 verified；能力路由能按成熟度降级或拒绝 | packages |
| CD-P0-7 | 独立交付契约与哈希锁定复核门禁 | `agent/src/`：冻结原始任务书/原图 SHA256、需求编号清单、交付 artifact 哈希、独立 reviewer（与 producer 分离）、逐需求证据、read-only packet；文件改动后旧复核报告失效；`accepted_for_delivery` 默认 false，`engineering_approval` 始终 false | 交付契约 schema 与校验器落地；伪造/过期/缺需求/自审报告被拒；独立复核可从只读原件包复现；与 `drawing_verify` 结果绑定 | agent |

**P0 出口标准**：至少一条“需求 → 完整小套图（平面 + 门窗表 + 图签 + 目录 + 布局）”端到端流程跑通；基准套图一次生成通过率 ≥80%；失败回滚 100%；假成功 0；交付必须经过独立复核且文件修改后旧复核自动失效。

### P1：施工图深度与专业质量

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| CD-P1-1 | 标注规划、避让与显示一致性引擎 | `at-arch`/`at-text`：尺寸链、轴号、房间标注、门窗编号、标高、剖切/索引、引线；文本/标注冲突检测与自动避让；尺寸定义点/测量值/显示文字/显示块 hash 检查；中文 font+typeface | 标注完整率 ≥95%；重复/漏标/重叠率低于基线阈值；修改几何后显示文字同步；跨视图尺寸一致；输出问题清单 | packages |
| CD-P1-2 | 施工图表格与说明体系 | `at-arch`/`at-structure`/`at-pm` 等：门窗表、房间面积表、材料表、设备表、负荷表、配筋表、图纸目录、设计说明/图例模板；`table:make`/ACAD_TABLE 落图；表格由单一模型生成并可回读对齐 | 表格从模型/facts 生成，表-图双向一致；修改模型后受影响表与图页同步；基准校验通过；无静默截断丢项 | packages |
| CD-P1-3 | 平立剖、详图与节点大样 | `at-arch`/`at-library`/`at-pm`：建筑剖面/楼梯剖面/门窗立面/墙身节点/标准大样库；真实剖切位（cut_z/axis/direction）而非形式空页；视图与平面索引/图号关联 | 每个基准套图至少含 1 个剖面/立面 + 2 个节点详图；剖切穿过真实对象、空剖面/越界/非法方向拒绝；索引号与图签/目录一致 | packages |
| CD-P1-4 | 结构施工图基础 | `at-structure`/`at-arch`：基础/柱网/梁板配筋/钢筋表/构件表/框架表；与建筑轴网/柱网共享定位；跨图构件尺寸与编号一致 | 结构平面 + 配筋表/构件表可由 Spec 生成；轴网与建筑一致；核心对象 facts recall/precision ≥0.9；构件表与图面一致 | packages |
| CD-P1-5 | 机电施工图基础 | `at-hvac`/`at-elec`/`at-wsad`/`at-bim`：给排水/暖通/电气平面、系统图、立管/回路、设备表；拓扑/连接关系与设备编号可回读 | 至少 2 个机电专业可生成“平面 + 系统图/表”；管线/回路连接关系可回读；跨专业轴网一致；未实现拓扑明确降级 | packages |
| CD-P1-6 | 制图标准、样式与纸面表达适配 | `mcp-server` standards-readers/review-handlers + packages：INSUNITS/比例/UCS-WCS/图层/线型线宽/文字与标注样式/动态块；CJK 字体文件+typeface；线宽 ByLayer/ByBlock 继承展开；固定纸面比例 PDF 不自动 fit/不静默缩小 | 同一 Spec 在 AutoCAD/ZWCAD/GStarCAD/BricsCAD 冒烟通过；缺标准不臆造并记录来源；纸面尺寸/线重/字体/比例检查有证据 | mcp-server |

### P2：规模化、交付与持续改进

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| CD-P2-1 | 标准说明/图例/大样库可配置化 | `at-library`/`at-pm`：设计说明、通用节点、图例、图框模板做成可引用库，记录版本号/来源/适用范围；项目按行业/地区选择 | 新项目可选用标准库并带版本号/来源；模板变更可回归；不同行业不得借用不适用模板 | packages |
| CD-P2-2 | 批量图纸集、原地修订与版本管理 | `at-pm`：多楼层/多子项/多专业批量生成；默认原地修订，显式要求才保留旧版；staging + 验证 + 原子替换 + 失败恢复；revision 不同且 changes 显式；记录 changed_sheets/removed_sheets/stale_files/父指纹；PDF/DWG 批量输出 | 一套 ≥20 张图可一次生成/更新/输出；过期 revision/非法变更被拒；范围外文件哈希不变；失败/中断不破坏旧图册；目录与图签版本一致 | packages |
| CD-P2-3 | 跨专业协同与碰撞检查 | `at-bim`/`at-arch`：建筑-结构-机电轴网/空间/洞口/管线碰撞；开洞与设备占位检查；专业接口按行业隔离 | 碰撞检查输出证据与修复建议；基准套图误报可控；跨专业改动影响分析可追溯 | packages |
| CD-P2-4 | 大图纸性能、离线/真机边界与四平台矩阵 | `mcp-server` cad/cad-pool/tests：大图分页/超时/取消/回滚；离线/CI/真机三层验证记录；AutoCAD/ZWCAD/GStarCAD/BricsCAD 实机矩阵和性能基线；旧快照/证据失效检查 | 大图纸任务不挂死；四平台关键流程通过率 ≥90%，未验证项明确记录；能力状态与真实验证环境绑定 | mcp-server |
| CD-P2-5 | 范围保护修复闭环、失败样本库与自动回归 | `agent` cad-designer/verify：baseline SHA256 + expected_revision + allowed_objects；范围外实体哈希不变；几何更新后核对显示标注；失败样本自动沉淀为基准 case/规则回归；最小修复 ≤2 次并回滚 | 越界修改/过期 revision 被拒；修复后独立复核重新绑定；每次规则更新自动跑回归；失败原因可归类并可追踪到修复任务 | agent |

## 5. 分阶段排期建议

| 阶段 | 时间建议 | 交付 | 出口标准 |
|---|---|---|---|
| 阶段 0 契约与基准 | 第 1–2 周 | CD-P0-1、CD-P0-2、CD-P0-6：施工图基准集、Spec v2/Project Manifest/Sheet Graph、能力证据治理 | schema 校验通过；基准集可评分；能力成熟度/证据可追溯 |
| 阶段 1 最小成套图 | 第 3–6 周 | CD-P0-3A/3B、CD-P0-4A/4B：图框/布局/视口/目录/事务 + 建筑平面施工图 + MCP 专业对象 | 至少 1 条端到端小套图通过；核心语义指标达标；幂等/回滚通过 |
| 阶段 2 完整性验证与交付门禁 | 第 6–8 周 | CD-P0-5、CD-P0-7：跨图/图表/目录/图签一致性 + 独立交付复核哈希绑定 | 合成错误 100% 检出；假成功 0；文件改动后旧复核失效 |
| 阶段 3 标注与表格深度 | 第 9–12 周 | CD-P1-1、CD-P1-2、CD-P1-3：标注避让、表格说明、平立剖/详图 | 基准套图标注/表格/详图完整；视觉复核闭环 |
| 阶段 4 结构与机电 | 第 13–18 周 | CD-P1-4、CD-P1-5、CD-P1-6：结构/机电基础 + 标准适配 | 结构/机电基准通过；多专业轴网一致 |
| 阶段 5 规模化与平台化 | 第 19 周起 | CD-P2-1 ~ CD-P2-5：批量、版本、碰撞、四平台、自动修复 | 批量图纸集可交付；四平台通过率 ≥90% |

---

## 6. 核心 KPI 与交付门禁

- **完整度**：基准套图必需图纸/视图/表格/图签完整率 ≥95%（P0 阶段 ≥90%）
- **一次通过率**：确定性执行一次生成通过率 ≥80%
- **语义正确率**：核心对象（轴网/墙/门窗/房间/梁柱/标注/表格）recall/precision ≥0.9
- **一致性**：目录-图签-表格-图形/跨视图尺寸/实体来源链接一致性检查通过率 100%（基准内）
- **标注质量**：关键标注漏标率 ≤2%、重复/明显重叠率 ≤2%；几何修改后显示文字同步率 100%
- **修订安全**：失败回滚成功率 100%，范围外实体变更 0，过期 revision 拒绝 100%，`stale_files` 完整
- **证据链**：manifest 指纹校验通过；任何交付文件修改后旧独立复核自动失效；`accepted_for_delivery` 默认 false
- **四层判定分离**：工具执行 ok / 机器检查通过 / 独立复核通过 / 专业工程批准（最后项永不自动为 true）
- **能力治理**：标记 `verified` 的能力 100% 有可追溯 evidence、limitations 与验证环境；无证据不得标 verified
- **视觉复核**：核心出图场景 screenshot/VLM 覆盖率 ≥80%（无视觉能力时标记未验证）
- **平台**：四平台关键流程实机通过率 ≥90%（阶段 5）

> 默认策略：未明确要求不导出 PDF、不暂存新文件、不覆盖用户原图；编辑/打开/保存/关闭/导出分别授权，预览与检查产物不算交付文件。

---

## 7. 首个迭代建议（可直接拆任务）

1. **CD-P0-1**：先补 3 套最小基准：办公室一层平面、结构梁柱平面、卫生间给排水平面；每套含图框/图签/目录/门窗表/布局期望。
2. **CD-P0-2**：起草 `atlisp.design-spec.v2` 与 `atlisp.sheet-graph.v1`，把 `sheets/views/annotations/tables/titleblock/relations` 固化进 schema 与样例。
3. **CD-P0-3**：在 `mcp-server` 增加布局/视口/图签回填/批量 PDF 的 dry-run + 执行接口，先接 `at-pm` 图框模板。
4. **CD-P0-4**：用 `at-arch` 轴网/墙/门窗/房间/门窗表串出第一张“完整平面施工图”，并回读 facts 验证。

---

## 8. 风险与约束

| 风险 | 影响 | 缓解 |
|---|---|---|
| 规范/图集地域差异大 | 错误默认值导致图纸不合规 | 标准 profile 外置、带来源；缺标准不臆造，要求用户确认 |
| 布局/视口/打印跨 CAD 平台差异 | 同一 Spec 出图结果不同 | 平台适配层 + 四平台冒烟；先支持 AutoCAD 再扩兼容 |
| 标注/表格自动布局误报 | 视觉或规则误判 | 规则证据 + VLM 置信度；不可判定标记“待人工复核” |
| 大图纸执行超时/卡死 | 阻塞 worker | 复用 runtime guard/动态沙箱：超时 ESC、取消、清理、回滚 |
| 专业深度不足导致“看似完整” | 假成功风险 | 完整性检查表 + 事实回读 + 强制标注未验证范围 |
| 自由 LISP 绕过确定性能力 | 不可验证、不可回滚 | 能力优先路由；无能力显式降级；代码门控与静态预检 |
| 局部修复误改范围外对象 | 图纸被静默破坏 | baseline SHA + expected_revision + allowed_objects；范围外哈希比对；失败回滚 |
| 图/表/图签/目录来自不同数据源 | 跨图不一致、交付退回 | 单一 `project_model` + manifest 指纹 + 回读重新投影比对 |
| 生成器自审或旧报告复用 | 假交付通过 | 独立 reviewer + 文件/任务/报告 hash 绑定；修改后旧报告失效；工程批准永不自动 true |
