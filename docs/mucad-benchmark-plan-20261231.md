# 对标慕速（mucad.cn）的 @lisp 功能开发计划（可执行计划项）

> 分析日期：2026-12-31  
> 数据来源：mucad.cn 官网、/manual（504 个手册页）、/download、/changelog、/user-center 与 sitemap.xml（共 534 条 URL，20 个功能分区、约 500 个命令条目）。  
> 性质：仅基于公开产品与公开手册做竞品分析，不逆向、不复制其代码/UI/资源/字节码/美术素材。  
> 上位文档：根仓库 `MUCAD-FEATURE-PLAN-2027.md`（完整分析）、`STRATEGY-2027.md`、`BUSINESS-PLAN-2027.md`；配套 `docs/complete-construction-drawing-plan-20261230.md`、`docs/library-reuse-drawing-plan-20261230.md`。  
> 本文件是 worker 自动排期的可执行条目版本：P0 优先交付室内高频工作流，P1 深化材料/交付/工具，P2 规模化与差异化。  
> 图例：✅ 已有能力　◐ 有底座缺产品化　❌ 缺口

## 1. 竞品结论与差距

慕速的核心价值不是单个命令数量，而是把 5–10 个底层能力封装成「一个命令交付一类成果」：
PPT 一键平面系统图、ESS/GSS 智能水电、一键目录说明，以及室内平立剖、节点构造、材料统计、交付打包。

@lisp 的差异化优势是广度、AI/MCP、图纸知识库（580 万 triples）、在线图库（24,699 符号）、标准节点与自动化工厂。
因此不逐条复刻约 500 个命令，优先补齐以下高频缺口：

1. 一键排图：识别图框/视口/图名/图号 → 图层状态 → 排布到布局/图纸集 → 图号/图例/图框回填（P0-2）。
2. 室内平立剖联动与参数化节点：平面对象模型 → 立面/剖面/索引，改平面可重生成（P0-5、P1-2）。
3. 室内机电点位规则引擎：识别家具/洁具/家电/墙体/房间，按规则布强弱电与给排水点位、避让、编号（P0-3）。
4. 场景化自动标注与材料引线：复用 at-dim 的避让/对齐/取整，封装场景规则（P0-4）。
5. 统一工作台：配置中心、命令面板、快捷键、自动归层 GC/GCC/GF、命令环境 HSS、图层状态 YG（P0-1）。
6. 材料语义/铺装排版/BOM/交付打包：复用 at-material/at-stat/at-hatch/at-library/at-digital（P1-1、P1-3）。
7. 高频工具补齐与快捷化：复用 at-edit/at-block/at-text/at-curve/at-layer 已有 80%（P1-4）。
8. 机电管线深化、跨平台矩阵、AI 自然语言工作流（P2）。

## 2. 可执行计划项

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| MUCAD-P0-1 | 统一工作台与配置中心 | `at-workbench/`（新增或复用 base/侧边栏后明确归属）：`atlisp.workbench.v1` 配置（图框/图层/比例/字体/打印/规则路径/快捷键/自动归层规则/命令环境/图层状态）；命令面板与侧面板入口；快捷键/短命令注册；配置切换与导入导出；包装 LINE/CIRCLE/PLINE/RECTANG/HATCH 等原生命令自动归层 GC/GCC/GF；HSS 命令环境自动切换并退出还原；YG 图层状态兼容保存/应用；自动保存/当前目录配置；`ai-workbench-config` 只读查询 | 新建/打开图后切换配置、快捷命令可用；自动归层覆盖 5 类原生命令且可一键关闭；命令环境进入/退出自动还原；配置 JSON 可版本化；有 docstring+示例+测试；`validate-all.sh at-workbench` 与 lint 0 error；真机验证并清理 | packages |
| MUCAD-P0-2 | 一键排图引擎（平面/立面/天花/门表/大样） | `at-layout/`、`at-pm/`、`at-scale/`、`at-library/`：`atlisp.sheet-plan.v1` 规则（图框/视口/图名识别支持属性块、普通 TEXT/MTEXT、嵌套块相对位置学习；图层状态/出图规则/图例/图号前缀/起始图号/长图名/排布方式）；`ai-sheet-plan-detect`、`ai-sheet-plan-dry-run`、`ai-sheet-plan-apply`、`ai-sheet-plan-export-rule`；平面排图优先，立面/天花/门表/大样复用同一引擎；视口比例/图层状态/线型统一可勾选联动 | 3 套夹具（标准属性图框/普通文字图框/嵌套块图框）识别图名图号比例准确率 100%；dry-run 与实际计划一致；apply 后布局/视口/图号/图例/图框正确且幂等；失败回滚不残留；多布局/图纸集模式可用；测试覆盖成功/空图/缺图框/非法比例；lint/validate 通过 | packages |
| MUCAD-P0-3 | 室内机电点位规则引擎（电气 + 给排水） | `at-elec/`、`at-wsad/`、`at-arch/`：`atlisp.mep-rules.v1` 规则字段（点位类型/目标基准块/属性/方位/间距/数量/高度/避让/图层/样式）；`@elec:ai-place-points`、`@wsad:ai-place-points` 识别家具/洁具/家电/墙体/房间，规则匹配、自动避让、碰撞检测、点位编号与放置/跳过原因报告；扩展 at-elec 回路/开关联动与 at-wsad 给排水点位；规则库导入导出/项目覆盖；无交互 `ai-*` 入口 | 卧室/客厅/卫生间/厨房 4 套夹具点位符合规则；障碍物避让 0 重叠；缺基准块/非法规则/空选择返回可解释结果；规则文件往返一致；旧 `@elec:*` 回归通过；lint 0 error、validate-all 通过 | packages |
| MUCAD-P0-4 | 场景化自动标注与材料引线 | `at-dim/`、`at-text/`、`at-arch/`、`at-interior/`、`at-material/`、`at-library/`：`ai-annotate-sheet` 场景编排（房间净空/完成面、隔墙中心线、地面/天花/墙面完成面、家具/灯具/机电点位定位尺寸链、外框总尺寸）；复用 at-dim 的避让/对齐/归位/取整；材料引线/替换/补充标注从图块/填充/图层语义读取；结果清单与未标注原因；支持只生成计划 dry-run | 夹具自动生成规范尺寸链与材料引线；关键标注漏标 ≤2%、明显重叠 ≤2%；原图元/非目标对象不变；缺边界/未闭合/多义标注给诊断不崩溃；回读尺寸显示值；lint 0 error、validate-all 通过 | packages |
| MUCAD-P0-5 | 室内平立剖联动引擎 | `at-interior/`、`at-arch/`、`at-bim/`：统一室内对象数据模型（墙/洞口/房间/完成面/柜体/天花/灯具/机电点位）；`ai-interior-plan` 参数化墙/门窗/洞口/柜体/天花更新；`ai-elevation-from-plan`（单框/门窗/柜体/踢脚/楼板/索引）；`ai-section-from-plan`（剖切位/方向/生成剖面与索引号）；`ai-interior-cleanup`（墙体闭合检查/修剪/完成面线/门窗转换）；立面/剖面与平面对象 ID 关联，改平面可重生成并校验一致 | 房间+门+窗+柜体夹具由平面生成立面与剖面，尺寸/位置/编号与平面一致；非法剖切位/空剖面/未闭合房间拒绝并提示；重复生成幂等；生成对象带关系数据可回读；lint 0 error、validate-all 通过 | packages |
| MUCAD-P0-6A | 对标夹具、基准与能力注册 | `docs/bench/mucad/`、`scripts/`、`docs/capability-registry.json`：6 套室内夹具（平面/天花/立面/剖面/水电/排图）；评测脚本；P0 新 `ai-*` 登记能力注册表（成熟度/限制/验证环境/证据）；lint/validate/测试接入 worker 门禁 | 夹具全量自动跑；注册表生成与 --check 通过；新入口有 docstring+示例+测试；无证据不标 verified；packages 校验通过 | packages |
| MUCAD-P0-6B | P0 新能力 MCP 工具接入 | `mcp-server/src/`、`tests/`：把 P0-1~P0-5 新无交互入口登记为 MCP 工具（工作台配置查询、排图 detect/dry-run/apply、电气/给排水点位、场景标注、平立剖联动），结构化参数/结果、dry-run/apply 分离、失败结构化降级 | MCP 工具可调用并回传结构化结果；成功/空输入/非法输入/失败路径测试通过；不破坏既有工具；eslint 与相关 vitest 通过；无法 CAD 真机验证部分说明未验证范围 | mcp-server |
| MUCAD-P0-6C | P0 端到端工作流模板与回归 | `agent/src/`、`src/test/`：至少 2 条端到端模板（平面图+图层状态→一键排图；家具洁具图→水电点位+标注）；自然语言→场景识别/参数确认→调用确定性 `ai-*`；失败回退与澄清；回归测试 | 模板在单测/mock 下走通；未知/不支持请求返回可解释降级；不静默调用自由 LISP 替代确定性能力；eslint/prettier/vitest 通过 | agent |
| MUCAD-P1-1 | 材料语义与铺装排版 | `at-material/`、`at-hatch/`、`at-interior/`、`at-stat/`：`atlisp.material-tag.v1` 填充/图块/线型/图层的材料语义绑定与查询；`ai-material-apply`、`ai-material-report`；瓷砖/石材排版网格、留缝、编号、闭合线、材料统计表；与 at-stat 表格/at-library BOM 打通 | 同材质多对象统计一致；铺装排版编号与统计表可回读；无材料/未闭合区域给出诊断；已有 at-material/at-stat 回归通过；lint 0 error | packages |
| MUCAD-P1-2 | 剖面节点构造生成器 | `at-interior/`、`std-details/`、`at-library/`：统一节点生成入口（玻璃/石材/木作/硬包/龙骨/型钢/角钢/焊缝/抽屉/线性灯/预埋板/构造层）；参数化（厚度/层级/间距/材质）；自动材料标注与图例；标准节点库检索/插入复用 std-details 与图库 24,699 符号 | 每种节点生成后几何/图层/标注校验；参数越界拒绝；与平面/剖面剖切联动；字高/比例随出图比例；旧 sec-* 行为回归；lint 0 error | packages |
| MUCAD-P1-3 | 交付打包、清理与变更 | `at-pm/`、`at-plot/`、`at-proxy/`、`at-purge/`、`at-digital/`、`at-text/`：`ai-pack-drawing` 收集图/图册/XREF/图片/字体/打印配置到发图包；manifest+校验+缺失清单；复用 at-digital handover；清理代理/清理文件/修图框/修系统块；`ai-change-order` 变更单；一键 PNG 导出；图纸加密入口优先使用官方支持的合规方式并记录限制 | 打包后换目录打开不缺参照/字体并校验通过；缺失项明确列出；清理不破坏目标图；变更单与图册/目录一致；PNG 分辨率/范围正确；lint 0 error、validate-all 通过 | packages |
| MUCAD-P1-4 | 高频工具补齐与快捷化 | `at-edit/`、`at-block/`、`at-text/`、`at-curve/`、`at-hatch/`、`at-layer/`、`at-color/`、`at-select/`：对照慕速 09/11/12/13/15/16/17 清单做缺口审计；补齐高价值缺失（批量改块名/基点、属性转块/拆属性、块加减对象、文本互换/大小写/镜像修复/字体替换、波浪线/断裂符号/缝隙/动态线型比例、按色归层/随层/0 层/真彩↔索引/视口解冻、快速选层/颜色选择）；统一短命令与菜单注册；AI 入口测试 | 缺口清单关闭 ≥80%；新增命令真机可用、可撤销；旧命令行为不变；at-edit/at-block 等 validate 通过；lint 0 error | packages |
| MUCAD-P1-5 | 布局视口与排图变体 | `at-layout/`、`at-plot/`、`at-pm/`：跨文件布局复制（含图框/视口/模型图元）；视口切割/整理/比例匹配/图名块比例联动；视口内定位模型/穿梭/平移；视口颜色/冻结细节；立面/天花/门表/大样/柜子排图复用 P0-2 引擎；多布局/图纸集输出与批量打印联动 | 跨文件布局复制 1:1 还原；排图变体各 1 套夹具通过；批量打印计划与实际输出一致；视口操作不丢图元；lint 0 error、validate-all 通过 | packages |
| MUCAD-P1-6 | 建筑平面清理与修复工具 | `at-arch/`、`at-curve/`：墙体闭合检查、穿墙/穿柱批量修剪、墙体分开/合并、完成面线、线变墙/柱、窗户转换/门套替换、栓号修复等平面高频工具；复用 at-edit 底层 | 夹具墙体闭合/穿插/门窗转换正确；修复可撤销；错误输入有提示；回归通过；lint 0 error | packages |
| MUCAD-P1-7 | 统计/表格/图册收口 | `at-stat/`、`at-pm/`、`at-elec/`：房间/面积/周长/墙面积/门窗/材料/设备/灯具/回路/负荷表从模型或图元自动生成；Excel 导入导出与表图一致检查；目录/图签/变更/版本与图册一致性审计（复用 CD-P0-5/P1-2） | 表格生成回读一致；改模型后表可刷新；目录/图签/图册不一致被检出；不静默截断；lint 0 error、validate-all 通过 | packages |
| MUCAD-P2-1 | 机电管线深化 | `at-elec/`、`at-wsad/`、`at-interior/`、`at-bim/`：智能配电管线/回路走向、桥架绘制、给排水管线/立管/检查口/穿线点、万能管线引线标注；管线拓扑/连接关系可回读；与 P0-3 点位联动 | 插座/开关/灯具/回路连线关系正确；管线碰撞/避让报告；平面+系统图可生成；未实现拓扑明确降级；lint 0 error、validate-all 通过 | packages |
| MUCAD-P2-2 | 三维协同评估与导入 | `at-bim/`、`at-arch/`、`at-interior/`：评估 SULINK 类路径，优先开放格式 DXF/IFC/SKP（合规 SDK/文件格式）导入导出、材质映射、平立剖投影；不做逆向；给出可行性/许可证/成本报告 | 技术验证报告；可行则最小切片（SU 材质→CAD 图层/填充映射、简单空间→平立剖）；不可行明确记录并保留 IFC/BIM 路线；lint 0 error | packages |
| MUCAD-P2-3 | 跨 CAD 平台真机矩阵与大图性能 | `mcp-server/`、`packages/`、`lib/`、`kernel/`：四平台（AutoCAD/ZWCAD/GStarCAD/BricsCAD）关键流程冒烟；10 万图元级识别/排图/标注性能基线、取消/回滚；性能回归脚本 | 关键流程四平台通过率 ≥90%；大图无挂死；耗时基线记录并纳入 CI/真机证据 | mcp-server |
| MUCAD-P2-4 | AI 自然语言施工图工作流 | `agent/src/`、`src/test/`：工作流模板（自然语言→场景识别/参数确认→调用 P0/P1 确定性 ai-*，如给户型布置插座并标注尺寸、排平面图）；失败回退与澄清；与直播/看板/需求入口打通 | 至少 3 条自然语言工作流在单测/mock 与 CAD 真机完成；不支持的请求明确降级；无非法执行/越界修改；模板有回归；eslint/vitest 通过 | agent |
| MUCAD-P2-5 | 启动器/更新/配置云同步（商业发布配套） | `server/`、`vscode/` 与分发：按 BUSINESS-PLAN-2027.md 规划启动器、版本检查、更新包、配置云同步、授权/会员接口；不纳入开源核心 | 与商业计划里程碑一致；安全/权限/离线降级通过评审；不阻塞核心 CAD 能力 | packages |

## 3. 排期与出口标准

### 阶段 0 基线与架构（W1–W2，2027-01-01 ~ 01-14）

- 建立 6 套室内夹具（平面/天花/立面/剖面/水电/排图）；
- 确定规则/工作流契约草案：`atlisp.workbench.v1`、`atlisp.sheet-plan.v1`、`atlisp.mep-rules.v1`、`atlisp.material-tag.v1`；
- 盘点 at-edit/at-block/at-text/at-curve/at-layer 工具缺口清单。

### 阶段 1 旗舰工作流 P0（W3–W10，01-15 ~ 03-11）

顺序：MUCAD-P0-1 工作台 → P0-2 一键排图 → P0-3 机电点位 → P0-4 场景标注 → P0-5 平立剖；P0-6A/6B/6C 随每项同步接入。

P0 出口标准：

1. 至少 3 条完整链条在 CAD 真机通过：平面图+图层状态 → 一键排图；家具/洁具图 → 水电点位+标注；室内平面 → 立面/剖面+索引。
2. 新增入口全部无交互优先、失败可回滚、dry-run 与 apply 分离、关键结果可回读。
3. 不引入模态框阻塞；不覆盖用户原图；不静默丢弃未支持对象。
4. 质量门禁：lint 0 error、目标包 `validate-all.sh` 通过、新增测试覆盖成功/空输入/非法输入/重复执行/回滚。
5. 所有新能力登记能力注册表（成熟度/限制/验证环境），无证据不标 verified。

### 阶段 2 深化与交付 P1（W11–W18，03-12 ~ 05-06）

- 材料语义/铺装/BOM、节点构造库、交付打包/清理/变更单、高频工具补齐、视口与排图变体、建筑平面清理、统计/表格/图册收口。

### 阶段 3 规模化与差异化 P2（W19–W26，05-07 ~ 07-02）

- 机电管线深化、三维协同评估、跨平台矩阵与大图性能、AI 自然语言工作流、商业启动器配套。

## 4. 约束与自动进化衔接

- 不逐条复刻约 500 个命令，不复制慕速 UI/资源/源码/字节码/美术素材；只学习公开功能与工作流思路。
- 不做虚假加密：图纸安全优先使用 CAD 官方能力或合规方案，不支持则明确限制与替代。
- 不跳过质量门禁：所有新入口必须有失败路径、重复执行、非法输入与清理测试；禁止占位实现和弱化测试。
- 不牺牲现有开源/跨平台能力：工作台与工作流优先无交互 `ai-*`，GUI 面板是增强层而非唯一入口。
- 图库/KB 优先：符号、图框、标准节点、材料/构造做法优先检索 @图库（24,699 符号）、`std-details` 与 `atlisp-dwg-kb`，不重复造符号与数据。
- 自动排期：本文件的 P0/P1/P2 行由 `automation/improve-analyzer.py` 的 `REVIEW_PLAN_SPECS` 扫描；P0 按顺序优先，P2-3（真机矩阵）与 P2-5（商业发布配套）由 `REVIEW_PLAN_SKIP_RE` 跳过，留给人工/专项计划。
- 仓库归属：packages 任务在 packages monorepo 内提交；mcp-server/agent 由对应仓库 worktree 执行；提交后需同步 `packages` 的 `auto/improve-integration` 基线，避免目标文件缺失导致 blocked。
