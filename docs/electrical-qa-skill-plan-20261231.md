# 借鉴 autocad-electrical-schematic-skill 的图纸质量与电气能力计划（可执行计划项）

> 分析日期：2026-12-31  
> 来源：`~/projects/autocad-electrical-schematic-skill`（MIT，约 3600 行：SKILL.md + 4 篇 references + 7 个 Python 脚本 + 2 个模板）公开实现与工程文档。  
> 性质：只借鉴其可验证的工程方法（几何质量门控、accoreconsole 安全护栏、语义 Diff、交付净包、电气规则、符号引脚探库、设备表标准化），不复制其代码/文案；不作竞品结论。  
> 上位文档：`docs/MUCAD-FEATURE-PLAN-2027.md`、`docs/complete-construction-drawing-plan-20261230.md`、`docs/library-reuse-drawing-plan-20261230.md`。  
> 本文件是 worker 自动排期的可执行条目版本：P0 先补图纸质量门控与无头执行安全，P1 深化语义 Diff/体检/引脚探库/电气规则/设备表，P2 为离线校验与可选增强。

## 1. 借鉴结论

对方的核心工程价值不在「画电气图」，而在四类可复用的硬门控与工程化纪律：

1. **几何质量门控**：文字重叠（bbox 估算 + 重叠率阈值）、文字压线（线段穿文字框）、图框越界、旧项目/客户名/AI 关键词残留扫描、断链图外参照检测（`audit_and_diff.py`）。
2. **无头执行可靠性**：Crash-Marker 随机哨兵防 `accoreconsole` 静默崩溃（`0xC0000005` 返回 0）、强制关弹窗系统变量、按年份选脚本编码、DWG 头字节（`AC1021/1024/1027/1032`）校验、保存前删同名文件与切 Model + ZOOM E + PURGE + AUDIT（`cad_core.py`）。
3. **语义比对与交付净包**：diff 过滤句柄重排/匿名块噪声；交付包违禁后缀、AI/机器痕迹扫描、PDF 可读性与 PNG 目检（`audit_and_diff.py`）。
4. **电气领域与图库复用**：先探标准符号引脚（ATTDEF `X?TERM*`）再连线；电气参照代号/安全回路硬规则；设备表表头归一与位号区间展开（`probe_symbols.py`、`normalize_imv.py`、`electrical-rules-and-pitfalls.md`）。

对照 @lisp 现状：`mcp-server` 的 `drawing_check_rules` 只有 5 条基础规则（text-height-min/max、allowed-layers、lineweight、closed-polygon），`at-digital/quality.lsp` 只查数据质量（图层名/空属性/重复块/未知块/代理），`at-validate` 偏图层/样式/禁词/图签治理；`at-bim`/`at-digital` 已调用 `accoreconsole` 但缺少崩溃哨兵与版本/头校验；`at-digital` 有 `atlisp.handover.v1` 但没有面向客户交付包的违禁文件/痕迹清洗；`at-elec` 只有建筑电气回路编号/负荷统计，没有引脚探库与电气设计硬规则。以上正是本计划补齐的缺口。

## 2. 可执行计划项

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| EQ-P0-1 | 图纸几何质量门控规则（压字/压线/越界/残留/断链） | `mcp-server/src/handlers/drawing-ai-handlers.js`（`RULE_IDS`、`runBasicRules`）、`src/tools/review-tools.js`（`drawing_check_rules` 参数）、`tests/`：新增确定性规则 `text-overlap`（按字高/内容估算文字 bbox，支持 bbox/对齐/旋转与重叠率阈值默认 0.18）、`text-line-collision`（线段穿文字框，支持忽略图层 DEFPOINTS/GRID/FRAME/TITLE）、`bbox-out-of-frame`（相对 frames[].bbox 越界，容差可配）、`text-residue-blacklist`（TEXT/MTEXT/ATTRIB/块属性命中黑名单关键词，默认 AI/生成器词表，可自定义 blacklist）、`unresolved-image`（图片/外部参照断链）；issue 输出含 rule_id/severity/evidence/suggestion；支持 rules 子集与 overlapThreshold/frameTolerance/blacklist 参数；保持既有 5 条规则与 at-validate 集成契约 | 5 类规则均有正反例单测（命中/未命中、忽略图层、旋转文字、缺 bbox 估算、空 facts）；`drawing_check_rules` 返回 issue 数与 evidence 正确；旧规则回归通过；npx eslint src/ 与相关 vitest 通过；无法真机验证项写入报告 | mcp-server |
| EQ-P0-2 | drawing-facts 文字包围盒与对齐/旋转补全 | `at-digital/extract.lsp`（TEXT/MTEXT/ATTRIB 记录 bbox/align/rotation/width，缺省兼容旧 facts）、`docs/schemas/atlisp.drawing-facts.v1.schema.json`（新增非必填字段）、`docs/bench/drawings/` 与 `scripts/eval_drawings.py` 回归；保持评分配置与既有夹具兼容 | 抽取结果 texts 含 bbox/align/rotation（TEXT/MTEXT/ATTRIB 覆盖，对齐方式与旋转换算正确）；旧 facts 无新字段仍通过 schema 校验；bench case 校验与自检通过；lint 0 error、validate-all 通过 | packages |
| EQ-P0-3 | accoreconsole 无头执行安全护栏与 DWG 头校验 | `packages/scripts/accore_guard.py`（新建共享模块/CLI：accoreconsole 探测、脚本编码 2021+ utf-8-sig / 2020- gbk、输出 UTF-16-LE 解码、强制关弹窗系统变量、Crash-Marker 随机哨兵与日志判定（无哨兵/Unknown command/error/FATAL 判失败）、DWG 头字节 AC1021/1024/1027/1032 校验、SAVEAS 前删同名文件、Model+ZOOM E+PURGE+AUDIT 脚本模板；子命令 info/convert/run）；`at-bim/dwg.lsp` 与 `at-digital/batch.lsp` 的 accoreconsole 调用接入哨兵与失败判定 | Python 单测覆盖编码选择、日志判定（含 0xC0000005 静默无哨兵判失败、未知命令、error）、头字节校验、路径长度限制；LISP lint 0 error、validate-all 通过；Windows 真机 accoreconsole 未验证范围写入报告；不改变既有 DWG 导入/批处理接口 | packages |
| EQ-P0-4 | DWG 版本降存与 TrustedDWG 头校验 MCP 工具 | `mcp-server/src/tools/`（新增 `dwg_convert` 工具 schema：version 2007/2010/2013/2018 默认 2007、filePath、purge、audit）、`src/handlers/`（执行另存/降存、保存前删同名目标、CTAB=Model+ZOOM E、AUDIT/PURGE 可选、保存后读取文件头 6 字节校验并返回 bytes/header/audit 结果；平台不支持或未连接 CAD 时结构化降级）、`tests/` | 单测覆盖版本参数校验（非法版本报错）、头字节校验逻辑（AC1021/1024/1027/1032 与不匹配失败）、平台降级与未连接 CAD 错误路径；不破坏 open_dwg/save_dwg/export_* 既有行为；npx eslint src/ 与相关 vitest 通过；真机验证范围写入报告 | mcp-server |
| EQ-P0-5 | 交付净包 pack-check 与 AI 痕迹扫描 | `at-digital/`（新增 pack-check 入口与 `at-digital:ai-handover-verify` 增强）、`packages/scripts/`（可选 Python 校验脚本）、`docs/schemas/atlisp.handover.v1.schema.json`（可扩展校验结果非破坏）：违禁后缀黑名单（.py/.pyc/.lsp/.scr/.log/.bak/.dwl/.tmp/.sh/.bat/README.md 等）、目录隔离（脚本/日志在 work 不在交付包）、文件名与文本/manifest 的 AI/机器痕迹关键词扫描（deepseek/claude/codex/ezdxf/AI 生成等）、PDF 可读性可选校验、输出结构化报告（违禁文件、关键词命中、汇总） | 夹具目录（干净包/夹带脚本/夹带 README/文件名含关键词/空目录/不存在目录）全部按预期检出或报错；不改动原交付物；handover 既有测试与契约回归通过；lint 0 error、validate-all 通过 | packages |
| EQ-P1-1 | drawing_diff 噪声过滤与语义差异增强 | `mcp-server/src/handlers/drawing-ai-handlers.js`（diffFacts 键策略与过滤：handle 优先、无 handle 用 type+layer+block/text 签名、句柄重排/匿名块/视口噪声忽略）、`src/tools/` 参数、`tests/`：输出文本/属性/几何增删改与移动清单及计数、支持 blacklist 残留扫描与 maxSamples、保持 drawing_diff 返回兼容 | 单测覆盖新增/删除/改字/改属性/移动/重排噪声/重复文本/空 facts；可选域缺失不崩溃；eslint 与 vitest 通过 | mcp-server |
| EQ-P1-2 | 环境体检 system_doctor（CAD 安装/符号库/样板/依赖探测） | `mcp-server/src/` 新增 `system_doctor` 工具与 handler、`tests/`：探测本机 CAD 安装（环境变量/PATH/常见路径，Windows 注册表路径可选）、版本/语言包、符号库/样板目录、atlisp/opencode/Python 依赖状态；只读、失败不抛错，返回结构化报告与各能力就绪度 | 单测用临时目录/mock 覆盖已安装、部分安装、全部缺失场景；输出含每项路径/版本/状态；不执行安装或写系统；eslint 与 vitest 通过 | mcp-server |
| EQ-P1-3 | 块引脚与连接点探测（先探库后画图） | `at-library/`（新增引脚探测 `ai-*` 无交互入口：读取块定义 ATTDEF/属性标签（如 X?TERM*、端子名）与几何锚点（端点/圆心/最近点），按插入变换（位置/缩放/旋转/镜像）换算世界坐标，嵌套块支持）、`at-elec/`（可选复用示例）、`scripts/`、测试 | 夹具块（带 TERM 属性/无属性/旋转缩放/镜像/嵌套块）引脚坐标误差 < 0.5 单位；空选择/非块实体返回空或结构化错误；不重复实现既有图库能力；lint 0 error、validate-all 通过；文档含用法示例 | packages |
| EQ-P1-4 | 电气工程规则包（参照代号/符号制图/安全回路） | `scripts/gen_compliance_rules.py`、`docs/compliance-rules.json`、`at-validate/`（PROFILE-ELEC 规则类型扩展）、`at-elec/`：新增电气领域规则（GB/T 5094.2 / IEC 81346-2 参照代号前缀表 QS/QF/KM/KA/FR/FU/VF/SD/XT/M/T/PS/HL 等在块名/属性/图层中的一致性；GB/T 4728 符号制图与图层约定；GB 5226.1 安全回路与急停/安全继电器标注要求；三线传感器引脚与备用点位说明），规则生成器同步生成并通过 --check | 生成器 --check 通过；新规则有正反例验证或夹具；既有 48 条规则与注册表回归通过；lint 0 error、validate-all 通过；规则条目标明标准出处与适用边界 | packages |
| EQ-P1-5 | 设备表（IMV）标准化与位号区间展开 | `at-elec/`（或 at-pm 共用工具 + scripts）：表头别名归一（位号/代号/名称/型号/功率/控制方式等中英别名）、位号区间展开（如 M01-M07、QF1-QF5）、重号/缺控制方式/缺功率/安全分类模糊检查；输出标准化列表/JSON 与问题清单；供负荷统计、回路表与 MUCAD-P1-7 表格生成复用 | 夹具 CSV/TSV（区间位号、重号、缺列、中英表头、非法行）解析正确且不静默截断；空文件/坏格式有结构化错误；lint 0 error、validate-all 通过 | packages |
| EQ-P2-1 | 电气联锁离线状态机校验 | `at-elec/`、`scripts/`：规则/夹具描述控制逻辑，离线状态机模拟急停、漏保跳闸、超温锁存、正反转互锁等工况并输出用例结论；复用既有规则与夹具数据格式 | 夹具状态机用例（正常/异常/边界）通过；非法输入报错；不影响既有命令行为；lint 0 error、validate-all 通过 | packages |
| EQ-P2-2 | 交付 PDF 渲染 PNG 目检（可选） | `scripts/`（PDF→PNG 渲染脚本，优先使用已安装的 pypdfium2/PyMuPDF/Pillow，缺依赖时结构化提示不崩溃；支持页码/缩放/输出目录）、`at-digital/` 交付校验对接（可选） | 夹具 PDF 渲染页数与尺寸正确；损坏/缺依赖/空文件给出明确错误；lint 0 error、validate-all 通过 | packages |

## 3. 排期与出口标准

### 阶段 0 质量门控（W0，本周）

- EQ-P0-1 几何质量规则（mcp-server，先拿可用规则） → EQ-P0-2 facts 文本 bbox/对齐/旋转补全（packages） → EQ-P0-3 accoreconsole 安全护栏（packages） → EQ-P0-4 DWG 版本降存/头校验（mcp-server） → EQ-P0-5 交付净包 pack-check（packages）。

P0 出口标准：

1. 5 类几何规则在构造 facts 与 bench 夹具上可复现，误报/漏报有阈值与忽略图层可配。
2. 无头执行无哨兵即判失败，DWG 版本与头字节校验真实可测。
3. 交付净包扫描不修改原交付物，违禁文件/关键词全部可定位。
4. 质量门禁：相关仓库 eslint/vitest、packages lint 0 error、validate-all 通过；所有新入口有 docstring/示例与成功/空输入/非法输入/失败路径测试。
5. 未验证范围（如 Windows accoreconsole 真机、跨 CAD 平台）如实写入输出报告，不伪造通过。

### 阶段 1 深化（P1）

- EQ-P1-1 语义 Diff 增强、EQ-P1-2 system_doctor 体检、EQ-P1-3 块引脚探库、EQ-P1-4 电气规则包、EQ-P1-5 IMV 标准化。

### 阶段 2 可选增强（P2）

- EQ-P2-1 联锁状态机校验、EQ-P2-2 交付 PDF 渲染 PNG 目检。

## 4. 约束与自动排期衔接

- 只借鉴公开实现思路与工程规则，不复制对方代码/文案；不照搬其「拒绝 MCP/拒绝 COM」的产品立场，accoreconsole 仅作为离线/批量通道补充。
- 图库复用优先：符号、图框、标准节点、材料/构造做法继续检索 @图库（24,699 符号）、`std-details` 与 `atlisp-dwg-kb`；不因「官网原厂图块」而绕过图库/版权合规。
- 不改现有对外契约：`drawing_check_rules`/`drawing_diff`/`handover`/`at-bim`/`at-digital` 既有接口与测试必须回归通过。
- 自动排期：本文件 P0/P1/P2 行由 `automation/improve-analyzer.py` 的 `REVIEW_PLAN_SPECS` 扫描；P0 按 EQ-P0-1 → P0-5 顺序优先（`EQ_PRIORITY_BONUS`），按最后一列「主仓」分派到对应仓库 worktree；计划原文在 packages 仓库，修改计划文件不属于任务范围。
- 仓库归属：packages 任务在 packages monorepo 提交并需同步 `auto/improve-integration`；mcp-server 任务在 mcp-server worktree 执行；提交后由 worker 自动合入集成分支。
