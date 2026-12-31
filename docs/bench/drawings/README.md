# AI 识图/绘图基准集（docs/bench/drawings）

阶段 0 骨架 + 阶段 0 完整施工图基准（CD-P0-1）：用固定 case + 期望事实评测 AI 识图/绘图能力，避免“演示能用、专业不行”。

## 目录

```
docs/bench/drawings/
  manifest.json                  # case 清单
  check-matrix.json              # 行业/图种/required_checks 检查矩阵（专业隔离）
  baseline-report.json           # 基线得分报告（--self-test 生成）
  fixtures/<fixture-id>/         # 可选指标正反例回归夹具（不登记 manifest）
  cases/<case-id>/
    case.json                    # 输入引用/阈值/任务说明（成套 case 声明行业/图种/图幅/required_checks）
    expected.facts.json          # 期望识图事实（atlisp.drawing-facts.v1）
    source-dimensions.json       # 成套 case 的独立源尺寸（禁止从输出反填）
    design-spec.json             # 可选：绘图中间规格（atlisp.design-spec.v1）
    input.dwg                    # 本地私有样本，不入库（case.json 说明引用）
```

- 真实图纸（客户/DWG 样本）**不入库**；只提交脱敏后的期望事实与说明。
- 新增 case：复制 `cases/case-001-sample/`，改 `case.json`、`expected.facts.json`（可选 `design-spec.json`），并登记到 `manifest.json`。
- 契约：`docs/schemas/atlisp.drawing-facts.v1.schema.json`、`docs/schemas/atlisp.design-spec.v1.schema.json`。

## 完整施工图成套基准（CD-P0-1）

`benchmark_kind = "complete_construction_drawing"` 的 case 代表一套完整施工图（≥4 张图），需同时声明：

| 字段 | 含义 |
|---|---|
| `industry` | 行业：`arch` / `struct` / `plumb` / `hvac` / `elec`（必须存在于 `check-matrix.json`） |
| `drawing_types` | 本套图种（`catalog` / `plan` / `elevation` / `section` / `detail` / `system` / `schedule` 等） |
| `sheets[]` | 图幅清单：图号、图名、图种、比例、布局、图签字段；至少 4 张 |
| `required_checks[]` | 检查矩阵中的检查项，必须包含该行业必选项且不得借用其他行业专属检查 |
| `required_labels[]` | 专业关键标注（如 KZ1、WL1、AP1），由 `annotation.<industry>_labels` 检查 |
| `required_tables[]` | 必需表格（图纸目录、门窗表/构件表/设备表/负荷表等） |
| `source_dimensions` | 独立源尺寸文件（`atlisp.drawing-bench-source-dimensions.v1`） |

首批 6 套（每套 5 张图，共 30 张）：

- `case-012-arch-office-complete`：建筑办公楼 平面/立面/剖面/门窗表/目录
- `case-013-arch-residential-complete`：建筑住宅 平面/立面/剖面/门窗表/目录
- `case-014-struct-frame-complete`：结构 基础/梁柱平面/配筋详图/构件表/目录
- `case-015-plumb-restroom-complete`：给排水 平面/系统图/大样/设备材料表/目录
- `case-016-hvac-duct-complete`：暖通 风管平面/系统图/机房大样/设备表/目录
- `case-017-elec-lighting-complete`：电气 照明平面/配电系统图/防雷接地/负荷表/目录

### 独立源尺寸与输出反填分离

- 独立源尺寸只写在 `source-dimensions.json`：必须 `origin = "independent_source"`、`independent = true`，
  来源类型限定为 `task_brief` / `design_spec` / `standard` / `manual`。
- 评测只从该文件读取期望尺寸，与预测 facts 的 `dimensions[].measured/text` 比对；
  不会把预测输出写回源文件，并在报告中记录 `source_dimensions_sha256` 与 `source_integrity`。
- `--self-test` 内置守卫：扰动输出尺寸必须让 `consistency.source_dimensions` 失败；
  `origin=output_backfill` 必须被契约拒绝；跨专业借用检查项必须被矩阵拒绝。

## 图库样本与复用反馈基准（LB-P1-1）

复用 `at-library:ai-library-samples-export`（内部复用 `ai-audit-drawing` / `ai-recommend-block` /
`ai-reuse-report` / `ai-search-all`）产出的图库符号/标准节点/未入库块样本，经脱敏后生成：

- `library-fixture.json`：可复现的脱敏导出输入（合成块名/公开图库 id/标准节点 id）
- `library-samples.json`：样本清单与统计（`atlisp.library-samples.v1`），私有未入库块名替换为
  「未知块-NN」，本地路径字段剔除
- `library-bench-report.json`：生成摘要、验证命令与未验证范围
- `case-018-library-block-audit`：图库块识别 + 未入库块建议基准（`expected.facts.json` 含
  `library` 样本段与 `blocks[].library` 状态）
- `case-019-library-reuse-drawing`：图库优先绘图复用 Spec（元素携带 `library_ref`/来源/版本，
  未命中带 `fallback_reason` 降级）

重新生成或校验（`--check` 只校验不写文件）：

```bash
python3 scripts/gen_library_bench.py
python3 scripts/gen_library_bench.py --check
python3 scripts/test_gen_library_bench.py
# 本机 CAD 中可先导出样本，再用 --input 生成到外部私有目录：
# python3 scripts/gen_library_bench.py --input /tmp/library-samples.json --bench-dir /tmp/library-bench
```

评测新增图库指标：`library_block_recall/precision`（按 block+status 匹配）、
`unknown_recommend_recall/precision`（未入库块建议按 block+recommendation 匹配）、
`library_reuse_rate_match`。未入库/无推荐块样本可用
`(at-library:ai-reuse-feedback "/本地/路径/reuse-feedback.jsonl")` 在本机沉淀，重复运行按块名去重。

## 负向与边界基准（DV-P1-4）

以下 3 个 case 为离线合成脱敏的负向/边界场景，均为 `legacy_facts` 型（无 `input.dwg`、
不涉及完整施工图 `required_checks`，因此无需登记 `check-matrix.json` 行业矩阵），
但通过 `thresholds` 启用 DV-P0-3 的证据/置信度/复核项阈值：

| case | 专业 | 场景 | 期望事实与阈值要点 |
|---|---|---|---|
| `case-020-exploded-blocks-nonstandard-layers` | 建筑 `arch` | 炸开图块（LINE/ARC）+ 非标准图层（0/WIN_旧/T-PLAN-OLD）门窗识别 | 保留炸开门窗的 `source_handles`；完整块门窗按块名+属性识别；低置信炸开对象进入 `review_items`；`min_provenance_coverage=1`、`min_confidence_coverage=1`、`min_confidence_mean>=0.75`、`low_confidence_max=2`、`review_items_recall/precision=1` |
| `case-021-low-confidence-nameless-rooms` | 建筑 `arch` | 低置信房间 / 缺名文字（仅数值文字 3600 误命中）/ 未归属门 | 缺名房间保留空 `name` 与 `source_handles`，不把数值文字当房名；低置信房间与未归属门进入 `review_items`；`min_confidence_mean>=0.65`、`low_confidence_max=3`、`review_items_recall/precision=1` |
| `case-022-conflicting-duplicate-grids-frames` | 结构 `struct` | 重复图号且图名冲突图框 / 缺图名图框 / 冲突重复轴号 / 缺轴号文字轴网 | 保留各图框与轴网 `source_handles`/`confidence`；重复图号、缺图名、冲突轴号、缺轴号均进入 `review_items`；`min_confidence_mean>=0.7`、`low_confidence_max=2`、`review_items_recall/precision=1` |

`--self-test` 额外守卫 `boundary_evidence_review_enforced_<case-id>` 会验证：
删除期望事实中的 `review_items`、语义对象 `confidence` 或 `handle`/`source_handles`
后必须分别被 `review_items_recall` / `confidence_coverage` / `provenance_coverage` 扣分，
防止负向基准退化为只做自比对。

## 评测

```bash
cd packages
python3 scripts/validate_schemas.py                     # schema + examples
python3 scripts/eval_drawings.py --validate-only        # 校验全部 case 契约（含检查矩阵/独立源尺寸）
python3 scripts/eval_drawings.py --self-test            # 期望事实自比对 + 回归守卫
python3 scripts/eval_drawings.py --self-test --report docs/bench/drawings/baseline-report.json
python3 scripts/eval_drawings.py --case case-001-sample --pred /tmp/facts.json
python3 scripts/eval_drawings.py --pred-dir /tmp/facts-out --report /tmp/report.json
```

`--pred-dir` 约定：每个 case 的预测结果命名 `<case-id>.json` 或 `<case-id>.facts.json`。
报告（`--report`）包含 `validation_commands`、`unverified_scope`、分项 `subscores` 与
`complete_suite_summary`。

## 指标（衡量“专业”）

| 指标 | 含义 | 阈值由 case 决定 |
|---|---|---|
| `summary_accuracy` / `summary_mismatches` | 实体/图层/块/图框/文字/表格/标注数量是否与期望一致 | `summary_exact=true` 时强制 0 差异 |
| `layers_recall/precision` | 图层集合命中情况 | 默认要求 1.0 |
| `texts_recall/precision` | 文字内容命中（空白归一化） | 默认要求 1.0 |
| `rooms/doors/windows recall/precision` | 房间/门窗语义对象命中 | 默认要求 1.0 |
| `titleblock_recall` | 图签字段（图号/图名/比例/日期…）命中 | 期望字段全部命中 |
| `tables_recall` | 表格行列数与单元格内容命中 | 可选 |
| `dimensions_recall/precision` | 尺寸标注按图层 + 实测值（四舍五入）匹配 | 如 recall ≥0.8 |
| `issues_recall/precision/f1` | 问题清单按 `rule_id` 多重集合匹配（多报计入 precision 扣分） | 如 recall ≥0.9、precision ≥0.8 |
| `subscores.sheet` | 图幅齐全、图签字段、图号唯一、布局声明 | 成套 case 按 required_checks 通过率 |
| `subscores.annotation` | 独立源尺寸标注、文字标注、专业关键标注 | 同上 |
| `subscores.table` | 必需表格、行列内容、门窗表/进度表与图面一致 | 同上 |
| `subscores.consistency` | 目录-图签、尺寸文字-测量值、独立源尺寸一致性 | 同上 |
| `subscores.delivery` | 问题清单、布局出图、provenance、summary 精确一致 | 同上 |

### 识图证据 / 置信度 / 复核项指标（DV-P0-3）

以下指标为**可选指标**：任何 case 未在 `thresholds` 中声明对应阈值时，只输出指标值，
不改变既有分数与通过判定（旧 case 继续按原阈值通过）。

| 指标 | 含义 | 可选阈值（`case.json.thresholds`） |
|---|---|---|
| `provenance_coverage` | `rooms`/`doors`/`windows`/`grids` 语义对象中带非空 `handle` 或非空 `source_handles[]` 的比例 | `min_provenance_coverage`（或直接写 `provenance_coverage`） |
| `confidence_coverage` | 语义对象中带合法数值 `confidence`（0~1）的比例 | `min_confidence_coverage`（或 `confidence_coverage`） |
| `confidence_mean` | 语义对象 `confidence` 均值；无对象时为 1.0，有对象但无置信度时为 0.0 | `min_confidence_mean`（或 `confidence_mean`） |
| `confidence_low_count` | 语义对象中 `confidence < low_confidence_threshold` 的数量（默认阈值 `0.7`，可用 `low_confidence_threshold` 覆盖） | `low_confidence_max`（超过即扣分） |
| `confidence_stats` | 置信度统计明细：`mean` / `low_count` / `low_threshold` / `coverage` / `total` / `with_confidence` | 仅展示，不直接作阈值 |
| `review_items_recall/precision/f1` | 顶层 `review_items[]` 按 `kind + handle`（缺 `handle` 时退取首个 `source_handles[]`）多重集合匹配；漏报复核项扣 recall，多余/错报复核项扣 precision | `review_items_recall` / `review_items_precision`（0~1） |

- 语义对象无 `handle` 且无 `source_handles` 时 `provenance_coverage` 下降；缺 `confidence`
  时 `confidence_coverage` / `confidence_mean` 下降，低置信对象增加 `confidence_low_count`。
- `--self-test` 会加载 `docs/bench/drawings/fixtures/*/fixture.json` 回归夹具，断言正例通过、
  反例（缺证据、缺置信度、低置信、漏复核项、多报复核项）扣分，并验证旧 case 去掉
  `confidence`/`review_items` 后仍通过。夹具不登记进 `manifest.json`，不改变 20 个基线 case。

## 基线报告与未验证范围

- 基线得分报告：`docs/bench/drawings/baseline-report.json`（全部 23 个 case（含 2 个图库 case、3 个负向边界 case）/ 6 套完整施工图通过，
  五个分项均为 1.0）。
- 未验证范围（也写入报告 `unverified_scope`）：基准为离线合成/脱敏期望事实，未在真机 CAD 中执行
  成套施工图生成、布局出图与 PDF 打印回读；独立源尺寸尚未接入外部项目任务书自动抽取；
  评测仅作机器自检，不替代专业工程师审查。

> 结论均需在真实 CAD 中回读（MCP `eval_lisp_with_result`），并标注“自检，不替代专业审查”。


## 从 atlisp-dwg-kb 采样（私有样本集）

`atlisp-dwg-kb` 的提取 JSON（ezdxf-vector 精确数据轨）已经包含真实 DWG 的图层、块、文字/段落、
图签、尺寸标注、实体统计、图形范围、填充、互引和连通关系；知识图谱 `graph/knowledge.json`
还提供专业（discipline）/图纸类型和跨图关系。可以从这些结果生成**本机私有样本集**，
统一映射为 `atlisp.drawing-facts.v1`，直接用于识图事实基线与绘图重建样本。

> 重要：源 DWG、图纸文字、图签、项目名/客户名等可能含隐私。采样输出目录默认放在
> `/var/lib/atlisp-dwg-kb/bench-samples` 等本机路径，**不要提交到 packages 仓库**；
> 公开仓库只提交本脚本、说明和脱敏后的汇总统计。

### 1. 生成私有样本集

```bash
cd packages
python3 scripts/import_kb_samples.py \
  --graph /var/lib/atlisp-dwg-kb/graph/knowledge.json \
  --extract-dir /var/lib/atlisp-dwg-kb/dwg-extract \
  --extract-dir /var/lib/atlisp-dwg-kb/design-history/dwg-extract \
  --out-dir /var/lib/atlisp-dwg-kb/bench-samples \
  --max-samples 60 --per-discipline 8 --max-per-project 3

# 可选：为前 N 张生成 PNG 视觉参考（调用 atlisp-dwg-kb render，较慢）
python3 scripts/import_kb_samples.py ... --clean --render --render-limit 20
```

采样策略：

- 按专业/类型分层（arch/struct/elec/hvac/plumb/mech/process/detail/general），默认每专业 8 张
- 优先有图签、尺寸标注、文字、块、互引/连通关系的图纸；过滤过大 JSON/过少实体
- 同一源目录最多 3 张、同一图纸名（忽略 `_t3` / `(1)` 等版本后缀）最多 1 张，避免版本重复
- 默认排除 `standard/blocks`、PKPM 模型、通用图集、图框/模板、设计总说明等非整图样本
- 默认跳过 `risk=high` 代理对象图；需要失败样本时加 `--include-high-risk`

输出结构：

```text
<out-dir>/
  manifest.json                 # 统计 + cases 清单（含源路径，本地私有）
  cases/<case-id>/
    case.json                   # 源 DWG/extract 引用、阈值、标签、任务类型
    expected.facts.json         # KB 提取映射的 atlisp.drawing-facts.v1 期望事实
  renders/*.png                 # --render 时的视觉参考（可选）
```

### 2. 评测私有样本

```bash
python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples --validate-only
python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples --self-test
python3 scripts/eval_drawings.py --bench-dir /var/lib/atlisp-dwg-kb/bench-samples \
  --pred-dir /tmp/facts-out --report /tmp/kb-bench-report.json
```

- 识图闭环：在本机 CAD 中打开 `case.json.source_file`（或其本地副本），调用
  `mcp-server` 的 `drawing_extract_facts` 输出预测 facts，按 `<case-id>.json` 放入 `pred-dir` 评测。
  重点看 `layers/texts/dimensions/titleblock` recall/precision 与 `summary_mismatches`；
  KB 派生样本初始 `summary_exact=false`，先用基线报告定位差异再收紧阈值。
- 绘图闭环：从样本提取专业/图层/图签/尺寸/文字约束 + `source_file` 或 `renders/*.png` 作为参考，
  生成 `atlisp.design-spec.v1` 执行绘图，再重新 `drawing_extract_facts` 与本样本
  `expected.facts.json` 做 facts 对比/`drawing_diff`/规则检查。
- 语义对象（rooms/doors/windows/tables）和实体级几何在 KB 提取 JSON 中不完整，
  这些维度需通过源 DWG + `drawing_extract_facts`/at-bim 继续补齐；不要把 KB 派生事实当作人工审查结论。
