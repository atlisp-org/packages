# AI 识图/绘图基准集（docs/bench/drawings）

阶段 0 骨架 + 阶段 0 完整施工图基准（CD-P0-1）：用固定 case + 期望事实评测 AI 识图/绘图能力，避免“演示能用、专业不行”。

## 目录

```
docs/bench/drawings/
  manifest.json                  # case 清单
  check-matrix.json              # 行业/图种/required_checks 检查矩阵（专业隔离）
  baseline-report.json           # 基线得分报告（--self-test 生成）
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
| `issues_recall/precision/f1` | 问题清单按 `rule_id` 多重集合匹配（多报计入 precision 扣分） | 如 recall ≥0.9、precision ≥0.8 |
| `subscores.sheet` | 图幅齐全、图签字段、图号唯一、布局声明 | 成套 case 按 required_checks 通过率 |
| `subscores.annotation` | 独立源尺寸标注、文字标注、专业关键标注 | 同上 |
| `subscores.table` | 必需表格、行列内容、门窗表/进度表与图面一致 | 同上 |
| `subscores.consistency` | 目录-图签、尺寸文字-测量值、独立源尺寸一致性 | 同上 |
| `subscores.delivery` | 问题清单、布局出图、provenance、summary 精确一致 | 同上 |

## 基线报告与未验证范围

- 基线得分报告：`docs/bench/drawings/baseline-report.json`（全部 18 个 case / 6 套完整施工图通过，
  五个分项均为 1.0）。
- 未验证范围（也写入报告 `unverified_scope`）：基准为离线合成/脱敏期望事实，未在真机 CAD 中执行
  成套施工图生成、布局出图与 PDF 打印回读；独立源尺寸尚未接入外部项目任务书自动抽取；
  评测仅作机器自检，不替代专业工程师审查。

> 结论均需在真实 CAD 中回读（MCP `eval_lisp_with_result`），并标注“自检，不替代专业审查”。
