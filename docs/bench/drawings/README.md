# AI 识图/绘图基准集（docs/bench/drawings）

阶段 0 骨架：用固定 case + 期望事实评测 AI 识图/绘图能力，避免“演示能用、专业不行”。

## 目录

```
docs/bench/drawings/
  manifest.json                  # case 清单
  cases/<case-id>/
    case.json                    # 输入引用/阈值/任务说明
    expected.facts.json          # 期望识图事实（atlisp.drawing-facts.v1）
    design-spec.json             # 可选：绘图中间规格（atlisp.design-spec.v1）
    input.dwg                    # 本地私有样本，不入库（case.json 说明引用）
```

- 真实图纸（客户/DWG 样本）**不入库**；只提交脱敏后的期望事实与说明。
- 新增 case：复制 `cases/case-001-sample/`，改 `case.json`、`expected.facts.json`（可选 `design-spec.json`），并登记到 `manifest.json`。
- 契约：`docs/schemas/atlisp.drawing-facts.v1.schema.json`、`docs/schemas/atlisp.design-spec.v1.schema.json`。

## 评测

```bash
cd packages
python3 scripts/validate_schemas.py                     # schema + examples
python3 scripts/eval_drawings.py --validate-only        # 校验全部 case 契约
python3 scripts/eval_drawings.py --self-test            # 期望事实自比对（脚本自检）
python3 scripts/eval_drawings.py --case case-001-sample --pred /tmp/facts.json
python3 scripts/eval_drawings.py --pred-dir /tmp/facts-out --report /tmp/report.json
```

`--pred-dir` 约定：每个 case 的预测结果命名 `<case-id>.json` 或 `<case-id>.facts.json`。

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
