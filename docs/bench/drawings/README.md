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
| `issues_recall/precision/f1` | 问题清单按 `rule_id` 多重集合匹配（多报计入 precision 扣分） | 如 recall ≥0.9、precision ≥0.8 |

> 结论均需在真实 CAD 中回读（MCP `eval_lisp_with_result`），并标注“自检，不替代专业审查”。
