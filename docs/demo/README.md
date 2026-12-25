# 好逐易官网演示脚本（docs/demo）

前置：@lisp 环境 + 对应应用包（`at-digital`、`at-validate`、`at-proxy`、`at-library`、
`prefabricated-building`、`at-pm`、`at-bms`、`at-site`、`at-bim`）。
脚本内所有函数无交互；参数 `path` 为输出目录/文件路径，建议使用临时目录。

| 脚本 | 入口 | 官网映射 | 主要输出 |
|---|---|---|---|
| `haozhuyi-case01-prefab.lsp` | `(haozhuyi-demo:case01 out-dir)` | 装配式 BOM/状态 → 交付 | `out-dir/manifest.json` |
| `haozhuyi-case02-plm-handover.lsp` | `(haozhuyi-demo:case02 out-dir)` | PLM/图签版本/交付 | 审计 JSON、`manifest.json` |
| `haozhuyi-case03-ai-review.lsp` | `(haozhuyi-demo:case03 out-dir)` | AI 审图/图纸治理 | 治理/风险 JSON |
| `haozhuyi-case04-bms.lsp` | `(haozhuyi-demo:case04 path)` | 智能建筑点位/场景 | `bms.json` |
| `haozhuyi-case05-site.lsp` | `(haozhuyi-demo:case05 path)` | 施工场地布置 | `site.json` |

## 清理
脚本只读取当前图纸（case05 会创建演示图元，见脚本注释的清理片段）。
演示结束可在 CAD 中执行 `(if (setq s (ssget "_X" '((8 . "SITE-*")))) ...)` 清理本包图元。
输出文件请自行删除，勿提交到仓库。

> 所有数据/规则为示例或自检结果，不替代专业审查、规范校核或生产决策。
