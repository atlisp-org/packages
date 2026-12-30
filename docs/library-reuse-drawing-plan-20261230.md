# 图库优先复用与识图/绘图能力提升计划（2026-12-30）

> 目标：把 @图库已有成果（在线图库 24,699 个专业符号 / 15 个专业、本地多根图库、元数据与三源搜索、
> 标准节点库、图框/图例/标准件明细表、图块合规审查与复用报告）接入识图、绘图规划、Spec 执行与验收，
> 能复用图库时**优先复用**，缺符号才降级自绘并记录原因和来源，不重复造已有成果。

## 已有可复用成果（调研基线）

| 成果 | 位置 / 入口 | 用途 |
|---|---|---|
| 在线图库 24,699 符号 | `library:search` / `at-library:insert-by-name` / MCP `library_search`、`library_insert`、`library_info`、`library_categories` | 门/窗/家具/洁具/设备/灯具/阀门/图框/图例/标准件 |
| 本地图库与元数据 | `at-library:ai-search-all`、`ai-local-search-filter`、`ai-insert-with-attrs`、`ai-local-scan-diff`、`ai-library-audit-export` | 企业私有符号、规格适配、增量/健康报告 |
| 标准节点与合规 | `std-details *std-catalog*`、`at-library:ai-audit-drawing`、`at-library:ai-recommend-block`、`at-library:ai-reuse-report`、MCP `library_audit` | 标准节点候选、未入库块推荐、复用率 |
| 图框/图例/明细表 | `at-library:frame`、`at-library:legend`、`at-library:bom`、`at-pm` 图框/目录 | 图框模板、图例、标准件明细表 |
| 采集入库 | `at-library:ai-collect-symbol`、`ai-export-symbol`、`ai-collect-meta` | 新图块沉淀与元数据维护 |

## 可执行计划项

| ID | 目标 | 主要改动 / 位置 | 验收 | 主仓 |
|---|---|---|---|---|
| LB-P0-1 | 图库优先路由与统一能力清单 | `at-library/`：在既有 `library:search`/`ai-search-all`/`ai-insert-with-attrs`/`reuse`/`audit` 上增加无交互图库解析入口（按元素类型+规格/尺寸/专业返回排序候选与插入建议，包含 source/id/name/units/bbox/推荐函数/降级原因），并输出可版本化能力清单；不重复实现检索/插入逻辑 | 门/窗/家具/洁具/设备/灯具/阀门/图框/图例等类别可由统一入口返回候选与来源；在线不可用时离线降级；补测试/lint 0 error；packages 校验通过 | packages |
| LB-P0-2 | design_spec_apply 接通图库已有块 | `mcp-server/src/handlers/drawing-ai-handlers.js`、`drawing-ai-tools.js`：识别 `elements[].ref` / `library_ref` / `type=library`，dry-run 输出 `library_insert` 计划（id/point/align/scale/来源），execute 复用现有 `library_insert` 或 CAD 端 `at-library:ai-insert-with-attrs`；未知 id/缺库时结构化降级 | dry-run 输出图库块参数与来源；execute 单测（mock CAD/MCP）成功插入、缺失/未知/失败返回结构化错误；原有基础图元执行不回归；相关 vitest 与 eslint 通过 | mcp-server |
| LB-P0-3 | cad-designer/verify 图库优先策略 | `agent/src/`：绘图规划对门窗/家具/洁具/设备/灯具/阀门/图框/图例优先输出 `library_ref`/`ref`，记录 id/来源/版本/规格；图库未命中时明确记录 `fallback_reason` 才允许基础图元替代；verify 核对输出块名/来源与 `library_audit`/facts blocks 一致 | Spec 中优先包含图库引用与 fallback 原因；verify 可检出非图库替代/未知块；相关 vitest、eslint、prettier 通过 | agent |
| LB-P1-1 | 图库样本与复用反馈接入识图/绘图基准 | `at-library/`、`scripts/`、`docs/bench/drawings/`：复用 `ai-audit-drawing`、`ai-recommend-block`、`ai-reuse-report`、`ai-search-all` 产出图库符号/标准节点样本清单与统计，生成图库块识别/未入库块建议的基准 case 与绘图复用案例；失败/未知块样本可沉淀；私有图块不入库 | 可重复生成图库样本/基准清单；新增 case 通过 `validate_schemas.py`、`eval_drawings.py --validate-only` 与 `--self-test`；已有基准不回归；packages 校验通过 | packages |
| LB-P1-2 | 图框/图例/明细表复用图库现有模板 | `at-pm/`、`at-arch/`、`at-library/`：把 `at-library:frame`、`legend`、`bom`、标准节点库/图框库接入 AI 绘图组合入口，优先引用已有图框/图例/标准节点，不在业务包硬编码块名；返回模板来源/版本，缺失时显式降级 | AI 图框/图例/明细表入口输出模板来源与版本并调用既有图库函数；覆盖自定义块名、缺失模板、重复块定义边界；atlisp-lint 0 error 与 packages 校验通过 | packages |

## 约束

- 私有本地图库/客户图纸样本不得提交到公开仓库；只提交脚本、脱敏统计与合成用例。
- 图库符号必须保留来源/版本/规格信息，优先在线官方图库与标准节点；不能把不适用行业的模板静默套用。
- 所有图库相关失败需结构化降级并记录原因，不静默自由生成替代符号。
