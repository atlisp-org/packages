# 好逐易官网三案例演示（W3.3）

> 对齐官网三条主线：装配式数据协同、PLM/图纸版本与数字交付、AI 审图与图纸治理。
> 所有脚本只用包函数、不调用 `entsel/getpoint/getstring`，适合 MCP/Agent 或批量演示。
> 脚本位于 `docs/demo/`；运行前由 @lisp 安装/加载对应包；演示数据为合成/示例。

## 案例 01：装配式构件 BOM/状态 → 数字交付包

- 官网对应：智能建造 / 装配式数据协同、数字化竣工交付。
- 脚本：`docs/demo/haozhuyi-case01-prefab.lsp`（入口 `(haozhuyi-demo:case01 path)`）。
- 流程：`prefabricated-building:ai-prefab-bom` → `ai-prefab-status-set` →
  `ai-prefab-export` → `at-digital:ai-handover-build` → `ai-handover-verify`。
- 预期输出：BOM 行数/重复数/状态数；`manifest.json`；verify OK。
- 输入夹具：图中存在带构件编号/类型的预制构件块或 XData（可用 `prefab-data.lsp` 的示例入口）。
- 限制：BOM/状态为图纸数据提取结果，生产/施工状态需业务确认。

## 案例 02：PLM 流程自动化 / 图纸版本与交付

- 官网对应：CAD/PLM 流程自动化、研发设计。
- 脚本：`docs/demo/haozhuyi-case02-plm-handover.lsp`（入口 `(haozhuyi-demo:case02 path)`）。
- 流程：`@pm:ai-drawing-meta` → `@pm:ai-revision-audit` → `at-digital:ai-export-rich` →
  `ai-handover-build`（含 check）→ `ai-handover-verify`；`at-digital:ai-queue-add` 无效 URL
  入队演示离线队列失败路径。
- 预期输出：图框元数据行、修订审计 JSON、交付包 manifest、队列条目。

## 案例 03：AI 审图 / 图纸治理

- 官网对应：CAD 与 AI / 图纸知识库、AI 审图。
- 脚本：`docs/demo/haozhuyi-case03-ai-review.lsp`（入口 `(haozhuyi-demo:case03 path)`）。
- 流程：`at-validate:ai-governance-check`（`include-proxy`/`include-quality`）→
  `ai-governance-json` → `at-proxy:ai-risk-report` → `at-library:ai-audit-drawing`。
- 预期输出：违规计数/评分/按规则汇总/风险条目/图块审计摘要；JSON 可解析。
- 限制：所有结论为自检硬证据，不替代专业审查与规范校核。

## 扩展案例

- 案例 04 智能建筑：`docs/demo/haozhuyi-case04-bms.lsp`（点位/台账/场景/校验 → bms.json）。
- 案例 05 施工场地：`docs/demo/haozhuyi-case05-site.lsp`（塔吊/道路/围挡/临建 → site.json）。

## 回归记录

| 脚本 | AutoCAD 24.1s | ZWCAD | 记录日期 | 备注 |
|---|---|---|---|---|
| case01 | 待完整包环境补跑 | 待冒烟 | 2026-12-25 | 依赖装配式夹具 |
| case02 | 组件函数已验证 | 待冒烟 | 2026-12-25 | 见 at-pm/at-digital 实测 |
| case03 | 组件函数已验证 | 待冒烟 | 2026-12-25 | 见 at-validate/at-proxy 实测 |
| case04 | `at-bms` 实测通过 | 待冒烟 | 2026-12-25 | 4 点位/2 场景/1 表计 |
| case05 | 待重跑 | 待冒烟 | 2026-12-25 | at-site 核心入口已验证 |
