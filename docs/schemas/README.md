# @lisp 数据契约 Schema（docs/schemas）

所有跨包/跨系统 JSON 契约采用 `atlisp.<domain>.v1`；**向后兼容只增不改**，破坏性变更升 v2。
机器可读 schema 位于本目录 `*.schema.json`，示例位于 `examples/`。

| Schema | 产出包/入口 | 说明 |
|---|---|---|
| `atlisp.digital.v1` | `at-digital:ai-extract/ai-export-rich` | 图纸深度抽取（图层/块/Xref/图签/标注/文字/质量/图元） |
| `atlisp.governance.v1` | `at-validate:ai-governance-check/json` | 图纸治理统一报告（可含 proxy/quality/skipped） |
| `atlisp.proxy-risk.v1` | `at-proxy:ai-risk-json` | 代理图元/自定义对象解析风险诊断 |
| `atlisp.prefab.v1` | `prefabricated-building:ai-prefab-export` | 装配式构件 BOM/状态 |
| `atlisp.bim-clash.v1` | `at-bim:ai-clash-export` | BIM 碰撞报告 |
| `atlisp.handover.v1` | `at-digital:ai-handover-build` | 数字交付包 manifest（artifacts/reports/bom/skipped/security） |
| `atlisp.bms.v1` | `at-bms:ai-export` | 智能建筑点位/台账/场景/能耗点位 |
| `atlisp.bms-validation.v1` | `at-bms:ai-validation` | 点位质量校验 |
| `atlisp.site.v1` | `at-site:ai-site-export` | 施工场地要素/工程量 |
| `atlisp.bim-diff.v1` | `at-bim:ai-model-diff-json/export` | 模型版本差异 |
| `atlisp.drawing-meta.v1` | `@pm:ai-meta-json` | 图签元数据与修订审计 |
| `atlisp.library-reuse.v1` | `at-library:ai-reuse-report` | 图块复用报告 |
| `atlisp.library-scan-diff.v1` | `at-library:ai-local-scan-diff` | 本地图库增量扫描 |
| `atlisp.library-audit.v1` | `at-library:ai-library-audit-export` | 图库健康报告 |
| `atlisp.library-samples.v1` | `at-library:ai-library-samples-export` / `scripts/gen_library_bench.py` | 图库符号/标准节点/未入库块样本清单与统计（脱敏后接入识图/绘图基准） |
| `atlisp.table-model.v1` | `at-arch:table-model-build/sync` | 施工图表格单一模型（门窗/面积/材料/设备/负荷/配筋/目录/说明/图例）：模型→ACAD_TABLE→回读对齐，禁止静默截断 |
| `atlisp.drawing-facts.v1` | （新增）识图事实统一契约：实体/图层/图签/文字/表格/尺寸/房间门窗轴网/带证据问题 | AI 识图/审查基准与下游消费（见 `docs/ai-drawing-vision-plan.md`、`docs/bench/drawings/`） |
| `atlisp.design-spec.v1` | （新增）专业绘图中间规格：意图/图幅/图层/构件/约束/检查 | Spec → at-* 包执行 → 验证闭环 |
| `atlisp.design-spec.v2` | `atlisp.design-spec.v1` 的施工图升级版 | 唯一 `project_model` + Sheet Set（`sheets/views/titleblock/tables/annotations/relations/references/revision/changes`），覆盖封面/目录/平面/立面/剖面/表格/详图 |
| `atlisp.sheet-graph.v1` | 施工图回读事实图 | Sheet/View/Table/Annotation/Relation/Reference/Revision 及实体 handle、图框、图签绑定；由 manifest 验证内容哈希 |
| `atlisp.project-manifest.v1` | 施工图交付 Manifest | 绑定 `model_hash`、每张图 `content_hash`/`titleblock_hash`、实体 handle 与交付文件 `size`+`sha256`；离线可校验篡改 |
| `atlisp.mucad-fixture.v1` | `scripts/eval_mucad.py` → `docs/bench/mucad/fixtures/*.json` | 慕速对标阶段 0 室内夹具契约：6 类（平面/天花/立面/剖面/水电/排图）输入、期望基线、阈值、失败用例与 P0 能力引用 |
| `atlisp.capability.v1` | `scripts/gen_capability_registry.py` → `docs/capability-registry.json` | 能力注册中心：`meta/packages/entries`，从 pkg.lsp 与 `(defun ns:ai-*)` 抽取并合并 `docs/capability-governance.json` 治理台账（maturity/requires/evidence/limitations/to_verify/verification_layer/registered；`verified` 必须有可追溯 evidence 与 limitations；新增能力先登记后实现） |
| `atlisp.compliance-rule.v1` | `scripts/gen_compliance_rules.py` → `docs/compliance-rules.json` | 合规规则资产：从 at-validate/at-proxy/at-pm/at-bms/at-library 源码抽取规则 ID/违规码/阈值/出处/校核状态（`status`、`needs_mapping`） |
| `atlisp.ai-work-queue.v1` | `scripts/gen_ai_work_queue.py` → `docs/ai-work-queue.json` | AI 工程自举工作队列：registry 缺 doc/returns/example、合规待映射规则、基准覆盖缺口（供 Agent/Worker 消费） |
| `atlisp.site` / `digital` 等 | 同上 | 新增字段只能追加，消费方忽略未知字段 |

## 校验

```bash
python3 scripts/validate_schemas.py                # schema + examples + manifest 哈希/实体/文件篡改校验
python3 scripts/validate_schemas.py --self-test    # 缺失字段定位 + manifest 篡改回归守卫
python3 scripts/validate_schemas.py --manifest docs/schemas/examples/atlisp.project-manifest.v1.json
python3 scripts/test_validate_schemas.py           # 契约与篡改校验 unittest
python3 scripts/eval_drawings.py --validate-only   # 识图/绘图基准 case 契约校验
python3 scripts/eval_drawings.py --self-test       # 基准评测脚本自检
python3 scripts/eval_mucad.py --validate-only     # 慕速 P0 室内夹具/能力登记契约校验
python3 scripts/eval_mucad.py --self-test         # 6 套室内夹具全量自动跑 + 回归守卫
python3 scripts/test_eval_mucad.py                # 室内夹具/planned 能力治理 unittest
python3 scripts/gen_capability_registry.py         # 重新生成能力注册中心（含治理校验）
python3 scripts/gen_capability_registry.py --check # 校验 docs/capability-registry.json 是否过期且治理合规
python3 scripts/gen_capability_registry.py --check --report /tmp/capability-report.json  # 输出验证命令与未验证范围
python3 scripts/test_capability_registry.py        # 能力注册中心/治理/路由 unittest
python3 scripts/capability_router.py --capability at-edit:ai-square --environment real_cad --json  # 按成熟度路由（allow/degrade/reject）
python3 scripts/gen_compliance_rules.py            # 重新生成合规规则资产
python3 scripts/gen_compliance_rules.py --check    # 校验 docs/compliance-rules.json 是否过期
python3 scripts/gen_ai_work_queue.py               # 重新生成 AI 工程自举工作队列
python3 scripts/gen_ai_work_queue.py --check       # 校验 docs/ai-work-queue.json 是否过期
```

> 能力注册中心 / 合规规则资产是**生成物**，改包源码或规则阈值后请重新生成并提交；
> `--check` 会忽略 `meta.generated`/`generated` 时间戳，仅比对内容，过期退出 1。

- 标准库校验器支持本项目 schema 使用的子集：`type`（含数组类型）、`required`、
  `properties`、`items`、`const`、`enum`、`minimum`/`maximum`、`minLength`/`maxLength`、
  `pattern`、`minItems`/`maxItems`/`uniqueItems`、`additionalProperties`，错误信息带
  `$.a.b[0]` 精确路径用于缺失字段定位。
- Manifest 哈希规范：`model_hash = sha256(canonical_json(design-spec.project_model))`，
  `content_hash = sha256(canonical_json(sheet-graph.sheets[i]))`，
  `canonical_json` 为 UTF-8、键排序、无多余空白的 JSON；`files[].sha256` 为文件字节哈希。
  校验器在 `validate_schemas.py` 中对 manifest 样例自动重算并报告篡改路径。
- 消费方建议在接收 JSON 后校验 `schema` 字段并容忍未知字段（向后兼容）。
- `docs/schemas/atlisp.digital.v1.1.md` 记录 digital v1 的演进约定（`schema_minor`）。

## 新增/变更流程
1. 新增契约先在本目录提 schema + 示例，再在包 `README`/`PLAN` 中注明产出函数；
2. 只增字段不改语义；不得删除/改名已有字段；破坏性变更升 v2 并同步所有消费方；
3. 更新 `scripts/validate_schemas.py` 示例并跑通；
4. 跨仓（server/kb/mcp/agent）变更需同步契约测试。
