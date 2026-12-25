# 2027-Q4 核心包 stable/1.0 发布矩阵（D1 计划）

> 状态为计划/门禁记录；实际发布日期以 CAD 实测 + lint + 用户确认为准。
> 1.0 承诺：公开接口/schema 向后兼容，破坏性变更升 2.0；示例/规则标注自检性质。

| 包 | 当前版本 | 目标 | 依赖 | 双 CAD 冒烟 | 门禁状态 | 目标日期 |
|---|---|---|---|---|---|---|
| at-digital | 0.4.0 | 1.0 | base | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-10 |
| at-validate | 0.5.0 | 1.0 | base、可选 at-proxy/at-digital | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-10 |
| at-proxy | 0.2.0 | 1.0 | base | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-10 |
| at-bim | 0.8.0 | 1.0 | base | AutoCAD + ZWCAD | 待 IFC/stable 评估 | 2027-11 |
| prefabricated-building | 0.2.0 | 1.0 | base | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-11 |
| at-bms | 0.1.0 | 1.0 | base | AutoCAD + ZWCAD | 新包，待 Q2 深化 | 2027-11 |
| at-site | 0.1.0 | 1.0 | base | AutoCAD + ZWCAD | 最小切片，待 Q2/Q3 | 2027-12 |
| at-library | 0.2.0 | 1.0 | base、library | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-11 |
| std-details | 0.2.0 | 1.0 | base | AutoCAD + ZWCAD | 待双 CAD/stable 评估 | 2027-11 |
| at-pm | 1.5.35 | 子模块 | base、block | AutoCAD + ZWCAD | 子模块流程 | 2027-12 |

## stable 门禁清单
- [ ] `atlisp-lint` 0 error；`validate-all.sh <pkg> --no-audit` PASSED
- [ ] `python3 scripts/check_package_meta.py <pkg>` 0 error（AI 文档 warn 清零）
- [ ] `python3 scripts/validate_schemas.py` 通过
- [ ] CAD 实测记录（正常 + 边界 + 清理）；双 CAD 冒烟
- [ ] README（功能/配置/限制/合规）、PLAN（已知问题）、变更日志/迁移说明
- [ ] 版本号/`:FILES`/文档一致；发布流程按 `docs/release-process.md`

## 迁移说明（0.x → 1.0）
- v1 schema 字段只增不改；旧 JSON 可继续解析（消费方忽略新增字段）。
- `at-digital` 0.3→0.4 新增隐私选项默认不启用，输出结构兼容；manifest 新增 `security` 字段。
- `at-bim` 0.7→0.8 新增 `ai-model-diff*` 与 `model-diff.lsp`；旧接口不变。
- `at-validate` 0.4→0.5 新增 `profile` 选项与 `profiles.lsp`；旧默认规则不变。
