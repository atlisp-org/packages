# @lisp 包发布流程与 stable 门禁

## 1. 元数据与版本
- `pkg.lsp` 必需：`:NAME`（=目录名）、`:VERSION`（`x.y.z`）、`:FULL-NAME`、`:CATEGORY`、
  `:DESCRIPTION`、`:FILES`（无扩展名=lsp 源码，带扩展名=资源；`rules-profiles` 等资源须列出）。
- 版本语义：新增向后兼容能力升 minor；修复升 patch；破坏性接口/schema 升级 major。
- 子模块（`at-pm`、`dev-tools`）：改动在子模块内提交并打 tag，再在 `packages` 更新指针。

## 2. 门禁（stable 发布前）
```bash
# 1) 静态 lint
node ../atlisp-lint/bin/atlisp-lint --file <pkg>/<file>.lsp
./validate-all.sh <pkg> --no-audit
# 2) 包元数据 / AI 文档
python3 scripts/check_package_meta.py <pkg>
# 3) schema 校验
python3 scripts/validate_schemas.py
# 4) CAD 实测（MCP eval_lisp_with_result）：新功能至少 1 条真实返回记录 + 异常路径；清理图元/文件
```
- 双 CAD：核心包（at-digital/at-validate/at-proxy/at-bim/at-bms/at-site/prefabricated-building）
  发布前做 AutoCAD + ZWCAD 冒烟；其余按季度矩阵。
- 文档：README 的 AI 调用表、配置、限制/合规声明；PLAN.md 更新已完成/待办/已知问题；
  `PLAN-INDEX.md` 与主计划执行记录回填。
- 安全：无 token 落盘/打印；默认本地处理；分级脱敏字段与 `atlisp.digital.v1` 一致。

## 3. 发布步骤
1. 更新版本与文档，提交并推送 `packages` 仓库（子模块先推子模块）；
2. 用 CAD 内 `dev-tools` 的 `@::compile-package` / `@::publish-package` 发布稳定版；
3. 上传后验证安装/加载/菜单/AI 入口；
4. 在 `docs/release-matrix-*.md` 记录版本、日期、平台、验证人、已知问题；
5. 需要回滚时回退包版本/提交并重新发布，禁止覆盖已发布版本号。
