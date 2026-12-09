# packages tests

本目录用于跨包 smoke 测试；普通包内测试仍放在 `<pkg>/test.lsp`。

## 运行方式

1. 在 CAD 中安装/加载 `base` 与待测包。
2. `(load "packages/tests/smoke-ai.lsp")`
3. `(@tests:run-smoke)` 返回 `((名称 结果) ...)`，`结果` 为 `OK` / `NIL` / `ERR:...`。

smoke 测试只做“入口可调用 + 返回非 nil/数量正确”的粗检，精确几何回归应放到包内 `test.lsp`。

## CI

- `scripts/audit_packages.py`：清单、活跃重复定义、命名空间、编码、元数据。
- `scripts/gen_catalog.py`：目录/PLAN 状态生成，CI 校验无 diff。
- `atlisp-lint --project`：跨文件重复定义等（duplicate_defun = error）。
- 跨 CAD 矩阵见 `docs/cad-matrix.md`。
