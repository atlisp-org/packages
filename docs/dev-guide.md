# @lisp 应用包开发指南（C5）

## 快速流程
1. 先读根 `AGENTS.md` / `packages/AGENTS.md` 与对应包 `PLAN.md`、`README.md`；
2. 新包目录 = `:NAME`；包含 `pkg.lsp`、源码、`README.md`、`PLAN.md`、可选 `menus.lsp`；
3. 每个高价值能力提供无交互 `ai-*` 入口（参数化、返回 alist/路径/nil、无模态、不调用
   `getpoint/getstring/entsel`）；失败 `princ` 原因；
4. 写代码规避方言限制：无 `let`、不绑定 `t/nil/type`（含形参）、`and/or` 只返回 T/nil、
   字符串键 alist、`vl-some` 不取元素、不用 `wcmatch` 依赖跨 CAD、UTF-8 输出；
5. 测试：`atlisp-lint --file` 0 error；`./validate-all.sh <pkg> --no-audit`；
   CAD 真机 MCP `eval_lisp_with_result` 记录真实返回；清理图元/临时文件；
6. 提交前跑 `python3 scripts/check_package_meta.py <pkg>` 与 `python3 scripts/validate_schemas.py`。

## 模板
- `docs/package-template/pkg.lsp`、`README.md`、`PLAN.md` 可直接复制改包名。
- 新 AI 入口需同步：函数 docstring 示例、README AI 调用表、PLAN 状态、测试夹具。

## 常见坑（FAQ）
- **CAD 同路径 .lsp 缓存**：改完源码重新 `load` 同路径可能仍是旧内容；远程测试复制新文件名或重启/重载。
- **SMB 新文件延迟**：Windows 共享目录新写入文件可能几十秒不可见；等待或让 CAD 自写文件。
- **`@:set-config` 不能保存 nil**：配置缺省用默认值/空串；不要试图清空为 nil。
- **`open` 编码**：优先 `(vl-catch-all-apply 'open (list path "w" "utf8"))`，失败回退默认；
  读 CSV/JSON 同理。
- **测试不要调用交互命令**：`entsel/getstring/getpoint` 会让 MCP 调用挂起；用 `entmakex`/选择集构造夹具。
- **子模块**：`at-pm`/`dev-tools` 在子模块提交后再在 `packages` 升级指针。
