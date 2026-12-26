# @lisp 应用包快速上手（培训材料 D2）

## 1. 安装与加载
- CAD 命令行 `@I <包名>`（如 `@I at-digital`），或 `(@:package-install "at-digital")`；
- 确认菜单出现；MCP 调用可直接 `eval_lisp_with_result`。
- 检查函数存在：`(if at-digital:ai-extract T nil)`（不要用 `fboundp`，部分 CAD 无）。

## 2. 四条常用链路
1. 图纸治理：`(at-validate:ai-governance-check '((\"profile\" . \"arch\") (\"include-proxy\" . T)))`
2. 交付包：`(at-digital:ai-handover-build '((\"project\" . \"示例\")) \"w:/out/ho\")` →
   `(at-digital:ai-handover-verify \"w:/out/ho\")`
3. 智能建筑：`(at-bms:ai-point-list nil nil)` → `(at-bms:ai-export \"w:/out/bms.json\" nil)`
4. 装配式/BIM：`prefabricated-building:ai-prefab-bom` / `at-bim:ai-progress-*`

## 3. 安全与合规
- 示例数据/规则为自检，不替代专业审查；默认本地处理，不打印/落盘 token；
  对外导出用 `security-level`/`redact-*`（见 at-digital README）。
- 测试 CAD 不要执行交互式命令；异常看 `princ` 原因和返回 nil。

## 4. 开发与发布
见 `docs/dev-guide.md`、`docs/release-process.md`、演示脚本 `docs/demo/`。
