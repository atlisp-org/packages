# 工作流：图纸治理审查（AI 审图硬证据）

1. 输入：当前图纸（可传选择集）；可选规则 profile（arch/struct/mep/elec/plumb）或自定义规则文件。
2. 工具序列（`eval_lisp_with_result`）：
```lisp
(at-validate:ai-governance-check '((\"profile\" . \"arch\") (\"include-proxy\" . T) (\"include-quality\" . T)))
(at-validate:ai-governance-json '((\"profile\" . \"arch\") (\"include-proxy\" . T) (\"include-quality\" . T)))
```
3. 期望输出：`atlisp.governance.v1`：`summary.total/score/by_rule/by_code`、`violations`、
   `proxy`/`quality`/`skipped`。
4. 失败处理：空图/未加载包会返回 nil 或 `skipped` 说明；不调用交互命令；
   规则值为示例/待专业校核，报告标注「自检，不替代专业审查」。
