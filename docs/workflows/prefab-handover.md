# 工作流：装配式 BOM/状态 → 数字交付

1. 输入：含装配式构件块/XData 的图纸；输出目录 `dir`。
2. 工具序列：
```lisp
(setq bom (prefabricated-building:ai-prefab-bom nil nil))
(prefabricated-building:ai-prefab-status-set (cdr (assoc \"id\" (car (cdr (assoc \"items\" bom))))) \"production\" \"agent\")
(prefabricated-building:ai-prefab-export \"w:/out/prefab.json\")
(at-digital:ai-handover-build '((\"project\" . \"示例\") (\"include-prefab\" . T)) \"w:/out/ho\")
(at-digital:ai-handover-verify \"w:/out/ho\")
```
3. 期望输出：`atlisp.prefab.v1`、`atlisp.handover.v1` manifest、verify 结果 `ok=T`。
4. 失败处理：无构件时 bom=nil → 停止并提示；verify 报 `size-mismatch`/`missing` 时
   重新 build，不要忽略。
