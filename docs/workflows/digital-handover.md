# 工作流：数字竣工交付包

1. 输入：图纸 + 输出目录；可选智能建筑/场地/孪生附件。
2. 工具序列：
```lisp
(at-digital:ai-handover-build '((\"project\" . \"示例竣工\") (\"include-bms\" . T) (\"include-site\" . T) (\"include-twin\" . T)) \"w:/out/handover\")
(at-digital:ai-handover-verify \"w:/out/handover\")
```
3. 期望输出：`manifest.json` 含 artifacts（digital/ifc/check/bom/bms/site/twin 按可用性）、
   reports、skipped、summary、security；verify 通过。
4. 失败处理：缺少包加入 skipped 不阻塞；manifest 写入失败需检查目录/权限；
   默认 `include-ifc` 仅在模型有构件时导出，否则 skipped。
