# 外部批处理 DWG 导出说明（A6.2 调查结论）

## 现象
`at-digital:ai-export-dir` 对当前 CAD 会话内的图纸可正常批量导出；涉及外部 DWG
（通过 AccoreConsole/外部进程打开）时，如果该进程没有加载 @lisp 内核与目标包，
抽取函数未定义，导出返回失败清单（不会静默成功）。

## 结论
- 外部批处理必须确保目标 CAD 进程启动时加载 `base` 及所需应用包；不能假设
  AccoreConsole 默认带 @lisp（AutoLISP/VLISP 与 @lisp 包路径/配置需显式初始化）。
- 当前推荐路径：
  1. 在已加载 @lisp 的 CAD 会话中调用 `ai-export-dir`（当前图纸/已打开文档）；
  2. 由平台/批处理脚本驱动 CAD 启动并预加载 @lisp 初始化脚本，再调用导出；
  3. 无 CAD 环境时可先导 DWG 为 DXF（外部工具），但需另行评估实体/属性覆盖度。

## 后续（Q2）待办
- 若确定使用 AccoreConsole：验证 `/ld` 加载 @lisp 内核 + 包目录的启动脚本；
  将该启动器纳入 `docs/schemas`/发布文档，并由真实外部 DWG 做一次端到端实测。
- 在未完成前，README/调用方应把外部文件失败视为明确限制，检查返回失败清单。
