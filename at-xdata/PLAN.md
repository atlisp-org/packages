# at-xdata 功能扩展计划

> 扩展数据（XData）查看与修改：按应用名列出/新增/删除 XData，带浏览器面板。

## 1. 现状
- AI 入口：`at-xdata:ai-get`、`ai-set`、`ai-remove`、`ai-remove-all`、`ai-appids`。
- 交互：`at-xdata:browser`（逐图元浏览）、`at-xdata:set-filter`（过滤应用名）。

## 2. 已知问题
- **P0**（✅ 2026-12-27 已完成）`ai-set` 支持按 DXF 组码转换类型：1000 字符串、1040 实数、1070 短整数、1071 长整数，转换失败返回 nil 且不改图元。
- **P0** 写入失败只返回 nil，没有原因/回滚。
- **P1** 浏览器不能批量复制/删除多个图元的同一 AppID。
- **P1** 未支持删除后清理空 AppID 表项。
- **P2**（✅ 2026-12-28 已完成）支持导出 XData 为 CSV/JSON：`ai-export-csv` / `ai-export-json`，支持 ename/选择集/ename 列表/nil（全图），可写文件或返回文本供外部核对。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| P0 | ✅ 按 DXF 组码做类型转换（1070/1071/1040/1000）（已实现 `at-xdata:dxf-pair` / `to-int` / `to-real`，支持 `(组码 . 值)` 与 `(组码 值)`） | `ai.lsp` |
| P1 | 批量复制/删除同一 AppID | `at-xdata.lsp` |
| P2 | ✅ XData 导出 CSV/JSON（已实现 `at-xdata:ai-export-csv` / `at-xdata:ai-export-json`，支持字符串返回或写文件） | `export.lsp` |

## 4. 验证
- `atlisp-lint` 0 error；CAD 内对 TEXT/LINE/INSERT 各写读一次；失败路径返回 nil 且不改图元。
