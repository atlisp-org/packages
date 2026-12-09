# at-hvac 功能扩展计划

> 暖通空调绘图：风机盘管/设备统计、地暖盘管、管道标注。依赖 base；资源为包内 DWG。

## 1. 现状
- 主要文件：`at-hvac.lsp`（菜单/交互）、`ai.lsp`（AI 入口）、`equip.lsp`（设备）、`floor-heating.lsp`（地暖）、`dim-pipe.lsp`（管道标注）。
- 已有 AI 入口：`@hvac:ai-fengji-stat`、`@hvac:ai-fengji-list`、`@hvac:ai-fengji-info`、`@hvac:ai-equip-balance`、`@hvac:ai-equip-bom`。
- 资源：风机盘管/新风机组/通风器等 DWG 按需下载。

## 2. 已知问题
- **P0** `dim-pipe.lsp` 无统一 `*error*`/UNDO 回滚；标注失败可能留下半成品。
- **P0** 设备统计依赖块属性标签，标签缺失时只 `princ`，没有汇总 skipped。
- **P1** 地暖盘管参数（间距/管径）部分硬编码，未走配置。
- **P1** `at-hvac.lsp` 与 `readme-hvac.dwg` 的版本/说明未同步。
- **P2** 设备表只输出到命令行，未接 at-stat 表格/Excel。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| P0 | 管道标注写图安全（先算后写 + UNDO + `*error*`） | `dim-pipe.lsp` |
| P1 | 设备 BOM 出 CAD 表格/CSV | `ai.lsp` + at-stat |
| P1 | 地暖盘管间距/管径配置化 | `floor-heating.lsp` |
| P2 | 风管/水管水力计算接口 | 新文件 |

## 4. 验证
- `atlisp-lint` 0 error；CAD 内跑 `@hvac:ai-fengji-stat`/`ai-equip-bom`；ESC/错误后系统变量与图元可回滚。
