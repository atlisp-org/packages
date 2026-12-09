# at-lab 功能扩展计划

> 试验性代码集中营：阵列、图纸拆分、文字拆分、表格、Z 值、板件等尝鲜功能。

## 1. 现状
- 文件多而分散：`array.lsp`、`board.lsp`、`split-dwg.lsp`、`split-text.lsp`、`summary-data.lsp`、`z-value.lsp`、`pvp.lsp` 等。
- 部分入口为 `c:` 命令，部分为 `@lab:` 函数；存在 `center-content.lsp~` 备份文件。
- 缺少统一菜单命名空间与 AI 入口。

## 2. 已知问题
- **P0** `center-content.lsp~`、`take-middle-in-table.lsp~` 备份文件残留。
- **P0** 多个文件重复定义/全局变量（`ss4`、`array-circle` 等），跨文件冲突风险。
- **P1** `split-text`/`split-dwg` 无 dry-run 和失败汇总。
- **P1** `z-value.lsp` 未处理块内图元/锁定图层。
- **P2** 无自测；纯几何部分可抽 `test.lsp`。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| P0 | 清理备份/重复定义，统一 `@lab:` 前缀 | 全包 |
| P1 | 拆分/合并加 dry-run + 结果表 | `split-*.lsp` |
| P1 | Z 值处理跳过锁定层/外参块 | `z-value.lsp` |
| P2 | 纯逻辑自测（数组/拆分/表格） | 新增 `test.lsp` |

## 4. 验证
- `atlisp-lint` 0 error；CAD 内每个 `c:` 命令至少冒烟一次；文件类操作先 dry-run。

## 补充（2026-12-08）

- 统计光缆 `@lab:stat-line` 已实现（按标题文字范围统计管道/架空/引上数量），状态提升为完整实现。
