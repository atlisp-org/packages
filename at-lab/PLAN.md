# at-lab 功能扩展计划

> 试验性代码集中营：阵列、图纸拆分、文字拆分、表格、Z 值、板件等尝鲜功能。

## 1. 现状
- 文件多而分散：`array.lsp`、`board.lsp`、`split-dwg.lsp`、`split-text.lsp`、`summary-data.lsp`、`z-value.lsp`、`pvp.lsp` 等。
- 入口统一为 `@lab:` 函数（旧 `at-lab:` / 裸函数保留薄兼容包装）；`center-content.lsp~` 等备份已清理。
- 缺少统一菜单命名空间与 AI 入口。

## 2. 已知问题
- **P0** ✅ 已修（2026-12-27）：`center-content.lsp~`、`take-middle-in-table.lsp~` 备份文件已删除。
- **P0** ✅ 已修（2026-12-27）：删除与 `attxyz2csv.lsp` 重复的 `xyz2txt.lsp`；`c:ss4` 与 `at-select` 冲突改为 `@lab:gen-mileage`；全包函数统一 `@lab:` 前缀（旧 `at-lab:*` / `array-circle` / `split-dwg` 保留薄兼容包装）；补齐局部变量表消除跨文件全局变量泄漏。
- **P1** ✅ 已修（2026-12-28）：`split-text` 增加 `@lab:split-text-run` 非交互预演/解析与结果表（`@lab:split-text-parse-row`/`@lab:split-text-summary`），对话框可勾选 dry-run 不绘图，并汇总失败/字段不一致行；`split-dwg` 增加 `@lab:split-dwg-run` 支持 dry-run（不写文件/不改图）并返回/绘制结果表（成功/失败/跳过及原因），同时移除加载时自动执行并纳入 `:FILES`。
- **P1** `z-value.lsp` 未处理块内图元/锁定图层。
- **P2** ✅ 已修（2026-12-28）：新增 `test.lsp` 纯逻辑自测（`(@lab:test-run)`），覆盖梅花阵列点表（抽出 `@lab:array-circle-points`）、文本拆分/对齐/结果汇总，以及结果表列名与数据补齐（抽出 `@lab:split-text-table-data`）。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| ✅ P0 | 清理备份/重复定义，统一 `@lab:` 前缀（已落地） | 全包 |
| ✅ P1 | 拆分/合并加 dry-run + 结果表（已落地：split-text/split-dwg dry-run + 结果表/失败汇总） | `split-*.lsp` |
| P1 | Z 值处理跳过锁定层/外参块 | `z-value.lsp` |
| ✅ P2 | 纯逻辑自测（数组/拆分/表格）（已落地：`test.lsp`，入口 `(@lab:test-run)`） | 新增 `test.lsp` |

## 4. 验证
- `atlisp-lint` 0 error；CAD 内每个 `c:` 命令至少冒烟一次；文件类操作先 dry-run。

## 补充（2026-12-08）

- 统计光缆 `@lab:stat-line` 已实现（按标题文字范围统计管道/架空/引上数量），状态提升为完整实现。

## 补充（2026-12-27）

- 已落实 P0：备份文件清理、重复定义删除、`@lab:` 前缀统一与全局变量收敛（详见第 2 节）。

## 补充（2026-12-28）

- 已落实 P1：`split-text`/`split-dwg` 增加 dry-run 预演、非交互入口与结果表/失败汇总；包内无独立「合并」命令，本次覆盖 `split-*.lsp` 落点。

## 补充（2026-12-28 P2 自测）

- 新增 `at-lab/test.lsp` 纯逻辑自测，入口 `(@lab:test-run)`，返回 T/nil 并打印通过/失败统计；不绘图、不点选。
- 为便于离线测试抽出两个纯函数：`@lab:array-circle-points`（梅花阵列点表，原 `@lab:array-circle-pts` 改用）与 `@lab:split-text-table-data`（结果表列名与补齐数据，原 `@lab:split-text-run` 改用）。
