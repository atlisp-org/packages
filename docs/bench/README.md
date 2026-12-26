# 大图性能基准（B2）

- 脚本：`docs/bench/extract-bench.lsp`，入口 `(at-digital:bench-extract n)`。
- 用法：在测试 CAD 中加载 `at-digital` 后运行 `(at-digital:bench-extract 10000)`；
  脚本生成 `n` 个 LINE/TEXT 图元（测试后自动删除），分别计时 `ai-extract` 的
  `detail 0` 与 `detail 1`。
- 目标（参考）：10k 图元 `detail 0` ≤ 5s、`detail 1` ≤ 10s（按测试机/CAD 实测回填）。
- 已做优化方向：`detail 0` 跳过图元明细；按需 `quality`；`text_stats`/`dimension_stats`
  单次遍历；`privacy` 仅在启用脱敏选项时执行。若目标未达，记录瓶颈（重复 entget、
  JSON 编码、选择集过滤等）再迭代；不改变 v1 字段语义。
