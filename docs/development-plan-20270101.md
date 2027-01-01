# @lisp 2027-01-01 开发计划可执行条目（worker 自动排期版）

> 上位计划：根仓库 `dev-plan-20270101.md`（全项目分析与 90 天计划）。
> 本文件只收录可由 `automation/improve-analyzer.py` 扫描、由 worker 在独立 worktree 执行的**代码类条目**；
> 人工/CAD 现场/商业发布类任务不在此表。状态图例：⬜ 未开始 / ✅ 完成。

| ID | 目标/问题 | 证据/位置 | 验收 | 主仓 |
|---|---|---|---|---|
| DP-P0-1 | at-bim 核心包缺少测试入口，需补充无交互自测与边界回归 | `at-bim/pkg.lsp`、`at-bim/` 现有 AI 入口 | 新增 `at-bim/test.lsp` 覆盖主要无交互入口正常/空输入/非法参数路径；`atlisp-lint` 0 error；`./validate-all.sh at-bim --no-audit` 通过；README/PLAN 记录命令 | packages |
| DP-P0-2 | at-block 核心包缺少测试入口，需补充无交互自测与回归 | `at-block/pkg.lsp`、`at-block/` 现有 AI 入口 | 新增 `at-block/test.lsp` 覆盖常用块编辑/属性/编号无交互入口与失败路径；lint 0 error；validate-all 通过 | packages |
| DP-P0-3 | at-color 核心包缺少测试入口，需补充无交互自测与回归 | `at-color/pkg.lsp`、`at-color/` 现有 AI 入口 | 新增 `at-color/test.lsp` 覆盖颜色转换/随层/真彩与边界输入；lint 0 error；validate-all 通过 | packages |
| DP-P0-4 | at-curve 核心包缺少测试入口，需补充无交互自测与回归 | `at-curve/pkg.lsp`、`at-curve/` 现有 AI 入口 | 新增 `at-curve/test.lsp` 覆盖曲线转换/打断/清理与失败路径；lint 0 error；validate-all 通过 | packages |
| DP-P1-1 | at-digital 核心包缺少测试入口，需补充抽取语义与隐私脱敏自测 | `at-digital/pkg.lsp`、`at-digital/extract.lsp`、`at-digital/privacy.lsp` | 新增 `at-digital/test.lsp` 覆盖抽取语义/旧字段兼容/脱敏与异常输入；lint 0 error；validate-all 通过；不破坏现有 `scripts/test_digital_semantics.py` | packages |
| DP-P1-2 | at-dim 核心包缺少测试入口，需补充标注增强与炸开还原自测 | `at-dim/pkg.lsp`、`at-dim/dim-restore.lsp` | 新增 `at-dim/test.lsp` 覆盖炸开尺寸还原/标注读取/无效输入；lint 0 error；validate-all 通过 | packages |
| DP-P1-3 | at-edit 核心包缺少测试入口，需补充编辑变换与围框裁剪自测 | `at-edit/pkg.lsp`、`at-edit/transform.lsp` | 新增 `at-edit/test.lsp` 覆盖断点裁剪/轨迹/非法围框与空输入；lint 0 error；validate-all 通过 | packages |
| DP-P1-4 | at-validate 核心包需完善既有测试入口与边界用例 | `at-validate/pkg.lsp`、`at-validate/test.lsp` | 扩充 `at-validate/test.lsp` 覆盖语义事实复核/规则 profile/非法参数/旧契约兼容；lint 0 error；validate-all 通过 | packages |
| DP-P1-5 | at-wsad 核心包缺少测试入口，需补充给排水无交互入口自测 | `at-wsad/pkg.lsp`、`at-wsad/` 现有 AI 入口 | 新增 `at-wsad/test.lsp` 覆盖管线/点位/拓扑/空输入失败路径；lint 0 error；validate-all 通过 | packages |
| DP-P1-6 | at-xdata 核心包缺少测试入口，需补充 XData 读写自测 | `at-xdata/pkg.lsp`、`at-xdata/` 现有 AI 入口 | 新增 `at-xdata/test.lsp` 覆盖读写/删除/合并/非法参数；lint 0 error；validate-all 通过 | packages |
| DP-P1-7 | 函数库文档覆盖率偏低，需为缺失文档的公开函数补 docstring | `lib/functions.json` 文档缺口、`lib/src/` | 为至少 30 个缺文档公开函数补充三段式 docstring（说明/返回值/示例）；重新生成 `functions.json` 文档数明显提升；lint 0 error | lib |
| DP-P1-8 | 知识库构建阶段耗时缺少回归基准，需补 profiling 与报告 | `atlisp-dwg-kb/src/atlisp_dwg_kb/build.py`、`graph/build-stats.json` | 增加可重复的阶段耗时基准/测试（不依赖生产数据），校验 `build-stats.json` 字段与原子替换回滚；pytest 通过 | atlisp-dwg-kb |
