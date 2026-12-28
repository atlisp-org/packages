# composing — 排版（功能扩展计划）

## 已知问题 / 扩展点

| 优先级 | 事项 | 说明 |
|--------|------|------|
| P0 | 无 | 当前无阻塞问题 |
| P1 | FFD 启发式优化 | ✅ 2026-12-28 已完成：`nest-rects` 在 FFD 面积降序基础上改用 MaxRects 空闲矩形管理（Best Short Side Fit，支持旋转与原朝向优先、多板自动换板），用 `gap` 扩展件矩形保证间距并允许贴板边；同时用序号稳定排序避免同尺寸件被 `vl-sort` 去重。保持 `ai-nest` 返回结构与 `rotate` 语义不变 |
| P1 | 板材利用率统计 | ✅ 2026-12-28 已完成：新增无交互入口 `composing:ai-nest-stats (nest sheet-w sheet-h)`，返回张数、总/已用/剩余面积、利用率（0~1 与百分比）及每板明细 alist；保持 `ai-nest` 既有返回结构不变，交互命令 `unest` 完成时同步打印利用率/剩余面积。详见 README |
| P2 | 交互选择件来源扩展 | `unest` 目前从 TEXT/MTEXT 提取「宽 高 数量」或手输，可扩展为读取图框/闭合多段线外轮廓作为件尺寸 |
| P2 | 余料/切缝线绘制 | ✅ 2026-12-28 已完成：`ai-nest-draw` 在原有板框/件矩形/件号基础上，为每件绘制 4 条切缝线（支持全局 `composing:*nest-kerf*` 设置切缝宽度，按 kerf/2 外偏），并按 MaxRects 空闲矩形计算绘制余料标记（矩形框 +「余料」文字）；保持既有 2 参数调用与返回图元名列表结构不变 |

## 与 iMini 的差异（全能材料排版 mini_unest）

- **算法**：iMini 为 C++ exe，内置 7 种排版算法（含多种启发式与优化策略）；本包为纯 AutoLISP 的 FFD（First-Fit Decreasing）+ MaxRects（Best Short Side Fit）算法。
- **输出**：iMini 输出加工文件/刀路；本包输出每件的摆放坐标 `((版次 (件号 x y 宽 高 旋转) ...) ...)`，供 CAD 内直接绘制或二次处理。
- **入口**：本包额外提供 AI 无交互入口 `composing:ai-nest` / `composing:ai-nest-draw`，供 MCP agent 直接调用。
- **rotate 语义**（2026-10 明确）：`ai-nest` 的 `rotate` 参数为显式布尔——
  `T` 允许件旋转 90°，`nil` 不允许（早期实现 `null → T` 导致「不旋转」
  不可表达，已修复）。
- **依赖**：本包仅依赖 `base`，无外部可执行文件。
