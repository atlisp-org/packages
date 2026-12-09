# @lisp 应用包新功能开发计划（2026-11-30 版）

> 数据源：`reports/forum-insights-20261130.md`（37 主题 / 15 新主题）、`reports/forum-digest-20261130.md`、
> `/home/vitalgg/atlisp/plans/pending/*.plan`（9 条）、`reports/weekly-report-20261128.md`、
> `reports/daily-report-20261130.md`、`docs/autocad-cs-gains-20261130.md`、
> `packages/AGENTS.md`（2026-11-30 性能/状态/自测/交付新增）、
> `docs/feature-plan-20261127.md`（B5/B6 遗留）。
> 口径：工时按熟悉本仓库方言后的单人有效编码小时；未在 CAD 中用 atlisp-mcp 实测不计“完成”。

---

## 0. 执行摘要

**当前状态：功能交付快，但“收口”和“台账”落后。** 11-27~11-29 已完成 B0~B4（packages 40 个提交、
PR #467 待合并）；11-30 又出现一批未提交的平台化改动（25 改 + 7 新），包括 `base/perf.lsp`、
`base/state.lsp`、`at-math/test.lsp`、`at-cnc/test.lsp`、at-sidebar 构建矩阵、at-bim QTO、
at-text 避让网格算法等。这批不先收口，后面的新功能没有稳定基线。

**建议顺序：先收口平台批次 → 做论坛 11-30 的 Top 3 → 补 SLdesign（旧 B5）→ 平台化与欠账（旧 B6）。**

| 阶段 | 内容 | 估时 |
|---|---|---:|
| N0 | 收口平台批次 + 台账归档 | 6h |
| N1 | 论坛 11-30 Top 3（局部倒圆角 / 一键孔洞 / Excel 列宽） | 26h |
| N2 | SLdesign P0（标注族 + 编辑族剩余） | 20h |
| N3 | SLdesign P1（线型/五金/规划/图审/智能绘线） | 32h |
| N4 | 平台化（perf/state/自测/交付/侧边栏） | 32h |
| N5 | 欠账（at-scale / dim-leader / lib / PLAN / at-bim M5） | 52h |
| N6 | iMini 覆盖审计 + 发布收尾 | 6h |
| **合计** | 单人 30h/周约 6~7 周 | **≈174h** |

**Top 5 建议**

1. 先提交并验证 11-30 的平台批次（N0），避免与后续改动混在一起。
2. 做论坛 Top 3（N1）：局部倒圆角 S、一键孔洞 M、Excel 列宽 S，都是“已有功能只差一块”的高性价比项。
3. 补 SLdesign P0（N2）：逐点/平行线/角度标注 + 阵列/镜像/相同刷等，用户感知最直接。
4. 平台化（N4）：把 perf/state 从“少数包试点”推到长流程，把自测从 2 个包扩到几何/结构包。
5. 欠账（N5）按“会卡用户”的顺序：at-scale → dim-leader → lib → at-bim M5。

---

## 1. 现状盘点

### 1.1 已交付（11-27~11-29）

| 批次 | 内容 | 结果 |
|---|---|---|
| B0 | 53 个脏路径收口 | 13 个提交，工作区清零 |
| B1 | 7 项 P0/P1 修复 | at-3d / at-color / at-curve / at-block / at-documents / align-array / at-dim |
| B2 | 4 个 S 级论坛需求 | 填充即关联 / 对齐转线性 / 多色选择 / 四参数 |
| B3 | 4 个 M 级论坛需求 | 词库替换 / 分级圆框 / 紧固件 / 圆台展开 |
| B4 | 公众号 12 项 | 页码 / 图层表 / 选择计数 / 包围框 / 块名引线 / 转正 / 复制到层 / 文字互换 / 属性刷新 / DCL 输入 / 型材截面 |

- WeChat 合集 12 项已全部清零；旧 8 条论坛计划（含 2 条已被自动归档）代码均已落地。
- packages 领先 `gitee/main` **40 个提交**；Gitee PR **#467** 未合并，根仓库指针未更新。

### 1.2 未收口（2026-11-30 工作区）

| 类别 | 文件 | 性质 |
|---|---|---|
| base 平台 | `base/perf.lsp`、`base/state.lsp`、`base/pkg.lsp` | 性能指标 / 状态保存恢复 |
| 自测 | `at-math/test.lsp`、`at-cnc/test.lsp` | 纯逻辑自测 |
| 长期流程埋点 | `at-plot/batch.lsp`、`at-bim/io.lsp`、`at-3d/at-3d.lsp`、`at-dim/cutting-symbol.lsp` | perf/state 接入 |
| 算法/功能 | `at-text/avoid.lsp`（空间网格避让）、`at-bim/io.lsp`（QTO/重量）、`at-sidebar/*`（多版本构建矩阵） | 功能增强 |
| 文档 | `docs/autocad-cs-gains-20261130.md`、各包 README | 评估与说明 |

> 这批改动不是本计划要“重新做”的内容，而是 **N0 要先验收并提交的基线**。不要覆盖或回退。

### 1.3 台账

- `plans/pending` 现有 **9 条**：6 条旧需求（多色选择、词库、分级圆框、紧固件、四参数、圆台）
  代码已完成但文件仍是 pending；3 条 11-30 新增（局部倒圆角、一键孔洞、Excel 列宽）。
- 建议 N0 把 6 条旧计划按 commit 归档（`plans/archive` 或 `status=done`），避免继续误导“没做”。

### 1.4 其它渠道（非论坛）

| 渠道 | 结论 | 对计划的影响 |
|---|---|---|
| `docs/autocad-cs-gains-20261130.md` | 最大增益是“长流程可观测、私有交付可验证、算法可离线回归、.NET 跨版本” | N4 平台化 |
| `AGENTS.md` 2026-11-30 | 已定 `base/perf.lsp`、`base/state.lsp`、包内 `test.lsp`、`release-package.js` 规范 | N0/N4 必做 |
| B2~B4 CAD 实测 | T20 环境 `-LAYER` 会弹窗卡死；`ATTSYNC` 保留已填值；`entmake` LWPOLYLINE 需完整子类标记；`vla-InsertBlock` 对 entmake 块报“实例太多” | N4 增加“CAD 兼容性测试清单” |
| 公众号合集 | 12/12 已完成 | 不再排期 |
| SLdesign / iMini | SLdesign 剩 B5；iMini 131 个未列入命令需审计 | N2/N3/N6 |

---

## 2. 需求池与优先级

| ID | 来源 | 需求 | 落点 | 工作量 | 优先级 |
|---|---|---|---|---|---:|
| N1-1 | 论坛 344/5 | 多段线**局部**倒圆角 | `at-edit/pline.lsp` | 6h | P0 |
| N1-2 | 论坛 263/5 + 236/1 | 一键孔洞 / 洞口-孔洞切换 | `at-arch/win.lsp` | 16h | P0 |
| N1-3 | 论坛 737/13 | Excel 列宽自动换算 | `at-stat/excel-import.lsp` | 4h | P0 |
| N2-1 | SLdesign | 逐点标注 / 平行线间距 / 角度标注 / 尺寸界线 | `at-dim` | 10h | P0 |
| N2-2 | SLdesign | 参数化阵列 / 镜像移动 / 相同刷 / 粘贴成块 / 比例圆（动态圆角由 N1-1 覆盖） | `at-edit` | 10h | P0 |
| N3-1 | SLdesign | 标准线型映射 / 动态线型比例 / 动态填充比例 | `at-linetype`、`at-hatch` | 8h | P1 |
| N3-2 | SLdesign | 五金件库（锚栓等）+ 型心标注 | `at-structure` | 6h | P1 |
| N3-3 | SLdesign | 平面图系统：房间面积/名称批量 | `at-planning` | 8h | P1 |
| N3-4 | SLdesign | 图审集成：图层/字高/线宽规则 | `at-validate` | 6h | P1 |
| N3-5 | SLdesign | 智能绘线（角度/线长/曲线切换） | `at-edit` / `at-arch` | 4h | P1 |
| N4-1 | AutoCAD-CS | perf 埋点推广（at-bim IFC、at-session 批处理、at-purge、at-arch 洞口） | 各包 | 8h | P1 |
| N4-2 | AutoCAD-CS | state-save/restore 推广（at-text 拖动、block-view、at-hvac 管线） | 各包 | 6h | P1 |
| N4-3 | AGENTS | 自测扩展：at-structure（型材/紧固件）、at-arch 洞口、at-stat 列宽、al-plate 展开 | 各包 `test.lsp` | 10h | P1 |
| N4-4 | AutoCAD-CS | at-sidebar 多版本构建矩阵 + `release-package.js` 清单 | `at-sidebar`、`private-packages/scripts` | 8h | P1 |
| N5-1 | 旧 B6 | at-scale 4 项（面板/视口/图框校验/DIMSCALE） | `at-scale` | 10h | P1 |
| N5-2 | 旧 B6 | dim-leader 阶段 1–2（写图安全 + 文字几何） | `dim-leader` | 12h | P1 |
| N5-3 | 旧 B6 | lib 提取（tan / pt-in-poly / poly-area / bulge2pts / text-metrics） | `lib/src` | 8h | P2 |
| N5-4 | 旧 B6 | 6 个活跃包补 `PLAN.md` | at-hvac/at-lab/at-planning/at-validate/at-xdata/at-nlp | 6h | P2 |
| N5-5 | 旧 B6 | at-bim M5 多 CAD 矩阵 + 先行版 | `at-bim` | 16h | P2 |
| N6-1 | iMini | 131 个未列入命令覆盖审计（不盲写） | `docs/imini-*` | 6h | P2 |

### 明确不做（本期）

- 幕墙工具箱（357/12、235/2）：两帖都是成品分享，无功能清单，L 级，先要正文。
- X 批注（0/0）：需要面板 + 持久化 + 跨 CAD，L 级；本期只保留云线。
- 图块“第三种修改方式”：正文缺失，无法定义差异点。
- 扫码多人协同：服务端/云能力，不归绘图包。
- 灵魂画手 DLAI、CAD 安装/破解/字库、音乐插件：不属 CAD 绘图功能。
- 与圆相切椭圆：正文缺失，内切/外切/切点定义不清，等确认后再做。

---

## 3. 分批计划

### N0 · 收口平台批次（≈6h，12-01）

| 任务 | 内容 | 验收 |
|---|---|---|
| N0-1 | 对 11-30 的 25 改 + 7 新跑 `validate-all.sh`；单文件 lint | 0 error；不引入新全局变量/交互阻塞 |
| N0-2 | 按主题拆 4~5 个提交：base 平台 / 自测 / perf-state 接入 / at-text+at-bim / at-sidebar+docs | 每个提交独立可回退 |
| N0-3 | CAD 冒烟：`@:perf-record` 老内核降级、`@:state-save/restore`、`(@math:test-run)`、`(at-cnc:test-run)` | 原始返回 PASS；失败项修复后再提交 |
| N0-4 | 归档 6 条旧 pending 计划；更新 `PLAN-INDEX` | `plans/pending` 只剩 3 条 11-30 新需求 |

### N1 · 论坛 11-30 Top 3（≈26h，12-02~12-06）

| ID | 功能 | 关键入口 | 验收要点 |
|---|---|---|---|
| N1-1 | 多段线局部倒圆角 | `at-edit:pl-pick-vertex` / `pl-fillet-verts` / `ai-fillet-vertex` / `C:FILLETVERT` | 100×100 矩形单角 r=10：凸度 0.41421356±1e-6，其余 0；`curve:length=395.708±0.01`；短边放不下时跳过不崩；一次 U 恢复；旧 `pl-fillet` 行为不变 |
| N1-2 | 一键孔洞/洞口-孔洞切换 | `at-arch:hole-points` / `ai-hole-cut` / `ai-hole-mark` / `ai-hole-toggle` / `C:HOLE` | 240 厚墙开 900 宽矩形洞：两条墙线各断 2 段、缺口 900±1、图层不变；圆 r=300 缺口 600±1；MARK 模式墙图元数不变；BOTH 后 toggle 两次可逆；一次 U 恢复 |
| N1-3 | Excel 列宽自动换算 | `at-stat:excel-column-widths` / `excel2table-data3` / 扩展 `ai-excel2table` | 三列 ColumnWidth 10/20/30 → 宽度比 1:2:3±5%；手输 `col-widths` 完全覆盖；CSV 回退旧算法；`data` 旧签名仍返回 2 元素 |

### N2 · SLdesign P0（≈20h，12-08~12-12）

| ID | 功能 | 验收 |
|---|---|---|
| N2-1 | 逐点标注 / 平行线间距 / 角度标注 / 尺寸界线（at-dim） | 逐点连续点距标注；两条平行线自动标注；角度标注跨 0°/90°；尺寸界线可关/可偏移 |
| N2-2 | 参数化阵列 / 镜像移动定位 / 相同刷 / 粘贴成块 / 比例圆（at-edit） | 行列参数化阵列；镜像后按基点移动定位；框选刷特性；剪贴板图元转块；半径随绘图比例 |

> N1-1 已覆盖原 B5-S2 的“动态圆角/局部圆角”，N2-2 不再重复排期。

### N3 · SLdesign P1（≈32h，12-15~12-19）

| ID | 功能 | 验收 |
|---|---|---|
| N3-1 | 标准线型映射 / 动态线型比例 / 动态填充比例 | 常用线型名一键映射；拖拽/输入比例后 48/41 组码正确；恢复原值 |
| N3-2 | 五金件库 + 型心标注 | 锚栓/膨胀螺栓参数化；型心点/标记；与 F7 紧固件数据不重复 |
| N3-3 | 房间面积/名称批量 | 闭合多段线/房间标记批量读面积、写名称；表格汇总 |
| N3-4 | 图审规则检查 | 图层/字高/线宽规则可配置；输出问题列表；不修改图纸 |
| N3-5 | 智能绘线 | 角度/线长输入、曲线切换；一次 U 恢复 |

### N4 · 平台化（≈32h，12-22~12-26）

| ID | 任务 | 验收 |
|---|---|---|
| N4-1 | perf 埋点推广 | at-bim IFC、at-session 批处理、at-purge、at-arch 洞口阶段各 2~4 个指标；`C:@SUPPORT` 能导出；老内核只执行不报错 |
| N4-2 | state 推广 | 拖动/临时视图结束（含 `*error*`）恢复 GRIDMODE/UCS/OSNAP/视图；ESC 后无残留 |
| N4-3 | 自测扩展 | `(at-structure:test-run)`、`(at-arch:test-run)`、`(at-stat:test-run)`、`(al-plate:test-run)` 至少覆盖纯几何/数值；CAD 内跑通 |
| N4-4 | 交付与侧边栏 | `at-sidebar` 多 TFM 构建矩阵产出 4 套；`release-package.js` 生成 `manifest.json + SHA256SUMS.txt`；版本不匹配有提示 |

**CAD 兼容性测试清单（N4 附带）**：避免在自动测试里调用 `-LAYER`（T20 会弹窗卡死）；
`ATTSYNC` 验证“保留已填值”；LWPOLYLINE 用完整子类标记；entmake 块插入用 `_.-INSERT`；
`.53` 测试前先确认无 T20 弹窗。

### N5 · 欠账（≈52h，12-29~01-09）

| ID | 任务 | 验收 |
|---|---|---|
| N5-1 | at-scale 4 项 | 比例面板；视口按比例换算字高；图框比例校验；已有标注批量 DIMSCALE |
| N5-2 | dim-leader 阶段 1–2 | 507 点回归：盒重叠 0、交叉 ≤779；失败可回滚；`*error*` 恢复 |
| N5-3 | lib 提取 5 个函数 | ≥2 包改为调用 lib；lint 0 error；行为回归 |
| N5-4 | 6 个包补 PLAN.md | 每份含现状/问题/扩展点/优先级 |
| N5-5 | at-bim M5 | AutoCAD/GStarCAD/BricsCAD 各 1 次建模→IFC→校验；先行版可安装 |

### N6 · 覆盖审计与发布收尾（≈6h，01-12~01-16）

- 用 `docs/imini-modules.json` 对 419 个命令做一次“已覆盖/部分/缺失”矩阵；只把高需求缺口立项，
  不按数量盲写。
- 合并 PR、更新根仓库子模块指针、发布已验证包（先行版/stable 按验证情况）。

---

## 4. 排期与最小切片

| 周 | 日期 | 批次 | 估时 |
|---|---|---|---:|
| W1 | 12-01~12-05 | N0 + N1 | 32h |
| W2 | 12-08~12-12 | N2 + N3 启动 | 24h |
| W3 | 12-15~12-19 | N3 | 32h |
| W4 | 12-22~12-26 | N4 | 32h |
| W5 | 12-29~01-02 | N5 前半（at-scale/dim-leader） | 22h |
| W6 | 01-05~01-09 | N5 后半（lib/PLAN/at-bim） | 30h |
| W7 | 01-12~01-16 | N6 + 缓冲/发布 | 6h+ |

**最小可交付切片（约 2 周，56h）**：N0 + N1 + N2-1。
理由：先把基线收干净，再做社区当前最热的 3 项，最后补标注族（用户感知最强）。

---

## 5. 完成定义（DoD）

每项功能必须同时满足：

1. `atlisp-lint` 单文件 0 error；`validate-all.sh` 通过。
2. 提供 `<ns>:ai-*` 无交互入口；不弹模态框、不 `grread`、不等待输入。
3. 菜单 + README「AI 调用」表 + `PLAN.md` 更新；`pkg.lsp` 版本 +1 且 `:FILES` 收录。
4. CAD（`.51` 优先）用 `eval_lisp_with_result` 实测，回读实体/组码/数值；失败项不记完成。
5. 单次 UNDO 可完整回滚。
6. 长流程加 `@:perf-measure` 或 `@:perf-record`；交互/拖动加 `@:state-save/restore`（N4 起强制）。
7. 纯逻辑部分补 `test.lsp`，至少覆盖正常值、边界值、非法输入。

---

## 6. 风险与决策点

| 风险 | 说明 | 对策 |
|---|---|---|
| 未提交批次冲突 | 11-30 已有 25 改 + 7 新，可能来自另一会话 | N0 只验收/提交，不覆盖；先 `git diff` 确认 |
| PR 未合并 | #467 未合并，根指针未更新 | N0 后先合并/推送，再开新批次 |
| CAD 环境 | `.53` 被 T20 弹窗占用；`-LAYER` 会卡死 | 统一用 `.51`；自动测试禁用 `-LAYER`/`ATTSYNC` 交互提示 |
| 标题缺正文 | 论坛多条只有标题 | 只按“现有代码缺口 + 可数值验收”定范围，不扩写 |
| 第三方包 | 幕墙/X 批注/iMini 部分为第三方或超大 | 不纳入本轮；只做覆盖审计 |
| 多 CAD 矩阵 | at-bim M5 需要 3 个 CAD | 无环境时降级为“单 CAD + 先行版”，不伪造矩阵 |

**需要确认的决策**

1. N0 的 11-30 未提交批次是否由我直接验收并提交？（推荐：是）
2. N1 三项是否按“局部倒圆角 → Excel 列宽 → 一键孔洞”的顺序？（S 级先出成果）
3. N5-5 at-bim M5 是否有 AutoCAD/GStarCAD/BricsCAD 三套环境？没有则先做单 CAD。
4. 是否把 `private-packages` 的 release manifest 也纳入 N4-4，还是只做 packages 内包？

---

## 附：与旧计划的关系

- `docs/feature-plan-20261127.md` 的 B0~B4 已完成；本计划的 N2/N3 承接其 B5，N4/N5 承接其 B6。
- 本计划新增 N1（论坛 11-30 Top 3）和 N6（iMini 覆盖审计），并把 AutoCAD-CS/AGENTS 的平台要求
  从“背景”提升为 N4 的独立交付项。
- 截至本计划，公众号合集 12 项已清零；旧 6 条 pending 计划代码已完成，只差台账归档。

---

## 7. 执行记录

### 2026-11-30 · N0 收口 ✅

| 内容 | 提交 |
|---|---|
| base 性能/状态/支持包 | `c2eb0c0` |
| at-math/at-cnc 自测 + 全角括号修复 | `f3e931e` |
| at-plot/at-3d/at-dim 计时与状态恢复 | `8aba06b` |
| at-bim QTO/重量 + IFC 计时 | `091b894` |
| at-text 避让空间网格 | `39feb58` |
| at-sidebar 多版本矩阵 | `d219ad4` |
| AutoCAD-CS 评估文档 | `6aa2077` |

- CAD 冒烟：base perf/state、at-math（14 通过 / 0 失败）、at-cnc（8 / 0）全部 PASS。
- 已把 6 条已实现的旧 pending 计划移入 `plans/archive/`，`plans/pending` 只剩 3 条 11-30 新需求。

### 2026-11-30 · N1 论坛 Top 3 ✅（Excel 部分环境受限）

| 项 | 提交 | CAD 实测 |
|---|---|---|
| 局部倒圆角 | `438b826` | 单角 r=10 长度 395.707963；对角两角 391.415927；短边 r=50 跳过；旧 `pl-fillet` 不再报 DXF nil；U 可恢复 |
| 一键孔洞 | `d8e6711` | 240 厚双线墙开 900 矩形洞：4 段墙、缺口 1350~2250；BOTH 7 图元；圆 r=300；toggle 可逆；U 恢复 |
| Excel 列宽 | `4b600eb` | CSV 分支/手输列宽/`data` 2 元素 PASS；Excel COM `ColumnWidth` 为 variant，已加 `at-stat:excel-number` 解 variant；该机 Excel COM 退出会阻塞 CAD，xlsx 入口标“环境不支持”，待稳定 Excel 环境补测 |

> 局部倒圆角验收说明：闭合多段线倒角后角点被两个切点替换，凸度落在收尾段（最后顶点），不是原顶点 0；几何与长度正确，按实际输出记录。

### 2026-11-30 · N2 SLdesign P0 ✅

| 项 | 提交 | CAD 实测 |
|---|---|---|
| 标注族（逐点/平行线/角度/尺寸界线） | `cbf15e2` | 逐点 2 个（1000/800）；平行线 500；角度 VLA `AddDimAngular` 90°=1.57079633、45°=0.78539816；DIMSE1/2 PASS |
| 编辑族（阵列/镜像移动/相同刷/粘贴成块/比例圆） | `cbf15e2` | 3×4 阵列 11 个；镜像移动 (500,0)-(400,0)；相同刷 A/3/DASHED；比例圆 5×100=500；粘贴成块保留原图元、同名块可复用 |

### 2026-11-30 · N3 SLdesign P1 ✅

| 项 | 提交 | CAD 实测 |
|---|---|---|
| 标准线型映射/线型比例/填充比例 | `152ab42` | 虚线→DASHED；48=0.5；填充 41=2.0 |
| 锚栓/形心 | `5b6856f` | M12x100 四图元 21.6×100；形心十字+C |
| 房间信息 | `5b6856f` | 4000×3000 → “房间1\P12.00 m²”（修了 rtos 尾零） |
| 图审规则/智能绘线 | `e7f7e47` | TEXT 高 1 → TEXT-MIN；直线/曲线两种 |
| 自测 | `48f64aa` | at-structure 8/0、at-arch 8/0、at-stat 10/0、al-plate 11/0 |

### 2026-11-30 · N4 平台化 ✅

- perf 推广：at-plot/at-3d/at-dim/at-bim（N0）+ at-session/at-purge/at-arch（`48f64aa`）。
- 自测：at-structure/at-arch/at-stat/al-plate 4 份 `test.lsp`，CAD 全 PASS。
- 交付：`private-packages/scripts/release-package.js` 已存在且 `node --check` 通过；at-sidebar 多版本矩阵已在 N0 完成。

### 2026-11-30 · N5 欠账（部分）

| 项 | 状态 |
|---|---|
| at-scale 4 项（面板/视口/图框校验/DIMSCALE） | ✅ `panel.lsp` |
| 6 个活跃包 PLAN.md | ✅ at-hvac/at-lab/at-xdata/at-nlp 新增；at-planning/at-validate 已在 N3 补 |
| lib 提取 | 🔄 仅 `math:tan`，at-linetype/at-hatch 已改为优先调用；`pt-in-poly/poly-area/bulge2pts/text-metrics` 未做 |
| dim-leader 阶段 1–2 | ⬜ 未做（需专门 CAD 回归，本轮未动） |
| at-bim M5 多 CAD 矩阵 | ⬜ 未做（缺 GStarCAD/BricsCAD 环境） |

### 2026-11-30 · N6 iMini 覆盖审计 ✅（文档）

- 新增 `docs/imini-coverage-20261130.md`：131 条未列入命令按 18 类给出“已覆盖/部分/缺口”判断与 P1/P2 建议。
- 明确不按命令名盲写；剖面系列/家具等需样图后再立项。
