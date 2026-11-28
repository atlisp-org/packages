# @lisp 应用包新功能开发计划（2026-11-27）

> 范围：`packages/` 下 81 个带 `pkg.lsp` 的应用包（不含 `lib/`、`kernel/`、`mcp-server/` 等独立仓库）。
> 依据：2026-11-27 仓库静态盘点 + `git status/log`、42 份 `*/PLAN.md`、`PLAN-INDEX.md`、
> `docs/{imini,sldesign}-reproduce-plan.md`、`docs/wechat-cad-plugins-album-20261117.md`、
> `/home/vitalgg/atlisp/plans/pending/*.plan`（9 条论坛需求执行书）。
> 工时口径：熟悉本仓库方言后的单人有效编码小时，不含等待 CAD 环境、评审、发布审核。
> **未在 CAD 中用 atlisp-mcp 实测的功能，不计“完成”。**

---

## 0. 执行摘要

**一句话：当前仓库不缺功能清单，缺的是“先收口、再开发”的节奏。** 10 天内累计 53 个未提交路径，
其中包含新包 `at-scale` 和 4 份逆向分析资产；同时抽查发现 7 项 PLAN 里的 P0 仍原样留在代码里。
在这个基线上直接叠加新功能，会把“已交付”和“未验证”混在一起。

建议按三条列车推进（约 234h，单人 30h/周 ≈ 8 周）：

| 列车 | 目标 | 批次 | 估时 |
|---|---|---|---:|
| **A. 质量基线**（12-05） | 清零欠账、修完可复现 P0、落地 4 个 S 级论坛需求 | B0 + B1 + B2 | ≈47h |
| **B. 社区需求**（12-19） | 4 个 M 级论坛需求 + 公众号 S 项 | B3 + B4 | ≈80h |
| **C. 能力复现**（2027-01-09） | SLdesign 剩余项、at-scale、dim-leader、lib 提取 | B5 + B6 | ≈104h |

**Top 5 建议（按顺序）**

1. 先提交当前 53 个改动（B0），否则后续所有工作没有可比对基线。
2. 修 7 项已核实的 P0（B1），它们是“点一下就报错/退出 LISP 运行时/删错图层”级别。
3. 做 4 个 S 级论坛需求（B2），执行书已写到文件/函数/验收命令级别。
4. 做 4 个 M 级论坛需求（B3），其中紧固件帖子 72791 浏览，是当前最高热度。
5. 公众号 12 项与 SLdesign 剩余项按“能复用现有数据/几何”的原则切片（B4/B5），不新开包。

---

## 1. 现状体检

### 1.1 规模

| 指标 | 数值 |
|---|---:|
| 带 `pkg.lsp` 的应用包 | 81 |
| `.lsp` 源文件 | 536 |
| `defun` 总数 | 4,512 |
| 有 `PLAN.md` | 42（52%） |
| 无 `PLAN.md` | 39 |
| 最近一次提交 | 2026-11-17 `e538050` |
| 未提交路径 | **53**（35 修改 + 18 未跟踪） |

包内规模 Top 10（lsp / defun）：`psk-tools 31/492`、`at-text 31/271`、`base 29/131`、
`dev-tools 23/112`、`at-block 23/229`、`at-structure 22/172`、`at-pm 22/105`、`at-lab 20/23`、
`at-bim 20/255`、`at-dim 18/163`。

### 1.2 风险（已核实，按严重度）

| # | 风险 | 证据 | 影响 |
|---|---|---|---|
| R1 | 10 天未收口 | `git status` 53 项；18 个未跟踪含 `at-scale/`、4 份逆向文档、11 个新 `.lsp` | 一次 `git clean`/强制同步即丢一批成果 |
| R2 | PLAN 的 ✅ 与代码不符 | `at-3d`、`at-color`、`at-curve`、`at-block`、`at-documents`、`align-array` 的 P0 仍在代码中 | 用 PLAN 做决策会误判“已修” |
| R3 | 运行时崩溃/退出 | `at-color/at-color.lsp:14` `(exit)`；`at-curve/sp2pl.lsp` 4 处 `(exit)`；`at-3d/at-3d.lsp:9` `(in-package :cl)` | 取消操作直接退出 LISP 会话/污染符号解析 |
| R4 | 装包即坏 | `at-documents/pkg.lsp` 声明 21 个 `.libdoc`，目录中 0 个；`align-array` 缺 `S_PGON/S_toggle/c:ent_DQPL` | `@I` 安装/打包失败或点按钮即报错 |
| R5 | 跨包重复实现 | `pt-in-poly` 4 份（at-dim/at-edit/at-linetype/at-stat）、`poly-area` 4 份、`tan` 2 份 | 修一处漏三处，行为不一致 |
| R6 | 计划覆盖不足 | 39 个包无 `PLAN.md`，含活跃包 `at-hvac`、`at-lab`、`at-planning`、`at-validate`、`at-xdata`、`at-nlp`、`block-view`、`psk-tools` | 扩展点与已知问题不可追踪 |
| R7 | 验证手段单一 | 无包级测试 runner，只有 `atlisp-lint` + 人工 CAD 实测 | lint 0 error 不等于功能正确 |

已确认**已修**、不需重复处理的项：`acmecad2021` 菜单乱码、`at-elec` 的 `@::*prefix*`、
`aigc`/`at-arch` 的占位菜单（对应 `menus.lsp` 已不存在）。

### 1.3 待办资产盘点

| 来源 | 数量 | 规格完整度 | 备注 |
|---|---:|---|---|
| 论坛 pending 计划 | 9 | **高**（文件/函数/验收命令齐全） | 0 approved，最早 11-20 |
| 公众号合集待实现 | 12 | 中（只有标题/篇号） | 需补交互与几何规格 |
| SLdesign 待实现 | 24 + 10 | 中（命令表/公式有，交互待定） | 含字节码复核补充项 |
| `at-scale` PLAN 待实现 | 4 | 中 | 比例面板、视口联动、图框校验、DIMSCALE 批量 |
| `dim-leader` PLAN | 阶段 1–2 P0 ≈10.2h，总计 ≈43h | **高** | 仍在 🔄，写图安全未闭环 |
| `at-bim` M5 | 1 个里程碑 | 高 | 多 CAD 矩阵 + 先行版上传 |

论坛 9 条（按热度/规格排序，均可直接执行）：

| # | 需求 | 目标 | 工作量 | 热度 |
|---|---|---|---:|---:|
| F7 | 紧固件参数化图库（螺栓/螺母/垫圈） | `at-structure/fastener*.lsp` | M | 72791 浏览 / 200 回复 |
| F1 | 快捷填充创建即关联 | `at-hatch/assoc.lsp`、`create.lsp` | S | 13888 / 34 |
| F8 | 圆台/圆锥展开图 | `al-plate/cone.lsp` | M | 3237 / 8 |
| F4 | 四参数坐标转换 | `lib/src/geometry/four-param.lsp` + `at-edit` | S | 2741 / 3 |
| F2 | 对齐标注转线性（转角） | `at-dim/dim-convert.lsp` | S | 659 / 7 |
| F5 | 词库与词典替换打通 | `at-text/word-lab.lsp`、`word-replace.lsp` | M | 355 + 249 |
| F6 | 数值分级分色圆框 | `at-math/mark-in-zone.lsp` | M | 258 / 3 |
| F3 | 多色选择与批量操作 | `at-select/quick-sel.lsp` | S | 151 / 3 |

### 1.4 去重与归属（避免重复开发）

- **F7 紧固件** 已覆盖 SLdesign「型材五金库（螺栓/锚栓）」的螺栓部分 → 只做一次。
- **W2 图层特性清单** 已有 `@layer:ai-extract` 导出 CSV → 新功能只补“落图成表格”，不重写导出。
- **W7 型材截面** 不应在 `at-cnc` 重做数据表 → 复用 `at-structure:*profile*` 的 525 条型材库，只补 CNC 加工视图。
- **S2 相同刷** 已有 CAD `MATCHPROP` 与 `at-color:ai-change` → 只做“框选批量 + 可选特性子集”，并在 README 说明差异。
- **at-scale** 与 `at-dim:set-scale`、`at-layout` 视口比例有交集 → 约定 `at-scale` 是唯一比例源，其余只读。

---

## 2. 计划原则与完成定义

### 2.1 原则

1. **先收口再开发**：工作区不干净不写新功能；每批结束必须 commit + push。
2. **不新开包**：所有需求落到现有 `at-*` 包；通用原子函数（≥2 包复用）才进 `lib/src/`。
3. **AI 入口优先**：每个功能必须有 `<ns>:ai-*` 无交互入口（参数化、返回 ename/列表、失败 nil + `princ`），
   `C:` 命令只做交互壳。
4. **完成定义（DoD）**：① lint 0 error；② 菜单 + README「AI 调用」表 + `PLAN.md` 更新；
   ③ `pkg.lsp` 版本 +1 且 `:FILES` 收录；④ CAD 内 `eval_lisp_with_result` 实测并回读实体；
   ⑤ 单次 UNDO 可完整回滚；⑥ 独立 commit（提交信息 `feat(<pkg>): …`）。
5. **方言红线**：不用 `let`/`let*`、不绑定 `t`/`nil`/`type`、`and`/`or` 只取布尔、
   `entmakex` 不含 nil、`vl-some` 不取元素、`wcmatch` 不跨 CAD 依赖。

### 2.2 每批交付物

- 代码 + 文档 + 版本号；`PLAN-INDEX.md` 对应行更新（状态、工时、验收依据）。
- 论坛需求同时把 `/home/vitalgg/atlisp/plans/pending/<id>.plan` 标为 approved/完成（按现有流程）。
- 可发布项在 `dev-tools` 里跑 `@::compile-package` + `@::publish-package` 上传先行版。

---

## 3. 分批计划

### 批次 B0 · 收口（≈6h，11-27~11-28）

| ID | 事项 | 涉及路径 | 工时 | 验收 |
|---|---|---|---:|---|
| B0-1 | 提交逆向分析资产与新包 | `docs/imini-*`、`docs/sldesign-*`、`docs/wechat-*`、`at-scale/` | 2h | 5 个路径进 git；`at-scale` 能被 `@I` 安装 |
| B0-2 | 按包提交 11 个新增 `.lsp` | `at-arch/symbol-extra`、`at-block/group`、`at-cnc/gear`、`at-color/color-mode`、`at-dim/{dim-split,revcloud,tolerance}`、`at-linetype/line-edit`、`at-number/{circled,num-start}`、`at-stat/inspect` | 2h | 每个包的 `pkg.lsp`、README、PLAN 与代码同一提交 |
| B0-3 | 提交在改功能 | `at-arch/arch-draw.lsp`（LINE 42 组码修复）、`at-bim/ifc-core.lsp`（IFC 颜色） | 1h | 两个改动各有 1 条 CAD 实测记录 |
| B0-4 | 全量校验 + 文档纠偏 | `PLAN-INDEX.md` | 1h | `make lint` 0 error；`./validate-all.sh` 通过；`git status` 仅剩预期项；`PLAN-INDEX` 注明“✅ 不代表已修” |

> 建议按 **6 个提交**切分：逆向文档 / at-scale / at-dim 三件套 / at-number+at-color / at-arch+at-block+at-cnc+at-linetype+at-stat / at-bim+索引。

### 批次 B1 · 质量门禁：已核实 P0/P1（≈18h，11-29~12-02）

| ID | 问题 | 位置 | 工时 | 验收 |
|---|---|---|---:|---|
| Q1 | `(in-package :cl)` 污染符号；导出双冒号 | `at-3d/at-3d.lsp:9`、defpackage | 1h | 删除该行；`(at-3d:slice-by-pts …)` 可调用；无 `:cl` 符号解析 |
| Q2 | 取消即 `(exit)`；对话框按钮映射错乱 | `at-color/at-color.lsp:14`、`:123-149` | 2h | 取消返回 `princ`；key 11/12/10 分别对应 随层/随块/其它，byblock 生效 |
| Q3 | spline2lwpl 4 处 `(exit)`；`n` 未赋值 | `at-curve/sp2pl.lsp:7,22,48,49`、`unclosed.lsp:16` | 2.5h | 取消/0 段/entmake 失败均返回 nil；悬空检查不再 “bad argument” |
| Q4 | `@block:set-number` 重复定义；备份文件入库 | `at-block/at-arch.lsp:11`、`at-block.lsp:239`、`rotate-blk-by-line.lsp~` | 1h | 全仓仅 1 个定义；`*~` 被 `.gitignore` 覆盖；`at-validate` 能报重复定义 |
| Q5 | 21 个 `.libdoc` 声明但 0 个文件 | `at-documents/pkg.lsp` | 3h | 要么 CAD 内 `gen-libdoc` 生成并提交，要么从 `:FILES` 移除；`@I` 安装通过 |
| Q6 | 未定义函数 + 硬编码路径 | `align-array/align-array.lsp:52,182` | 4h | `S_PGON/S_toggle/c:ent_DQPL` 补桩或禁用入口；路径改配置/当前目录；按钮点击不报错 |
| Q7 | at-dim 7 个 P1（true-value/截断/除零/弧回绕/单位/merge/拼写） | `deviation.lsp`、`at-dim.lsp`、`dimarc.lsp`、`area.lsp`、`merge-dim.lsp`、`cutting-symbol.lsp` | 5h | 逐条按 `at-dim/PLAN.md` 验收：空文本恢复原值、123.45 不被截断、竖线不崩、跨 0° 等分正确、单位跟配置、拼写分支可运行 |

> Q6 涉及第三方作者 `start4444`，若无法确认授权，退化为“禁用未实现入口 + README 标注”，不伪造实现。

### 批次 B2 · 论坛 S 级需求（≈22h，12-03~12-06）

| ID | 功能 | 包/文件 | 建议入口 | 工时 |
|---|---|---|---|---:|
| F1 | 快捷填充创建即关联 | `at-hatch/assoc.lsp`、`create.lsp` | `at-hatch:ai-hatch-assoc-create`、`at-hatch:quick-hatch-assoc`、`C:QHASSOC` | 6h |
| F2 | 对齐标注转线性 | `at-dim/dim-convert.lsp`（新） | `at-dim:ai-dim-aligned->rotated`、`C:DIM2ROT` | 5h |
| F3 | 多色选择 + 批量操作 | `at-select/quick-sel.lsp` | `at-select:ai-quick-colors`、`C:QCOLOR` | 5h |
| F4 | 四参数坐标转换 | `lib/src/geometry/four-param.lsp` + `at-edit/transform.lsp` | `geometry:four-param-solve/apply/inverse`、`at-edit:ai-four-param`、`C:4PARAM` | 6h |

**验收**：直接使用 `/home/vitalgg/atlisp/plans/pending/` 对应执行书的验收条目（71/97/330 组码、面积、
`vla-get-Measurement`、多色选择计数、四参数回代误差 <1e-9），每项至少 3 条 CAD 实测截图式回读。

### 批次 B3 · 论坛 M 级需求（≈40h，12-08~12-13）

| ID | 功能 | 包/文件 | 建议入口 | 工时 |
|---|---|---|---|---:|
| F5 | 词库 + 词典替换 + 天正 TCH_TEXT | `at-text/word-lab.lsp`、`word-replace.lsp`（新）、`misc-ext.lsp` | `@text:ai-word-insert`、`@text:ai-word-replace`、`C:CK` | 12h |
| F6 | 数值分级分色圆框 + 图例 | `at-math/mark-in-zone.lsp` | `@math:ai-mark-ranges`、`C:MARKRANGE` | 8h |
| F7 | 紧固件参数化图库 | `at-structure/fastener-data.lsp`、`fastener.lsp`（新） | `at-structure:ai-fastener`、`ai-fastener-text`、`C:FASTENER` | 12h |
| F8 | 圆台/圆锥展开图 | `al-plate/cone.lsp`（新） | `al-plate:ai-cone-unfold`、`C:CONE` | 8h |

**验收**：执行书里的几何数值（紧固件 M12 对边 18、垫圈 24/13、圆台弧长 628.318531、
四色分级圆数量与颜色）必须在 CAD 中回读，不能只跑 lint。
F7 完成后同步关闭 SLdesign「型材五金库」的螺栓部分，避免二次实现。

### 批次 B4 · 公众号合集 12 项（≈40h，12-15~12-20）

| ID | 功能 | 包 | 建议入口 | 工时 | 说明 |
|---|---|---|---|---:|---|
| W1 | 页码自动填写（第 X 页 / 共 Y 页） | at-pm | `@pm:ai-page-number`、`C:PAGENO` | 4h | 复用 `contents.lsp` 的页号逻辑，按图框批量写属性 |
| W2 | 图层特性清单落图 | at-layer | `@layer:ai-props-table`、`C:LAYTB` | 4h | 复用 `@layer:ai-extract` 的数据，输出 TEXT/ACAD_TABLE |
| W3 | 选择对象数量实时显示 | at-select | `at-select:ai-selection-count`、`C:SELCOUNT` | 3h | 状态栏/命令行；支持过滤后计数 |
| W4 | 一键包围框 + 块名引线 | at-block | `@block:ai-bbox`、`@block:ai-name-leader`、`C:BBOX`、`C:BLKLEAD` | 8h | 包围框按选择集/全图；引线避开图元 |
| W5 | 图形一键转正 + 复制到当前图层 | at-edit | `at-edit:ai-upright`、`at-edit:ai-copy-to-clayer`、`C:UPRIGHT`、`C:COPY2CLAYER` | 7h | 转正按参考边/最小包围盒角度；复制保留原图层选项 |
| W6 | 文字互换 / 属性刷新 / DCL 文字输入 | at-text | `@text:ai-swap-text`、`@text:ai-attr-refresh`、`@text:ai-text-input` | 12h | 三件可拆成 3 个 commit；DCL 面板复用现有 `@text:char-panel` 写法 |
| W7 | 型材截面参数化 | at-cnc | `at-cnc:ai-profile-section`、`C:XSEC` | 6h | **复用** at-structure 型材数据；只补加工视图/尺寸标注 |

### 批次 B5 · SLdesign 剩余项（≈56h，12-22~12-31）

先做 P0（≈24h）：

| ID | 功能 | 包 | 建议入口 | 工时 |
|---|---|---|---|---:|
| S1 | 逐点标注 / 平行线间距 / 角度标注 / 尺寸界线 | at-dim | `at-dim:ai-dim-points`、`ai-dim-parallel`、`ai-dim-angle` | 10h |
| S2 | 参数化阵列 / 镜像移动定位 / 相同刷 / 动态圆角 / 粘贴成块 / 比例圆 | at-edit | `at-edit:ai-array-param`、扩展 `ai-exmirror`、`ai-match-props`、`ai-dyn-fillet`、`ai-paste-block`、`ai-scaled-circle` | 14h |

再做 P1（≈32h）：

| ID | 功能 | 包 | 工时 |
|---|---|---|---:|
| S3 | 标准线型名映射 / 动态线型比例 / 动态填充比例 | at-linetype、at-hatch | 8h |
| S4 | 五金件库 + 型心标注（F7 已覆盖螺栓，补锚栓/型心） | at-structure | 6h |
| S5 | 平面图系统：房间面积/名称批量处理 | at-planning | 8h |
| S6 | 图审集成：图层/字高/线宽规则检查 | at-validate | 6h |
| S7 | 智能绘线（角度/线长/曲线切换） | at-edit / at-arch | 4h |

P2 不做（需字库/加密库/面板 DLL）：空心字、动态文字拖动、图纸加密、工具选项板生成。

### 批次 B6 · 平台化与欠账（≈52h，2027-01-02~01-09）

| ID | 事项 | 包/位置 | 工时 | 验收 |
|---|---|---|---:|---|
| P1 | `at-scale` 4 项待实现（比例面板、视口联动、图框校验、DIMSCALE 批量） | `at-scale/` | 10h | 面板可选比例；布局视口按其比例换算字高；出图前比例一致性提示 |
| P2 | `dim-leader` 阶段 1–2（写图安全 + 文本几何） | `dim-leader/` | 12h | 507 点回归：盒重叠 0、交叉 ≤779、失败可回滚、`*error*` 恢复 |
| P3 | lib 提取：`tan`、`pt-in-poly`、`poly-area`、`bulge2pts`、`text-metrics` | `lib/src/{math,geometry,text}/` | 8h | ≥2 包改为调用 lib；lint 0 error；行为回归 |
| P4 | 6 个活跃包补 `PLAN.md` | at-hvac/at-lab/at-planning/at-validate/at-xdata/at-nlp | 6h | 每份含现状/问题/扩展点/优先级 |
| P5 | `at-bim` M5：AutoCAD/GStarCAD/BricsCAD 矩阵 + 先行版上传 | `at-bim/` | 16h | 3 个 CAD 各 1 次建模→IFC→校验；先行版可安装 |

`psk-tools`、`block-view`、`road-cross` 等大体量第三方包**本轮不动**：缺作者授权/源码可维护性差，
只在 README 标注“第三方，冻结”。

---

## 4. 排期视图

| 周 | 日期 | 批次 | 交付物 | 估时 |
|---|---|---|---|---:|
| W1 | 11-28~12-02 | B0 + B1 | 干净工作区 + 7 项 P0 修复 | 24h |
| W2 | 12-03~12-07 | B2 + B3 启动 | 4 个 S 级论坛需求 | 24h |
| W3 | 12-08~12-14 | B3 | 4 个 M 级论坛需求 | 40h |
| W4 | 12-15~12-21 | B4 | 公众号 12 项 | 40h |
| W5 | 12-22~12-28 | B5 P0 | 标注/编辑 6 项 | 24h |
| W6 | 12-29~01-02 | B5 P1 | 线型/五金/规划/图审 | 32h |
| W7 | 01-03~01-09 | B6 | at-scale、dim-leader、lib、PLAN、at-bim | 52h |
| — | 合计 | — | — | **≈234h** |

**最小可交付切片（若只有 2 周）**：B0 + B1 + F1/F2/F3/F4 + F7。
理由：先保证不丢东西、不再崩，再用 5 个高规格需求覆盖“填充/标注/选择/坐标/紧固件”五个高频场景。

---

## 5. 依赖与风险

1. **CAD 实测环境**：主 `192.168.1.53:8110`、备 `192.168.1.51:8110`；`cad.connected=false` 时任务只能停在
   “静态检查通过”，不能记完成。每批开始前先探活。
2. **天正对象**：F5 的 `TCH_TEXT` 只在装天正的环境可验；无天正时按“跳过并计数”验收，不阻塞合并。
3. **子模块**：`at-pm/`、`dev-tools/` 是独立仓库，改动要在子模块内提交，再回本仓库升指针。
4. **第三方授权**：`align-array`、`block-view`、`youyun-plot` 等需作者确认；未确认只做“禁用坏入口”。
5. **发布链**：stable 发布依赖 atlisp.cn 账号与人工复核；每列车只发布已验证项，先行版可更频繁。
6. **工时弹性**：M 级需求若遇到 `vla-AddHatch`/天正/多 CAD 差异，允许 +30%，但不允许跳过 CAD 实测。

---

## 6. 需要确认的决策点

| # | 决策 | 选项 | 建议 |
|---|---|---|---|
| D1 | 是否先做 B0 收口 | 先收口 / 直接开发 | **先收口**（否则无基线） |
| D2 | 首批优先级 | 论坛需求 / 公众号复现 / 内部 P0 | **B1 P0 → B2 S 级论坛** |
| D3 | 排期口径 | 8 周完整版 / 2 周最小切片 | 视可投入人力定 |
| D4 | 当前 53 个改动是否由 agent 直接提交并推送 | 是 / 只提交不推送 / 暂不动 | 建议“提交+推送”，提交信息按包拆分 |

---

## 附：本计划不包含

- 非 LISP 包（`gis-tools/` Python 工具集）与纯外部程序封装（`acmecad2021`、`alt-run`、`doslib` 等）。
- 需要外部二进制/运行时的能力：图纸加密、空心字字库、动态拖动面板、工具选项板 `.atc` 生成。
- `psk-tools`/`block-view` 等第三方大体量包的重构。
- 服务端/agent/MCP 侧的新能力（另见各独立仓库计划）。

---

## 7. 执行记录

### 2026-11-28 · B0 收口 ✅

- 13 个提交，工作区从 53 个未提交路径降到 0：
  `3a9ebb1` 逆向分析文档 / `143998a` at-scale / `719e120` at-dim /
  `ade2366` at-number / `8189314` at-color / `d0d2ece` at-arch /
  `4c1a436` at-block / `10655a0` at-cnc / `e5b298c` at-linetype /
  `7886932` at-stat / `df87da1` at-arch 线宽修复 / `e87fbbd` at-bim IFC 着色 /
  `b199631` 本计划与索引。
- `./validate-all.sh`：0 error；`make lint`：exit 0。
- Gitee `main` 为保护分支，推送后自动创建 PR #467；GitHub 镜像已直接更新。
  根仓库子模块指针尚未更新，等 PR 合并后再提交。

### 2026-11-28 · B1 质量门禁 ✅（待 CAD 回归）

| 项 | 提交 | 结果 |
|---|---|---|
| Q1 at-3d | `6a9fe1d` | 删除 `(in-package :cl)`，修正导出符号 |
| Q4 at-block | `e98a0e4` | 删除未加载死文件与重复 `@block:set-number` |
| Q2 at-color | `f903593` | 取消不再 `(exit)`；按钮映射修正 + ByBlock |
| Q3 at-curve | `a6204e4` | `spline2lwpl` 退出/顶点数 + 悬空检查崩溃 |
| Q7 at-dim | `ecf073e` | 6 项 P1（I6 merge-dim 留待 CAD 实测） |
| Q6 align-array | `e0e45ff` | 未定义函数补桩；图框路径改配置 |
| Q5 at-documents | `f6b5915` | 21 个 `.libdoc` 入库；`new_dialog` 失败不再退出 |

- 验证：`./validate-all.sh` 0 error（25,520 warnings）；所有改动文件单文件 lint exit 0。
- **未做**：CAD 内实测。Q1~Q7 的运行时行为需按 `AGENTS.md`「在CAD中测试」流程补跑，
  尤其 at-color 对话框、at-curve 闭合样条顶点数、at-documents 文档浏览器。
- 遗留：`at-dim` I6 `merge-dim` 仍未入包（需 CAD 实测后决定修或删）。

**下一步**：B2（4 个 S 级论坛需求，≈22h）。

### 2026-11-28 · B2 论坛 S 级需求 ✅（待 CAD 回归）

| 项 | 提交 | 结果 |
|---|---|---|
| F2 对齐标注转线性 | `05522f0` | `at-dim/dim-convert.lsp`：AI + `DIM2ROT`，原位 entmod/失败重建 |
| F3 多色选择 | `ae2ee56` | `at-select`：颜色多值 + 随层解析 + `C:QUICK-COLORS` |
| F4 四参数 | `eb42eb5` + lib `9303790` | `geometry:four-param-*` + `at-edit/ai-four-param` / `C:4PARAM` |
| F1 快捷填充即关联 | `b4e158a` | `at-hatch`：AddHatch assoc + 内外环 + `@hatch:quick-assoc` |

- `./validate-all.sh`：0 error（25,479 warnings）；新文件单文件 lint 均为 0 error。
- **未做**：CAD 实测。F1 需验证 71/97/330 与边界移动跟随；F2 验证 70/50/测量值；
  F3 验证多色计数与一次 U 恢复；F4 验证两点解算与逆变换误差。

#### B2 CAD 实测（2026-11-28，.53/.51）

| 项 | 实测 | 判定 |
|---|---|---|
| F4 四参数 | solve `(1.0 1.5708 1000 2000)`；apply `(1000 2010 0)`；5 点残差 `1.42e-14`；逆变换 `1.00e-14`；matrix 与 apply 差 0 | **PASS** |
| F3 多色选择 | 红/绿/蓝三线 `"1,3"` 命中 2、`"5"` 命中 1；ByLayer 红图层线按实际色命中 | **PASS** |
| F2 对齐转线性 | 111.803399 → auto 后 70=0/50=0/测量 100；vertical 测量 50；entmod 后 vla 未同步时自动走重建分支 | **PASS** |
| F1 填充即关联 | 71=1、97=1、330 指向边界；面积 6000；移动 10 后中心位移 10；改顶点后面积随几何变化 | **PASS** |

- F1 注意：`vla-getboundingbox` 在 `vla-move` 后是缓存值，需 `vla-update`/`REGEN` 再读；
  任务书「移动后再改右上角=6600」实际应为 6300，6600 对应未平移状态。
- 环境：`.53` 在测试收尾时被天正 T20 截获 `-LAYER 删除图层` 弹窗，CAD 进入 busy，
  需人工到 `.53` 主机关闭弹窗；`.51` 测试后已清空测试实体。

### 2026-11-28 · B3 论坛 M 级需求 ✅

| 项 | 提交 | 结果 |
|---|---|---|
| F8 圆台/圆锥展开 | `fefc72a` | `al-plate/cone.lsp`：圆台/圆锥/圆柱，bulge 精确圆弧，`C:CONE` |
| F6 数值分级分色 | `6dbacaf` | `at-math`：`@math:ai-mark-ranges` / `mark-ranges`，4 档圆框 + 图例 |
| F7 紧固件图库 | `f2125c7` | `at-structure`：M6~M24 数据表 + 主/侧视图 + 规格文字 |
| F5 词库/词典替换 | `f907e6a` | `at-text`：重写 word-lab、新增 word-replace、TCH_TEXT 读写 |

#### B3 CAD 实测（.51，2026-11-28）

| 项 | 实测 | 判定 |
|---|---|---|
| F8 | params `(111.8034 223.6068 111.8034 2.809926)`；总长 1166.0846；面积 52686.11；圆锥 44428.8；圆柱 31415.9；非法输入零图元；旋转 90° 包围盒互换 | **PASS** |
| F6 | 5/50/500/5000 → 4 档各 1、4 圆、颜色 1/3/5/7、层 MARK-RANGE、圆心=包围盒中心 | **PASS** |
| F7 | M12x50 主视 20.03×18、侧视 57.5/头 18/杆 12/螺纹 30；螺母 20.03×18 + 孔 10.2 + 侧 10.8；垫圈 24/13/2.5；M6 11.05×10；未知规格零图元 | **PASS** |
| F5 | 词典 2 对；预演不改图；执行 "甲乙"→"AB"；一次 U 恢复；单行 TEXT / style=1 MTEXT；环境无 TCH_TEXT，替换分支待天正环境补测 | **PASS（TCH 环境不支持）** |

- F8 原计划期望 `alpha=2.809980 / 面积=52687.2` 与公式不符，实测 `2.809926 / 52686.11` 为正确值，已在 `al-plate/PLAN.md` 更正。
- F6 图例文字已固定两位小数（临时置 DIMZIN=0 后恢复），避免 `DIMZIN=8` 时出现 `0 ~ 10`。

### 2026-11-28 · B4 公众号 12 项 ✅（7 个工作项）

| 项 | 提交 | 结果 |
|---|---|---|
| W1 at-pm 自动页码 | `ddaa84c` + `9847d02` | 属性「页码/页数」优先，无属性时右下角写「第X页 / 共Y页」 |
| W2 at-layer 图层特性表 | `b7a616a` | `@layer:ai-props-table`：图层/颜色/线型/线宽/状态/实体数 |
| W3 at-select 选择计数 | `44996fa` | `at-select:ai-selection-count` + `C:SELCOUNT` + 状态栏开关 |
| W4 at-block 包围框/块名引线 | `50fffd4` | `@block:ai-bbox` / `ai-name-leader` + 两个命令 |
| W5 at-edit 转正/复制到当前层 | `4958b6d` | `ai-upright` / `ai-copy-to-clayer` + 两个命令 |
| W6 at-text 互换/属性刷新/文字输入 | `a896968` | `ai-swap-text` / `ai-attr-refresh` / DCL `C:TXIN` |
| W7 at-cnc 型材截面 | `e9d9bf1` | `at-cnc:ai-profile-section`，复用 at-structure 型材库 |

#### B4 CAD 实测（.51，2026-11-28）

| 项 | 实测 | 判定 |
|---|---|---|
| W3 | 选择集 3 / 单 ename 1 / 空 0 | **PASS** |
| W2 | 76 行文字、标题/6 列表头齐全、TEST-LAYER 颜色 3/Continuous/状态含「锁」、全在 LAYER-TABLE 层 | **PASS** |
| W5 | 30° LINE → 0°；TEXT 50 → 0；A 层复制件到 B 层且原图元保留 | **PASS** |
| W4 | 100×60 包围框在 BBOX 层；块名引线 LINE+TEXT，内容 TESTBLK | **PASS** |
| W7 | L100x10 返回 6 个图元（轮廓+特性文字）；非法型号 nil；需先加载 at-structure 的 takeoff.lsp（steel-lib 依赖 `at-structure:take`） | **PASS** |
| W6 | 甲乙互换、AI 文字输入、DCL 输入逻辑均正常；`ATTSYNC` 语义为保留已填值（不重置默认值），CAD 返回块名表且不抛错 | **PASS（语义已注明）** |
| W1 | 无属性图框返回 (1 1) 并写「第1页 / 共1页」；有属性两个图框返回 (2 2)，属性 1/2 与 2/2 | **PASS** |

- 环境注记：`.51` 上 `entmake` LWPOLYLINE 需显式子类标记；`vla-InsertBlock` 对 entmake 块报「实例太多」，`_.-INSERT` 正常；`send_esc` 通道不可用。
- W7 依赖：`at-structure/steel-lib.lsp` 依赖 `takeoff.lsp` 的 `at-structure:take`；单独加载 steel 库时需一并加载 takeoff。
