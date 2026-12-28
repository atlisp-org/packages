# at-block 功能扩展计划

> @lisp 图块工具集（核心包 v1.1.14）。块编号、块替换、块爆炸（含可炸标志/循环爆炸）、重叠块定位/块视图、基点变换、xref 管理、跨块/跨图纸复制、分堆建块、按线转块等 15 个功能文件。

## 0. 2026-11-02 新增（批量）

- `source-export.lsp`：`@block:ai-blocks->lisp` / `@block:blocks->lisp`，dwg 文件/目录
  → UTF-8 Lisp 源码。临时插入（`vla-InsertBlock`）读取模型空间，导出
  `MakeBlock-<块名>` 与 `Create-<块名>`；嵌套块按依赖顺序输出；匿名块/视口/外部参照/
  标注块跳过；同名块去重；函数前缀可配置。
- 生成源码已用 CAD 实测：LINE+CIRCLE+LWPOLYLINE 的 dwg → 删除块 → 加载源码 →
  `MakeBlock-*` 重建后实体数一致；嵌套块依赖补建、同名去重、中文块名/图层、
  POLYLINE/VERTEX/SEQEND 均通过；生成文件通过 `atlispcc validate` 与 `compile`。
- 版本 1.1.14。

## 0.1 2026-11-01 新增（clean-room）

- `embed.lsp`：`@block:ai-block->lisp` / `@block:block->lisp`，把普通块定义生成为
  `(entmake '(...))` Lisp 源码，支持嵌套块、ATTDEF、常见几何/文字图元；不支持的
  图元跳过并在结果中返回。参考论坛需求 85342，但没有反编译/复制其 VLX。
- 生成源码已用 CAD 实测：LINE/CIRCLE/TEXT/LWPOLYLINE/ATTDEF + 嵌套 INSERT 可重建，
  属性值保留；生成源码通过 `atlispcc validate`。
- 版本 1.1.13。

## 1. 概览
- 版本 1.1.12 / 分类 图块相关 / 依赖 base / 自研
- 规模：18 个 .lsp 共约 3100 行 95 个函数；配置 11 项（block-name/attribute-name/prefix/suffix/overlay-index/xref-layer/sort-order "xY"/sort-fuzz/size/overlap-tol/lib）
- 菜单两块：`_Block`（14 项）+ `_Block2`（11 项）

## 2. 现状功能清单（按文件）
| 文件 | 函数 | 功能 |
|---|---|---|
| sort.lsp | block:sort-by-order / @block:sort-by-order | 排序纯函数（xyXY + fuzz，块参照/点列表，稳定归并；R2 lib 候选） |
| at-block.lsp (575) | @block:config/setup | 编号配置对话框（块名+属性名+前后缀+覆盖策略） |
| | @block:set-number | 核心编号：ssget 同名块 → sort-order(xY)+fuzz 排序 → 属性递增，overlay-index 覆盖策略（支持多块名，连续编号） |
| | @block:set-any-block-number | 任意块编号（不限配置块名） |
| | @block:subst | 块替换（不支持动态块） |
| | @block:explodable / explode-disable | 块可炸标志（xdata 标记）设置/取消 |
| | @block:outline-dialog | 块视图 DCL（块定义浏览） |
| | @block:select-same | 选择同名块 |
| | @block:rename-noname | 匿名块重命名 |
| | @block:menu-change-base / menu-align-base | 改块基点 / 基点对齐 |
| | @block:menu-inserts | 连续插块 |
| | @block:explode-all / explode-chain / explode-loop | 一炸到底 / 链式 / 循环爆炸 |
| | @block:count-inblk / count-nested | 块内统计 / 嵌套块统计 |
| numbering-by-route.lsp | @block:numbering-by-route / find-on-curve / sort-by-curve / curve-fence-points / number-blocks / ai-number-by-route | 沿曲线路径编号；按距离采样围栏(支持弧段/圆/样条)、按投影距离排序、无交互 AI 入口 |
| auto-block-break.lsp (552) | c:auto-block-break 等 17 函数 | 第三方"自动断块"（@block:abb:mxv/trp/mxm 矩阵 + VLA） |
| copy-to-drawings.lsp (637) | c:copy-to-drawings 等 19 函数 | 跨图纸复制（文件多选改用 lib `ui:select-files`，COM 浏览失败时手输目录或回退 `getfiled` 取目录） |
| xref.lsp (207) | @block:xref-layer / xref-to-insert / help-xref-hk | xref 转插块 / xref 层管理 |
| overkill.lsp | @block:overblocks / overblocks2 / box-overlap? / overlap-pairs | 重叠块定位（size 阈值）/任意重叠；包围盒正面积重叠判定（overlap-tol 容差，并排块边线相接不算重叠） |
| explode.lsp | @block:explode-cliped | 炸剪裁块（按外框裁剪后炸） |
| 其余小文件 | insert-all / minsert2insert / tchpr2insert / block-cluster / set-clustergap / clip-to-blk / copy-by-blk / rotate-blk-by-line / write-file / match-att-style | 全图块插入 / 多重转普通 / 保护转块 / 分堆建块 / 设间隙 / 按块裁剪 / 块间复制 / 按线旋转 / 写块到库 / 属性样式刷 |

## 2.5 已修复
- **分堆建块不可用（P0，已修复 2026-12-18）**：lib `pickset:cluster` 内层循环错取 `(car l)`、单元素/空集报错，且 `vl-some` 在 ZWCAD 返回 `T` 而非列表，分堆直接失败；重写为包围盒迭代合并（不依赖 `vl-some`），返回的堆包围盒仅按 `gap/2` 外扩、互不重叠。`@block:block-cluster` 改为仅按原选择集分配图元（不再用窗口把未选中图元一起建块），补齐局部变量，新增无交互入口 `@block:ai-block-cluster`。CAD（AutoCAD 2022）实测 5 个矩形按间隙 100 分为 3 堆、建 3 个块（块内图元 2/2/1），位置保持且原图元已删除。
- **加载时打印冗余横幅（v1.1.12）**：`auto-block-break.lsp` / `copy-to-drawings.lsp` 文件尾部有顶层 `(princ (strcat ...))` 版权横幅（Lee Mac AutoBlockBreak / Copy2Drawings），`@` 加载全部应用包时在命令行夹带 4 行 `::` 输出。删除横幅，保留 `(vl-load-com)` 与末尾 `(princ)`（抑制加载返回值打印），加载时零输出。
- **按路线编号漏选/报错（P0，已修复 v1.1.11）**：`@block:numbering-by-route` 用 `curve:get-points`（只返回端点/控制点）作 `ssget "F"` 围栏，带弧段的多段线/圆弧/圆/样条会退化成弦，沿弧的块漏选；圆路线只返回 1 个点直接报错。改为按曲线长度等距采样（`@block:curve-fence-points`，16~2000 点）。排序改为预计算投影距离 + 稳定次序键（原实现每次比较都在比较函数里 `defun` 重算，慢且污染全局）。未找到块时改为 `princ` 提示，不再弹 `alert`/误触发编号配置。编号串统一走 `@block:number-string`（支持前后缀与 `overlay-index`）。新增 AI 入口 `@block:ai-number-by-route` / `@block:find-on-curve`。
- **多块名编号（v1.1.11）**：`@block:block-name` 支持逗号/分号/空格分隔多个块名（如 `车位,车位-无障碍`）。新增 `@block:name-list` / `@block:block-names` / `@block:block-filter`，`set-number` 与按路线编号共用整套过滤器与编号串生成；多块名在同一次操作中共用一条连续编号（实测 52 块：车位 51 + 车位-无障碍 1，无障碍块按路径位置排到 21）。
- **蛇形排序（v1.1.11）**：新增 `@block:sort-by-snake`，`@block:sort-order` 填 `snake`/`S`/`蛇形` 即启用。按包围盒中心分行（`snake-row-tol`，默认 1200），整排（≥`snake-min-row`，默认 5）后换向，成 S 形；零星车位（墙边单列）排在最后，按列从左到右、列内自上而下。实测地库 140 个车位：主排蛇形 + 墙边列收尾，平均相邻步距 6.6m（原 `xY` 排序为跳跃式）。
- **AI 入口 `@block:ai-number-by-snake`（v1.1.11）**：无交互蛇形编号（`blkname`/`attname`/`start`/可选选择集，全图传 `nil`），自动全图筛选指定块名、按蛇形排序并写属性，返回按编号顺序的块列表。实测顶排 19 个车位：一次调用 203 ms 写入 01–19，写后已还原。
- **缺属性提示（v1.1.11）**：编号统一走 `@block:number-blocks`，对缺少目标属性的同名块（如 `ADFHADGHSA` 无 `CAR-NUMBER`）自动跳过并提示（`princ` + `@block:last-hint`），跳过不占号、编号连续。实测全图 `ded,ADFHADGHSA`：127 个 ded 编号 01–127、13 个无属性块被跳过并提示，0 空号；只编 ded 时无提示。
- **重叠块定位误判（P0，已修复 v1.1.10）**：overblocks/overblocks2 原用 `ssget "c"`（交叉窗口，含边界上的点）按块包围盒探测重叠，并排块边线重合（如两个车位块）会被误判为重叠。改为包围盒正面积重叠判定：X、Y 两方向重叠量均需大于 `@block:overlap-tol`（缺省 0.1），仅边线/角相接不算重叠。新增 `@block:box-overlap?` / `@block:overlap-pairs`（按 x 最小值排序的扫描，O(n·k) 比较）。

## 3. 新功能（NEW）
- **F1 动态块替换（P1）**：描述自述"不支持动态块"；subst 对动态块按"同名替换保留动作"或"退化为普通块替换"两策略，解决最大痛点。
- **F2 编号续号/跳号（P1）**：set-number 支持"从已有最大编号+1 续号"与"按现有属性值定位续排"（现 parking 包有 parking-curr-number 记忆，思路可上提）。
- **F3 块统计报表（P1）**：全图按块名统计数量/面积/分布 → ACAD_TABLE + CSV（count-nested 的推广），出图块明细表。
- **F4 块库管理（P2）**：write-file（写块到库）已有，补"从库浏览/插入/更新"（配合 at-pm 图框库；lib 配置项 `@block:lib` 已有路径）。
- **F5 xref 治理（P2）**：xref 缺失检测、批量转块（xref-to-insert 已有）、xref 版本检查报告。
- **F6 编号结果预览（P2）**：编号前 dyndraw 预览编号布局（复用 ui:dyndraw），确认后再写属性。

## 4. 改进（IMPROVE）
- **I0 重复定义（P0，✅ 已修 2026-11-28）**：`at-block/at-arch.lsp:11` 与 `at-block/at-block.lsp:239` 均定义 `@block:set-number`（参数表不同，后者覆盖前者）——at-arch.lsp 是误放且未进 `:FILES` 的死文件，已删除，保留 at-block.lsp 的实现。
- **I1 备份文件（P0，✅ 已修 2026-11-28）**：`rotate-blk-by-line.lsp~` 残留，已删除；`.gitignore` 的 `*~` 已覆盖该模式。
- **I2 硬编码库路径（P1）**：`@block:lib "D:/Design/standard/lib/"` 默认值写死 D 盘；改为相对包路径或首次使用时 getfiled 设定。
- **I3 sort-order 容错（P1，✅ 已完成 2026-12-27）**：新增 `@block:sort-order-p`（校验 `xyXY` 不重复两轴组合或 `snake`/`S`/`蛇形`）与 `@block:normalize-sort-order`（非法值回退默认 `"xY"` 并在命令行 `princ` 提示，不再静默错序），`@block:set-number` 排序前统一走校验；新增交互入口 `@block:set-sort-order`，用 `initget` 限定 8 种两轴方向组合与蛇形，写入 `@block:sort-order`。原问题：配置 "xY" 任意两两组合，无输入校验；非法值（如 "xx"）静默错序；补 initget 校验。
- **I4 copy-to-drawings 的 COM 依赖（P1，✅ 已完成 2026-12-27）**：`@block:copy:browseforfolder` 优先用 Shell COM 选目录，COM 不可用/调用出错时自动回退 `@block:copy:getfiled-dir`（用 `getfiled` 选目标文件夹内任一图纸，取其所在目录并 `fixdir`），取消仍返回 nil；释放 COM 对象前校验类型。文件多选走 lib `ui:select-files`，COM 浏览失败时仍可在目录框手输路径。
- **I5 auto-block-break 第三方代码（P2，✅ 已完成 2026-12-28）**：内部矩阵函数 `mxv`/`trp`/`mxm` 已改名为 `@block:abb:mxv`/`@block:abb:trp`/`@block:abb:mxm` 并同步全部调用点，不再定义无前缀全局函数；保留原文件头 Lee Mac AutoBlockBreak 版权/来源标注与 Vladimir Nesterovsky、Doug Wilson 的算法署名。原作者授权确认属非代码流程项，建议维护者留存授权记录。

## 5. 重构（REFACTOR）
- **R1 at-block.lsp 拆分（P1）**：575 行 19 函数 → `numbering.lsp`（set-number/setup/config/numbering-by-route）、`subst.lsp`、`explode.lsp`（并入现有）、`basepoint.lsp`（change/align-base）。
- **R2 排序逻辑提取（P2，✅ 已完成 2026-12-28）**：新增 `at-block/sort.lsp`，把 set-number 的 sort-order+fuzz 排序（xyXY 4 组合）抽为纯函数 `block:sort-by-order (lst order fuzz)` 及包内入口 `@block:sort-by-order`：支持块参照 ename（取 DXF 10 插入点）与点列表，大小写表示升/降序，容差可为数值或按排序键的列表，采用稳定归并排序（坐标在容差内相同保持输入顺序、不丢元素）；`@block:set-number` 已改为调用 `@block:sort-by-order`。受 packages 仓库改动范围限制未直接修改根仓库 `lib/src/block/`，函数已按 lib 候选独立成文件，lib 同步后可直接移除该文件、调用方无需改动。
- **R3 菜单语言混杂（P2，✅ 已完成 2026-12-28）**：at-block 全部菜单注册（at-block.lsp / blk-manage.lsp / block-extra2.lsp / block-text.lsp / group.lsp / xref.lsp / xref-tools.lsp / embed.lsp / source-export.lsp）统一改为英文键 + `(_ "…")`，不再混用中文/英文字面量；新增 `at-block-chs.lang` / `at-block-cht.lang`（GBK，99 条键值，覆盖全部菜单组名与菜单项）并登记进 pkg.lsp `:FILES`，`_Block`/`Block2` 及工具分组在简繁 locale 下均显示对应中文、英文 locale 回退英文键名；菜单命令与分组结构保持兼容。

## 6. lib 协同
- 复用：`pickset:sort`、`block:get-attributes`/`block:set-attributes`、`list:*`、`table:make`（F3）
- 候选提取：`block:sort-by-order`（R2，已在 `at-block/sort.lsp` 实现为 lib 候选，at-arch 可复用）；`block:count-nested` 推广为 `block:stat`
- 跨包：at-pm（图框/图纸目录）、at-arch（车位编号）、mark-order（文本编号）共享"排序+递增编号"内核

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I0 重复定义 | P0 | 0.5h | ✅ 已修 2026-11-28（删死文件） |
| I1 备份文件 | P0 | 0.1h | ✅ 已修 2026-11-28 |
| F1 动态块 | P1 | 4h | 核心痛点 |
| F2 续号/跳号 | P1 | 2h | — |
| I2 库路径 | P1 | 0.5h | — |
| I3 排序校验 | P1 | 0.5h | ✅ 2026-12-27（sort-order-p/normalize-sort-order + initget 设置入口） |
| R1 拆分 | P1 | 2h | — |
| F3 统计报表 | P1 | 2.5h | — |
| I4 COM 回退 | P1 | 1h | ✅ 2026-12-27（browseforfolder COM 失败回退 getfiled 取目录） |
| R2 排序入 lib | P2 | 1.5h | ✅ 2026-12-28（`block:sort-by-order`/`@block:sort-by-order` 纯函数 + set-number 改用 + 稳定排序；lib 侧待根仓库同步） |
| F4/F5/F6 | P2 | 各 2-3h | — |
| I5/R3 | P2 | 1.5h | ✅ 2026-12-28（I5：mxv/trp/mxm 加 `@block:abb:` 前缀；R3：全部菜单 `(_ "…")` 统一 + chs/cht `.lang`；原作者授权确认待维护者留存） |

## 8. iMini 复现补充（blk-manage.lsp / xref-tools.lsp）

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_blk_rename | `@block:blk-rename` / `ai-blk-rename` / `ai-blk-rename-pattern` | ✅ |
| mini_blk_Insertion | `@block:blk-insertion` / `ai-blk-insertion` | ✅ |
| mini_blk_replace | `@block:blk-replace` / `ai-blk-replace`（`@block:subst` 增强版） | ✅ |
| mini_blk_along_line | `@block:blk-along-line` / `ai-blk-along-line` | ✅ |
| mini_dksf | `@block:multi-scale` / `ai-multi-scale` | ✅ |
| mini_dtbl | `@block:dtbl` / `ai-dtbl` | ✅ |
| mini_blocksee | `@block:block-see` / `ai-block-see` | ✅ |
| mini_block_flipm | `@block:block-flipm` / `ai-block-flipm` / `ai-block-flipm-line` | ✅ |
| mini_block_flips | `@block:block-flips` / `ai-block-flips` | ✅ |
| mini_xdlj | `@block:xref-repath` / `ai-xref-repath` | ✅ |
| mini_xref2blk | `@block:xref2blk` / `ai-xref2blk`（包装 `@block:xref-to-insert`） | ✅ |
| mini_batch_xref | `@block:batch-xref` / `ai-batch-xref` | ✅ |

### 待办
- P1 `blocksee_set`（慧眼识块设置：图库预览缩略图与检索条件）——需 DCL + 缩略图生成，未实现
- P1 `blk-set-base`（entmod BLOCK 记录组码 10）与 `move-ent`（块定义内 `vla-move`）需在 CAD 实测确认
- P2 动态块替换（`@block:blk-replace` 目前按块名替换，动态块参数不迁移）

### 已知问题
- 加载 `blk-manage.lsp` 时曾导致共享 CAD 实例 stall（未确证是本文件所致），CAD 恢复后需按
  `ai-block-see` → `ai-multi-scale` → `ai-blk-rename` → `ai-blk-insertion` → `ai-blk-along-line`
  顺序冒烟。


## SLdesign 字节码复核新增 ✅ 2026-11-17

- 新增文件：`group.lsp`
- 能力：组管理：建组/改名/删组/列表（SLdesign `slmakgroup` 等）
- 已在 `.55`（AutoCAD 2022 + 天正 T20）实测，`atlisp-lint` / `atlispcc validate` 均通过。

## 公众号需求：包围框 + 块名引线（✅ 2026-11-28）

- 新增 `annotate.lsp`：`@block:ai-bbox` / `ai-name-leader` / `bbox` / `name-leader`。
- 包围框按每个图元外框生成；块名取有效块名（`block:get-effectivename`）。

## 2026-12 贱人工具箱块类补缺（block-text.lsp，已完成）

来源：贱人工具箱 6.6 菜单「块内加减/字高/字宽」。

- `@block:ai-attrib-height` / `ai-attrib-width` / `ai-attrib-addsub`：按块参照改属性
  字高、宽度因子、数字值（属性是每个参照自己的图元，可单独改）。
- `@block:ai-deftext-height` / `ai-deftext-width` / `ai-deftext-addsub`：改块定义内
  TEXT/ATTDEF（全部参照共享，改一次全部生效；ATTDEF 只改默认值，不动已插入属性）。
- `@block:ai-attrib-list`：查看属性 `(ename 标记 值 字高 字宽)`。
- 菜单「块内文字」6 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s，`at-block/example.dwg`，78 个带属性块参照）：
属性字高 350→400、宽度因子→0.7、值 `10`+5→`15` 均正确；块定义 ATTDEF
字高 350→300、宽度→0.8 生效且已有属性值不受影响；定义内无 TEXT 时
`ai-deftext-addsub` 返回 nil，不报错。

测试限制记录：ZWCAD 24.1s 的 `entmake` 不接受 66=1 的 INSERT（会剥掉 66），
单独 `entmake` ATTRIB/SEQEND 也失败，`-INSERT`/`INSERT` 命令即使 ATTREQ=1 也不建
属性（块记录 70 的“有属性”位也设不进去）。因此造带属性的测试块只能借现成
图纸（example.dwg），或用 CAD 交互建块。

## 2026-12-08 块工具2（block-extra2.lsp，已实现，待 CAD 实测）

补齐 16 个块批处理/布块/属性/块定义编辑入口，均带 `@block:ai-*` 无交互版本与交互命令：

| 类别 | 函数 | 状态 |
|---|---|---|
| 基点圆 | `@block:ai-base-circle` / `@block:base-circle` | ✅ 已实现 |
| 参照显隐 | `@block:ai-xref-visible` / `@block:xref-visible` | ✅ 已实现 |
| 属性清空/查找/颜色/图层 | `ai-attrib-clear` / `ai-find-attrib` / `ai-attrib-color` / `ai-attrib-layer` | ✅ 已实现 |
| 随机/递进/区域布块 | `ai-random-blocks` / `ai-step-blocks` / `ai-region-blocks` | ✅ 已实现 |
| 查找/连线 | `ai-find-blocks` / `ai-blocks-connect` / `ai-block-connect-one` | ✅ 已实现 |
| 块定义增删 | `ai-def-delete` / `ai-def-add` | ✅ 已实现 |
| 块颜色/图层 | `ai-block-color` / `ai-block-layer` | ✅ 已实现 |

### 已知限制 / 实测重点
- P0 `ai-def-add`：依赖 `entmakex` 复制源图元（去掉宿主组码）+ `vla-CopyObjects`
  收进块记录，需在 ZWCAD/GStarCAD 验证块定义内坐标与图层是否正确。
- P0 `ai-region-blocks`：未用 `(ssget "_WP" (list pt))`（单点窗口退化为点选，无法判内），
  改为射线法 `@block:x2-in-poly`；凹多边形/自交边界结果需实测。
- P1 `ai-xref-visible`：`vla-get-isxref` 在各 CAD 的返回（`:vlax-true` / `-1` / `1`）
  已兼容，另用块记录组码 1（xref 路径）兜底；嵌套 xref 的可见性随父参照，未处理。
- P1 `ai-def-delete`：块定义内图元用 `vla-delete` 删除，需验证动态块/匿名块。
- P2 `ai-step-blocks` 的 `scale-step` 采用加法递增（`1+k*step`），若需等比递增再扩展。
- 本次只做静态校验（atlisp-lint 0 error），尚未在 CAD 中实测。

## CAD 实测（2026-12-08）

- 16/16 全部通过（example.dwg，78 个带属性块参照）：属性清空/查找/色层、块色/层、基点圆、查找块、块间连线、块内增删、随机/递进/区域布块。

- 随机布块改为 min-dist×1.4 网格候选 + Fisher-Yates 洗牌，间距优先（候选不足宁可不放）；区域布块加四方邻点判内实现内缩 spacing/2。实测 20×200 请求得 17 块、最小间距 207.3；区域 16 块全部在内。

## 补充二（2026-12-08）

- 新增块对齐线（插入点垂足投影）、刷块角度、点转块；菜单「块工具3」；CAD 实测 3/3 通过（刷角度 0.7854 正确复制）。

## 补充五（2026-12-08）

- 新增查重叠块（包围盒相交对）、允许分解（VLA Explodable）；选块插入复用 points-to-blocks。CAD 实测 2/2 通过（Explodable 属性可用）。

## 补充六（2026-12-08）

- 新增还原块（vla-explode）、属性定义（vla-addattribute）、导出块（定义图元组选择集 + VLA WBlock）。CAD 实测：炸块返回新图元、属性定义生成 ATTDEF；导出块因 WBlock 会弹窗改为只做前置检查并提示手工 WBLOCK。

## 补充七（2026-12-08）

- 新增 `@block:ai-attrib-increment`（按块顺序写 1,2,3…）、`@block:ai-attrib-set-value`（按标记批量改值）、`@block:ai-number-along-path`（沿曲线按间距插块并写序号），菜单「块工具5」。CAD 实测：递增 1/2/3、改值 JS-01、沿路径 10/11/12。
- 注意 `ai-attdef-add` 必须在块定义已关闭（ENDBLK 之后）时调用，否则属性不会写入块定义。

## 补充八（2026-12-08）

- 随机/递进/区域布块 CAD 实测：随机 5、递进 6、矩形区域 3（区域按内缩半间距规则，故 3m×2m/800 只有 1 行）；状态提升为完整实现。

## 补充九（2026-12-08）

- 导出块恢复为真实实现：临时插入块参照 + AcadSelectionSet + VLA WBlock，避开弹窗；菜单「块工具6 > 导出块DWG」。CAD 实测 EXPB.dwg 12471 字节，临时参照已删除。
- 新增 `@block:ai-redefine`（CopyObjects 写入块定义 + 删除旧定义），菜单「重定义块」；CAD 实测 RB2 旧 LINE 被替换为 LWPOLYLINE。
- 注意：重定义要求源图元按块坐标放置；清空旧定义会同时移除旧 ATTDEF，属性块慎用。
