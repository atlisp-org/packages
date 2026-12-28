# dim-leader 功能扩展计划

> @lisp 标注。共圆心两条半圆弧 → 匹配旁侧单行文本 → 多段线引线；9 种布局(0-8)。v0.0.1，自研，依赖 base。
>
> 本版（2026-09-29 复查）保留原 I/F/R 编号，校正过期描述，新增 N* 编号，并给出分阶段路线图。

## 1. 概览

- 版本 0.0.1 / 分类 标注 / 依赖 base / 自研
- 规模：3 个 .lsp（`dim-leader.lsp` 1428 行 + `chip.lsp` 118 + `channels.lsp` 462），**75 个 defun**，16 项 `@:define-config`
- 入口：`dim-leader:run`（dim-leader.lsp:1313）、`c:dimleader` / `c:dl`（:1393/:1394）、菜单 圆心引线标注（:1428）
- 流水线：`find-centers`（:648 全图 ARC → 圆心）→ `match-texts`（:682 圆心 ±offset 一对一匹配 TEXT）→ `layout*`（9 种）→ `place-text*` + `make-polyline`（写图）
- 外部依赖：`@:define-config` / `@:get-config` / `@:add-menus`（kernel）、`textbox`（原生）、`text:gettextwidth`（可选兜底）
- 验证手段：包内 16 个 Python 脚本（`layouts_py.py` 是 9 种布局的逐句对照实现 + A/B 基准 + ezdxf 独立校验），本包无 LISP 测试 runner

### 1.1 当前工作区状态（未提交，必须先收口）

`git status` 有 4 处本包改动（`dim-leader.lsp` +163/-38、`layouts_py.py` +89、`.gitignore` +1、`mcp_client.py` -1）：

| 改动 | 对应条目 | 状态 |
|---|---|---|
| 均匀网格索引 `grid-clamp`/`lst-set`/`make-grid`/`grid-put`/`grid-add`/`box-hit-grid`（:67-173），布局 0 与布局 4 的碰撞检测改走网格 | I6 + R4 | 代码完成，**未 CAD 实测、未重跑基准** |
| 布局 0 候选竞争加 `free` 标志：只让验证过为空位的候选参与 `bestcost` 竞争 | I2 | 代码完成，**未实测** |
| 布局 0 找不到空位时保留原位 + `*unplaced*` 计数，`run` 末尾提示 | I2 | 代码完成，**未实测** |
| `.gitignore` 补 `result_L*.json`；`mcp_client.eval_lisp` 去掉重复的括号配平 | I15 收尾 | 完成 |

**结论：当前工作区有一批未验证的性能/正确性改动，路线图第 0 阶段就是把它在 CAD 上跑通并重测基线。**

## 2. 现状功能清单

| 分组 | 位置 | 说明 |
|---|---|---|
| 纯几何工具 | :28-268 | span-to-half / half-circle-p / center-key / setd / box-hit-p / pt-in-rect / seg-seg-hit / seg-rect-hit / mk-placed / eval-place / setnth / list-nil / dedupe-pts / seg-cross-boxes / route-cross |
| 网格空间索引 | :67-173 | grid-clamp / lst-set / make-grid / grid-put / grid-add / box-hit-grid（新增，未实测） |
| 正交布线（布局6） | :264-609 | orient / seg-seg-hit2 / seg-box-hit2 / route-hit-box(es) / route-keepouts / route-safe-p / route-length / route-bends / unique-nums / expand-nums / thin-nums / chip-route-cost / chip-consider / chip-find-route / chip-route-attempt / routes-valid-p / chip-side-plans / layout-chip |
| 文本度量 | :611-643 | text-fallback-width / text-box |
| 识别与匹配 | :648 / :682 | find-centers（全图 ARC → **恰好 2 条半圆弧**的圆心）、match-texts（圆心 ±offset 一对一贪心） |
| 9 种布局 | :724 / :875 / :927 / :991 / :1129 / :1191 / :486 / chip.lsp:58 / channels.lsp:402 | 0 本地错开 · 1 右侧表格 · 2 分区表格 · 3 二维分区 · 4 四向 · 5 分向轨道 · 6 芯片式左右分区 · 7 紧凑双侧 · 8 通道布线 |
| 落图 | :1268 / :1281 / :1297 / :1313 | place-text（10/11/50）· place-text-j（+72/73）· make-polyline · run |
| 菜单 | :1400-1428 | run-layout / menu-items / add-menu（按布局编号分 9 项 + 参数设置） |

### 2.1 布局结果契约（R2 已统一为 8 元素）

所有 9 种布局统一返回 8 元素记录 `(圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)`，
契约写死在 `dim-leader.lsp` 文件头：元素 0 `ctr`、1 `ent`、2/3 `ax/ay`、4 `rot`、
5 `hj`、6 `vj`、7 `pts` 折线点表。布局 0/1/2/3 补 `hj=0 vj=0`（写图走 `place-text`，
保留文字原 72/73）；布局 4/5/6/7/8 携带实际 `hj/vj`（写图走 `place-text-j`）。
`compute` 的计划 alist 带 `layout` 编号，`write-item`/`commit` 按布局编号显式分派
（`dim-leader:layout-align-p`），不再靠 `(nth 7 r)` 为 nil 判别短记录。

> 旧版 PLAN 写的"布局 0 返回 15 元素"是内部 `best` 中间元组（:789/:834），不是对外契约，已订正。

### 2.2 各布局是否使用 obstacles（逐处 grep 核对）

| 布局 | 用 obstacles | 说明 |
|---|---|---|
| 0 本地错开 | 是 :771 | 障碍并入 `placed`，同时喂给网格索引 |
| 1 右侧表格 | 是 :899 | 只用于外扩表格包围范围 |
| 2 分区表格 | 是 :949 | 同上 |
| 3 二维分区 | 是 :1010 | 同上 |
| 4 四向 | 是 :1152 | 障碍并入 `placed` |
| 5 分向轨道 | **否** | 形参声明但从未使用 |
| 6 芯片式 | 是 :532 | 通道搜索的 keepout |
| 7 紧凑双侧 | **否** | 形参声明但从未使用 |
| 8 通道布线 | **否** | channels.lsp:400 注释"未使用，与其它布局保持同一调用签名" |

**布局 5/7/8 不避让图上既有文字。** README 里"布局 8 标注与既有文字重叠为 0"是 507 点单图的实测值，不是代码保证，换图不成立。见 N7。

### 2.3 lint 基线（2026-09-29）

| 文件 | 错误 | 警告 | 信息 | 警告构成 |
|---|---|---|---|---|
| `dim-leader.lsp` | 0 | 120 | 133 | missing_doc **49**、setq_multiple 45、unused 13、undeclared 8、empty_catch 2 |
| `chip.lsp` | 0 | 14 | 18 | setq_multiple 7、missing_doc 3、empty_catch 2、unused 1 |
| `channels.lsp` | 0 | 15 | 48 | setq_multiple 13、unused 1、empty_catch 1 |
| **合计** | **0** | **149** | **199** | missing_doc 52 条为主 |

`--sbcl` 语法校验三文件均 0 错误。`setq_multiple`（65 条）是最大宗，且与 at-dim 等包同规约——建议在仓级 `atlisp-lint.json` 评估是否降级或半自动修（见 I20）。

> **2026-12-28 I20 收口记录**：仓级评估结论——`atlisp-lint` 规则默认本来就是 `off`，仓库 `atlisp-lint.json` 显式设 `warn`；全仓降级（改回 `off`）会掩盖其他包（at-dim 等）同样的可读性问题，且跨包改动需仓级协调，故**不降级、保留 `warn`**，改为包内治理。已将 `dim-leader` 三文件全部 75 条 `setq_multiple` 清零（`dim-leader.lsp` 52、`chip.lsp` 7、`channels.lsp` 16），并清除合并后新产生的 `redundant_progn`；三文件 lint 均为 0 错误，警告由 164 降到 89。

## 3. 本次分析新增发现（N*）

> N 为本次复查新发现；原 I/F/R 编号全部保留，状态就地更新。

- ~~**N1 `eval-place` 未走网格（P1，0.5h）**~~ **✅ 已完成（2026-12-28）**：新增 `dim-leader:rec-bounds`（已放置记录的联合包围盒=文本盒+两条引线端点）与 `dim-leader:eval-place-grid`（只查候选盒及引线包围盒覆盖的网格格子，去重后按原判据算 `(hit cross)`），`dim-leader:layout` 在 `avoid-leader=1` 时的两处 `eval-place` 调用改走网格版；网格建表/插入 `make-grid`/`grid-put`/`grid-add` 统一按联合包围盒分桶，布局 0/4 的网格初始化直接使用完整记录，确保引线伸入候选区的已放置项不被漏查。离线等价校验：500 组随机候选与全表 `eval-place` 结果 0 差异。原记录：`avoid-leader=1` 时 :786 走 `eval-place`，其内部 :211 仍对 `placed` 全表线性扫（含 obstacles，5000+ 项）。网格已建好却没接上，`avoid=1` 仍是 O(n³)。
- **N2 走廊后处理是新的性能瓶颈（P1，0.5h）**：:852-866 每个标签试 5 条走廊 × `route-cross` 全量扫 `boxes`。500 标签 ≈ 3.75M 次 `seg-rect-hit`（每次含 2 次 `pt-in-rect` + 4 次 `seg-seg-hit`）≈ 2200 万次浮点比较。网格修完后这一段就是新的主瓶颈。
- ~~**N3 全局变量在函数体中间裸 setq（P0，0.1h）**~~ **✅ 已完成（2026-12-27）**：`dim-leader:*chip-error*` / `dim-leader:*unplaced*` 改为在 `dim-leader:run` 入口一次性重置，移除 `layout-chip`（原 :593）与 `layout-compact`（`chip.lsp`）函数体中的裸 setq；加载时初始化 `*unplaced*`。同时修掉 `run-inner` 的 `setq` 中 `*unplaced* nil` 排在 `laid` 计算之后导致计数被清零的顺序问题。
- **N4 `free` 未进私有变量表（P1，0.1h）**：:796/:807 在 `dim-leader:layout` 里 setq `free` 但 `/` 表里没有它 → 泄漏为全局（lint 2 条）。每轮 k 都重置为 nil，功能上侥幸正确，仍是全局污染。
- **N5 `make-grid` 里 `g` / `row` 未进私有表（P1，0.1h）**：:115-123（lint 4 条）。
- **N6 契约描述过期**：见 2.1。
- **N7 布局 5/7/8 不避让既有文字（P1，2h）**：见 2.2。要么接上障碍校验，要么在 README 明确"这三种布局不避让图上文字"并订正表述。
- ~~**N8 `ssget` 无 `ssset` 释放（P1，0.1h）**~~ **✅ 已完成（2026-12-28）**：AutoLISP 没有 `ssset` 函数，按官方文档正确释法是把选择集变量置 `nil`（CAD 同时最多 128 个选择集，反复跑会耗尽）。`find-centers`、`match-texts`、`run-inner` 三处 `ssget "_X"` 均在遍历结束后显式 `(setq ss nil)` / `(setq sst nil)` 释放；lint 的 `selection_set_leak` 规则按不存在的 `ssset` 调用计数（误报），已在 `dim-leader.lsp` 文件头用 `disable-file=selection_set_leak` 豁免并注明原因。原记录：3 处 `ssget "_X"`（:651/:686/:1327）无对应 `ssset`（lint 信息级）。
- ~~**N9 配置无取值校验（P1，0.3h）**~~ **✅ 已完成（2026-12-28）**：新增 `dim-leader:cfg-int` / `cfg-positive` / `cfg-nonneg` 及 `cfg-gap` / `cfg-columns` / `cfg-zones` / `cfg-layout` 统一校验入口：`gap` 非数字或 ≤0 回退 1.0，`columns` 钳到整数 0..100，`zones` 钳到整数 1..100，`layout` 钳到 0..8；`offset`/`match-tol`/`side-distance`/`lane-gap`/`leader-width` 同样做正数或非负校验，`channels-lines/columns/blocks` 取整钳制；`parse-colors` 只保留 1..255 的整数项（非法串/符号/浮点/越界项过滤为空表，不再把符号写进 ACI 组码 62）。布局 0-8（`dim-leader.lsp` 的 0-6、`chip.lsp` 的 7、`channels.lsp` 的 8）全部改用校验后的 `cfg-gap`，彻底消除 `gap ≤ 0` 的除零路径。原记录：`gap` 传 0/负数 → `rowPitch`/`levelH` 变 0 → `fix(/ x 0)` 抛错（:754/:903/:943）。`columns`/`zones` 传 0、`leader-colors` 传非法串同样无保护。
- **N10 版本与描述未跟功能走（P2，0.3h）**：`pkg.lsp` 仍 `0.0.1`，`:DESCRIPTION` 只提"自动分层"，未提 9 种布局 / 16 项配置 / 通道布线零共线重叠。
- **N13 窄带里堆行必然交叉 —— 要根治得换布局范式（P1，待评估）**：N12 把交叉从 13700 压到 779（N17 订正后的口径），但剩下的 779 是结构性的：一条带宽 W、点 m、行距 p 时，单行最多放 `W/p` 个标签，剩下必须堆 `m·p/W` 行；第 r 行的引线要越过外层 0..r-1 行的泳道，交叉数约 `Σ_r (m/cap)·r`。本图竖臂 46×176 装 256 个标签 → 6 行，这个代价下界与"标签数/带宽"成正比。**可选路子**：(a) 对窄带允许**文字沿圆心局部主方向排布**（不强制带方向），代价是失去正交保证；(b) 把 `lane-gap` 调大、给深层行单独开更外侧的泳道走廊，让穿越发生在空白走廊而非泳道密集区；(c) 接受现状并在文档里给出"交叉数 ≈ f(标签数/带宽)"的经验式，让用户按点密度选布局。三者都需先量化再决定，**不建议现在做**。
- **N14 `dim-leader:grid-add` 漏插桶 —— 布局 0/4 全面失效（P0，已修）**：未提交的网格索引（I6/R4）里，`grid-add` 的**不越界分支只把新盒 append 到 `all` 扁平表，从未调用 `grid-put` 塞进桶**（`dim-leader.lsp:144`）。后果是 `box-hit-grid` 永远查不到已放置的盒 → 恒判"空位" → 每个标签都选中第一个候选（原始位置）→ 引线退化成 2.00 单位的短 stub、507 个标签几乎全压在一起。507 点实测：布局 0 盒重叠 **2675**、布局 4 **2637**（README 旧记载布局 0 约 203，即明显劣化）。**已修**为 `(dim-leader:lst-set (dim-leader:grid-put g b) 7 (cons b (nth 7 g)))`；修复后布局 0 盒重叠 **2675→39**、布局 4 **2637→0**，平均引线 2.3→51.7 / 2.0→44.0。
  - **两个教训**：(1) Python 镜像的 `grid_add` 里**有** `rows[j][i].append(b)`，即这次是 **LISP 错、Python 对** —— 与 N11 方向相反，说明"照抄镜像"和"跑一遍所有布局"都不可省；(2) 我上一轮只验了布局 8（不走网格路径）所以完全漏掉，**逐布局回归必须在合入前跑完**，这正是路线图"阶段 0 不做不能往下走"的现实例证。
- **N15 布局 3 二维分区有 370 处文字盒重叠（P1，0.5h 排查）**：507 点实测唯一一个盒重叠不为 0 的可用布局（0/1/2/4/5/7/8 全为 0）。疑因与 N14 同源 —— `layout-zone2d`(:991) 的空白矩形搜索只按 `obstacles` 初始化栅格，**没有把已放置的标签回填**，后放的标签可以压住先放的。**待验证**：若每放一个就把它回填进栅格（或直接查 `placed`），370 应能压到接近 0。建议与 N14 一起回归。
- **N16 布局 6 应从菜单摘掉或加显式确认（P1，0.3h）**：实测 5 个点即跑不完并阻塞 CAD 十余分钟（§7.4）。它挂在菜单第 6 项，意味着用户一次误点就要等 CAD 假死。建议 `menu-items` 排除 6，或在 `run-layout` 里对 6 加 `(initget "布局6极慢，确认继续?")`。**这是可用性问题，优先级高于其代码质量。**
- **N17 引线交叉数的度量本身有 bug，所有历史数据虚高 2~5 倍（已修）**：原计数函数只把"同向共线"判掉，**其余情况一律 return True**，于是**两条 y 不同的水平引线段（永不相交）被误计为交叉**。507 点实测对比：布局 7 被虚报成 14432（实为 2959，5 倍）、布局 3 虚报 48771（实为 21955）、布局 1 虚报 45259（实为 35899）。正确口径是"**一横一竖相交**才算，T 形相接算，共线重叠与平行都不算"。
  - **结论未变**：布局 8 仍是最优，且改进幅度比原先报的更大（旧默认 13700 → 新默认 779，**−94%**，原报 −93%）。排序也微调：正确的是 L8 779 < L0 2395 < L4 2675 < L7 2959 < L2 4257 < L3 21955 < L5 25408 < L1 35899 —— **布局 7 实为第三好（2959）而非最差**，原先被虚高数据误导。
  - 已在新工具 `verify_layouts.py` 里改正，并加 `_selftest()` 锁住 8 个语义用例（X 形/T 形/平行/共线/端点相接），改动度量代码后必须先跑它。
- **N11 Python 镜像的 `ch_isotonic`(PAVA) 有 bug —— LISP 版一直是对的（已修）**：`layouts_py.py` 先 `blocks = [[x,1] for x in v]` 建好全部块，再 `for x in v:` 回头扫，合并只发生在**末尾两块**，中间的违例永远发现不了 → 输出间距可小到 0.003（pitch=4），标签互相压字。LISP 版（`channels.lsp:219-225`）是"逐个 append 并向左连级合并"，正确。**后果**：此前所有用 Python 镜像做的布局 8 质量分析（引线交叉数、盒重叠数）都是在测一个 LISP 根本不会产生的算法，据此得出的结论不可用。已按 LISP 修正镜像（`layouts_py.py:1080`）。**教训：镜像必须双向核对，不能只照抄 LISP 表面结构。**
- **N12 布局 8「零共线重叠」被当成了「不交叉」（P0，1.2h，已修）**：文档与 PLAN 一直只报"共线重叠 0 / 穿越文字盒 263→38"，从未报**引线交叉**数。实测 507 点：改前交叉 **13700** 处。根因是 `ch-band-v`/`ch-band-h` 把 PAVA 结果夹到**整条带**的 `minY/maxY`（`ch-band-v` 原来如此，`ch-band-h` 原来根本不夹），而一行 44 个点的 PAVA 最小跨度是 172、该行自身只跨 39，于是这行标签被摊到全带 176 单位上，引线要纵穿 130+ 单位、横切其余各行泳道。改为夹到**本行自己的**点范围后（整体平移，不破坏保序与最小行距）：交叉 **13700→779（−94%）**、穿文字盒 **497→19（−96%）**、盒重叠仍 **0**、耗时 20→12 ms、平均引线 224.8→221.6。`channels-blocks` 默认随之由 10 改为 0（分块路径被完全支配）。

- **N18 面板里看不到本包那一组（P2，0.2h）**：菜单项是运行时用 `dim-leader:menu-items`
  的 `foreach` + `cons` 拼出来的（`dim-leader.lsp:1409-1428`），而服务端面板
  （`palette.html` ← `server/lib/biz/menu-scan.lisp`）对源码**静态扫** `@:add-menu(s)`，
  所以「圆心引线标注」那 9 项在面板里没有（CAD 内菜单正常，全仓就本包这一例）。要进
  面板就把 9 项写成**字面量**（集中在 `menus.lsp`，`*layout-names*` 由它派生或注释
  「两处同步」）；可顺带处理 N16（布局 6 从菜单摘掉）。其余包不要照抄现在的动态写法。

## 4. 改进（IMPROVE）

- ~~**I1 `text-width` 未定义**~~ **已修** —— `dim-leader:text-fallback-width`（:611），7 处调用已替换。
- ~~**I2 找不到空位也强行落位**~~ **代码已改（未提交）** —— 加 `free` 标志 + `*unplaced*` 计数，**待 CAD 实测**。
- **I3 图层语义与实现不符（P0，0.8h）**：配置 :11 写"为空时用图元原图层"，但 `make-polyline`(:1305) 在 layer 为空时省略组码 8 → 引线落 CLAYER。应取文本的 `(assoc 8 dat)` 传入，并加 `tblsearch "LAYER"` 存在性 + 锁定校验（at-dim:41 先例）。
- ~~**I4 障碍盒忽略对齐与非 0/90° 旋转（P0，1.5h）**~~ **✅ 已完成（2026-12-27）**：`dim-leader:text-box` 已改为官方 TBOX2 公式 —— 取 `textbox` 相对组码 10 的局部盒，按组码 50 旋转四角后平移到组码 10，取轴对齐外接盒；支持任意旋转角与 72/73 对齐，`textbox` 不可用时按估算宽高构造局部盒再走同一变换，返回值契约仍为 `(bl br bb bt)`。以下为原实测依据：`text-box`(:626) 假定 72=0/73=0。**已在 CAD 上确认，并已验证修法**（见下）。实测样本（`高程点图_局部.dwg`，布局 8 落图后）：
  - `72=0 / 73=2`：CAD 的 `textbox` 给的是**相对组码 10** 的局部盒 `((0,0,0) (w,h,0))`，而 10 落在基线、11 落在字高中央，故 `11.y ± h/2` 恰好等于 `10.y .. 10.y+h` —— 这种情形 `text-box` **是对的**。
  - `72=1(居中) / 50=π/2(竖排)`：`text-box` 返回 `(6975.44 6978.44 3275.92 3296.57)`，真实应为 y `3265.60..3286.25` —— **沿文字长向偏了半个字长（10.3）**。用该盒做避让会让布局 0-4 在竖排居中文字旁边算错空位。
  - **修法已验证**：按 `world = p10 + R(50)·localOffset` 变换。同一样本 `p10=(6978.44,3265.60)`、`local=((0,0),(20.65,3))`、`R(90°)` → 角点 `(6978.44,3265.60)` 与 `(6975.44,3286.25)`，与推导一致。这正是 I4 原定的 TBOX2 公式，现在有实测背书。
- ~~**I5 无 `*error*` / 无 undo 组 / 无回滚（P0，1.5h）**~~ **✅ 已完成（2026-12-27）**：`dim-leader:run` 外层安装 `*error*` 处理器并在正常/异常退出时恢复；写图集中到 `dim-leader:commit`，以 `(command "_.UNDO" "Begin"/"End")` 包裹；写前用 `dim-leader:layer-error` 预检目标图层（不存在/锁定则整批不落图并报错）；每条文字先用 `snapshot-text` 保存 10/11/50/72/73 原值，`vl-catch-all` 包裹写入，单条失败回滚该条、不可预期异常整批回滚（恢复文字原属性 + `entdel` 已建引线）；`place-text`/`place-text-j`/`make-polyline` 检查 `entmod`/`entmake` 结果，`生成引线: N 条` 只计成功数并另报失败数。原记录：`run` 边算边写；图层锁定/不存在时 `entmod`/`entmake` 静默失败，但 `nlead` 仍自增(:1388) → 提示语虚高。应拆成先算后写 + 保存原始 10/11/50/72/73 供回滚 + `vl-catch-all` 包裹 + 成功/失败分别计数。依赖 R6。
- ~~**I6 布局热路径无空间预筛**~~ **代码已改（未提交）** —— 网格索引已接，**待实测**。
- ~~**I7 兜底落位产生退化折线（P1，0.3h）**~~ **✅ 已完成（2026-12-28）**：`dim-leader:make-polyline` 先 `dedupe-pts`，有效顶点少于 2 个直接返回 nil 不创建退化折线；写图事务对单条失败回滚文字并计入失败数，不再虚增 `nlead`。原记录：布局 6 无路时把锚点设成圆心 → `dedupe-pts` 后只剩 1 顶点，`make-polyline` 的 `(length pts)` 不足 2，`entmake` 返回 nil 但 `nlead` 仍自增。
- ~~**I8 走廊后处理无条件执行（P1，0.5h）**~~ **✅ 已完成（2026-12-28）**：布局 0 的走廊后处理整段挂到 `avoid-leader=1` 下，关闭时跳过 `boxes` 构造与全表 `route-cross` 评分，直接输出默认最短折线。原记录：:851-868 每标签试 5 条走廊 × 全量 `placed`，应挂到 `avoid-leader` 开关下（与 N2 同处一并改）。
- ~~**I9 选了 MTEXT 却丢弃（P1，0.1h）**~~ **✅ 已完成（2026-12-28）**：`match-texts` 的 `ssget` 过滤串由 `"TEXT,MTEXT"` 改为 `"TEXT"`，不再为最终丢弃的 MTEXT 白做 `entget`（真支持留给 F5）。原记录：:686 `ssget "TEXT,MTEXT"`，:692 只留 `"TEXT"` → 白做 entget。过滤串改 `"TEXT"`（F5 再考虑真支持）。
- ~~**I10 静默丢标签 / 静默回退（P1，0.3h）**~~ **✅ 已完成（2026-12-28）**：分区表格顶带改为包含上边界（`<= b1` 带浮点容差），`cy = yTop` 的标签不再丢带；布局 3 无空白矩形回退 `(0 0)`、无空闲通道回退 `jc` 行，布局 4 无候选回退 `(cx cy)`，统一通过 `dim-leader:note-unplaced` 计入 `*unplaced*` 并在 `run` 末尾提示。原记录：:475 附近 `(>= cy b0) (< cy b1)` 使 cy 恰等 yTop 的项无带可归；:591 回退 (0,0)、:631 回退 `jc`、布局 4 :1174 回退 `(cx cy)`，均可能压图且无提示。统一走 `*unplaced*` 计数。
- ~~**I11 走廊评分把自己算成穿越（P1，0.2h）**~~ **✅ 已完成（2026-12-28）**：走廊评分时按与 `res` 对齐的 `ownboxes` 排除当前标签自身盒，避免末点在自身盒内导致每条路线恒定 +1 并污染段数 tie-break。原记录：:364 的 `boxes` 含本标签盒，末点在盒内/边界（`pt-in-rect` 含边界）→ 每条路线恒定 +1，还污染 :377 的段数 tie-break。评分时排除自身。
- ~~**I12 中心判定静默丢弃 + 键碰撞（P1，0.5h）**~~ **✅ 已完成（2026-12-28）**：`center-key` 改为坐标 ×1e4 四舍五入的整数对字符串，相距 0.001 内的不同圆心不再撞键；`find-centers` 统计并提示因弧数不为 2 或不构成半圆而忽略的圆弧组数，不再静默丢弃。原记录：:667 要求恰好 2 条弧；`center-key`(:48) 只留 3 位小数，不同圆心可能撞键并被 :713 `member` 误判同一中心。键改整数对（`fix(* 1e4 x)`）或容差聚类。
- ~~**I13 数值边界（P1，0.3h）**~~ **✅ 已完成（2026-12-28，随 N9 合并）**：`gap ≤ 0` 路径随 N9 的 `cfg-gap` 统一消除；布局 0 的 `best` 候选元组读取前检查 `(length best) >= 15`，畸形或缺失时走 `note-unplaced` + 15 元素原位回退，不再对短表取 `(nth 14 best)`；`eval-place`/`eval-place-grid` 的 x 粗筛改用 `rec-bounds`（兼容 4 元盒记录），且仅当 `(length p) >= 12` 时才访问 4..11 组引线坐标；`layout-table-zone` 的 `nbands`、`layout-zone2d` 的 `nz` 入口兜底钳到 1..100，`layout-4dir`/`layout-lanes` 的质心除法防 `n=0`；`test.lsp` 补配置边界、非法颜色、4 元盒 `eval-place` 断言。原记录：见 N9。`gap ≤ 0` → `fix(/ … 0)`；`nth` 访问多元素元组无越界保护（:840 访问到索引 14）。

- **I14 lint 清理（P1，1.5h）**：**missing_doc 52 条**（dim-leader.lsp 49 + chip.lsp 3；channels.lsp 已清零）；undeclared 9 条（N3/N4/N5）；unused 13 条（`x0`、:991 的 `row/cc/zx0/zy0`、`route`、`obstacles`×3）；empty_catch 5 条；`c:dimleader`/`c:dl` 缺 `princ`；局部名首字母大写 `Cx/Cy/XR/XL/YU/YD`。
- ~~**I15 测试 dwg 混入包目录**~~ **✅ 已完成（2026-12-28）**：决策采纳 §10 建议 —— `高程点图_局部.dwg`（507 点真实测量底图）与 `test.dwg`（历史基准输入）**保留为受管测试资源并继续入库跟踪**，不移仓库根 `.tmp/`（被 `verify_layouts.py` / `bench_src.py` / `test_run.py` 直接引用，且 dwg 在本仓库是受管资源）。`.gitignore` 已覆盖 `dim-leader-*.dwg` / `test-L*.dwg` / `vltmp-*.dwg` / `*.dwl*` / `Drawing*.dwg` / `backup-*.dwg` / `data*.json` / `result_L*.json` 等实验产物，并用 `!test.dwg` / `!高程点图_局部.dwg` 明确列出保留项；包目录已无残留 `test.dwl` / `test.dwl2`（规则继续忽略）。新增 `check_assets.py` 离线校验：两份底图存在且已跟踪/未被忽略、生成物与锁文件样例命中忽略规则、目录无残留锁文件与多余未忽略 dwg。
- **I16 未用变量/参数（P2，0.5h）**：并入 I14。
- **I17 配置说明过期（P2，0.3h）**：:17 的布局列表已覆盖 0-8（已修）；但 `zones` 只作用于布局 2，布局 3 在 :1348 硬编码 3。
- **I18 命令别名（P2，0.1h）**：`c:dimleader` / `c:dl` 缺 `princ`（lint 2 条）；`dl` 与包名/命名空间不一致。
- **I19 文档与版本（P2，0.5h）**：README 已补齐（9 布局选型、16 配置、函数表、已知限制、A/B 实测对照）——**主体已完成**；版本号与 `pkg.lsp` 描述待随 N10 一起升，另需按 2.2 订正"布局 8 与既有文字零重叠"这一非保证性表述。
- ~~**I20 `setq_multiple` 批量治理（P2，2h）**~~ **✅ 已完成（2026-12-28）**：先评估仓级降级——lint 默认值本就是 `off`，仓库配置显式 `warn`，降级会掩盖 at-dim 等其他包的可读性问题且需跨包协调，结论是保留 `warn`、包内清理。用脚本把同一顺序父节点下相邻的 `(setq ...)` 兄弟合并为一个多对 `setq`（遵循 `isNonSequentialParent`：不碰 `if/and/or/while/repeat/foreach` 内非顺序位置；保留中间注释与缩进、超 200 列自动换行对齐），并简化合并后只剩单个 `setq` 的 `progn`。`dim-leader.lsp` 52 条、`chip.lsp` 7 条、`channels.lsp` 16 条全部清零（三文件 `setq_multiple` 0 条），无新增警告；lint 0 错误，警告 164→89（77+7+5）。原记录：全包 65 条。两条路：(a) 仓级 `atlisp-lint.json` 降级该规则（影响全仓，需协调）；(b) 本包手工拆 `setq`（约 2h，收益是顺带清掉一批隐式求值顺序依赖）。**建议先评估 (a)。**

## 5. 新功能（NEW）

- ~~**F1 选择范围 + 试运行（P1，2h）**~~ **✅ 已完成（2026-12-28）**：新增配置 `dim-leader:scope`（0 全图 / 1 当前空间按 `getvar "CTAB"` 过滤组码 410 / 2 当前选择集 `ssget "_I"`）与 `dim-leader:dry-run`；`find-centers`/`match-texts` 拆出 `find-centers-from`/`match-texts-from`/`scope-enames`，障碍物收集也走同一范围；新增 `dim-leader:compute`（只算不写，返回字符串键计划 alist）与 `dim-leader:run-options`/`execute` 的算图→预览→提交流水线；`dim-leader:preview` 仅用 `sssetfirst` 高亮候选文本 + `grvecs` 临时预览引线，不调用 `entmod`/`entmake`；试运行与正式运行共用同一 `compute` 结果保证逐点一致；补 `dim-leader:ai-run`/`ai-compute` 无交互入口与 `normalize-scope` 单测；保留 `find-centers`/`match-texts`/`run` 旧签名与默认全图行为。原记录：当前只能全图跑（3 次 `ssget "_X"`），大图既慢又难控。入口可选 当前选择集 / 当前空间 / 全图；加试运行（只高亮候选，不 entmod/entmake）。依赖 R6。
- **F2 引线落点规范化（P1，1.5h）**：末端直接落在文字插入点（:373/:430/:493/:633），压字且无水平着陆段。改为停在盒外 gap 处 + 水平着陆段。
- ~~**F3 配置对话框（P2，0.8h）**~~ **✅ 已完成（2026-12-28）**：新增 `dim-leader:setup`（菜单"参数设置…"改指向它）与自定义 DCL 配置对话框：顶部布局下拉，切换布局时按 `dim-leader:*config-specs*` 联动显示/隐藏专属项（columns/rotate/avoid-leader 仅布局 0，zones 仅布局 2，side-distance 仅布局 7，lane-gap/channels-lines/channels-columns/channels-blocks 仅布局 8，其余通用）；切换布局保留未保存编辑，确定后按运行时同一套校验规则写回并 `@::save-config`，取消不修改，异常清理临时 DCL 并恢复 `*error*`。提供 `dim-leader:setup-kernel` 复用 `(@::edit-config-dialog)` 预过滤查看全部配置（对话框创建失败时自动回退）；纯函数 `config-fields` / `layout-config-keys` / `config-format-value` / `config-parse-value` / `config-dialog-dcl-lines` 已纳入 `test.lsp` 断言。原记录：16 项配置只能手改 config。复用 `(@::edit-config-dialog)`（at-dim:33 先例），按布局联动显隐（columns/rotate 仅布局 0，zones 仅布局 2，lane-gap/channels-* 仅布局 8）。
- ~~**F4 圆心判定放宽（P2，1h）**~~ **✅ 已完成（2026-12-28）**：新增配置 `dim-leader:arc-count`（每个同半径圆所需半圆弧数，默认 2，`0`=任意 ≥2 条）与 `dim-leader:radius-tol`（同圆心圆弧按半径归组容差，默认 0.01），并接入配置对话框与 `config-parse-value` 校验；新增纯函数 `arc-radius`/`sort-by-radius`/`cluster-radii`/`arc-count-ok-p`/`arc-group-valid-p`，`find-centers-from` 改为按圆心分组后再按半径聚类，每个半径组满足弧数且全为半圆即认可，同心双圆（4 弧、两半径）可识别为同一圆心（去重），非法组仍计入忽略提示；`test.lsp` 补半径聚类/重复项保留/弧数规则/半圆弧组与配置解析断言，README 补配置与函数说明。原记录：:667 硬要求恰好 2 条半圆弧，同心双圆（4 弧）整组丢弃。
- ~~**F5 MTEXT 支持（P2，1.5h）**~~ **✅ 已完成（2026-12-28）**：TEXT 收集链路（`scope-enames`/`ss-enames`/`match-texts`/`compute`/`match-pairs`）扩展为同时收 `TEXT` 与 `MTEXT`；`match-texts-from` 按类型取锚点（TEXT 用 11/10，MTEXT 用 10，避免误把 MTEXT 方向向量 11 当插入点）；新增 `mtext-p`/`mtext-raw-string`/`mtext-plain-text`/`split-lines`/`text-rotation`/`text-anchor`/`text-attachment`/`mtext-extents`：拼接组码 3/1 并清理格式码、`\P` 转多行、按 71 附着点与 72 绘制方向（3/4 交换宽高）及 41/42/43 构造多行局部盒；`text-extents`/`text-metrics`/`text-box` 统一支持 MTEXT；落图 `place-text` 对 MTEXT 写 10/50 并同步方向向量 11、不改 72/73，`place-text-j` 将 hj/vj 映射为附着点 71；写图快照/回滚增加 71 组码；`text-string` 支持 MTEXT 纯文本（CSV/表格导出）。`test.lsp` 补 MTEXT 类型/锚点/旋转/附着点/格式清理/单行多行/附着点/方向盒单测，README 更新说明。原记录：当前静默丢弃（:692）。需处理 71/72 组码与多行盒。与 I9 配套。
- ~~**F6 标注表导出（P2，2h）**~~ **✅ 已完成（2026-12-28）**：新增 `dim-leader:annotation-header` / `coord-str` / `text-string` / `pair-row` / `annotation-rows` 生成 `(序号 圆心X 圆心Y 文本)` 行表；`dim-leader:csv-escape` / `csv-line` / `csv-lines` / `write-csv-file` 实现 CSV 导出（含逗号/引号/换行转义，`dim-leader:export-csv` 返回文件路径）；`dim-leader:matched->table` / `export-table` 懒加载 `table:*` 并调用 `table:make` 生成 CAD 表格（返回表格 ename，缺库或失败只 `princ` 返回 nil）；新增无交互 AI 入口 `dim-leader:ai-export`（`scope` + 插入点 `pt` + CSV 路径，至少给一个，返回 `count/rows/csv/table` 字符串键 alist）；导出经 `dim-leader:match-pairs` 只识别匹配，不计算布局、不写已有图形、不弹模态框。`test.lsp` 补行构造/坐标格式/CSV 转义/表头等纯函数断言，README 补导出说明与 AI 调用表。原记录：把 (圆心, 文本) 成对结果落成表格/CSV（`table:make`）。
- ~~**F7 L 形通道布线器（引线零重叠）**~~ **已实现为布局 8**（`channels.lsp`，配置 `layout=8`）：四带 + 每带 left-edge 独占泳道。验收项已达成：共线重叠 0、文字盒重叠 0、正交、507 点 3.4 s。**2026-09 补测引线交叉数并修掉主因（N12）**：13700 → 779。
- **F8 布局结果导出/复用（P2，1.5h，与 R6 同批做）**：把 `laid` 序列化成 alist 表（可存文件），支持"只算不画 → 人工微调 → 再提交"。`apply.py` 已在做 Python 侧等价物，可作格式参考。

## 6. 重构（REFACTOR）

- ~~**R1 抽 `dim-leader:text-metrics`（P0，1h）**~~ **✅ 已完成（2026-12-27）**：新增 `dim-leader:text-extents`（唯一 `textbox` 兜底局部盒入口，`text-box` 也改为复用）与 `dim-leader:text-metrics ent` → `(rx ry w h layer rot)`，9 种布局（`dim-leader.lsp` 的 0/1/2/3/4/5/6、`chip.lsp` 的 7、`channels.lsp` 的 8）全部改为调用该函数，删掉逐布局复制的 11/10 + 40 + 41 + `textbox` 兜底片段；`text-box` 的 TBOX2 与 I1 兜底由此收敛到 `text-extents`/`text-metrics`，外部返回值契约不变。原记录：取 11/10 + 40 + 41 + `textbox` 兜底的同一段逻辑在 :626-643、:736-753、:875-891、:927-942、:991-1010、:1129-1148、:1191-1210 共 7 处复制。抽 `(dim-leader:text-metrics ent)` → `(rx ry w h layer rot ...)`，6 个布局各减约 15 行，并把 I1 兜底与 I4 的 TBOX2 修正收敛到唯一一处。**这是 I4 的前置。**
- ~~**R2 统一布局结果契约（P1，1.5h）**~~ **✅ 已完成（2026-12-28）**：9 种布局输出统一为 8 元素 `(圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)`，布局 0/1/2/3 补 `hj=0 vj=0`；契约写死在 `dim-leader.lsp` 文件头；`compute` 计划 alist 增加 `layout` 键，`write-item`/`commit`/`run-options` 按布局编号显式分派 `place-text` / `place-text-j`（新增 `dim-leader:layout-align-p`），去掉 `(if (nth 7 r) …)` 与 `(if (nth 7 r) (nth 7 r) (nth 5 r))` 隐式判别；`preview` 直接从第 7 项取折线；`test.lsp` 补 `layout-align-p` 单测，README 补契约说明。既有写图行为兼容：0-3 仍保留文字原 72/73。
- **R3 布局拆分 + 名称注册表（P2，2.5h）**：9 种布局散在 3 个文件靠魔数 0-8 选择。拆为 `dim-leader-layout-N.lsp`（同步改 pkg.lsp `:FILES`），配置改填名字，`*layout-names*` 与分派表合一。
- ~~**R4 障碍集空间索引**~~ **代码已改（未提交）** —— 均匀网格已实现于 :67-173；N1 已接入（`eval-place-grid`），N2 是同一索引剩余的一处接入点。
- ~~**R5 纯几何核心可测化（P1，3h）**~~ **✅ 已完成（2026-12-28）**：新增 `dim-leader/test.lsp`（CAD 内 `(load ".../test.lsp")` 后执行 `(dim-leader:test-run)`），覆盖 box / seg / route / grid / chip / ch-* 及 `eval-place` 与 `eval-place-grid` 等价性等 100+ 条断言；参照 `base/test.lsp` 用 `push-var`/`pop-var` 保存恢复系统变量，不 `entmod`/`entmake`、不读写图形数据库；真机 AutoCAD 临时文档实测返回 `T`（全部通过），`atlisp-lint --only-errors` 0 错误。原记录：纯函数（box/seg/route/grid/ch-*）补单测，参照 `base/test.lsp` 的 `push-var`/`pop-var` 写法；语法层用 `atlisp-lint --sbcl`。**先补测试再动布局**——这是后续所有几何改动的安全网。
- ~~**R6 算图与写图分离（P1，1.5h）**~~ **✅ 已完成（2026-12-28，随 F1 落地）**：`run-options`/`execute` 拆成 `compute`（纯计算返回计划 alist）→ `preview`（试运行/预览）→ `commit`（写图事务，含 I5 回滚）；`run` 保留旧入口与返回 nil 契约。原记录：`run` 拆成 计算布局 → 预览/确认 → 提交写图。为 F1 试运行、F8 导出、I5 回滚提供落点。

## 7. 验证

### 7.1 静态

```
node ../atlisp-lint/bin/atlisp-lint --file dim-leader.lsp   # 逐文件
./validate-all.sh dim-leader                                   # 仓库根，整包
```

基线 0 错误 / 149 警告 / 199 信息（见 2.3）。目标：missing_doc 清零、unused/undeclared 清零；`setq_multiple` 按 I20 结论处理。

### 7.2 CAD 实测（本包无测试 runner，新功能/逻辑改动必做）

- 准备：`@I dim-leader` 安装 → `(@:package-install "dim-leader")`
- 底图：`高程点图_局部.dwg`（507 点真实测量图）/ `test.dwg`
- 回归重点：I2（`*unplaced*` 计数）、I3（引线图层）、I4（盒计算）、I5（失败计数）、I7（退化折线）、网格改动前后布局 0/4 的耗时与 `box_overlap`
- 布局 8 专项：`box_overlap=0 / leader_collinear=0 / non_orth=0` 不得回退

### 7.4 逐布局实测基线（2026-09-29，192.168.1.53 / AutoCAD 24.1s）

底图 `高程点图_局部.dwg` 507 点，探针只算不写、导出 `laid` 记录由本机 Python 复算质量指标。
耗时为 CAD 内 `MILLISECS` 的布局阶段（不含识别/匹配/障碍收集）。

| 布局 | n | 布局ms | 平均引线 | 折点 | 引线交叉 | 穿文字盒 | 盒重叠 |
|---|---:|---:|---:|---:|---:|---:|---:|
| 0 本地错开 | 507 | 4469 | 51.7 | 394 | 2395 | 2230 | 39 |
| 1 右侧表格 | 507 | 16 | 250.8 | 1521 | 35899 | 1180 | 0 |
| 2 分区表格 | 507 | 16 | 189.6 | 1521 | 4257 | 2069 | 0 |
| 3 二维分区 | 507 | 375 | 229.5 | 1521 | 21955 | 0 | **370** |
| 4 四向 | 507 | 594 | 44.0 | 0 | 2675 | 2279 | 0 |
| 5 分向轨道 | 507 | 32 | 252.1 | 1521 | 25408 | 0 | 0 |
| 6 芯片式 | 5 | **超时** | — | — | — | — | — |
| 7 紧凑双侧 | 507 | 156 | 299.1 | 1014 | 2959 | 0 | 0 |
| **8 通道布线** | 507 | **203** | 221.6 | 990 | **779** | **19** | **0** |

读数：

- **布局 8 在"引线交叉 / 穿文字盒 / 盒重叠"三项上全面最优**，是唯一三项都接近 0 的（除布局 5/7 的穿盒与盒重叠为 0，但交叉上万）。README 里"零共线重叠"只保证共线，这张表才反映真实观感。
- **布局 0/4 的耗时包含大量"找不到空位"的兜底**（穿盒 2230/2279 即为证），不是引线质量好；`README` 已知限制里那条"布局 0 找不到空位仍落位"仍成立，盒重叠 39 处即 `*unplaced*` 的代价。
- **布局 3 二维分区有 370 处盒重叠**，是唯一在盒重叠上不为 0 的可用布局，**待查**（新增条目，见 N15）。
- **布局 6 实测不可用**：507 点外推无意义；即使只喂 **5 个点**也跑不完（MCP `cad.stallTimeout` 30 s，CAD 随后阻塞约 10 分钟需人工恢复）。README 记的"4 个点 2.2 s"已不成立或只适用于极简场景。**建议直接从菜单里摘掉，或改成需要显式确认才运行**。
- 布局 0/4 的 Python 镜像与 LISP 实测吻合（镜像 avg_len 50.4/44.0 vs CAD 51.7/44.0），说明 N11 修正后的镜像可信。

### 7.5 CAD 环境注意事项（本次踩到的坑）

- 这台 CAD 的 `entget` 把 LWPOLYLINE 的组码 10 返回成**重复的 `(10 x y)`**（不是嵌套表），`(cdr (assoc 10 d))` 只能取到第一个顶点。要拿全部顶点必须遍历整个 entget 收集所有组码 10。`verify_dwg.py` 走 ezdxf 不受影响。
- 组码 50 在本 CAD 以**弧度**计（`place-text` 按此写入，90° 写 `pi/2`）。
- `open_dwg` 会重置 LISP 环境，重新 `load` 包源码后才能继续用。
- 长任务会触发 `cad.stallTimeout`（≈30 s）并进入冷却，之后连 `(getvar "DWGNAME")` 都会失败；冷却结束还会出现 `Worker reset`。**布局 6 这类不受控任务不要在生产图上试。**

### 7.3 工具链（包内 Python，勿删）

| 脚本 | 作用 |
|---|---|
| `bench_src.py` | `dwg2dxf`+`ezdxf` 从真实图抽圆心/文本 → `bench_src.json` |
| `bench_data.py` / `bench_data_est.py` | 从 CAD 抽布局输入（宽度用 CAD 的 `textbox`）→ `data.json`；`--current` 用当前图纸 |
| `bench_scene.py` | CAD 内 `entmakex` 重建基准场景 |
| `bench_ab.py` | CAD 内逐布局测 AutoLISP 耗时（min of 3） |
| `layouts_py.py` | 9 种布局的 Python 逐句实现（**已含未提交的网格对照实现**），测耗时与规模曲线 |
| `test_run.py` | 对指定 dwg 跑识别+布局计时+写图 |
| `dump_result.py` | 导出运行结果（文本盒 + 引线折点）→ `result_L*.json` |
| `verify_dwg.py` / `verify.py` | 用 ezdxf 独立校验输出图，不依赖包内代码 |
| **`verify_layouts.py`** | **逐布局写图 + 独立校验**（新增）：跑一遍各布局 → 落盘 → 本机 `dwg2dxf`+`ezdxf` 读文件验几何（引线数/正交/退化/起点唯一/交叉数/平均引长），校验通过才落到 `dim-leader-L<N>.dwg`。`--verify-only` 只校验已有文件不碰 CAD |
| `apply.py` | 把 Python 布局结果写回 DWG（移动文本 + 建引线） |
| `extract.py` / `check_cad.py` | 数据抽取 / 括号配平 + 结果回灌辅助 |
| `chip_layout.py` / `channels_layout.py` | 布局 7 / 8 的 Python 参考实现（`--optimize` 做 Y 向折线降交叉） |
| `mcp_client.py` | atlisp-mcp 客户端封装（`eval_lisp` / `lisp_check`） |

## 8. 路线图（建议执行顺序）

### 阶段 0 · 收口未提交改动（≈5.4h）— 前置，不做不能往下走

1. N3/N4/N5 卫生修（局部变量入表、全局 reset 归位）
2. **N14 `grid-add` 漏插桶（已修）** —— 逐布局回归才发现；详见 N14
3. 在 `高程点图_局部.dwg` 上装包跑**全部 9 个布局**（不是只跑 8），确认不崩、结果合理
4. `bench_ab.py` 重测耗时，`verify_dwg.py` 复核 `box_overlap` → 填回 README 基准表
5. 通过后单独提交（`perf: 布局 0/4 碰撞检测改走均匀网格索引`），不与后续改动混在一个 commit

**验收**：9 个布局逐个出结果且盒重叠达标；布局 0 在 507 点上从"单次 >30 s"降到可测区间；`*unplaced*` 提示数字与 `box_overlap` 自洽。

**2026-09-29 状态**：第 2、3 步已做（CAD 实测见 §7.4），布局 0/4/8 均已复测通过；布局 6 实测不可用（见 §7.4）。第 1、4、5 步未做。

### 阶段 1 · 写图安全（P0，≈4.5h）— 出错不损坏图纸

先做 R6（1.5h，算图/写图分离），它同时是 I5 与 F1 的落点；再做 I5（1.5h）、I3（0.8h）、N9+I13（0.6h 合并做）、N8（0.1h）。

**验收**：图层锁定/不存在时报错并回滚，`生成引线: N 条` 只计成功数；`layer` 留空时引线落在文字原图层；`gap=0` 不再抛除零错。

### 阶段 2 · 文本几何正确性（P0，≈2.5h）

~~先 R1（1h，抽 `text-metrics`），再做 I4（1.5h，TBOX2 公式 + 72/73）。I4 必须在 R1 之后，否则要在 7 处各改一遍。~~ **R1 ✅ 已完成（2026-12-27），I4 ✅ 已完成。**

**验收**：在测试图上放一个 72=1（居中）和一个 50≠0/90 的 TEXT，`text-box` 返回的盒与 CAD 显示的包围盒重合（截图比对 ±1 mm）。

### 阶段 3 · 性能收尾（P1，≈4.5h）

~~R5（3h 里先做 grid/box/seg 三组单测）~~ **✅ 已完成（`dim-leader/test.lsp` + `(dim-leader:test-run)`）** → N1（0.5h `eval-place` 走网格）→ N2 + I8（0.5h `route-cross` 走网格 + 挂 `avoid-leader` 开关）→ 补测 9 布局规模曲线（n = 200/500/1000/2000）→ 更新 README 基准表。

**验收**：9 种布局在 1000 点下全部 < 2 s；曲线斜率 ≤ n^1.5。

### 阶段 4 · 能力扩展（P1，≈7h）

R6 ✅ 已完成 → F1 ✅ 已完成（选择范围 + 试运行）、F2（1.5h 引线着陆段）、N7（2h 布局 5/7/8 接 obstacles 或明确文档化）。

**验收**：试运行不产生任何 `entmod`/`entmake`；试运行结果与正式运行逐点一致；布局 5/7/8 在含既有文字的图上重叠数有明确数字并写进 README。

### 阶段 5 · 结构与文档（P2，≈19h）

R2 ✅ 已完成 → R3（2.5h 布局拆分 + 名称注册表）→ I14（1.5h lint 清零）→ I20 评估 → N10 + I19（0.8h 版本/描述/文档）→ I15 残留 dwg 归置决策。

**验收**：lint 0 错误 0 警告（或仅剩已定级的 `setq_multiple`）；`dim-leader:layout` 可填名字；9 个布局各在一个文件里。

## 9. 优先级与工作量汇总

| 条目 | 优先级 | 预估 | 阶段 | 备注 |
|---|---|---|---|---|
| I1 text-width 兜底 | — | — | 已完成 | 7 处已收敛 |
| I2 找不到空位仍落位 | P0 | 0.3h | 0 | 代码已改，待实测 |
| I6 box-hit 空间预筛 | P0 | 0.5h | 0 | 代码已改，待实测 |
| R4 障碍集空间索引 | P0 | 2.5h | 0 | 代码已改，待实测 |
| ~~N3 全局裸 setq~~ | — | — | 已完成 | ✅ `*chip-error*`/`*unplaced*` 重置集中到 `dim-leader:run`，移除函数体裸 setq 并修复 `*unplaced*` 计数顺序 |
| N4/N5 局部变量未声明 | P1 | 0.2h | 0 | — |
| ~~R6 算图/写图分离~~ | — | — | 已完成 | ✅ `compute`/`preview`/`commit` 流水线（随 F1 落地） |
| ~~I5 error/回滚/失败计数~~ | — | — | 已完成 | ✅ `*error*` + UNDO 组 + 快照回滚 + 图层预检 + 成功/失败计数 |
| I3 图层语义 + 校验 | P0 | 0.8h | 1 | 需 CAD 实测 |
| ~~N9+I13 数值边界~~ | — | — | 已完成 | ✅ 配置校验入口（gap/columns/zones/layout/colors 等）+ 布局元组/nth 越界保护，含单测 |
| ~~N8 ssget 泄漏~~ | — | — | 已完成 | ✅ 三处 `ssget` 用完 `(setq ss/sst nil)` 释放；lint 误按不存在的 `ssset` 计数，已注明豁免 |
| ~~R1 text-metrics~~ | — | — | 已完成 | ✅ 抽 `text-extents`/`text-metrics`，9 布局复用、减重复块约 90 行 |
| ~~I4 盒计算 + 72/73~~ | — | — | 已完成 | ✅ 官方 TBOX2 公式，支持任意旋转与 72/73 |
| ~~R5 纯核心单测~~ | — | — | 已完成 | ✅ 新增 `dim-leader/test.lsp`，`(dim-leader:test-run)` 覆盖 box/seg/route/grid/chip/ch-* 及网格/全表 `eval-place` 等价性，CAD 实测全通过 |
| ~~N1 eval-place 走网格~~ | — | — | 已完成 | ✅ 新增 `eval-place-grid` + 记录联合包围盒分桶，布局 0 `avoid-leader=1` 改走网格，离线 500 组等价校验 0 差异 |
| N2+I8 route-cross 走网格 | P1 | 1.0h | 3 | — |
| ~~F1 选择范围+试运行~~ | — | — | 已完成 | ✅ `scope` 0/1/2 + `dry-run`，`compute`/`preview` 不写图，含 AI 入口与单测 |
| F2 引线着陆段 | P1 | 1.5h | 4 | — |
| N7 布局 5/7/8 obstacles | P1 | 2.0h | 4 | 含文档化分支 |
| ~~R2 统一结果契约~~ | — | — | 已完成 | ✅ 9 布局统一 8 元素契约，文件头写死 + `layout` 显式分派，0-3 写图保留原对齐 |
| I14 lint 清理 | P1 | 1.5h | 5 | 52 missing_doc 为主 |
| R3 布局拆分/注册表 | P2 | 2.5h | 5 | 同步改 pkg.lsp `:FILES` |
| ~~I20 setq_multiple 治理~~ | — | — | 已完成 | ✅ 评估结论保留 warn；包内合并相邻 `setq` 清零 75 条并清理新 `redundant_progn`，三文件 `setq_multiple` 0 条、无新增警告 |
| N10+I19 版本/描述/文档 | P2 | 0.8h | 5 | — |
| ~~I15 残留 dwg 归置~~ | — | — | 已完成 | ✅ 两份真实底图保留为受管资源，`.gitignore` 显式列出 + `check_assets.py` 校验 |
| ~~I7-I12 正确性小修~~ | — | — | 已完成 | ✅ 退化折线防护/走廊挂开关/MTEXT 过滤/回退计数/评分子盒排除/圆心键精度与忽略提示 |
| I16-I18 清理 | P2 | 0.9h | 5 | 并入 I14 |
| ~~F3 配置对话框~~ | — | — | 已完成 | ✅ `dim-leader:setup` 布局联动显隐 DCL 对话框 + 同规校验保存 + `setup-kernel` 内核对话框回退，含纯函数单测 |
| ~~F4 圆心判定放宽~~ | — | — | 已完成 | ✅ `arc-count`/`radius-tol` 可配 + 按半径聚类识别同心多圆，含纯函数单测 |
| ~~F5 MTEXT 支持~~ | — | — | 已完成 | ✅ 含 I9：MTEXT 匹配/多行盒（71/72）/落图/回滚与纯函数单测 |
| ~~F6 标注表导出~~ | — | — | 已完成 | ✅ CSV（转义/路径校验）+ `table:make` CAD 表格 + `ai-export` 无交互入口，含纯函数单测 |
| F8 结果导出/复用 | P2 | 1.5h | 4 | 与 R6 同批 |
| I7 L 形通道布线器 | — | — | 已完成 | 实现为布局 8 |

**合计 ≈ 43h**（I1/F7 已完成；I2/I6/R4 代码已完成待实测）。
按阶段：**阶段 0 ≈ 5.4h**、**阶段 1 ≈ 4.5h**、**阶段 2 ≈ 2.5h**、**阶段 3 ≈ 4.5h**、**阶段 4 ≈ 7h**、**阶段 5 ≈ 19h**。
**P0 小计 ≈ 10.2h**（I2/I6/R4 待实测 3.3h + I3/I4/I5/R1 4.8h + N3 0.1h + 阶段 0 的实测工时）。
建议先把**阶段 0-2 连续做完（约 12.4h）**：这批全是"图纸可能被改坏 / 盒算错 / 跑不动"的问题，做完后本包才具备继续叠功能的地基；阶段 3-5 按排期取。

## 10. 风险与开放问题

- **网格索引的实测风险**：`grid-put` 用 `lst-set` 整体重建桶行（O(nx) 每次），网格较密时 `make-grid` 会有可见开销；`grid-add` 越界时按 50% 余量重建，实测若频繁重建会退化。阶段 0 必须实测确认，必要时改增量桶（桶改可变 list + 头插）。
- **I4 的正确性依赖 CAD 行为**：`textbox` 返回的局部偏移在不同 CAD（GStarCAD / BricsCAD / ZWCAD）语义可能不同，阶段 2 需至少在主 CAD 验证并在 README 标注适用面。
- **I15 的 dwg 归置已决策（2026-12-28）**：本仓库 dwg 是受管资源（27 个已跟踪），`高程点图_局部.dwg` / `test.dwg` 既是测试输入也是基准来源，移走会让 `bench_*` / `test_run.py` / `verify_layouts.py` 的默认路径失效。**决定保留并继续跟踪**，`.gitignore` 明确列出保留项并忽略其余实验产物，`check_assets.py` 作为离线门禁；若日后要瘦身仓库，需同步修改这几个脚本的默认路径。
- **阶段 5 的 R3 改动面大**：拆文件要同步 `pkg.lsp` `:FILES` 与编译产物，建议单独 commit 并在 `dev-tools` 里跑一次 `@::compile-package` 验证。
- **阶段 5 的 R3 改动面大**：拆文件要同步 `pkg.lsp` `:FILES` 与编译产物，建议单独 commit 并在 `dev-tools` 里跑一次 `@::compile-package` 验证。
- **无自动化回归**：本包所有质量门都靠人跑 CAD。若 R5 单测做完，建议再加一个 `verify_dwg.py` 驱动的固定场景（固定 data.json → 跑布局 → 校验 box_overlap/共线/耗时上限），让改动前后可比。

## 11. 附录：布局 6/7/8 设计要点与已否掉的方案

> 从旧版 PLAN 保留。这部分是**试错结论**，避免后来者重走；改布局前先读。

### 11.1 布局 6（芯片式左右分区）

- 按圆心 X 均值分左右两组；各自按 Y 升序，按纵向可容纳行数 `rowCap` 分列，列距 `maxw+gap`、行距 `maxh+gap`。
- 右侧文本左对齐(hj=0)、锚点 `edge+col*colPitch`；左侧右对齐(hj=2)、锚点 `edge-col*colPitch`；垂直居中(vj=2)。文字盒整体位于全部圆心/障碍之外，天然不压图元。
- 引线：正交通道搜索，候选通道来自 文本盒边缘/圆心/终点 展开的 x、y 值 + 上下轨道；代价 = 路径长度 + 折弯惩罚；已布引线按 `clearance` 膨胀为 keepout 递增避让。
- 硬校验：`routes-valid-p` 复核 引线×文字盒、引线×引线 均不相交；任一失败则整批不落图，错误写入 `dim-leader:*chip-error*`。
- **代价**：约 n^1.7。4 个点 2.2 s（LISP）/ 6.3 s（Python），16 个点 188 s，507 点外推约 14 小时。**大图不可用**，README 已标为"仅小图"。

### 11.2 布局 7（紧凑双侧，chip.lsp）

- 圆心按 X 对半分配左右（数量接近）；每侧按 Y 中位数分上/下两组，文字带绕点群中心 Y 居中。
- 文字独占行、K 列交错；行距=字高+gap、列距=字宽+gap；3 段正交引线 `圆心 →(横) lane →(竖) ty →(横) 文字内缘`。
- 每条引线独占 lane（lane 按序分配），故引线共线重叠极少；`dim-leader:side-distance` 控制走廊宽度。
- 引线颜色循环：`dim-leader:leader-colors`（ACI 空格分隔），`run` 对生成的 LWPOLYLINE 逐个 `entmod 62`。
- Python 参考：`chip_layout.py`（`--optimize` 做 Y 向折线降交叉）。

### 11.3 布局 8（通道布线，channels.lsp，F7 落地）

> 2026-09 更新：分块模式（`channels-blocks>=2`）**已降级为非默认**，原因见 N12 —— 不分块路径在交叉、穿盒、耗时三项上全面更优。以下分块机制说明保留，便于日后重估。

- 圆心按到点群外接矩形四边（上/下/左/右）的最近距离分到 4 个带。
- 每带沿带方向按 `字高+gap` 分列成网格（列数与圆心沿带方向顺序一致）；上/下带文字竖排（rot90, hj=1 vj=2），左/右带水平（rot0, hj=0/2 vj=2）。
- 每行在靠点群一侧留泳道区，泳道由 `dim-leader:ch-left-edge` 分配：同一泳道上的区间互不重叠，不同泳道 y/x 不同。
- 引线 = 圆心 →(深度) 泳道 →(沿带方向) 列 →(深度) 文字边，全正交。竖直/水平段只落在 圆心坐标 或 列坐标 上 → 引线零共线重叠。
- **列位（`u`）的放置是交叉数的决定因素**（N12）：PAVA 保序 + 最小行距，再整体平移使标签贴住**本行自己**的点范围。平移不破坏保序与最小行距，因此文字盒重叠恒为 0；贴住本行则避免引线纵穿全带去横切别行泳道。
- 残余代价：带越窄、点越密，堆的行数越多，深层行引线要越过外层泳道。本图竖臂 256 点挤在 46×176 里 → 6 行 → 779 处交叉。**根治要换思路**（见 N13），不是调参能解决的。

### 11.4 已否掉的优化方案（别重做）

| 方案 | 结果 | 结论 |
|---|---|---|
| feedthrough 布线（引线经列间缝隙上行绕开文字盒） | 穿越 258→50，但平均引线 182→257 | 综合更乱，否 |
| 全局最小位移列（水平带列位不设边界） | 平均引线 143，但角部 61 处盒重叠 | 否 |
| 行数启发式 `round(sqrt(m/20))` | 穿越 258→215，平均长不变 | 收益有限，保留为 `channels-lines` 手动项 |
| 最小位移保序列位（PAVA） | 平均 182→163、最大 414→386，盒/共线仍 0 | **已采用**（`channels-columns=1`） |
| 文本带分块 + 贯穿缝隙（更激进的 blocks） | NB=6/GW=12：穿越 263→93，但平均引线 163→182（+12%）且 9 处共线 | 缝隙轨道数 ≈ 深行引线数，单缝需很宽，带越宽引线越长，否（现行 blocks=10 是折中） |
| "L 形"点群取向自适应（上臂竖排、竖臂水平） | 文本框零重叠可达成，但引线共线重叠未能同时消除 | 已被布局 8 取代（实验代码在 `/tmp/opencode/orient_channels.py`） |

### 11.5 实测基线（507 点 `高程点图_局部.dwg`，AutoLISP 为 min of 3）

| 布局 | AutoLISP | Python | 倍数 | 复杂度 |
|------|---------:|-------:|-----:|--------|
| 0 本地错开 | 未测得（超 MCP `cad.stallTimeout` ≈30 s） | 3375 ms | — | ~n³ |
| 1 右侧表格 | 15–31 ms | 8.4 ms | 2–4× | ~n |
| 2 分区表格 | 31 ms | 7.4 ms | 4.2× | ~n |
| 3 二维分区 | 407 ms | 36 ms | 11× | ~n |
| 4 四向 | 3813 ms | 684 ms | 5.6× | ~n³ |
| 5 分向轨道 | 15–31 ms | 6.3 ms | 2–5× | ~n |
| 7 紧凑双侧 | 140 ms | 8.9 ms | 16× | ~n |
| 8 通道布线 | 594 ms | 19.0 ms | 31× | ~n |
| 6 芯片式 | 大图不可用 | 同 | — | ~n^1.7 |

说明：15–31 ms 的双值是真实抖动——这几个布局已接近 `MILLISECS` 计时与 62 ms `entget`+`textbox` 度量基线的量级。Python 侧刻意与 LISP 逐句对照（含 `vl-sort` 保序、`fix` 截断、`cons/reverse` 顺序），不做任何优化。**阶段 0/3 完成后此表需重测。**
