# at-select 功能扩展计划

> @lisp 选择工具。填充/线域选块、选择集过滤、链式/触碰选择、快速选择。v0.1.10，自研，依赖 base。

## 1. 概览
- 版本 0.1.9 / 依赖 base / 自研
- 规模：7 个 lsp 文件 58 个函数（menus.lsp 为菜单注册）
- 功能域：填充选块、线域选块、填充选择、选择集记录(ss1-ss5)、绘线指引、属性选择（同类型/同层/同色/同线型/闭合/未闭合/短线/定长/相似）、链式选择、曲线对齐、分堆加框
- 2026-10 新增 quick-sel.lsp（对应 iMini：快速选择易 / 获得选择集 / 触碰连锁反应选择）

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| at-select:select-blk-by-hatch | at-select.lsp | 选择一个填充，返回填充内的块 |
| at-select:select-blk-by-lwpl | at-select.lsp | 单环闭合多段线内选块 |
| at-select:select-by-lwpl | at-select.lsp | 单环闭合多段线内选图元 |
| at-select:select-by-hatch | at-select.lsp | 填充图形内选择 |
| c:ss1..c:ss5 | at-select.lsp | 记录/高亮选择集 ss1-ss5 |
| @select:line-to-ss | at-select.lsp | 绘制指向选择集的线 |
| at-select:select-sametype 等 9 个 | select.lsp | 同类型/同层/同色/同线型/闭合/未闭合/短线/定长线/相似线 |
| c:chain-sel | chain-sel.lsp | 链式选择（既有） |
| c:obj-align | object-align.lsp | 曲线对齐（既有） |
| at-select:cluster-box | cluster-box.lsp | 分堆加包围矩形框 |
| @select:parse-filter / @select:filter-ss | quick-sel.lsp | 快速选择过滤引擎：图层=/块=/颜色=/类型=，多条件 AND，通配符，颜色支持 bylayer/随层 |
| at-select:ai-quick / ai-getsel | quick-sel.lsp | AI 入口：按表达式选择，返回 ename 列表 |
| c:quick-sel / c:getsel | quick-sel.lsp | 交互：快速选择 / 获得选择集 |
| at-select:ai-chain / @select:chain-from | quick-sel.lsp | 链式选择：从曲线端点出发沿首尾相接递归扩展整条链 |
| at-select:ai-touch / @select:touch-from | quick-sel.lsp | 触碰选择：选中与实体相交或端点相接的所有实体（递归） |
| at-select:ai-fastsel / @select:fastsel-core | quick-sel.lsp | fastsel 边界选择：沿线触碰 F / 沿线触碰及范围内 CP / 范围内 WP（XY 投影判定） |
| c:touch-sel | quick-sel.lsp | 交互：触碰选择（T 递归触碰 / F / CP / WP） |
| at-select:ai-select-region | region-sel.lsp | 范围（窗选/交叉）+ 图层清单选择 |
| c:sel-region-layer | region-sel.lsp | 交互：输入图层后窗选/交叉选范围 |

## 2.1 2026-11 新增：范围选图层

论坛需求「按范围选择指定图层」已落地到 `region-sel.lsp`：

- `at-select:ai-select-region p1 p2 layers mode`：`ssget "_W"/"_C"` + 图层过滤，
  图层名用 `@select:chain-escape-wildcards` 逐个转义（`*`、`?`、`[` 等不会被
  当通配符）；图层不存在时返回 nil 且不建图层。
- `c:sel-region-layer`：输入图层清单（逗号分隔，回车=当前层）→ 选择 W/C →
  两点 → `sssetfirst` 高亮并打印数量。

CAD 实测（AutoCAD 24.1s）：A/B 两图层矩形范围内，`W` 只选中完全在范围内的
1 条，`C` 选中范围内 1 条 + 跨越边界 1 条；不存在的图层返回 nil。

## 3. 新功能（NEW，iMini 未实现项）
- **F1 fastsel 高级选项（P2）** ✅：iMini `mini_fastsel`（2020-01-05）有 [沿线触碰 F]、[沿线触碰及范围内 CP]、[范围内 WP] 选项；已实现为 `c:touch-sel` 的选择方式（默认仍为原递归触碰 T，保留兼容）及 AI 入口 `at-select:ai-fastsel`，几何判定统一投影到 WCS XY 平面（沿线触碰投影距离判定）。
- **F2 链式选择支持更多类型（P2）**：iMini `mini_chain_Sel`（2016-01-16）增加支持标注 DIMENSION、solid、3dface；目前仅曲线类（LINE/ARC/CIRCLE/LWPOLYLINE/POLYLINE/SPLINE/ELLIPSE）。
- **F3 过滤引擎扩展（P2）** ✅：更多过滤键（线型=、线宽/宽度=、半径=、直径=、样式=）、值内 `|` OR、顶层 `;` OR、`!=`/`<>`/`!` 取反；保留原 图层/块/颜色/类型 AND + 通配符语法兼容。
- **F4 快速选择设置（P2）**：iMini 快速选择易带设置对话框；可记忆常用过滤表达式（配置存 base 包 `@:get-config` 族）。

## 4. 改进（IMPROVE）
- **I1 候选实体缓存（P2）** ✅：`@select:chain-from` / `@select:touch-from` 改用会话级缓存 `*select:curve-cache*`（`@select:curve-cache`），一次性缓存曲线表、链式端点表与触碰点列表/包围盒；以图纸名+`entlast`+`HANDSEED`+图元数量签名自动失效，并提供 `@select:clear-curve-cache` 手动清空。
- **I2 触碰选择性能（P2）** ✅：链式选择用端点空间哈希格（按容差分格 + 二叉查找树桶，查询 27 个相邻格）替代逐点线性扫描；触碰选择用候选 XY 包围盒空间哈希格（自适应格宽，超大包围盒走 big 兜底表）只检查包围盒相交候选，消除每轮 O(n²) 全量扫描。
- **I3 README 菜单表补全（P2）**：README「选择菜单」表缺 链式选择(c:chain-sel) / 曲线对齐(c:obj-align) 两行（2026-10 已补）。

## 5. lib 协同
- 复用：`pickset:from-list`/`pickset:to-list`、`p:picksetp`/`p:stringp`（base）
- 暂无需提取（过滤引擎目前仅 at-select 使用）

## 6. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| F1 fastsel 选项 | P2 ✅ | 3h | 已实现 F/CP/WP 投影判定与 ai-fastsel |
| F2 链式扩类型 | P2 | 2h | DIMENSION 需取端点逻辑 |
| F3 过滤扩展 | P2 ✅ | 2h | 已实现线型/线宽/半径/直径/样式键、OR 与取反 |
| F4 设置记忆 | P2 | 1.5h | 依赖 base 配置 |
| I1/I2 性能 | P2 ✅ | 2h | 已实现会话级候选缓存 + 端点/包围盒空间哈希格 |

合计 ≈10h

## 论坛需求：多色选择与批量操作（✅ 2026-11-28）

- 新增 `@select:color-values` / `@select:color-match-p`：颜色号支持 `1,3,5` 与 `1/3/5`，随层色用 `entity:get-color` 解析。
- `@select:parse-filter` 的 `颜色=` 现在与 `类型=` 一样支持多值续接，不再截断 `颜色=1,3`。
- 新增 `at-select:ai-quick-colors`（无交互）与 `C:QUICK-COLORS`（拷贝/移动/删除/仅选择）。
- 待 CAD 实测：红/绿/蓝三线过滤计数、ByLayer 命中、批量删除一次 U 恢复。

对应 PLAN F3「过滤引擎扩展」，多值颜色部分完成；按线型/线宽等组码扩展仍待做。

## 公众号需求：选择计数（✅ 2026-11-28）

- 新增 `count.lsp`：`at-select:ai-selection-count` / `C:SELCOUNT` / 计数开关。
- 状态栏用 `MODEMACRO`；实时性通过命令反应器在命令结束时刷新（CAD 无选择变化事件）。

## 2026-12 贱人工具箱选择类补缺（select-filter.lsp，已完成）

来源：贱人工具箱 6.6 菜单「按字宽选/按字高选/选纯字母/选纯数字/面积选线/长度选线」。

- `at-select:ai-by-content`：按内容类别（digit/alpha/alnum/chinese/mixed）或 `re:` 正则选文字。
- `at-select:ai-by-text-height` / `ai-by-text-width`：按字高/显示宽度范围选。
- `at-select:ai-by-area` / `ai-by-length`：按面积/长度范围选曲线。
- 交互命令：`C:SEL-CONTENT`、`C:SEL-THEIGHT`、`C:SEL-TWIDTH`、`C:SEL-AREA`、`C:SEL-LENGTH`。

菜单「@lisp选择2」5 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：`ai-by-content` digit/alpha/chinese/alnum/
mixed 各命中 1 个，`re:^A` 命中 2 个；`ai-by-text-width`（≥10→`ABC`）、
`ai-by-text-height`（≥3）、`ai-by-area`（R10 圆 >100）、`ai-by-length`
（500 长线 >100）均正确。

实测修掉的 2 个 bug：
1. `at-select:ai-by-length` 用 `vlax-curve-isCurve` 判断曲线。ZWCAD 24.1s 没有这个
   函数，而且 `vl-catch-all-apply` 兜不住，直接抛 `函数错误: VLAX-CURVE-ISCURVE`。
   改为按 DXF 类型判断（`@select:curve-p`：LINE/ARC/CIRCLE/ELLIPSE/SPLINE/
   LWPOLYLINE/POLYLINE/HELIX）。
2. `@select:content-match-p` 把 `(strcase cls)`（大写）和小写的类别名比较，
   永远不相等，所有按内容选择都返回 nil；同时 `re:` 前缀判断也写成了
   `(= "re:" (strcase ...))`。两处都改成大写常量比较。

## 2026-12 贱人工具箱选择类补缺（第二批 select-extra.lsp，已完成）

来源：贱人工具箱 6.6 菜单「按填充选/按标注选/按文样选/按填充图案选」。

- `at-select:ai-by-hatch`：解析填充边界环（外部环 + 孔洞），用 `ssget "cp"/"wp"`
  选边界内图元，孔洞内图元差掉，填充本身排除；`filter` 可传 ssget 过滤表。
- `at-select:ai-by-dim`：按标注类型（组码 70 低 3 位）、标注样式（组码 3）、
  测量值范围（组码 42）选 DIMENSION。
- `at-select:ai-by-style`：按文字样式（组码 7）选 TEXT/MTEXT/ATTRIB。
- `at-select:ai-by-hatch-pattern`：按填充图案名（组码 2，不区分大小写）/比例（41）选填充。
- 菜单「@lisp选择3」4 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s，`at-block/example.dwg` + 临时填充）：
4 个 DIMENSION 全部命中、`aligned` 0 个、样式 `Standard` 命中大小写混用的
`STANDARD`、测量值范围过滤正确；填充 cp 模式返回边界内 CIRCLE/TEXT 和边界
LWPOLYLINE，wp 模式只返回完全在内的 CIRCLE/TEXT；图案名大小写不敏感，
不存在的图案返回 nil。

## 第三批选择补缺（select-extra2.lsp，2026-12-08）

- `at-select:ai-by-diameter`：按圆直径（半径×2）范围选择。
- `at-select:ai-dynamic-blocks`：按 `vla-get-IsDynamicBlock` 选动态块，
  属性不可用（老 CAD/ZWCAD）时跳过而不报错。
- `at-select:ai-anonymous-blocks`：块名 `*U`/`*D`/`*E` 前缀判断匿名块。
- 菜单「@lisp选择4」3 项；`atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 按直径、匿名块通过；动态块因无动态块样本返回 nil（无报错）。

## 补充（2026-12-08）

- 新增 `at-select:ai-by-multi`（type/layer/color/block 多值选择）与 `c:sel-multi`，覆盖「按多字选/按多块选/按多色选/按多层选/按多类选」中的块/色/层/类；按多字（内容组合）仍缺。实测 layer 6 个、color 1 个、block 1 个。

## 补充二（2026-12-08）

- 新增反向选择 ai-invert（排除给定选择，返回其余图元）与菜单项；CAD 实测通过。

## 论坛需求：动态块特性/属性/标注替代文字选择（select-dyn.lsp，2026-12-25 ✅）

- 新增 `at-select:ai-by-dynprop sel prop value`：遍历 INSERT 安全读取动态特性
  （优先 `block:get-properties`，失败回退 `block:get-dynamic-prop-cons-name-value`）；
  `可见性`/`Visibility`/`AcDbDynBlockPropertyVisibility` 归一匹配；值支持字符串
  `*?` 通配、数字 1e-6 容差、nil=含该特性；非动态块/COM 不可用跳过不抛错。
- 新增 `at-select:ai-by-attribute sel tag value`：优先 `block:get-attrib-ents`
  读属性图元组码 2/1，失败回退 `block:get-attributes`；标记大小写不敏感精确匹配，
  值支持通配；返回去重后的父 INSERT ename 列表。
- 新增 `at-select:ai-by-dimtext sel text mode`：按 DIMENSION 组码 1 替代文字筛选；
  `text=nil` 匹配任意非空；`exact`（默认）/`wild`（自实现大小写不敏感通配）；
  比较前用 `text:remove-fmt` 剥离格式控制符。
- 交互命令 `c:sel-dynprop` / `c:sel-attrib` / `c:sel-dimtext`，菜单「@lisp选择5」；
  `pkg.lsp` 版本 0.1.16 → 0.1.17，`:FILES` 追加 `select-dyn`。

CAD 实测（2026-12-25，AutoCAD 24.1s，MCP eval_lisp_with_result，空白 Drawing1 临时构造）：
- 2 个线性标注设置组码 1 为 `T=100`/`T=200`：`ai-by-dimtext` exact `T=100` 仅命中
  第 1 个；wild `T=*` 命中 2 个；子选择集只在该范围内筛选；`text=nil` 命中 2 个；
  带 MTEXT 格式串的 `{\fSimSun...;T=300}` 经 `remove-fmt` 后 exact `T=300` 命中。
- 含 ATTDEF `NO` 的块插入两次（属性 `A-01`/`B-02`）+ 无属性普通块：
  `ai-by-attribute nil "NO" "A-*"` 返回 1 个 INSERT（第 1 个）；小写标记 `no` 同样命中；
  `value=nil` 返回 2 个 INSERT 且不含普通块；exact `B-02` 命中第 2 个；值大小写不敏感；
  不存在的标记返回 nil。
- 当前图纸无动态块样本：`ai-by-dynprop nil "Visibility" nil`、对普通 INSERT/空特性名
  均返回 nil 且无未捕获错误；`ai-dynamic-blocks nil` 仍返回 nil；通配/别名/数值容差
  辅助函数逐项验证通过（可见性别名 → VISIBILITY、`a-*`/`a-?1` 匹配、100.0000005≈100）。
- 回归：`ai-by-dim nil "linear" nil nil nil` 原行为返回 2 个；`ai-by-dim` 测量值范围
  过滤仍可用。测试实体与临时块定义已全部删除、图纸恢复 0 实体。
- `./validate-all.sh at-select --no-audit` 0 error；`atlisp-lint --file select-dyn.lsp` 0 error。
- 动态块真机样本缺失（当前 AutoCAD 实例无动态块），按验收标准降级验证普通 INSERT 与辅助逻辑。

## F1 fastsel 选项（quick-sel.lsp，2026-12-28 ✅）

- `c:touch-sel` 选择方式新增 `[递归触碰(T)/沿线触碰(F)/沿线触碰及范围(CP)/范围内(WP)] <T>`，
  默认 T 保持原有递归触碰契约不变；F/CP/WP 通过 `@select:fastsel-core` 做几何判定。
- 新增 AI 入口 `at-select:ai-fastsel curve mode tol filter`（无交互）：
  - `F` 沿线触碰（栏选）：实体与边界曲线相交或触碰；
  - `CP` 沿线触碰及范围内（交叉多边形）：触碰边界或在边界内；
  - `WP` 范围内（窗口多边形）：实体完全在边界内（开放边界自动闭合）。
  `curve` 可为曲线 ename 或点列表；`filter` 为可选 ssget 过滤表；结果不含边界曲线自身。
- 沿线触碰投影判定：`@select:seg-dist` 求点在边界线段上的投影参数并夹到 [0,1]，
  所有几何统一由 `@select:proj-2d` 投影到 WCS XY 平面后判定，不受视图缩放/三维 Z 影响；
  曲线按参数采样（含圆弧/圆/样条/椭圆/带凸度多段线），非曲线取 VLA 包围盒或参考点。
- `atlisp-lint --file quick-sel.lsp --only-errors` 0 error；本次 MCP 真机 AutoCAD 处于
  命令/RPC 繁忙状态（new_document 返回 RPC_E_SERVERCALL_RETRYLATER），**尚未 CAD 真机实测**。

## F3 过滤引擎扩展（quick-sel.lsp，2026-12-28 ✅）

- `@select:filter-code` 新增键：`线型`/`线形`(6)、`线宽`/`宽度`(370)、`半径`(40)、
  `直径`（圆/弧半径×2）、`样式`/`文字样式`(7)；兼容英文 `linetype`/`ltype`、
  `lineweight`/`width`/`lw`、`radius`、`diameter`、`style`，以及 `层`/`col` 别名。
- 表达式语法（`@select:parse-filter` / `@select:filter-ss`）：
  - 多条件 AND 仍用逗号；`类型=`/`颜色=` 仍支持逗号续接多值；
  - 值内 OR 用 `|`（如 `图层=墙|门`、`颜色=1|3`、`半径=>=10|<5`）；
  - 顶层 OR 用分号（如 `图层=墙,颜色=1;类型=CIRCLE` 表示 `(层=墙 AND 色=1) OR 类型=CIRCLE`）；
  - 取反用 `!=` 或 `<>`（如 `图层!=墙`、`类型<>TEXT`），也可键前加 `!`（`!图层=墙`）；
  - 数值键支持 `10`、`>=10`、`>10`、`<=10`、`<10`、`10~20` 区间（1e-6 容差）；
    线宽支持 `bylayer/随层`、`byblock/随块`、`default/默认`（对应 -1/-2/-3）；
    线型缺省按 `BYLAYER` 处理。
- 兼容性：单组简单表达式时 `@select:parse-filter` 仍返回原 `((组码 . 值) ...)` 形式；
  顶层 OR 新增 `("OR" 组1 组2 ...)`；取反条件为 `(组码 值 T)`。
- `README.md` 更新过滤表达式说明与 AI 调用表；`pkg.lsp` 版本 0.1.18 → 0.1.19。
- `atlisp-lint --file quick-sel.lsp --only-errors` 0 error、`--project` 0 error；
  本次 MCP 真机 AutoCAD 处于命令/RPC 繁忙状态（`new_document` 返回
  `RPC_E_SERVERCALL_RETRYLATER`），**尚未 CAD 真机实测**。

## I1/I2 性能改进（quick-sel.lsp，2026-12-28 ✅）

- 候选缓存：新增 `@select:curve-cache` / `@select:clear-curve-cache` / `*select:curve-cache*`，
  缓存曲线清单、链式端点表、触碰点列与 XY 包围盒；用 `@select:drawing-sig`
  （图纸名+路径+`entlast`+`HANDSEED`+全图图元数量）判断缓存失效，增删图元或切换
  图纸会自动重建；几何被修改后如需立即生效可手动调用 `@select:clear-curve-cache`。
  `@select:chain-from` / `@select:touch-from` 均改为复用缓存，不再每次全图 ssget +
  取端点/entget。
- 链式选择空间哈希：新增 `@select:pt-cell` / `@select:cell-hash` / `@select:tree-add`
  / `@select:tree-get` / `@select:grid-add-pt` / `@select:grid-near`，端点按
  `max(tol,1.0)` 分格并放入 2048 桶的不可变二叉查找树，frontier 点只查相邻 27 格；
  `@select:chain-from` 从 O(n²) 降为接近 O(n)。
- 触碰选择空间哈希：新增 `@select:touch-index` / `@select:touch-query`，按候选包围盒
  分格（格宽 `max(tol, 跨度/32)`，包围盒超过 16 格的大图元进 big 兜底表），
  `@select:touch-from` 每轮只对与 frontier 包围盒相交的候选做精确折线相交判定。
- 既有接口与返回值契约保持不变（`@select:chain-from` / `@select:touch-from` /
  `at-select:ai-chain` / `at-select:ai-touch`）；`pkg.lsp` 版本 0.1.19 → 0.1.20。
- 离线验证：`atlisp-lint --file quick-sel.lsp --only-errors` 0 error；本次 MCP 真机
  AutoCAD 处于繁忙状态（`new_document` 返回 `RPC_E_SERVERCALL_RETRYLATER`），
  **尚未 CAD 真机实测**。
