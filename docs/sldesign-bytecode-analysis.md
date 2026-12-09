# SLdesign 字节码级分析（atlispcc）

> 对象：`/media/data/Public/raw/SLdesign/` 下 31 个 `.VLX`（VRTLIB-1 容器）
> 工具：`atlispcc unpack-vlx` → `atlispcc decompile`（`slsystem` 需提高递归上限）
> 目的：绕过"只能看面板清单"的限制，从字节码还原出**模块划分、函数目录、命令表、UI 技术**，
> 用于校准 `docs/sldesign-reproduce-plan.md` 的复现范围。
> 合规：只做结构与功能分析，移植代码仍为本仓库独立编写，不复用其源码/二进制。

## 1. 解包与反编译结果

| 项 | 数值 |
|---|---|
| VLX 容器 | 31 个（全部可解包，均为单 FAS 成员） |
| FAS 成员 | 31 个（`tag=1330`，`:protected . T`，atlispcc 可解密） |
| 反编译成功 | **31/31**（`slsystem` 894KB 首次 `RecursionError`，`sys.setrecursionlimit(300000)` 后成功） |
| 反编译产物 | 约 **1.29 MB** Lisp，**1460** 个 `defun` |
| 其中真实函数 | **1215**（其余约 245 个是反编译器桩：`fas-assoc-value`/`in_param`/`fas-getvar2/3`/`fas-rtos1/3`/`projet_*` 等） |
| 命令（`C:`） | **318** 个；`slsystem` 一个模块就占 **262** 个 |
| 中文常量 | 1447 条（部分为 GBK 被误读成乱码，见第 6 节） |
| UI 技术 | 运行时生成 DCL：`load_dialog` 31 次、`new_dialog` 25、`start_dialog` 23、`action_tile` **230**；`grread` 98 次；`command` 调用 1324 次 |

产物目录（本地临时）：`/tmp/opencode/sld/{fas,out}/`；模块统计已归档到 `docs/sldesign-modules.json`。

## 2. 模块清单（31 个 VLX）

| 模块 | KB | 真实函数 | 命令 | 作用（由命令表 + 常量还原） | 本仓库对应 |
|---|---:|---:|---:|---|---|
| **slsystem** | 729 | 840 | 262 | **主程序**：绘图/编辑/标注/符号/钢筋/图层/块/填充/清理/表格/设置全部在此 | 分散到 at-*（见第 3 节） |
| slxzy | 91 | 12 | 1 | 选择易：按对象类型/特性过滤选择（DCL 面板 + 多选条件） | at-select ✅ |
| batchplot | 59 | 52 | 2 | 批量打印 / 布局生成（独立版 BatchPlot） | at-plot ✅ |
| sl-tkgl | 54 | 38 | 4 | 图块集成：框选成块、插入图块、交点块集、块相同刷、块→参照、动态→普通、改基点、改名 | at-block ✅ |
| slfindd | 53 | 38 | 1 | 查找/替换/标记/亮显（可移动对话框、当前选择/整个图形） | `@text:ai-find` ✅ |
| slmb | 37 | 10 | 8 | 三领面板：导航、整图设置、图文符号、图层/结构、注册 | at-sidebar 📋 |
| batchplot-ft | 33 | 28 | 2 | 批量打印（繁体） | at-plot ✅ |
| sl-shikou | 22 | 24 | 15 | 视口集令：新建/锁定/解锁/剪裁/边框开关/批量到模型 | at-layout ✅ |
| css | 21 | 15 | 1 | **型材插入**：等边/不等边角钢、普工/轻工字钢、普通槽钢、扁钢/扁钢管，参数化插入 | at-structure 📋 |
| sl-jjm | 18 | 22 | 1 | 图纸加密/解密：背景色块 + SOLID 图块 + 图层锁 + 不等比块分解 | — 📋 P2 |
| slmenu-bz | 18 | 4 | 0 | 简体菜单文本（由 SLMENU.dll 渲染） | ⛔ |
| slmenu-ft | 19 | 4 | 0 | 繁体菜单文本 | ⛔ |
| slmenu-en | 22 | 4 | 0 | 英文菜单文本 | ⛔ |
| main | 14 | 23 | 3 | 启动器：菜单开合（下拉/图标）、隐藏/显示、卸载、INI 读写 | ⛔ |
| slexceltocad | 14 | 8 | 1 | Excel → CAD 表格（依赖本机 Microsoft Excel） | `at-stat:ai-excel2table` ✅ 部分 |
| slgc-ccao | 13 | 8 | 3 | **尺寸公差查询/标注**：公差代号、精度等级、孔/轴、直径符号、自定义 | at-dim 📋 |
| sl-atf | 12 | 14 | 1 | 属性块集成：文字↔属性、属性全标、定义属性 | `@text:ai-text2att`/`ai-att2text` ✅ |
| wzbr | 12 | 12 | 1 | 文字避让：按选择顺序/左右/上下/坐标轴方向，支持按颜色/图层 | `@text` 重叠字处理 ✅ 部分 |
| sl-quci | 11 | 22 | 0 | 词库：分类词条增删改，读写 `Fontlib\常用符号.txt` | `@text:ai-text-lib` ✅ 部分 |
| txpp | 11 | 3 | 1 | 特性匹配：按图层/颜色/线型批量刷 | CAD MATCHPROP 📋 |
| hbtc | 10 | 9 | 1 | 图元批量转图层（按属性） | `@layer` ✅ |
| cuoqie | 3 | 5 | 1 | 夹点拉伸与**错切变换**（临时包围框 + 反应器） | `at-edit` xing-b 📋 |
| ci-ku | 2 | 3 | 1 | 词库入口（常用符号/图集） | `@text:ai-text-lib` ✅ |
| sl-hatch | 2 | 3 | 1 | 填充面板（SLD 填充集） | at-hatch ✅ |
| sltk | 2 | 3 | 1 | 图库入口（SL-Lib-Main） | at-library ✅ |
| xcwj | 2 | 2 | 1 | 型材五金库 | at-library/at-structure 📋 |
| sl-info / sl-info-ft | 1.6 | 2 | 1 | 实体/图纸信息显示 | `at-stat:ai-entity-info` ✅ |
| slcadtoexcel | 1.4 | 2 | 1 | CAD → Excel | `at-stat:ai-text2excel` ✅ 部分 |
| slfd | 1.3 | 2 | 1 | 局部放大 | at-layout/at-edit ✅ |
| slkjj | 0.1 | 1 | 1 | 快捷键表（实际键位在 `kjj.lsp`） | 内核 hotkey ✅ |

## 3. `slsystem` 内部结构（850 函数 / 262 命令）

按函数名与常量聚类（去重后约）：

| 子系统 | 函数数 | 代表函数 |
|---|---:|---|
| 文字（含炸字、合并、转换、动态文字） | 65 | `c:xzp` `c:xxzp` `c:ch-text` `c:zfhb` `c:zhazxian` `macedit*` `c:sl-table` `c:m-text-ju` |
| 图层/颜色 | 74 | `c:sl-tc` `c:slsstc` `c:dellayer` `c:sscc` `c:chcol` `c:chrgbcol` `sl:tcdj` 等族 |
| 表格/计算/统计 | 56 | `c:qiuhe` `c:qiuji` `c:pjz` `c:am` `c:ad` `sl_table` `c:exclcalc` `c:sl-jsq` |
| 编辑/变换 | 44 | `c:slofset` `c:slstrch` `c:sl-break` `c:sl-arry` `c:dtfillet` `c:smove` `c:scopy` `c:xing-b` `c:zzz0` |
| 符号 | 41 | `c:slxhq` `c:sl-hhf` `c:pmsy` `c:pq` `c:slziyi` `c:gxxhq` `c:syp` `c:sl:biaogao` |
| 钢筋/结构 | 41 | `c:sl-gj` `c:gujin` `c:ban-fj` `c:ban-zj` `c:sl-gjb` `c:sl-xgjm` `c:amkg` `c:mggl` `c:gxgj` `c:gjth` |
| 块/参照/组 | 32 | `c:sl-tkgl` `c:slxref` `c:blk2ref` `c:sladd2block` `c:slmakgroup` `c:sl-renamgroup` |
| 填充 | 28 | `c:sl-tic` `c:jctc` `c:tcjx` `c:tcyx` `c:th` `c:pat-clip` `slhatstretch` |
| 标注 | 23 | `c:sl-zdbz` `c:ali-dim` `c:dd-dim` `c:jbz` `c:ccjx-h` `c:dttcbi` `c:dimhb` `c:dimdf` |
| 比例/设置/文件 | 27 | `c:htbl` `c:slsetup` `c:sl-kjj` `c:slshikou` `c:sl-dxf` `c:slqsave` `c:jbcp` `c:dwgchli` |
| 清理 | 9 | `c:t-explode` `c:duprem` `c:sl-saohuang` `c:slexpline` `c:slremov` |

**最大的几个函数**（字符数，反映实现复杂度）：
`sldomov` 10593（移动/复制核心）、`c:sl:line` 9565（线编辑器）、`strhanzi+` 6928（汉字串处理）、
`domov-oss` 6721、`sl:lin-edt` 6671、`sl-shici` 6345（诗词显示）、`c:slzbjc` 6318（坐标制表）、
`div-2lin` 5813、`c:t-explode` 5446（炸开清理全图）。

**被调用最多的内部函数**（说明核心工具层）：`last_ent` 108、`sl:mid` 100、
`slch:lwpolyline` 68、`makeline` 54、`_undo1/_undo2` 47、`sl:erase` 45、
`slmkwz` 44、`e-mid` 43、`e-ang` 40、`sysvar` 36、`fy_lineformat` 35。

## 4. 面板未暴露的命令（78 个）

面板/快捷键只出现 173 个，`slsystem` 实际有 251 个具名命令（另有 11 个匿名 `c:fas_fn_*`）。
即约 **三成命令是隐藏功能**：

```
++ -- _ _1 _w alldwg:cotorgb alldwg:rgbtoco blk2ref c-chcol cad2txt ccut ch-rgb chrgbcol
delgps dfstr dimdf dimhb dt-line-mj dt-pt-mj dwggetpath gjth gx00 gx045 gx070 gxgj hualu
limtoext lin-edt m-text-ju prslshici sc-x sc-zd sl-extend sl-ggl sl-ins-imag sl-lxt
sl-pt-lin sl-renamgroup sl-saohuang sl-sb sl-zbz sl-zxt sl:djin sl:exp sl:line sl:ll
sladd2block slbltoolpal slczkey slczkey_2 slgc slgc_2 slhatstretch slhs slmakgroup slmodly
slmylsp slosf3 slpzc slredel slrefsw slremov slswgdt sltexkey sltoolpal sltxpp slxren slzx
ss-numstr+ ss-save-ft ticho-sl txt2cad us-list w_ xjhz zoomc1_2x zoomc4x zoomd
```

其中值得纳入复现计划的高价值项：

| 命令 | 推测/确认功能 | 建议落点 | 优先级 |
|---|---|---|---|
| ✅ `sl:lin-edt` / `lin-edt` | **线/多段线编辑器**：线宽/线型/颜色/线比/图层 | `at-linetype:ai-line-edit`（`LIN-EDT`） | 已实现 |
| `sl:line` | **智能绘线**：角度/取角/线长/15°30°45°60°快捷角/曲线切换/正交/捕捉（9565 字符，最大命令） | at-edit 或 at-arch | P0（未做） |
| ✅ `dimhb` | **标注合并** | `at-dim:ai-dim-merge`（已有） | 已覆盖 |
| ✅ `dimdf` | **标注等分**：生成 n 段尺寸链 | `at-dim:ai-dim-divide` / `ai-dim-chain`（`DIMDF`） | 已实现 |
| `sl:ll` | 线集/实体集处理（平行线或连线族，面板标注为"平行标注"） | at-dim / at-edit | P1（需确认） |
| ✅ `gjth` / `gxgj` / `sl:djin` | 钢筋点、按间距布置、钢筋标注 | `at-structure:ai-rebar-*` | 已实现 |
| `slhatstretch` | 填充随框选整体拉伸（HATCH 批量 MOVE/STRETCH） | at-hatch | P1 |
| ✅ `slmakgroup` / `sl-renamgroup` / `delgps` | 组管理 | `@block:ai-group-*` | 已实现 |
| ✅ `hguj` / `gujin` / `ban-fj` / `ban-zj` | 箍筋、板正筋/负筋 | `at-structure:ai-stirrup*` / `ai-slab-rebar*` | 已实现 |
| ✅ `mggl` / `bhtlcp` | 门钢构件表、提料重排 | `at-structure:ai-takeoff*` | 已实现 |
| ✅ `alldwg:cotorgb` / `rgbtoco` / `ch-rgb` | 颜色 索引↔RGB 互转 + 出图换色 | `at-color:ai-color-mode` | 已实现 |
| ✅ `ss-numstr+` | 编号起始串 `1/001/a/A/一/壹` | `at-number:token-format` | 已实现 |
| ✅ `sl:saohuang` | 出图自动换色 | `at-color:ai-color-mode "print"` | 已实现 |
| `slzx` | 智能中心线（两实体求中心线） | at-dim | P1 |
| ✅ `sl-extend` | 两端延伸指定距离 | `at-edit:ai-extend-both`（`SL-EXTEND`） | 已实现 |
| `sl-ins-imag` / `sl-lxt` / `sl-ggl` / `slrefsw` / `slxren` | 插图片/线型插入/开关管理/块参照切换/参照改名 | at-block、at-linetype | P2 |
| `txt2cad` / `cad2txt` | 文字↔图元（炸字/取字） | at-text | P2 |
| `sltoolpal` / `slbltoolpal` | 生成工具选项板（.atc） | dev-tools | P2 |
| `slmodly` / `slmylsp` / `slremov` | 修改图层代表对象/加载我的程序/卸载 | at-session | P2 |
| `ticho-sl` | 只是返回 `\hatch` 下的图案名列表（面板数据源，非"提料"） | — | 不单独复现 |

## 5. 由字节码纠正/补充的认知

- **`cuoqie` 不是"错切"单一命令**：它是"夹点拉伸 + 不等比变换"的反应器外框（`b-4p`、`gp:drawoutline`），
  与我们计划里的"实体形变 xing-b"是同一族。
- **`css` = 型材插入**（等边/不等边角钢、普工/轻工字钢、普通槽钢、扁钢），不是"样式"。
  这块 SLdesign 有完整参数化图库，本仓库目前只有截面计算/绘制（`ai-steel-draw`），
  **型材型号库**仍是缺口。
- **`slgc-ccao` = 尺寸公差查询与标注**（公差代号/精度等级/孔轴/直径符号），是 `at-dim` 的明确缺口。
- **`sl-atf` 是"属性块集成"**（文字↔属性、属性全标），不是"属性设置"。
- **`wzbr` 文字避让** 有方向/顺序/按图层/按颜色四组选项，比我们目前的 `ai-text-avoid` 更细。
- **`sl-jjm` 加密** 的机制是"背景色 SOLID 块 + 图层锁定 + 不等比块保护"，不是文件级加密——
  属于可复现的 P2 功能（不改 DWG 文件头）。
- **`dimdf` 是"标注等分"而不是"标注分层"**：选一段标注后拖动实时等分并生成尺寸链；
  `dimhb` 才是"标注合并"。
- **`ticho-sl` 不是提料**，它只返回 `\hatch` 目录下的图案名列表（填充面板的数据源）。
- **`sl-saohuang` 不是"清理"**，是"出图自动换色"（把不明显颜色换成适合打印的颜色）。
- **菜单不是 LISP 生成的**：`slmenu-bz/ft/en` 只是三套菜单文本，实际由 `SLMENU.dll` + `Palettes/*.atc` 渲染；
  `main` 里只有 `menucmd` 开关。→ 面板类需求我们用 `@:add-menu` + 服务端面板已覆盖，无需跟。
- **UI 全是运行时 DCL**（`load_dialog` + 动态生成 .dcl 文本，`action_tile` 230 次），
  所以没有可提取的静态 .dcl 资源；我们的 dialog 需要自己写。

## 6. 分析与限制

- 反编译产物用于**结构与命名分析**，不保证 100% 语义等价（优化会折叠常量与跳转），
  个别函数体还会出现反编译器桩函数；因此不能直接当源码移植。
- 部分中文常量是 GBK 被按单字节读取（`txpp`/`slxzy`/`sl-quci` 出现乱码如"痷眒︹"），
  ASCII 标识符、命令名、结构完整；需要中文文案时可对照 `Help/*.jpg` 与 `Shortkey.ini`。
- 11 个命令函数在字节码中没有名字（`c:fas_fn_0222_55` 之类），是匿名命令回调，
  不影响命令总数统计。
- 顶层表达式只还原了 120 条（`setq` 形式），初始化逻辑不完整——这也是我们不直接复用其代码的原因之一。

## 7. 对复现计划的影响

1. 原面板对照（144 行 / 220 命令）**只是公开面**；算上隐藏命令，实际功能面约 `173 + 78 = 251` 个命令。
2. 新增待实现（按优先级）：
   - **P0**：线编辑器（`sl:line`/`lin-edt`）、标注合并/分层（`dimhb`/`dimdf`）、平行线间距标注（`sl:ll`）
   - **P1**：尺寸公差查询（`slgc-ccao`）、型材型号库（`css`/`xcwj`）、组管理、填充拉伸（`slhatstretch`）、
     全图颜色 RGB 互转、提料（`ticho-sl`）、文字避让增强（`wzbr` 的方向/顺序选项）
   - **P2**：图纸加密（`sl-jjm`）、工具选项板生成（`sltoolpal`）、文字↔图元（`txt2cad`/`cad2txt`）、
     视口/中心线族
3. 已覆盖确认：图块集成（`sl-tkgl` 38 函数）与 `at-block` 高度重合；视口（`sl-shikou` 15 命令）
   已被 `at-layout` 覆盖；查找替换（`slfindd`）与 `@text:ai-find` 等价；属性块（`sl-atf`）
   已有 `ai-text2att`/`ai-att2text`。

> 本文件是 `docs/sldesign-reproduce-plan.md` 的补充：前者给"面板能看到的"，这里给"字节码里实际有的"。
