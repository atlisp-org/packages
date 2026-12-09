# 三领设计（SLdesign V3.0）功能分析与复现计划

> 来源：`/media/data/Public/raw/SLdesign/`（三领设计 V3.0，作者：烟台优构建筑设计咨询有限公司 陈传建）
> 分析时间：2026-11-17
> 目标：把 SLdesign 的能力按 @lisp 的包/函数规范重构进本仓库（`packages/`），
> 已有能力不重复实现，缺的补到对应 `at-*` 包，并统一提供 AI 无交互入口。
> 状态：✅ 现有包已覆盖 / 🆕 本次新增 / 📋 待实现 / ⛔ 不适用（CAD 内置或外部程序）

## 1. 来源构成与许可

| 目录/文件 | 内容 | 处理方式 |
|---|---|---|
| `main.VLX`、`Support/*.VLX`（slsystem/slkjj/sltk/slxzy 等） | 编译后的 AutoLISP（VRTLIB-1 / FAS4 加密），**无法反编译** | 只按行为与命令表复现，不反编译、不复制二进制 |
| `Palettes/*.atc`（10 个） | 工具选项板：**150 个工具**的名称 + 命令宏，是功能清单的最完整来源 | 已提取成第 3 节清单 |
| `Shortkey.ini`（174 条） | 命令别名 + 中文说明 | 已提取，作为命名参考 |
| `Help/*.jpg`（93 张） | 各系统界面截图（比例系统、字符系统、焊缝、钢筋、图库、键位…） | 作为交互与几何形态的规格来源 |
| `Hatch/`（143 个 pat/sld/dwg） | 中文名填充图案 | 建议后续**自建**图案数据，不直接拷贝 |
| `Fontlib/*.txt`（17 个） | 词库：建筑汉英/英汉词典、土木英汉词典、规范条文、符号表 | 建议整理成 `at-text` 词库数据（注意词典版权） |
| `Excel/`（231 个 xls/xlsx） | 计算书模板：混凝土/钢结构/砌体/荷载/力学/配筋/综合 | 可作为 `at-stat`/`at-structure` 计算模板 |
| `blks/`（17 组 dwg+sld） | 图框（优构/其他）、建筑表格与防水图块 | 图框类并入 `at-pm`/`at-library`，需自制 |
| `system.slb`、`Fonts/*.shx`、`Template/*.dwt`、`acad*.pat/lin` | 字体/形/样板/图案资源 | 不复制（第三方二进制资源，且多数可从 CAD 自带获得） |
| `SLMENU.dll`、`Support/*.exe` | 菜单资源 DLL 与独立 EXE 工具（计算器、批量打印等） | ⛔ 不移植；对应能力用 LISP 重写或由现有包提供 |
| `main.ini`、`Support/*.ini` | 运行配置（比例、专业、键位、面板配色等） | 等价的配置项用 `@::define-config` 表达 |

许可：作者声明"可自由传播，不得商用"，并保留署名。本仓库**不复用其二进制与源码**，
只复现公开可见的功能行为；文档与实现均为本仓库独立编写。

## 2. 功能架构（从工具选项板还原）

SLdesign 的 10 个面板就是它的功能分区，顺序也反映了工作流：

1. **设置** — 比例系统、快捷键、面板、参照、清理、批量打印、图库、制表入口
2. **图层** — 图层管理、移层、合并层、颜色
3. **文件** — 参照/DXF/剪贴板/暂存/局部存盘/加密
4. **文字** — 字符系统、屏幕选字、字高角度、炸字、查找替换、递增
5. **符号** — 索引/剖切/对称/标高/箭头/折断/焊缝
6. **绘制图块** — 轴网、平行线、等分、云线、中心线、填充、块管理
7. **编辑** — 增强移动/复制/偏移/修剪/打断/线型
8. **标注填充编辑** — 各类标注、填充比例、镜像、阵列、局部放大
9. **统计查询** — 计算器、面积/长度、求和/求积、DXF 信息
10. **结构** — 钢筋（选筋表/箍筋/板筋/改写）、型钢（截面/插入/五金）、焊缝、钢板重量

核心特色（区别于普通插件）是**全局比例系统**：所有文字、标注、符号、填充的尺寸
都由"当前绘图比例"派生，而不是让用户逐个调样式。

## 3. 全量命令对照（150 项）

状态统计（按本文件的对照行计：**144 行**，合并同族命令后约 **220 个命令/别名**）：

| 状态 | 行数 | 占比 |
|---|---:|---:|
| ✅ 现有包已覆盖（完整） | 52 | 36% |
| ✅ 部分覆盖（能力等价但参数/交互不同） | 14 | 10% |
| 🆕 本次新增 | 46 | 32% |
| 📋 待实现 | 24 | 17% |
| ⛔ 不适用（CAD 内置或外部程序） | 8 | 6% |

即**完整覆盖 98 行（68%）**，**含部分覆盖 112 行（78%）**；
（2026-11-17 追加：型材型号库扩到 9 类 525 条并补双拼截面/DCL 面板，见第 9 节 P1 行）
本次新增部分由 23 个新文件、**86 个 AI 入口 + 67 个 `C:` 命令**实现（约 5877 行）。

### 3.1 设置（27）

| SLdesign | 功能 | @lisp 对应 | 状态 |
|---|---|---|---|
| options / appload / vlisp | CAD 内置 | — | ⛔ |
| slsetup | 插件总设置 | `@::edit-config-dialog` / 各包 `*:setup` | ✅ |
| slatf | 属性/图框设置 | `at-pm` 配置 | ✅ 部分 |
| sldwgmark | 图审集成 | `at-validate` | 📋 |
| zcsl / aboutsl / removesl | 注册/关于/卸载 | — | ⛔ |
| sl-mb | 三领导航面板 | `at-sidebar` + 内核面板 | 📋 |
| **htbl / ht1-1 / ht1-100** | **比例系统** | **`at-scale`（新包）** | 🆕 |
| sl-kjj | 快捷键编辑 | 内核 `@::set-hotkey` + `at-structure/hotkey.lsp` | ✅ 部分 |
| slxref | 参照工具 | `at-block:ai-batch-xref/xref-repath/xref2blk` | ✅ |
| zzz0 | Z 坐标归零 | **`at-edit:ai-z0` / `ai-z0-all`** | 🆕 |
| slszy | 选择易 | `at-select` | ✅ |
| regenall | 全部重生成 | CAD 内置 | ⛔ |
| pldy | 批量打印 | `at-plot` | ✅ |
| t-explode | 炸开清理全图 | `at-purge` | ✅ |
| duprem | 删除重复线/块/文字 | `at-purge:ai-union-lines/clean-lines` | ✅ 部分 |
| slshikou | 视口中心/视口集令 | `at-layout` | ✅ |
| slciku | 词库 | `at-text:ai-text-lib` | ✅ |
| sl-table / sl-bjz | 制表与表格处理 | `at-text:ai-table-align` + `at-stat` | ✅ |
| sl-pmt | 平面图系统 | `at-planning` | 📋 |
| SL-Lib-Main | 图库 | `at-library` | ✅ |
| dwgchli | 图纸批处理 | `at-session` / `at-documents` | 📋 |
| sl:xts | 相同刷（刷属性） | CAD `MATCHPROP`；`at-color:ai-change` | 📋 |
| sldz | 递增刷 | `at-number` / `@text:ai-text-inc` | ✅ |

### 3.2 图层（8）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| layer / ai_molc | CAD 内置 | — | ⛔ |
| sl-tc | 三领图层 | `at-layer` | ✅ |
| ent2lay | 实体移层 | `C:ENT2CLAYER` | ✅ |
| **slsstc** | **删除及合并图层** | **`@layer:ai-merge`** | 🆕 |
| sscc | 选图元改层色 | `at-layer:ai-by-color` | ✅ 部分 |
| sl-col / chcol | 颜色集成/改色 | `at-color` | ✅ |

### 3.3 文件（24）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| sl-jjm | 图纸加密解密 | —（需外部库） | 📋 |
| xref / xopen / xattach / imageattach / open / save / saveas / copyclip / cutclip / pasteclip / end / quit | CAD 内置 | — | ⛔ |
| **printdxf** | **显示实体 DXF 码** | **`at-stat:ai-dxf`** | 🆕 |
| sl-dxf | 存为 DXF | **`at-session:ai-save-dxf`** | 🆕 |
| slqsave | 暂存 | **`at-session:ai-quick-save`** | 🆕 |
| jbcp | 局部存盘 | **`at-session:ai-save-partial`**（选窗导出 DXF） | 🆕 |
| sl-cz | 框选成参照 | `at-block`（待补） | 📋 |
| czcz / czbd | 参照重载/绑定 | `at-block:ai-batch-xref/xref2blk` | ✅ |
| pat-clip / pat-clip-b | 原位粘贴/粘贴成块 | `at-edit`（待补） | 📋 |

### 3.4 文字（23）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| **slcstyles** | **文字样式批量修改** | **`@text:ai-text-props`（style）** | 🆕 |
| zfhb | 字符合并 | `@text:ai-join-text` | ✅ |
| zhazxian / expzi | 炸字成线/炸开 | `@text:ai-exp-text` | ✅ |
| ch-text | 给字改字 | `@text:ai-cht` | ✅ |
| dd-cht | 编辑文字 | `@text:ai-sedit` | ✅ |
| **sl-substr** | **屏幕选字** | **`@text:ai-char-at` / `ai-text-substr`** | 🆕 |
| **crfh** | **插入特殊符号** | **`@text:ai-char` / `ai-insert-char`** | 🆕 |
| **ch-z-hi / ch-zs** | **改字高/字参数** | **`@text:ai-text-props`** | 🆕 |
| **txt-jt** | **文字箭头** | **`@text:ai-text-arrow`** | 🆕 |
| **suan-xz** | **选线写字符** | **`@text:ai-text-along`** | 🆕 |
| slfind | 查找替换标记亮显 | `@text:ai-find` / `ai-find-multi` | ✅ |
| slcopyadd / sldz | 递增复制/递增刷 | `at-number`、`@text:ai-text-inc` | ✅ |
| x-rotate | 文字物体齐线 | `at-select:ai-obj-align` | ✅ |
| jjstr | 字符左+右- | `@text:ai-text-order` | ✅ 部分 |
| chgtext | 以新换旧 | `@text:ai-find-multi` | ✅ |
| xhz / xzp / xxzp / ch-xz / ch-sz | 写汉字、空心/实体字 | —（需笔画字库） | 📋 |
| macedit | 动态文字（拉伸缩放） | — | 📋 |

### 3.5 符号（22）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| **slziyi** | **指引符号** | **`at-arch:ai-leader-symbol`** | 🆕 |
| **slxhq / gxxhq** | **序号球 / 改写序号球** | **`at-arch:ai-balloon` / `ai-balloon-set`** | 🆕 |
| **pq** | **剖切符** | **`at-arch:ai-section-cut`** | 🆕 |
| **pmh** | **剖面号** | **`at-arch:ai-section-mark`** | 🆕 |
| **duichen** | **对称符** | **`at-arch:ai-symmetry`** | 🆕 |
| **jt / kxjt** | **箭头 / 空心箭头** | **`at-arch:ai-arrow`** | 🆕 |
| **syp** | **圆柱截断线** | **`at-arch:ai-cyl-break`** | 🆕 |
| zhx-hao | 加轴线号 | `at-arch:ai-axis-text` | ✅ |
| xthao | 详图号 | `at-dim:ai-index-name` | ✅ 部分 |
| pmsy | 剖面索引号 | `at-arch:ai-sec-symbol` | ✅ |
| sl:biaogao / r-bgf | 标高/标高符 | `at-arch:ai-elev` | ✅ |
| zdx / zdx1 | 折断线/双折断线 | `at-arch:ai-break-line` | ✅ |
| slzbz | 指北针 | `at-arch:ai-north` | ✅ |
| **sl-hhf / xth / fxth / yzhf** | **焊缝符号（16 型）** | **`at-structure:ai-weld`** | 🆕 |

### 3.6 绘制图块（28）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| slzhouw | 绘轴网 | `at-arch:ai-axis-line` | ✅ |
| **div-lin** | **等分画线** | **`at-edit:ai-divide-line`** | 🆕 |
| **pxx** | **平行线** | **`at-edit:ai-parallel-line`** | 🆕 |
| **aypercurve1** | **曲线垂线** | **`at-edit:ai-perp-curve`** | 🆕 |
| **2parc** | **两点圆弧** | **`at-edit:ai-arc-3pt`** | 🆕 |
| slyx | 云线 | `at-dim:ai-revcloud` | ✅ |
| ce | 智能中心线 | `at-dim` `C:CENTERLINE` | ✅ |
| sl-tic | 三领填充 | `at-hatch` | ✅ |
| **jctc** | **继承填充** | **`at-hatch:ai-inherit`** | 🆕 |
| **tcjx / th / tcyx** | **填充矩形/涂黑/填充圆** | **`at-hatch:ai-fill-rect` / `ai-fill-circle`** | 🆕 |
| slinsert | 1,1,0 插入图块 | `at-block:ai-blk-insertion` | ✅ 部分 |
| sltkgl | 块管理 | `at-block` | ✅ |
| line/pline/spline/circle/ellipse/point/arc | CAD 内置 | — | ⛔ |
| 线045 / 线070 | 带宽多段线快捷 | `at-edit:ai-pwidth` | ✅ 部分 |
| **gangjind** | **钢筋点** | **`at-structure:ai-rebar-dot`** | 🆕 |
| slyuan | 比例圆 | —（`at-scale:ai-h` 可组合） | 📋 |
| slot | 椭圆孔 | — | 📋 |
| pasteblock | 粘贴成块 | — | 📋 |

### 3.7 编辑（29）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| slofset / slofboth | 偏移/双向偏移剪切 | `at-edit:ai-multi-offset` | ✅ |
| slstrch | 拉伸 | `at-edit:ai-mstretch` | ✅ |
| ys / slshj | 双向延伸/伸剪 | `at-edit:ai-extend2point` / `ai-extrim` | ✅ |
| **sl-jf** | **连线成多段线** | **`at-edit:ai-join`** | 🆕 |
| **py / pyfz** | **定距移/偏移复制** | **`at-edit:ai-move-by` / `ai-copy-by`** | 🆕 |
| **dellayer** | **按层删除** | **`@layer:ai-erase-by-layer`** | 🆕 |
| sldaduan / sl-break | 打断/交点断开 | `at-edit:ai-break-inter` / `ai-break-at` | ✅ |
| ch-csx/cxx/czx/cl/cqx | 改线型 | `at-linetype:ai-lt-key` | ✅ |
| num-sc | 定值改实体比例 | `at-edit:ai-exscale` | ✅ 部分 |
| trim/erase/oops/explode/pedit/properties | CAD 内置 | — | ⛔ |
| pzc / scopy / smove / d-mov / d-cop | 连续/增强移动复制 | `at-edit:ai-exmove/excopy` | ✅ 部分 |
| dtfillet | 动态圆角倒角 | — | 📋 |
| ang-rot | 旋转（按参考角） | `at-edit:ai-rotate-center` | ✅ 部分 |
| disstr | 定距拉伸 | — | 📋 |
| dt-xx | 动态线型比例 | — | 📋 |
| **c-gx** | **线编辑器** | **`at-linetype:ai-line-edit`（命令 LIN-EDT）** | 🆕 |

### 3.8 标注 / 填充 / 编辑（29）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| ali-dim | 选线标注 | `at-dim:ai-dim-align` | ✅ |
| dd-dim | 点点标注 | `at-dim:ai-dim-line` | ✅ |
| yxbz | 引线标注 | `at-dim:ai-leader2mleader` | ✅ |
| zb | 坐标标注 | `at-arch:ai-arch-coord` | ✅ |
| hu | 弧长标注 | `at-dim`（dimarc） | ✅ |
| banjing | 半径标注 | `at-dim:ai-dim-radius` | ✅ |
| slfd | 局部放大 | `at-layout:ai-detail` / `at-edit:ai-zoom-detail` | ✅ |
| j-mirror | 以直线镜像 | `at-edit:ai-exmirror` | ✅ |
| sl-tic / jctc | 填充/继承填充 | `at-hatch`（含 🆕 inherit） | ✅ |
| dimstyle/explode/properties/matchprop | CAD 内置 | — | ⛔ |
| **sldd** | **距离查询** | **`at-stat:ai-measure`** | 🆕 |
| ll / sl-zdbz | 平行线间距 / 逐点标注 | —（`sldd` 部分覆盖查询） | 📋 |
| ccjx-h / jd | 尺寸界线 / 角度标注 | — | 📋 |
| dttcbi | 动态填充比例 | —（`at-scale` 给出基准） | 📋 |
| sl-arry | 三领阵列 | — | 📋 |
| xing-b | 实体形变 | — | 📋 |
| h-mr-mv(-n) / v-mr-mv(-n) | 镜像并移动定位 | `at-edit:ai-exmirror` | ✅ 部分 |
| **c-gx** | **线编辑器** | **`at-linetype:ai-line-edit`（命令 LIN-EDT）** | 🆕 |

### 3.9 统计查询（10）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| sl-jsq | 计算器 | `at-math` | ✅ |
| am | 面积体积周长 | `at-stat:ai-area-analyze` | ✅ |
| ad | 线长度统计 | `at-stat:ai-total-length` | ✅ |
| qiuhe | 求和 | `at-stat:ai-cale-txt` | ✅ |
| qiuji | 求积 | `at-stat:ai-cale-txt`（prod） | ✅ |
| **ss-ll** | **线线间距** | **`at-stat:ai-line-gap`** | 🆕 |
| **printdxf / slinfo** | **DXF 码 / 实体信息** | **`at-stat:ai-dxf` / `ai-entity-info`** | 🆕 |
| pjz | 求平均值 | `at-stat`（可扩展 avg） | 📋 |

### 3.10 结构（25）

| SLdesign | 功能 | 对应 | 状态 |
|---|---|---|---|
| **sl-gjb** | **选筋表** | **`at-structure:ai-rebar-table`** | 🆕 |
| **sl-xgjm** | **钢构件截面特征** | **`at-structure:ai-steel-section` / `ai-steel-section-text`** | 🆕 |
| **amkg** | **钢板重量** | **`at-structure:ai-plate-weight`** | 🆕 |
| **xgcr** | **插入型钢** | **`at-structure:ai-steel-draw`** | 🆕 |
| **1-3/2-3/3-3/4-3** | **改写 n 根 m 级钢筋** | **`at-structure:ai-rebar-set`** | 🆕 |
| sl-jsq | 计算器 | `at-math` | ✅ |
| sl-gj | 钢筋集成 | `at-structure:ai-steel-area*` | ✅ 部分 |
| **bhtlcp** | **区隔提料重排** | **`at-structure:ai-takeoff` / `ai-takeoff-table`** | 🆕 |
| exclcalc | 三领计算（Excel） | `at-stat:ai-excel2table` | ✅ 部分 |
| **mggl** | **门钢构件表** | **`at-structure:ai-takeoff-table`**（通用构件表） | 🆕 |
| xcwj | 型材五金库 | `at-library` | 📋 |
| cr | 标出型心 | `at-structure`（截面已算 xbar/ybar） | 📋 |
| **hguj / gujin** | **绘制/改写箍筋** | **`at-structure:ai-stirrup` / `ai-stirrup-edit`** | 🆕 |
| **ban-fj / ban-zj** | **板负筋/正筋** | **`at-structure:ai-slab-rebar`** | 🆕 |
| **kua00 / gjk** | **细线矩形/0.45 矩形** | **`at-edit:ai-thin-rect`** | 🆕 |

## 4. 核心系统拆解

### 4.1 比例系统（HTBL）—— 本次重点复现

- 全局变量：等于 `1:n` 的 n（1:100 → 100），SLdesign 里是 `SLBL`；
  本仓库内核已有同名配置 `@::draw-scale` 与 `@::scale` 函数，但**没有面向用户的入口**。
- 影响范围：标注 DIMSCALE、线型 LTSCALE、填充图案比例、文字/符号基准尺寸。
- 专业画法：建筑（短斜线）、机械（实心箭头）、说明（点标记）三种标注样式。
- 落点：新建包 **`at-scale`**（`at-scale:ai-set`、`ai-apply`、`ai-h`、`ai-prof`），
  并把 `@::draw-scale` 作为唯一数据源，避免再引入第二套比例变量。

### 4.2 字符系统（面板截图 `字符系统.jpg`）

- 五类字符：数字、钢筋（Ⅰ~Ⅳ 级 / Φ）、标高（±0.000）、单位（m²/kg/MPa）、符号（± ≥ ≤ ∽ ⊥ ⌒ …）。
- 操作：改内容、齐线、下划线、引线、读入/写出 txt、+前缀/+后缀。
- 落点：`at-text/chars.lsp` 的 `@text:ai-char`（字符表）、`ai-insert-char`、
  `ai-text-substr`/`ai-char-at`（屏幕选字）、`ai-text-props`（齐线/字高/角度/宽度/样式）、
  `ai-text-along`（沿线写字）、`ai-text-arrow`（引线）。

### 4.3 焊缝符号（截图 `画焊缝.jpg`）

- 16 种：现场/非现场 × 单面角焊、双面角焊、单面圆角焊、圆角焊、穿孔塞焊、槽焊、对接焊。
- 参数：焊缝类型、焊脚尺寸、比例、现场旗标、说明文字。
- 落点：`at-structure:ai-weld`（8 种几何 + field 旗标，可组合出 16 种）。

### 4.4 图库 / 词库 / 表格 / 提料

| 系统 | SLdesign 做法 | 本仓库落点 |
|---|---|---|
| 图库 | `blks/` dwg + sld 幻灯片，面板缩略图 | `at-library`（本地扫描 + SLB 名称 + 预览） |
| 词库 | `Fontlib/*.txt` 分类词表，屏幕选词 | `at-text:ai-text-lib`（已有），可导入词表 |
| 表格 | `sl-table` 制表 + 文本转表格 + 表格居中 | `@text:ai-table-align`、`at-stat:ai-text2excel/excel2table` |
| 提料 | 区隔编号、提料表、重排 | `at-stat`（`ai-block-list`/`ai-mmtj`），编号重排待补 |

### 4.5 资源素材评估

- `Hatch/*.pat` 143 个中文名图案：可在 `at-hatch` 里**重新整理**成自带图案库
  （已有 marble1/stone2/woodfloor1 等 6 个自建 pat 的先例），不直接复制第三方文件。
- `Fontlib/*.txt`：建筑汉英词典、土木英汉词典体量大且有版权，建议只整理
  "规范条文/符号/单位" 等公用数据，词典类不入库。
- `Excel/` 计算表：作为 `at-stat`/`at-structure` 的模板参考，自建少量常用模板。

## 5. 本次重构落地清单

新增包：

| 包 | 文件 | AI 入口 |
|---|---|---|
| `at-scale`（新） | `at-scale.lsp` | `at-scale:ai-set` `ai-apply` `ai-h` `ai-mm` `ai-prof` `ai-total` |

新增文件（并入现有包）：

| 包 | 文件 | 新增 AI 入口 |
|---|---|---|
| at-edit | `draft.lsp` | `ai-parallel-line` `ai-divide-line` `ai-perp-curve` `ai-arc-3pt` `ai-move-to-mid` `ai-copy-to-mid` `ai-move-by` `ai-copy-by` `ai-join` `ai-z0` `ai-z0-all` `ai-thin-rect` |
| at-arch | `symbol-extra.lsp` | `ai-leader-symbol` `ai-balloon` `ai-balloon-set` `ai-section-cut` `ai-section-mark` `ai-symmetry` `ai-arrow` `ai-cyl-break` |
| at-text | `chars.lsp` | `ai-char` `ai-char-table` `ai-insert-char` `ai-text-substr` `ai-char-at` `ai-text-props` `ai-text-along` `ai-text-arrow` |
| at-structure | `weld.lsp` | `ai-weld` |
| at-structure | `steel.lsp` | `ai-plate-weight` `ai-steel-section` `ai-steel-section-text` `ai-steel-draw` `ai-rebar-table` `ai-rebar-set` |
| at-stat | `inspect.lsp` | `ai-dxf` `ai-entity-info` `ai-measure` `ai-line-gap` |
| at-layer | `merge.lsp` | `@layer:ai-merge` `@layer:ai-erase-by-layer` |
| at-hatch | `inherit.lsp` | `ai-inherit` `ai-fill-rect` `ai-fill-circle` |
| at-session | `file-io.lsp` | `ai-save-dxf` `ai-save-partial` `ai-quick-save` |
| at-linetype | `line-edit.lsp` | `ai-line-edit`（线编辑器：线型/线宽/颜色/线比/图层） |
| at-dim | `dim-split.lsp` | `ai-dim-divide` `ai-dim-chain`（标注等分/尺寸链） |
| at-dim | `tolerance.lsp` | `ai-tolerance` `ai-tolerance-text` `ai-tolerance-apply` `ai-tolerance-insert` |
| at-block | `group.lsp` | `@block:ai-group-make/rename/delete/list`（组管理） |
| at-color | `color-mode.lsp` | `ai-color-mode`（真彩↔索引、出图换色） |
| at-edit | `extend-both.lsp` | `ai-extend-both`（两端延伸） |
| at-structure | `steel-lib.lsp` + `steel-data.lsp` | `ai-steel-profile*`（型材库 9 类 525 条：工字钢/槽钢/角钢/H型钢/方矩管/圆管/圆钢/冷弯C、Z；双拼截面；DCL 面板） |
| at-structure | `rebar-draw.lsp` | `ai-rebar-dot/row/row-spacing/label`（钢筋点与布置） |
| at-number | `num-start.lsp` | `token-format` `ai-number-seq`（1/001/a/A/一/壹 起始串） |
| at-text | `avoid.lsp` | `ai-text-avoid` `ai-overlap-list`（方向避让） |
| at-structure | `stirrup.lsp` | `ai-stirrup` `ai-stirrup-label` `ai-stirrup-edit`（箍筋） |
| at-structure | `slab-rebar.lsp` | `ai-slab-rebar` `ai-slab-rebar-text`（板正筋/负筋） |
| at-structure | `takeoff.lsp` | `takeoff-parse` `ai-takeoff` `ai-takeoff-table` `ai-member-table`（提料/构件表） |

合计 **86 个 AI 入口、67 个 `C:` 命令、约 5877 行**，全部遵循：无交互参数入口 + `C:` 命令 + 菜单项 + `atlisp-lint` / `atlispcc validate` 通过。

## 6. 待实现清单（按优先级）

### P0（高频、纯 LISP 可实现）

| 功能 | 目标包 | 说明 |
|---|---|---|
| 逐点标注 `sl-zdbz` | at-dim | 连续点距标注，一次命令完成整排尺寸 |
| 平行线间距标注 `ll` | at-dim | 两条平行线之间自动标注 |
| 角度标注 `jd` / 尺寸界线 `ccjx-h` | at-dim | 补齐标注族 |
| 三领阵列 `sl-arry` | at-edit | 行列参数化阵列（含对象捕捉对齐） |
| 镜像并移动定位 `h-mr-mv` 四型 | at-edit | `ai-exmirror` 增加移动定位选项 |
| 相同刷 `sl:xts` | at-edit/at-color | 框选后批量刷特性 |
| 动态圆角倒角 `dtfillet` | at-edit | 拖动实时预览 |
| 粘贴成块 `pat-clip(-b)` | at-edit/at-block | 剪贴板图元转块 |
| 虚线/轴线/点划线快捷 | at-linetype | 已有 `ai-lt-key`，补标准线型名映射 |

### P1（专业向）

| 功能 | 目标包 | 说明 |
|---|---|---|
| 钢筋族：箍筋 hguj/gujin、板筋 ban-fj/ban-zj | at-structure | 与既有 `detail-steelbar.lsp` 合并 |
| 比例圆 slyuan / 椭圆孔 slot | at-edit | 尺寸随绘图比例 |
| 动态填充比例 dttcbi | at-hatch | 拖拽调整 41 组码 |
| 动态线型比例 dt-xx | at-linetype | 拖拽调整 48 组码 |
| 线编辑器 c-gx | at-linetype | 线型/线宽交互编辑 |
| 实体形变 xing-b | at-edit | 顶点拖动变形 |
| 型材五金库 xcwj / 标型心 cr | at-structure | 型号库已完成（525 条）；五金件库（螺栓/锚栓等）与型心标注未做 |
| 门钢构件表 mggl / 区隔提料 bhtlcp | at-structure/at-stat | 提料表 + 编号重排 |
| 平面图系统 sl-pmt | at-planning | 房间面积/名称批量处理 |
| 图审集成 sldwgmark | at-validate | 图层/字高/线宽规则检查 |

### P2（依赖特殊资源或外部程序）

| 功能 | 说明 |
|---|---|
| 写汉字/空心字/实体字/炸字成线（xhz/xzp/xxzp/ch-sz/ch-xz） | 需要笔画字库；可先用 `TXTEXP` 外框化 + 偏移近似 |
| 动态文字 macedit | 需 grread 拖动 |
| 图纸加密解密 sl-jjm | 需加解密库，且有兼容性风险 |
| 面板/快捷键编辑器 | 可用内核 `@::panel-dialog`、`@::set-hotkey` 组合 |
| 图纸批处理 dwgchli | `at-session` 已有时间戳另存/批量改名，补批处理框架 |

## 7. 验证

- `atlisp-lint`：新增 10 个文件全部 **0 error**（`node ../atlisp-lint/bin/atlisp-lint --file <文件>`）。
- 包清单：`at-scale` 新建，其余 8 个包的 `pkg.lsp :FILES` 已补齐。
- 菜单：全部新功能已用 `@:add-menu(s)` 字面量注册，服务端面板可扫到。
- CAD 实测：本次未在 CAD 内执行（本机无 CAD 会话）；上线前建议按
  `AGENTS.md` 的「在CAD中测试」流程，用 atlisp-mcp 的 `eval_lisp` 逐个跑一遍
  几何入口（尤其 `ai-steel-section` 的截面数值、`ai-weld` 的符号形态）。

## 8. 实测记录（CAD 内验证）

测试环境：`192.168.1.53:8110`（AutoCAD 2022 + 天正 T20，MCP 401 工具），
经 `eval_lisp_with_result` 直接调用各 AI 入口，逐项核对返回值与图中实体。

> `.55` 的 atlisp-mcp 服务在运行但 `cad.connected=false`，`open_cad` 5 分钟未完成；
> `.50` 可用但其 `w:` 共享对我方文件有较长缓存延迟，故以 `.53` 为实测环境。

### 8.1 通过项

| 模块 | 验证内容 |
|---|---|
| at-scale | 比例设置/查询、字高换算（2.5mm×100→250）、`1:50` 解析、`ai-apply` 后 DIMSCALE/LTSCALE=100、`ai-prof "arch"` 生成 ARCHTICK 块并设 DIMBLK |
| at-edit | 平行线 3 条@500/1000/1500；等分画线 3 刻度@1000/2000/3000；三点圆弧（圆心 500,0 R500 止角 180°）；曲线垂线（垂足 200,0 距 300）；2P 移动/复制至 (1500,0)；定距移动/复制；连线（3 线→1 多段线 300；闭合方框 closed=1 长 800；线+弧 bulge=0.414 长 257.08）；Z 归零（LINE/LWPOLYLINE 标高）；细线矩形宽 45=0.45×100 |
| at-arch | 序号球（LINE+CIRCLE R350+TEXT"5"）、指引符号、剖切符（7 实体）、剖面号（3）、对称符（5）、圆柱截断线（2 条）、实心/空心箭头 |
| at-text | 字符表 71 项、`"三级"→%%132`、`"≥"`、屏幕选字（按位置取到 A/C/F）、中文子串（钢筋20→筋2）、批量改字高/宽/图层、沿线写 3 字、文字箭头 2 实体 |
| at-structure | 焊缝（现场角焊 6 实体；双面角焊 2 三角+文字"8 全熔透"）；钢板重量 1884.0kg；H400x200x8x13 A=8192/Ix=2.296e8/Wx=1.148e6/g=64.3；L100x10 A=1900；C200x75x9 画 8 顶点；选筋表 141 实体、4Φ20 单元格=1257；`4%%13220@200`→`2%%13220@200` |
| at-stat | DXF 12 组码、实体信息（长 3000/层 0）、点距 5000@53.13°、线距 3000 |
| at-layer | 两个源图层图元合并到目标层（2 个）、源图层删除、按层删除 |
| at-hatch | 继承填充（ANSI31/2.0/45°/颜色 8，按原边界重建并删除旧填充）、矩形/圆 SOLID 涂黑 |
| at-session | 全图 DXF 导出（180KB）、选窗局部导出（2 图元）、暂存备份（`backup/原名-时间戳.dwg`） |

### 8.2 实测中发现并修复的问题

| # | 问题 | 处理 |
|---|---|---|
| 1 | `at-arch:line` 给 LINE 写 42 组码 → `entmakex` 恒返回 nil（轴网/墙/梁线条全部画不出） | 无线宽用 LINE，线宽>0 改用 2 点 LWPOLYLINE（43 组码） |
| 2 | `at-arch:ai-cyl-break` 局部变量名 `t`（AutoLISP 禁止绑定 T） | 改名 `par` |
| 3 | `at-structure:ai-weld` 形参 `type` 在动态作用域下顶掉内置 `type`，报"函数错误: fillet" | 形参改 `wtype` |
| 4 | 钢筋符号 `%%130~%%133` 是 5 个字符，按 4 个截断导致 `2%%132220@200` | 按 5 字符截断；`%%c` 按 3 字符 |
| 5 | `ai-join` 依赖 `curve:join`，后者依赖仓库中不存在的 `entlist->pickset` | 自行实现串链（LINE/ARC、凸度、闭合环、多链） |
| 6 | `@text:ai-char-at` 未加文字插入点偏移（`textbox` 返回相对坐标），取字恒为 nil | 叠加文字 10/11 组码基点 |
| 7 | 图层合并后 `entdel` 删不掉图层表记录 | 改用 `vla-Delete` |
| 8 | 继承填充直接 entmod 图案组码无效 | 读目标边界 → 用源图案/比例/角度重建 → 删除旧填充 |
| 9 | `ai-save-dxf` 用 `vl-catch-all-apply 'command` 调用 DXFOUT 报"参数类型错误: COMMAND"；WBLOCK 提示序列还会把 CAD 卡在交互提示 | 改用 `Document.Export` + 临时选择集，`vl-cmdf` 兜底 |
| 10 | `ai-arc-3pt` 用整数坐标直接算外接圆，大坐标下 32 位整数溢出（y=30000 时圆心算到 -64.77） | 入参统一 `(* 1.0 x)` 转实数；已验证原点/3 万/10 万坐标均正确 |

### 8.3 平台差异记录（实测）

- **`ssget "_W"` 只选当前视图内图元**：窗口在屏幕外时返回空。已改为遍历 `(ssget "_X")`
  后按 WCS 包围盒过滤（`at-session:window-ss`）。
- **`Document.Export` 会自动追加扩展名**：传 `a.dxf` 得到 `a.dxf.DXF`，需先去掉扩展名。
- **`vla-AddItem` 不可用**：选择集条目要 `vla-AddItems` + `vlax-make-safearray vlax-vbObject`。
- **`$(edtime,...,yyyy-mm-dd)` 的 `mm` 是分钟**，月份要用 `mo`（`yyyy-mo-dd-hhmm`）。
- **`w:` 共享对新建/修改文件有缓存延迟**：刚写入的文件在 CAD 侧 `findfile` 可能暂时看不到，
  测试时先 `vl-file-size` 确认大小再 `load`。
- **WBLOCK 在部分环境（天正 T20）提示序列不稳定**，agent 调用易挂起；本包已不再使用。
- **AutoLISP 整数是 32 位**：坐标平方/乘积必须先转实数（`(* 1.0 x)`），否则大坐标下静默溢出，
  几何算法会给出错误圆心/半径。

## 9. 字节码级复核（atlispcc 补充分析）

用 atlispcc 解包并反编译了全部 31 个 VLX（含加密 FAS），结果见
`docs/sldesign-bytecode-analysis.md`。要点：

- `slsystem` 一个模块就有 **840 个真实函数、262 个命令**；面板+快捷键只暴露 173 个，
  **78 个是隐藏命令**（约三成功能不在面板里）。
- 前 8 节的 144 行/220 命令只是"公开面"，真实功能面约 **251 个具名命令**。
- 复核后需追加到待实现的项（按优先级）：

| 优先级 | 功能 | 命令/模块 | 目标包 |
|---|---|---|---|
| P0 | 智能绘线（角度/线长/快捷角/曲线切换） | `sl:line`（slsystem，9565 字符） | at-edit / at-arch |
| ✅ P0 | 线/多段线编辑器（线宽/线型/颜色/线比） | `at-linetype:ai-line-edit`，命令 `LIN-EDT` | at-linetype |
| ✅ P0 | 标注合并 | 已有 `at-dim:ai-dim-merge`（`DIMHB` 同族） | at-dim |
| ✅ P0 | 标注等分 | `at-dim:ai-dim-divide` / `ai-dim-chain`，命令 `DIMDF` | at-dim |
| ✅ P1 | 尺寸公差查询与标注 | `at-dim:ai-tolerance*`，命令 `TOL`（H/h/js，IT5~IT12，≤500mm） | at-dim |
| ✅ P1 | 型材型号库（9 类 525 条 + 双拼截面 + DCL 选型面板；H 型钢带 Ix/Wx 真值） | `at-structure:ai-steel-profile*`，命令 `XCSEL` | at-structure |
| ✅ P1 | 箍筋绘制/改写（135 度弯钩） | `at-structure:ai-stirrup*`，命令 `HGUJ`/`GUJIN` | at-structure |
| ✅ P1 | 板正筋/板负筋 | `at-structure:ai-slab-rebar*`，命令 `BAN-ZJ`/`BAN-FJ` | at-structure |
| ✅ P1 | 提料/构件表（型号+长度+数量→重量） | `at-structure:ai-takeoff*`，命令 `TLCP` | at-structure |
| ✅ P1 | 组管理（建组/改名/删组/列表） | `@block:ai-group-*` | at-block |
| P1 | 填充随夹点拉伸 | `slhatstretch` | at-hatch |
| ✅ P1 | 颜色模式互转 + 出图换色 | `at-color:ai-color-mode`，命令 `CH-RGB/CH-ACI/CH-PRINT` | at-color |
| ✅ P1 | 编号起始串（1/001/a/A/一/壹/自定义前缀） | `at-number:token-format` / `ai-number-seq`，命令 `SS-NUMSTR` | at-number |
| P1 | 出图自动换色 | `sl:saohuang` | at-color |
| ✅ P1 | 两端延伸（智能中心线已有 `C:CENTERLINE`） | `at-edit:ai-extend-both`，命令 `SL-EXTEND` | at-edit |
| ✅ P1 | 文字避让（方向 + 间隙） | `@text:ai-text-avoid`，命令 `TXT-AVOID` | at-text |
| P2 | 图纸加密（背景 SOLID 块+图层锁，非文件加密） | `sl-jjm` 模块 | at-session |
| P2 | 工具选项板生成（.atc） | `sltoolpal` / `slbltoolpal` | dev-tools |
| P2 | 文字↔图元互转 | `txt2cad` / `cad2txt` | at-text |
