# at-bim 功能扩展计划（BIM 3D 建模与交付）

> 目标：在 **不离开 CAD、不装插件、不联网** 的前提下，把二维建筑图长成带语义的三维模型，
> 并能出工程量、出平立剖、导出 IFC。
>
> 本文件是**计划**（2026-11-13 立项），进度按里程碑回填。§2.3 的技术前提已在测试 CAD
> （`ACADVER` = `24.1s (LMS Tech)`，`PROGRAM` = `acad`，即 ZWCAD 24.1s）上通过 MCP
> `eval_lisp` **实测**，不是照文档推测。

## 1. 定位与边界

### 1.1 为什么新建 `at-bim` 而不是塞进现有包

| 现有资产 | 它是什么 | 为什么不够 |
|---|---|---|
| `at-3d` | 曲面/实体**通用**工具（选点剖切、路径剖切） | 没有构件语义、楼层、属性，且本身有 P0 缺陷（`(in-package :cl)`） |
| `at-arch` | **二维**建筑制图（墙=双线、柱=闭合多段线+填充、门窗=块） | 全部 Z=0，没有高度/厚度参数化，没有构件身份 |
| `at-structure` | 二维结构详图（钢筋面积、柱截面） | 同上，且面向施工图不是模型 |
| `mcp-server` 3D 工具 | **图元级** box/extrude/boolean/slice | 不知道什么是"墙"，也不保存参数 |
| `tg306`（私有包） | 钢接框架：**2D 结构平面识别**（柱/梁/轴线）+ **IFC4 导出器**（1210 行）+ 碰撞检测 | 只服务 22TG306 体系：绑定 `beam-yz`/`柱` 块名与属性、单层、只有矩形截面、无 PSet；中文名直接写会变 GBK 字节 |
| `agent/bim-exporter` | 让 LLM 直接"编" IFC 文本 | 实体引用、几何、GUID 都不可靠，只能演示 |

→ 新建 `at-bim`，只依赖 `base`，对 `at-arch` / `at-structure` / `at-stat` 用
**可选软依赖**（`(if (null at-arch:...) (require 'at-arch:*))`），不反向依赖。
命名空间前缀 `at-bim:`。

**`tg306` 是例外：它是已有成果的来源，不重复造。** at-bim 优先把 tg306 里
「与业务无关、可复用」的部分移植/泛化（IFC4 实体构造器、平行线对识别、共线合并、
文字索引、碰撞检测骨架），tg306 特有的钢板/螺栓/连接件导出留在 tg306，详见 §2.4。

### 1.2 做什么

| 方向 | 内容 |
|---|---|
| 建模 | 墙 / 柱 / 梁 / 板 / 门窗 / 楼梯 的三维实体生成，含洞口扣减与节点处理 |
| 语义 | 构件类型、楼层、参数、属性集（PSet）、材料 |
| 上游 | 二维图 → 三维：识别 `at-arch` 的双线墙、柱轮廓、门窗块 |
| 下游 | 工程量/明细表、平面/立面/剖面、IFC、三维视图与剖切 |
| 校验 | 构件重叠、洞口越界、悬空构件、实体与参数失同步 |

### 1.3 不做什么（明确边界，避免期望失控）

- 不做几何内核：B-rep 全部交给 ACIS（`vla-*` / `command`），不自己写布尔
- 不做完整 IFC4 认证：只做"IfcOpenShell / Revit / Navisworks 能打开并读到构件+属性"的子集
- 不做多专业协同平台、云版本管理、权限
- 不做 Revit 式族编辑器，只做**参数化构件模板**（类型 + 参数）
- 不做渲染级材质/光照，P2 只做基本材质与日照（`lib/src/sun`）

### 1.4 实现进度（2026-11-13）

| 里程碑 | 状态 | 说明 |
|---|---|---|
| M0 基础设施 | ✅ | 探测/环境/语义/项目/楼层 |
| M1 构件建模 | ✅ 6/8 | 墙柱梁板楼梯洞口；门窗实体只在 IFC 侧 |
| M2 二维↔三维 | ✅ 7/7 | 双线/柱梁/轴网/门窗识别（含共线合并）、平面重绘、楼层、自检、立/剖面 |
| M3 属性交付 | ✅ 7/7 | PSet 模板/批量编辑、明细表、JSON 往返、IFC、校验 |
| M4 视图校验协同 | ✅ 7/7 | 显隐、范围框、碰撞、钢筋、管线/设备、MCP 工具、材质 |
| M5 打磨发布 | 🔄 | ZWCAD 24.1s 双机复测通过；guard / 标准层复制 / 性能基线 / 发布预检脚本已补，README 版本对齐 0.8.0；兼容性自测入口 `at-bim:ai-compat` 已补；先行版待上传；AutoCAD/GStarCAD/BricsCAD 待真机实测 |
| M6 天正 DXF 导入 | ✅ v0.4.1 | TCH_* 解析、自动楼层、测量原点、墙/柱/洞/房间导入、IfcSpace、T3 补南北墙 |
| M7 楼地面 / 楼层对齐 | ✅ v0.4.2+ | `FLOOR`（IfcSlab）；`ALIGN` 设置/自动/apply；导入默认 `AUTO` 结构栅格投票（2026-12-14 修正上下层错位） |
| M8 当前/外部 DWG → IFC | ✅ v0.6.0 | `DXFOUT` + TCH/T3 自动识别 + 楼地面 + IFC；现有模型直接导出 |

> 闭环已通：**识别/画构件 + 开洞 → 楼层 → 明细表/CSV/JSON → IFC4 → 立/剖面**，
> 并可通过 9 个 `bim_*` MCP 工具由 AI 直接调用
> （IfcOpenShell schema + EXPRESS 双 0 error，几何体积回读一致）。

## 2. 现状与可行性

### 2.1 可复用的现有资产

| 来源 | 复用内容 |
|---|---|
| `base` | `@:define-config`、`push-var`/`pop-var`、DCL 框架、`plot:*` |
| `lib/src/entity` | `entity:make-lwpolyline`、`entity:getdxf`、`entity:getbox`、`entity:make-*` |
| `lib/src/curve` | `curve:length`、`curve:pline-3dpoints`、`vlax-curve-*` 封装 |
| `lib/src/geometry` | `geometry:transform`、`geometry:on-segment`、UCS 换算 |
| `lib/src/matrix` + `vectra` | 旋转矩阵、`vectra:vector-*`、`vectra:xprop-*` |
| `lib/src/xdata` | `xdata:set`/`xdata:get`（构件索引） |
| `at-arch` | 双线墙/柱/梁/门窗/轴网的**二维几何算法**（`at-arch:draw-wall`、`at-arch:col-shape-pts`、`at-arch:door-geo`） |
| `at-stat` | 表格写入、Excel/CSV 导出（明细表直接复用） |
| `at-layer` | 图层状态（楼层显隐复用） |
| `at-3d` | 剖切思路（先修 P0 再谈复用） |

### 2.2 缺口清单

1. 没有"构件"这一层抽象：二维图元到三维实体之间没有任何映射
2. 没有 Z 向数据：标高、层高、构件底/顶标高
3. 没有语义存储规范：属性往哪写、怎么查、怎么跨会话存活
4. 没有批量建模的**无交互**入口（现有 `at-arch:ai-*` 都是二维）
5. 没有三维校验、没有工程量、没有 IFC
6. `at-3d` 的 P0 bug（`(in-package :cl)`）和全局变量污染必须先处理，否则同会话里调用会互相影响

### 2.3 能力探测（2026-11-13 实测，MCP `eval_lisp_with_result`）

| 探测项 | 实测结果 | 对设计的影响 |
|---|---|---|
| `command` / `command-s` | 均为 `SUBR`，都存在 | 命令兜底可用 |
| `entmakex` 闭合 LWPOLYLINE → `_.extrude` | 得到 `3DSOLID`，体积 18 000 000 000（3000×2000×3000） | 基础拉伸可行 |
| `_.region` + `vla-AddExtrudedSolid` | ✓ 体积同上 | **可全程免 command** |
| `vla-AddBox` | ✓ 体积 6 000 000 000 | 柱/梁/板可用 box 快路径 |
| `vla-Boolean` | **0=并**（1.875e9）、**1=交**（0.125e9）、**2=差**（0.875e9）、3 报"参数 Operation 无效" | 枚举必须**运行时探测**，不能硬编码 |
| `vla-AddExtrudedSolidAlongPath` | 存在；XY 截面沿 X 向路径调用报"基本建模失败" | 截面须垂直于路径，需正确姿态复测；曲线构件先分段 |
| `vla-AddRevolvedSolid` | 存在（未实测调用） | 旋转体/回转楼梯备用 |
| `vla-AddLoftedSolid` / `vla-AddSweptSolid` | **不存在** | 放样/扫掠只能走 `_.loft` / `_.sweep` 命令 |
| `vla-CheckInterference` | 存在，但直接传对象报 `variantp` 错误 | 签名待定；首版用参数化包围盒粗检 |
| `vla-get-Volume` | ✓ 精确 | 工程量、一致性校验都靠它 |
| `vla-GetBoundingBox` | 存在（需 by-ref 参数） | 包围盒粗检 |
| `vlax-ldata-put/get`（实体） | ✓ 支持**嵌套表**（`("PSET" ("a" . "b") ("c" . T))`） | 语义存储方案成立 |
| `vlax-ldata-put/get`（`namedobjdict`） | ✓；但**键名不能含冒号**——`"ATBIM:PROJ"` 静默失败，`"ATBIM-PROJ"` 正常 | 键名统一用 `-` 分隔 |
| `vlax-ldata-put`（`vla-get-activedocument`） | ✗ 报"无对象 ID" | 图形级数据只能挂 `namedobjdict` |
| `entmod` 给 `3DSOLID` 追加 XData | ✓ `(1000 . "ID") (1070 . n)` 可写入、`ssget` 可筛 | **XData 索引 + LData 载荷**方案成立 |
| `ssget` 的 XData 过滤 | 必须写 `'((0 . "3DSOLID") (-3 ("ATBIM")))`；`(cons 1001 ...)` 报"列表值错误" | 写进代码注释，避免踩坑 |
| `DELOBJ` | 默认 **3**（`_.region`/`_.extrude` 会删轮廓） | 必须保存/恢复 |

**结论**：不需要几何内核。建模主路径 = `vla-AddBox` / `_.region`+`vla-AddExtrudedSolid` /
`vla-Boolean`，全程无提示、可脚本化、可批量；命令只做兜底（loft/sweep/异形）。

> 以上结论已落成 M0 骨架 `at-bim.lsp`（`at-bim:probe` / `at-bim:probe-boolean` /
> `at-bim:set-data` / `at-bim:tag` / `at-bim:elems` / `at-bim:bool`），并在 ZWCAD 24.1s 上跑通：
> 并集 1.875e9、差集 0.875e9、构件 XData 可筛、项目数据可读写、编号可递增。
>
> M3-5（IFC 核心）已整体落地：`ifc-write.lsp`（值/行/文件/GUID/转义）+ `ifc-core.lsp`
> （单位/上下文/项目-多楼层/placement/任意轮廓/构件/洞口/材料/PSet/关系）。
> 用 IfcOpenShell 0.9 对两层小楼样例做 schema + EXPRESS 规则双校验，**0 error**；
> 几何回读正确（含门洞扣减），中文名 `\X2\` 转义后可正确读回。详见 §7.3。

### 2.4 复用 `tg306` 已有成果（私有包 → `at-bim`）

`../private-packages/tg306/` 已经把"2D 结构平面 → 3D 构件 → IFC4"整条链路跑通过，
at-bim 的 M2/M3/M4 直接站在它上面，不重复造轮子。

| tg306 资产 | 规模 | at-bim 怎么用 | 归属 |
|---|---|---|---|
| `tg306-ifc.lsp`：`ifc-e` / `ifc-s` / `ifc-l` / `ifc-real` / `ifc-length` | ~120 | **原样移植**：IFC 值格式化与实体写出行 | `at-bim/ifc-write.lsp` |
| `ifc-siunit` / `unitassignment` / `geometricreprcontext` / `ownerhistory` | ~150 | **原样移植**：单位、坐标系、OwnerHistory | 同上 |
| `ifc-project` / `site` / `building` / `buildingstorey` / `relaggregates` / `relcontainedinspatialstructure` | ~180 | 移植，**扩成多楼层**（tg306 只导单层） | 同上 |
| `ifc-cartesianpoint` / `direction` / `axis2placement3d` / `localplacement` | ~60 | 原样移植 | 同上 |
| `ifc-rectangleprofiledef` / `extrudedareasolid` / `shaperepresentation` / `productdefinitionshape` | ~90 | 移植，**增加** `IfcArbitraryClosedProfileDef` + `IfcPolyline`（任意轮廓：墙、异形柱） | 同上 |
| `ifc-guid` | ~15 | 移植，**改为**由构件 ID 确定性生成并回写 LData（tg306 是 LCG 随机，每次导出都变） | 同上 |
| `ifc-validate` | ~25 | 移植，扩展：实体计数、引用完整性、中文转义检查 | 同上 |
| `ifc-beam` / `ifc-column` / `ifc-slab` / `plate` / `mechanicalfastener` | ~120 | 梁/柱/板移植；钢板/螺栓**留在 tg306** | `at-bim` + tg306 |
| `ifc-make-rect-beam` / `ifc-make-vert-column` / `ifc-make-slab` | ~100 | 改造成**按参数/按 LData**，不再读 `beam-yz`/`柱` 块 | `at-bim` |
| `ifc-export-beam-end-joint` / `bolt-grid` / `steel-plate` | ~250 | tg306 专用（22TG306 钢连接件），**保留在 tg306**，后续改为调用 at-bim 的 IFC 核心 | tg306 |
| `bim:find-grids` / `find-columns` / `find-beams` / `merge-beams` / `line-cache` / `text-nearby` | ~700 | **移植 + 去块名耦合**：作为 `at-bim:recognize-*` 的识别内核；墙/门窗识别新增（已落地，见 M2 完成记录） | `at-bim/recog-stru.lsp` / `recog-wall.lsp` |
| `bim:visualize` / `highlight-beam-lines` | ~120 | 移植：识别结果高亮（`at-bim:recognize-highlight` / `-reset`），调试与用户确认都用得上 | `at-bim/recog-stru.lsp` |
| `tg306-collision.lsp` + `tg306-collision.py` | ~260 | 移植 LISP 侧（JSON 导出/回写标记）；Python 引擎保留为可选精检 | `at-bim/clash.lsp` |
| `tg306:bom-estimate` | ~80 | 移植为工程量统计的一个模板 | `at-bim/schedule.lsp` |

**分工原则**

- **搬**：与 22TG306 无关、任何 BIM 模型都能用的（IFC 值/实体构造、几何放置、
  平行线对/共线合并、文字索引、校验、碰撞骨架）
- **留**：绑死钢连接件体系的（翼缘板/腹板/环板/螺栓阵列/柱底柱顶详图）
- **改**：tg306 里"读块名+动态块属性"的地方，at-bim 改成"读 LData 参数"

**移植时必须一起修的三处**

1. **全局状态**：tg306 用 `*ifc-fp*` / `*ifc-id*` / `*ifc-guid-entropy*` 等裸全局变量，
   且 `(in-package :autolisp)` 只保证自己不被包污染；at-bim 统一改成 `*at-bim:ifc-*`
   前缀，写文件句柄走形参，避免两个包同时导出时串号
2. **中文编码**（实测）：本机 `DWGCODEPAGE = ANSI_936`，`(open ... "w")` 按 ANSI 写，
   `"中A"` 落盘 3 字节 = GBK。tg306 的 `ifc-s` 直接把中文名包进单引号 → IFC 非法。
   at-bim 必须做 `\X2\XXXX\X0\` 转义（见 §5.6）
3. **单层假设**：`tg306:ifc-init-export` 只建一个 `IfcBuildingStorey`；at-bim 按
   `LEVELS` 循环建层并各自 `IfcRelContainedInSpatialStructure`

### 2.5 tg306 IFC 实现的规范缺陷（移植时已修）

用 IfcOpenShell 0.9 校验 tg306 的写法，发现下面这些问题（at-bim 已全部修正，
所以**不要照抄** tg306 的实体参数表，照抄会被 Revit 拒绝）：

| # | tg306 写法 | 问题 | at-bim 做法 |
|---|---|---|---|
| 1 | `IfcOrganization('@lisp',$,$,$)` | 只有 4 个属性；IFC4 是 5 个（Identification 在最前），`Name` 落到必填位却给了 `$` | `($,'@lisp',$,$,$)` |
| 2 | `IfcProject(guid,owner,name,$,$,phase,(ctx),unit)` | 缺 LongName 槽位，phase 顶到 ObjectType，Units 落到 Phase | 9 属性：`guid,owner,name,$,$,$,phase,(ctx),unit` |
| 3 | `IfcBuilding(…13 个属性)` / `IfcBuildingStorey(…11 个)` | 比规范多一个（Building 12 / Storey 10） | 按规范逐个核对 |
| 4 | `IfcRectangleProfileDef(AREA,name,x,y)` | 缺必填槽位 Position，XDim 顶到 Position 上 | 补 `IfcAxis2Placement2D`，写 5 个属性 |
| 5 | `ifc-guid` 随机 22 字符 | 首位必须是 `0..3`（22×6=132 位，首位只装 2 位）；否则报 "Guid first character must be 0-3" | 生成后把首位压到 `0-3` |
| 6 | 轮廓用 3D `IfcPolyline` 点 | 违反 `IfcArbitraryClosedProfileDef.WR1`（outercurve.Dim = 2） | 轮廓点用二维 `IfcCartesianPoint` |
| 7 | `IfcOwnerHistory(...,.ADDED.,$,...)` | 无 LastModifiedDate 时 ChangeAction 只能是 NOCHANGE/NOTDEFINED | 用 `.NOCHANGE.` |

**许可证提示**：`tg306` 是私有包（`(:OPENSOURCE . 0)`），`at-bim` 会公开发布。
只搬"通用 IFC 构造/识别算法"，不搬 22TG306 的业务知识（连接件尺寸公式、标准表、
详图规则），避免把私有体系的实现细节公开。


## 3. 数据模型

### 3.1 三层结构

```
项目 PROJECT          namedobjdict 的 LData "ATBIM-PROJ"
 ├ 楼层 LEVEL         名称 / 标高 / 层高 / 是否标准层
 │   └ 构件 ELEMENT    类型 / 参数 / PSet / IFC GUID
 └ 设置 / 类型模板 / 版本
```

### 3.2 构件身份：XData 索引 + LData 载荷

| 存储 | 位置 | 内容 | 理由 |
|---|---|---|---|
| 索引 | 实体 XData，APPID `ATBIM` | `(1000 . "W-L1-0007") (1070 . 1)` | `ssget` 一次筛出全部构件，不用逐实体读 LData |
| 载荷 | 实体扩展字典，键 `ATBIM-ELEM` | 参数表 + PSet（嵌套表） | XData 单串 255 字节/总 16KB 不够；LData 无此限 |

构件数据结构（LData）：

```lisp
(("VERSION" . 1)
 ("ID" . "W-L1-0007")
 ("CLASS" . "WALL")                       ; 与 IFC 实体名的映射见 §5.6
 ("TYPE" . "WALL-200")
 ("LEVEL" . "L1")
 ("PARAMS" ("PTS" (0.0 0.0) (3000.0 0.0))
           ("TH" . 200.0) ("H" . 3000.0) ("Z" . 0.0))
 ("PSET" ("IsExternal" . T) ("FireRating" . "2h"))
 ("GUID" . "0YvQZ8hXr0kPjB7mWp3xYt")     ; 首次导出时生成，回写保证多次导出稳定
 ("SRC" . "at-arch"))                     ; 来源：手工 / at-arch / ifc
```

> 键一律用**字符串**，不用 `:KEYWORD`：AutoLISP 的 `:KEYWORD` 是普通符号，动态构造时
> 不加引号会静默求值成 `nil`（实测踩过），字符串在拼装和 JSON 往返时都更安全。

### 3.3 ID 与 GUID

- ID：`<类型码>-<楼层>-<4位序号>`，如 `W-L1-0007`、`C-L2-0012`；删除不复用
- 类型码：`WALL/COLUMN/BEAM/SLAB/DOOR/WINDOW/STAIR/OPENING` → 1070 组码 1..8
- IFC GUID：22 字符 base64（IFC 规定的压缩 GUID），首次导出生成并回写 LData；
  再次导出沿用，保证跨次导出引用稳定

### 3.4 图层 / 颜色约定（可配置）

`@:define-config` 默认值，与 `at-arch` 的 `WALL/COLUMN/BEAM` 区分开，避免混用二维层：

| 构件 | 默认图层 | 颜色 | 配置项 |
|---|---|---|---|
| 墙 | `BIM-WALL` | 7 | `@bim:layer-wall` |
| 柱 | `BIM-COLUMN` | 2 | `@bim:layer-column` |
| 梁 | `BIM-BEAM` | 3 | `@bim:layer-beam` |
| 板 | `BIM-SLAB` | 8 | `@bim:layer-slab` |
| 门 / 窗 | `BIM-DOOR` / `BIM-WINDOW` | 4 / 5 | `@bim:layer-door` / `-window` |
| 楼梯 | `BIM-STAIR` | 6 | `@bim:layer-stair` |
| 洞口 | `BIM-OPENING`（不打印） | 9 | `@bim:layer-opening` |

### 3.5 版本与迁移

- 项目数据带 `("VERSION" . n)`，`at-bim:migrate` 按版本补字段，只增不改语义
- 构件级 `"VERSION"` 用于兼容旧数据；读不到就按"未标记"处理，不报错

## 4. 功能清单

### M0 基础设施（P0，≈40h）

| # | 功能 | 入口 | 说明 | 状态 |
|---|---|---|---|---|
| M0-1 | 包骨架 / 菜单 / README | — | `pkg.lsp` + 菜单注册（菜单必须字面量，服务端面板要能扫到） | ✅ v0.0.1 |
| M0-2 | 能力探测 | `at-bim:probe` / `at-bim:ai-probe` | 方法存在性 + 布尔枚举实测 + 缓存到 `*at-bim:cap*` | ✅ |
| M0-3 | 环境保存恢复 | `at-bim:env-save` / `at-bim:env-restore` | `DELOBJ`/`OSMODE`/`CMDECHO`/`CLAYER`/`INSUNITS`，配 `UNDO Begin/End` | ✅ |
| M0-4 | 数据模型 CRUD | `at-bim:set-data` / `get-data` / `tag` / `elems` | XData 索引 + LData 载荷 | ✅ |
| M0-5 | 项目/楼层 | `at-bim:proj-get/set`、`at-bim:level-add` / `ai-level-list` | 标高体系、单位（内部 mm） | ✅ |
| M0-6 | 错误处理 | `at-bim:guard` | 统一捕获 + `princ` 提示，不弹模态框 | ✅ v0.3.0 |

### M1 构件建模（P0/P1，≈88h）

| # | 构件 | AI 入口（无交互） | 参数 | 实现要点 | 工时 | 状态 |
|---|---|---|---|---|---|---|
| M1-1 | 墙 | `at-bim:ai-wall pts th h z opts` | 中心线点表、厚、高、底标高 | 中心线两侧偏移 → 相邻段求交斜接 → 单轮廓一次拉伸（优于逐段并集） | 20 | ✅ v0.0.3 |
| M1-2 | 柱 | `at-bim:ai-column pt shape w d h z opts` | 位置、形状、尺寸、高 | 矩形/圆（24 边形）/异形轮廓 → region+extrude | 8 | ✅ v0.1.0 |
| M1-3 | 梁 | `at-bim:ai-beam p1 p2 b h z opts` | 两端点、截面、底标高 | 沿走向取矩形轮廓拉伸（斜梁/弧梁 P2） | 12 | ✅ 水平梁 |
| M1-4 | 板 | `at-bim:ai-slab pts th z opts` | 闭合边界、厚 | region+extrude；`("TOP" . 标高)` 指定板顶 | 8 | ✅ v0.1.0 |
| M1-5 | 门窗 | `at-bim:ai-opening wall pt w h sill kind` | 墙、洞口中心、宽、高、窗台高 | 洞口体 = 墙厚+2×公差，`vla-Boolean` 差集扣减；参数回写墙 LData | 10 | ✅ v0.0.4 |
| M1-6 | 门窗实体 | 由洞口导出 | 洞口参数 | CAD 侧只留洞口；IFC 侧生成 `IfcDoor`/`IfcWindow` + `IfcRelFillsElement` | 6 | ✅ IFC 侧 |
| M1-7 | 楼梯 | `at-bim:ai-stair p1 p2 width steps rise z opts` | 梯段、踏步数/高/宽 | 踏步实体逐级并集；IFC 用真实踏步侧面轮廓沿宽拉伸 | 16 | ✅ 直跑 |
| M1-8 | 布尔策略 | `at-bim:bool op a b` | 并/交/差 | 封装枚举探测结果；失败回退为不合并 + 提示 | 8 | ✅ M0 |

> M1-1 实测（ZWCAD 24.1s）：直线墙 6000×200×3000 → 3.6 m³；
> L 形墙（6000 + 4000）斜接后 6.0 m³（= 解析值 2.0 m² × 3）；
> 闭合环（6000×4000 房间，200 厚）→ 12.0 m³（= 周长×厚×高）。
> 对齐 CENTER/LEFT/RIGHT 的轮廓坐标逐点核对通过。
>
> M1-5 实测：同一面墙开门洞 1000×2100 → 3.18 m³（减去 0.42 = 宽×厚×高），
> 再开窗洞 1500×1500（窗台 900）→ 2.73 m³；45° 斜墙开门洞同样精确减去 0.42 m³；
> 超出墙段/墙高的洞口被拒绝且体积不变。

### M2 二维 ↔ 三维（P1，≈52h）

| # | 功能 | 入口 | 说明 | 工时 | 状态 |
|---|---|---|---|---|---|
| M2-1 | 识别二维墙 → 3D | `at-bim:ai-wall-from-lines` | 成对平行线 → 中心线 + 厚度（取公共重叠段） | 10 | ✅ 直线对 |
| M2-2 | 识别柱/梁/轴线 | `at-bim:ai-recognize-columns/beams/grids` | 移植 tg306 的平行线对/文字就近/尺寸解析；**共线梁段已合并**（0–3000+3000–6000 → 一根 6000） | 8 | ✅ |
| M2-3 | 识别门窗块 | `at-bim:ai-recognize-openings` | 块包围盒取宽高 → 最近墙开洞（门 2100、窗 1500/窗台 900） | 4 | ✅ |
| M2-4 | 三维 → 平面 | `at-bim:ai-plan` | **按参数重绘**（不依赖 ACIS），可控且跨 CAD 一致 | 12 | ✅ |
| M2-5 | 三维 → 立面/剖面 | `at-bim:ai-elevation` / `ai-section` | 按参数投影（无 ACIS 消隐）：立面取包围范围、剖面求轮廓与剖切线交点 | 10 | ✅ 示意 |
| M2-6 | 楼层操作 | `at-bim:level-add` / `ai-level-list` / `ai-level-copy` | 楼层增改、查看与标准层复制（抬高 `dz`、重新编号） | 4 | ✅ 含复制 |
| M2-7 | 失同步检查 | `at-bim:ai-sync` | 检查非实体/无参数/无轮廓/体积异常 | 4 | ✅ |

### M3 属性 / 统计 / 交付（P1，≈60h）

| # | 功能 | 入口 | 说明 | 工时 | 状态 |
|---|---|---|---|---|---|
| M3-1 | PSet 模板 | `at-bim:type-def` / `type-get` | 类型模板存项目 TYPES，新建构件自动继承；导出进 `Pset_AtBim` | 8 | ✅ |
| M3-2 | PSet 编辑器 | `at-bim:pset-edit-ui` / `ai-pset-batch` | 交互式批量编辑（选构件→属性名/值）；DCL 表格留待增强 | 6 | ✅ 基础 |
| M3-3 | 明细表 | `at-bim:ai-schedule` / `ai-schedule-csv` | 按类型汇总数量/体积/面积 + 洞口数，出 CSV | 10 | ✅ |
| M3-4 | JSON 导出/导入 | `at-bim:ai-export-json` / `ai-import-json` | 纯 ASCII JSON（`\uXXXX`）；自带解析器支持导入，往返实测一致 | 8 | ✅ |
| M3-5 | IFC 核心移植 + 泛化 | `at-bim/ifc-write.lsp` + `ifc-core.lsp` | 单位/上下文/OwnerHistory/项目-场地-建筑-多楼层/placement/任意轮廓/构件/洞口/材料/PSet/关系 | 14 | ✅ |
| M3-6 | IFC 构件映射 + PSet | `at-bim:ai-export-ifc` | 遍历图中构件（LData）→ IFC；墙环用 `IfcArbitraryProfileDefWithVoids`，楼梯用真实踏步轮廓，门窗生成 Fill；按类型写 `IfcStyledItem` 颜色；工程量写标准 `IfcElementQuantity`；门窗写 `IfcDoorType`/`IfcWindowType`；墙写 `IfcMaterialLayerSet` | 8 | ✅ |
| M3-7 | IFC 回读校验 | `at-bim:ifc-validate` / `ifc-refs` | 内置头/尾/实体数/纯 ASCII + 引用完整性；外部 IfcOpenShell 已用于验收 | 6 | ✅ 内置 |

### M4 视图 / 校验 / 协同（P1–P2，≈48h）

| # | 功能 | 说明 | 工时 | 状态 |
|---|---|---|---|---|
| M4-1 | 三维视图与楼层显隐 | `at-bim:ai-level-visibility`（改 60 组码） | 6 | ✅ 显隐 |
| M4-2 | 剖切盒 | `at-bim:ai-clip-box`：可见性裁剪 + 范围线框（ZWCAD 无 SECTIONPLANE） | 4 | ✅ 可见性 |
| M4-3 | 碰撞检查 | `at-bim:ai-clash`：包围盒 + 扫描线，同层粗检；ACIS 精检待补 | 6 | ✅ 粗检 |
| M4-4 | 结构联动 | `at-bim:ai-rebar`：梁/柱纵筋圆柱 + 箍筋线框，参数存 `REBAR` | 10 | ✅ 钢筋 |
| M4-5 | 室内/设备联动 | `at-bim:ai-pipe`（IfcPipeSegment）/ `ai-equipment` / `ai-sensor`（IfcSensor）；AssetID + 孪生清单 `ai-export-twin` | 12 | ✅ 管线/设备/传感器/孪生清单 |
| M4-6 | MCP 工具 + agent 改造 | 9 个 `bim_*` 工具（summary/schedule/export/import/levels/recognize/pset）；agent 可直接调用 | 6 | ✅ 工具 |
| M4-7 | 材质 / 日照 | `at-bim:ai-material` → `IfcMaterial`；日照待 `lib/src/sun` 实现 | 4 | ✅ 材质 / 日照 ⬜ |

### M5 打磨发布（≈32h）

多 CAD 适配矩阵实测、性能优化、文档与示例图、发布到 atlisp.cn。

- ✅ 错误处理统一（`at-bim:guard`）
- ✅ 标准层复制（`at-bim:ai-level-copy` / `level-copy-ui`）
- ✅ 性能基线脚本（§7.4 回填）
- ✅ README 5 分钟上手 / 版本对齐 `pkg.lsp`（0.8.0）
- ✅ 发布前本地预检脚本 `scripts/release_preflight.py`（`:FILES`/版本/lint/registry/
  工作队列/合规/审计/release_manifest/atlispcc dry-run，2026-12-27 实测 10/10 通过）
- 🔄 先行版上传（files 池；stable 等非 ZWCAD 矩阵；本环境无发布凭证且禁止联网发布）
- 🔄 AutoCAD 2024 / GStarCAD 2025 / BricsCAD V24 实测（已落地一键自测入口
  `at-bim:ai-compat`，待三平台真机执行并回填 §7.1；当前环境仅连接 ZWCAD 24.1s）

### M6 天正 DXF 分析与导入（P1，≈16h）

针对真实施工图 `arch.dxf`（广诚商务广场商业综合楼，7 层）立项。详细分析见
[ARCH-DXF-ANALYSIS.md](ARCH-DXF-ANALYSIS.md)，IFC 专项见 [IFC-PLAN.md](IFC-PLAN.md)。

| # | 功能 | 入口 | 状态 |
|---|---|---|---|
| M6-1 | DXF 扫描（只读 ENTITIES，读到 ENDSEC 即停） | `at-bim:dxf-scan` | ✅ |
| M6-2 | TCH_WALL/COLUMN/OPENING/SPACE/ELEVATION 解析 | `at-bim:dxf-*` | ✅ |
| M6-3 | 自动楼层：Y 带 + 标高链 | `at-bim:dxf-levels` | ✅ |
| M6-4 | 测量原点平移 + IFC Site placement | 项目 `ORIGIN` / `*at-bim:ifc-origin*` | ✅ |
| M6-5 | 导入墙/柱/洞口/房间 | `at-bim:ai-import-dxf` | ✅ |
| M6-6 | 房间空间 `IfcSpace` | `at-bim:ai-space` | ✅ |
| M6-7 | 洞口 PSet（编号/宽高/防火） | `at-bim:ai-opening-ex` | ✅ |
| M6-8 | 竖向墙恢复（T3 双线识别 / 洞口推断） | `at-bim:ai-import-dxf-t3` | ✅ T3 双线；`arch_t3.dxf` 补 1,269 面南北墙，合并 2,420 面墙 |

`arch.dxf` 实测：7 层（B1 -3.9 → RF 18.3），1,151 段水平墙、370 柱、
758 洞（480 可挂水平墙）、344 房间；测量原点约 `(5138533, -612032)`。
TCH 主体 1,865 个构件 + T3 补 1,269 面南北墙 → 最终 **2,420 面墙**，
IFC **117,489 实体 / 6.4 MB**，IfcOpenShell schema + EXPRESS 双 **0 error**、
0 悬空；查看器尺寸 95.17 × 26.10 × 47.61 m。
**已知缺口**：该 DXF 的 `TCH_WALL` 只导出水平墙段，923 个零长度节点，
竖向墙缺失；278 个洞口暂无法挂墙。导入报告显式给出 `nodes` / `matched` /
`skipped-walls`，不静默造假。

### M7 楼地面与楼层对齐（P1，≈6h）

| # | 功能 | 入口 | 状态 |
|---|---|---|---|
| M7-1 | `FLOOR` 构件类（IFC `IfcSlab` + `.FLOOR.`） | `at-bim:ai-floor-pts` | ✅ |
| M7-2 | 按本层墙/柱/房间包围盒自动生成 | `at-bim:ai-floor` | ✅ |
| M7-3 | 按房间轮廓逐间生成 + 房间属性 | `at-bim:ai-floor-rooms` | ✅ |
| M7-4 | 楼层对齐点读写 | `level-align-get` / `level-align-set` | ✅ |
| M7-5 | 自动对齐点（结构栅格 / 柱 / 墙 / 房间 / 全部） | `ai-level-align-auto` | ✅ 默认 GRID |
| M7-6 | 按对齐点平移现有模型（同步 LData/洞口） | `ai-level-align-apply` | ✅ |
| M7-7 | DXF/T3 导入支持 `ALIGNS` / `ALIGN-MODE` | `ai-import-dxf` / `at-bim:ai-import-dxf-t3` | ✅ 默认 AUTO（栅格） |
| M7-8 | 结构栅格投票对齐 + 一键修复 | `ai-level-align-grid` / `ai-level-align-fix` | ✅ 2026-12-14 |

设计取舍：

- 楼地面默认 **顶 = 楼层标高**，向下取厚度；`SLAB` 是结构板，`FLOOR` 是建筑楼地面，
  两者在 IFC 都写 `IfcSlab`，但颜色/PSet/统计独立。
- 对齐点 `ALIGN` 是模型局部坐标；新导入时每层已按栅格对齐，初始为 `(0 0)`。
- **2026-12-14 修正（上下层错位）**：旧默认「每层减本层 Y 带下限」假设各层图纸在
  带内的相对位置一致；`arch.dxf` 实测带下限与真实结构栅格相差 3.4～11.5 m
  （B1 层最多差 11.5 m）。改为 `ALIGN-MODE=AUTO`：柱心（权重 3）、墙/梁轴线（2，按长度放大）、
  门窗洞口（1）做一维偏移投票（100 mm 分箱，±60 mm 吻合），参考层取柱最多的一层，
  票数×吻合率综合评分选出偏移；某轴吻合率 <25% 时该轴退回旧带下限。3 层实测
  求解 1.3 s，偏移与柱心/洞口独立投票一致（误差 <20 mm）。
  - 历史模型/手工挪动可用 `at-bim:ai-level-align-fix nil`（栅格对齐并平移）；
  - 给 NONE 导入的旧模型补 T3 时显式传 `ALIGN-MODE=NONE`，或补完再跑 fix；
  - 自动模式仍是辅助，地下室/屋面外轮廓差异大时建议目视核对或人工拾取对齐点。

### M8 当前 DWG → IFC（P1，≈4h）

| # | 功能 | 入口 | 状态 |
|---|---|---|---|
| M8-1 | 当前 DWG 导出临时 DXF | `at-bim:dxf-export-current` | ✅ `DXFOUT`，保存/恢复 FILEDIA 等 |
| M8-1b | 外部 DWG 转 DXF | `at-bim:dxf-export-dwg` / `at-bim:find-accoreconsole` | ✅ `AccoreConsole` + WScript 同步等待 |
| M8-2 | 自动识别 TCH / T3 | `at-bim:ai-dwg-to-ifc` | ✅ `AUTO`/`TCH`/`T3`/`BOTH` |
| M8-3 | TCH + T3 竖向墙合并 | `MODE=BOTH` | ✅ TCH 主体 + T3 `MODE=VERTICAL` |
| M8-4 | 导入后逐层楼地面 | `FLOORS` / `FLOOR-MODE` | ✅ `AUTO`/`ROOMS` |
| M8-5 | 已有 BIM 模型直接导出 | `mode=existing` | ✅ 不重复导入 |
| M8-6 | 菜单与交互 | `dwg-to-ifc-ui` / `export-ifc-ui` / `dwg-file-to-ifc-ui` | ✅ |
| M8-7 | T3 通用柱 | `COLUMN/柱/KZ` 图层闭合多段线/圆 → `3D 柱` | ✅ 默认开启，`COLUMNS=nil` 关闭 |
| M8-8 | T3 门窗块开洞 | `DOOR/WINDOW/门/窗` 图层块 → 最近墙洞口 | ✅ 块名解析宽高，`OPENINGS=nil` 关闭 |
| M8-9 | 导入默认材质 | `MATERIAL=C30`（墙/柱/楼地面） | ✅ `MATERIAL=nil` 关闭 |
| M8-10 | 墙线缺口推断洞口 | `INFER-OPENINGS=T` | ✅ 共线墙缺口≤3000mm 合并并切洞 |
| M8-11 | 弧墙近似 | `ARC` / LWPOLYLINE bulge → 折线墙 | ✅ 约 10° 采样，双线弧墙识成多段墙 |
| M8-12 | 多层墙体材料 | `ai-set-wall-layers` | ✅ `IfcMaterialLayerSet` 多层（C30+XPS） |
| M8-13 | 批量 DXF/DWG → IFC | `ai-batch-to-ifc` | ✅ 每文件清空 BIM，保留源图元 |
| M8-14 | 目录批量 | `ai-batch-dir-to-ifc` / UI | ✅ 扫描目录内 DXF/DWG |
| M8-15 | 图层材质映射 | `material-by-layer` | ✅ STEEL/WOOD/GLASS/BRICK→材质，默认 C30 |
| M8-16 | 房间边界 → IfcSpace | `ROOM/房间` 图层闭合多段线 | ✅ 真实多边形 `ai-space-pts` |
| M8-17 | 墙体材料层 UI | `wall-layers-ui` | ✅ `C30:200,XPS:50` 解析并写入 |

边界：外部 DWG 通过 AutoCAD `AccoreConsole.exe` 同步导出 DXF（Windows/AutoCAD）；
普通 T3/普通 WALL 图层图纸可直接用。天正 `TCH_*` 是自定义对象，外部 DWG 建议先在
天正里打开再转，AccoreConsole 不保证保留 TCH 自定义对象。没有 `TCH_WALL` 也没有
WALL 图层双线时明确返回 FAIL，不静默生成空模型。

### M9 2026-12-11 跨项目交付与查看器契约（P0/P1）

与 `3d-viewer`（模型镜）同步推进，生成端负责"语义完整"，查看器负责"读得懂、交付得出"。

| # | 功能 | 入口/文件 | 状态 |
|---|---|---|---|
| M9-1 | IFC 工程量标准 `IfcElementQuantity` | `ifc-qto` / `ifc-relqto` | ✅ Qto Length/Area/Volume/Weight |
| M9-2 | 门窗类型 `IfcDoorType/IfcWindowType` | `ifc-door-window-type` | ✅ 按 TypeMark 生成并关联 |
| M9-3 | 墙体材料层 `IfcMaterialLayerSet` | `ifc-material-layerset-custom` | ✅ 单层/多层（C30+XPS） |
| M9-4 | T3 弧墙、ROOM 房间、批量转换 | `ARC` / bulge、`ROOMS`、`ai-batch-*` | ✅ 已实测 |
| M9-5 | 查看器读取 Qto/材质层/类型 | `3d-viewer/js/ifc.js` | ✅ 材质层解析、Qto 单位区分、类型元数据 |
| M9-6 | 查看器构件详情/CSV 显示材料层与类型 | `3d-viewer/js/app.js` | ✅ 详情/BOM/COBie 材质列，检查规则已加 |

验收：at-bim 导出的 `Qto_AtBimBaseQuantities`、`IfcMaterialLayerSetUsage`、
`IfcDoorType/IfcWindowType` 在模型镜中可见；`make ci` 与 at-bim lint 全绿。

### M10 多专业 MEP 与完整 BIM（2026-12-11，P0）

来自 `.51` 主机广诚项目 5 个已打开 DWG 的实际分析，
详见 [ANALYSIS-51-2026-12-11.md](ANALYSIS-51-2026-12-11.md)。

| # | 功能 | 入口 | 状态 |
|---|---|---|---|
| M10-1 | MEP 图层分类 | `mep-layer-kind` | ✅ PIPE/DUCT/CABLE/TRAY/EQUIPMENT/LIGHT |
| M10-2 | MEP 路径导入 | `ai-import-dxf-mep` / `ai-flow` | ✅ 圆管近似；已用合成 DXF 实测 |
| M10-3 | MEP 设备占位 | `ai-mep-box` | ✅ 设备/灯具包围盒 |
| M10-4 | IFC 类型 | `IfcDuctSegment` / `IfcCableSegment` / `IfcCableCarrierSegment` / `IfcLightFixture` | ✅ |
| M10-5 | 平面裁切/逐专业平移 | `scripts/build_multidiscipline_ifc.py` | ✅ 标题/楼层行裁切 + 等比对齐 |
| M10-6 | 建筑+结构+水暖电合并 IFC | `scripts/build_multidiscipline_ifc.py --detail` | ✅ `models/arch-mep.ifc`（27,208 MEP + 636 梁） |
| M10-7 | 多专业 PSet（系统/专业/管线规格） | PSET/`SourceLayer` | 🔄 基础 |
| M10-8 | 完整模型验收 | IfcOpenShell + 模型镜 | ✅ schema/EXPRESS 0 error；模型镜可解析 |
| M10-9 | 按专业拆分 IFC | `--split-dir` | ✅ architecture/plumbing/hvac/electrical |
| M10-10 | 楼层按 1-建筑.dwg 柱网对齐 | `align_architecture_storeys.py` | ✅ 柱网残差 ~3 mm |
| M10-11 | 按每层平面「IFC对齐点」块对齐 | `align_ifc_points.py` | ✅ 7 层点重合，残差 0 m |
| M10-12 | 暖通 23 张平面按各自对齐点更新 | `build_multidiscipline_ifc.py --hvac-points` | ✅ 点映射到建筑 1-A |
| M10-13 | 电气 26 张楼层平面按各自对齐点更新 | `build_multidiscipline_ifc.py --elec-points` | ✅ 点映射到建筑 1-A；补入 RF 配电 |
| M10-14 | 结构 6 张顶梁配筋图按各自对齐点更新 | `build_multidiscipline_ifc.py --struct-points` | ✅ 636 根梁，去除重复/错缩放 |
| M10-15 | 给排水 12 张平面按各自对齐点更新 | `build_multidiscipline_ifc.py --plumb-points` | ✅ 两列楼层平面按点映射；L2 left 插值点 |
| M10-19 | 3-给排水.dwg 喷淋系统补充 | `sprinkler-plans.json` + `add_sprinkler_ifc.py` | ✅ 1,514 喷头 + 2,394 管段，红色样式 |
| M10-20 | 1 层及以上东南角 45° 斜墙修正 | `scripts/fix_se_corner_wall.py` | ✅ L1-L5 斜墙替换，B1 保持直角 |
| M10-16 | 详细 MEP 几何/Pset/材质/类型/工程量 | `add_mep_cell_detail` | ✅ 真实管径、矩形风管/桥架、卫生洁具/阀/风口、Qto |
| M10-17 | 按专业拆分更多 IFC | `write_split_files` | ✅ 建筑/结构/给排水/消防/暖通/通风/电气/监控 |
| M10-18 | 消防管道红色样式 | `scripts/paint_fire_pipes.py` | ✅ IfcSurfaceStyle 红色 + IfcStyledItem，172 根 |

楼层对齐：不再逐层使用 MEP 内容 bbox；HVAC/电气按建筑公共基准框 1:1 定位，
给排水按公共框缩放，避免楼层之间因 bbox 差异漂移。

最终采用 `1-建筑.dwg` 每层平面里的「对齐点」块（圆 + 文字 `IFC对齐点`）：
B1/L1-L5/RF 各一个，按层名写入 `arch-align-points.json`。脚本用柱网匹配
把源图点换算到当前 IFC 世界坐标，再平移楼层 placement。相对 L1 的修正量：

- B1：dx `+0.050 m`、dy `-4.961 m`；主轴 1-A 与 L1 重合，南侧保留外凸；
- L1/L2：0；
- L3/L4/L5：dy `+0.050 m`；
- RF：dy `+6.525 m`。

7 层对齐点重合，柱网匹配残差 0.000 m。旧的柱网/包围盒对齐作为没有
「对齐点」块时的兜底。

暖通另有 23 张平面（B1 通风/采暖、L1-L5 四系统、RF 空调），
`hvac-align-points.json` 保存每张平面的 1-A 点；`--hvac-points` + `--align-world`
把每张平面各自的对齐点映射到建筑同一个 1-A 世界点，HVAC 不再按 bbox 中心缩放。

电气 28 个对齐点：B1-L5 四系统（自动报警/弱电/照明/动力）24 个，RF 自动报警、
RF 配电 2 个，另有基础接地/屋面避雷 2 个特殊平面。`elec-align-points.json`
保存源图点；`--elec-points` 将 26 张楼层平面（含补入的 RF 设备层配电）
映射到建筑同一个 1-A 世界点，1:1 平移。基础接地/屋面避雷不属于楼层平面，
未写入楼层 IFC。

结构 19 个对齐点：顶板 6、顶梁 6、柱 6、基础 1；`struct-align-points.json`
按层/类型保存。结构只补 BEAM，取 6 张顶梁配筋图（B1-L5）的 `beam` 点，
按「顶梁配筋图」窗口裁切，修正旧版混入板配筋图及 bbox 缩放问题。

给排水 12 个对齐点：left 列 B1/L1/L3/L4/L5/RF 6 个（L2 缺点，按邻层插值），
right 列 B1-L5 6 个；`plumb-align-points.json` 按层/列保存，逐张平面临近
裁切并以 1:1 平移，替换旧 B1/TYP 双带及系统示意图。

拆分输出：`architecture.ifc`（纯建筑）、`structure.ifc`（仅梁）、`plumbing.ifc`（生活给排水）、
`fire-protection.ifc`（消防水/喷淋/火灾报警）、`hvac.ifc`（空调/采暖/地热）、
`ventilation.ifc`（通风/排烟）、`electrical.ifc`（强电/照明/动力）、
`monitoring.ifc`（监控/弱电/安防/通讯）。每个 MEP 实体只归入一个拆分专业，
合模型 `arch-mep.ifc` 保留全部；当前合模型 27,208 MEP + 636 梁，约 98 MB。
喷淋系统从当前 `3-给排水.dwg` 的 TCH 对象补充：1,514 个喷头 + 2,394 段喷淋管，
写入 `fire-protection.ifc` 与 `arch-mep.ifc`，均为红色。

已生成：`3d-viewer/models/arch-mep.ifc`（约 98 MB，27,208 个 MEP + 636 根结构梁）：
建筑 2420 墙 / 370 柱 / 344 板 / 344 房间；
MEP 含 PIPE/DUCT/CABLE/TRAY/EQUIPMENT，覆盖 B1-L1-L2-L3-L4-L5-RF。

已知限制：
- MEP 逐根生成，BOM 可定位到单根管线/单个设备；
- 风管/桥架为圆管近似（IfcSweptDiskSolid），水管/电缆为圆管；
- 给排水标准层平面复用至 L1-L5/RF（原图无逐层给排水标题）；
- 图纸含系统图、详图、图签，不能直接用全局 bbox，需按平面标题裁切；
- 各专业原点不同，必须每张平面平移（必要时缩放）。

## 5. 关键技术方案

### 5.1 墙体：单轮廓一次拉伸

1. 中心线点表 → 逐段法向偏移 `±th/2` → 相邻段在转角处求交（斜接）
2. 首尾封口 → 闭合 LWPOLYLINE → `_.region` → `vla-AddExtrudedSolid`
3. 门窗洞口：为每个洞口建"贯穿体"（墙厚 + 2×10mm 公差），`vla-Boolean` 差集
4. 交接优先级：主墙（厚/高更大）优先保留，次墙在交接处截断（P1 可配置为"全部保留"）
5. 曲线墙：按弧长分段（每段 ≤ 500mm）近似，或验证 `vla-AddExtrudedSolidAlongPath` 的正确姿态后用扫掠
6. **闭合环（房间外墙）不能用"内环 + 外环反转拼接"**：那样接缝处的最后一段墙会整体缺失
   （实测 6000×4000 房间只得到 9.6 m³ 而不是 12.0 m³）。改用
   **外环实体 − 内环实体**（内环上下各外扩 1mm 保证布尔干净），结果与解析值一致

实现要点补充（M1-1 已落地）：

- 斜接公式 `Q = P + d·(n1+n2)/(1+n1·n2)`；`1+n1·n2 → 0` 时（180° 折返）退化为单法向
- 尖角斜接长度上限 `5·|d|`，避免长刺；超过则截断
- 对齐：`CENTER` 两侧各 `th/2`；`LEFT` 中心线是左面（向右偏移 `th`）；`RIGHT` 反之
- `DELOBJ` 置 0 后自己删轮廓与面域，避免 CAD 版本差异删错对象
- 轮廓自交时 `_.region` 失败，检查 `entlast` 是否为 `REGION` 再继续，失败返回 nil 不抛错

### 5.2 洞口扣减顺序

- 洞口按"墙段投影 + 法向贯穿"定位：中心点投影到最近墙段，得到段内距，
  再沿段方向 ±w/2、沿法向 ±(th/2+10mm) 生成矩形轮廓
- 洞口体上下不扩、只沿墙厚两侧各扩 10mm，保证差集干净又不削到相邻构件
- 洞口参数（ID/KIND/PT/W/H/SILL）写回墙 LData 的 `OPENINGS`；
  实体上是真扣洞，IFC 导出时据此重建 `IfcOpeningElement`，不依赖临时实体
- 越界（超出墙段长度或墙高）直接拒绝，不做静默截断——截断会让明细表与实际不符
- 先单个洞口逐个差集（简单可靠）；同墙洞口很多时再改为"并集后一次差集"（P2）

实测坑（已修）：段内投影公式里 `pt.y - a.y` 误写成 `pt.y - a.x`，
对水平墙（a.y=0）恰好正确，到闭合墙的竖段才暴露——**任何投影/距离公式都要用
非零坐标的段做回归**。

### 5.3 梁柱节点

- 结构习惯"梁算到柱边"：梁端按柱截面内缩（配置项 `@bim:beam-to-column`）
- 建筑习惯"梁通长"：不内缩，靠布尔合并成整体
- 两者都保留为配置，不强制

### 5.4 楼梯

- 单跑/双跑：踏步 = 一系列 box；梯板 = 沿梯段方向的倾斜板（挤出后旋转）
- 参数：踏步数、踏步高、踏步宽、梯段宽、梯板厚、平台宽
- 三跑/旋转楼梯放 P2（旋转楼梯可用 `vla-AddRevolvedSolid`）

### 5.5 性能策略

| 场景 | 策略 |
|---|---|
| 大量构件 | 按楼层/类型分批生成，`UNDO Begin/End` 包住每批 |
| 布尔合并 | 默认"同墙洞口一次扣减"，墙体之间**不**自动并集（可配置） |
| 明细表 | 只读 LData，不遍历 ACIS 几何 |
| 导出 | 分块写文件，避免超长字符串拼接 |
| 图形刷新 | 生成期间 `(setvar "REGENMODE" 0)`，结束恢复 |

### 5.6 IFC 导出（复用 tg306 + 泛化）

**主路径：LISP 直写 IFC（移植 `tg306-ifc.lsp`）。** 早期方案曾考虑"LISP 出 JSON →
Node 写 IFC"，在看到 tg306 已有 1210 行可用导出器后改掉：

- 已有实现能跑通项目结构、坐标系、矩形拉伸、材料关联、空间包含、基础校验，
  重写一遍是浪费，还要再解决同一批几何/单位/转义问题
- 纯 LISP 方案在 CAD 内一键导出，不依赖 Node/MCP 在线；离线场景也能用
- 参照物：tg306 导出的文件可被 IFC 查看器打开（作者已在 22TG306 项目上验证过）

保留 JSON 导出作为**中间格式**：给 Node/MCP/Web 复用，也方便写回归测试
（JSON 断言比解析 STEP 容易）。

IFC 子集（IFC4 Coordination View）：

| 层 | 实体 | 来源 |
|---|---|---|
| 空间结构 | `IfcProject` → `IfcSite` → `IfcBuilding` → `IfcBuildingStorey`（**多层**） | 移植 + 扩多楼层 |
| 构件 | `IfcWall`/`IfcWallStandardCase`、`IfcColumn`、`IfcBeam`、`IfcSlab`、`IfcDoor`、`IfcWindow`、`IfcStair` | 移植梁/柱/板，新增墙/门窗/楼梯 |
| 几何 | `IfcExtrudedAreaSolid` + `IfcRectangleProfileDef`（已有）/ `IfcArbitraryClosedProfileDef` + `IfcPolyline`（新增） | 移植 + 扩任意轮廓 |
| 洞口 | `IfcOpeningElement` + `IfcRelVoidsElement` | 新增 |
| 属性 | `IfcPropertySet` + `IfcRelDefinesByProperties` | 新增（tg306 无） |
| 基础 | 单位（m / m² / m³）、`IfcGeometricRepresentationContext`、`IfcOwnerHistory` | 移植 |

必须处理的四个细节：

1. **编码（实测确认）**：本机 `DWGCODEPAGE = ANSI_936`，`(open ... "w")` + `princ`
   把 `"中A"` 写成 3 字节（GBK）→ 直接进 IFC 非法。统一转
   `\X2\XXXX...\X0\`（UTF-16BE 十六进制），**整个文件只写 ASCII**。
   tg306 当前没做这一步，是移植时要修的第一件事
2. **单位**：内部 mm，导出转 m（`tg306:ifc-length` 已实现），角度弧度
3. **GUID**：tg306 用 LCG 每次导出重新生成 → 同一构件两次导出 GUID 不同，
   Revit 里会被当成新构件。at-bim 改为**由构件 ID 确定性生成 + 回写 LData**
4. **任意轮廓**：tg306 只有 `IfcRectangleProfileDef`；墙是双线偏移出的多边形、
   异形柱是闭合多段线，必须补 `IfcArbitraryClosedProfileDef` + `IfcPolyline`

M6 增补（2026-12-07）：

- **IfcSpace**：`SPACE` 构件写 `IFCSPACE(guid,owner,name,$,$,plc,shape,$,.ELEMENT.,.INTERNAL.,$)`，
  PSet 带 `RoomName/RoomArea/RoomHeight`；面积由 DXF `TCH_SPACE` 的 41 组（m²）给出；
- **测量原点**：项目 `ORIGIN=(x y)` mm 在 `IfcSite` 的 placement 上恢复，
  构件几何用局部坐标，避免 IFC 里出现 5,000,000+ 的绝对坐标；
- **门窗属性**：洞口 `PSET` 同时挂到 `IfcOpeningElement` 和 `IfcDoor/IfcWindow`，
  含 `TypeMark`（M1123/C2424）、`Width`、`Height`、`FireRating`。

验收：`ifcopenshell.validate` 0 error；`ifcopenshell.geom` 能读出每个构件；
BlenderBIM / Navisworks 能打开并看到楼层与属性；同一模型二次导出 GUID 不变。

**2026-11-13 实测结果 A**（`at-bim:ai-ifc-demo`，硬编码两层小楼 344 个实体）：

| 检查 | 结果 |
|---|---|
| IfcOpenShell schema 校验 | **0 error** |
| IfcOpenShell EXPRESS 规则校验 | **0 error** |
| 引用完整性（每个 #id 有定义） | 344 定义 / 0 悬空 |
| 文件纯 ASCII | OK（中文已转 `\X2\`，读回为「一层 / 二层」） |
| 几何回读 | 16 个形体：墙 3.6 / 3.18（扣门洞后）/ 2.52 m³，板 2.88，柱 0.48，梁 1.08，门 0.63 |
| 洞口关系 | 墙 S 体积 3.6 → 3.18 m³，`IfcRelVoidsElement` 生效 |
| 楼层与归属 | `一层 0.0 / 二层 3.6`，构件 `ContainedInStructure` 正确 |
| PSet | `Pset_AtBim`：`IsExternal=True`、`FireRating='2h'` |

**与 3d-viewer 联动**：`../3d-viewer/` 已加 IFC 支持（web-ifc WASM），并按 IFC 类型上色；
at-bim 写出的是 `IfcStyledItem`（线性 RGB），两边调色板一致。

| 类型 | sRGB | IFC 线性 |
|---|---|---|
| 墙 | `#a7b6c9` | 0.386 / 0.468 / 0.584 |
| 柱 | `#e0a458` | 0.745 / 0.371 / 0.098 |
| 梁 | `#7fb069` | 0.212 / 0.434 / 0.141 |
| 板 | `#d6cfae` | 0.672 / 0.624 / 0.423 |
| 楼梯 | `#b58db6` | 0.462 / 0.266 / 0.468 |
| 门 / 窗 | `#9c6b3f` / `#6fb3d2` | … |
| 管线 / 设备 | `#4f9da6` / `#c9a227` | … |

> IFC 的 `IfcColourRgb` 是**线性**颜色空间，直接写 sRGB 值会偏亮；导出时把调色板
> sRGB → 线性，Revit / Navisworks / 3d-viewer 显示的才是设计色。

**实测结果 B**（`at-bim:ai-export-ifc`，真实绘制模型：2 层、8 个构件、1 个门洞）：

| 检查 | 结果 |
|---|---|
| IfcOpenShell schema + EXPRESS | **0 error** |
| 实体数 / 引用 | 270 实体、0 悬空、纯 ASCII |
| 楼层 | 一层 0.0 / 二层 3.6 m |
| 墙 | 11.58 m³（环墙扣门洞）/ 12.0 m³（环墙） |
| 板 / 柱 / 梁 | 2.88 × 2 / 0.48 × 2 / 1.08 m³ |
| 楼梯 | 2.97 m³（真实踏步轮廓，不是包围盒） |
| 洞 / 门 | 各 0.462 m³，`IfcRelVoidsElement` + `IfcRelFillsElement` 齐全 |

### 5.7 方言坑（本仓库必踩，写代码前对照 AGENTS.md）

- 没有 `let`/`let*`，用 `setq` + 形参表；局部表不能绑 `t`/`nil`/`type`
- `and`/`or` 只返回 `T`/`nil`，取值必须用 `if`/`cond`
- `entmakex` 的 dxf 列表不能有 `nil`：`(entmakex (vl-remove nil dxf))`
- `ssget` XData 过滤写 `(-3 ("ATBIM"))`，不是 `(1001 . "ATBIM")`（实测报错）
- **`ssget "C"/"W"` 选不到 entmake 创建的文字**（实测 ZWCAD 24.1s：窗口内其它实体能选到、
  文字选不到）。文字就近搜索改成 `ssget "X"` 全库取 TEXT/MTEXT + LISP 距离过滤，
  并建一次索引缓存，避免每个构件都扫全库
- `vlax-ldata-*` 的键名**不能含冒号**（`"A:B"` 静默失效），用 `-` 分隔
- `vlax-ldata-put` 不能直接传给 Document 对象（报"无对象 ID"），图形级用 `namedobjdict`
- 关键字 `:FOO` 在 AutoLISP 里是**普通符号**，不加引号会求值成 `nil`——枚举一律用字符串
- **没有 `setcdr` / `setcar`**（实测报 no function definition）——改 alist 用「重建 + vl-remove-if」
- **没有 `prog1`**（实测报 no function definition）——取值后前进索引要分两步写
- **不要把内置函数名当变量**（如 `eq`、`type`、`length`）：赋值后整个会话里该函数失效
  （实测 `(setq eq 实体)` 后所有 `(eq a b)` 报「函数错误: <图元名>」），只能重启 CAD 或临时重定义
- **`rtos` 受 `DIMZIN` 影响**：`DIMZIN≠0` 时 `(rtos 0.0 2 6)` 返回 `"0"`、`(rtos 1.0 2 6)`
  返回 `"1"`，写进 IFC 会被当成整数导致 schema 校验失败。实数格式化必须补小数点
  （`at-bim:ifc-num`），不能只依赖 `rtos` 的精度参数
- `command "_.UNDO" "Begin"/"End"`，不用 `startundo`（ZWCAD 没有）
- 判断库是否加载用 `(if (null ns:fn) (require 'ns:*))`，不用 `fboundp`
- `(last '(1 2 3))` 返回 3，取末元素用 `(car (reverse lst))`

## 6. 与其他包 / 子项目协同

| 对象 | 关系 | 动作 |
|---|---|---|
| `tg306`（私有） | **成果来源 / 上游** | 移植 IFC 构造器、柱梁轴线识别、BOM、碰撞骨架（见 §2.4）；业务部分留在 tg306；后续 tg306 可反向调用 at-bim 的 IFC 核心 |
| `at-arch` | 上游（2D 建筑） | 复用几何算法；提供 `at-bim:ai-from-arch` 识别入口 |
| `at-structure` | 平行（结构） | 共用梁柱参数；3D 钢筋 P2 |
| `at-3d` | 低层工具 | 先修 P0（`in-package :cl`、全局变量、`command-s`），再考虑把剖切并进 at-bim |
| `at-stat` | 下游（表格） | 明细表/工程量直接调用 |
| `at-layer` | 下游（显隐） | 楼层图层状态 |
| `at-pm` | 下游（出图） | 3D 视图布图 |
| `at-interior`/`at-hvac`/`at-elec` | 扩展 | 家具/管线三维化（P2/P3） |
| `library` | 扩展 | 3D 图块库（P2） |
| `mcp-server` | 新工具 | `bim_model_summary`、`bim_export_ifc`、`bim_set_element` |
| `agent/bim-exporter` | 改造 | 删 LLM 拼 IFC，改为调 `at-bim:ai-export-ifc`（确定性导出） |

## 7. 测试与验收

### 7.1 CAD 矩阵

| CAD | 状态 | 备注 |
|---|---|---|
| ZWCAD 24.1s（`192.168.1.53`，CAD1） | ✅ | 本计划主测试机；probe/建模/识别/IFC/JSON 全链路通过 |
| ZWCAD 24.1s（`192.168.1.55`，CAD） | ✅ | 2026-11-13 全链路复测：能力矩阵、布尔枚举、识别、IFC 校验结果与 .53 **逐项一致** |
| ZWCAD 22.0s（`.55` 恢复前的旧实例） | ⚠️ | 当时服务卡死（CAD 心跳缺失 24h），未完成测试；恢复后已换成 24.1s |
| AutoCAD 2024 | ⬜ | 待测；空图形执行 `(at-bim:ai-compat)` 后回填报告 |
| GStarCAD 2025 | ⬜ | 待测；空图形执行 `(at-bim:ai-compat)` 后回填报告 |
| BricsCAD V24 | ⬜ | 待测；空图形执行 `(at-bim:ai-compat)` 后回填报告 |

> 多 CAD 自测：在目标 CAD 空图形中执行 `(at-bim:ai-compat)`，返回单行报告
> `compat=1 platform=... cad=... pass=N fail=0 | probe=OK column=OK wall=OK opening=OK json-out=OK json-in=OK ifc=OK schedule=OK cleanup=OK`。
> 覆盖能力探测+布尔枚举、柱、墙、门洞差集、JSON 导出/导入、IFC 导出校验、明细表；
> 结束后自动恢复系统变量与项目 LData，并删除测试实体与临时文件。
> 2026-12-27 当前环境仅连接 ZWCAD 24.1s，三平台真机实测尚未执行。

**`.55` 复测结论（与 `.53` 对比）**

| 项 | .53 | .55 |
|---|---|---|
| VLA 方法可用性 | AddBox/AddRegion/AddExtruded/Boolean/Volume 有；Loft/Swept 无 | 完全相同 |
| 布尔枚举 | 0=并 / 1=交 / 2=差 | 完全相同 |
| 环墙体积（含门洞） | 11.58 / 12.0 m³ | 11.58 / 12.0 m³ |
| 楼梯（真实踏步） | 2.97 m³ | 2.97 m³ |
| 管线 / 设备 | 0.078 / 0.192 m³ | 0.078 / 0.192 m³ |
| IFC 校验 | 0 error（schema+EXPRESS） | 0 error，325 实体 |
| 双线/柱梁/门窗识别 | 4 柱 / 2 梁 / 1 洞 / 2 轴线 | 完全相同（梁号 `KL1(1) 300x600` 解析正确） |
| JSON 往返 | 7 构件、体积一致 | 完全相同 |

> 复测中发现并修正：明细表里 `PIPE` 只统计了最后一段圆柱、`EQUIPMENT` 体积为 0，
> 现在管线按 `πr²×总长`、设备按 `包围盒面积×高度` 计算（v0.2.1）。

### 7.2 脚本化回归（MCP `eval_lisp`）

每个 AI 入口一条 smoke test：建 → 查体积 → 扣洞 → 校验体积 → 删除。
不依赖人工点鼠标，可进 `agent/src/cad-run.js` 的回归集。

### 7.3 IFC 验收清单

1. `ifcopenshell.validate(file)` → 0 error
2. 构件数与 JSON 一致（按类型分别断言）
3. 每个构件有 `Name`、`GlobalId`、至少一个 PSet
4. 楼层归属正确（`IfcRelContainedInSpatialStructure`）
5. 洞口关系正确（`IfcRelVoidsElement` 数量 = 门窗数）
6. Revit / Navisworks / BlenderBIM 任选其一目测打开

对照基线：`tg306:ifc-validate` 给的"头/模式/实体数/尾"四项检查保留，另加
实体引用完整性（每个 `#id` 都要有定义）和"文件全 ASCII"检查。

### 7.4 性能基线

| 指标 | 目标 | 实测（2026-11-16，ZWCAD 24.1s / 192.168.1.55） |
|---|---|---|
| 单层 500 构件生成 | ≤ 30s | **19.6s**（矩形柱走 `vla-AddBox` 快路径） |
| 1000 构件明细表 | ≤ 5s | **0.84s** |
| 1000 构件 JSON 导出 | ≤ 3s | **2.70s**（200 KB） |
| 1000 构件 IFC 导出 | ≤ 10s | **5.88s**（1.14 MB，21033 实体，0 悬空） |

> IFC 校验原先按行 `member` 查引用，1000 构件要 **281s**；改为 ADODB 整文件读 +
> RegExp 匹配（ID 连续时退化为范围判断）后降到 **5.9s**。COM 不可用时仍保留按行回退。

### 7.5 验收标准

- 3 层办公楼样例：墙/柱/梁/板/门窗齐全，门窗洞口正确扣减
- 平面图可由模型重绘，与二维原图偏差 ≤ 1mm
- 门窗表数量与图纸块数量一致
- IFC 在 IfcOpenShell 与 Revit 中打开，楼层/构件/属性可见

## 8. 风险与对策

| # | 风险 | 影响 | 对策 |
|---|---|---|---|
| R1 | 不同 CAD 的 ACIS/VLA 差异 | 高 | 运行时 `at-bim:probe` + 降级路径（命令兜底）；CI 矩阵 |
| R2 | 布尔运算失败/退化（共面、零厚） | 高 | 洞口合并后一次扣减；失败回退拆段；公差 10mm |
| R3 | 中文写 IFC 乱码 | 高 | 全 ASCII + `\X2\` 转义；不依赖 CAD 写文件编码 |
| R4 | 用户手改实体 → 参数失同步 | 中 | 构件层锁定 + `at-bim:sync` 报告；不静默覆盖 |
| R5 | 大图纸性能 | 中 | 分批 + 延迟生成 + 可见性控制；布尔默认最小化 |
| R6 | 二维识别准确率（双线墙） | 中 | 半自动：识别后弹确认；优先按 `at-arch` 图层语义 |
| R7 | IFC 子集被误认为"完整 BIM" | 中 | 文档明确 non-goals；导出报告列出未支持项 |
| R8 | `at-3d` 的 `(in-package :cl)` 污染 | 中 | 先修 P0；`at-bim` 不 `require` `at-3d` |

## 9. 排期与工作量

| 阶段 | 范围 | 工时 | 累计 |
|---|---|---|---|
| **MVP** | M0 + M1 的墙/柱/梁/板/门窗（不含楼梯、门窗实体）+ 明细表 + JSON 导出 | ≈125h | 3–4 周 |
| **V1.0** | + 楼梯 + M2（2D→3D、平面重绘）+ M3 的 PSet 与 IFC | ≈245h | 6–8 周 |
| **V2.0** | + M4（视图/碰撞/协同）+ M5（适配/发布） | ≈320h | 9–10 周 |

按包拆分：

| 模块 | 工时 | 优先级 | 复用来源 |
|---|---|---|---|
| M0 基础设施 | 40 | P0 | — |
| M1 构件建模 | 88 | P0 | — |
| M2 二维↔三维 ✅ | 52 | P1 | tg306 识别内核（line-cache/去重/共线合并/识别高亮已落地） |
| M3 属性/统计/IFC ✅ | 60 | P1 | tg306 IFC4 导出器 / BOM（`schedule.lsp` 已落地） |
| M4 视图/校验/协同 | 48 | P1–P2 | tg306 碰撞骨架 |
| M5 打磨发布（本地预检 ✅；上传/矩阵 🔄） | 32 | P1 | — |
| **合计** | **320** | | |

> ✅ M5 本地打磨（2026-12-27）：新增 `scripts/release_preflight.py` 发布前预检
> （`:FILES`/README 版本/lint/registry/工作队列/合规/审计/release_manifest/atlispcc dry-run），
> README 版本同步到 0.8.0；`at-bim:ai-compat` 自测入口保留。先行版上传需 atlisp.cn 凭证/网络、
> AutoCAD/GStarCAD/BricsCAD 矩阵需真机，当前环境不可执行，M5 保持 🔄，不伪造矩阵。

> ✅ M2 二维↔三维（2026-12-27）：tg306 识别内核完整落地并补齐：
> `at-bim:line-cache`（按方向角分组缓存）、`at-bim:unique-lines`（端点去重）、
> `at-bim:beam-scan`（同角度组内配对 + 共线梁段合并，`ai-recognize-beams` 已接入）、
> `at-bim:recognize-highlight` / `-reset` 与交互菜单（绿=配对，红=未配对）；
> 同步修复 `ai-wall-from-lines` 对选择集入参的归一化与 `recog-stru.lsp` 过期注释。

> ✅ M3 BOM（2026-12-27）：新增 `schedule.lsp`（`:FILES` 登记），移植 `tg306:bom-estimate`
> 为通用 BOM 模板：`at-bim:bom-rows` 按楼层/类别/规格/截面/材质汇总数量与单量/总量
> （管线长度 m、空间面积 m²、钢材重量 kg、其余实体体积 m³，附材质与备选量），
> `at-bim:ai-bom` 输出 TSV，`at-bim:ai-bom-csv` / `at-bim:bom-export` 导出 CSV；
> IFC4 导出器（`ifc-write.lsp` + `ifc-core.lsp` + `at-bim:ai-export-ifc`）沿用既有 M3-5/6/7 实现。

> 相比不参考 tg306 的 332h：识别 −8h、IFC −14h、碰撞 −4h、BOM −2h，
> 但要新增"泛化"成本（任意轮廓、多楼层、编码修复、确定性 GUID）≈8h，净省 ≈20h。
> 真正的收益不是工时，而是**少走一遍已经踩过的坑**（IFC 实体顺序、坐标轴、单位、引用）。

## 10. 已拍板（2026-11-13，按推荐）

| # | 事项 | 决定 | 依据 |
|---|---|---|---|
| D1 | 包名 | **`at-bim`** | 语义与 3D 工具分离，符合"新建域用 `<包名>:`" |
| D2 | IFC 写出位置 | **LISP 直写（移植 `tg306-ifc`）+ JSON 中间格式，Node 只做校验**（原推荐是 "Node 为主"，因发现 tg306 已有可用导出器而改） | 1210 行已跑通的 IFC4 构造器；CAD 内一键导出、离线可用 |
| D3 | 首版范围 | **MVP 先跑通一条链**：墙→洞→明细表→JSON | 尽早暴露布尔/洞口/参数同步的真实问题 |
| D4 | 单位 | **内部 mm，IFC 导出转 m** | 与国内制图习惯一致，IFC 用 SI |
| D5 | 与 `at-arch` 的关系 | **软依赖** | 未装 at-arch 时手工建模照常可用 |
| D6 | tg306 复用边界 | **只搬通用 IFC 构造与识别算法，业务耦合（钢板/螺栓/连接件尺寸/标准表/详图）留在 tg306** | tg306 为私有包，at-bim 公开发布，避免公开私有体系细节 |

## 11. 参考

- `../AGENTS.md`：仓库结构、命令、规范
- `../../AGENTS.md`：方言限制（§方言限制）与 AI 调用约定
- `../at-3d/PLAN.md`：3D 工具现状与 P0 修复项
- `../at-arch/README.md`：二维墙柱梁门窗算法
- `../../docs/@lisp/库与包归属规则.md`：lib vs packages 归属
- `../../mcp-server/src/tools/3d-tools.js`：图元级 3D 工具
- `../../agent/src/agents/bim-exporter/`：需改造的旧 IFC 导出链
- `../../private-packages/tg306/`：**主要复用来源**
  - `tg306-ifc.lsp`（1210 行）：IFC4 实体构造器 + 导出流程 + 校验
  - `tg306-stru.lsp`（1039 行）：柱/梁/轴线识别、共线合并、文字索引
  - `tg306-collision.lsp` + `.py`：JSON → Python → 回写标记的碰撞链路
  - `tg306-enhance.lsp`：BOM 估算、自动读表、批处理
  - `DEVELOPMENT.md` §IFC：实体结构、GUID 算法、导出流程
  - `ANALYSIS.md`：函数速查
- `../../agent/skills/tg306-analysis/SKILL.md`：tg306 的 AI 调用流程（可作为 at-bim 的 AI 入口设计参照）

## M10-20 DWG ↔ IFC 互通（2026-12-17）

- ✅ 当前项目 DWG 分析（主楼/详图筛选、对齐点核对、T3 给排水解码问题）
- ✅ 344 个 IfcSpace 中文房间名/编号/来源句柄恢复
- ✅ 建筑 TCH 柱/墙/门窗/空间 + MEP/结构梁 DWG handle 来源回填
- ✅ 多专业 IFC 用当前 DWG DXF 重建（产品总数不变）
- ✅ `ifc_dwg_bridge.py`：映射导出 / DXF XDATA 回写 / IFC 同步；往返实测通过
- ✅ T3 竖向墙句柄：1,267/1,267 面墙写入源 T3 句柄（3,531 个唯一句柄）
- ✅ 喷淋 TCH handle 提取与回填：1,514/1,514 喷头、2,394/2,394 喷淋管
- ✅ 最终映射：10 个 IFC 模型 / 69,749 行 / 69,617 条已链接 / 6 个源 DWG
- ✅ 联动 DXF：6 个（建筑 TCH、建筑 T3、结构、给排水、暖通、电气）
- ✅ 3d-viewer 模型及 `.gz` 同步 s1/s3 并校验 SHA256
- ✅ 279 个竖向墙 TCH 洞口已补齐门窗/洞口（见 M10-22）
- ✅ `W-Lx-SE45` 5 面斜墙无源句柄、1 个 `1-建筑.dwg` handle 不在 DXFOUT、联动 DXF 转 DWG：
  - `scripts/backfill_se45_handles.py`：按墙实体凸包长边匹配 T3 斜向墙线
    （`WALL`/`PUB_WALL`/`DOOR_FIRE`/`CURTWALL`），回填 `DWGFile=1-建筑_t3.dwg` /
    `DWGHandle` / `DWGHandles` / `DWGLayer` / `DWGType=T3_WALL_LINE`，保留
    `Source=SE45Corner`；`--check` 只读核对缺失句柄。
  - `scripts/handle_utils.py` + `scripts/enrich_ifc_from_dwg.py`：回填当前 DXFOUT 句柄
    时把旧句柄保留到 `LegacyHandle`（`W-L1-6662`：旧 `41B6` → 当前 `5175`），
    `ifc_dwg_bridge.py` 映射/联动标注改用当前句柄，不再缺标注。
  - `scripts/linked_dxf_to_dwg.py`：联动 DXF 清洗（网格 `POLYLINE`→`3DFACE`、
    `TCH_*`→保留 XDATA 的 `ACAD_PROXY_ENTITY`、ATTDEF/HATCH/OBJECTS 兼容处理）+
    LibreDWG `dxf2dwg` + `dwg2dxf` 回读校验 XDATA `IFC_GLOBALID`；9.8 MB `arch.dxf`
    副本注入 12 条 XDATA 实测转换成功且 12/12 保留（rc=0，DWG 2.27 MB）。
  - 单测：`scripts/test_handle_backfill.py` 4 项、`scripts/test_linked_dxf_to_dwg.py`
    2 项通过；外部项目目录 `IFC_互通/linked/` 与当前 T3 DXF 不在本机，未原地改写外部
    文件，按 README 命令批量重跑即可。

## M10-21 楼地面重建（2026-12-18）

- ✅ 旧 344 块按房间面积/周长反算矩形楼地面重叠/穿墙/越界，改为按本层墙柱外轮廓
  重建：`scripts/rebuild_floor_slabs.py`
- ✅ B1/L1 采用天正 T3 图上建筑轮廓（handle 7189 / 968B，IoU 0.9988 / 0.9681），
  L2-L5/RF 采用 20mm 光栅墙柱外轮廓（横纵闭运算补齐外窗/幕墙缺口）
- ✅ L5「大厅上空」扣 359.5 m² 洞口（`IfcArbitraryProfileDefWithVoids`），RF 保留 3 块
- ✅ 每模型 9 块 IfcSlab，合计 10,171.69 m²（50mm 厚，顶 = 楼层标高），
  `arch.ifc`/`architecture.ifc` 4,108 产品、`arch-mep.ifc` 31,952 产品
- ✅ schema 0 error，`npm run test:ifc` 通过；映射重导出 68,075 行 / 67,943 已链接 / 132 未链接
- ✅ 三模型及 `.gz` 同步 s1/s3 校验 SHA256，见 `PROJECT-ANALYSIS-2026-12-17.md` 第 7 节
- ⬜ 房间 `IfcSpace` 仍为面积/周长反算矩形占位，尚未按墙围合真实多边形重建

## M10-22 竖向墙 TCH 洞口/门窗补齐（2026-12-18）

- ✅ 新增 `scripts/attach_tch_openings.py`，758 个主楼 `TCH_OPENING` 全部落位：
  479 已有 + 新增 279（50 门 + 229 窗）
- ✅ 匹配：gap 248 / inside 10 / nearest 21；父墙 T3 246、TCH_WALL 28、SE45Corner 5；
  生成 279 `IfcOpeningElement` + 158 `IfcDoor` + 600 `IfcWindow`（各模型总量）
- ✅ 三模型产品数：arch.ifc / architecture.ifc 4,666，arch-mep.ifc 32,510；
  schema + EXPRESS 0 error，`npm run test:ifc` / `npm test` 通过
- ✅ 映射重导出 69,749 行 / 69,617 条已链接 / 132 条未链接；联动 DXF
  `1-建筑_ifc-linked.dxf` 重标注 2,616 个实体（缺 41B6），其余副本不变
- ✅ 三模型及 `.gz` 同步 s1/s3 校验 SHA256
- ✅ 墙实体已做真实布尔开洞（2026-12-27）：新增 `scripts/cut_wall_openings.py`，
  按洞口 Z 边界分带用 shapely 平面差集重建墙 Body 拉伸体（支持任意闭合轮廓与
  `W-Lx-SE45` 网格墙），保留 `IfcOpeningElement`/`IfcRelVoidsElement`/GlobalId 且幂等；
  `arch.ifc` 副本实测 611 墙 / 646 洞口，墙实体体积 3669.19→3113.41 m³（扣 555.78 m³），
  `--check` 未开洞 0，schema 校验与 9 条审查规则通过，`scripts/test_cut_wall_openings.py`
  4 项单测通过；发布模型按流水线重跑脚本即可同步
- ⬜ 21 个卫生间蹲位小门使用最近隔墙近似；`IfcSpace` 仍为矩形占位

## M10-23 AI 辅助设计确定性能力与 IFC 质量审查（2026-12-18）

- ✅ `scripts/ifc_quality_audit.py`：IFC schema/GlobalId/空间归属/楼层/楼地面板顶面积/
  房间/门窗洞口/DWG 映射 9 条确定性规则，输出可读报告 + JSON（广诚三模型全 PASS）
- ✅ `mcp-server` 新增 `bim_ifc_audit`（只读，无需 CAD）、`bim_floor`、`bim_level_copy`、
  `bim_clash`（只读）、`bim_align_levels`、`bim_schedule_csv`、`bim_set_wall_layers`；
  BIM 类工具纳入 standard 档（297 工具）
- ✅ `agent` cad-designer 包能力新增 `floor-slab` / `bim-model-check` /
  `bim-export-ifc` / `bim-dwg-to-ifc` / `bim-level-copy` / `bim-clash` /
  `bim-align-levels` / `bim-schedule-csv` / `bim-wall-layers`，直接调用 at-bim 无交互入口，不让模型裸写代码
- ✅ `agent` drawing-analyst 新增 `ifc-audit` 确定性通道：`检查 IFC 模型` 直接调用
  `bim_ifc_audit` 输出报告 + findings（不连 CAD、不调 LLM）
- ✅ 意图分类 `bim-design` 路由 + 路由回归 143/143；agent 测试 121 例、mcp-server
  新增 `bim-handlers` 等测试通过
- ✅ IFC 审查结果接入 drawing-analyst 深度审查报告与 manifest（2026-12-27）：
  `scripts/ifc_quality_audit.py` 新增 `--manifest <path>`（新建或原子合并施工图 manifest，
  保留原字段并幂等写入 `ifcAudit`、IFC-* checks/issues/unknown 与 findings）与
  `--report-section <path>`（输出可并入深度审查报告的 Markdown 片段）；顶层 `ok`/
  `auditStatus` 综合原图审与 IFC 审查，不冒充通过；旧 `--json` 输出契约不变，
  `scripts/test_ifc_quality_audit_manifest.py` 5 项单测通过

## W2.2 进度/4D 元数据与碰撞报告（✅ 2026-12-25）

- 新增 `progress.lsp` / `clash-report.lsp`（版本 0.6.0 → 0.7.0，`:FILES` 登记）：
  - `ai-progress-set/get/list/report` + 交互 `progress-set`/`progress-report`；
    配置 `@bim:progress-statuses`；LData `PROGRESS` 存 phase/status/percent/start/end。
  - `pset-of` 追加 Progress* 属性；`ai-export-json` 元素增加 `progress` 字段；
    IFC 沿用 Pset_AtBim（进度属性随 PSet 导出），旧 `ai-ifc-selftest` 兼容。
  - `clash-pairs` / `ai-clash-report`（`atlisp.bim-clash.v1`，可选 min-volume）/
    `ai-clash-export`（JSON/CSV）；菜单「BIM → 进度设置/进度汇总/碰撞报告」。
- CAD 实测（2026-12-25，AutoCAD 24.1s）：夹具 A-1/B-1 重叠 250000000 mm³、C-1 不重叠：
  进度设置 2 + 1（percent 150→100）、非法状态 nil；report total=3；pset-of/JSON 含进度；
  碰撞 total=1 / overlap-volume=250000000 / min-volume 过滤 0；旧 ai-clash 回归；
  lint 0 error；测试实体/文件已清理。

## 0.8.0（2026-12-25）
- 新增 `model-diff.lsp`（`ai-model-diff`/`-json`/`-export`，schema `atlisp.bim-diff.v1`）。
- `ai-export-twin` 可被 at-digital `include-twin` 作为交付附件。
- 待补：IFC parity 脚本在完整 IfcOpenShell 环境实测；完整环境 IFC 自检记录。

## 多 CAD 兼容性自测入口（2026-12-27 🔄）
- 新增 `compat.lsp` / `at-bim:ai-compat`（`:FILES` 登记、菜单「BIM → 兼容性自测」）：
  单条无交互命令覆盖能力探测+布尔枚举、柱（AddBox）、墙（region+extrude）、门洞差集、
  JSON 导出+导入、IFC 导出校验、明细表；自动保存/恢复系统变量与项目 LData，
  删除新建实体与临时文件，返回 `compat=1 platform=... cad=... pass=... fail=... | <项>=OK/FAIL`。
- 为 AutoCAD 2024 / GStarCAD 2025 / BricsCAD V24 实测提供可复现入口与回填位置（§7.1）；
  当前环境仅连接 ZWCAD 24.1s，三平台真机实测未执行，故 M5 该项保持 🔄 不标 ✅。

## M5 发布预检与本地打磨（2026-12-27 🔄）

- ✅ 新增 `at-bim/scripts/release_preflight.py`：不联网的本地发布预检，检查
  `pkg.lsp` 元数据与 `:FILES` 完整性/未登记 `.lsp`、README 版本与 `pkg.lsp` 一致、
  `atlisp-lint --src at-bim --project` 0 error、能力注册表/AI 工作队列/合规规则/目录
  `--check`、`audit_packages.py` 中 at-bim 无 error/warning、`release_manifest.py`
  生成文件数与 `:FILES` 一致、atlispcc `project --dry-run` 0 failed；
  支持 `--json`、`--lint-bin` 与 `ATLISP_LINT_BIN` / `ATLISPCC_DIR`，退出码 0/1。
- ✅ README 版本统一为 0.8.0（状态行/基本信息/作者段），补齐 `model-diff.lsp`、
  `compat.lsp`、`scripts/release_preflight.py` 源文件清单与发布预检命令；
  `at-bim:ai-compat` 示例按包含 cleanup 的 9 项更正为 `pass=9`。
- ✅ 预检实测（2026-12-27，本机 worktree）：
  `release-preflight[at-bim]: OK (pass=10 fail=0 skip=0)`（lint 0 error；
  `release_manifest` 28 文件与 `:FILES` 一致；atlispcc 28 文件 dry-run 0 failed；
  四个生成物 `--check` 全部一致；audit at-bim 0 error / 0 warning）。
- 🔄 仍未完成（外部阻塞，不伪造）：先行版上传需 atlisp.cn 凭证与联网发布；
  AutoCAD 2024 / GStarCAD 2025 / BricsCAD V24 真机不可用（当前只连 ZWCAD 24.1s）。
  因此 M5 里程碑与上述两项保持 🔄，待凭证/真机环境补齐后上传先行版并回填 §7.1。

## MUCAD-P2-2 三维协同评估与导入（✅ 2026-12-31）

- 技术评估见 `docs/SU-INTEROP-FEASIBILITY.md`：SULINK/`.skp` 闭源路径不做逆向，
  SketchUp SDK 需专有许可与原生桥接模块，当前纯 AutoLISP 离线包不采用；
  **保留 IFC/BIM 主路线 + DXF 轻量协同入口**，给出许可证与成本对比。
- 最小切片 1：`material-map.lsp`，`ai-map-materials` 按 BIM `MATERIAL`/源图层名
  （大小写不敏感）映射到 CAD 材质图层、颜色与 ANSI 图案填充；闭合曲线填充句柄
  记录在实体 LData，重复调用幂等；BIM 构件回写 `MAT-LAYER`/`MAT-HATCH`；
  支持默认表与自定义简写/完整映射表；菜单「材质映射图层填充」。
- 最小切片 2：`space-views.lsp`，`ai-space-views` 由 SPACE（OUTLINE+Z+H）生成
  平面+四向立面（背向观察者墙面投影）+剖面示意，支持 `DIRS`/`SECTION-AXIS`/
  `SECTION-POS`/`GAP`，布局归一到 origin；菜单「空间平立剖」。
- 自测：`interop-selftest.lsp` 提供 `ai-interop-selftest`（映射/幂等/未命中/
  BIM 材质/空间平立剖/非法输入，自动清理并恢复项目 LData）；`ai-compat` 增加
  `interop` 检查分组；lint 0 error。
