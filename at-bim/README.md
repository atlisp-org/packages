# at-bim - @lisp BIM

BIM 三维建模：由二维图生成带语义的墙 / 柱 / 梁 / 板 / 门窗 / 楼梯，支持楼层、
属性集、工程量与 IFC 导出。

> **状态：M0-M4 完成，M5 先行版 + M6 天正 DXF 导入 + 楼地面/楼层对齐 + DWG 一键转 IFC（v0.5.7）**
> 完整开发计划见 [PLAN.md](PLAN.md)，IFC 专项计划见 [IFC-PLAN.md](IFC-PLAN.md)，
> 真实图纸分析见 [ARCH-DXF-ANALYSIS.md](ARCH-DXF-ANALYSIS.md)。
> 已打通「画构件 / 天正 DXF 导入 → 楼层 → 明细表/JSON → IFC4」闭环，
> IFC 用 IfcOpenShell 的 schema + EXPRESS 规则双校验 0 error。
> 已在 ZWCAD 24.1s 双机实测；AutoCAD / GStarCAD / BricsCAD 矩阵待补，故先发先行版。
>
> **已定方向**：包名 `at-bim`；IFC 由 LISP 直写（移植 `tg306` 的 IFC4 导出器）；
> 内部单位 mm、导出转 m；对 `at-arch` 软依赖；tg306 只复用通用部分
> （IFC 构造、柱梁轴线识别、BOM、碰撞骨架）。

## 基本信息

| 字段 | 值 |
|------|-----|
| 包名 | `at-bim` |
| 全名 | @lisp BIM |
| 版本 | 0.5.7 |
| 作者 | VitalGG |
| 分类 | 建筑工程 |
| 依赖 | `base` |

## 已实现（M0）

| 函数 | 说明 |
|------|------|
| `at-bim:probe` | 探测当前 CAD 的 3D 能力（VLA 方法存在性、布尔操作码），结果缓存 |
| `at-bim:probe-boolean` | 用两个已知体积的立方体实测 `vla-Boolean` 的操作码映射 |
| `at-bim:env-save` / `at-bim:env-restore` | 保存/恢复 `DELOBJ`、`OSMODE`、`CMDECHO` 等建模期间会改动的系统变量 |
| `at-bim:set-data` / `at-bim:get-data` | 构件参数表读写（实体扩展字典，支持嵌套表，无 XData 长度限制） |
| `at-bim:tag` / `at-bim:class-of` / `at-bim:elems` | 构件 XData 索引：按类型快速筛选 |
| `at-bim:proj-init` / `at-bim:proj-get` / `at-bim:proj-set` | 图形级项目数据（单位、楼层、序号计数器） |
| `at-bim:new-id` | 生成构件编号 `W-L1-0001` |
| `at-bim:bool` | 布尔并/交/差，自动适配不同 CAD 的操作码 |
| `at-bim:guard fn args` | 顶层异常捕获：失败打印一行原因并返回 nil，不中断 CAD |

## 5 分钟上手

```lisp
(at-bim:proj-init)                                                  ; 初始化项目
(setq w (at-bim:ai-wall '((0 0) (6000 0) (6000 4000) (0 4000)) 200 3000 0.0 nil)) ; 环墙
(at-bim:ai-opening w (list 1000 0) 1000 2100 0 "DOOR")              ; 开门洞
(at-bim:level-add "L2" "二层" 3600.0 3000.0)                        ; 加楼层
(at-bim:ai-level-copy "L1" "L2" 3600.0)                             ; 标准层复制
(princ (at-bim:ai-schedule))                                        ; 工程量
(at-bim:ai-export-ifc "C:/tmp/model.ifc")                           ; 导出 IFC4

;; 当前已打开的 DWG 一键转 IFC（自动 TCH/T3 + 楼地面）
(at-bim:ai-dwg-to-ifc '(("IFC" . "C:/tmp/model.ifc")))

;; 或者从真实天正 DXF 起步
(at-bim:ai-dxf-report "C:/tmp/arch.dxf")                            ; 先看有什么
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" nil)                        ; 按楼层导入
```

> `ai-wall` 的第四参是底标高、第五参是 opts；详细签名见下表。

## 已实现（M1-1：墙）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-wall pts th h z opts` | AI 入口：中心线 + 墙厚 + 墙高 + 底标高 → 3DSOLID；`opts` 可设楼层/类型/对齐/PSet |
| `at-bim:wall` | 交互：连续拾取中心线 → 墙厚 → 墙高 |
| `at-bim:wall-outline` | 中心线两侧偏移 + 转角斜接 → 闭合轮廓（开放折线与闭合环两种） |
| `at-bim:offset-side` | 折线单侧偏移（斜接求交，尖角限制 5 倍墙厚） |

- 开放折线：左/右偏移拼成一条闭合轮廓，一次拉伸（不是逐段并集）
- **闭合环**（房间外墙）：外环实体减去内环实体，避免"内外环拼接"在接缝处漏一段
  （实测：6000×4000 房间、200 厚、3000 高 → 12.0 m³，与解析值一致）
- 对齐：`CENTER`（默认）/`LEFT`/`RIGHT`，决定中心线是墙中/左面/右面
- 构件自动编号 `W-L1-0001`，参数写 LData，XData 类型码可用于 `at-bim:elems 1` 筛选

```lisp
(at-bim:ai-wall '((0 0) (6000 0) (6000 4000)) 200 3000 0.0 nil)
(at-bim:ai-wall '((0 0) (6000 0) (6000 4000) (0 4000) (0 0)) 200 3000 0.0 nil)
(at-bim:ai-wall pts 200 3000 0.0 '(("LEVEL" . "L1") ("JUSTIFY" . "LEFT")))
```

## 已实现（M1-2/3/4/7：柱 / 梁 / 板 / 楼梯）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-column pt shape w d h z opts` | 柱：`"RECT"`/`"CIRCLE"`/异形轮廓点表 |
| `at-bim:ai-beam p1 p2 b h z opts` | 水平梁：沿两端点、截面 b×h |
| `at-bim:ai-slab pts th z opts` | 板：闭合边界 + 板厚；`("TOP" . 标高)` 指定板顶 |
| `at-bim:ai-floor-pts pts level th opts` | 楼地面：指定边界，默认顶标高 = 该层标高，向下做 `th` 厚 |
| `at-bim:ai-floor level th opts` | 楼地面：按本层墙/柱/房间包围盒自动生成一块 |
| `at-bim:ai-floor-rooms level th opts` | 楼地面：按本层每个 `SPACE` 房间轮廓各生成一块 |
| `at-bim:ai-stair p1 p2 width steps rise z opts` | 直跑楼梯：踏步逐级并集 |
| `at-bim:column-ui` / `beam-ui` / `slab-ui` / `stair-ui` | 交互入口（菜单「BIM → 画柱/画梁/画板/画楼梯」） |
| `at-bim:floor-ui` / `floor-rooms-ui` | 交互入口（菜单「BIM → 楼地面(自动) / 按房间楼地面」） |

全部构件走同一条管线：轮廓 → 竖向拉伸 → `3DSOLID` → XData 索引 + LData 参数，
并保存 `OUTLINE`（实体轮廓）供导出/平面重绘/碰撞检查复用。

### 楼地面（FLOOR）

楼地面是独立的 `FLOOR` 构件类（IFC 导出为 `IfcSlab` + `PredefinedType=.FLOOR.`），
默认 **顶标高 = 楼层标高**、向下取厚度，符合“建筑面层/结构板顶”的建模习惯。
`ai-floor` 不含已有 `FLOOR`/`SLAB`，避免重复；`ai-floor-rooms` 会给每个房间
生成一块楼地面，并写入 `RoomName` / `RoomArea` 属性。

```lisp
(at-bim:level-add "L2" "二层" 3600.0 3000.0)
(at-bim:ai-floor "L1" 100.0 nil)              ; 整层一块，顶 0.0，厚 100
(at-bim:ai-floor-rooms "L2" 80.0 nil)         ; 每个房间一块，顶 3600
(at-bim:ai-floor-pts pts "L3" 120.0 '(("TOP" . 7500.0))) ; 指定边界/板顶
```

## 已实现（M1-5：门窗洞口）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-opening wall pt w h sill kind` | AI 入口：在墙上开洞，返回洞口 ID（如 `O-L1-0001`） |
| `at-bim:opening-ui kind` | 交互：选墙 → 点洞口中心 → 宽/高/窗台高（菜单「开洞(门)/(窗)」） |
| `at-bim:opening-box params pt w h sill` | 算出洞口底面矩形与标高（洞口体沿墙法向贯穿 + 每侧 10mm 公差） |
| `at-bim:wall-hit params pt` | 在中心线上找最近墙段（闭合墙包含收尾段） |
| `at-bim:wall-openings wall` | 读出墙上已开洞口参数表 |

- 洞口体与墙实体 `vla-Boolean` 差集，墙体积减少量 = 宽 × 墙厚 × 高
- 洞口参数写入墙 LData 的 `OPENINGS`，IFC 导出（M3-6）可直接据此生成
  `IfcOpeningElement` + `IfcRelVoidsElement`，不需要保留临时实体
- 越界（超出墙段长度或墙高）直接拒绝并提示，不改图

```lisp
(setq w (at-bim:ai-wall '((0 0) (6000 0)) 200 3000 0.0 nil))
(at-bim:ai-opening w '(3000 0) 1000 2100 0.0 "DOOR")     ; 门洞
(at-bim:ai-opening w '(1500 0) 1500 1500 900.0 "WINDOW") ; 窗洞
```

实测：6000×200×3000 墙（3.6 m³）开门洞后 3.18 m³，再开窗洞后 2.73 m³；
45° 斜墙开门洞减少 0.42 m³，与解析值一致。

## 已实现（M2-1 双线识别 / M2-3 平面重绘 / M2-5 楼层 / M2-7 自检）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-wall-from-lines ents h z opts` | 成对平行线 → 墙：自动取公共重叠段、间距作墙厚 |
| `at-bim:wall-from-lines-ui` | 交互：框选双线墙批量识别（菜单「BIM → 双线识别墙」） |
| `at-bim:ai-plan level` | 按参数重绘该层轮廓到 `BIM-PLAN` 图层（不依赖 ACIS 投影） |
| `at-bim:level-add` / `ai-level-list` | 楼层增改与查看（ID/名称/标高/层高） |
| `at-bim:ai-level-visibility level` | 只显示某层构件（`level` 为 nil 恢复全部） |
| `at-bim:ai-level-copy from to dz` | 标准层复制：源层构件复制到目标层并抬高 `dz`，重新编号、洞口随墙 |
| `at-bim:level-copy-ui` | 交互：输入源/目标楼层与标高差 |
| `at-bim:level-align-get` / `level-align-set` | 读取/设置某层对齐点（局部坐标 `(x y)`） |
| `at-bim:ai-level-align-auto level mode` | 按 `COLUMNS`/`WALLS`/`SPACES`/`ALL` 的包围盒中心自动设对齐点 |
| `at-bim:ai-level-align-apply target` | 把各层按各自对齐点平移到 `target`（默认 `(0 0)`），同步更新构件参数/轮廓/洞口 |
| `at-bim:level-align-ui` / `level-align-auto-ui` | 交互：拾取对齐点 / 自动设对齐点（菜单「BIM → 定义对齐点 / 自动对齐点」） |
| `at-bim:ai-sync` | 模型自检：非实体 / 无参数 / 无轮廓 / 体积异常 |
| `at-bim:ai-clash level` | 同层构件包围盒碰撞粗检（扫描线，最多列 10 对） |

### 楼层对齐点（精确对齐）

`ALIGN` 存在楼层数据的 `("ALIGN" x y)` 中，是**当前模型局部坐标**里的对齐点。
导入时每层已经把源图坐标减去本层对齐点，`ALIGN` 初始为 `(0 0)`；如果各层仍有
偏差，可以：

1. `at-bim:level-align-ui` 在每层平面拾取同一个物理点（轴线交点/角点）；
2. `at-bim:ai-level-align-apply '(0 0)` 一次性把各层对齐点平移到同一目标，
   实体会一起移动，墙上的 `OPENINGS`、`OUTLINE`/`INNER`、柱/板/房间参数同步更新。

自动对齐只是辅助：`ai-level-align-auto` 用构件包围盒中心，柱网/外轮廓逐层不同
时会有偏差，**精确对齐优先用人工拾取点**。

导入时也可以直接给每层对齐点，坐标系为**源 DXF 世界坐标**：

```lisp
;; 默认：沿用旧的“全局测量原点 + 层带 Y 下限”，不改变现有模型
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" nil)

;; 显式逐层对齐：ALIGNS 可按楼层 ID，也可按 PLAN 顺序给平行表
(at-bim:ai-import-dxf "C:/tmp/arch.dxf"
  '(("ALIGNS" . (("B1" 5188283.0 -588450.0)
                 ("L1" 5188980.0 -528010.0)))))

;; 或使用自动模式（可选，默认 NONE）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("ALIGN-MODE" . "WALLS")))
```

T3 导入同样支持 `("ALIGNS" ...)` / `("ALIGN-MODE" ...)`；默认与 `REFERENCE`
使用同一个测量原点，保证补入的南北墙和 TCH 主体不会整体错位。

## 已实现（M2-5：立面图 / 剖面图）

按构件参数（`OUTLINE` + `Z` + `H`）投影，**不做 ACIS 消隐**，输出"示意立/剖面"用于快速核对体量与标高。

| 函数 | 说明 |
|------|------|
| `at-bim:ai-elevation dir level origin` | 立面：`dir` 取 `S/N/E/W`，水平方向取包围范围、竖向取 `Z..Z+H` |
| `at-bim:ai-section axis pos level origin` | 剖面：求轮廓与剖切线（`x=pos` / `y=pos`）的交点区间 |
| `at-bim:elevation-ui` / `section-ui` | 交互入口（菜单「BIM → 立面图 / 剖面图」） |

实测（墙+柱+梁）：立面 3 个矩形；`y=0` 剖面 2 个（梁在 y=3000 不穿过）；
`x=0` 剖面 3 个。图元画在 `BIM-ELEV` / `BIM-SECT` 图层，按构件类型着色。

## 已实现（M4-2/4/5/7：范围框 / 钢筋 / 管线设备 / 材质）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-clip-box p1 p2 z0 z1` | 显示范围框：只显示与长方体相交的构件，并画线框（ZWCAD 无 `SECTIONPLANE`，用可见性实现"只看这一块"） |
| `at-bim:ai-clip-reset` / `clip-clear` | 恢复全部显示 / 删除范围线 |
| `at-bim:ai-rebar ent main stirrup` | 梁/柱 3D 钢筋：纵筋圆柱 + 等距箍筋线框（`4C20`、`C8@200`），参数存 `REBAR` |
| `at-bim:ai-pipe pts dia opts` | 3D 管线：逐段圆柱，注册为 `PIPE`，IFC 导出为 `IfcPipeSegment` + `IfcSweptDiskSolid` |
| `at-bim:ai-equipment blk pt opts` | 设备：插入图块并注册为 `EQUIPMENT`，IFC 导出为 `IfcFurnishingElement` |
| `at-bim:ai-material sel name` / `ai-material-list` | 材质：存 `MATERIAL`，导出 `IfcMaterial` + `IfcRelAssociatesMaterial` |
| `at-bim:clip-box-ui` / `rebar-ui` / `pipe-ui` / `equipment-ui` / `material-ui` | 交互入口 |

实测：墙+柱+梁+管+设备 5 个构件 → IFC 142 实体、0 schema/EXPRESS 错误，
含 `IfcPipeSegment` / `IfcFurnishingElement` / `IfcMaterial`；梁 132 个钢筋图元、柱 68 个。

> 日照：`lib/src/sun` 只有文档没有实现，暂未做。

## 已实现（M4-6：MCP 工具）

`mcp-server/src/tools/bim-tools.js` 新增 9 个工具，AI agent 可直接调用：

| 工具 | 说明 |
|------|------|
| `bim_model_summary` | 模型自检 + 工程量汇总 |
| `bim_schedule` | 工程量明细表 |
| `bim_export_ifc` / `bim_export_json` | 导出 IFC4 / JSON |
| `bim_import_json` | 从 JSON 重建模型 |
| `bim_levels` / `bim_add_level` | 楼层查看 / 新增 |
| `bim_recognize` | 识别柱梁轴网门窗 |
| `bim_set_pset` | 设置构件属性 |

未安装 `at-bim` 时工具会返回明确提示（`install_package "at-bim"`）。

## 已实现（M3-1/2：属性集）

| 函数 | 说明 |
|------|------|
| `at-bim:type-def name props` | 定义类型模板（如 `WALL-200` 自带 `FireRating`），之后新建该类构件自动继承 |
| `at-bim:type-get` / `type-list` | 查模板 / 列模板名 |
| `at-bim:ai-pset-get` / `ai-pset-set` | 读构件属性集 / 设单个属性 |
| `at-bim:ai-pset-batch sel key val` | 批量设置属性 |
| `at-bim:ai-pset-apply-type ent type` | 把模板合并进已有构件（构件已有值优先） |
| `at-bim:pset-edit-ui` | 交互：选构件 → 输属性名/值（菜单「BIM → 属性编辑」） |

属性存构件 LData，导出 IFC 时进 `Pset_AtBim`。

## 已实现（M3-4：JSON 导入）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-import-json path` | 读导出的 JSON，重建楼层 + 构件 + 洞口（自带解析器，支持 `\uXXXX`） |
| `at-bim:json-parse str` | 通用 JSON → Lisp（对象=alist、数组=列表） |

往返实测：导出 → 清空 → 导入，构件数/类型/体积完全一致（墙 3.18 含门窗洞、
柱 4×0.48、梁 2 根 1.8 m³）。

## 已实现（M2-2/3：柱 / 梁 / 轴网 / 门窗块识别）

从二维结构平面自动识别构件，算法移植自 `tg306-stru.lsp`（平行线对、文字就近、尺寸解析）。

| 函数 | 说明 |
|------|------|
| `at-bim:ai-recognize-columns sel level h z` | 柱：SOLID/闭合多段线 + 柱号文字（`KZ1 400x400` 解析截面） |
| `at-bim:ai-recognize-beams sel level z` | 梁：平行线对（间距=梁宽）+ 梁号文字（`KL1(1) 300x600` 解析截面） |
| `at-bim:ai-recognize-grids sel` | 轴网：长直线按角度分水平/垂直，返回 `(水平线表 垂直线表)` |
| `at-bim:ai-recognize-openings sel level` | 门窗块：按块包围盒取宽高，找最近的墙开洞 |
| `at-bim:ai-recognize-all sel level h` | 一键识别四类，返回汇总 |
| `at-bim:recognize-*-ui` | 交互入口（菜单「BIM → 识别柱/梁/轴网/门窗/一键识别」） |

识别配置集中在 `at-bim:recog-config`（图层通配符、文字匹配、尺寸范围、搜索半径），
需要适配别的出图习惯时改这一处。

**共线梁段合并**：同一根梁画成多段（或虚线断点）会先合并再出构件——
实测 0–3000 + 3000–6000 两段识别为一根 6000 梁（1.08 m³）。

实测（合成结构平面：4 柱 + 2 梁 + 1 轴线对 + 1 门块）：
柱 4 / 梁 2 / 洞口 1 / 轴网 1+1；梁截面从 `KL1(1) 300x600` 正确解析，
体积 6000 跨 1.08 m³、4000 跨 0.72 m³；识别结果直接导出 IFC 0 error。

## 已实现（M3-3 明细表 / M3-4 JSON / M3-6 IFC 导出）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-export-ifc [path]` | 全模型 → IFC4：多楼层、墙环（带内环）、洞口、门窗填充、PSet、材料 |
| `at-bim:ai-export-json [path]` | 全模型 → JSON（纯 ASCII，非 ASCII 转 `\uXXXX`） |
| `at-bim:ai-schedule` / `ai-schedule-csv path` | 工程量汇总（类型/数量/体积 m³/面积 m²）+ CSV |
| `at-bim:ifc-stair-entity` | 楼梯用真实踏步侧面轮廓沿梯段宽拉伸（不是包围盒） |
| `at-bim:ifc-qto` / `ifc-relqto` | 真正的 `IfcElementQuantity` + `IfcQuantityLength/Area/Volume/Weight` |
| `at-bim:ifc-door-window-type` | 按 `TypeMark` 生成 `IfcDoorType` / `IfcWindowType`，并挂 `IfcRelDefinesByType` |
| `at-bim:ifc-material-layerset` | 墙体 `IfcMaterialLayerSet` + `IfcMaterialLayerSetUsage`（C30 + 墙厚） |

导出时按构件类型写入 `IfcStyledItem`（墙/柱/梁/板/楼梯/门/窗/管线/设备各一色），
可直接在 `../3d-viewer/` 里按类型上色查看。
工程量同时写两份：`Pset_AtBim` 里的属性（兼容现有查看器）和标准
`IfcElementQuantity`（`Qto_AtBimBaseQuantities`，长度/面积/体积/重量），
Revit/Navisworks 的工程量视图可直接读取。门窗按 `TypeMark`（如 `M0921`/`C1515`）
生成 `IfcDoorType` / `IfcWindowType`，并用 `IfcRelDefinesByType` 关联实例。
墙体材质按 `IfcMaterialLayerSet`（材质 + 墙厚）写出，并通过
`IfcMaterialLayerSetUsage` 关联到 `IfcWall`。支持多层构造：

```lisp
(at-bim:ai-set-wall-layers '(("C30" . 200.0) ("XPS" . 50.0)))
;; 或交互：BIM → 墙体材料层，输入 C30:200,XPS:50
```

之后导出的墙会生成 2 个 `IfcMaterialLayer`（C30 200 + XPS 50）。

实测（两层小楼：8 个构件 + 1 个门洞）：IFC 270 个实体、0 schema/EXPRESS 错误、
0 悬空引用；回读体积：墙 11.58（扣门洞）/ 12.0，板 2.88×2，柱 0.48×2，
梁 1.08，楼梯 2.97，门与洞口各 0.462 m³。

## 已实现（M3-5：IFC4 导出）

由 `private-packages/tg306/tg306-ifc.lsp` 的通用部分移植、修正、泛化
（tg306 原实现的属性位错位等问题见 PLAN.md §2.5）。

| 函数 | 说明 |
|------|------|
| `at-bim:ifc-s` | IFC 字符串值：单引号加倍、中文转 `\X2\XXXX\X0\`（**文件保持纯 ASCII**） |
| `at-bim:ifc-r` / `ifc-en` / `ifc-l` / `ifc-real` / `ifc-length` / `ifc-int` | IFC 值格式化（mm→m） |
| `at-bim:ifc-e` / `ifc-open` / `ifc-close` | 实体记录 / 文件头 / 文件尾 |
| `at-bim:ifc-guid` / `ifc-guid-of` | 22 字符 GlobalId；`guid-of` 读写构件 LData，保证多次导出不变 |
| `at-bim:ifc-begin` / `ifc-end` | 一次导出：单位 / 上下文 / 项目-场地-建筑-楼层 / 空间归属 |
| `at-bim:ifc-element` | 墙/柱/梁/板/楼梯/门/窗/洞口：轮廓 + 竖向拉伸 + 材料 + PSet |
| `at-bim:ifc-opening` | 洞口 + `IfcRelVoidsElement` |
| `at-bim:ifc-validate` / `ifc-refs` | 头尾/实体数/纯 ASCII + 引用完整性 |
| `at-bim:ai-ifc-selftest` | AI 入口：写最小 IFC 并自检 |
| `at-bim:ai-ifc-demo` | AI 入口：导出两层小楼完整 IFC（验收用） |

## 已实现（M6：天正 DXF 分析 / 导入）

针对天正建筑导出的 DXF（`TCH_WALL` / `TCH_COLUMN` / `TCH_OPENING` /
`TCH_SPACE` / `TCH_ELEVATION`），先分析、再按楼层导入墙/柱/门窗洞/房间。

| 函数 | 说明 |
|------|------|
| `at-bim:ai-dxf-report path` | 只分析：类型统计、楼层带、标高、墙/柱/洞/房间数量、墙厚分布 |
| `at-bim:ai-import-dxf path opts` | 导入：自动建楼层、平移测量原点、建墙/柱/洞口/房间 |
| `at-bim:dxf-report-ui` / `dxf-import-ui` | 交互入口（菜单「BIM → DXF 分析 / 导入 DXF(天正)」） |
| `at-bim:ai-space pt area perim h z name opts` | 建房间空间（`SPACE`），IFC 导出为 `IfcSpace` |
| `at-bim:ai-space-pts pts h z name opts` | 按真实闭合边界建 `IfcSpace`（T3 ROOM 图层用） |

选项（opts，字符串键）：

```lisp
'(("DRY" . T)            ; 只分析
  ("LIMIT" . 50)         ; 每类只建 50 个（冒烟）
  ("LEVEL" . "L3")       ; 只导入指定楼层（分层批量）
  ("LEVELS" . (...))     ; 覆盖自动楼层
  ("ORIGIN" . (x y))     ; 覆盖测量原点
  ("ALIGN-MODE" . "NONE") ; NONE(默认)/COLUMNS/WALLS/ALL，逐层对齐
  ("ALIGNS" . ((ID x y) ...)) ; 显式源图对齐点（按 ID 或按 PLAN 顺序）
  ("WALLS" . T) ("COLUMNS" . T) ("OPENINGS" . T) ("SPACES" . T))
```

`arch.dxf` 实测（广诚商务广场商业综合楼）：

| 项 | 结果 |
|---|---|
| 楼层 | 7 层（B1 -3.9 / L1 0 / L2 3.6 / L3 7.5 / L4 11.1 / L5 14.7 / RF 18.3） |
| 墙 | 1,151 段可导入；923 个零长度墙节点跳过 |
| 柱 | 370 根矩形柱 |
| 洞口 | 758 个，480 个可挂到水平墙，278 个位于缺失的竖向墙上 |
| 房间 | 344 个（面积 4.9～数十 m²） |
| 墙厚 | 200/350/100/300/250/25 mm |
| 测量原点 | 约 `(5138533, -612032)` mm，导入时平移到局部坐标 |

> **限制**：该 DXF 的 `TCH_WALL` 只保留了水平墙段（全部 `y1=y2`），
> 竖向墙在导出时丢失。at-bim 不静默造假：报告给出 `nodes` / `matched` /
> `skipped-walls`。补南北向墙请走下面的 **T3 双线导入**。

### T3 双线导入（补齐南北向墙）

天正在「文件布图 → 图形导出 → T3」中会把 `TCH_WALL` 炸成普通
`LINE`/`LWPOLYLINE`，东西向和南北向墙都在 `WALL` 图层上。at-bim 复用
`recog-wall.lsp` 的双线配对算法：

| 函数 | 说明 |
|------|------|
| `at-bim:ai-dxf-t3-report path` | 统计 T3 DXF 的 WALL 图层墙线、楼层带、可用楼层表 |
| `at-bim:ai-import-dxf-t3 path opts` | 双线墙（含 ARC/LWPOLYLINE bulge 圆弧折线化）；COLUMN/柱闭合线/圆 → 柱；DOOR/WINDOW/门/窗块 → 墙洞口 |
| `at-bim:dxf-t3-report-ui` / `dxf-t3-import-ui` | 菜单「BIM → T3 双线分析 / 导入 DXF(T3双线)」 |

```lisp
;; 先看
(at-bim:ai-dxf-t3-report "C:/tmp/arch-t3.dxf")

;; 导入；T3 没有墙高/标高时用 LEVELS 指定
(at-bim:ai-import-dxf-t3 "C:/tmp/arch-t3.dxf"
  '(("LEVELS" ("B1" "B1" -3900.0 3900.0) ("L1" "L1" 0.0 3600.0)
              ("L2" "L2" 3600.0 3900.0) ("L3" "L3" 7500.0 3600.0)
              ("L4" "L4" 11100.0 3600.0) ("L5" "L5" 14700.0 3600.0)
              ("RF" "RF" 18300.0 3900.0))))
```

合成回归：10m×8m 双线矩形（8 条线）→ 4 面墙（2 东西 + 2 南北），
体积 20.64 m³，与解析值一致。

`arch_t3.dxf` 实测：WALL 图层 6,910 条线（3,704 水平 / 3,580 垂直），
用 `REFERENCE=arch.dxf` 只取 7 个平面带、`MODE=VERTICAL` 只补南北向，
最终得到 **1,269 面南北墙**；与 TCH 主体合并后共 2,420 面墙。

> **实测（全量，ZWCAD 24.1s / AutoCAD 24.1）**：
> - TCH 主体：1,151 条东西向墙 + 370 柱 + 344 房间 + 479 洞口（1,865 构件），
>   IFC 80,688 实体 / 4.4 MB；
> - **T3 补墙**：`arch_t3.dxf` 的 WALL 图层 6,910 条线（3,704 水平 / 3,580 垂直），
>   按参考楼层带补入 **1,269 面南北向墙**；
> - **最终模型**：**2,420 面墙**（1,151 东西 + 1,269 南北）+ 370 柱 + 344 房间
>   + 479 洞口，IFC **117,489 实体 / 6.4 MB**，IfcOpenShell schema **0 error**、
>   EXPRESS **0 error**、引用 **0 悬空**；7 层标高与图纸一致。
>
> 各层平面在 DXF 里沿 Y 排开，导入时按层带 Y 下限平移，7 层在 X/Y 上对齐、
> 只靠 Z 区分；查看器实测 **95.17 × 26.10 × 47.61 m**（three.js X × 高度 × 进深）。
> `IfcSpace` 用 `IfcRelAggregates` 挂到楼层（不是
> `IfcRelContainedInSpatialStructure`，后者违反 WR31）；
> 门窗 PSet 去重后通过 `UniquePropertyNames`。
>
> 冒烟/分批：`LIMIT 50` 时 50 墙 + 50 柱 + 25 洞口 + 50 房间 →
> IFC 5,825 实体，同样 0 error。全量导入建议按层 `("LEVEL" . "L3")`，
> 单层约 25s；全量约 1 分钟（MCP 命令 30s 会先报 stall，后台继续完成）。
>
> **在线查看**：<https://bim.atlisp.cn/?model=arch>（3d-viewer，`models/arch.ifc`，
> 7 层 / 4 类构件，浏览器本地解析，不上传文件）。

## 已实现（M8：当前 DWG 一键转 IFC）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-dwg-to-ifc opts` | 当前/外部 DWG → DXF → 自动 TCH/T3 导入 → 可选楼地面 → IFC4 |
| `at-bim:dxf-export-current path` | 把当前 DWG 导出为 ASCII DXF（临时文件/指定路径） |
| `at-bim:dxf-export-dwg dwg path` | 用 AccoreConsole 把外部 DWG 导出为 DXF |
| `at-bim:dwg-to-ifc-ui` | 交互：另存 IFC，自动生成楼地面（菜单「BIM → DWG→IFC(当前图)」） |
| `at-bim:dwg-file-to-ifc-ui` | 交互：选择外部 DWG 转 IFC（菜单「BIM → DWG文件→IFC」） |
| `at-bim:ai-batch-to-ifc files opts` | 批量 DXF/DWG → IFC；每文件导完清空 at-bim 构件，不影响源图元 |
| `at-bim:ai-batch-dir-to-ifc dir opts` | 批量转换目录内全部 DXF/DWG |
| `at-bim:export-ifc-ui` | 交互：把现有 BIM 模型导出 IFC（菜单「BIM → 导出 IFC」） |

```lisp
;; 当前图：自动判断 TCH_WALL / T3 双线，并逐层生成楼地面
(at-bim:ai-dwg-to-ifc
  '(("IFC" . "C:/tmp/building.ifc")
    ("FLOORS" . T)))

;; 已有 DXF：跳过 DXFOUT
(at-bim:ai-dwg-to-ifc
  '(("DXF" . "C:/tmp/arch.dxf")
    ("MODE" . "TCH")
    ("IFC" . "C:/tmp/arch.ifc")))

;; 外部 DWG：AccoreConsole 转 DXF 后导入
(at-bim:ai-dwg-to-ifc
  '(("DWG" . "C:/tmp/building.dwg")
    ("IFC" . "C:/tmp/building.ifc")
    ("MODE" . "AUTO")))

;; 批量
(at-bim:ai-batch-to-ifc
  '("C:/tmp/a.dxf" "C:/tmp/b.dwg")
  '(("OUTDIR" . "C:/tmp/ifc") ("FLOORS" . T)))
```

关键行为：

- **AUTO**：有 `TCH_WALL` 走天正导入；没有则走 T3 WALL 双线识别。
- **BOTH**：先导 TCH 主体，再用同一 DXF 的 T3 线补 `MODE=VERTICAL` 竖向墙。
- T3 导入默认把 `COLUMN`/`柱`/`KZ` 图层的闭合多段线、圆识别成 3D 柱；`COLUMNS=nil` 可关闭。
- `ARC` 和带 `bulge` 的 `LWPOLYLINE` 会按约 10° 采样成折线，双线弧墙可近似成多段 3D 墙。
- T3 导入默认把 `DOOR`/`WINDOW`/`门`/`窗` 图层块识别成墙洞口：块名 `M0921`/`C1515`
  解析宽高，插入点投影到最近墙，自动尝试沿墙 ±半宽；`OPENINGS=nil` 可关闭。
- T3 导入默认把 `ROOM`/`SPACE`/`房间` 图层闭合多段线识别成 `IfcSpace`；
  `ROOMS=nil` 可关闭。
- DXF/T3/DWG 导入构件默认写材质 `MATERIAL=C30`（墙/柱/楼地面）；可用
  `("MATERIAL" . nil)` 关闭，或传其它材质名。
- `("INFER-OPENINGS" . T)` 可把共线墙之间的缺口（≤3000mm）合并成一面墙并切成
  默认门窗洞口；默认关闭，适合没有门窗块、但墙线在洞口处断开的 T3 图。
- T3 墙按源图层猜材质：STEEL/钢→Q235、WOOD/木→木材、GLASS/玻璃→玻璃、
  BRICK/砖→砖，其它→C30；显式 `("MATERIAL" . "...")` 优先。
- `FLOORS` 默认 `T`，按层生成 `FLOOR`（`IfcSlab .FLOOR.`）；`FLOOR-MODE=ROOMS` 时逐房间生成。
- 当前图已有 at-bim 构件时，不重复导入，直接调用 `ai-export-ifc`。
- `DXFOUT` 前保存/恢复 `FILEDIA/CMDDIA/EXPERT/CMDECHO`，默认删除临时 DXF；`KEEP-DXF=T` 保留。
- 外部 DWG 走 `AccoreConsole.exe`（AutoCAD 安装目录）同步转 DXF；找不到时返回 FAIL。
- 天正 `TCH_*` 是自定义对象，**外部 DWG 建议先在天正里打开再转**；AccoreConsole 适合 T3/普通 WALL 图层图纸。

## 已实现（M3-5/M3-6 增补：IFC 空间 / 原点 / 门窗属性）

- `SPACE` 构件 → `IfcSpace`（`CompositionType=.ELEMENT.`、
  `PredefinedType=.INTERNAL.`），并写 `RoomName/RoomArea/RoomHeight`；
- 项目 `ORIGIN` → `IfcSite` placement：DXF 导入的模型几何在局部坐标，
  IFC 里仍可对回大地坐标；
- 洞口 PSet：`TypeMark`（门窗编号）、`Width`、`Height`、`FireRating`，
  同时挂到 `IfcOpeningElement` 和 `IfcDoor`/`IfcWindow`；
- `at-bim:ai-opening-ex` 支持带 PSet 开洞，旧 `ai-opening` 保持兼容。

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-wall pts th h z opts` | 由中心线生成墙实体，返回 ename |
| `at-bim:ai-opening wall pt w h sill kind` | 在墙上开洞，返回洞口 ID |
| `at-bim:ai-column` / `ai-beam` / `ai-slab` / `ai-stair` | 柱/梁/板/楼梯 |
| `at-bim:ai-floor` / `ai-floor-pts` / `ai-floor-rooms` | 楼地面：自动/指定边界/按房间 |
| `at-bim:ai-level-align` / `ai-level-align-list` | 设置/查看楼层对齐点 |
| `at-bim:ai-level-align-auto` / `ai-level-align-apply` | 自动设对齐点 / 按对齐点平移各层 |
| `at-bim:ai-wall-from-lines ents h z opts` | 双线识别成墙 |
| `at-bim:ai-recognize-columns` / `ai-recognize-beams` | 识别柱 / 梁 |
| `at-bim:ai-recognize-grids` / `ai-recognize-openings` | 识别轴网 / 门窗块 |
| `at-bim:ai-recognize-all sel level h` | 一键识别 |
| `at-bim:ai-pset-get` / `ai-pset-set` / `ai-pset-batch` | 属性读写 |
| `at-bim:ai-import-json path` | 从 JSON 重建模型 |
| `at-bim:ai-clip-box` / `ai-clip-reset` | 范围显示 / 恢复 |
| `at-bim:ai-rebar ent main stirrup` | 生成 3D 钢筋 |
| `at-bim:ai-pipe pts dia opts` | 生成 3D 管线 |
| `at-bim:ai-equipment blk pt opts` | 放置设备 |
| `at-bim:ai-material sel name` | 设置材质 |
| `at-bim:ai-elevation dir level origin` | 生成示意立面 |
| `at-bim:ai-section axis pos level origin` | 生成示意剖面 |
| `at-bim:ai-export-ifc [path]` | 导出 IFC4 |
| `at-bim:ai-dwg-to-ifc opts` | 当前 DWG → 自动 TCH/T3 导入 → 楼地面 → IFC4 |
| `at-bim:dxf-export-current path` | 当前 DWG 导出临时/指定 DXF |
| `at-bim:ai-export-json [path]` | 导出 JSON |
| `at-bim:ai-schedule` / `ai-schedule-csv path` | 工程量汇总 / CSV |
| `at-bim:ai-plan level` | 重绘平面轮廓 |
| `at-bim:ai-level-list` / `ai-level-visibility level` | 楼层查看 / 显隐 |
| `at-bim:ai-sync` / `ai-clash level` | 自检 / 碰撞粗检 |
| `at-bim:ai-space pt area perim h z name opts` | 建房间空间（IfcSpace） |
| `at-bim:ai-dxf-report path` | 分析天正 DXF（不建实体） |
| `at-bim:ai-import-dxf path opts` | 天正 TCH_* DXF → 楼层/墙/柱/洞口/房间 |
| `at-bim:ai-dxf-t3-report path` | 分析 T3 DXF 的 WALL 双线 |
| `at-bim:ai-import-dxf-t3 path opts` | T3 DXF 双线 → 3D 墙（补齐南北向） |
| `at-bim:ai-probe` | 返回当前 CAD 的 3D 能力报告（单行字符串） |
| `at-bim:ai-ifc-selftest` | 写一个最小 IFC 文件并自检，返回 `file/header/entities/footer/ascii` 报告 |
| `at-bim:ai-ifc-demo [path]` | 导出两层小楼完整 IFC（墙/板/柱/梁/门洞/PSet/材料），返回校验报告 |

```lisp
(at-bim:ai-wall '((0 0) (6000 0)) 200 3000 0.0 nil)
(at-bim:ai-opening wall '(3000 0) 1000 2100 0.0 "DOOR")
(at-bim:ai-column '(0 0) "RECT" 400 400 3000 0.0 nil)
(at-bim:ai-beam '(0 0) '(6000 0) 300 600 2400.0 nil)
(at-bim:ai-slab '((0 0) (6000 0) (6000 4000) (0 4000)) 120 nil '(("TOP" . 0.0)))
(at-bim:ai-stair '(1000 0) '(1000 3000) 1200 10 150.0 0.0 nil)
(at-bim:ai-export-ifc nil)
(at-bim:ai-schedule)
(at-bim:ai-probe)
(at-bim:ai-ifc-selftest nil)
(at-bim:ai-ifc-demo nil)
```

示例输出：`file=…atbim-demo.ifc header=OK entities=344 footer=OK ascii=OK defs=344 dangling=0`，
IfcOpenShell 0.9 的 schema 与 EXPRESS 规则校验均为 0 error。

## 菜单

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| BIM → 画墙 | `(at-bim:wall)` | 拾取中心线生成三维墙 |
| BIM → 双线识别墙 | `(at-bim:wall-from-lines-ui)` | 框选双线墙批量识别 |
| BIM → 识别柱 | `(at-bim:recognize-columns-ui)` | 框选柱生成三维柱 |
| BIM → 识别梁 | `(at-bim:recognize-beams-ui)` | 框选梁线生成三维梁 |
| BIM → 识别轴网 | `(at-bim:recognize-grids-ui)` | 统计水平/垂直轴线 |
| BIM → 识别门窗 | `(at-bim:recognize-openings-ui)` | 门窗块自动开洞 |
| BIM → 一键识别 | `(at-bim:recognize-all-ui)` | 框选整层一次识别 |
| BIM → 立面图 | `(at-bim:elevation-ui)` | 示意立面 |
| BIM → 剖面图 | `(at-bim:section-ui)` | 示意剖面 |
| BIM → 属性编辑 | `(at-bim:pset-edit-ui)` | 批量写属性 |
| BIM → 显示范围框 | `(at-bim:clip-box-ui)` | 只看一块区域 |
| BIM → 生成钢筋 | `(at-bim:rebar-ui)` | 梁/柱 3D 钢筋 |
| BIM → 画管线 | `(at-bim:pipe-ui)` | 3D 管线 |
| BIM → 放置设备 | `(at-bim:equipment-ui)` | 设备图块 |
| BIM → 设置材质 | `(at-bim:material-ui)` | 材质名 |
| BIM → 墙上开洞(门) | `(at-bim:opening-ui "DOOR")` | 选墙开 1000×2100 门洞 |
| BIM → 墙上开洞(窗) | `(at-bim:opening-ui "WINDOW")` | 选墙开窗洞（默认 1500×1500、窗台 900） |
| BIM → 能力探测 | `(at-bim:ai-probe)` | 打印当前 CAD 的 3D 能力 |
| BIM → 楼地面(自动) | `(at-bim:floor-ui)` | 按本层墙/柱/房间包围盒生成楼地面 |
| BIM → 按房间楼地面 | `(at-bim:floor-rooms-ui)` | 每个房间轮廓生成一块楼地面 |
| BIM → 复制到楼层 | `(at-bim:level-copy-ui)` | 标准层复制（抬高 `dz`） |
| BIM → 定义对齐点 | `(at-bim:level-align-ui)` | 拾取某层对齐点（轴线交点/角点） |
| BIM → 自动对齐点 | `(at-bim:level-align-auto-ui)` | 按构件包围盒中心自动设对齐点 |
| BIM → 对齐楼层 | `(at-bim:level-align-apply-ui)` | 把各层按对齐点平移到共同目标点 |
| BIM → DXF 分析 | `(at-bim:dxf-report-ui)` | 统计天正墙/柱/洞/房间与自动楼层 |
| BIM → 导入 DXF(天正) | `(at-bim:dxf-import-ui)` | 按自动楼层导入 TCH_* 墙/柱/门窗洞/房间 |
| BIM → T3 双线分析 | `(at-bim:dxf-t3-report-ui)` | 统计 T3 DXF 的 WALL 双线 |
| BIM → 导入 DXF(T3双线) | `(at-bim:dxf-t3-import-ui)` | 双线配对成墙，补齐南北向墙 |
| BIM → DWG→IFC(当前图) | `(at-bim:dwg-to-ifc-ui)` | 当前 DWG 一键转 IFC，自动 TCH/T3 |
| BIM → DWG文件→IFC | `(at-bim:dwg-file-to-ifc-ui)` | 选择外部 DWG，AccoreConsole 转 DXF 后导入 |
| BIM → 批量 DWG/DXF→IFC | `(at-bim:batch-dir-ui)` | 输入目录，批量转换 |
| BIM → 墙体材料层 | `(at-bim:wall-layers-ui)` | 输入 `C30:200,XPS:50` 配置多层墙 |
| BIM → 导出 IFC | `(at-bim:export-ifc-ui)` | 把现有 BIM 模型导出 IFC |

## 数据模型（构件）

```lisp
(("VERSION" . 1)
 ("ID" . "W-L1-0007")
 ("CLASS" . "WALL")
 ("TYPE" . "WALL-200")
 ("LEVEL" . "L1")
 ("PARAMS" ("PTS" (0.0 0.0) (3000.0 0.0))
           ("TH" . 200.0) ("H" . 3000.0) ("Z" . 0.0))
 ("PSET" ("IsExternal" . T) ("FireRating" . "2h")))
```

参数存实体扩展字典（键 `ATBIM-ELEM`），索引存 XData（APPID `ATBIM`）。状态数据用
图形扩展字典（键 `ATBIM-PROJ`，经 `namedobjdict`）。

## 安装

在 CAD 命令行执行：

```
@I at-bim
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-bim.lsp` | M0 基础设施 |
| `geom.lsp` | 轮廓偏移 / 面积 / 拉伸成实体 / 图层 |
| `wall.lsp` | M1-1 墙建模 |
| `opening.lsp` | M1-5 门窗洞口 |
| `elem.lsp` | M1-2/3/4/7 柱/梁/板/楼梯 + 楼地面（FLOOR） |
| `recog-wall.lsp` | M2-1 双线识别墙 |
| `recog-stru.lsp` | M2-2/3 柱梁轴网与门窗块识别 |
| `pset.lsp` | M3-1/2 属性集与类型模板 |
| `json-in.lsp` | M3-4 JSON 导入 |
| `elev.lsp` | M2-5 立面/剖面 |
| `clip.lsp` | M4-2 显示范围框 |
| `rebar.lsp` | M4-4 3D 钢筋 |
| `mep.lsp` | M4-5 管线与设备 |
| `material.lsp` | M4-7 材质 |
| `level.lsp` | M2-5 楼层 + M4-1 显隐 + 楼层对齐点 |
| `check.lsp` | M2-7 自检 + M4-3 碰撞 |
| `io.lsp` | M2-3 平面重绘 + M3-3/4/6 明细表/JSON/IFC |
| `ifc-write.lsp` | IFC4 写出基座：值格式化 / 实体行 / 文件头尾 / GUID / 转义 |
| `ifc-core.lsp` | IFC4 模型结构：单位 / 上下文 / 多楼层 / placement / 轮廓 / 构件 / 洞口 / 空间 / PSet |
| `dxf.lsp` | M6 天正 DXF 扫描、TCH_* 解析、自动楼层、墙/柱/洞/房间导入 |
| `dxf-t3.lsp` | T3 导出 DXF 的 WALL 双线识别（补齐南北向墙） |
| `dwg.lsp` | 当前/外部 DWG → DXFOUT/AccoreConsole → TCH/T3 自动导入 → IFC 一键流程 |
| `PLAN.md` | 开发计划（里程碑、功能清单、风险、排期） |
| `IFC-PLAN.md` | IFC 生成专项计划（数据流 / 映射 / 验收 / P0-P2） |
| `ARCH-DXF-ANALYSIS.md` | 真实图纸 `arch.dxf` 分析报告与导入结果 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.5.7
- 分类: 建筑工程
- 网站: http://atlisp.cn
