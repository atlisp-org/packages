# at-bim IFC 生成计划（2026-12-07）

> 适用对象：`at-bim` 的 IFC4 导出链，以及由真实天正 DXF（`arch.dxf`）导入的模型。
> 目标：**在 CAD 内一键把 BIM 构件写成 IFC4**，能被 IfcOpenShell / Revit /
> Navisworks / BlenderBIM 打开，并保留楼层、构件、洞口、房间、属性与工程量。
>
> 现状：P0 已在 `ifc-write.lsp` + `ifc-core.lsp` + `io.lsp` 落地，并用
> IfcOpenShell 的 schema + EXPRESS 双校验跑通；本文件补齐 DXF 导入后的 IFC
> 约定，以及 P1/P2 的扩展路线。
>
> v0.4.3 起增加 `dwg.lsp`：当前 DWG 经 `DXFOUT`、外部 DWG 经 `AccoreConsole` →
> TCH/T3 自动导入 → 楼地面 → IFC4 一键流程；v0.4.4 补 T3 通用柱与标准
> `IfcElementQuantity`，v0.4.5 补 T3 门窗块自动开洞，v0.4.6 补
> `IfcDoorType`/`IfcWindowType`，v0.4.8 补 T3 共线墙缺口推断洞口，v0.5.0 补
> 墙体 `IfcMaterialLayerSet`，v0.5.8 补 T3 弧墙/ROOM 房间/批量转换与图层材质，
> v0.6.0 补 MEP（PIPE/DUCT/CABLE/TRAY/LIGHT）DXF 导入。导出主体仍是本文件的
> LData → IFC 映射。

## 1. 范围与非目标

### 1.1 做

- `IfcProject` → `IfcSite` → `IfcBuilding` → `IfcBuildingStorey` 多楼层；
- 墙 `IfcWall`、柱 `IfcColumn`、梁 `IfcBeam`、板 `IfcSlab`、楼梯 `IfcStair`；
- 门 `IfcDoor`、窗 `IfcWindow`、洞口 `IfcOpeningElement` + `IfcRelVoidsElement`；
- 房间 `IfcSpace`（面积/净高/名称）；
- `IfcPropertySet`（`Pset_AtBim`）+ 标准 `IfcElementQuantity`（Qto）；
- `IfcRelContainedInSpatialStructure`、`IfcRelAggregates`、`IfcRelFillsElement`、
  `IfcRelAssociatesMaterial`；
- 按类型着色 `IfcStyledItem`；
- DXF 导入模型的测量原点 → `IfcSite` placement（保持大地坐标对应）。

### 1.2 不做

- 不做完整 IFC4 认证、不做 B-rep 内核（几何交给 ACIS）；
- 不做族编辑器、不做渲染级材质/光照、不做多层协同/权限；
- 不承诺 Revit 里可编辑参数化族（导出的是几何 + 属性）。

## 2. 端到端数据流

```
arch.dxf ──► at-bim:dxf-scan ──► TCH_* 解析
                                   │
          ┌────────────────────────┼────────────────────────┐
          ▼                        ▼                        ▼
       TCH_ELEVATION          TCH_WALL/COLUMN/OPENING    TCH_SPACE
       Y 带 + 标高链           墙/柱/洞口                 房间
          │                        │                        │
          └────────► 项目 LEVELS / ORIGIN ◄────────────────┘
                                   │
                                   ▼
                    at-bim 构件（3DSOLID / LWPOLYLINE + LData）
                                   │
                                   ▼
                    at-bim:ai-export-ifc（LISP 直写 IFC4）
                                   │
                    ┌──────────────┼──────────────┐
                    ▼              ▼              ▼
              IfcOpenShell     Revit/Navisworks   3d-viewer
              schema/EXPRESS   打开/浏览          按类型上色
```

关键点：**导出只读 LData，不反推 ACIS**。这样同一份参数可以反复导出，
GUID 稳定，几何与参数失同步时能在 `at-bim:ai-sync` 里被发现。

## 3. 坐标、单位、原点

| 项 | 约定 |
|---|---|
| 内部单位 | mm（与国内建筑制图一致） |
| IFC 单位 | m / m² / m³ / rad（`IfcSIUnit`） |
| 测量原点 | 项目 `ORIGIN = (x y)` mm；默认取全局构件包围盒左下角 |
| 楼层对齐 | 默认 `ALIGN-MODE=AUTO`：柱心/墙轴线/门窗洞口投票求各层与参考层（柱最多）的平移量，按同一结构栅格叠层；`NONE` 保留旧带下限行为；历史模型可用 `ai-level-align-fix` 重对齐；7 层只靠 Z 标高区分（arch.dxf 实测 95 × 47 × 26 m） |
| 几何坐标 | 导入时全部减去 `ORIGIN` + 本层带偏移，模型落在局部 0～100m 范围 |
| 大地坐标 | 导出时把 `ORIGIN` 写进 `IfcSite` 的 `IfcLocalPlacement`，模型可回到原测量坐标 |
| 标高 | 楼层 `IfcBuildingStorey.Elevation` 用 mm→m；构件 `ObjectPlacement` 相对楼层底面 |

> 不做原点平移的模型（手工绘制、坐标接近 0）保持 `ORIGIN=nil`，
> `IfcSite` 放在 `(0,0,0)`，行为与旧版一致。

## 4. 楼层与空间结构

### 4.1 楼层识别（DXF）

1. 墙/柱/洞口/房间的 Y 坐标排序，相邻差 > 8,000mm 切带；
2. 只保留含墙的带（立/剖面/详图自动排除）；
3. 每带内 `TCH_ELEVATION` 归一化到 0.1m 计数；
4. 首层取带内最常见负标高，其后逐层取“高 2.5～4.6m、最接近 3.6m、
   次数多”的标高；
5. 生成 `(ID 名称 标高 层高)`，写入项目 `LEVELS`。

### 4.2 IFC 空间结构

```
IfcProject
 └ IfcSite            placement = ORIGIN
    └ IfcBuilding
       ├ IfcBuildingStorey B1  (-3.9m)
       ├ IfcBuildingStorey L1  ( 0.0m)
       ├ ...
       └ IfcBuildingStorey RF  (18.3m)
```

- 每层构件在 `IfcRelContainedInSpatialStructure` 里归属楼层；
- 房间 `IfcSpace` 同样归属楼层，`CompositionType=.ELEMENT.`、
  `PredefinedType=.INTERNAL.`；
- 楼层之间用 `IfcRelAggregates` 聚合到建筑，建筑聚合到场地。

## 5. 构件映射

| at-bim CLASS | IFC 实体 | 几何 | 关键属性 |
|---|---|---|---|
| WALL | `IfcWall` | 底面轮廓 + 竖向拉伸 | `Pset_AtBim`: Source/TianzhengHandle/FireRating/IsExternal |
| COLUMN | `IfcColumn` | 矩形/异形轮廓 + 拉伸 | Source、Qto |
| BEAM | `IfcBeam` | 矩形截面沿走向拉伸 | B/H/Qto |
| SLAB | `IfcSlab` | 闭合边界 + 板厚（结构板） | TH、Qto |
| FLOOR | `IfcSlab` `.FLOOR.` | 闭合边界 + 面层厚度（楼地面） | FloorTop、Thickness、RoomName/RoomArea（按房间时） |
| STAIR | `IfcStair` | 真实踏步侧面轮廓沿梯段宽拉伸 | STEPS/RISE |
| DOOR | `IfcDoor` | 洞口填充体 | TypeMark、Width、Height、FireRating |
| WINDOW | `IfcWindow` | 洞口填充体 | TypeMark、Width、Height |
| OPENING | `IfcOpeningElement` | 墙厚+2×10mm 贯穿体 | 挂 `IfcRelVoidsElement` |
| SPACE | `IfcSpace` | 面积/周长反算矩形（占位） | RoomName、RoomArea、RoomHeight |
| PIPE | `IfcPipeSegment` | `IfcSweptDiskSolid` 分段 | D、Qto、SourceLayer |
| DUCT | `IfcDuctSegment` | 圆管近似（后续矩形） | D、系统 PSet |
| CABLE | `IfcCableSegment` | 小圆管近似 | D、系统 PSet |
| TRAY | `IfcCableCarrierSegment` | 圆管/桥架近似 | D、系统 PSet |
| LIGHT | `IfcLightFixture` | 设备占位盒 | 类型/系统 |
| EQUIPMENT | `IfcFurnishingElement` | 图块包围盒拉伸 | Qto |

### 5.1 洞口与门窗

```
IfcWall ──IfcRelVoidsElement──► IfcOpeningElement
IfcOpeningElement ──IfcRelFillsElement──► IfcDoor / IfcWindow
```

- 洞口参数存墙 LData 的 `OPENINGS`（ID/KIND/PT/W/H/SILL/PSET）；
- 导出时用 `at-bim:opening-box` 重建洞口体，不依赖临时实体；
- 门窗的 `TypeMark`/`FireRating` 从 DXF 组码 302 解析：
  `M1123`、`C2424`、`FM乙1123` 等；`FM`/甲/乙/丙 → `FireRating=FIRE`。

### 5.2 房间

- DXF 的 `TCH_SPACE` 只有中心/面积/周长；at-bim 用
  `w,d = (P ± sqrt(P²-16A))/4` 反算轴对齐矩形；
- 矩形只作 **占位轮廓**，用于面积、体积、空间归属和查看器定位；
- 真实房间边界在 P1 从 T3 的墙内环/房间边界识别后替换。

## 6. 属性集（Pset）

### 6.1 内置 `Pset_AtBim`

每个构件至少写：

| 属性 | 来源 |
|---|---|
| ElementId | 构件 ID（`W-L1-0007`） |
| ElementType | 类型（`WALL-200`） |
| Level | 楼层 ID |
| Source | `TCH_WALL` / `TCH_COLUMN` / 手工 |
| TianzhengHandle | DXF 句柄（可追溯） |
| FireRating / IsExternal … | 用户 PSet / 类型模板 |
| RoomName / RoomArea / RoomHeight | `SPACE` 专用 |

### 6.2 传感器与数字孪生

- `at-bim:ai-sensor pt kind` → `IfcSensor`（TEMP/HUMIDITY/CO2/PM25/SMOKE/MOTION/WATER/LIGHT/PRESSURE）
- PSet：`SensorType` / `Unit` / `AssetID`
- 所有构件导出时自动补 `AssetID`（`ATBIM-<构件ID>`，回写 LData，跨次导出稳定）
- `at-bim:ai-export-twin path` 输出资产清单 JSON，供 3d-viewer「孪生」面板 /
  `tg306/python/tg306_twin.py` 导入台账；查看器按 `Pset.AssetID` 映射遥测与进度

### 6.3 工程量

`at-bim:qto-of` 生成：

- `Area`（m²，按 OUTLINE 鞋带公式，扣内环）；
- `Volume`（m³，优先 `vla-get-Volume`；管线/设备/空间按参数算）；
- `Length`（mm，墙/梁/管线；写 IFC Qto 时转 m）；
- `Weight`（kg，按材质密度估算）。

> 已同时写成标准 `IfcElementQuantity`（`Qto_AtBimBaseQuantities`）+
> `IfcRelDefinesByProperties`；`Pset_AtBim` 保留原值以兼容现有查看器。

## 7. IFC4 写出细节（已实现）

| 细节 | 做法 |
|---|---|
| 文件编码 | 全 ASCII；中文转 `\X2\XXXX\X0\`（UTF-16 码元） |
| 数字格式 | mm→m，`ifc-num` 强制小数点（`DIMZIN` 陷阱） |
| GUID | 22 字符 base64，首字符压到 `0..3`；按构件 ID 回写 LData，多次导出稳定 |
| 轮廓 | 2D `IfcCartesianPoint` + `IfcPolyline`，避免 WR1 |
| 内部环 | `IfcArbitraryProfileDefWithVoids`（墙环） |
| 单位 | `IfcUnitAssignment`（m / m² / m³ / rad） |
| OwnerHistory | `ChangeAction=.NOCHANGE.` |
| 颜色 | sRGB→线性，按类型写 `IfcStyledItem` |
| 校验 | `at-bim:ifc-validate`（头/尾/实体数/纯 ASCII）+ `ifc-refs`（引用完整性） |

## 8. 路线图

### P0（已完成，2026-12-07）

- [x] DXF 扫描 + TCH_WALL/COLUMN/OPENING/SPACE/ELEVATION 解析；
- [x] 自动楼层（Y 带 + 标高链）；
- [x] 测量原点平移 + `IfcSite` placement；
- [x] 墙/柱/洞口/房间导入 at-bim；
- [x] `IfcSpace`（`IfcSpace` + RoomArea/RoomHeight/RoomName）；
- [x] 洞口 PSet（TypeMark/Width/Height/FireRating）；
- [x] IFC 导出读项目 `ORIGIN`；
- [x] 报告/冒烟入口（`ai-dxf-report` / `ai-import-dxf`）；
- [x] 分批导入：`LIMIT` / `LEVEL`（50 个构件约 18s，全量 1,151 墙建议按层导入）。

**验收**：对 `arch.dxf` 运行 `ai-dxf-report` 得到 7 层、1,151 墙、370 柱、
758 洞（480 可挂）、344 房间；导入后 `ai-export-ifc` 生成多楼层 IFC，
IfcOpenShell schema + EXPRESS 0 error，实体数与 JSON/明细表一致。

已实测（2026-12-07，ZWCAD 24.1s）：
- **全量**：`arch.dxf` 主体 1,151 墙 / 370 柱 / 479 洞口 / 344 房间；
  `arch_t3.dxf` 补入 1,269 面南北向墙；最终 **2,420 面墙**，
  IFC **117,489 实体 / 6.4 MB**，schema **0 error**、EXPRESS **0 error**、
  引用 **0 悬空**；7 层标高 -3.9 / 0 / 3.6 / 7.5 / 11.1 / 14.7 / 18.3；
  查看器尺寸 **95.17 × 26.10 × 47.61 m**（three.js X × 高度 × 进深）；
  门 108 + 窗 371 = 479 个填充体；
- **分层**：L3 单层 283 墙 / 54 柱 / 115 洞口 / 91 房间，导入约 25s；
- **冒烟**：`LIMIT 50` → IFC 5,825 实体，0 schema/EXPRESS 错误；
- `IfcSpace` 通过 `IfcRelAggregates` 聚合到楼层，`Decomposes` 正确；
- 门窗 PSet 去重后 `IfcPropertySet.UniquePropertyNames` 通过。

### P1（下一步，≈24h）

- [x] **竖向墙（T3）**：`at-bim:ai-import-dxf-t3` 支持天正 **T3 导出/炸开**
      后的 WALL 图层 LINE/LWPOLYLINE；`REFERENCE` 限制参考楼层带、`MODE`
      可只补 VERTICAL/HORIZONTAL；`arch_t3.dxf` 实测补入 **1,269 面南北墙**，
      合并后 2,420 面墙，已发布 `bim.atlisp.cn`；
- [ ] 竖向墙推断（无 T3 时）：`("INFER-VERTICAL" . T)` 从同 X 的洞口+零长度
      节点推断，结果标记 `Source=TCH_INFERRED`，不混入正式墙；
- [x] 真实房间边界：T3 `ROOM/房间` 图层闭合多段线 → `ai-space-pts`（v0.5.8）；
      TCH_SPACE 仍用矩形占位，墙体环路自动恢复待做；
- [x] `IfcElementQuantity`：Area/Volume/Length/Weight 写成标准
      `IfcElementQuantity` + `IfcRelDefinesByProperties`（v0.4.6）；
- [x] 材料层：墙体 `IfcMaterialLayerSet`（材质 + 墙厚，单层，v0.5.0）；
      v0.5.2 支持 `ai-set-wall-layers` 手配多层（C30 200 + XPS 50）；
      工程做法表自动提取待做；
- [x] 门窗类型库：按 `TypeMark` 生成 `IfcDoorType`/`IfcWindowType` + `IfcRelDefinesByType`（v0.4.6）。

### P2（≈32h）

- [ ] IFC4x3 / georeference：`IfcSite.RefLatitude/RefLongitude/RefElevation`，
      项目 `ORIGIN` 与测量坐标系统一；
- [ ] 多专业：给排水/暖通/电气图层映射到 `IfcPipeSegment`/`IfcDuctSegment`/
      `IfcCableCarrierSegment`；
- [ ] 立/剖面 IFC 表达（`IfcSectionedSpine` / 2D 表达）；
- [ ] 与 3d-viewer / MCP 工具联动：`bim_export_ifc` 支持 `origin`、`spaces`、
      `infer_vertical` 参数；
- [ ] 多 CAD 矩阵：AutoCAD 2024 / GStarCAD 2025 / BricsCAD V24 实测。

## 9. 验收清单

1. `ifcopenshell.validate(file)` → 0 error；
2. `ifcopenshell.geom` 能读出每个构件（含 `IfcSpace`）；
3. 构件数与明细表/JSON 一致（按类型分别断言）；
4. 楼层归属正确（`IfcRelContainedInSpatialStructure`）；
5. 洞口关系正确（`IfcRelVoidsElement` 数量 = 门窗数）；
6. 同一模型二次导出 GUID 不变；
7. 文件纯 ASCII；
8. Revit / Navisworks / BlenderBIM 任选其一目测打开。

## 10. 风险

| # | 风险 | 对策 |
|---|---|---|
| R1 | DXF 竖向墙缺失 | P1 T3/竖向推断；报告明确 `skipped-walls` |
| R2 | 中文编码 | 全 ASCII 导入名，项目名/房间名手工补；IFC `\X2\` |
| R3 | 大坐标精度 | 测量原点 + 局部几何 + `IfcSite` placement |
| R4 | 大量布尔开洞慢 | 分批/UNDO 包住；同墙多洞可并集后一次扣减 |
| R5 | 房间占位矩形误导 | PSet 标 `Source=TCH_SPACE`；P1 替换真实边界 |
| R6 | IFC 子集被误认为完整 BIM | 文档明确 non-goals；导出报告列未支持项 |

## 11. 命令与 AI 入口

```lisp
;; 先看
(at-bim:ai-dxf-report "C:/tmp/arch.dxf")

;; 导入（全部）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" nil)

;; 只导入前 50 个做冒烟
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("LIMIT" . 50)))

;; 分层批量导入（推荐：1151 段墙一次建完较慢，按层 100～300 个更稳）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("LEVEL" . "L3")))

;; 只分析不建
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("DRY" . T)))

;; 覆盖楼层/原点
(at-bim:ai-import-dxf "C:/tmp/arch.dxf"
  '(("LEVELS" ("B1" "B1" -3900.0 3900.0) ("L1" "L1" 0.0 3600.0))
    ("ORIGIN" 5138533.0 -612032.0)))

;; 导出 IFC（自动读项目 ORIGIN）
(at-bim:ai-export-ifc "C:/tmp/arch.ifc")
```

MCP 侧建议新增/扩展工具参数：`bim_import_dxf(path, dry, limit, infer_vertical)`、
`bim_export_ifc(path, spaces, origin)`；`agent/bim-exporter` 改为调用
`at-bim:ai-export-ifc`，不再让 LLM 拼 IFC 文本。

**在线查看**：`arch.dxf` 全量模型已发布到
<https://bim.atlisp.cn/?model=arch>（`models/arch.ifc`，7 层 / 4 类构件，
95 × 47 × 26 m；gzip 后约 0.82 MB）。
