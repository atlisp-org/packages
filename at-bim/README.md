# at-bim - @lisp BIM

BIM 三维建模：由二维图生成带语义的墙 / 柱 / 梁 / 板 / 门窗 / 楼梯，支持楼层、
属性集、工程量与 IFC 导出。

> **状态：M0-M4 完成，M5 本地预检通过（先行版待上传、三平台矩阵待实测）+ M6 天正 DXF 导入 + 楼地面/楼层对齐 + DWG 一键转 IFC（v0.8.0）**
> 完整开发计划见 [PLAN.md](PLAN.md)，IFC 专项计划见 [IFC-PLAN.md](IFC-PLAN.md)，
> 真实图纸分析见 [ARCH-DXF-ANALYSIS.md](ARCH-DXF-ANALYSIS.md)，
> .51 多专业 DWG 分析见 [ANALYSIS-51-2026-12-11.md](ANALYSIS-51-2026-12-11.md)。
> 已打通「画构件 / 天正 DXF 导入 → 楼层 → 明细表/JSON → IFC4」闭环，
> IFC 用 IfcOpenShell 的 schema + EXPRESS 规则双校验 0 error。
> 已在 ZWCAD 24.1s 双机实测；AutoCAD / GStarCAD / BricsCAD 矩阵待补，故先发先行版。
> 三平台可用 `(at-bim:ai-compat)` 一键跑核心链路自测并回填 PLAN.md §7.1。
>
> **已定方向**：包名 `at-bim`；IFC 由 LISP 直写（移植 `tg306` 的 IFC4 导出器）；
> 内部单位 mm、导出转 m；对 `at-arch` 软依赖；tg306 只复用通用部分
> （IFC 构造、柱梁轴线识别、BOM、碰撞骨架）。

## 基本信息

| 字段 | 值 |
|------|-----|
| 包名 | `at-bim` |
| 全名 | @lisp BIM |
| 版本 | 0.8.0 |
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
(princ (at-bim:ai-bom))                                             ; BOM 工程量清单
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
| `at-bim:ai-wall-from-lines ents h z opts` | 成对平行线 → 墙：自动取公共重叠段、间距作墙厚（`ents` 支持 ename 列表或选择集） |
| `at-bim:wall-from-lines-ui` | 交互：框选双线墙批量识别（菜单「BIM → 双线识别墙」） |
| `at-bim:ai-plan level` | 按参数重绘该层轮廓到 `BIM-PLAN` 图层（不依赖 ACIS 投影） |
| `at-bim:level-add` / `ai-level-list` | 楼层增改与查看（ID/名称/标高/层高） |
| `at-bim:ai-level-visibility level` | 只显示某层构件（`level` 为 nil 恢复全部） |
| `at-bim:ai-level-copy from to dz` | 标准层复制：源层构件复制到目标层并抬高 `dz`，重新编号、洞口随墙 |
| `at-bim:level-copy-ui` | 交互：输入源/目标楼层与标高差 |
| `at-bim:level-align-get` / `level-align-set` | 读取/设置某层对齐点（局部坐标 `(x y)`） |
| `at-bim:ai-level-align-auto level mode` | 自动设对齐点：`GRID`（默认，结构栅格投票）/ `COLUMNS` / `WALLS` / `SPACES` / `ALL`（后四种为旧包围盒中心） |
| `at-bim:ai-level-align-grid level` | 只用结构栅格（柱心/墙轴线/门窗洞口）逐层比对参考层，设置对齐点 |
| `at-bim:ai-level-align-fix level` | 栅格对齐并立即平移，返回移动构件数（一键修上下层错位） |
| `at-bim:ai-level-align-apply target level` | 把各层按各自对齐点平移到 `target`（默认 `(0 0)`），`level` 非 nil 时只处理该层；同步更新构件参数/轮廓/洞口 |
| `at-bim:level-align-ui` / `level-align-auto-ui` | 交互：拾取对齐点 / 自动设对齐点（菜单「BIM → 定义对齐点 / 自动对齐点」） |
| `at-bim:ai-sync` | 模型自检：非实体 / 无参数 / 无轮廓 / 体积异常 |
| `at-bim:ai-clash level` | 同层构件包围盒碰撞粗检（扫描线，最多列 10 对） |

### 楼层对齐点（结构栅格）

上下层对不齐的根因：旧逻辑「每层减本层 Y 带下限」假设各层图纸在带内的相对
位置一致，实际各层外轮廓/内容不同，`arch.dxf` 实测带下限与真实结构栅格相差
**3.4～11.5 m**。v0.6.0 起导入默认 `ALIGN-MODE=AUTO`：用柱心（权重 3）、
墙/梁轴线（2，按长度放大）、门窗洞口（1）做一维偏移投票，参考层取柱最多的一层，票数最高
且吻合率 ≥25% 才采用；某轴吻合不足时该轴退回旧带下限。3 层实测求解约 1.3 s。

`ALIGN` 存在楼层数据的 `("ALIGN" x y)` 中，是**当前模型局部坐标**里的对齐点。
新导入的模型已按栅格对齐，`ALIGN` 初始为 `(0 0)`；历史模型或手工挪动后可以：

1. `at-bim:ai-level-align-fix nil` 一键用栅格重新对齐并平移（推荐）；
2. 或 `at-bim:ai-level-align-grid` 只设置对齐点，再用 `ai-level-align-apply` 应用；
3. 精确到某个人工基准点时，用 `level-align-ui` 在每层平面拾取同一物理点
   （轴线交点/角点），再 `ai-level-align-apply '(0 0) nil`，实体会一起移动，
   墙上的 `OPENINGS`、`OUTLINE`/`INNER`、柱/板/房间参数同步更新。

自动模式是辅助：柱网/外轮廓逐层不同（地下室、屋面）时会按多数结构线投票，
仍建议导入后目视核对一次。

导入时也可以直接给每层对齐点，坐标系为**源 DXF 世界坐标**：

```lisp
;; 默认 AUTO：按柱/墙/洞口栅格自动逐层对齐（推荐）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" nil)

;; 旧行为：各层减本层 Y 带下限（历史模型补墙时保持坐标一致）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("ALIGN-MODE" . "NONE")))

;; 显式逐层对齐：ALIGNS 可按楼层 ID，也可按 PLAN 顺序给平行表
(at-bim:ai-import-dxf "C:/tmp/arch.dxf"
  '(("ALIGNS" . (("B1" 5188283.0 -588450.0)
                 ("L1" 5188980.0 -528010.0)))))

;; 或使用旧包围盒中心模式（GRID/AUTO 已是默认）
(at-bim:ai-import-dxf "C:/tmp/arch.dxf" '(("ALIGN-MODE" . "WALLS")))
```

T3 导入同样支持 `("ALIGNS" ...)` / `("ALIGN-MODE" ...)`；默认 AUTO 时 T3 本带
会先与参考 TCH 带的栅格求偏移，再套用参考带的逐层对齐，补入的南北墙和 TCH
主体不会整体错位。给历史（NONE 导入）模型补 T3 时显式传 `ALIGN-MODE=NONE`，
或补完跑一次 `at-bim:ai-level-align-fix nil`。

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
| `at-bim:ai-map-materials sel mapping opts` | SU/BIM 材质→CAD 图层/颜色/填充映射：按 `MATERIAL` 或源图层名匹配，闭合曲线建 ANSI 填充（幂等），BIM 构件回写 `MAT-LAYER`/`MAT-HATCH` |
| `at-bim:ai-space-views space origin opts` | 简单空间→平立剖：生成归一化平面、四向立面（背向墙面投影）与剖面示意到 `BIM-PLAN`/`BIM-ELEV`/`BIM-SECT` |
| `at-bim:ai-interop-selftest` | 协同导入自测（材质映射 + 空间平立剖，自动清理） |
| `at-bim:clip-box-ui` / `rebar-ui` / `pipe-ui` / `equipment-ui` / `material-ui` / `map-materials-ui` / `space-views-ui` | 交互入口 |

实测：墙+柱+梁+管+设备 5 个构件 → IFC 142 实体、0 schema/EXPRESS 错误，
含 `IfcPipeSegment` / `IfcFurnishingElement` / `IfcMaterial`；梁 132 个钢筋图元、柱 68 个。

> 日照：`lib/src/sun` 只有文档没有实现，暂未做。

## 已实现（M4-5b：传感器 / 数字孪生清单）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-sensor pt kind opts` | 在指定点放传感器（小方块），`kind` 取 `TEMP/HUMIDITY/CO2/PM25/SMOKE/MOTION/WATER/LIGHT/PRESSURE` |
| `at-bim:sensor-ui` | 交互放置（菜单「BIM → 放置传感器」） |
| `at-bim:ai-export-twin path` | 导出数字孪生清单 JSON（资产台账），供 `3d-viewer` 孪生面板 / `tg306_twin.py` 使用 |
| `at-bim:ensure-asset-id en data` | 取/生成稳定资产 ID（`ATBIM-<构件ID>`），回写 LData |

- 传感器写 PSet：`SensorType` / `Unit` / `AssetID`，IFC 导出为 `IfcSensor`
  （`TEMP→TEMPERATURESENSOR`、`CO2→CO2SENSOR`、`SMOKE→SMOKESENSOR`、`PM25→IONCONCENTRATIONSENSOR`…）
- **所有构件**导出时自动补 `AssetID`（`ATBIM-W-L1-0001` 这种），
  `3d-viewer` 的「孪生」按钮就是按 `Pset.AssetID` 把遥测/进度映射到构件的
- 孪生清单格式：`{"format":"at-bim/twin/1","project":…,"assets":[{asset_id,name,class,type,level,storey,elevation,space,props}]}`

实测：墙面+柱+设备+3 个传感器 → IFC 255 实体、0 error；`IfcSensor` 的
PredefinedType 分别为 TEMPERATURESENSOR/CO2SENSOR/SMOKESENSOR；
3d-viewer 加载后 `noAsset=0`、传感器按 `#9b5de5` 上色。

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
| `at-bim:ai-recognize-beams sel level z` | 梁：平行线对（间距=梁宽，按角度分组配对，先去重线再合并共线梁段）+ 梁号文字（`KL1(1) 300x600` 解析截面） |
| `at-bim:ai-recognize-grids sel` | 轴网：长直线按角度分水平/垂直，返回 `(水平线表 垂直线表)` |
| `at-bim:ai-recognize-openings sel level` | 门窗块：按块包围盒取宽高，找最近的墙开洞 |
| `at-bim:ai-recognize-all sel level h` | 一键识别四类，返回汇总（旧返回字符串不变），证据汇总到 `at-bim:recog-evidence` |
| `at-bim:ai-recognize-report sel level h opts` | 只读识别报告：返回 `counts/objects/confidence/review_items`（alist，schema `atlisp.bim-recognize-report.v1`），低置信/冲突项（门窗未落墙、梁无编号、轴网缺轴号等）进入 `review_items`，不改图元；`opts` 可传 `threshold`/`include-detail`/`z` |
| `at-bim:recog-evidence [kind]` | 读取最近识别的证据记录（命中依据 `basis`、置信度 `confidence`、源图元 `source_handles`、`reviews`），`kind` 为 `COLUMN/BEAM/GRID/OPENING` 或省略取全部 |
| `at-bim:analyze-columns/beams/grids/openings` | 上述入口共用的只读候选分析，返回带证据/置信度/复核项的记录表，不生成图元 |
| `at-bim:line-cache ents angle-tol` | 提取 LINE 信息并按方向角分组缓存（移植 tg306 `bim:line-cache` 内核） |
| `at-bim:unique-lines ents tol` | LINE 端点去重（忽略方向），避免重复线重复配对 |
| `at-bim:recognize-highlight sel` | 识别结果高亮：已配对梁线→绿(3)，未配对→红(1)，返回 `(配对 未配对 总计)` |
| `at-bim:recognize-highlight-reset sel` | 清除高亮：梁线颜色恢复随层(256)，返回恢复条数 |
| `at-bim:recognize-*-ui` | 交互入口（菜单「BIM → 识别柱/梁/轴网/门窗/一键识别/高亮识别结果/清除识别高亮」） |

识别配置集中在 `at-bim:recog-config`（图层通配符、文字匹配、尺寸范围、搜索半径、
复核阈值 `REVIEW-THRESHOLD`），需要适配别的出图习惯时改这一处。

识别证据与低置信复核：`ai-recognize-columns/beams/grids/openings` 在保持原返回值
（ename 列表/轴网线表/洞口 ID 列表）不变的前提下，把每个候选的命中依据 `basis`、
置信度 `confidence`、源图元句柄 `source_handles` 与 `reviews` 写入
`(at-bim:recog-evidence kind)`；`ai-recognize-report` 为只读汇总（不生成/修改图元），
返回 `counts/objects/confidence/review_items`，`confidence` 含 overall 与 by_type
的 count/avg/min/low，低置信（默认 < 0.7）及冲突（门窗未落墙、梁无编号/截面文字、
柱缺文字、轴网缺轴号）进入 `review_items`。离线静态验证（无需 CAD）：
`python3 at-bim/scripts/test_recog_report.py`；真机回读待验证。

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
| `at-bim:ai-bom` / `ai-bom-csv path` | BOM 工程量清单（楼层/类别/规格/截面/数量/单量/总量，TSV/CSV；tg306 BOM 模板移植） |
| `at-bim:ifc-stair-entity` | 楼梯用真实踏步侧面轮廓沿梯段宽拉伸（不是包围盒） |
| `at-bim:ifc-qto` / `ifc-relqto` | 真正的 `IfcElementQuantity` + `IfcQuantityLength/Area/Volume/Weight` |
| `at-bim:ifc-door-window-type` | 按 `TypeMark` 生成 `IfcDoorType` / `IfcWindowType`，并挂 `IfcRelDefinesByType` |
| `at-bim:ifc-material-layerset` | 墙体 `IfcMaterialLayerSet` + `IfcMaterialLayerSetUsage`（C30 + 墙厚） |

> 三方（at-bim / tg306 / 3d-viewer）统一约定见 `../../3d-viewer/docs/ifc-contract.md`。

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
  ("ALIGN-MODE" . "AUTO") ; AUTO/GRID(默认，结构栅格投票)/NONE(旧带下限)/COLUMNS/WALLS/ALL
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

## 已实现（楼层上下按 1-建筑.dwg 柱网对齐）

新增 `scripts/align_architecture_storeys.py`：从 `1-建筑.dwg` 导出的 TCH DXF
（`arch.dxf`）读取 `TCH_COLUMN`，按层匹配 IFC 柱网，直接平移
`IfcBuildingStorey.ObjectPlacement`，整层墙/柱/门窗/房间一起移动。

```bash
python3 scripts/align_architecture_storeys.py \
  --ref arch.dxf \
  --source-ifc ../3d-viewer/models/arch.ifc \
  --ifc ../3d-viewer/models/arch.ifc \
        ../3d-viewer/models/arch-mep.ifc \
        ../3d-viewer/models/architecture.ifc \
        ../3d-viewer/models/plumbing.ifc \
        ../3d-viewer/models/hvac.ifc \
        ../3d-viewer/models/electrical.ifc
```

柱网对齐的校正量（历史）：

- B1：0
- L1/L2：-0.14 m
- L3/L4/L5：-1.91 m
- RF：-0.19 m

柱网残差中位数约 3 mm。

## 已实现（M10-11：按 1-建筑.dwg 的 IFC 对齐点对齐）

`1-建筑.dwg` 每层平面里有一个同名块「对齐点」（圆 + 文字 `IFC对齐点`），
插入点就是该层的 IFC 对齐基准，7 个点对应 B1/L1-L5/RF。用
`scripts/align_ifc_points.py` 读取这些点，并用柱网匹配把源图坐标换算到
当前 IFC 世界坐标，再平移各层 `IfcBuildingStorey`：

```bash
python3 scripts/align_ifc_points.py \
  --points arch-align-points.json \
  --ref-dxf arch.dxf \
  --ref-level L1 \
  --ifc ../3d-viewer/models/arch.ifc \
        ../3d-viewer/models/arch-mep.ifc \
        ../3d-viewer/models/architecture.ifc \
        ../3d-viewer/models/plumbing.ifc \
        ../3d-viewer/models/hvac.ifc \
        ../3d-viewer/models/electrical.ifc
```

本次点对齐结果（以 L1 点为共同目标）：

- B1：dx `+0.050 m`，dy `-4.961 m`（主轴 1-A 与 L1 重合；南侧保留外凸）
- L1/L2：0
- L3/L4/L5：dy `+0.050 m`
- RF：dy `+6.525 m`
- 柱网匹配残差：`0.000 m`

对齐点是**源图世界坐标**（mm），不是相对坐标；脚本用源图柱网和 IFC 柱心
匹配得到实际换算量，不依赖历史导入时的楼层带下限。若后续重新导出
`1-建筑.dwg` 并移动了对齐点，只需更新 `arch-align-points.json` 后重跑。

## 已实现（M10-12：暖通平面按 4-暖通.dwg 的对齐点更新）

`4-暖通.dwg` 的 23 张暖通平面（B1 通风/采暖，L1-L5 通风/空调/采暖/地热，
RF 空调）也各有一个「对齐点」块，位置是各平面自己的 1-A 轴交点。
`hvac-align-points.json` 按「层/系统」保存这些源图坐标；生成器用
`--hvac-points` 把每张平面自己的点映射到建筑同一个 1-A 世界点。

```bash
python3 scripts/build_multidiscipline_ifc.py \
  --arch ../3d-viewer/models/arch.ifc \
  --struct /tmp/opencode/dwg51/2-结构_t3.dxf \
  --plumb  /tmp/opencode/dwg51/3-给排水_orig.dxf \
  --hvac   /tmp/opencode/dwg51/4-暖通_t3.dxf \
  --elec   /tmp/opencode/dwg51/5-电_t3.dxf \
  --hvac-points hvac-align-points.json \
  --align-world 5144.6325973 -611.9572374 \
  --detail -o ../3d-viewer/models/arch-mep.ifc \
  --split-dir ../3d-viewer/models
```

本次更新后 `hvac.ifc` 的 23 个平面点全部映射到同一 1-A 目标；HVAC 不再按
源平面 bbox 中心/缩放定位。`arch-mep.ifc`、四专业拆分件已同步重建。

## 已实现（M10-13：电气平面按 5-电.dwg 的对齐点更新）

`5-电.dwg` 共 28 个「对齐点」：B1-L5 的自动报警/弱电/照明/动力各 4 个（24 个），
RF 的自动报警和配电各 1 个（其中「设备层配电平面图」已补入电气模型），
以及基础接地、屋面避雷 2 个特殊平面。`elec-align-points.json` 按「层/系统」
保存源图点；生成器用 `--elec-points` 将 26 张楼层平面映射到建筑同一个
1-A 世界点，采用 1:1 平移。基础接地/屋面避雷不是楼层平面，不写入楼层 IFC。

```bash
python3 scripts/build_multidiscipline_ifc.py \
  --arch ../3d-viewer/models/arch.ifc \
  --struct /tmp/opencode/dwg51/2-结构_t3.dxf \
  --plumb  /tmp/opencode/dwg51/3-给排水_orig.dxf \
  --hvac   /tmp/opencode/dwg51/4-暖通_t3.dxf \
  --elec   /tmp/opencode/dwg51/5-电_t3.dxf \
  --hvac-points hvac-align-points.json \
  --elec-points elec-align-points.json \
  --align-world 5144.6325973 -611.9572374 \
  --detail -o ../3d-viewer/models/arch-mep.ifc \
  --split-dir ../3d-viewer/models
```

## 已实现（M10-14：结构梁按 2-结构.dwg 的对齐点更新）

`2-结构.dwg` 共 19 个「对齐点」：顶板配筋图 6 个（B1-L5）、顶梁配筋图 6 个
（B1-L5）、框架柱/墙柱平面图 6 个（B1-L5）、基础柱平面 1 个。
`struct-align-points.json` 按「层/类型」保存；结构 IFC 只补 BEAM，因此取
`beam` 点的 6 张顶梁配筋图。生成器用 `--struct-points` 按「顶梁配筋图」
标题窗口裁切梁线，排除了原先混入的左侧板配筋图梁线和右侧柱图，并以
对齐点做 1:1 平移；结构梁由 850 根（含重复/缩放错误）修正为 636 根。

## 已实现（M10-15：给排水平面按 3-给排水.dwg 的对齐点更新）

`3-给排水.dwg` 找到 12 个「对齐点」，按两列平面（left/right）分布：
left 列为 B1、L1、L3、L4、L5、RF（L2 平面未找到点，坐标由 L3/L1
线性插值估算），right 列为 B1-L5；共 12 张楼层平面。
`plumb-align-points.json` 按「层/列」保存源图点；生成器用 `--plumb-points`
逐张平面裁切并映射到建筑同一个 1-A 世界点，改为按各层实际平面生成，
不再使用旧的 B1/TYP 双带和系统示意图。

完整重建命令：

```bash
python3 scripts/build_multidiscipline_ifc.py \
  --arch ../3d-viewer/models/arch.ifc \
  --struct /tmp/opencode/dwg51/2-结构_t3.dxf \
  --plumb  /tmp/opencode/dwg51/3-给排水_orig.dxf \
  --hvac   /tmp/opencode/dwg51/4-暖通_t3.dxf \
  --elec   /tmp/opencode/dwg51/5-电_t3.dxf \
  --hvac-points hvac-align-points.json \
  --elec-points elec-align-points.json \
  --struct-points struct-align-points.json \
  --plumb-points plumb-align-points.json \
  --align-world 5144.6325973 -611.9572374 \
  --detail -o ../3d-viewer/models/arch-mep.ifc \
  --split-dir ../3d-viewer/models
```

## 已实现（M10-16/M10-17：详细 IFC 数据与多专业拆分）

详细化（`build_multidiscipline_ifc.py --detail`）：

- 管线按源图最近标注解析 `DN/De/Φ` 管径；风管/桥架解析 `W x H` 并改为矩形拉伸体，
  不再统一圆管近似；缺标注时按系统/图层默认尺寸。
- 设备按类别输出 `IfcSanitaryTerminal` / `IfcValve` / `IfcFlowTerminal` /
  `IfcLightFixture` / `IfcOutlet` / `IfcElectricDistributionBoard` 等语义类。
- 每个构件写 `AT_BIM` 详细 PSet（尺寸/长度/截面积/体积/材质/类别/来源图层/标注）
- 消防管道（`IfcPipeSegment`，源图层含消防/喷淋）额外写入红色 `IfcSurfaceStyle`
  （RGB `1,0,0`）与 `IfcStyledItem`；独立文件和合模型中的消防管道均为红色。
  及标准 `Pset_*SegmentCommon`、`Qto_*SegmentBaseQuantities`、`IfcMaterial`、
  `Ifc*SegmentType` 类型对象；结构梁补 `Qto_BeamBaseQuantities`，建筑构件补材质。

拆分文件（每个 MEP 实体只归入一个拆分专业，合模型 `arch-mep.ifc` 仍保留全部）：

| 文件 | 内容 |
|------|------|
| `architecture.ifc` | 纯建筑（墙/柱/板/门窗/空间） |
| `structure.ifc` | 仅结构梁 |
| `plumbing.ifc` | 生活给排水、热给水、卫生洁具 |
| `fire-protection.ifc` | 消防水/喷淋/阀门/设备 + 火灾自动报警 |
| `hvac.ifc` | 空调/采暖/地热 |
| `ventilation.ifc` | 通风/排烟风管、风口/末端 |
| `electrical.ifc` | 强电/照明/动力/插座/配电箱 |
| `monitoring.ifc` | 监控/弱电/安防/通讯 |

当前拆分构件数：architecture 4,666、structure 636、plumbing 320、
fire-protection 6,491、hvac 6,496、ventilation 4,715、electrical 7,415、
monitoring 1,771；合模型 27,208 MEP + 636 梁，约 98 MB。

## 已实现（M10-19：3-给排水.dwg 喷淋系统补充）

当前 `3-给排水.dwg` 中喷淋为天正 `TCH_*` 自定义对象，旧的 `3-给排水_orig.dxf`
没有导出这些对象，因此之前 IFC 缺少喷头/喷淋管。已通过 CAD MCP 从当前 DWG 提取：

- `EQUIP_喷头` 的 `TCH_EQUIPMENT`：1,514 个喷头（右列 B1-L5 各层平面）；
- `PIPE-喷淋` / `VPIPE-喷淋` 的 `TCH_PIPE`、LINE、LWPOLYLINE：2,394 段喷淋管；
- 右列各层对齐点复用 `plumb-align-points.json`，1:1 映射到建筑 1-A 轴。

结果保存为 `sprinkler-plans.json`，已补入 `fire-protection.ifc` 与 `arch-mep.ifc`：
喷头为 `IfcFireSuppressionTerminal`，喷淋管为 `IfcPipeSegment`（System=sprinkler），
喷头和喷淋管均写红色样式；当前 `fire-protection.ifc` 共 6,491 个 MEP 构件
（其中 1,514 个喷头、2,566 根消防/喷淋管），合模型 27,208 个 MEP 构件（约 98 MB）。
脚本：`scripts/add_sprinkler_ifc.py`，生成器新增 `--sprinkler-json`。

## 已实现（M10-20：1 层及以上东南角 45° 斜墙修正）

针对 1 层及以上东南角墙体被识别为直角封口的问题，新增
`scripts/fix_se_corner_wall.py`：按几何定位 L1-L5 东南角南墙（`x≈5228..5234,
y≈-612..-607`）及原短斜墙，删除旧直角墙后替换为 350 厚、与原墙同高度的
45° 斜墙 `W-Lx-SE45`（B1 保持不变）。`arch.ifc`、`architecture.ifc`、
`arch-mep.ifc` 均已修正；墙数由 2,420 调整为 2,418，建筑构件 4,443 个。

## 已实现（M10-5/M10-6：多专业合并 IFC）

`scripts/build_multidiscipline_ifc.py` 以建筑 IFC 为基准，读取结构/给排水/暖通/电气 DXF，
按平面标题与楼层行裁切、等比对齐，生成合并 IFC：

```bash
python3 scripts/build_multidiscipline_ifc.py --detail \
  --arch ../3d-viewer/models/arch.ifc \
  --struct /tmp/2-结构_t3.dxf \
  --plumb /tmp/3-给排水_orig.dxf \
  --hvac /tmp/4-暖通_t3.dxf \
  --elec /tmp/5-电_t3.dxf \
  -o ../3d-viewer/models/arch-mep.ifc
```

实测结果（2026-12-11，广诚项目）：

- 建筑：2418 墙 / 370 柱 / 344 板 / 344 房间；
- 结构：636 根 IfcBeam（B1-L5），独立 `structure.ifc`；
- MEP：27,208 根/件（含详细尺寸/材质/类型/工程量/标准 Pset）；结构 636 根梁；
- IfcOpenShell schema + EXPRESS 0 error；
- 3d-viewer 已增加“广诚商务广场（多专业）”模型入口。

按专业拆分为 4 个 IFC：

```text
architecture.ifc   建筑（纯建筑）
structure.ifc      结构（仅结构梁）
plumbing.ifc       给排水（生活给排水）
fire-protection.ifc 消防（消防水/喷淋/火灾报警）
hvac.ifc           暖通（空调/采暖/地热）
ventilation.ifc    通风/排烟
electrical.ifc     电气（强电/照明/动力）
monitoring.ifc     监控/弱电/安防/通讯
```

生成命令：

```bash
python3 scripts/build_multidiscipline_ifc.py --detail \
  --split-dir ../3d-viewer/models/split \
  --arch ../3d-viewer/models/arch.ifc \
  --struct /tmp/2-结构_t3.dxf --plumb /tmp/3-给排水_orig.dxf \
  --hvac /tmp/4-暖通_t3.dxf --elec /tmp/5-电_t3.dxf \
  -o ../3d-viewer/models/arch-mep.ifc
```

拆分文件沿用同一项目/楼层/坐标基准，可单独打开或叠加。
详细分析见 [ANALYSIS-51-2026-12-11.md](ANALYSIS-51-2026-12-11.md)。

## 已实现（M10-20：DWG ↔ IFC 信息互通与当前 DWG 语义同步）

- `scripts/enrich_ifc_from_dwg.py`：用当前 `1-建筑.dwg` 的天正 TCH DXF 回填 IFC：
  - 恢复 344 个 `IfcSpace` 的中文 `RoomName` / `RoomNumber` / `RoomArea` / `RoomHeight`；
  - 回填 370 柱、1141 TCH 墙、479 门窗/洞口的 `TianzhengHandle`、`DWGLayer`、`DWGFile`、`DWGType`；
  - 同步恢复中文门窗 `TypeMark`。
- `scripts/backfill_t3_wall_handles.py`：把 T3 双线墙匹配回 `1-建筑_t3.dwg` 的 LINE 句柄：
  - 按楼层对齐点变换到 IFC 世界坐标，沿墙边界匹配 `WALL`/`PUB_WALL`/`DOOR_FIRE`/`CURTWALL`；
  - 1,267 面 T3 墙全部写入 `DWGHandle`/`DWGHandles`（3,670 条源线、3,531 个唯一句柄）。
- `scripts/backfill_sprinkler_handles.py`：从当前 `3-给排水.dwg` CAD 句柄回填喷淋：
  - 一号一匹配修复重合/重复命中：1,514/1,514 喷头、2,394/2,394 喷淋管全部回填 `DWGHandle`；
  - 兼容 `EQUIP_喷淋` 层 `普通设备` 与 `PIPE-喷淋` 层 `LINE`/`LWPOLYLINE` 管线，保留真实 `DWGType`。
- `scripts/ifc_dwg_bridge.py`：DWG ↔ IFC 双向桥：
  - `export-map`：导出 IFC 产品 ↔ DWG 文件/handle/图层/类型映射（最终 10 个 IFC 文件、69,749 行、69,617 条已链接、6 个源 DWG）；
  - `annotate-dxf`：把 `IFC_GLOBALID` / `IFC_CLASS` 等写入源 DXF 的 `AT_BIM_IFC` XDATA；
  - `sync-ifc`：读取 XDATA 中的 `DWG_NAME` / `DWG_NOTE` / `DWG_STATUS` 回写 IFC PSet `DWG_Sync`。
- `scripts/build_multidiscipline_ifc.py`：MEP/梁/喷淋 PSet 增加 `DWGFile`、`DWGHandle`、`DWGLayer`、`DWGType`，
  保留 T3 句柄与喷淋真实来源信息。
- 联动副本（`~/广诚商务广场商业综合楼项目/IFC_互通/linked/`）：6 个 DXF，共 33,708 个图元写入 XDATA
  （建筑 TCH 2,337、T3 3,531、结构 636、给排水 4,400、暖通 11,211、电气 11,593）。
- 发布：`arch.ifc` / `architecture.ifc` / `arch-mep.ifc` / `fire-protection.ifc` 及 `.gz`
  已同步到 s1/s3 并通过 SHA256 校验。
- 分析报告：`PROJECT-ANALYSIS-2026-12-17.md`。

### M10-20 补充：SE45 斜墙句柄、旧句柄保留与联动 DXF 转 DWG（✅）

- `scripts/backfill_se45_handles.py`：对 L1-L5 程序生成的 `W-Lx-SE45` 45° 斜墙，
  用墙实体世界坐标凸包提取两条墙面长边，在 `1-建筑_t3.dxf` 中按平行度/垂距/投影重合
  匹配斜向 `WALL` 双线（兼容原轴对齐墙），写 `DWGFile=1-建筑_t3.dwg`、
  `DWGLayer=WALL`、`DWGType=T3_WALL_LINE`；`--check` 只读核对 5 面墙是否缺句柄。
  外部模型 5 面墙已有 T3 句柄（每面 6 条源线），脚本可幂等重放。
- `scripts/handle_utils.py` + `scripts/enrich_ifc_from_dwg.py`：TCH 墙回填时把当前
  DXFOUT 句柄更新为 `TianzhengHandle`，旧句柄（如 `W-L1-6662` 的 `41B6`）
  仅写入 `LegacyHandle`；当前句柄为 `1-建筑.dwg` 实际存在的 `5175`，
  `ifc_dwg_bridge.py export-map/annotate-dxf` 优先取当前句柄，联动 DXF 不再缺该标注。
- `scripts/linked_dxf_to_dwg.py`：联动 DXF → DWG 批量转换。清洗 LibreDWG 不兼容内容：
  网格 `POLYLINE/VERTEX` → `3DFACE`、天正 `TCH_*` → 保留原句柄/图层/XDATA 的
  `ACAD_PROXY_ENTITY`、`ATTDEF/ATTRIB` Embedded Object 与中文 tag、`HATCH` 关联边界
  额外 `330`、置空 `OBJECTS`/`ACDSDATA`（动态块 EVALUATION_GRAPH/SORTENTSTABLE 等）；
  随后调用 `dxf2dwg`，默认用 `dwg2dxf` 回读比对 `AT_BIM_IFC` XDATA 的 `IFC_GLOBALID`
  集合，写 `at-bim-linked-dxf-to-dwg-v1` JSON 报告。命令：

  ```bash
  python3 scripts/linked_dxf_to_dwg.py \
    ~/广诚商务广场商业综合楼项目/IFC_互通/linked/*.dxf \
    --out-dir ~/广诚商务广场商业综合楼项目/IFC_互通/linked_dwg \
    --report /tmp/linked-dxf-to-dwg-report.json
  python3 scripts/test_linked_dxf_to_dwg.py
  python3 scripts/test_handle_backfill.py
  ```

  已用 9.8 MB `arch.dxf` 副本（注入 `AT_BIM_IFC` XDATA）实测转换成功，
  XDATA GlobalId 回读 12/12 保留；夹具 `test_linked_dxf_to_dwg` 2 项通过。

## 已实现（M10-21：按墙/柱外轮廓重建楼地面）

旧 `IfcSlab` 由 TCH_SPACE 面积/周长反算成 344 个轴对齐矩形，房间一不规则就互相
重叠、穿墙并伸到建筑外；B1 车库只覆盖 537/2002 m²，L5「大厅上空」挑空也误生成
楼地面。新增 `scripts/rebuild_floor_slabs.py` 修复：

- 用本层 `IfcWall` / `IfcColumn` 世界坐标 2D 轮廓，20mm 光栅化 + 横纵方向闭运算
  补齐外墙门窗/幕墙缺口、填室内房间，提取本层建筑外轮廓（保留退台/凹口/45° 斜角）；
- 天正 T3 图上已有建筑轮廓时优先采用并通过 IoU 自动识别（广诚 B1 handle `7189`、
  L1 handle `968B`）；
- L5 扣除「大厅上空」墙内皮围合洞口 `(5212.41,-600.25)-(5227.96,-577.13)`，
  生成 `IfcArbitraryProfileDefWithVoids`（1 个洞）；RF 保留 3 个独立机房轮廓；
- 每层板顶 = 楼层标高、向下 50mm，写 `Pset_AtBim`（`Source` / `Area` / `Thickness` /
  `ElementType=FLOOR` / `Category=楼地面` / `Level` / `ElementId`），不伪造 DWG 句柄。

广诚项目结果（`arch.ifc` / `architecture.ifc` / `arch-mep.ifc` 各 9 块）：

| 楼层 | 块数 | 面积 m² | 说明 |
|---|---:|---:|---|
| B1 | 1 | 2001.56 | 图上轮廓，车库整板 |
| L1 | 1 | 1576.17 | 图上轮廓；原南侧墙柱外凸小井道未计入 |
| L2 | 1 | 1580.93 | 墙柱外轮廓 |
| L3 / L4 | 各 1 | 各 1774.97 | 墙柱外轮廓 |
| L5 | 1 | 1332.57 | 墙柱外轮廓扣大厅上空洞口 |
| RF | 3 | 130.52 | 3 个电梯机房/楼梯间 |
| **合计** | **9** | **10,171.69** | 50mm 厚，体积 508.6 m³ |

三模型产品数变为 `arch.ifc` 4,108、`architecture.ifc` 4,108、`arch-mep.ifc` 31,952；
IfcOpenShell schema 0 error，`npm run test:ifc` 通过（9 块 IfcSlab / 10,171.7 m²）。
重新导出映射：**68,075 行 / 67,943 条已链接 / 132 条未链接**（其中 27 条为 3 个模型
的楼地面，无源句柄）；非楼地面构件 GlobalId/expressID 未变，联动 DXF 无需重写。
三模型及 `.gz` 已同步 s1/s3 并校验 SHA256（详见
`PROJECT-ANALYSIS-2026-12-17.md` 第 7 节）。房间 `IfcSpace` 仍为矩形占位，未改。

## 已实现（M10-22：竖向 T3 墙 TCH 洞口/门窗补齐）

当前 `1-建筑.dwg` 主楼 758 个 `TCH_OPENING` 中，旧模型只在水平 TCH 墙上生成了
479 处门窗/洞口，竖向 T3 墙上的 279 个（50 门 + 229 窗）缺失。新增
`scripts/attach_tch_openings.py` 补齐：

- 按对齐点转换 758 个 TCH 洞口到 IFC 世界坐标，按已存在的 `TianzhengHandle`
  排除 479 个，余 279 个全部匹配父墙：`gap` 248（T3 墙片已让开门窗，挂相邻墙片，
  空隙宽度平均误差 2mm、最大 100mm）、`inside` 10（含 `W-Lx-SE45` 5 处、TCH 墙 1 处）、
  `nearest` 21（卫生间 600×1800 蹲位门挂最近薄隔墙）；父墙来源 T3 246 / TCH_WALL 28 /
  SE45Corner 5；
- 每处生成与既有对象同构的 `IfcOpeningElement` + `IfcDoor`/`IfcWindow`，写
  `Pset_AtBim`（Width/Height/TianzhengHandle/DWGFile/DWGLayer/DWGType/TypeMark/
  含 FM 标签写 FireRating/BlockName）及 `IfcRelVoidsElement`/`IfcRelFillsElement`；
  洞口盒宽=TCH 宽、厚=墙厚+20mm、高=TCH 高，门窗台 0/窗默认 900mm（5 处高窗台 0）；
- 三模型同步：每模型 758 个 `IfcOpeningElement`、158 个 `IfcDoor`、600 个
  `IfcWindow`、9 个 `IfcSlab`；产品数 `arch.ifc`/`architecture.ifc` 4,666、
  `arch-mep.ifc` 32,510；schema + EXPRESS 0 error，`npm run test:ifc` / `npm test` 通过；
- 映射重导出 **69,749 行 / 69,617 条已链接 / 132 条未链接**（6 源 DWG 唯一 handle
  33,988；`1-建筑.dwg` 2,617）；联动副本 `1-建筑_ifc-linked.dxf` 重标注 2,616 个实体
  （缺 `41B6`），6 个联动副本共 33,987 个图元带 XDATA；既有 GlobalId/expressID 未变；
- 三模型及 `.gz` 已同步 s1/s3 校验 SHA256，详见 `PROJECT-ANALYSIS-2026-12-17.md` 第 8 节。

墙实体布尔开洞：新增 `scripts/cut_wall_openings.py`，按洞口 Z 边界分带用 shapely
平面差集重建墙 Body 拉伸体（任意闭合轮廓 / `W-Lx-SE45` 网格墙均支持），保留
`IfcOpeningElement` / `IfcRelVoidsElement` / GlobalId 且重复执行幂等；
`arch.ifc` 副本实测 611 墙 / 646 洞口，墙实体体积 3669.19→3113.41 m³（扣 555.78 m³），
`--check` 未开洞 0，schema 校验与质量审查通过。用法：

```bash
python3 scripts/cut_wall_openings.py --ifc /path/models/arch.ifc --backup-dir /tmp/backup
python3 scripts/cut_wall_openings.py --ifc /path/models/arch.ifc --check   # 未开洞退出码 1
python3 scripts/test_cut_wall_openings.py                             # 4 项单测
```

房间 `IfcSpace` 仍为矩形占位；21 个蹲位小门仍为最近隔墙近似。

## 已实现（M10-23：AI 辅助设计确定性能力与 IFC 质量审查）

新增 `scripts/ifc_quality_audit.py`：确定性只读 IFC 设计质量审查，输出
P0/P1/P2 规则、证据、可读报告与 JSON：

- `IFC-SCHEMA-01` 可解析（加 `--schema-validate` / `--express-rules` 做全量校验）；
- `IFC-GUID-01` GlobalId 非空且唯一；
- `IFC-SPATIAL-01` 构件均有楼层/空间归属；`IFC-STOREY-01` 楼层标高有效且每层非空；
- `IFC-SLAB-01` 每层楼地面存在，板顶=楼层标高、Pset 面积与几何面积一致；
- `IFC-SPACE-01` 房间名称/面积完整；`IFC-OPENING-01` 门窗与洞口 voids/fills 成对；
- `IFC-MAP-01/02` 接 `--map ifc-dwg-map.json` 核对未链接项类别与源句柄覆盖。

```bash
python3 scripts/ifc_quality_audit.py ../3d-viewer/models/arch.ifc \
  --map /path/ifc-dwg-map.json --json
python3 scripts/ifc_quality_audit.py ../3d-viewer/models/arch-mep.ifc \
  --map /path/ifc-dwg-map.json --json
```

当前广诚三模型结果：9 条规则全 PASS（产品 4,666 / 32,510、Slab 9 / 10,171.70 m²、
Space 344、Door 158 / Window 600 / Opening 758；arch-mep 快速模式约 21s）。

同时把 at-bim 的无交互入口接入 AI 辅助设计链路：

- `agent/src/package-capabilities.js` 新增 4 个确定性包能力（cad-designer 命中后直接
  调 at-bim，不再让模型裸写 LISP/IFC）：
  - `floor-slab` → `at-bim:ai-floor` / `at-bim:ai-floor-rooms`（解析楼层/厚度/按房间模式）；
  - `bim-model-check` → `at-bim:ai-sync` + `at-bim:ai-schedule`；
  - `bim-export-ifc` → `at-bim:ai-export-ifc`（解析输出路径）；
  - `bim-dwg-to-ifc` → `at-bim:ai-dwg-to-ifc`（当前 DWG/DXF → 自动 TCH/T3 导入 → IFC）；
  - `bim-level-copy` → `at-bim:ai-level-copy`（复制标准层，解析 from/to/dz；缺 dz 时用 `at-bim:level-elev` 自动求标高差）；
  - `bim-clash` → `at-bim:ai-clash`（同层构件碰撞/冲突粗检，可按层）；
  - `bim-align-levels` → `at-bim:ai-level-align-fix`（结构栅格对齐楼层、修复上下层错位）；
  - `bim-schedule-csv` → `at-bim:ai-schedule-csv`（导出工程量明细 CSV，解析路径/默认同目录）；
  - `bim-wall-layers` → `at-bim:ai-set-wall-layers-spec`（设置墙体材料层，如 `C30:200,XPS:50`）；
- `agent/src/intent-classifier.js` 新增 `bim-design` 路由（楼地面/自检/IFC导出/
  DWG→IFC/楼层复制 → cad-designer）；`检查IFC模型` → `drawing-analyst/ifc-audit`，
  由 `ifc-audit.js` 直接调用只读 MCP `bim_ifc_audit`（不连 CAD、不调 LLM），
  输出报告与结构化 findings；
- `mcp-server` 新增工具 `bim_floor`、`bim_level_copy`、`bim_ifc_audit`、`bim_clash`、`bim_align_levels`、
  `bim_schedule_csv`、`bim_set_wall_layers`，并把 `BIM` 类工具纳入 standard 档
  （standard 281→297，full 402→409）；`bim_ifc_audit` 与 `bim_clash` 为只读，前者不需要连接 CAD；
- 测试：agent `package-capabilities` + `intent-classifier` 121 例通过、路由回归 143/143；
  mcp-server `bim-handlers`/profile/mcp-tools 等 161+ 例通过；Python 审查在
  `arch.ifc` / `arch-mep.ifc` 实测全 PASS。

### 接入 drawing-analyst 深度审查报告与 manifest（2026-12-27）

`scripts/ifc_quality_audit.py` 提供确定性的报告/manifest 接入入口（只读 IFC，不改图）：

- `--manifest <path>`：写入施工图 manifest；文件已存在时原子合并、保留原有图审字段，
  幂等替换/追加 IFC-* `checks` / `issues` / `unknown`、顶层 `ifcAudit`（含规则、证据、
  findings、可读报告）；顶层 `ok` 与 `auditStatus` 综合原图审和 IFC 审查结果，
  任一方未通过都不会冒充通过；
- `--report-section <path>`：输出可并入 drawing-analyst 深度审查报告的 Markdown 片段
  （IFC 规则报告 + 问题清单/修复建议 + manifest 路径说明）；
- 同时保留旧 `--json` / `--strict` 输出契约，`bim_ifc_audit` MCP 调用不受影响。

```bash
python3 scripts/ifc_quality_audit.py models/arch.ifc \
  --manifest ~/.atlisp/manifests/latest-首层平面图.json \
  --report-section /tmp/ifc-audit-section.md
python3 -m unittest scripts/test_ifc_quality_audit_manifest.py
```

## 已实现（M10：多专业 MEP DXF 导入）

新增 `dxf-mep.lsp`，从给排水/暖通/电气 T3 或 DXF 识别：

| 图层关键字 | 构件类 | IFC |
|---|---|---|
| PIPE / VPIPE / VRV-PIPE | `PIPE` | `IfcPipeSegment` |
| DUCT | `DUCT` | `IfcDuctSegment` |
| WIRE / CABLE / LWIRE | `CABLE` | `IfcCableSegment` |
| CABLETRAY / TRAY | `TRAY` | `IfcCableCarrierSegment` |
| LIGHT / LAMP | `LIGHT` | `IfcLightFixture` |
| EQUIP / EQ- / ELEMENT | `EQUIPMENT` | `IfcFurnishingElement` |

```lisp
(at-bim:ai-import-dxf-mep "C:/tmp/3-给排水_t3.dxf"
  '(("LEVELS" . (("L1" "一层" 0.0 3600.0)))
    ("OFFSET" . (0.0 0.0))
    ("Z" . 2300.0)))
```

- 支持 `LEVELS`、`ORIGIN`、`OFFSET`、`Z`、`LEVEL`、`PIPE-D`/`DUCT-D` 等；
- 风管当前用圆管近似，设备用包围盒占位；
- 真实项目多系统图纸需要先按“系统列 × 楼层行”裁切并逐平面平移，
  分析见 [ANALYSIS-51-2026-12-11.md](ANALYSIS-51-2026-12-11.md)。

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
| `at-bim:ai-level-align-auto` / `ai-level-align-apply` | 自动设对齐点（默认 GRID）/ 按对齐点平移各层 |
| `at-bim:ai-level-align-grid` / `ai-level-align-fix` | 栅格设对齐点 / 栅格对齐并立即平移（修上下层错位） |
| `at-bim:ai-wall-from-lines ents h z opts` | 双线识别成墙 |
| `at-bim:ai-recognize-columns` / `ai-recognize-beams` | 识别柱 / 梁 |
| `at-bim:ai-recognize-grids` / `ai-recognize-openings` | 识别轴网 / 门窗块（证据写入 `at-bim:recog-evidence`） |
| `at-bim:ai-recognize-all sel level h` | 一键识别 |
| `at-bim:ai-recognize-report sel level h opts` | 只读识别证据/置信度/低置信复核报告 |
| `at-bim:recog-evidence [kind]` | 读取最近识别证据（basis/confidence/source_handles/reviews） |
| `at-bim:ai-pset-get` / `ai-pset-set` / `ai-pset-batch` | 属性读写 |
| `at-bim:ai-import-json path` | 从 JSON 重建模型 |
| `at-bim:ai-clip-box` / `ai-clip-reset` | 范围显示 / 恢复 |
| `at-bim:ai-rebar ent main stirrup` | 生成 3D 钢筋 |
| `at-bim:ai-pipe pts dia opts` | 生成 3D 管线 |
| `at-bim:ai-equipment blk pt opts` | 放置设备 |
| `at-bim:ai-material sel name` | 设置材质 |
| `at-bim:ai-sensor pt kind opts` | 放置传感器（IfcSensor） |
| `at-bim:ai-export-twin path` | 导出数字孪生资产清单 JSON |
| `at-bim:ai-elevation dir level origin` | 生成示意立面 |
| `at-bim:ai-section axis pos level origin` | 生成示意剖面 |
| `at-bim:ai-export-ifc [path]` | 导出 IFC4 |
| `at-bim:ai-dwg-to-ifc opts` | 当前 DWG → 自动 TCH/T3 导入 → 楼地面 → IFC4 |
| `at-bim:dxf-export-current path` | 当前 DWG 导出临时/指定 DXF |
| `at-bim:ai-export-json [path]` | 导出 JSON |
| `at-bim:ai-schedule` / `ai-schedule-csv path` | 工程量汇总 / CSV |
| `at-bim:ai-bom` / `ai-bom-csv path` | BOM 工程量清单（按楼层/类别/规格/截面聚合）/ CSV |
| `at-bim:ai-plan level` | 重绘平面轮廓 |
| `at-bim:ai-level-list` / `ai-level-visibility level` | 楼层查看 / 显隐 |
| `at-bim:ai-sync` / `ai-clash level` | 自检 / 碰撞粗检 |
| `at-bim:ai-space pt area perim h z name opts` | 建房间空间（IfcSpace） |
| `at-bim:ai-dxf-report path` | 分析天正 DXF（不建实体） |
| `at-bim:ai-import-dxf path opts` | 天正 TCH_* DXF → 楼层/墙/柱/洞口/房间 |
| `at-bim:ai-dxf-t3-report path` | 分析 T3 DXF 的 WALL 双线 |
| `at-bim:ai-import-dxf-t3 path opts` | T3 DXF 双线 → 3D 墙（补齐南北向） |
| `at-bim:ai-import-dxf-mep path opts` | 给排水/暖通/电气 MEP → PIPE/DUCT/CABLE/TRAY/设备/灯具 |
| `at-bim:ai-probe` | 返回当前 CAD 的 3D 能力报告（单行字符串） |
| `at-bim:ai-compat` | 多 CAD 兼容性自测：探测/柱/墙/开洞/JSON/IFC/明细表 + 自动清理，返回单行报告 |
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
(at-bim:ai-compat)
(at-bim:ai-ifc-selftest nil)
(at-bim:ai-ifc-demo nil)
```

示例输出：`file=…atbim-demo.ifc header=OK entities=344 footer=OK ascii=OK defs=344 dangling=0`，
IfcOpenShell 0.9 的 schema 与 EXPRESS 规则校验均为 0 error。

### 多 CAD 兼容性自测（`compat.lsp`）

在目标 CAD（AutoCAD 2024 / GStarCAD 2025 / BricsCAD V24 / ZWCAD 24.1s）的**空图形**中执行：

```lisp
(at-bim:ai-compat)
```

返回单行报告，例如：
`compat=1 platform=autocad cad=acad 24.2s ... pass=9 fail=0 | probe=OK column=OK wall=OK opening=OK json-out=OK json-in=OK ifc=OK schedule=OK cleanup=OK`

覆盖能力探测/布尔操作码、柱（AddBox）、墙（region+extrude）、门洞差集、JSON 导出与导入、
IFC 导出校验、明细表；结束后恢复系统变量/项目 LData，并删除测试实体和临时文件。
把各平台输出回填 PLAN.md §7.1 CAD 矩阵即可。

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
| BIM → 放置传感器 | `(at-bim:sensor-ui)` | 温度/CO2/烟感… |
| BIM → 墙上开洞(门) | `(at-bim:opening-ui "DOOR")` | 选墙开 1000×2100 门洞 |
| BIM → 墙上开洞(窗) | `(at-bim:opening-ui "WINDOW")` | 选墙开窗洞（默认 1500×1500、窗台 900） |
| BIM → 能力探测 | `(at-bim:ai-probe)` | 打印当前 CAD 的 3D 能力 |
| BIM → 兼容性自测 | `(at-bim:ai-compat)` | 跑核心链路自测并自动清理 |
| BIM → 楼地面(自动) | `(at-bim:floor-ui)` | 按本层墙/柱/房间包围盒生成楼地面 |
| BIM → 按房间楼地面 | `(at-bim:floor-rooms-ui)` | 每个房间轮廓生成一块楼地面 |
| BIM → 复制到楼层 | `(at-bim:level-copy-ui)` | 标准层复制（抬高 `dz`） |
| BIM → 定义对齐点 | `(at-bim:level-align-ui)` | 拾取某层对齐点（轴线交点/角点） |
| BIM → 自动对齐点 | `(at-bim:level-align-auto-ui)` | 按构件包围盒中心自动设对齐点 |
| BIM → 对齐楼层 | `(at-bim:level-align-apply-ui)` | 把各层按对齐点平移到共同目标点 |
| BIM → 栅格对齐楼层 | `(at-bim:ai-level-align-fix nil)` | 按柱/墙栅格一键修上下层错位 |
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

发布前（不联网）先跑本地预检，确认清单、版本、lint、注册表/契约与编译 --dry-run 全部就绪：

```bash
python3 at-bim/scripts/release_preflight.py
```

需要时用 `--lint-bin` / `ATLISP_LINT_BIN` 指定 atlisp-lint，`ATLISPCC_DIR` 指定 atlispcc。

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
| `recog-stru.lsp` | M2-2/3 柱梁轴网与门窗块识别 + tg306 识别内核（line-cache/去重/共线合并/高亮） |
| `pset.lsp` | M3-1/2 属性集与类型模板 |
| `json-in.lsp` | M3-4 JSON 导入 |
| `elev.lsp` | M2-5 立面/剖面 |
| `clip.lsp` | M4-2 显示范围框 |
| `rebar.lsp` | M4-4 3D 钢筋 |
| `mep.lsp` | M4-5 管线与设备 |
| `material.lsp` | M4-7 材质 |
| `material-map.lsp` | MUCAD-P2-2 SU/BIM 材质→CAD 图层/颜色/填充映射 |
| `space-views.lsp` | MUCAD-P2-2 简单空间→平面/立面/剖面示意投影 |
| `interop-selftest.lsp` | 协同导入最小切片自测（自动清理） |
| `level.lsp` | M2-5 楼层 + M4-1 显隐 + 楼层对齐点 |
| `check.lsp` | M2-7 自检 + M4-3 碰撞 |
| `io.lsp` | M2-3 平面重绘 + M3-3/4/6 明细表/JSON/IFC |
| `schedule.lsp` | M3-3 BOM 工程量清单（tg306:bom-estimate 模板，TSV/CSV） |
| `ifc-write.lsp` | IFC4 写出基座：值格式化 / 实体行 / 文件头尾 / GUID / 转义 |
| `ifc-core.lsp` | IFC4 模型结构：单位 / 上下文 / 多楼层 / placement / 轮廓 / 构件 / 洞口 / 空间 / PSet |
| `dxf.lsp` | M6 天正 DXF 扫描、TCH_* 解析、自动楼层、墙/柱/洞/房间导入 |
| `dxf-t3.lsp` | T3 导出 DXF 的 WALL 双线识别（补齐南北向墙） |
| `dxf-mep.lsp` | MEP DXF 导入：管道/风管/电缆/桥架/设备/灯具 |
| `scripts/build_multidiscipline_ifc.py` | 建筑+结构+水暖电合并 IFC 生成器 |
| `scripts/ifc_quality_audit.py` | IFC 设计质量确定性审查（P0/P1/P2 + JSON） |
| `scripts/cut_wall_openings.py` | 在 IFC 墙实体几何上做真实布尔开洞（扣 IfcOpeningElement，幂等/`--check`） |
| `scripts/attach_tch_openings.py` | 补齐竖向 T3 墙 TCH 洞口/门窗（IfcOpeningElement + Door/Window） |
| `scripts/test_cut_wall_openings.py` | 墙实体布尔开洞 4 项单测（临时 IFC 夹具） |
| `scripts/backfill_se45_handles.py` | 为 5 面 `W-Lx-SE45` 45° 斜墙匹配回填 T3 双线句柄（`--check` 只读核对） |
| `scripts/linked_dxf_to_dwg.py` | 联动 DXF 清洗 + LibreDWG `dxf2dwg` 转 DWG + `dwg2dxf` XDATA 回读校验 |
| `scripts/test_linked_dxf_to_dwg.py` | 联动 DXF 转 DWG 清洗/转换/XDATA 保留 2 项单测 |
| `scripts/test_handle_backfill.py` | SE45 斜墙句柄匹配与 LegacyHandle 保留 4 项纯逻辑单测 |
| `dwg.lsp` | 当前/外部 DWG → DXFOUT/AccoreConsole → TCH/T3 自动导入 → IFC 一键流程 |
| `progress.lsp` | 构件进度/4D 元数据（phase/status/percent/start/end）与进度汇总 |
| `clash-report.lsp` | 碰撞结构化报告（JSON/CSV，`atlisp.bim-clash.v1`） |
| `model-diff.lsp` | 两版模型 JSON 差异比对（`atlisp.bim-diff.v1`） |
| `compat.lsp` | 多 CAD 兼容性自测入口 `at-bim:ai-compat`（自动清理，含 interop 分组） |
| `docs/SU-INTEROP-FEASIBILITY.md` | MUCAD-P2-2 三维协同/SU 导入可行性与许可证/成本报告 |
| `scripts/release_preflight.py` | 发布前本地预检（FILES/版本/lint/registry/契约/compile dry-run） |
| `PLAN.md` | 开发计划（里程碑、功能清单、风险、排期） |
| `IFC-PLAN.md` | IFC 生成专项计划（数据流 / 映射 / 验收 / P0-P2） |
| `ARCH-DXF-ANALYSIS.md` | 真实图纸 `arch.dxf` 分析报告与导入结果 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.8.0
- 分类: 建筑工程
- 网站: http://atlisp.cn

## 进度/4D 与碰撞报告（progress.lsp / clash-report.lsp，2026-12-25 ✅）

| 函数/命令 | 说明 |
|---|---|
| `at-bim:ai-progress-set (sel fields)` | 设置进度字段 `phase/status/percent/start/end`；`sel` 支持 nil/选择集/ename/列表/构件 ID；`status` 必须在 `@bim:progress-statuses`（默认 未开始/进行中/完成），`percent` 0~100 钳制；非法状态返回 nil |
| `at-bim:ai-progress-get (sel)` | 单 ename/ID 返回单行，列表/选择集返回行列表：`id/handle/phase/status/percent/start/end` |
| `at-bim:ai-progress-list (phase status)` | 按阶段/状态过滤列出 |
| `at-bim:ai-progress-report ()` | 返回 `total/by-phase/by-status`（含 avg-percent） |
| `at-bim:progress-set` / `progress-report` | 交互入口；菜单「BIM → 进度设置/进度汇总」 |
| `at-bim:clash-pairs (level)` | AABB 碰撞对（排除 SPACE；含交集 bbox/重叠体积/楼层） |
| `at-bim:ai-clash-report (level opts)` | 返回 `schema=atlisp.bim-clash.v1` 结构化报告；`opts` 支持 `min-volume` |
| `at-bim:ai-clash-export (path level opts)` | 导出 JSON/CSV |
| `at-bim:clash-report-ui` | 交互打印摘要；菜单「BIM → 碰撞报告」 |

- 进度存构件 LData 的 `PROGRESS` 子 alist；`at-bim:pset-of` 导出
  `ProgressPhase/ProgressStatus/ProgressPercent/ProgressStart/ProgressEnd`；
  `at-bim:ai-export-json` 元素增加 `progress` 字段；旧 `at-bim:ai-clash` 字符串输出保持不变。
- CAD 实测（2026-12-25，AutoCAD 24.1s）：3 个夹具构件（2 个重叠 A-1/B-1 + 1 个不重叠 C-1）：
  - `ai-progress-set` 2 个构件 → 2、ID C-1 设完成 150% → 1 且读回 `percent=100`；
    非法状态返回 nil；`ai-progress-get/list/report` 正常（total=3、by-status 2 类）；
    `pset-of` 含 ProgressPhase/Status/Percent；`ai-export-json` 含 progress 字段；
  - `ai-clash-report` total=1、overlap-volume=250000000、bbox `(500 500 0 1000 1000 1000)`；
    `min-volume=300000000` 过滤后 total=0；旧 `ai-clash "L1"` 返回「碰撞对=1」；
    JSON/CSV 可解析；lint 0 error；测试构件与临时文件已清理。

## 模型差异比对（model-diff.lsp，0.8.0）
- `(at-bim:ai-model-diff file1 file2 opts)`：比对两个 `ai-export-json` 模型 JSON，
  返回 `atlisp.bim-diff.v1`（summary/added/removed/changed，changed 含 fields）。
- `(at-bim:ai-model-diff-json ...)` 返回 JSON 字符串；`(at-bim:ai-model-diff-export ...)` 写文件。
- 模型 JSON 需由 `at-bim:ai-export-json` 导出；找不到/解析失败返回 nil+princ。


## 4# 建筑图处理规则与自动流水线

- 处理规则：`docs/architecture-processing-rules.md`
- 规则门禁：`scripts/4-arch-rules.json`
- 楼层配置：`scripts/4-arch-plans.json`
- 抽取脚本：`scripts/extract_t3_plans.py`（多图纸楼层裁剪、柱网对齐、房间连通域、
  STAIR 直跑梯段识别）
- 叠合板脚本：`scripts/prepare_composite_slabs.py`（4# 叠合板 DXF/JSON → 柱网对齐 →
  模型坐标叠合板面板 JSON）
- 自动流水线：`scripts/run_4arch_pipeline.py`（抽取 → CAD 导入 →
  IfcSpace/IfcSlab → IfcStair → IFC/DWG → 计数/包围盒/质量审计门禁）
- 4# 当前结果：6 层、墙 383、柱 96、门 69、窗 104、门窗洞口 173、
  房间 27、楼地面 370（363 块叠合板 + 7 块首层地面）、楼梯 23；质量审查 PASS 7 / FAIL 0。
