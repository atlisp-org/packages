# at-bim - @lisp BIM

BIM 三维建模：由二维图生成带语义的墙 / 柱 / 梁 / 板 / 门窗 / 楼梯，支持楼层、
属性集、工程量与 IFC 导出。

> **状态：M0-M4 完成，M5 先行版（v0.3.0）**
> 完整开发计划见 [PLAN.md](PLAN.md)。已打通「画构件 → 楼层 → 明细表/JSON → IFC4」闭环，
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
| 版本 | 0.3.0 |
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
| `at-bim:ai-stair p1 p2 width steps rise z opts` | 直跑楼梯：踏步逐级并集 |
| `at-bim:column-ui` / `beam-ui` / `slab-ui` / `stair-ui` | 交互入口（菜单「BIM → 画柱/画梁/画板/画楼梯」） |

全部构件走同一条管线：轮廓 → 竖向拉伸 → `3DSOLID` → XData 索引 + LData 参数，
并保存 `OUTLINE`（实体轮廓）供导出/平面重绘/碰撞检查复用。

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
| `at-bim:ai-sync` | 模型自检：非实体 / 无参数 / 无轮廓 / 体积异常 |
| `at-bim:ai-clash level` | 同层构件包围盒碰撞粗检（扫描线，最多列 10 对） |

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

导出时按构件类型写入 `IfcStyledItem`（墙/柱/梁/板/楼梯/门/窗/管线/设备各一色），
可直接在 `../3d-viewer/` 里按类型上色查看。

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

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `at-bim:ai-wall pts th h z opts` | 由中心线生成墙实体，返回 ename |
| `at-bim:ai-opening wall pt w h sill kind` | 在墙上开洞，返回洞口 ID |
| `at-bim:ai-column` / `ai-beam` / `ai-slab` / `ai-stair` | 柱/梁/板/楼梯 |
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
| `at-bim:ai-export-json [path]` | 导出 JSON |
| `at-bim:ai-schedule` / `ai-schedule-csv path` | 工程量汇总 / CSV |
| `at-bim:ai-plan level` | 重绘平面轮廓 |
| `at-bim:ai-level-list` / `ai-level-visibility level` | 楼层查看 / 显隐 |
| `at-bim:ai-sync` / `ai-clash level` | 自检 / 碰撞粗检 |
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
| BIM → 复制到楼层 | `(at-bim:level-copy-ui)` | 标准层复制（抬高 `dz`） |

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
| `elem.lsp` | M1-2/3/4/7 柱/梁/板/楼梯 |
| `recog-wall.lsp` | M2-1 双线识别墙 |
| `recog-stru.lsp` | M2-2/3 柱梁轴网与门窗块识别 |
| `pset.lsp` | M3-1/2 属性集与类型模板 |
| `json-in.lsp` | M3-4 JSON 导入 |
| `elev.lsp` | M2-5 立面/剖面 |
| `clip.lsp` | M4-2 显示范围框 |
| `rebar.lsp` | M4-4 3D 钢筋 |
| `mep.lsp` | M4-5 管线与设备 |
| `material.lsp` | M4-7 材质 |
| `level.lsp` | M2-5 楼层 + M4-1 显隐 |
| `check.lsp` | M2-7 自检 + M4-3 碰撞 |
| `io.lsp` | M2-3 平面重绘 + M3-3/4/6 明细表/JSON/IFC |
| `ifc-write.lsp` | IFC4 写出基座：值格式化 / 实体行 / 文件头尾 / GUID / 转义 |
| `ifc-core.lsp` | IFC4 模型结构：单位 / 上下文 / 多楼层 / placement / 轮廓 / 构件 / 洞口 / PSet |
| `PLAN.md` | 开发计划（里程碑、功能清单、风险、排期） |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.1
- 分类: 建筑工程
- 网站: http://atlisp.cn
