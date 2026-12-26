# 4# 建筑图 T3 抽取（基于 dwg-kb 盘点）

## 数据源

dwg-kb 中 4# 建筑原图：

```text
/media/data/Private/Design/2026/南和众创/建筑/4#建筑施工图（改审图0126)_t3.dwg
```

知识库抽取结果：

```text
/var/lib/atlisp-dwg-kb/dwg-extract/2026/南和众创/建筑/4#建筑施工图（改审图0126)_t3.json
```

源图是多图纸合一的 T3 导出：含 1F～4F 平面、1F/2F 上空平面、屋面/水箱间、
立面、剖面和详图。直接跑 `at-bim` 会按 8m 间距切成 20 个楼层带，不能直接用。

## 工具

- `scripts/extract_t3_plans.py`：按裁剪框抽取指定楼层平面，用柱中心自动对齐各层，
  归一化到共同建筑原点，按 100m 间距纵向堆叠，输出 at-bim 可导入的 T3 DXF + meta JSON。
- `scripts/4-arch-plans.json`：4# 的裁剪框、楼层表、结构模型对齐偏移（mm）。

处理步骤：

```bash
dwg2dxf -o /home/vitalgg/dwg/4#建筑.dxf \
  '/media/data/Private/Design/2026/南和众创/建筑/4#建筑施工图（改审图0126)_t3.dwg'

python3 scripts/extract_t3_plans.py \
  --dxf /home/vitalgg/dwg/4#建筑.dxf \
  --out /home/vitalgg/dwg/4#建筑-t3-plans.dxf \
  --config scripts/4-arch-plans.json
```

输出 meta 文件 `4#建筑-t3-plans.json` 提供 `levels`、`aligns`、楼层计数。

## CAD 导入

在空白图中加载 at-bim（`:FILES` 顺序），执行：

```lisp
(setq opts
  (list
    (cons "LEVELS" '(("F1" "F1" 0.0 5500.0) ("F2" "F2" 5500.0 5600.0)
                     ("F3" "F3" 11100.0 3100.0) ("F4" "F4" 14200.0 3100.0)
                     ("RF" "RF" 17300.0 3000.0)))
    (cons "ALIGNS" '(("F1" 94460.0 342630.0) ("F2" 94460.0 442630.0)
                     ("F3" 94460.0 542630.0) ("F4" 94460.0 642630.0)
                     ("RF" 94460.0 742630.0)))
    (cons "ORIGIN" '(0.0 0.0))
    (cons "ALIGN-MODE" "NONE")
    (cons "INFER-OPENINGS" T)
    (cons "COLUMNS" T)
    (cons "OPENINGS" T)
    (cons "ROOMS" nil)
    (cons "MATERIAL" "C30")))
(at-bim:ai-import-dxf-t3 "W:/dwg/4#建筑-t3-plans.dxf" opts)
(at-bim:ai-export-ifc "W:/dwg/4-arch-aligned.ifc")
```

> 注意：
> - 必须 `INFER-OPENINGS T`：4# 墙线在门窗位置断开，只有先合并共线墙段缺口，
>   门窗才能挂到墙上；否则 `openings=0`。
> - `ALIGNS` 已包含 `model_shift_mm`（结构模型坐标系），同时 `ORIGIN` 必须给
>   `(0.0 0.0)`，否则 at-bim 导出时会把测量原点再加回 `IfcSite`。
> - 4# 建筑 1F 柱网与结构 4# F1 柱心对齐：24/24 在 0.00001m 内匹配。

## 当前草稿结果

文件：

```text
/home/vitalgg/dwg/4#-arch-draft.dwg
/home/vitalgg/tg306-test/4-arch/4-arch-draft.ifc
```

模型规模：

```text
IfcBuildingStorey = 5 (F1 0.0 / F2 5.5 / F3 11.1 / F4 14.2 / RF 17.3)
IfcWall           = 374
IfcColumn         = 96
IfcOpeningElement = 142
IfcDoor           = 74
IfcWindow         = 68
IfcSpace          = 0
IfcStair          = 0
IfcSlab           = 0
```

对齐后的 IFC 几何包围盒约：

```text
x -94.46 .. -47.42 m
y -342.63 .. -327.84 m
z   0.00 ..   20.30 m
```

与 4# 结构 IFC（`-94.35 .. -47.53`, `-343.18 .. -327.95`）同坐标系。

## 待补齐

1. `IfcSpace`：4# 建筑没有 ROOM 图层，只有 `AD-NAME-ROOM` 310 条文本；
   需从墙线闭合面 + 最近房间名生成房间轮廓。
2. `IfcStair`：源图 `STAIR` 32 + `S_E_STAIR` 6 个块，at-bim T3 导入尚未识别。
3. 4# `IfcSlab`：dwg-kb 有 `4#楼叠合板施工图1~2/3~5`，还未接入。
4. 屋面/水箱间局部构件、栏杆、雨棚等细部；当前只导入 F1-F4+屋面墙柱门窗。
5. 门窗数量与源图 INSERT 有差异：平面裁剪范围共 173 个门窗 INSERT，
   当前 IFC 为 74 门 + 68 窗 = 142 个洞口；其余 31 个未匹配到墙段，
   后续需按门窗编号/墙线补齐并核对。
