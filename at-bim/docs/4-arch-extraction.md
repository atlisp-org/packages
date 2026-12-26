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
  归一化到共同建筑原点，按 100m 间距纵向堆叠；可选生成房间轮廓（`ROOM` +
  `ROOM-LABEL`），输出 at-bim 可导入的 T3 DXF + meta JSON。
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

`generate_rooms=true` 时，脚本用栅格连通域从墙线 + 门窗封口得到封闭空间，
再用 `AD-NAME-ROOM` 标签命名；大空间优先取“开敞办公室/开敞办公”。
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
    (cons "ROOMS" T)
    (cons "MATERIAL" "C30")))
(at-bim:ai-import-dxf-t3 "W:/dwg/4#建筑-t3-plans.dxf" opts)

;; 按房间生成楼地面（IfcSlab），板顶对齐楼层标高
(foreach lv '("F1" "F2" "F3" "F4" "RF")
  (at-bim:ai-floor-rooms lv 130.0 (list (cons "MATERIAL" "C30"))))

;; 直跑楼梯：从 meta.json 每层 stairs 调 at-bim:ai-stair
;; 推荐直接用 scripts/run_4arch_pipeline.py 自动生成并执行

(at-bim:ai-export-ifc "W:/dwg/4-arch-complete.ifc")
```

> 注意：
> - 必须 `INFER-OPENINGS T`：4# 墙线在门窗位置断开，只有先合并共线墙段缺口，
>   门窗才能挂到墙上；否则 `openings=0`。
> - `ALIGNS` 已包含 `model_shift_mm`（结构模型坐标系），同时 `ORIGIN` 必须给
>   `(0.0 0.0)`，否则 at-bim 导出时会把测量原点再加回 `IfcSite`。
> - 4# 建筑 1F 柱网与结构 4# F1 柱心对齐：24/24 在 0.00001m 内匹配。
> - `ROOM-LABEL` 是房间名优先标签；没有该图层时退回到 `AD-NAME-ROOM`。
> - `extract_t3_plans.py` 的房间检测依赖 `numpy`、`Pillow`、`scipy`、`scikit-image`、
>   `shapely`（at-bim scripts 环境）。

## 当前草稿结果

文件：

```text
/home/vitalgg/dwg/4#-arch-complete.dwg
/home/vitalgg/tg306-test/4-arch/4-arch-complete.ifc
/home/vitalgg/tg306-test/4-arch/4-arch-draft.ifc
```

模型规模：

```text
IfcBuildingStorey = 6 (F1 0.0 / F2 5.5 / F3 11.1 / F4 14.2 / RF 17.3 / ROOF 20.3)
IfcWall           = 383
IfcColumn         = 96
IfcOpeningElement = 173
IfcDoor           = 69
IfcWindow         = 104
IfcSpace          = 27
IfcSlab           = 370
IfcStair          = 23
```

楼梯分布：F1 3 / F2 6 / F3 6 / F4 6 / RF 2 = 23 段直跑梯段。

房间空间分布：

```text
F1: 7 个（1 开敞办公室 + 3 电梯 + 3 水暖井）
F2: 7 个
F3: 7 个
F4: 4 个（1 开敞办公室 + 3 水暖井）
RF: 2 个（屋顶水箱间 + 楼梯）
```

对齐后的 IFC 几何包围盒约：

```text
x -94.46 .. -47.42 m
y -342.63 .. -327.84 m
z   0.00 ..   20.30 m
```

与 4# 结构 IFC（`-94.35 .. -47.53`, `-343.18 .. -327.95`）同坐标系。

质量审查（`scripts/ifc_quality_audit.py`）：

```text
PASS 7 / FAIL 0 / UNKNOWN 2（DWG↔IFC 映射需提供 --map）
IfcWall=383 / IfcColumn=96 / IfcSpace=27 / IfcSlab=370 / IfcStair=23 / Opening=173
F1 柱网 24/24 对齐结构，最大误差 0.000008m
```

自动流水线：

```bash
python3 scripts/run_4arch_pipeline.py \
  --dxf /home/vitalgg/dwg/4#建筑.dxf \
  --host 192.168.1.55:8110 \
  --structure-ifc /tmp/opencode/4-noz-final.ifc
```

规则与门禁：`docs/architecture-processing-rules.md` + `scripts/4-arch-rules.json`。

## 叠合板楼地面（真实面板）

新增 `scripts/prepare_composite_slabs.py`，从 `4#楼叠合板施工图1~2_t3.dxf` 抽取：

```text
PKPM-叠合板 363 个面板轮廓
构件编号 @ 1 363 个板号
COLU 98 个柱心
```

按楼层带与结构 IFC 柱网匹配平移后生成真实叠合板面板：

```text
F2（一层顶）: 96 块，柱网 24/24 精确匹配
F3（二层顶）: 96 块，柱网 24/24 精确匹配
F4（三层顶）: 99 块，柱网 24/24 精确匹配
RF（四层顶）: 52 块，柱网 17/17 精确匹配
ROOF（水箱间层顶）: 20 块，柱网 9/9 精确匹配
合计: 363 块
```

面板参数：

```text
预制层厚 60mm
后浇层厚 70mm
总厚 130mm
预制板顶 = 楼层标高 - 70mm（IFC 质量门禁允许 0.12m 内）
```

保留 F1 7 块 130mm 房间楼地面作为首层地面占位，因此 `IfcSlab` 总计：

```text
363 叠合板 + 7 首层地面 = 370
```

水箱间层顶 20 块面板挂到新增 `ROOF` 楼层（标高 20.3m）。

## 待补齐

1. 楼梯为源图 `STAIR` 踏步线识别的直跑梯段（23 段），未做平台/梯梁/栏杆细部。
2. 4# 建筑+结构联合模型和 viewer/manifest 已发布（见下节）。
3. 门窗：173 个门窗 INSERT 已全部生成真实洞口（69 门 + 104 窗 = 173）。
   已实现 `INFILL-OPENINGS` 策略：无合适墙段时补一段窗墙/过梁宿主墙再开洞；
   高窗按墙高自动反推窗台，避免 sill+h 超过墙高。F1/F2/F3/F4/RF 均 100% 匹配。
   同时关闭 T3-GAP 假洞口（`GAP-OPENINGS nil`），修复 INSERT 楼层过滤用错
   X 坐标的 bug。
4. 4# 建筑图内部隔墙很少（核心筒外基本为开敞办公），
   `IfcSpace` 采用连通区域 + 房间标签概括；卫生间等细部隔间需结合深化图再细分。


## viewer / manifest 发布

已发布到 `https://bim.atlisp.cn/`：

```text
单体模型：https://bim.atlisp.cn/?project=nanhe&model=4-arch
联合模型：https://bim.atlisp.cn/?project=nanhe&model=4-all
结构模型：https://bim.atlisp.cn/?project=nanhe&model=4
项目隔离清单：/models/project-nanhe.json
```

manifest 更新：

```text
models/project.json:
  key=4-arch  label=4# 建筑（at-bim）
  file=/models/4-arch.ifc
  discipline=architecture
  system=at-bim
  federations:
    4-all = ["4", "4-arch"]
models/tg306-models.json:
  4-arch = 20261226-arch-roof
```

已部署模型：

```text
/models/4-arch.ifc      2.7MB
/models/4-arch.ifc.gz   531KB
```

部署 build：`975696bc5012`；线上 `/models/4-arch.ifc` SHA256 与本地
`53bf2f024db6aabed1f89a36d042b1fbf4ab56c4434dcf2c7494f771afb8d525` 一致。

联合对齐修复：`js/ifc.js` 的 `loadIfc` 支持 `coordinateToOrigin` 参数；
`loaders.js` 在 `center:false` 的联合加载中传 `COORDINATE_TO_ORIGIN: false`，
避免 web-ifc 把两个 IFC 各自平移导致错位。
