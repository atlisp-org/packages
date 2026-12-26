# 建筑专业图 T3 抽取处理规则（4# 及同类项目）

本规则约束 `at-bim` 从 dwg-kb / 原图抽建筑模型的处理流程，避免与 `tg306`
（22TG306 结构 + 钢连接专用包）职责混在一起。`tg306` 不生成建筑墙、门窗、
房间和建筑楼地面；`at-bim` 不生成 `tg306` 钢连接节点。

## 1. 工程与专业边界

1. 一个工程只建一个项目目录；同一工程下按专业保存多个 IFC，不拆成多个项目。
2. 4# 结构模型文件保持 `4-f1-f4.ifc`（`tg306` 输出，242 类资产体系）；
   4# 建筑模型独立为 `4-arch.ifc`（`at-bim` 输出），共用楼层标高和结构坐标系。
3. 原始 DWG 只读；所有转换、抽取、导入在副本/工作目录进行。
4. 是否发布以质量门禁为准；未通过校验的草稿不写入 viewer/manifest 的生产条目。
5. 发布 4# 建筑时：
   - 模型发布为 `/models/4-arch.ifc`（带 `.gz`）；
   - manifest 增加 `4-arch` 模型条目（discipline=architecture，system=at-bim）；
   - 增加 `4-all` 联邦：`["4","4-arch"]`，供查看器联合展示 4# 结构与建筑；
   - 项目隔离清单 `models/project-nanhe.json` 只包含 4# 建筑的 `4`、`4-arch`，
     查看器用 `?project=nanhe` 读取，避免把其他工程模型混入联合；
   - `models/tg306-models.json` 增加 4-arch 版本戳，随部署脚本更新 BUILD；
   - 联合模型加载必须关闭单文件居中：`loadModel(..., { center: false })`，
     并且 IFC 解析必须传 `coordinateToOrigin: false`（即 `COORDINATE_TO_ORIGIN: false`）。
     web-ifc 的 `COORDINATE_TO_ORIGIN: true` 会按每个 IFC 自身几何分别平移到原点，
     导致建筑与结构虽同坐标系却被各自平移而错位。

## 2. 源图识别规则

1. 以 dwg-kb 的抽取数据和原始 DWG 为准，不凭经验补造房间或构件。
2. 源图为多图纸合一 T3 DWG 时，先拆楼层平面再导入：
   - 只用主平面：1F/2F/3F/4F 与屋面（水箱间）；
   - 跳过 1F/2F 上空平面、立面、剖面、详图；
   - 跳过图纸外游离构件（例如 4# F4 平面下方的 2 根孤立柱）。
3. 4# 楼层对应关系固定为：

```text
源图 1F -> 模型 F1 (0.0)
源图 2F -> 模型 F2 (5.5m)
源图 3F -> 模型 F3 (11.1m)
源图 4F -> 模型 F4 (14.2m)
源图 屋面/水箱间 -> 模型 RF (17.3m)
```

4. 图层/块识别规则：
   - `WALL`（LINE/LWPOLYLINE/ARC）为墙线，使用双线配对；
   - `COLUMN` 的 `_FZH` 块按插入比例/旋转转矩形柱；
   - `WINDOW`/`DOOR_FIRE` 图层 INSERT 按块名/属性区分门窗；
     `$DorLib2D` / DOOR 为门，`$WinLib2D` / WINDOW 为窗；
     名称中的 4 位数字（如 `M1522`、`C1716`）解析宽高；
   - `AD-NAME-ROOM` 为原始房间名；`STAIR` 踏步线用于楼梯识别。

## 3. 几何处理规则

1. 楼层平面用柱中心自动对齐（4# 以 F3 为参考），再用 `model_shift_mm`
   映射到结构模型坐标系：4# 为 `(-94460, -342630)` mm。
2. 目标坐标系验证：4# 建筑 F1 24 根柱与结构 F1 柱心误差 < 0.001m。
3. 墙线在门窗处断开，T3 导入必须开启 `INFER-OPENINGS T`，并配置：
   - `MAX-GAP = 8000`：合并宽窗（最大约 7.2m）两侧共线墙；
   - `GAP-OPENINGS = nil`：只合并墙，不由墙线缺口生成假门窗；
   - 门窗 INSERT 按 Y 坐标归属楼层（不是 X），再挂到合并后的墙段上开洞；
   - `INFILL-OPENINGS = T`：门窗无合适墙段时，按门窗旋转方向补一段
     窗墙/过梁宿主墙再开洞（不生成假门）。
   门窗无法匹配时不得静默生成 100mm 假门；4# 当前 173/173 门窗 INSERT
   全部匹配，规则门禁增加 IfcOpeningElement = 173。
4. 房间生成：
   - 墙线栅格化（50mm），门窗位置沿墙向封口；
   - 连通域作为房间边界；
   - `ROOM-LABEL` 为优先房间名，缺失时回退 `AD-NAME-ROOM`；
   - 大空间含多个标签时优先取“开敞办公室/开敞办公”；
   - 最小面积 0.5m²；外边界连通域不生成房间。
5. 楼地面：
   - F2/F3/F4/RF 使用 4# 叠合板施工图真实面板（343 块）；
   - 水箱间层顶 20 块面板挂在新增 `ROOF` 楼层（20.3m）；
     预制层 60mm + 后浇层 70mm = 总厚 130mm；
     面板按结构柱网平移对齐，板顶为楼层标高 - 70mm；
   - F1 保留 7 块 130mm 房间楼地面作为首层地面。
6. 楼梯：从 `STAIR` 平行踏步线识别直跑梯段；同核心筒两跑各承担半层层高；
   踏步数取可见踏步线间隔数。

## 4. 验证门禁（P0/P1 必过）

由 `scripts/run_4arch_pipeline.py` 自动执行，规则配置在
`scripts/4-arch-rules.json`：

```text
IfcBuildingStorey = 6（F1-F4/RF/ROOF）
IfcWall >= 300
IfcColumn = 96
IfcDoor >= 60
IfcWindow >= 50
IfcSpace >= 20
IfcSlab = 370（363 块叠合板 + 7 块首层地面）
IfcStair >= 20
几何包围盒在结构模型坐标系范围内
ifc_quality_audit.py 不得有 P0/P1 FAIL（DWG 映射 UNKNOWN 允许）
```

失败时脚本非零退出，不生成/更新生产 manifest。

## 5. 代码入口

```bash
# 只生成抽取 DXF、楼层模型 LISP 并做校验（不改 CAD）
python3 scripts/run_4arch_pipeline.py --dxf /home/vitalgg/dwg/4#建筑.dxf

# 自动发现/连接活动 CAD，完成导入、空间、楼地面、楼梯、导出、校验
python3 scripts/run_4arch_pipeline.py \
  --dxf /home/vitalgg/dwg/4#建筑.dxf \
  --host 192.168.1.55:8110
```

规则文件：`scripts/4-arch-rules.json`
处理配置：`scripts/4-arch-plans.json`
核心实现：`scripts/extract_t3_plans.py`、`scripts/run_4arch_pipeline.py`。
