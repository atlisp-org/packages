# @酒店精装（at-hotel）

酒店室内装修设计工具包：房型登记、房间复制/镜像/批量排房、饰面管理、FF&E 布置、
房间饰面表、FF&E 清单、房号面积标注、饰面/天花平面表达（图案/颜色/图例）、
墙面立面展开（含门窗洞口）、门窗块标记/自动推断/识别与门窗表、自定义 FF&E 目录、
饰面工程量、门窗门套与五金表、房间检查、CSV 和 Excel 多工作表工作簿导出。

- 包名：`at-hotel`（分类：建筑工程，依赖 `base`）
- 版本：0.7.0
- 单位：mm；面积统计单位 m²
- 定位：酒店精装业务编排层；通用装修绘图继续使用 `at-interior`
- 数据存储：房间边界多段线 + XDATA；FF&E 图块 + XDATA（不依赖外部数据库）

## 安装

CAD 命令行：`@I at-hotel`，或

```lisp
(@:package-install "at-hotel")
```

菜单：`酒店精装`

## 快速开始

```lisp
;; 1. 创建一间标准大床房示例（边界 + 饰面 + 11 个 FF&E）
(at-hotel:ai-demo '(0 0))

;; 2. 查看房间 / 饰面
(at-hotel:ai-room-list)
(at-hotel:ai-finish-get "L1-101" "wall")

;; 3. 沿 X 方向复制 9 间房，第二间开始房号 L1-102 ~ L1-110
(at-hotel:ai-room-array "L1-101" "L1-102" 4500 0 9)

;; 4. 导出清单（UTF-8 CSV）
(at-hotel:ai-finish-schedule "d:/hotel-finish.csv")
(at-hotel:ai-ffe-schedule "d:/hotel-ffe.csv")
(at-hotel:ai-room-schedule "d:/hotel-rooms.csv")
```

## 命令（菜单「酒店精装」）

| 菜单 | 交互入口 | 说明 |
|---|---|---|
| 示例房间 | `at-hotel:demo` | 创建标准大床房示例（边界/饰面/FF&E） |
| 房型登记 | `at-hotel:room-define` | 选择闭合多段线并登记房号/房型/楼层/方案/品牌 |
| 房间列表 | `at-hotel:room-list` | 命令行列出全部房间 |
| 房间信息 | `at-hotel:room-info` | 查看房间房型、面积和饰面编号 |
| 复制房间 | `at-hotel:room-clone` | 平移复制房间边界、饰面和 FF&E |
| 镜像房型 | `at-hotel:room-mirror` | 关于两点直线镜像房间和 FF&E |
| 批量排房 | `at-hotel:room-array` | 沿两点方向等距复制一排房 |
| 设置饰面 | `at-hotel:finish-set` | 设置地面/墙面/天花/踢脚/防水/收口 |
| 批量饰面 | `at-hotel:finish-batch-set` | 按楼层/房型批量设置饰面 |
| 批量修改房型 | `at-hotel:room-batch-update` | 按楼层/房型批量修改字段 |
| 房间饰面表 | `at-hotel:finish-schedule` | 导出房间饰面 CSV |
| 房间基本表 | `at-hotel:room-schedule` | 导出房间基本信息 CSV |
| 房号面积标注 | `at-hotel:room-label` | 房间中心自动标注房号/房型/面积 |
| 饰面平面表达 | `at-hotel:finish-plan` | 地面填充 + 地/墙/顶饰面编号 |
| 天花平面表达 | `at-hotel:ceiling-plan` | 天花填充 + 天花饰面编号（独立图层） |
| 饰面图例 | `at-hotel:finish-legend` | 按饰面编号生成图案色块图例 |
| 饰面工程量(汇总) | `at-hotel:finish-summary` | 按饰面编号汇总工程量 |
| 饰面工程量(逐间) | `at-hotel:finish-quantity` | 按房间输出饰面工程量 |
| 墙面立面展开 | `at-hotel:wall-elevation` | 四面墙立面框、分格线、饰面标注和门窗洞口 |
| 添加门窗洞口 | `at-hotel:opening-add` | 给指定墙面添加基本洞口（偏移/宽/高/窗台） |
| 添加门窗编号 | `at-hotel:door-window-add` | 添加带编号/类型（DOOR/WINDOW）的门窗洞口 |
| 标记门窗块 | `at-hotel:door-window-tag` | 给已有块参照写入门窗标记 XDATA |
| 识别门窗块 | `at-hotel:door-window-scan` | 扫描已标记块/属性，自动写入房间洞口（去重） |
| 自动识别门窗 | `at-hotel:door-window-autotag` | 框选门窗块，自动推断房间/墙号/偏移/宽度并写入洞口 |
| 洞口/门窗列表 | `at-hotel:opening-list` | 在命令行列出房间洞口/门窗 |
| 门窗表 | `at-hotel:opening-schedule` | 导出洞口/门窗表 CSV |
| 门套五金表 | `at-hotel:door-schedule` | 导出门套/门扇尺寸/五金配置表 CSV |
| 五金汇总 | `at-hotel:hardware-summary` | 导出五金数量汇总 CSV |
| FF&E 目录 | `at-hotel:ffe-catalog-show` | 查看内置+已加载 FF&E 目录 |
| 加载 FF&E 目录 | `at-hotel:ffe-catalog-load` | 从 CSV 加载自定义 FF&E 目录并保存路径到图形 |
| 重载 FF&E 目录 | `at-hotel:ffe-catalog-autoload` | 按图形保存路径重新加载自定义目录 |
| 放置 FF&E | `at-hotel:ffe-place` | 按目录编号插入 FF&E 图块 |
| FF&E 清单 | `at-hotel:ffe-schedule` | 导出 FF&E 清单 CSV |
| 房间检查 | `at-hotel:room-check` | 检查缺房型/缺楼层/缺饰面/重复房号 |
| 检查报告 | `at-hotel:check-report` | 导出检查报告 CSV |
| 导出 Excel 工作簿 | `at-hotel:export-workbook` | 导出多工作表 Excel XML 工作簿（9 个 Sheet） |

## 数据约定

### 房间 XDATA

应用名：`AT_HOTEL`，每个值为 `KEY=VALUE` 字符串：

| 键 | 含义 | 示例 |
|---|---|---|
| `NO` | 房号（唯一） | `L1-101` |
| `TYPE` | 房型代码 | `STD-K` |
| `FLOOR` | 楼层 | `L1` |
| `SCHEME` | 饰面方案 | `S1` |
| `BRAND` | 品牌标准 | `STD` |
| `FIN_FLOOR` | 地面饰面 | `ST-01` |
| `FIN_WALL` | 墙面饰面 | `WP-01` |
| `FIN_CEILING` | 天花饰面 | `PT-01` |
| `FIN_SKIRTING` | 踢脚 | `SK-01` |
| `FIN_WET` | 防水/湿区饰面 | `WT-01` |
| `FIN_TRIM` | 收口 | `TR-01` |

房间边界支持闭合 `LWPOLYLINE` / `POLYLINE`；面积按多边形鞋带公式计算。

### FF&E XDATA

应用名：`AT_HOTEL_FFE`，写在 `INSERT` 图块参照上：

| 键 | 含义 |
|---|---|
| `ROOM` | 所属房号 |
| `CODE` | FF&E 编号，如 `BED-K` |
| `NAME` | 名称 |
| `CAT` | 类别（固定家具/活动家具/洁具/软装） |
| `SPEC` | 规格 |

图层：`AT-HOTEL-ROOM`（示例房间边界）、`AT-HOTEL-FFE`（FF&E 图块）。

### 标注/饰面/立面 XDATA 标记

| 应用名 | 写在图元 | 键 | 用途 |
|---|---|---|---|
| `AT_HOTEL_LABEL` | 房号标注 TEXT | `ROOM`、`PART` | 重复标注时自动替换旧标注 |
| `AT_HOTEL_FINISH` | 地面 HATCH / 饰面 TEXT | `ROOM`、`PART` | 饰面平面表达，可整体/按房间清理 |
| `AT_HOTEL_CEILING` | 天花 HATCH / TEXT | `ROOM`、`PART` | 天花平面表达，可整体/按房间清理 |
| `AT_HOTEL_ELEV` | 立面框/分格线/TEXT | `ROOM`、`PART` | 墙面立面展开，可整体/按房间清理 |
| `AT_HOTEL_DOORWIN` | 门窗块 INSERT | `ROOM`/`WALL`/`OFFSET`/`WIDTH`/`HEIGHT`/`SILL`/`CODE`/`KIND` | 门窗块标记，供扫描识别 |

饰面平面图层：`AT-HOTEL-FIN-FLOOR`、`AT-HOTEL-FIN-WALL`、`AT-HOTEL-FIN-CEILING`；
立面图层：`AT-HOTEL-ELEV`、`AT-HOTEL-ELEV-OPEN`；图例图层：`AT-HOTEL-LEGEND`；
标注图层：`AT-HOTEL-ANNO`。

### 洞口 XDATA

应用名：`AT_HOTEL_OPEN`，写在房间边界多段线上，每个洞口一条字符串：

```text
基本格式：   墙序号(1起)|距墙起点偏移|洞宽|洞高|窗台高
带编号格式： 墙序号|偏移|洞宽|洞高|窗台高|编号|类型
示例：       1|500|900|2100|0|D-01|DOOR
```

- `at-hotel:ai-opening-list` 保持返回基本 5 元组；
- `at-hotel:ai-opening-detail-list` 返回 7 元组（含编号、类型）；
- `at-hotel:ai-opening-schedule` 导出完整门窗/洞口表；
- `at-hotel:ai-door-schedule` 导出含分类/门套/门扇/五金的门套五金表；
- `at-hotel:ai-hardware-summary` 汇总全部五金数量。

### 门套与五金规则

`at-hotel:ai-door-schedule` 按洞口类型与编号自动分类并推算门套/五金：

| 分类 | 识别关键字（编号/类型） | 门套宽 | 门扇尺寸 | 五金配置 |
|---|---|---|---|---|
| 房门 | `DOOR`、`D-` | 60mm | 洞宽−120 × 洞高−60 | 房门锁+合页x3+门吸 |
| 卫生间门 | `BATH`、`WC`、`卫生间`、`浴室` | 50mm | 洞宽−100 × 洞高−50 | 卫浴门锁+合页x3+门吸 |
| 防火门 | `FIRE`、`FHM`、`FM`、`FD-`、`防火` | 60mm | 洞宽−120 × 洞高−60 | 防火门锁+闭门器+防火合页x3+门吸+顺序器 |
| 窗 | `WINDOW`、`WIN` | — | 洞口尺寸 | 窗执手x2+滑撑x2+窗锁 |
| 洞口 | 其他 | — | 洞口尺寸 | — |

`at-hotel:ai-hardware-summary` 按 `+` 拆分五金配置并解析 `xN` 数量，
按五金名称累加数量与门窗数。

### 门窗块自动推断

`at-hotel:ai-door-window-autotag` 支持自动推断：

- **房间**：按块包围盒中心点判断落在哪个房间多边形内
- **墙号与偏移**：取块中心到房间最近的墙边，沿墙投影计算偏移
- **宽度**：优先 `ATTRIB[WIDTH]`；否则用块包围盒在墙方向上的投影宽度
- **高度/窗台**：优先形参，其次 `ATTRIB[HEIGHT]` / `ATTRIB[SILL]`；缺省门 2100/0、窗 1500/900
- **编号/类型**：优先形参，其次 `ATTRIB[CODE]` / `MARK`、`KIND` / `TYPE`，否则用块名/类型判断

交互命令 `at-hotel:door-window-autotag` 会框选图块、逐个推断标记，并自动执行一次扫描写入洞口。

### 门窗块标记

`at-hotel:ai-door-window-tag` 给已有块参照写入 `AT_HOTEL_DOORWIN` XDATA；
`at-hotel:ai-door-window-scan` 扫描所有 INSERT：

1. 优先读取 `AT_HOTEL_DOORWIN` XDATA；
2. 没有 XDATA 时读取 ATTRIB：`ROOM`/`ROOM_NO`、`WALL`/`WALL_INDEX`、
   `OFFSET`、`WIDTH`、`HEIGHT`、`SILL`、`CODE`/`MARK`、`KIND`/`TYPE`；
3. 自动去重后写入对应房间的 `AT_HOTEL_OPEN` 洞口数据。

### 饰面工程量计算口径

- 地面面积 = 房间面积；天花面积 = 房间面积
- 墙面面积 = 周长 × 墙高 − 全部洞口面积
- 踢脚长度 = 周长 − 窗台高为 0 的洞口宽度（门洞）
- 收口长度 = 周长
- 防水面积 = 房间填写了防水饰面编号时取房间面积
- 汇总表按「编号 + 部位 + 单位」累加数量和房间数

### 饰面样式映射

`at-hotel:finish-style` 按编号前缀/关键字选择 HATCH 图案、比例和 ACI 颜色：

- 石材 `ST-*` / `STONE` / `石材` → `ANSI32`，比例 120
- 木作 `WD*` / `WOOD` / `木` → `ANSI31`，比例 60
- 瓷砖 `TL*` / `TILE` / `砖` / `瓷` → `ANSI37`，比例 150
- 涂料 `PT*` / `PAINT` / `涂料` → `ANSI31`，比例 200
- 金属 `MT*` / `METAL` / `金属` → `ANSI33`，比例 100
- 其他 → `ANSI31`，比例 100；颜色由编号哈希到调色板，保证同编号同色

## 自定义 FF&E 目录

从 CSV 加载项目真实 FF&E 目录，格式（表头可选）：

```csv
CODE,NAME,CAT,SPEC,W,H,BLOCK
CUSTOM-BED,定制大床,活动家具,2000x2000,2000,2000,AH-BED-K
```

```lisp
(at-hotel:ai-ffe-catalog-load "d:/hotel-ffe.csv")
(at-hotel:ffe-catalog-get "CUSTOM-BED")
(at-hotel:ai-ffe-place "L1-101" "CUSTOM-BED" '(3000 7000) 0)
```

- `BLOCK` 指定图形中已有的真实图块名，放置时优先使用该块；
- 同编号自定义项覆盖内置示例项；
- `ai-ffe-catalog-load` 会把 CSV 路径保存到图形字典（`AT_HOTEL` / `FFE_CATALOG_FILE`）；
- 重开图形后可调用 `at-hotel:ai-ffe-catalog-autoload` 按保存路径重新加载；
- 示例文件：`ffe-catalog-sample.csv`。

## 内置 FF&E 示例目录

| 编号 | 名称 | 类别 | 规格 |
|---|---|---|---|
| `BED-K` | 双人床 | 活动家具 | 1800x2000 |
| `BED-T` | 单人床 | 活动家具 | 1200x2000 |
| `NIGHT` | 床头柜 | 活动家具 | 500x450 |
| `WARDROBE` | 衣柜 | 固定家具 | 2000x600 |
| `DESK` | 书桌 | 固定家具 | 1200x600 |
| `TV` | 电视/背景墙 | 固定家具 | 1400x120 |
| `MINIBAR` | 迷你吧 | 固定家具 | 900x550 |
| `SOFA` | 沙发 | 活动家具 | 1600x800 |
| `TABLE` | 茶几 | 活动家具 | 800x800 |
| `CHAIR` | 座椅 | 活动家具 | 500x500 |
| `VANITY` | 洗手台 | 洁具 | 1200x550 |
| `TOILET` | 坐便器 | 洁具 | 400x700 |
| `SHOWER` | 淋浴房 | 洁具 | 900x900 |
| `CURTAIN` | 窗帘 | 软装 | 2000x120 |

内置块名为 `AH-<编号>`，是演示占位符号；正式项目可替换同名块定义，或用
`at-hotel:ai-ffe-place-block` 指定自定义块。

## AI 调用

以下入口无交互、不取点、不弹窗，可直接由 MCP `eval_lisp_with_result` 调用。
失败时用 `princ` 输出中文原因并返回 `nil`。

| 函数 | 参数 | 说明 / 示例 |
|---|---|---|
| `at-hotel:ai-demo` | `pt` | 创建标准大床房示例，返回 `(("ROOM" . rec) ("FFE" . ents))` |
| `at-hotel:ai-room-define` | `ent room-no rtype floor scheme brand` | 登记/更新房间；`brand` 可传 `nil` 或 `""` |
| `at-hotel:ai-room-get` | `room-no` | 读取房间记录 alist |
| `at-hotel:ai-room-list` | — | 返回排序后的房间记录表 |
| `at-hotel:ai-room-clone` | `src-no new-no dx dy` | 复制房间边界/饰面/FF&E 到平移位置 |
| `at-hotel:ai-room-mirror` | `src-no new-no p1 p2` | 关于直线镜像房间/FF&E |
| `at-hotel:ai-room-array` | `src-no start-no dx dy count` | 等距复制 `count` 间，房号递增 |
| `at-hotel:ai-room-check` | — | 检查全部房间，返回 `((房号 代码 说明) ...)` |
| `at-hotel:ai-room-check-one` | `room-no` | 只查一个房号 |
| `at-hotel:ai-finish-set` | `room-no key value` | 设置饰面；`key` 支持 `floor/wall/ceiling/skirting/wet/trim` 或中文 |
| `at-hotel:ai-finish-get` | `room-no key` | 读取饰面编号 |
| `at-hotel:ai-finish-batch-set` | `floor rtype key value` | 按楼层/房型批量设置饰面，返回修改数量 |
| `at-hotel:ai-room-batch-update` | `floor rtype field value` | 批量修改 `TYPE/FLOOR/SCHEME/BRAND`，返回数量 |
| `at-hotel:ai-room-label` | `room-no` | 生成房号 + 房型/面积标注，返回图元名表 |
| `at-hotel:ai-room-labels` | — | 为全部房间生成标注 |
| `at-hotel:ai-room-label-clear` | `room-no` | 清标注；`"*"` 或空=全部 |
| `at-hotel:ai-finish-plan` | `room-no` | 按饰面样式生成地面 HATCH + 地/墙/顶饰面编号 |
| `at-hotel:ai-finish-plans` | — | 为全部房间生成饰面平面表达 |
| `at-hotel:ai-finish-plan-clear` | — | 删除全部饰面平面表达 |
| `at-hotel:ai-ceiling-plan` | `room-no` | 生成天花样式化 HATCH + 天花饰面编号 |
| `at-hotel:ai-ceiling-plans` | — | 为全部房间生成天花平面表达 |
| `at-hotel:ai-ceiling-plan-clear` | — | 删除全部天花平面表达 |
| `at-hotel:ai-finish-legend` | `pt` | 在 pt 生成饰面图例（图案色块/编号/房间数/面积） |
| `at-hotel:ai-finish-legend-clear` | — | 删除饰面图例 |
| `at-hotel:ai-finish-quantity` | `file wall-height` | 逐间饰面工程量；`wall-height` 缺省 3000 |
| `at-hotel:ai-finish-summary` | `file wall-height` | 按饰面编号汇总工程量 |
| `at-hotel:ai-wall-elevation` | `room-no origin height panel-w` | 展开四面墙立面 + 洞口；`height` 缺省 3000，`panel-w` 缺省 1200 |
| `at-hotel:ai-wall-elevation-clear` | — | 删除全部立面展开图元 |
| `at-hotel:ai-opening-add` | `room-no wall-index offset width height sill` | 添加基本洞口，返回 5 元组列表 |
| `at-hotel:ai-door-window-add` | `room-no wall-index offset width height sill code kind` | 添加带编号/类型门窗，返回 7 元组列表 |
| `at-hotel:ai-opening-list` | `room-no` | 返回基本洞口表（5 元组） |
| `at-hotel:ai-opening-detail-list` | `room-no` | 返回洞口详情（墙/偏移/宽/高/台/编号/类型） |
| `at-hotel:ai-door-window-list` | `room-no` | 同 `ai-opening-detail-list` |
| `at-hotel:ai-opening-clear` | `room-no` | 清除房间全部洞口，返回清除数量 |
| `at-hotel:ai-opening-schedule` | `file` | 导出门窗/洞口表 CSV |
| `at-hotel:ai-door-schedule` | `file` | 导出门套/门扇/五金配置表 CSV（含分类） |
| `at-hotel:ai-hardware-summary` | `file` | 导出五金名称/数量/门窗数汇总 CSV |
| `at-hotel:ai-door-window-tag` | `ent room-no wall-index offset width height sill code kind` | 给块参照写门窗标记 XDATA |
| `at-hotel:ai-door-window-scan` | — | 扫描已标记块/匹配属性，写入洞口并去重 |
| `at-hotel:ai-door-window-autotag` | `ent room-no code kind height sill` | 自动推断房间/墙/偏移/宽度并写入块标记；后 5 项可传 nil |
| `at-hotel:ai-finish-schedule` | `file` | 返回饰面表；`file` 非空时写 UTF-8 CSV |
| `at-hotel:ai-room-schedule` | `file` | 返回房间基本表；`file` 非空时写 CSV |
| `at-hotel:ai-check-report` | `file` | 返回检查报告；`file` 非空时写 CSV |
| `at-hotel:ai-export-workbook` | `file wall-height` | 导出多工作表 Excel XML 工作簿，返回路径 |
| `at-hotel:ai-ffe-catalog` | — | 返回内置 + 自定义 FF&E 目录 |
| `at-hotel:ai-ffe-catalog-load` | `file` | 从 CSV 加载自定义 FF&E 目录，自动保存路径，返回本次加载项 |
| `at-hotel:ai-ffe-custom-catalog` | — | 返回当前会话自定义 FF&E 目录 |
| `at-hotel:ai-ffe-catalog-reset` | — | 清空当前会话自定义目录 |
| `at-hotel:ai-ffe-catalog-path` | — | 读取图形保存的目录 CSV 路径 |
| `at-hotel:ai-ffe-catalog-save-path` | `file` | 保存目录 CSV 路径到图形 |
| `at-hotel:ai-ffe-catalog-autoload` | — | 按保存路径重新加载目录 |
| `at-hotel:ai-ffe-place` | `room-no code pt rot` | 放置 FF&E；`rot` 为弧度 |
| `at-hotel:ai-ffe-place-block` | `room-no code pt rot blk` | 使用已有自定义块放置 FF&E |
| `at-hotel:ai-ffe-clear` | `room-no` | 删除房间内全部 FF&E，返回删除数量 |
| `at-hotel:ai-ffe-schedule` | `file` | 返回 FF&E 清单；`file` 非空时写 CSV |

示例：

```lisp
(at-hotel:ai-room-define (car (entsel)) "L1-101" "STD-K" "L1" "S1" "STD")
(at-hotel:ai-finish-set "L1-101" "墙面" "WP-01")
(at-hotel:ai-ffe-place "L1-101" "BED-K" '(600 3700) 0)
(at-hotel:ai-room-clone "L1-101" "L1-102" 4500 0)
(at-hotel:ai-room-mirror "L1-101" "L1-103" '(0 0) '(0 10000))
(at-hotel:ai-room-array "L1-101" "L1-104" 0 9000 3)

;; 批量修改 + 图纸表达
(at-hotel:ai-finish-batch-set "L1" "STD-K" "墙面" "WP-02")
(at-hotel:ai-room-batch-update "L1" "STD-K" "SCHEME" "S2")
(at-hotel:ai-room-labels)
(at-hotel:ai-finish-plans)
(at-hotel:ai-finish-legend '(12000 0))
(at-hotel:ai-opening-add "L1-101" 1 500 900 2100 0)
(at-hotel:ai-door-window-add "L1-101" 1 300 900 2100 0 "D-01" "DOOR")
(at-hotel:ai-opening-schedule "d:/hotel-openings.csv")
(at-hotel:ai-door-schedule "d:/hotel-doors.csv")
(at-hotel:ai-hardware-summary "d:/hotel-hardware.csv")
(at-hotel:ai-wall-elevation "L1-101" '(6000 0) 3000 1200)
(at-hotel:ai-ceiling-plans)
(at-hotel:ai-finish-summary "d:/hotel-qty-summary.csv" 3000)
(at-hotel:ai-finish-quantity "d:/hotel-qty.csv" 3000)
(at-hotel:ai-export-workbook "d:/hotel-workbook.xml" 3000)
```

Excel 工作簿包含 9 个工作表：

- 房间表
- 饰面表
- FF&E 清单
- 门窗表
- 门套五金表
- 五金汇总
- 逐间工程量
- 饰面汇总
- 检查报告

说明：工作簿为 SpreadsheetML 2003 XML（`.xml`），Excel / WPS 可直接打开并保留多工作表；
不是二进制 `.xlsx`。

## 数据检查

`at-hotel:ai-room-check` 当前检查：

- 房号重复 / 缺少房型 / 缺少楼层
- 房间面积无效（≤ 0）
- 缺少地面/墙面/天花/踢脚饰面
- 房型包含 `BATH`/`WC`/`卫生间`/`浴室` 时缺少防水饰面
- FF&E 缺编号 / FF&E 所属房间不存在 / 同房间同编号同位置重复 / 房间未布置 FF&E

## 自测

纯逻辑自测（不绘图、不点选）：

```lisp
(load "w:/atlisp/packages/at-hotel/test.lsp")
(at-hotel:test-run)   ;; 返回 T 表示全部通过（54 项）
```

## CAD 实测记录（2026-12-17）

- 环境：AutoCAD 24.1s (LMS Tech) / MCP（192.168.1.51），新建空白文档。
- 纯逻辑自测：45 项通过 / 0 失败。
- `at-hotel:ai-demo`：生成 4200×7600 房间，面积 31.92 m²，11 个 FF&E 图块；
  自动创建 `AH-BED-K` 等块定义（块内 16 个图元）。
- `ai-room-clone` / `ai-room-array` / `ai-room-mirror`：房号、面积、饰面和 FF&E 复制正常。
- 图纸表达：`ai-room-label` 生成 2 个标注；`ai-finish-plan` 生成 1 个样式化 HATCH + 3 个饰面标注；
  `ai-finish-legend` 生成 16 个图元（标题 + 5 条饰面记录）；`ai-wall-elevation` 生成 34 个立面图元。
- 门窗洞口：`ai-opening-add` 添加墙 1 洞口（偏移 500、宽 900、高 2100、窗台 0）；
  带洞口立面生成 38 个图元（增加洞口框、对角线和尺寸文字）；克隆房间时洞口一并复制。
- 门窗编号：`ai-door-window-add` 添加 `D-01 / DOOR` 后，详情表返回 7 元组；门窗表导出正常。
- 自定义 FF&E 目录：从 CSV 加载 `CUSTOM-BED`（图块 `AH-BED-K`），成功放置并进入 FF&E 清单；
  加载后自动保存路径，清空内存目录后可 `ai-ffe-catalog-autoload` 成功重载。
- 门窗块识别：给已有 INSERT 标记 `W-01 / WINDOW`，`ai-door-window-scan` 新增 1 条洞口；
  再次扫描返回 `nil`（去重正常）。
- 天花平面：生成 1 个 HATCH + 1 个天花编号文字。
- 饰面工程量：逐间表 3 间房、汇总表 5 条饰面；L1-101 墙面面积 = 23.6×3 − 0.8×2.1 = 69.12 m²。
- Excel 工作簿：导出 7 个工作表、45 行、20,190 字节，XML 解析校验通过。
- 门窗自动推断：在 L1-101 墙 1 插入块后调用 `ai-door-window-autotag`，
  推断结果为 `(L1-101 1 2100.0 1800.0 2100.0 0.0 AH-BED-K DOOR)`，扫描后成功写入洞口。
- 批量修改：按 `L1`/`STD-K` 批量改墙面饰面和方案，返回 2 间；重复生成自动替换旧图元。
- 检查：清空饰面检出 `NO_FINISH`/`NO_WET`；清空 FF&E 检出 `NO_FFE`；恢复后无问题。
- CSV：UTF-8 中文表头与数据写入正常（当前 CAD 支持 `open "w" "utf8"`）。

## 已知限制

- 内置 FF&E 块是简化占位符号，不含精细家具造型；生产项目请使用真实图块替换。
- 未做自动房间边界识别；需先有闭合多段线或由其他工具生成。
- 房间面积按外轮廓多边形计算，暂不支持内洞扣除。
- 饰面平面表达当前为地面样式化 HATCH + 三行饰面编号 + 饰面图例；未做墙/顶独立填充。
- 墙面立面展开已支持洞口矩形/对角线和尺寸标注；洞口为手工数据/API 添加，暂不自动识别门窗块。
- 饰面图案按编号关键字粗略映射，未读取材料库真实图案/颜色。
- 自定义 FF&E 目录条目只在当前 CAD 会话生效；图形只保存 CSV 路径，重开图形后需 `ai-ffe-catalog-autoload`。
- 门窗块识别需要块带 `AT_HOTEL_DOORWIN` XDATA 或匹配 ATTRIB 标签；自动推断模式按包围盒近似宽度，
  门块带开启弧线时宽度可能偏大，建议用 `WIDTH` 属性或手动标记修正。
- 工程量按多边形面积/周长与洞口近似计算，未扣除壁龛、造型等细节。
- Excel 导出为 SpreadsheetML 2003 XML（`.xml`），非二进制 `.xlsx`；适合免 Office COM 的跨平台输出。
- FF&E 复制会复制图块名、插入点、旋转、比例和 XDATA；自定义块的属性（ATTRIB）暂不复制。
- 暂未与 `at-material` 材料目录、`at-bim` IFC、`3d-viewer` 联动（见 PLAN.md）。
