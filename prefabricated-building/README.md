# prefabricated-building - 装配式建筑

装配式建筑设计工具集。

## 源文件

| 文件 | 说明 |
|------|------|
| `prefabricated-building.lsp` | 主程序入口 |
| `steel-in-foundation` | 基础钢筋模块 |
| `gen-detail` | 详图生成模块 |
| `beam` | 梁构件模块 |
| `slab` | 板构件模块 |
| `rate` | 装配率计算（住建局 R5 / Z10） |
| `menus` | 菜单定义 |

## 依赖

- `base`

## 配置

无配置项。

## 安装

在 CAD 命令行执行：
```
@I prefabricated-building
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.3.0
- **分类**: 专用
- **开源**: 否

## 装配率计算（rate.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R5（需求 Z10，职责 5）。

口径：`装配率 = Σ(类别预制比例 × 类别权重) × 100%`。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `prefabricated-building:ai-rate` | `items params` | AI 入口：计算装配率，返回 parts/total/level/threshold/missing/rows |
| `prefabricated-building:rate` | — | 交互：输入五类比例 → 打印 → 可选 CSV |
| `prefabricated-building:ai-rate-table` | `src pt opts` | AI 入口：评分二维表出图（at-stat:make-table / table:make；可选 at-pm 图框） |
| `prefabricated-building:rate-draw` | — | 交互：输入五类比例 → 评分表出图 |
| `prefabricated-building:rate-csv` | `items file` | 计算并直接写 CSV |
| `prefabricated-building:rate-save` | `rows file` | 二维表写 CSV |
| `prefabricated-building:rate-show` | — | 显示权重与等级阈值 |
| `prefabricated-building:rate-load` | `file kind` | 加载权重/等级文件 |

```lisp
(prefabricated-building:ai-rate
 '(("vertical" . 0.3) ("horizontal" . 0.5) ("envelope" . 0.8)
   ("partition" . 0.6) ("finish" . 0.9)) nil)
;; => total 55.5，level「未达 A 级」
```

- 比例可输 0~1，或 0~100 的百分数（>1 自动除以 100）；负数记 0，超过 1 截断。
- 默认权重：竖向 0.30 / 水平 0.30 / 围护 0.15 / 内隔墙 0.10 / 装修 0.15。
- 默认等级阈值：A 级 ≥60、AA 级 ≥75、AAA 级 ≥90（示例）。
- 权重/等级可用 `@prefab:rate-weights-file`、`@prefab:rate-levels-file` 指向 `.lsp`
  文件整表替换（末表达式返回 alist）。
- ⚠ 权重与阈值均为示例，须按项目适用评价标准校核；本工具不出具评价结论。

### 评分表出图（R5.Z10d，2026-12-27 ✅）

```lisp
;; 传入 ai-rate 结果或比例 items；返回表格 ename
(prefabricated-building:ai-rate-table
 '(("vertical" . 0.3) ("horizontal" . 0.5) ("envelope" . 0.8)
   ("partition" . 0.6) ("finish" . 0.9))
 '(0 0 0)
 nil)
;; 先绘制 at-pm A3 标准图框，再在图框内左上角出表
(prefabricated-building:ai-rate-table
 '(("vertical" . 0.3) ("horizontal" . 0.5)) '(0 0 0)
 '(("frame" . "A3") ("with-sign" . T)))
```

- 表格优先调用 `at-stat:make-table`，不可用时回退 `table:make`；均按需懒加载。
- `opts` 为字符串键 alist：`"title"` 自定义标题、`"params"` 透传 `ai-rate`
  权重/等级、`"frame"` 图幅名（`"A0"`~`"A4"`，触发 `@pm:ai-insert-frame`）、
  `"with-sign"` 图签填充。
- 交互入口：菜单「装配建筑 → 装配率评分表」或 `(prefabricated-building:rate-draw)`。

## 构件 BOM 与生产状态（prefab-data.lsp，2026-12-25 ✅）

把构件块的属性提取为 BOM、写入/读取生产状态（XData），并导出
`atlisp.prefab.v1` JSON / CSV；菜单「装配建筑」新增「构件BOM」「生产状态」。

| 函数/命令 | 说明 |
|---|---|
| `prefabricated-building:ai-prefab-bom (ss opts)` | AI：构件 BOM，返回 `schema/generated/count/rows/duplicates/summary`；无有效构件返回 nil |
| `prefabricated-building:ai-prefab-status-set (sel status)` | AI：批量写生产状态到 XData，返回更新数；非法状态返回 nil |
| `prefabricated-building:ai-prefab-status-get (sel)` | AI：读取 `((handle id status) ...)` |
| `prefabricated-building:ai-prefab-export (path opts)` | AI：按扩展名导出 JSON（`atlisp.prefab.v1`）或 CSV |
| `prefabricated-building:prefab-bom` / `prefab-status` | 交互入口 |

配置：

| 配置 | 默认 | 说明 |
|---|---|---|
| `@prefab:block-rules` | `"PC-WALL*:墙板;PC-SLAB*:叠合板;PC-STAIR*:楼梯;PC-BEAM*:梁;PC-COLUMN*:柱;PC-BALCONY*:阳台板;*预制*:预制构件"` | 块名模式→构件类型 |
| `@prefab:attr-aliases` | `"id=编号,ID,构件编号,构件号;type=类型,TYPE;spec=规格,型号,SPEC;floor=楼层,FLOOR;zone=区域,分区,ZONE;volume=体积,VOLUME;weight=重量,WEIGHT;qty=数量,QTY;status=状态,STATUS"` | 属性别名 |
| `@prefab:status-values` | `"待产;在生产;已检;入库;发运"` | 允许状态 |
| `@prefab:regapp` | `"AT-PREFAB"` | 状态 XData 应用名 |

BOM 行字段：`id/type/spec/floor/zone/qty/volume/weight/status/handle`；
重复编号出现在 `duplicates`（`id/count/handles`）；`summary` 含
`by-type/total-qty/total-volume/total-weight`。

CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1 5 个 `PC-WALL-A` 构件）：
- `ai-prefab-bom`：`count=5`、`duplicates` 为 `PC-W-002 ×2`、`summary`
  `by-type 墙板 5 / total-qty 5 / total-volume 0.6 / total-weight 1500`；
- `ai-prefab-status-set` 选 2 个设「在生产」→ 返回 2，`ai-prefab-status-get` 读回；
  非法状态「乱写」返回 nil 且不修改；
- `ai-prefab-export` 输出 JSON（Python `json.loads` 通过、5 行/重复正确）与 CSV（表头+5 行）；
- lint 0 error；测试构件已清理。
