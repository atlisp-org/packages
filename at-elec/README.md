# @lisp建筑电气

建筑电气设计工具：回路编号、电缆标注、负荷统计、设备统计与插入等。

## 依赖

- `at-pm` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-elec
```

或：
```lisp
(@:package-install "at-elec")
```

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `@elec:ai-load-stat sel` | 统计设备负荷，返回 `(("count" . n) ("total" . w) ("demand" . w) ("factor" . k) ("Pjs" . w) ("Qjs" . var) ("Sjs" . va) ("Ijs" . a) ("cos" . c) ("U" . v) ("groups" . (...)))`；`sel` 为 nil 时统计全图 INSERT |
| `@elec:ai-equip-stat sel` | 按块名统计设备数量，返回 `((名称 . 数量) ...)` |
| `@elec:ai-circut-numbering sel prefix start` | 给曲线回路编号，返回编号数量 |
| `@elec:ai-cable-label ent cable-type` | 给曲线标注电缆型号，返回文字 ename |
| `@elec:ai-battery-line pts symbol` | 沿折线画电池组连线，每节点长短线电池符号，返回图元表 |
| `@elec:ai-power-line pts towers` | 折线电杆线，每节点短竖线 + 横担，返回图元表 |
| `@elec:ai-insert-equip name pt watt circuit` | 按属性模板插入设备块（自动补功率/回路号属性），返回块 ename 或 nil |
| `@elec:ai-set-equip-attrs ent watt circuit` | 给已有设备块补充/更新功率、回路号属性，返回块 ename 或 nil |
| `@elec:ai-imv-normalize text` | 解析标准化 CSV/TSV 设备表文本，返回 `status/format/columns/input_rows/row_count/valid_rows/rows/issues/error/json`；空文件/坏格式/缺列返回结构化 `error` |
| `@elec:ai-imv-file path out-json` | 解析设备表文件（UTF-8），`out-json` 非空时写出 JSON 报告；返回结果 alist（含 `source`/`json`/`json_file`） |
| `@elec:ai-imv-expand-tags spec` | 展开位号区间（`M01-M07`、`QF1-QF5`、`M01-03`），返回位号列表；非法区间保留原 token |

```lisp
;; 全图设备负荷
(@elec:ai-load-stat nil)
;; 指定选择集设备统计
(@elec:ai-equip-stat (ssget '((0 . "INSERT"))))
;; 编号 5 条回路，前缀 WL，从 1 开始
(@elec:ai-circut-numbering (ssget '((0 . "LINE"))) "WL" 1)
```

## 电气辅助（elec-extra.lsp，简化版，未 CAD 实测）

菜单组「电气2」，2 个参数化入口；走形参、成功返回图元表、失败返回 nil
（只 `princ` 提示），几何为简化轮廓，未做 CAD 实测。

| 函数 | 参数 | 说明 |
|---|---|---|
| `@elec:ai-battery-line` | `pts symbol` | 折线 + 每节点长短线电池符号，`symbol` 为符号旁文字（可空） |
| `@elec:ai-power-line` | `pts towers` | 折线 + 每节点电杆（短竖线 + 横担），`towers` 为杆高（缺省 800） |

```lisp
(@elec:ai-battery-line '((0 0) (3000 0) (3000 2000)) "B1")
(@elec:ai-power-line '((0 0) (5000 0) (10000 0)) 800)
```

交互入口 `@elec:battery-line` / `@elec:power-line`，从菜单「电气2」调用。

## 源文件

| 文件 | 说明 |
|------|------|
| `at-elec.lsp` | 菜单、交互命令 |
| `ai.lsp` | AI 无交互入口 |
| `elec-extra.lsp` | 电气辅助（电池连线、电力线，简化版） |
| `elec-table.lsp` | 回路清单 / 配电箱关联 / BOM 汇总 / 表格落图 / 导入校验 |
| `elec-imv.lsp` | 设备表（IMV）表头别名归一 / CSV-TSV 解析 / 位号区间展开 / 问题清单 / JSON |
| `readme-elec.dwg` | |
| `example-elec.dwg` | |
| `开关.dwg` / `插座.dwg` / `灯具.dwg` / `配电箱.dwg` / `断路器.dwg` / `电表.dwg` | 随包内置设备最小图块库（F3） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.1.8

## 许可证

请查看源码获取许可信息


## 回路表 / BOM / 配电箱关联（elec-table.lsp，2026-12-19）

菜单「@电气」新增「回路表」「BOM 表」两项。数据行统一为字符串键 alist：

```lisp
(("回路号" . "") ("设备" . "") ("型号" . "") ("数量" . 0)
 ("功率" . 0.0) ("计算负荷" . 0.0) ("电缆" . "")
 ("长度" . 0.0) ("备注" . ""))
```

`功率 = 属性功率 × 数量`，`计算负荷 = 功率 × @elec:demand-factor`（默认 0.7）。

| 函数 | 参数 | 返回 | 说明 |
|---|---|---|---|
| `@elec:ai-circuit-list` | `sel` | 行 alist 列表 | 扫描设备块属性（回路号/回路/回路编号/CIRCUIT、设备/名称/型号、数量、功率/POWER、电缆/电缆型号、长度、备注）、附近回路编号文字（配置前缀-数字或含「回路」）与电缆文字、回路线长度；`sel` nil=全图 |
| `@elec:ai-panel-circuits` | `panel sel` | alist/nil | 配电箱关联：返回 `(("面板" . 名) ("属性" . alist) ("bbox" . (minpt maxpt)) ("回路" . (号...)) ("回路线" . (ename...)) ("设备" . (行...)))`；`panel` nil 时按 `@elec:panel-blkname` 自动找块；回路线按端点在包围盒内或线段/采样折线与包围盒相交收集 |
| `@elec:ai-bom-rows` | `sel` | 行 alist 列表/nil | 按 回路号/设备/型号/电缆 汇总 数量/功率/长度，并重算计算负荷 |
| `@elec:ai-circuit-table` | `sel pt` | 表格 ename/nil | 生成回路表（优先 `at-stat:make-table`，失败退回 `table:make`） |
| `@elec:ai-bom-table` | `sel pt` | 表格 ename/nil | 生成 BOM 表 |
| `@elec:circuit-table` / `@elec:bom-table` | — | 表格 ename/nil | 交互入口（菜单「回路表」「BOM 表」） |
| `@elec:ai-import-rows` | `rows` | alist | 校验行 alist 列表或二维表（首行表头）：缺少必需列（回路号/设备/功率）、重复回路号、功率非数字；返回 `(("ok" . 通过行数) ("errors" . (说明...)) ("rows" . 规范化行表))` |
| `@elec:ai-clipboard-import` | — | alist/nil | 读剪贴板表格文本（制表符/逗号，首行表头）后调用 `ai-import-rows`（剪贴板库 lazy require） |

配置：`@elec:circuit-text-radius`（回路/电缆文字与图元关联半径，默认 1000.0）。

说明：

- 显式传入选择集时，选中的无标注曲线也会生成行（备注「回路线」）；全图模式只收
  附近有回路编号文字或电缆文字的曲线，避免把普通图线计入。
- 导入校验中错误行仍保留在 `rows` 中便于修正；重复回路号报在第 2 条及之后的行。

```lisp
(@elec:ai-circuit-list nil)
(@elec:ai-panel-circuits nil nil)
(@elec:ai-bom-rows nil)
(@elec:ai-circuit-table nil '(0 0 0))
(@elec:ai-import-rows '(("回路号" "设备" "功率") ("WL-01" "灯" "abc")))
```

## 设备下载竞态修复（2026-12-28，0.1.4）

「插入设备」下载缺失 dwg 后原先固定 `sleep 3` 等待，现改为
`@:down-pkg-file` 返回值检查 + `findfile` 重试（每 1 秒、最多 10 次），
由内部函数 `@elec:down-dwg` 完成；成功返回本地路径，失败返回 nil 并提示原因。
交互行为不变：文件落盘后插入，仍缺失则提示「未找到设备文件」。

## 设备块库本地化（F3，2026-12-28）

6 类设备最小图块随包内置：`开关.dwg`、`插座.dwg`、`灯具.dwg`、`配电箱.dwg`、
`断路器.dwg`、`电表.dwg`（已加入 `pkg.lsp` 的 `:FILES`）。「插入设备」优先使用
包内本地文件，不再下载；仅本地缺失时才回退服务器下载（保留原来的下载重试逻辑）。

| 函数 | 说明 |
|---|---|
| `@elec:equip-dir` | 返回 at-elec 包目录（优先 `@::package-path`，退回 `@:*prefix*` + `packages/at-elec/`） |
| `@elec:equip-file name` | 返回本地设备 dwg 完整路径（包目录 / `packages/at-elec/`），缺失返回 nil |

## 回路编号 UX（I5，2026-12-28，0.1.5）

「回路编号」选中回路线后编号，新增方向与偏移选项，编号文字放入指定图层并与回路线编组。

| 配置 | 默认 | 说明 |
|---|---|---|
| `@elec:circut-offset` | `200.0` | 文字距回路线的偏移距离 |
| `@elec:circut-direction` | `"above"` | 方向：`above` 上方 / `below` 下方 / `along` 沿线 |
| `@elec:circut-layer` | `"ELEC-CIRCUIT"` | 编号文字图层（空串沿用当前层），不存在自动创建 |
| `@elec:circut-group` | `T` | 编号文字与对应回路线自动编组（组名如 `WL-01`） |

| 函数 | 说明 |
|---|---|
| `@elec:circut-numbering-core sel prefix start offset dir lay group-p` | 编号核心：`offset`/`dir`/`lay`/`group-p` 为 nil 时取配置；返回编号数量并更新 `@elec:circut-start` |
| `@elec:ai-circut-numbering sel prefix start` | 保持原三参契约，方向/偏移/图层/编组取配置，返回编号数量 |
| `@elec:circut-numbering` | 交互入口：选择方向（上方(A)/下方(B)/沿线(L)）与偏移距离（回车取配置）后选线编号 |

```lisp
;; 沿线上侧偏移 300，放入 ELEC-CIRCUIT 层并编组
(@elec:circut-numbering-core (ssget '((0 . "LINE"))) "WL" 1 300 "along" "ELEC-CIRCUIT" T)
```

CAD 真机 MCP 实测（AutoCAD 24.1s，`new_document` 临时文档，未保存）：
- 上方偏移 200：`WL-01`，对齐点 `(500.0 200.0 0.0)`，图层 `ELEC-CIRCUIT`；
- 下方偏移 150：`WL-02`，对齐点 `(500.0 350.0 0.0)`；
- 沿线偏移 200（45° 线）：`WL-03`，旋转 `0.7854`，对齐点 `(358.579 641.421 0.0)`；
- `@elec:ai-circut-numbering` 三参入口返回 `1`，`circut-start` 更新为 `11`；
- 组 `WL-01`/`WL-02`/`WL-03`/`WL-10` 创建成功，组内图元数 `2`（回路线 + 编号文字）。

## 电气说明炸开检查（I3，2026-12-28，0.1.6）

`@elec:draw-readme` 修正炸开顺序与失效 ename 检查：

- 删除 `vla-explode` 之后对原 ename 的 `entity:getdxf` 判断及无条件 `vla-delete`；
- 插入后先 `(entget readme-elec)` 校验块参照有效，再以 `vl-catch-all-apply`
  调用 `vla-explode`；成功时块参照由 CAD 自动删除，若仍存在才补删；
- 炸开失败保留原块引用并在命令行提示原因。

CAD 真机 MCP 验证（AutoCAD 24.1s 临时文档，未保存）：炸开 `readme-elec`
块后 `entget` 原 ename 返回 nil、无错误，确认 `vla-explode` 已自动删除块引用。

## 负荷计算深化（F5，2026-12-28，0.1.7）

负荷统计按设备类型（照明/插座/动力/其他）分组计算，输出完整 Pjs/Qjs/Sjs/Ijs：

- 设备分组由块属性（设备类型/类型/类别/系统/LOADTYPE/TYPE、设备/名称/型号）与块名综合判定：
  含“插座/SOCKET/PLUG”→插座，含“照明/灯/LAMP/LIGHT”→照明，
  含“动力/风机/水泵/电机/空调/电梯/MOTOR/PUMP/FAN/HVAC/POWER”→动力，其余→其他。
- 计算式：`Pjs = Pe × Kd × Pj`，`Qjs = Pjs × tanφ`，`Sjs = √(Pjs² + Qjs²)`，
  `Ijs = Sjs / (√3 × U)`；综合功率因数 `cos = Pjs / Sjs`。
- `@elec:stat-load` / `@elec:ai-load-stat` 保留既有 `count/total/demand/factor`
  键（`demand = Pjs`，`factor = Pjs/total` 等效 Kd），并新增 `Pjs/Qjs/Sjs/Ijs/cos/U/groups`；
  `groups` 每项含 `group/count/total/Kd/Pj/cos/Pjs/Qjs/Sjs/Ijs` 明细。
- `@elec:load-stat` 交互命令列出全套结果与各分组明细。

| 配置 | 默认 | 说明 |
|---|---|---|
| `@elec:load-voltage` | `380.0` | 计算电压 U(V) |
| `@elec:demand-factor` / `@elec:calc-factor` / `@elec:power-factor` | `0.7` / `1.0` / `0.85` | 其他/未分组设备的 Kd / Pj / cosφ |
| `@elec:kd-lighting` / `@elec:pj-lighting` / `@elec:cos-lighting` | `0.9` / `1.0` / `0.9` | 照明分组 Kd / Pj / cosφ |
| `@elec:kd-socket` / `@elec:pj-socket` / `@elec:cos-socket` | `0.8` / `1.0` / `0.85` | 插座分组 Kd / Pj / cosφ |
| `@elec:kd-power` / `@elec:pj-power` / `@elec:cos-power` | `0.7` / `1.0` / `0.8` | 动力分组 Kd / Pj / cosφ |


## 设备属性模板（F6，2026-12-28，0.1.8）

插入设备时自动为设备块带「功率」「回路号」属性，供负荷统计与回路表直接读取。

- 交互命令「插入设备」：选择设备类型后弹出属性模板输入框，可填写功率（灯具默认 40、
  插座默认 100，其余默认 0）与回路号（如 `WL-01`）；确认后动态插入并写入属性，
  取消不插入。
- 属性标签可通过配置 `@elec:attr-watt-tag` / `@elec:attr-circuit-tag` 修改。
- 插入时自动为块定义补充不可见的 `ATTDEF`（属性定义），块参照缺少属性时会自动
  按原位置/角度/比例重建以生成属性；块内属性用普通 `ATTRIB` 写入，兼容既有统计逻辑。

| 函数 | 说明 |
|---|---|
| `@elec:equip-template name` | 返回属性模板 alist `((标签 . 默认值字符串) ...)` |
| `@elec:equip-ensure-attdefs blkname specs` | 确保块定义含 ATTDEF，返回新增数量 |
| `@elec:equip-apply-attrs ent specs` | 给块参照补属性并写入值，返回块 ename 或 nil |
| `@elec:ai-insert-equip name pt watt circuit` | 无交互插入并写入属性，返回块 ename |
| `@elec:ai-set-equip-attrs ent watt circuit` | 给已有块补/改属性，返回块 ename |

```lisp
;; 插入灯具，功率 40W，回路 WL-01
(@elec:ai-insert-equip "灯具" '(0 0 0) 40 "WL-01")
;; 修改已有设备的功率与回路号
(@elec:ai-set-equip-attrs (car (entsel)) 60 "WL-02")
```

## 设备表（IMV）标准化与位号区间展开（EQ-P1-5，0.2.0）

`elec-imv.lsp` 提供设备表 CSV/TSV 标准化入口，供负荷统计、回路表与表格生成复用：

- 表头中英别名归一：位号/代号/TAG、名称/设备/NAME、型号/规格/MODEL、功率/POWER(KW 换算 W)、
  控制方式/CONTROL、安全分类/SAFETY、数量/QTY、回路号/CIRCUIT、安装位置/LOCATION、备注/REMARK。
- CSV/TSV 支持引号字段、`""` 转义、CRLF、UTF-8/BOM；记录原始行号；列数不匹配的非法行
  保留并报 `MALFORMED_ROW`，多余单元格保留在 `列N` 字段，不静默截断。
- 位号区间展开：`M01-M07`、`QF1-QF5`、`M1-M10`、`QF-1-QF-5`、`M01-03`；支持多段规格以
  `; , 、` 分隔；倒置/过大区间保留原 token 并报 `BAD_RANGE`/`RANGE_TOO_LARGE`。
- 问题清单：`DUPLICATE_TAG`（重号）、`MISSING_CONTROL`、`MISSING_POWER`、`BAD_POWER`、
  `AMBIGUOUS_SAFETY`（安全分类空/待定/未知/其他等模糊值）、`MISSING_TAG`、
  `MISSING_COLUMN`、`MALFORMED_ROW`、`BAD_QUANTITY`、`UNKNOWN_COLUMN`、`DUPLICATE_HEADER`。
- 结构化错误：空文件 `EMPTY_FILE`、未闭合引号 `MALFORMED_CSV`、缺必需列 `MISSING_COLUMNS`、
  文件不可读 `FILE_NOT_FOUND`，返回 `status="error"` + `error` alist，不抛异常。
- 输出：标准化行表 `rows`（全字段 alist）、`issues` 问题清单与稳定 JSON 字符串 `json`；
  `@elec:ai-imv-file` 可同步写出 JSON 报告文件。

```lisp
(@elec:ai-imv-normalize "位号,名称,功率,控制方式\nM01-M03,灯,40,手动")
(@elec:ai-imv-expand-tags "QF1-QF5")
(@elec:ai-imv-file "C:/data/equip.tsv" "C:/data/equip.report.json")
```

夹具位于 `tests/fixtures/imv/`（中文/英文表头、CSV/TSV、区间位号、重号/缺列/非法行、
空文件、坏格式、UTF-8 BOM）；自测见 `at-elec/test.lsp` 的 `(@elec:test-imv)`。

## 电气联锁离线状态机校验（EQ-P2-1，0.2.1）

`elec-interlock.lsp` 提供离线联锁状态机校验入口，不依赖 CAD 图形，适合在改图/出图前
批量验证控制逻辑夹具：

- 规则（字符串键 alist）：`direction_change_delay_ms`（默认 200）、`estop_latch`、
  `leakage_latch`、`overtemp_latch`、`reset_requires_conditions_clear`、
  `estop_reset_requires_release`（布尔默认 T）。
- 动作：`forward` / `reverse` / `stop` / `reset` / `estop` / `estop_release` /
  `leakage_trip` / `leakage_clear` / `overtemp` / `overtemp_clear` / `tick`（`tick` 需非负 `ms`）。
- 模拟结果：每步 `ok/code/message`（`OK`、`ESTOP_TRIP`、`DENIED_TRIP`、`INTERLOCK_REVERSAL`、
  `INTERLOCK_DELAY`、`ESTOP_PRESSED`、`LEAKAGE_ACTIVE`、`OVERTEMP_ACTIVE` 等）与输出快照
  `motor_fwd/motor_rev/trip/alarm`，最终 `final` 状态；双方向输出互锁恒成立。
- 非法规则/动作返回 `status="error"` + `error.code`，不抛异常、不影响既有命令。

```lisp
(@elec:ai-interlock-simulate nil '("forward" "estop" "forward" "estop_release" "reset" "forward"))
(@elec:ai-interlock-selftest)
```

```bash
python3 scripts/validate_electrical_interlock.py --self-test
python3 scripts/test_validate_electrical_interlock.py
```

夹具位于 `tests/fixtures/interlock/cases.json`（正常/异常/边界/非法输入）；
自测见 `at-elec/test.lsp` 的 `(@elec:test-interlock)`。
