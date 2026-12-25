# at-bms — 智能建筑数据层（@lisp）

从 CAD 点位块/属性提取：点位表、设备台账、场景联动矩阵、能耗计量点位，并输出
`atlisp.bms.v1` JSON。定位为 CAD 数据层，**不涉及楼宇自控控制器/协议通信**。

## AI 调用（无交互）

| 函数 | 说明 |
|---|---|
| `(at-bms:ai-point-list ss opts)` | 点位表；opts `rules`/`rooms`/`include-unmatched` |
| `(at-bms:ai-device-ledger ss opts)` | 设备台账汇总（`total` + `rows` 按 type/model/floor） |
| `(at-bms:ai-scene-matrix opts)` | 场景 CSV（`scene-sample.csv`：场景,触发条件,设备编号,动作,备注）→ 矩阵 |
| `(at-bms:ai-energy-points ss opts)` | 过滤 METER*/计量表计点位 |
| `(at-bms:ai-export path opts)` | 导出 `atlisp.bms.v1` JSON（points/ledger/scenes/energy/summary） |

### 规则与属性

- 块名规则：`LIGHT*/灯*/照明*→照明`、`AC*/空调*/HVAC*→空调`、`ACS*/门禁*→门禁`、
  `CCTV*/CAM*/摄像*→摄像头`、`SENSOR*/传感*→传感器`、`PANEL*/面板*→面板`、
  `METER*/电表*/水表*→计量表计`。
- 属性别名：`编号/ID/设备编号/位号`、`型号`、`楼层`、`房间`、`协议`、`点位`、`备注`、
  `数量`、`能耗类型`。
- 房间归属：图层 `ROOM` 上的闭合多段线 + 其内文字标签（`@bms:room-layer` 默认 `ROOM`）。
- 场景文件：`@bms:scene-file` 配置为 CSV 路径（示例 `at-bms/scene-sample.csv`）。

示例：

```lisp
(at-bms:ai-point-list nil nil)
(at-bms:ai-device-ledger nil nil)
(at-bms:ai-scene-matrix '((\"file\" . \"/path/to/scene-sample.csv\")))
(at-bms:ai-energy-points nil nil)
(at-bms:ai-export \"/tmp/bms.json\" nil)
```

## 命令
`at-bms:point-table` / `device-ledger` / `scene-matrix` / `energy-points`（菜单「@智能建筑」）。

> 点位/台账/场景为图纸数据提取结果，设备选型、系统架构、联动逻辑与能耗计量方案须由专业负责人确认。

## 校验/出表/规则（B4，extend.lsp）
- `(at-bms:ai-validation ss opts)`：校验 BMS-ID-DUP / BMS-NO-ROOM / BMS-NO-PROTOCOL /
  BMS-UNKNOWN-TYPE，返回 `atlisp.bms-validation.v1`。
- `(at-bms:ai-scene-table opts pt)`：场景矩阵出 CAD 表格（优先 `at-stat:make-table`，回退文字行）。
- `(at-bms:ai-export-rules path)` / `(at-bms:ai-import-rules path)`：设备规则 CSV 导出/导入。
- `(at-bms:ai-handover-fragment path opts)`：生成交付包 bms.json 片段（同 ai-export）。
