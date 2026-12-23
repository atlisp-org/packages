# at-digital 功能扩展计划

> @lisp 图纸数字化交付包（智改数转网联 · 数字化转型）。v0.1.0。

## 定位

把图纸/选择集转为结构化 JSON（schema `atlisp.digital.v1`），并支持通过 HTTP 推送到
数字化交付平台，作为「图纸 → 数据资产 → 平台」闭环的最小入口。

## 已实现

| 功能 | 函数 | 状态 |
|---|---|---|
| 单图元结构化记录 | `at-digital:entity-record` | ✅ |
| 块属性读取 | `at-digital:attribs` | ✅ |
| 类型统计 | `at-digital:type-counts` | ✅ |
| 整份交付记录 | `at-digital:drawing-record` | ✅ |
| JSON 导出（无交互） | `at-digital:ai-export` | ✅ |
| HTTP 推送（无交互） | `at-digital:ai-push` | ✅ |
| 交互命令 | `at-digital:export` / `at-digital:push` / `at-digital:summary` | ✅ |

## 数据格式（atlisp.digital.v1）

```json
{
  "schema": "atlisp.digital.v1",
  "generated": "2026-12-21T15:30:00",
  "drawing": "Drawing1.dwg",
  "count": 2,
  "summary": {"LINE": 1, "INSERT": 1},
  "entities": [
    {"handle": "1A", "type": "LINE", "layer": "0", "start": [0, 0, 0], "end": [10, 0, 0]},
    {"handle": "1B", "type": "INSERT", "layer": "设备", "block": "PUMP",
     "position": [5, 5, 0], "attributes": {"位号": "P-001"}}
  ]
}
```

## backlog

| 优先级 | 项目 | 说明 |
|---|---|---|
| P0 | 平台交付 API | `server` 新增 `/api/digital/deliver` 与查询接口 |
| P0 | 批量导出 | 支持目录批量 DWG → JSON（配合 `at-pm`/批处理） |
| P1 | 离线队列 | 断网时落盘缓存，恢复后自动补传 |
| P1 | 二维码/条码标识 | 复用 `qrencode` 生成设备/构件标识并写入 XData |
| P1 | 统一编码 | 项目/图纸/设备/构件位号规则（D2） |
| P2 | IFC / CSV 导出 | 复用 `at-bim`、`lib/table` |
| P2 | 数据质量检查 | 空属性/重复块/图层规范检查与评分 |
