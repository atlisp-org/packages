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
| 深度抽取（图层/块/Xref/图签/标注/文字） | `at-digital:ai-extract` / `ai-export-rich`（extract.lsp） | ✅ 2026-12-25 |
| 数据质量评分 | `at-digital:quality-summary` / `ai-quality-summary` / `quality-check`（quality.lsp） | ✅ 2026-12-25 |
| 目录批量导出 | `at-digital:ai-export-dir` / `batch-export`（batch.lsp） | ✅ 2026-12-25 |
| UTF-8 JSON 输出 | `at-digital:open-write`（digital.lsp） | ✅ 2026-12-25 |

### W1.1 深度抽取/质量/批量（2026-12-25）

- 版本 0.1.0 → 0.2.0；`:FILES` 追加 `extract/quality/batch`；新增 `README.md`。
- `ai-extract` 保留 `atlisp.digital.v1` 旧字段，新增 `drawing_meta/layers/blocks/
  xrefs/title/dimensions/text_stats/quality`；`detail=0` 可省略 `entities`。
- 质量评分：图层命名（ASCII 字母/数字/_/-）、空属性、可选图库未知块、代理实体；
  权重可配 `@digital:quality-weights`，单类上限 `@digital:quality-cap`（默认 20）。
- `open-write` 优先 `(open path "w" "utf8")` 写 UTF-8 JSON（中文可解析），失败回退默认编码。
- 批量导出当前 DWG 直接导出；外部 DWG 通过 AccoreConsole 临时脚本导出，失败明确记入
  `failed` 并写 `index.json`。
- CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1 临时夹具）：
  - 夹具：图层 `墙`/`A-WALL`、块 `BLK-A`（圆）、`BLK-B`（圆+ATTDEF NO）2 个插入
    （1 个空属性）、`TK-A3`（属性齐全）、LINE/TEXT/MTEXT/DIMENSION；
  - `ai-extract`：`count=7`，`title.block="TK-A3"`，`fields.图号="A-101"`，
    `dimensions.count=1/by_style=ISO-25`，`text_stats.count=1`，
    `quality.score=92`、`counts=(LAYER-NAME 1, EMPTY-ATTR 1)`（100-5-3）；
  - 旧 `ai-export` 字段保持；`ai-export-rich` 与旧 `ai-export` 输出 JSON 均被 Python
    `json.loads` 解析（`open-write` 以 `(open path "w" "utf8")` 写中文成功，读取本地文件验证）；
  - 批量导出：目录 `dim-leader` 11 个 DWG 测试，AccoreConsole 可执行但无 @lisp 初始化 →
    返回 `ok=0`、`failed` 11 条（原因 `accoreconsole export failed`）、生成 `index.json`；
    不存在的目录返回 nil；当前图直接导出路径由 `ai-export-rich` 覆盖。
  - `atlisp-lint --file` 0 error；`./validate-all.sh at-digital --no-audit` PASSED。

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
