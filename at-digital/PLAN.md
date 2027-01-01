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
| 数据质量检查（含重复块） | `at-digital:--duplicate-block-issues` / `quality-summary`（quality.lsp） | ✅ 2026-12-28 |
| 语义事实抽取（rooms/doors/windows/grids + 证据/复核） | `at-digital:ai-extract`（semantics）/ `at-digital:derive-semantics`（extract.lsp） | ✅ 2027-01-01 |
| 目录批量导出 | `at-digital:ai-export-dir` / `batch-export`（batch.lsp） | ✅ 2026-12-25 |
| UTF-8 JSON 输出 | `at-digital:open-write`（digital.lsp） | ✅ 2026-12-25 |
| 数字化竣工交付包 + 校验 | `at-digital:ai-handover-build` / `ai-handover-verify`（handover.lsp） | ✅ 2026-12-25 |
| 离线上传队列 | `at-digital:ai-queue-add` / `ai-queue-list` / `ai-queue-flush`（queue.lsp） | ✅ 2026-12-25 |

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

### W2.3 数字化竣工交付包/离线队列（handover.lsp/queue.lsp，2026-12-25）

- 版本 0.2.0 → 0.3.0；`:FILES` 追加 `handover/queue`；新增 `atlisp.handover.v1`：
  manifest（schema/generated/project/drawing/artifacts/reports/bom/skipped/summary）
  + 文件大小/djb2-line32 摘要；`ai-handover-build/verify`、`handover-build/verify-ui`。
- 懒加载集成：`at-bim:ai-export-ifc`（无构件/未加载跳过）、`at-validate:ai-governance-json`
  写 `check.json`、`prefabricated-building:ai-prefab-bom` 写 `bom.json`；缺依赖记入 skipped。
- 离线队列：`ai-queue-add`（POST 失败落盘 JSONL，不存 token）、`ai-queue-list`、
  `ai-queue-flush`（逐条补传/失败保留）；net 不可用通过 atoms-family 检测安全降级。
- CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1）：manifest 含 3 artifacts
  （digital/report/bom）且 JSON 可解析；verify `ok=T checked=4 errors=nil`；
  篡改 `bom.json` 追加 1 字节后 `reason=size-mismatch`；离线队列无效 URL
  `queued=1 count=1`、`queue-list` 1 条、`flush` `sent=0 remaining=1 failed=1`；
  测试文件/队列已清理；lint 0 error。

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
| P2 | 数据质量检查 ✅ | 空属性/重复块/图层规范检查与评分（2026-12-28：补 `DUPLICATE-BLOCK` 重复块检查与权重 `duplicate-block=3`） |

## 0.4.0（2026-12-25，Part B/C 初版）
- 新增 `privacy.lsp`（分级/脱敏导出，默认不启用，旧输出兼容）；交付包 security 字段与
  bms/site/twin 可选附件。
- 待补：全量双 CAD 冒烟、10k 图元基准回填、外部 AccoreConsole 启动器验证（见 docs/batch-export-notes.md）。

## 数据质量检查补全（2026-12-28，backlog P2）
- `quality.lsp` 补 `DUPLICATE-BLOCK` 检查：同块名在同一插入点重复插入
  （坐标按 `@digital:quality-dup-tol`（默认 `1e-4`）取整比较），每条重复插入记一条 issue，
  默认权重 `duplicate-block=3`，旧有 `LAYER-NAME`/`EMPTY-ATTR`/`UNKNOWN-BLOCK`/`PROXY`
  及评分公式/返回结构保持不变。

### DV-P0-1 语义事实抽取（2027-01-01）

- `ai-extract` 追加可选 `semantics`（`atlisp.digital.semantics.v1`）与顶层 `review_items`：
  - `rooms`：ROOM/SPACE/WALL/AREA/房间/墙/空间 图层的闭合多段线/圆，名称取 bbox 内非数值
    TEXT/MTEXT（优先靠近中心），`area/bbox/confidence/source_handles(边界+名称文字)`；
  - `doors/windows`：INSERT 按图层（DOOR/WINDOW/门窗）与块名/属性（`M1021`/`C1515`/`DOOR`）保守识别，
    宽度取属性或编号前两位×100（`width_source=attribute|block_name`），关联最小包含面积房间；
  - `grids`：GRID/AXIS/轴网/轴线 图层正交 LINE + 附近短轴号文字（轴号不重复分配），
    记录 `direction/coordinate/name/source_handles`；
  - 证据不足（缺名称/缺宽度/未归属房间/缺轴号）不臆造，写入 `review_items`
    （`path/kind/handle/reason/confidence/suggestion`）；未命中规则的块/线不输出。
- 纯推导 `at-digital:derive-semantics` 接收规范化图元记录，`scripts/test_digital_semantics.py`
  用 SBCL 离线回归 87 项断言 + 旧 `atlisp.digital.v1` 字段/示例兼容校验；隐私脱敏覆盖语义名称/图层。
- 未验证范围：真机 CAD 端 `--sem-prim` 的 ActiveX 包围盒与门窗外形几何（结果退化为插入点）
  未在本次离线测试中覆盖，需 CAD 实测。
