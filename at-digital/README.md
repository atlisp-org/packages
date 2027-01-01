# at-digital - @数字化交付

图纸结构化导出与平台推送；新增深度抽取（图层/块/Xref/图签/标注/文字统计）、
数据质量评分与目录批量导出。

## 安装

```lisp
@I at-digital
```

或 `(@:package-install "at-digital")`。

## 功能

| 菜单 | 交互入口 | AI 入口 | 说明 |
|---|---|---|---|
| 数字化交付 → 导出 JSON | `at-digital:export` | `at-digital:ai-export` | 选择集/全图 → `atlisp.digital.v1` JSON |
| 数字化交付 → 上传平台 | `at-digital:push` | `at-digital:ai-push` | POST JSON 到平台（Bearer token） |
| 数字化交付 → 数据摘要 | `at-digital:summary` | `at-digital:type-counts` | 按图元类型计数 |
| —（质量检查） | `at-digital:quality-check` | `at-digital:ai-quality-summary` | 质量评分/问题列表（图层命名/空属性/重复块/代理/可选图库未知块） |
| —（深度抽取） | — | `at-digital:ai-extract` | 深度抽取 alist（含 `layers/blocks/xrefs/title/dimensions/text_stats/quality/semantics`） |
| —（深度导出） | — | `at-digital:ai-export-rich` | 深度抽取 → UTF-8 JSON 文件 |
| —（批量导出） | `at-digital:batch-export` | `at-digital:ai-export-dir` | 目录 DWG → JSON；外部 DWG 走 AccoreConsole，无环境明确记入 failed |
| 数字化交付 → 竣工交付包 | `at-digital:handover-build` | `at-digital:ai-handover-build` | 生成 `atlisp.handover.v1` manifest + 图纸 JSON/IFC/检查/BOM + 文件摘要 |
| 数字化交付 → 校验交付包 | `at-digital:handover-verify-ui` | `at-digital:ai-handover-verify` | 校验 manifest 必填字段、文件大小与摘要 |
| 数字化交付 → 离线队列 | `at-digital:queue-list-ui` | `at-digital:ai-queue-add` / `ai-queue-list` / `ai-queue-flush` | 上传失败落盘（不存 token），恢复后逐条补传 |

## AI 调用（无交互）

```lisp
(setq r (at-digital:ai-extract nil '((detail . 1))))
(setq q (at-digital:ai-quality-summary nil nil))
(at-digital:ai-export-rich nil "d:/out/A-101.json" nil)
(at-digital:ai-export-dir "d:/in" "d:/out" nil)
(at-digital:ai-export (ssget "X") "d:/out/base.json")
(at-digital:ai-push (ssget "X") "https://example.com/deliver" "token")
```

### `ai-extract` 输出（`atlisp.digital.v1` 向后兼容，`schema_minor=1`）

保留旧字段：`schema/generated/drawing/count/summary/entities`；追加：

- `drawing_meta`：`dwgname/dwgprefix/acadver/clayer/units`
- `layers`：全图层记录（`name/color/linetype/lineweight/flags/frozen/locked/on`，
  布尔用 0/1）
- `blocks`：块定义记录（排除 Model/Paper 空间；`name/entity_count/xref/path/flag/inserts/anonymous`）
- `xrefs`：外部参照（`name/path/status`：`loaded/unloaded/unresolved`）
- `title`：图签块与字段（按 `@digital:title-block-patterns`/`@digital:title-tags` 别名匹配）
- `dimensions`：`count/by_style/overrides/types`
- `text_stats`：`count/by_style/min_height/max_height`
- `quality`：`score/counts/issues`
- `semantics`：保守语义事实（`schema=atlisp.digital.semantics.v1`）
  - `rooms`：闭合多段线/圆（ROOM/SPACE/WALL/AREA/房间/墙/空间 图层）→ `id/name/type/handle/layer/bbox/area/confidence/source_handles`；名称取 bbox 内非数值文字
  - `doors` / `windows`：INSERT 按图层/块名/属性编号（如 `M1021`/`C1515`/`DOOR`/`WINDOW`）匹配，
    宽度取属性或编号前两位×100，关联最小包含房间（`room`），含 `width_source/bbox/confidence/source_handles`
  - `grids`：GRID/AXIS/轴网/轴线 图层的正交 LINE，配附近短轴号文字 → `direction/coordinate/name/handle/confidence/source_handles`
  - `review_items`（同时镜像顶层）：缺名称/缺宽度/未归属房间/缺轴号等低置信项，含 `path/kind/handle/reason/confidence/suggestion`，不臆造内容
  - 离线回归：`python3 scripts/test_digital_semantics.py`（SBCL 执行纯推导块 + 旧字段/契约兼容检查）

`opts` 字符串键：`detail`（0 时不输出 `entities`）、`title-tags`、
`title-block-patterns`、`quality`（nil 跳过）、`use-library`（已加载 `at-library` 时检查未知块）、
`semantics`（默认 T，nil 跳过语义推导）。

### 质量评分（quality.lsp）

默认权重配置 `@digital:quality-weights = "layer=5;empty-attr=3;duplicate-block=3;unknown-block=2;proxy=1"`，
每类扣分上限 `@digital:quality-cap = 20`：

- `LAYER-NAME`：图层名仅允许 ASCII 字母/数字/`_`/`-`
- `EMPTY-ATTR`：INSERT 属性值为空（可 `@digital:quality-ignore-tags` 忽略标签）
- `DUPLICATE-BLOCK`：同块名在同一插入点重复插入（位置容差 `@digital:quality-dup-tol`，默认 1e-4）
- `UNKNOWN-BLOCK`：仅当 `use-library` 非 nil 且 `at-library:ai-audit-drawing` 可用
- `PROXY`：空间中存在 `ACAD_PROXY_ENTITY`

`score = max(0, 100 - Σ min(count×weight, cap))`；无问题 `score=100`。
JSON 文件以 UTF-8 写出（不支持编码参数的环境回退默认编码）。

### 批量导出

- `@digital:batch-max` 默认 200 个文件，超出报错不截断。
- 当前图纸直接导出；外部 DWG 查找 `accoreconsole.exe`，生成临时 `.scr` 执行深度导出；
  无 AccoreConsole 或执行失败的文件进入 `failed`，不静默成功。
- 输出目录生成 `index.json`（created/dir/ok/failed/skipped）。

## 数字化竣工交付包（handover.lsp）与离线队列（queue.lsp，2026-12-25）

### 交付包 `atlisp.handover.v1`

`at-digital:ai-handover-build (opts dir)`：`opts` 字符串键 `project/drawing/
discipline/revision/ss/include-digital/include-ifc/include-check/include-prefab`
（默认均 T）。按依赖可用性懒加载生成：`drawing.digital.json`、`model.ifc`
（`at-bim` 有构件时）、`check.json`（`at-validate` 治理 JSON）、`bom.json`
（`prefabricated-building` 构件 BOM），缺依赖写入 `skipped`，最后写 `manifest.json`。
文件摘要算法 `djb2-line32`（`file-digest` 返回 algorithm/size/value）。

`at-digital:ai-handover-verify (dir)`：读取并解析 manifest，校验必填字段
（schema/generated/project/drawing/artifacts）与所有 artifact/report 文件大小/摘要，
返回 `((\"ok\" . T/nil) (\"checked\" . n) (\"errors\" . ((\"path\" . ..) (\"reason\" . ..) ...)))`。
支持传入目录或 `manifest.json` 路径；篡改文件返回 `size-mismatch`/`hash-mismatch`。

### 离线队列

- `at-digital:ai-queue-add (ss url token)`：尝试 POST（net 不可用/失败不抛错），
  失败将 `{\"time\",\"url\",\"body\"}` 写 JSONL 队列（不保存 token）。
- `at-digital:ai-queue-list`：返回 `path/count/items`（time/url/body-size）。
- `at-digital:ai-queue-flush (url token)`：逐条补传；成功出队、失败保留并返回
  `sent/remaining/failed/errors/queue`；队列文件配置文件 `@digital:queue-file`
  （空=图纸目录 `.atlisp-digital-queue.jsonl`）。

CAD 实测（2026-12-25，AutoCAD 24.1s，Drawing1）：生成 3 artifacts
（digital/report/bom）manifest；`verify` 返回 `(ok T)(checked 4)(errors nil)`；
修改 `bom.json` 后返回 `(ok nil)(errors ((path . "bom.json")(reason . "size-mismatch")))`；
离线队列无效 URL 入队 1 条、`queue-list` 可读、`flush` 保留 1 条失败 1 条；
JSON 可解析；lint 0 error。

## 配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@digital:endpoint` | `""` | 平台上传地址 |
| `@digital:token` | `""` | 平台 Bearer token（不写日志） |
| `@digital:export-dir` | `""` | 默认导出目录 |
| `@digital:title-block-patterns` | `"*图框*,TK-*,TITLE-*"` | 图签块名模式 |
| `@digital:title-tags` | `"工程名称;子项名称;图名;图号;版次;日期;专业"` | 图签字段 |
| `@digital:quality-weights` | `"layer=5;empty-attr=3;duplicate-block=3;unknown-block=2;proxy=1"` | 质量权重 |
| `@digital:quality-dup-tol` | `1e-4` | 重复块位置判定容差 |
| `@digital:quality-ignore-tags` | `""` | 空属性忽略标签 |
| `@digital:quality-cap` | `20` | 单类扣分上限 |
| `@digital:batch-max` | `200` | 批量文件上限 |
| `@digital:handover-digest-alg` | `"djb2-line32"` | 交付包摘要算法标识 |
| `@digital:queue-file` | `""` | 离线队列 JSONL 路径（空=图纸目录） |

## 依赖

`base`；可选软依赖 `at-library`（未知块）、`at-bim`（外部批处理环境）、`net:*`（上传）。

## 隐私分级与脱敏（privacy.lsp，0.4.0）

`ai-extract` / `ai-export-rich` / `ai-handover-build` 支持字符串键选项：
`security-level`（public/internal/confidential）、`redact-text`（T 脱敏文本）、
`redact-tags`（属性标签通配，分号/逗号分隔）、`redact-layers`（图层名通配）。
`confidential` 默认脱敏全部属性值、文本值、块/Xref 路径；`entities` 中脱敏值 `***`、
敏感图层 `REDACTED`；`semantics` 中房间/轴号名称与房间引用同步脱敏、敏感图层改 `REDACTED`；
结果附 `privacy` 字段，交付 manifest 附 `security` 字段。

```lisp
(at-digital:ai-export-rich nil "w:/out/redacted.json"
  '(("security-level" . "confidential") ("redact-layers" . "A-*")))
```

## 交付包扩展附件与性能
- `ai-handover-build` 可选 `include-bms`（at-bms bms.json）、`include-site`（at-site site.json）、
  `include-twin`（at-bim twin.json）；未加载包记入 skipped，不阻塞。
- 大图基准：`docs/bench/extract-bench.lsp`；v1.1 兼容约定见 `docs/schemas/atlisp.digital.v1.1.md`。
