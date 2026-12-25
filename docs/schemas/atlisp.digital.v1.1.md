# atlisp.digital.v1 兼容演进说明（v1.1 草案）

- `schema` 保持 `atlisp.digital.v1`；`schema_minor` 当前 1；新增字段只追加。
- v1.1 候选增量（均为可选，消费方忽略未知字段）：
  - `privacy`：`((level . public|internal|confidential) (redacted . n) (mask_text . T/nil))`
  - `entities` 中图元记录保持 `handle/type/layer/...`；脱敏时 `layer` 可为 `REDACTED`，文字/属性值为 `***`。
  - `blocks/xrefs` 在 confidential 下 `path` 可为空串。
- 性能/选项：`ai-extract` opts `detail`（0 仅统计）、`quality`、`title-tags`、`title-block-patterns`、
  `redact-text`、`redact-tags`、`redact-layers`、`security-level`；不改默认返回结构。
- 校验：`docs/schemas/atlisp.digital.v1.schema.json` 覆盖核心必填字段与类型。
