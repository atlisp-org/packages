
## SLdesign P1：图审规则（✅ 2026-11-30）

- 新增 `check.lsp`：文字字高上下限、图层白名单、线宽规则；只读检查，不改图。

## 住建局职责映射：施工图审查（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（职责 7「限制/禁止使用目录」、职责 12「施工图设计审查制度」）。

- ✅ **R2.1 规则引擎**：新增 `rules.lsp` + `rules-sample.lsp`；6 类规则
  （text-height / layer-whitelist / lineweight / required-layers / block-name / forbidden-text）、
  自带通配匹配、规则文件加载、报告行 + CSV 导出、AI 入口 `at-validate:ai-check`；
  `atlisp-lint` 0 error；**CAD 实测通过**（5 条规则命中 6 条违规、报告 7 行、
  CSV 415 字节、内置规则 3 条命中 3 条）。
- ✅ **R2.2 消防规则集（2026-12-07）**：新增 `fire.lsp` — 防火分区面积（vla-Area）、
  疏散距离（曲线长度）、消防车道宽度/净高/转弯半径；限值表可外置；
  违规码 `FIRE-AREA`/`FIRE-EGRESS`/`FIRE-ROAD-W`/`FIRE-ROAD-H`/`FIRE-TURN`；
  车道转弯半径可从多段线 bulge 反算（`fire-road-radius`）；
  AI 入口 `ai-fire-check`、交互 `fire-check`、CSV；`atlisp-lint` 0 error；
  **CAD 实测通过**（2400/2800 m² → 1 条面积超限；25/45 m → 1 条疏散超限；
  3.5/3.8/9 → 宽高半径 3 条；4.5/4.2/13 → 0 条；CSV 375 字节；
  半径 12000 mm / bulge 0.4142 → 12.0 m）。
- ✅ **R2.3 意见书出图（2026-12-07）**：新增 `report.lsp` — 报告行画表格、
  图框（at-pm 可用则用，否则内置 A3 框）、`plot:ai-pdf`/`plot:to-pdf` 导 PDF；
  交互 `dwg-check-sheet`、AI `ai-check-sheet`；标题固定「施工图自检意见书」；
  表格支持任意列（消防 5 列意见书复用同一套表格/图框/PDF）；
  `atlisp-lint` 0 error；**CAD 实测通过**（4 行报告 → 46 表格图元 + 10 图框图元，
  A3 420×297，PDF 16135 字节；消防 5 列 6 行 → 43 表格图元）。
- ⬜ **R2.4 兼容收口**：`check.lsp` 的 3 条配置规则与 `rules.lsp` 合并（保留旧入口，内部转规则表）。
- ✅ **R2.5 图签资质校验（规则部分，2026-12-07）**：`title-block` 规则类型 —
  `patterns` 图框块名、`required` 必填属性标签、`format` 为 `(标签 最小长度 最大长度 字符集)`；
  新增 `at-validate:attribs` / `at-validate:chars-ok`，违规代码 `TB-MISSING` /
  `TB-EMPTY` / `TB-FORMAT`；`atlisp-lint` 0 error；**CAD 实测通过**
  （无匹配图框 → TB-MISSING；属性缺 PROJ → TB-EMPTY；NUM=A-123 长度 5 < 6 → TB-FORMAT；
  合法图签 NUM=A-12345 + PROJ 有值 → 0 条违规）。
  格式采用 `(标签 最小长度 最大长度 字符集)`，字符集用 `at-validate:chars-ok` 逐字符检查，
  不依赖正则函数（本方言跨 CAD 差异大）；规则键同样用字符串。
  ⬜ 仍待项目提供图签实际标签名与证书编号格式后再补内置示例值。
