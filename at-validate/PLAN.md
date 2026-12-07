
## SLdesign P1：图审规则（✅ 2026-11-30）

- 新增 `check.lsp`：文字字高上下限、图层白名单、线宽规则；只读检查，不改图。

## 住建局职责映射：施工图审查（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（职责 7「限制/禁止使用目录」、职责 12「施工图设计审查制度」）。

- ✅ **R2.1 规则引擎**：新增 `rules.lsp` + `rules-sample.lsp`；6 类规则
  （text-height / layer-whitelist / lineweight / required-layers / block-name / forbidden-text）、
  自带通配匹配、规则文件加载、报告行 + CSV 导出、AI 入口 `at-validate:ai-check`；
  `atlisp-lint` 0 error；**CAD 实测通过**（5 条规则命中 6 条违规、报告 7 行、
  CSV 415 字节、内置规则 3 条命中 3 条）。
- ⬜ **R2.2 消防规则集**：`fire.lsp` — 防火分区面积（闭合多段线/面域）、疏散距离（沿折线长度）、
  消防车道（宽度/转弯半径/净高）；规则数据化，条文数值单独校核。
- ⬜ **R2.3 意见书出图**：报告行 → `at-pm` 图框 → `at-text` 排版 → `at-plot` 导 PDF。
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
