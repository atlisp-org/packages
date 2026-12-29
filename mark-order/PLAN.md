# mark-order PLAN

> 分层：vendor
> 功能：在匹配特定文字模式的文本上方生成递增编号（`1#`、`2#`、…）。
> 本文件由 2026-12-08 架构盘点生成，2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.5。
- 包内 `.lsp`：2 个（`mark-order.lsp` 主程序、`test.lsp` 纯逻辑自测，后者不加入 `:FILES`），函数 4 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 公开接口：`mark-order:check-str`（文字模式匹配）、`mark-order:check-text`（按 DXF 组码取文字并匹配）、
  `mark-order:findtext`（交互选择并筛选图元）、`mark-order:main`（对筛选结果编号）。
- 配置项：`mark-order:matchs`（默认 `*M*,*C*`）、`mark-order:notmatchs`（默认 `*MM*,*CC*,*%C*`）。

## 已知问题

- **交互入口依赖选择集**：`mark-order:findtext` 用 `ssget` 等待用户选择，没有 AI 无交互入口；
  `mark-order:main` 本身接受图元表，可被脚本复用，但 `findtext` 不可无交互调用。
- **局部变量未声明**：`mark-order:main` 的局部变量表仅声明 `pi-mid ang h`，实际还使用了
  `i`、`pt-mid`、`pt-ins`、`ang-ins`、`scale-ins`、`ent-attrib`、`attribs`、`subents`、`blkname`、`pt-base`；
  `mark-order:findtext` 的 `ent`、`entlst`、`flag` 也未声明。动态作用域下可能污染同名符号，属于潜在隐患。
- **配置为空时缺少保护**：`check-str` 用 `(apply 'or matchs)` 与 `(apply 'and notmatchs)`，
  若配置被清空或只含分隔符，列表为空时 `apply` 行为依赖 CAD 运行时，可能报错。
- **模式大小写**：匹配前对文字做了 `strcase`，但配置模式本身未统一转大写，配置里写小写通配符时可能不匹配。
- **编号位置与样式硬编码**：颜色固定 1（红）、字高 `0.9h`、偏移 `1.0h`、字宽 0.8、文字样式 `"MM"`，
  未通过配置暴露；属性编号位置依赖 `entity:getbox`，注释保留了 `bcs2wcs` 转换，块内属性变换需 CAD 实测覆盖。
- **重复运行叠加编号**：每次调用都新建文字图元，不清理旧编号；也没有 UNDO 分组或失败回滚。
- **只处理单层块**：块内文字查找不递归嵌套块；天正门窗仅读取组码 302 文字与 11/140/147/50 参数。
- **选择顺序即编号顺序**：未按位置排序，编号顺序取决于选择集/图元遍历顺序。

## 扩展点

- **P1 无交互/AI 入口**：新增 `mark-order:ai-mark (ents)`，接收图元表、返回新建编号图元列表，
  不弹窗、不 `getpoint`，供 MCP `eval_lisp` 调用，并补充 README「AI 调用」表。
- **P1 配置化样式与偏移**：将颜色、字高比例、偏移系数、字宽、文字样式提取为配置项，默认值保持现状以兼容旧行为。
- **P2 排序与重编号**：支持按 X/Y 行列排序后再编号，并支持先删除已有编号或只对新增图元编号。
- **P2 扩展图元覆盖**：递归嵌套块、支持更多天正对象与多行文字（MTEXT）匹配；
  `check-str` 增加空配置保护和模式大小写归一化。
- **P2 清理局部变量**：为 `main` / `findtext` 补齐局部变量表，避免动态作用域副作用（保持函数签名不变）。

## 测试说明

- **静态检查**（离线，每次改动必做）：
  ```sh
  node ../atlisp-lint/bin/atlisp-lint --file mark-order/mark-order.lsp --only-errors
  node ../atlisp-lint/bin/atlisp-lint --file mark-order/test.lsp --only-errors
  ```
- **纯逻辑自测**（CAD 中先安装/加载 `mark-order` 包）：
  ```lisp
  (load "mark-order/test.lsp")
  (mark-order:test-run)
  ```
  `test.lsp` 覆盖默认配置与自定义配置下的 `mark-order:check-str` 匹配/排除/大小写/非字符串输入，
  运行前后自动保存并恢复 `mark-order:matchs` / `mark-order:notmatchs` 配置，返回 `T` 表示全部通过。
- **交互流程实测**（CAD 真机，需新建临时图纸，勿改用户当前图纸）：
  1. 准备文字 `M1`、`C2`、`MM`、`CC`、`X1` 及一个含属性/块内文字的块；
  2. 执行菜单 Demo > Number by string，或 `(mark-order:main (mark-order:findtext))`；
  3. 预期 `M1`、`C2` 上方各生成红色 `1#`、`2#`，`MM`/`CC`/`X1` 不编号；块内匹配文字与属性同样编号；
  4. 检查天正门窗对象（如环境可用）上方编号位置、角度与字高是否随对象缩放正常。

## 待办

- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明（2026-12-29 完成：补充上述已知问题/扩展点/测试说明，新增 `test.lsp` 纯逻辑自测并在 README 补充测试说明）。
