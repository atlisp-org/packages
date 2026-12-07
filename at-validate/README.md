# @lisp包验证工具

运行时包验证工具：括号匹配检查、未定义函数检测、重复定义检测、依赖检查等。

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-validate
```

或：
```lisp
(@:package-install "at-validate")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-validate.lsp` | 主程序 |
| `rules.lsp` | 规则驱动图审引擎（6 类 + title-block） |
| `rules-sample.lsp` | 规则文件示例（含图签规则） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.2.1

## 许可证

请查看源码获取许可信息

## 图审规则检查（check.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-dwg-check` | `rules` | 按规则检查全图，返回 `(code ename value expected)` 表 |
| `at-validate:dwg-check` / `C:DWGCHECK` | — | 按配置检查并打印前 20 条 |

## 规则驱动图审（rules.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R2.1。规则与代码分离，规则表可从 `.lsp` 文件加载。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-check` | `rules` | 检查全图，返回报告行（二维表）；`rules=nil` 时读配置/内置规则 |
| `at-validate:dwg-check-rules` | — | 交互：选规则文件 → 检查 → 打印摘要 → 按配置写 CSV |
| `at-validate:rules-load` | `file` | 加载规则文件（末表达式返回规则表），失败回退内置规则 |
| `at-validate:check-rules` | `rules ss` | 底层检查，返回 `(序号 代码 ename 实测值 期望值)` |
| `at-validate:report-save` | `rows file` | 报告行写 CSV |
| `at-validate:rules-show` / `rules-help` | — | 显示当前规则 / 规则格式说明 |
| `at-validate:pat-match` | `str pat` | 自带通配匹配（`*`/`?`，不区分大小写） |
| `at-validate:attribs` | `e` | 读取块参照属性表（`(标签 . 值)`） |
| `at-validate:chars-ok` | `val chars` | 字符串字符集校验（空字符集视为通过） |

规则类型：`text-height`、`layer-whitelist`、`lineweight`、`required-layers`、
`block-name`（`mode`=allow/deny，用于限禁目录）、`forbidden-text`、`title-block`。

`title-block` 示例（图签必填项 + 格式）：

```lisp
'(("type" . "title-block")
  ("patterns" . ("*图框*" "TK-*"))
  ("required" . ("图号" "工程名称"))
  ("format" . (("图号" 6 40 "0123456789-.ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))))
```

违规代码：`TB-MISSING`（无匹配图框）、`TB-EMPTY`（必填属性为空）、
`TB-FORMAT`（长度/字符集不符）。

```lisp
(at-validate:ai-check nil)                                  ; 用配置/内置规则
(at-validate:ai-check (at-validate:rules-load "rules-sample.lsp"))
```

配置：`@validate:rules-file`（规则文件路径）、`@validate:report-file`（CSV 输出路径）。

状态：2026-12-07 CAD 实测通过（5 条规则命中 6 条违规，报告 7 行，CSV 415 字节；
内置规则命中 3 条；规则文件缺失时回退内置规则）。同日实测 `title-block`：
无匹配图框 → `TB-MISSING`，属性缺 `PROJ` → `TB-EMPTY`，`NUM=A-123`（长度 5 < 6）→ `TB-FORMAT`；
合法图签（`NUM=A-12345`、`PROJ` 有值）→ 0 条违规。
