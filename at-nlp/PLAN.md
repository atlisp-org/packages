# at-nlp 功能扩展计划

> 中文自然语言交互：语料解析、属性解析、生成 AutoLISP 代码。

## 1. 现状
- 主要文件：`at-nlp.lsp`（`@nlp:nlp`）、`corpus.lsp`、`corpus-tangent.lsp`。
- 入口：`@nlp:about`、`@nlp:nlp`、`at-nlp:parse-corpus`、`at-nlp:gen-code`、`at-nlp:parse-attribute`。

## 2. 已知问题
- **P0**（✅ 2026-12-27 已完成）`@nlp:nlp` 解析失败时输出未识别词、语料库候选词与示例指令（仍返回 nil，不静默失败）。
- **P0**（✅ 2026-12-27 已完成）生成代码先做括号/字符串配对与函数存在性校验（`at-nlp:check-code`），未通过时输出提示并返回 nil。
- **P1** 语料覆盖有限（主要围绕选择/改色），缺少标注/图层/块命令。
- **P1** 未接 `agent/mcp` 的 AI 回退，复杂语句无降级路径。
- **P2** 无自测语料集与回归脚本。

## 3. 扩展点
| 优先级 | 功能 | 落点 |
|---|---|---|
| P0 | ✅ 解析失败给候选/提示，不静默 nil（已实现 `at-nlp:parse-failure-hint` 等） | `at-nlp.lsp` |
| P0 | ✅ 生成代码先用 `atlisp-lint`/括号检查（已实现 `at-nlp:paren-balanced-p`、`at-nlp:check-calls`、`at-nlp:check-code`，`@nlp:nlp` 生成后先校验） | `at-nlp.lsp` |
| P1 | 扩充语料（标注/图层/块/文字） | `corpus*.lsp` |
| P2 | 接 agent 的 AI 回退（可选） | `@nlp:nlp` |

## 4. 验证
- `atlisp-lint` 0 error；CAD 内用 10 条中文指令回归；生成代码先检查再执行。
