# helloworld PLAN

> 分层：lab
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 1.0.3。
- 包内 `.lsp`：2 个，函数 1 个，AI 入口 0 个。
- 分层：lab；PLAN 覆盖要求：最小。
- 入口：菜单 `Hello > helloworld` / 命令 `(helloworld)`，向命令行输出 `hello world.` 并弹出 `alert` 对话框。

## 已知问题

- **交互模态框阻塞自动化**：`helloworld` 末尾调用 `(alert "hello world.")`，在 MCP `eval_lisp` 或脚本批处理中会一直等待确认弹窗，不适合被 agent 直接调用；如需无交互调用，应新增独立入口而不是在批处理里调用 `(helloworld)`。
- **仅有一个演示函数**：无参数、无返回值（返回 `nil`），只用于展示 `pkg.lsp` 清单、菜单注册与函数注释写法。
- **无独立自测脚本**：包内没有 `test.lsp`，无法做纯逻辑自测；当前只依赖静态 lint 与 CAD 手动执行验证。
- **`pkg.lsp` 文件尾的编码注释曾写为 `gb2312`**：实际文件为 UTF-8，已改为 `utf-8` 以免编辑器误转码。
- **README 与清单不一致**：`pkg.lsp` 的 `:REQUIRED` 为 `base`，README 原先写“无依赖”且源文件表重复列出 `helloworld.lsp`，已修正。

## 扩展点

- **AI 无交互入口（P1，需要时再加）**：可增加 `helloworld:ai-say (msg)` 或 `helloworld:ai-run`，只 `princ` 输出并返回字符串，不调用 `alert`，便于 MCP/批处理验证。
- **可定制问候语**：当前 `"hello world."` 硬编码，可参数化为可选前缀/文本，保持 `(helloworld)` 无参调用兼容。
- **国际化（L10N）**：菜单和提示可接入 `_` 翻译函数与 `.lang` 文件，保持现有菜单名字面量以便服务端面板静态扫描。
- **示例扩展**：可按需加入简单几何绘制或 `--`/`---` 菜单分隔线示例，继续作为新包开发的最小模板。

## 测试说明

### 静态检查（离线）

```bash
node ../atlisp-lint/bin/atlisp-lint --file helloworld/helloworld.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file helloworld/pkg.lsp --only-errors
```

要求 0 error；另可运行仓库级 `make packages-check` / `scripts/audit_packages.py` 校验清单与元数据。

### CAD 手动验证

1. 命令行执行 `@I helloworld` 安装并加载包。
2. 运行 `(helloworld)`：命令行应出现 `hello world.`，并弹出内容为 `hello world.` 的提示框，点击确定后返回 `nil`。
3. 菜单 `Hello > helloworld` 应能触发同一命令。
4. 真机/MCP 测试须在新建临时文档中执行，且因 `alert` 为模态弹窗，自动化测试只验证命令定义与菜单存在，不直接调用交互函数。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：已在 PLAN.md 补充已知问题、扩展点与离线/手动测试步骤，并同步修正 README 的源文件表/依赖说明及 `pkg.lsp` 的 UTF-8 编码注释；无接口变更。
