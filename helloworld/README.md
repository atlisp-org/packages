# helloworld - 开发示例

@lisp 平台的应用包开发示例，提供简单的应用包结构组成及注释。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| Hello > helloworld | `(helloworld)` | 输出 hello world |

## 源文件

| 文件 | 说明 |
|------|------|
| `helloworld.lsp` | 示例代码，展示菜单注册与函数注释（源码可下载） |
| `pkg.lsp` | 包清单（名称、版本、依赖、文件列表） |

## 依赖

依赖 `base` 内核包。

## 配置

无配置项。

## 使用说明

加载后运行 `helloworld` 命令，将在命令行和对话框中显示 "hello world"。

> 注意：命令会弹出模态提示框，不适合在批量脚本或自动化（MCP）流程中调用。

## 测试说明

- 静态检查：`node ../atlisp-lint/bin/atlisp-lint --file helloworld/helloworld.lsp --only-errors`
- CAD 验证：`@I helloworld` 安装后运行 `(helloworld)`，确认命令行输出与提示框均为 `hello world.`，菜单 `Hello > helloworld` 可触发。
- 无独立自测脚本；直接运行命令即可验证，自动化环境请仅检查菜单与命令已注册。

## 安装

在 CAD 命令行执行：
```
@I helloworld
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 1.0.3
- **分类**: DevelopTools
- **开源**: 是 (可下载源码)
