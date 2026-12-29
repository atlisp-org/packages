# landscape-plants - 园林植物设计

XXLH 园林植物设计插件（第三方闭源编译模块 `xxlh.vls`，经 `@:load-vlx` 加载）。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 园林绿化 > 园林植物 | `(landscape-plants:xxlh)` | 加载 XXLH 园林植物插件并进入其命令入口 |

## 源文件

| 文件 | 说明 |
|------|------|
| `landscape-plants.lsp` | 主程序入口：注册菜单、定义 `landscape-plants:xxlh` 加载入口 |
| `pkg.lsp` | 包清单（名称、版本、依赖、文件列表） |
| `xxlh.vls` | XXLH 园林植物编译模块（~51 KB，文件头 `!ZLX`） |

> 加载路径仍为 `landscape-plants/xxlh.vlx`：内核 `@::load-vlx` 在中望 CAD
> 下会自动改读 `xxlh.vls`；其它 CAD 若本地没有 `xxlh.vlx` 会尝试从服务器
> 下载。核心插件逻辑封装在二进制模块内，不可通过本仓库源码审计。

## 依赖

- `base`（`@:add-menu`、`@:load-vlx`）

## 配置

无配置项。

## 使用

安装后可通过菜单「园林绿化 > 园林植物」或命令行 `(landscape-plants:xxlh)`
加载插件；加载成功后可执行插件提供的 `XXLH-*` 等命令（如 `XXLH-INSTREE`
等，具体以模块为准）。插件命令多为交互式，需在 CAD 界面中点选/输入，
不支持无交互的 AI/批处理调用。

## 已知限制

- 核心功能为闭源编译模块，无源码与自动化自测，问题排查与功能扩展依赖原作者。
- 非中望 CAD 在本地缺少 `xxlh.vlx` 时需要联网下载，离线环境可能加载失败。
- 无 AI 无交互入口；详细已知问题、扩展点见 `PLAN.md`。

## 测试说明

- 静态检查：`node ../atlisp-lint/bin/atlisp-lint --file landscape-plants/landscape-plants.lsp --only-errors`
  与 `node ../atlisp-lint/bin/atlisp-lint --file landscape-plants/pkg.lsp --only-errors`，要求 0 error。
- 离线核对：`python3 scripts/check_package_meta.py landscape-plants`、`python3 scripts/audit_packages.py`。
- CAD 验证：在临时图纸中 `@I landscape-plants` 安装后确认菜单出现，执行
  `(landscape-plants:xxlh)` 确认 `c:xxlh` 加载成功；测试后关闭图纸且不保存。
- 更多步骤见 `PLAN.md`「测试说明」。

## 安装

在 CAD 命令行执行：
```
@I landscape-plants
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.4
- **分类**: 园林
- **开源**: 否
