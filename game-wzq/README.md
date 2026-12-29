# game-wzq - 五子棋

CAD 内五子棋游戏，AI 水平很低，谁都能赢。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 游戏 > 五子棋 | `(game-wzq:start)` | 开始五子棋游戏 |

## 源文件

| 文件 | 说明 |
|------|------|
| `game-wzq.lsp` | 主程序入口（注册菜单，加载五子棋模块并启动） |
| `wzq.fas` | 五子棋编译模块（外部资源，不在本仓库跟踪） |
| `wzq.zelx` | 五子棋加密模块（外部资源，不在本仓库跟踪） |
| `pkg.lsp` | 包清单 |

## 依赖

- `base`（隐含）
- 运行时模块 `wzq.fas` / `wzq.zelx`（由安装或分发渠道提供，负责棋盘、
  落子、胜负判断与 AI 逻辑）

## 配置

无配置项。`game-wzq.lsp` 中仍保留被注释的模板配置示例，尚未启用实际配置。

## 已知限制与问题

- 核心游戏逻辑位于外部编译/加密模块 `wzq.fas` / `wzq.zelx`，本仓库只有
  启动入口 `game-wzq.lsp`，无法直接查看或修改游戏逻辑与 AI；需先取得源码。
- 仅提供交互入口 `(game-wzq:start)`，没有供脚本/AI 直接调用的无交互入口；
  通过 MCP 调用会进入游戏循环并可能超时。
- 启动时 `@:help` 仍显示开发模板占位文案，不是实际玩法说明。
- 缺少模块时没有友好提示；游戏退出/中断后的捕捉、栅格、视图等状态恢复
  依赖二进制模块自身，启动壳未统一保护。
- 尚无 `test.lsp` 自动化测试；更多问题清单见 `PLAN.md`「已知问题」。

## 扩展与测试

- 扩展方向：取得源码后拆分纯逻辑（棋盘、落子校验、胜负判断、AI 选点），
  增加无交互 `game-wzq:ai-*` 入口、真实配置项、纯逻辑自测，并评估状态
  恢复与定时器/覆盖层方案；详见 `PLAN.md`「扩展点」。
- 离线静态检查：
  `node ../atlisp-lint/bin/atlisp-lint --file game-wzq/game-wzq.lsp --only-errors`、
  `node ../atlisp-lint/bin/atlisp-lint --file game-wzq/pkg.lsp --only-errors`
  与 `git -c core.whitespace=cr-at-eol diff --check`。
- 手工验证：安装并确认菜单「游戏 → 五子棋」出现，运行 `(game-wzq:start)`
  对局检查落子/胜负/AI；退出后检查 OSNAP、ORTHO、GRID、UCS、视图与光标
  是否恢复；另测缺失 `wzq.fas`/`wzq.zelx` 场景。详细步骤见
  `PLAN.md`「测试说明」。

## 安装

在 CAD 命令行执行：
```
@I game-wzq
```

## 信息

- **作者**: HuangBang (vitalgg@gmail.com)
- **版本**: 0.0.7
- **分类**: Game
- **开源**: 否
