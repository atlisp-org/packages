# youyun-plot - 有云批量打印

有云批量打印工具，PDF1 v3.4.9 版本。作者：紫神炒黄瓜。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 出图排版 > 有云批打 | `(youyun-plot:bplot)` | 启动有云批量打印 |

## 源文件

| 文件 | 说明 |
|------|------|
| `youyun-plot.lsp` | 主程序，初始化环境并加载批量打印 |
| `pkg.lsp` | 包清单（`:FILES` 列出 `youyun-plot.lsp` 与 `youyun-plot.zip`） |
| `youyun-plot.zip` | 完整安装包（闭源资源，未随源码仓库提交） |
| `PLAN.md` | 现状、已知问题、扩展点与测试说明 |

## 依赖

- `base`
- Windows CAD（依赖注册表、`mklink` 目录联接）
- 外部 `pdftk.exe` / `libiconv2.dll`（首次运行自动下载解压，或从 `@:*prefix*bin` 复制）
- 发布包中的 `youyun-plot.zip` / `有云批量打印.vlx` / `预设模板\初始设置`

## 配置

无配置项。

## 使用说明

1. 首次运行会自动创建目录链接和解压文件
2. 自动下载 pdftk 工具
3. 加载有云批量打印 VLX 模块

具体流程：`youyun-plot:bplot` 读取注册表“我的文档”路径，在
`<Documents>\有云批量打印` 创建指向包目录的目录联接（若同名目录已存在且不含
`pkg.lsp`，会先改名为 `<Documents>\有云批量打印.b`），随后准备 `pdftk.exe`、
初始模板并加载 `有云批量打印.vlx`，最后调用 `PDF1` 批打界面。

## 已知限制

- 仅支持 Windows：路径、注册表、`mklink` 与 `start-bg` 均依赖 Windows 环境。
- 本包为闭源第三方署名包（`OPENSOURCE 0`），`youyun-plot.zip`、`有云批量打印.vlx`
  与 `预设模板` 不在源码仓库中（`.gitignore` 忽略 `*.zip` / `*.vlx`），干净检出无法
  直接完成首次初始化，需通过发布安装包获取。
- 首次运行会改写用户 Documents 目录、临时将 `secureload` 置 0 并在结束时置 1，
  且各步骤缺少错误回滚；请勿在未备份的日常环境中直接首次运行，详见 `PLAN.md`
  「已知问题」。
- 当前仅提供菜单入口 `youyun-plot:bplot`，无无交互/AI 入口、无自动化测试文件；
  下载或加载失败时部分分支无提示。

## 测试与验证

离线静态检查（在 `packages` 仓库根目录）：

```bash
node ../atlisp-lint/bin/atlisp-lint --file youyun-plot/youyun-plot.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file youyun-plot/pkg.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

`python3 scripts/check_package_meta.py youyun-plot` 在当前检出会因缺少
`youyun-plot.zip` 报错（已知问题，需完整发布包资源）。`youyun-plot:bplot` 的完整
首次运行与失败路径测试需在隔离的 Windows + CAD 环境按 `PLAN.md`「测试说明」手工
执行，测试后恢复 `secureload` 并清理 `<Documents>\有云批量打印*`。

## 安装

在 CAD 命令行执行：
```
@I youyun-plot
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 3.4.6
- **分类**: 打印
- **开源**: 否
