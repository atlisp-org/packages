# Everything

基于名称快速定位文件和文件夹。调用 Everything 搜索引擎，实现文件即时搜索。

## 菜单命令

| 菜单组 | 命令名称 | 调用函数 | 说明 |
|--------|----------|----------|------|
| 外部程序 | Everything | `(everything:start)` | 启动 Everything 搜索工具 |

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `everything:start` | 无 | 下载并启动 Everything.exe 搜索工具 |

## 依赖

- **base** - @lisp 基础包
- **外部程序** - Everything.exe（首次运行自动下载）

## 已知限制

- 仅支持 Windows（通过 `start-bg` 启动 `bin\everything.exe`）。
- 当前无进程检测：重复执行菜单命令会重复启动 Everything 主程序。
- 首次运行需联网下载，下载失败时暂无提示；也无哈希/版本校验。
- 暂不支持传入搜索关键词或命令行参数，也不提供非交互 AI 入口。
- 完整已知问题、扩展点与测试步骤见 [PLAN.md](PLAN.md)。

## 验证

```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file everything/everything.lsp --only-errors
python3 scripts/check_package_meta.py everything
git -c core.whitespace=cr-at-eol diff --check
```

真机验证需在 Windows + 临时图纸中触发菜单下载并确认外部程序启动，
详见 PLAN.md 的「测试说明」。

## 安装

```lisp
(@:package-install "everything")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `everything.lsp` | 主程序源码 |
| `pkg.lsp` | 包清单 |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.0.8
- **分类**: APP
- **网站**: http://atlisp.cn
