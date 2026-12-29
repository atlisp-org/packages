# autohotkey - AutoHotKey

AutoHotKey (AHK) 是简易而功能强大的热键脚本语言，可记录键盘、鼠标、游戏摇杆动作。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 外部程序 > AutoHotKey | `(autohotkey:open)` | 启动 AutoHotKey 程序 |

## 源文件

| 文件 | 说明 |
|------|------|
| `autohotkey.lsp` | 主程序，自动下载并启动 AutoHotKey |

## 依赖

- `base`

## 配置

无配置项。首次运行会自动从网络下载 `AutoHotKey.zip` 到 `bin` 目录。

## 已知限制

- 仅支持 Windows（通过 `start-bg` 启动 `bin\AutoHotKey\Autohotkey.exe`）。
- 当前无进程检测：重复执行菜单命令会重复启动 AutoHotKey 主程序。
- 首次运行需联网下载，下载失败时暂无提示；也无哈希/版本校验。
- 暂不支持传入 `.ahk` 脚本路径或命令行参数。

完整已知问题、扩展点与测试步骤见 [PLAN.md](PLAN.md)。

## 验证

```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file autohotkey/autohotkey.lsp --only-errors
python3 scripts/check_package_meta.py
git -c core.whitespace=cr-at-eol diff --check
```

真机验证需在 Windows + 临时图纸中触发菜单下载并确认外部程序启动，
详见 PLAN.md 的「测试说明」。

## 安装

在 CAD 命令行执行：
```
@I autohotkey
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.3
- **分类**: APP
- **开源**: 否
