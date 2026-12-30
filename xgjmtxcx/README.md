# xgjmtxcx - 型钢截面特性查询

型钢截面特性查询工具。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 结构 > 型钢截面特性 | `(xgjmtxcx:open)` | 启动型钢截面特性查询工具 |

## 源文件

| 文件 | 说明 |
|------|------|
| `launcher.lsp` | 公共外部程序启动器 `ext:launch`（检查/下载/文件校验/进程检测/启动/状态恢复）、`ext:file-valid-p`（文件存在且大小 > 0）、`ext:log`（安全写入 `@:log`）、`ext:start-exe`（`start-bg` 不可用时回退 `startapp`）、`ext:process-running-p` 与 `ext:process-entry-match-p`（按文件名忽略大小写匹配进程） |
| `xgjmtxcx.lsp` | 主程序，注册菜单、定位/下载并启动外部 EXE 工具，提供状态查询与 AI 入口 |

## 依赖

- `base`

## 配置

无配置项。首次运行会自动下载 EXE 文件到 `@:*prefix*` 下的 `bin/` 目录。

## 已知限制

- 外部程序 `bin\xgjmtxcxgj_v1.0.exe` 未随包跟踪，首次使用需联网下载；
  下载失败时会输出提示并返回 `nil`。
- 仅支持 Windows（外部程序为 `.exe`）；启动优先用 `start-bg` 命令，不可用时回退 `startapp`，均失败则提示手工运行程序路径。
- 已通过公共启动器 `ext:launch` 做进程检测，重复点击菜单不会重复启动；
  下载后校验文件存在且大小大于 0 字节，下载/启动/失败原因会写入 `@:log` 便于排查
  （尚未校验哈希/版本）。
- 暂不支持参数透传，完整已知问题与扩展点见 `PLAN.md`。

## AI 调用

| 函数 | 说明 | 示例 |
|------|------|------|
| `(xgjmtxcx:ai-status)` | 查询外部程序状态，返回字符串键 alist（`"exists"`/`"path"`/`"running"`） | `(xgjmtxcx:ai-status)` |
| `(xgjmtxcx:ai-launch)` | 无交互启动外部程序，不弹模态框；已运行或启动成功返回 `T`，失败 `princ` 原因并返回 `nil` | `(xgjmtxcx:ai-launch)` |

## 测试与验证

- 静态检查：`node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file xgjmtxcx/xgjmtxcx.lsp --only-errors`
- 空白检查：`git -c core.whitespace=cr-at-eol diff --check`
- 真机/手工验证步骤见 `PLAN.md` 的「测试说明」；测试请使用临时图纸，
  测完关闭且不保存。

## 安装

在 CAD 命令行执行：
```
@I xgjmtxcx
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.3
- **分类**: 结构
- **开源**: 否
