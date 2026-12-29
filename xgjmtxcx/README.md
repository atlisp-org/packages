# xgjmtxcx - 型钢截面特性查询

型钢截面特性查询工具。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 结构 > 型钢截面特性 | `(xgjmtxcx:open)` | 启动型钢截面特性查询工具 |

## 源文件

| 文件 | 说明 |
|------|------|
| `xgjmtxcx.lsp` | 主程序，注册菜单、定位/下载并启动外部 EXE 工具 |

## 依赖

- `base`

## 配置

无配置项。首次运行会自动下载 EXE 文件到 `@:*prefix*` 下的 `bin/` 目录。

## 已知限制

- 外部程序 `bin\xgjmtxcxgj_v1.0.exe` 未随包跟踪，首次使用需联网下载；
  下载失败时会输出提示并返回 `nil`。
- 仅支持 Windows（外部程序为 `.exe`），且启动依赖 CAD 的 `start-bg` 命令。
- 未做进程检测，重复点击菜单会重复启动外部程序；下载也不校验哈希/版本。
- 当前没有无交互查询入口或参数透传，完整已知问题与扩展点见 `PLAN.md`。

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
