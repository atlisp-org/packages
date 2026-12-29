# structure-tools - 结构计算工具集

5 个结构常用计算工具：小虎工具箱、STR、老董结构工具箱、结构计算工具箱、钢结构细部。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 结构计算工具 > 小虎工具箱 | `(stru:jiegou-tools "XiaoHu")` | 启动小虎工具箱 |
| 结构计算工具 > 结构计算STR | `(stru:jiegou-tools "STR")` | 启动 STR 结构计算 |
| 结构计算工具 > 老董结构 | `(stru:jiegou-tools "LaoDong")` | 启动老董结构工具箱 |
| 结构计算工具 > 结构计算 | `(stru:jiegou-tools "JieGou")` | 启动结构计算工具箱 |
| 结构计算工具 > 钢结构细部 | `(stru:jiegou-tools "steel")` | 启动钢结构细部设计 |

## 源文件

| 文件 | 说明 |
|------|------|
| `structure-tools.lsp` | 主程序，启动外部 EXE 工具 |

## 外部工具

| 文件 | 说明 |
|------|------|
| `XiaoHu-tools.exe` | 小虎工具箱第四版 |
| `STR-tools.exe` | 结构计算 STR |
| `LaoDong-tools.exe` | 老董结构工具箱 2.0 |
| `JieGou-tools.exe` | 结构计算工具箱 |
| `steel-tools.exe` | 钢结构细部设计 |

## 依赖

- `base`（隐含）

## 配置

无配置项。包内已随仓库附带 5 个 `.exe`；若文件缺失，首次运行会尝试从
@lisp 服务端下载后再启动。

## 已知限制

- 仅支持 Windows（5 个外部工具均为 32 位 Windows 可执行文件）。
- 重复点击菜单会再次启动外部程序，暂无进程复用/运行状态检测。
- 启动依赖 CAD 的 `packages/` 支持路径；若路径变更，`findfile` 可能误判为
  未安装并触发下载。
- 无 AI 调用入口与命令行参数透传；未知问题与扩展点详见 `PLAN.md`。

## 验证

离线检查（0 error 为底线）：

```bash
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file structure-tools/structure-tools.lsp --only-errors
python3 scripts/check_package_meta.py
python3 scripts/audit_packages.py
git -c core.whitespace=cr-at-eol diff --check
```

真机验证请在新建临时图纸中执行 `@I structure-tools`，再逐一点击「结构计算工具」
菜单确认对应程序启动；测试后关闭临时图纸且不保存。

## 安装

在 CAD 命令行执行：
```
@I structure-tools
```

## 信息

- **作者**: 网络收集
- **版本**: 1.0.2
- **分类**: 结构
- **开源**: 否
