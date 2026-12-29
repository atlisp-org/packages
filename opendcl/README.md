# OpenDCL 运行时库

根据 CAD 运行环境自动下载匹配的 OpenDCL 运行时支持库和语言包，无需下载全部文件。

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `@:load-opendcl` | 无 | 加载 OpenDCL 运行时库 |

## 依赖

- **OpenDCL ARX** - 根据 CAD 版本和平台自动下载
- **Runtime.Res.dll** - 语言资源文件（根据 CAD 语言环境下载）

## 工作原理

1. 检测当前 CAD 版本号（acadver 前两位）
2. 检测系统架构（AMD64 或 x86）
3. 自动下载匹配的 `OpenDCL.{架构}.{版本}.arx` 文件
4. 下载对应语言包（CHS/DEU/ENU/ESM/FRA/RUS/ZH）
5. 加载 ARX 到 CAD

## 支持语言

| 语言代码 | 语言 |
|----------|------|
| CHS | 中文简体 |
| ZH | 中文 |
| ENU | 英文 |
| DEU | 德语 |
| ESM | 西班牙语 |
| FRA | 法语 |
| RUS | 俄语 |

## 安装

```lisp
(@:package-install "opendcl")
```

> 注意：加载 `opendcl.lsp` 时会自动执行 `(@:load-opendcl)`。若本机没有对应架构/
> 版本的 ARX，会联网下载并在需要时弹出提示、轮询等待文件下载完成。

## 已知限制

- 面向 Windows AutoCAD；架构判断仅区分 `AMD64`（`x64.` 前缀）与其他（无架构段），
  版本取 `acadver` 前两位，未适配 ZWCAD/GStarCAD/BricsCAD 及 ARM64。
- 首次使用需联网，且对 `@:*prefix*` / 包目录有写权限；下载失败、文件缺失或
  轮询超时目前没有完善的超时/错误反馈，可能报错或长时间等待。
- 语言包按 CAD 的 `locale` 选择，仅支持 `CHS/DEU/ENU/ESM/FRA/RUS/ZH`，其他语言
  回退英文 `ENU`；`Runtime.Res.dll` 与 ARX 需位于 `@:*prefix*` 供 OpenDCL 使用。
- 无菜单与 AI 无交互入口；`test.lsp` 当前为空占位，无自动测试。
- 详细的已知问题、扩展点与验证步骤见同目录 `PLAN.md`。

## 测试与验证

- 离线静态检查（在 packages 目录执行，0 error 为底线）：
  `node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file opendcl/opendcl.lsp --only-errors`
  以及 `./validate-all.sh opendcl`、`python3 scripts/audit_packages.py`、
  `git -c core.whitespace=cr-at-eol diff --check`。
- CAD 手工验证：在临时图纸中确认未加载 OpenDCL（`(null dcl_getversionex)` 为 T），
  预置或下载对应 `OpenDCL.*.arx` 与 `Runtime.Res.dll` 后执行 `(@:load-opendcl)`，
  检查 `(findfile arxname)`、`(member arxname (arx))` 及 `dcl_getversionex`，
  并重复调用确认幂等；测试后关闭临时图纸且不保存。完整步骤与预期结果见 `PLAN.md`
  「测试说明」节。

## 源文件

| 文件 | 说明 |
|------|------|
| `opendcl.lsp` | 主程序源码 |
| `pkg.lsp` | 包清单 |
| `test.lsp` | 预留测试文件（当前为空占位，未列入包文件清单） |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 1.0.18
- **分类**: Lib
- **许可**: GPL
- **网站**: http://atlisp.cn
