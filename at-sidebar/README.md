# @侧边栏

@lisp侧边栏,C#版本

## 功能特性

| 菜单 | 命令 | 说明 |
|------|------|------|
| 加载侧边栏 | `at-sidebar:load` |  |
| 编译侧边栏 | `at-sidebar:compile` |  |

## 函数列表

| 函数 | 说明 |
|------|------|
| `at-sidebar:make-pattern-img` | 开发版本 |
| `at-sidebar:make-library-img` | 开发版本 |
| `at-sidebar:solve-self-reference` | 解决自参照问题 |

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `at-sidebar:first` | `我是配置项 at-sidebar:first 的值` | 这个配置项的用途说明。 |

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-sidebar
```

或：
```lisp
(@:package-install "at-sidebar")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-sidebar.lsp` | |
| `at-sidebar-ZWCAD.csproj` | |
| `at-sidebar-AutoCAD.csproj` | |
| `at-sidebar-GstarCAD.csproj` | |
| `at-sidebar.slnx` | |
| `global-using.cs` | |
| `global-using-AutoCAD.cs` | |
| `global-using-ZWCAD.cs` | |
| `global-using-GstarCAD.cs` | |
| `palette.cs` | |
| `atlispwv.cs` | |
| `compile.bat` | |
| `build-matrix.ps1` | Windows 多系列构建矩阵 |
| `build-matrix.sh` | Linux/国内网络多系列构建矩阵 |
| `readme.org` | 功能与部署说明 |
| `install-dotnet.bat` | 安装 .NET SDK 辅助脚本 |

## 版本矩阵（2026-11-30）

AutoCAD 各系列的 .NET 运行时/AutoCAD.NET API 不同，不能用一个 DLL 通吃：

| AutoCAD | 目标框架 | AutoCAD.NET | 输出目录 |
|---|---|---|---|
| 2021–2024 | net48 | 24.3.0 | `net/2021-2024/` |
| 2025–2026 | net8.0-windows | 25.0.0 | `net/2025-2026/` |
| 2027 | net10.0-windows | 26.0.0 | `net/2027/` |

构建（Windows + .NET SDK + Autodesk SDK）：

```powershell
powershell -ExecutionPolicy Bypass -File build-matrix.ps1
# 单系列：-Family 2021-2024
# 自定义 AutoCAD.NET 版本：-AutoCadNet24 24.3.0
```

Linux/国内网络可用 `build-matrix.sh`（支持 `NUGET_SOURCE`、`DOTNET10`、
`SSL_CERT_FILE`、`LOCAL_NUGET_SOURCE`）：

```sh
./build-matrix.sh
# 只编 2021-2024：SKIP_NET8=1 DOTNET10=/tmp/dotnet10/dotnet ./build-matrix.sh
```

已实测（Linux，2026-11-30）：

| 档 | SDK | 结果 |
|---|---|---|
| 2021-2024 `net48` | .NET 9 | ✅ 0 error |
| 2025-2026 `net8.0-windows` | .NET 9 | ✅ 0 error（已用直接引用 Core 25.0.0 兜底） |
| 2027 `net10.0-windows` | .NET 10 | ✅ 0 error |

`AutoCAD.NET` 的宿主 DLL 通过 `ExcludeAssets="runtime"` 不复制到输出目录；
`net48` 在非 Windows 主机靠 `Microsoft.NETFramework.ReferenceAssemblies` 包。

Linux 示例（系统 CA 在 `/etc/pki/tls/certs` 时）：

```sh
export SSL_CERT_FILE=/etc/pki/tls/certs/ca-bundle.crt
export SSL_CERT_DIR=/etc/pki/tls/certs
NUGET_SOURCE=https://nuget.azure.cn/v3/index.json \
DOTNET10=/path/to/dotnet10/dotnet ./build-matrix.sh
```

已知上游问题：`AutoCAD.NET 25.0.0` 的 nuspec 依赖
`AutoCAD.NET.Core [25.0.0-V058]`，该版本不在公共 NuGet 源。工程里对
`net8.0-windows` 直接引用 `AutoCAD.NET.Core 25.0.0`，NuGet 会按“直接依赖优先”
解析并给出预期警告 `NU1608`（已在工程内抑制），因此 2025-2026 档也能在
Linux 上直接编译。

`at-sidebar.lsp` 的 `at-sidebar:acad-family` 按 `ACADVER` 选择
`net/<系列>/at-sidebar-AutoCAD.dll`；没有新布局时回退旧的
`net/at-sidebar-AutoCAD.dll`。`palette.cs` 的 `HostOk()` 在运行时再核对一次
`ACADVER`/x64，不匹配时提示"重新安装匹配模块"，不再静默失败。

## 作者

- VitalGG
  - vitalgg@gmail.com

## 已知问题与限制

- 仓库不包含 `net/` 编译产物，首次使用需本地 .NET SDK + NuGet 编译；2025-2026/2027 档缺 DLL 时只提示手动运行 `build-matrix.ps1 -Family <系列>`。
- 自助编译依赖 Windows `compile.bat` / `command "start"`，Linux/macOS 或无桌面环境只能手动 `build-matrix.sh`。
- 仅适配 AutoCAD 2021-2027（按 `ACADVER` 24/25/26 分档）及 ZWCAD/GStarCAD；BricsCAD 与 2020 及更早版本未适配。
- 每次 `at-sidebar:load` 会复制带时间戳的 DLL 副本，旧副本不会自动清理。
- 旧版辅助函数（`make-pattern-img` / `make-library-img` / `insertlib` / `hatch` 等）依赖 `@::*prefix*` 目录、固定打印设备/配置及命令上下文，部分会联网下载，非交互批量调用可能失败。
- `solve-self-reference` / `thumbnail` 会直接修改当前图纸（炸块、原点、窗口尺寸/视图），且未做状态恢复；请先另存副本。
- 暂无可被 AI/脚本无交互调用的入口，加载面板需要 Windows CAD 环境与已编译 DLL。

## 测试与验证

- 静态检查：`node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file at-sidebar/at-sidebar.lsp --only-errors`、`python3 scripts/check_package_meta.py`。
- 构建验证：Linux 运行 `./build-matrix.sh`，Windows 运行 `powershell -ExecutionPolicy Bypass -File build-matrix.ps1`，确认三档 DLL 生成（`net8.0-windows` 允许已抑制的 `NU1608` 警告，其余 0 error）。
- CAD 实测：新建临时图纸 → `@I at-sidebar` → 编译/构建 → 执行 `(at-sidebar:load)` → 确认按 `ACADVER` 加载对应系列 DLL 并弹出 `@Palette` 面板；缺 DLL 分支只提示不静默失败。测试后关闭临时图纸且不保存。
- 更完整的测试步骤与已知问题清单见 `PLAN.md`。

## 版本

- 0.1.25

## 许可证

请查看源码获取许可信息
