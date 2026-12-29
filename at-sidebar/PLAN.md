# at-sidebar PLAN

> 分层：core
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.1.25。
- 包内 `.lsp`：1 个（`at-sidebar.lsp`），函数 11 个，AI 入口 0 个。
- 形态：AutoLISP 加载器（按 `ACADVER` 选择按系列编译的 C# DLL，`NETLOAD` 后执行 `@Palette`）+ C# WinForms/WPF 侧边栏宿主（`palette.cs`、`atlispwv.cs`，WebView 承载 @lisp 面板）。
- 多 CAD 工程：`at-sidebar-AutoCAD.csproj` / `at-sidebar-ZWCAD.csproj` / `at-sidebar-GstarCAD.csproj`，用 `build-matrix.ps1` / `build-matrix.sh` 按 AutoCAD 2021-2024（net48）、2025-2026（net8.0-windows）、2027（net10.0-windows）三档输出到 `net/<系列>/`。
- 分层：core；PLAN 覆盖要求：完整。

## 已知问题

1. **依赖本地 .NET SDK 与 NuGet 网络编译**：仓库不跟踪 `net/` 下的编译产物，安装后首次加载若无 DLL 会触发 `at-sidebar:compile`（`compile.bat`）；2025-2026/2027 档缺 DLL 时只打印提示，需用户手动运行 `build-matrix.ps1 -Family <系列>`。
2. **自助编译仅 Windows 可用**：`at-sidebar:compile` 用 `(command "start" ...)` 启动 `compile.bat` / `install-dotnet.bat`，依赖 Windows 桌面与 `.bat` 关联；Linux/macOS 只能手动 `build-matrix.sh`，无桌面环境无法自助编译。
3. **CAD 平台覆盖有限**：`at-sidebar:acad-family` 只识别 AutoCAD `ACADVER` 24.x（2021-2024）、25.x（2025-2026）、26.x（2027），另适配 ZWCAD / GStarCAD；BricsCAD 及 AutoCAD 2020 及更早版本未适配。
4. **加载副本不清理**：`at-sidebar:load` 每次把 DLL 复制成 `<dll>.<timestamp>.dll` 再 `NETLOAD`，避免文件占用，但旧副本长期堆积在 `net/` / `net/<系列>/`，目前没有清理逻辑。
5. **无 AI/脚本入口**：全部能力依赖交互式 CAD 与 C# DLL（菜单“加载侧边栏”“编译侧边栏”），缺少可被 MCP/脚本无交互调用的状态查询或路径解析入口；`at-sidebar:net-dll` 只返回路径，不负责加载。
6. **旧版开发辅助函数有环境前提**：`at-sidebar:make-pattern-img`、`at-sidebar:make-library-img`、`at-sidebar:split-acadpat`、`at-sidebar:insertlib`、`at-sidebar:hatch` 依赖 `@::*prefix*` 下的 `pattern/`、`standard/lib/说明/` 目录、固定打印设备 `PublishToWeb PNG.pc3` 与 `base:ctb` 配置，并在命令上下文运行；局部变量未做 `defun` 局部声明（污染全局），非交互批量调用可能失败。
7. **部分函数会联网下载**：`at-sidebar:insertlib` / `at-sidebar:hatch` 在本地缺文件时通过 `@::uri` 下载 `.dwg` / `.pat`；`@::get-filemtime-from-web` 返回 nil 时时间比较存在出错风险，离线环境会记录 WARN。
8. **直接修改当前图纸**：`at-sidebar:solve-self-reference`（炸开与图纸名同名的块、改原点、purge）和 `at-sidebar:thumbnail`（改窗口状态/尺寸、`zoom e`）没有 `@:state-save/restore` 或视图恢复包装；`solve-self-reference` 在空图 `ssget "x"` 返回 nil 时求包围盒也有出错风险。
9. **方言风险**：`at-sidebar:insertlib` 用 `(last (@::path blkname))` 取块名，`last` 在 ZWCAD 等运行时返回元素而非列表（见仓库 AGENTS 方言限制），跨 CAD 使用需实测确认。

## 扩展点

- **P1 AI/无交互入口**：提供如 `at-sidebar:ai-status`（返回当前平台、匹配系列、DLL 路径/是否存在、是否需要编译），以及可选的非交互加载入口；不弹模态框、缺 DLL 返回 nil 并 `princ` 原因。
- **P1 预编译产物或按需下载**：发布包附带三档 DLL，或缺 DLL 时从官方源按 `ACADVER` 下载并校验哈希，避免用户本地配置 .NET SDK/NuGet。
- **P1 加载副本清理**：加载新副本后删除同目录下旧时间戳副本（保留当前加载的一份），或改复制到临时目录并在下次启动清理。
- **P2 编译流程跨平台化**：把 `compile.bat` 的 `dotnet build` 逻辑收进 LISP（按平台选择 shell/bat），或由 `build-matrix.sh` 提供 Linux 验证入口；`at-sidebar:compile` 不再依赖 `command "start"`。
- **P2 平台扩展**：为 BricsCAD 增加 csproj 与加载分支，并在 `at-sidebar:net-dll` 中扩展旧版 AutoCAD 回退策略（如 2020 及以前 net48）。
- **P2 开发辅助函数整理**：把 `make-pattern-img` / `make-library-img` / `split-acadpat` 移出运行时加载路径或加前缀/局部变量声明；`insertlib` / `hatch` 增加下载超时、空 mtime 保护与本地缓存校验。
- **P2 状态保护**：`solve-self-reference` / `thumbnail` 接入 `@:with-state` 或 `@:view-save/restore`，异常分支也恢复窗口/视图。

## 测试说明

### 离线静态检查（每次改动必做）

```sh
# AutoLISP 语法/规则检查（0 error 为底线）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file at-sidebar/at-sidebar.lsp --only-errors
# 包元数据与 README/PLAN 完整性
python3 scripts/check_package_meta.py
# 空白错误检查
git -c core.whitespace=cr-at-eol diff --check
```

### 构建矩阵（Windows/Linux，需 .NET SDK 与 NuGet 可达）

```sh
# Linux 全档（可用 SKIP_NET8=1 / DOTNET10=... 裁剪）
./build-matrix.sh
# Windows
powershell -ExecutionPolicy Bypass -File build-matrix.ps1
```

验收：`net/2021-2024/at-sidebar-AutoCAD.dll`、`net/2025-2026/at-sidebar-AutoCAD.dll`、`net/2027/at-sidebar-AutoCAD.dll` 生成；`net8.0-windows` 档允许出现并已抑制 `NU1608` 警告，其余 0 error。

### CAD 实测（Windows + AutoCAD/ZWCAD/GStarCAD）

1. 新建临时图纸（不要用用户当前图纸）；执行 `@I at-sidebar` 或 `(@:package-install "at-sidebar")`。
2. 菜单 `@侧边栏 → 编译侧边栏` 触发编译，或提前 `build-matrix.*` 生成匹配系列 DLL。
3. 菜单 `@侧边栏 → 加载侧边栏`（或 `(at-sidebar:load)`）：确认按 `ACADVER` 加载 `net/<系列>/at-sidebar-AutoCAD.dll`，回显 `at-sidebar: loading <系列> -> <副本路径>`，并弹出 `@Palette` 面板。
4. 分别验证：匹配档 DLL 存在时正常加载；旧布局 `net/at-sidebar-AutoCAD.dll` 仅对 2021-2024/ZWCAD/GStarCAD 回退；2025+ 缺模块时只提示 `模块未安装...build-matrix.ps1` 不 NETLOAD；`at-sidebar:net-dll` 返回路径与 `at-sidebar:acad-family` 结果一致。
5. 关闭临时图纸且不保存；不修改生产图纸。

> 2026-12-29 本次仅补充文档，执行了离线静态检查；未在真机 CAD 上重新构建/加载 DLL。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：已在 PLAN.md 补充已知问题、扩展点与测试说明（离线静态检查/构建矩阵/CAD 实测步骤），并同步更新 README.md 的限制与验证章节。
