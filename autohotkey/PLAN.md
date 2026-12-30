# autohotkey PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.3。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `autohotkey.lsp` 主程序），函数 1 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：外部程序启动器封装。`autohotkey.lsp` 仅负责注册菜单、按需下载
  `archives/AutoHotKey.zip` 到 `bin/`，并用 `start-bg` 启动
  `bin\AutoHotKey\AutoHotkey.exe`；热键脚本本身由 AutoHotKey 外部程序运行。
- 菜单：`(@:add-menu "外部程序" "AutoHotKey" "(autohotkey:open)")`。
- 依赖：`base`（`@:add-menu` / `@:down-and-unzip` / `@:*prefix*`）。
- 无资源文件跟踪进仓库，可执行文件在首次运行时下载。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `autohotkey.lsp` / `pkg.lsp` / `README.md` 现状在 PLAN.md 增补
  「已知问题」「扩展点」「测试说明」三节，并在 README.md 增加限制与验证说明。

## 已知问题

### P0
- （暂无）

### P1
- **无进程检测/重复启动保护**：`autohotkey:open` 每次调用都直接 `start-bg`，
  未像 `alt-run:running-p` 那样通过 `sys:list-process-name` 判断
  `AUTOHOTKEY.EXE` 是否已在运行，重复点击菜单会拉起多个实例（AutoHotKey
  实际为脚本运行器，多个实例可能叠加热键）。
- **下载失败无提示**：`findfile` 找不到 exe 时调用 `@:down-and-unzip`，若断网/
  压缩包不可用导致下载失败，后续 `findfile` 分支静默跳过，用户点击菜单后
  没有任何成功或失败反馈。
- **`start-bg` 依赖 PGP 别名与环境差异**：启动方式为
  `(command "start-bg" (strcat @:*prefix* app))`；在未定义 `start-bg` 别名或
  命令上下文受限的 CAD（如部分 ZWCAD/BricsCAD 环境）可能直接报错，
  且缺少 `vl-catch-all-apply` 兜底。
- **`cmdecho` 恢复不保证**：`setvar "cmdecho" 0` 后若 `command "start-bg"`
  抛错，`cmdecho` 不会被恢复为 1；未使用 `@:with-state` 或 `vl-catch-all-apply`
  包一层 `finally` 式恢复。
- **平台限制**：仅 Windows 可运行 `.exe`；macOS/Linux 或其他宿主无对应分支。
- **无 AI/无交互入口**：唯一入口 `autohotkey:open` 通过 `command` 启动外部
  程序，且无参数；agent / 脚本无法区分“已安装/未安装/进程是否运行”状态。

### P2
- **路径解析依赖当前目录/支持路径**：exe 路径 `bin\\AutoHotKey\\Autohotkey.exe`
  相对路径传给 `findfile`，而启动时拼接 `@:*prefix*`；若通过菜单启动时
  当前目录或 `@:*prefix*` 与预期不一致，可能出现 `findfile` 判定与启动路径
  不一致；`@:*prefix*` 未判空。
- **无版本/完整性校验**：`@:down-and-unzip` 直接解压到 `bin`，不校验哈希、
  不区分 32/64 位与 AHK v1/v2，也不清理旧版本。
- **无可选脚本参数**：`autohotkey:open` 无法传入 `.ahk` 脚本路径或启动参数，
  仅打开 AutoHotKey 主程序（脚本需用户在外部自行打开/拖放）。
- **无错误日志**：下载或启动失败无 `princ`/`@:prompt` 原因说明，排查需手工
  检查 `bin/` 目录与网络。
- **无自动测试入口**：仓库未跟踪 exe，包内无纯逻辑测试文件；当前只能做静态
  lint 与真机/临时文档功能验证。

## 扩展点

- **P1 进程复用**：参考 `alt-run/alt-run.lsp` 的 `alt-run:running-p`，增加
  `autohotkey:running-p`（`sys:list-process-name` 大小写不敏感匹配
  `AUTOHOTKEY.EXE`，接口不存在时用 `vl-catch-all-apply` 降级返回 nil），
  已运行则提示并跳过下载/启动。
- **P1 失败反馈与状态保护**：下载失败后 `(@:prompt "AutoHotKey 下载失败，请检查网络。")`；
  启动段用 `@:with-state` 或 `vl-catch-all-apply` 恢复 `cmdecho`。
- **P1 抽取公共启动器**：与 `acmecad2021` / `alt-run` / `everything` / `pdftk` /
  `youyun-plot` 同模式，可并入公共 `ext:launch`（见 `acmecad2021/PLAN.md` R1）
  统一“检查 → 下载 → 启动 → 进程检测 → 失败提示”。
- **P2 参数化启动**：`(autohotkey:open script-path args)` 支持传入 `.ahk`
  脚本与附加参数，或新增 `autohotkey:run-script` 用
  `AutoHotkey.exe "脚本路径"` 启动指定脚本。
- **P2 非交互 AI 入口**：提供 `autohotkey:ai-status`（返回 exe 是否存在、
  路径、是否在运行）与 `autohotkey:ai-launch`（形参传脚本路径/参数，不弹模态框，
  失败返回 nil 并 `princ` 原因），格式遵循 `packages/AGENTS.md` 的
  `<ns>:ai-<动作>` 约定，并补充 README 的 AI 调用表。
- **P2 路径规范化**：用 `@:*prefix*` 拼出绝对路径后再统一用于 `findfile` 与
  启动，或通过包目录解析；启动前校验 `@:*prefix*` 非空。
- **P3 下载校验与版本管理**：压缩包哈希校验、AHK v1/v2 选择、覆盖升级前
  备份/清理旧目录；资源清单如固定版本可登记在 `pkg.lsp` 或独立 JSON。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行
# 单文件 lint，0 error 为底线（当前实现无 error）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file autohotkey/autohotkey.lsp --only-errors
# 跨文件/项目检查（可选）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file autohotkey/autohotkey.lsp --project
# 包元数据与清单一致性
python3 scripts/check_package_meta.py
python3 scripts/audit_packages.py
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 必须为 `autohotkey` 且与目录名一致；
`:FILES "autohotkey"` 对应 `autohotkey.lsp`；源码须为 UTF-8。

### 离线行为核对
- 确认 `(@:add-menu "外部程序" "AutoHotKey" "(autohotkey:open)")` 的菜单名
  与命令字符串为字面量且函数 `autohotkey:open` 存在，保证服务端菜单扫描可识别。
- 确认 `autohotkey:open` 局部变量表声明 `/ app`，无全局变量泄漏；
  可人工审查 `bin\AutoHotKey\Autohotkey.exe`、`archives/AutoHotKey.zip`
  路径拼写与 README 一致。
- 由于包依赖外部 Windows 可执行程序且下载需网络，离线环境不实际执行
  `autohotkey:open`，避免触发下载或拉起外部进程。

### CAD 真机 / 临时图纸实测（Windows + 网络可达）
1. 新建临时图纸（禁止使用用户当前图纸），加载包：`@I autohotkey` 或
   `(@:package-install "autohotkey")`。
2. 首次运行前确认 `bin\AutoHotKey\AutoHotkey.exe` 不存在；执行菜单
   「外部程序 → AutoHotKey」或 `(autohotkey:open)`，预期：
   - 自动下载并解压 `archives/AutoHotKey.zip` 到 `bin/AutoHotKey/`；
   - 找到 exe 后通过 `start-bg` 启动 AutoHotKey 主窗口，命令回显无报错；
   - `cmdecho` 恢复为原值（正常路径）。
3. 第二次执行：当前实现会再次启动（已知问题）；修复进程检测后预期给出
   “已在运行”提示且不重复拉起。
4. 断网/移走下载源时执行：当前实现静默无提示（已知问题）；修复后应提示
   下载失败原因。
5. 验证 `findfile` 与启动路径一致（在不同当前目录/工作空间下从菜单触发）。
6. 测试结束关闭临时文档且不保存；不要保存或修改用户图纸。

> 2026-12-29 本次仅补充文档，已执行离线静态检查；未在真机 CAD 上触发
> 下载与外部程序启动。
