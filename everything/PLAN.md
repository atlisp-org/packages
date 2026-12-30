# everything PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.8。
- 包内 `.lsp`：2 个，函数 1 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：外部程序启动器封装。`everything.lsp` 仅负责注册菜单、按需下载
  `archives/everything.zip` 到 `bin/`，并用 `start-bg` 启动 `bin\everything.exe`；
  文件检索能力本身由 Windows 上的 Everything 外部程序提供。
- 菜单：`(@:add-menu "外部程序" "Everything" "(everything:start)")`。
- 依赖：`base`（`@:add-menu` / `@:down-and-unzip` / `@:*prefix*`）。
- 无资源文件跟踪进仓库，可执行文件在首次运行时下载。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `everything.lsp` / `pkg.lsp` / `README.md` 现状在 PLAN.md 增补
  「已知问题」「扩展点」「测试说明」三节，并在 README.md 增加限制与验证说明。

## 已知问题

### P0
- （暂无）

### P1
- **无进程检测/重复启动保护**：`everything:start` 每次调用都直接 `start-bg`，
  未像 `alt-run:running-p` 那样通过 `sys:list-process-name` 判断
  `EVERYTHING.EXE` 是否已在运行，重复点击菜单会反复拉起实例（是否表现为
  单实例取决于 Everything 自身配置，LISP 层无保护）。
- **下载失败无提示**：`findfile` 找不到 exe 时调用 `@:down-and-unzip`，若断网/
  压缩包不可用导致下载失败，后续 `findfile` 分支静默跳过，用户点击菜单后
  没有任何成功或失败反馈。
- **`start-bg` 依赖 PGP 别名与环境差异**：启动方式为
  `(command "start-bg" (strcat @:*prefix* app))`；在未定义 `start-bg` 别名或
  命令上下文受限的 CAD（如部分 ZWCAD/BricsCAD 环境）可能直接报错，
  且缺少 `vl-catch-all-apply` 兜底。
- **`cmdecho` 未恢复原值**：`setvar "cmdecho" 0` 后固定写回 `1`，未保存调用前
  的值；若 `command "start-bg"` 抛错，`cmdecho` 也会停留在 0，未使用
  `@:with-state` 或 `vl-catch-all-apply` 包一层恢复逻辑。
- **平台限制**：仅 Windows 可运行 `.exe`；macOS/Linux 或其他宿主无对应分支。
- **无 AI/无交互入口**：唯一入口 `everything:start` 无参数且通过 `command`
  启动外部程序；agent / 脚本无法区分“已安装/未安装/进程是否运行”状态，
  也无法直接带搜索关键词启动。

### P2
- **路径解析依赖当前目录/支持路径**：exe 路径 `bin\\everything.exe` 以相对
  路径传给 `findfile`，而启动时拼接 `@:*prefix*`；若当前目录或 `@:*prefix*`
  与预期不一致，可能出现 `findfile` 判定与启动路径不一致；`@:*prefix*` 未判空。
- **压缩包解压布局未校验**：`@:down-and-unzip "archives/everything.zip" "bin"`
  后按 `bin\everything.exe` 查找，若压缩包内部带子目录或版本升级改名，
  将出现“解压成功但找不到 exe”的静默跳过。
- **无版本/完整性校验**：下载不校验哈希、不区分 32/64 位，也不清理旧版本。
- **无可选搜索参数**：`everything:start` 无法传入搜索关键词或命令行参数，
  仅能打开 Everything 主界面后由用户手动输入。
- **缺少函数 docstring**：`everything:start` 未写功能、返回值/副作用说明，
  不利于后续维护与文档生成。
- **包声明与函数名不完全对应**：`defpackage` 导出 `:open`，实际入口为
  `everything:start`；当前 `defpackage` 为兼容桩不影响运行，但易误导维护者。
- **无错误日志**：下载或启动失败无 `princ`/`@:prompt` 原因说明，排查需手工
  检查 `bin/` 目录与网络。
- **无自动测试入口**：仓库未跟踪 exe，包内无纯逻辑测试文件；当前只能做静态
  lint 与真机/临时文档功能验证。

## 扩展点

- **P1 进程复用**：参考 `alt-run/alt-run.lsp` 的 `alt-run:running-p`，增加
  `everything:running-p`（`sys:list-process-name` 大小写不敏感匹配
  `EVERYTHING.EXE`，接口不存在时用 `vl-catch-all-apply` 降级返回 nil），
  已运行则提示并跳过下载/启动。
- **P1 失败反馈与状态保护**：下载失败后 `(@:prompt "Everything 下载失败，请检查网络。")`；
  启动段保存/恢复原 `cmdecho`，并用 `@:with-state` 或 `vl-catch-all-apply`
  包裹，异常时也能恢复。
- **P1 抽取公共启动器**：与 `acmecad2021` / `alt-run` / `autohotkey` / `pdftk` /
  `youyun-plot` 同模式，可并入公共 `ext:launch`（见 `acmecad2021/PLAN.md` R1）
  统一“检查 → 下载 → 启动 → 进程检测 → 失败提示”。
- **P2 路径规范化与布局校验**：用 `@:*prefix*` 拼出绝对路径后再统一用于
  `findfile` 与启动，或通过包目录解析；启动前校验 `@:*prefix*` 非空，下载后
  校验 `bin\everything.exe` 存在再启动。
- **P2 参数化搜索启动**：`(everything:start search)` 支持传入关键词，按
  Everything 命令行参数（如 `-search "关键词"`）拼接到 `start-bg`，实现
  “CAD 内输入关键词 → 直接打开搜索结果”；需先确认目标版本支持该参数。
- **P2 非交互 AI 入口**：提供 `everything:ai-status`（返回 exe 是否存在、
  路径、是否在运行）与 `everything:ai-launch`（形参传搜索关键词，不弹模态框，
  失败返回 nil 并 `princ` 原因），格式遵循 `packages/AGENTS.md` 的
  `<ns>:ai-<动作>` 约定，并补充 README 的 AI 调用表。
- **P3 下载校验与版本管理**：压缩包哈希校验、32/64 位选择、覆盖升级前
  备份/清理旧目录；资源清单如固定版本可登记在 `pkg.lsp` 或独立 JSON。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行
# 单文件 lint，0 error 为底线（当前实现无 error）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file everything/everything.lsp --only-errors
# 跨文件/项目检查（可选）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file everything/everything.lsp --project
# 包元数据与清单一致性
python3 scripts/check_package_meta.py everything
python3 scripts/audit_packages.py
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 必须为 `everything` 且与目录名一致；
`:FILES "everything"` 对应 `everything.lsp`；源码须为 UTF-8。

### 离线行为核对
- 确认 `(@:add-menu "外部程序" "Everything" "(everything:start)")` 的菜单名
  与命令字符串为字面量且函数 `everything:start` 存在，保证服务端菜单扫描可识别。
- 确认 `everything:start` 局部变量表声明 `/ app`，无全局变量泄漏；
  可人工审查 `bin\\everything.exe`、`archives/everything.zip` 路径拼写与
  README 一致。
- 由于包依赖外部 Windows 可执行程序且下载需网络，离线环境不实际执行
  `everything:start`，避免触发下载或拉起外部进程。

### CAD 真机 / 临时图纸实测（Windows + 网络可达）
1. 新建临时图纸（禁止使用用户当前图纸），加载包：`@I everything` 或
   `(@:package-install "everything")`。
2. 首次运行前确认 `bin\everything.exe` 不存在；执行菜单
   「外部程序 → Everything」或 `(everything:start)`，预期：
   - 自动下载并解压 `archives/everything.zip` 到 `bin/`；
   - 找到 exe 后通过 `start-bg` 启动 Everything 主窗口，命令回显无报错；
   - `cmdecho` 恢复正常（当前实现固定为 1，属已知问题）。
3. 第二次执行：当前实现会再次启动（已知问题）；补充进程检测后预期给出
   “已在运行”提示且不重复拉起。
4. 断网/移走下载源时执行：当前实现静默无提示（已知问题）；修复后应提示
   下载失败原因。
5. 验证 `findfile` 与启动路径一致（在不同当前目录/工作空间下从菜单触发）。
6. 测试结束关闭临时文档且不保存；不要保存或修改用户图纸。

> 2026-12-29 本次仅补充文档，已执行离线静态检查；未在真机 CAD 上触发
> 下载与外部程序启动。
