# structure-tools PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 1.0.2。
- 包内 `.lsp`：3 个，函数 2 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：外部程序启动器封装。`structure-tools.lsp` 注册 5 个菜单项，统一调用
  `stru:jiegou-tools` 定位并启动 `structure-tools/<工具>-tools.exe`；5 个
  Windows PE32 可执行文件（小虎 XIAOHU / STR / 老董 LaoDong / 结构计算 JieGou /
  钢结构细部 steel）已随包跟踪在仓库中，缺失时才走服务端下载分支。
- 菜单：组「结构计算工具」，项「小虎工具箱 / 结构计算STR / 老董结构 / 结构计算 /
  钢结构细部」，命令均为字面量字符串，服务端菜单扫描可识别。
- 依赖：`base`（`@:add-menu` / `@:log` / `@:down-pkg-file` / `@:uri` 及
  `packages/` 支持路径约定）。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `structure-tools.lsp` / `pkg.lsp` / `README.md` 现状在 PLAN.md 增补
  「已知问题」「扩展点」「测试说明」三节；同步修复 `stru:jiegou-tools` 下载分支
  引用未定义变量 `edition` 的问题（改用 `"stable"`），下载后重新 `findfile` 再启动，
  补 docstring 与缺失/下载失败提示，并在 README.md 补充目录说明、限制与验证说明。

## 已知问题

### P0

- （暂无；已修复项见「待办」2026-12-29 说明：原下载分支 `edition` 未定义、
  下载完成后不重新定位文件也不启动。）

### P1

- **无进程检测/重复启动保护**：每次点击菜单都直接 `command "start"` 拉起外部
  EXE，未判断对应进程是否已运行；重复点击会打开多个实例（外部工具多为单实例
  或自带窗口记忆，重复启动可能叠加窗口）。
- **缺少错误兜底**：`command "start"` 未包 `vl-catch-all-apply`，也不临时置
  `cmdecho` 0，部分 CAD（命令上下文受限或安全策略拦截 shell）可能回显命令或报错；
  启动失败后仅靠 `princ` 提示。
- **仅 Windows 可用**：5 个外部程序均为 32 位 Windows PE 可执行文件，macOS/Linux
  或非 Windows 宿主环境无法运行；包内未做平台分支。
- **无 AI / 无交互入口**：唯一入口 `stru:jiegou-tools` 会启动外部程序，且无
  「已安装/未安装/是否运行」状态查询，agent / 脚本无法安全复用，不符合
  `packages/AGENTS.md` 的 `stru:ai-*` 约定。
- **路径依赖支持路径**：通过相对路径 `packages/structure-tools/<工具>-tools.exe`
  调 `findfile`；若 `packages/` 不在当前 CAD 支持路径、或当前目录不同，会误判
  为「未安装」并触发下载；未使用 `@:package-path` 或 `@:*prefix*` 规范化路径。
- **下载分支依赖网络与内核版本**：仅当 `findfile` 未命中时调用
  `@:down-pkg-file (@:uri) ... "stable"`；离线/服务端不可达时下载失败，当前会
  输出提示但无重试/日志文件，`@:log` 在新旧内核上的兼容性未实测。
- **无文件完整性校验**：不校验 EXE 大小/哈希/版本，也不检查是否被 CAD 安全策略
  拦截；仓库中 exe 与 `pkg.lsp` 版本号无对应关系。

### P2

- **参数拼写与工具映射无校验**：`file-capital` 直接拼进文件名；传入
  `"LaoDong"` 以外的拼写（如 `"laodong"`）会在 Windows 大小写不敏感文件系统上
  命中，但 Linux/大小写敏感存储上会判定缺失；无可用工具名白名单。
- **文件编码注释与内容不一致**：`structure-tools.lsp` / `pkg.lsp` 实际为 UTF-8，
  末尾却保留 `coding: gb2312` 的 Local variables 注释（历史遗留，不影响运行）。
- **清单与元数据风格**：`pkg.lsp` 使用 `@:def-pkg` 而多数包用 `@::def-pkg`；
  `:FILES` 仅列 `structure-tools`，5 个 exe 是随包资源但未在清单中显式列出
  （依赖包发布工具按目录打包，更换发布方式时需注意）。
- **残留分析文件**：目录内 `structure-tools.fas.analysis.json` /
  `structure-tools-whole.fas.analysis.json` 为旧编译分析产物，非运行时资源，
  可按需清理但不影响功能。
- **无可选参数透传**：无法给外部工具传命令行参数或指定打开的文件/图纸。

## 扩展点

- **P1 公共启动器**：本包与 `acmecad2021` / `alt-run` / `autohotkey` /
  `everything` / `pdftk` 同属「检查 → 下载 → 启动外部 EXE」模式，可抽取公共
  `ext:launch`（含进程检测、失败提示、平台判断）统一维护。
- **P1 进程复用**：参考 `alt-run:running-p` 的 `sys:list-process-name` 写法，
  按 `"<文件大写>.EXE"` 判断是否已在运行，已运行则提示并跳过启动；对
  `sys:list-process-name` 不存在的宿主用 `vl-catch-all-apply` 降级。
- **P1 路径规范化**：优先用 `(@:package-path "structure-tools")` 或
  `@:*prefix*` 拼绝对路径，再统一用于 `findfile` 与启动，避免相对路径歧义。
- **P1 状态查询 AI 入口**：新增 `stru:ai-status (file-capital)` 返回
  `((:exists . T/nil) (:path . ...))` 之类结构（用字符串键符合方言约定），
  以及 `stru:ai-launch`（无模态框，失败 `princ` 返回 nil），并在 README 补
  `## AI 调用` 表。
- **P2 工具名表**：用显式 alist（字符串键，如 `("XiaoHu" . "XiaoHu")`）约束
  5 个工具名并给中文显示名，拼错时直接提示可用列表。
- **P2 下载校验**：对缺失 EXE 增加大小/哈希检查，失败时给出可操作的提示；
  资源清单可在 `pkg.lsp` 或独立 JSON 中登记版本。
- **P2 异步下载与进度提示**：下载 25MB 级 `steel-tools.exe` 时给出进度/等待
  提示，避免误以为卡死；下载完成后自动定位并启动（当前已重新 `findfile`）。
- **P3 平台分支**：非 Windows 宿主直接提示「仅支持 Windows」，不再尝试下载/启动
  `.exe`。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行
# 单文件 lint，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file structure-tools/structure-tools.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file structure-tools/pkg.lsp --only-errors
# 跨文件/项目检查（可选）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file structure-tools/structure-tools.lsp --project
# 包元数据与清单一致性、全仓审计
python3 scripts/check_package_meta.py
python3 scripts/audit_packages.py
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：
- `pkg.lsp` 的 `:NAME` 必须为 `structure-tools` 且与目录名一致；
  `:FILES` 中的 `structure-tools` 对应 `structure-tools.lsp`；源码须为 UTF-8。
- 5 个菜单项的组名/项名/命令字符串须为字面量，且 `stru:jiegou-tools` 存在，
  保证服务端菜单扫描可识别。
- 确认 5 个 `*-tools.exe` 均存在且大小稳定：`XiaoHu-tools.exe`、
  `STR-tools.exe`、`LaoDong-tools.exe`、`JieGou-tools.exe`、`steel-tools.exe`；
  `README.md` 中的菜单命令与工具名（`XiaoHu`/`STR`/`LaoDong`/`JieGou`/`steel`）
  与菜单注册一致。
- `stru:jiegou-tools` 局部变量表为 `/ app-name app-path`，无全局变量泄漏；
  下载分支使用已定义的 `"stable"` 而非未定义变量。

### 离线行为核对
- 用纯字符串检查菜单命令拼接：`"structure-tools/" + file-capital + "-tools.exe"`
  与目录内实际文件名逐一比对（注意大小写：`LaoDong`、`XiaoHu`、`JieGou`、
  `STR`、`steel`）。
- 由于启动动作会拉起 Windows GUI 程序且下载需网络，离线环境不实际执行
  `stru:jiegou-tools`，避免触发下载或启动外部进程。

### CAD 真机 / 临时图纸实测（Windows + 网络可达）
1. 新建临时图纸（禁止使用用户当前图纸），加载包：`@I structure-tools` 或
   `(@:package-install "structure-tools")`。
2. 确认 5 个 exe 在包目录可被 `(findfile "packages/structure-tools/XiaoHu-tools.exe")`
   等路径命中；依次执行 5 个菜单项或
   `(stru:jiegou-tools "XiaoHu")` / `"STR"` / `"LaoDong"` / `"JieGou"` /
   `"steel"`，预期对应外部程序窗口启动，命令行无报错。
3. 将某个 exe 临时改名模拟缺失（仅临时目录/副本，不改仓库），执行对应菜单：
   预期输出下载日志、经服务端下载后重新定位并启动；断网时输出
   「未找到或下载失败」提示而非静默失败。
4. 重复执行同一菜单项：当前实现会再次启动（已知问题）；增加进程检测后预期提示
   已在运行。
5. 测试结束关闭临时文档且不保存，并恢复被临时改名的文件。

> 2026-12-29 本次完成了文档增补与下载分支小修，已执行离线静态检查；
> 未在真机 CAD 上触发下载与外部程序启动。
