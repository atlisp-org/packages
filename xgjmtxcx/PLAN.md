# xgjmtxcx PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.3。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `xgjmtxcx.lsp` 主程序），函数 5 个（AI 入口 2 个）。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：外部程序启动器封装。`xgjmtxcx.lsp` 注册菜单「结构 > 型钢截面特性」，
  `xgjmtxcx:exe-path` 按 `@:*prefix*` 拼出 `bin\xgjmtxcxgj_v1.0.exe` 路径，
  `xgjmtxcx:open` 在文件缺失时调用 `@:down-file "bin/xgjmtxcxgj_v1.0.exe"` 下载，
  再用 `start-bg` 启动外部「型钢截面特性查询」EXE。
- 菜单：`(@:add-menu "结构" "型钢截面特性" "(xgjmtxcx:open)")`（字面量，服务端菜单扫描可识别）。
- 依赖：`base`（`@:add-menu` / `@:down-file` / `@:*prefix*`）。
- 无可执行文件等资源随仓库跟踪，EXE 首次运行时从服务端下载。

## 待办

- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29 完成：
  在 PLAN.md 增补「已知问题」「扩展点」「测试说明」三节，并在 README.md 增加
  「已知限制」「测试与验证」；同步在 `xgjmtxcx.lsp` 统一 `findfile` 与启动路径
  （新增 `xgjmtxcx:exe-path`）、补 docstring、下载/启动失败输出提示并返回 `nil`、
  用 `vl-catch-all-apply` 包住 `start-bg` 且恢复调用前的 `cmdecho`；未改动菜单与
  `xgjmtxcx:open` 的调用方式）
- [x] ✅ P1 状态查询 / AI 入口。（2026-12-29 完成：在 `xgjmtxcx.lsp` 新增
  `xgjmtxcx:running-p`（`sys:list-process-name` 大小写不敏感匹配，接口不可用时降级
  返回 `nil`）、`xgjmtxcx:ai-status`（返回 `"exists"`/`"path"`/`"running"` 字符串键
  alist）与 `xgjmtxcx:ai-launch`（无模态框，已运行或启动成功返回 `T`，失败 `princ`
  并返回 `nil`）；在 `README.md` 增加 `## AI 调用` 表。未改动菜单与
  `xgjmtxcx:open` 既有行为）
- [x] ✅ P1 抽取公共外部启动器。（2026-12-29 完成：新增 `launcher.lsp`，提供
  `ext:launch`（统一检查文件→按需下载→进程检测→`start-bg` 启动→恢复 `cmdecho`
  →失败 `princ` 提示，已运行或成功返回 `T`，失败 `nil`）、`ext:process-running-p`
  与 `ext:basename`；`pkg.lsp` 的 `:FILES` 加入 `launcher`，`xgjmtxcx:open`/
  `xgjmtxcx:ai-launch`/`xgjmtxcx:running-p` 改为复用公共启动器，保留原函数签名、
  菜单注册与返回约定；`README.md` 同步文件表与已知限制）
- [x] ✅ P1 启动方式兜底。（2026-12-30 完成：在 `launcher.lsp` 新增
  `ext:start-exe`，先用 `getcname` 检查 `start-bg` 并在 `vl-catch-all-apply`
  中启动，不可用或报错时回退 `(startapp exe)`；两种方式均失败时在
  `ext:launch` 输出“请手工运行: <程序路径>”并返回 `nil`。保留 `ext:launch`
  签名、`cmdecho` 恢复正常值与既有返回值约定；同步更新 README 与测试说明）
- [x] ✅ P2 下载校验与日志。（2026-12-30 完成：在 `launcher.lsp` 新增
  `ext:log`（安全调用 `@:log`，接口不可用/异常时静默忽略并返回 `nil`）与
  `ext:file-valid-p`（校验文件存在且大小 > 0 字节）；`ext:launch` 在下载前、
  下载异常、文件缺失、文件为 0 字节（新下载的无效文件自动删除）以及启动成功/
  失败/已运行时写入日志，并保留既有 `princ` 提示、返回值与 `cmdecho` 恢复约定；
  同步更新 README 源文件表与已知限制）
- [x] ✅ P1 进程检测与复用。（2026-12-30 完成：在 `launcher.lsp` 新增纯匹配
  函数 `ext:process-entry-match-p`（忽略大小写与路径，按可执行文件名匹配），
  `ext:process-running-p` 通过 `vl-catch-all-apply` 调用 `sys:list-process-name`
  并校验返回为列表、异常时降级返回 `nil`；`ext:launch` 在下载/启动前先检测，
  已运行则输出“<程序名>已在运行。”并直接返回 `T`，跳过下载与重复启动。
  `xgjmtxcx:open`/`xgjmtxcx:ai-launch`/`xgjmtxcx:running-p` 继续复用该能力，
  保留既有签名、提示与返回约定）

## 已知问题

### P0

- （暂无）

### P1

- **无进程检测/重复启动保护**（已解决，见扩展点进程检测与复用）：`ext:launch`
  在下载和启动前通过 `sys:list-process-name` 按可执行文件名忽略大小写检测
  `XGJMTXCXGJ_V1.0.EXE` 是否已运行，已运行则输出提示并直接返回 `T`，不再重复
  启动；接口不存在或异常时降级为未检测到（不阻止启动）。
- **仅 Windows 可用**：外部程序为 Windows `.exe`，macOS/Linux 或非 Windows
  宿主无可用分支；代码也未做平台判断。
- **无 AI / 无交互状态入口**（已解决，见扩展点状态查询 / AI 入口）：已提供
  `xgjmtxcx:ai-status` 查询“程序是否存在/路径/是否运行”与 `xgjmtxcx:ai-launch`
  安全启动。
- **下载依赖网络与服务端版本**：EXE 不在仓库中，缺失时调用
  `@:down-file "bin/xgjmtxcxgj_v1.0.exe"`，由内核按当前 edition 拼接远端地址；
  离线、服务端不可达或文件名变更时会下载失败，当前只输出提示并返回 `nil`，
  没有重试或本地缓存状态记录。
- **`start-bg` 依赖 CAD 命令环境**（已解决，见扩展点启动方式兜底）：启动
  优先 `start-bg`，命令缺失或报错时自动回退 `(startapp exe)`，均失败则输出
  手工运行路径提示；但 `startapp` 在部分宿主上可能同步阻塞或本身也不可用，
  仍依赖 Windows 宿主环境。

### P2

- **无可执行文件完整性/版本校验**（部分解决，见扩展点下载校验与日志）：下载后
  已校验文件存在且大小 > 0 字节（0 字节文件视为无效并清理），但尚未校验哈希或
  版本号；`pkg.lsp` 版本（0.0.3）与 EXE 文件名 `v1.0` 无对应关系，也不清理旧文件。
- **无可选参数透传**：`xgjmtxcx:open` 不支持给外部程序传命令行参数或指定文件。
- **成功/失败反馈较弱**（已解决，见扩展点下载校验与日志）：下载/启动/已运行/
  失败原因通过 `ext:log` 写入 `@:log`，失败时仍保留 `princ` 中文提示。
- **路径分隔符混用**：下载参数使用 `/`（远端 URL 约定），本地路径使用 `\`；
  Windows 下 `findfile` 与 `start-bg` 可正常处理，但跨平台/兼容宿主需统一处理。
- **无自动化测试入口**：包内无 `test.lsp`，也没有可离线执行的纯逻辑函数
  （`xgjmtxcx:exe-path` 仅做字符串拼接）；当前以静态检查与手工验证为主。
- **源码注释风格**：文件头保留 dev-tools 模板注释；`pkg.lsp`
  使用 `@:def-pkg`，与部分包 `@::def-pkg` 风格不同（不影响运行）。

## 扩展点

| 优先级 | 扩展点 | 落点 | 说明 |
|---|---|---|---|
| P1 | ✅ 进程检测与复用 | `xgjmtxcx.lsp` / `launcher.lsp` | 已完成：`ext:process-entry-match-p` 按可执行文件名忽略大小写匹配，`ext:process-running-p` 用 `vl-catch-all-apply` 调用 `sys:list-process-name` 并在接口不存在/异常时降级返回 `nil`；`ext:launch` 在下载/启动前检测到进程已运行即提示并返回 `T` 跳过启动，`xgjmtxcx:running-p` 复用同一检测 |
| P1 | ✅ 状态查询 / AI 入口 | `xgjmtxcx.lsp` / `README.md` | 已完成：新增 `xgjmtxcx:ai-status`（返回 EXE 是否存在、路径、是否运行，字符串键 alist）与 `xgjmtxcx:ai-launch`（无模态框，失败 `princ` 返回 nil），并在 README 补 `## AI 调用` 表 |
| P1 | ✅ 抽取公共外部启动器 | `xgjmtxcx/launcher.lsp` / `pkg.lsp` | 已完成：在本包提供公共入口 `ext:launch`（检查→下载→进程检测→启动→失败提示→状态恢复）、`ext:process-running-p` 与 `ext:basename`，`xgjmtxcx:open`/`ai-launch`/`running-p` 统一复用；因修改范围限本包，暂未改其他包引用 |
| P1 | ✅ 启动方式兜底 | `launcher.lsp` | 已完成：`ext:start-exe` 优先 `start-bg`（`getcname` 预检 + `vl-catch-all-apply`），不可用或报错时回退 `(startapp exe)`；均失败由 `ext:launch` 提示用户手工运行程序完整路径并返回 `nil` |
| P2 | 参数化启动 | `xgjmtxcx.lsp` | 为 `xgjmtxcx:open` 增加可选参数（如打开文件/查询参数），保持无参调用行为不变 |
| P2 | ✅ 下载校验与日志 | `launcher.lsp` | 已完成：`ext:file-valid-p` 校验文件存在且大小 > 0 字节（新下载的 0 字节文件自动删除），`ext:log` 安全写入 `@:log` 记录下载、缺失、文件无效、启动成功/失败/已运行等事件；暂未引入哈希/版本清单 |
| P2 | 本地纯逻辑测试 | 新增 `test.lsp`（不加入 `:FILES`） | 抽出路径/提示文案/状态 alist 等纯逻辑，提供离线可运行的 `(xgjmtxcx:test-run)` |

## 测试说明

### 1. 静态检查（离线，必跑，0 error 为底线）

```bash
# 在 packages 目录执行
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file xgjmtxcx/launcher.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file xgjmtxcx/xgjmtxcx.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file xgjmtxcx/pkg.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

包级审计（可选）：`python3 scripts/audit_packages.py`（未改 `pkg.lsp` 清单时无需重生成 catalog）。

检查要点：
- `pkg.lsp` 的 `:NAME` 必须为 `xgjmtxcx` 且与目录名一致；`:FILES "xgjmtxcx"` 对应
  `xgjmtxcx.lsp`；源码须为 UTF-8。
- 菜单注册为字面量 `(@:add-menu "结构" "型钢截面特性" "(xgjmtxcx:open)")`，且
  `xgjmtxcx:open` 存在，保证服务端菜单扫描可识别。
- `xgjmtxcx:exe-path` 与 `xgjmtxcx:open` 局部变量表完整（`/ app old-echo res`），
  不绑定保护符号或内置函数名，无全局变量泄漏。
- 下载参数 `bin/xgjmtxcxgj_v1.0.exe` 与本地拼接的 `bin\xgjmtxcxgj_v1.0.exe`
  文件名一致。

### 2. 离线行为核对

- 确认 `(xgjmtxcx:exe-path)` 在 `@:*prefix*` 有值/无值时分别返回
  `@:*prefix* + "bin\xgjmtxcxgj_v1.0.exe"` 与相对路径（可在 CAD 内直接求值）；
  不触发下载或外部进程。
- 用静态阅读确认：`findfile` 未命中时调用 `@:down-file`，之后重新 `findfile`；
  仍找不到则走 `princ` 提示并返回 `nil`；`vl-catch-all-apply` 捕获启动错误并
  恢复 `cmdecho`。
- 由于依赖 Windows 外部 EXE、网络下载和 CAD `start-bg` 命令，离线/无网环境
  不实际调用 `(xgjmtxcx:open)`，避免触发下载或启动外部进程。

### 3. CAD 真机 / 临时图纸实测（Windows + 网络可达）

1. 新建临时图纸（禁止使用用户当前图纸），执行 `@I xgjmtxcx` 或
   `(@:package-install "xgjmtxcx")`，确认菜单「结构 > 型钢截面特性」出现。
2. 在 CAD 命令行执行 `(xgjmtxcx:exe-path)`，预期返回 `@:*prefix*` 下的
   `bin\xgjmtxcxgj_v1.0.exe` 完整路径。
3. 确认 EXE 不存在时执行 `(xgjmtxcx:open)`：预期 `@:down-file` 下载到
   `bin\xgjmtxcxgj_v1.0.exe`，重新 `findfile` 命中后经 `start-bg` 启动型钢截面
   特性查询窗口，命令无报错且返回 `T`。
4. 再次执行 `(xgjmtxcx:open)`：公共启动器 `ext:launch` 检测到进程已运行，
   输出“型钢截面特性程序已在运行。”并返回 `T`，不重复启动外部程序。
5. 断开网络或移走 EXE 后执行：预期下载失败时输出「未找到型钢截面特性程序，且
   下载失败，请检查网络后重试。」并返回 `nil`，`cmdecho` 保持原值。
6. 确认启动后 `(getvar "cmdecho")` 与调用前一致；测试结束关闭临时图纸且不保存，
   不修改用户图纸。

### 4. 已验证 / 未验证范围

- 本次（2026-12-29）为 P2 文档与轻量源码加固：已通过 `atlisp-lint --only-errors`
  （`xgjmtxcx.lsp` 0 error）与 `git diff --check`；`xgjmtxcx:exe-path` 为纯字符串
  拼接，按源码核对路径一致。
- 未在真机 CAD 上执行下载和 `start-bg` 启动外部程序（依赖 Windows 宿主与网络）；
  第 3 节步骤待有 Windows CAD 环境时回归。
- 2026-12-29 P1 公共启动器抽取：`launcher.lsp` / `xgjmtxcx.lsp` / `pkg.lsp`
  通过 `atlisp-lint --only-errors`（0 error）与 `git diff --check`；
  `ext:launch` 的下载与 `start-bg` 启动分支已按源码核对，真机回归仍见第 3 节。
- 2026-12-30 P1 启动方式兜底：`launcher.lsp` 通过 `atlisp-lint --only-errors`
  （0 error）与 `git diff --check`；`ext:start-exe` 的 `start-bg` 预检/回退
  `startapp`/手工路径提示分支按源码核对，真机回归仍见第 3 节。
- 2026-12-30 P2 下载校验与日志：`launcher.lsp` 通过 `atlisp-lint --only-errors`
  （0 error）与 `git diff --check`；`ext:file-valid-p` / `ext:log` /
  `ext:launch` 校验与日志分支按源码核对（含新下载 0 字节文件自动删除、既有
  0 字节文件提示重新下载），真机下载回归仍见第 3 节。
- 2026-12-30 P1 进程检测与复用：`launcher.lsp` / `xgjmtxcx.lsp` 通过
  `atlisp-lint --only-errors`（0 error）与 `git diff --check`；
  `ext:process-entry-match-p` 的路径/大小写匹配与 `ext:launch` 已运行跳过
  分支按源码核对，真机回归仍见第 3 节第 4 步（已有实例时不再重复启动）。
