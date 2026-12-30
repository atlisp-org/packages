# doslib PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.7。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `doslib.lsp` 主程序），函数 1 个
  （`doslib:load`），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：DosLib ARX 加载器。`doslib.lsp` 根据 `(getvar "acadver")` 前两位
  与 `(getenv "PROCESSOR_ARCHITECTURE")` 是否为 `AMD64` 拼出
  `DOSLib{版本}{x64|}.arx`，用 `@:get-filesize-from-web` 比较服务器与本地
  `packages/doslib/` 副本大小，按需 `@:down-pkg-file` 下载到
  `packages/doslib/`，再 `vl-file-copy` 到 `@:*prefix*` 并用 `arxload` 加载；
  若 `findfile` 已能找到且本地副本不小于远端则直接 `arxload`。
- 加载即执行：`doslib.lsp` 末尾直接调用 `(doslib:load)`，安装/加载包时就会
  触发版本检测与可能的网络下载，无菜单、无配置项、无资源文件入库。
- 依赖：`base`（`@:*prefix*`、`@:uri`、`@:get-filesize-from-web`、
  `@:down-pkg-file`）以及目标 CAD 可用的 DosLib ARX。
- `readme.org` 为 DosLib 全部函数的清单（约 300 个 `DOS_*` 名称），仅供
  查阅，不参与加载；包内无 `test.lsp`，无独立子模块。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `doslib.lsp` / `pkg.lsp` / `README.md` / `readme.org` 现状在
  PLAN.md 增补「已知问题」「扩展点」「测试说明」三节，并同步在 README.md
  补充已知限制与验证说明（本次仅补充文档，未改动 `.lsp` 运行逻辑，
  保持 `doslib:load` 接口与加载时自动执行的行为兼容）。

## 已知问题

> 以下问题来自对 `doslib.lsp` 的逐行静态核对，未在真机 CAD 上逐项复现；
> 修复下载/加载逻辑前应先按「测试说明」在临时图纸或离线模拟中验证。

### P0
- （暂无）

### P1
- **远端大小获取失败/本地副本缺失时类型错误**：
  `@:get-filesize-from-web` 在断网或资源不存在时可能返回 `nil`，
  此时 `while (< (vl-file-size ...) filesize)` 变成与 `nil` 比较；
  第 18 行对尚未下载的 `packages/doslib/<arx>` 调用 `vl-file-size`
  也会返回 `nil` 再参与 `<` 比较。AutoLISP 会直接报参数类型错误，
  没有可读提示。
- **等待下载的 `while` 无超时、无取消**：下载开始后以 `(sleep 5)` 死循环
  轮询文件大小，直到等于 `filesize` 才退出；若下载失败、远端大小是压缩
  后长度或磁盘写入失败，CAD 会话会一直卡住，用户只能强杀。
- **`*error*` 处理副作用与信息失真**：函数内用 `(defun *error* ...)`
  重新定义全局 `*error*`，成功后也不恢复；提示固定为
  “程序加载失败，文件 X 缺失”，吞掉真实错误信息（网络失败、参数类型
  错误等也会显示成“缺失”）。
- **未声明局部变量泄漏**：局部变量表写了未使用的 `darx`，而
  `doslib-arx` 未列入局部变量表，加载后会遗留全局变量 `doslib-arx`。
- **加载即触发网络下载，无幂等/已加载短路**：文件末尾 `(doslib:load)`
  在每次加载包时执行；即使 ARX 已加载，仍会请求远端大小并可能进入
  下载/比较流程。`(arx)` 匹配为区分大小写的字符串 `member`，部分 CAD
  返回全路径或不同大小写时可能重复 `arxload`。
- **`vl-file-copy` / `arxload` 返回值未校验**：复制失败时后续仍可能
  基于 `doslib-arx`（可能为 `nil` 或旧路径）调用 `arxload`；跳过下载
  分支直接 `(arxload arxname)`，既未判断是否已加载，也没有
  `vl-catch-all-apply` 兜底。
- **平台与版本映射过于简单**：只识别 Windows 的
  `PROCESSOR_ARCHITECTURE=AMD64`，ARM64 或 32 位宿主环境变量差异会拼错
  架构；`acadver` 前两位在 ZWCAD/GStarCAD/BricsCAD 或非标准版本字符串上
  不一定对应存在的 `DOSLib{ver}{arch}.arx`，失败前无平台校验与提示。
- **`@:*prefix*` 未判空**：所有本地路径直接 `(strcat @:*prefix* ...)`，
  宿主未初始化该全局变量时会在 `strcat` 处报错。
- **无 AI/无交互入口**：唯一函数 `doslib:load` 无参数、加载即带网络副作用，
  没有返回 ARX 路径/成功状态的轻量查询入口，agent 无法在不触发下载的
  情况下判断当前期望 ARX 名称与已加载状态。

### P2
- **资源清单未声明**：`pkg.lsp` 的 `:FILES` 只有 `"doslib"`，ARX 由运行时
  下载到 `packages/doslib/` 并复制到 `@:*prefix*`，不做哈希/版本校验，仅
  比较字节大小；源站文件更新但大小相同会漏更新，无本地缓存清理。
- **提示文案瑕疵**：`"Download DOSLib support file need long time. Please waitting. "`
  英文拼写有误（waiting/wait）、无换行，且无中文提示与进度反馈。
- **命名空间与错误处理不统一**：只有 `doslib:load`，未提供
  `doslib:arx-name` 等纯函数拆分，导致离线无法单测版本/架构命名逻辑；
  `*error*` 未采用 `@:with-state` 或保存/恢复原处理函数。
- **文档与函数清单**：`readme.org` 仅罗列约 300 个 `DOS_*` 名称，无说明/
  分类；README 未提及仅 Windows、需联网、失败表现等限制。
- **无自动化测试**：包内无 `test.lsp`/纯逻辑自测；`atlisp-lint` 只能检查
  语法与静态规则，无法覆盖下载/复制/加载流程。

## 扩展点

- **P1 拆分纯函数与健壮加载**：新增
  `doslib:arx-name (ver arch)`（或从 `acadver`/环境变量推导的
  `doslib:expected-arx`）返回字符串，便于离线测试；`doslib:load` 改为
  调用纯函数，并在 `@:*prefix*`、`filesize`、`vl-file-size` 为 `nil` 时
  提前 `princ` 提示后返回 `nil`，避免类型错误。
- **P1 下载超时与状态保护**：用带计数上限的轮询替代无条件 `while`
  （例如最长 60~120 秒），超时后提示并返回 `nil`；用
  `vl-catch-all-apply` 包裹 `arxload`/`vl-file-copy`；将 `*error*` 换为
  保存原值并在结束时恢复，或改用 `@:with-state`。
- **P1 幂等加载**：加载前检查 `(member ... (arx))`（按大小写不敏感或
  路径 basename 匹配）以及已加载标记变量，已加载则直接返回；文件末尾
  自动调用保留兼容，但可加开关变量控制是否自动下载。
- **P1 平台适配**：按宿主区分 AutoCAD/ZWCAD/GStarCAD/BricsCAD 与
  Windows/其他平台，补充 `PROCESSOR_ARCHITECTURE=ARM64`、32 位
  `PROCESSOR_ARCHITEW6432` 处理；对不支持的宿主/无对应 ARX 给出明确
  `princ` 提示而非尝试下载。
- **P2 非交互 AI 入口**：按 `packages/AGENTS.md` 约定新增
  `doslib:ai-status`（返回期望 ARX 名、`findfile` 路径、是否在 `(arx)` 中
  的列表，不下载、不弹框）与 `doslib:ai-load (timeout)`（参数化超时/
  无交互加载，成功返回 ARX 路径，失败返回 `nil` 并 `princ` 原因），
  补充 docstring 与 README `## AI 调用` 表。
- **P2 下载校验与反馈**：提示改用 `princ` 输出中文+换行；可选校验
  SHA256/文件版本或 `DOS_VERSION`，下载前创建包目录，复制成功后核对
  两端大小，失败时报出具体阶段（远端大小/下载/复制/加载）。
- **P2 错误信息保留**：`*error*` 输出 `msg` 并结合当前阶段，不要把所有
  错误都描述为“文件缺失”；恢复原 `*error*` 处理函数。
- **P3 测试与文档完善**：抽取 `test.lsp` 覆盖 `arx-name` 命名表
  （16/17/18/…/24 与 x86/x64）、不支持架构/空 `acadver` 分支；在
  README 增加平台/网络前提、下载位置、失败排查与 `readme.org` 使用说明；
  可选将 `readme.org` 的 `DOS_*` 清单整理为分类表或生成资源文件。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file doslib/doslib.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file doslib/pkg.lsp --only-errors
# 包元数据 / 审计 / 生成物一致性
python3 scripts/check_package_meta.py doslib
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 为 `doslib` 且与目录名一致；`:FILES
"doslib"` 对应 `doslib.lsp`；源码 UTF-8；本次未改动 `.lsp`，上述检查应
保持既有通过状态。

### 离线行为核对（无需启动 CAD）
- 静态阅读 `doslib.lsp` 确认命名规则：
  - 版本取 `(substr (getvar "acadver") 1 2)`，架构为
    `PROCESSOR_ARCHITECTURE=AMD64` 时加 `x64`，否则为空；
  - 目标文件名形如 `DOSLib24x64.arx`（64 位 R2021+）、`DOSLib16.arx`
    （32 位旧版）；
  - 依赖函数 `@:get-filesize-from-web` / `@:down-pkg-file` / `@:uri` /
    `@:*prefix*` 均来自 `base`，文件末尾保留 `(doslib:load)` 自动调用。
- 离线不实际执行 `(doslib:load)`（会触发网络下载与 `arxload`）；如需在
  本机验证语法可用 `atlisp-lint --sbcl`（若环境提供 SBCL）。

### CAD 真机 / 临时图纸实测（Windows + 网络可达）
1. 先通过 MCP `new_document` 新建临时文档（禁止使用或保存用户当前图纸），
   记录加载前状态：
   ```lisp
   (list (getvar "acadver")
         (getenv "PROCESSOR_ARCHITECTURE")
         (member "DOSLib24x64.arx" (arx)))
   ```
2. 执行 `@I doslib` 或 `(@:package-install "doslib")`，预期：
   - 能根据版本/架构拼出对应 `DOSLib{ver}{x64|}.arx`；
   - 云端文件缺失或本地副本较小时下载到 `packages/doslib/`，复制到
     `@:*prefix*` 后成功 `arxload`，命令行无类型错误；
   - 若已加载，重复加载不报错（修复幂等后应短路返回）。
3. 加载后核对：
   ```lisp
   (list (if doslib:load T nil)
         (arx)
         (findfile "DOSLib24x64.arx")
         (vl-file-size (strcat @:*prefix* "packages/doslib/DOSLib24x64.arx")))
   ```
   预期 `doslib:load` 已定义、`(arx)` 含目标 ARX、`findfile` 返回路径、
   包目录副本存在；可再调用一个 DosLib 函数（如 `(DOS_VERSION)`）确认
   ARX 可执行。注意 `doslib-arx` 当前是未声明局部变量，会泄漏到全局。
4. 已知问题回归用例（修复后应通过）：
   - 断网时调用：当前会因 `filesize` 为 `nil` 报类型错误；修复后应
     给出明确失败提示并返回 `nil`，不进入无限等待；
   - 删除 `packages/doslib/<arx>` 但保留搜索路径中的 ARX 再加载：验证
     不再对 `nil` 做 `<` 比较；
   - 下载过程人为限制/中断：验证超时退出而非 CAD 卡死；
   - 非 AMD64（ARM64）与非 AutoCAD 宿主（如 ZWCAD/GStarCAD/BricsCAD）：
     记录拼出的 ARX 名与能否加载，修复后应给出清晰的不支持提示。
5. 测试结束调用 MCP `close_dwg` 关闭临时文档且不保存；不要修改或保存
   用户图纸。

> 2026-12-29 本次仅补充文档，已执行离线静态检查；未在真机 CAD 上触发
> ARX 下载与 `arxload`。
