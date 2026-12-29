# opendcl PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 1.0.18。
- 包内 `.lsp`：3 个，函数 1 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：OpenDCL 运行时辅助库。`opendcl.lsp` 定义 `@:load-opendcl`（加载时自动调用），
  根据 `acadver` 前两位、`PROCESSOR_ARCHITECTURE` 和 `getvar "locale"` 拼接
  `OpenDCL.{x64.|}{版本}.arx` 与语言资源 `Runtime.Res.dll` 的下载路径，经
  `@:load-module` / `@:get-filesize-from-web` / `@:down-pkg-file` 从 @lisp 服务
  下载到包目录后复制到 `@:*prefix*`，再 `arxload`。
- 依赖：`base` / 内核（`@:*prefix*`、`@:uri`、`@:load-module`、
  `@:get-filesize-from-web`、`@:down-pkg-file`）；外部依赖 OpenDCL ARX 与
  `Runtime.Res.dll`（仓库内不携带，运行时联网下载）。
- 菜单：无；AI 无交互入口：无；资源文件：无（由服务端提供）。
- 测试：`test.lsp` 为空占位且未列入 `pkg.lsp` `:FILES`，无自动测试。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `opendcl.lsp` / `pkg.lsp` / `README.md` 现状在本文件补齐「已知问题」
  「扩展点」「测试说明」三节，并在 `README.md` 增加「已知限制」与「测试与验证」
  说明；未改动既有加载接口与下载流程。

## 已知问题

### P0
- **首次下载路径对不存在的文件调用 `vl-file-size`**：
  `(if (null (findfile arxname)) ...)` 分支内同时比较
  `(vl-file-size (strcat @:*prefix* "packages/opendcl/" arxname))` 与
  `(vl-file-size (findfile arxname))`；此时 `findfile` 已确认返回 nil，且包目录
  中的 ARX 通常也不存在，`vl-file-size` 返回 nil 会让 `<` 报参数类型错误，
  下载分支可能根本进不去。应先用 `file-exists-p` / `vl-file-size` 判空再比较。

### P1
- **轮询等待无超时**：下载后 `(while (< (vl-file-size ...) filesize) (sleep 5))`
  在断网、下载失败、磁盘满或服务端文件大小不符时会无限循环，阻塞整个 CAD 会话；
  循环前还用 `(alert ...)` 模态弹窗（且文案拼写为 `waitting`），后台/MCP 调用不可用。
- **失败路径缺少反馈且可能报错**：`@:get-filesize-from-web` 返回 nil 时内层 `and`
  短路，不下载也不提示；随后末尾 `else` 分支仍尝试
  `(vl-file-copy (strcat @:*prefix* "packages/opendcl/" arxname) ...)`，源文件不存在
  时直接抛错。`@:down-pkg-file` 失败、文件大小不一致、复制失败也都没有明确原因输出。
- **架构/版本/宿主覆盖有限**：仅当 `PROCESSOR_ARCHITECTURE` 精确等于 `"AMD64"`
  时加 `x64.` 前缀，32 位得到 `OpenDCL.<版本>.arx`（无 `x86.` 段），ARM64 等也按
  32 位处理；版本仅取 `(substr (getvar "acadver") 1 2)`，未校验映射与文件是否存在。
  只面向 Windows AutoCAD，ZWCAD/GStarCAD/BricsCAD 的 ARX/版本差异未处理。
- **仅比较文件大小且刷新条件受限**：服务端下载判定只在 `(null (findfile arxname))`
  时进入，`@:*prefix*` 下已存在旧版 ARX 时即使服务端有新版也不会升级；更新判断仅比
  大小（本地更大/同大小的损坏文件不会重下），无版本清单/校验和；`arxload` 未用
  `vl-catch-all-apply` 包裹，损坏或不兼容的 ARX 会直接抛错。
- **语言资源可能缺失**：`Runtime.Res.dll` 只在首次下载成功分支或末尾 `else` 复制
  分支里复制；若 ARX 已存在且与包目录副本大小一致，就不会检查/复制语言包。语言白名单
  外回退 `ENU` 的下载与复制逻辑一致，但服务端是否提供对应语言目录未做存在性校验。
- **依赖旧内核下载 API**：使用 `@:load-module` / `@:down-pkg-file` / `@:uri`
  及 `@:*prefix*`，而同仓较新代码（base/plot.lsp、at-pm 等）已转向 `@::*`；
  内核仅暴露新命名空间时会失败。`pkg.lsp` 也未声明 `(:REQUIRED "base")`。
- **硬编码包目录**：下载缓存位置写死 `(strcat @:*prefix* "packages/opendcl/" ...)`，
  未使用 `(@:package-path "opendcl")`；前缀目录或包安装位置变化时路径不一致。
- **全局符号污染与副作用**：`odcl-arx` 未放入 `Load_OdclRuntime` 局部变量表，泄漏为
  全局；`Load_OdclRuntime` 以 `defun` 全局定义，若中途抛错则不会执行末尾
  `(setq Load_OdclRuntime nil)`；`darx` 声明后未使用。文件加载时直接执行
  `(@:load-opendcl)`，安装/加载即触发联网、弹窗和 `sleep`，不可关闭。
- **无 AI 无交互入口**：`@:load-opendcl` 无参数、无 docstring、无返回值，内部会弹
  `alert` 并阻塞轮询，不符合 AGENTS.md「AI 调用约定」，agent 无法传入参数或返回
  结构化状态。

### P2
- **无测试与校验**：`test.lsp` 为空且未列入 `:FILES`，没有纯逻辑自测；没有离线
  mock 或服务端文件清单，无法验证文件名拼接（架构/版本/语言）、大小比较与回退逻辑。
- **无完整性/离线能力**：无 SHA256/大小清单、无重试上限、无代理/镜像配置、无离线
  预置目录或随包资源；网络受限环境只能手工放置 ARX 与 `Runtime.Res.dll`。
- **加载成功判定单一**：仅以 `(null dcl_getversionex)` 判断是否已加载，未校验版本；
  `(arx)` 用裸文件名 `member` 比较，大小写/路径差异可能误判；成功加载后无版本或
  来源信息输出，也没有卸载/清理入口。
- **跨 CAD 兼容性未验证**：`acadver` 在非 AutoCAD 宿主上的取值、`(arx)` 行为、
  `PROCESSOR_ARCHITECTURE` 大小写等均未实测；README 也未说明仅支持 Windows
  AutoCAD 与联网首装。

## 扩展点

- **P1 抽取可测的纯逻辑函数**：新增 `@odcl:arx-name (ver arch)`、
  `@odcl:runtime-locale (locale)`、`@odcl:file-size-or-0 (path)`、
  `@odcl:need-download-p (local-size remote-size)` 等无副作用函数，供下载流程与
  `test.lsp` 共用；保持 `@:load-opendcl` 无参签名不变。
- **P1 下载流程健壮化**：先判文件存在与包目录路径（`(@:package-path "opendcl")`），
  用 `vl-catch-all-apply` 包裹网络/复制/`arxload`；给轮询加最大等待时间（如
  `(* 5 60)` 秒）并在超时后 `princ` 原因退出；去掉 `alert` 模态框，改用 `princ`
  非阻塞提示；失败返回 nil 不清空既有可用 ARX。
- **P1 内核 API 统一**：改用 `@::down-pkg-file` / `@::uri` / `@::load-module`
  （或按 `@pm:ai-uri` 做新旧兼容探测），并在 `pkg.lsp` 补充
  `(:REQUIRED "base")`；语言资源复制与 ARX 独立检查，避免已有 ARX 时漏装资源。
- **P1 版本/完整性校验**：增加服务端清单（文件名、大小、SHA256、支持版本/架构），
  支持本地版本落后时升级；缓存到包目录并可配置离线资源目录，命中后跳过网络。
- **P2 多宿主适配**：用独立映射表覆盖 AutoCAD/ZWCAD/GStarCAD/BricsCAD 与
  AMD64/x86/ARM64 的 ARX 命名；缺失映射时返回明确错误而非拼出非法文件名。
- **P2 AI 无交互入口**：新增 `opendcl:ai-ensure` 或扩展为可选参数
  `(@:load-opendcl force)`（同时兼容无参调用），返回状态表如
  `(("ok" . T) ("arx" . path) ("locale" . loc) ("downloaded" . T))`，不弹框、
  不无限等待；README 补「AI 调用」表与包能力注册信息。
- **P2 可测试性**：新增 `opendcl/test.lsp` 自测入口（如 `(@odcl:test-run)`），
  以 stub 的 `getvar`/`getenv`/文件大小覆盖架构、版本、语言回退、大小比较与错误
  返回值，并在 CAD 中保留手工冒烟清单（见下节）。

## 测试说明

### 静态检查（离线，每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file opendcl/opendcl.lsp --only-errors
# 若后续补充了 test.lsp，则同样检查：
# node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file opendcl/test.lsp --only-errors
./validate-all.sh opendcl
python3 scripts/check_package_meta.py opendcl
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 必须为 `opendcl` 且与目录名一致，`:FILES` 与文件
对应；源码须为 UTF-8；`opendcl.lsp` 加载时存在自动执行 `(@:load-opendcl)` 的
副作用，因此静态检查之外不要在无 CAD 环境直接求值。

### 纯逻辑自测（当前无，扩展后补充）
- 当前 `test.lsp` 为空占位且不在 `:FILES` 中，无 `(@odcl:test-run)` 入口。
- 扩展测试时应只覆盖纯函数（ARX 命名、语言回退、大小比较、路径拼接、错误状态），
  通过 stub 隔离 `getvar`/`getenv`/网络/文件系统，不依赖真实下载；文件加载时不得
  执行下载或弹窗。

### CAD 手工验证（涉及下载/加载逻辑时必做，使用临时图纸）
1. **准备**：在 Windows AutoCAD 新建临时文档（禁止操作/保存用户当前图纸），确认
   `@` 内核已加载且 `OPENDCL` 未加载（`(null dcl_getversionex)` 为 T）。
   若通过 MCP 远程调用，先在 `new_document` 新建临时文档，注意 `alert`/`sleep`
   会阻塞，建议预先在 `@:*prefix*` 放好对应 ARX 与 `Runtime.Res.dll` 测已存在路径，
   不要长时间运行失败下载路径。
2. **命名预期**：记录 `(getvar "acadver")`、`(getenv "PROCESSOR_ARCHITECTURE")`、
   `(getvar "locale")`，按当前实现核对文件名：
   AMD64 为 `OpenDCL.x64.<acadver前2位>.arx`，非 AMD64 为
   `OpenDCL.<acadver前2位>.arx`；语言在
   `CHS/DEU/ENU/ESM/FRA/RUS/ZH` 中取同名目录，否则回退 `ENU`。
3. **首次/已有文件加载**：将匹配 ARX 与 `Runtime.Res.dll` 预置到
   `@:*prefix*` 与 `packages/opendcl/` 后，执行 `(@:load-opendcl)`，确认：
   `(findfile arxname)` 返回路径、`(member arxname (arx))` 非 nil、
   `dcl_getversionex` 不再为 nil；再次调用不重复 `arxload`、不报错。
4. **幂等与保护**：重复执行 `(@:load-opendcl)` 与重新加载包不应产生 `alert`
   或覆盖失败残留；测试包目录只读/无网络时的行为（当前预期为静默跳过或抛错，
   记录实际输出，勿在有未保存图纸的会话中执行）。
5. **测试后清理**：关闭临时文档且不保存；如产生临时下载文件，记录位置并按需清理，
   不修改生产环境已有 ARX/资源文件。

### 未验证范围
- 本次仅补充文档与验证说明，未改动 `opendcl.lsp` 下载逻辑，也未在真机 CAD 测试
  OpenDCL 下载/加载；上述 P0/P1 问题需后续按扩展点修复后再做真实网络与多 CAD
  实测。
