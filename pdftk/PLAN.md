# pdftk PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成；2026-12-29 补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.2.11。
- 包内 `.lsp`：2 个（`pkg.lsp` + `pdftk.lsp`），函数 37 个，AI 入口 1 个（`pdftk:ai-batch-stamp`），菜单组 `PDF相关` 12 项。
- 分层：vendor；PLAN 覆盖要求：最小。
- 能力分两代并存：
  - 旧交互入口：`pdftk:merge` / `burst` / `encrypt` / `decrypt` / `stamp` / `background` 及其 `menu-*`，首次使用由 `pdftk:download` 下载 `bin\pdftk.exe`、`bin\iconv.exe` 与模板 PDF，命令经 `command "start-bg"` 异步启动，不等待结果。
  - 0.2.11 新增同步/可校验 API：`pdftk:stamp-to` / `rotate` / `extract` / `merge-files` / `ai-batch-stamp`，入口先做 `pdftk:pdf-file-p` / `pdftk:pdf-path-p` / `pdftk:page-spec-p` 预检，再由 `pdftk:run-wait` 轮询输出文件（超时 120/180 秒），缺省输出名由 `pdftk:out-path` / `pdftk:unique-pdf` 自动避让重名。
- 依赖 `base`、Windows 下的 `pdftk.exe`（由 pdftk free 压缩包提供）与 `iconv.exe`；`background.pdf` / `stamp.pdf` 为随包模板。

## 已知问题

### P1

- **旧入口异步且无反馈**：`pdftk:burst` / `encrypt` / `decrypt` / `background` 只发 `start-bg` 就返回 `princ`，不等输出生成、不返回输出路径，也没有失败原因；调用方只能自己到目录里找文件。`pdftk:merge` 也走异步命令并自行轮询。
- **`pdftk:merge` 轮询无超时**：两处 `(while (null (findfile ...)) (sleep 1))` 没有次数上限；遇到损坏/加密/被占用的 PDF 或 pdftk 启动失败时，CAD 会永久等待。
- **`pdftk:merge` 清理拼写错误**：局部变量声明了 `file-bk-utf8`，删除时却写成 `file-blk-utf8`，导致目录下的 `bk-utf8.txt` 残留；`bk.txt` 只在 `file-bk` 命中时删除。另外 `i`、`bk%` 等未列入局部变量表，会泄漏到全局。
- **`pdftk:menu-decrypt` 变量用错**：解密后打开目录用了未绑定的 `filename` 而不是入参 `pdf-file`，动态作用域下取到 nil 或旧值，可能打不开目录。
- **`pdftk:merge-files` 未排除“输出与输入同路径”**：显式传入与某个输入相同的 `out-file` 时，会先 `vl-file-delete` 删掉该文件再合并，造成源 PDF 丢失；`rotate` / `extract` / `stamp-to` 已有同路径比较，`merge-files` 缺失。
- **`pdftk:menu-batch-background` 局部变量缺失且行为不对称**：`pathname` / `pdfs` / `pdf%` 未声明为局部变量（声明的 `filename` 反而没用），会污染全局；只跳过 `*-background.pdf`，不跳过 `*-stamp.pdf`；`wcmatch` 使用两参形式，跨 CAD（ZWCAD / 标准 AutoCAD）参数顺序有差异风险；且底层仍走异步 `pdftk:background`。
- **密码/路径未做引号与元字符处理**：`encrypt` / `decrypt` 的 owner-pw / user-pw 直接拼进命令行，含 `"` 或 `& | > < %` 会破坏命令或注入；密码会明文出现在进程命令行中。加密菜单若未选择权限会得到 `allow ` 空串，是否等价于全部拒绝取决于 pdftk 版本。

### P2

- **`run-wait` 只判“文件存在且非空”**：`startapp` 不等待进程退出，输出很大时可能在写盘过程中就被判成功；超时固定 120 秒（`stamp-to` / `rotate` / `extract`）或 180 秒（`merge-files`），不可配置。`startapp` 不存在时回退 `command "start-bg"`，错误捕获能力更弱。
- **路径/页码校验是白名单但有限**：`pdf-file-p` / `pdf-path-p` 只拒绝路径中的双引号，不校验其余 shell 元字符；`page-spec-p` 只做词法校验，允许 `end-end`、`5-3` 等语法上合法但语义可疑的范围，也不核对总页数，实际合法性交给 pdftk 报错。页码范围与文件名中的反斜杠/空格按 Windows 路径约定处理。
- **显式输出路径会覆盖**：`stamp-to` 与显式传入 `out-file` 的 `rotate` / `extract` / `merge-files` 在运行前会删除同名旧输出，避免 pdftk 交互询问，但会覆盖旧文件；仅 `out-file` 为 nil 时才会自动加 `-1`、`-2`。
- **`pdftk:merge` 书签转码依赖 GB2312**：标题经 `iconv -f gb2312 -t utf-8` 转换，含 GB2312 之外的字符可能丢失或乱码；合并使用当前目录通配 `*.pdf`，会把目录下所有 PDF（含已有输出）卷入。
- **下载/模板路径依赖环境**：`pdftk:download` 用相对路径 `packages\pdftk\stamp.pdf` / `background.pdf` 判断是否补下载，依赖当前工作目录与网络；`tools-ok` 等待异步解压最多 20 秒。默认配置在 `D:\Design\standard\`，需要目录可写，加载时只为戳记配置建目录；水印/戳记目录不存在时复制模板失败，相关入口返回 nil 并打印原因。
- **静默跳过**：`pdftk:ai-batch-stamp` 会跳过 `*-stamp.pdf`、`*-background.pdf` 和 0 字节文件，后两类跳过项不进入返回的失败清单；需要排障时只能看目录。
- **旧版直接读写全局配置**：`menu-*` 会把最后目录写回 `pdftk:pre-folder`，脚本调用前应自行保存/恢复配置项。

## 扩展点

### P1

- **统一旧入口到同步 API**：在保持原函数签名兼容的前提下，把 `burst` / `encrypt` / `decrypt` / `background` / `merge` 改为先校验、再调用 `run-wait`，返回输出路径或 nil，并统一失败提示；`menu-*` 负责交互与打开目录。
- **超时与进程完成判定**：抽出可配置超时（例如 `pdftk:timeout` 或函数可选参数），并在可能时用 `pdftk <out> dump_data` 校验输出可读，降低大文件半成品误判。
- **统一输出路径安全校验**：集中检查 `out-file` 不同于**所有**输入文件、目录可写、无危险引号；把 `merge-files` 等入口接到同一检查上，防止覆盖输入。
- **补全批处理无交互入口**：例如增加 `pdftk:ai-batch-background`，复用 `ai-batch-stamp` 的 `((成功...) (失败 (文件 . 原因)...))` 返回契约，并同时跳过 `*-stamp.pdf` / `*-background.pdf`。
- **密码参数安全化**：校验或拒绝含引号的密码，考虑临时文件/环境变量方式传递，避免命令注入与明文暴露。

### P2

- **页码语义校验**：在 `page-spec-p` 兼容语法不变的前提下，可选增加正整数范围、起止顺序与基于页数的 `end` 校验。
- **PDF 信息查询**：封装 `pdftk <pdf> dump_data_utf8` 获取页数、标题等，供 AI 入口在旋转/提取/合并后核对结果。
- **纯逻辑自测文件**：后续可新增 `pdftk/test.lsp`（按仓库约定不被 `pkg.lsp` `:FILES` 打包），覆盖 `ends-with` / `digits-p` / `num-or-end-p` / `page-token-p` / `page-spec-p` / `spec-plus-dir` / `pdf-path-p` / `unique-pdf` / `out-path` 等无需 CAD 图形与 pdftk.exe 的函数；当前测试步骤见下节手工表达式。
- **跨平台**：目前绑定 Windows `pdftk.exe` / `startapp` / `command "start-bg"`；如需 Linux/macOS，需抽象可执行文件路径与进程启动方式。

## 测试说明

### 1. 静态检查（无需 CAD / pdftk.exe）

在 `packages` 仓库根目录执行：

```bash
node ../atlisp-lint/bin/atlisp-lint --file pdftk/pdftk.lsp --only-errors
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
git -c core.whitespace=cr-at-eol diff --check
```

### 2. 纯逻辑自测（CAD 中加载 `base` 与 `pdftk` 后逐条求值）

以下表达式不依赖 `pdftk.exe`、不读写 PDF，可直接放进命令行或 MCP `eval_lisp_with_result` 校验：

| 表达式 | 期望 |
|--------|------|
| `(pdftk:ends-with "a-stamp.pdf" "-stamp.pdf")` | `T` |
| `(pdftk:ends-with "A.PDF" ".pdf")` | `T`（大小写不敏感） |
| `(pdftk:ends-with "a.pdf" ".txt")` | `nil` |
| `(pdftk:digits-p "12")` | `T` |
| `(pdftk:digits-p "1a")` / `(pdftk:digits-p "")` | `nil` |
| `(pdftk:num-or-end-p "END")` / `(pdftk:num-or-end-p "1")` | `T` |
| `(pdftk:page-token-p "2-end")` | `T` |
| `(pdftk:page-token-p "1-2-3")` | `nil` |
| `(pdftk:page-spec-p "1-3,5,8-end")` | `T` |
| `(pdftk:page-spec-p "1; shutdown")` / `"1 2"` / `"1--2"` / `""` | `nil`（同时打印原因） |
| `(pdftk:spec-plus-dir "1-3,5" "east")` | `"1-3east 5east"` |
| `(pdftk:pdf-path-p "D:/out.pdf")` | `T` |
| `(pdftk:pdf-path-p "D:/out.txt")` / `"D:/a\"b.pdf"` | `nil` |
| `(pdftk:pdf-file-p "D:/有效PDF.pdf")` | `T`（文件存在、`.pdf` 结尾、文件头 `%PDF`） |
| `(pdftk:pdf-file-p "D:/改名.txt.pdf")` | `nil`（文件头不是 `%PDF`，不会白等 120 秒） |
| 临时目录内放占位 `a.pdf` 后 `(pdftk:out-path "…/a.pdf" "-rot90")` | `a-rot90.pdf`；若该名已存在则 `a-rot90-1.pdf` |

### 3. pdftk + CAD 真机冒烟（Windows，临时目录）

准备：确保 `bin\pdftk.exe` 已存在；首次可调用 `(pdftk:tools-ok)` 等待下载/解压并确认返回 `T`。在临时目录复制 `packages/pdftk/stamp.pdf`、`background.pdf` 与任意多页样例 PDF（另存副本，不改原文件）。操作前记录 `pdftk:stamp` / `pdftk:background` / `pdftk:pre-folder` 原值，测试后恢复；测试不需要修改当前图纸，必要时新建临时文档加载包。

1. **加戳记并等待**：`(pdftk:stamp-to "<临时目录>/sample.pdf" nil)` 返回输出路径；检查文件存在、非空且文件头为 `%PDF`。
2. **旋转**：`(pdftk:rotate "<临时目录>/sample.pdf" "1" 90 nil)` 返回 `sample-rot90.pdf`；可再用 `pdftk.exe <输出> dump_data` 确认页面旋转/页数。
3. **按页提取**：`(pdftk:extract "<临时目录>/sample.pdf" "1" nil)` 返回 `sample-pages.pdf`，文件存在且页数为 1。
4. **有序合并**：`(pdftk:merge-files (list "<临时目录>/a.pdf" "<临时目录>/b.pdf") nil)` 返回 `merge-all.pdf`；用 `dump_data` 核对 `NumberOfPages` 等于两文件页数之和。
5. **批量戳记**：临时目录放 `a.pdf`、`b.pdf`、已有 `a-stamp.pdf` 与 0 字节 `bad.pdf`，执行 `(pdftk:ai-batch-stamp "<临时目录>")`，期望返回 `((成功 2 个) (失败 nil))`，且不重新处理 `*-stamp.pdf` / `*-background.pdf`；再次运行不会重复叠加。
6. **失败路径**：不存在文件返回 `nil`；非 PDF 改名文件被 `pdf-file-p` 拦截；`(pdftk:rotate ... 45 nil)` 返回 `nil`；`(pdftk:page-spec-p "1; calc")` 返回 `nil`；显式输出路径与输入相同应返回 `nil`（`merge-files` 此项为已知问题，见上节 P1）。
7. **清理**：删除临时目录与临时输出，恢复三个配置项；若在 CAD 中新建了临时文档，关闭且不保存。

### 4. 验证范围说明

- 纯逻辑自测与静态检查可在任意装有 Node/Python 的环境完成（CAD LISP 表达式需 CAD 或 @lisp 运行时）。
- PDF 实际处理依赖 Windows + `pdftk.exe`，Linux 离线环境只能验证静态检查与纯逻辑函数；真机测试结果应记录 CAD 版本、样例页数、成功/失败条数。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29：已补全本文件「已知问题 / 扩展点 / 测试说明」章节；README 增加测试说明并同步版本号为 0.2.11。）
