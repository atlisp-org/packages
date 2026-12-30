# youyun-plot PLAN

> 分层：lab
> 本文件由 2026-12-08 架构盘点生成；2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 3.4.6，分层 `lab`，依赖 `base`，`OPENSOURCE 0`（第三方闭源署名包）。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `youyun-plot.lsp` 实现），函数 1 个（`youyun-plot:bplot`），AI 入口 0 个。
- 菜单：`(@:add-menu "出图排版" "有云批打" "(youyun-plot:bplot)")`，点击后启动有云批量打印。
- 资源：`pkg.lsp` 的 `:FILES` 只列出 `"youyun-plot"` 与 `"youyun-plot.zip"`。
  仓库 `.gitignore` 忽略 `*.zip`、`*.vlx`、`*.fas` 与 `/bin`，当前检出中不含
  `youyun-plot.zip`、`有云批量打印.vlx`、`预设模板/初始设置` 与 `archives/pdftk.zip`；
  这些二进制/模板资源来自发布安装包，源码仓库无法单独运行完整批打功能。
- 入口 `youyun-plot:bplot` 的实际流程（全部为副作用，无返回值）：
  1. 从注册表 `HKCU\...\Shell Folders` 的 `Personal` 值取“我的文档”路径，拼出
     `<Documents>\有云批量打印` 作为运行目录。
  2. 若运行目录已存在且不含 `pkg.lsp`（用 `vl-directory-files` + `member` 判断），
     用 `vl-file-rename` 将其改名为 `<运行目录>.b`。
  3. 若运行目录不存在，经 `@:cmd "start-bg"` 异步执行 `mklink /J "<运行目录>" "<包目录>"`，
     把运行目录做成指向包目录的 Windows 目录联接（junction）。
  4. 将 `secureload` 置 0，创建包目录下 `有云字体替换` 目录。
  5. 若运行目录缺 `pdftk.exe`，调用 `(@:down-and-unzip "archives/pdftk.zip" "bin")`
     下载解压；若仍缺失但 `@:*prefix*bin\pdftk.exe` 存在，则复制 `pdftk.exe` 与
     `libiconv2.dll` 到运行目录。
  6. 若相对路径 `packages/youyun-plot/youyun-plot.zip` 存在且小于
     `(@:get-filesize-from-web "youyun-plot/youyun-plot.zip")` 返回的远端大小，则
     `alert "文件不完整，请重新安装。"`；否则在缺 `批打PDF-设置.txt` 且 zip 存在时
     用 `@:unzip` 解压到相对路径 `packages\youyun-plot`，并把
     `预设模板\初始设置` 下的非 `.lsp`/`.fas` 文件按需复制到运行目录。
  7. 用 `(load "packages/youyun-plot/有云批量打印.vlx" "failure")` 加载 VLX，加载
     成功则调用 `(C:PDF1)`；最后把 `secureload` 恢复为 1，返回 `princ`。
- 依赖：`base` 内核函数（`@:add-menu`、`@:cmd`、`@:package-path`、`@:mkdir`、
  `@:path`、`@:down-and-unzip`、`@:get-filesize-from-web`、`@:unzip` 等）、Windows
  `mklink`、注册表读取、外部 `pdftk.exe` / `libiconv2.dll` 与闭源 VLX。
- 无独立 `test.lsp`、无 AI 入口、无 `C:` 命令定义（`C:PDF1` 由 VLX 提供）。

## 已知问题

> 以下来自对 `youyun-plot.lsp`、`pkg.lsp`、`README.md`、仓库 `.gitignore` 与校验脚本的
> 静态核对；闭源 VLX 与 zip 内容不可审计，也未在隔离 Windows 环境做首次运行实测。

### P1

- **闭源资源未随源码检出，清单校验失败且离线不可用**：`pkg.lsp` 的 `:FILES` 列出
  `youyun-plot.zip`，但 `.gitignore` 忽略 `*.zip`，当前工作树不存在该文件，
  `python3 scripts/check_package_meta.py youyun-plot` 报
  `:FILES entry missing on disk: youyun-plot.zip`；`有云批量打印.vlx`、`预设模板\初始设置`、
  `archives/pdftk.zip` 也不在仓库中。干净 checkout 无法完成首次初始化，只能通过发布安装包
  获取（且 `OPENSOURCE 0`，第三方授权需作者确认）。
- **首次运行直接改写用户目录与 CAD 安全设置，缺少错误处理**：
  - `bplot` 会重命名已存在且不含 `pkg.lsp` 的 `<Documents>\有云批量打印` 目录为 `.b`，
    可能误改用户自建的同名资料目录；若 `.b` 已存在或重命名失败，返回值被忽略。
  - `mklink /J` 通过 `@:cmd "start-bg"` 异步启动，不等待也不检查退出码；联接创建失败后
    后续仍继续执行，错误只能在后续 `findfile`/复制/加载阶段暴露。
  - `secureload` 被直接置 `0`，结束后无条件置 `1`；未保存原值，也没有 `*error*` 或
    `vl-catch-all-apply` 兜底，中途报错会留下 `secureload=0` 或把原本为 0 的设置改成 1。
  - 下载/解压 `pdftk.zip`、计算远端文件大小、复制模板、解压 zip、加载 VLX 均未检查
    返回值；离线、无权限、被安全软件拦截等场景会失败，且部分分支完全静默。
- **路径假设分散且依赖当前工作目录**：注册表 `Personal` 读取失败返回 nil 会使 `strcat`
  报错；目录与命令硬编码反斜杠且仅适用于 Windows。代码混用
  `(@:package-path "youyun-plot")` 与相对路径 `"packages/youyun-plot/..."`、
  `"packages\\youyun-plot"`、`"archives/pdftk.zip"`，结果依赖 CAD 当前目录与安装布局；
  `@:unzip` 目标写死为相对包目录，与 `@:package-path` 可能不一致。
- **失败反馈不完整、无稳定返回契约**：`load` VLX 失败只落入 `"failure"` 分支，不提示也不
  返回错误；`youyun-plot:bplot` 正常路径返回 `princ`（nil），调用方无法区分成功/失败。
  zip 缺失时不会触发“文件不完整”的 `alert`，直接进入加载流程并静默失败；若 zip 存在且
  远端大小查询失败或不可达，也依赖 `@:get-filesize-from-web` 的行为。`alert` 为模态弹窗，
  批处理/MCP 中调用会阻塞。
- **`file%` 泄漏为全局变量**：`bplot` 局部变量表只声明了 `mainpath`，两处 `foreach file%`
  使用的 `file%` 未列入局部变量，会污染调用方/全局命名空间。

### P2

- **无无交互/AI 入口**：只有菜单命令 `youyun-plot:bplot`，没有 `youyun-plot:ai-*`
  查询依赖状态、准备环境或非模态启动的入口；文档与自动化脚本无法在不触发目录改名、
  下载、修改 `secureload` 的前提下自检。
- **缺少自动化测试与可离线验证的纯函数**：包内无 `test.lsp`；路径拼接、依赖检查等逻辑
  全部内联在带强副作用的 `bplot` 中，无法在 Linux/离线环境回归，只能做静态 lint，完整
  流程需 Windows + CAD + 安装包资源实测。
- **备份与残留清理**：被重命名的旧目录后缀固定为 `.b`，没有时间戳/清理策略，也没有处理
  重名；运行目录下的旧模板、旧 VLX、旧 `pdftk` 不做版本核对，升级后可能沿用旧文件。
- **文档与版本信息**：`pkg.lsp` 描述写“PDF1 v3.4.9 版本”，包版本为 3.4.6，README 也写
  “PDF1 v3.4.9 版本”，两者口径未统一说明；原 README 未列出运行目录位置、已有目录
  改名、`secureload` 调整与 Windows 专属限制，本次已补充。

## 扩展点

- **P1 资源发布与清单一致**：明确 `youyun-plot.zip`、`有云批量打印.vlx`、`预设模板`
  的发布/下载渠道与校验方式（必要时在构建/发布流程生成，而不是依赖 `.gitignore` 排除后
  手工放入），并让 `check_package_meta.py` 能区分“闭源资源未检出”与真正缺失；保持
  `:NAME`、`:FILES` 与现有安装目录结构兼容。
- **P1 健壮初始化流程**：把 `bplot` 拆成“预检/准备/启动”阶段，统一用 `@:package-path`
  拼接路径；保存并恢复 `secureload` 原值，用 `vl-catch-all-apply` 或自定义 `*error*`
  保证异常时回滚；检查 `vl-file-rename`、`mklink`、复制、解压、`load` 结果并给出
  `princ`/非模态提示；旧目录改名加时间戳或先提示确认；`vl-registry-read` 失败时回退
  `getenv "userprofile"`。
- **P1 与公共启动器合并**：仓库多个包（`acmecad2021` / `alt-run` / `everything` 等 PLAN）
  计划抽取 `lib/src/ext/launch.lsp` 启动外部程序/下载解压；可在保持
  `youyun-plot:bplot` 兼容的前提下复用统一启动与错误处理，减少重复的
  `findfile → @:down-and-unzip → start-bg` 逻辑。
- **P2 无交互 API**：新增 `youyun-plot:ai-bplot-status`（返回依赖是否齐备、运行目录、
  zip/VLX/模板存在性）与 `youyun-plot:ai-bplot`（无模态弹窗、失败返回 nil/字符串键 alist
  并只 `princ`），同时保留 `youyun-plot:bplot` 作为菜单入口；补 docstring 与 README
  “AI 调用”表。
- **P2 配置化**：增加运行目录、是否自动下载 `pdftk`、是否允许重命名旧目录等配置项，
  默认延续现有行为；避免把个人 Documents 路径写死在函数内。
- **P2 可测试化**：抽出路径拼接、目录判断、模板筛选等纯函数并新增 `youyun-plot/test.lsp`
  （按仓库约定不列入 `:FILES` 打包），离线覆盖路径/分支判断；Windows 真机用最小假
  zip/VLX 做一次首次运行与失败路径冒烟。

## 测试说明

### 1. 静态检查（离线，每次改动必做）

在 `packages` 仓库根目录执行：

```bash
# 0 error 为底线
node ../atlisp-lint/bin/atlisp-lint --file youyun-plot/youyun-plot.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file youyun-plot/pkg.lsp --only-errors
# 仓库审计/生成物一致性
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/gen_catalog.py --check
# 空白/补丁检查
git -c core.whitespace=cr-at-eol diff --check
```

检查要点：`pkg.lsp` 的 `:NAME` 与目录名 `youyun-plot` 一致、UTF-8 编码；`youyun-plot.lsp`
为 UTF-8，菜单命令与函数 `youyun-plot:bplot` 均有定义且带 docstring。注意
`python3 scripts/check_package_meta.py youyun-plot` 在当前源码检出会因
`youyun-plot.zip` 缺失而失败，属于已知问题（见上节 P1），不是本次文档/常量改动引入。

### 2. 清单与入口存在性（离线核对）

1. 检查 `pkg.lsp` 的 `:FILES` 包含 `youyun-plot` 与 `youyun-plot.zip`，`:NAME` 为
   `youyun-plot`、`:REQUIRED` 为 `base`。
2. 检查 `youyun-plot.lsp` 首行菜单注册为 `(@:add-menu "出图排版" "有云批打" "(youyun-plot:bplot)")`，
   且 `youyun-plot:bplot` 已定义、无语法错误（lint 通过即可）。
3. 当前检出缺少 `youyun-plot.zip` / `有云批量打印.vlx` / `预设模板`，因此不能仅凭源码
   判断批打功能可用，需结合下面真机步骤在完整安装环境确认。

### 3. CAD 真机手动验证（仅 Windows + 完整安装包，临时/隔离环境）

> 该入口会改写 Documents 目录、下载 `pdftk`、切换 `secureload` 并可能弹出模态提示，
> **禁止在用户日常 CAD 会话/日常文档目录直接测试**。先新建临时图纸，必要时在隔离的
> Windows 测试账户/虚拟机中执行；测试前记录并备份
> `<Documents>\有云批量打印` 与 `secureload` 原值。

1. **仅验证加载**：在临时文档中 `(load ".../youyun-plot/youyun-plot.lsp")`，确认无报错，
   `(if youyun-plot:bplot T nil)` 返回 `T`，菜单「出图排版 > 有云批打」已注册。
2. **准备资源**：从发布安装包取得完整的 `youyun-plot.zip` 与 `有云批量打印.vlx`、
   `预设模板`，确认包目录下有 `youyun-plot.zip`；测试环境可联网或预置
   `@:*prefix*bin\pdftk.exe` 与 `libiconv2.dll`。
3. **首次运行**：执行 `(youyun-plot:bplot)`，预期：
   - `<Documents>\有云批量打印` 不存在时创建为指向包目录的目录联接；
   - 运行目录出现 `pdftk.exe`、`libiconv2.dll`、`批打PDF-设置.txt` 与初始模板；
   - 包目录下存在 `有云字体替换`；
   - VLX 加载成功并进入 `PDF1` 批打界面；结束后 `secureload` 已恢复（记录原值核对）。
4. **已有目录行为（可选，隔离环境）**：预先创建不含 `pkg.lsp` 的
   `<Documents>\有云批量打印`（放测试文件），再次运行，预期原目录被改名为
   `<Documents>\有云批量打印.b`，新目录成为联接；检查原测试文件仍在 `.b` 中。
5. **失败路径（使用副本/隔离环境）**：删除 `youyun-plot.zip` 后运行，记录实际提示与
   `secureload` 状态（当前实现静默加载失败，见已知问题）；断网且无本地 `pdftk` 时记录
   行为，不应影响用户日常环境。`alert` 弹窗需人工确认，自动化 MCP 调用前先评估阻塞风险。
6. **清理**：恢复 `secureload` 原值，删除/还原测试用 `<Documents>\有云批量打印*` 与包目录
   临时文件，关闭临时文档且不保存。

### 4. 验证范围说明

- 静态检查、清单/入口核对可在任意 Linux/离线环境完成；本次仅完成静态检查与文档补充。
- `youyun-plot:bplot` 依赖 Windows 注册表、`mklink`、闭源 VLX/zip 与联网下载 `pdftk`，
  本环境源码检出缺少这些资源，且该入口具有破坏性副作用，故未执行真机运行验证；需按
  第 3 节在隔离 Windows CAD 环境回归并记录 CAD 版本与实际提示。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：已在 PLAN.md 补充现状细化、
  已知问题（P1/P2，含闭源资源缺失、首次运行副作用、`secureload`/路径/静默失败与 `file%`
  全局泄漏等）、扩展点与离线/手工测试说明；为 `youyun-plot:bplot` 补充 docstring，
  README 同步补充运行流程、已知限制与验证说明；未改动既有函数签名、菜单契约与清单，
  离线静态检查与 registry/work queue/合规/基准检查通过（`check_package_meta` 因仓库
  未提交 `youyun-plot.zip` 的既有问题仍报缺文件，已在已知问题中记录）。
