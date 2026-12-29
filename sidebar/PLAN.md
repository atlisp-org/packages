# sidebar PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.15。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `sidebar.lsp` 实现），函数 2 个
  （`sidebar:make-menu`、`sidebar:load`），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：CAD 屏幕菜单（侧边栏）配置生成与 `.NET` 组件加载器。
  - `sidebar:make-menu`：依据当前 `@:*menu*`、`(evaltrans @:*devmenu*)`、
    `(evaltrans @:menu-man)` 生成屏幕菜单 XML；LISPSYS > 0 时直接写
    `Cmd_atlisp.xml`（UTF-8 模式），否则写 `Cmd_atlisp-ansi.xml` 再用
    `bin\iconv.exe -f gb2312 -t utf-8` 转码覆盖 `Cmd_atlisp.xml`，最后
    发 `@:speak` 提示并执行 `@:cmd "SCREENMENUSETTING"` 打开屏幕菜单设置。
  - `sidebar:load`：以 `findfile` 检查包目录下的 `Config.xml` 与
    `Cmd_atlisp.xml`，缺失时经 `pkgman` 的 `@:down-pkg-file` 从
    `(@:uri)` 的 `stable` 通道下载；随后 `cmdecho=0` + `(command "netload"
    ...CAD_ScreenMenu.dll)` 加载侧边栏组件并恢复 `cmdecho=1`。
  - 顶层加载副作用：`sidebar.lsp` 末尾在加载时自动检查并下载
    `bin/unzip.exe`、`bin\iconv.exe`（`sleep 1`），最后无条件调用
    `(sidebar:load)`，即安装/加载本包时会立即下载并 `netload`。
- 资源：`pkg.lsp` 的 `:FILES` 只列出 `"sidebar"` 与
  `"CAD_ScreenMenu.dll"`。仓库 `.gitignore` 忽略 `*.dll`，干净检出/当前
  工作树中不含 `CAD_ScreenMenu.dll`（闭源 Windows .NET 组件，需从发布包
  或完整安装副本获取）；`Config.xml`、`Cmd_atlisp.xml`、`Cmd_demo.xml`
  随源码提交但未列入 `:FILES`。`Config.xml` 中引用的 `atlisp_icons`、
  `demo_icons` 图标目录未随包提交。三个 XML 为带 BOM 的 UTF-8。
- 依赖：`base`（`@:package-path`、`@:cmd`、`@:speak`、`@:down-file`、
  `@:down-and-unzip`、`@:down-pkg-file`、`@:load-module`、`@:uri` 等）
  及内核维护的 `@:*menu*` / `@:*devmenu*` / `@:menu-man`、`evaltrans`、
  `string:subst-all`；外部依赖 `CAD_ScreenMenu.dll`、`unzip.exe`、
  `iconv.exe`（ANSI 环境）。
- 无独立测试文件、无 AI 无交互入口；`readme.org` 为使用说明短文。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `sidebar.lsp`、`pkg.lsp`、`Config.xml`、`Cmd_atlisp.xml`、
  `Cmd_demo.xml`、`README.md`、`.gitignore` 与仓库校验脚本现状，在本文件
  补齐「已知问题」「扩展点」「测试说明」三节，并在 `README.md` 补充使用
  流程、配置/资源说明、已知限制与验证说明；本次仅补充文档，未改动
  `.lsp` 运行逻辑，保持 `sidebar:make-menu` / `sidebar:load` 两个函数与
  `pkg.lsp` 清单契约兼容。

## 已知问题

> 以下问题来自对包内可读源码（`sidebar.lsp`、`pkg.lsp`、`Config.xml`、
> `Cmd_atlisp.xml`、`Cmd_demo.xml`、`README.md`）与仓库 `.gitignore` /
> 校验脚本的静态核对，未在真机 CAD 上逐项复现；DLL 内部行为闭源不可审计。
> 标注为“需实测”的项请在修改前按「测试说明」在临时图纸确认。

### P0
- （暂无）

### P1
- **DLL 资源被 `.gitignore` 忽略，干净检出无法通过清单校验**：`pkg.lsp`
  的 `:FILES` 列出 `CAD_ScreenMenu.dll`，但仓库根 `.gitignore` 含 `*.dll`，
  本工作树与干净 clone 中都不存在该文件，`python3 scripts/check_package_meta.py
  sidebar` 报 `:FILES entry missing on disk: CAD_ScreenMenu.dll`；只有完整
  本机副本或发布包中才有。缺少 DLL 时顶层 `(sidebar:load)` 仍会执行
  `(command "netload" ...)`，`netload` 失败且无任何提示，侧边栏无法显示。
- **XML 资源配置不完整**：`Config.xml`、`Cmd_atlisp.xml`、`Cmd_demo.xml`
  由 git 跟踪但不在 `pkg.lsp` 的 `:FILES` 中，`@:package-install` 安装后
  是否随包落盘取决于发布流水线；`sidebar:load` 只兜底下载 `Config.xml`
  与 `Cmd_atlisp.xml`（依赖网络与 `(@:uri)`），不会下载 `Cmd_demo.xml`，
  而 `Config.xml` 仍启用 `XmlFileName="Cmd_demo.xml"` 的 `Demo` 面板；
  `atlisp_icons` / `demo_icons` 图标目录也未随包提供，图标可能缺失。
  离线安装时若缺上述文件，`sidebar:load` 的下载分支会失败。
- **加载即联网下载并强制 `netload`，无错误隔离**：`sidebar.lsp` 顶层
  无条件检查 `bin/unzip.exe`、`bin\iconv.exe` 并在缺失时调用
  `@:down-file` / `@:down-and-unzip`（中间 `(sleep 1)` 阻塞加载），末尾
  直接调用 `(sidebar:load)`。`sidebar:load` 还会按需下载 XML 并执行
  `netload`。整个流程无 `vl-catch-all-apply` / `*error*`，任一网络、
  解压、路径或 `netload` 失败都会中断或只在命令行留原始错误；`cmdecho`
  在 `setvar "cmdecho" 0` 之后异常时不会恢复为 1。
- **ANSI 环境转码存在编码与异步竞态风险**：LISPSYS 为 `0` 或取不到时，
  `make-menu` 用 AutoLISP `(open ... "w")` 按当前系统 ANSI 代码页写
  `Cmd_atlisp-ansi.xml`（文件头仍声明 `encoding="utf-8"`），随后固定按
  `gb2312 -> utf-8` 用 `(command "shell-bg" ...)` 后台调用 `iconv.exe`
  重定向到 `Cmd_atlisp.xml`，紧接着执行 `SCREENMENUSETTING`。在非
  GB2312 代码页（如 BIG5、西文代码页）中文会乱码或 `iconv` 失败；
  `shell-bg` 若异步返回，DLL 读取 `Cmd_atlisp.xml` 时可能仍是旧内容或
  半成品；未检查 `iconv` 退出码/输出文件，残留 `Cmd_atlisp-ansi.xml`。
  需在 AutoCAD UTF-8/ANSI 与中望/浩辰环境实测。
- **`make-menu` 的 XML 转义不完整且全局变量泄漏**：`expr2str` 只把命令
  属性中的 `"` 替换为 `&quot;`，未转义 `&`、`<`、`>`；菜单项显示文本
  与 `<Group Title="...">` 完全未转义，菜单名或命令中含 `&`/`<`/`>` 时
  生成的 XML 不是良构文档，侧边栏无法解析。`make-menu` 内部定义了
  全局 `expr2str` 并覆盖全局 `*error*`（未保存/恢复原处理器），
  `i`、`group`、`menu` 未列入局部变量表而泄漏为全局符号；`(open ...)`
  结果未判空，写文件失败无提示；两个函数均无 docstring 与明确返回值
  （`make-menu` 返回 `@:cmd` 结果，`load` 返回 `nil`），外部无法判断成败。
- **`.NET` 加载受宿主/安全设置/版本限制**：`netload` 依赖 Windows
  AutoCAD 或兼容 CAD 的 .NET 支持，并受 `SECURELOAD`/受信任路径与
  程序集版本影响；DLL 与 AutoCAD/中望/浩辰各版本兼容性包内未声明、
  未验证。重复加载同一 DLL、缺失 DLL、DLL 与宿主不匹配均无友好提示。
  闭源 DLL 无法通过 `.lsp` 静态检查与代码评审，排错依赖原作者。
- **缺少本地化文档与完整配置说明**：`Config.xml` 含标题、停靠位置、
  自动折叠、宽高、颜色、字体、多个 `PaletteSet` 等配置项，但 `README.md`
  未说明修改方式与生效条件；`readme.org` 只提示更新菜单要手动执行
  `SCREENMENUSETTING`，与 `make-menu` 末尾自动弹设置框的实际行为描述
  不一致；`README.md` 源文件表未列出 `pkg.lsp` 与三个 XML。

### P2
- **无 AI 无交互入口**：`sidebar:make-menu` 直接写包目录文件并弹出
  `SCREENMENUSETTING` 模态对话框，`sidebar:load` 会联网下载并执行
  `netload` 修改宿主状态；包内没有 `sidebar:ai-*` 入口，agent / 批处理
  无法在不弹窗、不触发下载/`netload` 的前提下查询资源状态或生成/校验
  菜单 XML。
- **无自动化测试 / 生成逻辑与 I/O 强耦合**：包内无 `test.lsp`，XML
  生成直接读写 `open` / `@:*menu*` / `@:package-path`，转义与 ANSI 转码
  分支无法离线回归，当前只能静态 lint + CAD 手工验证。
- **菜单模型支持有限**：`make-menu` 只遍历一层菜单组，把每个条目的
  `(car menu)` 当作显示文本、`(cadr menu)` 当作命令；没有处理嵌套子组
  （DLL 说明中支持 `<Group>` 嵌套）、`ImageFile`/`TextColor`/`Shortcut`
  等可选属性，也未对空菜单组、未初始化的 `@:*menu*` / `@:*devmenu*` /
  `@:menu-man` 做保护；分隔线判断只认 `(= "--" (car menu))`，与部分
  菜单注册形态是否一致需实测。
- **输出位置与并发安全**：`make-menu` 始终覆盖 `(@:package-path "sidebar")`
  下的 `Cmd_atlisp.xml`，不备份、不支持自定义输出目录；安装目录只读或
  多用户共享安装时会失败；覆盖后与仓库提交的默认 3 项菜单样例不一致
  （重装/升级可能还原）。`Cmd_atlisp.xml` 默认样例中的
  `togglescreenmenu` 等命令依赖 DLL 注册，DLL 未加载时点击无效。
- **路径分隔符混用**：源码同时使用 `"bin/unzip.exe"`、`"bin\\iconv.exe"`、
  `"Cmd_atlisp.xml"` 与 `(@:package-path "sidebar")` 拼接，跨宿主/非
  Windows 或自定义包目录末尾分隔符场景下需实测；`findfile` 对相对路径
  `bin/...` 的查找依赖 CAD 当前目录。

## 扩展点

- **P1 二进制与资源清单一致性**：明确 `CAD_ScreenMenu.dll`、`unzip.exe`、
  `iconv.exe` 的获取/发布渠道并在 `README.md` 记录版本与校验哈希；评估
  将 `Config.xml`、`Cmd_atlisp.xml`、`Cmd_demo.xml`（及图标目录）加入
  `pkg.lsp` 的 `:FILES`，让安装不依赖在线下载 `stable` 通道，同时保留
  `sidebar:load` 对旧安装的下载兜底；或调整 `.gitignore` / 清单策略使
  `check_package_meta.py` 能区分“可选二进制未随源码检出”与真正缺文件。
  保持 `pkg.lsp` 的 `:NAME`、版本与 `:FILES` 条目对既有安装的兼容。
- **P1 `sidebar:load` 健壮化**：加载前检查宿主能力与 DLL 存在性，缺失或
  `netload` 失败时 `princ` 明确原因并返回 `nil`，成功返回 `T`；用
  `*error*` / `vl-catch-all-apply` 保证 `cmdecho` 恢复；重复加载给出
  提示或跳过；把顶层自动下载与自动 `sidebar:load` 拆成显式函数（保留
  加载时自动初始化的兼容开关/默认行为，避免离线加载阻塞与失败）。
  可在 README 说明 `SECURELOAD`、受信任路径与各宿主版本要求。
- **P1 `sidebar:make-menu` 拆分纯函数并补齐转义**：抽出纯逻辑函数
  `sidebar:xml-escape (str)`（转义 `& < > " '`）与
  `sidebar:menu->xml (groups)`（返回 XML 行列表/字符串），I/O 只负责
  写文件；对 Group Title、Item 文本、Command 属性统一转义；补齐局部
  变量与 `open` 判空，失败 `princ` 并返回 `nil`，成功返回生成的 XML
  路径；不再覆盖全局 `*error*` / 定义全局 `expr2str`；可先写临时文件
  再原子替换并备份旧 `Cmd_atlisp.xml`。
- **P1 ANSI 转码流程可靠化**：改用同步调用并检查 `iconv` 结果/退出码，
  失败时保留原文件并提示；按实际 ANSI 代码页选择源编码（至少探测
  GB2312 之外场景并给出明确错误）；转换完成后再执行
  `SCREENMENUSETTING`；清理中间 `Cmd_atlisp-ansi.xml`；文件头
  `encoding` 声明与实际写出编码保持一致；非 Windows/无 `iconv` 时跳过
  转码并提示。
- **P2 AI 无交互入口**：按 `AGENTS.md`「AI 调用约定」新增
  `sidebar:ai-status`（返回包目录、DLL/`unzip.exe`/`iconv.exe`/
  `Config.xml`/`Cmd_atlisp.xml`/`Cmd_demo.xml` 是否存在、当前 LISPSYS
  与将走的编码分支，不触发下载/`netload`/弹窗）与
  `sidebar:ai-export-menu (out-dir)`（不写包目录、不弹对话框，返回
  生成的 XML 内容或输出路径，失败 `princ` 并返回 `nil`），同步补
  `README.md`「AI 调用」表并重新生成能力注册中心。
- **P2 菜单特性扩展**：支持嵌套菜单组与 `ImageFile` / `TextColor` /
  `Shortcut` 等可选属性、分隔线多形态判断、空组跳过与未初始化菜单保护；
  可选支持按 `Config.xml` 中 `PaletteSet`/`XmlFileName` 生成多套菜单。
- **P2 文档与本地化**：在 README 补充 `Config.xml` 各配置项说明、
  `Cmd_atlisp.xml` 格式与手动更新流程、已知兼容/编码限制；需要时把
  菜单提示文字接入 `(_ "…")` + `.lang` 本地化机制。
- **P2 离线自测与兼容矩阵**：拆分纯函数后新增 `sidebar/test.lsp`
  （是否加入 `:FILES` 按仓库测试文件约定决定），覆盖转义、空菜单、多组
  菜单、分隔线、嵌套组、非字符串命令等用例，提供
  `(sidebar:test-run)` 返回 `T`/`nil`；并在 AutoCAD（UTF-8/ANSI）、
  中望、浩辰上记录 DLL 加载结果与不兼容版本。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file sidebar/sidebar.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file sidebar/pkg.lsp --only-errors

# 清单/元数据/审计/注册中心/work queue/合规/基准校验
python3 scripts/check_package_meta.py sidebar   # 需完整副本中已有 CAD_ScreenMenu.dll
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only

# 空白/换行检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：
- `pkg.lsp` 的 `:NAME` 为 `sidebar` 且与目录名一致，版本 `0.0.15`；
  `:FILES` 中 `sidebar` 对应 `sidebar.lsp`，`CAD_ScreenMenu.dll` 在干净
  工作树缺失是已知的 `.gitignore` 限制，不应误删清单条目，需在带 DLL 的
  完整副本/安装包中确认 `check_package_meta.py` 通过。
- 源文件编码：`sidebar.lsp`、`pkg.lsp`、`README.md`、`PLAN.md` 应为
  UTF-8；`Config.xml`、`Cmd_atlisp.xml`、`Cmd_demo.xml` 为带 BOM 的
  UTF-8。可用 `file sidebar/*` 核对。
- 保留 `sidebar:make-menu` / `sidebar:load` 两个函数定义；本包无 AI
  入口，能力注册中心中 `sidebar` 条目应为版本 `0.0.15`、`ai_entries: 0`。
- 若 `gen_capability_registry.py --check` 报 STALE，先核对差异是否来自
  工作树中其它包（本包文档改动不会改变 registry 的 `sidebar` 条目）。

### CAD 手工验证（涉及加载/菜单生成时必做）
1. 通过 MCP `new_document` 新建临时文档（禁止使用或保存用户当前图纸），
   在 CAD 命令行执行 `@I sidebar` 或 `(@:package-install "sidebar")`。
   注意 `sidebar.lsp` 加载时会自动下载 `unzip.exe` / `iconv.exe`（缺失
   时）并调用 `sidebar:load`；离线测试需先把 `bin/unzip.exe`、
   `bin\iconv.exe` 与包目录下 `CAD_ScreenMenu.dll`、`Config.xml`、
   `Cmd_atlisp.xml`、`Cmd_demo.xml` 放好，或记录下载失败时的行为。
2. 备份包目录下 `Cmd_atlisp.xml`（必要时含 `Config.xml`），执行
   `(sidebar:make-menu)`：应弹出屏幕菜单设置（`SCREENMENUSETTING`）
   并生成/更新 `Cmd_atlisp.xml`；用 `python3 -c
   "import xml.etree.ElementTree as ET;
   ET.parse(r'<包路径>/Cmd_atlisp.xml')"` 检查 XML 良构，确认分组、
   菜单项文本与命令和当前 `@lisp` 菜单一致；临时加入含 `&`、`<`、
   `"` 的菜单名/命令复测转义（当前已知未完整转义）。
3. 分别验证两种编码分支：`(getvar "lispsys")` > 0 时直接写
   `Cmd_atlisp.xml`；为 `0` 或无该变量（中望/浩辰）时写
   `Cmd_atlisp-ansi.xml` 并经 `iconv.exe` 转成 `Cmd_atlisp.xml`，检查
   中文是否正常、是否残留 `Cmd_atlisp-ansi.xml`、以及
   `SCREENMENUSETTING` 对话框打开时菜单是否为最新内容（竞态需实测）。
4. 执行 `(sidebar:load)`：先确认 `Config.xml` / `Cmd_atlisp.xml` /
   `CAD_ScreenMenu.dll` 就位且宿主允许 `netload`（必要时仅在临时环境
   放行安全提示），确认侧边栏面板出现且 `cmdecho` 恢复为 1；再测试
   重复加载、临时改名 DLL、断网/缺 XML 等失败场景，记录提示与返回
   值（当前已知无友好提示）。
5. 在侧边栏中验证默认菜单「屏幕菜单设置」「更新菜单」「显示/隐藏切换」，
   以及 `Config.xml` 的 `Title`、`DockSides`、`AutoRollUp`、`Width` /
   `Height`、颜色与 `PaletteSet` 配置修改后重新加载的效果；确认
   `Demo` 面板图标/菜单是否存在（当前已知资源缺失）。
6. 测试结束恢复备份的 `Cmd_atlisp.xml` / `Config.xml`，删除临时文件，
   通过 MCP `close_dwg` 关闭临时文档且不保存；不要修改或保存用户当前
   图纸。

### MCP/真机（可选）
- 可在临时文档用 `eval_lisp_with_result` 检查函数与路径，例如查询
  `(list sidebar:make-menu sidebar:load)` 与 `(@:package-path "sidebar")`
  下各资源文件的 `findfile` 结果；不要直接在用户文档上调用会弹对话框
  或改写包目录文件的入口。
- 当前无自动化 CAD 测试脚本；拆分纯函数并新增 `sidebar/test.lsp` 后，
  可在 CAD 中 `(load "sidebar/test.lsp")` 后运行测试入口验证。

> 2026-12-29 本次为文档补充，未改动 `.lsp` 运行逻辑；已执行静态 lint、
> 审计、work queue/合规/基准校验与 `diff --check`，未在真机 CAD 上触发
> `netload`、下载或改写 XML。
