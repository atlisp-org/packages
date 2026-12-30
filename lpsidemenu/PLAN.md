# lpsidemenu PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.13。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `lpsidemenu.lsp` 实现），函数 4 个
  （`lpsidemenu:load`、`lpsidemenu:about`、`lpsidemenu:setup`、
  `lpsidemenu:make-menu`），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：海角天涯的 .NET 侧边栏加载器与配置工具。`lpsidemenu:load` 按宿主
  CAD 选择 `lpsidemenu2013.dll`（AutoCAD）、`lpZWsidemenu2013.dll`
  （中望）或 `lpGSsidemenu2013.dll`（浩辰），再通过 `(command "netload"
  ...)` 加载；`lpsidemenu:setup` 设置全局 `@::tmp-search-str` 后调用内核
  `@::edit-config-dialog` 打开配置对话框；`lpsidemenu:make-menu` 把当前
  `@::*menu*` 写成包目录下 `@lisp.ini`，并重写 `Setting.ini` 的默认配置，
  同时把包目录内其它 `.ini` 文件名依次写成 `Title1..TitleN`（最多 20 组）。
- 配置：`lpsidemenu.lsp` 通过 `@:define-config` 定义 8 项配置
  （`lpsidemenu:width`、`lpsidemenu:isaddlp`、`lpsidemenu:menugroup-color`、
  `lpsidemenu:menuitem-color`、`lpsidemenu:menuitem-bgcolor`、
  `lpsidemenu:menuitem-hovercolor`、`lpsidemenu:menuitem-hoverbgcolor`、
  `lpsidemenu:title`）。
- 菜单：`(@:add-menu "LP侧边栏" "设置侧栏" "(lpsidemenu:setup)")`、
  `(@:add-menu "LP侧边栏" "加载侧栏" "(lpsidemenu:load)")`、
  `(@:add-menu "LP侧边栏" "生成菜单" "(lpsidemenu:make-menu)")`。
- 依赖：`base`（`@:define-config`、`@:add-menu`、`@::package-path`、
  `@::edit-config-dialog`、`is-gstarcad`、`is-zwcad` 等）。
- 资源：清单 `:FILES` 列出主程序、`Setting.ini` 与 3 个闭源 .NET DLL
  （PE32 / Intel i386 .NET assembly，约 258~264 KB）。仓库 `.gitignore`
  忽略 `*.dll`，因此干净 clone / 工作树中没有这 3 个 DLL，只有本机完整
  安装副本或发布包中才有；`Setting.ini` 为历史 GBK/ANSI 编码（不是 UTF-8），
  其余 `.lsp` / `README.md` / `PLAN.md` 为 UTF-8。
- 无独立测试文件、无 AI 无交互入口；`readme.org` 为宣传文案。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `lpsidemenu.lsp`、`pkg.lsp`、`Setting.ini`（GBK 解码核对）、
  `README.md` 与 `.gitignore` / 校验脚本现状，在本文件补齐「已知问题」
  「扩展点」「测试说明」三节，并在 `README.md` 补充使用流程、生成文件、
  已知限制与验证说明；本次仅补充文档，未改动 `.lsp` 运行逻辑，保持
  `lpsidemenu:load` / `lpsidemenu:setup` / `lpsidemenu:make-menu` /
  `lpsidemenu:about`、8 项配置与 3 个菜单项兼容。

## 已知问题

> 以下问题来自对包内可读源码（`lpsidemenu.lsp`、`pkg.lsp`、
> `Setting.ini`、`README.md`）与仓库 `.gitignore` / 校验脚本的静态核对，
> 未在真机 CAD 上逐项复现；DLL 内部行为闭源不可审计。标注为“需实测”
> 的项请在修改前按「测试说明」在临时图纸确认。

### P0
- （暂无）

### P1
- **DLL 资源被 `.gitignore` 忽略，干净检出无法通过清单校验**：`pkg.lsp`
  的 `:FILES` 列出 `lpsidemenu2013.dll`、`lpZWsidemenu2013.dll`、
  `lpGSsidemenu2013.dll`，但仓库根 `.gitignore` 含 `*.dll`，本工作树/新
  clone 中不存在这 3 个文件，`python3 scripts/check_package_meta.py
  lpsidemenu` 会报 3 条 `:FILES entry missing on disk`；本机完整副本
  `/home/vitalgg/atlisp/packages/lpsidemenu` 中才存在。安装后运行依赖这些
  二进制，若发布/安装流程遗漏 DLL，`lpsidemenu:load` 会因 `findfile`
  失败静默不加载。
- **`lpsidemenu:make-menu` 覆盖用户配置且忽略已定义配置项**：函数直接以
  `"w"` 重写 `Setting.ini`，写死 `Isaddlp=0`、`Width=120`、`Title1=@lisp`
  等默认值（配置值拼接的代码全部被注释掉），用户手工修改的
  `Setting.ini`（当前仓库副本即含 `Title=LP幕墙工具箱`、`Isaddlp=0`）
  会被整文件覆盖丢失；配置列表中还重复写了一行 `Isautoload=1`。
  `@:define-config` 定义的 8 项配置除 `Title` 外并未真正写入 `Setting.ini`，
  `README.md` 配置表与生成结果不一致。
- **配置/菜单文件编码不一致风险**：`Setting.ini` 为 GBK/ANSI，且
  `lpsidemenu:make-menu` 以 AutoLISP `open "w"` 写入中文字符串，依赖当前
  CAD 系统代码页；在西文代码页或 UTF-8 环境下可能写出乱码，导致 .NET
  侧边栏解析菜单标题/注释异常。`@lisp.ini` 同样写入中文菜单组/菜单项名，
  未做编码声明或转义。
- **全局变量泄漏与缺少失败处理**：`lpsidemenu:load` 直接给全局 `netdll`
  赋值；`lpsidemenu:make-menu` 使用并遗留全局 `i`、`fp`、`cfg`、`cfg%`、
  `menus`、`menu`、`menuitem`。`make-menu` 未判断 `(open ...)` 是否返回
  `nil`，写入中途出错还会遗留未关闭文件句柄；`load` 在 `findfile` 找不到
  DLL 时静默返回，`(command "netload" ...)` 也不检查是否加载成功、无返回值。
- **`.NET` 加载依赖宿主与安全设置**：`netload` 仅 Windows AutoCAD/
  中望/浩辰可用，并受 `SECURELOAD`/受信任路径限制；重复执行加载可能提示
  程序集已加载或需要重启，DLL 与 CAD 版本兼容性（AutoCAD 2013-2026、
  中望、浩辰各版本）未在包内声明与验证。闭源 DLL 无法通过 `.lsp`
  静态检查、命名空间审计和代码评审，升级/排错依赖原作者。
- **`lpsidemenu:setup` / `about` 行为不完整**：`setup` 把
  `@::tmp-search-str` 设为全局 `"lpsidemenu"` 后调用泛用配置对话框，
  结束后未恢复该全局变量，返回值取决于内核对话框结果且无 docstring；
  `about` 仅 `(@::prompt '("" ))` 输出空行，且未注册到菜单，属于占位实现。
  4 个函数均缺少 docstring，返回值未定义（多数实际返回 `nil` 或
  `command` 结果），外部脚本无法稳定判断成败。

### P2
- **无 AI 无交互入口**：`load` 虽无参数但通过 `command "netload"` 修改
  宿主状态，`setup` 会弹出阻塞式对话框，`make-menu` 直接写包目录文件且
  无参数控制输出位置；包内没有 `lpsidemenu:ai-*` 入口，agent / 批处理
  无法在不弹窗、不破坏现有配置的前提下查询 DLL/配置状态或生成菜单。
- **无自动化测试 / 纯逻辑未拆分**：包内无 `test.lsp` 或独立测试脚本，
  菜单生成逻辑与 `open` / `@::*menu*` / `@::package-path` 强耦合，无法
  离线对生成内容做回归；当前只能静态 lint + CAD 手工验证。
- **自定义菜单扩展说明不足**：`make-menu` 会扫描包目录中除 `Setting.ini`
  和 `@lisp.ini` 外的 `.ini` 文件写入 `Title1..TitleN`（最多 20 组，
  与内建 `Title1=@lisp` 存在计数/覆盖细节），但 README 未说明附加菜单
  文件的命名与格式约定，用户只能读源码推测。
- **文档与目录卫生**：`README.md` 原未列出 `pkg.lsp`、未说明
  `Setting.ini` 编码与 `make-menu` 的覆盖行为、无使用流程/已知限制/
  测试说明；`readme.org` 仅为营销文案且与 README 信息不一致。
- **菜单扫描与错误提示**：`make-menu` 直接遍历 `@::*menu*`，若菜单尚未
  初始化或某组为空可能生成空段；`lpsidemenu:about` 未注册菜单；各入口
  出错时无 `princ` 提示，用户无法从命令行判断失败原因。

## 扩展点

- **P1 二进制资源发布一致性**：明确 3 个 DLL 的发布渠道（私有发布包 /
  安装包 / Git LFS 等），在 `README.md` 与发布清单中记录名称、版本、
  宿主对应关系及校验哈希；或调整仓库 `.gitignore` / 清单策略，让
  `check_package_meta.py` 在干净检出时能区分“可选二进制未随源码检出”
  与真正的清单错误。保持 `pkg.lsp` 中 `:FILES` 对外安装契约不变。
- **P1 `make-menu` 健壮化**：改为函数局部变量并检查 `open` 结果，失败
  `princ` 原因并返回 `nil`；先写临时文件再原子替换，替换前备份旧
  `Setting.ini`；读取并合并已有 `Setting.ini` 的 `Title`/`TitleN`/用户
  自定义项，不再无条件覆盖；去掉重复 `Isautoload` 行；把
  `@:define-config` 的 8 项配置真正映射到 ini 键（缺失时用默认值）；
  统一文件编码策略（按 .NET 侧边栏实际读取编码写入，或提供可配置编码）。
  成功时返回生成文件路径列表，便于调用方与测试断言。
- **P1 `load` 健壮化**：加载前检查宿主与 DLL 是否存在，缺失或
  `netload` 抛错时用 `princ` 给出明确提示并返回 `nil`，成功返回 `T`；
  用局部变量替换全局 `netdll`；重复加载时给出提示或跳过；保留无参数
  调用方式与 3 个 DLL 文件名映射兼容。可在 README 说明 `SECURELOAD`
  与受信任路径要求。
- **P2 `setup` / `about` 完善**：为 4 个函数补 docstring 与明确返回值；
  `setup` 保存并在结束时恢复 `@::tmp-search-str`（或改用局部参数方式
  调用内核对话框）；把 `about` 实现为真实版本/作者/当前 DLL 状态提示，
  必要时新增「关于」菜单项，但保留既有 3 个菜单项字面量以便服务端
  菜单扫描。
- **P2 AI 无交互入口**：按 `AGENTS.md`「AI 调用约定」新增纯查询入口
  `lpsidemenu:ai-status`（返回 DLL 是否存在/宿主匹配文件、`Setting.ini`
  是否存在及关键键值、`@lisp.ini` 是否已生成，不触发 `netload` 与弹窗）
  与参数化的 `lpsidemenu:ai-make-menu (out-dir)`（不写包目录、不覆盖
  用户配置，返回生成内容或路径；失败 `princ` 并返回 `nil`），同步补
  README「AI 调用」表并重新生成能力注册中心。
- **P2 纯逻辑拆分与离线自测**：抽出
  `lpsidemenu:format-menu-ini (menus)`、`lpsidemenu:format-setting-ini
  (cfg extra-titles)` 等纯函数（输入数据结构、输出行表/字符串），
  `make-menu` 只负责文件 I/O；新增 `lpsidemenu/test.lsp` 覆盖空菜单、
  多组菜单、特殊字符、8 项配置映射、`Title1..Title20` 上限、重复
  `Isautoload` 消除等用例，提供 `(lpsidemenu:test-run)` 返回 `T`/`nil`；
  按仓库测试文件约定决定是否加入 `:FILES`。
- **P2 自定义菜单文档化**：在 README 说明附加 `.ini` 菜单文件的格式
  （`[菜单组]` 下 `菜单项=命令`）、`TitleN` 与文件名的对应、最多 20 组
  的限制，以及如何用 `make-menu` 重新生成；补充 `Setting.ini` 各键含义
  （Location、Textheight、Textcolor、Textbackcolor 等）与编码注意事项。
- **P2 兼容性记录**：在 AutoCAD / 中望 / 浩辰不同版本上记录 3 个 DLL
  的加载结果与已知不兼容版本，更新 README 支持范围；如后续获得原作者
  授权，可考虑开源或替换闭源 DLL 的加载/菜单配置部分。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file lpsidemenu/lpsidemenu.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file lpsidemenu/pkg.lsp --only-errors

# 清单/元数据/审计/生成物一致性
python3 scripts/check_package_meta.py lpsidemenu   # 需完整副本中已有 3 个 DLL
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only

# 空白/换行检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：
- `pkg.lsp` 的 `:NAME` 为 `lpsidemenu` 且与目录名一致，版本 `0.0.13`；
  `:FILES` 中 `lpsidemenu` 对应 `lpsidemenu.lsp`，`Setting.ini` 存在；
  3 个 DLL 在干净工作树缺失是已知的 `.gitignore` 限制，不应误删清单条目，
  需在带 DLL 的完整副本/安装包中确认 `check_package_meta.py` 通过。
- 源文件编码：`lpsidemenu.lsp`、`pkg.lsp`、`README.md`、`PLAN.md` 应为
  UTF-8；`Setting.ini` 为历史 GBK/ANSI，可用
  `iconv -f GBK -t UTF-8 lpsidemenu/Setting.ini` 核对中文注释。
- 保留 3 个菜单注册字面量与 4 个函数定义，本次无 AI 入口，能力注册
  中心应保持 `ai_entries: 0` 且 `--check` 一致。

### CAD 手工验证（涉及加载/菜单生成时必做）
1. 通过 MCP `new_document` 新建临时文档（禁止使用或保存用户当前图纸），
   在 CAD 命令行执行 `@I lpsidemenu` 或
   `(@:package-install "lpsidemenu")` 安装；确认包目录下 3 个 DLL 与
   `Setting.ini` 已随包就位。
2. 执行 `@M` / 查看菜单，确认「LP侧边栏」下出现「设置侧栏」「加载侧栏」
   「生成菜单」3 项。
3. 执行 `(lpsidemenu:setup)`：应打开配置对话框且标题/搜索范围为
   `lpsidemenu`；修改一项配置并取消/确认，确认对话框关闭后 CAD 可继续
   操作，并检查 `@::tmp-search-str` 当前行为（已知未恢复）。
4. 先备份 `Setting.ini` 与可能存在的 `@lisp.ini`，执行
   `(lpsidemenu:make-menu)`：确认包目录生成 `@lisp.ini`（`[组]` +
   `项=命令` 格式）并重写 `Setting.ini`（含 `[mMenu]`、`Title=`、
   `Title1=@lisp` 等）；若包目录放有额外测试 `.ini`（如 `mine.ini`），
   确认出现 `Title2=mine`；检查中文是否可读（编码风险见已知问题）。
   测试后恢复原 `Setting.ini`、删除临时 `@lisp.ini` 与额外 `.ini`。
5. 执行 `(lpsidemenu:load)`：按当前 CAD 宿主（AutoCAD / 中望 / 浩辰）
   应加载对应 DLL，成功后侧边栏面板出现；重复执行与故意临时改名 DLL
   分别记录当前行为（已知无提示/无返回值）。若弹出 `netload` 安全确认，
   仅在临时环境中允许并记录。
6. 分别验证 `Setting.ini` 的 `Location`、`Width`、`Isaddlp`、颜色与
   `TitleN` 等键修改后重新 `(lpsidemenu:load)` 的界面表现，并确认最多
   20 个 `TitleN` 的边界行为。
7. 测试结束通过 MCP `close_dwg` 关闭临时文档且不保存；不要修改或保存
   用户当前图纸。

### MCP/真机（可选）
- 可在临时文档用 `eval_lisp_with_result` 检查函数与菜单定义是否加载，
  例如查询 `(list lpsidemenu:load lpsidemenu:setup lpsidemenu:make-menu
  lpsidemenu:about)` 以及 `Setting.ini`/DLL 的 `findfile` 结果；不要直接
  在用户文档上调用会弹对话框或改写配置文件的入口。
- 当前无自动化 CAD 测试脚本；拆分纯函数并新增 `lpsidemenu/test.lsp`
  后，可在 CAD 中 `(load "lpsidemenu/test.lsp")` 后运行测试入口验证。

> 2026-12-29 本次为文档补充，未改动 `.lsp` 运行逻辑；已执行静态 lint、
> 清单/审计/注册中心/work queue/compliance/bench 校验与 `diff --check`，
> 未在真机 CAD 上触发 `netload`、配置对话框或改写 `Setting.ini`。
