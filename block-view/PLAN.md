# block-view PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.8。
- 包内 `.lsp`：4 个（`pkg.lsp`、`block-view.lsp`、`BlockView.lsp`、未登记的
  `BlockView-cn.lsp`），函数 313 个（主程序 `BlockView.lsp` 156 个，
  历史繁体副本 `BlockView-cn.lsp` 157 个；`block-view.lsp` / `pkg.lsp` 无函数）。
- 分层：vendor；PLAN 覆盖要求：最小。
- 包清单 `:FILES` 为 `"block-view" "BlockView" "BlockView.odcl"`：
  `block-view.lsp` 只注册菜单 `(@:add-menu (_"Block") "BlockView" "(C:BlockView)")`；
  `BlockView.lsp` 是实际运行的 OpenDCL 主程序；`BlockView.odcl` 是已编译的
  OpenDCL 对话框资源；`BlockView-cn.lsp` 未列入 `:FILES`，不会被安装加载。
- 入口命令：`C:BlockView`（菜单「Block > BlockView」，图块预览/插入对话框）与
  `C:DwgVIew`（图档预览/插入对话框，可由 BlockView 对话框的「浏览档案」进入，
  也可命令行直接调用）。代码注释中的 `BV` / `DV` 只是 PGP 精简命令建议，
  包内没有定义 `C:BV` / `C:DV`。
- 依赖：`opendcl`（必需，OpenDCL ARX 与 `dcl-*` 函数）；主程序还使用
  `@:*prefix*` 定位 `packages\block-view\BlockView.odcl`。
- 配置项：无；QuickPath 历史路径保存在包目录下的 `QuickPath.txt`（未随包提供）。
- AI 入口：0 个（`block-view:ai-*` 等无交互入口尚未提供）。
- 无资源图片/图标，无 `test.lsp`，无独立子模块，无自动化测试。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `block-view.lsp` / `BlockView.lsp` / `BlockView-cn.lsp` /
  `BlockView.odcl` / `pkg.lsp` / `README.md` 现状在 PLAN.md 增补
  「已知问题」「扩展点」「测试说明」三节，并在 README.md 补充入口命令、
  使用限制、已知问题摘要与离线/CAD 验证说明（本次仅补充文档，未改动运行逻辑）。

## 已知问题

> 以下问题来自当前离线代码审查，未在真机 CAD 上逐项复现；标注「待确认」的为
> 静态判断，修复前应先按「测试说明」在临时图纸中验证。

### P0
- （暂无）

### P1
- **首次打开快速路径对话框会报错（缺少 `QuickPath.txt` 且未判空）**：
  `c:BlockView/QuickPath#OnInitialize` 固定使用
  `(strcat @:*prefix* "packages\\block-view\\QuickPath.txt")` 并调用
  `BlockView:Read_Path`。但 `QuickPath.txt` 不在 `pkg.lsp :FILES` 中，仓库里也
  没有该文件，全新安装后 `(open Fullfile "r")` 返回 `nil`，随后
  `(read-line $fullfile)` / `(close $fullfile)` 会对 `nil` 文件句柄报参数错误。
  `Blockview:add_Path` 同样未检查 `(open ... "w")` 是否为 `nil`（包目录只读或
  路径不存在时会报错），且把用户数据写进包安装目录，升级/重装可能丢失。
- **历史繁体副本 `BlockView-cn.lsp` 未登记但与主程序高度重复**：
  `BlockView-cn.lsp` 定义了与 `BlockView.lsp` 同名的 156+ 个命令/事件函数，
  `scripts/audit_packages.py` 报告 156 条 latent duplicate defun 和 1 个
  unlisted `.lsp`。它当前不被 `:FILES` 加载，但若用户手工 `(load)` 或搜索其他
  LISP 文件时会覆盖主程序命令；其内部还保留了 `(vl-load-com)`、
  `BVPATH "packages/block-view/"` 与 `(Opendcl:ArxLoad)`（与 `BVPATH "\\..."`
  混拼路径，且该函数定义在文件末尾已被注释），行为与主程序不一致。
- **路径与运行环境强绑定 Windows + `@:*prefix*`**：
  `BlockView.lsp` 用 `"packages\\block-view\\BlockView.odcl"` 拼接 OpenDCL
  资源路径，`QuickPath.txt` 同样写死反斜杠；`DwgForm_check_path` 只把结尾补成
  `\`，`c:BlockView/DwgForm/UpPage#OnClicked` 用字符码 `92`（`\`）逐字符回溯
  上级目录。遇到 `/` 路径、非 Windows 宿主或 `@:*prefix*` 未定义/带尾斜杠时会
  出现路径错误或无法加载对话框。`:REQUIRED` 只声明 `opendcl`，未声明 `base`
  却依赖内核变量 `@:*prefix*`。
- **全部入口均为模态交互，无法供 AI/脚本无交互调用**：
  `C:BlockView` / `C:DwgVIew` 打开 OpenDCL 模态对话框；
  `BlockView:insert` 用 `while (getpoint ...)` + `command "-insert"`/`rotate`
  + `pause`；`DwgView:Insert` 用 `getpoint` + `vl-cmdf`；QuickPath/DwgForm 的
  列表、翻页、插入都依赖对话框事件回调。没有形参化、无弹窗、可返回 ename/
  列表的 `<ns>:ai-*` 入口，MCP/agent 调用会等待用户输入直至超时，也不符合
  `packages/AGENTS.md` 的 AI 调用约定。
- **`CMDECHO` 未恢复原值，异常/取消无保护**：
  `BlockView:insert` 与 `DwgView:Insert` 硬编码 `(setvar "cmdecho" 0)`，结束时
  固定恢复为 `1` 而不是执行前的原值；若用户原本为 0，会被改成 1。若插入过程
  报错或用户按 ESC，缺少 `*error*` / `vl-catch-all-apply` / `@:with-state`
  保护（`DwgView:Insert` 在 `getpoint` 返回 `nil` 时仍把 `nil` 传给
  `vl-cmdf`，可能继续报错）。`C:BlockView` / `C:DwgVIew` 里对 `CMDECHO` 的保存
  与恢复发生在打开对话框之前，对插入阶段没有保护作用。
- **OpenDCL 未加载时的提示与检查不准确**：
  两个命令只用 `(if dcl-form-show ...)` 判断环境，未显式加载/校验 OpenDCL ARX；
  未加载时只会提示「这个版本 AutoCad 不支援 BlockView 功能」，无法区分
  「CAD 版本不支持」与「依赖 opendcl 包未加载」。原代码依赖 OpenDCL V9.0 的
  `dcl-Project-Load` / `dcl-Form-Show` 等接口，仅验证过 AutoCAD 环境。

### P2
- **全局变量污染与作用域缺失**：
  主程序大量使用未局部化的全局状态：`tbl_list`、`tbl_UnName_list`、
  `BlkName_all`、`block_list_all`、`curBlk_name`、`curBlockName_value`、
  `intshow`、`strPath`、`dwg_list`、`lstdir_len`、`old_key_inx`、
  `old_dwgkey_inx`、`QuickPath_list`、`file-date` 等，且 `Blockview_trans_list`
  的 `en_idx`、`Blockview->stbla` 的 `lay`、`DwgForm_file_size` 的 `strSize`、
  `DwgForm_file_date` 的 `a` 等未列入局部变量表。与其它包或同一次会话的多次
  调用可能互相串值；函数名 `BlockView_*` / `DwgView:*` 也未统一包前缀。
- **预览/对话框若干交互缺陷（待真机确认）**：
  - 图块缩略图双击事件调用 `(dcl-Form-Show BlockView_PreViewScale)`，而
    「预览」按钮和初始化事件使用的是 `BlockView/PreViewScale`（斜杠路径），
    命名不一致，双击放大预览可能无效。
  - `BlockView_image_clear` 等清空/重绘依赖 `eval (read (strcat ...))` 拼接
    控件名，控件名大小写或缺失时错误不易定位。
  - `c:BlockView/Form/OptionList#OnSelChanged` 开头先把 `curBlk_Name` 清空并
    禁用预览，再判断是否重复点取当前选项；点同一个选项时会丢失当前选中块并
    提示「重覆点取」。
  - 列表框 `OnSelChanged` 假定 `ItemIndexOrCount` 恒为非负整数（用于
    `(/ ItemIndexOrCount 30)` 与 `VL-POSITION`），取消选择/空选时可能对 `nil`
    做 `1+`；翻页按钮仅靠界面禁用，回调内没有页号越界保护。
  - 列表/图档标题文案是「第 N 之 M 页」（总页数与当前页顺序写反）；DwgView
    的提示写「双击图片可放大预览」，但简体版 `ViewDwg*#OnDblClicked` 实际
    直接调用插入 `c:BlockView/DwgForm/ok#OnClicked`，`BlockView/DwgPreView`
    表单在该版本中基本闲置。繁体副本双击行为则不同，易混淆。
- **`DwgForm` 目录/文件列表健壮性不足**：
  目录扫描依赖全局 `strPath`，`DwgForm_filllist` 对目录不存在/无权限时没有
  明确提示；`DwgForm_file_size` 直接 `(float (vl-file-size strFile))`，文件被
  占用/无权限返回 `nil` 时会报错；`DwgForm_items_sort` 使用 `vl-sort` 配合
  大小写折叠比较，可能去掉比较结果为相等的重名项；`DwgForm#OnInitialize`
  每次执行都调用 `dcl-ListView-AddColumns`，重复初始化（如 QuickPath 确认后
  再次调用）可能重复添加列。
- **QuickPath 路径管理粗糙**：
  `AddPathBotton` 只做 `member` 精确匹配，不校验目录是否存在、不拒绝空串、
  不做大小写/斜杠归一化；`DelPathButton` 删除时无确认框；确认/双击回调关闭
  QuickPath 后在 DwgForm 仍打开的状态下重新调用 `c:BlockView/DwgForm#OnInitialize`，
  状态耦合紧；`QuickPath.txt` 使用 `open "w"` 覆盖写且无失败反馈。
- **功能范围与性能限制**：
  图块列表固定每页 30 个、图档固定每页 16 个；每个槽位都靠 30/16 组手写事件
  函数（`BlockView1..30`、`ViewDwg1..16` 各有 OnClicked/OnDblClicked）维护，
  共 100+ 个重复 defun，增删槽位需同步改多处。没有搜索、过滤、按名称/图层/
  块属性浏览、收藏/最近使用、批量插入、缩略图缓存或分页增量加载。匿名块
  (`*U` 等) 仅在固定过滤规则下归入「匿名图块」，规则写死
  (`wcmatch ... "`*U*,...")，无法配置，特殊命名图块可能被隐藏。
  老版本分支 `Blockview->stbla-1` 使用 VLA，但主文件顶部 `(vl-load-com)` 被
  注释掉，旧版 CAD 若未由环境预先加载 COM 支持可能失败。
- **插入实现依赖命令行且缺事务/状态保护**：
  匿名块用 `entmake` 创建 INSERT + SEQEND 后再执行 `command "rotate" ... pause`；
  普通块与图档用 `-insert` / `vl-cmdf` 命令。未使用 `UNDO` 分组，插入失败或
  用户中途 ESC 时可能留下半成品；缩放比例在图块对话框里是字符串、图档对话框
  里被 `atof` 成实数，路径不统一；分解模式用 `y-sc` 控件禁用和 `"0"` 缩放参数
  的约定依赖 CAD 命令行为。
- **无自动化测试且 README 信息滞后**：
  包内没有 `test.lsp` 或纯逻辑测试入口；现有 `Blockview_trans_list`（30 个
  分组）、`Dwg_trans_list`（16 个分组）、`DwgForm_items_sort`、
  `DwgForm_file_size`、路径解析等纯逻辑没有覆盖。README 未说明 `DwgVIew`
  命令、未列出 `BlockView-cn.lsp` 的未登记状态，也缺少已知问题与验证说明。

## 扩展点

- **P1 修复 QuickPath 首次使用**：读取前先 `(if (setq $fullfile (open ... "r")) ...)`
  判空，文件不存在时返回空列表；写入前检查 `open` 结果并用
  `vl-catch-all-apply` 包住；把 `QuickPath.txt` 改存到用户可写目录
  （如 `(getenv "APPDATA")` 或 `~` 下），或随包提供空文件并列入 `:FILES`。
  建议抽取 `(block-view:quickpath-read file)` / `(block-view:quickpath-write file lst)`
  纯函数便于离线测试。
- **P1 清理冗余文件**：确认不再需要后删除 `BlockView-cn.lsp`（或移出包目录/
  归档为文档），消除 156 条 latent duplicate 与 unlisted 警告；若需保留繁体，
  改为独立的 `.lang` 翻译或按 LOCALE 选择加载，而不是复制整份命令定义。
- **P1 路径与依赖健壮化**：统一用 `vl-filename-directory` /
  `(strcat (vl-string-right-trim "\\/" @:*prefix*) "packages/block-view/BlockView.odcl")`
  或 `findfile` 定位资源，兼容 `/` 与 `\`；`DwgForm_check_path` 同时识别两种
  分隔符；在 `pkg.lsp` 明确依赖（若使用 `base` 的 `@:*prefix*` / `@:with-state`
  则登记 `:REQUIRED "base"`，或从 `findfile` 自定位）；入口处显式检测 OpenDCL
  是否可用并给出「请先安装/加载 opendcl」的提示。
- **P1 状态保护与插入安全**：用局部变量保存原 `CMDECHO` 并在 `*error*` /
  `vl-catch-all-apply` 或 `base/state.lsp` 的 `@:with-state` 中恢复；插入前
  `(command "_.UNDO" "Begin")`、结束后 `"End"`；用 `entmake`/`vla-InsertBlock`
  或 `entity:*` 公共函数替代交互式 `command`，`getpoint` 返回 `nil`/ESC 时安全
  退出；比例统一 `atof` 并校验 `> 0`。
- **P1 无交互 AI 入口**：新增命名空间 `block-view:` 下的参数化函数，例如
  `(block-view:ai-list-blocks filter)` 返回图块名列表、
  `(block-view:ai-insert-block name pt sx sy explode)` 返回 ename/插入结果、
  `(block-view:ai-scan-dwgs dir)` 返回该目录下的 dwg 路径列表；全部走形参，
  缺省值在函数内补，不弹 `dcl-*`/`getpoint`/`alert`，失败返回 `nil` 并
  `princ` 原因；在 docstring 写清参数、返回值与示例，并补充 README
  `## AI 调用` 表（入口统一使用 `block-view:` 前缀，旧 `BlockView_*` /
  `DwgView:*` 保留兼容）。
- **P2 抽取纯逻辑核心与测试**：把分页分组（当前 `Blockview_trans_list` /
  `Dwg_trans_list`）、图块过滤（`Blockview->stbla*` 的命名规则）、目录扫描与
  排序（`DwgForm_filllist` / `DwgForm_items_sort`）、文件大小与日期格式化
  （`DwgForm_file_size` / `DwgForm_file_date`）提取为无界面纯函数；新增
  `block-view/test.lsp`（参考 `at-math/test.lsp` 的 `@math:test-run` 风格，
  不列入 `:FILES` 或作为开发资源说明），提供 `(block-view:test-run)` 覆盖
  30/16 分组边界（0、30、31、16、17 项）、过滤规则、路径拼接与 QuickPath 读写。
- **P2 对话框与事件表驱动**：用循环/表驱动或运行时生成的方式收敛
  `BlockView1..30`、`ViewDwg1..16` 的重复事件函数，保留 OpenDCL 所需事件名；
  对话框初始化/清空改为遍历控件名列表，修正 `BlockView_PreViewScale` 命名不一致、
  页码文案与 OptionList 重复点取逻辑；在 `DwgForm#OnInitialize` 只添加一次列
  （或先清空列），并给列表/扫描增加空目录、无权限提示。
- **P2 浏览体验增强**：在现有 30/16 分页基础上增加搜索/过滤（按块名通配符、
  按是否匿名、按图层/属性）、收藏与最近使用（可复用 QuickPath 存储机制）、
  图档目录历史下拉与上级目录按钮完善、缩略图缓存；保持现有 `C:BlockView` /
  `C:DwgVIew` 命令和 OpenDCL 表单名兼容，不破坏原用户习惯。
- **P3 与图块库/批量操作集成**：增加多块批量插入、插入前属性/比例预览、
  按目录批量导入图块、与 `at-block` / `at-library` 的图块库搜索和收藏能力
  对接；必要时通过 `base/perf.lsp` 记录列表加载/缩略图生成耗时，为大数据量
  图纸做懒加载优化。
- **P3 跨 CAD/平台兼容**：在 AutoCAD 之外的 ZWCAD/GStarCAD/BricsCAD 上验证
  OpenDCL 兼容性（这些平台可能不支持 OpenDCL ARX），必要时提供无 OpenDCL 的
  命令行/纯 LISP 回退入口（如 `block-view:ai-*`），并按 `packages/AGENTS.md`
  的方言限制避免 `let`、`fboundp`、跨 CAD 不一致的 `wcmatch` 等写法。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行
# 单文件 lint，0 error 为底线（本次检查 4 个 .lsp 均 0 error）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-view/block-view.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-view/BlockView.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-view/BlockView-cn.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-view/pkg.lsp --only-errors
# 包元数据、清单与生成物一致性
python3 scripts/check_package_meta.py block-view
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：
- `pkg.lsp` 的 `:NAME` 必须为 `block-view`，与目录名一致；`:FILES` 中
  `"block-view"`、`"BlockView"` 分别对应同名 `.lsp`，`"BlockView.odcl"` 对应
  资源文件且三者都存在于目录。
- 源码 UTF-8；`BlockView.odcl` 是二进制 OpenDCL 资源，不要按文本编辑。
- `block-view.lsp` 菜单必须是字面量
  `(@:add-menu (_"Block") "BlockView")`（服务端静态菜单扫描可识别），不要改成
  运行时拼接。
- 当前 `audit_packages.py` 对 block-view 的已知警告（修复前属预期）：
  `156 latent duplicate defun(s)`（来自未登记的 `BlockView-cn.lsp`）与
  `1 unlisted .lsp (excluded from install): BlockView-cn`；不应新增其他警告/错误。
- 核对 `BlockView-cn.lsp` 是否仍在 `:FILES` 之外；若删除/归档该文件，上述
  156 条重复与 unlisted 警告应同时消失。

### 离线行为核对（无需启动 CAD）
- 人工核对 `BlockView.lsp` 入口与 README：`c:BlockView` / `c:DwgVIew` 确实
  存在，且未误把 `BV` / `DV` 写成内置命令（它们需用户在 PGP 中自定义）。
- 核对所有 `dcl-Project-Load` 路径都指向 `BlockView.odcl`，且 `pkg.lsp :FILES`
  中的资源名与磁盘文件名大小写一致（Windows 不敏感、跨平台需一致）。
- 检查 `BlockView.lsp` 中的 `QuickPath.txt` 与包内文件列表：当前确实未随包
  提供，用于确认「首次打开 QuickPath 报错」这一已知问题的前提。
- 纯逻辑函数（`Blockview_trans_list`、`Dwg_trans_list`）可脱离 OpenDCL 做
  静态/真机 CAD 求值测试；`DwgForm_items_sort`、`DwgForm_file_size` 需人工
  提供测试字符串/文件时再验证。

### CAD 真机 / 临时图纸实测
1. 新建临时文档（禁止使用用户当前图纸），安装/加载包：
   `@I block-view` 或 `(@:package-install "block-view")`，确认 `opendcl` 已
   加载；确保 `packages/block-view/BlockView.odcl` 可被
   `@:*prefix*` 定位到。
2. 在临时图纸准备测试图块：若干普通命名块、至少一个动态/匿名块
   （名称以 `*U` 等开头）、超过 30 个块用于分页；另外准备一个含多个 `.dwg`
   的临时目录（超过 16 个 dwg 用于 DwgView 翻页）。
3. 分别执行 `C:BlockView` 与 `C:DwgVIew`，预期：
   - BlockView 对话框列出「实名图块」与「匿名图块」，列表选择高亮、上下页
     切换、缩放输入/等比例、分解勾选后禁用 Y 比例、预览按钮/双击放大；
   - 选择块后点插入，命令行提示插入点，普通块按 X/Y 比例插入，分解模式以
     `*块名` 插入并炸开，匿名块生成 INSERT 后可旋转，ESC 取消不报错；
   - DwgView 列出当前图纸目录的文件夹与 `.dwg`（含大小/日期），切换目录、
     翻页、点击缩略图高亮、双击插入或预览；`浏览档案`/PickPath 打开 QuickPath；
   - 插入前后核对 `CMDECHO` 是否恢复为原值、是否可用 `U` 一次撤销。
4. 边界用例（对应已知问题，修复后应通过）：
   - 首次点击 QuickPath（全新安装、无 `QuickPath.txt`）：当前预期报文件句柄
     错误；修复后应显示空列表并可添加/删除路径并持久化。
   - 无 OpenDCL 环境执行 `C:BlockView`：当前提示「版本不支持」；修复后应明确
     提示依赖 `opendcl` 未加载。
   - 目录为空/不存在/无权限/含被其他程序占用的 DWG：当前可能无提示或报
     `vl-file-size` 错误；修复后应安全提示并保持对话框可用。
   - 取消选择列表项、重复点击同一「实名/匿名」选项、翻页到首/尾页、双击图块
     缩略图预览：核对是否出现报错或状态丢失。
   - 插入点按 ESC、插入过程中触发错误：核对 `CMDECHO` 保持原值、无残留
     半成品 INSERT/UNDO 记录。
5. MCP 自动验证片段（需先 `new_document` 新建临时文档，测试后 `close_dwg`
   不保存；不要调用会弹模态对话框/等待 `getpoint` 的命令，否则会挂起）：
   ```lisp
   ; 只检查加载与纯逻辑，不打开对话框
   (list (if c:BlockView T nil)
         (if c:DwgVIew T nil)
         (if BlockView:insert T nil)
         (if BlockView->stbla T nil))
   ; 分页分组纯逻辑（需先 load 主程序；不触发界面）
   (list (length (Blockview_trans_list (mapcar 'itoa (list 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31))))
         (length (car (Blockview_trans_list (mapcar 'itoa (list 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31))))))
   ; 预期为 (2 30)
   (list (length (Dwg_trans_list '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m" "n" "o" "p" "q")))
         (length (car (Dwg_trans_list '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m" "n" "o" "p" "q")))))
   ; 预期为 (2 16)
   ```
   OpenDCL 对话框与插入命令需要人工在桌面 CAD 中交互验证，不建议由 MCP
   自动执行模态命令；若后续按扩展点提供 `block-view:ai-*` 无交互入口，再在
   临时文档中用 MCP `eval_lisp_with_result` 覆盖列表/插入/扫描等用例。
6. 测试结束关闭临时文档且不保存，删除临时目录中的测试 DWG；不要修改或保存
   用户图纸。

> 2026-12-29 本次仅补充文档（PLAN.md / README.md），未改动 `.lsp` 运行逻辑；
> 已执行离线静态检查与生成物一致性 `--check`，未在真机 CAD 上执行交互式预览/
> 插入测试。
