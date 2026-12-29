# landscape-plants PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.4。
- 包内 `.lsp`：2 个，函数 1 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：XXLH 园林植物设计插件加载器。`landscape-plants.lsp` 注册菜单
  「园林绿化 → 园林植物」，命令 `landscape-plants:xxlh` 通过
  `(@:load-vlx "landscape-plants/xxlh.vlx" c:xxlh)` 加载编译好的 VLX/VLS
  模块并调用其命令入口 `c:xxlh`；具体种植、标注、统计、查重等命令由
  闭源编译模块提供。
- 资源：`xxlh.vls`（约 51 KB 的编译插件，文件头为 `!ZLX`）；清单
  `:FILES` 已改为列出实际存在的 `xxlh.vls`，而加载路径仍沿用内核约定
  `landscape-plants/xxlh.vlx`（见「已知问题」）。
- 依赖：`base`（`@:add-menu`、`@:load-vlx`）。内核 `@::load-vlx` 在
  中望 CAD 下自动把 `.vlx` 换成 `.vls`，其它 CAD 若本地找不到
  `packages/landscape-plants/xxlh.vlx` 会尝试从服务器下载。
- 无独立测试文件，无 AI 无交互入口；另包评估结论见
  `at-landscape/EVAL-landscape-plants.md`（维持独立，不合并）。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `landscape-plants.lsp` / `pkg.lsp` / `xxlh.vls` / `README.md`
  现状在本文件补齐「已知问题」「扩展点」「测试说明」三节；同时把
  `pkg.lsp` 的 `:FILES` 资源名修正为实际存在的 `xxlh.vls`（消除
  `audit_packages.py` / `check_package_meta.py` 的 FILES 缺失报错），
  并在 `README.md` 修正源文件表、补充运行方式/限制与测试说明。
  入口函数与加载路径保持兼容，无接口变更。

## 已知问题

> 以下问题来自对包内可读文件（`landscape-plants.lsp`、`pkg.lsp`、
> `README.md`、`xxlh.vls` 文件头）与内核 `@::load-vlx` 实现的静态核对；
> 闭源编译模块内部逻辑不可读，未在真机 CAD 上逐条复现。

### P0
- （暂无）

### P1
- **核心逻辑闭源、不可审计**：真正干活的代码全部封装在 `xxlh.vls`
  二进制编译模块中，仓库无法通过 UTF-8 源码、`atlisp-lint`、命名空间、
  docstring 契约检查；功能变更只能依赖原作者重新编译，出问题也难定位
  到源码。
- **清单资源名曾与实际文件不一致**：原 `pkg.lsp` 的 `:FILES` 写
  `"xxlh.vlx"`，仓库实际只有 `xxlh.vls`，导致
  `scripts/audit_packages.py` 报 `FILES entry missing`、
  `scripts/check_package_meta.py landscape-plants` 失败。现已将清单改为
  `"xxlh.vls"`；但运行时 `landscape-plants.lsp` 仍加载
  `"landscape-plants/xxlh.vlx"`，在非中望 CAD 上若本地无 `.vlx` 会在
  点击菜单时触发内核下载（依赖网络/服务器资源），离线环境可能提示文件
  不完整。
- **仅单点入口且强依赖菜单/VLX 加载**：`landscape-plants:xxlh` 无条件
  委托 `@:load-vlx`，没有对加载失败、`c:xxlh` 未定义或文件缺失做显式
  检查/提示；返回值为 `@::load-vlx` 的调用结果，调用方无法稳定判断
  成败。
- **模块命令全部为交互式**：插件命令（如等距种树、块名/面积标注、
  统计查重、连续编号等）依赖 `entsel` / `getreal` / `grread` 等人工
  点选输入，包内没有 `ai-*` 无交互入口，agent / 批量脚本无法直接调用
  并获取结构化结果。
- **第三方署名、随版本兼容风险**：`PLAN-INDEX.md` 标注为需原作者确认
  的第三方包（`:TIER vendor`、`:OPENSOURCE 0`）；VLX/VLS 的可用性受
  CAD 版本和宿主兼容性影响，没有最低版本声明与兼容性验证记录。
- **无版本校验与更新机制**：包版本 `0.0.4` 与 `xxlh.vls` 内部版本无
  关联检查，无哈希/大小校验；替换二进制资源后无法从清单判断资源是否
  同步更新。

### P2
- **无自动化测试与自测脚本**：包内没有 `test.lsp`，无法自动验证菜单
  注册、加载入口或插件命令是否可用；当前只能静态 lint + CAD 手工验证。
- **README 原先与清单/资源不一致**：源文件表原写 `xxlh.vlx`，未列出
  `pkg.lsp`，未说明 `.vls` 与 `.vlx` 的加载关系及中望映射；已在本次
  补充修正，后续改动需保持同步。
- **菜单与环境依赖**：仅有一个菜单项且菜单名为中文硬编码，未接入 `_`
  国际化；若服务端面板菜单扫描或 `@M` 重建失败，用户只能手敲
  `(landscape-plants:xxlh)`。
- **二进制资源缺少说明文档**：插件提供的具体命令名、参数、图层约定
  （如 `DM-地被标注`、`DM-文字标注` 等）主要靠外部文章/用户口口相传，
  包内 README 未列出命令速查表。
- **无编码/换行约定注释**：`pkg.lsp` 等源文件未附带 UTF-8 编码声明，
  编辑器存在误转码风险（当前文件经检查为 UTF-8）。

## 扩展点

- **P1 加载入口健壮化**：在 `landscape-plants:xxlh` 中加载前用
  `findfile` 检查模块（兼容 `.vlx` / `.vls`），加载后用
  `(if (null c:xxlh) ...)` 判断命令是否注册成功，失败时 `princ` 明确
  原因并返回 `nil`，成功返回 `T`/命令结果；保持无参数调用兼容。
- **P1 资源发布一致性**：确认发布源同时提供 `.vlx` 与 `.vls`，或在
  清单/加载路径上统一命名并更新内核兼容逻辑；建议为 `xxlh.vls` 记录
  版本号或 SHA256，避免静默替换。
- **P1 开放可审计源码或提供替代实现**：若原作者允许，可把核心功能
  开源为 `.lsp` 并拆分到 `landscape-plants` 或 `at-landscape`；在授权
  与源码开放前继续维持独立 vendor 包（见
  `at-landscape/EVAL-landscape-plants.md`）。
- **P2 AI 无交互入口**：按 AGENTS.md「AI 调用约定」新增
  `landscape-plants:ai-status`（返回模块是否找到、是否已加载、`c:xxlh`
  是否可用的列表，不触发交互/下载）与按需封装的 `landscape-plants:ai-*`
  命令入口（形参传点/块/图层，不弹框，失败返回 `nil` 并 `princ`），
  同步补充 README「AI 调用」表并更新能力注册中心。
- **P2 命令速查与本地化**：把 XXLH 插件常用命令（如 `XXLH-INSTREE`、
  `XXLH-YXZS`、`XXLH-CZBZ`、`XXLH-TKBZ1`、`XXLH-DBTJ1`、`XXLH-CHKBLOK`
  等）整理进 README 命令表，说明图层/单位约定；菜单文案可接入 `_`
  翻译并保留字面量以便服务端菜单扫描。
- **P2 静态/离线自测**：新增轻量检查脚本或 `test.lsp`（不执行真实
  VLX），覆盖 `pkg.lsp` 清单与磁盘文件一致性、菜单注册字面量、
  `landscape-plants:xxlh` 函数定义存在；真机加载仍按「测试说明」在
  临时图纸中人工/受控验证。
- **P3 兼容性矩阵**：在 AutoCAD / 中望 / 浩辰 / BricsCAD 上记录
  VLX/VLS 加载结果与最低版本，更新 README 支持范围。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file landscape-plants/landscape-plants.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file landscape-plants/pkg.lsp --only-errors

# 清单/元数据/审计/生成物一致性
python3 scripts/check_package_meta.py landscape-plants
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only

# 空白/换行检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：
- `pkg.lsp` 的 `:NAME` 为 `landscape-plants` 且与目录名一致；`:FILES`
  中的 `landscape-plants` 对应 `landscape-plants.lsp`，`xxlh.vls`
  在磁盘实际存在。
- 源文件为 UTF-8；`landscape-plants.lsp` 保留菜单注册
  `(@:add-menu "园林绿化" "园林植物" "(landscape-plants:xxlh)")` 与函数
  `landscape-plants:xxlh`。
- 本次未新增 AI 入口，能力注册中心条目保持 `ai_entries: 0`。

### 离线文件核对（无需启动 CAD）
- 用 `file landscape-plants/xxlh.vls` 与
  `head -c 16 landscape-plants/xxlh.vls | cat -v` 确认资源为约 51 KB
  的编译模块（文件头 `!ZLX`），不是文本 Lisp。
- 静态阅读 `landscape-plants.lsp`：仅 3 行，菜单回调与
  `@:load-vlx` 调用；该函数由 `base`/内核提供。
- 检查内核 `@::load-vlx` 行为：中望（`is-zwcad`）下把 `.vlx` 结尾替换为
  `.vls`；本地无文件时尝试 `@::down-pkg-file` 下载。

### CAD 手工 / 真机验证（涉及加载与插件命令时必做）
1. 通过 MCP `new_document` 新建临时文档（禁止使用或保存用户当前图纸），
   执行 `@I landscape-plants` 或 `(@:package-install "landscape-plants")`
   安装并加载包。
2. 确认菜单「园林绿化 → 园林植物」出现（未出现可执行 `@M` 重建）。
3. 执行 `(landscape-plants:xxlh)` 或点击菜单项，预期：
   - 中望 CAD：内核自动加载 `packages/landscape-plants/xxlh.vls`；
   - AutoCAD 等：若已有 `xxlh.vlx` 则直接加载，否则内核尝试下载后加载；
   - 加载成功后 `c:xxlh` 已定义，并进入 XXLH 插件命令界面/提示。
4. 可选验证插件命令：命令行执行 `XXLH-INSTREE`（等距植树，按提示输入
   间距、选树块、两点）、`XXLH-DBTJ1`（统计地被标注面积）等，确认
   `c:xxlh` 定义的命令集合可用；具体交互由闭源模块决定，自动化测试
   不要直接调用交互命令以免卡住。
5. 测试结束通过 MCP `close_dwg` 关闭临时文档且不保存；不要修改或保存
   用户当前图纸。

> 2026-12-29 本次为文档与清单修正，已执行上述离线静态检查；
> 未在真机 CAD 上触发 VLX/VLS 加载与插件命令交互。
