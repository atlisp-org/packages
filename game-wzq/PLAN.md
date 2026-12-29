# game-wzq PLAN

> 分层：lab
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.7。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `game-wzq.lsp` 启动入口），函数 1 个
  （`game-wzq:start`），AI 入口 0 个。
- 分层：lab；PLAN 覆盖要求：最小。
- 形态：CAD 内五子棋小游戏启动器。`game-wzq.lsp` 加载时注册菜单
  「游戏 → 五子棋」；`game-wzq:start` 先用 `@:help` 显示提示，再
  `(@:load "game-wzq/wzq")` 加载五子棋模块，最后调用 `(C:wzq)` 进入游戏。
  实际棋盘绘制、落子、胜负判断与 AI 逻辑全部位于外部编译/加密模块
  `wzq.fas` / `wzq.zelx`，仓库中不含其源文件。
- 资源：`pkg.lsp` 的 `:FILES` 声明 `"game-wzq"`、`"wzq.fas"`、`"wzq.zelx"`；
  后两者为外部编译/加密资源，不在本仓库跟踪，由安装/分发渠道提供
  （仓库内缺失时 `validate-packages.js` / 审计脚本仅给出资源缺失警告）。
- 依赖：`base`，以及运行时由 `@:load` 解析的 `wzq` 模块（提供 `C:wzq`）。
- 无配置文件、无独立测试文件、无 AI 无交互入口。
- 既有约定：菜单命令与 README 中的入口均为 `(game-wzq:start)`，须保持兼容。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `game-wzq.lsp` / `pkg.lsp` / `README.md` 与仓库内模块缺失现状，
  在本文件补齐「已知问题」「扩展点」「测试说明」三节，并在 `README.md`
  补充已知限制、扩展方向与验证说明（本次仅补充文档，未改动 `.lsp` 运行
  逻辑，保持 `game-wzq:start` 入口和 `.fas`/`.zelx` 模块加载方式兼容）。

## 已知问题

> 以下问题来自对 `game-wzq.lsp`、`pkg.lsp`、`README.md` 及仓库资源的静态
> 核对，核心游戏逻辑位于未入库的 `wzq.fas` / `wzq.zelx`，未在真机 CAD 上
> 逐项复现；修复游戏本体前需先取得对应源文件。

### P0
- （暂无）

### P1
- **核心源码不在仓库**：棋盘、落子、胜负判断、AI 与交互循环全部在
  `wzq.fas` / `wzq.zelx` 中，`game-wzq.lsp` 只有启动壳。无法直接审查或
  修改游戏逻辑、AI 水平、输入方式与退出清理；`docs/autocad-cs-gains-20261130.md`
  也记录“源码在 `wzq.fas`，需另取”。需要先取得源码或重新实现。
- **资源缺失时无友好提示**：`game-wzq:start` 直接调用
  `(@:load "game-wzq/wzq")` 后立即 `(C:wzq)`，没有先检查 `wzq.fas` /
  `wzq.zelx` 是否存在、`@:load` 是否成功、`C:wzq` 是否已定义；本地安装缺
  模块时会直接报错或进入无效调用，用户得不到可读原因。
- **启动提示仍是开发模板占位文案**：`game-wzq:start` 中的 `@:help` 内容为
  “这里的内容用于在运行这个功能开始时，对用户进行功能提示……”等脚手架
  文字；每次启动都会展示，且不包含实际玩法、按键或退出方式说明。
- **未保护 CAD 交互状态**：进入/退出游戏时可能修改光标、捕捉（OSNAP）、
  正交、栅格、视图或 UCS，但启动壳未使用 `base/state.lsp` 的
  `@:with-state` / `@:view-save` 等做保存恢复，游戏异常退出或按 Esc 中断
  时是否还原完全取决于二进制模块；文档已记录“进入/退出时设置的光标、
  捕捉、视图要还原”。
- **重复加载与无返回值**：每次 `game-wzq:start` 都重新 `@:load` 并调用
  `C:wzq`，没有“模块已加载/已在游戏中”的短路；入口无 docstring、无明确
  返回值（成功/失败调用方无法判断），也不做 `*error*` 兜底。CAD 对已
  `load` 过的同名 `.lsp` 存在缓存时（`AGENTS.md` 方言限制）更新模块可能
  仍加载旧实现。

### P2
- **无 AI / 无交互入口**：唯一入口 `game-wzq:start` 无参数且会进入游戏
  交互循环（疑似 `grread`/命令行等待/DCL），agent 通过 MCP 调用会阻塞到
  超时；包内没有 `game-wzq:ai-*` 或纯逻辑 API。
- **缺少可配置项**：`game-wzq.lsp` 顶部仍留有被注释的模板配置示例
  （`game-wzq:first`），无棋盘尺寸、先手、难度、是否显示启动提示等真实
  配置；`@:help` 是否展示也只取决于内核学习模式。
- **未拆分纯逻辑，无法自动化测试**：胜负判断、落子合法性、平局判断、
  AI 选点等均在二进制模块内，无法离线单测，也无法在 CI/SBCL 中回归。
- **文档信息有限**：README 仅列出菜单、源文件、依赖与版本，未说明
  `wzq.fas`/`wzq.zelx` 不在仓库、需要安装后由分发端提供，也未说明操作
  方式、退出方法、失败表现与验证步骤；`wzq.fas` 与 `wzq.zelx` 同时声明
  但用途/优先级/版本一致性未说明。
- **元数据与注释残留**：包描述“AI 水平很低，谁都能赢”属于产品说明而非
  缺陷记录；`game-wzq.lsp` 含自动生成脚手架注释与占位文案，`:CATEGORY`
  使用英文 `"Game"`（与部分包的中文分类不一致，但属于既有元数据，改动需
  同步生成物）。
- **无自动化测试**：包内无 `test.lsp`；`atlisp-lint` 只能覆盖启动壳的语法
  与静态规则，无法覆盖二进制模块。

## 扩展点

- **P1 取得源码并拆分纯逻辑**：拿到 `wzq` 源文件后，将棋盘状态、落子
  合法性、五子连线判断、平局判断、AI 选点抽成不依赖 CAD 的纯函数（例如
  `game-wzq:board-new` / `game-wzq:move-valid-p` / `game-wzq:winner` /
  `game-wzq:ai-move`），UI 层只负责取点/绘制/按键。纯函数后续可复用，
  也便于离线测试。
- **P1 启动壳健壮化**：`game-wzq:start` 先用 `findfile` 或
  `@:*prefix*` + 路径检查 `wzq.fas`/`wzq.zelx` 是否存在，缺失时 `princ`
  提示后返回 `nil`；`@:load` 用 `vl-catch-all-apply` 兜底并检查
  `(if (null C:wzq) ...)`（不用 `fboundp`，兼容 ZWCAD）；已加载可短路，
  成功返回 `T`/结果，失败返回 `nil`。把占位 `@:help` 换成简短玩法与退出
  说明，或接入配置开关。
- **P1 状态恢复**：若源码可控，用 `base/state.lsp` 的 `@:with-state`
  包裹游戏主循环（保存 GRIDMODE、OSNAP、ORTHO、UCS、视图与光标相关变量），
  并在 `*error*` 与正常退出两条路径都恢复；至少要在文档中给出退出后的
  手工检查项。
- **P2 无交互/AI 入口**：在纯逻辑拆分后，按 `AGENTS.md`「AI 调用约定」
  增加无交互函数，例如 `game-wzq:ai-new-board (size)` 返回棋盘状态、
  `game-wzq:ai-apply-move (board pt player)` 返回新棋盘或 nil、
  `game-wzq:ai-move (board player)` 返回 AI 落点；参数全部走形参、不弹框、
  不进入 `grread`，成功返回结果、失败 `princ` 原因并返回 `nil`，同步补
  README「AI 调用」表与能力注册中心。
- **P2 可配置项**：用 `@:define-config` 定义真实配置（如棋盘大小、难度、
  先手、是否显示启动提示），删除顶部模板注释；配置默认值需保证不配置也
  可直接开始游戏。
- **P2 游戏循环与显示增强**：参考 `docs/autocad-cs-gains-20261130.md`，
  拿到源码后可用内核 `@::runtime-timer-start` 替代忙等待/轮询（遵守
  inTick 防重入、单次唤醒、释放后不回调），或评估 Transient/Overrule
  覆盖层绘制棋盘；两者都应保持命令行/DCL 回退路径可用。
- **P2 纯逻辑自测**：参考 `at-math/test.lsp`、`at-cnc/test.lsp`，新增
  `game-wzq/test.lsp`（不加入 `:FILES` 或按约定单独分发），覆盖空棋盘、
  合法/重复落子、横/竖/两条对角线五连、未满五连不算胜、满盘平局、AI
  落点合法且确定性等；在 CAD 中用 `(load "game-wzq/test.lsp")` 后调用
  测试入口返回 `T`/`nil`。
- **P2 文档完善**：在 README 增加玩法/退出方式、模块来源与缺失排查、
  平台兼容说明；如 `wzq.fas` 与 `wzq.zelx` 有加载优先级或版本配套要求，
  在包说明中写清。

## 测试说明

### 静态检查（离线，必做）
```bash
# 在 packages 目录执行，0 error 为底线
node ../atlisp-lint/bin/atlisp-lint --file game-wzq/game-wzq.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file game-wzq/pkg.lsp --only-errors
# 单包/整仓检查与生成物一致性
./validate-all.sh game-wzq
python3 scripts/audit_packages.py
python3 scripts/check_package_meta.py game-wzq
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 为 `game-wzq` 且与目录名一致；`:FILES`
包含 `"game-wzq"`、`"wzq.fas"`、`"wzq.zelx"`；源码为 UTF-8；菜单注册
为字面量 `(@:add-menu "游戏" "五子棋" "(game-wzq:start)")`，便于服务端
面板扫描。因 `wzq.fas` / `wzq.zelx` 不入库，`validate-packages.js` 与
审计脚本可能报告 2 个二进制/外部文件缺失警告，属预期，不应视为源码错误。
本次只改文档，上述检查应保持既有通过状态。

### 离线行为核对（无需启动 CAD）
- 阅读 `game-wzq.lsp` 确认加载链：菜单注册 → `game-wzq:start` →
  `@:help` → `(@:load "game-wzq/wzq")` → `(C:wzq)` → `(princ)`。
- 确认 README 的菜单/命令表、源文件表与 `pkg.lsp` 的 `:FILES` 一致，
  且新补充的限制/扩展/测试说明与 `PLAN.md` 对应。
- 说明：仓库内无 `wzq.fas`/`wzq.zelx`，离线环境无法执行游戏逻辑；
  不要用 `(load "game-wzq/game-wzq.lsp")` 之外的假数据冒充验证。

### CAD 手工验证（涉及运行或模块更新时必做）
1. 新建临时图纸，通过分发渠道或 `@I game-wzq` / `(@:package-install
   "game-wzq")` 安装，确保 `wzq.fas` 或 `wzq.zelx` 已就位；确认菜单
   「游戏 → 五子棋」出现。
2. 运行 `(game-wzq:start)`，记录当前启动提示（当前为模板占位文案，修复
   后应为真实说明），确认能进入棋盘并落子。
3. 对局验证：黑白交替落子、已有棋子位置不可重复落子、横/竖/斜五连
   判定胜负、满盘和局；观察 AI 是否始终给出合法落点。
4. 退出与状态检查：记录游戏使用的按键/命令退出；分别测试正常退出与
   中途按 Esc/取消，退出后检查 OSNAP、ORTHO、GRID、UCS、视图与光标是否
   恢复；再次运行 `(game-wzq:start)` 应能重新开始。
5. 缺失资源场景：在临时副本/临时图纸环境中移走或重命名 `wzq.fas` 与
   `wzq.zelx`，运行 `(game-wzq:start)`，当前版本记录实际报错；修复后应
   在命令行给出缺失提示并返回而不崩溃。

### MCP/真机（可选）
- 可用 `new_document` 新建临时文档，再用 `eval_lisp_with_result` 执行
  `(progn (load "w:/atlisp/packages/game-wzq/game-wzq.lsp") (if (null C:wzq) "not-loaded" "loaded"))`
  核对模块是否已加载/可用（注意：直接调用 `(game-wzq:start)` / `C:wzq`
  会进入交互循环，可能导致 MCP 调用超时，不建议通过 MCP 启动游戏本体）。
- 若做了实际游戏测试，完成后关闭临时文档且不保存。当前无自动化 CAD
  测试脚本；引入 `game-wzq/test.lsp` 后纯逻辑部分可在 CAD 中直接加载并
  运行测试入口验证。
