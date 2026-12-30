# block-update PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.2。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `block-update.lsp` 主程序），函数 4 个
  （`block-update:update`、`block-update:setup`、`c:rb`、`c:rbb`），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：从指定目录扫描 `.dwg` 文件，按文件修改时间倒序取前 N 个，通过
  AutoCAD `-insert` 命令以 `块名=文件路径` 方式重定义同名块，再删除刚插入的
  临时块参照（仅更新块定义，不在图中保留参照）。
- 菜单：`(@:add-menu "块操作" "更新块" "(block-update:update)")`、
  `(@:add-menu "块操作" "设置更新块" "(block-update:setup)")`。
- 快捷命令：`RB`（更新块）、`RBB`（设置更新块）。
- 配置：`block-update:path`（默认 `D:\block`）、`block-update:number`（默认 5）。
- 依赖：`base`（`@:define-config` / `@:get-config` / `@:set-config` /
  `@:add-menu` / `datetime:mktime` / `system:get-folder`）。
- 无资源文件、无独立子模块、无自动化测试文件。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `block-update.lsp` / `pkg.lsp` / `README.md` 现状在 PLAN.md 增补
  「已知问题」「扩展点」「测试说明」三节，并在 README.md 增加限制、验证与
  已知问题说明（本次仅补充文档，未改动运行逻辑）。

## 已知问题

### P0
- （暂无）

### P1
- **批量更新循环条件写反（功能缺陷）**：`block-update:update` 使用
  `(while (or (< n% number) (< n% (length blks))) ...)`，而预期是“最多更新
  配置数量内且不超过文件总数”，应为 `and`。当前 `or` 导致：
  - 目录文件数大于 `block-update:number` 时，会忽略数量限制更新全部文件；
  - 目录文件数小于 `block-update:number` 时，循环继续到 `(nth n% blks)`
    返回 `nil`，`vl-filename-base` 收到 `nil` 报参数错误（已更新的前几个块
    仍会生效）。
- **目录/空目录未校验**：`vl-directory-files` 对不存在或无权限目录返回 `nil`，
  未判断即进入排序与循环；空目录时同样因上述循环条件错误而访问 `nil`。
  且每次进入都弹 `alert` 提示“图块文件不能处于打开状态”，之后才扫描目录，
  目录无效时缺少明确错误提示。
- **`attreq` 未按原值恢复且异常不保护**：更新前硬编码
  `(setvar "attreq" 0)`，结束后恢复为 `1`；若用户原值为 0 会被改成 1，且
  `command "-insert"` 中途报错（文件被占用、DWG 损坏等）或用户按 ESC 中断时，
  `attreq` 会停留在 0。未使用 `*error*` 处理、`vl-catch-all-apply` 或
  `@:with-state` 做 finally 式恢复。
- **无交互模态入口，无法被 agent 调用**：`block-update:update` 开头强制
  `alert`，`block-update:setup` 使用 `system:get-folder` 文件夹对话框、
  `getint` 和 `alert`；没有参数化的 `<ns>:ai-*` 入口，MCP/脚本调用会等待
  交互或弹窗超时（违反 `packages/AGENTS.md` AI 调用约定）。
- **设置对话框取消处理不完整**：用户在 `system:get-folder` 或 `getint` 按
  取消/ESC 时返回 `nil`，代码仍直接 `@:set-config` 把 `nil` 写入配置，
  随后 `alert` 中 `(itoa nil)` / `(strcat ... nil)` 可能报错或清空既有配置；
  也未校验数量必须为正整数。

### P2
- **路径拼接仅支持 Windows 且硬编码反斜杠**：`(strcat path "\\" file)`
  在 `block-update:path` 已带结尾 `\` 时会产生双反斜杠；路径比较/显示、
  非 Windows 宿主或 UNC 路径体验受影响。建议统一用 `vl-string-right-trim`
  或 `vl-filename-mktemp` 风格拼路径。
- **排序依赖 `base/datetime:mktime`**：按 `vl-file-systime` → `datetime:mktime`
  比较修改时间，若 `base/datetime.lsp` 未加载或文件系统时间异常，
  `vl-sort` 回调会报错；另外 `vl-file-systime` 在一次排序中对每个比较对象
  重复读取文件系统，文件多时效率较低，可预先计算一次 `(文件名 . 时间)`
  列表再排序。
- **同名块/遗留块定义副作用**：通过 `-insert` 覆盖同名块后立即
  `(entdel (entlast))` 删除临时参照；若目标块原本不存在，会留下一个没有
  参照的孤儿块定义；若插入失败，`entlast` 可能指向其他图元，存在误删风险，
  应先确认 `entlast` 是刚创建的 `INSERT` 再删除。
- **无成功/失败反馈与日志**：更新过程不打印更新了哪些块、是否成功，
  出错时只有 CAD 原生命令行报错；排查需人工查看命令行历史。
- **函数缺少注释说明，lint 有警告**：`block-update:update` /
  `block-update:setup` 无 docstring；`atlisp-lint` 报告 11 条警告
  （缺注释、`mixed_indent`、`command` 缺 `*error*`、`vl-sort` 引用 lambda、
  `c:rb`/`c:rbb` 末尾缺 `(princ)`、循环内 `strcat` 等），0 error 但建议清理。
- **无可选参数/范围选项**：无法指定只更新某几个块、按块名过滤、隐藏/图层
  或跳过只读文件；更新范围完全由目录和数量决定。
- **无自动化测试**：包内没有 `test.lsp`，也没有纯逻辑函数（排序/筛选/路径
  解析全写在命令入口里），只能做静态 lint 和 CAD 临时图纸人工验证。

## 扩展点

- **P1 修复循环与输入校验**：将循环条件改为
  `(and (< n% (@:get-config 'block-update:number)) (< n% (length blks)))`，
  并在进入循环前检查 `blks` 非空、目录存在；`block-update:setup` 取消时保留
  旧配置，数量要求 `> 0`。
- **P1 抽取纯逻辑核心**：新增无交互函数
  `(block-update:collect-dwgs dir limit)` 返回按修改时间倒序截断后的文件列表，
  把手动拼路径、取 `vl-file-systime`、排序、截断集中于此，便于离线/纯逻辑
  自测；`block-update:update` 只负责弹提示、保存/恢复 `attreq` 和执行插入。
- **P1 状态保护与错误恢复**：用 `(if (null attreq-orig) ... )` 保存原
  `attreq`，采用 `vl-catch-all-apply` 或 `*error*` 处理确保无论成功、报错或
  中断都恢复原值；可参考 `base/state.lsp` 的 `@:with-state`。
- **P1 AI 无交互入口**：新增
  `(block-update:ai-update dir limit)`：形参传目录和数量（缺省取当前配置或
  `D:\block`/5），不弹 `alert`/`getint`/文件夹对话框，成功返回已更新块名列表
  （或 alist），失败返回 `nil` 并用 `princ` 打印原因；按
  `packages/AGENTS.md` 命名约定补充 README 的 `## AI 调用` 表。
- **P2 插入安全化**：改用 `entmake`/`vla-InsertBlock` 或记录插入前
  `(entlast)` 并校验新图元类型为 `INSERT` 后再删除；可考虑 `-insert` 前用
  `(tblsearch "BLOCK" name)` 判断是否覆盖已有块，避免遗留孤儿定义或按需
  `entdel` 后 `purge`。
- **P2 结果反馈与日志**：返回/打印实际更新的块名、来源文件和跳过原因（被
  占用、读取失败），必要时接入 `base/perf.lsp` 记录耗时指标。
- **P2 路径与排序优化**：抽出 `(block-update:join-path dir name)` 统一处理
  尾部分隔符与跨平台路径；先一次性收集
  `(mapcar '(lambda (f) (cons f (datetime:mktime (vl-file-systime ...)))) blks)`
  再按时间排序。
- **P3 过滤与增量更新**：配置增加块名白名单/通配符、仅更新比当前块定义
  新的文件（需读取块定义时间戳或 Xdata）、更新前备份旧块定义（`wblock`
  导出）等。
- **P3 纯逻辑自测**：新增 `block-update/test.lsp`，参考 `at-math/test.lsp`
  的 `@math:test-run` 风格，提供 `(block-update:test-run)` 覆盖排序/截断/
  路径拼接/Esc 取消等纯逻辑；测试文件需登记或说明不随包发布。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行
# 单文件 lint，0 error 为底线（当前 0 error / 11 warning / 1 info）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-update/block-update.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-update/pkg.lsp --only-errors
# 跨文件/项目检查（可选）
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file block-update/block-update.lsp --project
# 包元数据、清单与生成物一致性
python3 scripts/check_package_meta.py
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 必须为 `block-update` 且与目录名一致；
`:FILES "block-update"` 对应 `block-update.lsp`；源码 UTF-8；
菜单 `(@:add-menu "块操作" "更新块" "(block-update:update)")` /
`"设置更新块"` 保持字面量，服务端菜单扫描可识别。

### 离线行为核对
- 人工审查 `block-update:update` 的局部变量表为 `(/ blks n%)`，无全局变量泄漏。
- 核对配置默认值 `block-update:path = "D:\\block"`、`block-update:number = 5`
  与 README 配置表一致。
- 核对 `c:rb` / `c:rbb` 分别映射到 `block-update:update` / `setup`，菜单项与
  快捷命令名称未变。
- 当前已知循环条件 `or` 问题无法在纯离线静态检查中发现，需要真机/临时图纸
  按下面用例复核；由于包依赖 CAD `-insert` 命令，离线环境不执行更新逻辑。

### CAD 真机 / 临时图纸实测（Windows + 临时目录）
1. 新建临时图纸（禁止使用用户当前图纸），加载包：`@I block-update` 或
   `(@:package-install "block-update")`。
2. 在临时目录准备若干 `.dwg`（例如 3 个不同修改时间的块文件），通过
   `(block-update:setup)` 或直接 `@:set-config` 配置该目录与数量。
3. 执行 `RB` / `(block-update:update)`，预期：
   - 按修改时间倒序只更新配置数量内的前 N 个块；
   - 图中同名块定义被新文件覆盖，但没有残留新的块参照（临时插入的参照被删除）；
   - `attreq` 恢复执行前的值（请分别在原值为 0 和 1 时验证）；
   - 当前实现会先弹 `alert` 提醒关闭打开文件，需人工确认。
4. 边界用例（对应已知问题，修复后应通过）：
   - 文件数 > 配置数量：当前会更新全部（bug），修复后只更新前 N 个；
   - 文件数 < 配置数量：当前会在末尾 `nth` 越界报错（bug），修复后正常结束；
   - 目录为空/不存在：当前无明确提示甚至报错，修复后应 `princ` 原因并安全返回；
   - 某个 DWG 正在 CAD 中打开或损坏：当前可能使 `attreq` 保持 0，修复后应
     恢复原值并提示失败块；
   - 在 `block-update:setup` 的目录/数量提示处按 ESC 取消：当前可能写入 `nil`
     导致后续 `itoa` 报错，修复后应保留旧配置。
5. MCP 自动验证（需先 `new_document` 新建临时文档，测试后 `close_dwg` 不保存）：
   ```lisp
   ; 检查函数与命令已加载
   (list (if block-update:update T nil)
         (if block-update:setup T nil)
         (if c:rb T nil)
         (if c:rbb T nil))
   ; 查看当前配置
   (list (@:get-config 'block-update:path)
         (@:get-config 'block-update:number))
   ```
   注意 `block-update:update` 开头会弹 `alert` 模态框，MCP 自动调用前应先按
   扩展点拆分无交互入口；当前仅验证加载与配置读取，不要强行调用模态命令。
6. 测试结束关闭临时文档且不保存，删除临时目录中的测试 DWG；不要修改或保存
   用户图纸。

> 2026-12-29 本次仅补充文档（PLAN.md / README.md），已执行离线静态检查与
> 生成物一致性 `--check`；未在真机 CAD 上执行交互式块更新。
