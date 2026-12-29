# boundary PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.5。
- 包内 `.lsp`：3 个（`pkg.lsp` 清单 + `boundary.lsp` 主程序 + `test.lsp`
  自测），业务函数 7 个（原 5 个 + 2 个纯逻辑过滤器构造），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：按配置块名筛选图中块参照，调用 `entity:boundary` 为每个块生成闭合
  边界多段线到 `tmp-boundary` 图层，并隐藏已处理的块；配套填充/删除边界与
  删除填充、显示块命令。
- 菜单：`边界 → 生成边界 / 填充边界 / 删除边界 / 删除边界填充 / 显示块`
  （分别调用 `boundary:make-by-blk`、`boundary:hatch`、`boundary:remove-boundary`、
  `boundary:remove-hatch`、`boundary:show-ent`）。
- 配置：`boundary:blkname`（默认 `gc124`）、`boundary:layer`（默认
  `tmp-boundary`）、`boundary:color`（默认 2）。
- 依赖：`base`（`@::define-config` / `@::get-config` / `@:add-menu` /
  `pickset:*` / `entity:*` / `layer:make` / `curve:get-points` / `list:difference`
  / `push-var` / `pop-var` / `std:osmode-off|on`）。
- 无资源文件、无独立子模块；新增 `test.lsp` 纯逻辑自测（已列入 `:FILES`）。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已在 PLAN.md 增补「已知问题」「扩展点」「测试说明」三节；将块名/图层
  选择集过滤器抽取为纯函数 `boundary:blk-filter` /
  `boundary:entity-layer-filter` 并在原命令中复用（行为不变），新增
  `boundary/test.lsp` 自测入口 `(boundary:test-run)` 并登记到 `pkg.lsp`
  `:FILES`；README.md 同步补充已知限制、测试与新增函数说明。


## 已知问题

### P0
- （暂无）

### P1
- **交互/全局变量未隔离**：`boundary:make-by-blk` 的 `filter`、`blks`、
  `zones`、`blks-in-zone` 等未声明到局部变量表，会写入全局；命令直接
  `ssget` 依赖当前选择环境，无参数化 AI/脚本入口，MCP 调用会受交互影响。
- **`*error*` 恢复不完整**：`boundary:make-by-blk` 仅在 `*error*` 中调用
  `pop-var`，未恢复 `osmode`（`std:osmode-off` 后异常中断不会执行
  `std:osmode-on`），也未关闭 UNDO 组；`push-var`/`pop-var` 只保护了
  `pickbox`。
- **依赖 `entity:boundary` 与 `curve:get-points`**：没有对空选择集
  （`(ssget filter)` 返回 nil 时 `pickset:to-list` 行为）与无法生成边界的块
  做显式提示；边界失败时只是保留块可见，用户无反馈。
- **`boundary:hatch` 依赖 `-HATCH` 命令提示顺序**：`(command "hatch" "s"
  boundarys "" "solid" "")` 在不同 CAD/语言环境提示顺序可能不同；无可填充
  边界（`boundarys` 为 nil）时仍执行命令，可能进入交互提示或报错，且未恢复
  `CLAYER`/`CMDECHO` 等状态。
- **按目录名删除可能误删同层用户图元**：`remove-boundary` /
  `remove-hatch` 按图层 `boundary:layer` 删除所有 `lwpolyline` / `hatch`，
  若用户在该图层画了其他内容会被一并删除，未做选择确认或范围限制。
- **非可见块与选择集过滤**：`make-by-blk` 通过 `ssget "wp"` 查找区域内块并
  使用 `list:difference` 去重，但 `ssget "wp"` 只选可见对象；已隐藏块在
  后续 `show-ent` 前不再参与，逻辑依赖隐藏操作顺序，区域边界与块参照的
  包含关系（块插入点/范围）在复杂图形中需实测。
- **版本与文档小差异**：README 配置说明写 `boundary:color` 默认 2（红色），
  但 CAD 索引色 2 为黄色；`pkg.lsp` 版本 0.0.5 与 README 保持一致，无
  `:AI` 文档章节。

### P2
- **无 `test.lsp` 时的可测性**：原逻辑全部写在命令入口中，只能静态检查与
  真机人工验证；本次已抽取 `boundary:blk-filter` /
  `boundary:entity-layer-filter` 纯函数并增加 `test.lsp`，其余边界计算仍
  依赖 CAD 图元库。
- **菜单/命令本地化与编译**：源码为中文菜单字面量，跨语言 CAD 面板显示
  依赖服务端扫描；`.lsp` 加载后每次执行 `@:add-menu`，无重复加载去重说明。
- **`boundary:make-by-blk` 局部变量清理未做**：为保持既有行为，本次未改
  原命令的全局变量与错误恢复实现，仅替换过滤器构造调用，列为后续改进项。

## 扩展点

- **P1 AI/无交互入口**：新增 `(boundary:make-by-blk-by name layer color)`
  或 `boundary:ai-make-by-blk`（形参传块名/图层/颜色/选择集，缺省取配置），
  不弹模态提示，成功返回生成的边界图元列表，失败返回 nil 并 `princ` 原因；
  参考 `packages/AGENTS.md` AI 调用约定并补 README `## AI 调用` 表。
- **P1 状态与错误恢复**：把 `make-by-blk` 的 `filter`/`blks`/`zones` 等加入
  `(/ ...)` 局部变量表；用 `*error*` 或 `@:with-state` 保证 `osmode`/
  `pickbox`/`CLAYER` 与 UNDO 组在异常和 ESC 时恢复（参考 `base/state.lsp`）。
- **P1 选择集与边界反馈**：`ssget` 返回 nil 时直接退出并 `princ` 提示
  “未找到指定块”；边界生成失败/成功计数打印；`boundary:hatch` 在边界为空
  时跳过命令，必要时用 `vl-catch-all-apply` 包住 `command`。
- **P2 删除范围安全化**：`remove-boundary` / `remove-hatch` 增加按当前选择
  或确认机制，或限定只删除由本包生成并带 Xdata 标记的图元（生成时打标记），
  避免误删同图层其他对象。
- **P2 参数化与配置增强**：支持按块文件名/多块名（通配符）、输出图层颜色
  配置校验、填充图案/比例参数；颜色说明统一为 CAD 索引色。
- **P3 纯逻辑自测扩展**：在 `test.lsp` 增加选择集/边界包含关系模拟（可
  抽纯函数部分），或增加离线 SBCL 语法校验；真机端可按下方测试说明验证
  填充与删除命令。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/boundary.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/test.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/pkg.lsp --only-errors
# 包元数据 / 审计 / 生成物一致性
python3 scripts/check_package_meta.py
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` `:NAME` 为 `boundary` 且与目录名一致；`:FILES` 每项有
对应文件（`boundary.lsp`、`test.lsp`）；源码 UTF-8；菜单文字字面量保持可被
服务端扫描；`test.lsp` 只定义函数，加载时不产生绘图/选择副作用。

### 纯逻辑自测（CAD 内，临时图纸）
1. 新建临时文档（禁止使用用户当前图纸），执行 `@I boundary` 或
   `(@:package-install "boundary")`（`boundary.lsp` 与 `test.lsp` 已列入
   `:FILES`；也可手工 `(load "boundary/test.lsp")`）。
2. 执行 `(boundary:test-run)`，预期返回 T 并打印
   `结果: 5 通过 / 0 失败`：

| 用例 | 预期 |
|---|---|
| `boundary:blk-filter` 正常构造 | 返回 `((0 . "insert") (2 . "gc124"))` |
| `boundary:blk-filter` 空块名 | `nil` / `""` 均返回 nil |
| `boundary:entity-layer-filter` 正常构造 | 返回 `(0 . "lwpolyline")`、`(8 . "tmp-boundary")` 列表 |
| `boundary:entity-layer-filter` 空值 | 参数任一为空返回 nil |
| 默认配置 | `boundary:blkname="gc124"`、`boundary:layer="tmp-boundary"`、`boundary:color=2` |

### CAD 真机 / 临时图纸实测（按需）
1. 新建临时图纸（禁止使用用户当前图纸），执行 `@I boundary`。
2. 用 `(boundary:blk-filter (car (getstring)))` 等先确认配置与过滤器构造；
   在临时图中插入若干名为 `gc124`（或 `@:set-config` 改名的块）与一个闭合
   边界轮廓，执行菜单「边界 → 生成边界」`(boundary:make-by-blk)`，预期：
   - 生成闭合边界多段线位于 `boundary:layer` 图层（默认 `tmp-boundary`），
     颜色按配置；
   - 生成边界的块被隐藏，区域内块参照被连带隐藏；
   - 视图自动缩放到选中块。
3. 执行「填充边界」`(boundary:hatch)`，预期边界内生成 solid 填充；执行
   「删除边界填充」`(boundary:remove-hatch)` / 「删除边界」
   `(boundary:remove-boundary)` 后对应图元被删除；「显示块」
   `(boundary:show-ent)` 后隐藏块恢复可见。
4. 边界用例：无指定块、块无法生成边界、空图层执行填充/删除，当前实现可能
   无提示或命令异常，修复后应安全退出；按 ESC 中断后确认 `osmode`/
   `pickbox` 恢复（当前已知问题，修复后验证）。
5. 通过 MCP 自动验证时须先 `new_document` 新建临时文档，测试结束
   `close_dwg` 且不保存，严禁修改用户当前图纸。

> 2026-12-29 本次补充文档、纯逻辑过滤器抽取与 `test.lsp`；已执行离线静态
> 检查与生成物一致性检查；交互式边界生成/填充未在真机 CAD 上执行。
