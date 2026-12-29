# list-rec-wxh PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.12。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `list-rec-wxh.lsp` 实现），函数 5 个
  （`@:get-lwpoints`、`list-rec-wxh:get-wxh`、`list-rec-wxh:stat`、
  `list-rec-wxh:draw`、`C:TJJX`），AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：矩形宽高统计工具。`list-rec-wxh:get-wxh` 读取多段线顶点，把前
  3 条边方向依次旋转后取外接矩形，选择面积最小的方向，以短边为宽、长边
  为高（`"宽x高"` 字符串，保留 2 位小数）。`list-rec-wxh:draw` 交互选择
  4~8 顶点 `LWPOLYLINE`，在指定点绘制表头、每行编号/宽/高及指向首顶点的
  引线；`list-rec-wxh:stat` 统计相同宽高组合的出现次数并按次数降序分配
  ACI 颜色（仅对重复出现的尺寸改色）。
- 菜单：`(@:add-menu "统计" "矩形统计表" "(list-rec-wxh:draw)")`、
  `(@:add-menu "统计" "矩形分色" "(list-rec-wxh:stat)")`；快捷命令 `TJJX`
  调用 `list-rec-wxh:draw`。
- 依赖：`base`（`m:coordinate-rotate`、`stat:stat`、`pickset:to-list`、
  `entity:make-text`、`entity:make-leader`、`entity:putdxf`、`format`、
  `@:help`）。
- 无配置文件、无独立测试文件、无 AI 无交互入口。
- 跨包共享：`@:get-lwpoints` 定义在 `@:` 命名空间，`at-stat/at-stat.lsp`
  也会调用它，`at-structure/pc.lsp` 中另有一份同名定义；修改时需保持该
  函数签名与返回值兼容。`at-structure/pc.lsp` 还直接定义了
  `list-rec-wxh:pc-slab`，属于历史跨包命名占用。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `list-rec-wxh.lsp` / `pkg.lsp` / `README.md` 与本包调用的 `base`
  函数现状，在本文件补齐「已知问题」「扩展点」「测试说明」三节，并在
  `README.md` 补充测量规则、已知限制与验证说明；本次仅补充文档，未改动
  `.lsp` 运行逻辑，保持 `list-rec-wxh:draw` / `list-rec-wxh:stat` /
  `list-rec-wxh:get-wxh` / `C:TJJX` 等既有接口与菜单兼容。

## 已知问题

> 以下问题来自对 `list-rec-wxh.lsp`、`pkg.lsp`、`README.md` 及相关 `base`
> 函数的静态核对，尚未在真机 CAD 上逐项复现；标注为“实测需确认”的项在
> 修复前请按「测试说明」手工确认具体表现。

### P0
- （暂无）

### P1
- **交互选择/取点取消未判空**：`list-rec-wxh:draw` 中 `ssget` 返回 `nil`
  时直接执行 `(sslength recs)`，`getpoint` 返回 `nil` 时直接调用
  `entity:make-text`，用户按 Esc 或未选中对象会直接报错；`stat` 也未判断
  空选择（其表现取决于内核 `pickset:to-list` 对 nil 的处理，实测需确认）。
  两处都应在 nil 时 `princ` 提示并返回。
- **宽高算法在 `draw` 中重复实现且精度不一致**：
  `list-rec-wxh:draw` 复制了 `list-rec-wxh:get-wxh` 的旋转/最小面积算法
  而没有复用，后续修一处容易漏另一处。`get-wxh` 用 `(rtos ... 2 2)`
  输出 2 位小数，`draw` 表格用 `format "~15f"`（`base/format.lsp` 对
  无精度后缀的 `~Nf` 实际按 3 位小数输出），同一矩形在统计与表格中的
  数值精度可能不一致；表头固定写 `rectang width height`，无单位/精度
  说明。
- **全局函数 `@:get-lwpoints` 命名污染与跨包冲突**：定义在 `@:` 公共
  命名空间且名称过泛，`at-structure/pc.lsp` 也定义了同名函数，先加载
  哪个包决定后加载覆盖谁；`at-stat/at-stat.lsp` 依赖它存在。函数内部
  每次循环都重新 `(entget en0)`，并用 `append` 逐点拼接（小数据量可
  接受），但作为全局公共函数应迁移到 `list-rec-wxh:` 命名空间并保留
  兼容别名，或统一收敛到 `base`。
- **忽略凸度/闭合标识/坐标系信息**：`@:get-lwpoints` 只读取 DXF 10
  顶点坐标，忽略 42（凸度）、70（闭合）与 210（拉伸方向/OCS）。普通
  倒角（8 顶点）或圆角矩形（4 顶点带内凹圆角凸度）的宽高由顶点范围
  决定，结果通常正确；但任一边为向外鼓出的圆弧时，弧线超出顶点包围盒，
  计算出的宽高会偏小。非默认拉伸方向（三维旋转/镜像）的多段线坐标也
  未做 OCS→WCS 转换，结果会错误。
- **仅按 4~8 顶点 LWPOLYLINE 筛选，无形状合法性校验**：只接受
  `LWPOLYLINE` 且 DXF 90 为 4~8，未检查是否闭合、是否正交/凸、是否为
  闭合矩形轮廓；3 或 9 个以上顶点的矩形、旧式 `POLYLINE`、块内矩形、
  样条等都会被过滤或得不到支持。任意 4~8 顶点多段线都会被当作矩形取
  最小外接宽高，可能把非矩形折线计入结果。
- **分色逻辑局限**：`list-rec-wxh:stat` 只给出现次数 `> 1` 的尺寸改色，
  唯一尺寸保持原色；颜色按出现次数降序取 `1 + vl-position`，当重复尺寸
  分组超过 254 组时颜色号会超过 ACI 上限；直接 `entity:putdxf` 修改用户
  图元颜色且未包在 `UNDO` 组内，也没有颜色图例/表格输出。分组键是
  `get-wxh` 保留 2 位小数的字符串，精度之外的细微尺寸差异会被合并，
  且颜色依赖 `vl-sort` 后各分组的排列顺序。
- **批量绘图/改色无错误恢复与撤销保护**：`draw` 逐行创建文字和引线，
  中途出错会留下半成品且未用 `(command "_.UNDO" "Begin"/"End")` 包裹；
  `stat` 批量改色同样没有撤销分组，用户无法一次撤销整次操作。
- **绘图参数写死**：文字高度 `3.5`、行距 `5`、颜色 `13`、对齐/宽高比
  `0.8` 等全部硬编码，不随图纸单位/比例调整，小单位或大单位图纸上表格
  可能过小或过大；表格仅输出编号/宽/高与引线，不返回创建的实体列表。

### P2
- **无 AI 无交互入口**：`get-wxh` 虽不弹交互，但只接受 ename 且未作为
  对外文档化入口；`stat` / `draw` 使用 `ssget` / `getpoint`，agent 通过
  MCP 调用会阻塞等待输入；缺少 `list-rec-wxh:ai-*` 形参入口。
- **docstring / 返回值不规范**：`get-wxh` 仅一句“获取宽和高的列表”（实际
  返回字符串而非列表）；`stat` / `draw` 无 docstring、无明确成功/失败
  返回值（`draw` 末尾是 `while`，返回值不可依赖）；`get-wxh` 假定输入
  为已筛选的多段线，无参数/类型校验。
- **最小外接矩形只试探前 3 条边**：算法仅对 `pts` 的第 0~2 条边方向做
  旋转比较，对常规矩形/倒角矩形足够，但不保证任意 4~8 顶点多边形的
  全局最小外接矩形（若最小方向边不在前 3 条边中会漏选）。
- **代码与文案细节**：`list-rec-wxh:stat` 局部变量 `recs` 未使用；
  `@:help` 用 `(strcat "单段文案")` 包一层无实际作用；源文件顶部保留
  dev-tools 自动生成的配置示例注释，但包内并未定义该配置项。
- **无自动测试**：包内没有纯逻辑测试文件；`get-wxh` 依赖 `entget`，
  几何计算未拆成可对点表直接调用的纯函数，无法离线回归（仅能静态 lint
  与 CAD 手工验证）。
- **文档不足**：README 只列出菜单/源文件/依赖/版本，没有说明宽高定义
  （短边为宽、长边为高、保留 2 位小数）、仅支持 4~8 顶点 `LWPOLYLINE`、
  凸度/坐标系限制、取消选择时的已知报错与验证步骤。

## 扩展点

- **P1 拆分纯几何计算**：抽出
  `list-rec-wxh:pts->wh (pts)`（返回 `(width height)` 实数表或 nil）与
  `list-rec-wxh:format-wh (w h prec)`，`get-wxh` 与 `draw` 共用同一实现，
  统一精度与格式；遍历所有顶点边方向（或去重后的方向）求最小外接矩形，
  消除“只试探前 3 条边”的局限。保持 `get-wxh` 返回 `"宽x高"` 字符串
  兼容 `stat` 与外部调用。
- **P1 多段线读取健壮化**：新增 `list-rec-wxh:get-lwpoints (en)` 处理
  DXF 10/42/70/210（必要时用 `trans` 转 WCS），兼容旧式 `POLYLINE` 与
  开放/闭合判断；保留 `@:get-lwpoints` 作为兼容别名（`at-stat` 仍在
  使用），并推动 `at-structure/pc.lsp` 去除重复定义。
- **P1 交互保护与撤销组**：`draw` / `stat` 开头判断选择集与取点 nil，
  取消时 `princ` 提示并返回 nil；用 `(command "_.UNDO" "Begin")` /
  `"End"` 包裹批量创建/改色（不用 ZWCAD 缺失的 `startundo`），可配合
  `base/state.lsp` 的 `@:with-state` 保护必要状态。返回创建/修改的实体
  列表或统计结果，便于调用方判断成功。
- **P1 分色增强**：按出现次数稳定排序（次数相同时按尺寸字符串排序），
  颜色号做上限保护；可选同时输出图例/统计表，支持只改选中范围内图元、
  统一精度配置，并在返回值中给出 `((尺寸 . 次数) ...)` 与实体分组。
- **P2 可配置项**：定义真实配置（文字高度、行距、精度、颜色起点、表格
  标题、是否给唯一尺寸也上色），提供默认值保证零配置即可用；删除顶部
  模板配置示例注释或改为真实配置声明。
- **P2 AI 无交互入口**：按 `AGENTS.md`「AI 调用约定」新增
  `list-rec-wxh:ai-measure (ename)`（返回宽高表或 nil）、
  `list-rec-wxh:ai-stat (enames)`（不调用 `ssget`，返回
  `((尺寸 . 次数) ...)` 与分组）、`list-rec-wxh:ai-draw (enames pt
  &optional title)`（按指定点绘制列表并返回实体列表）；参数全走形参，
  失败只 `princ` 并返回 nil、不弹模态框，同步补 README「AI 调用」表并
  重新生成能力注册中心（`python3 scripts/gen_capability_registry.py`）。
- **P2 图形增强**：支持按当前标注比例/配置调整字高行距、绘制真实表格
  （如调用表格绘制函数）、返回引线端点，支持非正交矩形的角度标注；
  如需支持多段线圆弧边，可基于凸度计算真实外轮廓包围盒后再取宽高。
- **P2 纯逻辑自测**：参考 `at-math/test.lsp`、`at-cnc/test.lsp`，在拆分
  纯函数后新增 `list-rec-wxh/test.lsp`，用点表覆盖轴对齐矩形、旋转矩形、
  8 顶点倒角矩形、4 顶点圆角（凸度）矩形、缺角多边形、非正交折线、
  空点表等用例，提供 `(list-rec-wxh:test-run)` 返回 T/nil；是否加入
  `:FILES` 按仓库测试文件约定决定，不破坏安装清单。

## 测试说明

### 静态检查（离线，必做）
- 单文件 lint：
  `node ../atlisp-lint/bin/atlisp-lint --file list-rec-wxh/list-rec-wxh.lsp --only-errors`
  与 `node ../atlisp-lint/bin/atlisp-lint --file list-rec-wxh/pkg.lsp --only-errors`
  （要求 0 error）。
- 仓库级校验：在 packages 目录执行 `./validate-all.sh list-rec-wxh`、
  `python3 scripts/audit_packages.py`（注意当前仓库存在与 `list-rec-wxh`
  无关的 `landscape-plants` 资源缺失错误，本包应无新增告警）、
  `python3 scripts/gen_capability_registry.py --check`、
  `python3 scripts/gen_ai_work_queue.py --check`。
- 差异与编码检查：`git -c core.whitespace=cr-at-eol diff --check`，确认
  `PLAN.md` / `README.md` 为 UTF-8，`pkg.lsp` 的 `:FILES` 与实际文件一致。

### CAD 手工验证（涉及绘图/交互逻辑时必做）
1. 新建临时图纸，执行 `@I list-rec-wxh` 安装/加载，确认菜单
   「统计 > 矩形统计表」「统计 > 矩形分色」出现，`TJJX` 命令可用。
2. 准备测试多段线：轴对齐矩形（如 100×50）、旋转 30° 的矩形、倒角
   矩形（8 顶点）、圆角矩形（4 顶点带凸度）、缺一角/两角的 5~7 顶点
   矩形，以及一条 3 顶点或 9 顶点多段线作为应被排除的边界对象。
3. 对每个对象执行 `(list-rec-wxh:get-wxh ename)`，预期返回
   `"短边x长边"`（如 `"50x100"`，2 位小数）；确认 3 顶点/9 顶点对象
   不会被 `stat`/`draw` 选中。
4. 执行 `(list-rec-wxh:draw)` 或 `TJJX`，框选上述 4~8 顶点多段线，
   指定表格位置：应出现表头及每行编号/宽/高，并有引线指向各矩形首顶点；
   核对宽高值与 `get-wxh` 一致（当前 `draw` 显示 3 位小数，属于已知
   P1 精度不一致项）。
5. 执行 `(list-rec-wxh:stat)`，准备至少两组重复尺寸和一组唯一尺寸：
   重复尺寸组应被改成不同颜色（次数多的颜色号靠前），唯一尺寸保持
   原色；返回值应为 `((尺寸 . 次数) ...)` 统计表。
6. 取消与异常场景：在 `ssget` 与 `getpoint` 提示处按 Esc，记录当前版本
   行为（`draw` 已知会因未判空报错，修复 P1 后应只给出提示并正常返回）；
   同时确认无残留全局变量或半成品图元。
7. 对含向外凸度圆弧的多段线、非默认拉伸方向（如三维旋转/镜像）的
   多段线验证已知限制，确认结果偏差符合文档说明。

### MCP/真机（可选）
- 可在临时文档用 `eval_lisp_with_result` 调用 `(list-rec-wxh:get-wxh ename)`
  或先创建测试多段线再调用 `list-rec-wxh:stat` / `list-rec-wxh:draw`
  （先用 `new_document` 新建文档，测试后 `close_dwg` 且不保存）。
- 当前无自动化 CAD 测试脚本；拆分纯函数并新增 `list-rec-wxh/test.lsp`
  后，可在 CAD 中 `(load "list-rec-wxh/test.lsp")` 后运行测试入口验证。
