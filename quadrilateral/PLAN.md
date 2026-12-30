# quadrilateral PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.10。
- 包内 `.lsp`：5 个，AI 入口 2 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 文件分工：
  - `quadrilateral.lsp`：配置（`quadrilateral:scale` / `quadrilateral:dim-offset` / `quadrilateral:dimstyle` / `quadrilateral:evalcode`）、菜单与交互入口 `quadrilateral:dim`；校验执行码后调用 `@:run-from-web "quadrilateral" quadrilateral:dim-backend`。
  - `quad-core.lsp`：四边形识别纯函数（`pt3` / `norm-pairs` / `poly-quad` / `pairs-edges` / `poly-edges` / `core-segments` / `segments->edges` / `vadd` / `list-set` / `adj-edge` / `min4-p` / `distinct4-p` / `graph-quads` / `find-quads`），不访问 CAD 图元，可离线纯逻辑自测。
  - `backend.lsp`：读取图元汇总线段端点表/顶点表并写标注 `quadrilateral:dim-backend`，识别算法调用 `quad-core.lsp` 的 `find-quads`（已列入 `pkg.lsp` 的 `:FILES` 随包安装；`quadrilateral:dim` 优先本地直接调用，本地缺失时才回退 `@:run-from-web`，仍不可用则打印明确失败原因）。
  - `quad-io.lsp`：CSV 导出/导入（`quadrilateral:ai-export` / `ai-import` 无交互入口，以及交互命令 `quadrilateral:export-csv` / `import-csv`）；已列入 `:FILES`。
  - `test.lsp`：纯逻辑自测（不列入 `:FILES`，需手工 `load` 后运行）。
- 依赖 `base` 提供的 `@:define-config` / `@:get-config` / `@:help` / `@:run-from-web` / `entity:dimaligned` / `curve:pline-3dpoints` / `pickset:to-list`。

## 已知问题

- ~~**P0 四边形识别仅支持独立 LINE**~~（2026-12-29 已修复）：`backend.lsp` 现同时读取 LINE、LWPOLYLINE、旧式 POLYLINE：4 顶点闭合直线多段线直接识别为四边形，其余按端点容差（0.001）建图查找 4 个不同顶点构成的简单环；不再使用 `zoom` + 窗口选择，也不改变用户视图。含弧段（非零凸度）的段暂按直线弦跳过，不参与识别。
- ~~**P0 识别依赖视图与命令缩放**~~（2026-12-29 已修复）：已移除 `ssget-by-point` 中的 `zoom` + 窗口选择，改为全图一次性读取图元并按端点建图，不再改变用户视图、不受锁定视图/大坐标窗口落空影响；原“每轮最多扫描 10 步”的限制一并取消。
- ~~**P0 后端离线不可用**~~（2026-12-29 已修复）：`backend.lsp` 已加入 `pkg.lsp` 的 `:FILES` 随包安装，`quadrilateral:dim` 优先直接调用本地 `quadrilateral:dim-backend`；仅当本地函数缺失时回退 `@:run-from-web`，仍不可用则打印“后端 backend.lsp 未加载……”的明确失败提示，不再静默无响应。backend 遇到无效执行码改为打印“执行码无效，已取消标注”并返回 `nil`，不再 `(exit)` 中断当前命令/调用环境。
- **P1 quad-io 只认 4 顶点 LWPOLYLINE 的 DXF 10**：`quadrilateral:pl-points` 不处理旧式 POLYLINE/VERTEX、带凸度弧段或首尾重复的 5 顶点闭合多段线；顶点数不等于 4 时导出直接跳过且无提示。
- **P1 CSV 格式约束简单**：`quadrilateral:csv-fields` 仅按逗号切分，不支持带引号/转义逗号的字段；导入要求每行恰为 9 列且不含大写 `"X1"` 才当作数据行；坐标只保留 3 位小数，Z 统一写 0.0，ID 每次从 1 重排，不保留原图元句柄。
- ~~**P1 导入不校验目标图层**~~（2026-12-29 已修复）：`quadrilateral:ai-import` 现通过 `quadrilateral:ensure-layer` 检查目标图层，不存在时自动创建；逐行校验 CSV（表头/列数/数字格式/退化四边形），跳过行打印行号与原因，并在末尾打印导入/跳过统计。
- **P1 执行码明文配置**：`quadrilateral:evalcode` 以明文保存在配置项中；`DEMO` 演示版上限 6 个四边形硬编码在 backend 条件里。
- ~~**P2 标注无事务回滚**~~（2026-12-30 已修复）：标注前先识别并在命令行打印预览（`quadrilateral:preview` 可只预览不写入）；标注整体置于 `UNDO` 组内，任意一条标注创建失败/出错或未完整生成（不是 6 条）时自动删除本次已写标注并回滚，成功则作为一个 UNDO 步骤可整体撤销。标注偏移/样式配置化保持不变。
- ~~**P2 识别算法未拆为纯函数**~~（2026-12-30 已修复）：识别算法已抽到 `quad-core.lsp`（`find-quads` 输入线段端点表/预置 4 点表，输出四边形顶点序列），`backend.lsp` 只读取图元并调用纯函数；`test.lsp` 补充 `core-segments` / `find-quads` 等纯逻辑用例。
- **P2 菜单未本地化**：菜单分组与菜单项为中文硬编码，未使用 `(_ "…")` + `.lang`。
- **P2 README 版本滞后**：README 写 0.0.9，`pkg.lsp` 为 0.0.10（本次已同步）。

## 扩展点

| 优先级 | 扩展点 | 落点 | 说明 |
|---|---|---|---|
| P0 | ✅ 识别支持闭合多段线/旧式多段线 | `backend.lsp` | 已完成（2026-12-29）：从 LINE + LWPOLYLINE/POLYLINE 构边，4 顶点闭合直线多段线直接成四边形，其余按端点容差建图找 4 个不同顶点的环；去掉 `zoom` + 窗口选择 |
| P1 | ✅ 识别算法抽为纯函数 | `quad-core.lsp` / `backend.lsp` | 已完成（2026-12-30）：新增 `quad-core.lsp`，输入线段端点表/顶点表输出四边形顶点序列，与 CAD 图元解耦；`backend.lsp` 改为调用 `find-quads`；`test.lsp` 补充纯逻辑用例 |
| P1 | ✅ 后端并入包内或显式失败提示 | `pkg.lsp` / `quadrilateral.lsp` / `backend.lsp` | 已完成（2026-12-29）：`backend.lsp` 已加入 `:FILES` 随包安装，`quadrilateral:dim` 优先本地直接调用，缺失时才回退 `@:run-from-web` 并打印明确失败原因；无效执行码不再 `(exit)` 而是提示并返回 `nil` |
| P1 | ✅ 导入图层自动创建与逐行校验 | `quad-io.lsp` | 已完成（2026-12-29）：新增 `quadrilateral:ensure-layer`（缺层自动创建，非法层名失败提示）、`quadrilateral:parse-row` / `str-to-num` / `degenerate-p` 逐行校验（表头、9 列、坐标数字、重复顶点/零面积），跳过行打印行号与原因并统计；`test.lsp` 补充纯逻辑用例 |
| P1 | ✅ 标注偏移与样式配置化 | `quadrilateral.lsp` / `backend.lsp` | 已完成（2026-12-29）：新增 `quadrilateral:dim-offset`（默认 750，距离 = 比例 × 系数）与 `quadrilateral:dimstyle`（空沿用当前样式，不存在时提示回落），保持现有默认值兼容 |
| P2 | CSV 支持引号字段与 Z 坐标 | `quad-io.lsp` | 兼容坐标中含逗号/自定义字段顺序；可选保留 Z |
| P2 | ✅ 识别/标注预览与 UNDO 回滚 | `backend.lsp` | 已完成（2026-12-30）：新增 `collect-quads` / `preview`（命令行打印识别到的四边形与 4 边 2 对角长，只读不写）与 AI 无交互入口 `ai-find-quads` / `ai-annotate`；标注整体放入 `UNDO` 组，失败/异常/未完整生成时删除本次已写标注回滚 |
| P2 | 菜单多语言 | `quadrilateral.lsp` / `quad-io.lsp` | `(_ "…")` + `quadrilateral-chs.lang`，命令不变 |

## 测试说明

### 1. 静态检查（必跑，0 error 为底线）

```bash
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/quadrilateral.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/quad-io.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/quad-core.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/backend.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/test.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

包级审计：`make audit`（检查清单/重复定义/编码）；改动 `pkg.lsp` 时再跑 `make catalog` 并检查 `docs/` 差异。

### 2. 纯逻辑自测（CAD 内，不绘图）

先安装/加载本包（使 `quad-io.lsp` 已加载），再：

```lisp
(load "quadrilateral/test.lsp")
(quadrilateral:test-run)
```

覆盖点：新增 `quad-summary`（4 边 2 对角长/非法输入）、`limit-quads`（DEMO 上限 6 / 非 DEMO 原样）、`rollback-entities`（空表返回 0）；`quadrilateral:csv-fields` 三列/表头/空字段/末尾逗号/单字段拆分；`parse-row` 表头/合法行/列数不足/非数字坐标/退化四边形/空格容错；`ensure-layer` 已存在图层与空图层回落当前层；`ai-export` 空参数返回 `nil`；`ai-import` 文件不存在、仅表头 CSV 均返回 `nil` 且不写图元；若已加载 `quad-core.lsp`（随包安装），额外覆盖纯识别函数 `core-segments`（闭合多段线取 4 段）、`find-quads`（4 线段输出 1 个 4 点四边形/3 线段不输出/预置 4 点与图识别合并/保留预置顶点顺序）、`poly-quad`（闭合 4 直线点/开放/含弧段）、`norm-pairs` 去重末点、`graph-quads`（4 边成环/3 边不成环）、`poly-edges` 闭合多段线成环；若已加载 `backend.lsp`，另覆盖 `offset-value`（缺省/比例×系数/自定义/非法回落/数字字符串）与 `dimstyle-name`（空/不存在返回 `nil`）。未加载 core/backend 时期望输出 `结果: 16 通过 / 0 失败`；加载 core 与 backend 后期望输出 `结果: 39 通过 / 0 失败`，均返回 `T`。

### 3. CAD 手工功能测试（临时新图，勿在用户图纸上操作）

1. 新建临时图纸，画 4 条首尾相接的 `LINE` 组成任意四边形（如 5000×3000 矩形）。
2. 交互测试 `quadrilateral:dim`（菜单「四边形标注 > $四边形标注」）：执行码输入 `DEMO`，应生成 4 条边长 + 2 条对角长共 6 个对齐标注；再画第 7 个四边形不再标注（演示版 6 个上限）。执行码输错应提示「执行码错误!」且不写入配置。
3. CSV 往返：画 1~2 个 4 顶点 `LWPOLYLINE`（闭合，4 个顶点），执行 `quadrilateral:export-csv` 导出 CSV（首行 `ID,X1,Y1,...,X4,Y4`，每行 9 列），再 `quadrilateral:import-csv` 导入到指定图层（空图层用当前层，不存在的图层自动创建），回读多段线顶点坐标应与导出前一致（3 位小数）；导出空选择集返回 `nil`、导入不存在文件返回 `nil`；CSV 中混入列数不足/非数字/重复顶点的行时应打印「第 N 行跳过: 原因」，合法行仍正常导入。
4. 用 `quadrilateral:ai-export` / `quadrilateral:ai-import` 无交互调用重复上述往返，确认不弹模态框、不等待输入。
5. 测试后关闭临时图纸且不保存（`backend.lsp` 会执行 `zoom` 改变视图）。

### 4. 已验证 / 未验证范围

- 已记录真机验证（2026-12-08）：2 个四边形导出为 126 字节 CSV，导入后回读顶点坐标一致。
- 本次（2026-12-29）为文档与纯逻辑自测补充：静态 lint 0 error；`test.lsp` 依赖 CAD 运行时执行，未在本次环境中真机运行；四边形识别（`dim-backend`）与 DEMO 上限未在本次重新真机验证，按第 3 节步骤回归。
- 本次（2026-12-29）P0 识别改造：静态 lint 0 error、`diff --check` 通过；真机 MCP `new_document` 因 CAD 繁忙（RPC_E_SERVERCALL_RETRYLATER）未能新建临时文档，故未在当前图纸加载测试；识别纯逻辑与多段线手工回归待 CAD 可用时按第 2/3 节执行。
- 本次（2026-12-29）P1 导入图层自动创建与逐行校验：静态 lint 0 error、`diff --check` 通过；真机 MCP `new_document` 仍因 CAD 繁忙未能新建临时文档，图层自动创建与逐行跳过提示的 CAD 实测待 CAD 可用时按第 2/3 节回归。
- 本次（2026-12-30）P1 识别算法抽为纯函数：新增 `quad-core.lsp` 并接入 `backend.lsp`/`pkg.lsp`/`test.lsp`；静态 lint 0 error、`diff --check` 通过；真机/纯逻辑运行结果见交付说明。
- 本次（2026-12-30）P2 识别/标注预览与 UNDO 回滚：`backend.lsp` 抽出 `collect-quads`，`dim-backend` 先预览再标注，新增 `preview` / `ai-find-quads` / `ai-annotate`，标注整体进 UNDO 组并在异常/失败时回滚删除已写标注；菜单增加「$四边形标注预览」；静态 lint 0 error、`diff --check` 通过；真机/纯逻辑运行结果见交付说明。

## 待办

- [x] ✅ P0 识别支持闭合多段线/旧式多段线。（2026-12-29 完成：`backend.lsp` 改为读取 LINE + LWPOLYLINE + 旧式 POLYLINE，支持 4 顶点闭合直线多段线直接识别及按端点容差构边建图查找 4 环；移除 `zoom` 窗口探测，保持原有标注偏移/DEMO 6 个上限；`test.lsp` 补充识别纯逻辑用例）
- [x] ✅ P1 标注偏移与样式配置化。（2026-12-29 完成：新增配置项 `quadrilateral:dim-offset`（默认 750.0）与 `quadrilateral:dimstyle`（默认空，跟随当前 DIMSTYLE），`backend.lsp` 按比例×系数计算偏移并写入标注样式组码 3，样式不存在时提示并回落；`test.lsp` 补充偏移/样式解析纯逻辑用例，README 同步配置说明）
- [x] ✅ P1 后端并入包内或显式失败提示。（2026-12-29 完成：`pkg.lsp` 的 `:FILES` 加入 `backend`，`quadrilateral.lsp` 检测本地后端并直接调用，缺失时回退 `@:run-from-web`，仍不可用则 `princ` 明确失败原因；`backend.lsp` 无效执行码改为打印提示并取消标注而非 `(exit)`；README 同步源文件说明）
- [x] ✅ P1 导入图层自动创建与逐行校验。（2026-12-29 完成：`quad-io.lsp` 新增 `ensure-layer` 自动创建不存在的目标图层、`parse-row`/`str-to-num`/`degenerate-p` 逐行校验列数/数字/重复顶点与零面积，跳过行打印行号与原因并输出导入/跳过统计；`test.lsp` 补充纯逻辑用例，README 同步说明）
- [x] ✅ P1 识别算法抽为纯函数。（2026-12-30 完成：新增 `quad-core.lsp` 承载全部识别纯函数，`find-quads` 接受线段端点表 `((p1 p2) ...)` 与预置 4 点表返回四边形顶点序列；`backend.lsp` 只读图元并向纯函数传入线段/顶点表；`pkg.lsp` 的 `:FILES` 加入 `quad-core`；`test.lsp` 新增 `core-segments`/`find-quads` 纯逻辑用例，README 同步源文件与自测说明）
- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29 完成：基于源码梳理 P0/P1/P2 已知问题与扩展点表，补充静态检查/纯逻辑自测/CAD 手工测试说明及已验证范围；新增 `test.lsp` 自测入口 `(quadrilateral:test-run)`，同步 README 版本与文件/测试说明）
- [x] ✅ P2 识别/标注预览与 UNDO 回滚。（2026-12-30 完成：`backend.lsp` 新增 `collect-quads` / `quad-summary` / `preview-quads` / `preview`（只读预览识别结果与 4 边 2 对角长）及 AI 无交互入口 `ai-find-quads` / `ai-annotate`；标注统一经 `annotate-quads` 放入 `UNDO` 组，`annotate-quad` 返回创建的标注图元表，任一失败/异常/未完整生成 6 条时 `rollback-entities` 删除本次已写标注并返回 nil；`dim-backend` 先识别预览再按 DEMO 上限标注；`quadrilateral.lsp` 增加预览菜单项；`test.lsp` 补充预览/上限/回滚辅助纯逻辑用例，README 同步说明）
