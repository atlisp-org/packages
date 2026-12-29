# quadrilateral PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.10。
- 包内 `.lsp`：4 个，函数 8 个，AI 入口 2 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 文件分工：
  - `quadrilateral.lsp`：配置（`quadrilateral:scale` / `quadrilateral:evalcode`）、菜单与交互入口 `quadrilateral:dim`；校验执行码后调用 `@:run-from-web "quadrilateral" quadrilateral:dim-backend`。
  - `backend.lsp`：识别与标注实现 `quadrilateral:dim-backend`（**未列入 `pkg.lsp` 的 `:FILES`，不随包安装**，由 `@:run-from-web` 在运行时取得）。
  - `quad-io.lsp`：CSV 导出/导入（`quadrilateral:ai-export` / `ai-import` 无交互入口，以及交互命令 `quadrilateral:export-csv` / `import-csv`）；已列入 `:FILES`。
  - `test.lsp`：纯逻辑自测（不列入 `:FILES`，需手工 `load` 后运行）。
- 依赖 `base` 提供的 `@:define-config` / `@:get-config` / `@:help` / `@:run-from-web` / `entity:dimaligned` / `curve:pline-3dpoints` / `pickset:to-list`。

## 已知问题

- **P0 四边形识别仅支持独立 LINE**：`backend.lsp` 只取 `(ssget "x" '((0 . "LINE")))`，LWPOLYLINE/POLYLINE 的过滤被注释掉；四条边必须由 4 条直线段首尾相连组成（闭合成 5 点），封闭多段线、含弧段、共边/T 接或 >4 边图形都不会被识别。
- **P0 识别依赖视图与命令缩放**：`ssget-by-point` 每次执行 `(command "zoom" "C" pt1 "1000")` 再用 `ssget "C"` 取 1×1 窗口内直线，末尾执行 `(command "zoom" "a")`；会改变用户视图，且大坐标/已锁定视图/非模型空间场景下窗口可能落空。全图逐点探测为近似 O(n²)，且每轮向前最多扫描 10 步。
- **P0 后端离线不可用**：`backend.lsp` 不在 `:FILES`，安装包后本地没有该文件，`quadrilateral:dim` 依赖 `@:run-from-web` 下载/加载；无网络或服务端缺失时命令只返回 `(princ)`，没有失败提示。执行码无效时 backend 直接 `(exit)`，会中断当前命令/调用环境。
- **P1 quad-io 只认 4 顶点 LWPOLYLINE 的 DXF 10**：`quadrilateral:pl-points` 不处理旧式 POLYLINE/VERTEX、带凸度弧段或首尾重复的 5 顶点闭合多段线；顶点数不等于 4 时导出直接跳过且无提示。
- **P1 CSV 格式约束简单**：`quadrilateral:csv-fields` 仅按逗号切分，不支持带引号/转义逗号的字段；导入要求每行恰为 9 列且不含大写 `"X1"` 才当作数据行；坐标只保留 3 位小数，Z 统一写 0.0，ID 每次从 1 重排，不保留原图元句柄。
- **P1 导入不校验目标图层**：`quadrilateral:ai-import` 把 `layer` 直接写入组码 8，不检查图层是否存在；部分 CAD 下不存在的图层可能导致 `entmakex` 失败且无逐行错误原因。
- **P1 执行码明文配置**：`quadrilateral:evalcode` 以明文保存在配置项中；`DEMO` 演示版上限 6 个四边形硬编码在 backend 条件里。
- **P2 标注参数固定**：标注偏移固定为 `scale * 750`，标注样式/文字高度沿用当前 `DIMSTYLE`，无独立配置；直接调用 `entity:dimaligned` 写入，无 `*error*`/UNDO 事务回滚，中途失败会留下部分标注。
- **P2 识别算法未拆为纯函数**：四边形追踪与点序拼装写在交互后端里，无法脱离 CAD 图元做离线回归测试；`test.lsp` 目前只覆盖 CSV 工具与错误分支。
- **P2 菜单未本地化**：菜单分组与菜单项为中文硬编码，未使用 `(_ "…")` + `.lang`。
- **P2 README 版本滞后**：README 写 0.0.9，`pkg.lsp` 为 0.0.10（本次已同步）。

## 扩展点

| 优先级 | 扩展点 | 落点 | 说明 |
|---|---|---|---|
| P0 | 识别支持闭合多段线/旧式多段线 | `backend.lsp` | 从 LINE + LWPOLYLINE/POLYLINE 构边，按端点容差建图找 4 度环；不再依赖 `zoom` + 窗口选择 |
| P1 | 识别算法抽为纯函数 | 新文件（lib 候选） | 输入线段/顶点表，输出四边形顶点序列（与 CAD 解耦，可配纯逻辑自测） |
| P1 | 后端并入包内或显式失败提示 | `pkg.lsp` / `quadrilateral.lsp` | 把 `backend.lsp` 加入 `:FILES` 或离线时 `princ` 明确原因，避免静默无响应 |
| P1 | 导入图层自动创建与逐行校验 | `quad-io.lsp` | 图层不存在时按需创建，返回/打印跳过行原因 |
| P1 | 标注偏移与样式配置化 | `quadrilateral.lsp` / `backend.lsp` | 新增配置项（偏移系数、标注样式），保持现有默认值兼容 |
| P2 | CSV 支持引号字段与 Z 坐标 | `quad-io.lsp` | 兼容坐标中含逗号/自定义字段顺序；可选保留 Z |
| P2 | 识别/标注预览与 UNDO 回滚 | `backend.lsp` | 先算四边形再写标注，失败/中断可回滚 |
| P2 | 菜单多语言 | `quadrilateral.lsp` / `quad-io.lsp` | `(_ "…")` + `quadrilateral-chs.lang`，命令不变 |

## 测试说明

### 1. 静态检查（必跑，0 error 为底线）

```bash
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/quadrilateral.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file quadrilateral/quad-io.lsp --only-errors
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

覆盖点：`quadrilateral:csv-fields` 三列/表头/空字段/末尾逗号/单字段拆分；`ai-export` 空参数返回 `nil`；`ai-import` 文件不存在、仅表头 CSV 均返回 `nil` 且不写图元。期望输出 `结果: 8 通过 / 0 失败` 并返回 `T`。

### 3. CAD 手工功能测试（临时新图，勿在用户图纸上操作）

1. 新建临时图纸，画 4 条首尾相接的 `LINE` 组成任意四边形（如 5000×3000 矩形）。
2. 交互测试 `quadrilateral:dim`（菜单「四边形标注 > $四边形标注」）：执行码输入 `DEMO`，应生成 4 条边长 + 2 条对角长共 6 个对齐标注；再画第 7 个四边形不再标注（演示版 6 个上限）。执行码输错应提示「执行码错误!」且不写入配置。
3. CSV 往返：画 1~2 个 4 顶点 `LWPOLYLINE`（闭合，4 个顶点），执行 `quadrilateral:export-csv` 导出 CSV（首行 `ID,X1,Y1,...,X4,Y4`，每行 9 列），再 `quadrilateral:import-csv` 导入到指定图层（空图层用当前层），回读多段线顶点坐标应与导出前一致（3 位小数）；导出空选择集返回 `nil`、导入不存在文件返回 `nil`。
4. 用 `quadrilateral:ai-export` / `quadrilateral:ai-import` 无交互调用重复上述往返，确认不弹模态框、不等待输入。
5. 测试后关闭临时图纸且不保存（`backend.lsp` 会执行 `zoom` 改变视图）。

### 4. 已验证 / 未验证范围

- 已记录真机验证（2026-12-08）：2 个四边形导出为 126 字节 CSV，导入后回读顶点坐标一致。
- 本次（2026-12-29）为文档与纯逻辑自测补充：静态 lint 0 error；`test.lsp` 依赖 CAD 运行时执行，未在本次环境中真机运行；四边形识别（`dim-backend`）与 DEMO 上限未在本次重新真机验证，按第 3 节步骤回归。

## 待办

- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29 完成：基于源码梳理 P0/P1/P2 已知问题与扩展点表，补充静态检查/纯逻辑自测/CAD 手工测试说明及已验证范围；新增 `test.lsp` 自测入口 `(quadrilateral:test-run)`，同步 README 版本与文件/测试说明）
