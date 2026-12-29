# route-of-hole2shape PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。
> 2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.19。
- 包内 `.lsp`：2 个，函数 12 个，AI 入口 0 个（已新增 `ai-route` / `ai-auto`）。
- 分层：vendor；PLAN 覆盖要求：最小。
- 文件分工：
  - `route-of-hole2shape.lsp`：唯一主程序，包含配置注册、菜单注册、交互入口与刀路计算。
- 主要接口：
  - 交互菜单入口：`route-of-hole2shape:config`（设置）、`route-of-hole2shape:menu-route`（手动刀路）、
    `route-of-hole2shape:auto`（自动刀路）、`route-of-hole2shape:c2pl`（圆变 PL 线）、
    `route-of-hole2shape:remove-route`（删除刀路）、`route-of-hole2shape:bianbie`（PL 圆分色，
    实际符号名为大写 `ROUTE-OF-HOLE2SHAPE:bianbie`）。
  - 核心计算：`route-of-hole2shape:route (pt-c ent-pl clockwise offset closeto?)`（穿线/生成刀路）、
    `route-of-hole2shape:offset-shape`（按方向做曲线偏移并临时生成偏移多段线）、
    `route-of-hole2shape:pt-closeto-curve` / `route-of-hole2shape:pt-closeto-vertex`（求孔心最近点）。
  - 配置项：`route-of-hole2shape:offset`（默认 3.0）、`ROUTE-OF-HOLE2SHAPE:layer`（默认 `"BBB"`）、
    `ROUTE-OF-HOLE2SHAPE:color`（默认 200）、`route-of-hole2shape:c2pl-vertex`（默认 4）。
- 依赖：`base`（`@:define-config` / `@:get-config` / `@:set-config` / `@:help` / `entity:*` /
  `curve:*` / `pickset:to-list` / `ui:input` / `ui:confirm` / `push-var` / `pop-var`），以及
  运行时 `require 'layer:*`。
- 无独立测试文件；已提供 `route-of-hole2shape:ai-route` / `route-of-hole2shape:ai-auto` 无交互入口。

## 已知问题

### P1

- ✅ **全部入口依赖交互，缺少 AI/无交互入口**（已由 `ai-route` / `ai-auto` 解决）：菜单命令使用 `entsel` / `getpoint` / `ssget` /
  `ui:confirm` / `ui:input`，MCP 直接调用会等待输入或阻塞；虽然 `route-of-hole2shape:route`
  本身接收参数，但仍会读取全局配置并新建图层/写图元，且没有 `ai-*` 包装与 README「AI 调用」说明。
- ✅ **取消选择与异常无保护**（已修复）：
  - `menu-route` 对 `(entsel)` 结果直接取 `car` 再 `entity:getdxf`，用户取消时传 `nil` 会报错；
    `getpoint` 返回 `nil` 时仍继续 `ssget`；`pickset:to-list` 为空也未判断。
  - `auto` 的 `ssget` 取消/空选择未判断，随后 `foreach` 空表虽不报错但没有失败提示。
  - `menu-route` 与 `route` 均用 `push-var nil` / `pop-var` 保存恢复 OSMODE，但没有
    `*error*` 或 `@:with-state` 兜底；中途报错/按 ESC 可能遗留 OSMODE=16383/0。
  - `route` 通过 `offset-shape` 生成的临时偏移多段线只在函数末尾 `entdel`；若后续计算报错，
    临时图元会遗留在图中。
  - 2026-12-29 已完成：新增 `input-cancel` 统一捕获取消/ESC 错误；所有交互入口检查
    `entsel` / `getpoint` / `ssget` / `ui:input` 的取消或空选择并提示返回；`menu-route`
    与 `route` 用 `@:with-state` 保护 OSMODE 恢复；`route` 异常时清理临时偏移多段线及
    半成品刀路，错误时返回 `nil`。
- ✅ **`wcmatch` 单字符串写法存在跨 CAD 风险**（2026-12-30 已修复兼容化）：新增
  `route-of-hole2shape:config-key-prefix-p`，用 `strcase` + `substr` 前缀比较替换 `wcmatch`
  单字符串过滤；`config` 改用它筛选 `ROUTE-OF-HOLE2SHAPE:` 前缀配置键，`input-offset` 改用
  `=` + `strcase` 精确匹配 `ROUTE-OF-HOLE2SHAPE:OFFSET`；配置键与默认值保持不变。
- ✅ **自动刀路只处理“闭合 LWPOLYLINE + 第一个内部 CIRCLE”**（2026-12-30 已修复多孔与旧式 POLYLINE）：
  - `auto` 现按位 `(logand 1 flag)` 判断闭合，支持带其它标志位的闭合多段线；选择集同时包含
    `LWPOLYLINE` 与旧式 `POLYLINE`，旧式 POLYLINE 临时转换为 LWPOLYLINE 参与计算（未闭合多段线、
    样条/圆弧等其它边界仍不参与）。
  - 用 `ssget "WP"` 找内部全部圆孔后按孔心去重、逐个生成刀路；同心重复圆不会重复生成。
  - 既无内部圆也不是圆拟合多段线的形状仍提示“没有发现内部孔，跳过。”。
- ✅ **局部变量未完整声明，动态作用域污染**（2026-12-30 已修复）：`route-of-hole2shape:route`
  局部变量表已补齐 `ent-shape1`、`new-pts`、`new-convexity`、`O`、`i`；同时为
  `show-clockwise` 的循环变量 `x` 与 `bianbie` 的 `ent%` 补充局部声明；`offset-shape` /
  `config` / `input-offset` 等函数现有局部变量表已覆盖全部赋值符号。函数签名与调用方式不变。
- **配置颜色与实际刀路颜色不一致**：`route` 创建刀路多段线时颜色组码固定写 `62 222`，
  没有使用 `ROUTE-OF-HOLE2SHAPE:color`（默认 200）；该配置目前只在 `layer:make` 建层时生效，
  且图层已存在时建层颜色未必更新。README 描述“新建刀路线颜色”与实现不符。

### P2

- **闭合标志判断过窄**：`offset-shape` 与 `route` 用 `(= 1 (entity:getdxf ent 70))` 判断闭合，
  未用按位与；带其它标志位（如 129 等）的闭合多段线会被误判为未闭合。
- **非闭合多段线不执行偏移**：`offset-shape` 对 `(= 0 closed?)` 的分支直接
  `vla-copy` 原图元，忽略 `offset` 配置；手动刀路选开放多段线时刀路始终贴合原线。
- **刀路算法边界依赖复杂曲线计算**：最近点落在弧段内时通过 `curve:bulge2O` / `curve:O2bulge`
  重算凸度，凹弧、自交、多段线首尾点重复、最近点恰在顶点/弧端点等边界依赖 `curve:*` 实现，
  缺少自动化回归；`closeto?` 为 `T` 时最近点为曲线任意点，`nil` 时为顶点，两条路径差异较大。
- **`last` 语义依赖运行时**：源码多处用 `(last ent-pts)` / `(last convexity)` 取末元素；
  在本仓库 @lisp 运行时返回元素本身（见 `AGENTS.md`），若迁移到标准 AutoLISP（返回末 cons）
  会需要改为 `(car (reverse ...))`。
- **圆转多段线与分色细节**：
  - `c2pl` 在 `c2pl-vertex < 2` 时静默把配置重置为 4 后继续，不提示用户；
    转换后无条件 `entdel` 全部选中的圆，即使个别转换失败也会删除源圆；转换后不再保留精确圆弧。
  - `bianbie` 按类型把圆染成 1 号色、多段线染成 2 号色，颜色不可配置，且会修改选择集内所有
    多段线/圆（不限图层）；函数名大小写与菜单项「PL圆分色」不统一，缺少 docstring。
- **删除刀路缺少确认与范围控制**：`remove-route` 删除配置图层（默认 `BBB`）上全部
  `LWPOLYLINE`，不区分是否为本程序生成，也无确认提示；帮助文案写“框选”但实际是普通 `ssget` 全选。
- **`show-clockwise` 未接入**：`route-of-hole2shape:show-clockwise` 保留在源码中但菜单注册已注释，
  README 未说明；颜色固定写 1/2，和 `*show-clockwise*` 开关逻辑处于半成品状态。
- **配置对话框文案复用**：`config` 与 `input-offset` 的 docstring 都是“工程管理基本信息”，
  与实际功能不符；`input-offset` 直接复用 `ui:input` 配置表单，取消时返回值未判断。
- **文档残留 TODO**：`readme.org` 中“闭合线转多段线”（多条直线/弧/短多段线连成闭合图形后转
  LWPOLYLINE）仍为 TODO，尚未实现；包内无 `test.lsp`，纯函数与曲线逻辑均未拆分，只能靠
  CAD 手工测试回归。

## 扩展点

| 优先级 | 扩展点 | 落点 | 说明 |
|---|---|---|---|
| P1 | AI/无交互入口 ✅ | `route-of-hole2shape.lsp` + `README.md` | 新增 `route-of-hole2shape:ai-route`（接收孔心点、多段线 ename、方向、偏移、最近点模式，返回刀路 ename 或 nil，不弹框、不 `princ` 交互）与 `ai-auto`（接收形状列表与孔列表，逐个生成并返回结果表）；补齐 docstring 示例与 README「AI 调用」表 |
| P1 | 错误恢复与取消保护 ✅ | `route-of-hole2shape.lsp` | 已完成：新增 `input-cancel` 捕获取消/ESC 错误，所有交互入口对 `entsel`/`getpoint`/`ssget`/`ui:input` 的取消或空选择提示后返回；`menu-route`/`route` 用 `@:with-state` 保证 OSMODE 恢复，`route` 异常时清理临时偏移多段线与半成品刀路并返回 nil |
| P1 | 配置键过滤兼容化 ✅ | `route-of-hole2shape.lsp` | 已完成：新增 `config-key-prefix-p` 用 `strcase` + `substr` 前缀比较替换 `config` 中的 `wcmatch`，`input-offset` 改用 `=` + `strcase` 精确匹配；消除 CAD 方言差异，保持现有配置键与默认值兼容 |
| P1 | 多孔与更多边界类型 ✅ | `route-of-hole2shape.lsp` | 已完成：`auto` 用 `ssget "WP"` 收集形状内部全部 CIRCLE，按孔心去重后逐个生成刀路；新增 `closed-p` 用 `(logand 1 flag)` 判断闭合（修正带其它标志位多段线被漏选）；新增 `polyline->lwpolyline` 将旧式 POLYLINE 临时转换为 LWPOLYLINE，`auto`/`ai-auto`/`route` 均可处理旧式 POLYLINE |
| P1 | 局部变量清理 ✅ | `route-of-hole2shape.lsp` | 已完成：为 `route` 补齐 `ent-shape1`/`new-pts`/`new-convexity`/`O`/`i` 局部声明，并补充 `show-clockwise`/`bianbie` 循环变量局部化；`offset-shape`/`config`/`input-offset` 已核对无遗漏，保持函数签名和调用方式不变 |
| P2 | 颜色配置一致化 | `route-of-hole2shape.lsp` | 刀路图元颜色改为读取 `ROUTE-OF-HOLE2SHAPE:color`（或明确文档说明固定 222 与图层颜色策略），保持旧配置默认值可用 |
| P2 | 开放多段线偏移 | `route-of-hole2shape.lsp` | `offset-shape` 对非闭合多段线也按方向/偏移执行 `vla-Offset`，并处理偏移失败返回 nil 的降级提示 |
| P2 | 闭合线转多段线 | 新函数 / `route-of-hole2shape.lsp` | 实现 `readme.org` 的 TODO：把首尾相接的 LINE/ARC/LWPOLYLINE 合并为一条闭合 LWPOLYLINE，可先做选择集校验与端点容差合并 |
| P2 | 删除/分色可控化 | `route-of-hole2shape.lsp` | 删除刀路增加确认或仅删除本程序标记的图层/扩展数据；`bianbie` 颜色配置化并统一函数名大小写（保留旧大写符号兼容别名） |
| P2 | 纯逻辑自测 | 新增 `test.lsp`（不加入 `:FILES`） | 抽出凸度/最近点/闭合标志/配置键过滤等纯逻辑函数，参考 `at-cnc/test.lsp` 提供 `(route-of-hole2shape:test-run)`，返回 T/nil |

## 测试说明

### 1. 静态检查（离线，必跑，0 error 为底线）

```bash
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file route-of-hole2shape/route-of-hole2shape.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

包级审计可选：`python3 scripts/audit_packages.py`（不改 `pkg.lsp` 时无需重新生成 catalog）。

### 2. CAD 手工功能测试（必须新建临时图纸，测完关闭且不保存）

1. 新建临时图纸，绘制一条闭合 LWPOLYLINE（如矩形 200×120）和一个位于其内部的 CIRCLE（如半径 10）。
2. 执行菜单「孔到边刀路 > 设置」或 `(route-of-hole2shape:config)`，确认可修改
   `route-of-hole2shape:offset` / `layer` / `color` / `c2pl-vertex` 并保存生效。
3. 手动刀路：执行 `(route-of-hole2shape:menu-route)`，先选圆再点选多段线，按提示选择
   顺时针/逆时针并输入偏移量，检查在配置图层生成闭合刀路且从孔心连到边界最近点；
   取消任意一步（ESC/空选择）不应产生残缺图元或报未处理错误。
4. 自动刀路：执行 `(route-of-hole2shape:auto)`，选择方向和偏移量后框选闭合多段线，应识别
   内部全部圆孔并逐个生成刀路（同心圆按孔心去重）；再测试“圆拟合的 LWPOLYLINE（无内部圆）”
   应从圆心生成自身刀路；旧式 POLYLINE 闭合边界也应能参与生成（临时转换为 LWPOLYLINE）。
5. 圆变 PL 线：画若干 CIRCLE，执行 `(route-of-hole2shape:c2pl)`，检查生成顶点数为配置值的
   LWPOLYLINE 且原圆被删除；`c2pl-vertex` 设为 1 再执行会被重置为 4。
6. 删除刀路与分色：执行 `(route-of-hole2shape:remove-route)` 应删除配置图层上的 LWPOLYLINE；
   执行 `(route-of-hole2shape:bianbie)` 应把选中圆染红（1）、多段线染黄（2）。
7. 测试后关闭临时图纸且不保存，避免影响用户图纸与配置。

### 3. 无交互/真机 MCP（可选）

若需在真机验证，先用 MCP `new_document` 新建临时文档，再通过 `eval_lisp_with_result` 调用
`route-of-hole2shape:route` 或菜单入口；由于当前无 `ai-*` 入口，涉及 `entsel`/`getpoint`/
`ssget`/`ui:confirm` 的命令会等待输入，不要直接经 MCP 调用交互入口。测试后 `close_dwg` 不保存。

### 4. 已验证 / 未验证范围

- 本次（2026-12-29）为 P2 文档补充，仅修改 `PLAN.md` 与 `README.md`，未改动 `.lsp` 逻辑；
  静态 lint 与 `git diff --check` 已通过，未进行真机 CAD 交互回归。
- 包内暂无自动化测试；`route-of-hole2shape:route` 实际生成结果、弧段凸度修正、偏移方向、
  多孔形状及圆变 PL 线的边界行为需按第 2 节在临时图纸中回归验证。
- 2026-12-30 P1 配置键过滤兼容化：`atlisp-lint --only-errors`（0 error）与 `git diff --check` 通过；
  配置过滤改为纯字符串前缀/精确比较，未在 ZWCAD 与 AutoCAD 真机分别回归配置对话框。
- 2026-12-30 P1 局部变量清理：补齐 `route`（及 `show-clockwise`/`bianbie`）遗漏的局部变量声明，
  静态扫描确认全部顶层函数不再有未声明赋值符号；`atlisp-lint --only-errors`（0 error）与
  `git diff --check` 通过。纯作用域清理，不改变函数签名与运行逻辑，未额外真机回归。
- 2026-12-29 P1 错误恢复与取消保护：`atlisp-lint --only-errors`（0 error）与 `git diff --check` 通过；
  尝试真机 MCP `new_document` 两次均返回“应用程序正在使用中”，未执行 CAD 交互回归，取消/异常恢复
  行为仍按第 2 节在临时图纸中验证。

## 待办

- [x] ✅ P1 新增 AI/无交互入口：在 `route-of-hole2shape.lsp` 实现 `route-of-hole2shape:ai-route`（孔心点 + 多段线 ename + 方向/偏移/最近点模式，返回刀路 ename 或 nil，偏移参数生效）与 `route-of-hole2shape:ai-auto`（形状列表 + 孔 ename/点列表，逐孔生成并返回刀路 ename 列表，圆拟合多段线无孔时从圆心生成），补充 docstring 示例与 `README.md`「AI 调用」表；`route` 返回生成的刀路 ename，`offset-shape` 支持传入偏移量并保持旧调用兼容。（2026-12-29 完成）
- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。（2026-12-29 完成：基于 `route-of-hole2shape.lsp` / `readme.org` 现状补充 P1/P2 已知问题、扩展点表与静态检查/CAD 手工测试/验证范围说明；同步在 `README.md` 增加「已知限制」与「测试与验证」章节，未改动接口契约）
- [x] ✅ P1 错误恢复与取消保护：新增 `route-of-hole2shape:input-cancel` 统一处理交互取消/ESC，所有交互入口对 `entsel`/`getpoint`/`ssget`/`ui:input` 的空值或取消提示并安全返回；`menu-route` 与 `route` 用 `@:with-state` 恢复 OSMODE，`route` 捕获异常并清理临时偏移多段线/半成品刀路，失败返回 nil。（2026-12-29 完成）
- [x] ✅ P1 配置键过滤兼容化：新增 `route-of-hole2shape:config-key-prefix-p`，用 `strcase` + `substr` 前缀比较替换 `config` 的 `wcmatch` 单字符串过滤；`input-offset` 改用 `=` + `strcase` 精确匹配 `ROUTE-OF-HOLE2SHAPE:OFFSET`；保持现有配置键、默认值与函数签名兼容，消除 ZWCAD/AutoCAD 的 `wcmatch` 方言差异。（2026-12-30 完成）
- [x] ✅ P1 多孔与更多边界类型：`auto` 收集形状内部全部 CIRCLE 并按孔心去重、逐孔生成刀路；新增 `route-of-hole2shape:closed-p` 按位 `(logand 1 flag)` 判断闭合；新增 `route-of-hole2shape:polyline->lwpolyline` 支持旧式 POLYLINE 临时转换，`auto`/`ai-auto`/`route` 均可处理；补充 docstring 与测试说明。（2026-12-30 完成）
- [x] ✅ P1 局部变量清理：`route-of-hole2shape:route` 局部变量表补齐 `ent-shape1`、`new-pts`、`new-convexity`、`O`、`i`；`show-clockwise` 局部化 `x`，`bianbie` 局部化 `ent%`；核对 `offset-shape`、`config`、`input-offset` 等函数赋值符号均已局部声明，保持函数签名与调用兼容。（2026-12-30 完成）
