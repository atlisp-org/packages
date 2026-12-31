# at-wsad PLAN

> 分层：core
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.3。
- 包内 `.lsp`：2 个（`at-wsad.lsp` 及其菜单/函数，无独立子模块），函数 5 个，AI 入口 0 个。
- 分层：core；PLAN 覆盖要求：完整。
- 依赖：`at-pm`（进而依赖 `base` / 公共函数库），块插入使用 `block:insert`
  （签名 `(block:insert blkname path pt ang scale)`）。
- 资源：`readme-wsad.dwg`、`example-wsad-plan.dwg`、`example-wsad-system.dwg`、
  `example-wsad-legend.dwg`、`example-wsad-detail.dwg`，均通过
  `(strcat @::*prefix* "packages/at-wsad/")` 定位。
- 菜单：`@给排水` 下 5 项（说明/图例/平面样例/系统样例/详图样例），
  命令均先调用 `(@:help ...)` 再 `getpoint` 选插入点。

## 待办

- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明。
  - 已完成：在 PLAN.md 增补「已知问题」「扩展点」「测试说明」三节，基于
    `at-wsad.lsp` / `pkg.lsp` / 公共 `block:insert` 实现整理；同步修正
    `@wsad:draw-detail-example` 的帮助文案（原误写为“插入给排水图例样例”）。

## 已知问题

### P0
- （暂无）

### P1
- **无 AI 无交互入口**：5 个命令都通过 `getpoint` / `@:help` 交互，agent 或脚本
  无法无交互调用；应补充 `@wsad:ai-insert-* (pt scale)` 类入口（见扩展点）。
- **取消选点未防护**：`getpoint` 返回 nil 时仍会调用 `block:insert`，可能进入
  `point:to-ax` / `vla-insertblock` 并报参数错误；应在取点后判断 nil 并直接返回。
- **资源路径硬编码**：`findfile` 与 `block:insert` 均拼接
  `(strcat @::*prefix* "packages/at-wsad/")`，依赖安装目录布局；若包被移动到
  其他目录或 `@::*prefix*` 未初始化会找不到资源并静默不插入。可改用
  `(findfile "readme-wsad.dwg")` + 包目录解析。
- **资源缺失无提示**：`findfile` 失败分支没有 `princ` 提示，用户点击菜单后无反馈。
- **默认依赖未显式加载**：源码未 `require 'block:*`，只在安装 `at-pm`/`base`
  后由内核提供 `block:insert`；单独加载 `at-wsad.lsp` 时可能缺函数定义。
- **说明块炸开行为**：`@wsad:draw-readme` 插入后立即 `vla-explode` 并删除块参照，
  炸开后图块属性变为普通文字/图元，无法再通过块属性编辑；如需保留可编辑块应提供
  不炸开选项。

### P2
- **全局变量泄漏**：`readme-wsad`（`@wsad:draw-readme`）与 `example-plan-wsad`
  （`@wsad:draw-plan-example`）在 `setq` 时未声明为局部变量，会污染全局命名空间；
  且 `example-plan-wsad` 赋值后未使用。应按 AutoLISP 局部变量表写法改为
  `(defun f (/ var) ...)`，或直接不保存返回值。
- **样式/冗余告警**：`atlisp-lint` 报告 42 条警告（mixed_indent、冗余 `progn`、
  未声明局部变量），不影响运行但建议逐步清理；本次仅修正
  `@wsad:draw-detail-example` 的复制粘贴帮助文案。
- **图块名称与资源固定**：块名与文件名一一对应（如 `example-wsad-plan` ↔
  `example-wsad-plan.dwg`），未做冲突处理；同名块已存在时 `block:insert`
  直接复用块定义，不会更新库中图形。
- **比例固定 1:1**：5 个入口均硬编码 `ang=0, scale=1`，无法按图纸比例插入。

## 扩展点

- **AI 入口**（按 `packages/AGENTS.md` 约定）：新增
  `@wsad:ai-insert (kind pt scale)` 或每类独立 `@wsad:ai-insert-plan (pt scale)` /
  `ai-insert-system` / `ai-insert-legend` / `ai-insert-detail` / `ai-insert-readme`，
  参数全部走形参、缺省 `pt` 为 `'(0 0 0)`、`scale` 为 `1.0`，返回插入的 ename，
  失败返回 nil 并 `princ` 原因；不调用 `@:help` / `getpoint` / 模态框。
- **统一插入核心**：抽出 `@wsad:insert-resource (dwg pt ang scale explode)`，
  统一做资源存在性检查、`block:insert`、可选炸开和错误提示，5 个交互命令与 AI
  入口共用，减少重复。
- **比例/角度/炸开选项**：交互命令可增加配置或第二提示，支持 1:100 等出图比例
  与旋转角度；说明块是否炸开可配置。
- **资源定位**：使用 `@::package-dir` 或 `findfile` 相对包目录解析资源，避免
  硬编码 `packages/at-wsad/`。
- **样例扩展**：给排水专业后续可增加“消防/喷淋”“卫生间大样”等样例 DWG，
  沿用 `example-wsad-*.dwg` 命名与菜单项约定；新资源须加入 `pkg.lsp` 的 `:FILES`。
- **测试入口**：如未来加入纯逻辑（路径解析、比例换算），可新增 `at-wsad/test.lsp`
  并沿用 `at-math/test.lsp` 的 `@math:test-run` 风格提供 `(@wsad:test-run)`。

## 测试说明

### 静态检查（离线，必做）
```bash
# 单文件 lint，0 error 为底线
node ../atlisp-lint/bin/atlisp-lint --file at-wsad/at-wsad.lsp --only-errors
# 全仓/单包审计（在 packages 目录执行）
python3 scripts/audit_packages.py
python3 scripts/check_package_meta.py
./validate-all.sh at-wsad
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```

### 资源完整性（离线）
确认 `pkg.lsp` 的 `:FILES` 与目录文件一致：
```bash
for f in readme-wsad.dwg example-wsad-plan.dwg example-wsad-system.dwg \
         example-wsad-legend.dwg example-wsad-detail.dwg; do
  test -f "at-wsad/$f" || echo "missing $f"
done
```
`atlisp-lint --project` 可检查跨文件引用；`pkg.lsp` 中 `:NAME` 必须与目录名
`at-wsad` 一致。

### CAD 实测（真机 / 临时图纸）
1. 新建临时文档，安装/加载包：`@I at-wsad` 或 `(@:package-install "at-wsad")`。
2. 依次执行 5 个命令（菜单 `@给排水` 或 `(@wsad:draw-*)`），每次在命令行点选
   插入点；验证：
   - `readme-wsad`：插入后已炸开，块参照本身被删除，图形位于点击点附近；
   - `example-wsad-plan/system/legend/detail`：生成对应 INSERT 块参照，
     与点击点位置一致，比例 1:1；
   - 资源存在时无报错；临时重命名/移走资源文件后执行应静默跳过（已知问题，
     修复后应给出提示）。
3. MCP 自动验证示例（需新建临时文档，测试后关闭且不保存）：
   ```lisp
   ; 检查命令/函数已加载、资源路径可见
   (list (if @wsad:draw-readme T nil)
         (findfile (strcat @::*prefix* "packages/at-wsad/example-wsad-plan.dwg")))
   ; 用 point 直接调用底层插入（交互命令本身会等 getpoint）
   (block:insert "example-wsad-plan"
                 (strcat @::*prefix* "packages/at-wsad/")
                 '(0 0 0) 0 1)
   ```
   通过 `eval_lisp_with_result` 验证返回 ename，`(entity:getdxf ename 0)` 为
   `"INSERT"`；最后 `close_dwg` 不保存。
4. 已知未覆盖：当前无自动化 CAD 测试与纯逻辑自测；`readme-wsad` 炸开后图元内容
   需人工核对。

### 回归关注点
- 改动 `at-wsad.lsp` 后至少确认 5 个菜单命令仍可用、5 个资源文件仍被 `pkg.lsp`
  收录、`block:insert` 签名未变；不要改名包目录/`:NAME`。

## CD-P1-5 机电施工图基础（2026-12-30）

- 新增 `mep.lsp`：`@wsad:ai-mep-plan` 生成给排水平面（轴网/设备/管线 + AT_MEP XDATA），`@wsad:ai-mep-system` 生成系统图+设备表，`@wsad:ai-mep-drawing` 一次生成平面+系统图/设备表并回读拓扑，`@wsad:ai-mep-topology` 回读节点/边/连接关系与设备编号，`@wsad:ai-mep-grid-check` 校验跨专业轴网一致，`@wsad:ai-mep-selftest` 自测。未实现拓扑（非 GRAPH/app 未知类型/缺失端点）在 degraded 中明确降级。
