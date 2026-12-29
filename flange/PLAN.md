# flange PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.9。
- 包内 `.lsp`：2 个，函数 2 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：法兰平面绘图工具。`flange.lsp` 注册菜单「法兰工具 → 绘制法兰」，
  从 `data.lst` 读取型号与尺寸参数，绘制外圆、内孔及螺栓孔并打包为
  `Flange-DN<DN>` 块。
- 菜单：`(@:add-menu "法兰工具" "绘制法兰" "(flange:draw)")`。
- 依赖：`base`（`entity:make-circle` / `entity:putdxf` / `entity:block` /
  `block:insert`、`string:to-list`、`ui:select`、`@:package-path`、`push-var` / `pop-var`）。
- 资源：`data.lst`（选型表，制表符分隔，`#` 开头为注释行；每行含型号、
  DN 及两组法兰尺寸列，当前只读取第一组）。
- 无独立测试文件，无 AI 无交互入口。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `flange.lsp` / `data.lst` / `pkg.lsp` 现状在本文件补齐「已知问题」
  「扩展点」「测试说明」三节，并在 `README.md` 增加限制与验证说明。

## 已知问题

### P0
- （暂无）

### P1
- **数据文件句柄未关闭**：`flange:draw` 用 `(open ... "r")` 打开
  `data.lst` 后只读取到 EOF，从未调用 `(close fp)`，长时间/多次调用会泄漏
  文件句柄。应改为读取后 `close`（或用 `with-open-file` / 局部函数封装）。
- **取消选择会继续执行**：`ui:select` 返回 nil（用户取消）时
  `(assoc nil paras)` 得到 nil，代码仍继续 `getpoint` 并调用 `flange:make`，
  最终传入 nil 参数报错；`getpoint` 取消（返回 nil）同样未判断。两处都应
  在 nil 时直接 `princ` 提示并返回。
- **`data.lst` 缺失时静默无反馈**：`findfile` 找不到数据表时直接跳过整个
  `if`，用户点击菜单后没有任何提示；应 `princ`/`@:prompt` 说明原因。
- **只读取第一组压力等级尺寸**：`data.lst` 每行在 DN 之后实际有 12 列尺寸
  （两组：法兰外径、螺栓孔距、螺栓直径、螺栓孔数、法兰厚度 × 2），
  `flange:draw` 仅取前 5 个尺寸参数，第二组被忽略，用户无法选择压力等级。
- **块名仅按 DN 区分**：`flange:make` 以 `Flange-DN<DN>` 作为块名，若同名块
  已存在则直接 `block:insert`，忽略本次传入的 `Dw/Dd/Ds/n/t1`；不同压力等级
  同 DN 或修改尺寸后会静默复用旧块。
- **全局变量污染**：`flange:draw` 未声明局部变量表，`paras` / `fp` /
  `str-l` / `para` / `pt-c` 直接写入全局；`flange:make` 的 `ang` 也未在
  `defun` 局部表声明，会在文档命名空间留下全局符号。
- **无错误恢复保护**：`flange:make` 用 `push-var nil` 保存系统变量并
  `(setvar "osmode" 0)`，但没有 `*error*` / `@:with-state` 兜底；绘图过程中
  出错或被中断时可能无法执行 `pop-var`，OSMODE 残留为 0。

### P2
- **参数校验缺失**：`flange:make` 未校验 `n`（`n=0` 时 `(/ (* 2 pi) n)` 除零）、
  尺寸正负及数值类型；异常输入可能导致报错或生成退化图形。
- **块插入固定参数**：已有块插入时固定 `rotation=0`、`scale=1`，不支持旋转/
  比例；`flange:make` 也没有图层/颜色选项。
- **仅二维平面表达**：通过 DXF 39（厚度 `t1`）设置标高，但只生成圆与块，
  无中心线、螺栓孔分布圆、三维实体或标注；`t1` 实际仅体现为图元厚度。
- **数据表解析脆弱**：按单字符 `(substr str-l 1 1)` 判断注释、未跳过空行；
  依赖制表符分隔；型号经 `read` 转符号再 `vl-symbol-name` 截取 DN，
  对含空格或特殊字符的型号不可靠。
- **无返回值和 docstring 规范**：`flange:make` 仅有一行参数说明，未说明
  返回值与示例；`flange:draw` 无 docstring，且两者均无明确返回值（成功/失败
  调用方无法判断）。
- **无 AI 无交互入口**：仅提供 `flange:draw`（`ui:select` + `getpoint`），
  agent 通过 MCP 调用会阻塞等待输入；缺少 `flange:ai-*` 类形参入口。
- **README 与数据表型号写法不一致**：README 规格列写 `1-1/4`、`3-1/2` 等，
  `data.lst` 中实际为 `11/4`、`31/2`；数据表每组行的第二组尺寸未在 README 说明。
- **无自动测试**：包内没有纯逻辑测试文件，只能静态 lint 与 CAD 手工验证。

## 扩展点

- **P1 稳定的数据读取函数**：抽出 `flange:read-data (path)`，返回按行解析的
  参数表（跳过 `#` 注释与空行、按空白/制表符切分、`close` 文件句柄），
  供 `flange:draw`、AI 入口和测试复用；缺失文件返回 nil。
- **P1 选择/取消流程保护**：`flange:draw` 补局部变量表、`ui:select` 与
  `getpoint` 的 nil 判断、文件打开/关闭配对，并用 `@:with-state`（见
  `base/state.lsp`）或在 `*error*` 中 `pop-var` 保护 OSMODE。
- **P1 压力等级与块键**：解析两组尺寸列，在 `ui:select` 选择型号后允许再选
  压力等级；块名纳入压力等级或尺寸参数（或每次按当前参数重定义块），
  避免同 DN 不同尺寸复用错误块。
- **P2 参数校验与接口返回**：`flange:make` 校验 `n>=1`、正尺寸，返回创建的
  块/实体 ename 或 nil；补全 docstring（参数含义、返回值、示例调用），
  保持参数顺序 `(pt-c DN Dw Dd Ds n t1)` 兼容。
- **P2 AI 无交互入口**：按 AGENTS.md「AI 调用约定」新增
  `flange:ai-make (pt-c DN Dw Dd Ds n t1)`（直接绘制并返回结果，不弹框）与
  `flange:ai-draw-by-spec (spec pt-c)`（按型号查表绘制，失败返回 nil 且只
  `princ` 提示）；同步 README「AI 调用」表并更新能力注册中心。
- **P2 图形增强**：可选绘制中心线/螺栓分布圆、支持旋转与比例、按参数生成
  动态块属性；如需三维可基于 `t1` 拉伸为实体（需评估依赖与 CAD 兼容性）。
- **P2 纯逻辑自测**：参考 `at-math/test.lsp`、`at-cnc/test.lsp`，新增
  `flange/test.lsp`（不打包或按约定由 `:FILES` 决定），覆盖数据表解析（注释/
  空行/两组尺寸、行数）、型号到 DN 的换算、螺栓孔角度步进与合法性校验等
  纯函数；在 CAD 中用 `(load "flange/test.lsp")` 后调用测试入口返回 T/nil。

## 测试说明

### 静态检查（离线，必做）
- 单文件 lint：
  `node ../atlisp-lint/bin/atlisp-lint --file flange/flange.lsp --only-errors`
  （要求 0 error）。
- 整包/仓库检查：在 packages 目录执行 `./validate-all.sh flange` 或
  `make audit`、`python3 scripts/gen_capability_registry.py --check`、
  `git -c core.whitespace=cr-at-eol diff --check`。
- 确认编码为 UTF-8、`pkg.lsp` 的 `:FILES` 与实际文件一致、`data.lst`
  列为制表符分隔。

### CAD 手工验证（涉及绘图逻辑或资源时必做）
1. 新建临时图纸，安装/加载 `flange` 包（`(@:package-install "flange")` 或
   `(@:load-package "flange")`），确认菜单「法兰工具 → 绘制法兰」出现。
2. 运行 `flange:draw`，选择规格（如 `2`，数据表首组参数应为 DN50、外径
   165、螺栓孔距 125、螺栓直径 18、孔数 4、厚度 20），在绘图区点选中心点。
3. 检查图形：外圆半径 `Dw/2`、内圆半径 `DN/2`、螺栓孔半径 `Ds/2` 且均匀
   分布在半径 `Dd/2` 的圆周上（首孔位于 +X 方向），图元厚度（DXF 39）为 `t1`；
   `BLOCK` 表中应出现 `Flange-DN50`。
4. 再次对同一 DN 执行绘制，应直接插入已有块而非重复创建块定义。
5. 测试边界/取消：在 `ui:select` 和 `getpoint` 处按 Esc，应无错误中断并
   回到命令行（当前版本需记录实际行为，修复 P1 后应无残留全局变量/files）。
6. 测试数据文件缺失场景（临时移走 `data.lst`）应有提示而非静默无反应。

### MCP/真机（可选）
- 可用临时文档调用 `eval_lisp_with_result` 执行 `(flange:make '(0 0 0) 50 165 125 18 4 20)`，
  检查返回/块表与图元数量；测试后关闭临时文档且不保存。
- 当前无自动化 CAD 测试脚本；引入 `flange/test.lsp` 后，纯逻辑部分可在
  CAD 中直接 `(load "flange/test.lsp")` 并运行测试函数验证。
