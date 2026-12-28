# at-cnc 功能扩展计划

> @CNC 测试版。CAD 曲线（lwpolyline/circle）生成 G 代码，用于 CNC 数控加工（含 U 轴曲面加工、扩孔/磨孔、SYNTEK 系统适配）。24 项配置，支持 Candle 后处理。

## 1. 概览
- 版本 0.1.9 / 分类 机械 / 依赖 base / 自研
- 规模：at-cnc.lsp 约 540 行 14 个函数 + refer.lsp（旧版 gen-gcodeb，未打包）+ 示例 u.nc
- 流程：选曲线 → 先圆后曲/半径升序排序 → 刀具偏移(r/2) → 逐曲线 lwpl2gcode/circle2gcode（进刀、扩孔 k-times、磨孔 rub-times）→ 归零 M30 → 写 @cnc.nc

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| at-cnc::setup | at-cnc.lsp:41 | 配置对话框（24 项：units 精度/r 刀径/f 进给/主轴/U 轴/扩孔/磨孔/冲程/SYNTEK…） |
| at-cnc::n2s | :46 | 数字按 units 转字符串（老设备要求带小数点） |
| at-cnc::motor-on/off | :53/:56 | M3 S / M5 |
| at-cnc::umotor-on/off | :59/:62 | M13 S / M15（U 轴） |
| at-cnc::open-candle | :65 | 用 Candle 打开 nc 文件（路径记忆） |
| at-cnc::explorer | :77 | 打开 NC 库文件夹 |
| at-cnc::remove-route | :87 | 删除 CNC_ROUTE 层刀路图元 |
| at-cnc::lwpl2gcode | :96 | 多段线→G 代码（149 行：段遍历、冲程、扩孔、磨孔） |
| at-cnc::circle2gcode | :245 | 圆→G 代码（171 行：整圆/弧、U 轴展开、pre-circle-r 关联） |
| at-cnc::gen-gcode | :416 | 主流程：建层→排序→基准点→初始化→逐曲线→归零→文件落盘 |
| at-cnc:gen-gcodeb | refer.lsp:1 | 旧版交互式生成（换刀 H 交互、双文件 dnmb.cnc 背刀），未入 :FILES |

## 3. 新功能（NEW）
- **F1 多刀路/多遍加工（P1）**：单次走刀 → 粗精多遍（每遍吃刀量配置），生成多段刀路 + 刀具表（T 号/直径/数量）。
- **F2 刀具库（P1）**：刀具参数（号/径/转速/进给/补偿）配置化列表，加工时按曲线自动选刀（现单一 r 全局刀）。
- **F3 后处理器选择（P2）✅**：已抽象 `@cnc::post` 配置（`auto`/`syntek`/`generic`/`candle`，默认 `auto` 兼容旧 `syntek` 0/1 开关）；`at-cnc:*posts*` 注册表 + `at-cnc::post-resolve/post-name/post-spec/post-get` 分发 G 代码头部、抬刀/退刀高度、U 轴进刀方式与冲程指令，见 README「后处理器」。
- **F4 加工预览（P2）✅**：已实现——生成 NC 前写入临时文件并估算路径长/加工时长（`at-cnc::gcode-stats` / `format-duration`），用 `ui:dyndraw` 动态预览 G01/G02/G03 刀路（`gcode-preview-ents` / `preview-gcode`），确认后才落盘 `@cnc.nc`，可用 `@cnc::preview=0` 关闭；见 README「加工预览」。
- **F5 曲面 U 轴完整支持（P2）✅**：在 circle2gcode 的 U 轴展开（kthickness/u 参数）基础上补齐斜面/鼓面加工——新增 `at-cnc::surface-mode/surface-z/surface-samples/surface-resample/surface-entity-points/surface-sample/surface-path-lines/surface-profile-gcode/surface-default-gcode/surface2gcode`，支持 at-3d 3D 多段线/点表按水平长度采样、SLOPE 线性与 DOME 半椭圆高度、U 轴（X/Y/Z/U）与无 U 轴（X/Y/Z）两种刀路输出；见 README「曲面 U 轴加工（F5）」。
- **F6 多文件输出（P3）**：按曲线分组输出多个 nc（配合 batch 加工），现单文件 @cnc.nc 覆盖。

## 4. 改进（IMPROVE）
- **I1 文件名固定覆盖（P1）**：gen-gcode 每次生成带时间戳文件再复制覆盖 `@cnc.nc`——历史文件保留但 open-candle/explorer 只认 @cnc.nc；补"打开最近生成文件"列表。
- **I2 冲程逻辑说明（P2）**：chopping/chopping-pause 配置存在，lwpl2gcode 内实现；补注释与文档（readme.org 未覆盖全部 24 项配置）。
- **I3 refer.lsp 清理（P1）**：gen-gcodeb 未打包但留在包内，且 :21 `stno` 在 H 换刀路径先引用后赋值（首刀 H 时报错）；决定保留（修复+入 :FILES）或删除。
- **I4 排序比较函数（P1）**：gen-gcode :436 的 vl-sort 比较函数对"LWPOLYLINE vs LWPOLYLINE"返回 t（恒真），同类型排序不稳定；修正为 nil。
- **I5 基准点选择（P2）**：pt-base 用 pickset:getbox 外扩 5+r 取角点，未让用户确认；加 getpoint 复核选项。

## 5. 重构（REFACTOR）
- **R1 进刀/抬刀原语（P1）**：lwpl2gcode 与 circle2gcode 各 150+ 行，进刀(M03 前 Z30/Z5)、退刀、扩孔循环高度重复 → 提取 `(at-cnc::approach pt)`/`(at-cnc::retract)`/`(at-cnc::enlarge r times)` 原语，两函数降到 ~60 行。
- **R2 G 代码构建器（P2）✅**：已实现——散落的 `write-line` 改为内部缓冲列表（`at-cnc:*gcode-buf*`）+ 一次性写盘；`(at-cnc::gc str)` 追加、`(at-cnc::gc-reset)` 清空、`(at-cnc::gc-lines)` 取行、`(at-cnc::emit filename)` 输出；F4 预览直接读取缓冲行，见 README「代码构建器」。
- **R3 双命名空间（P2）**：`(defpackage :@cnc)` 与 `:at-cnc` 并存，函数名 `at-cnc::`（双冒号）与 @:get-config '@cnc:: 混用；统一为 at-cnc: 前缀 + 单命名空间（配置键名同步迁移，需兼容旧配置）。

## 6. lib 协同
- 复用：`curve:get-points`/`curve:length`、`datetime:current-time`（已用）、`string:*`
- 跨包：al-plate（铝板展开→下料）、route-of-hole2shape（铣削刀路）同属加工类，"轮廓→刀路→G 代码"管线可统一设计

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I4 排序修正 | P1 | 0.3h | 现隐性 bug |
| I3 refer 清理 | P1 | 0.5h | — |
| R1 原语提取 | P1 | 2h | — |
| F1 多遍加工 | P1 | 3h | — |
| F2 刀具库 | P1 | 3h | — |
| I1 历史文件 | P1 | 1h | — |
| R2 构建器 | P2 | 1.5h | ✅ 2026-12-28 F4/F6 前置 |
| F3 后处理器 | P2 | 2h | ✅ 2026-12-28 |
| F4 预览 | P2 | 2h | ✅ 2026-12-28 |
| F5 曲面 | P2 | 4h | ✅ 2026-12-28 斜面/鼓面采样 + U 轴刀路（依赖 at-3d 三维轮廓） |
| R3 命名空间 | P2 | 2h | 配置迁移风险 |
| F6 | P3 | 1.5h | — |

## 公众号需求：型材截面（✅ 2026-11-28）

- 新增 `profile-section.lsp`：`at-cnc:ai-profile-section` / `profile-section` / `C:XSEC`。
- 数据与绘制复用 at-structure（`ai-steel-profile-draw` / `ai-steel-profile-text`），不在 at-cnc 重复型号库。

## 链轮简化版（2026-12-08，⬜ 未 CAD 实测）

- 新增 `cnc-extra.lsp`，菜单组「CNC2」，`@cnc:ai-sprocket` + 交互入口 `sprocket`。
- 按节距 p / 齿数 n 计算分度圆 `R = p/(2*sin(pi/n))`，画齿顶圆/齿根圆与简化梯形齿。
- 为**简化版**：几何轮廓正确、参数齐全、失败返回 nil 且只 `princ` 提示；**未 CAD 实测**。
- 状态：`atlisp-lint` 0 error。

## CAD 实测（2026-12-08）

- 链轮通过（R=p/(2·sin(pi/n))，齿顶/齿根/梯形齿生成）。

## 完善（2026-12-08）

- 链轮齿形改为 6 点轮廓（齿根-斜齿面-齿顶平台）并在分度圆节点增加滚子座圆；19 齿实测生成 3 圆 + 19 座 + 19 齿形。

## 补充（2026-12-08）

- 链轮 19 齿/节距 12.7/滚子 7.92 生成 41 个图元（分度圆、齿顶/根圆、齿形、滚子座）CAD 实测通过，状态提升为完整实现。

## F3 后处理器（✅ 2026-12-28）

- 新增配置 `@cnc::post`（默认 `auto`：`syntek=1`→SYNTEK，否则通用，兼容既有配置）。
- 新增后处理器注册表 `at-cnc:*posts*`（SYNTEK / GENERIC / CANDLE）与
  `at-cnc::post-resolve` / `post-name` / `post-spec` / `post-get`；
  `lwpl2gcode` / `circle2gcode` / `gen-gcode` 按后处理器输出头部初始化、
  抬刀/退刀高度、U 轴子程序与 M00 暂停、冲程 M100/M101。
- Candle 后处理器使用 GRBL 兼容头部 `G21 G90 G17` 并忽略冲程指令；通用/SYNTEK 保持原输出。
- `test.lsp` 增加后处理器解析纯逻辑用例；README 补配置与后处理器说明。

## F4 加工预览（✅ 2026-12-28）

- 新增配置 `@cnc::preview`（默认 1）：生成 NC 前预览刀路与预计加工时长，置 0 仅输出估算信息不交互预览。
- 新增纯逻辑估算 `at-cnc::gcode-segments` / `at-cnc::gcode-stats` / `at-cnc::format-duration`：
  解析 G 代码 `G00/G01/G02/G03/X/Y/I/J/R/F`，按各段进给计算切削路径长度（mm，不含 G00/Z 位移）
  与加工时间（秒，格式化为 `HH:MM:SS`）。
- 新增 `at-cnc::gcode-preview-ents` / `at-cnc::preview-gcode`：把切削段转为临时 LINE/ARC/CIRCLE，
  交给 `ui:dyndraw` 动态显示，预览结束清理临时图元；取消返回 nil。
- `gen-gcode` 改为先写临时文件→估算并预览→确认后写入带时间戳 NC 并覆盖 `@cnc.nc`；
  取消生成时不写出 NC 文件，既有输出契约与后处理器逻辑保持不变。
- `test.lsp` 补 F4 路径长/圆弧/时长格式纯逻辑用例；README 补配置与加工预览说明。

## R2 G 代码构建器（✅ 2026-12-28）

- 新增内部缓冲区 `at-cnc:*gcode-buf*` 与 `at-cnc::gc` / `at-cnc::gc-reset` /
  `at-cnc::gc-lines` / `at-cnc::emit`：`lwpl2gcode`、`circle2gcode`、`motor-on/off`、
  `umotor-on/off` 及 `gen-gcode` 的全部 `write-line` 改为缓冲追加，输出时一次性写盘。
- `at-cnc::emit filename` 一次打开/写入/关闭文件并返回写入行数；`filename` 为 nil 且
  `fp-cnc` 为已打开句柄时兼容写入该句柄。
- `gen-gcode` 不再先写临时文件再回读：F4 估算与预览直接读取缓冲行，确认后一次性
  写入带时间戳 NC 并覆盖 `@cnc.nc`；取消时不写出任何文件，保持既有输出契约。
- `test.lsp` 增加缓冲追加/顺序/重置/emit 往返纯逻辑用例；README 补代码构建器说明。

## F5 曲面 U 轴（✅ 2026-12-28）

- 配置项：`@cnc::surface-samples`（默认 24，轮廓采样段数）、`@cnc::surface-height`（默认 5.0，曲面高度 mm）。
- 纯逻辑采样：`at-cnc::surface-z` / `at-cnc::surface-samples` 实现斜面（SLOPE，线性）与
  鼓面（DOME，半椭圆）高度采样；`at-cnc::surface-resample` 将三维轮廓点表按水平投影长度
  等距重采样，兼容 `at-3d` 按长度分配高差生成的 3D 多段线。
- 图元采样：`at-cnc::surface-entity-points` / `at-cnc::surface-sample` 支持 LINE / 3D POLYLINE /
  LWPOLYLINE / CIRCLE / ARC，失败返回 nil（只 `princ`/静默，不阻塞）。
- U 轴刀路：`at-cnc::surface-path-lines` / `at-cnc::surface-profile-gcode` /
  `at-cnc::surface-default-gcode`（读取当前配置）生成 G01 行表，
  `@cnc::U-axis=1` 时输出 `X/Y/Z/U`（Z 保持切削深度、U 跟随曲面高度），否则高度折算到 Z；
  `at-cnc::surface2gcode` 将点表或三维轮廓图元写入 R2 缓冲区并输出定位/退刀行。
- 依赖：`pkg.lsp` 声明 `:REQUIRED "at-3d"`（三维轮廓来源）；`test.lsp` 补斜面/鼓面高度、
  重采样、U 轴/无 U 轴刀路与缓冲区用例；README 补配置与「曲面 U 轴加工（F5）」说明。
