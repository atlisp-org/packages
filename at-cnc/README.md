# at-cnc - @CNC 测试版

CAD 曲线生成 G 代码，用于 CNC 数控机床加工 CAM。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| @CNC → 生成G代码 | `(at-cnc::gen-gcode)` | 选择曲线生成 G 代码文件 |
| @CNC → 配置@CNC | `(at-cnc::setup)` | 打开配置对话框 |
| @CNC → 删除刀路 | `(at-cnc::remove-route)` | 删除生成的刀路曲线 |
| @CNC → 打开Candle | `(at-cnc::open-candle)` | 用 Candle 打开生成的 NC 文件 |
| @CNC → 打开NC库 | `(at-cnc::explorer)` | 打开 NC 文件所在文件夹 |

## 配置项

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@cnc::init` | 0 | 首行是否加载初始化指令 |
| `@cnc::units` | 0.001 | 加工精细度（最小精度，单位 mm） |
| `@cnc::r` | 6.0 | 刀具直径 |
| `@cnc::motor-speed` | 4000 | 主轴马达转速 |
| `@cnc::f` | 50 | 进给速率 |
| `@cnc::f-u` | 1.0 | U 轴进给速率 |
| `@cnc::cutter-compensation-left` | 0 | 刀具左补偿值 |
| `@cnc::cutter-compensation-right` | 0 | 刀具右补偿值 |
| `@cnc::chopping` | 0 | 工作时是否加冲程 |
| `@cnc::chopping-pause` | 10.0 | 冲程前暂停时间 |
| `@cnc::k-thickness` | 0.3 | 扩孔厚度 |
| `@cnc::k-times` | 30 | 扩孔次数 |
| `@cnc::rub-times` | 3 | 磨孔次数 |
| `@cnc::rub-f` | 300 | 磨孔进给速率 |
| `@cnc::U-axis` | 1 | 是否有 U 轴 |
| `@cnc::umotor-speed` | 800 | U 轴马达转速 |
| `@cnc::to-origin` | 1 | 完成后是否回库 |
| `@cnc::thickness` | 10.0 | 工件厚度（若曲线有厚度则采用曲线值） |
| `@cnc::layer-route` | CNC_ROUTE | 刀路曲线所在图层 |
| `@cnc::candle` | "" | Candle exe 文件路径 |
| `@cnc::nc-files` | CNC | 生成的 NC 文件路径 |
| `@cnc::syntek` | 0 | SYNTEK CE 系统（U 轴最大行程 2.0） |
| `@cnc::post` | auto | 后处理器：`auto`（自动：`syntek=1`→SYNTEK，否则通用）/ `syntek` / `generic` / `candle` |
| `@cnc::preview` | 1 | 生成 NC 前用 `ui:dyndraw` 动态预览刀路并显示估算加工时长（0 关闭） |
| `@cnc::surface-samples` | 24 | 斜面/鼓面轮廓采样分段数（曲面刀路沿轮廓的采样段数） |
| `@cnc::surface-height` | 5.0 | 斜面/鼓面相对基准面的高度差（mm） |

## 后处理器（F3）

`@cnc::post` 选择后处理器，按后处理器分发 G 代码头部、抬刀/退刀高度与 U 轴进刀方式；
`auto`（默认）保持旧配置兼容：`@cnc::syntek=1` 时用 SYNTEK，否则用通用。

| post | 头部初始化（`@cnc::init=1`） | 初始抬刀 | 退刀 | U 轴方式 | 冲程 M100/M101 |
|---|---|---|---|---|---|
| `syntek` | `G71G94G80G90G40G49G50G69` | `Z0.0` | `Z0.0` | 子程序 `M98P1111L` + M00 对刀 | 支持 |
| `generic` | `G71G94G80G90G40G49G50G69` | `Z30.0` | `Z10.0` | `G01 U...` 逐次进刀 | 支持 |
| `candle` | `G21 G90 G17` | `Z30.0` | `Z10.0` | `G01 U...`（GRBL 兼容头部） | 不支持（忽略） |

- 纯逻辑解析：`(at-cnc::post-resolve "candle" 0)` → `"CANDLE"`；`(at-cnc::post-name)` / `(at-cnc::post-spec)` 读取当前配置。
- 新增后处理器可在 `at-cnc:*posts*` 注册（字符串键 alist）。

## 加工预览（F4）

生成 NC 前先写入临时文件，按 G 代码估算切削路径长度与加工时长，再用
`ui:dyndraw` 动态显示刀路；确认后才落盘带时间戳的 NC 与 `@cnc.nc`，
取消（Esc/右键）则放弃生成。`@cnc::preview=0` 可关闭交互预览（仍输出估算信息）。

- 估算逻辑（纯函数，可离线自测）：`at-cnc::gcode-stats` 解析 `G00/G01/G02/G03`
  与 `X/Y/I/J/R/F`，返回字符串键 alist `length`（mm，不含 G00）/ `seconds` / `moves`；
  `at-cnc::format-duration` 输出 `HH:MM:SS`。
- 预览图元：`at-cnc::gcode-preview-ents` 将 G01/G02/G03 切削段转为临时 LINE/ARC/CIRCLE，
  `at-cnc::preview-gcode` 交给 `ui:dyndraw` 拖动预览并在结束后清理临时图元。
- 路径估算按各段 `F` 进给（mm/min）累加，Z/U 轴位移和 G00 快速移动不计入切削路径/时长。

## 曲面 U 轴加工（F5）

在既有圆孔 U 轴展开（`circle2gcode` 的 `kthickness`/`u` 半径递增）基础上，补齐
**斜面（SLOPE）** 与 **鼓面（DOME）** 的曲面刀路生成：
- `at-cnc::surface-z` / `at-cnc::surface-samples`：纯逻辑计算斜面线性高度、鼓面半椭圆高度，
  按 `@cnc::surface-samples` 采样为三维轮廓点 `(x y z)`。
- `at-cnc::surface-resample`：把 `at-3d` 生成的 3D 多段线/任意三维轮廓点表按水平投影长度
  等距重采样（配合 `at-3d:z-by-length` 做斜面/曲面轮廓）。
- `at-cnc::surface-entity-points` / `at-cnc::surface-sample`：读取 LINE / 3D POLYLINE /
  LWPOLYLINE / CIRCLE / ARC 并采样为轮廓点表，失败返回 nil。
- `at-cnc::surface-path-lines` / `at-cnc::surface-profile-gcode`：生成 `G01` 刀路行；
  `@cnc::U-axis=1` 时输出 `X/Y/Z/U`（Z 为切削深度、U 跟随曲面高度），
  否则输出 `X/Y/Z`（高度折算到 Z）。
- `at-cnc::surface-default-gcode`：按当前配置（`surface-samples` / `surface-height` /
  `thickness` / `f` / `U-axis`）直接生成斜面/鼓面刀路行表。
- `at-cnc::surface2gcode`：非交互入口，把点表或三维轮廓图元写入当前 G 代码缓冲区
  （配合 `at-cnc::gc-reset` / `gc-lines` / `emit` 使用），返回切削行数，失败返回 nil。

```lisp
;; 斜面：长 100、4 段、高差 0→10，U 轴四轴刀路行表
(at-cnc::surface-profile-gcode "SLOPE" 100.0 4 0.0 10.0 '(0 0 0) 10.0 50 T)
;; 鼓面：把三维轮廓图元写入缓冲
(at-cnc::gc-reset)
(at-cnc::surface2gcode (car (entsel)) '(0 0 0))
(at-cnc::gc-lines)
```

## 核心函数

| 函数 | 说明 |
|------|------|
| `at-cnc::gen-gcode` | 主入口：选择 LWPOLYLINE/CIRCLE，生成 G 代码并保存 |
| `at-cnc::lwpl2gcode` | 多段线转 G 代码（直线/圆弧插补） |
| `at-cnc::circle2gcode` | 圆转 G 代码（U 轴铣孔或刀补铣孔） |
| `at-cnc::setup` | 配置对话框 |
| `at-cnc::remove-route` | 删除刀路图层上的对象 |
| `at-cnc::open-candle` | 调用 Candle 打开 NC 文件 |
| `at-cnc::explorer` | 资源管理器打开 NC 目录 |
| `at-cnc::n2s` | 数字转字符串（确保有小数点） |
| `at-cnc::post-resolve` | 解析后处理器名（`auto` 兼容旧 `syntek` 开关） |
| `at-cnc::post-get` | 读取当前后处理器配置项 |
| `at-cnc::gcode-stats` | 估算 G 代码路径长度与加工时长（纯逻辑） |
| `at-cnc::format-duration` | 秒数格式化为 `HH:MM:SS` |
| `at-cnc::gcode-preview-ents` | 由 G 代码生成临时刀路预览图元 |
| `at-cnc::preview-gcode` | `ui:dyndraw` 动态预览刀路（取消返回 nil） |
| `at-cnc::surface-samples` | 斜面/鼓面轮廓采样（纯逻辑，返回三维点表） |
| `at-cnc::surface-resample` | 三维轮廓点表按水平长度等距重采样 |
| `at-cnc::surface-entity-points` | 读取三维轮廓图元点表（LINE/3D POLYLINE/LWPOLYLINE 等） |
| `at-cnc::surface-path-lines` | 由曲面采样点生成 U 轴/Z 轴 G01 刀路行表（纯逻辑） |
| `at-cnc::surface-profile-gcode` | 按斜面/鼓面参数直接生成刀路行表（纯逻辑） |
| `at-cnc::surface-default-gcode` | 按配置生成斜面/鼓面刀路行表（纯逻辑） |
| `at-cnc::surface2gcode` | 把曲面点表/图元写入 G 代码缓冲区 |
| `at-cnc::gc` / `at-cnc::gc-reset` | 向内部 G 代码缓冲区追加一行 / 清空缓冲区 |
| `at-cnc::gc-lines` | 返回按输出顺序排列的 G 代码行列表 |
| `at-cnc::emit` | 将缓冲区一次性写入指定 NC 文件（返回写入行数） |

## 代码构建器（R2）

G 代码生成不再逐行写文件，而是先通过 `at-cnc::gc` 追加到内部缓冲区
（`at-cnc:*gcode-buf*`），生成完成后由 `at-cnc::emit` 一次性写盘。
`at-cnc::gc-lines` 返回缓冲区行列表，`at-cnc::gc-reset` 清空缓冲区；
预览（F4）直接读取缓冲行，后续多文件输出（F6）可按组重置/分别 emit。

## 使用流程

1. 在图中绘制要加工的闭合轮廓（LWPOLYLINE 或 CIRCLE）
2. 执行 `@CNC → 生成G代码`，选择曲线
3. 查看命令行估算的路径长度/加工时长，用 `ui:dyndraw` 预览刀路并放置确认（取消则不生成）
4. 在生成的 NC 文件中查看 G 代码
5. 用 Candle 打开 NC 文件进行 CAM 仿真

## 依赖

- `base`
- `at-3d`（曲面三维轮廓可用 `at-3d` 的 3D 多段线/AI 采样结果）

## 安装

在 CAD 命令行执行：

```
@I at-cnc
```

或：

```
(@:package-install "at-cnc")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-cnc.lsp` | 主程序源码（G 代码生成、配置、UI） |
| `gear.lsp` | 渐开线直齿轮参数化绘制 |

## AI 调用

| 函数 | 说明 |
|------|------|
| `at-cnc:ai-gear pt m z alpha rot [layer]` | 生成渐开线标准直齿轮，返回多段线 ename；`alpha` 为压力角（弧度） |

```lisp
;; 模数 2、20 齿、压力角 20°、不旋转
(at-cnc:ai-gear '(0 0) 2.0 20 (* pi (/ 20.0 180.0)) 0 "gear")
```

## 自测（纯齿轮几何，不绘图）

```lisp
(load "at-cnc/test.lsp")
(at-cnc:test-run)   ; 返回 T 全部通过
```

覆盖 `inv(20°)`、采样半径首尾、齿廓点半径范围、后处理器解析、F4 G 代码路径/时长估算，
以及 F5 斜面/鼓面高度、轮廓重采样、U 轴与 Z 轴刀路生成；不需要选择曲线或生成实体。

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.1.9
- 分类: 机械
- 网站: http://atlisp.cn

## 型材截面参数化生成（profile-section.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-cnc:ai-profile-section` | `name pt scale layer` | 复用 at-structure 型材库画截面 + 特性文字 |
| `at-cnc:profile-section` / `C:XSEC` | — | 交互输入型号/插入点/缩放/图层 |

支持 I/C/L/H/BOX/PIPE/ROUND 等型号与 `H400x200x8x13`、`L100x10` 规格。
at-structure 未安装时返回 nil 并提示，不静默失败。

## 链轮（cnc-extra.lsp，简化版，未 CAD 实测）

菜单组「CNC2」，1 个参数化入口；走形参、成功返回图元表、失败返回 nil
（只 `princ` 提示），几何为简化轮廓，未做 CAD 实测。

| 函数 | 参数 | 说明 |
|---|---|---|
| `@cnc:ai-sprocket` | `center pitch-d teeth roller-d` | 分度圆 / 齿顶圆 / 齿根圆 + 齿形轮廓（齿根-斜齿面-齿顶平台）+ 滚子座圆（分度圆尽量用 DASHED 线型） |

- 分度圆半径 `R = p / (2*sin(pi/n))`，齿顶圆 `Ra = R + 0.5p`，齿根圆 `Rf = R - 0.6*d`（≤0 时取 0.7R）。
- 齿形为 6 点轮廓（齿根-斜齿面-齿顶平台），并按滚子直径在分度圆节点画滚子座；
  未做标准齿廓共轭修形（滚子链 ISO 齿形仍是近似）。

```lisp
(@cnc:ai-sprocket '(0 0) 12.7 19 7.92)
```

交互入口 `@cnc:sprocket`，从菜单「CNC2」调用。
