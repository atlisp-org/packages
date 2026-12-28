# at-hvac — @lisp 暖通

暖通系统化绘图工具，提供暖通空调（HVAC）平面图绘制、设备布置、管道标注、地暖盘管生成、分集水器平衡分析及设备表生成等功能。

## 基本信息

| 项目 | 内容 |
|------|------|
| 包名 | `at-hvac` |
| 全称 | @lisp 暖通 |
| 版本 | 0.0.32 |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 分类 | 暖通 |
| 语言 |chs |
| 许可 | 非开源 |
| 主页 | http://atlisp.cn |
| 依赖 | `at-pm` |

## 菜单结构

安装后通过菜单 **@暖通** 访问以下功能：

| 菜单项 | 函数 | 说明 |
|--------|------|------|
| 插入说明 | `@hvac:draw-readme` | 插入暖通说明图块（自动下载 `readme-hvac.dwg`） |
| 平面图样例 | `@hvac:draw-plan-example` | 插入暖通平面图样例（自动下载 `example-hvac.dwg`） |
| 布置风机风口 | `@hvac:insert-block "方壁式轴流风机"` | 插入方壁式轴流风机组块 |
| 插入新风机组 | `@hvac:insert-block "新风机组"` | 插入新风机组块 |
| 风机型号说明 | `@hvac:fengji-info` | 弹窗显示卧式暗装风机盘管型号参数 |
| 风机统计 | `@hvac:stat-fengji` | 统计所选风机并生成材料表 |
| 标地暖管 | `@hvac:dim-pipe` | 标注单根地暖管的间距与长度 |
| 批量标地暖管 | `@hvac:batch-dim-pipe` | 批量标注地暖管，未成功标注的管道变红色 |
| 地暖盘管(蛇形) | `hvac:floor-heating-ui` | 选闭合边界，按给定间距绘制蛇形地暖盘管 |
| 地暖盘管(螺旋) | `hvac:floor-heating-spiral-ui` | 选闭合边界，按给定间距绘制螺旋形地暖盘管 |
| 批量地暖盘管(蛇形) | `hvac:floor-heating-auto-ui` | 对图中所有闭合多段线批量绘制蛇形盘管 |
| 批量地暖盘管(螺旋) | `hvac:floor-heating-auto-snake-ui` | 对图中所有闭合多段线批量绘制螺旋形盘管 |
| 分集水器平衡分析 | `@hvac:equip-balance` | 分析采暖分集水器各回路长度平衡 |
| 绘制设备表 | `@hvac:make-equip-bom` | 生成分集水器主要设备表 |
| 管网连通检查 | `@hvac:pipe-network-check` | 检查暖通/地暖管线（LINE/LWPOLYLINE/POLYLINE）的连通分量、悬空端点与孤立线段 |

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `@hvac:ai-fengji-stat sel` | 统计风机型号数量，返回 `((型号 . 数量) ...)`；`sel` 为 nil 时统计全图“方壁式轴流风机” |
| `@hvac:ai-fengji-list` | 返回内置风机盘管型号参数列表 |
| `@hvac:ai-fengji-info model` | 按型号返回冷量/热量/功率/风量 |
| `@hvac:ai-equip-balance sel` | 分集水器平衡分析，返回每个分集水器的回路数/总长/最长/最短/差值/超限 |
| `@hvac:ai-equip-bom sel` | 分集水器设备 BOM，返回 `((型号 . 数量) ...)` |
| `@hvac:ai-pipe-network-check sel tol` | 管网连通检查，返回 `(("count" . 问题数) ("issues" . rows) ("components" . k))`；`tol` 可传 `(容差 图层名)` 或设置 `@hvac:*pipe-layer*` |
| `@hvac:ai-bom-rows sel` | 整理设备/材料标准行表（type/name/model/qty/unit/remark） |
| `@hvac:ai-bom-table sel pt` | 按行表绘制主要设备材料表（at-stat → table:make → 文字兜底） |
| `@hvac:ai-bom-pipeline sel` | BOM 流水线：抽取行并汇总（优先 `at-stat:group-sum`，否则内部合并） |
| `@hvac:ai-floor-heating-config spacing diameter` | 读取/设置地暖盘管默认间距与管径（均传 nil 只读取） |
| `@hvac:ai-floor-heating boundary spacing diameter` | 在闭合多段线内绘制蛇形地暖盘管，缺省取配置 |
| `@hvac:ai-floor-heating-spiral boundary spacing diameter` | 在闭合多段线内绘制螺旋形地暖盘管，缺省取配置 |

```lisp
;; 全图风机统计
(@hvac:ai-fengji-stat nil)
;; 查询 FP85 参数
(@hvac:ai-fengji-info "FP85")
;; 分集水器平衡分析
(@hvac:ai-equip-balance nil)
```

## 公开函数一览

### 主模块 `at-hvac.lsp`

| 函数 | 说明 |
|------|------|
| `@hvac:draw-readme` | 插入暖通说明图块并炸开 |
| `@hvac:draw-plan-example` | 插入暖通平面图样例 |
| `@hvac:insert-block <dwgname>` | 插入 DWG 图块（自动下载缺失资源） |
| `@hvac:fengji-info` | 显示风机盘管型号参数表 |
| `@hvac:stat-fengji` | 选择风机 → 统计 → 生成设备参数表 |
| `@hvac:dim-pipe` | 点选单根地暖管标注长度（D=300mm, L=…m） |
| `@hvac:batch-dim-pipe` | 框选批量标注地暖管间距与长度，支持鼠标交互定位 |
| `@hvac:move-pt-base` | 更改多线段标注控制点位置（内部辅助） |

### 地暖标注模块 `dim-pipe.lsp`

| 函数 | 说明 |
|------|------|
| `@hvac:dim-pipe` | 标注单根地暖管（层 `*地暖*` 的 LWPOLYLINE） |
| `@hvac:batch-dim-pipe` | 批量标注，自动计算管间距（取众数），标注位置可鼠标拖动 |

### 设备模块 `equip.lsp`

| 函数 | 说明 |
|------|------|
| `@hvac:equip-balance` | 分集水器平衡分析：回路数、总长、最长/最短、最大差值；差值 >15m 高亮 |
| `@hvac:make-equip-bom` | 生成分集水器设备统计表（编号、名称、规格型号、单位、数量、备注） |

### 扩展模块 `hvac-extra.lsp`

| 函数 | 说明 |
|------|------|
| `@hvac:ai-pipe-network-check sel tol` | 暖通/地暖管网连通检查（端点量化容差 tol，默认 1.0）；复用 `networkx` 图算法（懒加载，缺失时返回 nil 并提示） |
| `@hvac:pipe-network-check` | 交互入口：选择管线（回车=全图）后报告连通分量与问题 |
| `@hvac:ai-bom-rows sel` | 设备/材料行表：风机（`@hvac:ai-fengji-stat`）、分集水器（`@hvac:ai-equip-bom`）、块统计派生 |
| `@hvac:ai-bom-table sel pt` | 绘制主要设备材料表（优先 `at-stat:make-table`，其次 `table:make`，最后自绘文本表） |
| `@hvac:ai-bom-pipeline sel` | 行表汇总流水线（优先 `at-stat:group-sum`，否则内部按类型/名称/型号/单位累加） |

问题表每项 `(code pt msg)`，`code` 为 `"DANGLING"`（悬空端点）/`"ISOLATED"`
（孤立线段）/`"ZERO"`（零长度线段）；无问题时 `issues` 为 nil。

### 地暖盘管模块 `floor-heating.lsp`

| 函数 | 说明 |
|------|------|
| `hvac:floor-heating <boundary> [spacing] [diameter]` | 在闭合多段线内绘制蛇形地暖盘管 |
| `hvac:floor-heating-spiral <boundary> [spacing] [diameter]` | 在闭合多段线内绘制螺旋形地暖盘管 |
| `hvac:floor-heating-auto [spacing] [diameter]` | 自动搜索图中所有闭合 LWPOLYLINE，批量绘制螺旋形盘管 |
| `hvac:floor-heating-auto-snake [spacing] [diameter]` | 自动搜索图中所有闭合多段线，批量绘制蛇形盘管 |
| `hvac:floor-heating-config-get` | 读取默认间距/管径：`(("spacing" . 150.0) ("diameter" . 20.0))` |
| `hvac:floor-heating-config-set spacing diameter` | 设置默认间距/管径（正数生效，nil 保留当前值） |
| `hvac:floor-heating-params ent` | 读取盘管多段线上写入的间距/管径 XData |

## 风机盘管型号参数

| 型号 | 全称 | 冷量(W) | 热量(W) | 功率(W) | 风量(m³/h) |
|------|------|---------|---------|---------|------------|
| FP51 | 卧式暗装风机盘管 FP-51 | 2890 | 4820 | 59 | 510 |
| FP85 | 卧式暗装风机盘管 FP-85 | 4520 | 7670 | 84 | 850 |
| FP102 | 卧式暗装风机盘管 FP-102 | 5420 | 8850 | 118 | 1020 |
| FP136 | 卧式暗装风机盘管 FP-136 | 7200 | 10800 | 156 | 1360 |

## 源文件列表

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单文件 |
| `at-hvac.lsp` | 主模块：菜单注册、风机统计、图块插入、说明/样例绘制 |
| `dim-pipe.lsp` | 地暖管标注（单根 & 批量） |
| `equip.lsp` | 分集水器平衡分析 & 设备表生成 |
| `floor-heating.lsp` | 地暖盘管自动绘制（蛇形 & 螺旋形） |
| `hvac-extra.lsp` | 管网连通检查（`@hvac:ai-pipe-network-check`）与设备/材料 BOM 行流水线 |

## 资源文件（DWG）

| 文件 | 用途 |
|------|------|
| `方壁式轴流风机.dwg` | 轴流风机组块 |
| `新风机组.dwg` | 新风机组块 |
| `风机盘管.dwg` | 风机盘管组块 |
| `盘管风机.dwg` | 盘管风机组块 |
| `通风器.dwg` | 通风器组块 |
| `readme-hvac.dwg` | 暖通说明图块 |
| `readme-hvac-A1.dwg` | A1 幅面说明 |
| `example-plan-hvac.dwg` | 暖通平面图样例 |
| `example-空调平面图.dwg` | 空调平面图样例 |
| `example-采暖干管平面图.dwg` | 采暖干管平面图样例 |
| `example-地板辐射采暖平面图.dwg` | 地板辐射采暖平面图样例 |

## 配置项

- **`@::draw-scale`** — 出图比例，用于控制标注文字缩放（`vla-put-ScaleFactor` 取 `10 × draw-scale`）
- **`@hvac:floor-heating-spacing`** — 地暖盘管默认间距（mm），默认 `150.0`
- **`@hvac:floor-heating-pipe-diameter`** — 地暖盘管默认管径（mm），默认 `20.0`

地暖盘管绘制时可将间距/管径写入多段线 XData（应用名 `AT_HVAC_FH`），用
`hvac:floor-heating-params` 回读；交互命令提示中的默认值从上述配置读取。

## 安装方式

在 CAD 命令行执行：

```
@I at-hvac
```

或：

```lisp
(@:package-install "at-hvac")
```

依赖 `at-pm` 包，首次使用会自动安装。图块资源（DWG）在首次调用相关功能时自动下载到 `packages/at-hvac/` 目录。

## 依赖关系

- **at-pm** — 包管理器，负责资源下载与路径管理
- **base**（隐含）— @lisp 基础函数库（`entity:*`, `curve:*`, `block:*`, `stat:*`, `table:*`, `ui:*` 等）

## 使用示例

```lisp
;; 插入说明
(@hvac:draw-readme)

;; 插入方壁式轴流风机
(@hvac:insert-block "方壁式轴流风机")

;; 统计所选风机生成材料表
(@hvac:stat-fengji)

;; 标注单根地暖管
(@hvac:dim-pipe)

;; 批量标注地暖管（框选后鼠标交互定位）
(@hvac:batch-dim-pipe)

;; 分集水器平衡分析
(@hvac:equip-balance)

;; 生成设备表
(@hvac:make-equip-bom)

;; 设置地暖盘管默认间距 200mm、管径 20mm（后续省略参数时生效）
(hvac:floor-heating-config-set 200 20)

;; 在选定区域内绘制蛇形地暖盘管（显式指定间距/管径）
(hvac:floor-heating (car (entsel)) 150 20)

;; 自动为图中所有闭合区域绘制螺旋形盘管
(hvac:floor-heating-auto 150)
```
