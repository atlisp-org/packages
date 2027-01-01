# at-arch @建筑

建筑设计工具包：房间定位、窗地比检查、车位编号、门窗统计、面积汇总等。

## 基本信息

| 字段 | 值 |
|------|-----|
| 包名 | `at-arch` |
| 全名 | @建筑 |
| 版本 | 0.1.6 |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 分类 | 建筑工程 |
| 语言 | chs（简体中文） |
| 开源 | 否 |
| 依赖 | `base` |
| 主页 | http://atlisp.cn |

## 功能菜单

### @建筑
| 菜单项 | 命令 | 说明 |
|--------|------|------|
| 建筑设置 | `(at-arch:setup)` | 打开配置对话框 |
| 未命名房间 | `(at-arch:locate-unnamed-space)` | 定位未命名房间并缩放视图 |
| 定位房间 | `(at-arch:menu-locate-space)` | 按编号或名称定位房间（支持通配符） |
| 房间批量命名 | `(at-arch:room-rename)` | 按规则批量写 TCH_SPACE 名称(组码1)/编号(组码2) |
| 检查窗地比 | `(at-arch:w/space)` | 核查窗地比，不合规房间标红并生成核查表与不合规 CSV |
| 选择同形房间 | `(at-arch:sel-same-space)` | 选择面积相同的房间 |
| 选择同名房间 | `(at-arch:sel-same-name)` | 选择名称相同的房间 |
| 显隐房间面积 | `(at-arch:onoff-spacearea)` | 切换房间面积标注的显示/隐藏 |
| 总建筑面积 | `(at-arch:sum-spacearea)` | 求各单块建筑面积之和 |
| 面积汇总 | `(at-arch:area-summary)` | 按名称/楼层统计建筑面积，生成汇总表与 CSV |
| 导出面积CSV | `(at-arch:export-space-csv)` | 将房间面积导出为CSV文件 |

### @建筑说明
| 菜单项 | 命令 | 说明 |
|--------|------|------|
| 公建说明 | `(at-arch:insert-block "公建说明")` | 插入公建说明图块模板 |
| 住宅说明 | `(at-arch:insert-block "住宅说明")` | 插入住宅说明图块模板 |
| 防水专篇 | `(at-arch:insert-block "防水设计-专篇")` | 插入防水设计专篇图块 |
| 绿建专篇 | `(at-arch:insert-block "绿建专篇")` | 插入绿色建筑专篇图块 |

### @建筑车库
| 菜单项 | 命令 | 说明 |
|--------|------|------|
| 插入车位 | `(at-arch:insert-parking)` | 插入标准车位图块（参数化入口 `(at-arch:insert-parking-block nil)`） |
| 插入无障碍车位 | `(at-arch:insert-accparking)` | 插入无障碍车位图块（等价 `(at-arch:insert-parking-block "车位-无障碍")`） |
| 插入机械车位 | `(at-arch:insert-machineparking)` | 插入机械车位图块（等价 `(at-arch:insert-parking-block "机械车位")`） |
| 选择车位 | `(at-arch:parking-select)` | 按规则选中全部车位，并打印普通/无障碍/机械车位数量 |
| 车位编号 | `(at-arch:parking-numbering)` | 框选车位后按蛇形顺序连续编号（不选=全图） |

### 车位的识别与编号

**识别（不依赖块名）**：`at-arch:parking-p` 判定一个块是不是车位——块名命中 `@arch:parking-blk`，
**或者** 图层命中 `@arch:parking-layer` 且外形尺寸落在 `@arch:parking-size` 范围内。
这样命名不规范的车位块（如 `ded`）也能识别，而同图层上的挡车器、图框等不会被误判。

| 函数 | 说明 |
|------|------|
| `at-arch:parking-p` | 是车位返回 T（名称规则 或 图层+尺寸规则） |
| `at-arch:parking-name-p` | 仅按块名规则判断 |
| `at-arch:parking-layer-p` | 仅按图层规则判断 |
| `at-arch:parking-geom-p` | 仅按外形尺寸判断（短边=宽，长边=深） |
| `at-arch:parking-type` | 返回「机械车位 / 无障碍车位 / 普通车位」 |
| `at-arch:parking-number-att` | 取车位块的编号属性名（先精确 `NUMBER`，再按 `@arch:parking-number-att` 通配） |
| `at-arch:parking-list` | 从选择集/列表/全图中筛出车位块，返回 `(车位列表 . 非车位数)` |

**编号**：`at-arch:parking-number (sel start)` 无交互核心，按 `@arch:parking-number-order`
（`snake` 蛇形 / 或 `xyXY` 组合）排序后写入编号属性；没有编号属性的车位会跳过并提示，且不占号。

AI 调用入口：

```lisp
(at-arch:ai-parking-number 1 nil)      ; 全图，从 1 开始
(at-arch:ai-parking-number 101 (ssget)) ; 限定选择集
```

### @门窗统计
| 菜单项 | 命令 | 说明 |
|--------|------|------|
| 门窗统计表 | `(at-arch:door-window-stat)` | 按型号分类统计门窗数量，可选插入点后用 `table:make` 生成 ACAD_TABLE（列宽自适应） |

AI 无交互入口：`(at-arch:ai-door-window-table sel pt)`，`sel` 可为选择集/图元列表/nil（全图 INSERT），
`pt` 为表格插入点；返回表格图元，无门窗或 `pt` 为 nil 返回 nil。纯逻辑辅助函数
`at-arch:door-window-data` 返回 `((型号 . 数量) ...)`，`at-arch:door-window-matrix`
返回含「序号/门窗型号/数量」数据行与「总计」行的矩阵。

```lisp
(at-arch:ai-door-window-table (ssget '((0 . "INSERT"))) '(0 0 0))
```

## 配置项

| 配置键 | 默认值 | 说明 |
|--------|--------|------|
| `@arch:parking-blk` | `车位*,*车位*,机械车位*,*机械停车*,停车位*` | 车位块名规则（支持通配符，逗号分隔多规则） |
| `@arch:parking-layer` | `*停车位*,*车位*` | 车位所在图层规则（配合尺寸识别命名不规范的块） |
| `@arch:parking-size` | `2200,3700,4600,6200` | 车位识别尺寸范围：最小宽,最大宽,最小深,最大深 |
| `@arch:parking-number-order` | `snake` | 编号排序：`snake` 蛇形，或 `xyXY` 组合（如 `Yx`） |
| `@arch:parking-number-att` | `*NUMBER*,*编号*,*车位号*` | 编号属性名规则（支持通配符） |
| `@arch:parking-row-tol` | `1200` | 蛇形排序：同一排的 y 容差 |
| `@arch:parking-min-row` | `5` | 蛇形排序：一行数量达到该值才换向 |
| `@arch:room-name-rule` | `prefix` | 房间批量命名规则：`prefix` 前缀+序号，`floor` 层号-房间号 |
| `@arch:room-name-prefix` | `房间` | 房间批量命名默认名称前缀 |
| `@arch:room-name-floor` | `1` | 房间批量命名默认层号 |
| `@arch:room-name-width` | `2` | 房间批量命名序号位数（不足补 0） |
| `@arch:daylight-transmittance` | `0.6` | 采光系数估算：窗玻璃透射比 τ |
| `@arch:daylight-obstruction` | `0.8` | 采光系数估算：室外遮挡折减系数 θ |
| `@arch:daylight-utilization` | `0.35` | 采光系数估算：采光利用系数 η（含室内反射/维护折减） |
| `@arch:daylight-mark` | `12` | 采光系数不合规房间标记颜色（ACI），0=不标记 |
| `@arch:w/ua` | `卧室,起居*,厨房=1/7;...` | 窗地比最小限值标准表：房间通配符=限值，分号分隔；限值写 `1/7` 或 `0.2`，地方标准可整串替换 |

## 房间数据访问层（R1，2026-12-27）

`TCH_SPACE` 的编号 / 名称 / 使用面积 / 外窗面积统一由 `at-arch:space-info` 读取，
集中处理 ActiveX 属性与 DXF 组码回退、异常捕获，避免各业务函数重复 VLA 读取：

| 函数 | 说明 |
|------|------|
| `at-arch:space-info` | 返回 alist：`("code" . 编号) ("name" . 名称) ("useArea" . 面积) ("ExtWinArea" . 外窗面积)`；非 ename 返回 nil，单字段失败为 nil |
| `at-arch:space-prop` | 安全读取单个 VLA 属性（`'name/'code/'useArea/'ExtWinArea`），失败 nil |
| `at-arch:space-dxf` | 安全读取 DXF 组码，失败 nil |
| `at-arch:space-get` / `space-use-area` / `space-put` | 既有接口保留，内部委托 `space-info`（`useArea` 缺失回退组码 41） |
| `at-arch:daylight-area` / `daylight-space-text` | 采光/窗地比既有接口保留，内部委托 `space-info` |

```lisp
(at-arch:space-info (car (at-arch:space-list nil)))
;; => (("code" . "01") ("name" . "办公室") ("useArea" . 15.0) ("ExtWinArea" . 3.0))
```

## 房间批量命名（F1）

对天正 `TCH_SPACE` 批量写组码 1（名称）与组码 2（编号），配合 `at-arch:locate-space`
形成「命名 → 定位」闭环：

- `prefix`（前缀+序号）：名称=`前缀` + 补零序号，编号=补零序号（如 `办公室03` / `03`）。
- `floor`（层号-房间号）：编号=`层号-房间号`（如 `3-07`），名称默认 `前缀+序号`，
  前缀为空时名称与编号相同。
- 名称含「建筑面积」的面积统计对象会自动跳过；写入优先 ActiveX 属性，失败回退 `entmod`。

```lisp
;; AI 无交互入口
(at-arch:ai-room-rename nil "prefix" "办公室" 1 nil 2)  ; 全图，办公室01..，名称/编号
(at-arch:ai-room-rename nil "floor" "" 1 "3" 2)         ; 全图，3-01、3-02...
;; 交互入口：C 菜单「房间批量命名」或 (at-arch:room-rename)
```

`locate-space` 对数字优先查组码 2（编号），未命中回退组码 1；非数字优先查组码 1（名称），
未命中回退组码 2，因此名称/编号任一关键字都能定位。

## 面积汇总与窗地比报告（F2/F3）

- **F2 面积汇总表**：`at-arch:area-summary` 保留命令行按房间名称汇总，并增加按楼层分组
  （优先 Z 坐标，否则从编号/名称提取 `3-07` / `3层` / `3F`，均无归「未分层」）。
  新增 `at-arch:ai-area-summary (sel pt csvfile)` 无交互入口：`pt` 非 nil 时用
  `table:make` 落 ACAD_TABLE，`csvfile` 非 nil 时经公共 `at-arch:write-csv` 导出 CSV
  （与 `at-arch:export-space-csv` 同一通道）。
- **F3 窗地比报告**：`at-arch:w/space` 不再只用 `ui:dyndraw` 预览，改为提示插入点后
  `table:make` 落图，并导出不合规房间清单 CSV；房间标红规则保持 `@arch` 原标准表。
  新增 `at-arch:ai-window-floor-report (sel pt csvfile)` 无交互入口，`at-arch:w/ua-result`
  可单独计算单房间 ratio/limit/ok/verdict。

```lisp
(at-arch:ai-area-summary nil '(0 0 0) "/tmp/area-summary.csv")
(at-arch:ai-window-floor-report nil '(0 0 0) "/tmp/w-space-bad.csv")
```

## 窗地比限值规则

标准表由配置项 `@arch:w/ua` 提供（默认值如下），地方标准可整串替换，例如：

```lisp
(at-arch:w/ua-set "卧室,起居*,厨房=1/7;办公*,会议*=1/5;走廊,走道=1/12")
;; 或写入配置后生效（分号/换行分隔，限值支持 1/7 与 0.2 两种写法）
(@:set-config '@arch:w/ua "办公*,会议*=0.2;走廊,走道*=0.1")
```

`at-arch:w/ua-parse` 解析标准表字符串/alist，`at-arch:w/ua-format` 序列化回配置串，
`at-arch:w/ua-rules` 读取当前生效表（配置非法时回退默认表，仍兼容直接改写全局
`at-arch:w/ua` 的旧用法）；`at-arch:check-w/ua`、`at-arch:w/ua-limit` 与窗地比报告
均使用该配置表。

| 房间类型（通配符） | 最小窗地比 |
|-------------------|-----------|
| 卧室, 起居*, 厨房 | 1/7 |
| 设计*, 绘图* | 1/4 |
| 办公*, 会议* | 1/5 |
| 复印*, 档案*, *包间* | 1/6 |
| 走廊, 走道, 楼梯*, 卫* | 1/10 |

## 依赖文件

以下 dwg 资源文件随包分发，首次使用时自动从远程下载（`at-arch:ensure-block-file` 下载后
轮询 `findfile` 等待文件就绪，间隔 0.5 秒、超时 60 秒，不再固定 `sleep 5`）：

| 文件 | 用途 |
|------|------|
| `车位.dwg` | 标准车位图块 |
| `车位-无障碍.dwg` | 无障碍车位图块 |
| `机械车位.dwg` | 机械车位图块 |
| `公建说明.dwg` | 公建说明模板 |
| `住宅说明.dwg` | 住宅说明模板 |
| `绿建专篇.dwg` | 绿色建筑专篇模板 |
| `防水设计-专篇.dwg` | 防水设计专篇模板 |

## 源码文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-arch.lsp` | 主程序（菜单注册、全部功能实现） |
| `lib.lsp` | 辅助函数（图块插入通用逻辑） |
| `窗地比.lsp` | 窗地比最小限值兼容入口（标准表已迁移到配置 `@arch:w/ua`） |
| `arch-draw.lsp` | 建筑绘图公共辅助（几何/图层/表格）与菜单 |
| `axis.lsp` | 轴网/轴线编号（iMini 复现） |
| `beam.lsp` | 梁（iMini 复现） |
| `column.lsp` | 柱（iMini 复现） |
| `wall.lsp` | 墙（iMini 复现） |
| `win.lsp` | 门窗（iMini 复现） |
| `stair.lsp` | 楼梯/电梯（iMini 复现） |
| `symbol.lsp` | 标高/坐标/折断线/剖面符号/指北针（iMini 复现） |
| `energy.lsp` | 节能检查：窗墙比/体形系数/地区限值导入（住建局 R1.1）；采光系数估算（R1.4） |

## 安装

在 CAD 命令行执行：

```
@I at-arch
```

或：

```
(@:package-install "at-arch")
```

## 建筑绘图补充（iMini 复现，2026-10）

菜单「建筑绘图」，共 25 个 AI 入口。交互入口同名去掉 `ai-` 前缀。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 直线轴网 | `at-arch:ai-axis-line origin x-spacings y-spacings` | 生成正交轴线 + 轴号圈 + 编号 |
| 轴线编号 | `at-arch:ai-axis-text axis-ents` | 对已有轴线重编轴号 |
| 修改轴线编号 | `at-arch:ai-axis-update axis-texts [start]` | 轴号重排 |
| 画墙 | `at-arch:ai-wall pts thickness` | 多段线路径生成双线墙 |
| 单线变墙 | `at-arch:ai-line2wall ents thickness [both] [del]` | 折线两侧偏移成墙 |
| 批量改墙宽 | `at-arch:ai-wall-width ents tnew` | 按新墙厚重画墙双线 |
| 墙体完成面 | `at-arch:ai-wall-cover ents d` | 向外偏移完成面线 |
| 删除墙柱门窗 | `at-arch:ai-erase-wall ents types` | 按图层关键字批量删除 |
| 画柱 | `at-arch:ai-column pt shape w h [label]` | r/o/c/l/t 五种柱形 |
| 多段线变柱 | `at-arch:ai-pline2column ents [hatch]` | 矩形/圆→柱 |
| 画梁 | `at-arch:ai-beam p1 p2 width` | 中心线 + 梁宽双线 |
| 单线变梁 | `at-arch:ai-line2beam ents width [del]` | 折线生成梁 |
| 批量改梁宽 | `at-arch:ai-beam-width ents w` |  |
| 两点画门 | `at-arch:ai-door p1 p2 thickness side leaves` | 门框 + 门扇 + 开启弧 |
| 两点画窗 | `at-arch:ai-win p1 p2 thickness` | 三线窗符号 |
| 墙上开门 | `at-arch:ai-hole-door ents pt width th side leaves` | 墙体断开 + 门 |
| 门窗编号 | `at-arch:ai-win-text ents label` | 中心编号文字 |
| 门窗表 | `at-arch:ai-win-list ents` | 返回门窗统计表数据 |
| 普通楼梯平面 | `at-arch:ai-stair-plan p1 p2 [treads] [width]` | 梯段双线轮廓 + 踏步分格 + 上行箭头 |
| 电梯轿厢平面 | `at-arch:ai-elevator p1 p2 [label]` | 轿厢轮廓 + 对角 X + 门线 + 编号 |
| 建筑标高 | `at-arch:ai-elev pt [value]` | 倒三角标高符号 + 标高值文字 |
| 建筑坐标 | `at-arch:ai-arch-coord pt [x] [y]` | 十字坐标符号 + X=/Y= 文字 |
| 折断线 | `at-arch:ai-break-line p1 p2 [teeth] [amp] [gap]` | 双平行锯齿折断线 |
| 剖面符号 | `at-arch:ai-sec-symbol p1 p2 [num]` | 粗剖切线 + 视线箭头 + 编号 |
| 指北针 | `at-arch:ai-north pt` | 圆框 + 指北针 + N 字 |

> 注：`[]` 表示该实参可显式传 `nil` 取默认值。运行环境不会补全缺省实参
> （少传会报「参数太少」），所以必须显式写 `nil`。

示例：

```lisp
;; 3.6m+3.6m 开间、4.2m+4.5m 进深的轴网
(at-arch:ai-axis-line '(0 0 0) '(3600 3600) '(4200 4500))

;; 300x600 方柱
(at-arch:ai-column '(0 0 0) "r" 300 600 "KZ1")

;; 沿墙线生成 240 厚墙
(at-arch:ai-line2wall (list (car (entsel))) 240 T nil)

;; 10 步、宽 1000 的楼梯平面
(at-arch:ai-stair-plan '(0 0) '(6000 0) 10 1000)

;; ±0.000 标高符号
(at-arch:ai-elev '(0 0) "±0.000")
```

## 建筑符号（symbol-extra.lsp，复现 SLdesign）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 指引符号 | `at-arch:ai-leader-symbol pt1 pt2 text h layer` | 箭头 + 引线 + 文字 |
| 序号球 | `at-arch:ai-balloon pt1 pt2 num radius layer` | 引线 + 圆 + 编号 |
| 改写序号球 | `at-arch:ai-balloon-set ent val` | 改文字内容 |
| 剖切符 | `at-arch:ai-section-cut p1 p2 side thick tick layer` | 粗剖切位置线 + 端部短线 + 投射箭头 |
| 剖面号 | `at-arch:ai-section-mark p1 p2 num radius layer` | 引线 + 圆 + 剖面号 |
| 对称符 | `at-arch:ai-symmetry p1 p2 gap len layer` | 对称线 + 两端双短线 |
| 箭头 | `at-arch:ai-arrow pt1 pt2 filled width layer` | 实心/空心箭头 |
| 圆柱截断线 | `at-arch:ai-cyl-break p1 p2 amp gap layer` | S 形折断线 + 平行第二条 |

```lisp
(at-arch:ai-balloon '(0 0) '(2000 0) "5" nil nil)
(at-arch:ai-section-cut '(0 0) '(5000 0) 1 nil nil nil)
(at-arch:ai-arrow '(0 0) '(1000 0) t nil nil)
```

## 一键孔洞 / 洞口-孔洞切换（win.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-arch:ai-hole` | `ents pt width th shape mode` | `mode`=MARK/CUT/BOTH；`shape`=RECT/CIRCLE |
| `at-arch:ai-hole-cut` | `ents pt width th shape` | 在双线墙上切洞，返回新墙线 |
| `at-arch:ai-hole-mark` | `pt width th shape layer hatch-p ang` | 洞口标识：矩形+对角线 / 圆+十字线，可选填充 |
| `at-arch:ai-hole-toggle` | `ents` | 切换标识可见性（可逆） |
| `at-arch:hole` / `C:HOLE` | — | 交互入口 |

配置：`@arch:hole-layer`（默认 A-洞口）、`@arch:hole-hatch`（默认 ANSI31）。
不改 `at-arch:ai-hole-door` / `hole-door` 的墙上开门行为，不依赖 at-bim。

## 节能检查：窗墙比 / 体形系数（energy.lsp，2026-12-07）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R1.1；限值表已按
GB 55015-2021 / 河北 DB13(J)185-2020（节能 75%）/ 天津 DB29-1-2013 校核（2026-12-27）。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-arch:ai-energy-check` | `walls windows height storeys region` | 按图元统计窗墙比/体形系数并判定，返回 alist，无交互 |
| `at-arch:energy-check` | — | 交互：选外墙/外窗，打印结果并把超限朝向的外窗改色 |
| `at-arch:ai-shape-check` | `area perimeter height storeys region` | 直接按数值判定体形系数 |
| `at-arch:energy-limits-show` | — | 打印当前地区限值表 |
| `at-arch:shape-coefficient` | `perimeter area height` | 体形系数 = 1/H + P/A（单一地上体量） |
| `at-arch:energy-limits-valid-p` | `data` | 校验单地区限值结构（shape/wwr 数值） |
| `at-arch:energy-limits-set` | `region data` | 设置/替换某地区限值，返回该地区表或 nil |
| `at-arch:energy-limits-file` | `file` | 从 `.lsp` 导入 `((地区 . 数据) ...)`，返回导入数 |
| `at-arch:energy-limits-import` | — | 交互选择限值文件导入并显示合并结果 |
| `at-arch:ai-energy-form` | `values tmpl-block` | 把计算结果写入登记表图块属性（按标签关键词匹配） |
| `at-arch:energy-form-values` | `res` | 结果 → 9 个字段（地区/层数/体形系数/四向窗墙比/结论） |
| `at-arch:ai-energy-brochure` | `res` | 生成节能专篇文本行（不落图） |
| `at-arch:energy-brochure-write` | `lines pt h` | 文本行写成单行 TEXT，返回 ename 表 |
| `at-arch:energy-form` / `energy-brochure` | — | 用最近一次检查结果填表 / 落图 |
| `at-arch:daylight-coefficient` | `win floor` | 按配置估算采光系数 C(%) |
| `at-arch:daylight-limit` | `name` | 按房间用途取采光系数限值 C_min(%)，未匹配 nil |
| `at-arch:daylight-room-result` | `name win floor` | 单房间结果 alist（窗地比/采光系数/限值/判定） |
| `at-arch:ai-daylight-check` | `sel` | 按 TCH_SPACE 估算采光系数并判定，无交互 |
| `at-arch:daylight-check` | — | 交互：选房间，打印结果并把不合规房间标红 |

```lisp
(at-arch:shape-coefficient 60.0 200.0 3.0)          ; => 0.6333
(at-arch:ai-shape-check 200.0 60.0 3.0 5 "hebei")   ; => (("shape" . 0.6333) ...)
(at-arch:ai-energy-check walls win 3.0 6 "hebei")
```

- 朝向按世界坐标：90°=北；墙段支持 LINE / LWPOLYLINE（顶点折线，忽略 bulge）。
- 外窗按「到最近外墙段的距离」归属朝向；外窗面积取闭合多段线/圆面积，其它取包围盒。
- 体形系数只在选中闭合外墙（LWPOLYLINE）时计算；否则跳过并提示。
- 配置：`@arch:energy-region`（gb55015/hebei/tianjin）、`@arch:energy-mark`（超限外窗颜色，0=不改色）。
- 限值可整表替换或用 `at-arch:energy-limits-file` 导入；校核清单见
  `docs/energy-limits-checklist.md`（逐项填条文来源与结论）。
- 已校核限值（居住建筑，寒冷地区；`shape` 按层数上限档取第一个满足项）：

| 地区代号 | 依据 | 体形系数限值 | 窗墙比限值（南/北/东/西） |
|---|---|---|---|
| `gb55015` | GB 55015-2021 表 3.1.2/3.1.4 | ≤3 层 0.57；>3 层 0.33 | 0.50 / 0.30 / 0.35 / 0.35 |
| `hebei` | DB13(J)185-2020 表 4.1.3/4.1.4（河北 75%） | ≤3 层 0.57；>3 层 0.33 | 0.50 / 0.30 / 0.35 / 0.35 |
| `tianjin` | DB29-1-2013 表 4.1.3/4.1.4 | ≤3 层 0.52；4~8 层 0.33；9~13 层 0.30；≥14 层 0.26 | 0.70 / 0.30 / 0.35 / 0.35（南向另有 ≥0.30 要求，当前仅判上限） |

- 已知限制：异形/圆弧平面朝向可能误判；上表仅覆盖居住建筑寒冷地区档，
  严寒/夏热冬冷等其他气候区或公共建筑请用 `at-arch:energy-limits-file` 覆盖；
  天津新版 DB/T29-1-2026 自 2026-09-01 实施，项目应按其正式文本复核；
  体形系数/窗墙比超限时可按当地标准权衡判断，本工具仅作自检提示。
- 状态：2026-12-07 CAD 实测通过（20×10 闭合外墙 + 4×6 窗：体形系数 0.633333、
  东向窗墙比 0.4、2 条违规、超限窗上色 1 个；限值文件导入 demo 地区返回 1）。
- 登记表/专篇实测：9 个字段全部写入（地区/层数/体形系数/限值/四向窗墙比/结论，
  missing 空）；专篇 10 行文本，写入 10 个 TEXT。
- 导入示例：

```lisp
;; limits-demo.lsp 末表达式返回该表
(at-arch:energy-limits-file "d:/limits-demo.lsp")   ; => 1
(at-arch:energy-limits-import)                       ; 交互选择文件
```

### 采光系数（R1.4，2026-12-27）

依据住建局职责 2「建筑节能」补采光系数估算，数据同窗地比：`TCH_SPACE` 的
`ExtWinArea` / `useArea`。采用按窗地面积比估算的工程近似公式（非逐点采光计算）：

```
C(%) = (A窗 / A地) × τ × θ × η × 100
```

- `τ` 窗玻璃透射比（`@arch:daylight-transmittance`，默认 0.6）
- `θ` 室外遮挡折减系数（`@arch:daylight-obstruction`，默认 0.8）
- `η` 采光利用系数，含室内反射/维护折减（`@arch:daylight-utilization`，默认 0.35）
- 例：3 m² 窗 / 15 m² 地面 ⇒ 窗地比 0.2，C ≈ 3.36%

采光系数最低要求 `at-arch:*daylight-limits*`（参考 GB 50033-2013 常用档，**示例值，按项目标准校核**）：

| 房间类型（通配符） | C_min(%) |
|-------------------|----------|
| 卧室, 起居* | 2.0 |
| 厨房 | 1.0 |
| 设计*, 绘图* | 3.0 |
| 办公*, 会议* | 2.0 |
| 复印*, 档案*, *包间* | 1.0 |
| 走廊, 走道, 楼梯*, 卫* | 0.5 |

```lisp
(at-arch:daylight-coefficient 3.0 15.0)                ; => 3.36
(at-arch:daylight-limit "办公室")                      ; => 2.0
(at-arch:ai-daylight-check nil)                        ; 全图 TCH_SPACE，无交互
(at-arch:ai-daylight-check (ssget))                    ; 限定选择集
```

- 返回每房间 alist：`code/name/window/floor/ratio/coefficient/limit/ok/verdict/entity`。
- 无有效面积返回 `verdict="无数据"`，房间名未匹配限值返回 `"未匹配"`，均不判不合规。
- 交互入口 `at-arch:daylight-check` 打印估算结果并按 `@arch:daylight-mark` 标红不合规房间。
- 已知限制：面积来自天正房间属性，不含窗高/进深/朝向/遮挡几何；仅作方案自检。

## 建筑辅助（arch-extra.lsp，简化版，未 CAD 实测）

菜单组「建筑2」，13 个参数化入口；全部走形参、成功返回图元表、失败返回 nil
（只 `princ` 提示），几何为简化轮廓，未做 CAD 实测。

| 函数 | 参数 | 说明 |
|---|---|---|
| `@arch:ai-rect-midline` | `pt1 pt2 axis` | 两点矩形的一条中线（axis=x 水平 / y 竖直） |
| `@arch:ai-rect-split` | `pt1 pt2 n dir` | 矩形沿 dir 等分 n 格 + 分隔线 |
| `@arch:ai-rect-grid` | `pt1 pt2 nx ny` | 矩形 nx×ny 分格 |
| `@arch:ai-foundation-pit` | `pt w h depth slope` | 矩形基坑：坑底/坑口矩形 + 四角坡线 + 深度文字 |
| `@arch:ai-timber-frame` | `pt1 pt2 spacing` | 矩形外框 + 竖/横龙骨线 |
| `@arch:ai-panel-3view` | `pt w h t` | 铝板正/俯/侧三视图 + 视图名 + 尺寸文字 |
| `@arch:ai-elevation-frame` | `pt w h rows cols` | 立面矩形 + 行列分格 |
| `@arch:ai-bridge` | `pt span width pier` | 桥面双线 + 两端桥台 + 中间桥墩 |
| `@arch:ai-inner-frame` | `pt1 pt2 offset` | 矩形向内偏移的内框 |
| `@arch:ai-index-symbol` | `pt r text` | 圆 + 直径线 + 上/下文字（text 可为 (上 下)） |
| `@arch:ai-ground-mark` | `pt w text` | 地面基线 + 45° 斜线组 + 文字 |
| `@arch:ai-stamp` | `pt w h lines` | 图章矩形 + 多行文字 |
| `@arch:ai-datum` | `pt size text` | 倒三角基准符 + 编号文字 |

```lisp
(@arch:ai-rect-grid '(0 0) '(6000 3000) 4 3)
(@arch:ai-foundation-pit '(0 0) 3000 2000 1500 0.5)
(@arch:ai-index-symbol '(0 0) 500 '("A" "03"))
```

交互入口为 `@arch:rect-midline` … `@arch:datum`，从菜单「建筑2」调用。

## AI 调用：楼梯 / 开洞（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `@arch:ai-stairs` | `pt w run steps ang layer` | 梯段框 + 踏步线 + 上行箭头 + 「上」字 |
| `@arch:ai-opening` | `pt1 pt2 layer` | 矩形 + 对角线（X）开洞标记 |

```lisp
(@arch:ai-stairs '(0 0) 1200 3000 10 0 nil)
(@arch:ai-opening '(0 0) '(1200 600) nil)
```

## AI 调用：建筑平面施工图组合（CD-P0-4A）

| 函数 | 参数 | 说明 |
|------|------|------|
| `at-arch:ai-arch-plan` | `spec pt` | 按轴网/墙/房间/门窗/楼梯参数一次生成完整平面、尺寸链、编号、指北针与门窗表（实体写 `AT_ARCH` XDATA），返回结果 alist |
| `at-arch:ai-arch-drawing` | `spec pt` | `ai-arch-plan` 的别名入口 |
| `at-arch:ai-arch-plan-facts` | `sel` | 从图元 XDATA/几何回读核心语义 facts（rooms/doors/windows/axes/grid/dimensions/tables/source_links）；每个语义对象附 `confidence`/`source_link`/`source_handles`，返回 `review_items`（缺来源链接或低置信）、`confidence_stats`、`coverage`、`review_threshold` |
| `at-arch:ai-arch-plan-check` | `spec facts threshold` | 对比期望与回读 facts 计算 recall/precision（默认阈值 0.9），并按 room/door/window 输出 `diffs`（missing/extra/attribute + 证据 handle）、`diff_counts`、`review_items`、`confidence_stats`、`coverage` 与 `source_coverage`；低置信阈值可用 spec 的 `review-threshold`/`confidence-threshold` 或 `at-arch:*plan-review-threshold*`（默认 0.7）配置 |
| `at-arch:ai-arch-dim-check` | `facts` | 校验尺寸链、轴网间距、标注文字与门窗表宽高跨视图一致 |
| `at-arch:ai-arch-selftest` | 无 | 生成最小平面、回读校验后清理图元，返回 ok/recall/precision/diffs/review_items/confidence_mean/source_coverage/dim_ok |

```lisp
(setq r (at-arch:ai-arch-plan
          (list (cons "project" "P1") (cons "sheet" "A-101")
                (cons "grid" (list (cons "x" '(3600 3600)) (cons "y" '(3300 3300))))
                (cons "rooms" (list (list (cons "id" "R1") (cons "name" "办公室")
                                          (cons "x" 0) (cons "y" 0) (cons "w" 3600) (cons "h" 6600))))
                (cons "doors" (list (list (cons "id" "D1") (cons "code" "M1021")
                                          (cons "cx" 1200) (cons "cy" 0)
                                          (cons "width" 1000) (cons "height" 2100)))))
          '(0 0 0)))
;; 回读与差异明细校验（离线/无交互调用）
(setq facts (at-arch:ai-arch-plan-facts nil))
(setq chk (at-arch:ai-arch-plan-check spec facts 0.9))
;; chk 兼容旧字段 ok/recall/precision/threshold/metrics/mismatches，
;; 新增 diffs（type/status/key/handle/fields）、review_items、coverage 等
```
低置信/缺来源复核示例（阈值可配置）：

```lisp
(setq at-arch:*plan-review-threshold* 0.8)
(setq chk (at-arch:ai-arch-plan-check
            (append spec (list (cons "review-threshold" 0.8) (cons "confidence-threshold" 0.8)))
            nil 0.9))
```
