# at-structure - @lisp 结构工具

结构绘图工具包，提供钢筋面积查询、钢筋绘制、箍筋绘制、柱截面绘制等功能，以及混凝土力学参数计算。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 结构工具 → 动态查面积 | `(at-structure:query-steelbar)` | 动态查询鼠标悬停文字的钢筋面积 |
| 结构工具 → 查钢筋面积 | `(at-structure:menu-get-area)` | 选中钢筋文字，返回钢筋面积 |
| 结构工具 → 画点钢筋 | `(at-structure:menu-draw-one-rebar)` | 在指定位置绘制单根点钢筋 |
| 结构工具 → 画钢筋排 | `(at-structure:menu-draw-edge-rebar)` | 绘制一排钢筋 |
| 结构工具 → 画箍筋 | `(at-structure:menu-draw-stirrup)` | 绘制箍筋（两点定义，水平/垂直时绘制单肢箍） |
| 结构工具 → 绘柱截面 | `(at-structure:menu-draw-columns)` | 从钢筋表中取信息绘制柱截面 |

## 函数

| 函数 | 说明 |
|------|------|
| `at-structure:get-steel-area` | 解析钢筋文字字符串（如 `%%1328@100`），计算钢筋面积 |
| `at-structure:query-steelbar` | 动态查钢筋面积，鼠标悬停时实时显示 |
| `at-structure:menu-get-area` | 交互式选择钢筋文字并显示面积 |
| `at-structure:menu-draw-one-rebar` | 交互式绘制单根点钢筋 |
| `at-structure:menu-draw-edge-rebar` | 交互式绘制钢筋排 |
| `at-structure:menu-draw-stirrup` | 交互式绘制箍筋 |
| `at-structure:menu-draw-columns` | 从文字矩阵读取钢筋表并绘制柱截面 |

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `at-structure:ai-steel-area str` | 解析钢筋文字返回面积（mm²），失败 nil |
| `at-structure:ai-steel-area-text ent` | 解析单行文字中 `;` 分隔的多组钢筋，返回 `((文字 . 面积) ...)` |
| `at-structure:ai-stat-beam-size sel` | 统计梁截面尺寸，返回去重排序列表；`sel` 为 nil 时扫描梁图层文字 |
| `at-structure:ai-retaining-wall pt b h m bt wt wh [layer]` | 生成重力式挡土墙断面，返回多段线 ename |
| `at-structure:ai-overlimit type liedu height width` | 超限高层判定（高度 + 高宽比），返回 alist，参数无效 nil |

```lisp
(at-structure:ai-steel-area "%%1328@100")
(at-structure:ai-steel-area-text (car (entsel)))
(at-structure:ai-stat-beam-size nil)
```

## 混凝土参数函数 (concrete.lsp)

| 函数 | 说明 |
|------|------|
| `concrete:fck` | 混凝土轴心抗压强度标准值 |
| `concrete:ftk` | 混凝土轴心抗拉强度标准值（非标准强度标号按直线插值） |
| `concrete:fc` | 混凝土轴心抗压强度设计值 |
| `concrete:ft` | 混凝土轴心抗拉强度设计值 |
| `concrete:ec` | 混凝土弹性模量 |
| `concrete:Gc` | 混凝土剪变模量 |

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-structure
```

或：

```
(@:package-install "at-structure")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-structure.lsp` | 主程序源码（菜单、钢筋查询、绘图） |
| `concrete.lsp` | 混凝土力学参数计算 |
| `seismic.lsp` | 抗震相关 |
| `stat.lsp` | 统计相关 |
| `beam.lsp` | 梁相关 |
| `column.lsp` | 柱相关 |
| `retaining-wall.lsp` | 重力式挡土墙断面参数化绘制 |
| `overlimit.lsp` | 超限高层判定 + 抗震设防审查表（住建局 R3.1/R3.2） |
| `hotkey.lsp` | 快捷键 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.28
- 分类: 结构
- 网站: http://atlisp.cn

## 焊接符号（weld.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-weld` | `pt ang type size field note layer` | 画焊缝符号，返回图元列表 |

`type`：`"fillet"` 角焊 / `"fillet-b"` 双面角焊 / `"bevel"` 单边V形 /
`"butt"` 对接V形 / `"square"` 平接 / `"plug"` 塞焊 / `"slot"` 槽焊 / `"spot"` 点焊。
`field` 非 nil 画现场旗标；`size` 为焊脚尺寸(mm)，`note` 为附加文字。
命令：`SLHHF` 绘焊缝、`XTH` 现场焊缝、`FXTH` 非现场焊缝、`YZHF` 一字焊缝。

```lisp
(at-structure:ai-weld '(0 0) 0.0 "fillet" 6 t nil nil)
```

## 型钢与钢筋（steel.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-plate-weight` | `thick width len num density` | 钢板重量(kg)，参数 mm |
| `at-structure:ai-steel-section` | `spec` | 截面特征关联表（A/Ix/Iy/Wx/Wy/ix/iy/g） |
| `at-structure:ai-steel-section-text` | `spec pt h layer` | 在图上写截面特征文字 |
| `at-structure:ai-steel-draw` | `spec pt ang layer` | 画型钢截面轮廓 |
| `at-structure:ai-rebar-table` | `pt row-h col-w layer` | 绘钢筋选筋表（直径×根数→面积） |
| `at-structure:ai-rebar-set` | `ents count grade` | 改写钢筋文字为 n 根 m 级，保留直径与间距 |

规格写法：`H400x200x8x13`、`BOX200x200x8`、`L100x10`、`C200x75x9`、`PL10x300`。

```lisp
(at-structure:ai-plate-weight 10 2000 6000 2 nil)
(at-structure:ai-steel-section "HN400x200x8x13")
(at-structure:ai-steel-draw "C200x75x9" '(0 0) 0.0 nil)
(at-structure:ai-rebar-set (ssget) 2 3)
```


## AI 调用：型材型号库与钢筋布置（steel-lib / rebar-draw）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-steel-profile` | `name` | 按型号取截面（525 条 9 类）：`I16` / `C20a` / `L100x10` / `L125x80x12` / `HW200x200` / `HN400x200` / `BOX100x100x4` / `PIPE108x4` / `ROUND20` / `CC120x50x20x2.5` / `ZZ160x60x20x2.5` |
| `at-structure:ai-steel-profile-list` | `kind` | 列出型号（nil=全部；`I`/`C`/`L`/`H`/`BOX`/`PIPE`/`ROUND`/`CCOLD`/`ZCOLD`） |
| `at-structure:ai-steel-profile-text` | `name pt h layer` | 写型号+规格+A/g/Ix/Wx 文字 |
| `at-structure:ai-steel-profile-draw` | `name pt ang layer` | 画型材截面轮廓（圆管/圆钢画圆） |
| `at-structure:ai-steel-profile-double` | `name gap axis` | 双拼截面组合特性（平行轴定理，`gap`=形心距） |
| `at-structure:ai-steel-profile-double-draw` | `name pt gap axis layer` | 画双拼截面 |
| `at-structure:ai-rebar-dot` | `pt grade dia size layer` | 钢筋点（实心菱形 + 可选级别文字） |
| `at-structure:ai-rebar-row` | `p1 p2 n grade dia size layer` | 等距布置 n 个钢筋点 |
| `at-structure:ai-rebar-row-spacing` | `p1 p2 spacing …` | 按间距布置钢筋点 |
| `at-structure:ai-rebar-label` | `p1 p2 n grade dia spacing h layer` | 钢筋标注 `n<符号>dia@spacing` |

```lisp
(at-structure:ai-steel-profile "I16")        ;; A=2611mm2 g=20.5kg/m（表值）
(at-structure:ai-steel-profile "HN400x200")  ;; A=8337mm2 Ix=2.2775e8mm4 Wx=1.139e6mm3
(at-structure:ai-steel-profile "PIPE108x4")  ;; A=1306.9mm2 g=10.26kg/m（几何计算）
(at-structure:ai-steel-profile-draw "C20a" '(0 0) 0.0 nil)
(at-structure:ai-steel-profile-double-draw "L100x10" '(0 0) 150 "y" nil)
(at-structure:ai-rebar-row '(0 0) '(3000 0) 4 3 20 nil nil)
(at-structure:ai-rebar-label '(0 0) '(3000 0) 4 3 20 200 nil nil)
```

命令 `XCSEL`（型材选型面板：DCL 对话框选类别/型号后插入）、`GANGJIND`（钢筋点）、`GJTH`（钢筋成排）。

型材数据（`steel-data.lsp`，525 条）：
- 工字钢 40 / 槽钢 41 / 等边+不等边角钢 189 / H 型钢 118（HW/HM/HN/HT）：
  尺寸、截面面积 A、理论重量 g **取 GB/T 706-2016、GB/T 11263 表值**；
- H 型钢另带 **Ix/Iy/ix/iy/Wx/Wy 表值真值**；工字钢/槽钢/角钢的 Ix/Wx 按几何计算（忽略圆角，偏差 1~3%），
  返回值的 `source` 字段标明 `table` / `calc`；
- 方矩管 41 / 圆管 39 / 圆钢 35 / 冷弯 C 型 12 / 冷弯 Z 型 10：按精确几何计算（圆管圆钢用解析式，
  冷弯 C/Z 按腹板+翼缘+卷边矩形组合），A/g/Ix 与产品表一致（无圆角偏差 <1%）。


## AI 调用：箍筋 / 板筋 / 提料（stirrup / slab-rebar / takeoff）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-stirrup` | `p1 p2 dia grade hook size layer` | 矩形箍筋（封闭矩形 + 135 度弯钩 + 标注） |
| `at-structure:ai-stirrup-label` | `pt grade dia sp1 sp2 legs h layer` | 箍筋标注 `%%1328@100/200(2)` |
| `at-structure:ai-stirrup-edit` | `ents grade dia sp1 sp2 legs` | 改写箍筋标注（未给的参数保留原值） |
| `at-structure:ai-slab-rebar` | `p1 p2 kind grade dia hook spacing h layer` | 板筋：`"bottom"` 正筋/`"top"` 负筋（也支持 `"正筋"`/`"负筋"`/`"ban-zj"`/`"ban-fj"`），带两端弯钩与标注 |
| `at-structure:ai-slab-rebar-text` | `pt grade dia spacing h layer` | 板筋标注 `%%1328@200` |
| `at-structure:ai-takeoff` | `ents` | 从构件文字汇总提料：`(规格 长度 数量 单重 总重)` |
| `at-structure:takeoff-parse` | `str` | 解析单条构件文字（规格 / `L=` 长度 / `x2` 数量） |
| `at-structure:ai-takeoff-table` | `ents pt layer` | 汇总并画提料表（序号/规格/长度/数量/单重/总重/合计） |
| `at-structure:takeoff-zone` | `str` | 提取区隔号（`区隔1`/`区隔 A`/`1区`/`A区`），无则 nil |
| `at-structure:takeoff-reorder-rows` | `texts` | 按区隔分组重排提料行（区隔/规格/长度/数量/单重/总重） |
| `at-structure:ai-takeoff-zoned` | `ents` | 从图中文字按区隔汇总提料，返回行表 |
| `at-structure:ai-takeoff-reorder-table` | `ents pt layer` | 按区隔重排画提料表（序号/区隔/规格/长度/数量/单重/总重/合计） |
| `at-structure:ai-member-table` | `rows pt col-w row-h h layer` | 通用构件表绘制 |

```lisp
(at-structure:ai-stirrup '(0 0) '(400 600) 8 3 nil nil nil)
(at-structure:ai-stirrup-edit (ssget) 3 10 100 150 4)
(at-structure:ai-slab-rebar '(0 0) '(3000 0) "bottom" 3 8 nil 200 nil nil)
(at-structure:ai-takeoff (ssget))          ;; => (("H400x200x8x13" 6000 2 385.84 771.69) ...)
(at-structure:ai-takeoff-table (ssget) '(0 0) nil)
(at-structure:takeoff-zone "1区 GJ-1 H400x200x8x13 L=6000 x2")  ;; => "1"
(at-structure:takeoff-reorder-rows '("2区 I16 L=6000 x1" "1区 C20a L=3000 x2"))
(at-structure:ai-takeoff-reorder-table (ssget) '(0 0) nil)
```

命令 `HGUJ`（箍筋）、`GUJIN`（改写箍筋）、`BAN-ZJ`/`BAN-FJ`（板正筋/负筋）、`TLCP`（提料表）、`BHTLCP`（区隔提料重排）。
提料解析支持型材型号库（`I16`/`C20a`/`HW200x200`/`H400x200x8x13`/`L100x10`/`PL10x300`），
长度取文字中的 `L=xxxx`（mm），数量取 `x2`/`2件`，单重 = g×L/1000。

## 门钢构件表 / 钢轨（portal-frame.lsp、steel-data.lsp，2026-11-17）

| 函数 / 命令 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-portal-frame-table` / `门钢构件表` | `items pt layer` | 专用列：编号/类别（柱·梁·檩条·支撑）/规格/材质/长度/数量/单重/总重/备注 + 合计 |
| `at-structure:ai-portal-frame-from-texts` | `ents pt layer` | 从构件文字自动识别类别与材质后出表 |
| `C:MGGL` | — | 门钢构件表命令别名（同 `PORTAL-FRAME-TABLE`） |
| 型材库新增 | — | 钢轨 `QU70/QU80/QU100/QU120`（A/g 表值，Ix 未录真值） |

```lisp
(at-structure:ai-portal-frame-table
 '(("GJ-1" "梁" "HN400x200" 6000 2 "Q355B" "")
   ("GZ-1" "柱" "HN400x200" 7000 4 "Q355B" ""))
 '(0 0) nil)
```

## 紧固件参数化图库（fastener.lsp，2026-11-28）

数据：GB/T 5782 六角头螺栓、GB/T 6170 六角螺母、GB/T 97.1 平垫圈，规格 M6~M24。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-fastener` | `kind spec pt view layer` | `kind`=BOLT/NUT/WASHER；`view`=TOP/SIDE/BOTH；返回 ename 表 |
| `at-structure:ai-fastener-text` | `kind spec pt h layer` | 写规格文字，返回 ename |
| `at-structure:fastener` / `C:FASTENER` | — | 交互入口 |

```lisp
(at-structure:ai-fastener "BOLT" "M12x50" '(0 0) "BOTH" nil)
(at-structure:ai-fastener "NUT" "M12" '(2000 0) "BOTH" nil)
(at-structure:ai-fastener "WASHER" "M12" '(4000 0) "BOTH" nil)
(at-structure:ai-fastener-text "BOLT" "M12x50" '(0 -100) 2.5 nil)
```

- 主视图：六角（对边 s / 对角 e）；螺栓画 d 与 0.85d 圆，螺母画 0.85d 孔，垫圈画 d2/d1。
- 侧视图：螺栓头 s×k + 杆 d×L + 螺纹段 b（`2d+6 / 2d+12 / 2d+25`）；螺母 s×m；垫圈 d2×h。
- 未知规格返回 nil 且不产生图元；一次 UNDO 可回退。

## 锚栓与形心标注（anchor.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-anchor` | `spec pt layer` | 锚栓侧视图（M8~M24，M12x100），返回图元表 |
| `at-structure:ai-centroid` | `ents layer` | 闭合多段线/圆/面域形心十字 + C |
| `C:ANCHOR` / `C:CENTROID` | — | 交互入口 |

## 超限高层判定（overlimit.lsp，2026-12-07 / 限值校核 2026-12-28）

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R3.1/R3.3；仅判定高度与高宽比，扭转/刚度比需计算模型。

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-structure:ai-overlimit` | `type liedu height width` | 返回判定 alist（限值/是否超限/违规说明），无交互 |
| `at-structure:ai-overlimit-accel` | `type liedu height width accel` | 同上，显式传设计基本地震加速度(g)，区分 8 度 0.20g/0.30g |
| `at-structure:overlimit` | — | 交互：选结构体系/烈度，输入高度与宽度 |
| `at-structure:overlimit-check` | `type liedu height width` | 判定核心函数 |
| `at-structure:overlimit-check-accel` | `type liedu height width accel` | 判定核心函数（显式加速度） |
| `at-structure:overlimit-height-limit` / `-ratio-limit` | `type liedu` | 查表取限值（`-accel` 版多一个 `accel` 参数） |
| `at-structure:overlimit-limits-valid-p` / `-limits-set` | `height-table ratio-table` | 校验 / 替换限值表（适配地方超限细则） |
| `at-structure:overlimit-limits-show` | — | 打印限值表 |
| `at-structure:ai-seismic-sheet` | `params` | 生成抗震设防审查表（二维表），参数为字符串键 alist |
| `at-structure:seismic-sheet` | — | 交互：填参数 → 打印审查表 → 可选导出 CSV |
| `at-structure:seismic-sheet-rows` | `params` | 审查表核心：8 列（烈度/场地/分组/体系/高度/宽度/超限项/结论） |
| `at-structure:seismic-sheet-save` | `rows file` | 审查表写 CSV |
| `at-structure:overlimit-csv` | `type liedu height width site group file` | 判定 + 审查表 CSV 一步完成（`-accel` 版末尾多 `accel`） |

```lisp
(at-structure:ai-overlimit "框架结构" 7 55.0 15.0)
(at-structure:ai-overlimit "框架-剪力墙结构" 7 110.0 20.0)
(at-structure:ai-overlimit-accel "框架-核心筒结构" 8 95.0 20.0 0.30)
(at-structure:ai-seismic-sheet
 '(("type" . "框架结构") ("liedu" . 7) ("height" . 55.0)
   ("width" . 15.0) ("site" . 2) ("group" . 1)))
```

`params` 键：`type` 结构体系、`liedu` 设防烈度、`height` 高度(m)、`width` 平面宽度(m)、
`site` 场地类别（0=I0…4=IV，默认 2）、`group` 设计分组（1~3，默认 1）、
`accel` 可选设计基本地震加速度(g)。
审查表复用 `seismic:amax` / `seismic:period-of-ground-motion`；场地/分组越界自动回退默认。

- 烈度键：6 / 7 / 7.5（7 度 0.15g，限值同 7 度档）/ 8 / 8.5（历史兼容别名 = 8 度 0.30g）/ 9。
- 8 度 `0.20g` 与 `0.30g`：新接口用 `liedu=8` + `accel=0.20/0.30`（也接受 20/30）；
  旧调用仍可用 `8.5` 表示 8 度 0.30g；无效烈度/加速度组合返回 nil。
- 限值表校核（2026-12-28）：A 级高度按 GB50011-2010（2016年版）表6.1.1
  （框架-核心筒 150/130/100/90/70、筒中筒 180/150/120/100/80，修正旧表偏高值）；
  高宽比按 JGJ3-2010 表3.3.2；GB55002-2021 为全文强制通用规范。
- 地方超限细则更严时：用 `at-structure:overlimit-limits-set`（校验后替换）或整表 `setq`
  覆盖 `at-structure:height-limits` / `at-structure:ratio-limits`。
- 判定结果 alist 新增 `accel` / `liedu-label` / `basis` 键，原有键保持兼容。
- 状态：2026-12-07 CAD 实测通过（框架 7 度 55/15 → 限高 50 超限；框剪 7 度 110/20 → 双项满足；
  8.5 度 → 35；全角「框架－剪力墙」归一 → 120；7.5 度按 7 度档）。
- 2026-12-28 限值校核：纯逻辑自测覆盖 8 度 0.20g/0.30g（框架-核心筒 100/90、筒中筒 120/100）、
  9 度、7.5 别名、限值表校验与非法加速度。
- 审查表实测：框架 7 度 55/15、场地 II、第一组 → 表头 + 1 行 × 8 列；
  超限项「高度 55 m > A 级限值 50 m」、结论含 `amax=0.08`、`Tg=0.35s`、
  「存在超限项，需按规定进行专项论证」；框剪 7 度 110/20 → 「未发现高度/高宽比超限」；
  `overlimit-csv` 一步写 CSV 223 字节。

## 结构辅助（structure-extra.lsp，简化版，未 CAD 实测）

菜单组「结构2」，6 个参数化入口；全部走形参、成功返回图元表、失败返回 nil
（只 `princ` 提示），几何为简化轮廓，未做 CAD 实测。

| 函数 | 参数 | 说明 |
|---|---|---|
| `@structure:ai-antenna` | `pt h base-w` | 格构式天线塔立面：两斜边 + 水平横杆（按高/底宽分段） |
| `@structure:ai-haunch` | `pt1 pt2 depth` | 梁端三角形加腋线（水平长 2×腋高） |
| `@structure:ai-gusset` | `pt a b` | 直角三角形肘板（两边沿 X/Y） |
| `@structure:ai-notch` | `pt w h` | 矩形牙口 U 形线（向上开口） |
| `@structure:ai-edge-plate` | `pt1 pt2 thk` | 沿中线双线边板 + 两端封口 |
| `@structure:ai-hole-array` | `pt1 pt2 spacing diameter` | 沿两点方向按间距布圆孔 |

```lisp
(@structure:ai-antenna '(0 0) 30000 3000)
(@structure:ai-edge-plate '(0 0) '(6000 0) 200)
(@structure:ai-hole-array '(0 0) '(1000 0) 100 20)
```

交互入口为 `@structure:antenna` … `@structure:hole-array`，从菜单「结构2」调用。
