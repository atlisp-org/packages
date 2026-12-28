# at-landscape 功能扩展计划

来源：iMini V8.7.1 景观类命令（`/media/data/Public/raw/iMini/`，菜单 `imini.mnu` + `iMini工具说明.txt`）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已实现 ✅

| iMini 命令 | 本包函数 | 文件 | 状态 |
|---|---|---|---|
| mini_shrub_edge | `at-landscape:shrub-edge` / `ai-shrub-edge` | plant.lsp | ✅ |
| mini_grass | `at-landscape:grass` / `ai-grass` | plant.lsp | ✅ |
| mini_plant_text | `at-landscape:plant-text` / `ai-plant-text` | plant.lsp | ✅ |
| mini_mmtj / mmtj_hatch | `at-landscape:mm-list` / `ai-mm-list` | plant.lsp | ✅ |
| mini_tree_style 沿线布树 | `at-landscape:tree-line` / `ai-tree-line` | plant.lsp | ✅ |
| mini_area_landscape | `at-landscape:area` / `ai-area` | area.lsp | ✅ |
| mini_add_path | `at-landscape:add-path` / `ai-add-path` | path.lsp | ✅ |
| mini_remove_path | `at-landscape:remove-path` / `ai-remove-path` | path.lsp | ✅ |
| mini_lxlc | `at-landscape:mileage` / `ai-mileage` | path.lsp | ✅ |
| mini_jzd | `at-landscape:jzd` / `ai-jzd` | path.lsp | ✅ |
| 明经需求：范围内随机高程点 | `at-landscape:random-elevation` / `ai-random-elevation` | survey.lsp | ✅ |
| 明经需求：断面线及桩号 | `at-landscape:section-lines` / `ai-section-lines` | survey.lsp | ✅ |
| 明经需求：高程点分层设色 | `at-landscape:elev-color` / `ai-elev-color` | survey.lsp | ✅ |
| 明经需求：高程点内插（两点线性） | `at-landscape:interp-elev` / `ai-interp-elev` | survey.lsp | ✅ |

> 2026-10-31 需求来源与取舍见 `../docs/forum-requirements-2026-10-31.md`。

## CAD 实测记录（2026-10-30，AutoCAD 24.1s / MCP）

- `ai-area`：ename 列表与单个 ename 均可，填充开/关正常，文字 `20 m2`
- `ai-add-path 2000 1000`：2 条边界 + 18 条桥板线
- `ai-remove-path 2000 "ANSI31"`：2 条边界 + HATCH；图案不存在时只画 2 条边界，无残留
- `ai-mileage 5000 0`：`K0+000 K5+000 K10+000 K15+000`
- `ai-jzd "JZ"`：4 组「圆 + 点 + JZ1..JZ4」

### survey.lsp 真机回归（2026-11-01，AutoCAD 24.1s / MCP）

| 用例 | 调用 | 实测结果 |
|---|---|---|
| 随机高程点 | `(at-landscape:ai-random-elevation ent 30 5.0 15.0 2)` | 60 个图元 = 30 POINT + 30 TEXT，30 点全部在闭合线内，Z 5.21~14.70，文字两位小数 |
| 断面线 | `(at-landscape:ai-section-lines ent 20000 10000 0)` | 6 条 LINE + 6 个 TEXT；线长 20000、与水平路线垂直；桩号 K0+000~K100+000 |
| 分层设色 | `(at-landscape:ai-elev-color ss nil)` | 30 个点按实际高程均分 5 段改色（颜色 1/2/3/5/6） |
| 自定义区间 | `(at-landscape:ai-elev-color ss '((5 10 1) (10 15 3)))` | 30 个点只出现颜色 1/3，按区间正确分色 |

### 高程点内插真机回归（2026-11-07，AutoCAD 24.1s / MCP）

| 用例 | 调用 | 实测结果 |
|---|---|---|
| 基本内插 | `(at-landscape:ai-interp-elev '(0 0 0) '(100 0 10) 4 2)` | 8 个图元 = 4 POINT + 4 TEXT；点为 (20 0 2)(40 0 4)(60 0 6)(80 0 8)，文字 2.00/4.00/6.00/8.00，全部在 ELEV-POINT 层 |
| 重合点 | `(at-landscape:ai-interp-elev '(5 5 5) '(5 5 5) 3 2)` | 返回 nil，entlast 不变，仅 princ 提示 |
| 距离 < 1e-6 | `(at-landscape:ai-interp-elev '(0 0 0) '(0 0 0.0000001) 3 2)` | 返回 nil，entlast 不变 |
| ename 输入 | 两个 POINT 作 p1/p2，n=2 | 生成 4 个图元，点为 1/3、2/3 处 |
| TEXT 输入 | POINT (100 0 10) 与文字 "30.00" | Z 按文字值 30 内插，prec=1 时文字 16.7/23.3 |
| UNDO 回退 | UNDO Begin → 内插 → End → U | 一次 U 后 entlast 恢复到内插前 |

同一组用例在 ZWCAD 2026 上复测通过（含 n=0 钳到 1、n=200 钳到 100、prec=9 钳到 6、
传入 LINE ename 返回 nil）。

未测：退化范围（点数 <3 的点表）。当前实现会在 `loop-pts` 返回 nil，理论安全。

## 未实现（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P2 | 苗木图例表 | iMini 的苗木表带图例缩略图（需块预览），当前只有名称/数量/面积 |
| P2 | 铺装分色规则 | `ai-area` 目前随机浅色，未按铺装材料表取色 |
| P2 | 与 landscape-plants 包合并评估 ✅ | 已完成评估：不合并（vendor 闭源图块库 vs core 绘图命令集），保持独立包并按块名/图元互操作；详见 `EVAL-landscape-plants.md` |

## 合并评估结论（2026-12-28）

- **结果**：不合并 `landscape-plants`。两者无同名函数/命令/菜单，无调用或依赖关系；
  `landscape-plants` 是 vendor 闭源第三方插件（仅 `landscape-plants:xxlh` 入口 + 编译资源，
  清单声明的 `xxlh.vlx` 当前仓库缺失），`at-landscape` 是 core 可审计的 AutoLISP 绘图命令集。
- **理由**：授权需原作者确认、二进制源码不可 lint/审计、合并会破坏已有加载路径与菜单契约，
  且功能无重复；两包可同时安装，`at-landscape` 的苗木标注/统计/布树只按块名与图元工作，
  可直接处理 XXLH 插入的图块。
- **落地**：评估报告 `EVAL-landscape-plants.md` 记录对比、风险、互操作现状与再评估触发条件；
  本次不修改运行代码，既有接口与菜单契约不变。

## 已知限制

- 面积换算默认 mm²→m²（1e-6），米制图纸需显式传系数。
- 里程标注按曲线等距取点，圆角处桩号位置按弧长计算。
- 词库仅内置灌木/乔木名各数十条，可在 `shrub-names.txt` / `tree-names.txt` 追加。
- 随机高程点为均匀分布，未做最小间距控制；点位密集时高程文字可能重叠。
- 断面线按弧长等距布置，圆角处不单独加密；断面线半长由调用方给定，不做图幅裁剪。

## 景观补强（landscape-extra.lsp，2026-12-08）

已落地的参数化简化版（菜单「景观2」，**未 CAD 实测**）：

- **河道线（P1）**：`@land:ai-river` — 沿折线两侧偏移 width/2 的两条边线。
- **铁路（P1）**：`@land:ai-railway` — 双轨线 + 等距枕木短线。
- **示坡线（P1）**：`@land:ai-slope-ticks` — 沿曲线按间距布垂直短线。

后续（P2）：河道断面（河底/护岸/水面填充）、铁路道床与曲线超高、枕木长度按道床宽、
示坡线按坡度值自动判向、河道/铁路自动加图层与线型（CENTER/DASHED）。

## CAD 实测（2026-12-08）

- 3/3 通过。示坡线参数名由 length 改为 tick-len——`length` 是内置函数，动态作用域下被形参覆盖会让内部调用报「函数错误: 15.0」。

## 补充（2026-12-08）

- 河道线/铁路/示坡线 CAD 实测：河道 2 条边线、铁路 11 个图元、示坡线 7 条；依赖 path.lsp 的 `at-landscape:offset-pts`，按包加载正常。状态提升为完整实现。
