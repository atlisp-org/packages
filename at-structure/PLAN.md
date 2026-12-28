# at-structure 功能扩展计划

来源：三领设计 SLdesign（`docs/sldesign-reproduce-plan.md`、`docs/sldesign-bytecode-analysis.md`）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已完成 ✅

| 能力 | 入口 | 来源 |
|---|---|---|
| 焊缝符号（8 型 + 现场旗标） | `ai-weld` / `SLHHF` `XTH` | SLdesign 焊缝 |
| 钢板重量 / 型钢截面 / 选筋表 / 钢筋改写 | `ai-plate-weight` `ai-steel-section` `ai-rebar-table` `ai-rebar-set` | SLdesign `amkg` `sl-xgjm` `sl-gjb` |
| 型材型号库（9 类 525 条 + 双拼截面 + DCL 面板） | `ai-steel-profile*` / `XCSEL` | SLdesign `css` / `xcwj` |
| 钢筋点、成排布置、钢筋标注 | `ai-rebar-dot` `ai-rebar-row*` `ai-rebar-label` / `GANGJIND` `GJTH` | SLdesign `gangjind` `gjth` `gxgj` |

## 待实现

- ⬜ 箍筋绘制/改写（`hguj` / `gujin`）：带 135 度弯钩的矩形箍筋
- ✅ 板负筋/正筋（`ban-fj` / `ban-zj`）：`slab-rebar.lsp` 提供 `at-structure:ai-slab-rebar` / `ai-slab-rebar-text` 与命令 `BAN-ZJ`/`BAN-FJ`（两端弯钩 + 标注，kind 支持 `bottom`/`top` 及 `正筋`/`负筋`/`ban-zj`/`ban-fj` 别名），已补纯逻辑自测
- ✅ 门钢构件表（`mggl`）、区隔提料重排（`bhtlcp`）：`portal-frame.lsp` 保留门钢专用列（编号/类别/规格/材质/长度/数量/单重/总重/备注 + 合计），补命令别名 `MGGL`；`takeoff.lsp` 新增区隔解析 `takeoff-zone`（`区隔1`/`区隔 A`/`1区`/`A区`）、按区隔分组重排 `takeoff-reorder-rows` / `ai-takeoff-zoned`、重排提料表 `ai-takeoff-reorder-table`（序号/区隔/规格/长度/数量/单重/总重 + 合计）、交互 `takeoff-reorder` 与命令 `BHTLCP`，并补纯逻辑自测
- ✅ 型材型号库扩充（不等边角钢、方矩管、冷弯型钢、圆管/圆钢，525 条）2026-11-17

## 第二轮新增 ✅ 2026-11-17

- `stirrup.lsp`：矩形箍筋绘制（135 度弯钩）+ 箍筋文字改写（级别/直径/间距/肢数）
- `slab-rebar.lsp`：板正筋 / 板负筋（两端弯钩 + 标注）
- `takeoff.lsp`：构件提料表（解析构件文字 → 汇总数量/单重/总重 → 画表）

在 `.55`（AutoCAD 2022 + 天正 T20）实测通过。

## 仍待实现

- 门钢构件表专用列（柱/梁/檩条分类、材质列）
- 钢轨（QU70/80/100/120）未入库：截面非 I 形，需专用几何，暂缺
- 工字钢/槽钢/角钢的 Ix/Wx 为几何计算值（A/g 为表值），如需真值需补三张表
- 箍筋弯钩按规范自动计算（抗震 10d/75mm 取大，已按 10d 实现，未区分抗震等级）

来源：三领设计 SLdesign（`docs/sldesign-reproduce-plan.md`）、iMini（`docs/imini-reproduce-plan.md`）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 第三轮（2026-11-17）

- ✅ 门钢构件表 `ai-portal-frame-table` / `ai-portal-frame-from-texts`（类别/材质专用列 + 合计）。
- ✅ 型材库补钢轨 QU70/80/100/120（A/g 表值；Ix 未录真值，接口返回 nil）。
- ⚠ 工字钢/槽钢/角钢的 Ix/Wx 仍为几何计算值。

## 论坛需求：紧固件参数化图库（✅ 2026-11-28）

- 新增 `fastener-data.lsp`（M6~M24 七档 GB 数据）与 `fastener.lsp`。
- `at-structure:ai-fastener` / `ai-fastener-text` / `fastener` / `C:FASTENER`；`结构工具` 菜单已注册。
- 主/侧/两视图；螺栓螺纹长度按 GB/T 5782 分三档；螺母孔用 0.85d，垫圈用 d1/d2/h。
- 待 CAD 实测：M12x50 主视 20.03×18、侧视 57.5/头宽 18/杆 12/螺纹 30；M6 对角 11.05、对边 10；未知规格零图元。

## SLdesign P1：锚栓与型心（✅ 2026-11-30）

- 新增 `anchor.lsp`：锚栓侧视图、闭合图元形心标注。
- 螺栓/螺母/垫圈已由 F7 紧固件覆盖，本文件只补锚栓与形心。

## 住建局职责映射：抗震与超限（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（职责 9~11「抗震设防监督管理 / 超限高层专项审查」）。

- ✅ **R3.1 超限判定**：新增 `overlimit.lsp`（A 级高度表、高宽比表、双项判定、
  `at-structure:ai-overlimit`、菜单挂「结构抗震」）；`atlisp-lint` 0 error；**CAD 实测通过**
  （框架 7 度 55/15 → 限高 50 超限、框剪 7 度 110/20 → 双项满足、8.5 度 → 35、全角名归一 → 120）。
- ✅ **R3.2 抗震设防审查表（CSV，2026-12-07）**：新增 `at-structure:seismic-sheet-rows` /
  `ai-seismic-sheet` / `seismic-sheet-save` / `seismic-sheet`；8 列审查表（表头 + 1 行：
  烈度/场地/分组/体系/高度/宽度/超限项/结论），复用 `seismic:amax` 与
  `seismic:period-of-ground-motion`；**CAD 实测通过**
  （框架 7 度 55/15 场地 II 第一组 → 超限项含「高度」、结论含 amax 0.08 / Tg 0.35s；
  框剪 110/20 → 未超限；`overlimit-csv` 写 CSV 223 字节）。
  ⬜ 未做：`at-pm` 图框 + `at-plot` 出 PDF。
- ✅ **R3.3 限值校核（2026-12-28）**：`overlimit.lsp` 限值已复核并更新——
  A 级高度按 GB50011-2010（2016年版）表6.1.1（修正框架-核心筒 150/130/100/90/70、
  筒中筒 180/150/120/100/80），高宽比按 JGJ3-2010 表3.3.2，并注明 GB55002-2021；
  8 度 0.20g/0.30g 新增显式 `accel` 参数（`*-accel` 接口与 `seismic-sheet` 的 `accel` 键），
  保留 8.5 历史别名兼容；新增 `at-structure:overlimit-limits-valid-p` / `-limits-set`
  供地方超限细则校核后覆盖限值表，结果新增 `accel`/`liedu-label`/`basis`；README/自测同步更新；
  `atlisp-lint` 0 error。
- ⬜ **R3.4 规则性判定**：平面凹凸/长宽比/竖向刚度突变等需模型或人工，先在报告中列为「需人工补充」。

## 结构辅助简化版（2026-12-08，⬜ 未 CAD 实测）

- 新增 `structure-extra.lsp`，菜单组「结构2」，6 个 `@structure:ai-*` 参数化入口 + 交互入口：
  通信天线塔、梁端加腋、肘板、牙口、边板、布孔。
- 均为**简化版**：几何轮廓正确、参数齐全、失败返回 nil 且只 `princ` 提示。
- 状态：`atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 6/6 通过：天线、加腋、肘板、牙口、边板、布孔。

## 补充三（2026-12-08）

- 新增焊缝符号（基准线+三角符号+文字）；菜单「结构3」；CAD 实测通过。

## 补充（2026-12-08）

- 通信天线（6）、大板加腋（1）、肘板（1）、牙口（1）、边板（4）、布孔（11）、焊缝线（5）经 CAD 实测，状态提升为完整实现。

## 楼层标高表（⏸ 暂缓记录，2026-12-20）

- 参考对象：`~/tmp/H绘层高表.vlx`（命令 `HCGB`，读取 `WMASS.OUT` 生成「结构楼层标高表」）。
- 已用 `atlispcc` 解包反编译分析，产物在 `/tmp/opencode/hvlx/`；仅作参考，**不要直接改反编译源码**。
- 后续方向：**以 PKPM 模型为主**（直接读取 PKPM 模型数据，而不是只依赖 `WMASS.OUT` 文本输出）。
- 重构时建议放入 `at-structure`，拆分纯解析/计算/UI/绘图层，保留 `HCGB` 兼容入口，并补 `at-structure:ai-floor-table` 无交互入口。
- 待办：收集 PKPM 模型样本与期望表格格式后再实现；当前不启动。
