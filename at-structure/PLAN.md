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
- ⬜ 板负筋/正筋（`ban-fj` / `ban-zj`）
- ⬜ 门钢构件表（`mggl`）、区隔提料重排（`bhtlcp`）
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
