# iMini 未列入命令覆盖审计（2026-11-30）

> 数据源：`docs/imini-modules.json`（FAS 内 419 命令；303 已列入 iMini 复现计划，131 未列入）。
> 方法：按命令分类 + 本仓库现有函数做**功能级**核对（不按 `mini_*` 命令名直接 grep，名字级匹配会误判）。
> 结论用于排期，不代替逐条 CAD 实测。

## 1. 总量

| 项 | 数量 |
|---|---:|
| FAS 命令总数 | 419 |
| 已列入复现计划 | 303 |
| 未列入（本次审计对象） | **131** |
| 其中在 Autoload/面板、不算漏项 | 13 |

## 2. 按分类分布

| 分类 | 未列入数 | 现有覆盖判断 | 建议 |
|---|---:|---|---|
| 其他（开发/杂项） | 23 | 多数是 `mini_fas_*`、菜单、GBK 转换等工具 | **只做已有需求的**：GBK/UTF8、PLT 转 DWG 已由 at-session 覆盖；其余低优先 |
| 图层/线型/颜色 | 19 | `at-layer` 的 `SLLAY*` 连击已覆盖开关/冻结/锁定/隔离/解冻/解锁；`at-layout` 有视口图层 | 已覆盖大部分；补图层状态保存/恢复与 `vplayer` 匹配 |
| 编辑/变形 | 13 | `at-edit` 有复制/移动/对齐/组/多段线布尔；`mini_oleimage_crop` 未覆盖 | 补裁剪 OLE、去重对齐；组已由 `@block:ai-group-*` 覆盖 |
| 图库/符号/箭头 | 10 | `at-arch/symbol-extra` 已有 7 种箭头、序号球、剖切符；`mini_furniture`/`mini_mmtj` 未覆盖 | 箭头已覆盖；家具布置/门窗表另评 |
| 文字/词库 | 10 | `at-text/match.lsp` 已有字高/样式/内容/角度/X/Y 六连；日期文字、屏幕选字部分覆盖 | 补日期文字与 `mini_cht` 组合字 |
| 剖面/立面/详图 | 9 | `at-arch` 有剖切符/剖面号；`mini_*pm` 系列（墙/梁/板/门窗剖面）未覆盖 | 高价值但需样图，先不做 |
| 设置/面板/菜单 | 8 | 内核 `@::panel-dialog`/`@::set-hotkey` + at-sidebar 覆盖 | 不重复做 |
| 装修材料截面 | 7 | `at-interior` 已有石材/玻璃/钢板/木工板等截面（部分）；`mini_mfdb`/`mini_woodsec_floor` 未覆盖 | 补面板/木地板截面 |
| 选择/隔离/锁定 | 6 | `at-select` 已有快速/链式/触碰/框内外清空；`mini_wipeout` 由 at-edit 覆盖 | 基本覆盖 |
| 文件/图片/导出 | 6 | at-session 有 GBK/UTF8、PLT→DWG、时间戳另存；`image2ole` 由 ole 覆盖；`create_image`/幻灯片未覆盖 | 补截图/幻灯片导出 |
| 曲线/路径 | 5 | at-edit 有多段线布尔/相交；`mini_hm`（道路）未覆盖 | 道路类归 road-cross/at-edit |
| 墙体 | 4 | at-arch 有墙/墙宽/完成面；`wall_area` 未覆盖 | 补墙面积统计 |
| 图框/布局/打印 | 4 | at-pm/at-layout 覆盖图框与视口开关；`mini_tk` 套图框已有 | 基本覆盖 |
| 图块/属性 | 2 | `mai_edatt` 属性编辑、`mini_matchprop` 相同刷 | 相同刷已由 `ai-match-props` 覆盖 |
| 填充/图案 | 2 | at-hatch 有修复显示/自定义图案 | 基本覆盖 |
| 标注/标高 | 1 | `mini_layer_killdollar` 实际是层名清理，已由 at-layer 覆盖 | 已覆盖 |
| 房间/面积 | 1 | at-planning `room.lsp` 已覆盖房间面积 | 已覆盖 |
| 门窗 | 1 | at-arch 门窗编号/表已覆盖 | 已覆盖 |

## 3. 建议补的缺口（按价值）

| 优先级 | 缺口 | 建议落点 | 理由 |
|---|---|---|---|
| P1 | 图层状态保存/恢复 + vplayer 匹配 | `at-layer` / `at-layout` | 高频制图，现有仅部分 |
| P1 | 墙面积统计（按层/房间） | `at-stat` 或 `at-arch` | 与 room.lsp/at-stat 面积能力可复用 |
| P1 | 日期文字 / 组合字 | `at-text` | 纯 LISP，低风险 |
| P1 | 截图/幻灯片导出 | `at-session` | 已有 at-plot 截图能力可复用 |
| P2 | 墙/梁/板/门窗剖面系列 | `at-arch` | 需样图与构造规则，范围大 |
| P2 | 家具布置 / 门窗表 | `at-interior` / `at-arch` | 需图库资源 |
| P2 | 木地板/石材截面补充 | `at-interior` | 需材料数据 |
| P3 | `mini_fas_*`、菜单/面板工具 | dev-tools | 开发工具，不是绘图功能 |

## 4. 明确不做

- `mini_fas_*`（FAS 改名/查看）、`mini_menu*`、`mini_close_toolbar`：开发/宿主工具。
- 需要 .NET/EXE/面板 DLL 的命令：`mini_create_image*` 若依赖外部截图 DLL，先确认。
- 未拿到正文/样图的剖面系列：不凭命令名扩写参数。

## 5. 下一步

1. 对 P1 四项各出 1 份可数值验收的执行书（文件/函数/验收值）。
2. P2 先找论坛/公众号样图，确认交互与构造规则后再立项。
3. 本审计只覆盖“未列入”的 131 条；已列入 303 条的完成度仍以各包 `PLAN.md` 为准。
