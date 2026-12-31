# at-interior 功能扩展计划

来源：iMini V8.7.1 装修类命令（`docs/imini-reproduce-plan.md`「at-interior（装修设计）」节）。
状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 已实现 ✅

| iMini 命令 | 本包函数 | 文件 | 状态 |
|---|---|---|---|
| mini_closet | `at-interior:closet` / `ai-closet` | furniture.lsp | ✅ |
| mini_ggpm / gzlm / gzpm | `at-interior:cabinet` / `ai-cabinet`（平面） | furniture.lsp | ✅ |
| （柜体立面） | `at-interior:cabinet-elev` / `ai-cabinet-elev` | furniture.lsp | ✅ |
| （柜体剖面） | `at-interior:cabinet-sec` / `ai-cabinet-sec` | furniture.lsp | ✅ |
| mini_curtain | `at-interior:curtain` / `ai-curtain` | furniture.lsp | ✅ |
| mini_blgd_wall | `at-interior:glass-wall` / `ai-glass-wall` | furniture.lsp | ✅ |
| mini_elev_interior | `at-interior:elev-frame` / `ai-elev-frame` | ceiling.lsp | ✅ |
| mini_jianxian_plan | `at-interior:jianxian-plan` / `ai-jianxian-plan` | ceiling.lsp | ✅ |
| mini_jianxian_elev | `at-interior:jianxian-elev` / `ai-jianxian-elev` | ceiling.lsp | ✅ |
| mini_gypsumsec_cell | `at-interior:gypsum-sec` / `ai-gypsum-sec` | ceiling.lsp | ✅ |
| mini_elec_line | `at-interior:elec-line` / `ai-elec-line` | ceiling.lsp | ✅ |
| mini_light_plan | `at-interior:light-plan` / `ai-light-plan` | ceiling.lsp | ✅ |
| mini_woodsec / _floor、mini_mugongban、mini_jiaban | `at-interior:sec-wood` / `ai-sec-wood`（wood/ply/solid） | sec.lsp | ✅ |
| mini_glasssec | `at-interior:sec-glass` / `ai-sec-glass` | sec.lsp | ✅ |
| mini_stonesec | `at-interior:sec-stone` / `ai-sec-stone` | sec.lsp | ✅ |
| mini_steel（钢板）、mini_xg（型钢部分） | `at-interior:sec-steel` / `ai-sec-steel`（plate/i/h） | sec.lsp | ✅ |
| mini_jggk | `at-interior:sec-steel-frame` / `ai-sec-steel-frame` | sec.lsp | ✅ |
| mini_stonesec_wall | `at-interior:sec-stone-wall` / `ai-sec-stone-wall` | sec.lsp | ✅ |
| mini_weld_line | `at-interior:weld` / `ai-weld` | detail.lsp | ✅ |
| mini_flex | `at-interior:flex` / `ai-flex` | detail.lsp | ✅ |
| mini_tube | `at-interior:tube` / `ai-tube` | detail.lsp | ✅ |
| mini_hbsk | `at-interior:back-holes` / `ai-back-holes` | detail.lsp | ✅ |

共 22 个命令（22 交互入口 + 22 个 `ai-*` 无交互入口），5 个源文件 + 公共工具文件。

## 修复记录（2026-10-31 收尾时）

| 问题 | 修复 | 级别 |
|---|---|---|
| 依赖加载用 `(fboundp ...)`，ZWCAD 24.1s 无 `fboundp`，包加载即报错 | 改 `(if (null <fn>) (require 'ns:*))`（仓库通用写法） | P0 |
| 22 个交互入口用 `startundo`/`endundo`，ZWCAD 24.1s 无此二函数 | 统一改 `(command "_.UNDO" "Begin")` / `(command "_.UNDO" "End")` | P0 |
| `weld` 交互入口把 getkword 中文（角焊缝/对接焊缝）直接传给 `ai-weld`（期望 `fillet`/`butt`），且回车缺省误画对接焊缝 | 交互函数内映射中文→内部代号（同 sec-wood/sec-steel 模式） | P0 |
| `ai-elev-frame` 对闭合折线：末顶点重复首顶点 → 零长边生成退化多段线；`side=1`（内收）实际未生效 | 去除重复末顶点；side=1 按质心外侧取反侧 | P1 |
| `mi-light-symbol` 对空串块名（交互回车）直接 `tblobj ""` | ✅ 已完成（2026-12-28）：加 `(not (= blk ""))` 守卫，块存在性改用 `tblobjname "BLOCK"` 校验，空/nil/无效块名均走默认灯具符号 | ✅ P2 |

## CAD 实测记录

- 2026-10-31，ZWCAD 24.1s (LMS Tech) / MCP（192.168.1.53）：
  - `(startundo)` → `no function definition: STARTUNDO`（确认缺失）
  - `(fboundp ...)` → `no function definition: FBOUNDP`（确认缺失）
  - `vl-load-com` → T；`getvar "ACADVER"` → `24.1s (LMS Tech)`
  - ⚠️ 实测探针（一次无限 `entnext` 循环）导致该 CAD 主机离线（192.168.1.53
    100% 丢包），主机恢复后需补验：`UNDO Begin/End` 闭环、22 个 `ai-*` 冒烟。
- 静态验证：6 文件 `atlisp-lint` 0 错误；`--format-check` 通过；
  `check-lisp-pitfalls.py` 无可疑写法。

## 未实现（backlog）

| 优先级 | iMini 命令 | 项目 | 说明 |
|---|---|---|---|
| ✅ P1 | mini_zxmb | 装修面板 `ai-panel` | ✅ 已完成（2026-12-28）：`at-interior:ai-panel` + 交互 `at-interior:panel`（furniture.lsp，菜单「装修面板」）参数化装修面板（外轮廓+收口内框+背板 STITCH 填充+竖向分格+底部柜体门/拉手） |
| P1 | cdpm | 层板抽屉剖面 | 抽屉导轨/层板剖切大样 |
| P1 | mini_gypsumsec_wall | 轻钢龙骨板墙剖面 | 竖龙骨+双面石膏板+隔音棉剖面（mini_gypsumsec_cell 已覆盖吊顶侧） |
| P2 | mini_xg | 型钢截面面板 `ai-sec-steel-panel` | 型钢库选择面板（常用 H/I/板 一键出图） |
| ✅ P2 | mini_gdgpm | 高低柜 | ✅ 已完成（2026-12-28）：`at-interior:ai-gdgpm` + 交互 `at-interior:gdgpm`（furniture.lsp，菜单「高低柜」）高低柜组合平面（外轮廓+低/高柜分界+门分格+拉手）/剖面（低/高柜轮廓+对齐线+搁板） |
| ✅ P2 | mini_mfpm / mfdb | 门窗 | ✅ 已完成（2026-12-28）：`at-interior:ai-mfpm` / `at-interior:ai-mfdb` + 交互 `mfpm` / `mfdb`（doorwin.lsp，菜单「门窗平面」「门窗剖面」）门/窗/组合平面与剖面符号 |
| ✅ P2 | mini_znmf | 门窗（组合） | ✅ 已完成（2026-12-28）：合并入 mfpm/mfdb 的 `combo` 类型（左侧门+右侧窗） |
| P2 | mqblpm | 幕墙玻璃剖面 | 立柱+横梁+玻璃+胶缝 |
| P2 | cbj | 车边镜 | 柜侧车边镜/拉手剖切符号 |
| P2 | wire_cross | 线槽截面 | 线槽/桥架剖面符号 |
| ✅ P2 | ygpx | 圆管剖断线 | ✅ 已完成（2026-12-28）：`at-interior:ai-pipe-break` + 交互 `at-interior:pipe-break`（detail2.lsp，菜单「圆管剖断线」）沿 p1→p2 画双 S 形波浪剖断线（波幅/双线间距可调，缺省按线长 1/12、1/8），图层 `mi-tube` |

## 已知限制

- `ai-elec-line` 开关符号固定朝 +X 方向，非水平布线时朝向不自动适配（P2）。
- `ai-glass-wall` 的 `door-pos` 未做 0~1 范围校验，越界时门洞位置异常但不报错（P2）。
- `ai-elev-frame` 依赖 `entget` 的 10 组码取顶点，弧形段多的曲线按弦处理（P2）。
- 灯具/标高符号为固定尺寸（圆 r50、r15、字高 10/20/25），未按比例缩放（P2）。
- `mi-*` 工具函数为本包私有；若被 ≥2 个包复用，按归属规则提取到 `lib/src/`（P2）。

来源：iMini 装修类命令复现（`docs/imini-reproduce-plan.md`）。

## 第三轮（2026-11-17）

- ✅ 抽屉/层板剖面 `ai-drawer-sec`。
- ✅ 跌级吊顶剖面（灯槽）`ai-ceiling-step`。
- ✅ 墙面垫板 `ai-wall-pad`。

## 双线管动态绘制（✅ 2026-12-01）

- 从 `~/gd.lsp` 重构：696 行 → `pipe.lsp`，去掉注册表全局变量，改 `@interior:pipe-*` 配置。
- 新增 AI 入口 `at-interior:ai-pipe-double`（点表 + 宽/选项），交互入口 `C:GD` 保留动态预览。
- 几何：中心线偏移、斜接、弯头圆角、圆弧/直线封头、中心线 DOTE 层。
- 待 CAD 实测：三点 L 形管、宽度/封头/中心线选项、AI 入口返回图元表、配置恢复。

## 室内辅助简化版（2026-12-08，⬜ 未 CAD 实测）

- 新增 `interior-extra.lsp`，菜单组「室内2」，`@interior:ai-rock-wool` + 交互入口 `rock-wool`。
- 岩棉保温示意：矩形框 + 内部锯齿线（可传图案名额外填充），默认图层 `mi-insu`。
- 为**简化版**：几何轮廓正确、参数齐全、失败返回 nil 且只 `princ` 提示；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 岩棉通过（需先加载 at-interior.lsp 取 mi-* 辅助）。

## 补充（2026-12-08）

- 岩棉保温示意 4 个图元 CAD 实测通过（依赖包内 `mi-ensure-layer`，按包加载正常），状态提升为完整实现。

## 装修面板（✅ 2026-12-28）

- 落实 backlog P1 `mini_zxmb`：新增 `at-interior:ai-panel`（无交互）与
  `at-interior:panel`（交互，UNDO 包裹），菜单「装修工具」新增「装修面板」。
- 参数：`p1 p2 height panel-w trim cab-h`（缺省 2400 / 600 / 50 / 800，
  `cab-h=0` 不画柜体）。画法：外轮廓 + 收口内框 + 背板 STITCH 填充 +
  竖向分格线 + 底部柜体顶线/门分格/拉手短线；尺寸无效返回 nil 并 `princ`。
- 已验证：`atlisp-lint --only-errors` 0 错误、`--format-check` 通过。

## 补充九（2026-12-08）

- 新增 `at-interior:ai-pipe-single`（点表 + 全局宽度 LWPOLYLINE 的单线管），菜单「管道单线」；CAD 实测 3 点、宽度 150 生成正常。

## 高低柜组合（✅ 2026-12-28）

- 落实 backlog P2 `mini_gdgpm`：新增 `at-interior:ai-gdgpm`
  `(p1 p2 low-h high-h low-w depth doors typ)`（无交互）与
  `at-interior:gdgpm`（交互，UNDO 包裹），菜单「装修工具」新增「高低柜」。
- 参数缺省：low-h 800、high-h 2100、low-w 总宽40%、depth 600、doors 2、
  typ `"sec"`（可选 `"plan"`）。高低柜并排：低柜在 p1 端，高柜在 p2 端。
  平面画外轮廓、低/高柜分界、门分格与拉手；剖面画底边、低/高柜轮廓、
  分界竖线、低柜顶对齐线与搁板。尺寸无效返回 nil 并 `princ` 提示。
- 已验证：`atlisp-lint --only-errors` 0 错误、`git diff --check` 通过。

## 门窗平面与剖面（✅ 2026-12-28）

- 落实 backlog P2 `mini_mfpm / mfdb`（含 `mini_znmf` 组合）：
  新增 `at-interior:ai-mfpm` / `at-interior:ai-mfdb`（无交互）与交互入口
  `at-interior:mfpm` / `at-interior:mfdb`、`C:mfpm` / `C:mfdb`，
  菜单「装修工具」新增「门窗平面」「门窗剖面」；新文件 `doorwin.lsp` 已加入 `pkg.lsp`。
- `ai-mfpm` 参数 `(p1 p2 typ wall-thk side)`：typ `door`/`window`/`combo`；
  窗外框+内框+双玻璃线，门门垛线+门扇+90° 开启弧，组合为门+侧窗。
- `ai-mfdb` 参数 `(p1 p2 typ height sill)`：typ 同上；窗缺省高 1500/窗台 900，
  门/组合缺省高 2100；窗外框+内框+中梃+水平分格线，门外框+门扇+拉手。
- 图层 `mi-mf`；缺端点/零长/非正尺寸或窗台高>=高度返回 nil 并 `princ`。
- 已验证：`atlisp-lint --only-errors` 0 错误、`git diff --check` 通过。

## 圆管剖断线（✅ 2026-12-28）

- 落实 backlog P2 `ygpx`：新增 `at-interior:ai-pipe-break (p1 p2 amp gap)`（无交互）
  与 `at-interior:pipe-break`（交互，UNDO 包裹），菜单「装修工具」新增「圆管剖断线」。
- 参数：p1 p2 剖断线两端点；amp 波幅（缺省 线长/12）；gap 双线间距
  （缺省 线长/8）。沿 p1→p2 取 12 段正弦起伏，垂直方向 ±gap/2 生成两条平行
  LWPOLYLINE 折断线；缺点/零长/负参数返回 nil 并 `princ` 提示。图层 `mi-tube`。
- 已验证：`atlisp-lint --only-errors` 0 错误、`git diff --check` 通过。

## 剖面节点构造生成器（✅ 2026-12-31，MUCAD-P1-2）

- 新增 `node.lsp` 并加入 `pkg.lsp` FILES：`at-interior:ai-node` 统一生成 12 类节点
  （玻璃/石材/木作/硬包/龙骨/型钢/角钢/焊缝/抽屉/线性灯/预埋板/构造层），
  复用既有 `ai-sec-*`/`ai-weld`/`ai-drawer-sec` 几何；新增硬包/轻钢龙骨板墙/角钢/
  线性灯/预埋板/构造层参数化几何；自动材料标注+图例；`ai-node-audit` 校验几何/图层/标注；
  参数越界统一在生成前拒绝；`scale` 控制字高/图例随出图比例。
- `ai-node-search`/`ai-node-insert` 复用 `std-details`（`std:ai-search`/`std:find`/
  `std:insert`/`at-library:ai-standard-node`）与 `at-library` 图库（`library:search`/
  `library:insert`/`at-library:ai-search-all`/`at-library:ai-insert-with-attrs`），
  缺失显式降级；`ai-node-section-link` 复用 `at-arch:ai-section-cut`/`ai-section-mark`
  实现平面剖切联动。
- 旧 `sec-*`/`ai-sec-*`/`ai-weld`/`ai-drawer-sec`/`ai-wall-pad` 未改动，行为回归见
  `tests/detail-nodes.lsp`。
- 真机验证（AutoCAD 24.1s / MCP，临时 Drawing15，不保存关闭）：加载 `node.lsp` 与
  `tests/detail-nodes.lsp` 后 `(@tests:detail-nodes-run)` → pass 118 / fail 0；
  覆盖 12 类节点生成与几何/图层/标注校验、参数越界拒绝、1:1/1:5 字高、旧 sec-* 回归、
  std-details 检索/插入与缺失降级、剖切联动。真机环境缺少 STITCH/SAND/SLANT/CONCRETE
  填充图案，`mi-hatch`/`mi-hatch-ring` 增加图案不可用时 ANSI31/SOLID 回退（图案存在时行为不变）。
- 未验证：在线图库 24,699 符号实际联网检索/插入、本地/元数据图库 dwg 属性回填、
  其他 CAD 平台（ZWCAD/GStarCAD/BricsCAD）与大规模图纸性能。
