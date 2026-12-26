# 应用包功能扩展计划总索引

> 每包一份 `<pkg>/PLAN.md`。状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成
> 优先级标记：P0 必做 / P1 重要 / P2 可选。工时为 PLAN 内汇总的粗估。
> 自动生成的分层/PLAN 状态见 [`docs/packages.md`](docs/packages.md) 与 [`docs/plan-status.md`](docs/plan-status.md)。
>
> **2026-11-30**：AutoCAD-CS 技术落地（应用包 perf/支持包、私有交付哈希、
> at-sidebar 版本矩阵、文字避让、纯逻辑自测）见
> [`docs/autocad-cs-gains-20261130.md`](docs/autocad-cs-gains-20261130.md)。

> **2026-12-08**：贱人工具箱 6.6 功能清单 **558/558 全部实现**（简化/受限 0），
> 详见 [`docs/jianren-toolbox-6.6-inventory.md`](docs/jianren-toolbox-6.6-inventory.md)。
> 剩余为 27 个原版 DCL 对话框的 UI 复刻、跨 CAD 回归与发布。

> **2026-12-25**：好逐易官网对齐开发计划（2026-12-26 ~ 2027-02-27，≈148h），
> 详见 [`docs/feature-plan-20261225-haozhuyi.md`](docs/feature-plan-20261225-haozhuyi.md)
> （含逐任务函数签名/JSON schema/配置/测试夹具/验收命令/9 周排期/需求追踪矩阵）。
> 主线：图纸深度抽取/数据治理/风险诊断/审图规则（W1）→ 装配式 BOM/BIM 4D/数字交付包/
> 施工场地（W2）→ 智能建筑点位台账/版本审计/三案例演示（W3）；标注了不做项与跨仓边界。
>
> **2026-12-25 战略层**：12 个月战略目标见
> [`docs/strategy-20261225.md`](docs/strategy-20261225.md)：五大支柱（数据底座/审图/
> 智能建造交付/智能建筑/AI 原生生态）、北极星指标「端到端工作流数」、2027 年季度里程碑与
> KPI 仪表盘、跨仓分工与不做清单；官网对齐计划是其第一执行波（W1.1~W1.3、W2.1~W2.3 已完成）。
>
> **2026-12-25 下一阶段计划**：[`docs/feature-plan-20261225-phase2.md`](docs/feature-plan-20261225-phase2.md)
> —— Q1 剩余（W1.4/W2.4/W3.1~W3.3/A6 硬化）+ 2027 Q2 行业化深化 + Q3 平台化生态 +
> Q4 规模化闭环（WBS、季度双周排期、门禁、风险、最近两周 backlog）。
> **执行记录**：Part A~D 首轮实现已落地（见文末 §9），含 `at-site`/`at-bms`/`at-pm version`、
> 专业治理包、脱敏、模型比对、schema/发布/工作流/演示/培训/支持文档；待补实测项按 §9 与各包 PLAN 跟踪。
>
> **2026-12-26 AI 识图/绘图**：专业识图/绘图实施计划见
> [`docs/ai-drawing-vision-plan.md`](docs/ai-drawing-vision-plan.md)；
> 首批落地 `atlisp.drawing-facts.v1` / `atlisp.design-spec.v1` 契约与
> `docs/bench/drawings/` 基准骨架、`scripts/eval_drawings.py` 评测脚本（阶段 0）。
>
| # | 包 | 规模(lsp/defun) | 状态 | 核心扩展点（Top3） | 总工时 |
|---|----|----------------|------|-------------------|--------|
| 1 | acmecad2021 | 2/1 | ✅ | ext:launch 提取；菜单乱码修复；批量转换 CLI | ≈11h |
| 2 | agan-cal | 4/36 | ✅ | 运算符扩展；结果随层；Regexp→lib:re；距离/面积计算 | ≈12h |
| 3 | agan-vport-syn | 2/1 | ✅ | 下载死循环修复；启动/停止命令；LISP 降级同步 | ≈12h |
| 4 | aigc | 3/4 | ✅ | 图纸审查落地；生成超时反馈；删占位菜单(aigc:hello 未定义) | ≈17h |
| 5 | align-all | 2/2 | ✅ | vl-sort 替换 O(n²)；列对齐；自动行距；undo 统一 | ≈7h |
| 6 | align-array | 2/35 | ✅ | 未定义函数 S_PGON/c:ent_DQPL 修复(P0)；硬编码路径；布局空间支持 | ≈25h |
| 7 | al-plate | 3/3 | ✅ | dyndraw 落图+标注(P0)；转角构件死配置实现；展开数据表 | ≈14h |
| 8 | alt-run | 2/1 | ✅ | ext:launch 并入；下载失败提示；带参启动 | ≈2.5h |
| 9 | at-3d | 3/2 | ✅ | (in-package :cl) 包冲突(P0)；实体剖切；切片循环统一 | ≈12h |
| 10 | at-arch | 5/19 | ✅ | at-arch:hello 占位菜单(P0)；面积汇总表出图；房间批量命名 | ≈15h |
| 11 | at-block | 18/95 | ✅ | set-number 重复定义(P0)；动态块替换；备份文件残留(P0) | ≈25h |
| 12 | at-cnc | 4/14 | ✅ | vl-sort 比较函数恒真(P1)；多遍加工；刀具库 | ≈23h |
| 13 | at-color | 2/38 | ✅ | 改色按钮映射错乱(P0)；(exit)终止运行时(P0)；真彩→索引转换 | ≈21h |
| 14 | at-curve | 14/26 | ✅ | 悬空检查崩溃/漏检LINE(P0/P1)；spline2lwpl exit+顶点数(P0/P1)；fillet 三段去重 | ≈32h |
| 15 | at-dim | 11/21 | ✅ | true-value 置空非复原(P1)；cutting-symbol 三处拼写bug(P1)；尺寸链/批量对齐 | ≈32h |
| 16 | at-documents | 2/17 | ✅ | 22个.libdoc全部缺失(P0)；文档覆盖 lib/src(58 ns)；(exit)修复(P0) | ≈22h |
| 17 | at-elec | 2/8 | ✅ | @::*prefix* 未定义双崩(P0)；dyndraw 用法错误；配电箱回路统计 | ≈29h |
| 18 | at-evac | 11/122 | ✅ | E1~E5、网格/CA、烟雾耦合、@runtime 定时器叠加层动画 | ≈70h |
| 19 | at-green | 2/22 | ✅ | 绿建评分（控制/评分/加分、控制项归零）；指标外置；绿色建材申报表 | ≈10h |
| 20 | at-hvac | 5/14 | ⬜ | | |
| 21 | at-lab | 20/39 | ⬜ | | |
| 22 | at-layer | 2/8 | ⬜ | | |
| 23 | at-layout | 9/19 | ⬜ | | |
| 24 | at-linetype | 3/6 | ⬜ | | |
| 25 | at-material | 2/31 | ✅ | 材料设备目录 CSV 导入；允许/限制/禁止/未登记检查；材料表汇总 | ≈6h |
| 26 | at-math | 12/74 | ⬜ | | |
| 27 | at-nlp | 4/9 | ⬜ | | |
| 28 | at-number | 3/3 | ⬜ | | |
| 29 | at-planning | 3/14 | ⬜ | | |
| 30 | at-plot | 7/23 | ✅ | 文件夹多图纸批打队列（顺序执行/逐图失败隔离）；参数化 PDF 打印 | ≈6h |
| 31 | at-pm ⚠子模块 | 19/93 | ⬜ | | |
| 32 | at-purge | 3/61 | ✅ | 不同属性合并重线 mini_line_union2(P2)；空选忽略属性合并(P2)；打断并删除短线 mini_break_erase(P2) | ≈11h |
| 33 | at-select | 7/58 | ✅ | fastsel 沿线触碰/范围选项(P2)；链式支持 DIMENSION/SOLID/3DFACE(P2)；过滤引擎扩展(P2) | ≈10h |
| 34 | at-session | 3/14 | ⬜ | | |
| 35 | at-sidebar | 3/9 | ⬜ | | |
| 36 | at-stat | 3/3 | ⬜ | | |
| 37 | at-structure | 11/51 | ⬜ | | |
| 38 | at-text | 20/141 | ⬜ | | |
| 39 | at-validate | 8/75 | ✅ | 规则引擎 + 图签规则；消防规则集；意见书出图（表格/图框/PDF） | ≈30h |
| 40 | at-wsad | 3/5 | ⬜ | | |
| 41 | at-xdata | 3/6 | ⬜ | | |
| 42 | autohotkey | 2/1 | ⬜ | | |
| 43 | base | 29/159 | ⬜ | | |
| 44 | block-update | 2/4 | ⬜ | | |
| 45 | block-view | 4/338 | ⬜ | | |
| 46 | boundary | 3/6 | ⬜ | | |
| 47 | cmd-ext | 3/0 | ⬜ | | |
| 48 | composing | 4/7 | ⬜ | | |
| 49 | dev-tools ⚠子模块 | 23/158 | ⬜ | | |
| 50 | dim-leader | 3/75 | 🔄 | 写图安全(*error*/回滚/图层)；text-box 按 TBOX2 重算 72/73；布局 5/7/8 接 obstacles；选择范围+试运行 | ≈43h |
| 51 | doslib | 2/2 | ⬜ | | |
| 52 | everything | 3/1 | ⬜ | | |
| 53 | flange | 3/2 | ⬜ | | |
| 54 | fonts | 4/27 | ✅ | iMini style_any/hz/khz + font_list 复现 | ≈5h |
| 55 | game-wzq | 2/1 | ⬜ | | |
| 56 | gis-tools (无pkg.lsp) | 0/py | ⬜ | | |
| 57 | helloworld | 2/1 | ⬜ | | |
| 58 | landscape-plants | 2/1 | ⬜ | | |
| 59 | list-rec-wxh | 2/5 | ⬜ | | |
| 60 | lpsidemenu | 3/4 | ⬜ | | |
| 61 | mark-order | 3/4 | ⬜ | | |
| 62 | networkx | 5/3 | ⬜ | | |
| 63 | ocr | 3/1 | ⬜ | | |
| 64 | ole | 2/20 | ✅ | iMini image2ole + oleimage_crop 复现 | ≈4h |
| 65 | opendcl | 3/2 | ⬜ | | |
| 66 | pdftk | 3/16 | ✅ | 页面旋转/按页提取/有序合并；盖章同步等待、跳过已盖章、失败汇总；下载改用 @:: API | ≈9h |
| 67 | prefabricated-building | 8/34 | ✅ | 装配率计算（五类权重/等级/CSV）；出图与构件自动统计待做 | ≈8h |
| 68 | psk-tools | 31/561 | ⬜ | | |
| 69 | qrencode | 2/3 | ⬜ | | |
| 70 | quadrilateral | 4/5 | 🔄 | 新增 CSV 导出/导入四边（ai-export/ai-import）；标注加密逻辑仍为演示版 | ≈2h |
| 71 | road-cross | 4/80 | 🔄 | 新增参数化道路 ai-road（边线/中心线/人行道）；十字路口生成器保留 | ≈4h |
| 72 | route-of-hole2shape | 2/12 | ⬜ | | |
| 73 | saw-blade | 3/7 | ⬜ | | |
| 74 | sidebar | 2/4 | ⬜ | | |
| 75 | structure-tools | 3/2 | ⬜ | | |
| 76 | svg2dxf | 3/3 | ⬜ | | |
| 77 | xgjmtxcx | 3/1 | ⬜ | | |
| 78 | youyun-plot | 2/1 | ⬜ | | |
| 79 | at-bim | 20/242 | 🔄 | 先行版：guard/标准层复制/性能基线已完成；IFC 1000 构件 5.9s；多 CAD 矩阵与 stable 待做 | ≈320h |

## 跨包主题（B10 收尾时统一复核）
- [x] 论坛批次 2026-11-16：pdftk 旋转/提取/有序合并 + 盖章健壮化；at-edit 框选裁剪 + 等分插点；
      fonts 字体统一；at-3d 按长度分配高差；at-library 分页浏览；at-plot 文件夹批打；at-bim M5 先行版；
      lib `ui:files-in-dir` / `ui:select-files`（at-block 复用）
- [x] agent 适配：at-xdata AI 入口（0.0.6 stable）、qrencode `ai-make`（0.0.9 release，exe 缺失时返回 nil）
- [x] agent 适配：领域包批量统计入口 — at-elec 0.1.1 / at-hvac 0.0.32 / at-structure 0.0.21 / at-planning 0.1.2（stable，已发布）
- [x] at-block 1.1.13：块定义转 Lisp 源码（clean-room，支持嵌套块/ATTDEF），stable 已发布
- [x] 论坛计划执行：2026-11-01 `at-stat` Excel/CSV→CAD 表格（0.0.7，已发布 stable，xlsx COM 按用户要求跳过实测）
- [x] CAD 实测与发布：2026-11-01 `docs/cad-test-publish-20261101.md`
      （at-landscape 0.1.1 / at-hatch 0.1.2 / at-library 0.1.4 / at-stat 0.0.6 /
      at-layer 1.2.15 / at-session 0.1.9 / at-plot 0.0.13，stable 已上线）
- [x] 全站扫描：2026-11-01 `docs/forum-scan-20261101.md`
      （33 版块 / 1222 主题；已落地 at-stat 填充面积统计、at-layer TXT/文字建层）
- [x] 社区需求：2026-10-31 明经论坛分析 → `docs/forum-requirements-2026-10-31.md`
      （已落地：at-landscape 随机高程点/断面线/高程分层设色、at-hatch 图案样块表、
      at-library 本地文件夹图库（多根目录/多选插入）、atlispcc project 批量编译；
      共线点集/批量打印仍为 backlog）
- [ ] lib 协同：各包 PLAN 第 6 节候选函数汇总 → `lib/src/<ns>/<fn>.lsp`
- [ ] 跨包重叠：at-stat / list-rec-wxh / at-math(统计) / at-block(numbering) 等
- [ ] 编码治理：at-layout / at-elec / prefabricated-building 的 pkg.lsp 乱码
- [ ] 第三方署名包（需原作者确认）：agan-cal、agan-vport-syn、align-all、align-array、block-view、youyun-plot、lpsidemenu、list-rec-wxh、cmd-ext、ole、pdftk、doslib、everything、autohotkey、alt-run、acmecad2021、landscape-plants、structure-tools、game-wzq

## iMini 功能复现（2026-10）

> 总计划：`docs/imini-reproduce-plan.md`（iMini V8.7.1 的 410 个自定义命令 → 目标包映射）。
> 命名规则：一律 `at-` 前缀；已有同名 `at-*` 包则合并功能，沿用该包已有命名空间前缀。

| 包 | 类型 | 规模 | 状态 | 说明 |
|---|---|---|---|---|
| at-edit | 新建 | 3 lsp / 30 命令 | ✅ | 变换增强 14 + 多段线/转换/布尔/块 16；变换类 CAD 实测 14/14 |
| at-arch | 合并 | +6 lsp / 18 AI | ✅ | 轴网、墙、柱、梁、门窗（`at-arch:` 前缀） |
| at-block | 合并 | +2 lsp / 12 命令 | ✅ | 块重命名/插入点/替换/布块/缩放/统计；翻转与 Xref（`@block:`） |
| at-layer | 合并 | +1 lsp / 9 类命令 | ✅ | 图层状态、隐藏/隔离、实体锁定、清理 `$$` 层、层名大小写、按色分层、绘图顺序、提取器 |
| at-layout | 合并 | +4 lsp / 21 AI | ✅ | 布局改名/合并/分图/取图、视口比例/同步/外框/锁定/图层状态/变灰、布图（`@layout:`） |
| at-stat | 合并 | +4 lsp / 13 AI | ✅ | 块/文字/形状/长度/面积统计、分摊表、文字计算、Excel 输出 |
| at-text | 合并 | +4 lsp / 15 AI | ✅ | 全能编辑、批量改字、排版、连接、字体替换、属性互转、词库（`@text:`） |
| at-linetype | 合并 | +4 lsp / 9 AI | ✅ | 批量改线型、局部虚线、反转、线型树、形文件（mkshape 仅 .shp 文本） |
| at-dim | 合并 | +2 lsp / 14 命令 | ✅ | 标注移动/归位/对齐/合并/总标/检查/恢复、尺寸链、房间标注、多重引线；CAD 实测 14/14 |
| at-landscape | 新建 | 5 lsp / 10 命令 | ✅ | 灌木边缘、立面草、苗木标注与统计、面积、搭桥/挖路、里程、界址点；CAD 实测 5/5 |
| at-interior | 新建 | 6 lsp / 22 AI | ✅ | 柜类平面剖面、天花角线、灯具、板材截面、焊缝管线 |
| at-hatch | 新建 | 4 lsp / 12 命令 + 12 AI | ✅ | 快捷/超级填充、填充改参/移动、边界生成、批量分离、面域布尔裁切、SOLID 互转、图案提取/自定义、修复不显示（`at-hatch:` 前缀）；CAD 实测 12/12 |
| at-select / at-purge / at-color | 合并 | +3 lsp / 10 命令 | ✅ | 快速选择/获得选择集/链式/触碰选择，一键清理/清理短线/词典/合并重线，全能变色/按层变色 |
| at-pm / at-plot / ole / fonts / composing / at-math / at-number | 合并 | 🔄 | 🔄 | 图框合并、截图拆图、图片转 OLE、字形设置、矩形嵌套、文字计算、全能编号（子代理进行中） |

## 公众号插件合集功能对照（2026-11）

> 对照表：`docs/wechat-cad-plugins-album-20261117.md`（「cad插件免费分享01」213 篇 → 包/状态/说明）。
> 本轮新增：at-number 带圈数字；at-edit 斜矩形/三点矩形/XY 分别缩放；at-dim 修订云线；
> at-structure 重力式挡土墙；at-cnc 渐开线齿轮；at-session 时间戳另存/批量重命名；at-text 表格对齐。
> 待实现：页码、图层特性清单、选择计数、包围框、块名引线、一键转正、复制到当前图层、
> 文字互换、属性文字刷新、DCL 文字输入、型材截面。

### 方言坑（已写入 AGENTS.md「方言限制」）
`let`/`let*` 不存在、无全局 `tan`、局部表不能绑 `t`/`nil`/`type`、`entity:make-lwpline` 不存在、
`(last '(1 2 3))` 返回 3、`entmakex` 不能含 nil、`and`/`or` 只返回 T/nil、`member` 不适用于字符串、
DIMENSION 的 11/70 组码需 `vla-put-TextPosition`。

### 自查工具（本轮新增，可复制进仓库）
- `check-lisp-pitfalls.py`：扫方言坑
- `fix-let.py`：`let` → `setq` 并自动补局部变量表
- `lisp-balance.py`：定位括号不平衡的具体函数

## 新增包（2026-11-17，SLdesign 复现）

| 包 | 规模 | 状态 | 说明 |
|---|------|------|------|
| at-scale | 1/17 | 🔄 | 绘图比例系统（SLdesign `HTBL`）：设置/换算/应用到标注线型填充文字、专业画法；待补比例面板与视口联动 |

完整功能对照见 `docs/sldesign-reproduce-plan.md`。

## 新功能开发计划（2026-11-27）

> 完整计划：`docs/feature-plan-20261127.md`（现状体检 + B0~B6 批次 + 验收标准 + 排期）。
> 一句话：先收口 53 个未提交路径、修 7 项已核实 P0，再按「4 个 S 级论坛需求 → 4 个 M 级论坛需求 →
> 公众号 12 项 → SLdesign 剩余项」推进，约 234h。
>
> ⚠ 状态口径：本索引历史 ✅ 表示“PLAN 已产出”，**不代表 PLAN 内缺陷已修**。
> 2026-11-27 抽查 `at-3d`、`at-color`、`at-curve`、`at-block`、`at-documents`、`align-array`
> 仍有 PLAN 中 P0 原样存在，以 `docs/feature-plan-20261127.md` §1.2 的代码证据为准。

## 新增系统包（2026-12-08，运行时）

| 包 | 规模 | 状态 | 说明 |
|---|------|------|------|
| at-runtime | 1/33 | 🔄 | 通用 .NET 运行时：叠加层（圆/线/文字/进度）、@TICK、@BG(4 类任务)、诊断、net48/net8 矩阵 |

## 新增包（2026-12-04，代理图形处理）

| 包 | 规模 | 状态 | 说明 |
|---|------|------|------|
| at-proxy | 3/31 | 🔄 | 代理实体(ACAD_PROXY_ENTITY)处理：按类别(90/91/94)统计代理、把天正(TCH)代理的 310/311 组码解成可编辑 TEXT，无需导出 DXF。实测 `test.dxf` 205 条代理中 194 条可还原，文字/坐标与离线 Python 脚本逐条一致；字高不在代理数据里，用默认值或对照表补齐 |

## 住建局职责映射（2026-12-07）

> 完整计划：`docs/feature-plan-20261207-zhujianju.md`（13 条职责 → 能力矩阵 → R0~R5 批次 + DoD + 校核记录）。
> 一句话：5 条有部分基础（节能/推广/装配式/抗震/图审），4 条空白（材料设备目录/绿建评价/超限审查/消防审查），
> 4 条无 CAD 落点（政策、课题、资质审批、行政流程）不做；总量 ≈154h。
>
> 已落地并 CAD 实测：`at-arch/energy.lsp`（窗墙比/体形系数 + 限值文件导入，职责 2）、
> `at-validate/rules.lsp`（规则引擎 + 图签规则，职责 7/12/13）、
> `at-structure/overlimit.lsp`（超限判定 + 抗震设防审查表 CSV，职责 9~11）、
> `at-material`（目录检查 + 材料表，职责 6/7）、`at-green`（绿建评分/申报表，职责 8）、
> `prefabricated-building/rate.lsp`（装配率，职责 5）、`at-validate/fire.lsp`（消防规则）
> 与 `at-validate/report.lsp`（意见书出图，职责 12/13）。
> 实测环境：ZWCAD 24.1s（LMS Tech）+ atlisp-mcp；算例与真实返回值见计划 §8。
> ⚠ 三处限值表均为参考示例，转 stable 前必须按现行标准校核（校核记录见计划 §9）。

| 包 | 新增 | 状态 | 职责 |
|---|---|---|---|
| at-arch | `energy.lsp` | ✅ 代码 + CAD 实测；限值待校核；登记表/专篇已通 | 建筑节能 |
| at-validate | `rules.lsp` / `report.lsp` / `fire.lsp` | ✅ 代码 + CAD 实测（图签/消防/意见书 PDF） | 施工图审查 / 消防 / 图签 |
| at-structure | `overlimit.lsp` | ✅ 代码 + CAD 实测；限值待校核；审查表 CSV 已通，出图待做 | 抗震设防 / 超限高层 |
| at-material | `material.lsp` + `catalog-sample.csv` | ✅ 代码 + CAD 实测；目录示例待替换 | 材料设备使用管理 |
| at-green | `green.lsp` | ✅ 代码 + CAD 实测；指标/阈值示例待校核 | 绿建评价 / 绿色建材标识 |
| prefabricated-building | `rate.lsp` | ✅ 代码 + CAD 实测；权重/阈值示例待校核 | 装配率 / 建筑产业现代化 |

待办计划：`plans/pending/*.plan`（住建局条目已全部完成首版；P1 完善 + 疏散仿真 + 9 份论坛需求），批准用
`bash automation/plan-manager.sh approve <id>`。

## 下一阶段（2026-12-08 起）

完整计划：[`docs/feature-plan-20261208-phase2.md`](docs/feature-plan-20261208-phase2.md)。
疏散仿真专项：[`docs/feature-plan-20261208-evacuation.md`](docs/feature-plan-20261208-evacuation.md)。

| 阶段 | 时间 | 重点 | 估算 |
|---|---|---|---|
| P0 质量收口 | 12-08 ~ 12-10 | 全量 lint/验证基线、版本/文档一致、CAD 回归清单、计划卫生 | ≈8h |
| P1 住建局完善 | 12-11 ~ 12-19 | 多页意见书、最短疏散路径、装配率图面统计、绿建出表/材料联动、at-pm 联调 | ≈37h |
| P2 疏散仿真 | 12-22 ~ 01-02 | `at-evac`：E1 网络、E2 可视化、E3 边容量、E4 网格/CA 均首版 ✅ | ≈50h |
| P3 论坛需求 | 01-05 ~ 01-23 | 9 份待审批论坛计划（先 S 后 M） | ≈54h |
| P4 稳定发布 | 01-26 ~ 02-06 | 数值校核签署、双 CAD 回归、stable 发布 | ≈20h |

新增 P1 待审批计划：

| ID | 任务 | 包 | 优先级 |
|---|---|---|---|
| `1796639754711877920` | P1-1 多页意见书 | at-validate | high |
| `1796639754711877921` | P1-2 消防最短疏散路径 | at-validate | high |
| `1796639754711877922` | P1-3 装配率图面自动统计 | prefabricated-building | medium |
| `1796639754711877923` | P1-4 绿建评分表出图 + 材料申报联动 | at-green / at-material | medium |
| `1796640056599757748` | P1-5 数值校核流程 | docs / 各包 README | high |
| `1796640056599757749` | P1-6 at-pm/at-plot 联调 | at-validate | medium |

新增疏散仿真待审批计划：

| ID | 任务 | 包 | 状态 |
|---|---|---|---|
| `1796640040623881522` | E1 网络+排队核心 | at-evac（新建） | ✅ 已完成并 CAD 实测 |
| `1796640040623881523` | E2 可视化与报告 | at-evac | ✅ 已完成（PDF 可选未做） |

疏散仿真定位：方案级疏散自检（总疏散时间/出口负载/瓶颈/不可达），不是认证模型；
首版只做单层平面网络 + 出口排队，E3 网格/CA 为可选后续。
