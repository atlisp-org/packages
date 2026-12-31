# at-elec 功能扩展计划

> @lisp建筑电气。建筑电气设计工具：回路编号、电缆标注、负荷统计、设备统计、设备图块插入、说明/样例图。v0.1.0，自研，依赖 base + at-pm。
> 注：pkg.lsp 显示名已为正常 UTF-8（"@lisp建筑电气"），无需乱码修复。

## 0. 2026-11-01 更新（Agent 适配）

- 新增 `ai.lsp`：`@elec:ai-load-stat`、`@elec:ai-equip-stat`、`@elec:ai-circut-numbering`、`@elec:ai-cable-label`，均无交互。
- 修复 **I1**：`@::*prefix*` → `@:*prefix*`（draw-readme / draw-plan-example）。
- 修复 **I6**：负荷需要系数配置化 `@elec:demand-factor`（默认 0.7）。
- 完成 **R2 部分**：统计逻辑提取为 `@elec:stat-load` / `@elec:stat-equip`，交互命令与 AI 入口共用。
- `@elec:block-watt` 支持动态属性“功率”与普通属性“功率”/`POWER`，普通块也能统计。
- 版本 0.1.1，已发布 stable。

## 1. 概览
- 版本 0.1.0 / 分类 电气 / 依赖 at-pm（下载 dwg 用）/ 自研
- 规模：at-elec.lsp 200 行 8 个函数 + 资源 readme-elec.dwg / example-elec.dwg
- 菜单组 "@电气"（9 项）；4 项 `@:define-config` 配置（其中 `@elec:panel-blkname` 未使用）
- 设备图块（开关/插座/灯具/配电箱/断路器/电表 .dwg）已随包内置最小库（F3），缺失时才回退服务器下载

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| @elec:setup | at-elec.lsp:25 | 电气配置对话框 |
| @elec:circut-numbering | :33 | 选回路线 → 中点上方 200 处标 "前缀-序号"（WL-01…），起始号自动递增保存 |
| @elec:cable-label | :61 | 选一条线 → 沿线 30% 处标电缆型号文本（ELEC-CABLE 层） |
| @elec:load-stat | :91 | 选 INSERT → 累加动态属性"功率"，输出总数/总功率/计算负荷（Kd=0.7 硬编码） |
| @elec:equip-stat | :115 | 选 INSERT → 按块名分类计数，命令行列表输出 |
| @elec:menu-insert-equip | :145 | 选 6 类设备 → 优先使用包内 dwg（F3），缺失时回退下载 → dyndraw 插入 |
| @elec:draw-readme | :174 | 插入 readme-elec.dwg 块并炸开 |
| @elec:draw-plan-example | :190 | 插入 example-elec.dwg 块（块名 example-plan-elec） |

## 3. 新功能（NEW）
- **F1 回路表/负荷表落图（P1）**：load-stat 只打命令行 → 生成回路表（回路号/设备/功率/相别/L1-L3 分配）table:make 落图，或 Excel 导出（excel:* 已有）。
- **F2 配电箱回路自动统计（P1）**：以配电箱块为中心，收集关联回路线（按块属性/图层/几何距离）→ 自动出该箱回路清单（现"回路编号"与"配电箱"完全脱节，`@elec:panel-blkname` 配置形同虚设）。
- **F3 设备块库本地化（P1）✅ 2026-12-28**：6 类设备 dwg（开关/插座/灯具/配电箱/断路器/电表）最小库入包 `:FILES`，插入时优先本地 `@elec:equip-file`，缺失才回退服务器下载（详见文末「F3 设备库本地化」）。
- **F4 相线/回路颜色（P2）**：回路按相别（L1/L2/L3）自动着色（图层 ELEC-L1…），配合 F2 的回路清单。
- **F5 负荷计算深化（P2）✅ 2026-12-28**：Kd（需要系数）/Pj（计算系数）/cosφ 与电压 U 配置化，按设备类型（照明/插座/动力/其他）分组系数，输出 Pjs/Qjs/Sjs/Ijs 全套，保留既有 `count/total/demand/factor` 契约（详见文末「F5 负荷计算深化」）。
- **F6 设备属性模板（P2）✅ 2026-12-28**：插入设备时自动带"功率/回路号"属性（`ui:input` 填参数，AI 入口 `@elec:ai-insert-equip`），块定义自动补不可见 ATTDEF 并写入属性值（详见文末「F6 设备属性模板」）。
- **F7 系统图生成（P2）**：由 F2 的配电箱-回路树自动生成电气系统图（框+线+标注，模板块）。

## 4. 改进（IMPROVE）
- **I1 `@::*prefix*` 未定义崩溃（P0）**：draw-readme/draw-plan-example 用 `@::*prefix*`（双冒号），全库只定义 `@:*prefix*`（单冒号）→ strcat nil 类型错误，两命令首行即崩（at-elec.lsp:176/:192）。
- **I2 dyndraw 用法错误（P1）✅ 2026-12-28**：menu-insert-equip 改为调用 `@elec:insert-equip-dyndraw`，新函数兼容两种 `ui:dyndraw` 契约——优先尝试绘制函数 `(lambda (pt) (block:insert ... pt ...))` 延迟插入（符合本条建议），若当前内核的 `ui:dyndraw` 只接受已插入图元（本仓库 lib 现状：ename/选择集 + 基点，随光标移动），则回退为先插基点再交给 dyndraw 拖动，右键取消会被 dyndraw 自动删除，不再把函数或 ename 混用；插入失败返回 nil。
- **I3 炸开后再查 ename（P1）✅ 2026-12-28**：`@elec:draw-readme` 删除炸开后对原 ename 的无效检查，改为块有效性判断 + `vl-catch-all-apply` 安全炸开，炸开成功后不再对已删除块引用取 DXF 或重复删除（显式 `vla-explode` 本身会删除块参照），失败保留块参照并提示，详见文末「I3 炸开检查」。
- **I4 下载竞态（P1）✅ 2026-12-28**：原 `(sleep 3)` 等待下载完成不可靠；已改为 `@:down-pkg-file` 返回值检查 + `findfile` 重试（每 1 秒、最多 10 次），见 `@elec:down-dwg`。
- **I5 编号/标注 UX（P1）✅ 2026-12-28**：circut-numbering 的 help 改为选择回路线；偏移/方向/图层配置化（`@elec:circut-offset` / `circut-direction` / `circut-layer` / `circut-group`），交互支持方向选择（上方/下方/沿线），编号文字入指定图层并与回路线编组，详见文末「I5 编号/标注 UX」。
- **I6 Kd 硬编码（P2）**：load-stat 的 0.7（:108）配置化。
- **I7 文字样式硬编码（P2）**："mm" 样式假设存在（:51/:82），缺失即 entmake 失败；跟随当前样式或 `@::text-style`。
- **I8 重复计算（P2）**：cable-label 对同一 ent 调 4 次 `curve:get-points`（:75-81）；仅支持单线（entsel），无批量。
- **I9 未用配置（P2）**：`@elec:panel-blkname` 无引用；`@elec:circut-start` 被自动改写（副作用，提示语未说明）。
- **I10 无统计分组（P2）**：load-stat/equip-stat 不支持按图层/块属性过滤（如只统计某系统），无表格/Excel 输出。

## 5. 重构（REFACTOR）
- **R1 前缀统一（P2）**：`@elec:` / `@::` 混用 → 命令 `@elec:`、内部 `@elec::`；`@::*prefix*` 修正并入 R1。
- **R2 统计函数模板（P2）**：load-stat 与 equip-stat 的 ssget→遍历→累加→输出 结构重复 → 提取 `(at-elec::stat ss key-fn reduce-fn)`。
- **R3 设备定义数据化（P2）**：6 类设备列表（:149）+ 下载/插入流程 → 设备表 `(("开关" . "开关.dwg") ...)` 驱动，为 F3/F6 铺路。

## 6. lib 协同
- 复用：`block:get-dynprop`/`get-effectivename`/`insert`、`curve:midpoint`/`get-points`、`ui:select`/`dyndraw`/`input`、`table:make`（F1）、`stat:classify`（F5）、`excel:*`（F1 导出）
- 建议提取：无新增候选（电气为领域包）；设备库 dwg 资源管理方式建议与 at-arch/at-structure 的图块资源方案对齐（跨包主题，B10 复核）

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I1 prefix 崩溃 | P0 | 0.3h | — |
| I2 dyndraw | P1 | 0.5h | ✅ 2026-12-28 |
| I3 炸开检查 | P1 | 0.2h | ✅ 2026-12-28 |
| I4 下载竞态 | P1 | 1h | ✅ 2026-12-28 |
| I5 编号 UX | P1 | 1.5h | ✅ 2026-12-28 |
| F1 表格落图 | P1 | 3h | — |
| F2 配电箱统计 | P1 | 4h | 核心功能补全 |
| F3 设备库本地化 | P1 | 2h | ✅ 2026-12-28 |
| F4 相线着色 | P2 | 1.5h | — |
| F5 负荷深化 | P2 | 3h | ✅ 2026-12-28：分组 Kd/Pj/cosφ 配置 + Pjs/Qjs/Sjs/Ijs 全套输出 |
| F6 属性模板 | P2 | 2h | ✅ 2026-12-28：`ui:input` 填功率/回路号，自动补 ATTDEF 与 ATTRIB |
| F7 系统图 | P2 | 4h | 依赖 F2 |
| R1-R3 + I6-I10 | P2 | 4h | — |

合计 ≈29h

## 电气辅助简化版（2026-12-08，⬜ 未 CAD 实测）

- 新增 `elec-extra.lsp`，菜单组「电气2」，`@elec:ai-battery-line` / `@elec:ai-power-line`
  + 交互入口 `battery-line` / `power-line`。
- 电池连线：折线 + 每节点长短线电池符号（尺寸按出图比例缩放）；电力线：折线 + 每节点
  电杆短竖线 + 横担。
- 均为**简化版**：几何轮廓正确、参数齐全、失败返回 nil 且只 `princ` 提示；**未 CAD 实测**。
- 状态：`atlisp-lint` 0 error。

## CAD 实测（2026-12-08）

- 2/2 通过：电池连线、电力线。

## 补充（2026-12-08）

- 电池连线 10 个图元、电力线 7 个图元 CAD 实测通过，状态提升为完整实现。


## P1-4 回路表 / BOM / 配电箱关联（elec-table.lsp，✅ 2026-12-19）

- 新增 `elec-table.lsp`（已加入 `:FILES`，版本 0.1.3，菜单「@电气」新增「回路表」「BOM 表」）：
  - `@elec:ai-circuit-list (sel)`：设备块属性 + 附近回路/电缆文字 + 回路线长度 → 行 alist 表
    （回路号/设备/型号/数量/功率/计算负荷/电缆/长度/备注）。
  - `@elec:ai-panel-circuits (panel sel)`：配电箱包围盒（端点在盒内或线段/采样折线与盒相交）
    收集关联回路线、回路号与盒内设备（panel nil 自动按 `@elec:panel-blkname` 查找）。
  - `@elec:ai-bom-rows (sel)`：按 回路号/设备/型号/电缆 汇总数量/功率/长度并重算计算负荷。
  - `@elec:ai-circuit-table` / `@elec:ai-bom-table` / `@elec:circuit-table` / `@elec:bom-table`：
    落 CAD 表格（at-stat:make-table 优先，退回 table:make）。
  - `@elec:ai-import-rows (rows)`：行 alist/二维表校验（缺列、重复回路号、功率非数字），
    返回 `(("ok" . n) ("errors" . (...)) ("rows" . (...)))`；可选 `@elec:ai-clipboard-import`。
  - 配置 `@elec:circuit-text-radius`（默认 1000.0）。
- 状态：`atlisp-lint` 0 error；未 CAD 实测。

## I4 下载竞态（✅ 2026-12-28）

- `@elec:menu-insert-equip` 原先下载缺失设备 dwg 后固定 `(sleep 3)` 等待，
  网络慢/目录缓存时文件未落盘即进入插入，报「未找到设备文件」。
- 新增 `@elec:down-dwg (downfile)`（at-elec.lsp）：
  - 文件已存在直接返回本地路径；
  - 否则 `(@:load-module 'pkgman)` 后调用 `@:down-pkg-file`，检查返回值；
  - 返回值后每 1 秒 `findfile` 重试，最多 10 次（兼容下载异步落盘与
    Windows SMB 目录缓存延迟）；
  - 成功返回本地完整路径，失败返回 nil 并 `princ` 原因（区分「服务器返回 nil」
    与「已发起下载但文件未出现」）。
- 交互流程不变：文件缺失 → 提示「正在下载」→ 等待落盘 → 存在则插入、
  仍缺失则提示「未找到设备文件」。
- 版本 0.1.4。状态：`atlisp-lint` 0 error；未 CAD 实测（下载通道依赖服务器环境）。

## I2 dyndraw（✅ 2026-12-28）

- 原 `@elec:menu-insert-equip` 直接把 `(block:insert ...)` 的返回值塞给 `ui:dyndraw`，
  且把 ename 当“绘制函数”理解；代码职责不清、失败时无返回值。
- 新增 `@elec:insert-equip-dyndraw (choice path)`（at-elec.lsp）：
  - 先按绘制函数契约 `(lambda (pt) (block:insert choice path pt 0 1))` 调用 `ui:dyndraw`；
  - 当前 lib 的 `ui:dyndraw` 仅接受 ename/选择集/ename 列表 + 基点（实体随光标移动），
    函数入参会被忽略并返回 nil，此时回退到实体契约：基点插入后交给 `ui:dyndraw` 拖动，
    右键取消由 dyndraw 删除临时块；
  - 成功返回块 ename（或 dyndraw 返回值），`block:insert` 失败返回 nil；
  - 包含局部绑定与 docstring，`vl-catch-all-apply` 兜底避免 CAD 方言差异中断命令。
- `@elec:menu-insert-equip` 改为调用该函数，保持下载检查与交互提示不变。
- 状态：`atlisp-lint` 0 error；未 CAD 实测（图块文件与交互依赖 CAD/服务器环境）。

## F3 设备库本地化（✅ 2026-12-28）

- 6 类设备最小图块入包并加入 `pkg.lsp` `:FILES`：
  `开关.dwg`、`插座.dwg`、`灯具.dwg`、`配电箱.dwg`、`断路器.dwg`、`电表.dwg`
  （R2000 DWG，纯几何符号：开关/插座/灯具/配电箱/断路器/电表，离线由脚本生成，
  约 5 KB/个；经 `dwg2dxf` 回读校验图元完整）。
- 新增 `@elec:equip-dir`：返回 at-elec 包目录（优先 `@::package-path`，退回
  `@:*prefix*` + `packages/at-elec/`）。
- 新增 `@elec:equip-file (name)`：返回本地设备 dwg 完整路径，依次检查包目录与
  `packages/at-elec/`，缺失返回 nil。
- `@elec:menu-insert-equip` 改为先查 `@elec:equip-file`，命中则直接 dyndraw 插入，
  不再弹下载提示；仅本地缺失时回退 `@elec:down-dwg` 下载（保留 I4 竞态修复与失败提示）。
- 状态：`atlisp-lint` 0 error；DWG 经 LibreDWG 回读校验；未 CAD 实测（交互插入依赖 CAD 环境）。

## I5 编号/标注 UX（✅ 2026-12-28）

- 修正 `@elec:circut-numbering` 帮助：明确选择回路线进行编号（原帮助误称选择配电箱块）。
- 新增配置（at-elec.lsp）：
  - `@elec:circut-offset`（默认 200.0）文字距回路线偏移距离；
  - `@elec:circut-direction`（默认 "above"）方向：above 上方 / below 下方 / along 沿线；
  - `@elec:circut-layer`（默认 "ELEC-CIRCUIT"，空串=当前层）编号文字图层，缺失自动创建；
  - `@elec:circut-group`（默认 T）编号文字是否与回路线自动编组。
- 新增 `@elec:circut-numbering-core (sel prefix start offset dir lay group-p)`（ai.lsp）：
  编号核心，支持方向/偏移/图层/编组；above/below 文字保持水平按方向偏移，
  along 沿曲线切向旋转并法向偏移（旋转规范化到 [-pi/2,pi/2] 保证可读）；
  编号文字写入指定图层，并与对应回路线组成组（组名取编号如 WL-01，重名自动加后缀，
  编组失败不影响编号）；返回编号数量并保持更新 `@elec:circut-start` 的既有行为。
- `@elec:ai-circut-numbering (sel prefix start)` 保持原三参契约与返回数量，
  内部委托 core 并读取上述配置（无交互）。
- `@elec:circut-numbering` 交互流程新增方向关键字选择（上方(A)/下方(B)/沿线(L)）
  与偏移距离输入（回车取配置值），随后选线编号；图层/编组取配置。
- 版本 0.1.5。状态：`atlisp-lint` 0 error；CAD 真机 MCP 实测通过（上方/下方/沿线位置与旋转、
  图层、编组 2 图元、AI 三参入口与 `@elec:circut-start` 递增，详见 README）。

## I3 炸开检查（✅ 2026-12-28）

- 原 `@elec:draw-readme` 在 `vla-explode` 删除块参照后再对原 ename 调用
  `entity:getdxf readme-elec 0` 判断类型（失效 ename 报错），随后还重复
  `vla-delete` 已删除块引用。
- 修正：
  - 删除炸开后的 `entity:getdxf` 检查与无条件 `vla-delete`；
  - 插入后先用 `(entget readme-elec)` 确认块有效，再用 `vl-catch-all-apply`
    调用 `vla-explode`（`vla-explode` 成功即由 CAD 删除块参照，不再二次访问/删除）；
  - 炸开失败时保留原块参照并 `princ` 失败原因，不中断命令；
  - 兼容个别 CAD 的 explode 未自动删除原块参照：仅炸开成功后若 `entget`
    仍有效才补删。
- 版本 0.1.6。状态：`atlisp-lint` 0 error；CAD 真机 MCP 在临时文档中验证
  `vla-explode` 炸开 readme-elec 块后原块引用被自动删除（`entget` 返回 nil、无错误），
  完整 `@elec:draw-readme` 交互流程（getpoint 点取位置）未走真机交互。

## F5 负荷计算深化（✅ 2026-12-28）

- 改造 `@elec:stat-load` / `@elec:ai-load-stat`：保留既有返回键
  `count/total/demand/factor`（`demand = Pjs`，`factor = Pjs/total` 等效 Kd），
  新增 `Pjs`（有功计算负荷 W）、`Qjs`（无功计算负荷 var）、`Sjs`（视在计算负荷 VA）、
  `Ijs`（计算电流 A）、`cos`（综合功率因数）、`U`（计算电压 V）与
  `groups`（各负荷分组明细列表）。
- 分组规则 `@elec:load-group (blk)`：综合块属性（设备类型/类型/类别/系统/LOADTYPE/TYPE、
  设备/名称/型号）与块名，识别 照明（照明/灯/LAMP/LIGHT）、插座（插座/SOCKET/PLUG）、
  动力（动力/风机/水泵/电机/空调/电梯/MOTOR/PUMP/FAN/HVAC/POWER），其余归入其他。
- 系数配置（`at-elec.lsp`）：
  - 全局/其他：`@elec:demand-factor`(0.7) / `@elec:calc-factor`(1.0) / `@elec:power-factor`(0.85)；
  - 分组：`@elec:kd-{lighting,socket,power}`、`@elec:pj-{lighting,socket,power}`、
    `@elec:cos-{lighting,socket,power}`；电压 `@elec:load-voltage`(380.0)。
  - 照明默认 Kd=0.9/Pj=1.0/cosφ=0.9；插座 0.8/1.0/0.85；动力 0.7/1.0/0.8。
- 计算：`Pjs = Pe × Kd × Pj`，`Qjs = Pjs × tanφ`（按 cosφ 用勾股公式，不依赖全局 tan），
  `Sjs = √(Pjs² + Qjs²)`，`Ijs = Sjs / (√3 × U)`，`cos = Pjs / Sjs`。
- `@elec:load-stat` 交互输出改为全套结果与各分组明细。
- 版本 0.1.7。状态：`atlisp-lint` 0 error；离线逻辑与 CAD 真机验证结果见任务报告/README。


## F6 设备属性模板（✅ 2026-12-28）

- 新增配置（at-elec.lsp）：`@elec:attr-watt-tag`（默认 `"功率"`）、
  `@elec:attr-circuit-tag`（默认 `"回路号"`）。
- 属性模板（ai.lsp）：
  - `@elec:equip-template (name)`：返回设备属性和默认值 alist
    `(("功率" . "40") ("回路号" . ""))`，灯具默认 40W、插座默认 100W，其余 0W；
  - `@elec:equip-ensure-attdefs (blkname specs)`：检查块定义 ATTDEF，
    缺失时通过 ActiveX `vla-AddAttribute` 追加不可见属性定义（高度 2.5，模式 1）；
  - `@elec:equip-apply-attrs (ent specs)`：给块参照补齐属性（必要时重建块参照
    保留位置/角度/比例/图层），写入功率/回路号属性值，返回块 ename；
  - `@elec:ai-insert-equip (name pt watt circuit)`：无交互插入入口，返回块 ename；
  - `@elec:ai-set-equip-attrs (ent watt circuit)`：给已有块补充/更新属性；
  - `@elec:ai-set-equip-attrs` / `ai-insert-equip` 均返回 ename/nil，提示只用 `princ`。
- 交互流程 `@elec:menu-insert-equip`：选择设备类型后弹 `ui:input`
  「设备属性模板」填写功率（带类型默认值）与回路号（如 WL-01），
  确认后动态插入并写入属性；取消输入则不插入。插入的设备可直接被
  `@elec:load-stat`（读功率）与回路表（读回路号）统计。
- 版本 0.1.8。状态：`atlisp-lint` 0 error；离线静态检查通过；CAD 真机 MCP 因 AutoCAD 忙（RPC_E_SERVERCALL_RETRYLATER）未能实测。

## CD-P1-5 电气系统图与回路拓扑（2026-12-30，F7 部分）

- 新增 `elec-system.lsp`：`@elec:ai-system-from-rows` / `@elec:ai-system-diagram` 生成配电箱→回路系统图并写 AT_MEP XDATA，`@elec:ai-mep-topology` 回读节点/回路连接关系，`@elec:ai-mep-selftest` 自测；与给排水/暖通共用轴网与拓扑协议。

## EQ-P1-5 设备表（IMV）标准化与位号区间展开（✅ 2026-12-31，0.2.0）

- 新增 `elec-imv.lsp`（已加入 `pkg.lsp` `:FILES`）：`@elec:ai-imv-normalize` /
  `@elec:ai-imv-file` / `@elec:ai-imv-expand-tags` / `@elec:ai-imv-json`。
- 表头中英别名归一、CSV/TSV 解析（引号/转义/CRLF/UTF-8+BOM）、位号区间展开
  （M01-M07、QF1-QF5、M1-M10、M01-03、多段分隔）、重号/缺控制方式/缺功率/功率非法/
  安全分类模糊检查、缺列与非法行不静默截断；空文件/坏格式/缺列返回结构化错误。
- 输出标准化行 alist 列表 + 问题清单 + 稳定 JSON（可写文件），供负荷统计、回路表与
  表格生成复用。
- 夹具 `tests/fixtures/imv/`（8 个 CSV/TSV，含区间/重号/缺列/中英表头/非法行/空文件/坏格式/BOM）。
- 自测 `at-elec/test.lsp` `(@elec:test-imv)`；状态：`atlisp-lint` 0 error，CAD 真机 MCP 通过。

## EQ-P2-1 电气联锁离线状态机校验（✅ 2026-12-31，0.2.1）

- 新增 `elec-interlock.lsp`（已加入 `pkg.lsp` `:FILES`）：`@elec:interlock-simulate` /
  `@elec:ai-interlock-simulate` / `@elec:ai-interlock-run-case` / `@elec:ai-interlock-selftest`。
- 用字符串键 alist 描述规则（换向延时、急停/漏保/超温锁存、复位前提）与动作
  （forward/reverse/stop/reset/estop/estop_release/leakage_trip/leakage_clear/
  overtemp/overtemp_clear/tick），离线模拟急停、漏保跳闸、超温锁存、正反转互锁与换向延时；
  每步输出 outcome 与输出快照，最终给出用例结论与违规清单，确保双方向输出永不同时为真。
- 非法规则/动作返回结构化错误（UNKNOWN_RULE/UNKNOWN_ACTION/BAD_RULE_VALUE/
  BAD_ACTION_VALUE/BAD_ACTION/BAD_ACTIONS），不抛异常、不弹模态框。
- 夹具 `tests/fixtures/interlock/cases.json`（正常/异常/边界/非法输入）与离线校验
  `scripts/validate_electrical_interlock.py --self-test` / `scripts/test_validate_electrical_interlock.py`
  共用同一语义。
- 自测 `at-elec/test.lsp` `(@elec:test-interlock)`；状态：`atlisp-lint` 0 error。
