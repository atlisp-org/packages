# AutoCAD-CS 技术对 packages / private-packages 的增益评估

> 评估日期：2026-11-30
> 参照：`~/projects/AutoCAD-CS-staging` v1.1.0（宿主集成基础设施）、
> `kernel/doc/autocad-cs-tech-transfer.org`、`kernel/src/sub-system/perf.lsp`（已落地）
>
> 结论先行：**最大增益不在“把游戏画到视口里”，而在四件事**——
> ① 长流程可观测；② 私有交付可验证；③ 算法可离线回归；④ .NET 组件跨版本可用。
> 前两项是纯 AutoLISP，今天就能做；后两项需要可选 .NET 模块（at-runtime）。

---

## 1. 技术 → 包 的总览

| AutoCAD-CS 技术 | 直接受益的包 | 增益 | 代价/风险 |
|---|---|---|---|
| FrameDiagnostics（命名指标 + p95 + 落盘） | at-plot、sd1t、nesting、tg306、at-bim、road-boundary、at-purge、at-session | 知道慢在“打开/识别/计算/打印/合并”哪一步；客户现场可出支持包 | 低（纯 Lisp，内核 `@::perf-*` 已有） |
| 版本矩阵 + SHA256 + Autoloader `.bundle` | sd1t、for-ffsj、tg306、ysd-mould、shaoshupai、drawing-standard、at-sidebar | 私有包交付可校验、升级不拿到半截文件、版本不匹配有明确提示 | 低（构建脚本） |
| HostCompatibility（ACADVER 门禁 + 四族 TFM） | **at-sidebar**（唯一 .NET 包） | AutoCAD 2021–2027 不再“一个 DLL 通吃”，加载失败有兜底 | 中（要补 csproj/构建） |
| MessagePulse / `inTick` / 单次有界唤醒 | game-wzq（若源码可取）、grread 类实时预览 | 游戏/预览不再饿死，恢复后不补发 | 中（需 .NET 定时器） |
| LatestWorker（单后台线程 + 最新请求合并） | nesting、tg306 碰撞/IFC、at-bim IFC、ocr、at-plot 图框识别 | 长计算不冻 CAD；连续拖动只算最后一帧 | 中高（需 at-runtime；CAD 对象仍须主线程） |
| Transient/Overrule 覆盖层 | at-plot、sd1t 进度；at-library/block-view 预览；game-wzq 棋盘 | 非模态进度/预览，不再靠命令行刷屏或 DCL 卡队列 | 中高（需 .NET） |
| PlanDrawing 标签避让 + BSP | at-text/avoid、at-dim 标注、at-planning、tg306 ann、road-cross | 文字避让从 O(n²) 盒子对 + 固定方向，升级为空间索引 + 多方向候选 | 低中（算法可纯 Lisp 先做） |
| 纯逻辑离线测试（tests/preview 结构） | nesting、road-boundary、at-cnc、at-math、at-structure、networkx、ysd-mould | 几何/算法进 CI，不再“只能在 CAD 里点” | 低（抽函数 + SBCL） |
| 状态保存/恢复（GRIDMODE/UCS/视图/cursor） | at-3d、at-sidebar、block-view、at-text 拖动类、at-hvac dim-pipe | 退出后不残留 OSNAP/ORTHO/UCS/视图；文档关闭自动清理 | 低（纯 Lisp 约定） |
| InputCapture 低级键鼠 | game-wzq、3D 漫游 | 真正的键鼠采样 | **高**（硬编码导出名，CAD 升级即失效；不建议通用包用） |
| VectorBatch/Shell 批量几何 | at-bim、prefabricated-building、tg306、ysd-mould | 大量图元一次性提交，减少逐实体刷新 | 高（仅对**临时显示**有效，永久图元仍走实体 API） |

---

## 2. 纯 AutoLISP：现在就能落地

### 2.1 长流程可观测（P0，收益最大）

内核已有 `@::perf-record` / `@::perf-measure` / `@::perf-save` / `C:@SUPPORT`，
包内只需在**阶段边界**加两三行：

| 包 | 建议埋点 | 现在的问题 |
|---|---|---|
| `at-plot/batch.lsp` | `at-plot:open`、`at-plot:frame-recognize`、`at-plot:plot`、`at-plot:merge` | 文件夹批打只有开始/完成两行，失败后不知道卡在哪张图 |
| `private-packages/sd1t/export.lsp` | `sd1t:select-frames`、`sd1t:export-one`、`sd1t:pdftk-merge` | 图框多时只有 “export pdf...” 文本 |
| `private-packages/nesting/ga-nesting.lsp` | `nesting:generation`、`nesting:nfp`、`nesting:score` | 几十秒到几分钟的黑箱；无法判断是 GA 代数还是 NFP 慢 |
| `private-packages/tg306/tg306-collision.py` | 由 Lisp 侧记 `tg306:collision`、`tg306:ifc-write` | Python 调用失败时只剩“碰撞检测失败” |
| `packages/at-bim/ifc-write.lsp` | `at-bim:ifc-write`、`at-bim:entities` | IFC 导出大图时界面假死，无阶段耗时 |
| `private-packages/road-boundary/road-boundary.lsp` | `road:offset`、`road:region-union`、`road:explode` | 面域合并是重活，失败难定位 |
| `at-purge`、`at-session` | 每个图元/每个文件循环 | 批量操作没有“第几个/共几个” |

支持包（`C:@SUPPORT`）对私有包尤其有用：客户只发一个目录回来，就能看到版本、
平台、启动耗时、包加载耗时、最近日志；配置里的 token/email/machineid 已脱敏。

### 2.2 私有交付可验证（P0）

`sd1t`、`for-ffsj`、`tg306`、`ysd-mould`、`shaoshupai`、`drawing-standard` 都是
“发给特定客户/项目”的包，目前靠手工拷贝目录 + `install.cmd`。CS 的做法可复用：

1. 每个包生成 `dist/<pkg>-<version>.zip`，内含 `SHA256SUMS.txt`；
2. 交付前 `sha256sum -c` 校验；
3. 给 .NET/资源型包加一个最小 `PackageContents.xml`（或包内 `manifest.json`），
   启动时按 `ACADVER`/平台选择文件，不匹配就给明确提示，而不是静默不加载；
4. 升级时旧文件备份、半截下载不覆盖可用文件（CS 的 `.download` + rename 思路）。

### 2.3 状态保存/恢复 + 生命周期钩子（P1）

CS16 的 `Walk.Dispose` 保存/恢复 `GRIDMODE/CURSORSIZE/UCSICON/LWDISPLAY/CURSORTYPE/PICKBOX/视图`，
并在 `DocumentToBeDestroyed`/`BeginQuit`/`EnterModal` 时释放输入。对照本仓库：

- `at-3d`、`at-sidebar`、`block-view`：打开/关闭面板或 3D 视图后必须恢复视图与系统变量；
- `at-text/numinc.lsp`、`curve-text.lsp`、`at-dim/cutting-symbol.lsp`、`at-hvac/dim-pipe.lsp`、
  `at-lab/dyn-adjust.lsp`：`grread` 拖动期间要 `*error*` + 正常退出两条路径都恢复；
- `game-wzq`：进入/退出时设置的光标、捕捉、视图要还原（源码在 `wzq.fas`，需另取）。

建议把 `push-var`/`pop-var`（`base/test.lsp` 已有）统一成
`at-session:with-sysvars` 之类的宏/函数，避免每个包各写一份。

### 2.4 纯算法离线回归（P1，长期收益最大）

CS16 的 `tests/preview` 把游戏逻辑做成“无宿主纯逻辑 + 控制台测试”，
本仓库完全可以照结构做，不需要 .NET：

| 包 | 可抽出的纯函数 | 测试内容 |
|---|---|---|
| `private-packages/nesting` | `nfp:*`、`ga:*`、`ga:score` | 已知零件/底板的 NFP、覆盖率、无重叠断言 |
| `private-packages/road-boundary` | 偏移、端头封口、面域并集后的环提取 | 十字/T 形/环形的顶点数与面积 |
| `packages/at-cnc/gear.lsp` | `gear-radii`、`gear-points`、`inv` | 齿数/模数 → 齿形点坐标 |
| `packages/at-math` | 74 个数值/字符串函数 | 边界值、负零、单位解析 |
| `packages/at-structure` | 截面/钢筋/表格计算 | 与手算样例对比 |
| `packages/networkx` | 最短路/连通分量（已有 py/js 版本） | Lisp 与 Python 结果一致 |
| `private-packages/ysd-mould/hole.lsp` | 孔位/槽位布局 | 与订单参数表对比 |

做法：纯函数不碰 `entget/command/vla-*`；测试用 SBCL 或现有 `make test-lisp` 跑；
CAD 侧只保留薄薄的“取点 → 调纯函数 → 落图”层。这样 CI 能红，回归不用开 CAD。

### 2.5 几何算法复用（P1–P2）

- **标签避让**：`packages/at-text/avoid.lsp` 的 `@text:ai-overlap-list` 现在是
  两两包围盒 O(n²)、只按固定方向移动；CS 的 `PlanDrawing` 用“矩形重叠 + 引线偏移 +
  多标签错行 + 候选方向评分”，可直接移植成纯 Lisp，先服务 `txt-avoid`，
  再给 `at-dim` 标注、`tg306-ann`、`at-planning` 复用。
- **空间索引/BSP**：`road-boundary`、`road-cross`、`route-of-hole2shape` 的点-线、
  线-线判断可用 BSP/网格加速；CS 的 `Trace()` 点-线段射线思路可参考，
  但常规制图数据量下收益有限，先做包围盒网格即可。

---

## 3. 需要 .NET 伴随模块（at-runtime）

### 3.1 at-sidebar：版本矩阵是**明确短板**（P0）

现状：`packages/at-sidebar/at-sidebar-AutoCAD.csproj` 同时写着
`TargetFramework=net10.0` 与 `TargetFrameworkVersion=v4.8.1`，
引用 `AutoCAD.NET 24.3.0`（AutoCAD 2024 API），LSP 只按
`is-zwcad`/`is-gstarcad`/其它 选 DLL，**没有按 AutoCAD 主版本选**。

CS16 的矩阵可直接照搬：

| AutoCAD | TFM | API |
|---|---|---|
| 2021–2024 | net48 | 24.0 |
| 2025–2026 | net8.0-windows | 25.0 |
| 2027 | net10.0-windows | 26.0 |

配合 `HostCompatibility.Check()`（运行时再校验 `ACADVER` + x64）和
`PackageContents.xml` 的 `SeriesMin/SeriesMax`，加载器按版本选 DLL；
不匹配时给出“本模块支持 2021–2024，当前 24.1s”的明确信息，而不是 NETLOAD 报错。

### 3.2 后台计算（LatestWorker）

适合迁移到后台的**只有不碰 CAD 对象的纯计算**：

- `nesting` 的 NFP/GA（已有 Python 引擎，可改成“提交 JSON → 轮询/回调结果”）；
- `tg306` 的碰撞检测（已经是 Python）与 IFC 字符串拼装；
- `at-bim` 的 IFC 导出（几何/关系拼装，写文件可以后台）；
- `ocr` 的图片上传/识别；
- `at-plot` 的图框识别（纯点/线集合计算）。

**不能**后台化：`entget/entmod/command/vla-*`、`ssget`、打开/保存图纸、
`_.PLOT`。这些仍必须在 CAD UI 线程顺序执行。收益是“计算不冻界面 + 请求合并”，
不是“多线程画图”。

### 3.3 非模态覆盖层（Transient/Overrule）

比 DCL 更适合：

- `at-plot`/`sd1t` 批打进度（第 n/共 m、当前文件、失败原因）；
- `at-library`/`block-view` 的图块预览（不再开 DCL 窗口）；
- `game-wzq` 棋盘（如果希望脱离 DCL）；
- `at-dim`/`at-text` 拖动时的实时尺寸/避让提示。

代价：要做成按需模块（`@::load-module 'runtime`），加载失败必须回退到现有
命令行/DCL 方式，不能进内核启动链。

### 3.4 真定时器（MessagePulse）

`game-wzq` 的源码在 `wzq.fas`/`wzq.zelx`，当前仓库无法直接改；
若拿到源码，`C:wzq` 的循环应改用 `@::runtime-timer-start`（内核调度器已支持该契约），
并遵守：inTick 防重入、单次 pending 唤醒、释放后不再回调、时间源不依赖 TDUSERTIMER。

---

## 4. 不建议照搬

- **InputCapture 全局键鼠**：CS16 依赖硬编码的 `acedRegisterFilterWinMsg` 导出名，
  AutoCAD 升级即可能失效；通用包不要用，游戏类也要隔离 + 失败降级。
- **VectorBatch/Shell 批量几何**：只对临时显示/覆盖层有效；永久图元仍应
  逐实体创建，否则会破坏图层、属性、块参照语义。
- **Scene 的 BSP/PVS/视锥裁剪**：对常规二维制图基本无用，只适合超大图纸预览。
- **MessagePulse 进启动链**：必须按需模块，不能成为内核/包的硬依赖。

---

## 5. 建议排期

| 优先级 | 工作 | 包 | 预估 |
|---|---|---|---|
| P0 | perf 埋点 + `C:@SUPPORT` 接入 | at-plot、sd1t、nesting、tg306 | 1–2 天 |
| P0 | 私有包 SHA256 + 版本清单 | sd1t、for-ffsj、tg306、ysd-mould、shaoshupai | 1 天 |
| P0 | at-sidebar 四族 TFM + ACADVER 门禁 | at-sidebar | 2–3 天 |
| P1 | 标签避让移植（纯 Lisp） | at-text、at-dim、tg306 | 2 天 |
| P1 | 纯函数抽取 + SBCL 测试 | nesting、road-boundary、at-cnc、at-math | 3–5 天 |
| P1 | 系统变量/视图保存恢复统一 | at-3d、at-text、at-dim、at-hvac、at-lab | 1–2 天 |
| P2 | at-runtime：定时器 + 后台计算 + 覆盖层 | nesting、tg306、at-bim、at-plot | 1–2 周 |
| P2 | 游戏/预览用真定时器 | game-wzq（需源码） | 2–3 天 |

---

## 6. 一句话总结

对 `packages/` 和 `private-packages/` 来说，AutoCAD-CS 的价值是**工程化**而不是游戏化：
用性能指标和支持包让长流程可排障，用版本矩阵和哈希让私有交付可验证，
用“纯逻辑 + 无宿主测试”让几何算法可回归，用可选 .NET 模块把后台计算、
非模态进度和跨版本组件补齐——**前两件事今天就能做，后两件事按需做**。

---

## 7. 实施状态（2026-11-30）

已落地（纯 Lisp / 构建脚本，均通过 atlisp-lint；带 ✅ 的已在 CAD 实跑）：

| 项 | 文件 | 状态 |
|---|---|---|
| 应用包 perf / 支持包入口 | `base/perf.lsp`（`@:perf-measure` / `@:perf-record` / `@:support-bundle`，老内核自动降级） | ✅ |
| 系统变量/视图保存恢复 | `base/state.lsp`（`@:state-save/restore`、`@:view-save/restore`、`@:with-state`） | ✅ |
| 批打阶段耗时 + 进度 | `at-plot/batch.lsp`（open/frame/plot/batch，`(i/n)` 进度） | lint |
| 图框导出耗时 | `private-packages/sd1t/export.lsp`（plot/merge/export-all） | lint |
| 排版耗时 | `private-packages/nesting/nesting-ui.lsp`、`nesting-py.lsp` | ✅ 几何自测 22/0 |
| 碰撞检测耗时 | `private-packages/tg306/tg306-collision.lsp`（export/python/all） | lint |
| IFC 导出耗时 | `at-bim/io.lsp`（ifc-write/ifc-export） | lint |
| 面域合并耗时 | `private-packages/road-boundary/road-boundary.lsp`（regions/union/join/generate） | lint（顺带修 `(push-var)` → `(push-var nil)`） |
| 私有包可校验交付 | `private-packages/scripts/release-package.js`（manifest + SHA256SUMS + zip/verify） | ✅ |
| at-sidebar 版本矩阵 | `at-sidebar.lsp` 按 ACADVER 选 `net/<系列>/`；`palette.cs` HostOk；`build-matrix.ps1` | lint（.NET 未在 Linux 编译） |
| 文字避让空间网格 + 8 方向候选 | `at-text/avoid.lsp`（`auto` 选最少重叠方向，`@text:avoid-selftest`） | ✅ |
| 纯逻辑自测 | `at-math/test.lsp`（14 项）、`at-cnc/test.lsp`（8 项） | ✅ |
| 私有包测试 | `nesting/test.lsp`（几何 22 项）、`road-boundary/test.lsp` | 几何 ✅ |

未落地（需要 .NET 伴随模块 `at-runtime`）：

- 真定时器（MessagePulse）与后台计算（LatestWorker）——内核侧
  `@::runtime-timer-start` 契约已就绪，加载模块后自动优先使用；
- Transient/Overrule 非模态覆盖层（进度/预览/棋盘）。

注意：`at-sidebar` 的 `build-matrix.ps1` 需要 Windows + .NET SDK + 对应
AutoCAD.NET NuGet 版本（25.0.0/26.0.0 如与实际不符，用参数覆盖）；
`dist/` 已被 gitignore，交付目录不会误提交。
