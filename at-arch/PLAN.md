# at-arch 功能扩展计划

> 建筑设计工具（天正 TCH_SPACE 重度依赖）。房间定位/面积汇总/窗地比检查、车位插入与编号、门窗统计、专篇图块插入（防水/绿建/公建/住宅说明）。

## 1. 概览
- 版本 0.1.0 / 分类 建筑工程 / 依赖 base / 自研
- 规模：at-arch.lsp 约 380 行 17 个函数 + lib.lsp 1 个 + 资源 dwg×7（车位/无障碍/机械车位/绿建专篇/防水专篇/河北省登记表）
- 数据源：TCH_SPACE（code/name/useArea/ExtWinArea 经 VLA 读取）

## 2. 现状功能清单
| 函数 | 位置 | 功能 |
|---|---|---|
| at-arch:setup | at-arch.lsp:41 | 配置对话框（tmp-search-str "@arch"） |
| at-arch:insert-parking / -accparking / -machineparking | 见文件 | 下载+dyndraw 插入车位类 dwg（兼容入口，统一委托 at-arch:insert-parking-block → lib.lsp insert-block） |
| at-arch:insert-block | lib.lsp:2 | 通用图块模板下载+插入（公建/住宅/防水/绿建专篇） |
| at-arch:parking-numbering | :205 | 框选车位（不选=全图）→ 识别车位 → 蛇形/坐标排序 → 编号属性递增，`*at-arch:parking-curr*` 续号记忆 |
| at-arch:parking-p / -name-p / -layer-p / -geom-p | :82+ | 车位识别：块名规则 或 图层+尺寸规则（命名不规范也能认） |
| at-arch:parking-type | :99+ | 车位类型：机械/无障碍/普通（名称关键字 + 宽度>=3300 判无障碍） |
| at-arch:parking-number-att | :110+ | 取编号属性名（先精确 NUMBER，再按 `*NUMBER*,*编号*,*车位号*`） |
| at-arch:parking-list / -select | :126+ | 筛选车位块（返回 车位列表.非车位数）/ 选中全部车位并分类型统计 |
| at-arch:parking-number / ai-parking-number | :163+ | 无交互编号核心 / AI 入口 |
| at-arch:locate-unnamed-space | :108 | 定位未命名房间（TCH_SPACE 组码 1="房间"）zoom w |
| at-arch:locate-space / menu-locate-space | :114/:135 | 按编号（数字）或名称（*通配）定位房间，显示总净面积并选集 |
| at-arch:w/space | :139 | 窗地比检查：TCH_SPACE 层 SPACE → VLA 读 ExtWinArea/useArea → 按 at-arch:w/ua 表（卧室1/7 办公1/5 走廊1/10…）判定，不合规标红(12)/合规无色 |
| at-arch:check-w/ua | :183 | 房间名 wcmatch 匹配窗地比标准表 |
| at-arch:sel-same-space / sel-same-name | :195/:218 | 选同面积（41 容差 0.005/42 容差 10）/同名称房间 |
| at-arch:onoff-spacearea | :238 | 房间面积显隐切换 |
| at-arch:sum-spacearea | :248 | 总建筑面积（useArea 求和） |
| at-arch:door-window-stat | :265 | 门窗统计：框选 → 按型号分组计数 → `table:make` 出 ACAD_TABLE |
| at-arch:make-table | :297 | 交互选插入点，复用 `door-window-table` 以 `table:make` 自适应列宽落表 |
| at-arch:export-space-csv | :346 | 房间 CSV 导出（编号/名称/面积） |
| at-arch:area-summary | :375 | 按名称分类汇总建筑面积 |

## 2.5 已修复 / 已增强
- **车位编号重做（P0，v0.1.1）**：原实现 `(@::prompt "请框选")` 后却用 `block:ssget nil` 取全图（框选无效）、只认 `NUMBER*` 属性（`CAR-NUMBER` 漏掉）、无车位识别、无缺属性提示、`parking-curr-number` 裸全局。
  现在：`at-arch:parking-p` 三重规则识别车位（块名 / 图层+尺寸），`parking-list` 过滤并统计非车位数，`parking-number` 支持蛇形排序（`pickset:sort-by-row`）与 `xyXY` 两种，缺编号属性的车位跳过并提示（不占号），`*at-arch:parking-curr*` 记忆续号，新增 AI 入口 `at-arch:ai-parking-number`。
- **车位识别（新增）**：`@arch:parking-layer` + `@arch:parking-size` 解决"块名是 ded/ADFHADGHSA 这类乱名"的场景——实测该地库 127 个 `ded`（2.4×5.1，层`地面停车位`）识别为车位；同层 0.7×1.7 的 `ADFHADGHSA`（挡车器）与图框块（层不符）正确排除。
- **lib 复用**：蛇形排序提取为 `pickset:sort-by-row`（lib/src/pickset/sort-by-row.lsp），at-block 的 `@block:sort-by-snake` 改为调用它。

## 3. 新功能（NEW）
- ✅ **F1 房间批量命名（P1，2026-12-27）**：新增 `at-arch:room-pad` / `at-arch:room-name-by-rule`（prefix 前缀+序号、floor 层号-房间号）、`at-arch:space-list` / `space-sort` / `space-get` / `space-put`（VLA 优先、entmod 回退）、`at-arch:room-batch-rename` 及无交互入口 `at-arch:ai-room-rename`，交互入口 `at-arch:room-rename` 已加菜单「房间批量命名」，批量写 TCH_SPACE 组码 1(名称)/2(编号)，自动跳过「建筑面积」统计对象并支持失败回滚；`locate-space` 增补组码 1/2 双向回退，配合命名形成"命名→定位"闭环；新增配置 `@arch:room-name-rule/-prefix/-floor/-width`。
- ✅ **F2 面积汇总表出图（P1，2026-12-27）**：`at-arch:area-summary` 保留命令行按名称汇总并增加按楼层分组（优先 Z 坐标，否则从编号/名称提取，如 `3-07`/`3层`/`3F`，均无归“未分层”）；新增 `at-arch:floor-label` / `area-group` / `area-summary-data` / `area-report-matrix` 与无交互入口 `at-arch:ai-area-summary (sel pt csvfile)`，用 `table:make` 落 ACAD_TABLE 并通过公共 `at-arch:write-csv`（`export-space-csv` 同通道）导出 CSV。
- ✅ **F3 窗地比报告出图（P1，2026-12-27）**：`at-arch:w/space` 的 `ui:dyndraw` 预览改为可落图 `table:make`（提示插入点），并把不合规房间（`at-arch:w/space-bad-results`）导出为 CSV；新增 `at-arch:w/ua-limit` / `w/ua-result` / `w/space-data` / `w/space-report` 及无交互入口 `at-arch:ai-window-floor-report (sel pt csvfile)`，保留不合规标红与既有窗地比标准表。
- **F4 车位面积/数量统计（P2）**：按车位类型（普通/无障碍/机械）统计数量与面积，出表（配合规划指标 at-planning）。
- **F5 专篇插入增强（P2）**：insert-block 系列支持参数化（层数/面积等属性回填）、河北省登记表按项目信息自动填表。
- **F6 房间净高/面积联动检查（P3）**：读天正房间属性做合规检查扩展（净高、疏散宽度）。

## 4. 改进（IMPROVE）
- **I0 占位菜单（P0）**：menus.lsp 注册 `at-arch:hello`（未定义）×4，点击即错；删除 menus.lsp（at-arch.lsp:11 已有完整菜单）。
- ✅ **I1 车位插入参数化（P1，2026-12-27）**：车位/无障碍/机械三个插入函数原各含一份下载+`ui:dyndraw` 重复逻辑，且无障碍/机械分支在文件已存在/下载后路径不一致。现三种图块统一委托 `at-arch:insert-block`（唯一插入实现，补 docstring）；新增参数化入口 `at-arch:insert-parking-block (dwgname)`（经 `at-arch:parking-dwgname` 归一化，nil/空串取 `"车位"`），`insert-parking`（零参兼容，AutoLISP 实参不可省略）/`insert-accparking`/`insert-machineparking` 均保留为一行兼容入口并委托该参数化函数；`test.lsp` 补图块名归一化用例。
- ✅ **I2 下载轮询（P1，2026-12-27）**：`(@:alert "正在下载…")(sleep 5)` 固定等待改为轮询 `findfile` + 超时。新增 `at-arch:wait-file (path timeout step)`（按步长轮询，超时/非法参数返回 nil，缺省 60 秒/0.5 秒）与 `at-arch:ensure-block-file (dwgname)`（缺失下载后轮询等待，返回本地路径）；`at-arch:insert-block` 改用该入口，移除固定 `sleep 5` 与模态提示；`test.lsp` 补轮询用例。
- ✅ **I3 窗地比标准表配置化（P1，2026-12-27）**：`at-arch:w/ua` 硬编码表迁移为配置项 `@arch:w/ua`（`房间通配符=限值`，分号/换行分隔，支持 `1/7` 与 `0.2`）；新增 `at-arch:w/ua-parse` / `w/ua-format` / `w/ua-rules` / `w/ua-set`（替换并写入配置，无效输入不改表），`check-w/ua`、`w/ua-limit` 与窗地比报告统一读取配置表，保留全局 `at-arch:w/ua` 兼容覆盖与默认回退；`窗地比.lsp` 改为配置同步入口；`test.lsp` 补解析/替换/恢复/旧全局兼容用例。
- ✅ **I4 make-table 改用 table:make（P2，2026-12-28）**：移除 `at-arch:make-table` 的纯 text 手画逻辑（列宽/字高写死 `* draw-scale 8/40`），新增 `at-arch:door-window-data`（按型号分组计数）、`at-arch:door-window-matrix`（序号/型号/数量+总计矩阵）、`at-arch:door-window-table`（调用 `table:make` 落 ACAD_TABLE，列宽按内容自适应）与无交互入口 `at-arch:ai-door-window-table (sel pt)`；`door-window-stat` / `make-table` 保留原交互与调用契约并委托新入口；`test.lsp` 补矩阵/空输入用例。
- **I5 VLA 读取健壮性（P2）**：TCH_SPACE 属性用 `vlax-get-property` 直读，天正版本差异可能抛错；包 `vlax-3d-object` 前判断 + 回退组码。
- **I6 河北省登记表 dwg 未入菜单（P2）**：资源存在但无插入入口，补菜单项或从 :FILES 移除。

## 5. 重构（REFACTOR）
- ✅ **R1 房间数据访问层（P1，2026-12-27）**：新增 `at-arch:space-info` 返回 alist（`code`/`name`/`useArea`/`ExtWinArea`），配套 `space-prop`/`space-dxf`/`space-area-value` 统一 VLA 异常捕获与 DXF 回退（文本组码 2/1、useArea 回退组码 41、非 ename 返回 nil）；`space-get`/`space-use-area`/`daylight-area`/`daylight-space-text` 保留既有接口并委托 `space-info`；`w/space-data`、`area-summary-data`、`export-space-csv`、`ai-daylight-check` 等调用点改为单次读取，`test.lsp` 补纯逻辑用例，`atlisp-lint` 0 error。
- **R2 统计输出统一（P2）**：door-window-stat / area-summary / export-space-csv 的"分组计数"逻辑重复 → `(at-arch:group-count lst key-fn)`。

## 6. lib 协同
- 复用：`table:make`（I4/F3）、`pickset:sort`（已用）、`string:*`（CSV 转义）、`excel:*`（F2 可选）
- 跨包：at-planning（规划指标）、at-pm（图纸目录）共享"统计→表格→CSV"管线

## 7. 优先级与工作量
| 条目 | 优先级 | 预估 | 备注 |
|---|---|---|---|
| I0 占位菜单 | P0 | 0.1h | — |
| I1 插入参数化 | P1 | 0.5h | ✅ 2026-12-27 |
| I2 下载轮询 | P1 | 0.5h | ✅ 2026-12-27 |
| R1 数据访问层 | P1 | 1.5h | ✅ 2026-12-27 |
| F1 批量命名 | P1 | 2h | ✅ 2026-12-27 |
| F2/F3 报告出图 | P1 | 各 1.5h | ✅ 2026-12-27 |
| I3 标准表配置 | P1 | 0.5h | ✅ 2026-12-27 |
| I4 table:make | P2 | 1h | ✅ 2026-12-28 |
| F4/F5 | P2 | 各 2h | — |
| I5/I6 | P2 | 1h | — |
| R2 | P2 | 1h | — |

## 8. iMini 建筑命令复现（arch-draw / axis / beam / column / wall / win / stair / symbol）

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_axis_line / axis_arc / axis_text / axis_out / axis_update | `ai-axis-line` / `ai-axis-text` / `ai-axis-update` | ✅（圆弧轴网未做） |
| mini_wall / wall_width / line_to_wall / wall_cover / erase_wall | `ai-wall` / `ai-wall-width` / `ai-line2wall` / `ai-wall-cover` / `ai-erase-wall` | ✅ |
| mini_c_column / l_column / t_column / O_column / r_column / pline_to_column | `ai-column`（shape=r/o/c/l/t）/ `ai-pline2column` | ✅ |
| mini_beam / line_to_beam / beam_width | `ai-beam` / `ai-line2beam` / `ai-beam-width` | ✅ |
| mini_door / win / hole_door / win_text / win_list | `ai-door` / `ai-win` / `ai-hole-door` / `ai-win-text` / `ai-win-list` | ✅ |
| mini_Fix_Wall / fix_beam / modify_win / match_win / coner_win | — | ⬜ P1 |
| mini_win_direction1/2（内外/左右翻转） | — | ⬜ P1 |
| mini_stair_plan / elevator | `ai-stair-plan` / `ai-elevator`（stair.lsp） | ✅（arc_stair / auto_stair / stair_section / analyzeview 未做） |
| mini_bg / zb（标高坐标） | `ai-elev` / `ai-arch-coord`（symbol.lsp） | ✅（ztbg / gcbg / 3dzb 未做） |
| mini_break_line / index_sec* / index_north | `ai-break-line` / `ai-sec-symbol` / `ai-north`（symbol.lsp） | ✅（dot_line / arrow_line* / indexnum* / index_mirror 未做） |
| mini_dline / line_to_dline / middle_line / ygpx | — | ⬜ P2 |
| mini_winelev / elev_arcwin / winelev2 / kqx / mqblpm / door_elev / win_text_elev（门窗立面） | — | ⬜ P2 |
| mini_tamped_soil / nature_soil / air_brick / face_brick / batting_fill / cement_mortarsec / Reinforced_Consec / cement_Consec | — | ⬜ P2 |
| mini_hip_roof / build_high / build_shadow | — | ⬜ P2 |

### 已知限制
- 门窗为简化符号（门框+门扇+弧 / 三线窗），未做参数化门窗库。
- 墙体配对按「同顶点数 + 逐点距离近似相等」，异形墙可能配不上。
- 本轮仅静态 lint 通过，未在 CAD 实测（at-edit/at-landscape 已实测）。

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`symbol-extra.lsp`
- 新增能力：指引符号、序号球、剖切符、剖面号、对称符、箭头/空心箭头、圆柱截断线
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。

## 论坛需求：一键孔洞/洞口-孔洞切换（✅ 2026-11-30）

- 新增 `hole-points` / `hole-geom` / `ai-hole-cut` / `ai-hole-mark` / `ai-hole-toggle` / `ai-hole` / `C:HOLE`。
- 矩形沿墙方向切墙，圆形以直径切墙；MARK 不动墙，CUT 只切墙，BOTH 切墙+标识。
- 待 CAD 实测：240 厚墙开 900 矩形洞缺口 900、圆 r=300 缺口 600、标识线数量、toggle 可逆、一次 U 恢复。

## 住建局职责映射：建筑节能（2026-12-07）

来源：`docs/feature-plan-20261207-zhujianju.md`（职责 2「拟订建筑节能…规划和政策并指导实施」）。

- ✅ **R1.1 窗墙比 / 体形系数**：新增 `energy.lsp`（朝向换算、分朝向墙/窗面积、窗归属最近墙段、
  体形系数 `1/H + P/A`、分朝向限值判定、超限外窗上色、AI 入口 `at-arch:ai-energy-check`）；
  菜单组「@建筑节能」；`atlisp-lint` 0 error；**CAD 实测通过**（20×10 外墙 + 4×6 窗：
  体形系数 0.633333、东向窗墙比 0.4、2 条违规、超限窗上色 1 个）。
- ✅ **R1.1b 限值表导入（Z2 代码部分）**：新增 `at-arch:energy-limits-valid-p` /
  `at-arch:energy-limits-set` / `at-arch:energy-limits-file` / `at-arch:energy-limits-import`；
  菜单加「导入地区限值表」；校核清单见 `docs/energy-limits-checklist.md`；
  **CAD 实测通过**（导入 demo 地区 → 返回 1，南向窗墙比 0.5、5 层体形系数 0.35；
  非法数据返回 nil，河北省原值 0.45 不受影响）。
- ✅ **R1.2 限值校核（2026-12-27）**：已对照正式文本逐项校核并更新 `at-arch:energy-limits`：
  GB 55015-2021（表 3.1.2/3.1.4，寒冷地区）体形系数 ≤3 层 0.57 / >3 层 0.33，
  窗墙比南 0.50 / 北 0.30 / 东西 0.35；河北 DB13(J)185-2020（节能 75%，表 4.1.3/4.1.4，寒冷地区）
  同为 0.57/0.33、0.50/0.30/0.35；天津 DB29-1-2013（表 4.1.3/4.1.4）
  体形系数 0.52/0.33/0.30/0.26（≤3 / 4~8 / 9~13 / ≥14 层）、
  窗墙比南 0.70（另有 ≥0.30 要求）/ 北 0.30 / 东西 0.35。
  `"note"` 与 README 去掉「示例」并注明条文来源；`test.lsp` 补三地区限值/边界用例；
  新版 DB/T29-1-2026 已于 2026-09-01 取代 DB29-1-2013，已在 note/README 标注按新版正式文本复核。
- ✅ **R1.3 登记表/专篇（2026-12-07）**：新增 `at-arch:ai-energy-form`（按属性标签关键词
  写 9 个字段）、`at-arch:energy-form-values`、`at-arch:ai-energy-brochure`
  （10 行专篇文本）、`at-arch:energy-brochure-write`（单行 TEXT 落图）、
  交互 `energy-form` / `energy-brochure`，菜单加「填写节能登记表」「生成节能专篇」；
  **CAD 实测通过**（9 字段写入、missing 空；专篇 10 行、写入 10 个 TEXT）；
  `atlisp-lint` 0 error。模板实际属性名需按项目登记表图块配置。
- ✅ **R1.4 采光（2026-12-27）**：在 `energy.lsp` 补采光系数估算与判定：
  `at-arch:daylight-coefficient`（C=(A窗/A地)×τ×θ×η×100，τ/θ/η 配置化）、
  `at-arch:daylight-limit`（房间用途→C_min 参考限值表）、
  `at-arch:daylight-room-result`、无交互 `at-arch:ai-daylight-check`（读 TCH_SPACE
  ExtWinArea/useArea）与交互 `at-arch:daylight-check`（打印结果、不合规标红），
  菜单加「采光系数检查」；`test.lsp` 补纯逻辑用例；`atlisp-lint` 0 error；
  限值表为参考示例，转 stable 前须按项目适用标准校核。

## 建筑辅助简化版（2026-12-08，⬜ 未 CAD 实测）

- 新增 `arch-extra.lsp`，菜单组「建筑2」，13 个 `@arch:ai-*` 参数化入口 + 交互入口：
  矩形中线/分区/分格、基坑放坡、木结构框、铝板三视、立面框架、桥位、内框、
  索引符号、地面标识、图章、基准符。
- 均为**简化版**：几何轮廓正确、参数齐全、失败返回 nil 且只 `princ` 提示。
- 状态：`atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 13/13 通过：中线/分区/分格、基坑、木框、三视、立面框、桥位、内框、索引符、地面标识、图章、基准符。

## 补充七（2026-12-08）

- 新增 `@arch:ai-stairs`（梯段框+踏步线+上行箭头+「上」字）与 `@arch:ai-opening`（矩形+对角线开洞标记），菜单「建筑3」。CAD 实测：楼梯 14 个图元、开洞 3 个图元。
- 矩形中线/分区/分格、内框、索引符号、地面标识、图章、基准符经 CAD 实测为标准图形，状态提升为完整实现。

## 补充八（2026-12-08）

- 基础分坑（7 图元）、木结构框（10）、铝板三视（7）、立面框架（6）、桥位（6）经 CAD 实测，几何/数量正确，状态提升为完整实现。

## CD-P0-4A 建筑平面施工图组合（2026-12-30）

- 新增 `arch-plan.lsp`：
  - `at-arch:ai-arch-plan (spec pt)`：按轴网/墙/房间/门窗/楼梯参数一次生成完整建筑平面，
    含轴号、尺寸链（分段+总长/总宽）、房间名与面积、门窗编号、指北针、门窗表；
    所有实体写 `AT_ARCH` XDATA 来源链接（project/sheet/source）。
  - `at-arch:ai-arch-drawing` 为同义组合入口。
  - `at-arch:ai-arch-plan-facts (sel)`：从图元 XDATA/几何回读 facts（rooms/doors/windows/
    axes/grid/dimensions/tables/source_links）；每个语义对象附 `confidence`/`source_link`/
    `source_handles`，返回 `review_items`/`confidence_stats`/`coverage`/`review_threshold`，
    缺来源链接或低于阈值（默认 0.7，`at-arch:*plan-review-threshold*` 可配）进入复核项。
  - `at-arch:ai-arch-plan-check (spec facts threshold)`：对比期望语义计算 recall/precision，
    并输出按 room/door/window 的差异明细 `diffs`（missing/extra/attribute + 证据 handle）、
    `diff_counts`、`review_items`、置信度/来源覆盖统计；旧字段 ok/recall/precision/threshold/
    metrics/mismatches 保持兼容（DV-P1-2）。
  - 离线回归：`python3 scripts/test_arch_plan_facts.py`（CLISP 提取纯逻辑块 + schema 校验）。
  - `at-arch:ai-arch-dim-check (facts)`：校验尺寸链合计=总尺寸、轴网间距=总尺寸、
    标注文字=实测值、门窗表宽高=图面门窗。
  - `at-arch:ai-arch-selftest`：生成最小平面并回读校验（recall/precision≥0.9、尺寸一致）后清理。
- 门窗表复用 `at-arch:table-model-*` 单一模型与 `table:make`，缺少表格库时降级自绘表并写 TROW XDATA。
- 新增 `tests/arch-plan-drawing.lsp`；`at-arch/test.lsp` 补门窗表统计与尺寸链纯逻辑用例。
- CAD 真机自测：`at-arch:ai-arch-selftest` 返回 ok=T、recall=1.0、precision=1.0、dim_ok=T。
