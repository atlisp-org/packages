# at-library 功能扩展计划

> @图库：在线图库（2.4 万符号）检索/插入 + 本地文件夹图库。
> 数据层在 `lib/src/library/`，本包负责交互与出图。

## 1. 已实现

| 能力 | 函数 | 文件 | 状态 |
|---|---|---|---|
| 在线图库搜索插入 | `at-library:insert` / `browse` / `insert-by-name` | at-library.lsp | ✅ |
| 标准图框 | `at-library:frame` | at-library.lsp | ✅ |
| 图例生成 | `at-library:legend` | legend.lsp | ✅ |
| 标准件明细表 | `at-library:bom` | bom.lsp | ✅ |
| 图库文件批量归一化 | `at-library:normalize-file` / `normalize-dir` | normalize.lsp | ✅ |
| 本地文件夹图库扫描 | `at-library:local-scan` / `ai-local-scan` | local.lsp | ✅ |
| 本地图库检索 | `at-library:local-search` / `ai-local-search` | local.lsp | ✅ |
| 本地图库插入 | `at-library:local-insert` / `ai-local-insert` / `local-insert-file` | local.lsp | ✅ |
| 幻灯片库名称读取 | `at-library:slb-names` / `ai-slb-names` / `slb-list` | slb.lsp | ✅ |
| 本地多根目录 | `at-library:local-roots-list` / `local-scan-multi` / `local-search-multi` | local.lsp | ✅ |
| 多库浏览与多选插入 | `at-library:local-browse` / `local-browse-insert` / `local-insert-items` | local.lsp | ✅ |
| 本地图库选中即预览 | `at-library:local-preview` / `ai-local-preview` / `preview-keep` / `preview-discard` | preview.lsp | ✅ |
| 本地图库分页浏览 | `at-library:local-browse-paged` / `pick-parse` / `pick-page` | browse-paged.lsp | ✅ 2026-11-16 |
| 多根配置 | `at-library:local-roots` 配置 + `at-library:local-set-roots` | at-library.lsp / local.lsp | ✅ |
| 我的图库元数据 | `at-library:meta-load` / `meta-search` / `ai-local-search-filter` | catalog.lsp | ✅ 2026-12-19 |
| 属性自动填充插入 | `at-library:insert-with-attrs` / `ai-insert-with-attrs` | catalog.lsp | ✅ 2026-12-19 |
| 三源搜索 | `at-library:ai-search-all`（本地/元数据/在线） | catalog.lsp | ✅ 2026-12-19 |
| 图元采集入库 | `at-library:ai-collect-meta` / `ai-export-symbol` / `ai-collect-symbol` / `ai-make-sld` / `collect-symbol` / `metadata-edit` | collect.lsp | ✅ 2026-12-19 |

## 2. CAD 实测（2026-11-01，AutoCAD 24.1s / MCP）

测试目录：`.local-test/{trees,shrubs}/{ginkgo,maple}.dwg`

- `ai-local-scan`：返回 2 条，id 为 `shrubs/maple`、`trees/ginkgo`，路径正确。
- `ai-local-search "ginkgo" 5 root`：命中 `trees/ginkgo`，前缀匹配优先。
- `ai-local-insert "ginkgo" '(0 0) root 1.0 0.0`：生成 `INSERT`，块名 `ginkgo`，
  插入点 `(0 0 0)`，比例 1.0；删除块参照后图面恢复。
- `ai-slb-names`：合成 3 条目的 `.slb`（31 字节头 + 3×36 字节目录）→
  `(SLIDE1 SLIDE2 SLIDE3)`；文本来自明经 thread-113336 的 `gxl-slb2sldnames`，
  改为按 `(文件大小 - 31) / 36` 计算条目数，增加 EOF 保护与空格裁剪。

### 多根目录 / 多选插入（2026-11-01 追加）

测试目录：`/tmp/libA/{门/example}.dwg`、`/tmp/libB/{窗/example,窗/window,门/example}.dwg`
（`/tmp/libB/门/example.dwg` 与 libA 的 rel 相同，用于验证去重）。

- `(@:set-config 'at-library:local-roots "/tmp/libA;/tmp/libB")` →
  `(at-library:local-roots-list)` 返回 `("/tmp/libA/" "/tmp/libB/")`。
- `(at-library:local-scan-multi '("/tmp/libA" "/tmp/libB") 6)`：返回 3 条
  （`门/example` 取 libA 的、`窗/example`、`窗/window`），每条带 `root`；
  libB 里同 rel 的 `门/example` 被丢弃。
- `(at-library:ai-local-search "example" 10 '("/tmp/libA" "/tmp/libB"))`：返回 2 条，
  rel 为 `窗/example.dwg`、`门/example.dwg`，无重复。
- `(at-library:local-search-multi "门" 10 roots)`：返回 1 条（`门/example` 前缀命中）。
- `local-insert-items`（`local-browse` 选中后的插入路径）`'(0 0)` 插入 2 条：
  返回 2 个 INSERT ename，第 2 个插入点 x=58013.7（首块宽 52739.7 的 10% 间距），
  包围盒 `x 7075~59815` 与 `65089~117829` 不重叠。
- `(at-library:local-browse)` 在 `FILEDIA=0` 下直接返回 nil、不弹框、不占命令行；
  DCL 多选本身需人工点选（`FILEDIA=1`）。
- 旧接口：`ai-local-scan` 单目录返回 1 条、`local-search` 单目录命中 1 条，行为不变。

### 选中即预览（2026-11-02）

测试目录（中文多根）：`tmp/atlib-preview-test/图库A/{门/双开门.dwg}`、
`图库B/{门/折叠门,窗/推拉窗}.dwg`，配置
`at-library:local-roots = "…/图库A;…/图库B"`。

ZWCAD 2026（`.55`，Drawing8）实测：

- `(at-library:ai-local-preview "门" '(0 0) nil 1.0 0.0)` →
  `INSERT` / 块名 `双开门` / 图层 `LIB-PREVIEW` /
  包围盒 `((0 0 0) (1000 500 0))`；`VIEWCTR` = `(500 250 0)`（包围盒中心），
  打印 `预览: 门/双开门.dwg  [来源根目录 …/图库A/]`。
- 取消：`preview-discard` 后 `(ssget "X" '((8 . "LIB-PREVIEW")))` 为 nil，
  `VIEWCTR` / `VIEWSIZE` 恢复到调用前且 `equal` 1e-8 为 T。
- 保留：`preview-keep` 后图层回到 `0`（当前层），图中 1 个 `INSERT`；
  再插入同名块仍只有 1 个块定义（`tblsearch` 命中），无重复定义报错。
- 全路径入口、关键字无匹配（返回 nil）均已验证。
- `local-preview` 的 `getstring` / `getint` / `getpoint` 输入提示没有 MCP 键盘通道，
  未逐键模拟；其保留 / 取消分支已通过 `preview-keep` / `preview-discard` 单独验证。
- AutoCAD 24.1s 实例在本次会话中无可打开图纸（COM 返回
  `RPC_E_SERVERCALL_RETRYLATER` / `No open document`），该平台实测待补。

## 2.5 P1-2 结构化图库 / 我的库 / 三源搜索（catalog.lsp，2026-12-19）✅

- 新增 `catalog.lsp`（加入 pkg.lsp :FILES，版本 0.1.7）：
  - 配置 `@library:catalog-file`、`@library:source`。
  - `meta-load` 读取 CSV/TSV/LSP（load 末表达式）/JSON，字段别名规范化。
  - `meta-search`（关键字 + w/hole/od/type 适配过滤，编码/名称前缀优先）；
    `ai-local-search-filter` 在本地检索结果上叠加 meta/score；
  - `insert-with-attrs` / `ai-insert-with-attrs`（只改已有属性标签，返回 `(ref . changed)`）；
  - `ai-search-all` 三源合并搜索（本地文件夹/元数据/在线 library:search，失败降级）；
  - 菜单「@图库」新增：我的图库：元数据搜索、按规格适配筛选。
- 状态：静态 lint 0 error；未做 CAD 真机测试。

## 2.6 P1 图元采集入库（collect.lsp，2026-12-19）✅

- 新增 `collect.lsp`（加入 pkg.lsp :FILES，版本 0.1.8）：
  - `at-library:ai-collect-meta name root meta`：写入/更新本地图库元数据 CSV
    （复用 catalog.lsp 的解析/规范化；`@library:catalog-file` 为 CSV/TXT 时合并已有行，
    否则写 `root/catalog.csv`；按文件路径/文件名/名称匹配，空字段不覆盖旧值）。
  - `at-library:ai-export-symbol ents name file`：块参照/块定义优先 `_.-WBLOCK`
    （不可用时退回临时块参照 + VLA WBlock），任意图元集合用临时选择集 + VLA WBlock；
    自动补 `.dwg` 与创建目录，失败恢复系统变量并返回 nil。
  - `at-library:ai-collect-symbol ents name root meta`：导出 + 写元数据，生成
    `root/<类别?>/<清理后名称>.dwg`，返回 `(("file" . 路径) ("name" . 名) ("meta-file" . 路径))`。
  - `at-library:ai-make-sld file`（可选）：`MSLIDE` 保存当前视图为幻灯片。
  - 交互入口 `at-library:collect-symbol`、`at-library:metadata-edit`；
    菜单「@图库」新增「采集为图库符号」「编辑图库元数据」。
- 状态：静态 lint 0 error；未做 CAD 真机测试。

## 2.7 图块合规审查与一键替换（audit.lsp，2026-12-23）✅

- 新增 `audit.lsp`（加入 pkg.lsp :FILES，版本 0.1.9）：
  - `at-library:--std-node-ids` / `--find-std-node`：用 std-details 的
    `*std-catalog*` 识别块名里的标准节点 ID（`atoms-family` 跨 CAD 兼容）。
  - `at-library:ai-audit-drawing`：扫描当前图纸所有 INSERT，按块名计数并分类为
    `standard-candidate`（标准节点候选，须专业复核）/ `library`（图库符号）/
    `unknown`（未入库 + 图库搜索建议），返回 total/unique/standard/unknown/items。
  - `at-library:ai-audit-json`：同一结果的 JSON 串（MCP `library_audit` 调用）。
  - `at-library:ai-replace-block old new`：把图纸里 `old` 块名的块参照全部
    `entmod` 改为 `new`（目标可为已存在块名或图库 id，id 自动载入块定义），
    返回替换数量；不删旧块定义。
  - `at-library:check` + 命令 `ATLIB-CHECK` + 菜单「@图库 → 图块合规审查」：
    打印审查报告，可按序号交互替换（回车用建议第一条）。
- 状态：静态 lint 0 error；未做 CAD 真机测试。

## 2.8 图块复用分析（reuse.lsp，0.2.0，2026-12-25）✅

- 新增 `reuse.lsp`：重复块结构签名检测（`ai-duplicate-blocks`）、
  图库+标准节点推荐（`ai-recommend-block`）、复用率报告（`ai-reuse-report`）、
  交互命令 `ATLIB-REUSE`；字符串键 alist，无交互安全。
- 状态：静态 lint / CAD 实测见执行记录。

## 2.10 多根同 rel 手动切换（0.2.1，2026-12-28）✅

- `at-library:local-scan-multi-all`：跨根扫描全部 dwg（不按 rel 去重，条目带 `root`），
  供查找同 rel 的其他根副本；既有 `local-scan-multi` 去重契约不变。
- `at-library:local-variants (rel roots)` / `at-library:ai-local-variants`：按 rel
  返回所有根目录副本（忽略大小写与路径分隔符差异），无匹配返回 nil。
- `at-library:local-browse`：在多选列表中给同 rel 有副本的条目追加
  `[其他根的副本: 别名...]` 标注；选中后调用 `local-choose-variant` 逐项选择根副本
  （回车/无效输入保留当前根），再按所选根的文件批量插入。
- 状态：静态 lint 0 error；未做 DCL 真机交互测试（`local-browse` 依赖 DCL）。

## 3. 未实现（backlog）

| 优先级 | 项目 | 说明 |
|---|---|---|
| P1 | 缩略图预览 | 读取 dwg 预览图（`vla-GetThumbnail` / DwgThumbnail）显示在选单里；需 DCL 或面板 |
| P2 | 同名 dwg 处理 | CAD 块表按名称唯一，不同目录同名文件会复用块定义；可加「目录前缀命名」选项 |
| P2 | 扫描缓存 | 大目录每次全量递归；可按 root + 目录 mtime 缓存索引到 `@::*prefix*/library-local.tsv` |
| ✅ P2 | 多根同 rel 的手动切换 | 已实现：`local-scan-multi-all` / `local-variants` / `ai-local-variants` 查副本；`local-browse` 标注「其他根的副本」并逐项选择根副本 |
| P3 | 目录树导航 | 现在是一屏平铺（最多 50 条）+ 根目录别名，可补按目录逐级下钻 |

## 4. 已知限制

- 递归深度默认 6 层，跳过非 `.dwg` 文件；不跟随符号链接。
- 插入走 `block:insert`，dwg 直接作为块定义进入当前图，不复制文件、不转换版本。
- 文件名建议唯一；中文名在 GBK 环境下正常，UTF-8 环境需确认 CAD 代码页。
- 多根去重按 `rel`（相对根目录的路径）判断：`libA/门/门.dwg` 与 `libB/门/门.dwg`
  视为同一符号，只保留配置里靠前的根目录。
- `local-browse` 依赖 DCL：`FILEDIA=0` 时不会弹框，直接返回 nil；批量/Agent 场景请用
  `local-scan-multi` + `local-insert-items`。

## 2.9 企业图库增量/健康报告（2026-12-25，B5）
- `ai-local-scan-diff`、`ai-library-audit-export` 已加入 `reuse.lsp`；lint 0 error。

## 2.11 图库样本/复用反馈基准接入（2026-12-30，LB-P1-1）✅
- `reuse.lsp` 新增无交互入口：
  - `at-library:ai-library-samples`：复用 `ai-audit-drawing` / `ai-recommend-block` /
    `ai-reuse-report` / `ai-search-all`，产出图库符号、标准节点、未入库块及推荐候选
    样本清单与统计（`atlisp.library-samples.v1`）。
  - `at-library:ai-library-samples-export`：导出 JSON 供基准生成脚本使用。
  - `at-library:ai-reuse-feedback`：按块名去重把未知/无推荐块样本追加本地 JSONL 沉淀
    （仅本机，不入公共仓库）。
- `scripts/gen_library_bench.py` 由导出脱敏生成 `docs/bench/drawings/library-samples.json`
  与 `case-018-library-block-audit`（块识别/未入库块建议）、
  `case-019-library-reuse-drawing`（图库优先绘图 Spec），并保留已有基准清单。
- `eval_drawings.py` 新增图库块状态识别、未入库块建议召回/精度与复用率一致性指标。


## 2.12 AI 图框/图例/明细表复用图库模板（LB-P1-2，2026-12-30）✅
- 新增 `templates.lsp`（加入 pkg.lsp :FILES，版本 0.2.2）：
  - `at-library:ai-frame`：优先调用既有 `at-library:frame` 复用图框库模板，支持
    `opts` 自定义块名（复用已有块定义、不重复定义）或模板文件；返回
    `template_source`/`template_version` 与 `degraded`/`degraded_reason`，缺失显式降级。
  - `at-library:ai-legend` / `ai-bom`：调用既有 `at-library:legend` / `at-library:bom`，
    返回来源/版本/行数据/新建图元；`ai-legend` 支持 `opts` 显式自定义块名表。
  - `at-library:ai-standard-node`：复用 `std-details` 的 `std:find`/`std:insert`，
    返回节点来源/版本，缺失或库不可用时显式降级。
- `legend.lsp` 抽出 `at-library:--legend-render`，既有 `at-library:legend` 契约不变。
- `at-pm` 新增 `@pm:ai-insert-frame-ex`（优先图库/自定义块，缺失降级到纯 LISP 图框）；
  `at-arch:ai-arch-plan` 的 spec 可选 `frame`/`legend`/`bom`/`nodes` 接入模板复用并回传
  模板结果与 `degraded_reasons`。
- 测试：`tests/library-templates.lsp`（自定义块名、缺失模板、重复块定义、来源/版本、
  at-pm/at-arch 组合入口）。
