# @图库（at-library）

把 atlisp.cn 在线图库（**24,699 个专业符号，15 个专业**）变成 CAD 里的日常能力：
搜索、插入、图框、图例、标准件明细表。

数据层在函数库 `lib/src/library/`（`library:` 命名空间），本包只做交互与出图。

## 命令（菜单「@图库」）

| 菜单 | 函数 | 说明 |
|---|---|---|
| 搜索并插入 | `(at-library:insert)` | 关键字 → 序号 → 插入点 |
| 按目录浏览 | `(at-library:browse)` | 输目录 → 序号 → 插入点 |
| 按目录浏览（目录已知） | `(at-library:browse-dir "电气/元件库")` | 目录内挑选 |
| 插入标准图框 | `(at-library:frame "A2" "横" pt)` | 图库「图框库」，左下角对齐 |
| 生成图例 | `(at-library:legend pt)` | 扫当前布局用到的块 → 符号 + 名称 |
| 标准件明细表 | `(at-library:bom pt)` | 名称/规格/标准号/数量 |
| 更新图库索引 | `(at-library:update)` | 强制刷新本地索引 |
| 图库体检/统计 | `(at-library:stats)` | 符号数 / 索引时间 |
| 本地图库：列出目录 | `(at-library:local-list)` | 扫描一个目录（含子目录）的 dwg，显示相对路径 |
| 本地图库：按名称插入 | `(at-library:local-insert)` | 关键字 → 序号 → 插入点，dwg 直接作块插入 |
| 幻灯片库名称 | `(at-library:slb-list)` | 选 `.slb`，列出库内全部幻灯片名称 |
| 本地图库：多库浏览插入 | `(at-library:local-browse)` | 跨多个根目录浏览 → 多选 → 给一个基点批量插入 |
| 本地图库：选中预览 | `(at-library:local-preview)` | 检索 → 选序号 → 临时插入并缩放到包围盒 → Enter 保留 / Esc 取消 |
| 本地图库：分页浏览 | `(at-library:local-browse-paged)` | 关键字过滤 + 分页 + 范围多选 + 预览 + 批量插入 |
| 本地图库：设置根目录 | `(at-library:local-set-roots)` | 配置多个根目录（`;` 分隔），写回配置 |
| 我的图库：元数据搜索 | `(at-library:meta-search-cmd)` | 读取元数据 CSV/LSP/JSON，按关键字搜索打印 |
| 按规格适配筛选 | `(at-library:meta-filter-cmd)` | 按线径/孔径/类别筛选元数据目录 |
| 采集为图库符号 | `(at-library:collect-symbol)` | 选图元/块参照 → 输入名称与目录 → 导出 DWG 并写元数据 |
| 编辑图库元数据 | `(at-library:metadata-edit)` | 选 DWG → 输入 `字段=值;字段=值` 更新 catalog CSV |
| 图块合规审查（`ATLIB-CHECK`） | `(at-library:check)` | 扫描图纸块参照 → 标准节点候选 / 图库符号 / 未入库 + 建议 → 可逐项替换 |

## AI 调用（无交互）

| 函数 | 说明 |
|---|---|
| `(at-library:insert-by-name "银杏" '(0 0 0))` | 关键字取第一条命中的符号插入到指定点，返回块参照 ename，失败 nil |
| `(library:search "门" 5 nil)` | 检索图库，返回 alist（id/name/size/units/…） |
| `(at-library:ai-local-scan "D:/lib" 50)` | 扫描本地图库目录，返回条目表（id/name/file/rel） |
| `(at-library:ai-local-scan '("D:/libA" "D:/libB") 50)` | 多根扫描，条目额外带 `root` 字段 |
| `(at-library:ai-local-search "银杏" 5 "D:/lib")` | 本地图库检索，不打印、不交互 |
| `(at-library:ai-local-search "银杏" 10 "D:/libA;D:/libB")` | 跨库检索（也可传字符串表），按 rel 去重 |
| `(at-library:ai-local-variants "门/双开门.dwg" '("D:/libA" "D:/libB"))` | 列出同一 rel 在所有根目录下的副本条目（含 root/file），用于手动选择来源根 |
| `(at-library:ai-local-insert "银杏" '(0 0) "D:/lib" 1.0 0.0)` | 按名称或 dwg 全路径插入，返回块参照 ename |
| `(at-library:ai-local-preview "门" '(0 0) nil 1.0 0.0)` | 临时插入到 `LIB-PREVIEW` 并缩放到包围盒，返回 `(ename bbox)`，失败 nil |
| `(at-library:ai-slb-names "D:/lib/old.slb")` | 读取幻灯片库名称列表，不打开图形 |
| `(at-library:meta-load "D:/lib/meta.csv")` | 读取元数据 CSV/LSP/JSON，返回规范化行 alist 表 |
| `(at-library:meta-search meta "门" '(("w" . 3.0)))` | 元数据关键字 + 规格/适配筛选，前缀优先排序 |
| `(at-library:ai-local-search-filter "门" 10 nil opts)` | 本地检索结果叠加元数据过滤，附 `meta`/`score` |
| `(at-library:insert-with-attrs file pt row)` | 插入本地 dwg 并按元数据填写已有属性标签，返回 `(ename . 修改数)` |
| `(at-library:ai-insert-with-attrs "双开门" '(0 0) nil nil)` | 按名称/路径插入并自动填属性 |
| `(at-library:ai-search-all "门" 10 nil '(("source" . "all")))` | 三源（本地/元数据/在线）合并搜索，条目带 `source` 字段 |
| `(at-library:ai-collect-meta "双开门" "D:/lib" meta)` | 写入/更新本地图库 dwg 元数据 CSV（合并已有行），返回文件路径 |
| `(at-library:ai-export-symbol ents nil "D:/lib/门/双开门.dwg")` | 选择集/块参照/块定义/图元集合导出为 DWG，返回路径或 nil |
| `(at-library:ai-collect-symbol ents "双开门" "D:/lib" meta)` | 导出 + 写元数据：生成 `root/<类别?>/<名称>.dwg`，返回 `(("file" . 路径) ("name" . 名) ("meta-file" . 路径))` |
| `(at-library:ai-make-sld "D:/lib/门/双开门")` | 可选：用 `MSLIDE` 保存当前视图为 `.sld`，失败/不支持返回 nil |
| `(at-library:ai-audit-drawing)` | 图块合规审查（只读）：返回 total/unique/standard/unknown 与逐块 items（状态/标准节点/建议） |
| `(at-library:ai-audit-json)` | 同上，返回 JSON 字符串（MCP `library_audit` 调用） |
| `(at-library:ai-replace-block "旧块名" "园林/各式亭子/A木亭")` | 把图纸里块名「旧块名」的块参照全部替换为目标块/图库 id，返回替换数量 |
| `(at-library:ai-library-samples)` | 汇总当前图纸图库符号/标准节点/未入库块样本清单与统计（`atlisp.library-samples.v1`），复用 `ai-audit-drawing`/`ai-recommend-block`/`ai-reuse-report`/`ai-search-all` |
| `(at-library:ai-library-samples-export "d:/out/library-samples.json")` | 导出上一函数结果为 JSON 文件，返回路径或 nil |
| `(at-library:ai-reuse-feedback "d:/tmp/reuse-feedback.jsonl")` | 把当前图纸未入库/无推荐块样本按块名去重追加到本地 JSONL（仅本机，不入公共仓库） |
| `(at-library:ai-frame "A3" "横" '(0 0 0) nil)` | AI 图框入口：复用图框库模板，返回 `template_source`/`template_version`/`degraded`；opts 可指定自定义块名 `("block" . "块名")` |
| `(at-library:ai-legend '(0 0 0) nil)` | AI 图例入口：调用既有 `at-library:legend`，返回来源/版本/行数与图元；opts `("blocks" . ("块名"...))` 可指定自定义块名 |
| `(at-library:ai-bom '(0 0 0) nil)` | AI 明细表入口：调用既有 `at-library:bom`，返回来源/版本/行数据与图元 |
| `(at-library:ai-standard-node "PAV-TPZ-PED-001" '(0 0 0) 1.0 nil)` | AI 标准节点入口：复用 std-details 的 `std:find`/`std:insert`，返回节点来源/版本，缺失时显式降级 |

## 本地文件夹图库

不依赖在线索引：把一个或多个目录（含子目录）当作图库，目录结构即分类，
`.dwg` 文件名即符号名——**库就是文件夹**，不需要导入或制作 SLD。

### 多根目录

配置项 `at-library:local-roots` 存多个根目录，用 `;` 分隔（也可以用
`(at-library:local-set-roots)` 交互设置）：

```lisp
;; 直接改配置
(@:set-config 'at-library:local-roots "D:/图库/门窗;D:/图库/家具;E:/标准件")

;; 或交互设置（会写回配置文件）
(at-library:local-set-roots)
```

只配置一个目录时行为与旧版一致；`*at-library:local-root*` 仍作为兼容的
「上次使用的单目录」保留。

同一相对路径 `rel` 在多个根目录都存在时，默认去重仍保留配置里靠前的根目录；
`local-browse` 会在该条显示名后标注 `[其他根的副本: 别名...]`，选中后逐一提示
选择要使用的根目录副本（回车保留当前）。程序化查询用 `at-library:ai-local-variants`
列出全部副本，再按条目的 `file` 字段插入即可切换来源根。

### 浏览与多选插入

```lisp
;; 跨所有根目录浏览，多选后给一个基点，自动从左到右排开
(at-library:local-browse)

;; 旧的单目录命令保持可用
(at-library:local-list)
(at-library:local-insert)

;; 程序化调用
(at-library:local-scan-multi '("D:/libA" "D:/libB") 6)
(at-library:local-search-multi "门" 10 '("D:/libA" "D:/libB"))
(at-library:ai-local-search "乔木" 10 '("D:/libA" "D:/libB"))
(at-library:ai-local-insert "银杏" '(0 0) "D:/libA;D:/libB" 1.0 0.0)

;; 多选后的批量插入（不经过对话框，基点和间距自己给）
(at-library:local-insert-items
  (at-library:local-search-multi "门" 10 '("D:/libA" "D:/libB")) '(0 0) 5.0)
```

说明：

- 递归深度默认 6 层，跳过非 `.dwg` 文件。
- 多根扫描时条目多一个 `"root"` 字段（以 `/` 结尾的根目录），`rel` 仍是相对该根
  的路径；相同 `rel` 只保留第一个根目录中的文件，避免重复列出。
- 多根检索跨库去重，排序仍是「名称前缀命中优先，再按包含匹配」。
- `local-browse` 的列表显示为「根目录别名 | 相对路径」，别名取根目录最后一段
  （重名时加 `(2)`、`(3)`），最多列 50 条；需要 `FILEDIA=1` 才能弹出多选对话框
  （批量/脚本环境请直接用 `local-insert-items`）。
- 插入走 `block:insert`，dwg 直接作为块定义引入当前图，不复制文件。
- 不同子目录下的同名 dwg 会复用同名块定义（CAD 块表按名称唯一），
  需要区分时请让文件名唯一。

### 选中即预览

```lisp
;; 交互：关键字 → 序号 → 插入点 → Enter 保留 / N 或 Esc 取消
(at-library:local-preview)

;; 程序化预览（不交互）：返回 (ename bbox)，失败返回 nil
(setq r (at-library:ai-local-preview "门" '(0 0) nil 1.0 0.0))

;; 取消：删除预览图元并恢复调用前的视图
(at-library:preview-discard (car r) (at-library:preview-view-save))

;; 保留：把预览图元放回当前图层
(at-library:preview-keep (car r))
```

- 候选列表最多 20 条，显示「相对路径 [来源根目录]」；多根检索排序与
  `local-search-multi` 一致（前缀命中优先）。
- 预览图元放在临时图层 `LIB-PREVIEW`（自动创建，颜色 8），插入前图层名记在
  `*at-library:preview-orig-layer*`；Enter 保留时放回当前图层。
- 预览后自动 `ZOOM` 到图元包围盒，四周留 10% 边距。
- N / Esc 取消会删除预览图元，并用 `ZOOM` 中心点 + 高度恢复调用前的
  `VIEWCTR` / `VIEWSIZE`，不动图面其他内容。
- `ai-local-preview` 不保存视图也不删除图元，方便 Agent 自行决定保留或回滚；
  需要回滚时先调用 `preview-view-save`，再调用 `preview-discard`。

## 我的图库：元数据 / 规格适配 / 三源搜索（catalog.lsp，2026-12-19）

配置：

| 配置 | 默认 | 说明 |
|---|---|---|
| `@library:catalog-file` | `""` | 元数据文件（CSV / TSV / LSP / JSON）；空=不启用 |
| `@library:source` | `"local"` | `ai-search-all` 默认来源：`online` / `local`（本地文件夹+元数据）/ `all` / `meta` |

元数据字段（字符串键，兼容常见别名）：`编码/名称/规格/型号/供应商/适配孔径/最小外径/最大外径/最小线径/最大线径/类别/文件/描述`。

- 元数据行表为字符串键 alist（`meta-load` 会用字段别名规范化并保留未知列）。
- `meta-search` 支持 opts `(("w" . 3.0) ("hole" . 5.0) ("type" . "连接器") ("limit" . n))`；
  线径/外径按最小~最大范围判断（缺失范围字段不排除），孔径按数值相等，文字字段按包含。
- `insert-with-attrs` 只修改块参照**已有**属性标签，不新增属性定义；返回 `(ename . 修改个数)`。
- `ai-search-all` 返回合并条目列表，每条附 `source`（`local`/`meta`/`online`）；
  在线图库 `library:search` 延迟 require，网络/加载失败自动降级为本地结果并 `princ` 提示。
- 菜单「@图库」新增：`我的图库：元数据搜索`、`按规格适配筛选`。

```lisp
(@:set-config '@library:catalog-file "D:/lib/meta.csv")
(setq meta (at-library:meta-load nil))
(setq rows (at-library:meta-search meta "门" '(("w" . 3.0))))
(setq r (at-library:ai-insert-with-attrs "双开门" '(0 0) nil nil))
(setq all (at-library:ai-search-all "门" 10 nil '(("source" . "all"))))
```

## 图元采集入库（collect.lsp，2026-12-19）

把当前图纸里的块参照/图元收进本地图库，并同步写元数据目录：

```lisp
;; 采集当前选中的块/图元到 D:/lib/门/双开门.dwg，并登记元数据
(setq r (at-library:ai-collect-symbol
         (ssget) "双开门" "D:/lib"
         '(("类别" . "门") ("编码" . "M-001") ("规格" . "M1500")
           ("供应商" . "某厂") ("最小线径" . "2") ("最大线径" . "6"))))
;; => (("file" . "D:/lib/门/双开门.dwg")
;;     ("name" . "双开门")
;;     ("meta-file" . "D:/lib/catalog.csv"))

;; 只导出图元/块为 DWG（单个块参照优先导出块定义）
(at-library:ai-export-symbol (ssget) nil "D:/lib/门/双开门.dwg")

;; 只写/更新元数据（已配置 @library:catalog-file 为 CSV 时合并该文件）
(at-library:ai-collect-meta "双开门" "D:/lib" '(("名称" . "双开门") ("类别" . "门")))

;; 可选：保存当前视图为幻灯片（依赖 CAD 支持 MSLIDE）
(at-library:ai-make-sld "D:/lib/门/双开门")
```

说明：

- 元数据文件优先用 `@library:catalog-file`（仅当扩展名为 CSV/TXT 时）；否则写到
  `<root>/catalog.csv`。已有行按文件路径/文件名/名称匹配合并，空字段不覆盖旧值。
- `ai-export-symbol`：单个块参照或块定义优先用 `_.-WBLOCK`（`FILEDIA=0`）导出块定义内容；
  命令失败时退回临时块参照 + VLA `WBlock`；任意图元集合用临时选择集 + VLA `WBlock`。
  目录不存在自动创建，输出文件统一补 `.dwg` 扩展名。
- 文件名清理非法字符（`\/:*?"<>|`），`类别` 支持用 `/` 指定多级子目录。
- 采集/导出失败返回 nil 并 `princ` 原因，不弹模态框，可由 AI Agent 直接调用。

## 依赖

```lisp
(require 'library:*)   ; library:search / info / insert / update
```

* 索引首次使用时从 `https://atlisp.cn/dw/library/index/library.tsv` 下载到
  `@::*prefix*` 下的 `library/library.tsv`，7 天过期自动更新。
* 符号 dwg 按需下载到 `@::*prefix*` 下的 `library/dw/<专业>/`，默认每次插入都取最新版
  （`*library:always-update*` 设 nil 可改成只下缺失的）。

## 实测注意

* `library:insert` 的 5 个参数**都要给**（AutoLISP 不支持省略参数），对齐方式用 nil 表示 auto。
* 图库里 13.7% 的符号插入基点离几何很远（实测最远 1.1 km）。auto 只在偏移超过符号尺寸时
  按几何中心对齐——门的铰点、图框的角点这类**有意**的基点不会被改掉。
* 48.8% 的符号 `$INSUNITS=0`，无法换算真实尺寸；此时不会自动缩放。
* 全部为 AC1032（2018 格式），AutoCAD 2017 及更早打不开。

### 图块复用分析（reuse.lsp，0.2.0）

| 能力 | 入口 | 说明 |
|---|---|---|
| 重复块检测 | `(at-library:ai-duplicate-blocks ss nil)` | 按块定义结构签名找出同结构异名/重复候选 |
| 块推荐 | `(at-library:ai-recommend-block "双开门")` | 图库搜索 + 标准节点元数据建议 |
| 复用报告 | `(at-library:ai-reuse-report ss)` | total/unique/reusable/unknown/reuse_rate/items |
| 交互报告 | `ATLIB-REUSE` / `(at-library:reuse-report)` | 打印复用率与块明细 |

### 图库样本与复用反馈（LB-P1-1）

- `(at-library:ai-library-samples)`：只读汇总当前图纸的图库符号、标准节点候选、未入库块及
  推荐候选（复用 `ai-audit-drawing` / `ai-recommend-block` / `ai-reuse-report` / `ai-search-all`），
  返回 schema `atlisp.library-samples.v1` 的字符串键 alist。
- `(at-library:ai-library-samples-export path)`：写入 UTF-8 JSON，供
  `scripts/gen_library_bench.py` 脱敏生成识图/绘图基准（私有块名、本地路径不进入公开基准）。
- `(at-library:ai-reuse-feedback path)`：把未入库/无推荐（`failed`/`library_miss`）块样本
  追加沉淀到本地 JSONL，按块名去重；重复运行不会重复追加。

### 企业图库增量与健康报告（B5）
- `(at-library:ai-local-scan-diff roots depth)`：本地库新增/删除/变更文件清单（缓存指纹：
  大小 + 修改时间），更新扫描缓存；schema `atlisp.library-scan-diff.v1`。
- `(at-library:ai-library-audit-export path)`：导出图块审查 + 复用报告 JSON，
  schema `atlisp.library-audit.v1`。


### AI 图框/图例/明细表模板复用（LB-P1-2）

- `(at-library:ai-frame size orient pt opts)`：优先调用既有 `at-library:frame` 复用图框库模板；
  `opts` 可带 `("block" . "自定义块名")` 复用当前图纸已有块定义（不重复定义）或
  `("file" . "模板.dwg")`；统一返回 `template_source`/`template_version`（兼容别名
  `source`/`version`）、`degraded`/`degraded_reason`，模板缺失或图库不可用时显式降级。
- `(at-library:ai-legend pt opts)` / `(at-library:ai-bom pt opts)`：调用既有 `at-library:legend` /
  `at-library:bom`，扫描当前布局（含自定义块名）并回传模板来源/版本、行数据与新建图元；
  布局无块参照时返回 `degraded=T` 与原因。
- `(at-library:ai-standard-node id pt scale opts)`：复用 `std-details` 标准节点库，
  返回节点元数据版本/来源；节点不存在时 `reason="template-missing"`（不联网）。
- `at-pm` 的 `(@pm:ai-insert-frame-ex ...)` 与 `at-arch:ai-arch-plan` 的
  `spec` 可选 `frame`/`legend`/`bom`/`nodes` 字段接入上述入口；图库缺失时
  `at-pm` 显式降级到纯 LISP 图框，`at-arch` 在结果 `degraded_reasons` 中列出原因。
