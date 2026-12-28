# @lisp选择工具

@lisp选择工具，如选择填充区中的某类图块等。记录选择集，选择集过滤等。

## 功能特性

### 选择菜单
| 命令 | 说明 |
|------|------|
| 选择设置 | 打开选择设置对话框 |
| 填充选块 | 选择一个填充，返回填充内的块 |
| 线域选块 | 选择一个单环闭合多段线，选中曲线内的块 |
| 线域选择 | 选择一个单环闭合多段线，选中曲线内的图元 |
| 填充选择 | 选择一个或多填充图形，再选择在填充图形内需要选中的图形 |
| 范围选图层 | 窗选或交叉选范围，一次选中范围内指定图层的图元 |
| 绘线指引 | 绘制指向选择集的线 |
| 链式选择 | 从一条线出发，沿首尾相接递归选出整条链 |
| 快速选择 | 按过滤表达式（图层=墙,块=门*,颜色=1,3,线型=Continuous,半径=>=10；支持 OR 与取反）快速选择 |
| 按多色选择 | 输入多个颜色号，选择后可拷贝/移动/删除/仅选择 |
| 获得选择集 | 按过滤表达式获得选择集，另支持 类型=LINE |
| 触碰选择 | 选中实体，自动选中与其相交或端点相接的所有实体（递归），可选沿线触碰 F / 触碰及范围内 CP / 范围内 WP |
| 曲线对齐 | 曲线对齐 |
| ss1 | 记录当前已选择的图形为ss1。如果没有选择且高亮的图形，则高亮ss1 |
| ss2 | 记录当前已选择的图形为ss2 |
| ss3 | 记录当前已选择的图形为ss3 |
| ss4 | 记录当前已选择的图形为ss4 |
| ss5 | 记录当前已选择的图形为ss5 |
| 分堆加框 | 将所选图形进行分堆，并为每个堆群加包围矩形框 |

### 选择1菜单
| 命令 | 说明 |
|------|------|
| 选择同类型 | 选择同类型的图形 |
| 选择同层 | 选择同层的图形 |
| 选择同色 | 选择同色的图形 |
| 选择同线型 | 选择同线型的图形 |
| 选择闭合线 | 选择闭合的多段线 |
| 选择未闭合线 | 选择未闭合的多段线 |
| 选择短线 | 选择短线，即小于给定长度的线 |
| 选择定长线 | 选择定长线，即给定的固定长度的线 |
| 选择相似线 | 选择相似曲线 |

## 函数列表
| 函数 | 说明 |
|------|------|
| `@select:setup` | 打开选择设置对话框 |
| `c:ss1` | 记录当前已选择的图形为ss1 |
| `c:ss2` | 记录当前已选择的图形为ss2 |
| `c:ss3` | 记录当前已选择的图形为ss3 |
| `c:ss4` | 记录当前已选择的图形为ss4 |
| `c:ss5` | 记录当前已选择的图形为ss5 |
| `boundarypath2pts` | 边界路径转栏选点集 |
| `interself-p` | 判断点集是否自交 |
| `at-select:select-blk-by-hatch` | 选择一个填充，返回填充内的块 |
| `at-select:select-blk-by-lwpl` | 选择一个单环闭合多段线，选中曲线内的块 |
| `at-select:select-by-lwpl` | 选择一个单环闭合多段线，选中曲线内的图元 |
| `at-select:select-by-hatch` | 选择一个或多填充图形，再选择在填充图形内需要选中的图形 |
| `at-select:ai-select-region` | AI 入口：按矩形范围（窗选/交叉）+ 图层列表选择图元 |
| `c:sel-region-layer` | 交互：输入图层清单后窗选/交叉选范围并高亮结果 |
| `@select:line-to-ss` | 绘制指向选择集的线 |
| `at-select:select-closed-lwpl` | 选择闭合的多段线 |
| `at-select:select-unclosed-lwpl` | 选择未闭合的多段线 |
| `at-select:select-sametype` | 选择同类型的图形 |
| `at-select:select-shortlines` | 选择短线，即小于给定长度的线 |
| `at-select:select-samelayer` | 选择同层的图形 |
| `at-select:select-samecolor` | 选择同色的图形 |
| `at-select:select-samelinetype` | 选择同线型的图形 |
| `at-select:select-similar` | 选择相似曲线 |
| `at-select:select-samelens-lines` | 选择定长线，即给定的固定长度的线 |
| `at-select:cluster-box` | 将所选图形进行分堆，并为每个堆群加包围矩形框 |
| `c:quick-sel` | 快速选择：按过滤表达式（图层/块/颜色/类型/线型/线宽/半径/直径/样式，AND/OR/取反，通配符）选择匹配图元 |
| `c:getsel` | 获得选择集：同快速选择，另支持 类型=LINE,ARC 等 |
| `c:quick-colors` | 按多色选择：颜色号如 `1,3,5` → 选范围 → 拷贝/移动/删除/仅选择 |
| `c:touch-sel` | 触碰选择：选中实体后可选 递归触碰(T) / 沿线触碰(F) / 沿线触碰及范围内(CP) / 范围内(WP) |
| `at-select:ai-quick` | AI 入口：按过滤表达式快速选择，返回 ename 列表 |
| `at-select:ai-getsel` | AI 入口：按表达式获得选择集（支持 类型=），返回 ename 列表 |
| `at-select:ai-quick-colors` | AI 入口：按一个或多个颜色号选择（随层色按图层色解析） |
| `at-select:ai-chain` | AI 入口：从给定曲线出发沿首尾相接的链选出整条链 |
| `at-select:ai-touch` | AI 入口：选中与给定实体相交或端点相接的所有实体（递归） |
| `at-select:ai-fastsel` | AI 入口：fastsel 边界选择：沿线触碰 F / 沿线触碰及范围内 CP / 范围内 WP（XY 投影判定） |

## AI 调用

> 无交互入口，全部参数走形参；成功返回 ename 列表，失败返回 nil（提示用 princ 输出）。

| 函数 | 参数 | 返回值 | 示例 |
|------|------|--------|------|
| `at-select:ai-quick` | filter：过滤表达式（键：图层/块/颜色/类型/线型/线宽(宽度)/半径/直径/样式；多条件 AND，值内 `\|` OR，顶层 `;` OR，`!=`/`<>` 取反，通配符；颜色支持多值 `1,3,5` 与 bylayer/随层），nil=全图 | ename 列表，失败 nil | `(at-select:ai-quick "图层=墙,线型=Continuous,半径=>=10")` |
| `at-select:ai-getsel` | filter：同 quick 语法，另支持 类型=LINE,ARC（值可含多个逗号分隔类型） | ename 列表，失败 nil | `(at-select:ai-getsel "类型=LINE,图层=墙")` |
| `at-select:ai-chain` | start-ent：起始曲线实体；tol：端点容差（nil 用 1e-6） | 链上 ename 列表（含起始实体），失败 nil | `(at-select:ai-chain (car (entsel)) 0.001)` |
| `at-select:ai-touch` | ent：曲线实体；tol：容差（nil 用 0.001） | ename 列表（含 ent），失败 nil | `(at-select:ai-touch (car (entsel)) 0.001)` |
| `at-select:ai-fastsel` | curve：边界曲线 ename 或点列表；mode：`"F"` 沿线触碰 / `"CP"` 触碰及范围内 / `"WP"` 范围内（默认 F）；tol：投影触碰容差（nil 用 0.001）；filter：额外 ssget 过滤表或 nil | ename 列表（不含边界），失败 nil | `(at-select:ai-fastsel (car (entsel)) "CP" 0.001 nil)` |
| `at-select:ai-quick-colors` | colors：整数表或 `"1,3,5"`；sel：nil=全图，选择集或 ename 列表 | ename 列表，失败 nil | `(at-select:ai-quick-colors "1,3,5" nil)` |
| `at-select:ai-select-region` | p1/p2：两角点；layers：图层名列表（nil=全部）；mode：`"W"` 窗选 / `"C"` 交叉（默认 C） | ename 列表，失败 nil | `(at-select:ai-select-region '(0 0) '(100 100) '("A" "B") "W")` |

## 配置
| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@select:blksname` | `""` | 选择时要匹配的块名 |
| `@select:onboundary` | `1` | 1 选择在边界上图元; 0 不选边界上的图元 |
| `curve:similarity` | `0.95` | 曲线相似度，0到1之间的值 |
| `@select:cluster-gap` | `1000` | 分堆时不同堆的图形之间的最小间距 |
| `@select:clusterbox-layer` | `"cluster"` | 分堆结果包围盒所在的图层 |

## 依赖
- `base` 包

## 安装
在 CAD 命令行执行：
```
@I at-select
```
或
```
(@:package-install "at-select")
```

## 源文件
| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单文件 |
| `at-select.lsp` | 核心选择功能：填充选块、线域选块、线域选择、填充选择、选择集记录(ss1-ss5)、绘线指引 |
| `select.lsp` | 属性选择功能：同类型、同层、同色、同线型、闭合线、未闭合线、短线、定长线、相似线 |
| `cluster-box.lsp` | 分堆加框功能：将所选图形进行分堆并加包围矩形框 |
| `chain-sel.lsp` | 链式选择 |
| `object-align.lsp` | 曲线对齐 |
| `quick-sel.lsp` | 快速选择/获得选择集/多色选择/触碰选择：过滤引擎（图层/块/颜色/类型/线型/线宽/半径/直径/样式，OR/取反）、链式选择、触碰选择 |
| `region-sel.lsp` | 范围选图层：窗选/交叉 + 图层清单，图层名通配符自动转义 |
| `select-dyn.lsp` | 动态块特性/块属性值/标注替代文字选择（`ai-by-dynprop`/`ai-by-attribute`/`ai-by-dimtext`） |
| `menus.lsp` | 菜单注册：选择菜单和选择1菜单 |

## 作者
- **VitalGG** - vitalgg@gmail.com

## 版本
- 0.1.19

## 网站
- http://atlisp.cn

## 选择计数（count.lsp，2026-11-28）

| 函数/命令 | 说明 |
|---|---|
| `at-select:ai-selection-count` | 返回选择集/图元表/当前隐含选择的数量 |
| `C:SELCOUNT` | 统计当前选择或新选对象，写入状态栏 `MODEMACRO` |
| `C:SELCOUNT-ON` / `C:SELCOUNT-OFF` | 开关命令结束时的准实时计数（命令反应器） |

```lisp
(at-select:ai-selection-count (ssget))  ;; => 整数
```

## 按内容/尺寸选择（select-filter.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 按内容选 | `at-select:ai-by-content sel cls` | `digit`/`alpha`/`alnum`/`chinese`/`mixed` 或 `re:正则` |
| 按字高选 | `at-select:ai-by-text-height sel lo hi` | 按 TEXT/MTEXT 字高范围 |
| 按字宽选 | `at-select:ai-by-text-width sel lo hi` | 按文字显示宽度范围 |
| 按面积选 | `at-select:ai-by-area sel lo hi` | 按闭合曲线面积范围 |
| 按长度选 | `at-select:ai-by-length sel lo hi` | 按曲线长度范围 |

```lisp
(at-select:ai-by-content nil "digit")          ;; 全图纯数字文字
(at-select:ai-by-content nil "re:^A[0-9]+$")   ;; 正则
(at-select:ai-by-text-height nil 3.0 5.0)
(at-select:ai-by-length nil 50.0 100.0)
```

## 按填充/标注/文样选择（select-extra.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 填充内选择 | `at-select:ai-by-hatch hatches [mode] [filter]` | 选填充边界内图元；孔洞内排除 |
| 按标注选 | `at-select:ai-by-dim sel [type] [style] [lo] [hi]` | 按标注类型/样式/测量值范围 |
| 按文样选 | `at-select:ai-by-style sel style [types]` | 按文字样式名选 TEXT/MTEXT/ATTRIB |
| 按填充图案选 | `at-select:ai-by-hatch-pattern [pattern] [lo] [hi]` | 按图案名/比例选填充 |

```lisp
(at-select:ai-by-hatch (ssget '((0 . "HATCH"))) "cp" '((0 . "INSERT")))
(at-select:ai-by-dim nil "aligned" nil 100.0 nil)
(at-select:ai-by-style nil "Standard" "TEXT,MTEXT")
(at-select:ai-by-hatch-pattern "ANSI31" nil nil)
```

标注类型：`linear`/`aligned`/`angular`/`diameter`/`radius`/`angular3pt`/`ordinate`；
填充模式：`cp`（交叉，边界上图元也算）/`wp`（窗口，只要完全在内）。

## 按直径/动态块/匿名块选择（select-extra2.lsp，2026-12-08，未 CAD 实测）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 直径选圆 | `at-select:ai-by-diameter sel [lo] [hi]` | 按 CIRCLE 半径×2 的直径范围选 |
| 动态块选择 | `at-select:ai-dynamic-blocks sel` | 选 `vla-get-IsDynamicBlock` 为真的 INSERT |
| 匿名块选择 | `at-select:ai-anonymous-blocks sel` | 块名以 `*U`/`*D`/`*E` 开头的 INSERT |

```lisp
(at-select:ai-by-diameter nil 10.0 50.0)
(at-select:ai-dynamic-blocks nil)
(at-select:ai-anonymous-blocks (pickset:to-list (ssget)))
```

> `sel` 传 nil 表示全图。以上入口**未 CAD 实测**（仅静态 lint）。

## AI 调用：边界选择（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `at-select:ai-in-boundary` | `curve mode layer` | 选择完全落在闭合曲线内的图元；几何判断，不受视图影响 |

```lisp
(at-select:ai-in-boundary (car (entsel)) "wp" nil)
```

## 动态块特性/块属性/标注文字选择（select-dyn.lsp，2026-12-25）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 动态块特性选 | `at-select:ai-by-dynprop sel prop value` | 按动态特性名/值选动态块 INSERT；`可见性`/`Visibility`/内部名互通，值支持 `*?` 通配 |
| 按块属性选 | `at-select:ai-by-attribute sel tag value` | 按 ATTRIB 标记/值选**父 INSERT**（不是 ATTRIB），`value=nil` 表示存在该标记即命中 |
| 按标注文字选 | `at-select:ai-by-dimtext sel text mode` | 按 DIMENSION 组码 1 替代文字选；`text=nil` 匹配任意非空替代文字，`mode` 为 `exact`/`wild` |

```lisp
(at-select:ai-by-dynprop nil "Visibility" "On")
(at-select:ai-by-attribute nil "NO" "A-*")
(at-select:ai-by-dimtext nil "T=*" "wild")
```

- `sel` 传 nil 表示全图；返回匹配图元 ename 列表（属性返回父 INSERT），失败返回 nil。
- 动态块属性读取失败/非动态块跳过不报错；标注替代文字比较前用 `text:remove-fmt` 剥离格式控制符。
- 菜单「@lisp选择5」新增 3 项；包版本 0.1.17。
