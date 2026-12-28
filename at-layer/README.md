# at-layer — @lisp 图层工具

@lisp 图层管理工具，提供图层关闭/冻结/锁定其它、解锁/解冻全部、选图进层，
以及图层状态管理、隐藏实体、独立显示、锁定实体、双$层清理、层名大小写、
按颜色分层、按图层调整绘图顺序、图层提取器等扩展功能。
命令面板里按用途分 5 组（图层开关 / 图层实体 / 图层状态 / 图层编辑 / 图层整理）。

## 基本信息

| 字段 | 值 |
|---|---|
| 包名 | `at-layer` |
| 全名 | @lisp图层 |
| 版本 | 1.2.21 |
| 作者 | VitalGG |
| 邮箱 | vitalgg@gmail.com |
| 分类 | 通用 |
| 许可 | 免费 / 非开源 |
| 网站 | http://atlisp.cn |

## 依赖

- **base**（必需）

## 源文件

| 文件 | 说明 |
|---|---|
| `at-layer.lsp` | 主源码，菜单注册与原有函数实现 |
| `layers-ext.lsp` | 图层扩展函数（iMini 图层增强命令复现） |
| `layer-create.lsp` | 由 TXT / 文字内容批量建层 + AI 入口 |
| `layer-extra2.lsp` | 关块内层 / 前缀关闭 / 自动换层 |
| `layer-vplayer.lsp` | 视口级图层状态（VPLAYER 视口冻结/解冻、保存/恢复/刷状态） |

## 安装

在 CAD 命令行执行：

```
@I at-layer
```

或：

```lisp
(@:package-install "at-layer")
```

## 菜单

按用途分成 **5 组**（命令面板里每组一列，每组 ≤8 项；早期是「图层」一列 27 项，
会让整个面板变成 27 行高）：

| 组 | 项数 | 说明 |
|---|---|---|
| 图层开关 | 7 | 关闭/冻结/锁定其它、全部解锁解冻、全开、恢复 |
| 图层实体 | 8 | 隐藏/独立显示、实体级锁定、按颜色分层 |
| 图层状态 | 4 | 保存/恢复/列表、图层提取器 |
| 图层编辑 | 5 | 选图进层、特性随层、合并/删除/漫游 |
| 图层整理 | 5 | 清理双$层、层名大小写、调整顺序、TXT/文字建层 |

### 图层开关

| 菜单文字 | 命令/函数 | 说明 |
|---|---|---|
| 关闭其它 | `(@layer:off-other)` | 关闭未被选中的图层 |
| 冻结其它 | `(@layer:frozen-other)` | 冻结未被选中的图层 |
| 锁定其它 | `(@layer:lock-other)` | 锁定未被选中的图层 |
| 解锁全部 | `(@layer:unlock-all)` | 解锁所有图层 |
| 解冻全部 | `(@layer:thaw-all)` | 解冻所有图层 |
| 图层全开 | `layon` | 打开所有图层（AutoCAD 内置命令） |
| 图层恢复 | `layerp` | 恢复上一次图层状态（AutoCAD 内置命令） |

### 图层实体（对象级）

| 菜单文字 | 命令/函数 | 说明 |
|---|---|---|
| 隐藏实体 | `(@layer:hide-ents)` | 关闭选中实体所在图层 |
| 显示已隐藏 | `(@layer:show-hidden)` | 恢复被隐藏的图层 |
| 独立显示 | `(@layer:isolate)` | 仅显示选中实体所在图层 |
| 取消独立显示 | `(@layer:un-isolate)` | 恢复独立显示 |
| 锁定实体 | `(@layer:lock-ents)` | 给选中实体打 LAYERLOCK 标记 |
| 解锁实体 | `(@layer:unlock-ents)` | 移除选中实体的 LAYERLOCK 标记 |
| 解锁全部实体 | `(@layer:unlock-ents-all)` | 移除全部 LAYERLOCK 标记 |
| 按颜色分层 | `(@layer:by-color)` | 选中实体按颜色拆层 |

### 图层状态

| 菜单文字 | 命令/函数 | 说明 |
|---|---|---|
| 保存图层状态 | `(@layer:save-state)` | 保存当前所有图层状态 |
| 恢复图层状态 | `(@layer:restore-state)` | 按名称恢复图层状态 |
| 状态列表 | `(@layer:state-list)` | 列出已保存的图层状态 |
| 图层提取器 | `(@layer:extract)` | 导出图层信息为 CSV |

### 图层编辑

| 菜单文字 | 命令/函数 | 说明 |
|---|---|---|
| 选图进层 | `(@layer:ent-to-clayer)` | 将选中对象移至当前图层 |
| 特性随层 | `laycur` | 将对象特性设为 ByLayer（AutoCAD 内置命令） |
| 合并图层 | `laymrg` | 合并图层（AutoCAD 内置命令） |
| 删除图层 | `laydel` | 删除图层（AutoCAD 内置命令） |
| 图层漫游 | `laywalk` | 图层漫游（AutoCAD 内置命令） |

### 图层整理

| 菜单文字 | 命令/函数 | 说明 |
|---|---|---|
| 清理双$图层 | `(@layer:kill-dollar)` | 删除名称含 $$ 的图层及其实体 |
| 层名大小写 | `(@layer:strcase)` | 层名统一大写/小写 |
| 图层调整顺序 | `(@layer:ldorder)` | 按图层调整绘图顺序 |
| 由TXT建层 | `(@layer:layers-from-file)` | 选 TXT，逐行读图层名并建层 |
| 文字建层 | `(@layer:layer-from-text)` | 选文字，以其内容为图层名建层 |


## AI 调用

| 函数 | 说明 |
|---|---|
| `(@layer:ai-layers-from-file file prefix)` | 从 TXT 建层，返回图层名列表 |
| `(@layer:ai-layer-from-text ents prefix)` | 按文字内容建层，返回图层名列表 |

## 函数（原有）

### `@layer:off-other`

关闭其它图层。选择对象后，保留对象所在图层，关闭其余所有图层。若当前图层不在选择集中，则自动切换为选择集中第一个对象所在的图层。

### `@layer:frozen-other`

冻结其它图层。选择对象后，保留对象所在图层，冻结其余所有图层。若当前图层不在选择集中，则自动切换为选择集中第一个对象所在的图层。

### `@layer:lock-other`

锁定其它图层。选择对象后，保留对象所在图层，锁定其余所有图层。若当前图层不在选择集中，则自动切换为选择集中第一个对象所在的图层。

### `@layer:unlock-all`

解锁全部图层。遍历所有图层并执行解锁。

### `@layer:thaw-all`

解冻全部图层。遍历所有图层并执行解冻。

### `@layer:ent-to-clayer`

将选中对象移至当前图层，并清除对象的线型（group code 6）、线型比例（48）和颜色（62）覆盖，使其随层。支持两种选择方式：先选择对象再执行命令，或执行命令后逐个选择对象。

### `c:ent2clayer`

`@layer:ent-to-clayer` 的命令行别名，可在 CAD 命令行直接输入 `ent2clayer` 调用。

## 函数（扩展，layers-ext.lsp）

### 1. 图层状态管理

状态保存到全局变量 `*layer-states*`，结构为 `((状态名 ((层名 . (开 冻结 锁定)) ...)) ...)`。

- `@layer:save-state (name)` — 保存当前所有图层的开/冻结/锁定状态，按名称区分多份。
- `@layer:restore-state (name)` — 按名称恢复图层状态（先解锁→设冻结→设开关→再锁定，避免锁定层无法解冻）。
- `@layer:state-list ()` — 列出已保存的状态名称。
- `@layer:current-states ()` — 读取当前所有图层的状态表（辅助函数）。
- `@layer:toggle-state (name-a name-b)` — 一键在两份状态间切换（缺省 `A`/`B`）。
  两个状态都未保存时先把当前状态存为第一个；只缺一个时把当前状态存入该槽再切到另一份；
  两份都存在时按当前状态（或上次切换记录）自动切到另一份。
- `@layer:ai-toggle-state (name-a name-b)` — 无交互入口，返回切换后的状态名，失败返回 nil。

### 2. 隐藏实体

被关图层记录到 `*layer-hidden*`，重复调用不重复记录；当前层被关时自动切到 0 层。

- `@layer:hide-ents (ss)` — 关闭选中实体所在图层并记录。
- `@layer:show-hidden ()` — 恢复 `*layer-hidden*` 中的图层并清空列表。

### 3. 独立显示

被关图层记录到 `*layer-iso*`。

- `@layer:isolate (ss)` — 关闭除选中实体所在图层外的所有图层并记录。
- `@layer:un-isolate ()` — 恢复被独立显示关闭的图层并清空列表。

### 4. 锁定实体（xdata 标记）

核心机制：给实体打 `LAYERLOCK` 应用名的 xdata（1000 码），并记录实体快照；
`vlr-command-reactor` 在命令开始/结束/取消/失败时检查锁定实体，被修改的用 entmod 恢复快照，
被删除的撤销删除（必要时 entmake 重建）。锁定实体时自动启用反应器，锁定清空时自动停止；
MCP/agent 环境如需改用自定义拦截，可用 `@layer:ai-lock-reactor` 关闭反应器，仅保留标记与查询。

- `@layer:lock-ents (ss)` — 给选中实体打 LAYERLOCK 标记并启动保护。
- `@layer:unlock-ents (ss)` — 移除选中实体的 LAYERLOCK 标记。
- `@layer:unlock-ents-all ()` — 移除图中全部 LAYERLOCK 标记。
- `@layer:is-locked? (ent)` — 判断实体是否带 LAYERLOCK 标记。
- `@layer:locked-list ()` — 获取图中全部带标记的实体列表。
- `@layer:ai-lock-reactor (on)` — 启用/关闭锁定实体保护反应器（t 启用，nil 关闭）。
- `@layer:lock-reactor-enabled-p ()` — 查询保护反应器是否启用。
- `@layer:ensure-app (name)` — 注册 xdata 应用名（辅助函数）。

### 5. 清理双$图层

- `@layer:kill-dollar (keep)` — 删除名称含 `$$` 的图层及其上的实体；
  `keep=1` 时实体保留并移入 0 层。

### 6. 层名大小写

- `@layer:strcase (mode layers)` — 层名统一大写/小写：新建目标层（复制原层颜色/线型/标志位）→
  移动实体 → 删除旧层；若目标层已存在（忽略大小写）则直接并入。
  `mode` 为 `"uc"`/`"lc"`，`layers` 为 nil 时处理全部图层。

### 7. 按颜色分层

- `@layer:by-color (ss prefix)` — 选中实体按颜色（62/63 码）拆到 `前缀+颜色号` 图层
  （默认 `颜色N`），新层颜色设为对应颜色，实体改随层；BYLAYER(256)/BYBLOCK(0/255) 跳过。

### 8. 按图层调整绘图顺序

- `@layer:ldorder (layers order)` — 按图层把实体移到绘图顺序最前/最后
  （逐实体 `vla-MoveToFront`/`vla-MoveToBack`）；`layers` 为 nil 时处理全部图层，
  `order` 为 `"front"`/`"back"`。

### 9. 图层提取器

- `@layer:extract (out-file)` — 导出全部图层信息（层名/颜色/线型/线宽/开/冻结/锁定/实体数）
  为 CSV 文件；`out-file` 为 nil 时默认 `<图名>_layers.csv`。

## AI 调用

无交互入口，参数全走形参；成功返回实体/列表/数量，失败返回 nil，提示仅 `princ`。
实体参数（`ents`）接受 ename、ename 列表或选择集。

| 函数 | 参数 | 返回值 | 示例 |
|---|---|---|---|
| `@layer:ai-save-state` | name（nil=default） | t/nil | `(@layer:ai-save-state "work")` |
| `@layer:ai-restore-state` | name（nil=default） | t/nil | `(@layer:ai-restore-state "work")` |
| `@layer:ai-state-list` | 无 | 状态名列表 | `(@layer:ai-state-list)` |
| `@layer:ai-toggle-state` | name-a（nil=A）, name-b（nil=B） | 切换后的状态名/nil | `(@layer:ai-toggle-state "A" "B")` |
| `@layer:ai-hide` | ents | 关闭的图层列表 | `(@layer:ai-hide (pickset:to-list (ssget)))` |
| `@layer:ai-show-hidden` | 无 | 恢复的图层列表 | `(@layer:ai-show-hidden)` |
| `@layer:ai-isolate` | ents | 关闭的图层列表 | `(@layer:ai-isolate (pickset:to-list (ssget)))` |
| `@layer:ai-un-isolate` | 无 | 恢复的图层列表 | `(@layer:ai-un-isolate)` |
| `@layer:ai-lock` | ents | 被标记实体列表 | `(@layer:ai-lock (list (car (entsel))))` |
| `@layer:ai-unlock` | ents | 被移除标记实体列表 | `(@layer:ai-unlock (list (car (entsel))))` |
| `@layer:ai-unlock-all` | 无 | 被移除标记数量 | `(@layer:ai-unlock-all)` |
| `@layer:is-locked?` | ent | t/nil | `(@layer:is-locked? (car (entsel)))` |
| `@layer:locked-list` | 无 | 带标记实体列表 | `(@layer:locked-list)` |
| `@layer:ai-lock-reactor` | on（t/nil） | 启用 t / 关闭 nil | `(@layer:ai-lock-reactor t)` |
| `@layer:ai-kill-dollar` | keep（1=保留实体） | 删除的图层数 | `(@layer:ai-kill-dollar 1)` |
| `@layer:ai-strcase` | mode("uc"/"lc"), layers(nil=全部) | (旧层 . 新层) 列表 | `(@layer:ai-strcase "uc" nil)` |
| `@layer:ai-by-color` | ents, prefix（nil=颜色） | 生成的图层列表 | `(@layer:ai-by-color (list (car (entsel))) "颜色")` |
| `@layer:ai-ldorder` | layers(nil=全部), order("front"/"back") | 处理的图层列表 | `(@layer:ai-ldorder nil "front")` |
| `@layer:ai-extract` | out-file（nil=默认） | 输出文件路径 | `(@layer:ai-extract "C:/layers.csv")` |

## 配置

无需额外配置。加载后自动注册「图层」菜单。

## 图层合并（merge.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `@layer:ai-merge` | `layers target` | 把源图层图元并入目标层，删除已空的源层，返回移动个数 |
| `@layer:ai-erase-by-layer` | `layers` | 删除指定图层上的图元（不删层） |

`layers` 可为图层名列表或 `"A,B"` 字符串；合并时跳过 `0`、`Defpoints` 与当前层。
命令：`SLSSTC` 合并图层、`DELLAYER` 按层删除。

```lisp
(@layer:ai-merge '("WALL-A" "WALL-B") "WALL")
(@layer:ai-erase-by-layer '("TEMP"))
```

## 图层连击（layer-tools.lsp，2026-11-17）

复现 iMini 的 layeroff/on/frz/thaw/lck/ulk/iso/lckiso/cur 系列：命令不退出，
点一个实体处理它所在的层，ESC 结束。

| 命令 | 作用 | 可选键 |
|---|---|---|
| `SLLAYOFF` | 连击关闭实体所在层 | A 全部关 / Z 全部开 / S 切换 / Q 嵌套选 / U 撤销 |
| `SLLAYON` | 连击打开实体所在层 | 同上 |
| `SLLAYFRZ` | 连击冻结实体所在层 | A 全冻 / Z 全解冻 / S / Q / U |
| `SLLAYTHW` | 连击解冻实体所在层 | 同上 |
| `SLLAYLCK` | 连击锁定实体所在层 | A 全锁 / Z 全解锁 / S / Q / U |
| `SLLAYULK` | 连击解锁实体所在层 | 同上 |
| `SLLAYISO` | 只显示所选层（并设为当前层） | — |
| `SLLAYLCKISO` | 锁定其它所有层 | — |
| `SLLAYCUR` | 拾取实体→设为当前层 | — |
| `SLLAYOFFALL` / `SLLAYONALL` / `SLLAYFREEALL` | 全部关 / 全部开 / 全部解冻解锁 | — |

AI 入口（无交互）：`@layer:ai-freeze` `@layer:ai-thaw` `@layer:ai-layer-current`
`@layer:ai-lock-others` `@layer:ai-off-all` `@layer:ai-on-all` `@layer:ai-free-all`。

```lisp
(@layer:ai-freeze (pickset:to-list (ssget)))   ;; 冻结所选层
(@layer:ai-layer-current (car (entsel)))       ;; 设为当前层
(@layer:ai-lock-others (car (entsel)))         ;; 只解锁当前对象层
```

## 图层特性表（props-table.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `@layer:ai-props-table` | `pt pattern layer height` | 在 pt 处绘制图层特性表，返回图元表 |
| `@layer:props-table` / `C:LAYTIB` | — | 交互输入过滤/插入点/字高 |

列：图层 / 颜色 / 线型 / 线宽 / 状态（开关冻锁）/ 实体数。复用 `tblnext` 数据，不依赖外部表格。

## 图层扩展（layer-extra.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 打印开关 | `@layer:ai-plot-toggle layers state` | 设置图层是否可打印 |
| 关闭非打印 | `@layer:ai-off-nonplot` | 关闭全部不可打印图层 |
| 反向状态 | `@layer:ai-invert what` | 反向 `on`/`freeze`/`lock` 状态 |
| 只显当前 | `@layer:ai-isolate-current` | 只显示当前层，可 `@layer:ai-un-isolate` 恢复 |
| 复制层名 | `@layer:ai-copy-name layers` | 图层名写入剪贴板（换行分隔） |
| 图层改名 | `@layer:ai-rename old new` | 单层改名 |
| 层名前后缀 | `@layer:ai-prefix-suffix prefix suffix layers` | 批量加前后缀，目标已存在则跳过 |
| 批量改特性 | `@layer:ai-set-props layers props` | 字符串键 alist：color/linetype/lineweight/plot/on/freeze/lock |
| 导入图层 | `@layer:ai-import-csv file` | 读取 `@layer:extract` 同格式 CSV 建层/更新 |

```lisp
(@layer:ai-plot-toggle nil t)                      ;; 全部可打印
(@layer:ai-invert "lock")                          ;; 锁定状态取反
(@layer:ai-set-props '("墙") '(("color" . 1) ("lineweight" . 35)))
(@layer:ai-import-csv "C:/layers.csv")
```

## 图层扩展2（layer-extra2.lsp，2026-12-08，未 CAD 实测）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 关块内层 | `@layer:ai-off-in-block blks` | 统计数据定义实体、嵌套块和属性（组码 8）用到的图层并关闭，当前层跳过 |
| 前缀关闭 | `@layer:ai-off-prefix prefix` | 关闭所有以 prefix 开头的图层（不区分大小写，当前层跳过） |
| 自动换层 | `@layer:ai-match-layer ents` | 把当前层设为第一个选中实体的图层 |

```lisp
(@layer:ai-off-in-block (pickset:to-list (ssget '((0 . "INSERT")))))
(@layer:ai-off-prefix "标注")
(@layer:ai-match-layer (pickset:to-list (ssget)))
```

> 说明：`blks`/`ents` 传 nil 时取当前隐含选择集（`ssget "_I"`），
> agent 调用请显式传 ename/选择集。以上入口**未 CAD 实测**（仅静态 lint）。

## 视口图层状态（layer-vplayer.lsp，2026-12-28）

按视口冻结/解冻图层（VPLAYER，只影响所选视口，不改变图层表整体冻结状态），
并可把视口图层状态保存到视口 xdata，之后查询、恢复或复制到其它视口。
菜单新增「视口图层」组 4 项。

| 命令 / 函数 | 参数 | 说明 |
|---|---|---|
| `@layer:ai-vp-freeze` | `vport layers` | 在指定视口内冻结图层，返回成功视口表 |
| `@layer:ai-vp-thaw` | `vport layers` | 在指定视口内解冻图层 |
| `@layer:ai-vplayer` | `vport layers-state` | 应用并保存视口图层状态，状态取 on/off/freeze/thaw |
| `@layer:ai-vplayer-query` | `vport` | 查询视口已保存的图层状态对列表 |
| `@layer:ai-vplayer-apply` | `vport` | 恢复视口已保存的图层状态 |
| `@layer:ai-vplayer-match` | `src dst-vports` | 把源视口状态复制并应用到目标视口 |
| `@layer:vplayer-freeze/thaw` | — | 交互：选视口、输入逗号分隔图层名 |
| `@layer:vplayer` | — | 交互：选视口、输入 `A=freeze|B=thaw` |
| `@layer:vplayer-match` | — | 交互：点源视口，再框选目标视口 |

```lisp
(@layer:ai-vp-freeze vport '("WALL"))
(@layer:ai-vplayer vport '(("WALL" . "freeze") ("TEXT" . "thaw")))
(@layer:ai-vplayer-query vport)
(@layer:ai-vplayer-apply vport)
(@layer:ai-vplayer-match src-vport dst-vports)
```
