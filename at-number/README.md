# at-number - 编号工具

给图形编号，支持矩形、圆、图块等相同图形的自动编号。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 编号工具 → 编号设置 | `(at-number:setup)` | 打开编号配置对话框 |
| 编号工具 → 图形编号 | `(at-number:number-entity)` | 对选中的图形进行自动编号 |
| 编号工具 → 全能编号 | `(at-number:xuhao)` | 选中点/文字/块按顺序批量编号（可横向/纵向/蛇形） |
| 编号工具 → 删除编号 | `(at-number:delete-number)` | 删除编号文字 |

## 配置项

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@number:layer` | number | 编号文字所在图层 |
| `@number:order` | yx | 编号的位置排序方式（yx 表示先 Y 后 X） |
| `@number:fontsize` | 2.5 | 编号字体大小（实际值 = 该值 x @lisp 绘图比例） |
| `@number:prefix` | （空） | 全能编号前缀，如 `M` |
| `@number:suffix` | （空） | 全能编号后缀，如 `#` |
| `@number:offset` | 300 | 全能编号文字距对象的偏移量（绘图单位，实际值 = 该值 x 绘图比例） |

## 函数

| 函数 | 说明 |
|------|------|
| `at-number:setup` | 弹出配置对话框修改编号设置 |
| `at-number:number-entity` | 选择图形后按排序规则自动编号，文字放在图形质心位置 |
| `at-number:delete-number` | 删除编号图层上所有数字文字 |
| `at-number:xuhao` | 全能编号：选中点/文字/块，按 x/y/snake 顺序批量编号，支持前缀/后缀/起始号/步长 |
| `at-number:ai-number` | AI 入口：无交互批量编号，返回生成的文字 ename 列表 |

## AI 调用

| 函数 | 说明 | 示例 |
|------|------|------|
| `at-number:ai-number` | 给一组对象按顺序批量编号（点/文字/块插入点），无交互、不弹窗，返回文字 ename 列表 | `(at-number:ai-number (ssget) "M" 1 1 "snake" nil)`<br>`(at-number:ai-number ents "" 1 1 "x" '(600.0 0.0 0.0))` |
| `at-number:ai-circled` | 在指定点插入序号 1~50 的带圈数字（①②③……），返回文字 ename | `(at-number:ai-circled '(0 0) 1 3.5 "number")` |
| `at-number:ai-pile-coords` | 工程桩排序编号并同步导出/绘制坐标表：同一份列表生成桩号与点号；支持旁置文字/块属性写号、插入点/包围盒中心、CSV 与图上坐标表 | `(at-number:ai-pile-coords (ssget '((0 . "INSERT"))) '((("order" . "snake") ("prefix" . "Z") ("label-mode" . "attrib") ("tag" . "NO") ("csv" . "C:/piles.csv") ("table-pt" . (0 0 0)))))` |

## 使用说明

1. 先选择相似图形（可选），再执行 `图形编号`
2. 编号按指定排序规则（yx/xy）自动排列
3. 编号文字自动放置在图形质心位置
4. 需要清除编号时执行 `删除编号`

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-number
```

或：

```
(@:package-install "at-number")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-number.lsp` | 主程序源码 |
| `xuhao.lsp` | 全能编号 |
| `circled.lsp` | 带圈数字连续插入 |
| `pile-coords.lsp` | 工程桩自动编号与坐标表联动 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.8
- 分类: Common
- 网站: http://atlisp.cn


## AI 调用：编号起始串（num-start.lsp）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-number:token-format` | `token n` | 按起始串样式格式化：`1` / `001` / `a` / `A` / `一` / `壹` / 自定义前缀 |
| `at-number:ai-number-seq` | `ents token step order pos prefix suffix` | 批量编号（排序 x/y/snake） |

```lisp
(at-number:token-format "001" 5)   ;; => "005"
(at-number:token-format "一" 15)   ;; => "十五"
(at-number:ai-number-seq (ssget) "A" 1 "x" nil "M-" "")
```

命令 `SS-NUMSTR`。

## 数字扩展（number-extra.lsp，2026-12-08）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 中文数字 | `at-number:ai-chinese val kind` | 数字↔中文小写/大写，`kind` 可为 `lower`/`upper`/`number` |
| 干支纪年 | `at-number:ai-ganzhi year offset` | 年份转六十甲子，如 2024→甲辰 |
| 组合凑数 | `at-number:ai-subset-sum nums target tol` | 从一组数中找和为目标的子集 |
| 随机增减 | `at-number:ai-random-delta base delta count integer` | 生成基准值±偏差的随机序列 |
| 文字转中文 | `at-number:ai-text-chinese ents kind` | 把选中数字文字改成中文 |
| 随机改字 | `at-number:ai-randomize-text ents base delta integer` | 把选中数字文字改为随机值 |

```lisp
(at-number:ai-chinese 105 "lower")        ;; => "一百零五"
(at-number:ai-chinese "壹佰零伍" "number") ;; => 105
(at-number:ai-ganzhi 2024 nil)            ;; => "甲辰"
(at-number:ai-subset-sum '(1 2 3 4) 5 nil) ;; => (1 4)
(at-number:ai-random-delta 100 5 3 t)
```

## 多人绘图编号（user-number.lsp，2026-12-19）

用于多人协作绘图时按不同前缀/起始字母给属性块写编号。

配置项：

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@number:user-prefix` | `""` | 编号前缀 |
| `@number:user-start-char` | `"A"` | 起始串：纯字母 `A`（A,B…Z,AA,AB…）、字母+数字 `A1`（A1,A2…）或纯数字 `001`（001,002…） |
| `@number:user-step` | `1` | 步长（正整数） |
| `@number:user-id` | `""` | 当前绘图用户标识（可选，仅作配置标记/记录） |

AI 调用（无交互，失败返回 nil 并 princ）：

| 函数 | 参数 | 返回 | 说明 |
|------|------|------|------|
| `at-number:ai-user-sequence` | `n prefix start-char step` | 字符串表 / nil | 生成 n 个编号字符串；prefix/start-char/step 为 nil 时用配置 |
| `at-number:ai-number-user-attribs` | `ents tag n prefix start-char step` | 修改的块 ename 表 / nil | 按顺序给属性块已有属性写编号；缺少该属性的块跳过不占号；只改已有属性 |
| `at-number:user-config` | 无 | alist | 读取上述 4 项配置（字符串键 prefix/start-char/step/id） |

```lisp
;; 纯字母序列
(at-number:ai-user-sequence 5 nil nil nil)       ;; => ("A" "B" "C" "D" "E")
(at-number:ai-user-sequence 3 "U-" "A" 2)        ;; => ("U-A" "U-C" "U-E")
(at-number:ai-user-sequence 30 "" "Z" 1)         ;; => ("Z" "AA" "AB" ...)

;; 字母+数字 / 纯数字（保留原数字位数补零）
(at-number:ai-user-sequence 3 "" "A1" 1)         ;; => ("A1" "A2" "A3")
(at-number:ai-user-sequence 3 "" "001" 1)        ;; => ("001" "002" "003")

;; 多人绘图：不同用户不同前缀/起始字母，写给属性块的 NO 属性
(at-number:ai-number-user-attribs (ssget '((0 . "INSERT"))) "NO" nil "A-" "A" 1)
(at-number:ai-number-user-attribs blks "NO" nil "B-" "A" 1)
```

## 工程桩编号与坐标表（pile-coords.lsp，2026-12-26）

交互命令 `@at-number:pile-coords`（菜单「编号工具 → 桩编号+坐标」）与无交互入口
`at-number:ai-pile-coords`（别名 `@at-number:ai-pile-coords`）：

```lisp
;; opts 字符串键：prefix/suffix/start/step/order/label-mode/coord-mode/csv/table-pt
(at-number:ai-pile-coords (ssget '((0 . "INSERT")))
  '(("prefix" . "Z") ("order" . "snake") ("start" . 1) ("step" . 1)
    ("label-mode" . "attrib") ("tag" . "NO")
    ("coord-mode" . "center") ("csv" . "C:/piles.csv")
    ("table-pt" . (0 0 0))))
;; 返回 (结果表 csv路径 表格ename) 或 nil
```

- 同一份排序列表同时生成桩号与坐标表行，点号与桩号一一对应，不反复计数。
- `label-mode`：`text` 旁置文字；`attrib` 写入块已有属性（`tag` 指定标签），
  无该属性的块跳过且不占号。
- `coord-mode`：`insert` 取插入点；`center` 取包围盒中心。
- X/Y 小数位遵循 `@dim:units`（`at-dim:coord-digits`，默认 3），Z 固定 3 位；
  CSV 表头 `点号,X,Y,Z,说明`（说明为块名/文字内容/类型名）。
- `table-pt` 非 nil 时用 `table:make` 绘制“点号、X、Y、Z、说明”坐标表。
