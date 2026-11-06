# @lisp景观（at-landscape）

景观工具：灌木边缘线、立面草、苗木面积统计、铺装、路线里程、界址点等，复现 iMini 景观类命令。

## 安装

CAD 命令行：`@I at-landscape` 或 `(@:package-install "at-landscape")`。

依赖 `base`（自动安装）。

## 菜单

加载后屏幕菜单「迷你景观」中包含全部命令。

## 命令

| 命令 | 说明 |
|---|---|
| `at-landscape:shrub-edge` | 多段线变灌木边缘线（外侧不规则波浪轮廓） |
| `at-landscape:grass` | 画立面草（随机弯曲草叶） |
| `at-landscape:plant-text` | 苗木标注（数量「N 株」/ 灌木面积「X m²」） |
| `at-landscape:mm-list` | 苗木统计表（按块名/图层统计数量与面积） |
| `at-landscape:tree-line` | 沿线布置树符号 |
| `at-landscape:area` | 内轮廓面积标注 + 随机浅色填充 |
| `at-landscape:add-path` | 封闭多段线搭桥（双线边界 + 桥板线） |
| `at-landscape:remove-path` | 封闭多段线挖路（双线边界 + 铺装填充） |
| `at-landscape:mileage` | 路线里程标注（K0+000 格式） |
| `at-landscape:jzd` | 界址点编号（JZ1、JZ2…） |
| `at-landscape:random-elevation` | 闭合范围内随机高程点（点 + 高程文字） |
| `at-landscape:section-lines` | 沿路线按间隔画断面线并标注桩号 |
| `at-landscape:elev-color` | 高程点/高程文字按高程分层设色 |
| `at-landscape:interp-elev` | 两点高程点内插（按中间点数等分生成点 + 高程文字） |

## AI 调用

所有 `ai-` 入口无交互、不弹窗，成功返回 ename 或列表，失败返回 `nil`。

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-landscape:ai-shrub-edge` | pline-ent [dist] [amp] | 灌木边缘线，dist 偏距缺省 300，amp 波幅缺省 30 |
| `at-landscape:ai-grass` | p1 p2 [n] [h] | 立面草，n 草叶数缺省 15，h 高度缺省 300 |
| `at-landscape:ai-plant-text` | ents mode [typ] | mode = `count` 标数量 / `area` 标面积 |
| `at-landscape:ai-mm-list` | [blk-names] [out-file] | 苗木统计表，返回数据列表 |
| `at-landscape:ai-tree-line` | pline-ent [dist] [r] | 沿线布树，dist 间距、r 冠径 |
| `at-landscape:ai-area` | bounds [factor] [colors] | 面积标注 + 随机色填充；factor 缺省 1e-6（mm²→m²） |
| `at-landscape:ai-add-path` | pline-ent [width] [plank-gap] | 搭桥，width 缺省 2000，plank-gap 缺省 500 |
| `at-landscape:ai-remove-path` | pline-ent [width] [pattern] | 挖路，pattern 缺省 `ANSI31`（找不到图案只画边界） |
| `at-landscape:ai-mileage` | pline-ent [dist] [start] | 里程标注，dist 缺省 20000，start 起始里程 |
| `at-landscape:ai-jzd` | pline-ent [prefix] | 界址点编号，prefix 缺省 `JZ` |
| `at-landscape:ai-random-elevation` | bounds [n] [lo] [hi] [prec] | 闭合范围内随机高程点；n 缺省 20，高程缺省 0~10，prec 缺省 2 |
| `at-landscape:ai-section-lines` | pline-ent [dist] [half-len] [start] | 断面线 + 桩号；dist 缺省 20000，half-len 缺省 10000 |
| `at-landscape:ai-elev-color` | ents [bands] | 按高程区间改色；bands 缺省按实际高程均分 5 段 |
| `at-landscape:ai-interp-elev` | p1 p2 [n] [prec] | 两点线性内插高程点；p1/p2 为三维点或高程图元，n 缺省 5（1~100），prec 缺省 2（0~6） |

示例：

```lisp
;; 选一条闭合多段线，标注面积并随机填充
(at-landscape:ai-area (list (car (entsel))) 1e-6 T)

;; 沿路线每 20 米标里程
(at-landscape:ai-mileage (car (entsel)) 20000 0)

;; 沿多段线布树，间距 5000，冠径 1200
(at-landscape:ai-tree-line (car (entsel)) 5000 1200)

;; 闭合范围内随机生成 30 个高程点，高程 5~15，保留 2 位小数
(at-landscape:ai-random-elevation (car (entsel)) 30 5.0 15.0 2)

;; 沿路线每 20 米画断面线（半长 10 米）并标桩号
(at-landscape:ai-section-lines (car (entsel)) 20000 10000 0)

;; 按实际高程均分 5 段给高程点改色
(at-landscape:ai-elev-color (ssget) nil)

;; 在 (0,0,0) 与 (100,0,10) 之间内插 4 个高程点（Z 依次 2 4 6 8）
(at-landscape:ai-interp-elev '(0 0 0) '(100 0 10) 4 2)

;; 也可以在两个已选高程点/高程文字之间内插 5 个点
(at-landscape:ai-interp-elev (car (entsel)) (car (entsel)) 5 2)
```

## 资源

- `shrub-names.txt` / `tree-names.txt`：灌木、乔木名称词库（每行一词），供苗木标注与统计时取用。

## 说明

- 面积换算默认按图纸单位为毫米（系数 1e-6），按米绘制的图纸请传 `1e0`。
- 图案填充依赖 `acad.pat` 中存在对应图案名；缺失时只画边界并 `princ` 提示。
- 本包复现 iMini 景观类命令，未实现项见 `PLAN.md`。
