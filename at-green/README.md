# @绿色建筑

绿色建筑评分表与绿色建材标识申报表（自检辅助）。

依据 `docs/feature-plan-20261207-zhujianju.md` §4 R5（需求 Z11，职责 8
「绿建评价、绿建建材标识」）。

## 定位

- 只做**评分汇总与出表**，不替代绿色建筑评价、标识认定或主管部门审查。
- 指标、分值、等级阈值均为**示例**，使用前必须按项目适用的评价标准替换并校核。
- 不做图面自动识别；`auto` 项由调用方传入得分，`manual` 项由人工判定后传入。

## 依赖

- `base` 包

## 安装

```lisp
@I at-green
```

或：

```lisp
(@:package-install "at-green")
```

## 源文件

| 文件 | 说明 |
|---|---|
| `green.lsp` | 指标表、评分、CSV、绿色建材申报表、菜单 |

## 指标表（示例）

| 编号 | 名称 | 类别 | 满分 |
|---|---|---|---|
| G1 | 基本规定 | 控制项 | 0（不满足则总分 0） |
| G2 | 室内空气质量 | 控制项 | 0（不满足则总分 0） |
| G3 | 节能与能源利用 | 评分项 | 20 |
| G4 | 节水与水资源利用 | 评分项 | 15 |
| G5 | 节材与材料资源利用 | 评分项 | 15 |
| G6 | 室内环境质量 | 评分项 | 20 |
| G7 | 施工与运营管理 | 评分项 | 10 |
| G8 | 生活方式与创新 | 评分项 | 10 |
| G9 | 绿色建材应用 | 评分项 | 10 |
| G10 | 创新与提高 | 加分项 | 10 |

等级阈值（示例）：一星级 ≥ 60、二星级 ≥ 75、三星级 ≥ 90。
指标可用 `@green:criteria-file` 指向一个 `.lsp` 文件整表替换，文件末表达式返回
`at-green:item` 组成的表。

## 答案格式

答案文件为 `.lsp`，末表达式返回 `((编号 . 判定) ...)`：

```lisp
'(("G1" . T)
  ("G2" . "满足")
  ("G3" . 18)
  ("G4" . 12)
  ("G5" . 10)
  ("G6" . 16)
  ("G7" . 8)
  ("G8" . 7)
  ("G9" . 9)
  ("G10" . 5))
```

- 控制项：`T` / 非零数字 / `"满足"` 视为满足；`nil` / `0` / `"不满足"` 视为不满足；
  **缺失按不满足**，总分记 0。
- 评分项：数值计入总分，负数记 0，超过满分按满分截断。
- 加分项：单独累加，满分见指标表。

## 函数

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-green:ai-score` | `answers` | AI 入口：评分，返回 `control-ok/score/max/level/threshold/missing/rows` |
| `at-green:score` | `answers criteria` | 评分核心，可传入自定义指标表 |
| `at-green:score-sheet` | `answers file` | 传 `file` 写 CSV 并返回路径；否则返回二维表 |
| `at-green:ai-material-decl` | `rows file` | 绿色建材标识申报表；传 `file` 写 CSV |
| `at-green:material-decl-rows` | `rows` | 材料行 → 5 列申报表 |
| `at-green:criteria-load` | `file` | 加载指标文件并校验 |
| `at-green:criteria-show` | — | 打印当前指标与阈值 |
| `at-green:answers-load` | `file` | 加载答案文件 |
| `at-green:score-file` | — | 交互：选答案文件 → 评分 → 保存 CSV |
| `at-green:csv-save` | `rows file` | 二维表写 CSV |

```lisp
(setq answers '(("G1" . T) ("G2" . T) ("G3" . 18) ("G4" . 12)
                ("G5" . 10) ("G6" . 16) ("G7" . 8) ("G8" . 7)
                ("G9" . 9) ("G10" . 5)))
(at-green:ai-score answers)
(at-green:score-sheet answers "d:/green-score.csv")
```

## AI 调用

```lisp
(setq res (at-green:ai-score answers))
(cdr (assoc "score" res))       ; 总分
(cdr (assoc "level" res))       ; 示例等级
(cdr (assoc "missing" res))     ; 未满足的控制项编号
(at-green:ai-material-decl rows "d:/green-material.csv")
```

无交互、不弹框；缺答案/控制项不满足时返回总分 0 与 `missing`，不报错。

## 绿色建材申报表

`rows` 接受两类输入：

```lisp
;; alist 行
'((("name" . "断桥铝合金窗") ("spec" . "65系列") ("vendor" . "示例门窗厂")
   ("level" . "二星级") ("basis" . "示例依据")))
;; 或 5 元素列表
'(("断桥铝合金窗" "65系列" "示例门窗厂" "二星级" "示例依据"))
```

输出列：材料名称 / 规格 / 厂商 / 标识等级 / 依据。

## 配置

| 配置 | 默认 | 说明 |
|---|---|---|
| `@green:criteria-file` | `""` | 指标文件；空=内置示例 |
| `@green:report-file` | `""` | 评分表 CSV；空=交互时再选 |

## 状态

2026-12-07 CAD 实测通过（ZWCAD 24.1s + atlisp-mcp）：满填答案 → `85.0 / 110.0`、
二星级（阈值 75）；`G1` 不满足 → `0.0` / 不合格 / missing `(G1)`；
`G3=25`、`G4=-5` → 20 / 0，总分 `75.0`；评分 CSV 561 字节；
申报表 2 行、CSV 78 字节；外置指标文件 2 项 → `7.0 / 10.0`。
指标、分值、等级阈值均为示例，未经专业校核，不得直接作为评价结论。
