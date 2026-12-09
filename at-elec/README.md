# @lisp建筑电气

建筑电气设计工具：回路编号、电缆标注、负荷统计、设备统计与插入等。

## 依赖

- `at-pm` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-elec
```

或：
```lisp
(@:package-install "at-elec")
```

## AI 调用（无交互）

| 函数 | 说明 |
|------|------|
| `@elec:ai-load-stat sel` | 统计设备负荷，返回 `(("count" . n) ("total" . w) ("demand" . w) ("factor" . k))`；`sel` 为 nil 时统计全图 INSERT |
| `@elec:ai-equip-stat sel` | 按块名统计设备数量，返回 `((名称 . 数量) ...)` |
| `@elec:ai-circut-numbering sel prefix start` | 给曲线回路编号，返回编号数量 |
| `@elec:ai-cable-label ent cable-type` | 给曲线标注电缆型号，返回文字 ename |
| `@elec:ai-battery-line pts symbol` | 沿折线画电池组连线，每节点长短线电池符号，返回图元表 |
| `@elec:ai-power-line pts towers` | 折线电杆线，每节点短竖线 + 横担，返回图元表 |

```lisp
;; 全图设备负荷
(@elec:ai-load-stat nil)
;; 指定选择集设备统计
(@elec:ai-equip-stat (ssget '((0 . "INSERT"))))
;; 编号 5 条回路，前缀 WL，从 1 开始
(@elec:ai-circut-numbering (ssget '((0 . "LINE"))) "WL" 1)
```

## 电气辅助（elec-extra.lsp，简化版，未 CAD 实测）

菜单组「电气2」，2 个参数化入口；走形参、成功返回图元表、失败返回 nil
（只 `princ` 提示），几何为简化轮廓，未做 CAD 实测。

| 函数 | 参数 | 说明 |
|---|---|---|
| `@elec:ai-battery-line` | `pts symbol` | 折线 + 每节点长短线电池符号，`symbol` 为符号旁文字（可空） |
| `@elec:ai-power-line` | `pts towers` | 折线 + 每节点电杆（短竖线 + 横担），`towers` 为杆高（缺省 800） |

```lisp
(@elec:ai-battery-line '((0 0) (3000 0) (3000 2000)) "B1")
(@elec:ai-power-line '((0 0) (5000 0) (10000 0)) 800)
```

交互入口 `@elec:battery-line` / `@elec:power-line`，从菜单「电气2」调用。

## 源文件

| 文件 | 说明 |
|------|------|
| `at-elec.lsp` | 菜单、交互命令 |
| `ai.lsp` | AI 无交互入口 |
| `elec-extra.lsp` | 电气辅助（电池连线、电力线，简化版） |
| `readme-elec.dwg` | |
| `example-elec.dwg` | |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.1.2

## 许可证

请查看源码获取许可信息
