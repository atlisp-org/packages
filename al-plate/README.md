# al-plate - 铝板展开

铝板构件展开绘制工具，根据铝板轮廓自动生成展开图。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 铝板 > 铝板配置 | `(al-plate:setup)` | 打开铝板参数配置对话框 |
| 铝板 > 铝构展开 | `(al-plate:draw1)` | 选择多段线生成展开图 |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `al-plate:al-layer` | A-铝板 | 铝构件框线图层 |
| `al-plate:thikness-layer` | A-板厚线 | 铝构件厚线图层 |
| `al-plate:thikness` | 0.5 | 铝板厚度值 |
| `al-plate:length` | 200 | 铝构件绘制长度 |
| `al-plate:turned` | 1 | 是否转角构件 (0:非转角, 1:一端转角, 2:两端转角) |
| `al-plate:symmetry` | 1 | 是否对称 |

## 源文件

| 文件 | 说明 |
|------|------|
| `al-plate.lsp` | 主程序，包含配置、展开计算和绘图功能 |

## 依赖

- `base`

## 使用说明

1. 在图层 `A-铝板` 上绘制铝板轮廓多段线
2. 在图层 `A-板厚线` 上绘制板厚辅助线
3. 运行 "铝构展开" 命令，选择轮廓线
4. 程序自动计算各段长度并生成展开图

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.4
- **分类**: 机械
- **开源**: 否

## 圆台/圆锥展开（cone.lsp，2026-11-28）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `al-plate:ai-cone-unfold` | `r1 r2 h pt ang layer` | 生成展开图，返回闭合多段线；`r2=0` 为圆锥，`r1=r2` 为圆柱矩形 |
| `al-plate:cone-unfold` / `C:CONE` | — | 交互输入半径/高/插入点/旋转角/图层 |
| `al-plate:cone-unfold-params` | `r1 r2 h` | 返回 `(l rho1 rho2 alpha)`（圆柱返回 `(宽 高)`） |

```lisp
(al-plate:ai-cone-unfold 100 50 100 '(0 0) 0.0 nil)   ;; 圆台
(al-plate:ai-cone-unfold 100 0 100 '(2000 0) 0.0 nil) ;; 圆锥
(al-plate:ai-cone-unfold 50 50 100 '(4000 0) 0.0 nil) ;; 圆柱
```

公式：`l=√((R1-R2)²+H²)`、`rho1=lR1/(R1-R2)`、`rho2=lR2/(R1-R2)`、`alpha=2π(R1-R2)/l`。
默认图层 `A-展开线`（不存在自动创建），生成后一次 UNDO 可回退。
