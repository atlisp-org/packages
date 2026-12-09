# quadrilateral - 四边形标注

找出四边形并标注边长和对角长度。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 四边形标注 > $四边形标注 | `(quadrilateral:dim)` | 标注四边形边长和对角长 |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `quadrilateral:scale` | 1 | 绘图比例 |
| `quadrilateral:evalcode` | (空) | 执行码 |

## 源文件

| 文件 | 说明 |
|------|------|
| `quadrilateral.lsp` | 主程序，包含四边形识别和标注功能 |

## 依赖

- `base`

## 使用说明

1. 运行命令后输入执行码
2. 演示版输入 `DEMO`，最多标注 6 个四边形
3. 完整版需联系作者获取执行码

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.9
- **分类**: 定向开发
- **开源**: 否

## AI 调用：导出 / 导入四边（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `quadrilateral:ai-export` | `pls file` | 把 4 顶点四边形导出为 CSV（ID,X1,Y1,…,X4,Y4） |
| `quadrilateral:ai-import` | `file layer` | 读取 CSV，创建闭合四边形多段线 |

```lisp
(quadrilateral:ai-export (ssget '((0 . "LWPOLYLINE"))) "C:/tmp/quad.csv")
(quadrilateral:ai-import "C:/tmp/quad.csv" nil)
```

CAD 实测：2 个四边形导出为 126 字节 CSV，导入后回读顶点坐标一致。
