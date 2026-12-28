# at-lab - @试验室

试验性代码集中营，包含特定功能和尝鲜功能。

## 源文件

| 文件 | 说明 |
|------|------|
| `at-lab.lsp` | 主程序入口 |
| `menus` | 菜单定义 |
| `named-first-layout-from-filename` | 布局命名 |
| `attxyz2csv` | 属性坐标导出CSV |
| `rec-tube` | 矩形管 |
| `dyn-adjust` | 动态调整 |
| `summary-data` | 数据汇总 |
| `stat` | 统计 |
| `array` | 阵列 |
| `z-value` | Z值操作 |
| `split-text` | 文字拆分（支持 dry-run 预演、失败汇总与结果表） |
| `split-dwg` | 图框拆分 DWG（支持 dry-run 预演与结果表） |
| `pvp` | PVP工具 |
| `board` | 板工具 |
| `stat-number-inline` | 行内数字统计 |
| `get-cross-from-2layer` | 获取两图层交叉点 |
| `center-content` | 内容居中 |
| `test.lsp` | 纯逻辑自测（`(@lab:test-run)`，覆盖阵列点表/文本拆分/结果表，不绘图） |

## 依赖

- `base`

## 配置

无配置项。

## 安装

在 CAD 命令行执行：
```
@I at-lab
```

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.37
- **分类**: Experiment
- **开源**: 否
