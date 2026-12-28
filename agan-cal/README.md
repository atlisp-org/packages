# agan-cal - 阿甘计算器

阿甘计算器 - 一个基于 DLL 的 CAD 计算器工具。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 阿甘工具 > 阿甘计算器 | `c:ag` | 启动阿甘计算器 |
| — | `c:agls` | 查看最近 N 条历史记录，输入序号重新插入文字，`C+序号` 复制到剪贴板 |
| — | `c:hd` | 单位换算（mm/inch/尺/米），如输入 `100mm` 转为 `inch` |

## AI 调用

| 函数 | 说明 |
|------|------|
| `(agan-cal:report lst)` | 交互指定插入点，由图元/算式列表生成"算式=结果"对照表（ACAD_TABLE） |
| `(agan-cal:ai-report lst pt)` | 无交互生成"算式=结果"对照表，返回表格图元 ename |
| `(agan-cal:ai-history n)` | 读取最近 n 条历史记录（默认 20），返回字符串列表 |
| `(agan-cal:convert val from to)` | 单位换算，返回数值（支持 mm/inch/尺/米） |
| `(agan-cal:ai-convert val from to)` | 单位换算，返回格式化结果字符串 |

## 源文件

| 文件 | 说明 |
|------|------|
| `agan-cal.lsp` | 主程序入口，初始化历史记录文件 |
| `agancal` | 计算器核心模块 |
| `AganCal.dll` | 计算器 .NET DLL |
| `AganCal18.dll` | 计算器 .NET DLL (兼容版本) |

## 依赖

- `base`

## 配置

无配置项。

## 安装

在 CAD 命令行执行：
```
@I agan-cal
```

## 信息

- **作者**: 阿甘 (vitalgg@gmail.com)
- **版本**: 0.0.5
- **分类**: 其它
- **开源**: 否
