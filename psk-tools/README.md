# psk-tools - 管道求解工具

管道求解工具，用以取代鸿业 ACS10.0 的暖通空调绘图插件。

## 菜单命令

通过 `menu` 文件注册菜单（具体菜单项由 PSK 软件定义）。

## 源文件

| 文件 | 说明 |
|------|------|
| `psk-tools.lsp` | 主程序入口 |
| `menu` | 菜单定义文件 |
| `psk.fas` | PSK 核心编译模块 |
| `functions.fas` | 函数库编译模块 |
| `psk-tools.zip` | 完整安装包 |
| `command.lsp` | 命令定义 |
| `parts.lsp` / `partset.lsp` / `pipe-parts.lsp` | 管道零件定义 |
| `dialogs.dcl` / `catelogExplor.dcl` / `propertyedit.dcl` | DCL 对话框 |
| `util.lsp` / `var.lsp` | 工具函数和变量 |
| `psk.cui` / `psk.cuix` / `psk.mns` / `psk.mnr` | AutoCAD 菜单文件 |
| `setup.vbs` | 安装脚本 |
| `prop.csv` | 属性数据 |

## 依赖

- `base`（隐含）

## 配置

首次运行会自动解压 `psk-tools.zip` 并写入注册表。

## 安装

在 CAD 命令行执行：
```
@I psk-tools
```

## 信息

- **作者**: vectra (vitalgg@foxmail.com)
- **版本**: 0.3.5
- **分类**: 暖通
- **开源**: 否

## 管道图形补强（psk-extra.lsp，2026-12-08）

参数化**简化版**，**未 CAD 实测**；命名空间 `psk:`，菜单「管道2」。

| 菜单 | 交互命令 | AI 入口 | 说明 |
|---|---|---|---|
| 管道2 → PL转管道 | `(psk:pl-to-pipe)` | `psk:ai-pl-to-pipe pl width layer` | 多段线两侧偏移 width/2 + 两端封口，返回 4 个图元 |
| 管道2 → 剖管符号 | `(psk:pipe-section)` | `psk:ai-pipe-section pt width` | 两个同心圆 + 4 条斜向剖面线（内圆半径取外圆 85%） |
| 管道2 → 跨越弯头 | `(psk:crossing-elbow)` | `psk:ai-crossing-elbow pt1 pt2 r` | 90° 弯头：两段中心线 + 圆弧倒角（拐角取 (pt2.x, pt1.y)） |

```lisp
(psk:ai-pl-to-pipe (car (entsel)) 200 "PIPE")
(psk:ai-pipe-section '(0 0 0) 200)
(psk:ai-crossing-elbow '(0 0) '(500 300) 80)
```

限制：PL转管道按折线平移（转角斜接限 5 倍），AI 入口保留原多段线（交互命令转换后删除）；
剖管符壁厚固定为外径的 7.5%，剖面线只做示意；跨越弯头只画中心线与圆弧，不生成双线管壁。
