# svg2dxf

将 SVG 矢量格式转换为 DXF 格式。开发中功能。

## 菜单命令

| 菜单组 | 命令名称 | 调用函数 | 说明 |
|--------|----------|----------|------|
| svg2dxf | svg转dxf | `(svg2dxf:svg2dxf)` | SVG 转 DXF |
| svg2dxf | 图片转svg | `(svg2dxf:img2svg)` | 图片转 SVG |

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `svg2dxf:hello` | 无 | 显示功能提示信息 |
| `svg2dxf:svg2dxf` | 无 | SVG 转 DXF（开发中，仅提示依赖 Python 与 ezdxf） |
| `svg2dxf:img2svg` | 无 | 图片转 SVG（开发中，仅提示依赖 Rust 与 vtracer） |

## 依赖

- **base** - @lisp 基础包
- **Python** - 需要 Python 环境
- **vtracer** - Rust 图像矢量化工具

## 安装

```lisp
(@:package-install "svg2dxf")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `svg2dxf.lsp` | 主程序源码 |
| `svg2dxf.py` | Python 转换脚本 |
| `readme.org` | 原始说明文档 |
| `pkg.lsp` | 包清单 |

## 开发状态与限制

- 当前为实验占位包：`svg转dxf` 与 `图片转svg` 菜单仅弹出“开发中”提示，尚未执行实际转换。
- `svg2dxf.py` 为未完成草稿，不能解析已有 SVG，也未提供命令行入口。
- `svg2dxf:hello` 为模板演示函数，会弹出模态提示框，不应用于脚本/自动化。
- 图片矢量化需自行安装 Rust 与 `vtracer`（见 `readme.org`）；SVG 转 DXF 规划使用
  Python 与 `ezdxf`。详见 `PLAN.md` 的已知问题与扩展点。

## 验证

```bash
node ../atlisp-lint/bin/atlisp-lint --file svg2dxf/svg2dxf.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file svg2dxf/pkg.lsp --only-errors
python3 -m py_compile svg2dxf/svg2dxf.py
git -c core.whitespace=cr-at-eol diff --check
```

CAD 内在**新建临时图纸**中加载包后执行菜单或 `(svg2dxf:svg2dxf)` / `(svg2dxf:img2svg)`，
应看到依赖提示且无未定义函数错误；`(svg2dxf:hello)` 会弹模态框，仅人工确认。

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.0.1
- **分类**: 通用
- **网站**: http://atlisp.cn
