# svg2dxf PLAN

> 分层：lab
> 功能：SVG 与 DXF 互转（规划中）：菜单入口「svg转dxf」「图片转svg」，配套 Python 脚本 `svg2dxf.py` 与外部工具 vtracer。
> 本文件由 2026-12-08 架构盘点生成，2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.1，分层 `lab`，依赖 `base`。
- 包内 `.lsp`：`svg2dxf.lsp` 1 个（盘点统计为 2 个函数，现为 3 个），
  函数：`svg2dxf:hello`（演示/占位提示）、`svg2dxf:svg2dxf`（菜单入口，仅提示开发中）、
  `svg2dxf:img2svg`（菜单入口，仅提示开发中，2026-12-29 补齐以匹配菜单与 README）；
  AI 入口 0 个，无 `C:` 快捷命令。
- 菜单：`(@:add-menus '("svg2dxf" ("svg转dxf" "(svg2dxf:svg2dxf)") ("图片转svg" "(svg2dxf:img2svg)")))`，
  注册名与命令为字面量，服务端面板可静态扫描。
- Python 侧：`svg2dxf.py` 仅含 `svg_to_dxf(svg_file, dxf_file)` 草稿：
  用 `svgwrite.Drawing` 读取 SVG（实际是写入/绘图对象，并非解析器），只尝试转换
  LINE/CIRCLE，无入口调用（未定义 `__main__`），依赖 `svgwrite`、`ezdxf`。
- 外部工具：`readme.org` 记录图片矢量化使用 `vtracer`（需 Rust/cargo 安装），
  实际调用流程尚未接入 LISP 或 Python。
- 依赖：`base`（内核 `@:add-menus` / `@:help` / `@::help` / `@:get-config`）；
  Python 环境（`python` / `ezdxf` / `svgwrite`）与 `vtracer` 均为可选外部依赖，
  当前代码未实际调用。

## 已知问题

> 以下来自对 `svg2dxf.lsp`、`svg2dxf.py`、`readme.org`、`pkg.lsp`、`README.md` 的静态核对；
> 本包仍属实验占位，未做 CAD 转换实测。

### P1

- **功能尚未实现，所有入口只弹提示**：`svg2dxf:svg2dxf` / `svg2dxf:img2svg` 仅调用
  `@::help` 输出“开发中”，不会读取 SVG、调用 Python 或启动 vtracer，也不会生成 DXF/SVG 文件。
- **`svg2dxf.py` 脚本不可用**：
  - 无 `if __name__ == "__main__"` 或命令行参数入口，模块被导入后不会执行转换，
    当前第一次 `import` 还依赖已安装的 `svgwrite` 与 `ezdxf`；
  - `svgwrite.Drawing(svg_file)` 创建的是用于**写入** SVG 的绘图对象，不能解析已有
    SVG 文件，因此 `dwg.elements` 始终不会得到 SVG 内容；
  - 仅处理 LINE/CIRCLE，且 `element['x1']` 等属性取值在 svgwrite 对象上不保证有效；
    PATH、POLYLINE、RECT、TRANSFORM、GROUP、样式与单位换算均未处理；
  - 坐标 Y 轴方向、图层/颜色/线宽映射、多段线闭合等 DXF 语义未处理。
- **`svg2dxf:hello` 使用模态 `alert`**：在 MCP `eval_lisp` 或批处理中调用会弹出对话框
  阻塞直到人工确认，不适合作为自动化入口；且它只是模板示例，不参与实际转换。
- **无 AI/无交互入口**：包内没有 `svg2dxf:ai-*` 函数，agent 无法在不弹窗、不依赖
  交互的情况下执行格式转换或查询依赖（Python/ezdxf/vtracer）是否可用。
- **外部依赖未检测、未注入路径**：`readme.org` 要求手动 `winget install RustLang.Rust.GNU`、
  `cargo install vtracer` 并把 `vtracer` 加入 PATH；LISP/Python 均未用 `findfile` 或
  进程检测确认工具是否存在，缺失时只能在运行时报错。`vtracer` 仅解决图片→SVG，
  与 SVG→DXF 的 Python 依赖是两条链路，提示文案需区分。

### P2

- **`svg2dxf:first` 占位配置项**：模板遗留配置，未登记到 pkg.lsp 或配置说明，
  仅 `svg2dxf:hello` 读取展示；已做 nil 兜底避免未设置时 `strcat` 报错，但业务上无意义。
- **`pkg.lsp` 清单与 README 口径**：
  - `:FILES` 列出 `svg2dxf`、`svg2dxf.py`、`readme.org`，与目录文件一致；
  - `README.md` 的函数表包含 `svg2dxf:img2svg`（本次已补函数实现，保持与菜单一致）；
  - `readme.org` 为原始笔记，内容与 `README.md` 部分重复，后续需以 README 为准。
- **无版本/命令集成**：`svg2dxf.py` 不接受 CLI 参数，LISP 侧也没有拼接命令行并
  `vl-catch-all-apply` 的调用；转换失败、超时、中文/空格路径引号处理均未覆盖。
- **平台与编码**：`readme.org` 安装步骤为 Windows（winget/PowerShell），其他平台未说明；
  `svg2dxf.py` 读写文件编码与路径未显式处理（SVG 建议 UTF-8，输出 DXF 版本固定预设未实现）。
- **缺少自动化测试**：包内没有 `test.lsp` 或 Python 单测，当前只能做静态 lint 与入口存在性检查。

## 扩展点

- **P1 SVG→DXF 实际转换链路**：Python 端改用 XML 解析（`xml.etree.ElementTree`）或
  `svgpathtools`/`svgelements` 解析 PATH/CIRCLE/RECT/LINE/POLYLINE/GROUP/TRANSFORM，
  经 `ezdxf` 输出 R2010 DXF（Y 轴翻转、单位缩放、闭合多段线），脚本增加
  `argparse` 入口 `python svg2dxf.py input.svg output.dxf` 并返回非零退出码；
  LISP 端 `svg2dxf:svg2dxf` 改为选择/读取文件名后调用脚本并检查结果。
- **P1 图片→SVG 链路**：封装 `vtracer --input <img> --output <svg>` 调用，先检测
  `vtracer` 是否存在（`findfile`/PATH 检测），提示缺失与安装命令；可选保留在原图同目录
  生成同名 SVG，并在完成后提示路径。
- **P1 无交互/AI 入口**：新增 `svg2dxf:ai-svg2dxf (svg-file dxf-file)` 与
  `svg2dxf:ai-img2svg (img-file svg-file)`（全部走形参、失败返回 nil 且只用 `princ`
  提示、不弹 `@::alert`/`@::help`），以及 `svg2dxf:ai-deps` 返回依赖可用状态
  （字符串键 alist，兼容本仓库方言）；补 docstring 与 README `## AI 调用` 表。
- **P2 配置化**：用 `@:get-config` 增加 Python 可执行路径、脚本路径、DXF 版本、
  缩放/单位、vtracer 可执行路径与默认输出目录等配置，缺省自动回退当前包目录与 PATH。
- **P2 健壮性与提示**：调用外部程序统一用 `vl-catch-all-apply` 或 `command` 包装，
  处理超时、非零退出码与日志输出；`svg2dxf:hello` 迁移为无模态提示或补充独立
  `@:*` 帮助说明；删除/标记无关的 `svg2dxf:first` 占位配置。
- **P2 测试补齐**：增加 `svg2dxf/test.lsp` 测路径拼接/参数校验纯函数，Python 侧用
  最小 SVG 样例做离线转换测试（如 LINE/CIRCLE/PATH 断言 DXF 实体数）。

## 测试说明

### 静态检查（离线，每次改动必做）

```bash
# 在 packages 目录执行，0 error 为底线
node ../atlisp-lint/bin/atlisp-lint --file svg2dxf/svg2dxf.lsp --only-errors
node ../atlisp-lint/bin/atlisp-lint --file svg2dxf/pkg.lsp --only-errors
# Python 语法检查（不导入外部依赖）
python3 -m py_compile svg2dxf/svg2dxf.py
# 空白/补丁检查
git -c core.whitespace=cr-at-eol diff --check
```

检查要点：`pkg.lsp` 的 `:NAME` 与目录名 `svg2dxf` 一致、`:FILES` 中文件名存在；
`svg2dxf.lsp` 为 UTF-8，菜单组/项/命令均为字面量，`svg2dxf:svg2dxf` 与
`svg2dxf:img2svg` 均有定义与 docstring。

### CAD 手动 / 临时文档验证（离线即可做入口检查）

1. 新建临时图纸（禁止在用户当前图纸上操作），加载包：`@I svg2dxf` 或
   `(@:package-install "svg2dxf")`。
2. 检查菜单「svg2dxf > svg转dxf / 图片转svg」存在，或执行
   `(svg2dxf:svg2dxf)` / `(svg2dxf:img2svg)`：预期分别提示需要 Python+ezdxf
   与 rust+vtracer，无“未定义函数”错误（验证通过后可能弹出帮助提示，需人工关闭）。
3. 执行 `(svg2dxf:hello)`：预期显示提示并弹出包含 `svg2dxf:first` 当前值或
   `<未设置>` 的对话框；该入口为模态弹窗，自动化测试中不要直接调用，仅人工确认。
4. 真机/MCP 验证须在新建临时文档中进行并在结束时关闭不保存；本包当前无实际文件转换，
   无需准备 SVG/图片样例，真实转换待实现后按扩展点补测试。
5. Python 侧当前仅能做 `py_compile` 语法检查；安装 `svgwrite`/`ezdxf` 后手动调用
   `svg_to_dxf` 不代表功能可用（见已知问题：Drawing 不能解析 SVG）。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：已在 PLAN.md 补充现状细化、
  已知问题（P1/P2）、扩展点与离线/手工测试说明；补齐菜单引用的 `svg2dxf:img2svg`
  占位入口、为 3 个函数补 docstring、修正 svg2dxf 依赖提示并给 `svg2dxf:hello` 的配置
  读取加 nil 兜底；README 同步补充现状与验证说明，无对外接口破坏。
