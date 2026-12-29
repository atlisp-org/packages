# lpsidemenu - LP 侧边栏

海角天涯的 .NET 侧边栏，支持自定义和 20 个菜单标签（AutoCAD 2013-2026 /
中望 / 浩辰）。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| LP侧边栏 > 设置侧栏 | `(lpsidemenu:setup)` | 打开侧栏配置对话框 |
| LP侧边栏 > 加载侧栏 | `(lpsidemenu:load)` | 按宿主 CAD 加载对应 .NET 侧边栏 DLL |
| LP侧边栏 > 生成菜单 | `(lpsidemenu:make-menu)` | 生成 `@lisp.ini` 菜单配置并重写 `Setting.ini` |

## 使用流程

1. 安装本包（`@I lpsidemenu`），确认包目录包含 3 个 `.dll` 与 `Setting.ini`。
2. 执行 `(lpsidemenu:setup)` 打开配置对话框调整标题、颜色、宽度等。
3. 执行 `(lpsidemenu:make-menu)` 生成/刷新包目录下的 `@lisp.ini` 与
   `Setting.ini`；`@lisp.ini` 来自当前 @lisp 菜单（`[菜单组]` 下
   `菜单项=命令`）。包目录中除 `Setting.ini`、`@lisp.ini` 之外的 `.ini`
   文件名会被写成 `Setting.ini` 的 `Title1..TitleN`（最多 20 组）作为附加
   菜单来源。
4. 执行 `(lpsidemenu:load)` 加载侧边栏，此时会按宿主调用
   `netload`：AutoCAD 加载 `lpsidemenu2013.dll`，中望加载
   `lpZWsidemenu2013.dll`，浩辰加载 `lpGSsidemenu2013.dll`。

> 注意：当前 `make-menu` 会用内置默认值整文件重写 `Setting.ini`，不会保留
> 手工修改，也不会把全部 `@:define-config` 配置写入 ini；执行前请备份。
> `Setting.ini` 为历史 GBK/ANSI 编码，`netload` 需 Windows 与受信任路径
> （`SECURELOAD`）。`lpsidemenu:about` 目前为空实现且未注册菜单。

## 配置项

`lpsidemenu.lsp` 通过 `@:define-config` 定义了以下配置；`Setting.ini` 中
对应键（`Isaddlp`、`Width`、`Textcolor*`、`Textbackcolor*`、`Title` 等）
目前由 `make-menu` 以默认值写入（已知问题，详见 `PLAN.md`）。

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `lpsidemenu:width` | 120 | 面板宽度 |
| `lpsidemenu:isaddlp` | 1 | 是否加载LP菜单 (1加载, 0不加载) |
| `lpsidemenu:menugroup-color` | White | 菜单组文字颜色 |
| `lpsidemenu:menuitem-color` | White | 菜单项文字颜色 |
| `lpsidemenu:menuitem-bgcolor` | LightSlateGray | 菜单项背景颜色 |
| `lpsidemenu:menuitem-hovercolor` | Black | 鼠标悬停时文字颜色 |
| `lpsidemenu:menuitem-hoverbgcolor` | LightGreen | 鼠标悬停时背景颜色 |
| `lpsidemenu:title` | @lisp侧边栏 | 选项板标题 |

## 源文件

| 文件 | 说明 |
|------|------|
| `lpsidemenu.lsp` | 主程序：配置声明、菜单注册、load/setup/about/make-menu |
| `pkg.lsp` | 包清单（名称、版本、依赖、文件列表） |
| `lpsidemenu2013.dll` | AutoCAD 版 .NET 侧边栏 DLL（闭源，约 258 KB） |
| `lpZWsidemenu2013.dll` | 中望 CAD 版侧边栏 DLL（闭源，约 252 KB） |
| `lpGSsidemenu2013.dll` | 浩辰 CAD 版侧边栏 DLL（闭源，约 252 KB） |
| `Setting.ini` | 侧边栏配置（历史 GBK/ANSI 编码） |
| `README.md` / `PLAN.md` | 说明文档与已知问题/扩展点/测试说明 |
| `readme.org` | 宣传文案 |

> 3 个 DLL 被仓库根 `.gitignore` 的 `*.dll` 忽略，干净 clone / 工作树中
> 不会包含它们，需通过完整安装包或发布渠道获取。`@lisp.ini` 由
> `make-menu` 运行时生成，不在版本库中。

## 依赖

- `base`

## 已知限制

- 3 个 DLL 为闭源二进制且不受 Git 跟踪，干净检出无法直接完成
  `check_package_meta.py` 的 `:FILES` 检查。
- `make-menu` 当前覆盖 `Setting.ini`、忽略大部分配置项，且中文写入依赖
  系统代码页；执行前请备份自定义配置。
- `load` 无错误提示与返回值，依赖 CAD `netload` / `SECURELOAD` 设置；
  重复加载或 DLL 缺失时表现需在真机确认。
- 无 AI 无交互入口、无自动化测试；更多问题与扩展建议见 `PLAN.md`。

## 测试说明

- 静态检查：
  `node ../atlisp-lint/bin/atlisp-lint --file lpsidemenu/lpsidemenu.lsp --only-errors`
  与 `node ../atlisp-lint/bin/atlisp-lint --file lpsidemenu/pkg.lsp --only-errors`
  （0 error 为底线）；并运行 `python3 scripts/audit_packages.py`、
  `python3 scripts/gen_capability_registry.py --check`、
  `python3 scripts/gen_ai_work_queue.py --check`、
  `python3 scripts/gen_compliance_rules.py --check`、
  `python3 scripts/eval_drawings.py --validate-only` 与
  `git -c core.whitespace=cr-at-eol diff --check`。
- CAD 手工验证：在临时图纸（不要用用户当前图纸）安装后确认菜单出现，
  依次测试配置对话框、`make-menu` 生成内容、`load` 加载对应 DLL，并在
  测试后关闭图纸且不保存；详细步骤与边界用例见 `PLAN.md`「测试说明」。

## 安装

在 CAD 命令行执行：
```
@I lpsidemenu
```

## 信息

- **作者**: 海角天涯 (vitalgg@gmail.com)
- **版本**: 0.0.13
- **分类**: Common
- **开源**: 否
