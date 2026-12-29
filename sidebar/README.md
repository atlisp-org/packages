# 侧边栏

CAD 侧边栏屏幕菜单。自动生成 XML 菜单配置，支持 UTF-8 和 ANSI 编码。

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `sidebar:make-menu` | 无 | 生成 @lisp 屏幕菜单 XML 文件 |
| `sidebar:load` | 无 | 加载侧边栏 DLL 组件 |

## 依赖

- **base** - @lisp 基础包
- **CAD_ScreenMenu.dll** - 侧边栏 .NET 组件（闭源，需从发布包/完整安装副本获取）
- **unzip.exe** - 解压工具
- **iconv.exe** - 编码转换工具（ANSI 环境需要）

## 工作原理

1. 读取 @lisp 菜单注册信息
2. 生成 `Cmd_atlisp.xml` 屏幕菜单配置（`LISPSYS` > 0 直接写 UTF-8；否则先写 `Cmd_atlisp-ansi.xml` 再用 `iconv.exe` 转为 UTF-8）
3. 加载 `CAD_ScreenMenu.dll` 显示侧边栏
4. `Config.xml` 控制面板标题、停靠位置、自动折叠、尺寸、颜色、字体及多个 `PaletteSet`（`Cmd_atlisp.xml`、`Cmd_demo.xml`）

## 使用流程

1. 安装：`(@:package-install "sidebar")` 或命令行 `@I sidebar`。加载 `sidebar.lsp` 时会自动下载缺失的 `unzip.exe` / `iconv.exe` 并调用 `sidebar:load`。
2. 首次使用若缺少 `Config.xml` / `Cmd_atlisp.xml`，`sidebar:load` 会尝试从 `stable` 通道下载；离线环境请预先准备完整包目录。
3. 安装或卸载应用包后菜单会变化，执行 `(sidebar:make-menu)`（或侧边栏「更新菜单」）后点击弹出对话框的确定即可更新内容。
4. 需要调整侧边栏外观/停靠时，编辑包目录下的 `Config.xml` 后重新执行 `(sidebar:load)`（或重启 CAD）。
5. 显示/隐藏侧边栏可用「显示/隐藏切换」或 `togglescreenmenu`。

## 已知限制

更完整的 P1/P2 已知问题与扩展点见 `PLAN.md`，当前主要限制：

- `CAD_ScreenMenu.dll` 被 `.gitignore` 忽略，干净检出中不存在，`check_package_meta.py` 会报清单缺文件；安装后需确保 DLL 就位，否则 `netload` 无侧边栏且无友好提示。
- `Config.xml`、`Cmd_atlisp.xml`、`Cmd_demo.xml` 未列入 `pkg.lsp` 的 `:FILES`，且 `atlisp_icons` / `demo_icons` 图标资源不在仓库中，离线安装或 Demo 面板可能缺文件。
- 加载即联网下载并 `netload`，无 `*error*` 保护；`netload` 异常时 `cmdecho` 可能保持为 0。
- ANSI 环境固定按 GB2312 转码且通过后台 `shell-bg` 调用 `iconv`，非 GB2312 代码页可能乱码，转码与打开设置框存在竞态。
- `sidebar:make-menu` 仅对命令中的双引号做转义，菜单名/分组名中的 `&`、`<`、`>` 未转义；会覆盖包目录下的 `Cmd_atlisp.xml` 且无备份。
- 仅支持一层菜单组，未处理图标/快捷键/文字颜色等可选属性。
- 仅支持 Windows 下可 `netload` .NET 组件的 CAD 宿主，版本兼容性未验证；暂无 AI 无交互入口。

## 测试与验证

- 静态检查（0 error 为底线）：
  ```bash
  node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file sidebar/sidebar.lsp --only-errors
  node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file sidebar/pkg.lsp --only-errors
  git -c core.whitespace=cr-at-eol diff --check
  ```
- 包审计：`python3 scripts/audit_packages.py`；注册中心/work queue/合规/基准校验命令见 `PLAN.md`。
- CAD 手工测试请新建临时图纸并关闭且不保存：备份 `Cmd_atlisp.xml` 后验证更新菜单、UTF-8/ANSI 两种编码分支、侧边栏加载与 `Config.xml` 配置生效，具体步骤与预期见 `PLAN.md` 的「测试说明」。
- 本包暂无自动化测试文件；XML 生成与转码逻辑回归需在 CAD 临时图纸中进行。

## 安装

```lisp
(@:package-install "sidebar")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `sidebar.lsp` | 主程序源码 |
| `CAD_ScreenMenu.dll` | 侧边栏 .NET 组件（不随源码仓库提供） |
| `Config.xml` | 侧边栏外观与面板配置 |
| `Cmd_atlisp.xml` / `Cmd_demo.xml` | 屏幕菜单 XML 配置 |
| `pkg.lsp` | 包清单 |
| `PLAN.md` | 已知问题、扩展点与测试说明 |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.0.15
- **分类**: Common
- **网站**: http://atlisp.cn
