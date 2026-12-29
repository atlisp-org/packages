# block-view - BlockView 块预览

块预览工具，通过 OpenDCL 对话框可视化浏览并插入当前图纸中的图块，以及浏览
指定目录中的 DWG 图档并作为图块插入。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| Block > BlockView | `C:BlockView` | 打开图块预览/插入对话框 |

## 命令行入口

| 命令 | 说明 |
|------|------|
| `C:BlockView` | 图块库对话框：分页预览实名/匿名图块，可设置 X/Y 比例、等比例、分解后插入；点「浏览档案」进入图档库 |
| `C:DwgVIew` | 图档库对话框：浏览当前图纸目录及子目录中的 DWG，显示大小/修改日期，可预览并插入为图块，支持快速路径（QuickPath） |

> 源码注释中提到的 `BV` / `DV` 只是 PGP 精简命令建议，包内未定义；如需要可在
> CAD 的 PGP 文件中自行添加别名。

## 使用说明

1. 执行 `BlockView` 打开图块对话框，左侧列表显示当前图纸中的图块（按每页
   30 个分页）；可切换「实名图块 / 匿名图块」分类。
2. 选中图块后可设置 X 比例、Y 比例，点「等比例」同步 Y 比例；勾选「分解」
   时以 `*块名` 方式插入并炸开，Y 比例控件会被禁用。
3. 点「插入」后按命令行提示指定插入点；匿名块插入后还会提示旋转角度。
4. 点「浏览档案」或执行 `DwgView` 进入图档库：列出当前图纸目录下的文件夹和
   `.dwg` 文件（每页 16 个），双击缩略图/条目或点插入按钮后指定插入点。
5. 图档库的快速路径（QuickPath）用于保存常用目录；路径保存在包目录下的
   `QuickPath.txt`（当前未随包提供，首次打开可能报错，见已知问题）。

## 源文件

| 文件 | 说明 |
|------|------|
| `block-view.lsp` | 包入口，仅注册菜单项 `Block > BlockView` |
| `BlockView.lsp` | 主程序（简体中文），OpenDCL 图块/图档预览与插入 |
| `BlockView.odcl` | OpenDCL 对话框定义资源（二进制，请勿按文本编辑） |
| `BlockView-cn.lsp` | 历史繁体中文副本，**未列入 `pkg.lsp :FILES`，不随包安装** |
| `pkg.lsp` | 包清单（`:FILES "block-view" "BlockView" "BlockView.odcl"`） |

## 依赖

- `opendcl`（必需）
- 主程序使用 `@:*prefix*` 定位 `packages\block-view\BlockView.odcl`

## 配置

无配置项。QuickPath 历史路径保存在 `packages\block-view\QuickPath.txt`。

## 安装

在 CAD 命令行执行：
```
@I block-view
```
或：
```lisp
(@:package-install "block-view")
```

## 注意事项与已知问题

详见 `PLAN.md` 的「已知问题」「扩展点」「测试说明」。要点：

- **依赖 OpenDCL 且面向 AutoCAD/Windows**：对话框资源路径、目录回溯与
  QuickPath 路径均按 Windows 反斜杠写死；仅声明依赖 `opendcl`。OpenDCL 未加载
  时命令只会提示「这个版本 AutoCad 不支援 BlockView 功能」。
- **首次打开 QuickPath 可能报错**：`QuickPath.txt` 不在包清单中，全新安装后
  `BlockView:Read_Path` 打开不存在的文件会得到 `nil` 文件句柄并报参数错误；
  写入也未检查 `open` 结果，且把用户数据写进包安装目录。
- **全部为模态交互入口**：没有 `block-view:ai-*` 无交互函数，MCP/脚本调用会
  等待对话框或 `getpoint` 输入直至超时；当前只适合人工在 CAD 界面使用。
- **`CMDECHO` 未按原值恢复且缺异常保护**：插入前设为 0、结束后固定恢复为 1，
  出错或按 ESC 时可能停留；插入过程也未做 `UNDO` 分组。
- **存在未登记繁体副本 `BlockView-cn.lsp`**：与主程序重复定义 156+ 个命令/
  事件函数，不随包安装但可能造成审计警告或手工加载覆盖。
- **交互细节待完善**：图块双击预览的表单名疑似不一致、页码文案顺序相反、
  重复点选同一分类会清掉当前选择、DwgView 列表缺少搜索/过滤与异常目录提示。
- **无自动化测试**：包内没有 `test.lsp`，只能做静态检查和临时图纸实测。

## 测试说明

- 静态检查（0 error 为底线）：
  `node ../atlisp-lint/bin/atlisp-lint --file block-view/BlockView.lsp --only-errors`
  （以及 `block-view/block-view.lsp`、`BlockView-cn.lsp`、`pkg.lsp`）。
- 元数据/生成物一致性：
  `python3 scripts/check_package_meta.py block-view`、
  `python3 scripts/audit_packages.py`、
  `python3 scripts/gen_capability_registry.py --check`、
  `python3 scripts/gen_ai_work_queue.py --check`。
- 已知审计警告：`156 latent duplicate defun(s)` 与 unlisted
  `BlockView-cn.lsp`；空白检查：
  `git -c core.whitespace=cr-at-eol diff --check`。
- CAD 实测：新建临时文档（不要改用户图纸），准备普通块/匿名块及多个 DWG，
  分别验证 BlockView/DwgView 的列表分页、分类切换、比例/分解插入、预览、
  翻页、目录切换、QuickPath 首次使用与 ESC 取消等场景；更多步骤、边界用例与
  MCP 纯逻辑检查片段见 `PLAN.md` 的「测试说明」。

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.8
- **分类**: 图块相关
- **开源**: 否
