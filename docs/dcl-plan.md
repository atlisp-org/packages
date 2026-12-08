# 27 个原版 DCL 对话框：现状与落地方案

## 现状

原版贱人工具箱有 27 个 DCL 对话框（`y8`、`y33`、`y52_2`、`y229`、`y380`、`y504`、`y567`、`y350_2` 等）。
仓库目前只有 5 个 DCL 文件，且没有对应这 27 个布局：

```
at-structure/steel-panel.dcl
base/ctb.dcl
psk-tools/catelogExplor.dcl
psk-tools/dialogs.dcl
psk-tools/propertyedit.dcl
```

功能本身已通过菜单/命令行/AI 入口提供，缺的是「参数面板 + 预览 + 确认」体验。

## 为什么没有直接复刻

- 原版只保留了对话框名称/标题（见 `docs/jianren-toolbox-6.6-inventory.md`），**没有原始 DCL 布局资源**；
- DCL 是模态 UI，远程 MCP 无法自动点击/验证，必须人工在 CAD 中回归；
- 27 个对话框如果各写一套，会重复大量 list_box/edit_box/button 逻辑。

## 建议方案

1. 在 `base` 增加通用表单层：
   - `@dcl:form`：由字段描述表生成临时 DCL（text/edit/list/checkbox/button）；
   - `@dcl:pick-list`：选择列表（图层、块名、图幅、打印机等高频场景）；
   - `@dcl:confirm`：确认/预览。
2. 每个包放 `dcl/`，只维护布局差异与回调，不重复底层循环。
3. 优先复刻高频 8 个：
   - `y52_2` 批量修改、`y229` 递进布块、`y504` 长度选线、`y407` 圆转多边、
   - `y465` 多点注释、`y567` 铝板三视、`y380` 打印布局、`y350_2` 图层状态命名。
4. 每个对话框需要在 Windows CAD 中人工验收，不能只靠 lint。

## 当前状态

- 本轮完成：功能入口、菜单、AI 入口、参数化实现。
- 未完成：DCL 布局复刻（阻塞原因：缺原始布局 + 需人工 UI 验收）。
