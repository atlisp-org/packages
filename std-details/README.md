# std-details — 室外标准节点图库（@lisp）

自动生成的自包含标准节点库，配套 `~/室外/标准图库/`。

## 命令
- `STDLIB`：列出全部节点
- `STDSEARCH`：按 ID / 名称 / 类别 / 标签搜索
- `STDINFO`：查看节点参数、说明、工程量规则
- `STDINSERT`：输入节点 ID、插入点、比例（默认 1.0）插入标准节点

节点几何按 1:1（mm）绘制，图层以 `STD-` 开头，文字样式 `HZ`（txt.shx + gbcbig.shx）。
加载：`APPLOAD` 依次加载 `std-details.lsp`、`std-catalog.lsp`、`std-geometry.lsp`，或通过 @lisp 包管理器安装本包。

> 候选标准节点，正式施工前须项目专业负责人按现行规范及地方要求复核。
