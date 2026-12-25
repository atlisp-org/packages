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

## 元数据 / 审核状态（std-meta.lsp，0.2.0）

| 能力 | 入口 | 说明 |
|---|---|---|
| 节点元数据 | `(std:meta-get id)` | 返回节点信息 + status/version/source/reviewed_by/reviewed_at/note |
| 设置审核状态 | `(std:meta-set id "status" "reviewed")` | status 支持 candidate/reviewed/approved；切到 reviewed/approved 自动补时间 |
| 检索（无交互） | `(std:ai-search "铺装" opts)` | opts 支持 `status` / `limit`，返回元数据 alist 列表 |
| 导出目录 | `(std:export-catalog path opts)` | 按扩展名导出 CSV/JSON；`std:ai-export-review path` 导出审核清单 |

示例：

```lisp
(std:ai-search "透水" '(("status" . "candidate") ("limit" . 10)))
(std:meta-set "PAV-TPZ-PED-001" "status" "reviewed")
(std:export-catalog "/tmp/std-catalog.json" nil)
```

> 标准节点元数据是候选/审核记录，不替代项目专业负责人按现行规范复核。
