# at-xdata - @lisp 扩展数据管理

查看和修改 DWG 图元中的扩展数据（XData）。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 扩展数据管理 → 查询扩展数据 | `(at-xdata:browser)` | 依次浏览图元的扩展数据 |
| 扩展数据管理 → 配置过滤器 | `(at-xdata:set-filter)` | 设置扩展数据 APPID 过滤器 |

## AI 调用（无交互）

| 函数 | 说明 |
|---|---|
| `at-xdata:ai-get ent` | 读取全部扩展数据，返回 `((APPID . ((码 . 值) ...)) ...)` |
| `at-xdata:ai-set ent appid values` | 写入/追加扩展数据，返回写入后的结果；值可用 `(组码 . 值)` / `(组码 值)` 显式指定 1000/1040/1070/1071 并自动转换类型 |
| `at-xdata:ai-remove ent appid` | 删除指定 APPID，返回剩余数据 |
| `at-xdata:ai-remove-all ent` | 删除全部扩展数据，返回 T |
| `at-xdata:ai-appids ent` | 返回 APPID 字符串列表 |
| `at-xdata:ai-export-csv ents filename` | 导出扩展数据为 CSV；`ents` 可为 ename/选择集/ename 列表/nil（全图），`filename` 为 nil 时返回 CSV 字符串，否则写文件并返回路径 |
| `at-xdata:ai-export-json ents filename` | 导出扩展数据为 JSON 数组；参数与返回同 `ai-export-csv` |

`ai-set` 的 `values` 既支持原有的单值/值列表（按值类型自动推断组码），也支持显式组码对，例如：

```lisp
(at-xdata:ai-set ent "MYAPP" '((1070 . "42") (1071 . "70000") (1040 . "3.5") (1000 . "hi")))
```

转换按 DXF 组码进行：1000 转字符串、1040 转实数、1070 转 16 位短整数、1071 转 32 位长整数；超出范围或无法转换时返回 nil 且不修改图元。

## 配置项

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@xdata:filter` | `*` | 扩展数据过滤器，用于过滤不需要的 APPID |

## 函数

| 函数 | 说明 |
|------|------|
| `at-xdata:browser` | 弹出对话框依次显示所选图元的扩展数据，支持上一个/下一个/缩放操作 |
| `at-xdata:set-filter` | 扫描全图获取所有 APPID，让用户多选设置过滤器 |

## 使用说明

1. 执行 `查询扩展数据`，框选含有扩展数据的图元
2. 在对话框中可浏览每个图元的 APPID 和数据内容
3. 使用 `Prev`/`Next` 切换图元，`ZoomExt` 缩放到当前图元
4. 若未找到图元，可通过 `配置过滤器` 调整 APPID 过滤条件

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-xdata
```

或：

```
(@:package-install "at-xdata")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-xdata.lsp` | 主程序源码（浏览器对话框、过滤器配置） |
| `ai.lsp` | 无交互 AI 入口（读取/写入/删除扩展数据） |
| `export.lsp` | 扩展数据导出（CSV/JSON） |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.0.7
- 分类: Common
- 网站: http://atlisp.cn
