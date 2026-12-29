# PDF 处理工具

基于 pdftk free 的 PDF 处理工具。用于 PDF 合并、拆分、加密、解密、加水印、戳记等操作。

## 菜单命令

| 菜单组 | 命令名称 | 调用函数 | 说明 |
|--------|----------|----------|------|
| PDF相关 | PDF设置 | `(pdftk:setup)` | 配置戳记和水印文件路径 |
| PDF相关 | 合并PDF | `(pdftk:menu-merge)` | 合并文件夹下所有 PDF |
| PDF相关 | 有序合并PDF | `(pdftk:menu-merge-files)` | 逐个选文件、按选择顺序合并 |
| PDF相关 | 按页提取PDF | `(pdftk:menu-extract)` | 按页码范围提取为新 PDF |
| PDF相关 | 旋转PDF页面 | `(pdftk:menu-rotate)` | 按页旋转 90/180/270 |
| PDF相关 | 拆分PDF | `(pdftk:menu-burst)` | 拆分 PDF 为单页文件 |
| PDF相关 | PDF加戳记 | `(pdftk:menu-stamp)` | 给 PDF 加戳记 |
| PDF相关 | 批量加戳记 | `(pdftk:menu-batch-stamp)` | 批量加戳记 |
| PDF相关 | PDF加水印 | `(pdftk:menu-background)` | 给 PDF 加水印 |
| PDF相关 | 批量加水印 | `(pdftk:menu-batch-background)` | 批量加水印 |
| PDF相关 | 解密PDF | `(pdftk:menu-decrypt)` | 去除 PDF 所有者密码 |
| PDF相关 | 加密PDF | `(pdftk:menu-encrypt)` | 设置 PDF 密码和权限 |

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `pdftk:setup` | 无 | 打开配置对话框 |
| `pdftk:download` | 无 | 下载 pdftk.exe 和相关文件 |
| `pdftk:menu-merge` | 无 | 合并 PDF 菜单入口 |
| `pdftk:merge` | `folder` | 合并指定文件夹下所有 PDF |
| `pdftk:merge-files` | `files out-file` | 按给定顺序合并 PDF；`out-file` 可 nil |
| `pdftk:extract` | `pdf pages out-file` | 按页码范围提取；`pages` 如 `1-3,5,8-end` |
| `pdftk:rotate` | `pdf pages angle out-file` | 按页旋转；`angle` 只接受 90/180/270 |
| `pdftk:page-spec-p` | `spec` | 页码范围白名单校验（防命令注入） |
| `pdftk:menu-merge-files` / `menu-extract` / `menu-rotate` | 无 | 对应菜单入口 |
| `pdftk:menu-burst` | 无 | 拆分 PDF 菜单入口 |
| `pdftk:burst` | `pdf-filename` | 拆分 PDF 为单页 |
| `pdftk:menu-encrypt` | 无 | 加密 PDF 菜单入口 |
| `pdftk:encrypt` | `filename owner-pw user-pw permissions` | 加密 PDF |
| `pdftk:menu-decrypt` | 无 | 解密 PDF 菜单入口 |
| `pdftk:decrypt` | `filename owner-pw` | 解密 PDF |
| `pdftk:menu-stamp` | 无 | 加戳记菜单入口 |
| `pdftk:stamp` | `filename` | 给 PDF 加戳记，返回输出路径 |
| `pdftk:stamp-to` | `filename out-file` | 同步加戳记并等待输出（120s 超时） |
| `pdftk:menu-batch-stamp` | 无 | 批量加戳记入口（汇总成功/失败） |
| `pdftk:ai-batch-stamp` | `folder` | AI 入口：批量加戳记，返回成功/失败清单 |
| `pdftk:menu-background` | 无 | 加水印菜单入口 |
| `pdftk:background` | `filename` | 给 PDF 加水印 |
| `pdftk:menu-batch-background` | 无 | 批量加水印入口 |

## AI 调用（无交互）

```lisp
(pdftk:rotate "D:/a.pdf" "1-3,5" 90 nil)      ; → D:/a-rot90.pdf
(pdftk:extract "D:/a.pdf" "2-4" nil)          ; → D:/a-pages.pdf
(pdftk:merge-files '("D:/a.pdf" "D:/c.pdf" "D:/b.pdf") nil)
(pdftk:ai-batch-stamp "D:/PDF")               ; → ((成功...) (失败 (文件 . 原因)...))
```

- 页码只允许数字、`-`、`,` 与 `end`；空格、引号、`; & | > < % $` 等一律拒绝，不会拼进命令行。
- 输出重名自动追加 `-1`、`-2`，不覆盖原文件（`stamp-to` 会先删旧输出再生成，避免 pdftk 交互询问）。
- 批量戳记跳过 `*-stamp.pdf`、`*-background.pdf`，并按 120 秒/文件同步等待。

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `pdftk:stamp` | D:\Design\standard\stamp.pdf | 戳记 PDF 文件路径 |
| `pdftk:background` | D:\Design\standard\background.pdf | 水印 PDF 文件路径 |
| `pdftk:pre-folder` | D:\ | 最后一次操作的文件夹位置 |

## 加密权限选项

| 权限名称 | 说明 |
|----------|------|
| Printing | 高质量打印 |
| DegradedPrinting | 低质量打印 |
| ModifyContents | 编辑内容 |
| Assembly | 组装 |
| CopyContents | 复制内容 |
| ScreenReaders | 屏幕阅读器 |
| ModifyAnnotations | 编辑注释 |
| FillIn | 填充 |
| AllFeatures | 以上所有 |

## 依赖

- **base** - @lisp 基础包
- **pdftk.exe** - PDF 处理工具（自动下载）
- **iconv.exe** - 编码转换工具

## 安装

```lisp
(@:package-install "pdftk")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pdftk.lsp` | 主程序源码 |
| `background.pdf` | 默认水印模板 |
| `stamp.pdf` | 默认戳记模板 |
| `pkg.lsp` | 包清单 |

## 测试说明

详细步骤与已知问题/扩展点见 [`PLAN.md`](PLAN.md)。

1. **静态检查**：`node ../atlisp-lint/bin/atlisp-lint --file pdftk/pdftk.lsp --only-errors`
   及 `git -c core.whitespace=cr-at-eol diff --check`。
2. **纯逻辑自测**（加载包即可，无需 `pdftk.exe`）：校验 `(pdftk:page-spec-p "1-3,5,8-end")` → `T`、
   `(pdftk:page-spec-p "1; shutdown")` → `nil`、`(pdftk:spec-plus-dir "1-3,5" "east")` → `"1-3east 5east"`、
   `(pdftk:ends-with "A.PDF" ".pdf")` → `T`、`(pdftk:pdf-path-p "D:/out.txt")` → `nil`。
3. **真机冒烟**（Windows，临时目录）：确保 `(pdftk:tools-ok)` 返回 `T`，用样例 PDF 副本依次验证
   `pdftk:stamp-to`、`pdftk:rotate`、`pdftk:extract`、`pdftk:merge-files` 与 `pdftk:ai-batch-stamp`，
   核对输出存在且非空、页数正确；测试后清理临时文件并恢复 `pdftk:stamp` / `pdftk:background` / `pdftk:pre-folder` 配置。

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.2.11
- **分类**: 图档管理
- **网站**: http://atlisp.cn
