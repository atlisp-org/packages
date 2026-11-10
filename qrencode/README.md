# 二维码 / EAN-13 条形码生成

生成二维码与 EAN-13 条形码，并用多段线绘制到 DWG 中。二维码支持自定义绘制比例；EAN-13 为纯 LISP 实现，不依赖外部 exe。

## 菜单命令

| 菜单组 | 命令名称 | 调用函数 | 说明 |
|--------|----------|----------|------|
| 文本2 | 生成二维码 | `(qrencode:draw)` | 选择文本生成二维码 |
| 文本2 | 生成EAN-13条码 | `(qrencode:ean13)` | 输入 12/13 位数字，指定左下角生成条码 |

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `qrencode:draw` | 无 | 选择文本对象生成二维码 |
| `qrencode:mkpline` | `pt col scale` | 创建单个二维码方块 |
| `qrencode:qr-data` | `str` | 调用 exe 获取矩阵 |
| `qrencode:render` | `str pt` | 在 pt 绘制二维码，返回块参照 |
| `qrencode:make` | `str` | 交互：取点后生成 |
| `qrencode:ai-make` | `str pt` | **AI 入口**：无交互、不下载、不取点；返回块参照或 nil |
| `qrencode:ean13-encode` | `digits` | 12 位补校验位 / 13 位校验；返回 13 位字符串或 nil |
| `qrencode:ean13-bits` | `code` | 生成 95 位 0/1 串 |
| `qrencode:ean13-render` | `code pt module-h text-p` | 绘制条码块，返回块参照 |
| `qrencode:ai-ean13` | `digits pt [module-h] [text-p]` | **AI 入口**：无交互生成 EAN-13，返回块参照或 nil |
| `qrencode:ean13` | 无 | 交互：输入数字与左下角生成条码 |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `qrencode:scale` | 100 | 二维码绘制比例 |
| `qrencode:ean13-module` | 1.0 | EAN-13 模块尺寸（条高 = 60×模块） |

## AI 调用

```lisp
;; 在 (0 0) 绘制二维码，返回块参照 ename；exe 缺失时返回 nil 并 princ
(qrencode:ai-make "https://atlisp.cn" '(0 0))
```

`qrencode:ai-make` 不弹窗、不下载、不调用 `getpoint`，适合 MCP/Agent 调用。

```lisp
;; EAN-13：12 位自动补校验位，模块 2.0，显示数字
(qrencode:ai-ean13 "400638133393" '(0 0) 2.0 t)
;; 返回块参照 ename；总宽 = (95+18)×2.0，条高 = 120
```

## 依赖

- **base** - @lisp 基础包
- **QRencodeForLisp.exe** - 二维码生成工具（自动下载）

## 安装

```lisp
(@:package-install "qrencode")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `qrencode.lsp` | 二维码主程序源码 |
| `ean13.lsp` | EAN-13 条码编码/绘制（纯 LISP） |
| `pkg.lsp` | 包清单 |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.1.0
- **分类**: 图档管理
- **网站**: http://atlisp.cn
