# @lisp包验证工具

运行时包验证工具：括号匹配检查、未定义函数检测、重复定义检测、依赖检查等。

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-validate
```

或：
```lisp
(@:package-install "at-validate")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-validate.lsp` | |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.1.0

## 许可证

请查看源码获取许可信息

## 图审规则检查（check.lsp，2026-11-30）

| 函数/命令 | 参数 | 说明 |
|---|---|---|
| `at-validate:ai-dwg-check` | `rules` | 按规则检查全图，返回 `(code ename value expected)` 表 |
| `at-validate:dwg-check` / `C:DWGCHECK` | — | 按配置检查并打印前 20 条 |
