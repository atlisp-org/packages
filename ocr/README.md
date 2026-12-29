# ocr - 视口文字识别

识别 CAD 视口中的文字，基于 OCR 服务。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| ocr > 识别文字 | `(ocr:viewport)` | 识别当前视口中的文字 |

## 源文件

| 文件 | 说明 |
|------|------|
| `ocr.lsp` | 主程序，导出视口为 BMP 并调用 OCR 服务；提供 JSON 转义/请求构造/服务地址读取纯函数 |
| `routes.py` | Python OCR 蓝图路由服务（Blueprint 路由 `/ocr`，按 `/ocr` 前缀挂载） |
| `ocr.py` | Python 独立 Flask 服务（路由 `/api/ocr`，另含 `/api/json*` 示例接口） |
| `test.lsp` | 纯逻辑自测（不随包安装，需手工加载） |

## 依赖

- `base`
- 需要本地运行 OCR Python 服务（默认 `http://localhost:5000/ocr/ocr`）
- Python 依赖 `flask`、`easyocr`（首次运行需下载模型）

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `ocr:service-url` | `http://localhost:5000/ocr/ocr` | OCR 服务完整地址；置空或设为 nil 时回退默认值 |

示例：

```lisp
(@:set-config 'ocr:service-url "http://192.168.1.50:5000/ocr/ocr")
```

> `ocr:first` 是模板遗留的占位配置项，保留以兼容旧配置，当前功能未使用。

## 使用说明

1. 确保 OCR Python 服务已启动（`routes.py` 需按 `/ocr` 前缀注册蓝图；直接运行
   `ocr.py` 时路由为 `/api/ocr`，需把 `ocr:service-url` 改为对应地址）
2. 在 CAD 中选择要识别的对象
3. 程序将选区导出为 BMP 并发送到 OCR 服务
4. 识别结果（EasyOCR 原始列表字符串，含文字、置信度与边框坐标）打印在命令行并作为返回值返回

## 已知问题与扩展点

详见 [PLAN.md](PLAN.md)。主要包括：

- 服务路由不统一：LISP 默认 `/ocr/ocr`，`ocr.py` 独立运行是 `/api/ocr`；
- EasyOCR 在 Python 模块导入时加载模型与语言/GPU 配置，离线或缺模型会阻塞/失败；
- 仅交互选择（`vla-SelectOnScreen`），临时 BMP 固定为 `tmp/ocr.BMP`，无 AI 无交互入口；
- 缺少错误处理/清理与结果结构化，识别结果仅打印原始字符串，未写回图纸；
- 扩展方向：无交互/AI 入口、JSON 结果解析与文本回图、配置化超时/语言/临时目录、服务合并与健康检查。

## 测试说明

- 静态检查（要求 0 error）：
  ```sh
  node ../atlisp-lint/bin/atlisp-lint --file ocr/ocr.lsp --only-errors
  node ../atlisp-lint/bin/atlisp-lint --file ocr/test.lsp --only-errors
  python3 -m py_compile ocr/ocr.py ocr/routes.py
  ```
- 纯逻辑自测（CAD 中加载包后执行）：
  ```lisp
  (load "ocr/test.lsp")
  (ocr:test-run)
  ```
  返回 `T` 表示全部通过；覆盖 JSON 转义、请求体构造与 `ocr:service-url` 回退，
  测试前后自动保存恢复该配置。
- 交互与 Python 服务验证步骤见 [PLAN.md](PLAN.md)「测试说明」。

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.1
- **分类**: Common
- **开源**: 否
