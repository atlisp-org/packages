# ocr PLAN

> 分层：lab
> 功能：选择 CAD 视口/对象导出为 BMP，调用本地 Python OCR 服务（EasyOCR）识别其中文字并在命令行返回结果。
> 本文件由 2026-12-08 架构盘点生成，2026-12-29 按源码补充已知问题、扩展点与测试说明。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.1。
- 包内 `.lsp`：2 个（`ocr.lsp` 主程序、`test.lsp` 纯逻辑自测，后者不加入 `:FILES`），
  公开函数：`ocr:json-escape`（JSON 字符串转义）、`ocr:make-request`（构造请求体）、
  `ocr:service-url`（读取服务地址，空配置回退默认值）、`ocr:viewport`（交互识别入口）；
  AI 入口 0 个。
- Python 侧：`routes.py`（Flask Blueprint，路由 `/ocr`，需宿主应用按 `/ocr` 前缀注册）、
  `ocr.py`（独立 Flask 应用，路由 `/api/ocr`、`/api/json*`，`debug=True`）。
- 菜单：`(@:add-menu "ocr" "识别文字" "(ocr:viewport)")`；无 `C:` 快捷命令。
- 配置项：`ocr:service-url`（OCR 服务完整地址，默认 `http://localhost:5000/ocr/ocr`）；
  `ocr:first` 为 dev-tools 自动创建的占位配置项，保留以兼容旧配置但当前未被业务使用。
- 依赖：`base`（内核 `@:get-config` / `@:postjson` / `@::prompt` / `@::path-unix-format` /
  `@::timestamp`）；Python 依赖 `flask`、`easyocr`（首次运行需下载模型）。
- 分层：lab；PLAN 覆盖要求：最小。

## 已知问题

> 以下来自对 `ocr.lsp`、`ocr.py`、`routes.py`、`README.md` 的静态核对；标注“待真机确认”的
> 项依赖 CAD 与本地 OCR 服务实际运行，修复前按「测试说明」手工确认。

### P1

- **Python 服务路由与 LISP 调用不一致**：`ocr.lsp` 默认 POST 到 `/ocr/ocr`；
  `routes.py` 的 Blueprint 路由为 `/ocr`，只有宿主应用把 Blueprint 以 `url_prefix="/ocr"`
  注册后才得到 `/ocr/ocr`；直接运行 `ocr.py` 暴露的却是 `/api/ocr`，按 `python ocr.py`
  启动服务时菜单命令会 404。需统一入口或把 `ocr.py` 路由改为 `/ocr/ocr`（并保留兼容别名）。
- **服务启动即加载 EasyOCR 模型**：`ocr.py` 与 `routes.py` 在模块导入时调用
  `easyocr.Reader(lang_list=['ch_sim','en'], gpu=False, download_enabled=True)`，
  无网络/无模型缓存时导入即失败或长时间阻塞；语言、GPU 开关均硬编码，无法配置。
  两个文件重复初始化同一份 Reader，同时加载还会占双份内存。
- **仅支持交互选择，无 AI/脚本入口**：`ocr:viewport` 内部 `vla-SelectOnScreen` 等待用户
  框选，且导出路径写死为 `@::*prefix*` 下的 `tmp/ocr.BMP`；MCP/脚本无法无交互调用，
  并发调用会互相覆盖同一临时文件。尚未提供接受文件路径的无交互函数。
- **缺少错误处理与清理**：`sset` 创建后若 `vla-SelectOnScreen` 被 Esc 取消、`vla-export`
  失败或 `@::postjson` 超时/返回 nil，都会直接报错或留下未删除的选择集 `TEST_OCR1*` 与
  临时 BMP；未使用 `*error*` / `UNDO` 保护。`@::postjson` 的超时与失败形态依赖内核实现。
- **识别结果未解析为结构数据**：Python 端 `return str(result)` 返回 Python 列表 repr
  （包含框坐标、文字、置信度），不是标准 JSON；LISP 端仅 `princ` 打印原始字符串并原样
  返回，没有拆分文本、过滤低置信度或写回图纸。Python 端 `data['filepath']` 缺键/请求体
  非 JSON 时返回 500，没有参数校验和错误码。
- **BMP 导出依赖 CAD 版本能力（待真机确认）**：`vla-export` 在部分 CAD/ZWCAD/GStarCAD
  上可能不可用或参数行为不同；导出的是所选对象范围还是视口范围取决于导出实现，与非
  “视口”命名可能不符，且位图清晰度受 CAD 导出分辨率限制，影响小字识别率。

### P2

- **占位配置项冗余**：`ocr:first` 为模板遗留配置，说明文字仍为默认占位文案，与 OCR
  功能无关；保留兼容但不应在文档中当作有效配置。
- **Python 侧重复代码与调试模式**：`ocr.py` 与 `routes.py` 的 OCR 路由/Reader 初始化
  完全重复；`ocr.py` 以 `debug=True` 运行，且 `global jsonobj` 的 `/api/json*` 接口与
  OCR 业务无关，缺少 CORS/鉴权，仅适合本机实验用途。
- **临时路径与文件格式硬编码**：导出固定为 `tmp/ocr.BMP`，未检查 `tmp` 目录是否存在；
  路径经 `@::path-unix-format` 转成正斜杠传给 Python，跨平台基本可用，但含空格/中文路径
  仅通过简单 JSON 转义处理，未做 URL/编码测试。
- **无版本/健康检查**：没有检测 OCR 服务是否在线、EasyOCR 模型是否已下载的提示；
  出错时只有内核/Flask 原始错误，用户难以定位是服务未启动还是模型缺失。
- **缺少自动化测试**：本次新增的 `test.lsp` 仅覆盖纯 LISP 逻辑（JSON 转义、请求体、
  服务地址回退），Python 路由与真实 OCR 识别需按「测试说明」手工验证。

## 扩展点

- **P1 无交互/AI 入口**：新增 `ocr:ai-recognize (filepath)`（输入 BMP 路径，返回原始结果
  或解析后的 `((x y w h text conf) ...)` 列表，失败返回 nil 且只 `princ` 提示，不弹窗），
  以及 `ocr:ai-export-selection (ss)` 之类的纯导出函数；按 AGENTS.md「AI 调用约定」
  补 docstring（说明、返回值、示例）并加入 README `## AI 调用` 表。
- **P1 结果 JSON 化与文本回图**：Python 端改为 `jsonify` 返回
  `{"ok":true,"items":[{"text":...,"conf":...,"box":[[x,y],...]}]}`；LISP 端解析后
  提供可选在指定点写入 `TEXT/MTEXT` 的能力，按置信度阈值过滤。
- **P1 配置化**：已新增 `ocr:service-url`；可继续把超时、语言列表、GPU 开关、临时目录、
  最低置信度提取为配置项（默认值保持现有行为），并在 Python 端从环境变量/配置读取。
- **P2 截图/导出替代方案**：用 `ssget`/窗口选择或后台渲染替代 `vla-SelectOnScreen`；
  尝试按范围调用显式截图/打印到图像，提高分辨率并支持整视口；临时文件使用唯一名
  （时间戳/进程号）并在结束时清理。
- **P2 服务统一与健壮性**：合并 `ocr.py` 与 `routes.py` 为单一 Flask 应用（保留
  `/ocr/ocr` 与 `/api/ocr` 兼容别名），延迟初始化 Reader、关闭 debug、补 `/health`
  健康检查和错误返回；可选预下载模型或离线模型路径配置。
- **P2 扩展识别类型**：支持多语言（英文/日文等）切换，支持表格/尺寸标注识别后结构化，
  或对接其他 OCR 引擎（PaddleOCR/Tesseract）适配层。
- **P2 扩展测试**：在 `test.lsp` 增加结果解析纯函数测试；Python 侧用 mock reader
  测试路由参数校验与 JSON 结构，避免测试时依赖模型下载。

## 测试说明

- **静态检查**（离线，每次改动必做）：
  ```sh
  node ../atlisp-lint/bin/atlisp-lint --file ocr/ocr.lsp --only-errors
  node ../atlisp-lint/bin/atlisp-lint --file ocr/test.lsp --only-errors
  python3 -m py_compile ocr/ocr.py ocr/routes.py
  ```
  要求 `.lsp` 为 0 error；`py_compile` 只做语法检查，不导入 `easyocr`。
- **纯逻辑自测**（CAD 中先安装/加载 `ocr` 包）：
  ```lisp
  (load "ocr/test.lsp")
  (ocr:test-run)
  ```
  `test.lsp` 覆盖 `ocr:json-escape`（反斜杠、双引号、混合、非字符串）、
  `ocr:make-request`（普通/Windows 路径、nil 空串）、`ocr:service-url`（自定义地址、
  空串回退默认值，nil 同样回退），运行前保存并恢复 `ocr:service-url` 配置；返回 `T`
  表示全部通过。
- **Python 服务手工验证**（本机，需已安装 `flask` / `easyocr` 且模型可用）：
  1. 以蓝图为宿主应用挂载 `routes.py`（`app.register_blueprint(ocr_bp, url_prefix="/ocr")`）
     或按已知问题统一入口后启动，确认服务监听 `localhost:5000`；
  2. 用任意含中文/英文的 BMP 测试请求：
     ```sh
     curl -s -X POST http://localhost:5000/ocr/ocr \
       -H 'Content-Type: application/json' \
       -d '{"filepath":"/绝对路径/test.BMP"}'
     ```
     预期返回包含识别文字与置信度的 EasyOCR 结果；注意当前 `ocr.py` 单独运行时路径为
     `/api/ocr`（见已知问题）。
- **CAD 交互实测**（CAD 真机，新建临时图纸，勿改用户当前图纸）：
  1. 启动 OCR 服务（`ocr:service-url` 可通过 `(@:set-config 'ocr:service-url "http://...")` 调整）；
  2. 新建图纸，绘制若干含中英文文字的 `TEXT/MTEXT`；
  3. 执行菜单 `ocr > 识别文字` 或 `(ocr:viewport)`，框选文字区域，确认生成临时 BMP、
     命令行打印 OCR 结果、选择集 `TEST_OCR1*` 被删除；
  4. 取消选择、停掉服务、传错路径各测一次，记录当前报错/残留表现并对照「已知问题」。

## 待办

- [x] ✅ P2 补充本包的已知问题、扩展点与测试说明（2026-12-29 完成：补充上述三节；
  新增 `ocr:json-escape` / `ocr:make-request` / `ocr:service-url` 纯函数与 `ocr:service-url`
  配置项（默认地址不变，兼容旧调用），`ocr:viewport` 改用可配置地址并补齐局部变量；
  新增 `test.lsp` 纯逻辑自测，README 补充配置项、已知问题与验证说明）。
