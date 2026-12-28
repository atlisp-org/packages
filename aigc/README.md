# aigc - AIGC 生成式人工智能

根据描述的条件生成内容，集成 Ollama 本地大语言模型的 AIGC 工具（测试版）。

## 菜单命令

> 菜单由 `aigc.lsp` 中的 `@:add-menus` 统一注册（已移除占位 `menus.lsp`）。

| 菜单 | 命令 | 说明 |
|------|------|------|
| AIGC > 生成内容 | `(aigc:gen-content)` | 选择文本，根据文本条件生成内容 |
| AIGC > 图纸审查 | `(aigc:check-drawing)` | 审查图纸是否合规（开发中） |
| AIGC > 模型管理 | `(aigc:models)` | 查询 `ollama list/ps` 状态、切换当前模型、显示显存/速度提示 |
| AIGC > 提示词模板 | `(aigc:prompts)` | 查看/编辑审查、摘要、翻译、生成任务的系统提示词模板 |
| AIGC > 生成历史 | `(aigc:history)` | 查看最近生成结果，输入序号重新插入到图纸 |
| AIGC > 本地部署 | `(aigc:Local-deployment)` | 部署 Ollama 到本地电脑 |
| AIGC > 下载模型 | `(aigc:pull-models)` | 下载 LLM 大语言模型 |

## AI 调用

以下无交互入口可供 agent / 脚本直接调用：

| 函数 | 说明 |
|------|------|
| `(aigc:ai-ask task text)` | 按任务拼接提示词模板后请求 AI，自动记录历史，返回响应文本或 nil |
| `(aigc:ai-build-prompt task text)` | 拼接任务系统提示词模板与输入文本 |
| `(aigc:ai-prompt-template task)` | 读取任务提示词模板（review/summary/translate/gen） |
| `(aigc:ai-set-prompt-template task template)` | 写入任务提示词模板到配置 |
| `(aigc:ai-history n)` | 读取最近 N 条生成历史（最新在前） |
| `(aigc:ai-history-add prompt result task)` | 追加一条生成历史到 JSON 文件 |
| `(aigc:ai-history-insert index pt)` | 把第 index 条历史结果以 MTEXT 插入到 pt |
| `(aigc:ai-current-model)` | 返回当前配置的模型名 |
| `(aigc:ai-set-model model)` | 切换当前模型（写入配置） |
| `(aigc:ai-model-hint model)` | 返回模型的显存/速度提示 |
| `(aigc:ai-list-models)` | 查询本地已下载模型列表（`ollama list`） |
| `(aigc:ai-running-models)` | 查询当前已加载模型列表（`ollama ps`） |

## 支持的模型

| 模型 | 说明 |
|------|------|
| gemma3:1b / gemma3:4b | Google Gemma 模型 |
| deepseek-r1:1.5b / deepseek-r1:7b | DeepSeek R1 模型 |
| qwen2.5:0.5b ~ 7b | 通义千问 2.5 模型 |
| qwen2.5-coder:0.5b ~ 7b | 通义千问代码模型 |
| opencoder:1.5b | OpenCode 模型 |
| starcoder2:3b / 7b | StarCoder2 模型 |
| codegemma:2b / 7b | Google 代码 Gemma 模型 |

## 源文件

| 文件 | 说明 |
|------|------|
| `aigc.lsp` | 主程序，包含 AIGC 生成、Ollama 部署、模型下载等功能 |

## 依赖

- `base`
- `aibot` 模块（生成内容时自动加载）

## 配置

需要本地安装 Ollama 并运行。新增配置项（可在配置面板中修改）：

| 配置 | 默认值 | 说明 |
|------|--------|------|
| `aigc:current-model` | `qwen2.5:1.5b` | 当前使用的模型 |
| `aigc:prompt-review` | 内置审查提示词 | 图纸审查系统提示词模板 |
| `aigc:prompt-summary` | 内置摘要提示词 | 图纸摘要系统提示词模板 |
| `aigc:prompt-translate` | 内置翻译提示词 | 翻译系统提示词模板 |
| `aigc:prompt-gen` | 内置生成提示词 | 内容生成系统提示词模板 |
| `aigc:history-file` | 空（包目录 `history.json`） | 生成历史 JSON 文件路径 |
| `aigc:history-max` | 50 | 历史最多保留条数 |
| `aigc:history-show` | 10 | 历史面板默认显示条数 |

## 安装

在 CAD 命令行执行：
```
@I aigc
```

## 使用流程

1. 运行 "本地部署" 下载安装 Ollama
2. 运行 "下载模型" 选择需要的模型
3. 运行 "模型管理" 查看/切换当前模型
4. 按需在 "提示词模板" 中修改审查/摘要/翻译/生成模板
5. 在图纸中输入文本描述，运行 "生成内容"；结果会自动记入 "生成历史"
6. 运行 "生成历史" 查看记录并输入序号重新插入图纸

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.1.6
- **分类**: Common
- **开源**: 否
