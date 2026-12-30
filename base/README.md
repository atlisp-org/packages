# @lisp support env

Base package, support @lisp package to run.

## 功能特性

| 函数 | 说明 |
|------|------|
| `push-var` | 当前变量状态入栈, 参数支持单个字符串，符号，nil(默认变量表)  |
| `plot:to-pdf` | 打印到PDF文件。参数： 图幅 纵横 第一点 第二点 输出文件名。 |
| `plot:ai-pdf` | 参数化打印 PDF。参数：窗口两点、输出文件、opts（paper/orient/scale/ctb/rotation/device/center）。返回文件路径或 nil。 |
| `plot:to-dev` | 打印到设备。参数： 图幅 纵横 第一点 第二点 输出文件名。 |
| `@task:with` | 长任务事务包装：自动保存系统变量、开启/结束 UNDO 组，出错自动中止并返回错误对象 |
| `@task:begin` / `@task:end` / `@task:abort` | 手动开始/结束/中止任务（进度、阶段计时、系统变量恢复） |
| `@task:progress` / `@task:checkpoint` / `@task:elapsed` | 任务进度打印、阶段计时检查点、当前任务耗时 |

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `base:plotter` | `VitalPDF.pc3` | Please change it to your ploter,and setup page sizes. |
| `base:plotter-pdf` | `VitalPDFzw.pc5` | PDF Printer |
| `base:plotter-pdf` | `VitalPDFg.pc3` | PDF Printer |
| `base:plotter-pdf` | `VitalPDF.pc3` | PDF Printer |
| `base:projects-output` | `D:\\Output` | 本地输出目录 |

## 依赖

无外部依赖

## 安装

在CAD命令行中执行：
```lisp
@I base
```

或：
```lisp
(@:package-install "base")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `base.lsp` | |
| `format.lsp` | |
| `condition.lsp` | |
| `foracad.lsp` | |
| `plot.lsp` | |
| `task.lsp` | 长任务事务包装（`@task:*`）：进度、阶段计时、UNDO 组、系统变量恢复 |
| `test.lsp` | 纯逻辑/状态自测（`@:test-run`）：任务栈、系统变量恢复、perf 降级 |

## 已知限制

- 安装清单仅包含 `pkg.lsp` 中 `:FILES` 列出的模块；`geometry` / `matrix` /
  `lib-cl` 等历史 `.lsp` 未纳入安装，需手工 `load` 或后续按模块整理。
- `format.lsp` 与 `condition.lsp` 存在编译前同名副本（`*-src.lsp`），修改时需
  保持两份一致；`format` 暂不支持十六进制/迭代与条件格式。
- `plot:to-pdf` / `plot:to-dev` 为交互/旧接口，可能向 CAD 支持目录拷贝打印配置
  并弹出提示；脚本与 AI 请优先使用参数化、无交互的 `plot:ai-pdf`。
- 自测依赖 CAD 的 `getvar` / `setvar` 与命令环境，仅覆盖任务、状态与性能降级
  （不覆盖打印、DCL 与图元相关功能）。

完整已知问题、扩展点与测试步骤见 [PLAN.md](PLAN.md)。

## 测试

安装 `base` 后在 CAD 临时图纸中执行：

```lisp
(@:test-run)
```

逐项打印 `PASS/FAIL` 并返回结果表（覆盖 T1~T10）。静态检查：

```bash
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/test.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file base/task.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 1.5.62

## 许可证

请查看源码获取许可信息
