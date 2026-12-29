# 边界分析

生成图形所在闭合区域的边界，填充边界等。基于特定块生成区域边界。

## 菜单命令

| 菜单组 | 命令名称 | 调用函数 | 说明 |
|--------|----------|----------|------|
| 边界 | 生成边界 | `(boundary:make-by-blk)` | 由特定块生成区域边界 |
| 边界 | 填充边界 | `(boundary:hatch)` | 填充边界区域 |
| 边界 | 删除边界 | `(boundary:remove-boundary)` | 删除边界线 |
| 边界 | 删除边界填充 | `(boundary:remove-hatch)` | 删除边界填充 |
| 边界 | 显示块 | `(boundary:show-ent)` | 显示隐藏的块 |

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `boundary:make-by-blk` | 无 | 由特定块生成区域边界 |
| `boundary:hatch` | 无 | 填充边界区域 |
| `boundary:remove-hatch` | 无 | 删除边界填充 |
| `boundary:remove-boundary` | 无 | 删除边界线 |
| `boundary:show-ent` | 无 | 显示隐藏的块 |
| `boundary:blk-filter` | blkname | 构造按块名筛选 INSERT 的过滤器（纯函数） |
| `boundary:entity-layer-filter` | etype layer | 构造按图元类型+图层筛选的过滤器（纯函数） |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `boundary:blkname` | gc124 | 要生成边界的块名 |
| `boundary:layer` | tmp-boundary | 生成的边界所在图层 |
| `boundary:color` | 2 | 边界图层颜色（红色） |

## 依赖

- **base** - @lisp 基础包

## 工作流程

1. 选择要生成边界的块（按 `boundary:blkname` 配置过滤）
2. 自动缩放到选中区域
3. 创建临时图层 `tmp-boundary`
4. 为每个块生成闭合边界
5. 隐藏已生成边界的块
6. 可对边界进行填充或删除

## 安装

```lisp
(@:package-install "boundary")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `boundary.lsp` | 主程序源码 |
| `test.lsp` | 纯逻辑自测（`(boundary:test-run)`） |
| `pkg.lsp` | 包清单 |

## 已知限制

- 生成边界依赖 `entity:boundary` 与 `curve:get-points`，复杂块或无法闭合的
  图形可能无法生成边界且当前无失败提示。
- 「删除边界」「删除边界填充」按图层 `boundary:layer` 删除全部多段线 /
  填充，可能影响同图层其他用户图元，执行前请确认该图层仅包含本包生成内容。
- 填充使用 `HATCH` 命令，不同 CAD 版本/语言环境的提示顺序可能不同。
- 生成边界过程中按 ESC 中断时，当前实现可能未恢复 `osmode`，请手工检查。
- `boundary:color` 默认值 2 在 CAD 索引色中为黄色（README 旧说明写红色，
  以 CAD 实际显示为准）。

## 测试与验证

离线静态检查：

```bash
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/boundary.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/test.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file boundary/pkg.lsp --only-errors
git -c core.whitespace=cr-at-eol diff --check
```

CAD 内纯逻辑自测（新建临时图纸后执行）：

```lisp
(load "boundary/test.lsp")
(boundary:test-run)   ; 预期 T，5 通过 / 0 失败
```

交互命令（生成边界/填充/删除）请在临时图纸中按 PLAN.md「测试说明」手动验证，
测试后关闭临时文档且不保存。

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.0.5
- **分类**: Common
- **网站**: http://atlisp.cn
