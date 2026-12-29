# quadrilateral - 四边形标注

找出四边形并标注边长和对角长度。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 四边形标注 > $四边形标注 | `(quadrilateral:dim)` | 标注四边形边长和对角长 |
| 四边形标注 > $四边形标注预览 | `(quadrilateral:preview)` | 只识别并打印四边形边长/对角长预览，不写入图元 |

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `quadrilateral:scale` | 1 | 绘图比例 |
| `quadrilateral:dim-offset` | 750.0 | 标注偏移系数（标注线距边距离 = 绘图比例 × 该系数） |
| `quadrilateral:dimstyle` | (空) | 标注样式名，留空沿用当前 DIMSTYLE |
| `quadrilateral:evalcode` | (空) | 执行码 |

## 源文件

| 文件 | 说明 |
|------|------|
| `quadrilateral.lsp` | 主入口：配置项、菜单与 `quadrilateral:dim`（校验执行码后调用后端） |
| `quad-core.lsp` | 四边形识别纯函数（与 CAD 图元解耦：输入线段端点表/多段线顶点表，输出四边形顶点序列） |
| `backend.lsp` | 读取 LINE、闭合/开放 LWPOLYLINE、旧式 POLYLINE 直线段，提供识别预览、AI 无交互入口（`ai-find-quads` / `ai-annotate`）与带 UNDO 分组/失败回滚的标注（已列入 `:FILES` 随包安装，本地缺失时才回退 `@:run-from-web`，仍不可用则明确提示） |
| `quad-io.lsp` | CSV 导出/导入（交互命令与 AI 无交互入口） |
| `test.lsp` | 纯逻辑自测（需手工加载，运行 `(quadrilateral:test-run)`） |

## 依赖

- `base`

## 使用说明

1. 运行命令后输入执行码
2. 自动识别由 4 条 LINE 或闭合 4 顶点直线多段线（含旧式 POLYLINE）组成的四边形，先在命令行预览识别结果与各边长/对角长，再标注 4 条边长和 2 条对角线长
3. 标注整体在单个 UNDO 组内写入；中途出错或标注未完整生成时自动删除本次已写标注回滚，可用 `quadrilateral:preview` 先只预览不写入
4. 演示版输入 `DEMO`，最多标注 6 个四边形
5. 完整版需联系作者获取执行码

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.10
- **分类**: 定向开发
- **开源**: 否

## AI 调用：导出 / 导入四边（2026-12-08）

| 函数 | 参数 | 说明 |
|------|------|------|
| `quadrilateral:ai-export` | `pls file` | 把 4 顶点四边形导出为 CSV（ID,X1,Y1,…,X4,Y4） |
| `quadrilateral:ai-import` | `file layer` | 读取 CSV，创建闭合四边形多段线；目标图层不存在时自动创建，逐行校验并打印跳过行的行号与原因（合法行仍导入） |
| `quadrilateral:ai-find-quads` | 无 | 只识别不写图元，返回识别到的四边形顶点序列（每项 4 个 3D 点） |
| `quadrilateral:ai-annotate` | `scale1` | 识别并标注全图四边形（无交互、带 UNDO 分组与失败回滚），返回标注图元表；`scale1` 为 nil 时读配置 |

```lisp
(quadrilateral:ai-export (ssget '((0 . "LWPOLYLINE"))) "C:/tmp/quad.csv")
(quadrilateral:ai-import "C:/tmp/quad.csv" nil)
```

CAD 实测：2 个四边形导出为 126 字节 CSV，导入后回读顶点坐标一致。

## 测试

```lisp
(load "quadrilateral/test.lsp")
(quadrilateral:test-run)
```

纯逻辑自测覆盖 CSV 拆分与导入/导出错误分支，以及 `quad-core.lsp` 的四边形识别纯函数（`find-quads` / `core-segments` / `poly-quad` / `graph-quads`），返回 `T` 全部通过。
完整测试说明（静态检查、CAD 手工回归步骤）见 `PLAN.md`。
