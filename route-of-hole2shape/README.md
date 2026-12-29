# route-of-hole2shape - 铣削路径

绘制圆孔到边线的刀路，以及圆自身的刀路。

## 菜单命令

| 菜单 | 命令 | 说明 |
|------|------|------|
| 孔到边刀路 > 设置 | `(route-of-hole2shape:config)` | 打开配置对话框 |
| 孔到边刀路 > 手动刀路 | `(route-of-hole2shape:menu-route)` | 手动选择圆和多段线生成刀路 |
| 孔到边刀路 > 自动刀路 | `(route-of-hole2shape:auto)` | 自动识别形状和孔生成刀路 |
| 孔到边刀路 > 圆变PL线 | `(route-of-hole2shape:c2pl)` | 将圆转换为多段线 |
| 孔到边刀路 > 删除刀路 | `(route-of-hole2shape:remove-route)` | 删除刀路线 |
| 孔到边刀路 > PL圆分色 | `(route-of-hole2shape:bianbie)` | 按类型给多段线和圆分色 |

## AI 调用

| 函数 | 说明 |
|------|------|
| `(route-of-hole2shape:ai-route pt-c ent-pl clockwise offset closeto?)` | 由孔心点、多段线 ename 生成单条刀路，返回刀路 ename 或 nil，不弹框、不等待交互输入 |
| `(route-of-hole2shape:ai-auto shapes holes clockwise offset closeto?)` | 由形状 ename 列表与孔（CIRCLE ename 或点）列表批量生成刀路，返回刀路 ename 列表 |

参数说明：`clockwise` 为 `T` 表示顺时针、`nil` 表示逆时针；`offset` 为偏移量（`nil` 时读取配置）；
`closeto?` 为 `T` 时连接曲线上最近点，`nil` 时连接最近顶点。

```lisp
;; 单条刀路：孔心 (50 50 0) 连到所选多段线，顺时针，外偏 3.0，连接最近点
(route-of-hole2shape:ai-route '(50 50 0) (car (entsel)) T 3.0 T)

;; 批量刀路：给定形状列表和圆孔列表
(route-of-hole2shape:ai-auto (list shape1 shape2) (list circle1 circle2) T 3.0 T)
```

## 配置项

| 配置名 | 默认值 | 说明 |
|--------|--------|------|
| `route-of-hole2shape:offset` | 3.0 | 刀路偏移量 (正为外偏, 负为内偏) |
| `route-of-hole2shape:layer` | BBB | 刀路线所在图层 |
| `route-of-hole2shape:color` | 200 | 新建刀路线颜色 |
| `route-of-hole2shape:c2pl-vertex` | 4 | 圆转多段线的顶点数 (>=2) |

## 源文件

| 文件 | 说明 |
|------|------|
| `route-of-hole2shape.lsp` | 主程序，包含刀路计算和生成功能 |

## 依赖

- `base`

## 使用说明

1. 绘制闭合多段线 (形状) 和内部圆 (孔)
2. 运行 "自动刀路" 或 "手动刀路"
3. 选择顺时针/逆时针方向
4. 设置偏移量
5. 程序自动计算并生成刀路线

## 已知限制

更完整的 P1/P2 已知问题与扩展点见 `PLAN.md`，当前主要限制：

- 菜单命令均为交互式入口（需要选择图元/取点/对话框）；自动化和 AI 场景请使用上面的 `route-of-hole2shape:ai-route` / `route-of-hole2shape:ai-auto`。
- 自动刀路识别闭合 `LWPOLYLINE`（及旧式 `POLYLINE`，自动临时转换）内的全部 `CIRCLE`，按孔心去重后逐个生成刀路；样条/圆弧等其它边界仍不参与。
- 尚未实现 `readme.org` 中 TODO 的「闭合线转多段线」。
- 刀路颜色组码当前固定为 222，`color` 配置主要用于创建刀路图层。
- 删除刀路会删除配置图层上的全部 `LWPOLYLINE`，执行前请确认图层中没有其它需保留的图形。

## 测试与验证

- 静态检查（0 error 为底线）：
  ```bash
  node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file route-of-hole2shape/route-of-hole2shape.lsp --only-errors
  git -c core.whitespace=cr-at-eol diff --check
  ```
- CAD 手工测试请新建临时图纸并关闭且不保存：依次验证设置、手动刀路、自动刀路、
  圆变 PL 线、删除刀路、PL 圆分色，具体步骤与预期见 `PLAN.md` 的「测试说明」。
- 本包暂无自动化测试文件；逻辑回归需在 CAD 临时图纸中进行。

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.19
- **分类**: 定向开发
- **开源**: 否
