# cmd-ext - 命令扩展

扩展命令行，支持汉字命令执行 CAD 基本绘图操作。

## 功能说明

加载后通过内核的隐藏命令别名表 `@:*hidden-voices*` 注册汉字别名，输入汉字
即可调用对应 CAD 原生命令。当前映射表约 141 条（135 个非空唯一汉字别名、
2 条空别名、4 组重复别名，实际去重后约 133 个 CAD 命令）。

常用命令示例：

| 汉字命令 | CAD命令 | 汉字命令 | CAD命令 |
|----------|---------|----------|---------|
| 圆 | CIRCLE | 直线 | LINE |
| 复制 | COPY | 移动 | MOVE |
| 镜像 | MIRROR | 旋转 | ROTATE |
| 修剪 | TRIM | 延伸 | EXTRUDE |
| 偏移 | OFFSET | 阵列 | ARRAY |
| 填充 | HATCH | 图层 | LAYER |
| 块定义 | BLOCK | 插入块 | INSERT |
| 多行文本 | MTEXT | 打印 | PLOT |
| 缩放 | ZOOM | 删除 | ERASE |

> 注：`延伸` 当前映射到 `EXTRUDE`（拉伸）而非 `EXTEND`，详见「已知限制」。

## 已知限制

- **仅键盘输入**：本包不注册菜单/面板项、没有配置项，也没有 AI 入口函数
  （`defun` 数量为 0）；别名能否生效取决于内核是否消费 `@:*hidden-voices*`。
- **依赖 `base` 内核约定**：只向 `@:*hidden-voices*` 追加 `cmd-ext:cmds`，
  不定义命令解析函数；重复加载可能重复追加条目。
- **部分映射语义有误/重复**：如 `线性标注`→`DIMALIGNED`、`对齐标注`→
  `DIMANGULAR`、`标注直径`→`TEXTEDIT`、`删除约束` 分别映射 `DIMDIAMETER`
  与 `DELCONSTRAINT`、`延伸`→`EXTRUDE`、`倒角` 同时映射 `CHAMFER`/`FILLET`；
  `复制`、`删除` 有重复条目；`VSCURRENT` 与 `SURFNETWORK` 两条别名为空。
- **跨 CAD/版本差异**：表内包含较新或平台相关命令（如 `3DWALK`、
  `MESHSMOOTH`、`SURFBLEND`、`MLEADER`、`TOOLPALETTES` 等），在旧版或
  非 AutoCAD 宿主上可能提示未知命令。
- **拼音支持未实现**：映射表只有汉字别名，没有拼音/首字母变体；描述中的
  「输入拼音」实际取决于内核或输入法。
- 完整已知问题、扩展点与验证步骤见 `PLAN.md`。

## 源文件

| 文件 | 说明 |
|------|------|
| `cmd-ext.lsp` | 汉字命令映射表（`cmd-ext:cmds`）与 `@:*hidden-voices*` 追加 |
| `pkg.lsp` | 包清单 |

## 依赖

- `base`

## 配置

无配置项。加载后自动向 `@:*hidden-voices*` 追加所有汉字命令。

## 安装

在 CAD 命令行执行：
```
@I cmd-ext
```

## 测试与验证

### 离线静态检查

```bash
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file cmd-ext/cmd-ext.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file cmd-ext/pkg.lsp --only-errors
python3 scripts/check_package_meta.py cmd-ext
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only
git -c core.whitespace=cr-at-eol diff --check
```

### CAD 临时图纸实测

1. 新建临时文档（不要使用当前用户图纸），执行 `@I cmd-ext`。
2. 在命令行依次输入 `圆`、`直线`、`矩形`、`复制`、`移动`、`镜像`、`旋转`、
   `缩放`、`修剪`、`偏移`、`阵列`、`填充`、`图层`、`块定义`、`插入块`、
   `多行文本`、`打印`，预期进入对应的 CAD 原生命令，按 ESC 退出即可。
3. 可选核对：`(length cmd-ext:cmds)` 约 141；`(assoc "圆" cmd-ext:cmds)`
   返回 `("圆" CIRCLE)`；加载后 `(member (assoc "圆" cmd-ext:cmds)
   @:*hidden-voices*)` 非 nil。
4. 测试结束后关闭临时文档且不保存。详细回归用例（重复映射、空别名、跨
   CAD 命令可用性）见 `PLAN.md` 的「测试说明」。

## 信息

- **作者**: VitalGG (vitalgg@gmail.com)
- **版本**: 0.0.4
- **分类**: Common
- **开源**: 否
