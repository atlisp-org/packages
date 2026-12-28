# at-hotel 功能扩展计划

状态：⬜ 未开始 / 🔄 进行中 / ✅ 完成

## 定位

`at-hotel` 是酒店室内装修设计的业务编排层：

- 通用装修绘图原语继续放 `at-interior`
- 酒店房型、饰面、FF&E、清单、检查流程放 `at-hotel`
- 图块复用 `at-block` / `at-library`
- 材料目录复用 `at-material`
- IFC 输出与 3D 查看复用 `at-bim` / `3d-viewer`

## 已完成 ✅（0.7.0，2026-12-17）

| 模块 | 功能 | 入口 | 状态 |
|---|---|---|---|
| 数据底座 | 房间 XDATA（KEY=VALUE）、FF&E XDATA、CSV UTF-8 | `at-hotel.lsp` | ✅ |
| 房型 | 房间登记/更新 | `at-hotel:ai-room-define` | ✅ |
| 房型 | 房间查询/列表/排序 | `at-hotel:ai-room-get` / `ai-room-list` | ✅ |
| 房型 | 平移复制（含饰面/FF&E） | `at-hotel:ai-room-clone` | ✅ |
| 房型 | 镜像（含饰面/FF&E） | `at-hotel:ai-room-mirror` | ✅ |
| 房型 | 批量排房、房号自动递增 | `at-hotel:ai-room-array` | ✅ |
| 饰面 | 六部位饰面设置/读取（英文+中文键） | `at-hotel:ai-finish-set` / `ai-finish-get` | ✅ |
| 饰面 | 房间饰面表 CSV | `at-hotel:ai-finish-schedule` | ✅ |
| 房间 | 房间基本表 CSV | `at-hotel:ai-room-schedule` | ✅ |
| FF&E | 内置示例目录（14 项） | `at-hotel:ai-ffe-catalog` | ✅ |
| FF&E | 示例块自动创建 + 放置 + 自定义块 | `at-hotel:ai-ffe-place` / `ai-ffe-place-block` | ✅ |
| FF&E | FF&E 清单汇总 CSV | `at-hotel:ai-ffe-schedule` | ✅ |
| FF&E | 按房间清除 | `at-hotel:ai-ffe-clear` | ✅ |
| 检查 | 房型/楼层/面积/饰面/湿区检查 | `at-hotel:ai-room-check` / `ai-check-report` | ✅ |
| 示例 | 标准大床房一键示例 | `at-hotel:ai-demo` / `at-hotel:demo` | ✅ |
| 交互 | 菜单「酒店精装」15 项 | `menus.lsp` | ✅ |
| 标注 | 房号 + 房型/面积自动标注、批量生成/清理 | `at-hotel:ai-room-label(s)` | ✅ |
| 饰面表达 | 地面 HATCH + 地/墙/顶饰面编号、批量生成/清理 | `at-hotel:ai-finish-plan(s)` | ✅ |
| 立面展开 | 四面墙立面框、踢脚线、分格线、饰面/尺寸标注 | `at-hotel:ai-wall-elevation` | ✅ |
| 批量修改 | 按楼层/房型批量改饰面、改房间字段 | `at-hotel:ai-finish-batch-set` / `ai-room-batch-update` | ✅ |
| 检查 | 增加 FF&E 缺编号/孤儿/重复/房间缺 FF&E | `at-hotel:ai-room-check` | ✅ |
| 饰面样式 | 按编号前缀/关键字映射 HATCH 图案、比例、颜色 | `at-hotel:finish-style` | ✅ |
| 饰面图例 | 按部位+编号汇总房间数/面积，生成图案色块图例并清理 | `at-hotel:ai-finish-legend` | ✅ |
| 门窗洞口 | 洞口 XDATA 存储、按墙添加/列表/清除、克隆/镜像复制 | `opening.lsp` | ✅ |
| 立面洞口 | 墙面立面展开绘制洞口框、对角线、洞口尺寸 | `at-hotel:ai-wall-elevation` | ✅ |
| 自定义 FF&E 目录 | CSV 加载、同编号覆盖内置、真实图块 BLOCK 字段、路径保存/自动重载 | `at-hotel:ai-ffe-catalog-*` | ✅ |
| 门窗编号 | 带编号/类型洞口存储、详情表、门窗表 CSV | `opening.lsp` / `ai-door-window-add` | ✅ |
| 门窗块识别 | 块 XDATA / ATTRIB 标记，批量扫描写入洞口并去重 | `ai-door-window-tag` / `scan` | ✅ |
| 天花平面 | 天花样式化 HATCH + 天花饰面编号（独立图层/清理） | `at-hotel:ai-ceiling-plan` | ✅ |
| 饰面工程量 | 逐间工程量表 + 按饰面编号汇总表 CSV | `at-hotel:ai-finish-quantity` / `ai-finish-summary` | ✅ |
| Excel 工作簿 | 7 个工作表导出为 SpreadsheetML XML 工作簿 | `at-hotel:ai-export-workbook` | ✅ |
| 自动门窗推断 | 块中心判房间、最近墙投影算偏移、包围盒/属性推宽度 | `at-hotel:ai-door-window-autotag` | ✅ |
| 自测 | 45 项纯逻辑测试 | `test.lsp` | ✅ |
| CAD 验证 | AutoCAD 24.1s 实测全部功能（含持久化/自动门窗推断/天花/工程量/工作簿） | MCP 192.168.1.51 | ✅ |

## 待办

### P0（已完成基础版，下一轮深化）

| 项目 | 状态 | 说明 |
|---|---|---|
| 饰面平面表达 | ✅ 基础版 | 按饰面样式生成地面 HATCH + 地/墙/顶编号；待做墙/顶独立填充 |
| 墙面立面展开 | ✅ 基础版 | 四面墙立面框/踢脚线/分格线/饰面编号 + 洞口框/对角线/尺寸 |
| 房号/面积自动标注 | ✅ | 房间中心两行标注，支持批量生成/清理/重复替换 |
| 批量修改 | ✅ | 按楼层/房型批量改饰面和房间字段 |
| 检查完善 | ✅ | 缺 FF&E、重复 FF&E、FF&E 孤儿、房间缺 FF&E 已接入 |
| 材料图案/颜色映射 | ✅ 基础版 | 按编号前缀映射 HATCH 图案/比例/颜色 |
| 饰面图例 | ✅ | 按部位+编号汇总房间数/面积，生成色块图例 |
| 门窗洞口 | ✅ 基础版 | 手工洞口数据 + 立面绘制；待自动识别门窗块/属性 |
| 真实 FF&E 图块库 | ✅ 基础版 | CSV 项目目录 + `BLOCK` 字段指定真实图块；待与 `at-library` 在线库联动 |
| 门窗编号与门窗表 | ✅ 基础版 | 手工/API/标记块扫描添加带编号类型洞口并导出表 |
| 自动门窗识别 | ✅ | 块 XDATA/ATTRIB 扫描 + 按象限/最近墙/包围盒自动推断并写入洞口 |
| 自定义目录持久化 | ✅ 基础版 | 图形字典保存 CSV 路径，支持 `ai-ffe-catalog-autoload` |
| 天花独立表达 | ✅ | `ai-ceiling-plan` 独立图层/清理 |
| 饰面工程量 | ✅ 基础版 | 逐间/汇总 CSV，洞口扣墙面积、门洞扣踢脚 |
| 多表 Excel 导出 | ✅ 基础版 | 7 个工作表导出为 SpreadsheetML XML；待二进制 `.xlsx` 输出 |
| 墙/顶独立材质图案图例 | ⬜ 下一步 | 墙/顶材料表图例和更多材质图案 |
| BIM / 3D 联动 | ⬜ 下一步 | 室内属性写入 IFC / 3d-viewer 按房型饰面过滤 |
| 品牌标准包 | ⬜ 下一步 | 房型/饰面/FF&E 品牌标准配置化 |

### P1（酒店精装深化）

| 项目 | 说明 |
|---|---|
| 门窗表与门套/五金 | ✅ 已完成（2026-12-28）：新增 `ai-door-schedule`（自动分类房门/卫生间门/防火门/窗，输出门套宽、门扇尺寸、五金配置）与 `ai-hardware-summary`（五金数量汇总）；`door-spec`/`door-kind-classify`/`hardware-parse` 纯逻辑可测，交互命令 `door-schedule`/`hardware-summary` 并接入 Excel 工作簿 |
| 卫生间专项 | 防水范围、墙地砖排版、洁具定位、无障碍检查 |
| 天花综合 | 吊顶造型、灯具、喷淋、烟感、风口、检修口点位协调 |
| 材料表 | 按饰面编号汇总面积/长度，和 `at-material` 目录比对 |
| XLSX 导出 | 当前 CSV 可被 Excel 打开；后续增加多工作表 XLSX |
| 品牌标准包 | 可配置房型尺寸、饰面方案、FF&E 清单，不硬编码品牌 |
| 面积/周长指标 | 房间净面积、墙面积、踢脚长度、天花面积统计 |

### P2（BIM / 3D 协同）

| 项目 | 说明 |
|---|---|
| `at-bim` 室内 PSet | 把房型、饰面、FF&E、品牌标准映射到 IFC |
| 生成室内 IFC | 房间、饰面、FF&E 输出为 IFC 构件/属性 |
| `3d-viewer` 室内模式 | 按房型/饰面方案/FF&E 类别着色、过滤、单房间隔离 |
| 3D 审查 | 点击构件查看饰面编号/材料/FF&E 规格，导出室内 BOM |
| 版本对比 | 对比两版房型/饰面/FF&E 差异 |

## 已知限制

- 房间边界仅支持闭合 `LWPOLYLINE`/`POLYLINE`，不自动从墙线识别房间。
- 房间面积按外轮廓多边形计算，暂不扣内洞。
- FF&E 示例块是简化占位符号；克隆/镜像复制不保留自定义块 ATTRIB。
- 饰面平面表达/墙面立面展开为基础版；洞口为手工/API 数据，未自动识别门窗块；材料样式为前缀近似映射。
- 自定义 FF&E 目录条目为会话级，图形仅保存 CSV 路径，需 autoload。
- 暂未接入 `at-material` / `at-bim` / `3d-viewer`。

## 验证命令

```bash
cd packages/at-hotel
node ../../atlisp-lint/bin/atlisp-lint --src . --severity error
cd ..
python3 scripts/audit_packages.py
make catalog
```

CAD 内：

```lisp
(load "w:/atlisp/packages/at-hotel/test.lsp")
(at-hotel:test-run)
(at-hotel:ai-demo '(0 0))
```
