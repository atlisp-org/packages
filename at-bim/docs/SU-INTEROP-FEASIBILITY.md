# 三维协同（SULINK / SketchUp）导入评估与最小切片

- 计划项：MUCAD-P2-2 三维协同评估与导入
- 评估日期：2026-12-31
- 范围：`at-bim/`、`at-arch/`、`at-interior/`；不做逆向工程，不引入闭源二进制解析
- 结论：**不逆向 SKP/SULINK 闭源路径；保留 IFC/BIM 主路线，以 DXF + 开放 IFC 作为三维协同入口，并落地“材质→图层/填充映射”和“简单空间→平立剖”最小切片。**

## 1. 候选路径评估

| 路径 | 格式/接口性质 | 许可证与合规 | 在 @lisp 内的可行性 | 成本估算 |
|---|---|---|---|---|
| SULINK 类插件/私有转换器 | 商业闭源插件，无公开文件规范/API | 商业 EULA，通常禁止逆向、反编译与未授权再分发；本项明确不做逆向 | **不可行/不合规**：无法在纯 AutoLISP 离线包内合法调用；依赖本机安装插件也违背“不装插件、不联网”定位 | 不可控（法律与商业授权风险） |
| SketchUp `.skp` 原生读写 | Trimble 专有二进制格式，无公开文件格式规范 | 官方仅通过 SketchUp SDK（C API）提供读写；需注册 Trimble 开发者账号、接受专有 SDK 许可，再分发与部署受条款限制，具体以 Trimble 文本为准 | **本期不可行**：SDK 为原生 C/C++ 动态库（Windows/macOS），AutoLISP 不能直接调用，需要额外 COM/ARX 桥接进程/模块，且需覆盖 AutoCAD/ZWCAD/GStarCAD/BricsCAD 与 Windows 部署 | 需原生桥接模块 + 许可审核；预估 3~6 人周开发与多平台验证，持续维护成本高 |
| DXF 交换 | Autodesk DXF 规范公开；SketchUp Pro 等可通过二维导出/第三方工具生成 DXF，材质常体现为图层名与颜色 | DXF 规范可自由实现；`at-bim/dxf*.lsp` 为自研纯 Lisp，无第三方库依赖 | **可行且已具备**：已有天正 T3/TCH DXF 识别导入；补充 SU 风格“图层名=材质”到 CAD 材质图层/填充的映射即可闭环 | 最小切片 0.5~1 人日（已完成） |
| IFC 交换 | ISO 16739 开放标准（IFC4） | 开放标准；现有 `at-bim/ifc-*.lsp` 自研写出；后续导入可用 IfcOpenShell（LGPL-3.0，独立进程调用可隔离许可义务）或 ezdxf（MIT，仅 DXF） | **可行，保留为 BIM 主路线**：导出已落地并经 IfcOpenShell 校验；导入建议走外部 Python（仓库 `at-bim/scripts/` 已有 IfcOpenShell 工具链）或按需实现 IFC 几何子集 | 导出已具备；IFC 导入子集预估 2~3 人周（先做墙/板/柱/空间与材质） |

### 许可证摘要（评估日口径，落地前需法务复核）

- **DXF**：文件格式公开；自研解析/写出无额外许可证负担。若引入 `ezdxf`（MIT）或 `libdxfrw`（GPL-2.0）需按各自条款评估。
- **IFC**：ISO 16739 开放标准，自研 IFC4 写出无版权费；`IfcOpenShell` 为 LGPL-3.0，作为独立命令行/脚本进程调用可降低链接传染风险，但仍需保留许可证声明。
- **SketchUp SDK / `.skp`**：Trimble 专有许可，需申请与接受条款，禁止逆向格式；SDK 不是纯脚本可嵌入的开放格式，不能作为当前纯 AutoLISP 包的依赖。
- **SULINK 类闭源插件**：商业授权与 EULA 限制，无公开 API；不做逆向、不捆绑分发。

## 2. 决策与路线

1. **不做逆向**：不解析 `.skp` 二进制、不破解 SULINK。
2. **保留 IFC/BIM 路线**：`at-bim` 继续以 IFC4 导出（`ai-export-ifc`、`ai-dwg-to-ifc`）和 BIM 构件语义为核心；后续 IFC 导入沿 `at-bim/scripts` 的 IfcOpenShell 工具链扩展。
3. **DXF 作为轻量协同入口**：SketchUp 等工具导出的 DXF 走现有 `ai-import-dxf` / `ai-dxf-report`；通过本轮最小切片补齐材质图层/填充映射。
4. **平立剖投影**：空间（SPACE）统一由参数轮廓 + Z/H 驱动，不依赖 ACIS 消隐；本轮补齐“简单空间 → 平面 + 四向立面 + 剖面”一键投影。

## 3. 已落地最小切片（2026-12-31）

### 3.1 SU 材质 → CAD 图层/颜色/填充映射（`at-bim/material-map.lsp`）

- `at-bim:material-map-default`：内置常见 SU/建筑材质（CONCRETE/BRICK/WOOD/GLASS/STEEL/INSULATION/PLASTER/TILE 及中文别名）到 `BIM-MAT-*` 图层、ACI 颜色与 ANSI 图案填充的默认表。
- `at-bim:material-map-parse`：支持 `(("WOOD" . "BIM-MAT-WOOD") ...)` 简写，以及 `(("WOOD" "BIM-MAT-WOOD" 32 "ANSI33") ...)` 完整项；非法项跳过。
- `at-bim:ai-map-materials (sel mapping opts)`：按图元 BIM `MATERIAL` 优先、其次按源图层名匹配（大小写不敏感）；改目标图层/颜色；对闭合二维曲线（LWPOLYLINE/POLYLINE/CIRCLE/ELLIPSE）创建 `ANSI*` 图案填充；重复调用复用同一填充（句柄记录在实体 LData，幂等）；对 BIM 构件回写 `MAT-LAYER`/`MAT-HATCH` 元数据；`("HATCH" . nil)` 可关闭填充。
- 交互入口：`at-bim:map-materials-ui`（菜单“BIM → 材质映射图层填充”）。
- 复用：`at-bim:ensure-layer`（base `layer:make`）、公共库 `entity:addhatch`；未新增重复填充符号。

### 3.2 简单空间 → 平立剖（`at-bim/space-views.lsp`）

- 输入 `SPACE`（`ai-space` / `ai-space-pts` 创建，含真实 OUTLINE + Z/H）。
- `at-bim:ai-space-views (space origin opts)` 一次生成：
  - **平面**：归一化闭合房间轮廓 → `BIM-PLAN`；
  - **立面**：S/N/E/W 四向，按 CCW 多边形外法线与观察方向筛选背向观察者的墙段投影为矩形 → `BIM-ELEV`；
  - **剖面**：剖切线（X 或 Y，缺省过空间中心）与房间多边形求交区间并拉伸 Z..Z+H → `BIM-SECT`；
  - 自动分行排布（平面/立面/剖面），支持 `DIRS`/`SECTION-AXIS`/`SECTION-POS`/`GAP` 选项。
- 交互入口：`at-bim:space-views-ui`（菜单“BIM → 空间平立剖”）。
- 复用：`at-bim:draw-rect`、`at-bim:poly-cross`、`at-bim:elev-axis`/`u-of`、`at-bim:poly-signed-area`；不重复实现投影基础函数。

### 3.3 自测与兼容性

- 新增 `at-bim:ai-interop-selftest`（`interop-selftest.lsp`）：覆盖映射表解析/大小写不敏感、SU 图层→CAD 图层/颜色/填充、重复映射幂等、未命中不改图元、BIM 构件 MATERIAL 映射与元数据回写、简单空间平立剖图元数与图层分布、非法空间输入拒绝；测试后清理新建图元并恢复项目 LData。
- `at-bim:ai-compat` 增加 `interop` 分组，与新自测共用检查函数 `at-bim:interop-checks`。

## 4. 验证方法与结果

- 静态检查：`node ../atlisp-lint/bin/atlisp-lint --src at-bim --project`（0 error）；
- 计划门禁：`python3 scripts/validate_schemas.py`、`python3 scripts/eval_drawings.py --validate-only`、`python3 scripts/eval_drawings.py --self-test`；
- CAD 真机：在临时文档执行 `(at-bim:ai-interop-selftest)` 与 `(at-bim:ai-compat)`，确认自测 `fail=0`；执行后关闭临时文档不保存。

## 5. 未验证范围 / 风险

- 未在 AutoCAD 之外的三平台逐一实测新增入口（`ai-compat` 已有矩阵入口，待真机补录）；填充创建依赖公共库 `entity:addhatch`，若目标 CAD 未加载公共库则仅完成图层/颜色映射（函数安全降级、不报错）。
- 未实现 `.skp` 原生读写与 IFC 导入器；IFC 导入为后续独立计划项。
- 立面为参数化示意投影（不遮挡消隐、不做洞口扣减），适用于体量/协同核对，不替代施工图级立面深化。
- 许可证结论基于公开资料与通用合规原则，实际商用分发前需法务按 Trimble/IfcOpenShell 最新条款复核。
