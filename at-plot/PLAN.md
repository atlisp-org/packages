# at-plot 功能扩展计划

## iMini 复现（2026-10）

| iMini 命令 | 本包函数 | 状态 |
|---|---|---|
| mini_create_image / mini_create_image_x | `@plot:screenshot` / `@plot:ai-screenshot` | ✅ |
| mini_tzml（批量打印目录拆图） | `@plot:split-layout` / `@plot:ai-split-by-layout` | ✅（拆图；打印部分尽力而为） |
| 论坛：通用打印参数化 PDF | `@plot:ai-plot-pdf` / `plot:ai-pdf`（base） | ✅（代码 + lint；CAD 输出待环境恢复后补测） |
| 论坛：文件夹多图纸批打队列 | `@plot:ai-plot-dir` / `@plot:plot-dir` | ✅ 2026-11-16（顺序队列，逐图失败隔离） |
| 论坛：批打文件名模板 + 图框左下角/行排序 | `@plot:format-filename` / `@plot:filename-template` / `@plot:seq-start` / `@plot:sort-frames` | ✅ 2026-12-26（模板变量、起始序号、重名后缀、同行底边聚类排序） |

## backlog

| 优先级 | 项目 | 说明 |
|---|---|---|
| P1 | 截图带图框裁切 | ✅ 2026-12-27 `@plot:ai-screenshot-frame` / `@plot:screenshot-frame`：按图框外框、序号（按左上角排序）或图框内一点定位图框，以图框边界裁切截图区域；`@plot:ai-screenshot` 亦兼容图框外框/记录 |
| P2 | 拆图后批量打印队列 | ✅ 2026-12-28 `@plot:ai-split-by-layout` 拆图后先收集打印任务、再统一走 `@plot:run-plot-queue` 顺序队列（逐项失败隔离）；`@plot:layout-page-setup` 按每个布局纸幅生成独立页面设置（竖版自动横向 media + 90° 旋转），支持 `setups` 按布局名覆盖；新增 AI 入口 `@plot:ai-plot-queue` |
| P2 | 截图分辨率/DPI 参数 | ✅ 2026-12-28 `@plot:ai-screenshot` / `@plot:ai-screenshot-frame` 新增可选 `resolution`（像素宽度、`(宽 高)` 或 `"1920x1080"`）与 `dpi` 参数：给分辨率按宽高比/指定尺寸输出，仅给 DPI 时按区域实际尺寸经 `INSUNITS` 换算像素（无单位按毫米），均未给时保持默认宽度 1024px；新增 `@plot:parse-resolution` / `@plot:units-per-inch` / `@plot:image-size` 纯函数便于离线自测；交互命令读取配置 `@plot:screenshot-resolution` / `@plot:screenshot-dpi` |

## 已知限制

- `vla-GetImage` 在部分 CAD 版本不可用，此时截图返回 nil。
- 布局拆图依赖 `vla-SaveAs` 新文档，图纸较大时耗时。
- 未做 CAD 实机验证（仅静态 lint 通过）。


## 2026-12-31 MUCAD-P1-5

- 新增 `@plot:ai-plot-plan out-dir`：按当前图纸布局生成与实际按布局拆图输出同名的打印计划（dwg/pdf/setup）。
- 新增 `@plot:ai-plot-plan-verify plan actual`：核对打印计划与实际输出列表（缺项/多项），保证计划与输出一致。
