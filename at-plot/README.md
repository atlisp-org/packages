# @打印输出-测试版

@lisp 打印输出辅助工具，含批量打印、多图打印、智能识别图框。

## 功能特性

| 菜单 | 命令 | 说明 |
|------|------|------|
| 配置 | `@plot:setup` |  |
| AI识别图框 | `@plot:frame-recognition` |  |
| 识别PL图框 | `@plot:frame-recognition-by-polyline` |  |
| 识别直线框 | `@plot:frame-recognition-by-line` |  |
| 识别块图框 | `@plot:frame-recognition-by-block` |  |
| 标记图框 | `@plot:mark-frames` |  |
| 删图框标记 | `@plot:delete-mark` |  |
| 批打输出 | `@plot:plot-all` | 按图框实际尺寸自动识别图幅/横竖 |
| 批打并合并 | `(@plot:ai-plot-all nil T)` | 无交互批打，可选合并为一个 PDF |
| 文件夹批打 | `@plot:plot-dir` | 选文件夹逐张打开、识别图框、输出 PDF、汇总结果 |
| 拆图打印队列 | `(@plot:ai-split-by-layout out-dir T)` | 按布局拆图后收集打印任务，再按每布局页面设置统一批量打印 PDF |
| 训练学习 | `@plot:train` |  |

## 配置

| 配置项 | 默认值 | 说明 |
|--------|--------|------|
| `@plot:scale-of-frame` | `100 50 30 25 20 150 120 200 500 1 5.996` | 图幅比例，逗号或空格分隔 |
| `@plot:layers` | `*` | 图框所在图层，多个用 `,` 分隔，支持 `*` |
| `@plot:export-path` | `D:\output\` | 打印输出路径 |
| `@plot:default-frame` | `A2` | 图幅识别失败时的默认图幅（A0~A4） |
| `@plot:default-orient` | `L` | 图幅识别失败时的默认方向（L=横，P=竖） |
| `@plot:filename-template` | `[序号]-[图名]` | PDF 文件名模板，支持 `[文件名]`/`[布局名]`/`[日期]`/`[序号]`/`[序号两位]`/`[序号三位]`/`[图名]`，未知变量原样保留 |
| `@plot:seq-start` | `1` | 批量打印 PDF 文件名起始序号 |

| `@plot:screenshot-resolution` | `0` | 截图分辨率：像素宽度（如 `1920`）或 `WxH`（如 `1920x1080`）；`0` 自动（按 DPI 或默认 1024px） |
| `@plot:screenshot-dpi` | `0` | 截图 DPI：>0 且未指定分辨率时按区域实际尺寸与 `INSUNITS` 计算像素尺寸 |

## 图幅识别

`(@plot:get-frame-type w h)` 用图框实际宽高（图纸单位）匹配 A0~A4 × `@plot:scale-of-frame`
中的比例，相对容差 0.5%，多个候选取尺寸最接近的一个。返回点对 `("A3" . "L")`
（L=横，P=竖），识别失败返回 `nil`。

```lisp
(@plot:get-frame-type 42000.0 29700.0) => ("A3" . "L")   ; A3 1:100 横
(@plot:get-frame-type 29700.0 42000.0) => ("A3" . "P")   ; A3 1:100 竖
(@plot:get-frame-type 59400.0 42000.0) => ("A2" . "L")   ; A2 1:100 横
```

## 依赖

- `base` 包

## 安装

在CAD命令行中执行：
```lisp
@I at-plot
```

或：
```lisp
(@:package-install "at-plot")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `at-plot.lsp` | 包入口 |
| `frame-recognition.lsp` | AI 识别图框（PL 图框/直线框/块图框） |
| `mark-frame.lsp` | 图框标记与删除 |
| `export.lsp` | 批量打印输出 |
| `train.lsp` | 识别训练学习 |
| `screenshot.lsp` | 视图截图 / 图框裁切（`@plot:ai-screenshot`、`@plot:ai-screenshot-frame`，GetImage 方法） |
| `split-layout.lsp` | 按布局拆分为独立 dwg；拆图后批量打印队列（`@plot:ai-split-by-layout`、`@plot:ai-plot-queue`、`@plot:run-plot-queue`） |

## 作者

- VitalGG
  - vitalgg@gmail.com

## 版本

- 0.0.21：截图支持分辨率/DPI 参数（`@plot:ai-screenshot` / `@plot:ai-screenshot-frame` 可选参数与配置项）
- 0.0.20：拆图后批量打印队列（每布局独立页面设置、逐项失败隔离）
- 0.0.19：截图支持按图框边界裁切（`@plot:ai-screenshot-frame` / `@plot:screenshot-frame`）
- 0.0.16：块图框识别失败不再中断多段线识别（提示后继续去重/标记）；标记图框连点不叠线
- 0.0.13：图幅识别歧义修复（A4@1:100 与 A2@1:200 等尺寸相同时按 1:100 优先）
- 0.0.12

## 许可证

请查看源码获取许可信息

## 快速截图 / 布局拆图（iMini 复现）

- `@plot:screenshot`：把当前视图保存为 PNG/JPG 图片。
- `@plot:screenshot-frame` / `@plot:ai-screenshot-frame`：按图框边界裁切截图区域（可按序号、图框内一点或外框定位）。
- `@plot:split-layout`：为每个布局生成独立 dwg，可选拆完后走打印队列统一输出 PDF（每布局独立纸幅/旋转设置）。

## AI 调用

| 命令 | AI 入口 | 说明 |
|---|---|---|
| `@plot:plot-all` | `@plot:ai-plot-all out-dir merge-p` | 无交互批打 `temp-frames` 图层上的图框，返回 PDF 路径表；merge-p=T 时按图框行/底边排序后用 pdftk 合并，返回合并文件路径；文件名取 `@plot:filename-template`，起始序号取 `@plot:seq-start` |
| `@plot:ai-plot-all-opts` | `@plot:ai-plot-all-opts out-dir merge-p opts` | 同上，opts 可单次覆盖 `filename-template` / `seq-start` |
| `@plot:ai-plot-dir` | `dir out-root opts` | 文件夹多图纸批打队列：逐张打开 DWG、识别图框、输出 PDF，返回 ((成功 PDF...) (失败...) (跳过...)) |
| `@plot:plot-dir` | 无 | 文件夹批打交互入口 |
| `@plot:screenshot` | `@plot:ai-screenshot out-file [region] [resolution] [dpi]` | 当前视图或指定窗口截图存图；region 为 `(左下点 右上点)` 模型坐标，也可传图框外框/记录；resolution 为像素宽度、`(宽 高)` 或 `"1920x1080"`，dpi 在未给分辨率时按区域实际尺寸与 `INSUNITS` 换算像素，默认宽度 1024px |
| `@plot:screenshot-frame` | `@plot:ai-screenshot-frame out-file [frame] [resolution] [dpi]` | 按图框边界裁切截图；frame 支持外框 `(xmin ymin xmax ymax)`、序号（1 起，按左上角排序）、图框内一点 `(x y)` 或 nil（第一个图框）；resolution/dpi 同 `@plot:ai-screenshot` |
| `@plot:split-layout` | `@plot:ai-split-by-layout out-dir [to-pdf]` | 按布局把当前图拆成多个 dwg；to-pdf=T 时拆完后按打印队列统一打印 PDF（每布局独立页面设置）；to-pdf 也可传 alist 用 `setups` 按布局名覆盖 media/rotation |
| `@plot:ai-plot-queue` | `@plot:ai-plot-queue jobs` | 顺序执行打印队列，每项 alist 含 `dwg`/`pdf`/`setup`，逐项失败隔离，返回 ((成功 PDF...) (失败...)) |
| 参数化 PDF | `@plot:ai-plot-pdf pt1 pt2 opts` | 薄封装 `plot:ai-pdf`，opts 含 file/paper/orient/scale/ctb 等；未给图幅时按窗口尺寸映射 canonical 名 |

示例：

```lisp
;; 批打并合并为一个 PDF（图幅/横竖按每个图框自动识别）
(@plot:ai-plot-all "D:/out" T)

;; 只批打，返回 PDF 路径表
(@plot:ai-plot-all "D:/out" nil)

;; 单次指定文件名模板与起始序号（不修改包配置）
(@plot:ai-plot-all-opts "D:/out" nil
  '(("filename-template" . "[文件名]-[布局名]-[日期]-[序号两位]")
    ("seq-start" . 1)))

;; 截当前视图
(@plot:ai-screenshot "D:/shot.png" nil)

;; 按第一个图框边界裁切截图
(@plot:ai-screenshot-frame "D:/frame.png" nil)

;; 指定分辨率（1920px 宽，按区域宽高比计算高度）或指定 DPI
(@plot:ai-screenshot "D:/shot-1920.png" nil 1920 nil)
(@plot:ai-screenshot "D:/shot-300dpi.png" nil nil 300)
(@plot:ai-screenshot-frame "D:/frame-hd.png" 1 "1920x1080" nil)

;; 按布局拆图并打印（拆完后批量打印队列，每布局按自身纸幅设置）
(@plot:ai-split-by-layout "D:/layouts" T)

;; 按布局拆图并打印，指定某布局的页面设置覆盖
(@plot:ai-split-by-layout
  "D:/layouts"
  (list (cons "print" T)
        (cons "setups"
              (list (cons "布局1"
                          (list (cons "media" "ANSER-ISO-A4-297.00x210.00-MILLIMETERS")
                                (cons "rotation" 0)))))))
```

说明：
- 批打文件名默认仍为「序号-图名.pdf」（图名由 `@pm:pickout-maptitle-first` 识别，无图名时只用序号），可通过 `@plot:filename-template` 自定义；重名 PDF 自动追加 `-2`、`-3` 后缀避免覆盖。
- 图框按底边 y 分行、同一行从左到右排序，同一行顶部高低不同不会错序。
- 合并依赖 pdftk（`@lisp bin` 目录或系统 PATH）；找不到 pdftk 时保留单独 PDF 并返回路径表。
- 截图优先 `vla-GetImage`，不可用时返回 nil 并 princ 原因（不同 CAD 版本能力不同）。
- 视图窗口取自 `(getvar "view")`；部分 CAD（如 ZWCAD LMS Tech 24.x）该变量为 nil
  且无 VLA ViewCenter，此时退回整幅范围 `extmin/extmax`。
- 布局拆图会新建临时文档逐个布局另存，源文档不变；文件名自动避开非法字符。
- 拆图后批量打印先收集 job 队列再统一执行：每个 job 保存布局的 `media`/`rotation`/`width`/`height` 页面设置（竖版自动换算横向 media 并旋转 90°），单个失败不阻断队列。
