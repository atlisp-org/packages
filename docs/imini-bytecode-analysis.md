# iMini 字节码级分析（atlispcc）

> 对象：`/media/data/Public/raw/iMini/`（免费谜你 iMini V8.7.1，2026.10.01）
> 工具：`atlispcc info` / `decompile`（`sys.setrecursionlimit(400000)`，18.7 秒）
> 产物：`docs/imini-modules.json`（419 命令 + 中文名 + 分类 + 插件清单，机器可读）
> 对照：`docs/imini-reproduce-plan.md`（既有复现计划，以说明书为准）

## 摘要

1. 核心程序是**单个** `iMini.fas`（2.88 MB，FAS4 compact、seg1 加密 881,539 字节），不是一包 VLX；
   `iMini.zelx` 是同一编译体加 10 字节封装头（中望用），`iMini.des` 是 3.6 MB 资源包。
2. 反编译出 **1,496 个函数**（其中 `MAI_` 基础设施 **670 个**）、**419 个 `C:` 命令**、
   38,515 个符号、17,035 个字符串、3,331 个 item。
3. 产品是**四层结构**：FAS 核心（419 命令）+ `Autoload/` 28 个 LSP（32 命令：数字面板/反应器/悬浮面板）
   + `Plus_lib/迷你收录插件/` 127 个 LSP（89 个含命令，103 命令，11 类）+ 资源库
   （`Dwgs_lib` 12 类、`Pattern` 7 类、`menu/` 529 个文件含 4 套 `.mnu`、`IMINI.SLB` 2.4 MB）。
   去重后全产品 **553 个命令**。
4. 复现计划（`imini-reproduce-plan.md`）覆盖 303 个命令名，**131 个 FAS 命令未列入**——
   主要是 13 个 `layer*` 图层连击、8 种箭头、5 个截图/图片、装修柜体/材料截面 19 个、
   多段线布尔 4 个、视口 4 个、文字匹配 9 个等（见第 7 节）。
5. 面板不是 DCL 资源文件：**DCL 全部在运行时拼字符串写临时文件**（`mai_make_dcl`，`dcl` 字样 448 处、
   `action_tile` 60 处）；幻灯库是**直接二进制解析**（`mai_get_slb_data` 读 `IMINI.SLB`）。
   所以没有可抄的 `.dcl` / 图库数据表，资源只能自建。

## 1. 分析对象与方法

| 文件 | 大小 | 说明 |
|---|---|---|
| `iMini.fas` | 2,884,574 B | 主程序（AutoCAD/浩辰/天正/BricsCAD） |
| `iMini.zelx` | 2,884,584 B | 中望封装（比 fas 多 10 字节头） |
| `iMini.des` | 3,662,525 B | 资源/保护包，atlispcc 未解 |
| `IMINI.SLB` | 2,489,788 B | 幻灯库（面板图像） |
| `menu/` | 529 个文件 | 4 套 `.mnu` + 4 个 `.mnl` + 520 个 png 图标 |

```bash
python -c "import sys; sys.setrecursionlimit(400000); from compiler.cli import main; \
  sys.argv=['atlispcc','info','.../iMini.fas']; main()"
python -c "import sys; sys.setrecursionlimit(400000); from compiler.cli import main; \
  sys.argv=['atlispcc','decompile','.../iMini.fas','out.lsp']; main()"
```

`info` 默认递归深度会 `RecursionError`（与 SLdesign `slsystem` 同因），抬高上限即可；
反编译 18.7 秒输出 `out.lsp` 1.75 MB / 53,307 行。

## 2. 文件与格式事实

| 项 | 值 |
|---|---|
| 格式 | FAS4 **compact** |
| nsyms | 29,490 |
| Seg0 / Seg1 | 2,002,925 B / 881,539 B（encrypted → 可解密） |
| items | 3,331 |
| 尾部标记 | `;fas4 crunch` / `;$;A10/28/26`（2026-10-28 构建） |
| 函数 / 命令 | 1,496 / 419 |
| 符号 / 字符串 | 38,515 / 17,035 |

补充事实：

- 419 个命令**全部是静态 `(defun c:…)`**，字符串里没有 `(eval (read …defun…))` 式动态建命令
  （与 SLdesign 用字符串拼命令的做法不同），所以命令清单是完整、可枚举的。
- 每个业务命令都走统一外壳：`(mai_start nil)` … `(mai_end)`（`mai_start` 出现 298 次、`mai_end` 178 次），
  外壳里做 undo 组（`mai_undo_start` / `mai_undo_end`）、`*error*` 保护、命令记录
  （`mai_last_com` → `mini_last_com` 上一条命令）。
- 本地变量用 `_al-bind-alist` 统一绑定（反编译里成片的 `(_al-bind-alist '(…))`），
  说明作者用宏/生成器写命令，源码结构高度模板化。

## 3. 产品四层结构

| 层 | 内容 | 规模 | 命令数 |
|---|---|---|---|
| ① FAS 核心 | `iMini.fas`（`MAI_` 670 函数 + `mini_*` 业务命令） | 2.88 MB | **419** |
| ② Autoload | 数字面板 / 双击反应器 / 悬浮面板（`Autoload/*.lsp`，28 个文件） | 32 命令 | 32 |
| ③ 收录插件 | `Plus_lib/迷你收录插件/`（第三方 LSP，11 个分类，127 文件 / 89 含命令） | 103 命令 | 103 |
| ④ 资源 | `Dwgs_lib`（12 类 DWG 图库）、`Pattern`（7 类填充）、`menu`（4 套菜单 + 520 图标）、`IMINI.SLB`、`FONTS`、`iMini.lin`、`*.pat.fix`、4 套「用户设置」标准（CCD / HBA / 水刀 / 兼容源泉）+ 4 套 pgp 快捷键 | — | — |

② 的命令（面板机制，不在 FAS 里）：
`xall`（各 CAD 版通用面板）、`mini_wall_panel` `mini_window_panel` `mini_column_panel`
`mini_number_panel` `mini_pwidth_panel` `mini_hatch_panel` `mini_zxmb` `mini_symbol`
`mini_indexer2/3/4/5/6/7/8/9/10` `mini_indexer_text` `mini_bzmc` `mini_tkk` `mini_exedit`
`mini_style_any/hz/khz` `htck` `tt1` `lm_tbox` `lm_ldon/off/edit`。

③ 的插件分类（含命令的文件数）：
结构 38、块和属性 13、文字和表格 11、测绘 9、转换 5、编辑 4、标注 3、绘图 3、布局 1、外部引用 1、根目录 1。
命令形如 `col_hfbz`（焊接符号）、`col_lcwj`（里程文件）、`fjw_zbzd`（坐标展点）、`lm_*`、`gu_x2c`、
`lbq_cstyles`、`bygjgb`、`SheetSetEditor` 等——与 FAS 核心无命名冲突（唯一重叠 1 个）。

## 4. 核心 FAS 内部结构

`MAI_` 670 个函数是**通用基础设施**（约占全部函数的 45%），按第二段分组：

| 段 | 数量 | 代表函数 |
|---|---|---|
| `MAI_GET_*` | 48 | `mai_get_blkbox` `mai_get_area` `mai_get_ploters` |
| `MAI_DATA_*` | 27 | `mai_data_format_arc` `mai_fas_format_data` |
| `MAI_INTERS_*` | 21 | 几何求交（线/圆/弧/多段线） |
| `MAI_FIX_*` | 16 | `mai_fix_dir` `mai_fix_fonts` `mai_fix_longtext1` |
| `MAI_CURVE_*` | 15 | 曲线离散/投影/长度 |
| `MAI_DOS_*` | 13 | `mai_dos_subdir` `mai_dos_tempfile` `mai_dos_searchafile` |
| `MAI_LIST_*` | 13 | `mai_list_select` `mai_listtostream` |
| `MAI_PLINE_*` | 11 | `mai_pline_join` `mai_pline_extrim` |
| `MAI_POINT_*` | 10 | `mai_point_mirror` `mai_point_trans_matrix` |
| `MAI_STR_*` / `MAI_MAKE_*` / `MAI_PUT_*` | 9/7/9 | 字符串、实体生成、DXF 写 |
| `MAI_DCL_*` | 8 | `mai_make_dcl` `mai_setdcl_popup` `mai_setdcl_tile` |
| `MAI_LAYER_*` / `MAI_COLOR_*` | 3+ | `mai_create_layerx` `mai_clone_layer` `mai_temp_layer` |

业务侧：`mini_*` 约 400 个命令 + `layer*` 13 个图层连击 + `minimenu` / `mai_edatt` 等少量杂项。

值得注意的隐藏能力（说明书没提）：

- `mini_fas_view_com` / `mini_fas_chg_com`：**读取别的 FAS 文件、列出其中命令、改名后回写**
  （`mai_fas_format_data` / `mai_fas_get_coms` / `mai_fas_com_replace`）。这是「FAS 命令改名器」，
  同时也是作者自己的打包工具链。
- `mini_mod_slides` / `mini_view_slb` / `mai_mod_slide`：批量处理 `.sld`、编辑 SLB 幻灯库。
- `mini_dicts`：删除图中常规词典；`mini_purge_dwgs`：批量清理 DWG。

## 5. 命令分布（419 个核心命令）

按中文命令名（说明书匹配到 292/419）优先、拼音/前缀兜底分类：

| 类别 | 数量 | 代表命令 |
|---|---|---|
| 其他（杂项/开发/转换） | 77 | 智能外轮廓、多义线布尔、转码、遮罩、视口… |
| 文字/词库 | 34 | 文字修改、匹配文字大小/样式/内容/角度、词库取词 |
| 图层/线型/颜色 | 29 | `layer*` 13 连、图层状态、自由图层、改色 |
| 编辑/变形 | 28 | 全能复制/移动/偏移/缩放、扩展对齐、多段线合并 |
| 图块/属性 | 25 | 块重命名、改插入点、属性统计、嵌套块炸开 |
| 标注/标高 | 24 | 建筑标高、全能标注、检查标注、标注等分 |
| 曲线/路径 | 22 | 曲线等分、路径复制、多段线节点增删、打断搭桥 |
| 门窗 | 20 | 门窗平面/立面、转角窗、窗帘、门窗改宽 |
| 图库/符号/箭头 | 17 | 8 种箭头、索引符号、图库插入、苗木 |
| 填充/图案 | 16 | 自定义填充、填充比例、修复填充、面积统计 |
| 墙体 | 16 | 双线墙、墙体修补、玻璃隔断、龙骨石膏板墙 |
| 剖面/立面/详图 | 15 | 柜体剖面、层板、吊顶剖面、立面框架 |
| 装修材料截面 | 15 | 石材/玻璃/钢板/石膏板/木工板/混凝土截面 |
| 柱梁 | 14 | C/L/O/R/T 型柱、画梁、梁生轴线、柱标注 |
| 设置/面板/菜单 | 13 | 谜你设置、绘图比例、快捷键编辑、面板 |
| 图框/布局/打印 | 13 | 图框、布局增减/合并、图纸目录拆图、批量打印 |
| 房间/面积 | 8 | 面积标注、分层面积统计、界址点、周长 |
| 选择/隔离/锁定 | 8 | 隔离、锁实体、遮罩、区域居中 |
| 文件/图片/导出 | 7 | 快速截图、高精度截图、图片转 OLE、SLD 批处理 |
| 表格/统计/提料 | 5 | 形状统计、长度统计、材料统计表 |
| 轴网 | 5 | 直线/圆弧轴网、轴号、沿轴标注 |
| 楼梯 | 4 | 平面圆弧楼梯、自动扶梯、楼梯平面/剖面 |
| 屋面/场地 | 3 | 四坡顶、建筑阴影、成片布树 |
| 幕墙/五金 | 1 | 角钢钢框（背栓孔等在杂项） |

完整清单见 `docs/imini-modules.json` 的 `commands`（419 条，含 `cn` 中文名与 `cat` 分类）。

## 6. 运行时机制（字节码证据）

1. **DCL 动态生成**：`mai_make_dcl` 把 DCL 文本写进 `mai_dos_tempfile "dcl"` 再 `load_dialog`；
   `dcl` 相关字符串 448 处、`action_tile` 60 处 → 所有对话框（约 60 个 tile）都是运行时拼的。
   好处是不落 `.dcl` 文件，坏处是无法从资源里直接拿界面定义。
2. **幻灯库自解析**：`mai_get_slb_data` 直接按 SLB 二进制格式读 32 字节名 + 偏移
   （`mai_file_bin_open` / `mai_file_bin_read`），面板缩略图、图库预览都走它。
3. **配置明文**：`mai_read_config` / `mai_write_config`（以及 `mai_write_config_2_file`）读写
   `.cfg` / `.set` / `.lay`；`Current_user.set` 切换用户标准（CCD / HBA / 水刀 / 兼容源泉）。
4. **收录插件**：`Plus_lib\迷你收录插件\<分类>\<插件>.lsp` + 同名 `.cfg`，
   FAS 里能直接看到 `…\测绘\mini_lxlc.cfg` 被读取；`Autoload` 的 `xall` 面板负责把
   FAS 命令与插件命令挂到嵌套菜单/图标上。
5. **外部程序**：`Plus_lib/辅助软件/` 下 `magick.exe`（图片转换）、`unzip_pc3.exe`（解包）、
   `Notepad4.exe`（文本编辑器）、`triangle.exe`（三角网）由命令按需调用。
6. **字体修复**：`mini_fix_fonts` / `mini_use_myfonts` / `mai_fix_fonts` 扫描缺失 SHX/TTF，
   用自带 `FONTS` + `gbcbig.shx` 替换（这是国内图纸最常见的痛点）。
7. **图库**：`Dwgs_lib` 12 类 DWG（Bathroom、Doors、Furniture、Plant、Light、Metal、
   立面门/窗、角线、五金门把手…）配 `IMINI.SLB` 缩略图，插入时按比例缩放。

## 7. 与复现计划的差异（重点）

`docs/imini-reproduce-plan.md` 以《iMini工具说明》为准，列出 303 个命令名；
FAS 实际 419 个，**131 个未列入计划**（其中 84 个有中文名）：

| 缺口分组 | 数量 | 代表 |
|---|---|---|
| 图层连击/状态 | 18 | `layeron/off/frz/lck/iso/thaw/ulk…`、自由所有图层、图层状态管理 3 个 |
| 装修/柜体/材料截面 | 19 | 高柜/高低柜/柜子平面剖面、抽屉层板、石膏板墙/吊顶、石材/玻璃/钢板/木工板/实木收口/木地板截面、家具布置、智能墙面垫板 |
| 文字匹配/编辑 | 9 | 匹配文字大小/样式/内容/角度/X/Y、文字修改、文字随线、日期文字 |
| 箭头 | 8 | `mini_arrow_line` + `1~7` 七种箭头样式 |
| 复制/移动/对齐增强 | 5 | 定距复制/移动增强、定点复制/移动增强、扩展对齐 |
| 组/遮罩/锁定 | 7 | 快速建组/炸组、由边界生成遮罩、锁定/解锁实体、独立显示 |
| 截图/图片 | 5 | 快速截图、高精度截图（png/pdf/wmf）、图片转 OLE、裁剪 OLE、SLD 批处理 |
| 视口 | 4 | 视口分离/开关、刷视口图层状态 |
| 多段线布尔 | 4 | 多段线相加/两组相加/相减/相交 |
| 杂项/开发 | 53 | 审图云线、形心对齐、多义线满铺/变虚、转码（GBK↔UTF8）、清理双美元图层名、上一条命令、绿色卸载、`mini_fas_*` 等 |

反向核对：计划里 15 个「FAS 无」的命令，13 个其实在 `Autoload`（`mini_exedit`、`mini_hatch_panel`、
`mini_zxmb`、`mini_indexer2/4/8/9`、`mini_style_*`、`mini_tkk`、`mini_bzmc`、`mini_mleader_mirror`），
2 个是面板菜单项（`mini_tbox` 实际命令为 `lm_tbox`；`mini_batch_xref` 为面板入口）。
即计划没有漏掉面板，但漏掉了**不在面板/说明书里强调的命令**（图层连击、箭头变体、截图、布尔、视口）。

## 8. 由字节码纠正/补充的认知

| 原认知（说明书/旧计划） | 实际（字节码） |
|---|---|
| 「核心程序用 AutoLISP 编写」 | 是 AutoLISP 语义，但**编译为 FAS4 compact 且 seg1 加密**；不能直接改源码，也无法从中还原原始 .lsp |
| 410 个命令 | FAS 内 **419** 个；另有 Autoload 32 + 收录插件 103，全产品 **553** 个 |
| 一个个小工具 | **基础设施层（MAI_ 670）+ 命令层（419）**，前者占函数总数 45%，是几何/表/字符串/DXF/文件/对话框底座 |
| 面板是 DCL 资源 | **运行时生成 DCL 文本**写临时文件；面板图像走自解析 SLB |
| 命令都能从面板找到 | 至少 131 个命令不在复现计划（面板/说明书）里；`mini_fas_*`（FAS 改名器）、`mini_mod_slides` 等属隐藏工具 |
| 图库=图片 | `Dwgs_lib` 是 DWG 实体库 + SLB 缩略图 + 类别目录，插入逻辑与比例联动 |

## 9. 可复现性分级

| 级别 | 范围 | 估计 | 去向 |
|---|---|---|---|
| **A 可直接复现**（纯算法/纯 DXF） | 图层连击、文字匹配、标注、编辑/变形、曲线/多段线、布尔、视口开关、统计/提料、轴网、楼梯、材料截面 | ~200 命令 | 现有 `at-layer` `at-text` `at-dim` `at-edit` `at-structure` 等直接补 |
| **B 需资源** | 图库（Dwgs_lib 12 类）、填充图案、字体修复、菜单图标、图框 | ~40 命令 | `at-library` 资源体系 + `at-hatch`/`at-block` |
| **C 不建议/无法** | `.des` 资源包、DCL 动态面板 1:1、SLB 编辑器、截图（png/pdf/wmf 依赖）、OCR、外部 exe（magick/triangle/unzip）、FAS 改名器 | ~30 命令 | 不做；截图类可用 `Document.Export`/打印替代 |

## 10. 结论与下一步

1. **iMini 的护城河是基础设施和资源**（MAI_ 库 + 图库 + 字体 + 面板），命令本身大多是常规 CAD 操作；
   复现时优先补 A 类，B 类走资源包，C 类直接放弃。
2. **把 131 个未列命令补进 `imini-reproduce-plan.md`**（建议按第 7 节分组追加一节「补充清单」），
   其中「图层连击 18」「文字匹配 9」「材料截面 19」「多段线布尔 4」「视口 4」性价比最高。
3. 复现顺序建议：图层连击 → 文字匹配/编辑 → 材料截面 → 多段线布尔 → 视口 → 箭头 → 截图替代方案。
4. 与 SLdesign 的对照：SLdesign 是「31 个 VLX + 加密 slsystem（850 函数/262 命令）」，
   iMini 是「单 FAS + Autoload 面板 + 插件生态」；两者的可复现边界一致——
   **算法可抄，资源与外部程序搬不动**。

## 11. 限制

- 反编译是**结构化还原**，变量名/注释/`while` 体在个别函数里会折叠
  （如 `mai_get_slb_data` 的循环体），机制判断依据是函数名 + 字符串 + 片段，不是逐行源码。
- `iMini.des`（3.6 MB）未解，未纳入分析。
- 419 个命令的中文名来自《iMini工具说明》匹配（292 个），其余按拼音/前缀推断，可能有 1~2 个误判。
- 命令数按 `(defun c:xxx` 统计；若某命令在运行时被别名覆盖（pgp），不在统计内。
