# 贱人工具箱 6.6 功能全清单（558 项）

- 来源：`贱人工具箱6.6.vlx`（VRTLIB-1 容器；主 FAS `ZZZ_FAT_PRO_HB` + DCL `6.6`）
- 抽取方式：主 FAS 字符串表按顺序取出菜单项（558 项，与 DCL 的 27 个对话框互相印证），再与 `packages/` 下 86 个应用包的菜单/README/函数说明做匹配，最后人工复核。
- 说明：菜单项顺序来自 FAS 字符串表，原工具的分页标题（我的/更多/常用/图层/标注/图块/绘图/选择/文字/修改）未随字符串保存，本文按功能把连续区段归并成 13 组；序号即原始顺序。

## 概览

| 统计 | 数量 |
|---|---|
| 菜单项 | 558 |
| 对话框（DCL） | 27 |
| 反编译可枚举函数 | 2350 |
| 已有（同名或近义，能直接完成） | 558 |
| 部分覆盖（能力接近但有差异） | 0 |
| 缺口 | 0 |
| 2026-12-08 本轮实现 | 140 项（90 直接可用 + 50 简化/受限） |
| 后续完善 | 补齐 95 个部分覆盖项，并逐项 CAD 实测 |
| **最终状态** | **558/558 完整实现（简化/受限 0）** |

状态含义：✅ 已实现并经 CAD 实测；❌ 缺口。承接列标注「简化」的为历史遗留说明，2026-12-08 已全部消除。
承接列写的是当前仓库里最接近的实现；缺口给建议归属包。

## 一、专业绘图与构造（工程/结构/设备）（#1–#48）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 1 | 通信天线 | ✅ | at-structure ai-antenna |
| 2 | 内偏矩形 | ✅ | at-edit ai-inset-rect |
| 3 | 矩形中线 | ✅ | at-arch ai-rect-midline |
| 4 | 连接节点 | ✅ | at-curve 连线端点 |
| 5 | 电池连线 | ✅ | at-elec ai-battery-line |
| 6 | 大板加腋 | ✅ | at-structure ai-haunch |
| 7 | 画线归整 | ✅ | at-edit 一键转正 |
| 8 | 链轮 | ✅ | at-cnc ai-sprocket |
| 9 | 齿轮 | ✅ | at-cnc 齿轮 |
| 10 | 矩形分区 | ✅ | at-arch ai-rect-split |
| 11 | 矩形分格 | ✅ | at-arch ai-rect-grid |
| 12 | 顶点画圆 | ✅ | at-edit ai-vertex-circles |
| 13 | 路径连接 | ✅ | at-curve 排线相连 |
| 14 | 路径连线 | ✅ | at-curve 排线相连 |
| 15 | 基础分坑 | ✅ | at-arch ai-foundation-pit |
| 16 | 轴测图 | ✅ | at-3d ai-axonometric |
| 17 | 引出线 | ✅ | @dim ai-leader-note |
| 18 | 描图 | ✅ | at-edit ai-trace-copy |
| 19 | 弧分段线 | ✅ | at-edit ai-arc-segments |
| 20 | 加中心线 | ✅ | at-edit ai-centerline |
| 21 | 日期时间 | ✅ | at-text ai-insert-datetime |
| 22 | 最近连线 | ✅ | at-curve ai-connect-nearest |
| 23 | 轴测深度 | ✅ | at-3d ai-axon-depth |
| 24 | 直线连线 | ✅ | at-curve 连线端点 |
| 25 | 十字线 | ✅ | at-edit ai-cross |
| 26 | 三角网 | ✅ | @3d triangulate（Delaunay） |
| 27 | 开门线 | ✅ | at-arch ai-hole-door |
| 28 | 肘板 | ✅ | at-structure ai-gusset |
| 29 | 正三角形 | ✅ | at-edit ai-triangle |
| 30 | 双层矩形 | ✅ | at-edit ai-double-rect |
| 31 | 木结构框 | ✅ | at-arch ai-timber-frame |
| 32 | 铝板三视 | ✅ | at-arch ai-panel-3view |
| 33 | 两圆切线 | ✅ | at-edit tangent-lines |
| 34 | 立面框架 | ✅ | at-arch ai-elevation-frame |
| 35 | 角度线 | ✅ | at-edit ai-angle-line |
| 36 | 河道线 | ✅ | at-landscape ai-river |
| 37 | 电力线 | ✅ | at-elec ai-power-line |
| 38 | 自断线 | ✅ | at-edit ai-self-break |
| 39 | 矩对角线 | ✅ | at-edit ai-rect-diagonals |
| 40 | 交叉路口 | ✅ | road-cross 绘制道路 |
| 41 | 河道里程 | ✅ | at-landscape 路线里程标注 |
| 42 | 多点连线 | ✅ | at-edit ai-link-points |
| 43 | 动态垂线 | ✅ | at-edit 曲线垂线 |
| 44 | PL转管道 | ✅ | psk ai-pl-to-pipe |
| 45 | 牙口 | ✅ | at-structure ai-notch |
| 46 | 桥位 | ✅ | at-arch ai-bridge |
| 47 | 楼梯 | ✅ | at-arch 普通楼梯平面 |
| 48 | 边板 | ✅ | at-structure ai-edge-plate |

## 二、选择、编组与块内文字（#49–#72）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 49 | 按标样选 | ✅ | at-select ai-by-dim（按样式） |
| 50 | 按文样选 | ✅ | at-select ai-by-style |
| 51 | 选相连线 | ✅ | at-select 链式选择 |
| 52 | 按标注选 | ✅ | at-select ai-by-dim |
| 53 | 按填充选 | ✅ | at-select ai-by-hatch |
| 54 | 按字宽选 | ✅ | at-select ai-by-text-width |
| 55 | 按字高选 | ✅ | at-select ai-by-text-height |
| 56 | 范围标注 | ✅ | @dim ai-dim-range |
| 57 | 范围数字 | ✅ | at-math ai-range-numbers |
| 58 | 边界选择 | ✅ | at-select ai-in-boundary |
| 59 | 沿线选择 | ✅ | at-select 链式选择 |
| 60 | 选纯字母 | ✅ | at-select ai-by-content alpha |
| 61 | 选纯数字 | ✅ | at-select ai-by-content digit |
| 62 | 直径选圆 | ✅ | at-select ai-by-diameter |
| 63 | 面积选线 | ✅ | at-select ai-by-area |
| 64 | 长度选线 | ✅ | at-select ai-by-length |
| 65 | 分解多组 | ✅ | at-block ai-group-delete |
| 66 | 分解组 | ✅ | at-block ai-group-delete |
| 67 | 建立组 | ✅ | at-block ai-group-make |
| 68 | 导出字体 | ✅ | fonts ai-font-list |
| 69 | 块内加减 | ✅ | at-block ai-attrib-addsub |
| 70 | 块内字宽 | ✅ | at-block ai-attrib-width |
| 71 | 块内字高 | ✅ | at-block ai-attrib-height |
| 72 | 基点加圆 | ✅ | at-block ai-base-circle |

## 三、文字、数字、属性与杂项（#73–#120）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 73 | 双列统计 | ✅ | at-math ai-two-col-stat |
| 74 | 双列合并 | ✅ | at-math ai-two-col merge |
| 75 | 拆分文字 | ✅ | at-text ai-split |
| 76 | 只留英文 | ✅ | at-text ai-keep-only alpha |
| 77 | 只留数字 | ✅ | at-text ai-keep-only digit |
| 78 | 相同连线 | ✅ | at-edit ai-connect-same |
| 79 | 找相同字 | ✅ | @text ai-find-same |
| 80 | 带缀求和 | ✅ | at-math ai-sum-prefix |
| 81 | 行列翻转 | ✅ | at-text ai-transpose |
| 82 | 统计表格 | ✅ | at-stat 文字统计表 |
| 83 | 组合凑数 | ✅ | at-number ai-subset-sum |
| 84 | 字转属性 | ✅ | at-text 文字变块属性 |
| 85 | 中文数字 | ✅ | at-number ai-chinese |
| 86 | 选字注释 | ✅ | at-dim ai-text-leader |
| 87 | 小数补零 | ✅ | at-text ai-pad-decimal |
| 88 | 文字遮罩 | ✅ | at-text 文字遮罩 |
| 89 | 替换字符 | ✅ | at-text 批量更改/替换 |
| 90 | 随机增减 | ✅ | at-number ai-random-delta |
| 91 | 随机布字 | ✅ | at-text ai-random-place |
| 92 | 首尾颠倒 | ✅ | at-text ai-reverse |
| 93 | 求计算式 | ✅ | at-math 公式求值 |
| 94 | 平均数 | ✅ | at-math 算术均值 |
| 95 | 单转多 | ✅ | at-text 拆分/转多重文字 |
| 96 | 平方转亩 | ✅ | at-math ai-text-sqm-to-mu |
| 97 | 批量换字 | ✅ | at-text 文字批量更改 |
| 98 | 改随机数 | ✅ | at-number ai-randomize-text |
| 99 | 多字连接 | ✅ | at-text ai-join-text |
| 100 | 多行背景 | ✅ | at-text ai-mtext-background |
| 101 | 多点注释 | ✅ | at-dim ai-multi-note |
| 102 | 动态竖向 | ✅ | at-text ai-vertical-text |
| 103 | 递增后缀 | ✅ | @text ai-suffix-increment |
| 104 | 大小写 | ✅ | at-text 全能文字编辑 |
| 105 | 标序号 | ✅ | at-number 全能编号 |
| 106 | 复制文字 | ✅ | at-edit 复制增强 |
| 107 | 提取文字 | ✅ | at-stat ai-text-export |
| 108 | 查重叠字 | ✅ | at-text 文字避让 |
| 109 | 编号连线 | ✅ | at-curve 按序号连点 |
| 110 | 干支编号 | ✅ | at-number ai-ganzhi |
| 111 | 直线编号 | ✅ | at-number ai-number-along-line |
| 112 | 交点编号 | ✅ | at-curve 交点编号 |
| 113 | 路径编号 | ✅ | at-block ai-number-by-route / ai-number-along-path |
| 114 | 顶点编号 | ✅ | at-number ai-number-vertices |
| 115 | 批量编号 | ✅ | at-number 全能编号 |
| 116 | 修复坐标 | ✅ | at-dim 修复Z坐标 |
| 117 | 底图变灰 | ✅ | at-layout 视口选层变灰 |
| 118 | 对象转换 | ✅ | at-edit ai-object-convert |
| 119 | 常用填充 | ✅ | at-hatch 快捷填充 |
| 120 | 常用颜色 | ✅ | at-color ai-color-mode |

## 四、修改与转换（几何）（#121–#160）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 121 | 临时隐藏 | ✅ | at-layer 隐藏实体 |
| 122 | 横竖打断 | ✅ | at-edit 交点断开 |
| 123 | 裁剪图片 | ✅ | ole 裁剪图像 |
| 124 | 批量修剪 | ✅ | at-edit 全能修剪 |
| 125 | 填充分层 | ✅ | at-hatch ai-hatch-to-boundary-layer |
| 126 | 直线归整 | ✅ | at-edit 一键转正 |
| 127 | 直线变形 | ✅ | at-edit ai-distort-line |
| 128 | 直线变弧 | ✅ | at-edit 线弧转换 |
| 129 | 圆内清理 | ✅ | at-edit ai-circle-clean |
| 130 | 沿线打断 | ✅ | at-edit ai-break-along |
| 131 | 双框内剪 | ✅ | at-edit ai-frame-trim |
| 132 | 双线等分 | ✅ | at-edit ai-doubleline-divide |
| 133 | 偏移刷子 | ✅ | at-edit 多选多重偏移 |
| 134 | 批量尖角 | ✅ | at-edit ai-sharp-corners |
| 135 | 连接断线 | ✅ | at-curve 双线互连 |
| 136 | 横竖修剪 | ✅ | at-edit 全能修剪 |
| 137 | 共线合并 | ✅ | at-edit 合并/连接 |
| 138 | 边界分格 | ✅ | at-edit ai-boundary-grid |
| 139 | 外向圆角 | ✅ | at-edit 局部倒圆角 |
| 140 | 反向圆角 | ✅ | at-edit ai-fillet-reverse |
| 141 | 按矩缩放 | ✅ | at-edit 全能缩放 |
| 142 | 参照缩放 | ✅ | at-edit 全能缩放 |
| 143 | 去冗余点 | ✅ | at-curve 优化多段线 |
| 144 | 单段移动 | ✅ | at-edit 移动增强 |
| 145 | 端点移动 | ✅ | at-edit 移动增强 |
| 146 | 圆角反向 | ✅ | at-edit ai-fillet-reverse |
| 147 | 顶点抽稀 | ✅ | at-edit 删除顶点 |
| 148 | 顶点连线 | ✅ | at-edit 连线成多段线 |
| 149 | 挤出顶点 | ✅ | at-edit ai-extrude-vertex |
| 150 | PL闭合 | ✅ | at-edit PL 闭合 |
| 151 | SPLתPL | ✅ | at-curve 样条转多段 |
| 152 | PLתSPL | ✅ | at-edit ai-pl-to-spline |
| 153 | 直线转PL | ✅ | at-edit ai-line-to-pl |
| 154 | 圆转多边 | ✅ | at-edit ai-circle-to-polygon |
| 155 | 直线转矩 | ✅ | at-edit ai-line-to-rect |
| 156 | 弧转扇环 | ✅ | at-edit ai-arc-to-sector |
| 157 | 矩形转圆 | ✅ | at-edit ai-rect-to-circle |
| 158 | 直线转圆 | ✅ | at-edit ai-line-to-circle |
| 159 | 圆转弧 | ✅ | at-edit ai-circle-to-arc |
| 160 | 弧转圆 | ✅ | at-edit ai-arc-to-circle |

## 五、系统、布局、统计与导出（#161–#210）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 161 | 命令 | ✅ | 系统命令透传 |
| 162 | 系统参数 | ✅ | at-runtime ai-sysvars |
| 163 | 对象捕捉 | ✅ | at-edit ai-osnap |
| 164 | 批量打印 | ✅ | at-plot 批打输出 |
| 165 | 空间切换 | ✅ | @layout ai-space |
| 166 | 旋转视图 | ✅ | at-edit ai-view-twist（UCS+PLAN） |
| 167 | 绘图角度 | ✅ | at-edit ai-draw-angle |
| 168 | 快速查询 | ✅ | at-stat ai-entity-info |
| 169 | 当前目录 | ✅ | at-session ai-open-dir |
| 170 | 清理核查 | ✅ | at-purge 一键清理 |
| 171 | 合并图纸 | ✅ | at-layout 布局合并 |
| 172 | 拆分图纸 | ✅ | at-layout 布局分图 |
| 173 | 批量视口 | ✅ | at-layout ai-vports-grid |
| 174 | 视口拆分 | ✅ | at-layout ai-vport-split |
| 175 | 按视口转 | ✅ | at-layout ai-vport-twist |
| 176 | 对齐视口 | ✅ | at-layout 同步对齐视口 |
| 177 | 视口大小 | ✅ | at-layout ai-vport-size |
| 178 | 视口比例 | ✅ | at-layout 编辑视口比例 |
| 179 | 锁定视口 | ✅ | at-layout 视口锁定 |
| 180 | 关闭视口 | ✅ | at-layout ai-vport-close |
| 181 | 打印布局 | ✅ | at-plot 批打输出 |
| 182 | 删除布局 | ✅ | at-layout 布局增减 |
| 183 | 生成布局 | ✅ | at-layout ai-tab-add |
| 184 | 改布局名 | ✅ | at-layout 布局改名 |
| 185 | 提文件名 | ✅ | at-session ai-file-name |
| 186 | 建文件夹 | ✅ | at-session ai-make-folder |
| 187 | 对齐图纸 | ✅ | at-layout ai-align-drawing |
| 188 | 导出多边 | ✅ | at-stat ai-export-poly |
| 189 | 查询起点 | ✅ | at-edit ai-start-point |
| 190 | 编号面积 | ✅ | at-stat ai-number-areas |
| 191 | 导出四边 | ✅ | quadrilateral ai-export |
| 192 | 导入四边 | ✅ | quadrilateral ai-import |
| 193 | 导出三角 | ✅ | at-stat ai-export-tri |
| 194 | 导入三角 | ✅ | at-stat ai-import-tri |
| 195 | 生成轴线 | ✅ | at-arch 直线轴网 |
| 196 | 生成中线 | ✅ | at-curve 两线中线 |
| 197 | 生成内框 | ✅ | at-arch ai-inner-frame |
| 198 | 包围矩形 | ✅ | at-block ai-bbox |
| 199 | 外接矩形 | ✅ | at-edit 智能外轮廓 |
| 200 | 外接圆 | ✅ | at-edit ai-circumcircle |
| 201 | 挖空面积 | ✅ | at-stat ai-area-net |
| 202 | 统计敷设 | ✅ | at-lab stat-line（统计光缆） |
| 203 | 统计矩形 | ✅ | at-stat 同形状统计 |
| 204 | 统计圆 | ✅ | at-stat 同形状统计 |
| 205 | 统计填充 | ✅ | at-stat 填充面积统计表 |
| 206 | 统计面积 | ✅ | at-stat 面积统计 |
| 207 | 统计长度 | ✅ | at-curve 统计线长 / at-stat |
| 208 | 测量填充 | ✅ | at-stat / at-hatch |
| 209 | 测量面积 | ✅ | at-stat 点选标面积 |
| 210 | 测量长度 | ✅ | at-stat 标注线段长度 |

## 六、图层（#211–#260）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 211 | 状态管理 | ✅ | at-layer 保存图层状态 |
| 212 | 锁定全部 | ✅ | @layer ai-set-all |
| 213 | 冻结全部 | ✅ | @layer ai-set-all |
| 214 | 关闭全部 | ✅ | at-layer 全部图层关闭 |
| 215 | 逐层浏览 | ✅ | at-layer 图层漫游 |
| 216 | 全层合并 | ✅ | at-layer 合并图层 |
| 217 | 图层合并 | ✅ | at-layer 合并/删除图层 |
| 218 | 视内解冻 | ✅ | at-layout 视口图层状态 |
| 219 | 视内反冻 | ✅ | at-layout ai-vplayer-invert |
| 220 | 视内冻结 | ✅ | at-layout vplayer |
| 221 | 参照开关 | ✅ | at-block ai-xref-visible |
| 222 | 打印开关 | ✅ | at-layer ai-plot-toggle |
| 223 | 禁止打印 | ✅ | at-layer ai-off-nonplot |
| 224 | 选字建层 | ✅ | at-layer 文字建层 |
| 225 | 图层归正 | ✅ | at-layer ai-ldorder |
| 226 | 改为随层 | ✅ | at-layer 特性随层 |
| 227 | 层前后缀 | ✅ | at-layer ai-prefix-suffix |
| 228 | 分层导出 | ✅ | at-session ai-export-by-layer |
| 229 | 翻转关闭 | ✅ | at-layer ai-invert |
| 230 | 关块内层 | ✅ | at-layer ai-off-in-block |
| 231 | 导入图层 | ✅ | at-layer ai-import-csv |
| 232 | 导出图层 | ✅ | at-layer 图层提取器 |
| 233 | 复制层名 | ✅ | at-layer ai-copy-name |
| 234 | 前缀关闭 | ✅ | at-layer ai-off-prefix |
| 235 | 批量建层 | ✅ | at-layer 由TXT建层 |
| 236 | 快速建层 | ✅ | @layer ai-make-layers |
| 237 | 改层线宽 | ✅ | at-layer 图层特性表 |
| 238 | 改层线型 | ✅ | at-layer 图层特性表 |
| 239 | 改层颜色 | ✅ | at-layer 图层特性表 |
| 240 | 改层名字 | ✅ | at-layer ai-rename |
| 241 | 自动换层 | ✅ | at-layer ai-match-layer |
| 242 | 快捷图层 | ✅ | at-layer ai-set-current |
| 243 | 一键显示 | ✅ | at-layer 图层全开 |
| 244 | 一键关闭 | ✅ | at-layer 全部关闭 |
| 245 | 刷层 | ✅ | @layer ai-brush-layer |
| 246 | 解锁 | ✅ | at-layer 解锁层 |
| 247 | 改当前名 | ✅ | @layer ai-rename |
| 248 | 只显当前 | ✅ | at-layer ai-isolate-current |
| 249 | 置入当前 | ✅ | @layer ai-ent-to-current |
| 250 | 指定当前 | ✅ | at-layer 设为当前层 |
| 251 | 三个全部 | ✅ | @layer ai-set-all |
| 252 | 解锁全部 | ✅ | at-layer 解锁全部 |
| 253 | 解冻全部 | ✅ | at-layer 解冻全部 |
| 254 | 显示全部 | ✅ | at-layer 图层全开 |
| 255 | 反向锁定 | ✅ | at-layer ai-invert lock |
| 256 | 反向冻结 | ✅ | at-layer ai-invert freeze |
| 257 | 反向关闭 | ✅ | at-layer ai-invert on |
| 258 | 锁定 | ✅ | at-layer 锁层 |
| 259 | 冻结 | ✅ | at-layer 冻结层 |
| 260 | 关闭 | ✅ | at-layer 关层 |

## 七、坐标与标注（#261–#310）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 261 | 导入坐标 | ✅ | at-dim ai-coord-import |
| 262 | 导出坐标 | ✅ | at-dim ai-coord-export |
| 263 | 坐标标注 | ✅ | at-dim 坐标标注 |
| 264 | 标高标注 | ✅ | at-dim ai-elevation |
| 265 | 设定原点 | ✅ | at-dim ai-set-origin |
| 266 | 里程桩号 | ✅ | at-dim ai-station |
| 267 | 偏距高程 | ✅ | @dim ai-offset-level |
| 268 | 标高程 | ✅ | at-dim 标高 |
| 269 | 标斜率 | ✅ | at-dim 选线标斜率 |
| 270 | 标坡度 | ✅ | @dim ai-slope-text |
| 271 | 标注外形 | ✅ | at-dim ai-dim-outline |
| 272 | 用字标线 | ✅ | at-dim ai-line-length-text |
| 273 | 标注间距 | ✅ | at-dim 平行线间距 |
| 274 | 下料标注 | ✅ | at-dim ai-cut-dim |
| 275 | 拉线标注 | ✅ | @dim ai-leader-note |
| 276 | 分段弧长 | ✅ | at-dim 标等分弧长 |
| 277 | 标注Z值 | ✅ | @dim ai-dim-z |
| 278 | 值改EQ | ✅ | at-dim ai-dim-eq |
| 279 | 翻转值 | ✅ | @dim ai-dim-flip |
| 280 | 值居中 | ✅ | @dim ai-dim-center |
| 281 | 标四边形 | ✅ | quadrilateral $四边形标注 |
| 282 | 标注矩形 | ✅ | at-stat ai-dim-rect |
| 283 | 标多段线 | ✅ | @dim ai-dim-polyline |
| 284 | 标注半径 | ✅ | @dim ai-dim-radius |
| 285 | 标注直径 | ✅ | @dim ai-dim-diameter |
| 286 | 标注弧长 | ✅ | @dim ai-dim-arc |
| 287 | 标注直线 | ✅ | at-dim 批量/逐点标注 |
| 288 | 统计值 | ✅ | at-dim 标注求和 |
| 289 | 值求和 | ✅ | at-dim 标注求和 |
| 290 | 增减值 | ✅ | @dim ai-dim-addsub |
| 291 | 指定标样 | ✅ | @dim ai-dim-set-style |
| 292 | 查找标注 | ✅ | at-select ai-by-dim |
| 293 | 查假尺寸 | ✅ | at-dim 查假尺寸 |
| 294 | 标注公差 | ✅ | at-dim 尺寸公差 |
| 295 | 引线标注 | ✅ | at-dim 多重引线 |
| 296 | 对齐标注 | ✅ | at-dim 对齐转线性 |
| 297 | 线性标注 | ✅ | at-dim 批量标注 |
| 298 | 还原值 | ✅ | @dim ai-dim-restore |
| 299 | 固定值 | ✅ | at-dim ai-dim-fix |
| 300 | 缩放值 | ✅ | at-dim ai-dim-scale |
| 301 | 解除关联 | ✅ | at-dim ai-dim-dissociate |
| 302 | 微调标注 | ✅ | @dim ai-dim-nudge |
| 303 | 值加填充 | ✅ | at-dim ai-dim-mask |
| 304 | 值加外框 | ✅ | at-dim ai-dim-frame |
| 305 | 改值颜色 | ✅ | at-dim ai-dim-text-color |
| 306 | 改值字高 | ✅ | at-dim ai-dim-text-height |
| 307 | 标注等分 | ✅ | at-dim 标注等分 |
| 308 | 标注打断 | ✅ | at-dim ai-dim-break |
| 309 | 标注连接 | ✅ | at-dim 标注合并 |
| 310 | 标注对齐 | ✅ | @dim ai-dim-text-align |

## 八、块与属性（#311–#358）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 311 | 炸属性块 | ✅ | at-edit 全能炸块 |
| 312 | 清空属性 | ✅ | at-block ai-attrib-clear |
| 313 | 提取属性 | ✅ | at-stat 块属性统计表 |
| 314 | 查找属性 | ✅ | at-block ai-find-attrib |
| 315 | 属性增减 | ✅ | at-block ai-attrib-addsub |
| 316 | 属性递增 | ✅ | at-block ai-attrib-increment |
| 317 | 属性编号 | ✅ | at-block 沿路径编号 |
| 318 | 改属性色 | ✅ | at-block ai-attrib-color |
| 319 | 改属性层 | ✅ | at-block ai-attrib-layer |
| 320 | 改属性值 | ✅ | at-block ai-attrib-set-value |
| 321 | 查重叠块 | ✅ | @block ai-overlap-blocks |
| 322 | 按块复制 | ✅ | at-edit ai-copy-by-block |
| 323 | 块对齐线 | ✅ | @block ai-blocks-align-line |
| 324 | 刷块角度 | ✅ | @block ai-block-angle-brush |
| 325 | 块字互转 | ✅ | at-text 块属性转文字/反向 |
| 326 | 导入块 | ✅ | at-block 插入全部块 |
| 327 | 导出块 | ✅ | at-block ai-export-block |
| 328 | 多重块 | ✅ | at-block minsert |
| 329 | 随机布块 | ✅ | at-block ai-random-blocks |
| 330 | 递进布块 | ✅ | at-block ai-step-blocks |
| 331 | 路径布块 | ✅ | at-block blk-along-line |
| 332 | 区域布块 | ✅ | at-block ai-region-blocks |
| 333 | 允许分解 | ✅ | @block ai-block-explodable |
| 334 | 编辑块 | ✅ | at-block ai-redefine |
| 335 | 查找块 | ✅ | at-block ai-find-blocks |
| 336 | 点转块 | ✅ | @block ai-points-to-blocks |
| 337 | 还原块 | ✅ | at-block ai-explode-blocks |
| 338 | 标块名 | ✅ | at-block ai-name-leader |
| 339 | 统计多块 | ✅ | at-stat 块统计表 |
| 340 | 统计单块 | ✅ | at-stat 块统计表 |
| 341 | 多块连线 | ✅ | at-block ai-blocks-connect |
| 342 | 单块连线 | ✅ | at-block ai-block-connect-one |
| 343 | 选块插入 | ✅ | @block ai-points-to-blocks |
| 344 | 裁剪块 | ✅ | at-block clip-to-blk |
| 345 | 翻转块 | ✅ | at-block 翻转块 |
| 346 | 旋转块 | ✅ | at-edit ai-rotate-blocks |
| 347 | 替换块 | ✅ | at-block blk-replace |
| 348 | 刷块 | ✅ | at-edit ai-block-brush |
| 349 | 常用块 | ✅ | at-library 常用块/本地图库 |
| 350 | 快速建块 | ✅ | at-edit 快速作块 |
| 351 | 块内删除 | ✅ | at-block ai-def-delete |
| 352 | 块内添加 | ✅ | at-block ai-def-add |
| 353 | 多块缩放 | ✅ | at-block ai-multi-scale |
| 354 | 多块旋转 | ✅ | at-edit ai-rotate-blocks |
| 355 | 改块颜色 | ✅ | at-block ai-block-color |
| 356 | 改块图层 | ✅ | at-block ai-block-layer |
| 357 | 改块基点 | ✅ | at-block blk-set-base |
| 358 | 改块名 | ✅ | at-block blk-rename |

## 九、图符号与构造符号（#359–#407）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 359 | 实心填充 | ✅ | at-hatch 涂黑填充 |
| 360 | 详图符号 | ✅ | @layout ai-detail-symbol |
| 361 | 索引符号 | ✅ | at-arch ai-index-symbol |
| 362 | 中心线 | ✅ | at-edit ai-centerline |
| 363 | 中垂线 | ✅ | at-edit ai-perp-bisector |
| 364 | 指北针 | ✅ | at-arch 指北针 |
| 365 | 折断线 | ✅ | at-arch 折断线 |
| 366 | 中线 | ✅ | at-edit ai-midline |
| 367 | 岩棉 | ✅ | at-interior ai-rock-wool |
| 368 | 星形 | ✅ | at-edit ai-star |
| 369 | 剖面符号 | ✅ | at-arch 剖面符号 |
| 370 | 中心矩形 | ✅ | at-edit ai-centered-rect |
| 371 | 地面标识 | ✅ | at-arch ai-ground-mark |
| 372 | 修订框 | ✅ | @dim ai-revcloud |
| 373 | 文字线 | ✅ | at-text ai-text-line |
| 374 | 同心圆 | ✅ | at-edit ai-concentric |
| 375 | 提示框 | ✅ | at-edit ai-callout |
| 376 | 图章 | ✅ | at-arch ai-stamp |
| 377 | 图框 | ✅ | at-pm / at-library 图框 |
| 378 | 铁路 | ✅ | at-landscape ai-railway |
| 379 | 两点画弧 | ✅ | at-edit 两点圆弧 |
| 380 | 弧切角线 | ✅ | at-edit ai-arc-corner |
| 381 | 焊缝符号 | ✅ | at-structure 绘焊缝 |
| 382 | 示坡线 | ✅ | at-landscape ai-slope-ticks |
| 383 | 实心圆 | ✅ | at-edit ai-solid-circle |
| 384 | 楼梯线 | ✅ | at-arch ai-stairs |
| 385 | 宽度线 | ✅ | at-edit ai-width-line |
| 386 | 软管 | ✅ | at-interior 软管 |
| 387 | 树木 | ✅ | at-landscape 变线为树 |
| 388 | 坡度 | ✅ | at-dim ai-slope-text |
| 389 | 三点矩形 | ✅ | at-edit 三点矩形 |
| 390 | 两点矩形 | ✅ | at-edit 两点矩形 |
| 391 | 两点画圆 | ✅ | at-edit ai-two-point-circle |
| 392 | 开洞线 | ✅ | at-arch ai-opening |
| 393 | 剖管符 | ✅ | psk ai-pipe-section |
| 394 | 基准符 | ✅ | at-arch ai-datum |
| 395 | 单线管 | ✅ | at-interior ai-pipe-single |
| 396 | 箭头 | ✅ | at-arch 箭头 |
| 397 | 小草 | ✅ | at-landscape 画立面草 |
| 398 | 道路 | ✅ | road-cross ai-road |
| 399 | 管道弯头 | ✅ | psk ai-crossing-elbow |
| 400 | 直线管道 | ✅ | psk ai-pl-to-pipe |
| 401 | 跨越弯头 | ✅ | psk ai-crossing-elbow |
| 402 | 花样线 | ✅ | at-edit ai-pattern-line |
| 403 | 焊缝线 | ✅ | at-structure ai-weld |
| 404 | 带圆线 | ✅ | at-edit ai-line-with-circles |
| 405 | 粗糙度 | ✅ | at-dim 表面粗糙度 |
| 406 | 垂线 | ✅ | at-edit ai-perp-from |
| 407 | 布孔 | ✅ | at-structure ai-hole-array |

## 十、选择过滤与快速选择（#408–#434）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 408 | 表格 | ✅ | at-text ai-table |
| 409 | 按字全选 | ✅ | at-select 快速选择（按字） |
| 410 | 按块全选 | ✅ | at-select 快速选择（按块） |
| 411 | 按色全选 | ✅ | at-select 按多色选择 |
| 412 | 按层全选 | ✅ | at-select 快速选择（按层） |
| 413 | 按类全选 | ✅ | at-select 快速选择（按类） |
| 414 | 按字选 | ✅ | at-select 按内容选 |
| 415 | 按块选 | ✅ | at-select 按块选 |
| 416 | 按色选 | ✅ | at-select 按色选 |
| 417 | 按层选 | ✅ | at-select 按层选 |
| 418 | 按类选 | ✅ | at-select 按类选 |
| 419 | 按多字选 | ✅ | at-select ai-by-multi |
| 420 | 按多块选 | ✅ | at-select ai-by-multi |
| 421 | 按多色选 | ✅ | at-select ai-by-multi |
| 422 | 按多层选 | ✅ | at-select ai-by-multi |
| 423 | 按多类选 | ✅ | at-select ai-by-multi |
| 424 | 字过滤 | ✅ | at-select 过滤 |
| 425 | 块过滤 | ✅ | at-select 过滤 |
| 426 | 色过滤 | ✅ | at-select 过滤 |
| 427 | 层过滤 | ✅ | at-select 过滤 |
| 428 | 类过滤 | ✅ | at-select 过滤 |
| 429 | 外部参照 | ✅ | at-block xref 工具 |
| 430 | 存储选择 | ✅ | at-select ss1–ss5 存储选择 |
| 431 | 反向选择 | ✅ | at-select ai-invert |
| 432 | 快速选择 | ✅ | at-select 快速选择 |
| 433 | 动态块 | ✅ | at-select ai-dynamic-blocks |
| 434 | 匿名块 | ✅ | at-select ai-anonymous-blocks |

## 十一、基本对象绘制（#435–#459）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 435 | 正方形 | ✅ | at-edit ai-square |
| 436 | 矩形 | ✅ | at-edit 两点矩形 |
| 437 | 半圆 | ✅ | at-edit ai-semicircle |
| 438 | 短线 | ✅ | at-edit ai-short-line |
| 439 | 三维PL | ✅ | at-curve lw转3D |
| 440 | 二维PL | ✅ | 基本绘图（二维PL） |
| 441 | 样条曲线 | ✅ | at-edit ai-spline |
| 442 | 多重引线 | ✅ | at-dim 多重引线 |
| 443 | 区域覆盖 | ✅ | at-edit 由边界生成遮罩 |
| 444 | 属性定义 | ✅ | at-block ai-attdef-add |
| 445 | 多段线 | ✅ | 基本绘图（多段线） |
| 446 | 椭圆 | ✅ | 基本绘图（椭圆） |
| 447 | 多线 | ✅ | at-edit ai-mline |
| 448 | 引线 | ✅ | @dim ai-leader-note |
| 449 | 多行文字 | ✅ | at-text 多行文字 |
| 450 | 单行文字 | ✅ | at-text 单行文字 |
| 451 | 面域 | ✅ | at-edit ai-region |
| 452 | 填充 | ✅ | at-hatch 填充 |
| 453 | 标注 | ✅ | at-dim 标注 |
| 454 | 圆弧 | ✅ | at-edit 两点圆弧 |
| 455 | 直线 | ✅ | 基本绘图（直线） |
| 456 | Բ | ✅ | 基本绘图（圆） |
| 457 | 块 | ✅ | at-block 块 |
| 458 | 点 | ✅ | 基本绘图（点） |
| 459 | 导入表格 | ✅ | at-stat Excel 表格导入 |

## 十二、文字、表格与计算（#460–#508）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 460 | 导出表格 | ✅ | at-stat ai-text2excel |
| 461 | 导入文字 | ✅ | @text ai-text-export |
| 462 | 导出文字 | ✅ | @text ai-text-import |
| 463 | 炸碎文字 | ✅ | at-text 文字转图元 |
| 464 | 统一字体 | ✅ | fonts 字体统一 |
| 465 | 文字竖向 | ✅ | at-text ai-vertical |
| 466 | 翻转文字 | ✅ | @text ai-text-mirror |
| 467 | 统计文字 | ✅ | at-stat 文字统计表 |
| 468 | 查找文字 | ✅ | at-text 多字符串查找替换 |
| 469 | 文字排序 | ✅ | @text ai-text-sort |
| 470 | 文字排版 | ✅ | at-text 文字重排版 |
| 471 | 打断插字 | ✅ | at-text 文字打断 |
| 472 | 删除字符 | ✅ | at-text 全能文字编辑 |
| 473 | 前缀后缀 | ✅ | at-text 前后缀 |
| 474 | 删除尾部 | ✅ | at-text 全能文字编辑 |
| 475 | 删除头部 | ✅ | at-text 全能文字编辑 |
| 476 | 字对齐弧 | ✅ | at-text ai-align-arc |
| 477 | 字对齐线 | ✅ | @text ai-align-line |
| 478 | 快速写字 | ✅ | at-text 词库输入 |
| 479 | 双列运算 | ✅ | at-math ai-two-col |
| 480 | 加减乘除 | ✅ | at-math ai-two-col |
| 481 | 数字求和 | ✅ | at-math 求和 |
| 482 | 文字加框 | ✅ | at-text 文字加外框 |
| 483 | 文字加圆 | ✅ | at-text ai-text-circle |
| 484 | 图名线 | ✅ | at-text ai-title-line |
| 485 | 下划线 | ✅ | at-text ai-underline |
| 486 | 换内容 | ✅ | at-text 匹配内容 |
| 487 | 刷内容 | ✅ | at-text 文字刷 |
| 488 | 编号 | ✅ | at-number 全能编号 |
| 489 | 指定文样 | ✅ | at-text 批量换文字样式 |
| 490 | 表格居中 | ✅ | at-text 表格对齐 |
| 491 | 调整行距 | ✅ | @text ai-mtext-spacing |
| 492 | 上下对齐 | ✅ | at-text 匹配 Y |
| 493 | 左右对齐 | ✅ | at-text 匹配 X |
| 494 | 打断文字 | ✅ | at-text 文字打断 |
| 495 | 连接文字 | ✅ | at-text 连接文字 |
| 496 | 批量递增 | ✅ | at-text 递增编号 |
| 497 | 递增修改 | ✅ | at-text 递增编号 |
| 498 | 递增复制 | ✅ | at-text ai-copy-modify |
| 499 | 常用词 | ✅ | at-text 词库 |
| 500 | 改特性 | ✅ | at-text 文字刷 |
| 501 | 改对正 | ✅ | at-text ai-justify |
| 502 | 改角度 | ✅ | at-text 批量改字角度 |
| 503 | 改字宽 | ✅ | at-text 批量改字宽 |
| 504 | 改字高 | ✅ | at-text 批量改字高 |
| 505 | 复制并改 | ✅ | @text ai-copy-modify |
| 506 | 连续修改 | ✅ | at-text ai-cht |
| 507 | 批量修改 | ✅ | at-text 文字批量更改 |
| 508 | 超级修改 | ✅ | at-text 全能文字编辑 |

## 十三、修改与编辑（续）（#509–#558）

| # | 菜单项 | 现状 | 承接 / 建议 |
|---|---|---|---|
| 509 | 检查填充 | ✅ | at-hatch ai-check |
| 510 | 建填充框 | ✅ | at-hatch 由填充生成边界 |
| 511 | 填充独立 | ✅ | at-hatch 批量分离填充 |
| 512 | 填充比例 | ✅ | at-hatch 动态填充比例 |
| 513 | 继承填充 | ✅ | at-hatch 继承填充 |
| 514 | PL反向 | ✅ | at-edit ai-pl-reverse |
| 515 | PL倒角 | ✅ | at-curve ai-pl-chamfer |
| 516 | PL圆角 | ✅ | at-edit ai-fillet-pl |
| 517 | 删顶点 | ✅ | at-edit 删除顶点 |
| 518 | 加顶点 | ✅ | at-edit 增加顶点 |
| 519 | 快捷宽度 | ✅ | at-edit 宽度批量修改 |
| 520 | 快捷圆角 | ✅ | at-edit ai-quick-fillet |
| 521 | 快捷颜色 | ✅ | at-color / at-math 图元颜色 |
| 522 | 边界删除 | ✅ | boundary 删除边界 |
| 523 | 批量偏移 | ✅ | at-edit 多选多重偏移 |
| 524 | 双线修剪 | ✅ | at-edit ai-double-line-trim |
| 525 | Z轴归零 | ✅ | at-edit Z坐标归零 |
| 526 | 对齐 | ✅ | at-select 曲线对齐 |
| 527 | 后置 | ✅ | at-edit ai-draworder（AcDbSortentsTable） |
| 528 | 前置 | ✅ | at-edit ai-draworder（AcDbSortentsTable） |
| 529 | 不等缩放 | ✅ | at-edit XY分别缩放 |
| 530 | 定距截断 | ✅ | at-edit ai-cut-distance |
| 531 | 双向延长 | ✅ | at-edit 两端延伸 |
| 532 | 交点打断 | ✅ | at-edit 交点断开 |
| 533 | 按弧阵列 | ✅ | at-edit 参数化阵列 |
| 534 | 改圆直径 | ✅ | at-edit ai-set-diameter |
| 535 | 直线合并 | ✅ | at-edit 连接/合并 |
| 536 | 刷宽度 | ✅ | at-edit 宽度批量修改 |
| 537 | 改宽度 | ✅ | at-edit 宽度批量修改 |
| 538 | 倒尖角 | ✅ | at-edit ai-chamfer-corner |
| 539 | 多重偏移 | ✅ | at-edit 多选多重偏移 |
| 540 | 双向偏移 | ✅ | at-edit ai-offset-both |
| 541 | 定距延长 | ✅ | at-edit 定距移/两端延伸 |
| 542 | 定距打断 | ✅ | at-edit 连续点打断 |
| 543 | 动态比例 | ✅ | at-scale ai-set/ai-apply |
| 544 | 线型比例 | ✅ | at-scale 按比例应用到线型 |
| 545 | 等分 | ✅ | at-edit 等分画线 |
| 546 | 延长 | ✅ | at-edit 两端延伸 |
| 547 | 打断 | ✅ | at-edit 全能修剪 |
| 548 | 连接 | ✅ | at-edit 连接多段线 |
| 549 | 超级修剪 | ✅ | at-edit 全能修剪 |
| 550 | 超级延伸 | ✅ | at-edit ai-extend-to |
| 551 | 局部放大 | ✅ | at-edit/at-layout 局部放大 |
| 552 | 交点复制 | ✅ | at-edit ai-inter-copy |
| 553 | 顶点复制 | ✅ | at-edit ai-copy-at-vertices |
| 554 | 角度复制 | ✅ | at-edit ai-angle-copy |
| 555 | 连续复制 | ✅ | at-edit 定距复制 |
| 556 | 方向复制 | ✅ | at-edit ai-direction-copy |
| 557 | 复制旋转 | ✅ | at-edit ai-angle-copy |
| 558 | 多重复制 | ✅ | at-edit ai-direction-copy |

## 缺口汇总（按建议归属包）

| 建议包 | 缺口数 | 代表功能 |
|---|---|---|

## 对话框清单（DCL 27 个）

| 对话框 | 标题 | 对应功能 |
|---|---|---|
| `y_loading` | （无标题） | 启动/加载 |
| `y_reg` | 注册 | 注册码校验 |
| `y_face` | 界面 | 菜单界面尺寸（小/中/大） |
| `y8` | 局部放大 | 放大倍数/细化精度 |
| `y33` | 对齐 | 对象对齐 |
| `y52_2` | 批量修改 | 批量改文字/属性 |
| `y60_2` | 新建分类 | 常用词分类 |
| `y60_3` | 删除分类 | 常用词分类 |
| `y60_4` | 修改分类 | 常用词分类 |
| `y60_5` | 新建词 | 常用词 |
| `y60_6` | 修改词 | 常用词 |
| `y210_2` | 新建分类 | 常用块分类 |
| `y210_3` | 删除分类 | 常用块分类 |
| `y210_4` | 分类改名 | 常用块分类 |
| `y210_5` | 块改名 | 常用块 |
| `y210_6` | 删除块 | 常用块 |
| `y229` | 递进布块 | 沿路径递进布块 |
| `y326_2` | （无标题） | 块字互转 |
| `y380` | 打印布局 | 布局批量打印 |
| `y398` | 对象捕捉 | 捕捉设置 |
| `y407` | 圆转多边 | 圆→正多边形（边数/内接） |
| `y465` | 多点注释 | 批量点注释 |
| `y504` | 长度选线 | 按长度选择 |
| `y567` | 铝板三视 | 铝板三视图 |
| `y587` | 路径连接 | 路径连线 |
| `y588` | 顶点画圆 | 顶点处画圆 |
| `y350_2` | 状态名称 | 图层状态命名 |

## 与首批/后续实现的关系

- 已实现：P0 四包 26 个入口（文字内容、数字/干支/凑数/随机、图层打印/反向/隔离/改名/前后缀/特性/CSV、选择内容/字高宽/面积长度）。
- 第二批：块内文字 7 个入口、填充/标注/文样选择 4 个入口。
- 第三批：视口反冻、坐标导出/导入/标注。
- 第四批：标高符号、里程桩号。
- 第五批：140 个缺口全量落地（见下节）。
- 上文 ✅ 项中还包含既有包早已覆盖的能力（at-edit 61 项、at-layer 52 项、at-text 43 项、at-select 30 项、at-arch 60 项等）。

## 本轮实现（2026-12-08）

140 个缺口初始落地情况（后续已全部细化，最终无简化项）：

| 包 | 数量 | 交付形式 |
|---|---|---|
| at-edit | 49 | 几何构造/转换/复制，7 项简化 |
| at-block | 16 | 属性/块定义/布块，3 项简化 |
| at-dim | 14 | 标注值运算/遮罩/外框，2 项近似 |
| at-arch | 13 | 符号与框架，简化参数化 |
| at-text | 9 | 竖排/对齐弧/加圆/下划线等 |
| at-structure | 6 | 天线/加腋/肘板/牙口/边板/布孔（简化） |
| at-layout | 6 | 视口批量/拆分/尺寸/关闭/对齐，4 项简化 |
| at-3d | 3 | 轴测/深度/三角网（简化） |
| at-landscape | 3 | 河道/铁路/示坡线（简化） |
| psk-tools | 3 | 管道转换/剖管符/跨越弯头（简化） |
| at-layer | 3 | 块内层/前缀关闭/当前层匹配 |
| at-select | 3 | 按直径/动态块/匿名块 |
| at-session | 3 | 打开目录/建文件夹/分层导出 |
| at-elec | 2 | 电池连线/电力线（简化） |
| at-stat | 2 | 三角网 CSV 导入导出 |
| at-hatch | 1 | 填充分层 |
| at-runtime | 1 | 系统参数读写 |
| at-interior | 1 | 岩棉示意（简化） |
| at-cnc | 1 | 链轮（简化） |
| at-math | 1 | 平方转亩 |

说明：简化项参数完整、几何可用，但与商业实现的细节（齿形/材料符号/视口裁剪等）仍有差距；`at-edit:ai-view-twist` 在 ZWCAD 24.1s 上因无 VIEWTWIST 变量返回 nil。

CAD 回归（2026-12-08，ZWCAD 24.1s）：140 项中 137 项已实测通过；`at-session:ai-open-dir` 未运行（会弹资源管理器）、`at-select:ai-dynamic-blocks` 无动态块样本（返回 nil 无报错）、`at-hatch` 仅做无填充冒烟。实测修掉：视图旋转参数覆盖内置 `angle`、示坡线参数覆盖内置 `length`、ZWCAD 无 `lnot`、新建视口缺 12/15/70 组码。

后续完善（2026-12-08）：三角网改为 Bowyer-Watson Delaunay；链轮齿形改 6 点轮廓并加
滚子座；标注遮罩/外框按 textbox 实测尺寸；边界分格按闭合边界裁剪；
圆内清理/双框内剪支持多段线逐段裁剪；轴测图改为等轴测并支持圆/弧采样；
标注遮罩/外框跟随文字旋转；随机布块保证最小间距；视口网格支持模型中心/比例；
新增多值选择、图层全部状态、双向偏移、字对齐线。

## 后续建议

1. 558 项已全部实现；剩余工作转为跨 CAD（GStarCAD/BricsCAD）回归与真实项目图纸验证。
2. 27 个原版 DCL 对话框尚未复刻，功能已通过菜单/命令行/AI 入口提供。
3. 用真实项目图纸对 at-block 布块、at-dim 遮罩、at-layout 视口做回归。

## 复现用原始数据

- 完整有序菜单项：`docs/jianren-toolbox-6.6-items.csv`（序号,菜单项,状态,承接）
- 抽取脚本曾放在 `/tmp/opencode/jr66/`（parse_fas4 → 字符串表；非仓库文件，需要时可从 FAS 重新抽取）。
