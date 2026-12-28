# at-layer 功能扩展计划

> @lisp图层。图层开关/冻结/锁定其它、解锁/解冻全部、选图进层，及 iMini 图层增强命令复现。
> v1.2.18，自研，依赖 base。

## 1. 概览
- 版本 1.2.17 / 分类 通用 / 依赖 base
- 规模：at-layer.lsp（菜单+6 个原有函数）+ layers-ext.lsp（27 个扩展函数，含 4 个辅助）
- 菜单分 5 组（图层开关/实体/状态/编辑/整理），共 29 项，每组 ≤8 项

## 2. 现状功能清单（原有）
| 函数 | 功能 |
|---|---|
| @layer:off-other | 关闭其它图层 |
| @layer:frozen-other | 冻结其它图层 |
| @layer:lock-other | 锁定其它图层 |
| @layer:unlock-all | 解锁全部图层 |
| @layer:thaw-all | 解冻全部图层 |
| @layer:ent-to-clayer / c:ent2clayer | 选图进层（特性随层） |

## 3. 已实现（本轮新增，layers-ext.lsp）

复现 iMini 工具集图层增强命令，每个命令 = 交互入口 + `ai-` 无交互入口：

| # | iMini 命令 | 新增函数 | 说明 |
|---|---|---|---|
| 1 | mini_layerstates 图层状态管理 | save-state / restore-state / state-list + ai-save-state / ai-restore-state / ai-state-list + current-states | 状态存 `*layer-states*`（开/冻结/锁定），按名称区分多份；恢复时先解锁→设冻结→设开关→再锁定 |
| 2 | 隐藏实体 | hide-ents / show-hidden + ai-hide / ai-show-hidden | 被关层记 `*layer-hidden*`，重复不记录，当前层被关时切 0 层 |
| 3 | mini_IsolateObjects 独立显示 | isolate / un-isolate + ai-isolate / ai-un-isolate | 被关层记 `*layer-iso*` |
| 4 | mini_lockobjects 锁定实体 | lock-ents / unlock-ents / unlock-ents-all / is-locked? / locked-list + ai-lock / ai-unlock / ai-unlock-all + ensure-app | xdata 标记机制（应用名 LAYERLOCK + 1000 码） |
| 5 | 清理双$层 | kill-dollar + ai-kill-dollar | 删名称含 $$ 的图层及实体，keep=1 实体移 0 层 |
| 6 | 层名大小写 | strcase + ai-strcase | 新建目标层(复制颜色/线型/标志位)→移实体→删旧层；目标层已存在则并入 |
| 7 | mini_layer_bycolor 按颜色分层 | by-color + ai-by-color | 层名 前缀+颜色号（默认 颜色N），BYLAYER/BYBLOCK 跳过 |
| 8 | mini_ldorder 按图层调整绘图顺序 | ldorder + ai-ldorder | 逐实体 vla-MoveToFront/MoveToBack |
| 9 | lm_LayerExtract 图层提取器 | extract + ai-extract | CSV：层名/颜色/线型/线宽/开/冻结/锁定/实体数 |

辅助：ents-ify（实体参数规范化）、layers-by-ents、join、set-layer-on（容错开关层）、replace-str、csv-quote。

## 3.1 本轮新增（layer-create.lsp，论坛需求 87384 / 42764）

| 函数 | 说明 |
|---|---|
| `@layer:ai-layers-from-file file prefix` | 从 TXT 逐行读图层名建层，跳过空行/`#`/`;` |
| `@layer:ai-layer-from-text ents prefix` | 以 TEXT/MTEXT 内容为图层名建层 |
| `@layer:layers-from-file` / `@layer:layer-from-text` | 交互入口 |

图层名清洗：非法字符 `< > / \ " : ; ? * | , =` 逐位替换为 `_`；长度截到 250。

CAD 实测：TXT 含 `WALL`、`A/B`、`COLUMN` → `X-WALL`、`X-A_B`、`X-COLUMN`；
文字 `MEETING` → 图层 `MEETING`。

## 4. 未实现

| 项 | 优先级 | 说明 |
|---|---|---|
| layer_key 数字面板（mini_layer_key 新建图层快捷键面板） | P2 | 需 DCL 界面 + 用户配置，iMini 为独立面板，工作量较大 |
| lman 图层管理器（依赖 ET 电子表格控件） | P2 | 依赖 ActiveX 电子表格控件（ET），本环境不可用，明确不实现 |
| 锁定实体反应器（vlr-command-end 拦截编辑） ✅ 2026-12-28 | P2 | 在既有 xdata 标记 + 查询函数（@layer:is-locked? / @layer:locked-list）基础上新增 `@layer:lock-snapshot-*` 快照与 `vlr-command-reactor`（commandWillStart/Ended/Cancelled/Failed）拦截：锁定实体被修改时 entmod 回快照、被删除时撤销删除/entmake 重建；`@layer:ai-lock` 自动启用，解锁清空后自动停止，可用 `@layer:ai-lock-reactor` 手动开关（MCP/agent 环境可关闭仅保留标记） |
| 图层状态管理-切换（lxx_laman 式一键切换两份状态） ✅ 2026-12-28 | P2 | 已实现 `@layer:ai-toggle-state` / `@layer:toggle-state`（缺省 A/B 两份状态，自动判断当前状态并切换，缺失槽位自动用当前状态填充），菜单「图层状态」新增「切换两份状态」 |
| 视口级图层状态（mini_vplayers 等） ✅ 2026-12-28 | P2 | 已实现 `layer-vplayer.lsp`：`@layer:ai-vp-freeze/thaw` 用 VPLAYER 按视口冻结/解冻，`@layer:ai-vplayer` / `ai-vplayer-query` / `ai-vplayer-apply` / `ai-vplayer-match` 保存与恢复视口图层状态（xdata APPID LAYERVP + 内存兜底），含交互入口与菜单「视口图层」 |

## 5. 验证记录
- 2026-10-29：atlisp-lint 0 错误（at-layer.lsp 60 警告/7 信息、layers-ext.lsp 12 警告/29 信息，均为风格类）；dialect 陷阱脚本通过。
- CAD 实测待做：`@I at-layer` 安装后按 README「AI 调用」表逐项冒烟（save/restore-state、isolate、lock/unlock、kill-dollar、strcase、by-color、ldorder、extract）。

## 三领设计（SLdesign）复现 ✅ 2026-11-17

来源：`/media/data/Public/raw/SLdesign/`（分析见 `docs/sldesign-reproduce-plan.md`）。

- 新增文件：`merge.lsp`
- 新增能力：图层合并（并入目标层并删除空层）、按层删除图元
- 全部提供无交互 AI 入口与 `C:` 命令，菜单已注册，`atlisp-lint` 0 error。

## 第三轮（2026-11-17）

- ✅ 图层连击：`layer-tools.lsp`（SLLAYOFF/ON/FRZ/THW/LCK/ULK/ISO/LCKISO/CUR + 全部三连），
  含 A/Z/S/Q/U 选项与状态快照撤销；AI 入口 `@layer:ai-freeze/thaw/layer-current/lock-others/off-all/on-all/free-all`。
- 已知限制：屏幕菜单层名列表（iMini 的 MAILAYERxx 机制）未复现，改为直接点实体/选层名输入。

## 公众号需求：图层特性清单（✅ 2026-11-28）

- 新增 `props-table.lsp`：`@layer:ai-props-table` / `@layer:props-table` / `C:LAYTB`。
- 已有 `@layer:ai-extract` 负责 CSV；本功能负责落图成表。

## 2026-12 贱人工具箱图层类补缺（layer-extra.lsp，已完成）

来源：贱人工具箱 6.6 菜单「打印开关/禁止打印/反向关闭/只显当前/复制层名/层前后缀/改层名字/导入图层」。

- `@layer:ai-plot-toggle` / `@layer:ai-off-nonplot`：图层打印开关、关闭非打印层。
- `@layer:ai-invert`：开关/冻结/锁定状态反向。
- `@layer:ai-isolate-current`：只显当前层（记入 `*layer-iso*`，可用 `@layer:ai-un-isolate` 恢复）。
- `@layer:ai-copy-name`：层名复制到剪贴板。
- `@layer:ai-rename` / `@layer:ai-prefix-suffix`：单层改名、批量加前后缀。
- `@layer:ai-set-props`：字符串键 alist 批量改 color/linetype/lineweight/plot/on/freeze/lock。
- `@layer:ai-import-csv`：导入与 `@layer:extract` 同格式的 CSV。

菜单「图层扩展」8 项；`atlisp-lint` 0 error。

CAD 实测（2026-12-08，ZWCAD 24.1s）：9 个入口全部通过（临时层 L1/L2/L3 +
CSV 两行）——打印开关改 `plot-p`、`ai-off-nonplot` 只关不可打印层、
`ai-invert` 开关取反并二次取反复原、`ai-isolate-current` 只留当前层并写入
`*layer-iso*`、`ai-copy-name` 返回 `L1\nL2`、`ai-rename`/`ai-prefix-suffix`
改 `L1→L1X`、`L2→P-L2`、`ai-set-props` 颜色改 3、
`ai-import-csv` 建出 CSV1（色 5/线宽 25/开）与 CSV2（色 2/线宽 13/关+锁）。
CSV 首次导入返回 nil 是 Windows 端 SMB 目录缓存未刷新（`findfile` 看不到新文件），
等缓存过期后同一命令正常，不是代码问题。

## 图层扩展2（layer-extra2.lsp，2026-12-08）

- `@layer:ai-off-in-block`：关块内层，块定义实体 + 嵌套块 + 属性组码 8 汇总，
  当前层跳过，返回关闭表。
- `@layer:ai-off-prefix`：按前缀关闭图层（当前层自动跳过）。
- `@layer:ai-match-layer`：自动换层（当前层 = 第一个选中实体的图层）。
- 菜单「图层扩展2」3 项；`atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 3/3 通过：关块内层、前缀关闭（颜色变 -7）、当前层匹配。

## 补充（2026-12-08）

- 新增 `@layer:ai-set-all` 与全部打开/关闭/冻结/解冻/锁定/解锁/复位命令（菜单「图层扩展3」）；实测 77 个图层批量修改成功。

## 补充五（2026-12-08）

- 新增快速建层、刷层、置入当前；改当前名复用 ai-rename；CAD 实测 3/3 通过。

## 补充八（2026-12-08）

- 自动换层 `@layer:ai-match-layer` 实测返回 QA，状态提升为完整实现。

## 补充九（2026-12-08）

- 图层顺序 `@layer:ai-ldorder` 改用 AcDbSortentsTable 的 MoveToTop/MoveToBottom（ZWCAD 无 vla-MoveToFront/MoveToBack），CAD 实测 QA/QB 前置、QA 后置均返回图层名。
- 新增 `@layer:ai-set-current`（按名称设为当前层，不存在则创建），菜单「图层快捷」；实测返回 NEWLAY。

## 补充十（2026-12-28）

- ✅ 图层状态管理-切换（lxx_laman 式一键切换两份状态）：新增 `@layer:ai-toggle-state` / `@layer:toggle-state`
  与辅助 `@layer:states-equal-p`；缺省 A/B 两份状态，自动比较当前状态并切到另一份，缺失槽位自动用当前状态填充；
  菜单「图层状态」新增「切换两份状态」。

## 补充十一（2026-12-28）

- ✅ 视口级图层状态（mini_vplayers 等）：新增 `layer-vplayer.lsp`
  - `@layer:ai-vp-freeze` / `@layer:ai-vp-thaw`：调用 `VPLAYER` 在指定视口内冻结/解冻图层，
    只影响该视口，不改图层表全局冻结状态。
  - `@layer:ai-vplayer`：设置视口图层状态并保存到视口 xdata（APPID `LAYERVP`，分批 1000 组码）
    及会话内存表，立即应用；`@layer:ai-vplayer-query` 查询、`@layer:ai-vplayer-apply` 恢复、
    `@layer:ai-vplayer-match` 源视口状态刷到其它视口。
  - 交互入口 `@layer:vplayer-freeze` / `@layer:vplayer-thaw` / `@layer:vplayer` /
    `@layer:vplayer-match`，菜单新增「视口图层」组 4 项。
  - `pkg.lsp` 增加文件与 AI 命令声明，README 增加「视口图层状态」说明。

## 补充十二（2026-12-28）

- ✅ 锁定实体反应器（vlr-command-end 拦截编辑）：在 `layers-ext.lsp` 中为每个锁定实体保存
  entget 快照，新增 `@layer:lock-reactor-start/stop`、`@layer:lock-reactor-enabled-p`、
  `@layer:ai-lock-reactor`。命令开始/结束/取消/失败回调检查快照，修改用 `entmod` 恢复、
  删除用 `entdel` 撤销删除（失败则 `entmake` 重建）；`@layer:ai-lock` 自动启用，
  解锁全部后自动停止，可手动关闭以兼容 MCP/agent 仅用标记的场景。`pkg.lsp` 增加 AI 命令声明，
  README 更新说明与 AI 调用表。
