# cmd-ext PLAN

> 分层：vendor
> 本文件由 2026-12-08 架构盘点生成，作为最小占位；后续按实际维护情况补充。

## 现状

- `pkg.lsp` / `README.md` 已存在，当前版本 0.0.4。
- 包内 `.lsp`：2 个（`pkg.lsp` 清单 + `cmd-ext.lsp` 映射数据），业务函数
  0 个，AI 入口 0 个。
- 分层：vendor；PLAN 覆盖要求：最小。
- 形态：纯数据映射包。`cmd-ext.lsp` 只定义全局表 `cmd-ext:cmds`（约 141 条
  `(汉字别名 CAD命令)` 键值对），加载时通过
  `(setq @:*hidden-voices* (append @:*hidden-voices* cmd-ext:cmds))` 追加到
  内核的隐藏命令别名表，由内核把汉字别名解析为对应的 CAD 原生命令；包本身
  不定义 `defun`、不注册菜单、无配置项、无资源文件。
- 依赖：`base`（内核需提供 `@:*hidden-voices*` 全局变量；若变量未初始化，
  `append` 会按空表处理，但别名能否生效取决于内核是否消费该变量）。
- 无 `test.lsp`，无独立子模块；验证依赖静态 lint + CAD 临时图纸实测。

## 待办

- [x] P2 补充本包的已知问题、扩展点与测试说明。✅ 2026-12-29：
  已基于 `cmd-ext.lsp` / `pkg.lsp` / `README.md` 逐项核对映射表，在 PLAN.md
  增补「已知问题」「扩展点」「测试说明」三节，并同步更新 README.md 的
  映射数量、已知限制与测试说明（本次仅补充文档，未改动 `.lsp` 运行逻辑，
  保持 `cmd-ext:cmds` 数据与 `@:*hidden-voices*` 追加方式兼容）。

## 已知问题

> 以下问题来自对 `cmd-ext.lsp` 映射表的逐行静态核对，未在真机 CAD 上逐项
> 复现；修复映射或内核联动前应先按「测试说明」在临时图纸中验证。

### P0
- （暂无）

### P1
- **部分汉字别名映射到错误命令**（按语义核对，需真机/用户确认后修正）：
  - `线性标注` → `DIMALIGNED`（对齐标注），`对齐标注` → `DIMANGULAR`
    （角度标注）：线性/对齐/角度三者错位，通常应为 `DIMLINEAR` /
    `DIMALIGNED` / `DIMANGULAR`。
  - `标注直径` → `TEXTEDIT`（编辑文字），应为 `DIMDIAMETER` 一类标注命令。
  - `删除约束` 出现两次且映射不同：一处 → `DIMDIAMETER`（与上一项疑似
    错位），另一处 → `DELCONSTRAINT`（约束删除）；最终以哪条生效取决于
    内核查找顺序。
  - `延伸` → `EXTRUDE`（拉伸/拉伸实体），而真正的 `EXTEND` 映射被注释在
    下方；`倒角` 同时映射 `CHAMFER` 与 `FILLET`（后者应为圆角）。
  - `轨迹建块` → `MEASURE`（定距等分/测量），名称与命令语义不一致。
  - `复制`（`COPY`）、`删除`（`ERASE`）等同名同值条目重复出现。
- **空别名与格式瑕疵**：
  - `("" VSCURRENT)` 与 `(""SURFNETWORK)` 两个条目汉字别名为空字符串；
    用户无法按汉字名调用，且空别名若进入内核别名表可能造成匹配歧义。
  - 行 `(""SURFNETWORK)` 字符串与符号之间缺少空白分隔（当前
    `atlisp-lint` 0 error，但依赖 AutoLISP 读取器容错，建议补空格并补
    中文名或删除条目）。
- **映射数量与文档不符**：README 原写「支持 200+ 汉字命令」，实际映射表约
  141 条（含 2 条空别名、4 组重复汉字别名、135 个非空唯一汉字别名、133 个
  去重后的 CAD 命令），已随本次文档更新修正为实际数量。
- **完全依赖内核 `@:*hidden-voices*` 约定**：本包只做表追加，不定义命令、
  不提供解析函数；若宿主/内核版本未消费 `@:*hidden-voices*`，加载后无任何
  可见效果，也没有提示。重复加载本包会把 `cmd-ext:cmds` 再次 `append`，
  产生重复条目（当前无去重/标记）。
- **跨 CAD/版本命令可用性未校验**：表内包含 `3DWALK`、`MESHSMOOTH`、
  `SURFBLEND`、`CONSTRAINTBAR`、`MLEADER`、`MATBROWSEROPEN`、`TOOLPALETTES`
  等较新或平台差异命令，AutoCAD 2006+/ZWCAD/GStarCAD/BricsCAD 不一定全部
  存在，输入后可能出现「未知命令」；没有按 CAD 版本过滤或能力探测。
- **无 AI/无交互入口**：包无任何 `defun`，AI agent 或脚本无法查询别名表、
  校验映射或按别名执行；只能依赖 CAD 命令行交互输入。

### P2
- **未提供菜单与快捷键**：`cmd-ext.lsp` 顶部保留了 `@:add-menu` 示例注释，
  但实际未注册菜单/面板项；`docs/catalog.json` 统计到的 `menus` 字段来自
  静态扫描注释/历史数据，不代表有可用菜单。别名只能键盘输入。
- **拼音/首字母别名未实现**：`pkg.lsp` 描述写「输入汉字或拼音即可绘图」，
  但映射表只有汉字别名，没有拼音/首字母变体（如 `y`/`yuan` → CIRCLE），
  实际拼音支持取决于内核或输入法。
- **可配置性缺失**：用户无法关闭个别别名、覆盖映射或追加自有别名（只能
  改源码或在内核层扩展 `@:*hidden-voices*`）。
- **数据组织可维护性**：整张表为单个 `setq` 大列表，含大量注释掉的旧条目
  （AutoCAD R13/R14/2000/2004/2007 别名清单）；无分组、无注释说明字段
  （如命令对应中文名/分类），新增/修正条目易引入重复和错位。
- **无自动化测试**：包内无 `test.lsp`/纯逻辑自测，只能靠 lint、静态脚本
  核对表和 CAD 中手工输入汉字验证；`atlisp-lint` 不检查映射语义。

## 扩展点

- **P1 修正映射表**：按 AutoCAD/ZWCAD 官方命令中文名核对并修正
  `线性标注`/`对齐标注`/`标注直径`/`删除约束`/`延伸`/`倒角` 等条目；
  为 `EXTEND`（延伸）、`FILLET`（圆角）、`DIMLINEAR`、`DIMDIAMETER`、
  `DELCONSTRAINT` 恢复唯一正确别名；删除 `复制`/`删除` 重复项；为空别名
  `SURFNETWORK`/`VSCURRENT` 补中文名或移除；补回 `(""SURFNETWORK)` 的空白
  分隔。地图/分区整理（3D、标注、块、图层、修改、文字等）并保留历史注释
  于独立分组。
- **P1 幂等加载与内核联动**：加载时先判断 `@:*hidden-voices*` 是否已含
  `cmd-ext:cmds`（或用包级标记变量）避免重复 `append`；若内核变量不存在
  可给出 `princ` 提示或延迟注册。长期可与内核约定统一的别名注册接口
  （如 `@:register-voice`），由内核负责去重、覆盖优先级与拼音匹配。
- **P2 拼音/首字母支持**：为每条映射增加拼音/首字母别名，或提供可选的
  生成函数（如从汉字表维护拼音字段）；保持纯数据表可被服务端扫描。
- **P2 无交互查询/校验入口**：新增命名空间 `cmd-ext:` 下的返回数据的
  函数，例如 `(cmd-ext:list)` 返回 `cmd-ext:cmds` 副本、
  `(cmd-ext:lookup "圆")` 返回命令字符串、`(cmd-ext:validate)` 返回重复
  别名/空别名/未知命令的报告列表；均为无交互、不弹框、失败返回 nil 或
  报告列表，遵循 `packages/AGENTS.md` 的 AI 调用约定（docstring + README
  `## AI 调用` 表）。
- **P2 用户自定义扩展**：支持配置项或用户表（如 `cmd-ext:user-cmds`）追加/
  覆盖别名，加载顺序控制覆盖优先级；可选 `@:define-config` 开关控制整包
  启用。
- **P2 菜单/命令面板**：按分类注册常用汉字命令菜单，或在 README/包资源中
  提供完整别名速查表，方便 CAD 用户发现命令。
- **P3 版本/平台适配**：按 CAD 平台/版本筛选可用命令，或对缺失命令给出
  提示；补充可离线运行的 `test.lsp`/JSON 数据导出（校验重复、空值、命令
  清单），并接入 `scripts/` 静态检查。

## 测试说明

### 离线静态检查（每次改动必做）
```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file cmd-ext/cmd-ext.lsp --only-errors
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file cmd-ext/pkg.lsp --only-errors
# 包元数据 / 审计 / 生成物一致性
python3 scripts/check_package_meta.py cmd-ext
python3 scripts/audit_packages.py
python3 scripts/gen_capability_registry.py --check
python3 scripts/gen_ai_work_queue.py --check
python3 scripts/gen_compliance_rules.py --check
python3 scripts/eval_drawings.py --validate-only
# 空白检查
git -c core.whitespace=cr-at-eol diff --check
```
检查要点：`pkg.lsp` 的 `:NAME` 为 `cmd-ext` 且与目录名一致；`:FILES
"cmd-ext"` 对应 `cmd-ext.lsp`；源码 UTF-8；`cmd-ext.lsp` 只包含数据表与
`@:*hidden-voices*` 追加，不引入交互弹窗；本次未改动 `.lsp`，上述检查应
保持既有通过状态。

### 静态数据核对（无需启动 CAD）
```bash
# 解析 cmd-ext.lsp 中未注释的映射条目，核对数量/重复/空别名
python3 - <<'PY'
import re, collections
s = open('cmd-ext/cmd-ext.lsp', encoding='utf-8').read()
items = []
for i, line in enumerate(s.splitlines(), 1):
    t = line.split(';')[0].strip()
    if not t or t.startswith(('(setq', '(append', 'cmd-ext:')):
        continue
    m = re.search(r'\(\s*"([^"]*)"\s*([A-Za-z0-9_\-]+)\s*\)', t)
    if m:
        items.append((i, m.group(1), m.group(2)))
print('total:', len(items))
print('empty aliases:', [x for x in items if not x[1]])
seen = collections.defaultdict(list)
for i, a, c in items:
    seen[a].append((c, i))
print('dup:', {k: v for k, v in seen.items() if len(v) > 1})
print('unique aliases:', len({a for _, a, _ in items if a}))
print('unique cmds:', len({c.upper() for _, _, c in items}))
PY
```
预期当前基线：约 141 条映射；空别名 2 条（`VSCURRENT`、`SURFNETWORK`）；
重复汉字别名 4 组（倒角、复制、删除、删除约束）。修正映射后数量/重复项会
相应变化，应同步更新 README。

### CAD 真机 / 临时图纸实测
1. 新建临时文档（禁止使用用户当前图纸），执行 `@I cmd-ext` 或
   `(@:package-install "cmd-ext")`。
2. 在 CAD 命令行输入常见汉字别名，例如 `圆`、`直线`、`矩形`、`复制`、
   `移动`、`镜像`、`旋转`、`缩放`、`修剪`、`偏移`、`阵列`、`填充`、`图层`、
   `块定义`、`插入块`、`多行文本`、`打印`，预期分别进入 `CIRCLE`、`LINE`、
   `RECTANG`、`COPY`、`MOVE`、`MIRROR`、`ROTATE`、`SCALE`、`TRIM`、
   `OFFSET`、`ARRAY`、`HATCH`、`LAYER`、`BLOCK`、`INSERT`、`MTEXT`、`PLOT`
   命令提示；按 ESC 退出交互即可。
3. 通过 MCP 自动验证时（先 `new_document` 新建临时文档，测试后 `close_dwg`
   不保存，严禁修改用户当前图纸），可执行：
   ```lisp
   (list (length cmd-ext:cmds)
         (assoc "圆" cmd-ext:cmds)
         (assoc "直线" cmd-ext:cmds)
         (if (member (assoc "圆" cmd-ext:cmds) @:*hidden-voices*) T nil))
   ; 预期：长度约 141；查得 ("圆" CIRCLE) / ("直线" LINE)；T 表示已追加
   ```
   （若 `@:*hidden-voices*` 在 `@I cmd-ext` 后需重新读取，按实际加载顺序
   确认。）
4. 已知问题回归用例（修复后应通过）：
   - 输入 `对齐标注`/`线性标注`/`标注直径`/`删除约束`/`延伸`/`倒角`，核对
     实际进入的命令是否为期望的 `DIMALIGNED`/`DIMLINEAR`/`DIMDIAMETER`/
     `DELCONSTRAINT`/`EXTEND`/`CHAMFER`(或 `FILLET`)；
   - 连续两次加载 `cmd-ext`，确认 `@:*hidden-voices*` 不出现重复条目
     （修复幂等加载后）；
   - 在 AutoCAD 2006/ZWCAD/GStarCAD/BricsCAD 等不同宿主上输入含新命令的
     别名（如 `3维漫游`、`平滑网格`、`多重引线`），记录不支持的命令。
5. 测试结束关闭临时文档且不保存；不要修改或保存用户图纸。

> 2026-12-29 本次仅补充文档（PLAN.md / README.md），未改动 `.lsp` 运行
> 逻辑；已执行离线静态检查、包元数据/审计与 registry/work queue/合规/
> 基准 `--check`。尝试通过 MCP 新建 CAD 临时文档时宿主返回「应用程序正在
> 使用中」，未完成真机加载与命令实测；汉字命令执行与跨 CAD 命令可用性需按
> 上方步骤由人工/真机确认。
