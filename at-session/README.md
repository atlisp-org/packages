# at-session - @lisp 会话管理

管理当前或历史打开的多个 DWG 文档，支持保存/恢复会话、批量打开关闭。

## 菜单命令

| 菜单路径 | 命令 | 说明 |
|---------|------|------|
| 会话管理 → 上班 | `(at-session:goto-work)` | 打开最近保存的"下班"会话 |
| 会话管理 → 恢复会话 | `(at-session:open)` | 打开最近保存的会话 |
| 会话管理 → 历史会话 | `(at-session:history)` | 从历史会话列表中选择并恢复 |
| 会话管理 → 保存会话 | `(at-session:save-current)` | 保存当前打开的所有 DWG 为一个会话 |
| 会话管理 → 关闭会话 | `(at-session:close)` | 关闭最近一次会话记录的所有 DWG |
| 会话管理 → 备份当前图纸 | `(at-session:backup-current)` | 复制当前 DWG 到「备份」目录，按份数清理旧备份 |
| 会话管理 → 下班 | `(at-session:knock-off)` | 保存当前会话为"下班"并关闭所有 DWG，退出 CAD |
| 会话管理 → 关所有dwg | `(at-session:save-and-close-all)` | 保存并关闭所有已打开的 DWG |
| 会话管理 → 打开目录 | `(at-session:open-directory-dwgs)` | 打开选定文件夹下的所有 DWG 文件 |

## 函数

| 函数 | 说明 |
|------|------|
| `at-session:read` | 从配置文件读取所有会话记录 |
| `at-session:write` | 将会话记录写入配置文件 |
| `at-session:goto-work` | 恢复"下班"时保存的会话 |
| `at-session:open` | 恢复最近一次会话 |
| `at-session:history` | 弹出列表选择历史会话恢复 |
| `at-session:save-current` | 保存当前打开的 DWG 列表为新会话 |
| `at-session:close` | 关闭最近会话记录的 DWG |
| `at-session:save-and-close-all` | 保存并关闭所有 DWG |
| `at-session:knock-off` | 保存"下班"会话并退出 CAD |
| `at-session:open-directory-dwgs` | 批量打开文件夹内所有 DWG |
| `at-session:backup-current` | 交互备份当前图纸（默认保留 10 份） |
| `at-session:ai-backup-current` | AI 入口：`(dest keep)`，返回备份路径，无交互 |
| `at-session:ai-save-timestamped` | AI 入口：`(dir)`，另存为 `原名[YYYYMMDD-HHMM].dwg`，返回路径 |
| `at-session:ai-rename-dwgs` | AI 入口：`(dir prefix suffix start step dry-run)`，批量重命名 DWG，返回点对表 |

## 典型工作流

1. **上班**：执行 `上班`，自动打开上次"下班"时的 DWG 文件
2. **工作中**：随时 `保存会话` 记录当前工作状态
3. **下班**：执行 `下班`，自动保存会话并关闭所有 DWG，退出 CAD

## 依赖

- `base`

## 安装

在 CAD 命令行执行：

```
@I at-session
```

或：

```
(@:package-install "at-session")
```

## 源文件

| 文件 | 说明 |
|------|------|
| `pkg.lsp` | 包清单定义 |
| `at-session.lsp` | 主程序源码（会话读写、打开关闭逻辑） |
| `stamped-save.lsp` | 时间戳另存（原名[YYYYMMDD-HHMM].dwg） |
| `rename-dwgs.lsp` | DWG 批量重命名（前缀+序号+后缀，支持试运行） |
| `session-extra.lsp` | 文件工具2（打开目录、新建文件夹、按图层导出） |
| `file-search.lsp` | 多根目录文件查找对话框与 AI 入口 |

## 作者

- **VitalGG** - vitalgg@gmail.com
- 版本: 0.1.9
- 分类: Efficiency tools
- 网站: http://atlisp.cn

## 文件输出（file-io.lsp，复现 SLdesign）

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-session:ai-save-dxf` | `file` | 当前图另存为 DXF，返回文件路径 |
| `at-session:ai-save-partial` | `p1 p2 file` | 窗口内图元导出为独立 DXF（局部存盘，ActiveX Export，不弹对话框） |
| `at-session:ai-quick-save` | — | 暂存：复制带时间戳的备份到 `backup/` |

命令：`SLDXF` 另存 DXF、`JBCP` 局部存盘、`SLQSAVE` 暂存备份。

> 导出使用 `Document.Export` + 临时选择集，不走 DXFOUT/WBLOCK 命令行提示，
> 避免 MCP/agent 调用时卡在交互对话框；局部存盘输出 DXF（需要 DWG 时在 CAD 中另存）。

```lisp
(at-session:ai-save-dxf "C:/tmp/out.dxf")
(at-session:ai-save-partial '(0 0) '(5000 5000) "C:/tmp/part")
(at-session:ai-quick-save)
```

> 实测（AutoCAD 2022 + 天正 T20）：`ssget "_W"` 只认当前视图内图元，窗口在屏幕外会返回空，
> 因此局部存盘改为遍历数据库后按 WCS 包围盒过滤（`at-session:window-ss`）。
> `Document.Export` 会自动追加扩展名，内部已去掉原扩展名后再导出。

## 批处理 / 图纸保护（batch.lsp、seal.lsp，2026-11-17）

| 函数 / 命令 | 作用 |
|---|---|
| `at-session:ai-purge-dwgs` | 批量打开目录内 DWG → PURGEALL×2 → 保存 → 关闭（`dry` 参数可先列清单） |
| `at-session:ai-convert-encoding` | 批量转码（ADODB.Stream，GBK↔UTF-8；UTF-8 带 BOM，CAD 可正常加载） |
| `at-session:gbk2utf8` / `utf82gbk` | 目录内 LSP 批量转码（交互） |
| `at-session:ai-plt-to-dwg` / `PLT2DWG` | HPGL(.plt) 按线段导入（PU/PD/PA，比例可调） |
| `at-session:ai-seal-drawing` / `SEAL` | 图纸保护：全图 SOLID 遮罩 + 全图层锁定 |
| `at-session:ai-unseal-drawing` | 解除保护：删 SEAL 层实体并解锁全部图层 |

```lisp
(at-session:ai-purge-dwgs "D:/图纸" T)          ;; 先看清单
(at-session:ai-convert-encoding '("a.lsp") "gb2312" "utf-8")
(at-session:ai-plt-to-dwg "a.plt" 0.0254 nil)
(at-session:ai-seal-drawing 1000)               ;; 保护（非文件加密）
```

## 文件工具2（session-extra.lsp，2026-12-08，未 CAD 实测）

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 打开当前目录 | `at-session:ai-open-dir [path]` | `startapp "explorer"`；path=nil 用 `DWGPREFIX`，非 Windows 跳过 |
| 新建文件夹 | `at-session:ai-make-folder path` | `vl-mkdir`，目录已存在也返回 T |
| 按图层导出 | `at-session:ai-export-by-layer dir [layers]` | 每层 `-WBLOCK` 导出为 `dir/<层名>.dwg` |

```lisp
(at-session:ai-open-dir nil)
(at-session:ai-make-folder "D:/out/layers")
(at-session:ai-export-by-layer "D:/out/layers" nil)   ;; => 导出图层名表
```

> 导出文件名用 `@session:sanitize` 替换 `<>:"/\|?*`；空图层跳过；
> 导出时临时把 `FILEDIA` 置 0。以上入口**未 CAD 实测**（仅静态 lint）。

## 查找文件（file-search.lsp，2026-12-19）

借鉴 CZWJ.VLX 的“查找文件”能力，改为配置驱动并复用 `lib` 的 `file:search` / `system:open-file`。

| 命令 | AI 入口 | 说明 |
|---|---|---|
| 文件工具2 → 查找文件 | `at-session:ai-search-files pattern roots max-depth max-results` | 多根递归查找文件，返回完整路径表或 nil |
| — | `at-session:search-roots` | 返回配置根目录 + 当前图纸目录 `DWGPREFIX` |

配置搜索根目录（分号分隔或表）：

```lisp
(@:set-config 'at-session:search-roots "D:/dwg;D:/lib")
(at-session:search-roots)
```

```lisp
(at-session:ai-search-files "*.dwg" nil 3 100)
(at-session:search-files-ui)
```

对话框中可输入通配符（支持 `;` 分隔多个模式），结果显示数量；选中结果按类型打开
（`.dwg/.dxf` 优先 `acad.exe`，其他用资源管理器）。

## AI 调用

| 函数 | 参数 | 说明 |
|---|---|---|
| `at-session:ai-search-files` | `pattern roots max-depth max-results` | 多根递归查找文件，`roots=nil` 用 `at-session:search-roots`，返回完整路径表或 nil |

```lisp
(at-session:ai-search-files "*.dwg" "D:/a;D:/b" 2 50)
```
