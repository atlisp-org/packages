# at-session 功能扩展计划

来源：iMini / SLdesign 复现（`docs/imini-reproduce-plan.md`、`docs/sldesign-reproduce-plan.md`）。

## 第三轮（2026-11-17）

- ✅ 批量清理 `ai-purge-dwgs`（多 DWG 打开→PURGEALL→保存→关闭，支持 dry 清单）。
- ✅ 批量转码 `ai-convert-encoding`（ADODB.Stream，GBK↔UTF-8；输出带 BOM）。
- ✅ PLT(HPGL) 导入 `ai-plt-to-dwg`（PU/PD/PA）。
- ✅ 图纸保护/解除 `ai-seal-drawing` / `ai-unseal-drawing`（SOLID 遮罩 + 全图层锁）。
- ⬜ 批量图纸目录/图纸集属性编辑（依赖 SheetSet COM，暂缓）。

## 文件工具2（session-extra.lsp，2026-12-08）

- ✅ `at-session:ai-open-dir`：打开图纸目录（非 Windows 跳过 startapp）。
- ✅ `at-session:ai-make-folder`：建目录，已存在视为成功。
- ✅ `at-session:ai-export-by-layer`：按图层批量 `-WBLOCK` 导出 DWG。
- 菜单「文件工具2」3 项；`atlisp-lint` 0 error；**未 CAD 实测**。

## CAD 实测（2026-12-08）

- 建夹、分层导出通过（VLA WBlock 生成 EXP.dwg）；open-dir 会弹资源管理器窗口，未在远程机运行。

## 补充六（2026-12-08）

- 新增提文件名（vl-filename-base DWGNAME）。CAD 实测返回 Drawing2。

## 查找文件（file-search.lsp，2026-12-19）

- ✅ `at-session:ai-search-files`：复用 `file:search` 多根递归搜索，返回完整路径表。
- ✅ `at-session:search-roots`：配置 `at-session:search-roots` + 当前 `DWGPREFIX` 去重过滤。
- ✅ `at-session:search-files-ui`：DCL 对话框按通配符搜索、显示数量、选中打开（4 单位防抖）。
- ✅ 菜单「文件工具2 → 查找文件」。
- ✅ `session-extra.lsp` 的 `@session:split` 改为复用 `string:split`。
- 依赖 lib：`file:search`（`src/file/search.lsp`）、`system:open-file`（`src/system/open-file.lsp`）。
- `atlisp-lint` 0 error；**未 CAD 实测**。
