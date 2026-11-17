# at-session 功能扩展计划

来源：iMini / SLdesign 复现（`docs/imini-reproduce-plan.md`、`docs/sldesign-reproduce-plan.md`）。

## 第三轮（2026-11-17）

- ✅ 批量清理 `ai-purge-dwgs`（多 DWG 打开→PURGEALL→保存→关闭，支持 dry 清单）。
- ✅ 批量转码 `ai-convert-encoding`（ADODB.Stream，GBK↔UTF-8；输出带 BOM）。
- ✅ PLT(HPGL) 导入 `ai-plt-to-dwg`（PU/PD/PA）。
- ✅ 图纸保护/解除 `ai-seal-drawing` / `ai-unseal-drawing`（SOLID 遮罩 + 全图层锁）。
- ⬜ 批量图纸目录/图纸集属性编辑（依赖 SheetSet COM，暂缓）。
