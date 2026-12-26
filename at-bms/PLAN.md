# at-bms 计划 / 已知问题

## 已完成（0.1.0，2026-12-25）
- `bms.lsp`（规则/属性别名/房间归属/JSON）、`points.lsp`、`ledger.lsp`、`scene.lsp`、
  `energy.lsp`、`menus.lsp`、`scene-sample.csv`。
- AI 入口：`ai-point-list` / `ai-device-ledger` / `ai-scene-matrix` / `ai-energy-points` /
  `ai-export`（`atlisp.bms.v1`）；菜单「@智能建筑」。
- 不涉及控制器/协议通信，不做系统集成施工图设计。

## 待办（Q2 B4）
- P1：点位/台账出表（懒加载 `at-stat`/`table`）、规则文件导入导出、点位校验。
- P2：与 `at-digital` 交付包 `bms.json` 附件联动；与 `at-elec`/`at-hvac` 回路/负荷结果合并演示。

## 0.1.0 补充（2026-12-25，B4）
- `export.lsp` 增加 `ai-export`/`ai-export-rules`/`ai-import-rules`；
  `extend.lsp` 增加 `ai-validation`/`ai-scene-table`/`ai-handover-fragment`；
  `at-digital:ai-handover-build` 支持 `include-bms`。
