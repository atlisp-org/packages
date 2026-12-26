# at-site 计划 / 已知问题

## 已完成（0.1.0，2026-12-25）
- `at-site.lsp` 公共工具（图层/图元/JSON）、`crane.lsp`、`site.lsp`、`stats.lsp`、`menus.lsp`。
- AI 入口：`ai-tower-crane` / `ai-site-road` / `ai-site-fence` / `ai-site-temp-area` /
  `ai-site-quantities` / `ai-site-export`（`atlisp.site.v1`）。
- 施工场地最小切片，不含规范验算/塔吊防碰撞计算。

## 待办
- P2：交互式 `tower-crane`/`site-road`/`site-fence`/`site-temp` 命令补充（当前仅 `site-stats` 命令）。
- P2：塔吊覆盖/最小间距/临建防火间距校验与 `at-digital` 交付包 `site.json` 附件。
