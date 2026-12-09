# 跨 CAD 回归矩阵

当前主要验证环境：**ZWCAD/AutoCAD 兼容 24.1s (LMS Tech)**。目标平台：

| 能力 | ZWCAD 24.1s | GStarCAD | BricsCAD | AutoCAD 2006+ | 备注 |
|---|---|---|---|---|---|
| 基础加载/lint | ✅ | ⬜ | ⬜ | ⬜ | CI 只做静态检查 |
| `MoveToTop/Bottom` | ✅ AcDbSortentsTable | ⬜ | ⬜ | ⬜ | 部分 CAD 无 vla-MoveToFront |
| 视图 twist | ✅ UCS Z + PLAN | ⬜ | ⬜ | ⬜ | `VIEWTWIST` 只读 |
| 视口 twist | ✅ `TwistAngle` | ⬜ | ⬜ | ⬜ | ActiveViewport 无属性，视口对象有 |
| WBLOCK 导出 | ✅ 临时参照 + VLA | ⬜ | ⬜ | ⬜ | 需可写目录 |
| DIMBREAK | ✅ command-s | ⬜ | ⬜ | ⬜ | 固定 Auto 序列 |
| MTEXT 背景 | ✅ DXF 90/45/63 | ⬜ | ⬜ | ⬜ | 组码须在 1 前 |
| `ssget "_WP"` | ⚠ 受视图影响 | ⬜ | ⬜ | ⬜ | 已改用几何判断 |

## 执行建议

1. 每个平台跑 `tests/smoke-ai.lsp` 的 `(@tests:run-smoke)`。
2. 对 `at-dim`、`at-layout`、`at-block`、`road-cross` 做一次真实图纸回归。
3. 结果回填本表；未测平台不要标 ✅。
