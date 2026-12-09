# road-cross PLAN

## 2026-12-08 补充

- 新增 `road-cross:ai-road`：按中心线点表生成道路左右边线、中心线和可选人行道线（斜接偏移）。
  参数：`pts width sidewalk layer`；CAD 实测 3 点 / 路宽 4000 / 人行道 800 → 5 条 LWPOLYLINE，
  偏移距离 2000 / 2800 正确。
- 新增菜单「十字路口 > 直线道路」（`road-cross:road` 交互入口）。
- 原有 `rd/srd/sld` 十字路口生成器保持不变。
