# 慕速对标 P0 室内夹具与基准（docs/bench/mucad）

MUCAD-P0-6A：建立 6 套室内夹具（平面/天花/立面/剖面/水电/排图）、离线评测脚本与 P0 新 `ai-*` 能力登记，接入 worker/CI 门禁。

## 目录

```
docs/bench/mucad/
  manifest.json                  # 夹具清单（6 套，类别齐全）
  fixtures/mucad-p0-<cat>.json   # atlisp.mucad-fixture.v1 夹具（输入/期望基线/阈值/失败用例）
  baseline-report.json           # --self-test 生成的基线报告（验证命令 + 未验证范围）
  README.md
```

| 夹具 | 类别 | 内容 | 关联 P0 能力（planned） |
|---|---|---|---|
| `mucad-p0-plan` | plan | 两居室平面：墙/门窗/房间/厨柜/衣柜/家具 | at-interior:ai-interior-plan、at-interior:ai-interior-cleanup |
| `mucad-p0-ceiling` | ceiling | 叠级/平顶/铝扣板 + 筒灯/风口 + 标高 | at-interior:ai-interior-plan |
| `mucad-p0-elevation` | elevation | 客厅/主卧立面、门窗/柜体/踢脚/楼板/索引 | at-interior:ai-elevation-from-plan |
| `mucad-p0-section` | section | 剖切位/方向/楼板/吊顶/柜体/剖面索引 | at-interior:ai-section-from-plan |
| `mucad-p0-mep` | mep | 卧室/客厅/卫生间/厨房强弱电 + 给排水点位、避让 | @elec:ai-place-points、@wsad:ai-place-points |
| `mucad-p0-sheet` | sheet | 5 张图排布到布局：图框/视口/图名/图号/图例/目录 | at-layout:ai-sheet-plan-detect/dry-run/apply/export-rule |

- 夹具为**离线合成**期望基线（`source = synthetic_offline` / `derived_from_plan`），不含私有图纸，禁止由输出反填期望。
- 契约：`docs/schemas/atlisp.mucad-fixture.v1.schema.json`，样例 `docs/schemas/examples/atlisp.mucad-fixture.v1.json`。
- 新入口能力登记在 `docs/capability-governance.json` 的 `planned` 对象；生成器输出到 `docs/capability-registry.json` 的 `planned_entries`，成熟度默认 `reference_only`（未实现源码、无真机证据，**不标 verified**）。实现对应 `(defun ns:ai-*)` 后须从 `planned` 移到 `capabilities`/`baseline`，否则 `--check` 失败。

## 评测

```bash
python3 scripts/validate_schemas.py
python3 scripts/eval_mucad.py --validate-only          # 夹具/manifest/能力登记契约校验
python3 scripts/eval_mucad.py --self-test              # 6 套夹具全量自动跑 + 扰动/治理回归守卫
python3 scripts/eval_mucad.py --self-test --report docs/bench/mucad/baseline-report.json
python3 scripts/eval_mucad.py --case mucad-p0-mep --pred /tmp/mep-pred.json
python3 scripts/test_eval_mucad.py
python3 scripts/gen_capability_registry.py --check
make mucad-check                                        # 以上门禁汇总
```

`--pred-dir` 约定：每个夹具预测结果命名 `<fixture-id>.json` 或 `<fixture-id>.result.json`。
评测指标：`layers/entities/rooms/texts/points/annotations/sheets` 的 recall/precision（按夹具阈值判定）；`--self-test` 会删除每类关键结果验证指标必须失败，并验证“无证据不得标 verified”。

## 未验证范围

- 6 套夹具为离线期望基线；P0 新 `ai-*`（工作台/排图/点位/标注/平立剖联动）尚未实现，未在 CAD 真机执行生成、回读、回滚与性能验证。
- 跨 CAD 平台（AutoCAD/ZWCAD/GStarCAD/BricsCAD）与大型室内项目图纸未验证。
- 评测仅作机器自检，不替代专业工程师审查。
