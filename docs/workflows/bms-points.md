# 工作流：智能建筑点位/台账/场景

1. 输入：`ROOM` 房间边界与文字标签 + 设备点位块（LIGHT/AC/ACS/CCTV/PANEL/METER 等）；
   场景 CSV（`场景,触发条件,设备编号,动作,备注`）。
2. 工具序列：
```lisp
(at-bms:ai-point-list nil nil)
(at-bms:ai-device-ledger nil nil)
(at-bms:ai-validation nil nil)
(at-bms:ai-scene-matrix '((\"file\" . \"w:/.../scene.csv\")))
(at-bms:ai-export \"w:/out/bms.json\" '((\"file\" . \"w:/.../scene.csv\")))
```
3. 期望输出：`atlisp.bms.v1`（points/ledger/scenes/energy/summary）与校验报告。
4. 失败处理：无匹配块返回 nil+princ；场景文件不存在返回 nil；房间外点位 room=""；
   不涉及控制器/协议通信，不做设备选型结论。
