;;; 演示案例 04：智能建筑点位/台账/场景/校验 → bms.json
;;; 入口：(haozhuyi-demo:case04 "w:/tmp/demo04/bms.json")
(defun haozhuyi-demo:case04 (path / pts led sc val ex)
  "运行案例 04，返回摘要 alist；失败返回 nil。"
  "alist 或 nil"
  "(haozhuyi-demo:case04 \"w:/tmp/demo04/bms.json\")"
  (if (null at-bms:ai-export)
      (progn (princ "\n[case04] 缺少 at-bms。") nil)
      (progn
        (setq pts (at-bms:ai-point-list nil nil)
              led (at-bms:ai-device-ledger nil nil)
              sc (at-bms:ai-scene-matrix nil)
              val (at-bms:ai-validation nil nil)
              ex (at-bms:ai-export path nil))
        (list (cons "points" (length pts))
              (cons "devices" (cdr (assoc "total" led)))
              (cons "scenes" (if sc (length (cdr (assoc "scenes" sc))) 0))
              (cons "validation" (length (cdr (assoc "violations" val))))
              (cons "export" ex)))))
