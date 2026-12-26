;;; at-bms/ledger.lsp — 设备台账汇总

(defun at-bms:ai-device-ledger (ss opts / points rows hit entry out total)
  "AI 入口：按 type/model/floor 汇总设备台账。
返回 ((\"total\" . n) (\"rows\" . (((\"type\" . ...) (\"model\" . ...)
(\"floor\" . ...) (\"count\" . n)) ...)))。无点位返回 total=0、rows=nil。"
  "alist"
  "(at-bms:ai-device-ledger nil nil)"
  (setq points (at-bms:ai-point-list ss opts)
        rows nil total 0)
  (if points
      (foreach p points
        (setq total (+ total 1))
        (setq entry (list (cons "type" (cdr (assoc "type" p)))
                          (cons "model" (cdr (assoc "model" p)))
                          (cons "floor" (cdr (assoc "floor" p)))))
        (setq hit nil)
        (foreach r rows
          (if (and (null hit)
                   (equal (cdr (assoc "type" r)) (cdr (assoc "type" entry)))
                   (equal (cdr (assoc "model" r)) (cdr (assoc "model" entry)))
                   (equal (cdr (assoc "floor" r)) (cdr (assoc "floor" entry))))
              (setq hit r)))
        (if hit
            (setq rows (mapcar '(lambda (r)
                                  (if (and (equal (cdr (assoc "type" r)) (cdr (assoc "type" hit)))
                                           (equal (cdr (assoc "model" r)) (cdr (assoc "model" hit)))
                                           (equal (cdr (assoc "floor" r)) (cdr (assoc "floor" hit))))
                                      (list (cons "type" (cdr (assoc "type" r)))
                                            (cons "model" (cdr (assoc "model" r)))
                                            (cons "floor" (cdr (assoc "floor" r)))
                                            (cons "count" (1+ (cdr (assoc "count" r)))))
                                      r))
                              rows))
            (setq rows (cons (append entry (list (cons "count" 1))) rows)))))
  (list (cons "total" total) (cons "rows" (reverse rows))))

(defun at-bms:device-ledger (/ r)
  "命令入口：打印设备台账。"
  "alist"
  "(at-bms:device-ledger)"
  (setq r (at-bms:ai-device-ledger nil nil))
  (princ (strcat "\n===== 设备台账（共 " (itoa (cdr (assoc "total" r))) " 台）====="))
  (foreach row (cdr (assoc "rows" r))
    (princ (strcat "\n" (cdr (assoc "type" row)) " / "
                   (cdr (assoc "floor" row)) " / "
                   (cdr (assoc "model" row)) " x" (itoa (cdr (assoc "count" row))))))
  (princ)
  r)
