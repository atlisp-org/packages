;;; at-bms/energy.lsp — 能耗计量点位

(defun at-bms:--energy-p (p / blk typ)
  "是否计量表计点位。"
  "T / nil"
  "(at-bms:--energy-p '((\"type\" . \"计量表计\")))"
  (setq typ (cdr (assoc "type" p))
        blk (cdr (assoc "block" p)))
  (or (equal typ "计量表计")
      (and blk (or (at-bms:--wild-p blk "METER*")
                   (at-bms:--wild-p blk "电表*")
                   (at-bms:--wild-p blk "水表*")))))

(defun at-bms:ai-energy-points (ss opts / rows pt out row)
  "AI 入口：筛选能耗计量点位。
返回 (((\"meter\" . id) (\"type\" . 类型) (\"floor\" . ...) (\"room\" . ...)
(\"point\" . ...) (\"protocol\" . ...))...)，无计量点位返回 nil。"
  "list 或 nil"
  "(at-bms:ai-energy-points nil nil)"
  (setq rows (at-bms:ai-point-list ss opts) out nil)
  (foreach p rows
    (if (at-bms:--energy-p p)
        (setq out (cons (list (cons "meter" (cdr (assoc "id" p)))
                              (cons "type" (if (and (cdr (assoc "energy" p)) (/= "" (cdr (assoc "energy" p)))) (cdr (assoc "energy" p)) "计量表计"))
                              (cons "floor" (cdr (assoc "floor" p)))
                              (cons "room" (cdr (assoc "room" p)))
                              (cons "point" (cdr (assoc "point" p)))
                              (cons "protocol" (cdr (assoc "protocol" p))))
                        out))))
  (if out (reverse out)))

(defun at-bms:energy-points (/ rows)
  "命令入口：打印能耗点位。"
  "list 或 nil"
  "(at-bms:energy-points)"
  (setq rows (at-bms:ai-energy-points nil nil))
  (princ (strcat "\n===== 能耗计量点位（" (itoa (length rows)) " 个）====="))
  (foreach r rows
    (princ (strcat "\n" (cdr (assoc "meter" r)) " [" (cdr (assoc "type" r)) "] "
                   (cdr (assoc "floor" r)) " " (cdr (assoc "room" r)))))
  (princ)
  rows)
