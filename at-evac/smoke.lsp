;;; ============================================================
;;; at-evac/smoke.lsp — 简化烟雾耦合（单向：烟 → 疏散）
;;; 支持两种输入：
;;;   1) smoke-zones：时间区间 + 矩形区域 + 能见度/CO/温度；
;;;   2) smoke：时间片 + 二维行表（visibility/co/temp）。
;;; 只做方案级自检，不替代 CFD/性能化消防分析。
;;; ============================================================
(vl-load-com)

(defun at-evac:smoke-at-point (zones pt tt / vis co temp active z
                               x1 y1 x2 y2 t0 t1)
  "矩形烟区在时间 tt/点 pt 的烟雾值；无烟返回 inactive。"
  "alist"
  "(at-evac:smoke-at-point zones '(0 0 0) 10.0)"
  (setq vis 999.0 co 0.0 temp 20.0 active nil)
  (foreach z zones
    (setq t0 (cdr (assoc "t0" z))
          t1 (cdr (assoc "t1" z))
          x1 (cdr (assoc "x1" z)) y1 (cdr (assoc "y1" z))
          x2 (cdr (assoc "x2" z)) y2 (cdr (assoc "y2" z)))
    (if (and (numberp t0) (numberp t1)
             (>= tt t0) (<= tt t1)
             (numberp x1) (numberp x2)
             (>= (car pt) (min x1 x2)) (<= (car pt) (max x1 x2))
             (>= (cadr pt) (min y1 y2)) (<= (cadr pt) (max y1 y2)))
        (progn
          (setq active T)
          (if (and (numberp (cdr (assoc "visibility" z)))
                   (< (cdr (assoc "visibility" z)) vis))
              (setq vis (cdr (assoc "visibility" z))))
          (if (and (numberp (cdr (assoc "co" z)))
                   (> (cdr (assoc "co" z)) co))
              (setq co (cdr (assoc "co" z))))
          (if (and (numberp (cdr (assoc "temp" z)))
                   (> (cdr (assoc "temp" z)) temp))
              (setq temp (cdr (assoc "temp" z)))))))
  (list (cons "visibility" vis)
        (cons "co" co)
        (cons "temp" temp)
        (cons "active" (if active T nil))))

(defun at-evac:smoke-slice (smoke tt / hit besttime s)
  "取时间 <= tt 的最近时间片；无则 nil。"
  "alist 或 nil"
  "(at-evac:smoke-slice smoke 30.0)"
  (setq hit nil besttime nil)
  (foreach s smoke
    (if (and (numberp (cdr (assoc "time" s)))
             (<= (cdr (assoc "time" s)) tt)
             (or (null besttime)
                 (> (cdr (assoc "time" s)) besttime)))
        (setq hit s besttime (cdr (assoc "time" s)))))
  hit)

(defun at-evac:smoke-cell (grid smoke zones tt idx
                           / s vis co temp iy ix vrow crow trow)
  "网格单元在时间 tt 的烟雾值；无烟返回 inactive。"
  "alist"
  "(at-evac:smoke-cell grid smoke zones 10.0 0)"
  (if smoke
      (progn
        (setq s (at-evac:smoke-slice smoke tt))
        (if (null s)
            (list (cons "visibility" 999.0) (cons "co" 0.0)
                  (cons "temp" 20.0) (cons "active" nil))
          (progn
            (setq iy (fix (/ idx (cdr (assoc "nx" grid))))
                  ix (rem idx (cdr (assoc "nx" grid)))
                  vrow (cdr (assoc "visibility" s))
                  crow (cdr (assoc "co" s))
                  trow (cdr (assoc "temp" s)))
            (setq vis (if vrow (nth ix (nth iy vrow)) 999.0)
                  co (if crow (nth ix (nth iy crow)) 0.0)
                  temp (if trow (nth ix (nth iy trow)) 20.0))
            (list (cons "visibility" (if (numberp vis) vis 999.0))
                  (cons "co" (if (numberp co) co 0.0))
                  (cons "temp" (if (numberp temp) temp 20.0))
                  (cons "active" T)))))
    (if zones
        (at-evac:smoke-at-point zones (at-evac:grid-cell-xy grid idx) tt)
      (list (cons "visibility" 999.0) (cons "co" 0.0)
            (cons "temp" 20.0) (cons "active" nil)))))

(defun at-evac:smoke-blocked-p (sm / vis co temp)
  "烟雾是否使单元/出口不可用。"
  "T 或 nil"
  "(at-evac:smoke-blocked-p sm)"
  (setq vis (cdr (assoc "visibility" sm))
        co (cdr (assoc "co" sm))
        temp (cdr (assoc "temp" sm)))
  (if (and (cdr (assoc "active" sm))
           (or (> temp (@:get-config '@evac:smoke-temp-limit))
               (> co (@:get-config '@evac:smoke-co-limit))
               (< vis (@:get-config '@evac:smoke-vis-block))))
      T nil))

(defun at-evac:smoke-speed-factor (sm / vis co)
  "烟雾导致的步行速度折减系数（1=无影响）。"
  "实数"
  "(at-evac:smoke-speed-factor sm)"
  (if (null (cdr (assoc "active" sm)))
      1.0
    (progn
      (setq vis (cdr (assoc "visibility" sm))
            co (cdr (assoc "co" sm)))
      (cond
        ((or (> co (@:get-config '@evac:smoke-co-limit))
             (< vis (@:get-config '@evac:smoke-vis-critical)))
         (@:get-config '@evac:smoke-speed-critical))
        ((< vis (@:get-config '@evac:smoke-vis-low))
         (@:get-config '@evac:smoke-speed-low))
        (t 1.0)))))

(defun at-evac:smoke-valid-p (smoke zones)
  "校验烟雾输入基本结构。"
  "T 或 nil"
  "(at-evac:smoke-valid-p smoke zones)"
  (cond
    (smoke
     (and (listp smoke)
          (numberp (cdr (assoc "time" (car smoke))))
          (listp (cdr (assoc "visibility" (car smoke))))))
    (zones
     (and (listp zones)
          (numberp (cdr (assoc "t0" (car zones))))
          (numberp (cdr (assoc "t1" (car zones))))))
    (t T)))
