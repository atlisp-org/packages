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

(defun at-evac:smoke-source-slices (grid source
                                    / nx ny cs units fire t0 dur slice speed
                                    maxr vis co temp falloff tt rad slices
                                    iy ix cx cy d ratio rv rc rt
                                    vrows crows trows vrow crow trow)
  "从火源生成简化径向烟雾时间片（非 CFD）。
source 键：point/t0/duration/slice/speed(m/s)/max-radius/visibility/co/temp/falloff。"
  "时间片表或 nil"
  "(at-evac:smoke-source-slices grid source)"
  (setq fire (cdr (assoc "point" source))
        t0 (if (numberp (cdr (assoc "t0" source))) (cdr (assoc "t0" source)) 0.0)
        dur (if (numberp (cdr (assoc "duration" source)))
                (cdr (assoc "duration" source)) 120.0)
        slice (if (and (numberp (cdr (assoc "slice" source)))
                       (> (cdr (assoc "slice" source)) 0.0))
                  (cdr (assoc "slice" source)) 10.0)
        speed (if (numberp (cdr (assoc "speed" source)))
                  (cdr (assoc "speed" source)) 1.0)
        maxr (if (numberp (cdr (assoc "max-radius" source)))
                 (cdr (assoc "max-radius" source)) 100000.0)
        vis (if (numberp (cdr (assoc "visibility" source)))
                (cdr (assoc "visibility" source)) 3.0)
        co (if (numberp (cdr (assoc "co" source))) (cdr (assoc "co" source)) 800.0)
        temp (if (numberp (cdr (assoc "temp" source)))
                 (cdr (assoc "temp" source)) 60.0)
        falloff (cdr (assoc "falloff" source))
        nx (cdr (assoc "nx" grid))
        ny (cdr (assoc "ny" grid))
        cs (cdr (assoc "cs" grid))
        units (if (numberp (cdr (assoc "units" grid)))
                  (cdr (assoc "units" grid)) 1000.0))
  (if (or (null fire) (not (numberp nx)) (not (numberp ny)))
      (progn (princ "\nat-evac: 火源或网格无效。") nil)
    (progn
      (setq tt t0 slices nil)
      (while (<= tt (+ t0 dur))
        (setq rad (min maxr (* speed (- tt t0) units))
              vrows nil crows nil trows nil iy 0)
        (while (< iy ny)
          (setq ix 0 vrow nil crow nil trow nil)
          (while (< ix nx)
            (setq cx (+ (cdr (assoc "x0" grid)) (* (+ ix 0.5) cs))
                  cy (+ (cdr (assoc "y0" grid)) (* (+ iy 0.5) cs))
                  d (at-evac:pt-dist fire (list cx cy))
                  ratio (if (> rad 0.0) (/ d rad) 1.0))
            (if (<= d rad)
                (progn
                  (if falloff
                      (setq rv (max 0.5 (* vis (+ 0.25 (* 0.75 ratio))))
                            rc (* co (- 1.0 (* 0.5 ratio)))
                            rt (* temp (- 1.0 (* 0.5 ratio))))
                    (setq rv vis rc co rt temp)))
              (setq rv 999.0 rc 0.0 rt 20.0))
            (setq vrow (cons rv vrow) crow (cons rc crow) trow (cons rt trow))
            (setq ix (1+ ix)))
          (setq vrows (cons (reverse vrow) vrows)
                crows (cons (reverse crow) crows)
                trows (cons (reverse trow) trows))
          (setq iy (1+ iy)))
        (setq slices
              (append slices
                      (list (list (cons "time" tt)
                                  (cons "visibility" (reverse vrows))
                                  (cons "co" (reverse crows))
                                  (cons "temp" (reverse trows))))))
        (setq tt (+ tt slice)))
      slices)))

(defun at-evac:smoke-demo-core (animate / boundary exits sources params res
                                se ae re frames)
  "原型演示：创建 40m×20m 房间、火源、20 人、出口。
animate 非 nil 时播放烟雾+人员逐时动画；否则绘制静态快照。
返回 (result/smoke/agents/report/frames) 或 nil。"
  "alist 或 nil"
  "(at-evac:smoke-demo-core nil)"
  (setq boundary (entity:make-lwpolyline
                  '((0 0) (40000 0) (40000 20000) (0 20000)) nil 0 1 nil)
        exits (list (list (cons "name" "E1")
                          (cons "point" '(40000.0 10000.0 0.0))
                          (cons "capacity" 1000.0)))
        sources (list (list (cons "point" '(2000.0 10000.0 0.0))
                            (cons "count" 20)))
        params (list (cons "boundary" (list boundary))
                     (cons "exits" exits)
                     (cons "sources" sources)
                     (cons "mode" "grid")
                     (cons "grid-size" 500.0)
                     (cons "cell-capacity" 2)
                     (cons "grid-dt" 1.0)
                     (cons "max-time" 300.0)
                     (cons "pre-move" 0.0)
                     (cons "record-history" (if animate T))
                     (cons "smoke-source"
                           (list (cons "point" '(10000.0 2000.0 0.0))
                                 (cons "t0" 0.0)
                                 (cons "duration" 120.0)
                                 (cons "slice" 10.0)
                                 (cons "speed" 1.0)
                                 (cons "max-radius" 20000.0)
                                 (cons "visibility" 5.0)
                                 (cons "co" 300.0)
                                 (cons "temp" 40.0)
                                 (cons "falloff" T)))))
  (setq res (at-evac:ai-simulate params))
  (if (null res)
      (progn (princ "\nat-evac: 烟雾演示仿真失败。") nil)
    (progn
      (if animate
          (setq frames (at-evac:animate-smoke-async
                        res (list (cons "step" (@:get-config '@evac:anim-step))
                                  (cons "delay" (@:get-config '@evac:anim-delay))
                                  (cons "limit" (@:get-config '@evac:anim-limit))
                                  (cons "radius" 300.0)))
                se nil ae nil)
        (setq se (at-evac:draw-smoke res 30.0 nil)
              ae (at-evac:draw-agents res 30.0 (list (cons "radius" 300.0)))))
      (setq re (at-evac:draw-report res '(0 -2000 0) 500.0))
      (at-evac:print-result res)
      (list (cons "result" res)
            (cons "smoke" se)
            (cons "agents" ae)
            (cons "report" re)
            (cons "frames" frames)))))


(defun at-evac:smoke-demo ()
  "静态烟雾演示（无动画）。"
  "alist 或 nil"
  "(at-evac:smoke-demo)"
  (at-evac:smoke-demo-core nil))

(defun at-evac:smoke-demo-animate ()
  "动态烟雾演示（逐时动画）。"
  "alist 或 nil"
  "(at-evac:smoke-demo-animate)"
  (at-evac:smoke-demo-core T))
