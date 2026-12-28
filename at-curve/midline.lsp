;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-curve 两曲线中线
;; 对 LINE/LWPOLYLINE/POLYLINE/SPLINE/ARC 按归一化弧长采样，取对应点中点。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:define-config '@curve:midline-tol 1e-3 "中线共线点剔除容差。")
(@:define-config '@curve:midline-layer "" "中线图层，空=当前图层。")

(defun at-curve::midline-vcount (e / typ n ed)
  "取曲线顶点数（用于自动采样密度）。
  e: 曲线 ename。返回整数。"
  "integer"
  "示例: (at-curve::midline-vcount (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
   ((= typ "LINE") 2)
   ((= typ "LWPOLYLINE")
    (length (vl-remove-if-not
             (function (lambda (x) (= 10 (car x))))
             (entget e))))
   ((= typ "POLYLINE")
    (setq n 0 ed (entnext e))
    (while (and ed (= "VERTEX" (cdr (assoc 0 (entget ed)))))
      (setq n (1+ n) ed (entnext ed)))
    n)
   (t 2)))

(defun at-curve::midline-samples (e n / obj total res i dist p)
  "按归一化弧长把曲线采样为 n 个点。
  e: 曲线 ename；n: 采样点数（>=2）。
  返回点列表，失败返回 nil。"
  "list 或 nil"
  "示例: (at-curve::midline-samples (car (entsel)) 32)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq total (vl-catch-all-apply
                     'vlax-curve-getDistAtParam
                     (list obj (vlax-curve-getEndParam obj))))
        (if (or (vl-catch-all-error-p total) (null total) (<= total 0))
            nil
            (progn
              (setq res nil i 0)
              (while (< i n)
                (setq dist (* total (/ (float i) (float (1- n)))))
                (setq p (vl-catch-all-apply
                         'vlax-curve-getPointAtDist (list obj dist)))
                (if (and (not (vl-catch-all-error-p p)) p)
                    (setq res (cons p res)))
                (setq i (1+ i)))
              (reverse res))))))

(defun at-curve::midline-pt-line-dist (p a b / dx dy len)
  "点到 a-b 直线的垂直距离。
  p/a/b: 三维点。返回实数。"
  "real"
  "示例: (at-curve::midline-pt-line-dist '(1 1 0) '(0 0 0) '(2 0 0)) => 1.0"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a)))
  (setq len (sqrt (+ (* dx dx) (* dy dy))))
  (if (< len 1e-12)
      (distance p a)
      (abs (/ (- (* dx (- (cadr p) (cadr a)))
                 (* dy (- (car p) (car a))))
              len))))

(defun at-curve::midline-simplify (pts tol / res last-kept i p1 p2)
  "剔除共线中间点（保留首末点）。
  pts: 点列表；tol: 容差（nil=1e-3）。
  返回简化后的点列表。"
  "list"
  "示例: (at-curve::midline-simplify '((0 0) (1 0) (2 0)) 1e-3)"
  (if (or (null pts) (< (length pts) 3))
      pts
      (progn
        (if (null tol) (setq tol 1e-3))
        (setq res (list (car pts)) last-kept (car pts) i 1)
        (while (< i (1- (length pts)))
          (setq p1 (nth i pts) p2 (nth (1+ i) pts))
          (if (> (at-curve::midline-pt-line-dist p1 last-kept p2) tol)
              (setq res (cons p1 res) last-kept p1))
          (setq i (1+ i)))
        (setq res (cons (car (reverse pts)) res))
        (reverse res))))

(defun at-curve::midline-points (e1 e2 samples / n1 n2 n p1 p2 d1 d2 a b m d
                                             min-d max-d res tol)
  "计算两条曲线的对应点中点。
  e1/e2: 曲线 ename；samples: 采样点数（nil=自动）。
  返回点列表，曲线非法/闭合/采样失败返回 nil。"
  "list 或 nil"
  "示例: (at-curve::midline-points e1 e2 64)"
  (if (or (null e1) (null e2))
      nil
      (progn
        (setq n1 (at-curve::midline-vcount e1)
              n2 (at-curve::midline-vcount e2))
        (setq n (if (and samples (numberp samples) (>= samples 2))
                    (fix samples)
                    (max 32 (* 2 (max n1 n2)))))
        (if (> n 2000) (setq n 2000))
        (setq p1 (at-curve::midline-samples e1 n)
              p2 (at-curve::midline-samples e2 n))
        (if (or (null p1) (null p2) (/= (length p1) (length p2)))
            nil
            (progn
              (setq d1 (+ (distance (car p1) (car p2))
                          (distance (car (reverse p1)) (car (reverse p2)))))
              (setq d2 (+ (distance (car p1) (car (reverse p2)))
                          (distance (car (reverse p1)) (car p2))))
              (if (< d2 d1) (setq p2 (reverse p2)))
              (setq res nil min-d nil max-d nil)
              (foreach a p1
                (setq b (car p2) p2 (cdr p2))
                (setq m (list (/ (+ (car a) (car b)) 2.0)
                              (/ (+ (cadr a) (cadr b)) 2.0)
                              0.0))
                (if (or (null res) (> (distance m (car res)) 1e-6))
                    (setq res (cons m res)))
                (setq d (distance a b))
                (if (or (null min-d) (< d min-d)) (setq min-d d))
                (if (or (null max-d) (> d max-d)) (setq max-d d)))
              (setq res (reverse res))
              (if (and min-d max-d (> min-d 0.0) (> (/ max-d min-d) 4.0))
                  (princ "\nat-curve: 两条曲线不近似平行，中线可能失真。"))
              (setq tol (@:get-config '@curve:midline-tol))
              (at-curve::midline-simplify res tol))))))

(defun at-curve::midline-layer (/ layer)
  "取中线放置图层：配置 @curve:midline-layer 存在时用它，否则当前层。"
  "string"
  "示例: (at-curve::midline-layer)"
  (setq layer (@:get-config '@curve:midline-layer))
  (if (and layer (/= "" layer) (tblsearch "LAYER" layer))
      layer
      (getvar "clayer")))

(defun at-curve:ai-midline (e1 e2 samples / t1 t2 obj1 obj2 c1 c2 pts layer)
  "AI 入口：创建两条曲线的中线，无交互、不取点、不弹框。
  e1/e2: 曲线 ename（LINE/LWPOLYLINE/POLYLINE/SPLINE/ARC）；
  samples: 采样点数（nil=自动，上限 2000）。
  返回新建开放 LWPOLYLINE 的 ename；非法/闭合/采样失败返回 nil。"
  "ename 或 nil"
  "示例: (at-curve:ai-midline e1 e2 64)"
  (if (or (null e1) (null e2))
      (progn (princ "\nat-curve: 缺少两条曲线") nil)
      (progn
        (setq t1 (entity:getdxf e1 0) t2 (entity:getdxf e2 0))
        (if (or (not (member t1 '("LINE" "LWPOLYLINE" "POLYLINE" "SPLINE" "ARC")))
                (not (member t2 '("LINE" "LWPOLYLINE" "POLYLINE" "SPLINE" "ARC"))))
            (progn (princ "\nat-curve: 仅支持 LINE/LWPOLYLINE/POLYLINE/SPLINE/ARC") nil)
            (progn
              (setq obj1 (vlax-ename->vla-object e1)
                    obj2 (vlax-ename->vla-object e2))
              (setq c1 (vl-catch-all-apply 'vlax-curve-isClosed (list obj1))
                    c2 (vl-catch-all-apply 'vlax-curve-isClosed (list obj2)))
              (if (or (and (not (vl-catch-all-error-p c1)) c1)
                      (and (not (vl-catch-all-error-p c2)) c2))
                  (progn (princ "\nat-curve: 请先断开闭合曲线") nil)
                  (if (setq pts (at-curve::midline-points e1 e2 samples))
                      (progn
                        (setq layer (at-curve::midline-layer))
                        (entmakex
                         (append
                          (list '(0 . "LWPOLYLINE")
                                '(100 . "AcDbEntity")
                                (cons 8 layer)
                                '(100 . "AcDbPolyline")
                                (cons 90 (length pts))
                                '(70 . 0)
                                '(38 . 0.0))
                          (mapcar
                           (function
                            (lambda (p) (cons 10 (list (car p) (cadr p)))))
                           pts))))
                      (progn (princ "\nat-curve: 采样失败") nil))))))))

(defun at-curve:midline (/ ss e1 e2 samples old-clayer old-osmode res)
  "交互：选择两条曲线，创建中线。
  返回 nil。"
  "nil"
  (setq old-clayer (getvar "clayer") old-osmode (getvar "osmode"))
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,SPLINE,ARC"))))
  (if (and ss (>= (sslength ss) 2))
      (progn
        (setq e1 (ssname ss 0) e2 (ssname ss 1))
        (setq samples (getint "\n采样点数 <自动>: "))
        (command "_.UNDO" "Begin")
        (setq res (at-curve:ai-midline e1 e2 samples))
        (command "_.UNDO" "End")
        (if res
            (princ "\n已创建中线。")
            (princ "\n中线创建失败。")))
      (princ "\n请选择两条曲线。"))
  (setvar "clayer" old-clayer)
  (setvar "osmode" old-osmode)
  (princ))
