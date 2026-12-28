;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-edit/chk-open.lsp — 检查闭合画圆（开口位置检测）
;; 复现 iMini: mini_chk_open
;; AI 入口：at-edit:ai-chk-open
;; 交互命令：at-edit:chk-open / C:CHKOPEN
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:getdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(vl-load-com)

(@:add-menus
 '(("编辑扩展8"
    ("检查闭合画圆" "(at-edit:chk-open)"))))

(defun at-edit:co-ents (ents / res)
  "内部：把选择集 / ename / 列表归一化为图元名列表。"
  "ename 列表"
  "(at-edit:co-ents (ssget))"
  (cond
    ((null ents) nil)
    ((eq 'pickset (type ents)) (pickset:to-list ents))
    ((eq 'ename (type ents)) (list ents))
    ((listp ents) ents)
    (t nil)))

(defun at-edit:co-arc-ends (d / c r a1 a2)
  "内部：由 ARC 的 DXF 数据计算起止端点（2D）。"
  "两端点列表"
  "(at-edit:co-arc-ends (entget (car (entsel))))"
  (setq c (cdr (assoc 10 d))
        r (cdr (assoc 40 d))
        a1 (cdr (assoc 50 d))
        a2 (cdr (assoc 51 d)))
  (list (list (+ (car c) (* r (cos a1)))
              (+ (cadr c) (* r (sin a1))))
        (list (+ (car c) (* r (cos a2)))
              (+ (cadr c) (* r (sin a2))))))

(defun at-edit:co-spline-ends (ent d / p1 p2)
  "内部：取开口 SPLINE 的起止端点，失败返回 nil。"
  "两端点列表或 nil"
  "(at-edit:co-spline-ends (car (entsel)) (entget (car (entsel))))"
  (setq p1 (vl-catch-all-apply 'vlax-curve-getStartPoint (list ent)))
  (setq p2 (vl-catch-all-apply 'vlax-curve-getEndPoint (list ent)))
  (if (or (vl-catch-all-error-p p1) (vl-catch-all-error-p p2)
          (null p1) (null p2))
      nil
      (list (at-edit:2d p1) (at-edit:2d p2))))

(defun at-edit:co-cluster (eps tol / groups found newg g)
  "内部：把端点按距离容差聚类。每项格式 (pt ent)，同组端点视为相连。"
  "聚类表，每组为端点记录列表"
  "(at-edit:co-cluster nil 0.001)"
  (setq groups nil)
  (foreach ep eps
    (setq found nil newg nil)
    (foreach g groups
      (if (and (not found)
               (<= (distance (car ep) (car g)) tol))
          (progn
            (setq newg (cons (append g (list ep)) newg)
                  found T))
          (setq newg (cons g newg))))
    (setq groups (if found (reverse newg) (cons (list ep) groups))))
  groups)

(defun at-edit:ai-chk-open (ents tol radius layer
                            / lst e d typ data closed nclosed pts eps
                              groups dangling diag minx miny maxx maxy
                              p x y fullr r res circles)
  "AI 入口：检查曲线闭合情况，在开口端点画圆标记（mini_chk_open）。
   支持 LINE/ARC/LWPOLYLINE/POLYLINE/SPLINE；CIRCLE/ELLIPSE 与已闭合
   多段线视为闭合。端点距离在 tol 内视为相连，未与其它端点相连的
   端点即开口位置，每个开口端点画一个圆（同位置只画一个）。
   ents: 选择集 / ename / ename 列表，nil 返回 nil；
   tol: 端点连接容差，nil 取 0.001；
   radius: 标记圆半径，nil 按开口点包围盒对角线的 1% 自动取值；
   layer: 标记圆图层，nil 沿用所在曲线图层。
   返回 alist : ((\"open\" . 开口端点数) (\"closed\" . 已闭合曲线数)
   (\"points\" . 开口点列表) (\"circles\" . 生成的圆图元列表))；
   无有效曲线返回 nil。
   示例: (at-edit:ai-chk-open (ssget) 0.001 nil nil)"
  "alist 或 nil"
  "(at-edit:ai-chk-open (ssget) 0.001 nil nil)"
  (setq lst (at-edit:co-ents ents))
  (if (null tol) (setq tol 0.001))
  (if (null lst)
      (progn
        (princ "\nat-edit:ai-chk-open: 没有有效图元。")
        nil)
      (progn
        (setq nclosed 0 eps nil res nil)
        (foreach e lst
          (if (and e (entget e))
              (progn
                (setq d (entget e)
                      typ (cdr (assoc 0 d)))
                (cond
                  ((= typ "LINE")
                   (setq eps (cons (list (at-edit:2d (cdr (assoc 10 d))) e)
                                   eps)
                         eps (cons (list (at-edit:2d (cdr (assoc 11 d))) e)
                                   eps)))
                  ((= typ "ARC")
                   (foreach p (at-edit:co-arc-ends d)
                     (setq eps (cons (list p e) eps))))
                  ((member typ '("LWPOLYLINE" "POLYLINE"))
                   (setq data (at-edit:pline-data e))
                   (if data
                       (progn
                         (setq pts (car data)
                               closed (nth 5 data))
                         (cond
                           ((or closed (< (length pts) 2))
                            (if closed (setq nclosed (1+ nclosed))))
                           ((<= (distance (car pts)
                                          (car (reverse pts))) tol)
                            (setq nclosed (1+ nclosed)))
                           (t
                            (setq eps (cons (list (car pts) e) eps)
                                  eps (cons (list (car (reverse pts)) e)
                                            eps)))))))
                  ((= typ "SPLINE")
                   (if (= 1 (logand 1 (if (cdr (assoc 70 d))
                                          (cdr (assoc 70 d))
                                          0)))
                       (setq nclosed (1+ nclosed))
                       (progn
                         (setq p (at-edit:co-spline-ends e d))
                         (if p
                             (setq eps (cons (list (car p) e) eps)
                                   eps (cons (list (cadr p) e) eps))))))
                  ((member typ '("CIRCLE" "ELLIPSE"))
                   (setq nclosed (1+ nclosed)))))))
        (if (and (null eps) (= nclosed 0))
            (progn
              (princ "\nat-edit:ai-chk-open: 未找到可检查的曲线。")
              nil)
            (progn
              (setq groups (at-edit:co-cluster eps tol)
                    dangling nil)
              (foreach g groups
                (if (= (length g) 1)
                    (setq dangling (cons (car g) dangling))))
              (setq dangling (reverse dangling))
              ;; 自动半径：按开口点包围盒对角线 1%
              (if (and dangling (null radius))
                  (progn
                    (setq minx nil miny nil maxx nil maxy nil)
                    (foreach ep dangling
                      (setq x (car (car ep)) y (cadr (car ep)))
                      (if (or (null minx) (< x minx)) (setq minx x))
                      (if (or (null maxx) (> x maxx)) (setq maxx x))
                      (if (or (null miny) (< y miny)) (setq miny y))
                      (if (or (null maxy) (> y maxy)) (setq maxy y)))
                    (setq diag (sqrt (+ (expt (- maxx minx) 2)
                                        (expt (- maxy miny) 2))))
                    (setq fullr (max (* 0.01 diag) 0.001))))
              (if fullr (setq r fullr))
              (if (and radius (numberp radius) (> radius 0)) (setq r radius))
              (if (null r) (setq r 0.001))
              (setq circles nil)
              (foreach ep dangling
                (setq p (car ep))
                (setq e (at-edit:mk-circle
                         (list (car p) (cadr p) 0.0) r
                         (if layer layer (entity:getdxf (cadr ep) 8))))
                (if e (setq circles (cons e circles))))
              (setq circles (reverse circles))
              (setq res (list (cons "open" (length dangling))
                              (cons "closed" nclosed)
                              (cons "points" (mapcar 'car dangling))
                              (cons "circles" circles)))
              (princ (strcat "\nat-edit:ai-chk-open: 开口端点 "
                             (itoa (length dangling))
                             " 个，已闭合曲线 "
                             (itoa nclosed)
                             " 条，标记圆 "
                             (itoa (length circles))
                             " 个。"))
              res)))))

(defun at-edit:chk-open (/ sel res n)
  "交互入口：选择曲线，检查闭合情况并在开口端点画圆标记。"
  "alist 或 nil"
  "(at-edit:chk-open)"
  (at-edit:ensure-libs)
  (prompt "\n选择要检查闭合的曲线(LINE/ARC/多段线/SPLINE): ")
  (setq sel (ssget '((0 . "LINE,ARC,LWPOLYLINE,POLYLINE,SPLINE"))))
  (if (null sel)
      (progn (princ "\n未选择曲线。") nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq res (at-edit:ai-chk-open sel 0.001 nil nil))
        (command "_.UNDO" "End")
        (setq n (cdr (assoc "open" res)))
        (if (and n (> n 0))
            (princ (strcat "\n发现 " (itoa n) " 个开口端点，已画圆标记。"))
            (princ "\n未发现开口，所有曲线均闭合。"))
        res)))

(defun c:chkopen ()
  "命令入口：检查闭合画圆。"
  nil
  "(c:chkopen)"
  (at-edit:chk-open)
  (princ))

(princ)
