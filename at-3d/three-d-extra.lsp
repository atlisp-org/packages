;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-3d/three-d-extra.lsp — 三维补强：轴测图 / 轴测深度 / 三角网
;; 参数化简化版（未 CAD 实测）：
;;   轴测为简化斜投影（x'=x·cos(a)·scale，y'=y·sin(a)·scale，z 保持）；
;;   三角网为质心扇形三角化（点表 ≤ 200 点），不是严格 Delaunay 三角剖分。
;; 提供无交互 AI 入口 @3d:ai-* 与菜单「三维2」的交互命令；失败返回 nil，
;; 提示只用 princ，不弹模态框。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:make-line) (require 'entity:*))

(@:add-menus
 '(("三维2"
    ("轴测图" "(@3d:axonometric)")
    ("轴测深度" "(@3d:axon-depth)")
    ("三角网" "(@3d:triangulate)"))))

;; ============ 公共辅助 ============

(defun @3d:deg2rad (deg)
  "角度转弧度。"
  "实数"
  "(@3d:deg2rad 30.0) => 0.5236"
  (* pi (/ (float deg) 180.0)))

(defun @3d:ent-list (x / )
  "把选择集 / ename / ename 列表归一化为 ename 列表。"
  "ename 列表 / nil"
  "(@3d:ent-list (ssget))"
  (cond
   ((null x) nil)
   ((eq 'pickset (type x)) (pickset:to-list x))
   ((eq 'ename (type x)) (list x))
   ((eq 'vla-object (type x)) (list (vlax-vla-object->ename x)))
   ((listp x) x)))

(defun @3d:line (p1 p2 lay col / r)
  "内部：创建 LINE（可带图层、颜色），返回 ename 或 nil。"
  "ename / nil"
  "(@3d:line '(0 0 0) '(10 0 0) \"0\" nil)"
  (setq r (entmakex
           (vl-remove nil
                      (list '(0 . "LINE")
                            '(100 . "AcDbEntity")
                            (if lay (cons 8 lay))
                            (if col (cons 62 col))
                            '(100 . "AcDbLine")
                            (cons 10 p1)
                            (cons 11 p2)))))
  (if (eq 'ename (type r)) r nil))

(defun @3d:lwpl (pts closed lay col / dxf p r)
  "内部：按点表创建 LWPOLYLINE（凸度丢失，按折线处理）。"
  "ename / nil"
  "(@3d:lwpl '((0 0) (10 0) (10 10)) 0 \"0\" nil)"
  (setq dxf (list '(0 . "LWPOLYLINE")
                  '(100 . "AcDbEntity")
                  (if lay (cons 8 lay))
                  (if col (cons 62 col))
                  '(100 . "AcDbPolyline")
                  (cons 90 (length pts))
                  (cons 70 (if (numberp closed) (logand 1 closed) 0))))
  (foreach p pts
    (setq dxf (append dxf
                      (list (cons 10 (list (float (car p)) (float (cadr p))))
                            (cons 42 0.0)))))
  (setq r (entmakex (vl-remove nil dxf)))
  (if (eq 'ename (type r)) r nil))

(defun @3d:face (p1 p2 p3 lay / r)
  "内部：以 p1 p2 p3 创建 3DFACE（第四点与 p3 相同）。"
  "ename / nil"
  "(@3d:face '(0 0 0) '(10 0 0) '(0 10 0) nil)"
  (setq r (entmakex
           (vl-remove nil
                      (list '(0 . "3DFACE")
                            '(100 . "AcDbEntity")
                            (if lay (cons 8 lay))
                            '(100 . "AcDbFace")
                            (cons 10 p1)
                            (cons 11 p2)
                            (cons 12 p3)
                            (cons 13 p3)
                            '(70 . 0)))))
  (if (eq 'ename (type r)) r nil))

(defun @3d:project (pt ang scale / x y z)
  "等轴测投影：X'=(x-y)*cos(a)*scale，Y'=(x+y)*sin(a)*scale，z 保持。"
  "(x y z) 点"
  "(@3d:project '(10 10 0) 0.5236 1.0)"
  (setq x (float (car pt))
        y (float (cadr pt))
        z (if (numberp (caddr pt)) (float (caddr pt)) 0.0))
  (list (* (- x y) (cos ang) scale)
        (* (+ x y) (sin ang) scale)
        z))

(defun @3d:pt-z (pt z)
  "内部：把点统一为 (x y z)，z 用参数覆盖。"
  "(x y z) 点"
  "(@3d:pt-z '(1 2) 5.0)"
  (list (float (car pt)) (float (cadr pt)) z))

(defun @3d:pxyz (pt)
  "内部：点补全为三维点（缺 z 补 0.0）。"
  "(x y z) 点"
  "(@3d:pxyz '(1 2)) => (1.0 2.0 0.0)"
  (list (float (car pt))
        (float (cadr pt))
        (if (numberp (caddr pt)) (float (caddr pt)) 0.0)))

(defun @3d:centroid (pts z / x y n p)
  "内部：点表 xy 平均值 + 指定 z 的质心。"
  "(x y z) 点"
  "(@3d:centroid '((0 0) (10 0) (0 10)) 0.0)"
  (setq n (length pts) x 0.0 y 0.0)
  (foreach p pts
    (setq x (+ x (float (car p)))
          y (+ y (float (cadr p)))))
  (if (< n 1)
      (list 0.0 0.0 z)
      (list (/ x n) (/ y n) z)))

;; ============ 1. 轴测图 ============

(defun @3d:ai-axonometric (ents ang scale / lst e dat typ p1 p2 pts lay col res new i a a2 a3 n)
  "AI 调用入口：把选中的二维图元复制并做等轴测投影。
  X'=(x-y)*cos(a)*scale，Y'=(x+y)*sin(a)*scale，z 保持；
  支持 LINE / LWPOLYLINE / CIRCLE / ARC（圆与弧按 36/24 段折线采样），
  多段线凸度(圆弧段)不作投影，按折线输出。
  ents: ename 表或选择集；ang: 轴测角(度，缺省 30)；scale: 缩放(缺省 1.0)。
  成功返回新图元 ename 表，失败返回 nil。
  示例: (@3d:ai-axonometric (ssget) 30.0 1.0)"
  "新图元 ename 表 / nil"
  "示例: (@3d:ai-axonometric (ssget) 30.0 1.0)"
  (setq lst (@3d:ent-list ents))
  (if (null lst)
      (progn (princ "\n@3d:ai-axonometric: 没有图元") nil)
      (progn
        (setq ang (if (numberp ang) (@3d:deg2rad ang) (@3d:deg2rad 30.0))
              scale (if (and (numberp scale) (> scale 0.0)) (float scale) 1.0)
              res nil)
        (foreach e lst
          (if (and (eq 'ename (type e)) (entget e))
              (progn
                (setq dat (entget e)
                      typ (cdr (assoc 0 dat))
                      lay (cdr (assoc 8 dat))
                      col (cdr (assoc 62 dat)))
                (cond
                 ((= typ "LINE")
                  (setq p1 (@3d:project (cdr (assoc 10 dat)) ang scale)
                        p2 (@3d:project (cdr (assoc 11 dat)) ang scale)
                        new (@3d:line p1 p2 lay col))
                  (if new (setq res (cons new res))))
                 ((= typ "LWPOLYLINE")
                  (setq pts nil)
                  (foreach x dat
                    (if (= 10 (car x))
                        (setq pts (append pts
                                          (list (@3d:project (cdr x) ang scale))))))
                  (setq new (@3d:lwpl pts (cdr (assoc 70 dat)) lay col))
                  (if new (setq res (cons new res))))
                 ((= typ "CIRCLE")
                  (setq pts nil i 0)
                  (while (<= i 36)
                    (setq a (* 2.0 pi (/ (float i) 36.0)))
                    (setq pts (append pts
                                      (list (@3d:project
                                             (list (+ (car (cdr (assoc 10 dat))) (* (cdr (assoc 40 dat)) (cos a)))
                                                   (+ (cadr (cdr (assoc 10 dat))) (* (cdr (assoc 40 dat)) (sin a)))
                                                   0.0)
                                             ang scale))))
                    (setq i (1+ i)))
                  (setq new (@3d:lwpl pts 1 lay col))
                  (if new (setq res (cons new res))))
                 ((= typ "ARC")
                  (setq pts nil i 0
                        a (cdr (assoc 50 dat))
                        a2 (cdr (assoc 51 dat))
                        n (max 8 (fix (* 24.0 (abs (/ (- a2 a) (* 2.0 pi)))))))
                  (while (<= i n)
                    (setq a3 (+ a (* (- a2 a) (/ (float i) n))))
                    (setq pts (append pts
                                      (list (@3d:project
                                             (list (+ (car (cdr (assoc 10 dat))) (* (cdr (assoc 40 dat)) (cos a3)))
                                                   (+ (cadr (cdr (assoc 10 dat))) (* (cdr (assoc 40 dat)) (sin a3)))
                                                   0.0)
                                             ang scale))))
                    (setq i (1+ i)))
                  (setq new (@3d:lwpl pts 0 lay col))
                  (if new (setq res (cons new res))))
                 (t nil)))))
        (if res
            (progn
              (princ (strcat "\n轴测投影生成 " (itoa (length res)) " 个图元"))
              (reverse res))
            (progn
              (princ "\n@3d:ai-axonometric: 没有可投影的 LINE/LWPOLYLINE/CIRCLE/ARC")
              nil)))))

(defun @3d:axonometric (/ ss ang scale res)
  "轴测图（交互）：选择二维图元，输入轴测角与缩放后生成简化斜投影。"
  "新图元表 / nil"
  "(@3d:axonometric)"
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,CIRCLE,ARC"))))
  (if (null ss)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (setq ang (getreal "\n轴测角(度) <30>: ")
              scale (getreal "\n缩放 <1>: "))
        (command "_.UNDO" "Begin")
        (setq res (@3d:ai-axonometric (@3d:ent-list ss)
                                      (if ang ang 30.0)
                                      (if scale scale 1.0)))
        (command "_.UNDO" "End")
        res)))

;; ============ 2. 轴测深度 ============

(defun @3d:ai-axon-depth (ents depth ang / lst e dat typ p1 p2 v q1 q2
                              pts qpts lay col res new)
  "AI 调用入口：对每条线按厚度方向偏移复制一条，并连接端点形成厚度。
  偏移向量：ang 为数值时取轴测方向 (depth*cos(a), depth*sin(a), 0)，
  ang 为 nil 时取 (0, depth, 0)。支持 LINE / LWPOLYLINE（折线整体平移）。
  ents: ename 表或选择集；depth: 厚度(缺省 10)；ang: 方向角(度，nil=竖直)。
  成功返回新图元 ename 表，失败返回 nil。
  示例: (@3d:ai-axon-depth (ssget) 20.0 30.0)"
  "新图元 ename 表 / nil"
  "示例: (@3d:ai-axon-depth (ssget) 20.0 nil)"
  (setq lst (@3d:ent-list ents))
  (if (null lst)
      (progn (princ "\n@3d:ai-axon-depth: 没有图元") nil)
      (progn
        (setq depth (if (and (numberp depth) (/= 0.0 depth)) (float depth) 10.0)
              ang (if (numberp ang) (@3d:deg2rad ang))
              v (if ang
                    (list (* depth (cos ang)) (* depth (sin ang)) 0.0)
                    (list 0.0 depth 0.0))
              res nil)
        (foreach e lst
          (if (and (eq 'ename (type e)) (entget e))
              (progn
                (setq dat (entget e)
                      typ (cdr (assoc 0 dat))
                      lay (cdr (assoc 8 dat))
                      col (cdr (assoc 62 dat)))
                (cond
                 ((= typ "LINE")
                  (setq p1 (@3d:pxyz (cdr (assoc 10 dat)))
                        p2 (@3d:pxyz (cdr (assoc 11 dat)))
                        q1 (mapcar '+ p1 v)
                        q2 (mapcar '+ p2 v))
                  (if (setq new (@3d:line q1 q2 lay col))
                      (setq res (cons new res)))
                  (if (setq new (@3d:line p1 q1 lay col))
                      (setq res (cons new res)))
                  (if (setq new (@3d:line p2 q2 lay col))
                      (setq res (cons new res))))
                 ((= typ "LWPOLYLINE")
                  (setq pts nil qpts nil)
                  (foreach x dat
                    (if (= 10 (car x))
                        (progn
                          (setq p1 (list (float (cadr x))
                                         (float (cadr (cdr x)))
                                         0.0))
                          (setq pts (append pts (list p1))
                                qpts (append qpts (list (mapcar '+ p1 v)))))))
                  (if (setq new (@3d:lwpl qpts (cdr (assoc 70 dat)) lay col))
                      (setq res (cons new res)))
                  (if (and pts qpts)
                      (progn
                        (if (setq new (@3d:line (car pts) (car qpts) lay col))
                            (setq res (cons new res)))
                        (if (setq new (@3d:line (car (reverse pts))
                                                (car (reverse qpts)) lay col))
                            (setq res (cons new res))))))
                 (t nil)))))
        (if res
            (progn
              (princ (strcat "\n轴测深度生成 " (itoa (length res)) " 个图元"))
              (reverse res))
            (progn
              (princ "\n@3d:ai-axon-depth: 没有可处理的 LINE / LWPOLYLINE")
              nil)))))

(defun @3d:axon-depth (/ ss depth ang res)
  "轴测深度（交互）：选择线，输入厚度与方向角后偏移复制并连接端点。"
  "新图元表 / nil"
  "(@3d:axon-depth)"
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,CIRCLE,ARC"))))
  (if (null ss)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (setq depth (getdist "\n厚度 <10>: ")
              ang (getreal "\n方向角(度，回车=竖直): "))
        (command "_.UNDO" "Begin")
        (setq res (@3d:ai-axon-depth (@3d:ent-list ss)
                                     (if depth depth 10.0)
                                     ang))
        (command "_.UNDO" "End")
        res)))

;; ============ 3. 三角网 ============

(defun @3d:circum (a b c / ax ay bx by cx cy d ux uy r2)
  "三点外接圆，返回 (cx cy r2)；共线返回 nil。"
  "(cx cy r2) / nil"
  "(@3d:circum '(0 0) '(10 0) '(0 10))"
  (setq ax (car a) ay (cadr a)
        bx (car b) by (cadr b)
        cx (car c) cy (cadr c)
        d (* 2.0 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by)))))
  (if (equal d 0.0 0.0000001)
      nil
      (progn
        (setq ux (/ (+ (* (+ (* ax ax) (* ay ay)) (- by cy))
                       (* (+ (* bx bx) (* by by)) (- cy ay))
                       (* (+ (* cx cx) (* cy cy)) (- ay by)))
                    d))
        (setq uy (/ (+ (* (+ (* ax ax) (* ay ay)) (- cx bx))
                       (* (+ (* bx bx) (* by by)) (- ax cx))
                       (* (+ (* cx cx) (* cy cy)) (- bx ax)))
                    d))
        (setq r2 (+ (* (- ax ux) (- ax ux)) (* (- ay uy) (- ay uy))))
        (list ux uy r2))))

(defun @3d:in-circ-p (p tri2 pts2 / a b c cc)
  "点 p 是否在三角形 tri2（索引表）的外接圆内。"
  "T / nil"
  "(@3d:in-circ-p '(0 0) '(0 1 2) pts)"
  (setq a (nth (car tri2) pts2)
        b (nth (cadr tri2) pts2)
        c (nth (caddr tri2) pts2)
        cc (@3d:circum a b c))
  (if (null cc)
      nil
      (if (< (+ (* (- (car p) (car cc)) (- (car p) (car cc)))
                (* (- (cadr p) (cadr cc)) (- (cadr p) (cadr cc))))
             (- (caddr cc) 0.0000001))
          t
          nil)))

(defun @3d:edge-in (e edges / hit)
  "判断有向边 e 是否已出现在 edges 中。"
  "T / nil"
  "(@3d:edge-in '(1 2) '((1 2)))"
  (setq hit nil)
  (foreach x edges
    (if (and (= (car x) (car e)) (= (cadr x) (cadr e))) (setq hit t)))
  hit)

(defun @3d:delaunay (pts2 / n bb minx miny maxx maxy cx cy d sup i tris bad edges
                          tri e p res)
  "Bowyer-Watson Delaunay 三角化，返回 1 基索引三角形表（不含超级三角形）。"
  "list / nil"
  "(@3d:delaunay '((0 0) (10 0) (0 10)))"
  (setq n (length pts2))
  (setq minx (apply 'min (mapcar 'car pts2))
        maxx (apply 'max (mapcar 'car pts2))
        miny (apply 'min (mapcar 'cadr pts2))
        maxy (apply 'max (mapcar 'cadr pts2))
        cx (/ (+ minx maxx) 2.0)
        cy (/ (+ miny maxy) 2.0)
        d (max 1.0 (- maxx minx) (- maxy miny)))
  (setq sup (list (list (- cx (* 20.0 d)) (- cy d))
                  (list cx (+ cy (* 20.0 d)))
                  (list (+ cx (* 20.0 d)) (- cy d))))
  (setq pts2 (append pts2 sup)
        n (+ n 3)
        tris (list (list (- n 3) (- n 2) (- n 1))))
  (setq i 0)
  (while (< i (- n 3))
    (setq p (nth i pts2)
          bad nil)
    (foreach tri tris
      (if (@3d:in-circ-p p tri pts2)
          (setq bad (cons tri bad))))
    (if bad
        (progn
          (setq edges nil)
          (foreach tri bad
            (foreach e (list (list (car tri) (cadr tri))
                             (list (cadr tri) (caddr tri))
                             (list (caddr tri) (car tri)))
              (if (@3d:edge-in (list (cadr e) (car e)) edges)
                  (setq edges (vl-remove (list (cadr e) (car e)) edges))
                  (setq edges (cons e edges)))))
          (foreach tri bad
            (setq tris (vl-remove tri tris)))
          (foreach e edges
            (setq tris (cons (list (car e) (cadr e) i) tris)))))
    (setq i (1+ i)))
  (setq res nil)
  (foreach tri tris
    (if (and (< (car tri) (- n 3)) (< (cadr tri) (- n 3)) (< (caddr tri) (- n 3)))
        (setq res (cons (list (1+ (car tri)) (1+ (cadr tri)) (1+ (caddr tri))) res))))
  (if res (reverse res) nil))

(defun @3d:ai-triangulate (pts z / n zc cen i p1 p2 res f pts2 faces)
  "AI 调用入口：点表做 Delaunay 三角化（Bowyer-Watson）生成 3DFACE。
  pts: 点表 ((x y) 或 (x y z) ...)，最多 200 点；z: 所有顶点的 Z（nil=0）。
  共线/退化时退回质心扇形三角化。
  成功返回 3DFACE ename 表，失败（点不足 3 个或超过 200）返回 nil。
  示例: (@3d:ai-triangulate '((0 0) (10 0) (10 10) (0 10)) 0.0)"
  "3DFACE ename 表 / nil"
  "示例: (@3d:ai-triangulate '((0 0) (10 0) (0 10)) 0.0)"
  (if (or (null pts) (not (listp pts)) (< (length pts) 3))
      (progn (princ "\n@3d:ai-triangulate: 点表不足 3 点") nil)
      (if (> (length pts) 200)
          (progn (princ "\n@3d:ai-triangulate: 点太多(>200)，请分批处理") nil)
          (progn
            (setq zc (if (numberp z) (float z) 0.0)
                  n (length pts)
                  pts2 (mapcar '(lambda (q) (list (float (car q)) (float (cadr q)))) pts)
                  faces (@3d:delaunay pts2)
                  res nil)
            (if faces
                (progn
                  (foreach f faces
                    (setq p1 (@3d:pt-z (nth (1- (car f)) pts) zc)
                          p2 (@3d:pt-z (nth (1- (cadr f)) pts) zc)
                          cen (@3d:pt-z (nth (1- (caddr f)) pts) zc)
                          f (@3d:face p1 p2 cen nil))
                    (if f (setq res (cons f res))))
                  (princ (strcat "\n三角网(Delaunay)生成 " (itoa (length res)) " 个 3DFACE")))
                ;; 退化：质心扇形
                (progn
                  (setq cen (@3d:centroid pts zc) i 0)
                  (while (< i n)
                    (setq p1 (@3d:pt-z (nth i pts) zc)
                          p2 (@3d:pt-z (nth (rem (1+ i) n) pts) zc)
                          f (@3d:face cen p1 p2 nil))
                    (if f (setq res (cons f res)))
                    (setq i (1+ i)))
                  (princ (strcat "\n三角网(扇形退化)生成 " (itoa (length res)) " 个 3DFACE"))))
            (if res (reverse res) nil)))))

(defun @3d:triangulate (/ ss i p pts z res)
  "三角网（交互）：选择点对象，输入统一 Z 后按质心扇形三角化。"
  "3DFACE ename 表 / nil"
  "(@3d:triangulate)"
  (setq ss (ssget '((0 . "POINT"))))
  (if (null ss)
      (progn (princ "\n未选择点对象。") nil)
      (progn
        (setq i 0
              pts nil)
        (repeat (sslength ss)
          (setq p (cdr (assoc 10 (entget (ssname ss i)))))
          (setq pts (append pts (list p))
                i (1+ i)))
        (setq z (getreal "\n三角网 Z 高程 <0>: "))
        (command "_.UNDO" "Begin")
        (setq res (@3d:ai-triangulate pts (if z z 0.0)))
        (command "_.UNDO" "End")
        res)))

(princ)
