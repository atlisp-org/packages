;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-edit/edit-extra.lsp — 贱人工具箱 6.6 编辑类缺口（几何构造/转换/复制）
;; 每项一个 at-edit:ai-* 无交互入口，全部走形参；交互命令只做参数采集。
;; 复杂/多解的功能按“简化版”实现，docstring 中注明。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:make-text) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))
(vl-load-com)

;; ============ 几何辅助 ============

(defun at-edit:mk-line (p1 p2 layer / n)
  "建直线并设图层，返回 ename。"
  "ename 或 nil"
  "(at-edit:mk-line '(0 0) '(1 0) nil)"
  (setq n (entmakex (list '(0 . "LINE") (cons 10 p1) (cons 11 p2))))
  (if n
      (progn (if layer (entity:putdxf n 8 layer)) n)
      nil))

(defun at-edit:mk-circle (c r layer / n)
  "建圆并设图层，返回 ename。"
  "ename 或 nil"
  "(at-edit:mk-circle '(0 0) 10 nil)"
  (setq n (entmakex (list '(0 . "CIRCLE") (cons 10 c) (cons 40 r))))
  (if n
      (progn (if layer (entity:putdxf n 8 layer)) n)
      nil))

(defun at-edit:mk-arc (c r a1 a2 layer / n)
  "建圆弧并设图层，返回 ename。"
  "ename 或 nil"
  "(at-edit:mk-arc '(0 0) 10 0 1.57 nil)"
  (setq n (entmakex (list '(0 . "ARC") (cons 10 c) (cons 40 r)
                          (cons 50 a1) (cons 51 a2))))
  (if n
      (progn (if layer (entity:putdxf n 8 layer)) n)
      nil))

(defun at-edit:mk-pl (pts closed layer / n)
  "由点表建 LWPOLYLINE，返回 ename。"
  "ename 或 nil"
  "(at-edit:mk-pl '((0 0) (10 0) (10 10)) t nil)"
  (setq n (entmakex
           (append (list '(0 . "LWPOLYLINE")
                         '(100 . "AcDbEntity")
                         (cons 8 (if layer layer (getvar "clayer")))
                         '(100 . "AcDbPolyline")
                         (cons 90 (length pts))
                         (cons 70 (if closed 1 0)))
                   (mapcar '(lambda (p) (list 10 (car p) (cadr p))) pts))))
  n)

(defun at-edit:pts-of (ent / d typ res)
  "取 LINE/LWPOLYLINE 的顶点表；其他返回 nil。"
  "点表或 nil"
  "(at-edit:pts-of (car (entsel)))"
  (setq d (entget ent))
  (if (null d)
      nil
      (progn
        (setq typ (cdr (assoc 0 d)))
        (cond
          ((= typ "LINE")
           (list (cdr (assoc 10 d)) (cdr (assoc 11 d))))
          ((= typ "LWPOLYLINE")
           (setq res nil)
           (foreach x d
             (if (= 10 (car x)) (setq res (cons (cdr x) res))))
           (reverse res))
          (t nil)))))

(defun at-edit:bb-of (ent / b)
  "取图元包围盒，返回 (minx miny maxx maxy)。"
  "四元素表或 nil"
  "(at-edit:bb-of (car (entsel)))"
  (setq b (vl-catch-all-apply 'entity:getbox (list ent 0)))
  (if (or (vl-catch-all-error-p b) (null b))
      nil
      (list (car (car b)) (cadr (car b))
            (car (cadr b)) (cadr (cadr b)))))

(defun at-edit:circle-of (ent / d)
  "取圆的 (圆心 半径)；非圆返回 nil。"
  "list 或 nil"
  "(at-edit:circle-of (car (entsel)))"
  (setq d (entget ent))
  (if (and d (= "CIRCLE" (cdr (assoc 0 d))))
      (list (cdr (assoc 10 d)) (cdr (assoc 40 d)))
      nil))

(defun at-edit:mid (p1 p2)
  "两点中点。"
  "点表"
  "(at-edit:mid '(0 0) '(10 0))"
  (list (/ (+ (car p1) (car p2)) 2.0)
        (/ (+ (cadr p1) (cadr p2)) 2.0)
        (if (numberp (caddr p1)) (caddr p1) 0.0)))

(defun at-edit:pline-vertex-at (ent idx / pts)
  "取多段线第 idx 个顶点（0 起）。"
  "点表或 nil"
  "(at-edit:pline-vertex-at (car (entsel)) 0)"
  (setq pts (at-edit:pts-of ent))
  (if (and pts (< idx (length pts))) (nth idx pts) nil))

(defun at-edit:tangent-lines (c1 r1 c2 r2 layer / d ux uy phi n nx ny p1 p2 res s co si)
  "两圆外公切线（最多 2 条），返回线表。"
  "line 表或 nil"
  "(at-edit:tangent-lines '(0 0) 5 '(20 0) 3 nil)"
  (setq d (distance c1 c2))
  (if (<= d (abs (- r1 r2)))
      nil
      (progn
        (setq ux (/ (- (car c2) (car c1)) d)
              uy (/ (- (cadr c2) (cadr c1)) d)
              co (/ (- r1 r2) d)
              co (if (> co 1.0) 1.0 co)
              co (if (< co -1.0) -1.0 co)
              phi (atan (sqrt (max 0.0 (- 1.0 (* co co)))) co)
              res nil)
        (foreach s (list 1.0 -1.0)
          (setq si (sin (* s phi))
                nx (- (* co ux) (* si uy))
                ny (+ (* si ux) (* co uy))
                p1 (list (+ (car c1) (* r1 nx)) (+ (cadr c1) (* r1 ny)) 0.0)
                p2 (list (+ (car c2) (* r2 nx)) (+ (cadr c2) (* r2 ny)) 0.0))
          (setq res (cons (at-edit:mk-line p1 p2 layer) res)))
        (vl-remove nil res))))

(defun at-edit:inter-pts (p1 p2 p3 p4)
  "两线段交点（不含延长线），无返回 nil。"
  "点表或 nil"
  "(at-edit:inter-pts '(0 0) '(10 0) '(5 -5) '(5 5))"
  (inters p1 p2 p3 p4))

;; ============ 矩形与基本形状 ============

(defun at-edit:ai-inset-rect (ent dist layer / b pts res x1 y1 x2 y2)
  "内偏矩形（简化：按包围盒向内偏移，返回新的闭合多段线）。
   ent: 任意有包围盒的图元；dist: 向内距离。
   返回新多段线表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-inset-rect (car (entsel)) 5.0 nil)"
  (setq b (at-edit:bb-of ent))
  (if (or (null b) (null dist) (<= dist 0))
      (progn (princ "at-edit:ai-inset-rect: 参数无效") nil)
      (progn
        (setq x1 (+ (car b) dist) y1 (+ (cadr b) dist)
              x2 (- (caddr b) dist) y2 (- (cadddr b) dist))
        (if (or (>= x1 x2) (>= y1 y2))
            (progn (princ "at-edit:ai-inset-rect: 偏移过大") nil)
            (progn
              (setq res (at-edit:mk-pl (list (list x1 y1) (list x2 y1)
                                             (list x2 y2) (list x1 y2))
                                       t layer))
              (if res (list res) nil))))))

(defun at-edit:ai-double-rect (pt1 pt2 gap layer / x1 y1 x2 y2 a b res)
  "双层矩形：外框按两点，内框向内缩 gap。
   返回 (外框 内框) 表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-double-rect '(0 0) '(100 60) 5 nil)"
  (setq x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
        x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
        gap (if (and (numberp gap) (> gap 0)) gap 5.0))
  (if (or (<= (- x2 x1) (* 2 gap)) (<= (- y2 y1) (* 2 gap)))
      (progn (princ "at-edit:ai-double-rect: gap 过大") nil)
      (progn
        (setq a (at-edit:mk-pl (list (list x1 y1) (list x2 y1)
                                     (list x2 y2) (list x1 y2)) t layer)
              b (at-edit:mk-pl (list (list (+ x1 gap) (+ y1 gap))
                                     (list (- x2 gap) (+ y1 gap))
                                     (list (- x2 gap) (- y2 gap))
                                     (list (+ x1 gap) (- y2 gap))) t layer))
        (setq res (vl-remove nil (list a b)))
        (if res res nil))))

(defun at-edit:ai-rect-diagonals (ent layer / b x1 y1 x2 y2 res)
  "矩对角线：按包围盒画两条对角线，返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-rect-diagonals (car (entsel)) nil)"
  (setq b (at-edit:bb-of ent))
  (if (null b)
      (princ "at-edit:ai-rect-diagonals: 无包围盒") nil)
  (if b
      (progn
        (setq x1 (car b) y1 (cadr b) x2 (caddr b) y2 (cadddr b))
        (setq res (vl-remove nil
                            (list (at-edit:mk-line (list x1 y1) (list x2 y2) layer)
                                  (at-edit:mk-line (list x2 y1) (list x1 y2) layer))))
        (if res res nil))))

(defun at-edit:ai-triangle (pt side layer / h p2 p3 res)
  "正三角形：pt 为底边左端点，side 为边长，返回闭合多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-triangle '(0 0) 50 nil)"
  (if (or (null pt) (null side) (<= side 0))
      (princ "at-edit:ai-triangle: 参数无效") nil)
  (if (and pt side (> side 0))
      (progn
        (setq h (* side (sqrt 3.0) 0.5)
              p2 (list (+ (car pt) side) (cadr pt) 0.0)
              p3 (list (+ (car pt) (/ side 2.0)) (+ (cadr pt) h) 0.0))
        (setq res (at-edit:mk-pl (list pt p2 p3) t layer))
        (if res (list res) nil))))

(defun at-edit:ai-star (pt r1 r2 n layer / pts i a res)
  "星形：pt 圆心，r1 外半径，r2 内半径，n 角数，返回闭合多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-star '(0 0) 50 20 5 nil)"
  (if (or (null pt) (null r1) (null r2) (null n) (< n 3))
      (princ "at-edit:ai-star: 参数无效") nil)
  (if (and pt r1 r2 n (>= n 3))
      (progn
        (setq pts nil
              i 0)
        (while (< i (* 2 n))
          (setq a (- (* (/ pi n) i) (/ pi 2.0)))
          (setq pts (cons (list (+ (car pt) (* (if (= 0 (rem i 2)) r1 r2) (cos a)))
                                (+ (cadr pt) (* (if (= 0 (rem i 2)) r1 r2) (sin a)))
                                0.0)
                          pts))
          (setq i (1+ i)))
        (setq res (at-edit:mk-pl (reverse pts) t layer))
        (if res (list res) nil))))

(defun at-edit:ai-centered-rect (pt w h layer / x y res)
  "中心矩形：pt 为矩形中心，w/h 为宽高，返回闭合多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-centered-rect '(0 0) 100 60 nil)"
  (if (or (null pt) (null w) (null h) (<= w 0) (<= h 0))
      (princ "at-edit:ai-centered-rect: 参数无效") nil)
  (if (and pt w h (> w 0) (> h 0))
      (progn
        (setq x (/ w 2.0) y (/ h 2.0))
        (setq res (at-edit:mk-pl
                   (list (list (- (car pt) x) (- (cadr pt) y))
                         (list (+ (car pt) x) (- (cadr pt) y))
                         (list (+ (car pt) x) (+ (cadr pt) y))
                         (list (- (car pt) x) (+ (cadr pt) y))) t layer))
        (if res (list res) nil))))

(defun at-edit:ai-cross (pt size ang layer / p res)
  "十字线：pt 中心，size 半长，ang 角度，返回两条线表。"
  "ename 列表或 nil"
  "(at-edit:ai-cross '(0 0) 10 0 nil)"
  (if (or (null pt) (null size) (<= size 0))
      (princ "at-edit:ai-cross: 参数无效") nil)
  (if (and pt size (> size 0))
      (progn
        (setq ang (if (numberp ang) ang 0.0))
        (setq p (polar pt ang size))
        (setq res (list (at-edit:mk-line (polar pt (+ ang pi) size) p layer)
                        (at-edit:mk-line (polar pt (+ ang (/ pi 2.0)) size)
                                         (polar pt (+ ang (* 1.5 pi)) size)
                                         layer)))
        (setq res (vl-remove nil res))
        (if res res nil))))

(defun at-edit:ai-angle-line (pt len ang layer / res)
  "角度线：从 pt 按角度 ang 画长度 len 的线，返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-angle-line '(0 0) 100 0.7854 nil)"
  (if (or (null pt) (null len) (null ang))
      (princ "at-edit:ai-angle-line: 参数无效") nil)
  (if (and pt len ang)
      (progn
        (setq res (at-edit:mk-line pt (polar pt ang len) layer))
        (if res (list res) nil))))

(defun at-edit:ai-concentric (pt r1 r2 n layer / dr i res)
  "同心圆：pt 圆心，r1~r2 之间等距画 n 个圆，返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-concentric '(0 0) 10 50 5 nil)"
  (if (or (null pt) (null r1) (null r2) (null n) (< n 1))
      (princ "at-edit:ai-concentric: 参数无效") nil)
  (if (and pt r1 r2 n (>= n 1))
      (progn
        (setq dr (/ (- (max r1 r2) (min r1 r2)) (max 1 (1- n)))
              i 0)
        (while (< i n)
          (setq res (cons (at-edit:mk-circle pt (+ (min r1 r2) (* dr i)) layer) res))
          (setq i (1+ i)))
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-circumcircle (p1 p2 p3 layer / ax ay bx by cx cy d a2 b2 c2 ux uy c)
  "三点外接圆（求三角形外心），返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-circumcircle '(0 0) '(10 0) '(0 10) nil)"
  (setq ax (car p1) ay (cadr p1)
        bx (car p2) by (cadr p2)
        cx (car p3) cy (cadr p3)
        d (* 2.0 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by)))))
  (if (equal d 0.0 0.000001)
      (progn (princ "at-edit:ai-circumcircle: 三点共线") nil)
      (progn
        (setq a2 (+ (* ax ax) (* ay ay))
              b2 (+ (* bx bx) (* by by))
              c2 (+ (* cx cx) (* cy cy))
              ux (/ (+ (* a2 (- by cy)) (* b2 (- cy ay)) (* c2 (- ay by))) d)
              uy (/ (+ (* a2 (- cx bx)) (* b2 (- ax cx)) (* c2 (- bx ax))) d)
              c (list ux uy 0.0))
        (list (at-edit:mk-circle c (distance c p1) layer)))))

;; ============ 线/圆转换 ============

(defun at-edit:ai-line-to-rect (ent layer / pts b res)
  "直线转矩：以直线两端为对角线画矩形，返回闭合多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-line-to-rect (car (entsel)) nil)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (/= 2 (length pts)))
      (princ "at-edit:ai-line-to-rect: 需要直线") nil)
  (if (and pts (= 2 (length pts)))
      (progn
        (setq b (list (min (car (car pts)) (car (cadr pts)))
                      (min (cadr (car pts)) (cadr (cadr pts)))
                      (max (car (car pts)) (car (cadr pts)))
                      (max (cadr (car pts)) (cadr (cadr pts)))))
        (setq res (at-edit:mk-pl
                   (list (list (car b) (cadr b)) (list (caddr b) (cadr b))
                         (list (caddr b) (cadddr b)) (list (car b) (cadddr b)))
                   t layer))
        (if res (list res) nil))))

(defun at-edit:ai-line-to-circle (ent layer / pts c)
  "直线转圆：以直线为直径画圆，返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-line-to-circle (car (entsel)) nil)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (/= 2 (length pts)) (equal (car pts) (cadr pts) 0.000001))
      (progn (princ "at-edit:ai-line-to-circle: 需要非零长度直线") nil)
      (progn
        (setq c (at-edit:mid (car pts) (cadr pts)))
        (list (at-edit:mk-circle c (/ (distance (car pts) (cadr pts)) 2.0) layer)))))

(defun at-edit:ai-rect-to-circle (ent layer / b c r)
  "矩形转圆：以外接圆（半径=半对角线）画圆，返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-rect-to-circle (car (entsel)) nil)"
  (setq b (at-edit:bb-of ent))
  (if (null b)
      (progn (princ "at-edit:ai-rect-to-circle: 无包围盒") nil)
      (progn
        (setq c (list (/ (+ (car b) (caddr b)) 2.0)
                      (/ (+ (cadr b) (cadddr b)) 2.0) 0.0)
              r (/ (sqrt (+ (expt (- (caddr b) (car b)) 2)
                            (expt (- (cadddr b) (cadr b)) 2))) 2.0))
        (list (at-edit:mk-circle c r layer)))))

(defun at-edit:ai-circle-to-polygon (ent n layer / cr c r i a res)
  "圆转多边：按圆内接正 n 边形画闭合多段线，返回多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-circle-to-polygon (car (entsel)) 6 nil)"
  (setq cr (at-edit:circle-of ent))
  (if (or (null cr) (null n) (< n 3))
      (princ "at-edit:ai-circle-to-polygon: 需要圆且 n>=3") nil)
  (if (and cr n (>= n 3))
      (progn
        (setq c (car cr) r (cadr cr) i 0)
        (while (< i n)
          (setq a (+ (/ pi 2.0) (/ (* 2.0 pi i) n)))
          (setq res (cons (list (+ (car c) (* r (cos a)))
                                (+ (cadr c) (* r (sin a))) 0.0) res))
          (setq i (1+ i)))
        (list (at-edit:mk-pl (reverse res) t layer)))))

(defun at-edit:ai-circle-to-arc (ent a1 a2 layer / cr res d)
  "圆转弧：用同样圆心/半径建圆弧并删除圆（DXF 类型不能原地改）。
   返回新 ARC ename，失败返回 nil。"
  "ename 或 nil"
  "(at-edit:ai-circle-to-arc (car (entsel)) 0 1.5708 nil)"
  (setq cr (at-edit:circle-of ent))
  (if (or (null cr) (null a1) (null a2))
      (progn (princ "at-edit:ai-circle-to-arc: 需要圆和起止角") nil)
      (progn
        (setq d (entget ent))
        (setq res (at-edit:mk-arc (car cr) (cadr cr) a1 a2
                                  (if layer layer (cdr (assoc 8 d)))))
        (if res
            (progn
              (if (assoc 62 d) (entity:putdxf res 62 (cdr (assoc 62 d))))
              (entdel ent)
              res)
            nil))))

(defun at-edit:ai-arc-to-circle (ent layer / d res)
  "弧转圆：用同样圆心/半径建整圆并删除圆弧（DXF 类型不能原地改）。
   返回新 CIRCLE ename，失败返回 nil。"
  "ename 或 nil"
  "(at-edit:ai-arc-to-circle (car (entsel)) nil)"
  (setq d (entget ent))
  (if (or (null d) (/= "ARC" (cdr (assoc 0 d))))
      (progn (princ "at-edit:ai-arc-to-circle: 需要圆弧") nil)
      (progn
        (setq res (at-edit:mk-circle (cdr (assoc 10 d)) (cdr (assoc 40 d))
                                     (if layer layer (cdr (assoc 8 d)))))
        (if res
            (progn
              (if (assoc 62 d) (entity:putdxf res 62 (cdr (assoc 62 d))))
              (entdel ent)
              res)
            nil))))

(defun at-edit:ai-arc-to-sector (ent width layer / d c r a1 a2 p1 p2 p3 p4 res)
  "弧转扇环：把圆弧扩成带宽度的扇环（内外弧 + 两条径向线），返回图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-arc-to-sector (car (entsel)) 5.0 nil)"
  (setq d (entget ent))
  (if (or (null d) (/= "ARC" (cdr (assoc 0 d)))
          (null width) (<= width 0))
      (princ "at-edit:ai-arc-to-sector: 需要圆弧且带宽>0") nil)
  (if (and d (= "ARC" (cdr (assoc 0 d))) width (> width 0))
      (progn
        (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d))
              a1 (cdr (assoc 50 d)) a2 (cdr (assoc 51 d)))
        (setq p1 (polar c a1 r) p2 (polar c a2 r)
              p3 (polar c a2 (+ r width)) p4 (polar c a1 (+ r width)))
        (setq res (vl-remove nil
                              (list (at-edit:mk-arc c r a1 a2 layer)
                                    (at-edit:mk-arc c (+ r width) a1 a2 layer)
                                    (at-edit:mk-line p1 p4 layer)
                                    (at-edit:mk-line p2 p3 layer))))
        (if res res nil))))

(defun at-edit:seg-pt (p1 p2 tt)
  "线段参数点（tt=0..1）。"
  "点表"
  "(at-edit:seg-pt '(0 0) '(10 0) 0.5)"
  (list (+ (car p1) (* (- (car p2) (car p1)) tt))
        (+ (cadr p1) (* (- (cadr p2) (cadr p1)) tt))
        0.0))

(defun at-edit:rect-inside-p (p r)
  "点是否在矩形 (x1 y1 x2 y2) 内。"
  "T / nil"
  "(at-edit:rect-inside-p '(5 5) '(0 0 10 10))"
  (if (and (>= (car p) (car r)) (>= (cadr p) (cadr r))
           (<= (car p) (caddr r)) (<= (cadr p) (cadddr r)))
      t nil))

(defun at-edit:clip-line-rect (p1 p2 r / ts e ip tt lst a b mid res)
  "把线段按矩形裁剪，返回矩形外的线段表。"
  "线段表"
  "(at-edit:clip-line-rect '(0 0) '(10 0) '(-1 -1 5 1))"
  (setq ts (list 0.0 1.0))
  (foreach e (list (list (list (car r) (cadr r) 0.0) (list (caddr r) (cadr r) 0.0))
                   (list (list (caddr r) (cadr r) 0.0) (list (caddr r) (cadddr r) 0.0))
                   (list (list (caddr r) (cadddr r) 0.0) (list (car r) (cadddr r) 0.0))
                   (list (list (car r) (cadddr r) 0.0) (list (car r) (cadr r) 0.0)))
    (setq ip (inters p1 p2 (car e) (cadr e) t))
    (if ip
        (progn
          (setq tt (/ (distance p1 ip) (max 0.000001 (distance p1 p2))))
          (if (and (> tt 0.0001) (< tt 0.9999)) (setq ts (cons tt ts))))))
  (setq ts (vl-sort ts '<)
        res nil)
  (while (> (length ts) 1)
    (setq a (car ts) b (cadr ts))
    (setq mid (at-edit:seg-pt p1 p2 (/ (+ a b) 2.0)))
    (if (not (at-edit:rect-inside-p mid r))
        (setq res (cons (list (at-edit:seg-pt p1 p2 a)
                              (at-edit:seg-pt p1 p2 b)) res)))
    (setq ts (cdr ts)))
  (reverse res))

(defun at-edit:seg-clipped-p (orig segs)
  "裁剪结果是否改变了原线段（null 或不再是原线段即视为已裁剪）。"
  "T / nil"
  "(at-edit:seg-clipped-p '((0 0) (10 0)) (list (list '(0 0) '(10 0))))"
  (if (or (null segs)
          (not (and (= 1 (length segs))
                    (equal (car (car segs)) (car orig) 0.001)
                    (equal (cadr (car segs)) (cadr orig) 0.001))))
      t nil))

(defun at-edit:ai-circle-clean (circle ents gap layer / cr c r res en pts p1 p2 segs sub i n changed lay)
  "圆内清理：删除完全在圆内的图元；穿过圆的直线/多段线保留圆外部分。
   circle: 圆 ename；ents: 要清理的图元表；gap: 保留间隙（暂未使用，保留参数）；
   layer: 新线段图层（nil=原图元图层）。
   直线按圆裁剪；LWPOLYLINE 逐段裁剪后以 LINE 重建（丢失宽度/凸度）。
   返回处理过的图元数。"
  "整数"
  "(at-edit:ai-circle-clean (car (entsel)) (pickset:to-list (ssget)) 0 nil)"
  (setq cr (at-edit:circle-of circle))
  (if (null cr)
      (progn (princ "at-edit:ai-circle-clean: 第一个参数不是圆") nil)
      (progn
        (setq c (car cr) r (cadr cr) res 0)
        (command "_.UNDO" "Begin")
        (foreach en ents
          (setq pts (at-edit:pts-of en))
          (cond
            ((and pts (= 2 (length pts)))
             (setq p1 (car pts) p2 (cadr pts)
                   segs (at-edit:clip-line-circle p1 p2 c r))
             (if (at-edit:seg-clipped-p (list p1 p2) segs)
                 (progn
                   (setq lay (if layer layer (entity:getdxf en 8)))
                   (entdel en)
                   (foreach s segs
                     (at-edit:mk-line (car s) (cadr s) lay))
                   (setq res (1+ res)))))
            ((and pts (member (cdr (assoc 0 (entget en))) '("LWPOLYLINE" "POLYLINE")))
             (setq i 0 segs nil changed nil n (length pts))
             (while (< i n)
               (setq p1 (nth i pts)
                     p2 (nth (rem (1+ i) n) pts)
                     sub (at-edit:clip-line-circle p1 p2 c r))
               (if (at-edit:seg-clipped-p (list p1 p2) sub)
                   (setq changed t))
               (setq segs (append segs sub))
               (setq i (1+ i)))
             (if changed
                 (progn
                   (setq lay (if layer layer (entity:getdxf en 8)))
                   (entdel en)
                   (foreach s segs
                     (at-edit:mk-line (car s) (cadr s) lay))
                   (setq res (1+ res)))))
            (t
             (setq p1 (at-edit:bb-of en))
             (if (and p1
                      (<= (distance (list (car p1) (cadr p1)) c) r)
                      (<= (distance (list (caddr p1) (cadddr p1)) c) r))
                 (progn (entdel en) (setq res (1+ res)))))))
        (command "_.UNDO" "End")
        res)))

(defun at-edit:clip-line-circle (p1 p2 c r / d u dx dy a b disc t1 t2 pa pb res)
  "把线段按圆裁剪，返回圆外线段表（每段 (起点 终点)）。"
  "线段表"
  "(at-edit:clip-line-circle '(0 0) '(10 0) '(5 0) 2)"
  (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1)))
  (setq a (+ (* dx dx) (* dy dy)))
  (setq b (* 2.0 (+ (* dx (- (car p1) (car c))) (* dy (- (cadr p1) (cadr c))))))
  (setq d (+ (* (- (car p1) (car c)) (- (car p1) (car c)))
             (* (- (cadr p1) (cadr c)) (- (cadr p1) (cadr c)))
             (- (* r r))))
  (setq disc (- (* b b) (* 4.0 a d)))
  (cond
    ((or (<= a 0.0) (< disc 0.0))
     (list (list p1 p2)))
    (t
     (setq t1 (/ (- (- b) (sqrt disc)) (* 2.0 a))
           t2 (/ (+ (- b) (sqrt disc)) (* 2.0 a)))
     (setq res nil)
     (if (> t1 0.0)
         (setq res (cons (list p1 (list (+ (car p1) (* t1 dx))
                                        (+ (cadr p1) (* t1 dy)) 0.0)) res)))
     (if (< t2 1.0)
         (setq res (cons (list (list (+ (car p1) (* t2 dx))
                                     (+ (cadr p1) (* t2 dy)) 0.0) p2) res)))
     (reverse res))))

;; ============ 多段线编辑 ============

(defun at-edit:ai-vertex-circles (ent r layer / pts res)
  "顶点画圆：在多段线每个顶点画圆，返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-vertex-circles (car (entsel)) 2 nil)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (null r) (<= r 0))
      (princ "at-edit:ai-vertex-circles: 参数无效") nil)
  (if (and pts r)
      (progn
        (foreach p pts
          (setq res (cons (at-edit:mk-circle p r layer) res)))
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-pl-reverse (ent / obj n i pts bulges newpts newbul closed arr flat p)
  "PL反向：颠倒多段线顶点顺序（凸度取负并按段重排），返回原 ename。"
  "ename 或 nil"
  "(at-edit:ai-pl-reverse (car (entsel)))"
  (setq pts (at-edit:pts-of ent))
  (setq n (length pts))
  (if (or (null pts) (< n 2))
      (progn (princ "at-edit:ai-pl-reverse: 需要至少 2 个顶点的多段线") nil)
      (progn
        (setq obj (vlax-ename->vla-object ent))
        (setq i 0 bulges nil)
        (while (< i n)
          (setq bulges (cons (vl-catch-all-apply 'vla-getbulge (list obj i)) bulges))
          (setq i (1+ i)))
        (setq bulges (reverse bulges))
        (setq newpts (reverse pts))
        (setq newbul nil i 0)
        (while (< i (1- n))
          (setq newbul (cons (- (nth (- n 2 i) bulges)) newbul))
          (setq i (1+ i)))
        (setq newbul (reverse newbul))
        (setq closed (= 1 (logand 1 (cdr (assoc 70 (entget ent))))))
        (if closed
            (setq newbul (append newbul (list (- (nth (1- n) bulges)))))
            (setq newbul (append newbul (list 0.0))))
        (setq flat nil)
        (foreach p newpts
          (setq flat (append flat (list (float (car p)) (float (cadr p))))))
        (setq arr (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* 2 n)))))
        (vlax-safearray-fill arr flat)
        (vla-put-coordinates obj arr)
        (setq i 0)
        (while (< i n)
          (vla-setbulge obj i (nth i newbul))
          (setq i (1+ i)))
        (entupd ent)
        ent)))

(defun at-edit:ai-extrude-vertex (ent idx dist layer / pts p prev next ang np res)
  "挤出顶点（简化）：把第 idx 个顶点沿角平分线外移 dist，返回新多段线。
   points: ent 多段线；idx 0 起；dist 外移距离。"
  "ename 或 nil"
  "(at-edit:ai-extrude-vertex (car (entsel)) 0 10 nil)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (null idx) (< idx 0) (>= idx (length pts)))
      (princ "at-edit:ai-extrude-vertex: 顶点号无效") nil)
  (if (and pts idx (>= idx 0) (< idx (length pts)))
      (progn
        (setq p (nth idx pts)
              prev (if (> idx 0) (nth (1- idx) pts) nil)
              next (if (< (1+ idx) (length pts)) (nth (1+ idx) pts) nil))
        (cond
          ((and prev next)
           (setq ang (/ (+ (angle p prev) (angle p next)) 2.0)))
          (prev (setq ang (angle p prev)))
          (next (setq ang (angle p next)))
          (t (setq ang 0.0)))
        (setq np (polar p ang dist))
        (setq pts (append (if (> idx 0) (at-edit:head pts idx) nil)
                          (list np)
                          (if (< (1+ idx) (length pts))
                              (at-edit:tail pts idx) nil)))
        (setq res (at-edit:mk-pl pts (= 1 (cdr (assoc 70 (entget ent)))) layer))
        res)))

(defun at-edit:head (lst n / res i)
  "取表前 n 个元素。"
  "list"
  "(at-edit:head '(1 2 3 4) 2)"
  (setq res nil i 0)
  (foreach x lst
    (if (< i n) (setq res (cons x res)))
    (setq i (1+ i)))
  (reverse res))

(defun at-edit:tail (lst n / res i)
  "取表第 n 个之后的元素。"
  "list"
  "(at-edit:tail '(1 2 3 4) 1)"
  (setq res nil i 0)
  (foreach x lst
    (if (> i n) (setq res (cons x res)))
    (setq i (1+ i)))
  (reverse res))

;; ============ 复制类 ============

(defun at-edit:ai-direction-copy (ent vec n layer / res i e)
  "方向复制：把图元沿 vec 方向复制 n 份，返回新图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-direction-copy (car (entsel)) '(10 0) 5 nil)"
  (if (or (null ent) (null vec) (null n) (< n 1))
      (princ "at-edit:ai-direction-copy: 参数无效") nil)
  (if (and ent vec n (>= n 1))
      (progn
        (command "_.UNDO" "Begin")
        (setq i 1 res nil)
        (while (<= i n)
          (setq e (at-edit:copy-ent ent (list (* (car vec) i)
                                               (* (cadr vec) i) 0.0) layer))
          (if e (setq res (cons e res)))
          (setq i (1+ i)))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(defun at-edit:ai-angle-copy (ent pt ang n layer / res i e)
  "角度复制：把图元绕 pt 每次旋转 ang，共复制 n 份，返回新图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-angle-copy (car (entsel)) '(0 0) 0.7854 4 nil)"
  (if (or (null ent) (null pt) (null ang) (null n) (< n 1))
      (princ "at-edit:ai-angle-copy: 参数无效") nil)
  (if (and ent pt ang n (>= n 1))
      (progn
        (command "_.UNDO" "Begin")
        (setq i 1 res nil)
        (while (<= i n)
          (setq e (at-edit:rotate-copy ent pt (* ang i) layer))
          (if e (setq res (cons e res)))
          (setq i (1+ i)))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(defun at-edit:copy-ent (ent off layer / e)
  "复制图元并平移 off，返回新 ename。"
  "ename 或 nil"
  "(at-edit:copy-ent (car (entsel)) '(10 0) nil)"
  (setq e (vl-catch-all-apply 'vlax-invoke
                              (list (vlax-ename->vla-object ent) 'Copy)))
  (if (vl-catch-all-error-p e)
      nil
      (progn
        (vl-catch-all-apply 'vlax-invoke
                            (list e 'Move (vlax-3d-point '(0 0 0))
                                  (vlax-3d-point off)))
        (if layer (vl-catch-all-apply 'vla-put-layer (list e layer)))
        (vlax-vla-object->ename e))))

(defun at-edit:rotate-copy (ent pt ang layer / e)
  "复制图元并绕 pt 旋转 ang，返回新 ename。"
  "ename 或 nil"
  "(at-edit:rotate-copy (car (entsel)) '(0 0) 1.57 nil)"
  (setq e (vl-catch-all-apply 'vlax-invoke
                              (list (vlax-ename->vla-object ent) 'Copy)))
  (if (vl-catch-all-error-p e)
      nil
      (progn
        (vl-catch-all-apply 'vlax-invoke
                            (list e 'Rotate (vlax-3d-point pt) ang))
        (if layer (vl-catch-all-apply 'vla-put-layer (list e layer)))
        (vlax-vla-object->ename e))))

(defun at-edit:ai-inter-copy (ents target n layer / res ip i j e p1 p2)
  "交点复制：在选中直线的交点处复制 target，返回复制表。"
  "ename 列表或 nil"
  "(at-edit:ai-inter-copy (pickset:to-list (ssget)) (car (entsel)) nil nil)"
  (if (or (null ents) (null target))
      (princ "at-edit:ai-inter-copy: 参数无效") nil)
  (if (and ents target)
      (progn
        (setq res nil i 0)
        (command "_.UNDO" "Begin")
        (while (< i (length ents))
          (setq j (1+ i))
          (while (< j (length ents))
            (setq p1 (at-edit:pts-of (nth i ents))
                  p2 (at-edit:pts-of (nth j ents)))
            (if (and p1 p2 (= 2 (length p1)) (= 2 (length p2)))
                (progn
                  (setq ip (at-edit:inter-pts (car p1) (cadr p1)
                                              (car p2) (cadr p2)))
                  (if ip
                      (progn
                        (setq e (at-edit:move-copy target
                                                   (list (- (car ip)
                                                            (car (at-edit:ent-pt target)))
                                                         (- (cadr ip)
                                                            (cadr (at-edit:ent-pt target)))
                                                         0.0)
                                                   layer))
                        (if e (setq res (cons e res)))))))
            (setq j (1+ j)))
          (setq i (1+ i)))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(defun at-edit:ent-pt (ent / d p)
  "取图元代表点（组码 10）。"
  "点表"
  "(at-edit:ent-pt (car (entsel)))"
  (setq d (entget ent))
  (if d
      (progn
        (setq p (cdr (assoc 10 d)))
        (if p p '(0.0 0.0 0.0)))
      '(0.0 0.0 0.0)))

(defun at-edit:move-copy (ent off layer / e)
  "复制并平移（绝对偏移）。"
  "ename 或 nil"
  "(at-edit:move-copy (car (entsel)) '(10 0) nil)"
  (at-edit:copy-ent ent off layer))

;; ============ 描图/中心线/断线 ============

(defun at-edit:ai-trace-copy (ents dx dy layer / res e)
  "描图（简化）：把选中的图元整体偏移复制一遍，返回新图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-trace-copy (pickset:to-list (ssget)) 20 0 nil)"
  (if (null ents)
      (progn (princ "at-edit:ai-trace-copy: ents 为空") nil)
      (progn
        (command "_.UNDO" "Begin")
        (foreach e ents
          (setq e (at-edit:copy-ent e (list dx dy 0.0) layer))
          (if e (setq res (cons e res))))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(defun at-edit:ai-centerline (ents ext layer / res e cr c r b cx cy len)
  "加中心线：圆画十字中心线，其他图元按包围盒中心画十字；ext 为外伸长度。
   返回线表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-centerline (pickset:to-list (ssget)) 5 nil)"
  (setq ext (if (and (numberp ext) (> ext 0)) ext 2.0))
  (foreach e ents
    (setq cr (at-edit:circle-of e))
    (cond
      (cr
       (setq c (car cr) r (cadr cr))
       (setq res (cons (at-edit:mk-line
                        (list (- (car c) r ext) (cadr c) 0.0)
                        (list (+ (car c) r ext) (cadr c) 0.0) layer) res))
       (setq res (cons (at-edit:mk-line
                        (list (car c) (- (cadr c) r ext) 0.0)
                        (list (car c) (+ (cadr c) r ext) 0.0) layer) res)))
      (t
       (setq b (at-edit:bb-of e))
       (if b
           (progn
             (setq cx (/ (+ (car b) (caddr b)) 2.0)
                   cy (/ (+ (cadr b) (cadddr b)) 2.0)
                   len (/ (max (- (caddr b) (car b))
                               (- (cadddr b) (cadr b))) 2.0))
             (setq res (cons (at-edit:mk-line
                              (list (- cx len ext) cy 0.0)
                              (list (+ cx len ext) cy 0.0) layer) res))
             (setq res (cons (at-edit:mk-line
                              (list cx (- cy len ext) 0.0)
                              (list cx (+ cy len ext) 0.0) layer) res))))))
  (setq res (vl-remove nil res))
  (if res res nil)))

(defun at-edit:ai-self-break (ents gap / res i j p1 p2 p3 p4 ip cuts en pts c1 c2)
  "自断线（简化）：选中直线两两求交，在交点处留 gap 间隙断开。
   返回新线段表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-self-break (pickset:to-list (ssget)) 2.0)"
  (if (or (null ents) (null gap) (< gap 0))
      (progn (princ "at-edit:ai-self-break: 参数无效") nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq i 0 res nil)
        (while (< i (length ents))
          (setq pts (at-edit:pts-of (nth i ents)))
          (if (and pts (= 2 (length pts)))
              (progn
                (setq p1 (car pts) p2 (cadr pts) cuts nil)
                (setq j 0)
                (while (< j (length ents))
                  (if (/= i j)
                      (progn
                        (setq p3 (at-edit:pts-of (nth j ents)))
                        (if (and p3 (= 2 (length p3)))
                            (progn
                              (setq ip (at-edit:inter-pts p1 p2 (car p3) (cadr p3)))
                              (if ip
                                  (setq cuts (cons (distance p1 ip) cuts)))))))
                  (setq j (1+ j)))
                (if cuts
                    (progn
                      (setq cuts (vl-sort cuts '<))
                      (setq c1 0.0)
                      (foreach c2 cuts
                        (if (> (- c2 c1) gap)
                            (progn
                              (setq res (cons (at-edit:mk-line
                                               (polar p1 (angle p1 p2) c1)
                                               (polar p1 (angle p1 p2) (- c2 gap))
                                               nil) res))
                              (setq c1 (+ c2 gap))))
                        )
                      (setq res (cons (at-edit:mk-line
                                       (polar p1 (angle p1 p2) c1) p2 nil) res))
                      (entdel (nth i ents)))
                    (setq res (cons (nth i ents) res)))))
          (setq i (1+ i)))
        (command "_.UNDO" "End")
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-distort-line (ent amount / pts p1 p2 mid nrm g n closed i np res)
  "直线变形：直线换成三点多段线；多段线把所有中间顶点沿首末端法向平移 amount。
   闭合多段线不支持（返回 nil）。返回新图元，失败返回 nil。"
  "ename 或 nil"
  "(at-edit:ai-distort-line (car (entsel)) 10)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (< (length pts) 2) (null amount))
      (progn (princ "at-edit:ai-distort-line: 需要线/多段线和偏移量") nil)
      (if (and (> (length pts) 2)
               (= 1 (logand 1 (cdr (assoc 70 (entget ent))))))
          (progn (princ "at-edit:ai-distort-line: 闭合多段线不支持") nil)
          (progn
            (setq p1 (car pts) p2 (car (reverse pts))
                  nrm (angle p1 p2))
            (cond
              ((= 2 (length pts))
               (setq mid (at-edit:mid p1 p2)
                     g (polar mid (+ nrm (/ pi 2.0)) amount))
               (setq res (at-edit:mk-pl (list p1 g p2) nil nil)))
              (t
               (setq np nil i 1 closed nil)
               (while (< i (1- (length pts)))
                 (setq np (cons (polar (nth i pts) (+ nrm (/ pi 2.0)) amount) np))
                 (setq i (1+ i)))
               (setq res (at-edit:mk-pl (append (list p1) (reverse np) (list p2))
                                        nil nil))))
            (if res
                (progn (entdel ent) res)
                nil)))))

(defun at-edit:lerp (p1 p2 tt)
  "两点线性插值。"
  "点表"
  "(at-edit:lerp '(0 0) '(10 0) 0.5)"
  (list (+ (car p1) (* (- (car p2) (car p1)) tt))
        (+ (cadr p1) (* (- (cadr p2) (cadr p1)) tt))
        0.0))

(defun at-edit:ai-frame-trim (ents inner / res e b bb n pts p1 p2 segs sub changed i lay)
  "双框内剪：删除内框内的图元部分。
   ents: 待处理图元；inner: 内框图元（用其包围盒作为矩形）。
   完全在内的图元删除；穿过内框的直线/多段线保留框外部分。
   返回处理过的图元数。"
  "整数"
  "(at-edit:ai-frame-trim (pickset:to-list (ssget)) (car (entsel)))"
  (setq b (at-edit:bb-of inner))
  (if (null b)
      (progn (princ "at-edit:ai-frame-trim: 内框无包围盒") nil)
      (progn
        (setq n 0)
        (command "_.UNDO" "Begin")
        (foreach e ents
          (setq pts (at-edit:pts-of e))
          (cond
            ((and pts (= 2 (length pts)))
             (setq segs (at-edit:clip-line-rect (car pts) (cadr pts) b))
             (if (at-edit:seg-clipped-p (list (car pts) (cadr pts)) segs)
                 (progn
                   (setq lay (entity:getdxf e 8))
                   (entdel e)
                   (foreach s segs
                     (at-edit:mk-line (car s) (cadr s) lay))
                   (setq n (1+ n)))))
            ((and pts (member (cdr (assoc 0 (entget e))) '("LWPOLYLINE" "POLYLINE")))
             (setq i 0 segs nil changed nil n (length pts))
             (while (< i n)
               (setq p1 (nth i pts)
                     p2 (nth (rem (1+ i) n) pts)
                     sub (at-edit:clip-line-rect p1 p2 b))
               (if (at-edit:seg-clipped-p (list p1 p2) sub)
                   (setq changed t))
               (setq segs (append segs sub))
               (setq i (1+ i)))
             (if changed
                 (progn
                   (setq lay (entity:getdxf e 8))
                   (entdel e)
                   (foreach s segs
                     (at-edit:mk-line (car s) (cadr s) lay))
                   (setq n (1+ n)))))
            (t
             (setq bb (at-edit:bb-of e))
             (if (and bb
                      (>= (car bb) (car b)) (>= (cadr bb) (cadr b))
                      (<= (caddr bb) (caddr b)) (<= (cadddr bb) (cadddr b)))
                 (progn (entdel e) (setq n (1+ n)))))))
        (command "_.UNDO" "End")
        n)))

(defun at-edit:ai-boundary-grid (pl spacing layer / b edges x y res segs)
  "边界分格：在闭合多段线内按 spacing 画网格线（超出边界的部分裁掉）。
   非多段线时退回包围盒网格。返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-boundary-grid (car (entsel)) 50 nil)"
  (setq b (at-edit:bb-of pl))
  (if (or (null b) (null spacing) (<= spacing 0))
      (progn (princ "at-edit:ai-boundary-grid: 参数无效") nil)
      (progn
        (setq edges (at-edit:poly-edges pl))
        (setq res nil
              x (+ (car b) spacing))
        (while (< x (caddr b))
          (setq segs (if edges
                         (at-edit:clip-grid (list x (cadr b) 0.0)
                                            (list x (cadddr b) 0.0)
                                            edges layer)
                         (list (at-edit:mk-line
                                (list x (cadr b) 0.0)
                                (list x (cadddr b) 0.0) layer))))
          (foreach s segs (if s (setq res (cons s res))))
          (setq x (+ x spacing)))
        (setq y (+ (cadr b) spacing))
        (while (< y (cadddr b))
          (setq segs (if edges
                         (at-edit:clip-grid (list (car b) y 0.0)
                                            (list (caddr b) y 0.0)
                                            edges layer)
                         (list (at-edit:mk-line
                                (list (car b) y 0.0)
                                (list (caddr b) y 0.0) layer))))
          (foreach s segs (if s (setq res (cons s res))))
          (setq y (+ y spacing)))
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-sharp-corners (ents tol layer / res i j p1 p2 p3 p4 ip d1 d2 e1 e2)
  "批量尖角：两线端点相近时把端点延伸到交点（倒尖角=尖角连接）。
   tol: 端点容差；返回修改的线表。"
  "ename 列表或 nil"
  "(at-edit:ai-sharp-corners (pickset:to-list (ssget)) 1.0 nil)"
  (setq tol (if (and (numberp tol) (> tol 0)) tol 1.0))
  (setq i 0 res nil)
  (while (< i (length ents))
    (setq p1 (at-edit:pts-of (nth i ents)))
    (if p1
        (progn
          (setq j (1+ i))
          (while (< j (length ents))
            (setq p2 (at-edit:pts-of (nth j ents)))
            (if (and p2 (= 2 (length p1)) (= 2 (length p2)))
                (progn
                  (setq ip (inters (car p1) (cadr p1) (car p2) (cadr p2) nil))
                  (if ip
                      (progn
                        (setq d1 (min (distance (car p1) ip) (distance (cadr p1) ip))
                              d2 (min (distance (car p2) ip) (distance (cadr p2) ip)))
                        (if (and (<= d1 tol) (<= d2 tol))
                            (progn
                              (if (< (distance (car p1) ip) (distance (cadr p1) ip))
                                  (entity:putdxf (nth i ents) 10 ip)
                                  (entity:putdxf (nth i ents) 11 ip))
                              (if (< (distance (car p2) ip) (distance (cadr p2) ip))
                                  (entity:putdxf (nth j ents) 10 ip)
                                  (entity:putdxf (nth j ents) 11 ip))
                              (setq res (cons (nth i ents) res))
                              (setq res (cons (nth j ents) res))))))))
            (setq j (1+ j)))))
    (setq i (1+ i)))
  (if res (reverse res) nil))

;; ============ 曲线转换 ============

(defun at-edit:ai-pl-to-spline (ent layer / pts dxf)
  "PL转SPL：用多段线顶点生成拟合样条，返回 SPLINE ename；失败返回 nil。"
  "ename 或 nil"
  "(at-edit:ai-pl-to-spline (car (entsel)) nil)"
  (setq pts (at-edit:pts-of ent))
  (if (or (null pts) (< (length pts) 4))
      (progn (princ "at-edit:ai-pl-to-spline: 至少 4 个顶点") nil)
      (progn
        (setq dxf (append (list '(0 . "SPLINE") '(100 . "AcDbEntity")
                                (cons 8 (if layer layer (getvar "clayer")))
                                '(100 . "AcDbSpline")
                                '(210 0.0 0.0 1.0)
                                '(70 . 8) '(71 . 3)
                                (cons 74 (length pts)))
                          (mapcar '(lambda (p) (cons 11 (list (car p) (cadr p) 0.0))) pts)))
        (entmakex dxf))))

(defun at-edit:ai-solid-circle (c r layer / e)
  "实心圆：用 DONUT 内径 0 画实心圆，返回 ename。"
  "ename 或 nil"
  "(at-edit:ai-solid-circle '(0 0) 10 nil)"
  (if (or (null c) (null r) (<= r 0))
      (progn (princ "at-edit:ai-solid-circle: 参数无效") nil)
      (progn
        (command "_.DONUT" 0.0 r c "")
        (setq e (entlast))
        (if (and e (= "LWPOLYLINE" (cdr (assoc 0 (entget e)))))
            (progn (if layer (entity:putdxf e 8 layer)) e)
            nil))))

(defun at-edit:ai-two-point-circle (p1 p2 layer / c)
  "两点画圆：以两点为直径画圆，返回圆表。"
  "ename 列表或 nil"
  "(at-edit:ai-two-point-circle '(0 0) '(10 0) nil)"
  (if (or (null p1) (null p2) (equal p1 p2 0.000001))
      (progn (princ "at-edit:ai-two-point-circle: 两点重合") nil)
      (progn
        (setq c (at-edit:mid p1 p2))
        (list (at-edit:mk-circle c (/ (distance p1 p2) 2.0) layer)))))

;; ============ 线型/符号 ============

(defun at-edit:ai-width-line (pts width layer / res i p q nrm a b l r)
  "宽度线（简化）：沿折线两侧各偏移 width/2 画双线，端头封口。
   返回 (左线 右线 端封口1 端封口2) 表。"
  "ename 列表或 nil"
  "(at-edit:ai-width-line (at-edit:pts-of (car (entsel))) 10 nil)"
  (if (or (null pts) (< (length pts) 2) (null width) (<= width 0))
      (progn (princ "at-edit:ai-width-line: 参数无效") nil)
      (progn
        (setq l nil r nil i 0)
        (while (< i (length pts))
          (setq p (nth i pts)
                a (if (> i 0) (angle (nth (1- i) pts) p) nil)
                b (if (< (1+ i) (length pts)) (angle p (nth (1+ i) pts)) nil))
          (cond
            ((and a b) (setq nrm (/ (+ a b) 2.0)))
            (a (setq nrm a))
            (b (setq nrm b))
            (t (setq nrm 0.0)))
          (setq q (+ nrm (/ pi 2.0)))
          (setq l (cons (polar p q (/ width 2.0)) l)
                r (cons (polar p (- q pi) (/ width 2.0)) r))
          (setq i (1+ i)))
        (setq l (reverse l) r (reverse r))
        (setq res (vl-remove nil
                             (list (at-edit:mk-pl l nil layer)
                                   (at-edit:mk-pl r nil layer)
                                   (at-edit:mk-line (car l) (car r) layer)
                                   (at-edit:mk-line (car (reverse l)) (car (reverse r)) layer))))
        res)))

(defun at-edit:ai-pattern-line (p1 p2 amp periods layer / len i n a p res)
  "花样线（简化）：沿两点画正弦波折线，amp 振幅，periods 波数。
   返回多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-pattern-line '(0 0) '(100 0) 10 3 nil)"
  (if (or (null p1) (null p2) (null amp) (null periods) (<= periods 0))
      (progn (princ "at-edit:ai-pattern-line: 参数无效") nil)
      (progn
        (setq len (distance p1 p2)
              n 60 i 0 res nil
              a (angle p1 p2))
        (while (<= i n)
          (setq p (polar p1 a (* len (/ (float i) n))))
          (setq p (polar p (+ a (/ pi 2.0))
                         (* amp (sin (* 2.0 pi periods (/ (float i) n))))))
          (setq res (cons p res))
          (setq i (1+ i)))
        (setq res (at-edit:mk-pl (reverse res) nil layer))
        (if res (list res) nil))))

(defun at-edit:ai-line-with-circles (p1 p2 r step layer / len a i p res n e)
  "带圆线：两点连线，并按 step 间距在线上画半径 r 的圆。返回图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-line-with-circles '(0 0) '(100 0) 3 20 nil)"
  (if (or (null p1) (null p2) (null r) (null step) (<= step 0))
      (progn (princ "at-edit:ai-line-with-circles: 参数无效") nil)
      (progn
        (setq len (distance p1 p2)
              a (angle p1 p2)
              i 0 res nil)
        (setq res (cons (at-edit:mk-line p1 p2 layer) res))
        (while (<= i len)
          (setq p (polar p1 a i))
          (setq res (cons (at-edit:mk-circle p r layer) res))
          (setq i (+ i step)))
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-solid-star (c r1 r2 n layer / res)
  "实心星（简化）：星形多段线 + 内部填充 SOLID 不生成，仅返回星形多段线。
   与 at-edit:ai-star 相同，便于菜单对照。"
  "ename 列表或 nil"
  "(at-edit:ai-solid-star '(0 0) 50 20 5 nil)"
  (at-edit:ai-star c r1 r2 n layer))

;; ============ 视图/系统 ============

(defun at-edit:ai-osnap (mode / old)
  "对象捕捉：设置 OSMODE（mode 为位码），返回原值。"
  "整数或 nil"
  "(at-edit:ai-osnap 39)"
  (setq old (getvar "OSMODE"))
  (if (and (numberp mode) (setvar "OSMODE" mode)) old nil))

(defun at-edit:ai-draw-angle (ang / old)
  "绘图角度：设置 SNAPANG（弧度），返回原值。"
  "实数或 nil"
  "(at-edit:ai-draw-angle 0.7854)"
  (setq old (getvar "SNAPANG"))
  (if (and (numberp ang) (setvar "SNAPANG" ang)) old nil))

(defun at-edit:ai-view-twist (ang / deg r1 r2 r3 r)
  "旋转视图：用 UCS Z + PLAN 设置视图 twist（弧度），随后恢复 WCS。
   VIEWTWIST 是只读变量，直接 setvar 会被 CAD 拒绝。
   返回当前 VIEWTWIST（弧度），失败 nil。"
  "实数或 nil"
  "(at-edit:ai-view-twist 0.7854)"
  (if (not (numberp ang))
      (progn (princ "at-edit:ai-view-twist: 角度无效") nil)
      (progn
        ;; UCS 逆时针为正，PLAN 后 VIEWTWIST 符号相反
        (setq deg (- (* ang (/ 180.0 pi))))
        (setq r1 (vl-catch-all-apply 'command-s (list "_.UCS" "_Z" deg)))
        (setq r2 (vl-catch-all-apply 'command-s (list "_.PLAN" "_C")))
        (setq r3 (vl-catch-all-apply 'command-s (list "_.UCS" "_W")))
        (if (or (vl-catch-all-error-p r1)
                (vl-catch-all-error-p r2)
                (vl-catch-all-error-p r3))
            nil
            (progn
              (setq r (vl-catch-all-apply 'getvar (list "VIEWTWIST")))
              (if (vl-catch-all-error-p r) nil r))))))

(defun at-edit:ai-start-point (curve / p)
  "查询起点：返回曲线起点。"
  "点表或 nil"
  "(at-edit:ai-start-point (car (entsel)))"
  (setq p (vl-catch-all-apply 'vlax-curve-getStartPoint (list curve)))
  (if (or (vl-catch-all-error-p p) (null p)) nil p))

;; ============ 中线/提示框/弧切角 ============

(defun at-edit:ai-midline (l1 l2 layer / p1 p2 p3 p4)
  "中线：连接两条线的中点，返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-midline (car (entsel)) (car (entsel)) nil)"
  (setq p1 (at-edit:pts-of l1) p2 (at-edit:pts-of l2))
  (if (or (null p1) (null p2) (/= 2 (length p1)) (/= 2 (length p2)))
      (progn (princ "at-edit:ai-midline: 需要两条线") nil)
      (progn
        (setq p3 (at-edit:mid (car p1) (cadr p1))
              p4 (at-edit:mid (car p2) (cadr p2)))
        (setq p1 (at-edit:mk-line p3 p4 layer))
        (if p1 (list p1) nil))))

(defun at-edit:ai-callout (pt w h text layer / b1 b2 res t1 t2 t3 t4)
  "提示框：在 pt 上方画矩形 + 引线 + 文字，返回图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-callout '(0 0) 60 20 \"说明\" nil)"
  (if (or (null pt) (null text))
      (progn (princ "at-edit:ai-callout: 参数无效") nil)
      (progn
        (setq w (if (and (numberp w) (> w 0)) w 60.0)
              h (if (and (numberp h) (> h 0)) h 20.0))
        (setq t1 (list (+ (car pt) 5.0) (+ (cadr pt) 5.0) 0.0)
              t2 (list (+ (car pt) 5.0) (+ (cadr pt) 5.0 h) 0.0)
              t3 (list (+ (car pt) 5.0 w) (+ (cadr pt) 5.0 h) 0.0)
              t4 (list (+ (car pt) 5.0 w) (+ (cadr pt) 5.0) 0.0))
        (setq res (vl-remove nil
                             (list (at-edit:mk-line pt t1 layer)
                                   (at-edit:mk-line t1 t2 layer)
                                   (at-edit:mk-line t2 t3 layer)
                                   (at-edit:mk-line t3 t4 layer)
                                   (at-edit:mk-line t4 t1 layer))))
        (setq b1 (at-edit:mk-line pt (list (car pt) (+ (cadr pt) 0.0) 0.0) layer))
        (setq b2 (entmakex (list '(0 . "TEXT")
                                 (cons 10 (list (+ (car pt) 8.0)
                                                (+ (cadr pt) 8.0) 0.0))
                                 (cons 1 text)
                                 (cons 40 (* 0.5 h)))))
        (if b2
            (progn (if layer (entity:putdxf b2 8 layer))
                   (setq res (cons b2 res))))
        (if res (reverse res) nil))))

(defun at-edit:ai-arc-corner (p1 p2 p3 r layer / a1 a2 half d t1 t2 c ang res)
  "弧切角线：在 p1-p2-p3 转角处画半径 r 的相切圆弧，返回弧表。"
  "ename 列表或 nil"
  "(at-edit:ai-arc-corner '(0 0) '(50 0) '(50 50) 10 nil)"
  (if (or (null p1) (null p2) (null p3) (null r) (<= r 0))
      (progn (princ "at-edit:ai-arc-corner: 参数无效") nil)
      (progn
        (setq a1 (angle p2 p1)
              a2 (angle p2 p3)
              half (abs (/ (- a2 a1) 2.0)))
        (if (or (< half 0.0001) (> half 1.5707))
            (progn (princ "at-edit:ai-arc-corner: 三点接近共线") nil)
            (progn
              (setq d (/ r (at-edit:tan half))
                    t1 (polar p2 a1 d)
                    t2 (polar p2 a2 d)
                    ang (/ (+ a1 a2) 2.0)
                    c (polar p2 ang (/ r (sin half))))
              (setq res (at-edit:mk-arc c r
                                        (angle c t1) (angle c t2) layer))
              (if res (list res) nil))))))

;; ============ 双线修剪/倒尖角/多线 ============

(defun at-edit:ents-inters (e1 e2 / o1 o2 r out coords)
  "用 vla-IntersectWith 求两图元交点（不含延长线），返回点表。"
  "点表 / nil"
  "(at-edit:ents-inters (car (entsel)) (car (entsel)))"
  (setq o1 (vlax-ename->vla-object e1)
        o2 (vlax-ename->vla-object e2)
        r (vl-catch-all-apply 'vla-IntersectWith (list o1 o2 0)))
  (if (or (vl-catch-all-error-p r) (null r))
      nil
      (progn
        (setq coords (vl-catch-all-apply 'vlax-safearray->list
                                         (list (vlax-variant-value r))))
        (if (or (vl-catch-all-error-p coords) (null coords))
            nil
            (progn
              (setq out nil)
              (while coords
                (setq out (cons (list (car coords) (cadr coords)
                                      (if (numberp (caddr coords)) (caddr coords) 0.0))
                                out)
                      coords (cdddr coords)))
              (reverse out))))))

(defun at-edit:ai-double-line-trim (b1 b2 ents layer / p1 p2 ia ib segs en pts
                                      i1 i2 res d1 d2)
  "双线修剪：把选中直线夹在两条边界线/弧之间的部分剪掉，保留两端。
   边界可为 LINE/CIRCLE/ARC/LWPOLYLINE（vla-IntersectWith 求交）。
   返回新线段表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-double-line-trim (car (entsel)) (car (entsel)) (pickset:to-list (ssget)) nil)"
  (if (or (null b1) (null b2) (null ents))
      (progn (princ "at-edit:ai-double-line-trim: 参数无效") nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq res nil)
        (foreach en ents
          (if (not (member en (list b1 b2)))
              (progn
                (setq pts (at-edit:pts-of en))
                (if (and pts (= 2 (length pts)))
                    (progn
                      (setq p1 (car pts) p2 (cadr pts)
                            i1 (at-edit:ents-inters en b1)
                            i2 (at-edit:ents-inters en b2))
                      (if (and i1 i2)
                          (progn
                            (setq ia (car i1) ib (car i2))
                            (if (> (distance p1 ia) (distance p1 ib))
                                (setq ib (car i1) ia (car i2)))
                            (entdel en)
                            (if (setq segs (at-edit:mk-line p1 ia layer))
                                (setq res (cons segs res)))
                            (if (setq segs (at-edit:mk-line ib p2 layer))
                                (setq res (cons segs res))))))))))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(defun at-edit:on-seg-p (p a b / d)
  "判断点是否在线段 a-b 上。"
  "T 或 nil"
  "(at-edit:on-seg-p '(5 0) '(0 0) '(10 0))"
  (setq d (+ (distance p a) (distance p b)))
  (if (equal d (distance a b) 0.01) t nil))

(defun at-edit:ai-chamfer-corner (l1 l2 d layer / p1 p2 p3 p4 ip a1 a2 t1 t2 res e)
  "倒尖角（简化）：两条线端点接近时，在角点两侧 d 处连线形成倒角。
   返回倒角线表。"
  "ename 列表或 nil"
  "(at-edit:ai-chamfer-corner (car (entsel)) (car (entsel)) 5 nil)"
  (setq p1 (at-edit:pts-of l1) p2 (at-edit:pts-of l2))
  (if (or (null p1) (null p2) (/= 2 (length p1)) (/= 2 (length p2))
          (null d) (<= d 0))
      (progn (princ "at-edit:ai-chamfer-corner: 参数无效") nil)
      (progn
        (setq ip (inters (car p1) (cadr p1) (car p2) (cadr p2) nil))
        (if (null ip)
            (progn (princ "at-edit:ai-chamfer-corner: 两线不相交") nil)
            (progn
              (setq a1 (if (< (distance (car p1) ip) (distance (cadr p1) ip))
                           (angle ip (car p1)) (angle ip (cadr p1)))
                    a2 (if (< (distance (car p2) ip) (distance (cadr p2) ip))
                           (angle ip (car p2)) (angle ip (cadr p2))))
              (setq t1 (polar ip a1 d) t2 (polar ip a2 d))
              (setq e (at-edit:mk-line t1 t2 layer))
              (if e (list e) nil))))))

(defun at-edit:ai-mline (pts width layer / res)
  "多线（MLINE 替代）：按点表生成两条平行线，返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-mline '((0 0) (100 0) (100 50)) 20 nil)"
  (at-edit:ai-width-line pts width layer))

;; ============ 交互命令与菜单 ============

(@:add-menus
 '(("编辑扩展"
    ("内偏矩形" "(at-edit:inset-rect)")
    ("双层矩形" "(at-edit:double-rect)")
    ("矩对角线" "(at-edit:rect-diagonals)")
    ("正三角形" "(at-edit:triangle)")
    ("星形" "(at-edit:star)")
    ("中心矩形" "(at-edit:centered-rect)")
    ("十字线" "(at-edit:cross)")
    ("两圆切线" "(at-edit:tangents)")
    ("同心圆" "(at-edit:concentric)")
    ("外接圆" "(at-edit:circumcircle)")
    ("两点画圆" "(at-edit:two-point-circle)")
    ("实心圆" "(at-edit:solid-circle)")
    ("顶点画圆" "(at-edit:vertex-circles)")
    ("圆转多边" "(at-edit:circle-to-polygon)")
    ("直线转圆" "(at-edit:line-to-circle)")
    ("矩形转圆" "(at-edit:rect-to-circle)")
    ("圆转弧" "(at-edit:circle-to-arc)")
    ("弧转圆" "(at-edit:arc-to-circle)")
    ("弧转扇环" "(at-edit:arc-to-sector)")
    ("PL反向" "(at-edit:pl-reverse)")
    ("PL转SPL" "(at-edit:pl-to-spline)")
    ("挤出顶点" "(at-edit:extrude-vertex)")
    ("直线变形" "(at-edit:distort-line)")
    ("中心线" "(at-edit:centerline)")
    ("中线" "(at-edit:midline)")
    ("双线等分" "(at-edit:doubleline-divide)")
    ("边界分格" "(at-edit:boundary-grid)")
    ("批量尖角" "(at-edit:sharp-corners)")
    ("倒尖角" "(at-edit:chamfer-corner)")
    ("双线修剪" "(at-edit:double-line-trim)")
    ("双框内剪" "(at-edit:frame-trim)")
    ("圆内清理" "(at-edit:circle-clean)")
    ("角度线" "(at-edit:angle-line)")
    ("弧切角线" "(at-edit:arc-corner)")
    ("宽度线" "(at-edit:width-line)")
    ("花样线" "(at-edit:pattern-line)")
    ("带圆线" "(at-edit:line-with-circles)")
    ("提示框" "(at-edit:callout)")
    ("描图" "(at-edit:trace-copy)")
    ("方向复制" "(at-edit:direction-copy)")
    ("角度复制" "(at-edit:angle-copy)")
    ("交点复制" "(at-edit:inter-copy)")
    ("对象捕捉" "(at-edit:osnap)")
    ("绘图角度" "(at-edit:draw-angle)")
    ("旋转视图" "(at-edit:view-twist)")
    ("查询起点" "(at-edit:start-point)")
    ("多线" "(at-edit:mline)"))))

(defun at-edit:ui-num (msg default / v)
  "读实数，默认值。"
  "实数"
  "(at-edit:ui-num \"距离\" 5.0)"
  (setq v (getreal (strcat "\n" msg " <" (rtos default 2 2) ">: ")))
  (if v v default))

(defun at-edit:inset-rect (/ e d)
  (setq e (car (entsel "\n选择矩形/图元: ")))
  (if e
      (progn (setq d (at-edit:ui-num "向内偏移" 5.0))
             (at-edit:ai-inset-rect e d nil)))
  (princ))

(defun at-edit:double-rect (/ p1 p2 g)
  (setq p1 (getpoint "\n第一角点: "))
  (setq p2 (getpoint p1 "\n对角点: "))
  (if (and p1 p2)
      (progn (setq g (at-edit:ui-num "间距" 5.0))
             (at-edit:ai-double-rect p1 p2 g nil)))
  (princ))

(defun at-edit:rect-diagonals (/ e)
  (if (setq e (car (entsel "\n选择矩形: ")))
      (at-edit:ai-rect-diagonals e nil))
  (princ))

(defun at-edit:triangle (/ p s)
  (setq p (getpoint "\n底边左端点: "))
  (if p
      (progn (setq s (at-edit:ui-num "边长" 50.0))
             (at-edit:ai-triangle p s nil)))
  (princ))

(defun at-edit:star (/ p r1 r2 n)
  (setq p (getpoint "\n星形中心: "))
  (if p
      (progn (setq r1 (at-edit:ui-num "外半径" 50.0)
                   r2 (at-edit:ui-num "内半径" 20.0)
                   n (getint "\n角数 <5>: "))
             (if (null n) (setq n 5))
             (at-edit:ai-star p r1 r2 n nil)))
  (princ))

(defun at-edit:centered-rect (/ p w h)
  (setq p (getpoint "\n矩形中心: "))
  (if p
      (progn (setq w (at-edit:ui-num "宽" 100.0)
                   h (at-edit:ui-num "高" 60.0))
             (at-edit:ai-centered-rect p w h nil)))
  (princ))

(defun at-edit:cross (/ p s a)
  (setq p (getpoint "\n中心点: "))
  (if p
      (progn (setq s (at-edit:ui-num "半长" 10.0)
                   a (at-edit:ui-num "角度" 0.0))
             (at-edit:ai-cross p s a nil)))
  (princ))

(defun at-edit:tangents (/ e1 e2 c1 c2)
  (setq e1 (car (entsel "\n第一个圆: "))
        e2 (car (entsel "\n第二个圆: ")))
  (setq c1 (at-edit:circle-of e1) c2 (at-edit:circle-of e2))
  (if (and c1 c2)
      (at-edit:tangent-lines (car c1) (cadr c1) (car c2) (cadr c2) nil))
  (princ))

(defun at-edit:concentric (/ p r1 r2 n)
  (setq p (getpoint "\n圆心: "))
  (if p
      (progn (setq r1 (at-edit:ui-num "内半径" 10.0)
                   r2 (at-edit:ui-num "外半径" 50.0)
                   n (getint "\n圆数 <5>: "))
             (if (null n) (setq n 5))
             (at-edit:ai-concentric p r1 r2 n nil)))
  (princ))

(defun at-edit:circumcircle (/ p1 p2 p3)
  (setq p1 (getpoint "\n点1: "))
  (setq p2 (getpoint "\n点2: "))
  (setq p3 (getpoint "\n点3: "))
  (if (and p1 p2 p3)
      (at-edit:ai-circumcircle p1 p2 p3 nil))
  (princ))

(defun at-edit:two-point-circle (/ p1 p2)
  (setq p1 (getpoint "\n直径点1: "))
  (setq p2 (getpoint p1 "\n直径点2: "))
  (if (and p1 p2)
      (at-edit:ai-two-point-circle p1 p2 nil))
  (princ))

(defun at-edit:solid-circle (/ p r)
  (setq p (getpoint "\n圆心: "))
  (if p
      (progn (setq r (at-edit:ui-num "半径" 10.0))
             (at-edit:ai-solid-circle p r nil)))
  (princ))

(defun at-edit:vertex-circles (/ e r)
  (if (setq e (car (entsel "\n选择多段线: ")))
      (progn (setq r (at-edit:ui-num "圆半径" 2.0))
             (at-edit:ai-vertex-circles e r nil)))
  (princ))

(defun at-edit:circle-to-polygon (/ e n)
  (if (setq e (car (entsel "\n选择圆: ")))
      (progn (setq n (getint "\n边数 <6>: "))
             (if (null n) (setq n 6))
             (at-edit:ai-circle-to-polygon e n nil)))
  (princ))

(defun at-edit:line-to-circle (/ e)
  (if (setq e (car (entsel "\n选择直线: ")))
      (at-edit:ai-line-to-circle e nil))
  (princ))

(defun at-edit:rect-to-circle (/ e)
  (if (setq e (car (entsel "\n选择矩形: ")))
      (at-edit:ai-rect-to-circle e nil))
  (princ))

(defun at-edit:circle-to-arc (/ e a1 a2)
  (if (setq e (car (entsel "\n选择圆: ")))
      (progn (setq a1 (at-edit:ui-num "起始角(弧度)" 0.0)
                   a2 (at-edit:ui-num "终止角(弧度)" pi))
             (at-edit:ai-circle-to-arc e a1 a2 nil)))
  (princ))

(defun at-edit:arc-to-circle (/ e)
  (if (setq e (car (entsel "\n选择圆弧: ")))
      (at-edit:ai-arc-to-circle e nil))
  (princ))

(defun at-edit:arc-to-sector (/ e w)
  (if (setq e (car (entsel "\n选择圆弧: ")))
      (progn (setq w (at-edit:ui-num "带宽" 5.0))
             (at-edit:ai-arc-to-sector e w nil)))
  (princ))

(defun at-edit:pl-reverse (/ e)
  (if (setq e (car (entsel "\n选择多段线: ")))
      (at-edit:ai-pl-reverse e))
  (princ))

(defun at-edit:pl-to-spline (/ e)
  (if (setq e (car (entsel "\n选择多段线(>=4点): ")))
      (at-edit:ai-pl-to-spline e nil))
  (princ))

(defun at-edit:extrude-vertex (/ e i d)
  (if (setq e (car (entsel "\n选择多段线: ")))
      (progn (setq i (getint "\n顶点号(0起): "))
             (setq d (at-edit:ui-num "外移距离" 10.0))
             (if i (at-edit:ai-extrude-vertex e i d nil))))
  (princ))

(defun at-edit:distort-line (/ e a)
  (if (setq e (car (entsel "\n选择直线: ")))
      (progn (setq a (at-edit:ui-num "中点偏移" 10.0))
             (at-edit:ai-distort-line e a)))
  (princ))

(defun at-edit:centerline (/ ss ext)
  (if (setq ss (ssget))
      (progn (setq ext (at-edit:ui-num "外伸" 2.0))
             (at-edit:ai-centerline (pickset:to-list ss) ext nil)))
  (princ))

(defun at-edit:midline (/ e1 e2)
  (setq e1 (car (entsel "\n第一条线: "))
        e2 (car (entsel "\n第二条线: ")))
  (if (and e1 e2) (at-edit:ai-midline e1 e2 nil))
  (princ))

(defun at-edit:doubleline-divide (/ e1 e2 n)
  (setq e1 (car (entsel "\n第一条线: "))
        e2 (car (entsel "\n第二条线: ")))
  (if (and e1 e2)
      (progn (setq n (getint "\n等分数 <4>: "))
             (if (null n) (setq n 4))
             (at-edit:ai-doubleline-divide e1 e2 n nil)))
  (princ))

(defun at-edit:boundary-grid (/ e s)
  (if (setq e (car (entsel "\n选择闭合边界: ")))
      (progn (setq s (at-edit:ui-num "网格间距" 50.0))
             (at-edit:ai-boundary-grid e s nil)))
  (princ))

(defun at-edit:sharp-corners (/ ss tol)
  (if (setq ss (ssget))
      (progn (setq tol (at-edit:ui-num "端点容差" 1.0))
             (at-edit:ai-sharp-corners (pickset:to-list ss) tol nil)))
  (princ))

(defun at-edit:chamfer-corner (/ e1 e2 d)
  (setq e1 (car (entsel "\n第一条线: "))
        e2 (car (entsel "\n第二条线: ")))
  (if (and e1 e2)
      (progn (setq d (at-edit:ui-num "倒角距离" 5.0))
             (at-edit:ai-chamfer-corner e1 e2 d nil)))
  (princ))

(defun at-edit:double-line-trim (/ e1 e2 ss)
  (setq e1 (car (entsel "\n边界线1: "))
        e2 (car (entsel "\n边界线2: ")))
  (if (and e1 e2 (setq ss (ssget)))
      (at-edit:ai-double-line-trim e1 e2 (pickset:to-list ss) nil))
  (princ))

(defun at-edit:frame-trim (/ inner ss)
  (setq inner (car (entsel "\n内框: ")))
  (if (and inner (setq ss (ssget)))
      (at-edit:ai-frame-trim (pickset:to-list ss) inner))
  (princ))

(defun at-edit:circle-clean (/ c ss)
  (setq c (car (entsel "\n选择圆: ")))
  (if (and c (setq ss (ssget)))
      (at-edit:ai-circle-clean c (pickset:to-list ss) 0 nil))
  (princ))

(defun at-edit:angle-line (/ p l a)
  (setq p (getpoint "\n起点: "))
  (if p
      (progn (setq l (at-edit:ui-num "长度" 100.0)
                   a (at-edit:ui-num "角度(弧度)" 0.0))
             (at-edit:ai-angle-line p l a nil)))
  (princ))

(defun at-edit:arc-corner (/ p1 p2 p3 r)
  (setq p1 (getpoint "\n点1: "))
  (setq p2 (getpoint "\n角点: "))
  (setq p3 (getpoint "\n点3: "))
  (if (and p1 p2 p3)
      (progn (setq r (at-edit:ui-num "圆弧半径" 10.0))
             (at-edit:ai-arc-corner p1 p2 p3 r nil)))
  (princ))

(defun at-edit:width-line (/ e w)
  (if (setq e (car (entsel "\n选择多段线/线: ")))
      (progn (setq w (at-edit:ui-num "宽度" 10.0))
             (at-edit:ai-width-line (at-edit:pts-of e) w nil)))
  (princ))

(defun at-edit:pattern-line (/ p1 p2 amp n)
  (setq p1 (getpoint "\n起点: "))
  (setq p2 (getpoint p1 "\n终点: "))
  (if (and p1 p2)
      (progn (setq amp (at-edit:ui-num "振幅" 10.0)
                   n (getint "\n波数 <3>: "))
             (if (null n) (setq n 3))
             (at-edit:ai-pattern-line p1 p2 amp n nil)))
  (princ))

(defun at-edit:line-with-circles (/ p1 p2 r s)
  (setq p1 (getpoint "\n起点: "))
  (setq p2 (getpoint p1 "\n终点: "))
  (if (and p1 p2)
      (progn (setq r (at-edit:ui-num "圆半径" 3.0)
                   s (at-edit:ui-num "间距" 20.0))
             (at-edit:ai-line-with-circles p1 p2 r s nil)))
  (princ))

(defun at-edit:callout (/ p w h s)
  (setq p (getpoint "\n引线起点: "))
  (if p
      (progn (setq w (at-edit:ui-num "框宽" 60.0)
                   h (at-edit:ui-num "框高" 20.0)
                   s (getstring t "\n文字: "))
             (at-edit:ai-callout p w h s nil)))
  (princ))

(defun at-edit:trace-copy (/ ss dx dy)
  (if (setq ss (ssget))
      (progn (setq dx (at-edit:ui-num "X 偏移" 10.0)
                   dy (at-edit:ui-num "Y 偏移" 0.0))
             (at-edit:ai-trace-copy (pickset:to-list ss) dx dy nil)))
  (princ))

(defun at-edit:direction-copy (/ e vx vy n)
  (if (setq e (car (entsel "\n选择对象: ")))
      (progn (setq vx (at-edit:ui-num "X 步距" 10.0)
                   vy (at-edit:ui-num "Y 步距" 0.0)
                   n (getint "\n份数 <5>: "))
             (if (null n) (setq n 5))
             (at-edit:ai-direction-copy e (list vx vy) n nil)))
  (princ))

(defun at-edit:angle-copy (/ e p a n)
  (if (setq e (car (entsel "\n选择对象: ")))
      (progn (setq p (getpoint "\n旋转基点: "))
             (if p
                 (progn (setq a (at-edit:ui-num "角度(弧度)" (/ pi 4.0))
                              n (getint "\n份数 <4>: "))
                        (if (null n) (setq n 4))
                        (at-edit:ai-angle-copy e p a n nil)))))
  (princ))

(defun at-edit:inter-copy (/ ss target)
  (if (setq ss (ssget '((0 . "LINE"))))
      (progn (setq target (car (entsel "\n要复制的对象: ")))
             (if target
                 (at-edit:ai-inter-copy (pickset:to-list ss) target nil nil))))
  (princ))

(defun at-edit:osnap (/ v)
  (setq v (getint "\nOSMODE 位码 <39>: "))
  (if (null v) (setq v 39))
  (at-edit:ai-osnap v)
  (princ))

(defun at-edit:draw-angle (/ a)
  (setq a (at-edit:ui-num "角度(弧度)" 0.0))
  (at-edit:ai-draw-angle a)
  (princ))

(defun at-edit:view-twist (/ a)
  (setq a (at-edit:ui-num "旋转角(弧度)" 0.0))
  (at-edit:ai-view-twist a)
  (princ))

(defun at-edit:start-point (/ e p)
  (if (setq e (car (entsel "\n选择曲线: ")))
      (progn (setq p (at-edit:ai-start-point e))
             (if p (princ (strcat "\n起点: " (rtos (car p) 2 3) ","
                                  (rtos (cadr p) 2 3))))))
  (princ))

(defun at-edit:mline (/ p1 p2 p3 w)
  (setq p1 (getpoint "\n起点: "))
  (setq p2 (getpoint p1 "\n下一点: "))
  (setq p3 (getpoint p2 "\n再下一点(回车结束): "))
  (if p1
      (progn (setq w (at-edit:ui-num "总宽" 20.0))
             (at-edit:ai-mline (vl-remove nil (list p1 p2 p3)) w nil)))
  (princ))

(princ)

;; ============ 双向偏移（补充） ============

(defun at-edit:ai-offset-both (curve dist layer / obj a b res e)
  "双向偏移：把曲线同时向两侧偏移 dist（VLA Offset，无交互）。
   curve: 曲线 ename；dist: 距离(>0)；layer: 新线图层（nil=原图层）。
   返回 (负侧表 正侧表) 合并的 ename 表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-offset-both (car (entsel)) 10 nil)"
  (if (or (null curve) (null dist) (not (numberp dist)) (<= dist 0))
      (progn (princ "at-edit:ai-offset-both: 参数无效") nil)
      (progn
        (setq obj (vlax-ename->vla-object curve)
              res nil)
        (foreach d (list (float dist) (- (float dist)))
          (setq a (vl-catch-all-apply 'vla-offset (list obj d)))
          (if (not (vl-catch-all-error-p a))
              (progn
                (setq b (vl-catch-all-apply 'vlax-safearray->list
                                            (list (vlax-variant-value a))))
                (if (not (vl-catch-all-error-p b))
                    (foreach e b
                      (if layer (vl-catch-all-apply 'vla-put-layer (list e layer)))
                      (setq res (cons (vlax-vla-object->ename e) res)))))))
        (if res (reverse res) nil))))

(@:add-menus
 '(("编辑扩展2"
    ("双向偏移" "(at-edit:offset-both)"))))

(defun at-edit:offset-both (/ e d)
  "双向偏移（交互）：选曲线，输入距离，两侧各偏移一条。"
  "nil"
  "(@edit:offset-both)"
  (if (setq e (car (entsel "\n选择曲线: ")))
      (progn
        (setq d (getdist "\n偏移距离 <10>: "))
        (at-edit:ai-offset-both e (if d d 10.0) nil)))
  (princ))

;; ============ 多段线圆角 / 面域 / 延伸到点 / 顶点复制（补充） ============

(defun at-edit:norm-ang (a)
  "角度归一到 (-pi, pi]。"
  "实数"
  "(at-edit:norm-ang 4.0)"
  (while (> a pi) (setq a (- a (* 2.0 pi))))
  (while (< a (- pi)) (setq a (+ a (* 2.0 pi))))
  a)

(defun at-edit:mk-pl-bulge (pts bidx b closed layer / dxf i)
  "按点表建 LWPOLYLINE，并给第 bidx 段设凸度 b。"
  "ename 或 nil"
  "(at-edit:mk-pl-bulge pts 0 0.414 nil nil)"
  (setq dxf (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
                  (cons 8 (if layer layer (getvar "clayer")))
                  '(100 . "AcDbPolyline")
                  (cons 90 (length pts))
                  (cons 70 (if closed 1 0)))
        i 0)
  (while (< i (length pts))
    (setq dxf (append dxf (list (list 10 (car (nth i pts))
                                       (cadr (nth i pts))))))
    (if (= i bidx) (setq dxf (append dxf (list (cons 42 b)))))
    (setq i (1+ i)))
  (entmakex dxf))

(defun at-edit:ai-fillet-pl (pl idx r layer / pts n prev cur nxt d1 d2 delta tt
                              p1 p2 b closed newpts i e)
  "多段线圆角：在内部顶点 idx 处按半径 r 生成圆弧过渡。
   pl: LWPOLYLINE；idx: 顶点序号(0 起，不能是端点)；r: 半径。
   重建为新多段线（保留图层，闭合标志保留，其他凸度丢失）。
   返回新多段线，失败返回 nil。"
  "ename 或 nil"
  "(at-edit:ai-fillet-pl (car (entsel)) 1 10.0 nil)"
  (setq pts (at-edit:pts-of pl))
  (setq n (if pts (length pts) 0))
  (if (or (null pts) (< n 3) (null idx) (<= idx 0) (>= idx (1- n))
          (null r) (<= r 0))
      (progn (princ "at-edit:ai-fillet-pl: 参数无效（idx 需为内部顶点）") nil)
      (progn
        (setq prev (nth (1- idx) pts)
              cur (nth idx pts)
              nxt (1+ idx))
        (setq nxt (nth nxt pts)
              d1 (angle cur prev)
              d2 (angle cur nxt)
              delta (at-edit:norm-ang (- d2 d1))
              tt (* r (at-edit:tan (/ (abs delta) 2.0))))
        (if (or (< (abs delta) 0.0001)
                (> tt (distance cur prev))
                (> tt (distance cur nxt)))
            (progn (princ "at-edit:ai-fillet-pl: 半径过大或三点共线") nil)
            (progn
              (setq p1 (polar cur d1 tt)
                    p2 (polar cur d2 tt)
                    b (* (if (> delta 0.0) -1.0 1.0)
                         (at-edit:tan (/ (abs delta) 4.0)))
                    closed (= 1 (logand 1 (cdr (assoc 70 (entget pl)))))
                    newpts nil
                    i 0)
              (while (< i idx)
                (setq newpts (append newpts (list (nth i pts))))
                (setq i (1+ i)))
              (setq newpts (append newpts (list p1 p2)))
              (setq i (1+ idx))
              (while (< i n)
                (setq newpts (append newpts (list (nth i pts))))
                (setq i (1+ i)))
              (setq e (at-edit:mk-pl-bulge newpts idx b closed layer))
              (if e
                  (progn (entdel pl) e)
                  nil))))))

(defun at-edit:ai-region (curves layer / ss before after res e)
  "面域：把闭合曲线转成面域（REGION）。返回新建面域表。"
  "ename 列表或 nil"
  "(at-edit:ai-region (pickset:to-list (ssget)) nil)"
  (setq ss (pickset:from-list (at-edit:pt-list curves)))
  (if (null ss)
      (progn (princ "at-edit:ai-region: 没有可转换的图元") nil)
      (progn
        (setq before (pickset:to-list (ssget "_X" '((0 . "REGION")))))
        (command "_.REGION" ss "")
        (setq after (pickset:to-list (ssget "_X" '((0 . "REGION")))))
        (setq res nil)
        (foreach e after
          (if (not (member e before))
              (progn
                (if layer (entity:putdxf e 8 layer))
                (setq res (cons e res)))))
        (if res (reverse res) nil))))

(defun at-edit:pt-list (ents / res e)
  "过滤出 ename 表。"
  "ename 列表"
  "(at-edit:pt-list (pickset:to-list (ssget)))"
  (setq res nil)
  (foreach e ents
    (if (eq 'ename (type e)) (setq res (cons e res))))
  (reverse res))

(defun at-edit:ai-extend-to (line pt / d p1 p2 ok)
  "延伸到点：把直线最近端点移到 pt，返回 ename。"
  "ename 或 nil"
  "(at-edit:ai-extend-to (car (entsel)) '(100 0 0))"
  (setq d (entget line))
  (if (or (null d) (/= "LINE" (cdr (assoc 0 d))) (null pt))
      (progn (princ "at-edit:ai-extend-to: 需要直线和点") nil)
      (progn
        (setq p1 (cdr (assoc 10 d)) p2 (cdr (assoc 11 d)))
        (if (<= (distance p1 pt) (distance p2 pt))
            (setq ok (entity:putdxf line 10 pt))
            (setq ok (entity:putdxf line 11 pt)))
        (if ok line nil))))

(defun at-edit:ai-copy-at-vertices (pl obj layer / pts res e i)
  "顶点复制：在多段线每个顶点处复制 obj（按顶点偏移）。返回复制表。"
  "ename 列表或 nil"
  "(at-edit:ai-copy-at-vertices (car (entsel)) (car (entsel)) nil)"
  (setq pts (at-edit:pts-of pl))
  (if (or (null pts) (null obj))
      (progn (princ "at-edit:ai-copy-at-vertices: 参数无效") nil)
      (progn
        (setq res nil i 0)
        (foreach p pts
          (setq e (at-edit:copy-ent obj (list (- (car p) (car (at-edit:ent-pt obj)))
                                              (- (cadr p) (cadr (at-edit:ent-pt obj)))
                                              0.0)
                                    layer))
          (if e (setq res (cons e res)))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(@:add-menus
 '(("编辑扩展3"
    ("多段线圆角" "(at-edit:fillet-pl)")
    ("面域" "(at-edit:region)")
    ("延伸到点" "(at-edit:extend-to)")
    ("顶点复制" "(at-edit:copy-at-vertices)"))))

(defun at-edit:fillet-pl (/ e i r)
  (if (setq e (car (entsel "\n多段线: ")))
      (progn
        (setq i (getint "\n顶点序号(0起，内部点): "))
        (setq r (getdist "\n圆角半径 <10>: "))
        (if (numberp i)
            (at-edit:ai-fillet-pl e i (if r r 10.0) nil))))
  (princ))

(defun at-edit:region (/ ss)
  (if (setq ss (ssget))
      (at-edit:ai-region (pickset:to-list ss) nil))
  (princ))

(defun at-edit:extend-to (/ e p)
  (setq e (car (entsel "\n选择直线: ")))
  (if e
      (progn (setq p (getpoint "\n延伸到的点: "))
             (if p (at-edit:ai-extend-to e p))))
  (princ))

(defun at-edit:copy-at-vertices (/ pl obj)
  (setq pl (car (entsel "\n多段线: ")))
  (if pl
      (progn (setq obj (car (entsel "\n要复制的对象: ")))
             (if obj (at-edit:ai-copy-at-vertices pl obj nil))))
  (princ))

;; ============ 圆角反向 / 多块旋转（补充） ============

(defun at-edit:unit-vec (a b)
  "a 到 b 的单位向量 (dx dy)。"
  "list"
  "(at-edit:unit-vec '(0 0) '(10 0))"
  (list (/ (- (car b) (car a)) (max 0.000001 (distance a b)))
        (/ (- (cadr b) (cadr a)) (max 0.000001 (distance a b)))))

(defun at-edit:ang-delta (a1 a2)
  "从 a1 到 a2 的逆时针角差 (0~2pi)。"
  "实数"
  "(at-edit:ang-delta 0.0 1.0)"
  (setq a2 (- a2 a1))
  (while (< a2 0.0) (setq a2 (+ a2 (* 2.0 pi))))
  a2)

(defun at-edit:ai-fillet-reverse (l1 l2 r layer / p1 p2 p3 p4 c a1 a2 half tt d
                                  ux uy ln b cen p q m1 m2 dlt am res)
  "圆角反向：在两线交点的外侧画过渡圆弧（与普通圆角相反）。
   返回圆弧表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-fillet-reverse (car (entsel)) (car (entsel)) 10 nil)"
  (setq p1 (at-edit:pts-of l1) p2 (at-edit:pts-of l2))
  (if (or (null p1) (null p2) (/= 2 (length p1)) (/= 2 (length p2))
          (null r) (<= r 0))
      (progn (princ "at-edit:ai-fillet-reverse: 需要两条线和半径") nil)
      (progn
        (setq c (inters (car p1) (cadr p1) (car p2) (cadr p2) nil))
        (if (null c)
            (progn (princ "at-edit:ai-fillet-reverse: 两线不相交") nil)
            (progn
              (setq p3 (if (> (distance (car p1) c) (distance (cadr p1) c))
                           (car p1) (cadr p1)))
              (setq p4 (if (> (distance (car p2) c) (distance (cadr p2) c))
                           (car p2) (cadr p2)))
              (setq a1 (angle c p3) a2 (angle c p4))
              (setq half (/ (abs (at-edit:norm-ang (- a2 a1))) 2.0))
              (if (< half 0.001)
                  (progn (princ "at-edit:ai-fillet-reverse: 两线接近共线") nil)
                  (progn
                    (setq tt (/ r (at-edit:tan half))
                          d (/ r (sin half)))
                    (setq ux (+ (cos a1) (cos a2))
                          uy (+ (sin a1) (sin a2))
                          ln (sqrt (+ (* ux ux) (* uy uy))))
                    (if (< ln 0.0001)
                        (progn (princ "at-edit:ai-fillet-reverse: 角度退化") nil)
                        (progn
                          (setq b (list (- (/ ux ln)) (- (/ uy ln)) 0.0)
                                cen (list (+ (car c) (* d (car b)))
                                          (+ (cadr c) (* d (cadr b))) 0.0)
                                p (polar c (+ a1 pi) tt)
                                q (polar c (+ a2 pi) tt)
                                m1 (angle cen p)
                                m2 (angle cen q))
                          ;; 取弧中点落在外角一侧的走向
                          (setq dlt (at-edit:ang-delta m1 m2)
                                am (polar cen (+ m1 (/ dlt 2.0)) r))
                          (if (< (+ (* (- (car am) (car cen)) (car b))
                                    (* (- (cadr am) (cadr cen)) (cadr b)))
                                 0.0)
                              (setq res (at-edit:mk-arc cen r m1 (+ m1 dlt) layer))
                              (setq res (at-edit:mk-arc
                                         cen r m2 (+ m2 (at-edit:ang-delta m2 m1)) layer)))
                          (if res (list res) nil))))))))))

(defun at-edit:ai-rotate-blocks (blks base ang / res e)
  "多块旋转：把一组块参照绕 base 旋转 ang（弧度）。返回修改表。"
  "ename 列表或 nil"
  "(at-edit:ai-rotate-blocks (ssget '((0 . \"INSERT\"))) '(0 0 0) 0.7854)"
  (if (or (null blks) (null base) (null ang) (not (numberp ang)))
      (progn (princ "at-edit:ai-rotate-blocks: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach e (pickset:to-list (if (eq 'pickset (type blks))
                                        blks
                                        (pickset:from-list blks)))
          (if (not (vl-catch-all-error-p
                    (vl-catch-all-apply 'vla-rotate
                                        (list (e2o e) (vlax-3d-point base) ang))))
              (setq res (cons e res))))
        (if res (reverse res) nil))))

;; ============ 批量补齐：弧分段/连线/打断/转换/复制（补充） ============

(defun at-edit:ai-arc-segments (arc n layer / d c r a1 a2 i pts res p1 p2)
  "弧分段线：把圆弧按 n 等分，用弦线段连接。返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-arc-segments (car (entsel)) 6 nil)"
  (setq d (entget arc))
  (if (or (null d) (/= "ARC" (cdr (assoc 0 d))) (null n) (< n 1))
      (progn (princ "at-edit:ai-arc-segments: 需要圆弧和段数") nil)
      (progn
        (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d))
              a1 (cdr (assoc 50 d)) a2 (cdr (assoc 51 d))
              i 0 res nil)
        (while (< i n)
          (setq p1 (polar c (+ a1 (* (- a2 a1) (/ (float i) n))) r)
                p2 (polar c (+ a1 (* (- a2 a1) (/ (float (1+ i)) n))) r))
          (setq res (cons (at-edit:mk-line p1 p2 layer) res))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(defun at-edit:ai-link-points (pts closed layer / res)
  "多点连线：按点表建多段线。返回多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-link-points (list '(0 0) '(10 0) '(10 10)) nil nil)"
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "at-edit:ai-link-points: 点不足") nil)
      (progn
        (setq res (at-edit:mk-pl pts closed layer))
        (if res (list res) nil))))

(defun at-edit:ai-break-along (line step gap layer / pts p1 p2 len dst res e)
  "沿线打断：把直线按 step 分段、每段之间留 gap 间隙。返回新线段表。"
  "ename 列表或 nil"
  "(at-edit:ai-break-along (car (entsel)) 100 10 nil)"
  (setq pts (at-edit:pts-of line))
  (if (or (null pts) (/= 2 (length pts)) (null step) (<= step 0))
      (progn (princ "at-edit:ai-break-along: 需要直线和间距") nil)
      (progn
        (setq p1 (car pts) p2 (cadr pts)
              len (distance p1 p2)
              dst 0.0 res nil)
        (while (< dst len)
          (setq e (at-edit:mk-line
                   (polar p1 (angle p1 p2) dst)
                   (polar p1 (angle p1 p2) (min len (+ dst step)))
                   (if layer layer (entity:getdxf line 8))))
          (if e (setq res (cons e res)))
          (setq dst (+ dst step (if (numberp gap) gap 0.0))))
        (if res
            (progn (entdel line) (reverse res))
            nil))))

(defun at-edit:ai-line-to-pl (line layer / pts res)
  "直线转PL：把直线转换成两点 LWPOLYLINE。返回新多段线。"
  "ename 或 nil"
  "(at-edit:ai-line-to-pl (car (entsel)) nil)"
  (setq pts (at-edit:pts-of line))
  (if (or (null pts) (/= 2 (length pts)))
      (progn (princ "at-edit:ai-line-to-pl: 需要直线") nil)
      (progn
        (setq res (at-edit:mk-pl pts nil
                                 (if layer layer (entity:getdxf line 8))))
        (if res (progn (entdel line) res) nil))))

(defun at-edit:ai-copy-by-block (refs template layer / res e p)
  "按块复制：把模板对象复制到每个块参照的插入点。返回复制表。"
  "ename 列表或 nil"
  "(at-edit:ai-copy-by-block (ssget '((0 . \"INSERT\"))) (car (entsel)) nil)"
  (if (or (null refs) (null template))
      (progn (princ "at-edit:ai-copy-by-block: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach e (pickset:to-list (if (eq 'pickset (type refs))
                                        refs
                                        (pickset:from-list refs)))
          (setq p (entity:getdxf e 10))
          (if p
              (setq res (cons (at-edit:copy-ent
                               template
                               (list (- (car p) (car (at-edit:ent-pt template)))
                                     (- (cadr p) (cadr (at-edit:ent-pt template)))
                                     0.0)
                               layer)
                              res))))
        (setq res (vl-remove nil res))
        (if res (reverse res) nil))))

(defun at-edit:ai-block-brush (src refs / lay col ang res e)
  "刷块：把源图元的图层/颜色/角度刷给块参照。返回修改表。"
  "ename 列表或 nil"
  "(at-edit:ai-block-brush (car (entsel)) (ssget '((0 . \"INSERT\"))))"
  (setq lay (entity:getdxf src 8)
        col (entity:getdxf src 62)
        ang (entity:getdxf src 50))
  (setq res nil)
  (foreach e (pickset:to-list (if (eq 'pickset (type refs))
                                  refs
                                  (pickset:from-list refs)))
    (if (not (vl-catch-all-error-p
              (vl-catch-all-apply
               'entity:putdxf
               (list e 8 lay))))
        (progn
          (if col (entity:putdxf e 62 col))
          (if ang (entity:putdxf e 50 ang))
          (setq res (cons e res)))))
  (if res (reverse res) nil))

(defun at-edit:ai-perp-bisector (p1 p2 len / mid ang)
  "中垂线：两点连线的垂直平分线（总长 len）。返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-perp-bisector '(0 0) '(10 0) 20)"
  (if (or (null p1) (null p2) (null len))
      (progn (princ "at-edit:ai-perp-bisector: 参数无效") nil)
      (progn
        (setq mid (at-edit:mid p1 p2)
              ang (+ (angle p1 p2) (/ pi 2.0)))
        (list (at-edit:mk-line (polar mid ang (/ len 2.0))
                               (polar mid (+ ang pi) (/ len 2.0)) nil)))))

(defun at-edit:ai-perp-from (line pt len / p1 p2 foot ang)
  "垂线：从某点到直线的垂线（长度 len，nil=到垂足）。返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-perp-from (car (entsel)) '(50 50) nil)"
  (setq p1 (at-edit:pts-of line))
  (if (or (null p1) (/= 2 (length p1)) (null pt))
      (progn (princ "at-edit:ai-perp-from: 参数无效") nil)
      (progn
        (setq foot (at-edit:foot p1 pt)
              ang (angle foot pt))
        (if (and (numberp len) (> len 0))
            (setq pt (polar foot ang len)))
        (list (at-edit:mk-line foot pt nil)))))

(defun at-edit:foot (seg p / a b dx dy tt)
  "点 p 到线段 a-b 的垂足。"
  "点表"
  "(at-edit:foot '((0 0) (10 0)) '(5 5))"
  (setq a (car seg) b (cadr seg)
        dx (- (car b) (car a)) dy (- (cadr b) (cadr a)))
  (if (and (= dx 0.0) (= dy 0.0))
      a
      (progn
        (setq tt (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy))
                    (+ (* dx dx) (* dy dy))))
        (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy)) 0.0))))

(defun at-edit:ai-square (pt side ang layer / p2 p3 p4 res)
  "正方形：pt 左下角，side 边长，ang 旋转角。返回闭合多段线表。"
  "ename 列表或 nil"
  "(at-edit:ai-square '(0 0) 100 0 nil)"
  (if (or (null pt) (null side) (<= side 0))
      (progn (princ "at-edit:ai-square: 参数无效") nil)
      (progn
        (setq ang (if (numberp ang) ang 0.0)
              p2 (polar pt ang side)
              p3 (polar p2 (+ ang (/ pi 2.0)) side)
              p4 (polar pt (+ ang (/ pi 2.0)) side))
        (setq res (at-edit:mk-pl (list pt p2 p3 p4) t layer))
        (if res (list res) nil))))

(defun at-edit:ai-semicircle (p1 p2 layer / c r ang)
  "半圆：以 p1-p2 为直径画半圆（ARC）。返回弧表。"
  "ename 列表或 nil"
  "(at-edit:ai-semicircle '(0 0) '(100 0) nil)"
  (if (or (null p1) (null p2) (equal p1 p2 0.000001))
      (progn (princ "at-edit:ai-semicircle: 参数无效") nil)
      (progn
        (setq c (at-edit:mid p1 p2)
              r (/ (distance p1 p2) 2.0)
              ang (angle p1 p2))
        (list (at-edit:mk-arc c r ang (+ ang pi) layer)))))

(defun at-edit:ai-short-line (pt len ang layer / res)
  "短线：从 pt 按角度 ang 画长度 len 的线。返回线表。"
  "ename 列表或 nil"
  "(at-edit:ai-short-line '(0 0) 20 0 nil)"
  (if (or (null pt) (null len))
      (progn (princ "at-edit:ai-short-line: 参数无效") nil)
      (progn
        (setq res (at-edit:mk-line pt (polar pt (if (numberp ang) ang 0.0) len) layer))
        (if res (list res) nil))))

(defun at-edit:ai-cut-distance (line dist / pts p1 p2 e)
  "定距截断：只保留直线从起点开始的 dist 长度。返回新线。"
  "ename 或 nil"
  "(at-edit:ai-cut-distance (car (entsel)) 100)"
  (setq pts (at-edit:pts-of line))
  (if (or (null pts) (/= 2 (length pts)) (null dist) (<= dist 0))
      (progn (princ "at-edit:ai-cut-distance: 参数无效") nil)
      (progn
        (setq p1 (car pts) p2 (cadr pts))
        (if (>= dist (distance p1 p2))
            (progn (princ "at-edit:ai-cut-distance: 距离超过线长") nil)
            (progn
              (setq e (at-edit:mk-line p1 (polar p1 (angle p1 p2) dist)
                                       (entity:getdxf line 8)))
              (if e (progn (entdel line) e) nil))))))

(defun at-edit:ai-set-diameter (circles diam / res e r)
  "改圆直径：把圆/弧的直径改成 diam。返回修改表。"
  "ename 列表或 nil"
  "(at-edit:ai-set-diameter (ssget '((0 . \"CIRCLE\"))) 100)"
  (if (or (null circles) (null diam) (<= diam 0))
      (progn (princ "at-edit:ai-set-diameter: 参数无效") nil)
      (progn
        (setq res nil r (/ diam 2.0))
        (foreach e (pickset:to-list (if (eq 'pickset (type circles))
                                        circles
                                        (pickset:from-list circles)))
          (if (member (entity:getdxf e 0) '("CIRCLE" "ARC"))
              (if (entity:putdxf e 40 r)
                  (setq res (cons e res)))))
        (if res (reverse res) nil))))

(defun at-edit:ai-object-convert (ents mode layer / res e pts i)
  "对象转换：LINE→PL（\"pl\"）或 PL→LINE（\"line\"，逐段拆线）。
   返回新图元表。"
  "ename 列表或 nil"
  "(at-edit:ai-object-convert (ssget) \"pl\" nil)"
  (setq mode (strcase (if (eq 'str (type mode)) mode "PL"))
        res nil)
  (foreach e (pickset:to-list (if (eq 'pickset (type ents))
                                  ents
                                  (pickset:from-list ents)))
    (setq pts (at-edit:pts-of e))
    (cond
      ((and (= mode "PL") pts (= 2 (length pts)))
       (setq res (cons (at-edit:mk-pl pts nil
                                      (if layer layer (entity:getdxf e 8))) res))
       (entdel e))
      ((and (= mode "LINE") pts (> (length pts) 2))
       (setq i 0)
       (while (< i (1- (length pts)))
         (setq res (cons (at-edit:mk-line (nth i pts) (nth (1+ i) pts)
                                          (if layer layer (entity:getdxf e 8)))
                         res))
         (setq i (1+ i)))
       (entdel e))))
  (setq res (vl-remove nil res))
  (if res (reverse res) nil))

;; ============ 快捷圆角 / 样条 / 前后置（补充） ============

(defun at-edit:ai-quick-fillet (l1 l2 r layer / p1 p2 c a1 a2 half tt d
                                ux uy ln b cen p q m1 m2 dlt am res)
  "快捷圆角：两条线夹角内侧画过渡圆弧（不修剪原线）。返回弧表。"
  "ename 列表或 nil"
  "(at-edit:ai-quick-fillet (car (entsel)) (car (entsel)) 10 nil)"
  (setq p1 (at-edit:pts-of l1) p2 (at-edit:pts-of l2))
  (if (or (null p1) (null p2) (/= 2 (length p1)) (/= 2 (length p2))
          (null r) (<= r 0))
      (progn (princ "at-edit:ai-quick-fillet: 参数无效") nil)
      (progn
        (setq c (inters (car p1) (cadr p1) (car p2) (cadr p2) nil))
        (if (null c)
            (progn (princ "at-edit:ai-quick-fillet: 两线不相交") nil)
            (progn
              (setq a1 (angle c (if (> (distance (car p1) c) (distance (cadr p1) c))
                                    (car p1) (cadr p1)))
                    a2 (angle c (if (> (distance (car p2) c) (distance (cadr p2) c))
                                    (car p2) (cadr p2)))
                    half (/ (abs (at-edit:norm-ang (- a2 a1))) 2.0))
              (if (< half 0.001)
                  (progn (princ "at-edit:ai-quick-fillet: 两线接近共线") nil)
                  (progn
                    (setq tt (/ r (at-edit:tan half))
                          d (/ r (sin half))
                          ux (+ (cos a1) (cos a2))
                          uy (+ (sin a1) (sin a2))
                          ln (sqrt (+ (* ux ux) (* uy uy))))
                    (if (< ln 0.0001)
                        nil
                        (progn
                          (setq b (list (/ ux ln) (/ uy ln) 0.0)
                                cen (list (+ (car c) (* d (car b)))
                                          (+ (cadr c) (* d (cadr b))) 0.0)
                                p (polar c a1 tt)
                                q (polar c a2 tt)
                                m1 (angle cen p)
                                m2 (angle cen q))
                          (setq dlt (at-edit:ang-delta m1 m2)
                                am (polar cen (+ m1 (/ dlt 2.0)) r))
                          (if (> (+ (* (- (car am) (car cen)) (car b))
                                    (* (- (cadr am) (cadr cen)) (cadr b)))
                                 0.0)
                              (setq res (at-edit:mk-arc cen r m1 (+ m1 dlt) layer))
                              (setq res (at-edit:mk-arc
                                         cen r m2 (+ m2 (at-edit:ang-delta m2 m1)) layer)))
                          (if res (list res) nil))))))))))

(defun at-edit:ai-spline (pts layer / dxf)
  "样条曲线：按点表生成拟合样条。返回 SPLINE ename。"
  "ename 或 nil"
  "(at-edit:ai-spline (list '(0 0) '(10 5) '(20 0) '(30 5)) nil)"
  (if (or (null pts) (< (length pts) 3))
      (progn (princ "at-edit:ai-spline: 至少 3 点") nil)
      (progn
        (setq dxf (append (list '(0 . "SPLINE") '(100 . "AcDbEntity")
                                (cons 8 (if layer layer (getvar "clayer")))
                                '(100 . "AcDbSpline")
                                '(210 0.0 0.0 1.0)
                                '(70 . 8) '(71 . 3)
                                (cons 74 (length pts)))
                          (mapcar '(lambda (p) (cons 11 (list (car p) (cadr p) 0.0))) pts)))
        (entmakex dxf))))

(defun at-edit:draworder-owner (ent / obj doc r)
  "内部：取图元所属容器对象（模型/图纸空间或块定义），失败 nil。"
  "VLA 对象或 nil"
  "(at-edit:draworder-owner (car (entsel)))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (or (null obj) (vl-catch-all-error-p obj))
      nil
      (progn
        (setq doc (vla-get-activedocument (vlax-get-acad-object)))
        (if (vlax-method-applicable-p obj 'ownerid32)
            (setq r (vl-catch-all-apply
                     'vla-objectidtoobject32 (list doc (vla-get-ownerid32 obj))))
            (setq r (vl-catch-all-apply
                     'vla-objectidtoobject (list doc (vla-get-ownerid obj)))))
        (if (or (null r) (vl-catch-all-error-p r)) nil r))))

(defun at-edit:draworder-table (owner / dict tab)
  "内部：取容器扩展字典里的 AcDbSortentsTable，不存在则创建；失败 nil。"
  "VLA 对象或 nil"
  "(at-edit:draworder-table (at-edit:draworder-owner (car (entsel))))"
  (setq dict (vl-catch-all-apply 'vla-getextensiondictionary (list owner)))
  (if (or (null dict) (vl-catch-all-error-p dict))
      nil
      (progn
        (setq tab (vl-catch-all-apply 'vla-item (list dict "ACAD_SORTENTS")))
        (if (or (null tab) (vl-catch-all-error-p tab))
            (setq tab (vl-catch-all-apply
                       'vla-addobject
                       (list dict "ACAD_SORTENTS" "AcDbSortentsTable"))))
        (if (or (null tab) (vl-catch-all-error-p tab)) nil tab))))

(defun at-edit:draworder-array (objs / arr)
  "内部：把 VLA 对象表打包成 ActiveX 对象数组变体。"
  "variant"
  "(at-edit:draworder-array (mapcar 'vlax-ename->vla-object (list (car (entsel)))))"
  (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objs)))))
  (vlax-safearray-fill arr objs)
  (vlax-make-variant arr))

(defun at-edit:draworder-label (ent / d typ h)
  "内部：参考图元显示名，如 LINE(28A)。"
  "字符串"
  "(at-edit:draworder-label (car (entsel)))"
  (setq d (entget ent)
        typ (if d (cdr (assoc 0 d)) nil)
        h (if d (cdr (assoc 5 d)) nil))
  (cond
    ((and typ h) (strcat typ "(" h ")"))
    (typ typ)
    (t "参考对象")))

(defun at-edit:ai-draworder (ents mode ref-ent / lst m objs owner owner2
                                                 tab var obj refobj ok n)
  "前后置：mode=\"front\" 置顶 / \"back\" 置底 /
   \"above\" 置于参考图元之上 / \"below\" 置于参考图元之下。
   above/below 需传 ref-ent 参考图元 ename，front/back 传 nil。
   使用 AcDbSortentsTable，不调用 DRAWORDER 命令（避免 ZWCAD 等待输入卡死）。
   AutoLISP 不支持省略形参，调用时三个参数都要给。返回处理数量，失败返回 nil。"
  "整数或 nil"
  "(at-edit:ai-draworder (ssget) \"front\" nil)
   (at-edit:ai-draworder (list a) \"above\" b)
   (at-edit:ai-draworder (list a) \"below\" b)"
  (setq m (cond ((null mode) "FRONT")
                ((stringp mode) (strcase mode))
                (t "")))
  (setq lst nil)
  (foreach e (at-edit:pt-list (if (eq 'pickset (type ents))
                                  (pickset:to-list ents)
                                  ents))
    (if (entget e) (setq lst (cons e lst))))
  (setq lst (reverse lst))
  (cond
    ((not (member m '("FRONT" "BACK" "ABOVE" "BELOW")))
     (princ "at-edit:ai-draworder: 模式无效（支持 front/back/above/below）")
     nil)
    ((null lst)
     (princ "at-edit:ai-draworder: 选区为空（没有图元）")
     nil)
    ((and (member m '("ABOVE" "BELOW"))
          (or (null ref-ent)
              (/= 'ename (type ref-ent))
              (null (entget ref-ent))))
     (princ "at-edit:ai-draworder: 参考图元无效")
     nil)
    (t
     (setq ok T)
     (if (member m '("ABOVE" "BELOW"))
         (progn
           (setq refobj (vl-catch-all-apply
                         'vlax-ename->vla-object (list ref-ent)))
           (if (or (null refobj) (vl-catch-all-error-p refobj))
               (setq ok nil)))
         (setq refobj nil))
     (foreach e lst
       (if (and ref-ent (equal e ref-ent)) (setq ok nil)))
     (if (null ok)
         (progn
           (princ "at-edit:ai-draworder: 参考图元无效或选区包含参考图元")
           nil)
         (progn
           (setq owner (at-edit:draworder-owner (car lst)))
           (setq objs (mapcar 'vlax-ename->vla-object lst))
           (if (null owner)
               (progn (princ "at-edit:ai-draworder: 无法获取图元所有者") nil)
               (progn
                 ;; 选中图元必须同属一个空间/块
                 (foreach e (cdr lst)
                   (setq owner2 (at-edit:draworder-owner e))
                   (if (or (null owner2)
                           (not (equal (vla-get-handle owner)
                                       (vla-get-handle owner2))))
                       (setq ok nil)))
                 (if (and (member m '("ABOVE" "BELOW")) ref-ent)
                     (progn
                       (setq owner2 (at-edit:draworder-owner ref-ent))
                       (if (or (null owner2)
                               (not (equal (vla-get-handle owner)
                                           (vla-get-handle owner2))))
                           (setq ok nil))))
                 (if (null ok)
                     (progn
                       (princ "at-edit:ai-draworder: 图元不在同一空间或块")
                       nil)
                     (progn
                       (setq tab (at-edit:draworder-table owner))
                       (if (null tab)
                           (progn
                             (princ "at-edit:ai-draworder: 无法获取排序表")
                             nil)
                           (progn
                             (setq var (at-edit:draworder-array objs)
                                   obj (if (member m '("ABOVE" "BELOW"))
                                           refobj nil)
                                   n (length objs))
                             (setq ok
                                   (cond
                                     ((= m "FRONT")
                                      (vl-catch-all-apply
                                       'vla-MoveToTop (list tab var)))
                                     ((= m "BACK")
                                      (vl-catch-all-apply
                                       'vla-MoveToBottom (list tab var)))
                                     ((= m "ABOVE")
                                      (vl-catch-all-apply
                                       'vla-MoveAbove (list tab var obj)))
                                     (t
                                      (vl-catch-all-apply
                                       'vla-MoveBelow (list tab var obj)))))
                             (if (vl-catch-all-error-p ok)
                                 (progn
                                   (princ "at-edit:ai-draworder: 设置绘图顺序失败")
                                   nil)
                                 (progn
                                   (cond
                                     ((= m "FRONT")
                                      (princ (strcat "\n已置顶（"
                                                     (itoa n) " 个图元）")))
                                     ((= m "BACK")
                                      (princ (strcat "\n已置底（"
                                                     (itoa n) " 个图元）")))
                                     ((= m "ABOVE")
                                      (princ
                                       (strcat "\n已置于对象 "
                                               (at-edit:draworder-label ref-ent)
                                               " 之上（" (itoa n) " 个图元）")))
                                     (t
                                      (princ
                                       (strcat "\n已置于对象 "
                                               (at-edit:draworder-label ref-ent)
                                               " 之下（" (itoa n) " 个图元）"))))
                                   n)))))))))))))


;; ============ 相同连线（对应顶点连线，补充） ============

(defun at-edit:ai-connect-same (e1 e2 layer / p1 p2 n i a b res ln)
  "相同连线：把两条折线按顶点一一连线（点数不同时取较小值）。
   返回连线表，失败 nil。"
  "ename 列表或 nil"
  "(at-edit:ai-connect-same (car (entsel)) (car (entsel)) nil)"
  (setq p1 (at-edit:pts-of e1) p2 (at-edit:pts-of e2))
  (if (or (null p1) (null p2) (< (length p1) 1) (< (length p2) 1))
      (progn (princ "at-edit:ai-connect-same: 需要两条折线") nil)
      (progn
        (setq n (min (length p1) (length p2))
              i 0
              res nil)
        (while (< i n)
          (setq a (nth i p1) b (nth i p2))
          (if (> (distance a b) 0.000001)
              (progn
                (setq ln (at-edit:mk-line a b layer))
                (if ln (setq res (cons ln res)))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(@:add-menus
 '(("编辑扩展5"
    ("相同连线" "(at-edit:connect-same)")
    ("前后置" "(at-edit:draworder)")
    ("沿曲线复制" "(at-edit:copy-along-curve)"))))

(defun at-edit:connect-same (/ e1 e2 r)
  (setq e1 (car (entsel "\n第一条折线: ")))
  (if e1
      (progn
        (setq e2 (car (entsel "\n第二条折线: ")))
        (if e2
            (progn
              (setq r (at-edit:ai-connect-same e1 e2 nil))
              (princ (strcat "\n已连接 " (itoa (if r (length r) 0)) " 条"))))))
  (princ))

(defun at-edit:draworder (/ ss kw ref r)
  "交互入口：图元前后置（置顶/置底/置于参考对象之上/之下）。
   执行后在命令行打印当前状态；失败返回 nil。"
  "整数或 nil"
  "(at-edit:draworder)"
  (setq ss (ssget))
  (if (null ss)
      (progn (princ "\nat-edit:draworder: 选区为空") nil)
      (progn
        (initget "Top Bottom Above Below")
        (setq kw (getkword
                  "\n方式 [置顶(T)/置底(B)/对象之上(A)/对象之下(L)] <置顶>: "))
        (if kw (setq kw (strcase kw)))
        (cond
          ((or (null kw) (= "TOP" kw))
           (setq r (at-edit:ai-draworder ss "front" nil)))
          ((= "BOTTOM" kw)
           (setq r (at-edit:ai-draworder ss "back" nil)))
          ((= "ABOVE" kw)
           (setq ref (car (entsel "\n选择参考对象（置于其之上）: ")))
           (setq r (at-edit:ai-draworder ss "above" ref)))
          (t
           (setq ref (car (entsel "\n选择参考对象（置于其之下）: ")))
           (setq r (at-edit:ai-draworder ss "below" ref))))
        r)))

(defun c:zcdo ()
  "命令入口：图元前后置。"
  (at-edit:draworder)
  (princ))

;; ============ 沿曲线等距复制（mini_CopyAlongCurve） ============

(defun at-edit:curve-ent-p (ent / d typ)
  "内部：按 DXF 类型判断图元是否为可测长曲线（不用 vlax-curve-isCurve）。"
  "T 或 nil"
  "(at-edit:curve-ent-p (car (entsel)))"
  (setq d (if (and ent (eq 'ename (type ent))) (entget ent) nil)
        typ (if d (cdr (assoc 0 d)) nil))
  (if (and typ
           (member typ '("LINE" "ARC" "CIRCLE" "ELLIPSE" "SPLINE"
                         "LWPOLYLINE" "POLYLINE" "HELIX")))
      T
      nil))

(defun at-edit:curve-len (obj / ep r)
  "内部：取 VLA 曲线总弧长，失败返回 nil。"
  "实数或 nil"
  "(at-edit:curve-len (vlax-ename->vla-object (car (entsel))))"
  (setq ep (vl-catch-all-apply 'vlax-curve-getEndParam (list obj)))
  (if (or (vl-catch-all-error-p ep) (null ep))
      nil
      (progn
        (setq r (vl-catch-all-apply 'vlax-curve-getDistAtParam (list obj ep)))
        (if (or (vl-catch-all-error-p r) (null r) (<= r 0.0))
            nil
            r))))

(defun at-edit:curve-pt (obj dist / p)
  "内部：取 VLA 曲线上弧长 dist 处的点，失败返回 nil。"
  "点表或 nil"
  "(at-edit:curve-pt (vlax-ename->vla-object (car (entsel))) 10.0)"
  (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist (list obj dist)))
  (if (or (vl-catch-all-error-p p) (null p)) nil p))

(defun at-edit:curve-tang (obj dist / par dv)
  "内部：取 VLA 曲线在弧长 dist 处的切线角（弧度），失败返回 nil。"
  "实数或 nil"
  "(at-edit:curve-tang (vlax-ename->vla-object (car (entsel))) 10.0)"
  (setq par (vl-catch-all-apply 'vlax-curve-getParamAtDist (list obj dist)))
  (if (or (vl-catch-all-error-p par) (null par))
      nil
      (progn
        (setq dv (vl-catch-all-apply 'vlax-curve-getFirstDeriv (list obj par)))
        (if (or (vl-catch-all-error-p dv) (null dv))
            nil
            (if (and (< (abs (car dv)) 1e-12) (< (abs (cadr dv)) 1e-12))
                nil
                (angle '(0.0 0.0 0.0)
                       (list (car dv) (cadr dv) 0.0)))))))

(defun at-edit:ent-dir (ent / d typ)
  "内部：取源图元自身方向角（直线取起终点方向，文字/块取 50 组码）。"
  "实数"
  "(at-edit:ent-dir (car (entsel)))"
  (setq d (entget ent)
        typ (if d (cdr (assoc 0 d)) nil))
  (cond
    ((null d) 0.0)
    ((= typ "LINE")
     (angle (cdr (assoc 10 d)) (cdr (assoc 11 d))))
    ((member typ '("INSERT" "TEXT" "MTEXT" "ATTDEF" "ATTRIB"))
     (if (assoc 50 d) (cdr (assoc 50 d)) 0.0))
    (t 0.0)))

(defun at-edit:ai-copy-along-curve (obj curve count spacing layer align
                                    / lst cobj clen base srcang pts dist i n
                                      d p vec tang new res e)
  "AI 入口：沿路径曲线按弧长等距复制源图元，返回新图元表，失败返回 nil。
obj: 源图元或图元表；curve: 路径曲线（LINE/ARC/CIRCLE/ELLIPSE/SPLINE/
LWPOLYLINE/POLYLINE/HELIX）；count: 副本份数，按整条路径等分放在
len/count .. len；spacing: 弧长间距，优先于 count，自路径起点每 spacing
复制一份；layer: 新图元图层（nil 保持源图层）；align: 非 nil 时按路径
切线方向旋转副本（以源图元自身方向为基准）。
示例: (at-edit:ai-copy-along-curve (car (entsel)) (car (entsel)) 5 nil nil T)"
  "ename 列表或 nil"
  "(at-edit:ai-copy-along-curve (car (entsel)) (car (entsel)) nil 100.0 nil T)"
  (setq lst (at-edit:norm-ents obj))
  (if (or (null lst)
          (null curve)
          (not (at-edit:curve-ent-p curve))
          (and (not (and (numberp spacing) (> spacing 0.0)))
               (not (and (numberp count) (>= count 1)))))
      (progn
        (princ "at-edit:ai-copy-along-curve: 需要源图元、曲线路径及 count/spacing")
        nil)
      (progn
        (setq cobj (vl-catch-all-apply 'vlax-ename->vla-object (list curve)))
        (if (vl-catch-all-error-p cobj) (setq cobj nil))
        (setq clen (if cobj (at-edit:curve-len cobj) nil))
        (if (or (null clen) (<= clen 0.0))
            (progn
              (princ "at-edit:ai-copy-along-curve: 曲线无有效长度")
              nil)
            (progn
              (setq base (at-edit:ent-pt (car lst))
                    srcang (at-edit:ent-dir (car lst))
                    pts nil)
              (if (and (numberp spacing) (> spacing 0.0))
                  (progn
                    (setq dist spacing)
                    (while (<= dist (+ clen 1e-9))
                      (setq pts (cons dist pts))
                      (setq dist (+ dist spacing))))
                  (progn
                    (setq n (fix count)
                          i 1)
                    (while (<= i n)
                      (setq pts (cons (* clen (/ (float i) (float n))) pts))
                      (setq i (1+ i)))))
              (setq pts (reverse pts))
              (if (null pts)
                  (progn
                    (princ "at-edit:ai-copy-along-curve: 间距大于曲线长度，未生成副本")
                    nil)
                  (progn
                    (command "_.UNDO" "Begin")
                    (setq res nil)
                    (foreach d pts
                      (setq p (at-edit:curve-pt cobj d))
                      (if p
                          (progn
                            (setq vec (list (- (car p) (car base))
                                            (- (cadr p) (cadr base))
                                            (- (if (caddr p) (caddr p) 0.0)
                                               (if (caddr base) (caddr base) 0.0)))
                                  new (at-edit:clone-ents lst))
                            (if new
                                (progn
                                  (at-edit:translate-ents new vec)
                                  (if layer
                                      (foreach e new
                                        (entity:putdxf e 8 layer)))
                                  (if align
                                      (progn
                                        (setq tang (at-edit:curve-tang cobj d))
                                        (if tang
                                            (foreach e new
                                              (vl-catch-all-apply
                                               'vla-rotate
                                               (list (vlax-ename->vla-object e)
                                                     (vlax-3d-point p)
                                                     (- tang srcang)))))))
                                  (setq res (append res new))))))
                    (command "_.UNDO" "End")
                    (if res
                        (progn
                          (princ (strcat "\n沿曲线复制完成，"
                                         (itoa (length res)) " 个新图元。"))
                          res)
                        (progn
                          (princ "at-edit:ai-copy-along-curve: 未生成副本")
                          nil))))))))))

(defun at-edit:copy-along-curve (/ src curve n d al)
  "交互入口：沿曲线等距复制（选对象 → 选路径曲线 → 间距或份数 → 切线对齐）。"
  "ename 列表或 nil"
  "(at-edit:copy-along-curve)"
  (if (and (setq src (ssget "_:L"))
           (setq curve (car (entsel "\n选择路径曲线: "))))
      (progn
        (setq d (getdist "\n复制间距 <回车按份数>: "))
        (if d
            (setq n nil)
            (progn
              (setq n (getint "\n复制份数 <5>: "))
              (if (null n) (setq n 5))))
        (setq al (getkword "\n副本按路径切线旋转? [是(Y)/否(N)] <N>: "))
        (at-edit:ai-copy-along-curve (pickset:to-list src) curve n d nil
                                     (equal "Y" al)))
      (princ "\n未选择源对象或路径曲线。"))
  (princ))

(defun c:copyalongcurve ()
  "命令入口：沿曲线等距复制。"
  (at-edit:copy-along-curve)
  (princ))

;; ============ 带宽度多段线变线框（mini_mpolyout） ============

(defun at-edit:po-near (p1 p2)
  "内部：二维点近似重合判断。"
  "T 或 nil"
  "(at-edit:po-near '(0 0) '(0.0 0.0))"
  (and p1 p2
       (< (at-edit:2d-dist (at-edit:2d p1) (at-edit:2d p2)) 1e-7)))

(defun at-edit:po-nthw (lst idx fallback)
  "内部：取宽度表第 idx 项，缺失或非数字返回 fallback。"
  "实数"
  "(at-edit:po-nthw '(1.0 2.0) 1 0.0)"
  (if (and lst (< idx (length lst)) (numberp (nth idx lst)))
      (float (nth idx lst))
      (if (numberp fallback) (float fallback) 0.0)))

(defun at-edit:po-seg-widths (data idx / w1s w2s gw fb w w1 w2)
  "内部：取多段线第 idx 段的 (首宽 尾宽)。"
  "二元实数表"
  "(at-edit:po-seg-widths (at-edit:pline-data (car (entsel))) 0)"
  (setq w1s (nth 2 data)
        w2s (nth 3 data)
        gw (nth 4 data)
        fb (if (numberp gw) (float gw) 0.0))
  (cond
    ((and w1s w2s)
     (setq w1 (at-edit:po-nthw w1s idx fb)
           w2 (at-edit:po-nthw w2s idx fb))
     (if (and (<= w1 1e-12) (> fb 0.0)) (setq w1 fb))
     (if (and (<= w2 1e-12) (> fb 0.0)) (setq w2 fb))
     (list w1 w2))
    (w1s
     (setq w (at-edit:po-nthw w1s idx fb))
     (if (and (<= w 1e-12) (> fb 0.0)) (setq w fb))
     (list w w))
    (t (list fb fb))))

(defun at-edit:po-ang-vec (ang)
  "内部：角度转二维单位向量。"
  "二维点"
  "(at-edit:po-ang-vec 0.0)"
  (list (cos ang) (sin ang)))

(defun at-edit:po-arc-params (p1 p2 b / o r a1 sweep sign)
  "内部：由两点+凸度求弧参数 (圆心 半径 起始角 有符号扫角 方向)。"
  "五元表"
  "(at-edit:po-arc-params '(0 0) '(10 0) 1.0)"
  (setq o (at-edit:2d (curve:bulge2o p1 p2 b))
        r (at-edit:2d-dist o p1)
        a1 (angle o p1))
  (if (> b 0.0)
      (setq sweep (at-edit:ang-diff a1 (angle o p2))
            sign 1.0)
      (setq sweep (- (at-edit:ang-diff (angle o p2) a1))
            sign -1.0))
  (list o r a1 sweep sign))

(defun at-edit:po-line-edge (p1 p2 w1 w2 side / d len u n S E)
  "内部：直线段在指定侧（side=1 左 / -1 右）的偏移边，返回边表或 nil。"
  "边表或 nil"
  "(at-edit:po-line-edge '(0 0) '(10 0) 4 4 1)"
  (setq d (at-edit:v2sub p2 p1)
        len (at-edit:v2len d))
  (if (<= len 1e-9)
      nil
      (progn
        (setq u (at-edit:v2scale d (/ 1.0 len))
              n (list (- (cadr u)) (car u))
              S (at-edit:v2add p1 (at-edit:v2scale n (* side 0.5 w1)))
              E (at-edit:v2add p2 (at-edit:v2scale n (* side 0.5 w2))))
        (list (list S E 0.0 u u)))))

(defun at-edit:po-arc-edges (p1 p2 b w1 w2 side
                             / ap o r a1 sweep sign roff ang1 ang2 S E
                               t1 t2 nseg i ok tt ang ww pp prev-p prev-t
                               res tang)
  "内部：弧段在指定侧的偏移边表（等宽保弧，变宽分段近似），失败 nil。"
  "边表或 nil"
  "(at-edit:po-arc-edges '(0 0) '(10 0) 1.0 2 2 1)"
  (setq ap (at-edit:po-arc-params p1 p2 b)
        o (nth 0 ap)
        r (nth 1 ap)
        a1 (nth 2 ap)
        sweep (nth 3 ap)
        sign (nth 4 ap))
  (if (< (abs (- w1 w2)) 1e-7)
      (progn
        (setq roff (- r (* side sign 0.5 w1)))
        (if (<= roff 1e-7)
            nil
            (progn
              (setq ang1 a1
                    ang2 (+ a1 sweep)
                    S (list (+ (car o) (* roff (cos ang1)))
                            (+ (cadr o) (* roff (sin ang1))))
                    E (list (+ (car o) (* roff (cos ang2)))
                            (+ (cadr o) (* roff (sin ang2))))
                    t1 (at-edit:po-ang-vec
                        (+ ang1 (* sign (/ pi 2.0))))
                    t2 (at-edit:po-ang-vec
                        (+ ang2 (* sign (/ pi 2.0)))))
              (list (list S E b t1 t2)))))
      (progn
        (setq nseg (fix (1+ (/ (abs sweep) (/ pi 12.0))))
              nseg (max 4 (min 64 nseg))
              i 0
              ok T
              res '()
              prev-p nil
              prev-t nil)
        (while (and ok (<= i nseg))
          (setq tt (/ (float i) (float nseg))
                ang (+ a1 (* sweep tt))
                ww (+ w1 (* (- w2 w1) tt))
                roff (- r (* side sign 0.5 ww)))
          (if (<= roff 1e-7)
              (setq ok nil)
              (progn
                (setq pp (list (+ (car o) (* roff (cos ang)))
                               (+ (cadr o) (* roff (sin ang))))
                      tang (at-edit:po-ang-vec
                            (+ ang (* sign (/ pi 2.0)))))
                (if prev-p
                    (if (> (at-edit:2d-dist prev-p pp) 1e-9)
                        (setq res (append res
                                      (list (list prev-p pp 0.0
                                                  prev-t tang))))))
                (setq prev-p pp
                      prev-t tang)))
          (setq i (1+ i)))
        (if ok res nil))))

(defun at-edit:po-join-edges (edges closed / n lim i j e1 e2 E1 S2 t1 t2 c
                                    tt ip B1 B2)
  "内部：对边链相邻直线段做斜接（交点）处理，返回处理后边表。"
  "边表"
  "(at-edit:po-join-edges nil nil)"
  (setq n (length edges)
        lim (if closed n (1- n))
        i 0)
  (while (and (> n 1) (< i lim))
    (setq j (if (= i (1- n)) 0 (1+ i))
          e1 (nth i edges)
          e2 (nth j edges)
          B1 (nth 2 e1)
          B2 (nth 2 e2))
    (if (and (zerop B1) (zerop B2))
        (progn
          (setq E1 (nth 1 e1)
                S2 (nth 0 e2)
                t1 (nth 4 e1)
                t2 (nth 3 e2))
          (if (not (at-edit:po-near E1 S2))
              (progn
                (setq c (at-edit:v2cross t1 t2))
                (if (> (abs c) 0.02)
                    (progn
                      (setq tt (/ (at-edit:v2cross
                                   (at-edit:v2sub S2 E1) t2) c)
                            ip (at-edit:v2add
                                E1 (at-edit:v2scale t1 tt)))
                      (if (and (>= tt -1000.0) (<= tt 1000.0))
                          (setq edges
                                (at-edit:set-nth
                                 edges i
                                 (list (nth 0 e1) ip B1
                                       (nth 3 e1) (nth 4 e1)))
                                edges
                                (at-edit:set-nth
                                 edges j
                                 (list ip (nth 1 e2) B2
                                       (nth 3 e2) (nth 4 e2)))))))))))
    (setq i (1+ i)))
  edges)

(defun at-edit:po-edges-segs (edges closed / segs prev-end first-start e)
  "内部：边表串成段表 (p1 p2 bulge)，必要时补连接段与闭合段。"
  "段表"
  "(at-edit:po-edges-segs nil nil)"
  (setq segs '()
        prev-end nil)
  (foreach e edges
    (if (and prev-end (not (at-edit:po-near prev-end (nth 0 e))))
        (setq segs (append segs
                      (list (list prev-end (nth 0 e) 0.0)))))
    (if (not (at-edit:po-near (nth 0 e) (nth 1 e)))
        (setq segs (append segs
                      (list (list (nth 0 e) (nth 1 e) (nth 2 e))))))
    (setq prev-end (nth 1 e)))
  (if (and closed (> (length edges) 0))
      (progn
        (setq first-start (nth 0 (car edges)))
        (if (and prev-end (not (at-edit:po-near prev-end first-start)))
            (setq segs (append segs
                          (list (list prev-end first-start 0.0)))))))
  segs)

(defun at-edit:po-segs-data (segs closed / pts bulges s)
  "内部：段表转多段线 (点表 凸度表)；closed 时去掉重复终点。"
  "(点表 凸度表) 或 nil"
  "(at-edit:po-segs-data nil nil)"
  (if (or (null segs) (< (length segs) 2))
      nil
      (progn
        (setq pts (list (car (car segs)))
              bulges '())
        (foreach s segs
          (setq pts (append pts (list (cadr s)))
                bulges (append bulges (list (caddr s)))))
        (if closed
            (if (at-edit:po-near (car pts) (car (reverse pts)))
                (setq pts (reverse (cdr (reverse pts))))
                (setq pts nil)))
        (if (and pts (>= (length pts) 2))
            (list pts bulges)
            nil))))

(defun at-edit:po-side-edges (data closed side / i n m p1 p2 b ww w1 w2
                                            elist e res ok)
  "内部：整条多段线在指定侧生成边表，失败返回 nil。"
  "边表或 nil"
  "(at-edit:po-side-edges nil nil 1)"
  (setq n (length (car data))
        m (if closed n (1- n))
        i 0
        res '()
        ok T)
  (while (and ok (< i m))
    (setq p1 (nth i (car data))
          p2 (if (< (1+ i) n) (nth (1+ i) (car data)) (car (car data)))
          b (if (and (cadr data) (numberp (nth i (cadr data))))
                (float (nth i (cadr data)))
                0.0)
          ww (at-edit:po-seg-widths data i)
          w1 (car ww)
          w2 (cadr ww))
    (if (zerop b)
        (setq elist (at-edit:po-line-edge p1 p2 w1 w2 side))
        (setq elist (at-edit:po-arc-edges p1 p2 b w1 w2 side)))
    (if (null elist)
        (setq ok nil)
        (foreach e elist
          (setq res (append res (list e)))))
    (setq i (1+ i)))
  (if ok res nil))

(defun at-edit:po-outline-loops (data closed
                                 / left right lsegs rsegs rrev outline
                                   lend rend lstart rstart res ldata rdata s)
  "内部：由多段线数据生成闭合轮廓 (点表 凸度表) 列表。"
  "(点表 凸度表) 列表或 nil"
  "(at-edit:po-outline-loops (at-edit:pline-data (car (entsel))) nil)"
  (setq left (at-edit:po-side-edges data closed 1.0)
        right (at-edit:po-side-edges data closed -1.0))
  (if (or (null left) (null right))
      nil
      (if closed
          (progn
            (setq left (at-edit:po-join-edges left T)
                  right (at-edit:po-join-edges right T)
                  lsegs (at-edit:po-edges-segs left T)
                  rsegs (at-edit:po-edges-segs right T)
                  ldata (at-edit:po-segs-data lsegs T)
                  rdata (at-edit:po-segs-data rsegs T)
                  res '())
            (if ldata (setq res (append res (list ldata))))
            (if rdata (setq res (append res (list rdata))))
            (if res res nil))
          (progn
            (setq left (at-edit:po-join-edges left nil)
                  right (at-edit:po-join-edges right nil)
                  lsegs (at-edit:po-edges-segs left nil)
                  rsegs (at-edit:po-edges-segs right nil))
            (if (or (null lsegs) (null rsegs)
                    (< (length lsegs) 1) (< (length rsegs) 1))
                nil
                (progn
                  (setq outline (append nil lsegs)
                        lend (cadr (car (reverse lsegs)))
                        rend (cadr (car (reverse rsegs)))
                        lstart (car (car lsegs))
                        rstart (car (car rsegs)))
                  (if (not (at-edit:po-near lend rend))
                      (setq outline (append outline
                                      (list (list lend rend 0.0)))))
                  (setq rrev (reverse rsegs))
                  (foreach s rrev
                    (setq outline (append outline
                                      (list (list (cadr s) (car s)
                                                  (- (caddr s)))))))
                  (if (not (at-edit:po-near rstart lstart))
                      (setq outline (append outline
                                      (list (list rstart lstart 0.0)))))
                  (setq ldata (at-edit:po-segs-data outline T))
                  (if ldata (list ldata) nil)))))))

(defun at-edit:ai-polyout (ents del layer
                           / lst res e ty data closed n i ww maxw
                             loops lp lyr col dxf z0 ne newe)
  "AI 入口：带宽度多段线变线框（mini_mpolyout）。
   把带全局宽度或逐段变宽的 LWPOLYLINE/POLYLINE 展开为闭合线框多段线：
   开放多段线生成 1 条闭合轮廓（两侧偏移+端头封口），闭合多段线生成内外
   2 条闭合环；直线段斜接、等宽弧段保留凸度、变宽弧段分段近似、变宽直线
   按线性宽度偏移。ents: 图元/选择集/列表；del: 非 nil 且非 0 时删除源
   多段线；layer: 新线框图层（nil 沿用源图层）。返回新线框图元名列表，
   失败返回 nil。无宽度的多段线会被跳过。示例:
   (at-edit:ai-polyout (car (entsel)) nil nil)"
  "ename 列表或 nil"
  "(at-edit:ai-polyout (ssget) T nil)"
  (setq lst (at-edit:norm-ents ents))
  (if (null lst)
      (progn
        (princ "\nat-edit:ai-polyout: 没有有效图元。")
        nil)
      (progn
        (setq res '())
        (foreach e lst
          (setq ty (at-edit:ent-type e))
          (if (member ty '("LWPOLYLINE" "POLYLINE"))
              (progn
                (setq data (at-edit:pline-data e))
                (if data
                    (progn
                      (setq n (length (car data))
                            closed (nth 5 data)
                            maxw 0.0
                            i 0)
                      (while (< i (if closed n (1- n)))
                        (setq ww (at-edit:po-seg-widths data i))
                        (if (> (car ww) maxw) (setq maxw (car ww)))
                        (if (> (cadr ww) maxw) (setq maxw (cadr ww)))
                        (setq i (1+ i)))
                      (if (or (< n 2) (<= maxw 1e-9))
                          (princ "\nat-edit:ai-polyout: 跳过无宽度或顶点不足的多段线。")
                          (progn
                            (setq loops (at-edit:po-outline-loops data closed))
                            (if (null loops)
                                (princ "\nat-edit:ai-polyout: 无法展开轮廓（弧半径小于半宽）。")
                                (progn
                                  (setq dxf (entget e)
                                        lyr (if layer layer (nth 6 data))
                                        col (nth 7 data)
                                        z0 (if (numberp (cdr (assoc 38 dxf)))
                                               (float (cdr (assoc 38 dxf)))
                                               0.0)
                                        newe '())
                                  (foreach lp loops
                                    (setq ne (at-edit:make-pl
                                              (car lp) (cadr lp)
                                              nil nil nil T lyr col z0))
                                    (if ne
                                        (setq newe (append newe (list ne)))))
                                  (if newe
                                      (progn
                                        (setq res (append res newe))
                                        (if (and del (not (equal del 0)))
                                            (vl-catch-all-apply
                                             'entdel (list e)))))))))))))
        (if res
            (progn
              (princ (strcat "\n带宽度多段线变线框完成，生成 "
                             (itoa (length res)) " 条线框。"))
              res)
            (progn
              (princ "\nat-edit:ai-polyout: 未生成线框。")
              nil))))))

(defun at-edit:polyout (/ sel ans dels res)
  "交互入口：带宽度多段线变线框（选多条带宽多段线 → 是否删除原件）。"
  "新线框图元列表或 nil"
  "(at-edit:polyout)"
  (at-edit:ensure-libs)
  (prompt "\n选择带宽度多段线: ")
  (setq sel (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
  (if (null sel)
      (progn (princ "\n未选择多段线。") nil)
      (progn
        (initget "Yes No")
        (setq ans (getkword "\n删除原多段线? [是(Y)/否(N)] <是>: ")
              dels (not (and ans (or (equal ans "No") (equal ans "N")))))
        (command "_.UNDO" "Begin")
        (setq res (at-edit:ai-polyout (pickset:to-list sel) dels nil))
        (command "_.UNDO" "End")
        res)))

(defun c:mpolyout ()
  "命令入口：带宽度多段线变线框。"
  nil
  "(c:mpolyout)"
  (at-edit:polyout)
  (princ))
