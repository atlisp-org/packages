;;; 斜矩形 / 三点自由矩形 / 全能矩形（三点、倒角、圆角）
;;; 斜矩形：拾取矩形对角点 + 参考边线角度，直接生成与参考边对齐的矩形。
;;; 三点矩形：先定一边（两点），再拖出垂直宽度。
;;; 全能矩形：三点确定矩形，可选倒角或圆角（mini_3p_rectang）。
;;; 命令: C:XREC / C:RECC / C:3PRECT
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(@:add-menu "迷你编辑" "斜矩形" "(at-edit:rect-angled)")
(@:add-menu "迷你编辑" "三点矩形" "(at-edit:rect-3pt)")
(@:add-menu "迷你编辑" "全能矩形" "(at-edit:rectang)")

(defun at-edit:unit (p1 p2 / d)
  "内部：两点单位向量（二维），重合时返回 nil。"
  "二维点或 nil"
  "(at-edit:unit '(0 0) '(3 4)) => (0.6 0.8)"
  (setq d (sqrt (+ (expt (- (car p2) (car p1)) 2)
                   (expt (- (cadr p2) (cadr p1)) 2))))
  (if (> d 1e-12)
      (list (/ (- (car p2) (car p1)) d)
            (/ (- (cadr p2) (cadr p1)) d))
      nil))

(defun at-edit:perp (v)
  "内部：二维向量逆时针旋转 90 度。"
  "二维点"
  "(at-edit:perp '(1 0)) => (0 1)"
  (list (- (cadr v)) (car v)))

(defun at-edit:dot (a b)
  "内部：二维向量点积。"
  "实数"
  "(at-edit:dot '(1 2) '(3 4)) => 11.0"
  (+ (* (car a) (car b)) (* (cadr a) (cadr b))))

(defun at-edit:rect-pts-put-layer (ent layer)
  "内部：把新生成矩形放到指定图层（layer 为空则不动）。"
  "图元名或 nil"
  "(at-edit:rect-pts-put-layer ent \"rectangle\")"
  (if (and ent (stringp layer) (/= layer ""))
      (progn
        (if (null (tblsearch "layer" layer))
            (layer:make layer 7 nil nil))
        (entity:putdxf ent 8 layer)))
  ent)

(defun at-edit:ai-rect-angled (p1 p2 ang layer / u v d a b c1 c2 c3 c4 ent)
  "AI 入口：按参考角度生成斜矩形，返回多段线图元，失败返回 nil。
   p1/p2: 矩形对角点（点表）。
   ang: 参考角度（弧度）。
   layer: 图层名，nil/空串使用当前图层。
   矩形以 p1 为角点，沿 ang 方向取投影长度、垂直方向取投影宽度。
   示例: (at-edit:ai-rect-angled '(0 0) '(10 5) (/ pi 6) \"rectangle\")"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:ai-rect-angled '(0 0) '(10 5) 0.5236)"
  (cond
    ((or (null p1) (null p2) (not (numberp ang)))
     (princ "at-edit: 斜矩形 - 缺少角点或参考角度")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (setq u (list (cos ang) (sin ang))
           v (at-edit:perp u)
           d (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1)))
           a (at-edit:dot d u)
           b (at-edit:dot d v))
     (if (or (< (abs a) 1e-9) (< (abs b) 1e-9))
         (progn
           (princ "at-edit: 斜矩形 - 对角点在该角度下投影为 0")
           nil)
         (progn
           (setq c1 p1
                 c2 (list (+ (car p1) (* a (car u)))
                          (+ (cadr p1) (* a (cadr u))))
                 c3 (list (+ (car c2) (* b (car v)))
                          (+ (cadr c2) (* b (cadr v))))
                 c4 (list (+ (car p1) (* b (car v)))
                          (+ (cadr p1) (* b (cadr v)))))
           (setq ent (entity:make-lwpolyline
                      (list c1 c2 c3 c4) nil 0 1 0))
           (at-edit:rect-pts-put-layer ent layer))))))

(defun at-edit:ai-rect-3pt (p1 p2 width layer / u n c3 c4 ent)
  "AI 入口：三点自由矩形（p1→p2 为一边，width 为垂直宽度），返回图元。
   width: 带符号的垂直宽度，正值在 p1→p2 的左侧，负值在右侧。
   layer: 图层名，nil/空串使用当前图层。
   示例: (at-edit:ai-rect-3pt '(0 0) '(10 0) 5 \"rectangle\")"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:ai-rect-3pt '(0 0) '(10 0) 5)"
  (cond
    ((or (null p1) (null p2) (not (numberp width)))
     (princ "at-edit: 三点矩形 - 缺少边线端点或宽度")
     nil)
    ((null (setq u (at-edit:unit p1 p2)))
     (princ "at-edit: 三点矩形 - 两点重合，无法确定方向")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (setq n (at-edit:perp u))
     (setq c3 (list (+ (car p2) (* width (car n)))
                    (+ (cadr p2) (* width (cadr n))))
           c4 (list (+ (car p1) (* width (car n)))
                    (+ (cadr p1) (* width (cadr n)))))
     (setq ent (entity:make-lwpolyline (list p1 p2 c3 c4) nil 0 1 0))
     (at-edit:rect-pts-put-layer ent layer))))

(defun at-edit:ref-line-angle (ent / typ p1 p2)
  "内部：取参考图元的角度（LINE 用端点，LWPOLYLINE 用前两个顶点）。"
  "弧度或 nil"
  "(at-edit:ref-line-angle (car (entsel)))"
  (if (eq (type ent) 'ename)
      (progn
        (setq typ (entity:getdxf ent 0))
        (cond
          ((= typ "LINE")
           (setq p1 (entity:getdxf ent 10)
                 p2 (entity:getdxf ent 11))
           (if (and p1 p2) (angle p1 p2) nil))
          ((= typ "LWPOLYLINE")
           (setq p1 (vl-remove-if-not '(lambda (x) (= 10 (car x)))
                                       (entget ent)))
           (if (>= (length p1) 2)
               (angle (cdr (car p1)) (cdr (cadr p1)))
               nil))
          (t nil)))
      nil))

(defun at-edit:rect-angled (/ p1 p2 sel ang deg)
  "交互入口：斜矩形。拾取两个对角点，再选择一条参考边线确定角度。"
  "图元名或 nil"
  "(at-edit:rect-angled)"
  (if (and (setq p1 (getpoint "\n矩形第一个角点: "))
           (setq p2 (getpoint p1 "\n对角点: ")))
      (progn
        (setq sel (entsel "\n选择参考边线确定角度 <直接输入角度>: "))
        (setq ang (if sel (at-edit:ref-line-angle (car sel)) nil))
        (if (null ang)
            (progn
              (setq deg (getreal "\n参考角度(度): "))
              (if deg (setq ang (* pi (/ deg 180.0)))))
            nil)
        (if (null ang)
            nil
            (at-edit:ai-rect-angled p1 p2 ang (getvar "CLAYER"))))))

(defun at-edit:rect-3pt (/ p1 p2 p3 u n w)
  "交互入口：三点矩形。先定一边两点，再拖出垂直宽度。"
  "图元名或 nil"
  "(at-edit:rect-3pt)"
  (if (and (setq p1 (getpoint "\n矩形第一点: "))
           (setq p2 (getpoint p1 "\n第二点(定一边): "))
           (setq p3 (getpoint p2 "\n拖出宽度: ")))
      (progn
        (setq u (at-edit:unit p1 p2))
        (if (null u)
            (progn (princ "\n两点重合，无法生成矩形。") nil)
            (progn
              (setq n (at-edit:perp u))
              (setq w (at-edit:dot (list (- (car p3) (car p2))
                                         (- (cadr p3) (cadr p2)))
                                   n))
              (at-edit:ai-rect-3pt p1 p2 w (getvar "CLAYER")))))))

(defun c:xrec ()
  "命令入口：斜矩形。"
  (at-edit:rect-angled)
  (princ))

(defun c:recc ()
  "命令入口：三点自由矩形。"
  (at-edit:rect-3pt)
  (princ))

;;; ---------- 全能矩形（mini_3p_rectang：三点 + 倒角/圆角） ----------

(defun at-edit:rectang-corners (p1 p2 width / u n c3 c4)
  "内部：由一边 p1→p2 和带符号垂直宽度生成四个角点（逆时针/顺时针）。"
  "(四角点表) 或 nil"
  "(at-edit:rectang-corners '(0 0) '(10 0) 5)"
  (if (null (setq u (at-edit:unit p1 p2)))
      nil
      (progn
        (setq n (at-edit:perp u))
        (setq c3 (list (+ (car p2) (* width (car n)))
                       (+ (cadr p2) (* width (cadr n))))
              c4 (list (+ (car p1) (* width (car n)))
                       (+ (cadr p1) (* width (cadr n)))))
        (list p1 p2 c3 c4))))

(defun at-edit:rectang-min-side (corners / i n a b m d)
  "内部：取矩形四边中的最短边长。"
  "实数"
  "(at-edit:rectang-min-side '((0 0) (10 0) (10 5) (0 5)))"
  (setq i 0
        n (length corners)
        m 1e30)
  (while (< i n)
    (setq a (nth i corners)
          b (nth (rem (1+ i) n) corners)
          d (distance a b))
    (if (< d m) (setq m d))
    (setq i (1+ i)))
  m)

(defun at-edit:rectang-fillet-data (corners rad
                                    / minside i n c prev nxt vin vout
                                      cr dt delta t b pin pout pts bulges)
  "内部：矩形四角按半径 rad 生成圆角多段线 (点表 凸度表)。
   rad 过大时自动收缩到最短边的一半以内。"
  "(点表 凸度表) 或 nil"
  "(at-edit:rectang-fillet-data '((0 0) (10 0) (10 5) (0 5)) 1.0)"
  (if (or (null corners) (< (length corners) 3)
          (not (numberp rad)) (<= rad 0.0))
      nil
      (progn
        (setq minside (at-edit:rectang-min-side corners)
              n (length corners))
        (if (or (null minside) (<= minside 1e-9))
            nil
            (progn
              (if (>= (* 2.0 rad) minside)
                  (setq rad (* 0.4995 minside)))
              (setq i 0
                    pts nil
                    bulges nil)
              (while (< i n)
                (setq c (nth i corners)
                      prev (nth (rem (+ i n -1) n) corners)
                      nxt (nth (rem (1+ i) n) corners)
                      vin (at-edit:unit prev c)
                      vout (at-edit:unit c nxt))
                (if (or (null vin) (null vout))
                    (setq i n
                          pts nil)
                    (progn
                      (setq cr (at-edit:v2cross vin vout)
                            dt (at-edit:v2dot vin vout)
                            delta (atan (abs cr) dt))
                      (if (or (<= delta 1e-9) (>= delta (- pi 1e-9)))
                          (setq i n
                                pts nil)
                          (progn
                            (setq t (* rad (at-edit:tan (/ delta 2.0)))
                                  b (* (at-edit:tan (/ delta 4.0))
                                       (if (< cr 0.0) -1.0 1.0))
                                  pin (at-edit:v2sub c (at-edit:v2scale vin t))
                                  pout (at-edit:v2add c (at-edit:v2scale vout t))
                                  pts (append pts (list pin pout))
                                  bulges (append bulges (list b 0.0))
                                  i (1+ i)))))))
              (if pts (list pts bulges) nil))))))

(defun at-edit:rectang-chamfer-data (corners ch
                                      / d1 d2 minside sc i n c prev nxt
                                        vin vout pin pout pts bulges)
  "内部：矩形四角按倒角距离 ch 生成倒角多段线 (点表 凸度表)。
   ch 可为单个数字（四角等距）或 (d1 d2) 两距离；过大时自动等比缩放。"
  "(点表 凸度表) 或 nil"
  "(at-edit:rectang-chamfer-data '((0 0) (10 0) (10 5) (0 5)) 1.0)"
  (cond
    ((null ch) nil)
    ((numberp ch) (setq d1 ch d2 ch))
    ((and (listp ch) (numberp (car ch)) (numberp (cadr ch)))
     (setq d1 (car ch) d2 (cadr ch)))
    (t (setq d1 nil d2 nil)))
  (if (or (null d1) (null d2) (<= d1 0.0) (<= d2 0.0)
          (null corners) (< (length corners) 3))
      nil
      (progn
        (setq minside (at-edit:rectang-min-side corners))
        (if (or (null minside) (<= minside 1e-9))
            nil
            (progn
              (if (>= (+ d1 d2) minside)
                  (setq sc (* 0.999 (/ minside (+ d1 d2)))
                        d1 (* d1 sc)
                        d2 (* d2 sc)))
              (setq i 0
                    n (length corners)
                    pts nil
                    bulges nil)
              (while (< i n)
                (setq c (nth i corners)
                      prev (nth (rem (+ i n -1) n) corners)
                      nxt (nth (rem (1+ i) n) corners)
                      vin (at-edit:unit prev c)
                      vout (at-edit:unit c nxt))
                (if (or (null vin) (null vout))
                    (setq i n
                          pts nil)
                    (progn
                      (setq pin (at-edit:v2sub c (at-edit:v2scale vin d1))
                            pout (at-edit:v2add c (at-edit:v2scale vout d2))
                            pts (append pts (list pin pout))
                            bulges (append bulges (list 0.0 0.0))
                            i (1+ i)))))
              (if pts (list pts bulges) nil))))))

(defun at-edit:ai-rectang (p1 p2 p3 chamfer fillet layer
                           / u n w corners data pts bulges lyr ent)
  "AI 入口：全能矩形（mini_3p_rectang），三点定矩形并可倒角或圆角。
   p1/p2: 矩形一边的两个端点；p3: 第三点（确定另一方向宽度，取到
   p1→p2 垂线的投影；也可直接给带符号的数字宽度，正值在 p1→p2 左侧）。
   chamfer: 倒角距离，nil/0 不倒角，数字为四角等距，也支持 (d1 d2)；
   fillet: 圆角半径，>0 时优先于倒角；layer: 图层名，nil 用当前图层。
   倒角/圆角尺寸超过最短边时自动收缩以避免退化。返回 LWPOLYLINE 图元，
   失败返回 nil。
   示例: (at-edit:ai-rectang '(0 0) '(10 0) '(10 5) nil 1.0 \"rectangle\")"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:ai-rectang '(0 0) '(10 0) '(10 5) 1.0 nil nil)"
  (if (or (null p1) (null p2) (null p3))
      (progn
        (princ "at-edit: 全能矩形 - 缺少点参数")
        nil)
      (if (null (setq u (at-edit:unit p1 p2)))
          (progn
            (princ "at-edit: 全能矩形 - 两点重合，无法确定方向")
            nil)
          (progn
            (setq n (at-edit:perp u))
            (cond
              ((numberp p3) (setq w p3))
              ((and (listp p3) (numberp (car p3)) (numberp (cadr p3)))
               (setq w (at-edit:v2dot
                        (at-edit:v2sub (at-edit:2d p3) (at-edit:2d p2)) n)))
              (t (setq w nil)))
            (if (or (null w) (< (abs w) 1e-9))
                (progn
                  (princ "at-edit: 全能矩形 - 第三点无效或宽度为 0")
                  nil)
                (progn
                  (setq corners (at-edit:rectang-corners
                                 (at-edit:2d p1) (at-edit:2d p2) w)
                        data (list corners '(0.0 0.0 0.0 0.0)))
                  (cond
                    ((and (numberp fillet) (> fillet 0.0))
                     (setq data (at-edit:rectang-fillet-data corners fillet)))
                    ((and chamfer
                          (not (and (numberp chamfer) (<= chamfer 0.0))))
                     (setq data (at-edit:rectang-chamfer-data corners chamfer))))
                  (if (null data)
                      (progn
                        (princ "at-edit: 全能矩形 - 倒角/圆角参数无效或边长不足")
                        nil)
                      (progn
                        (setq pts (car data)
                              bulges (cadr data)
                              lyr (getvar "CLAYER"))
                        (setq ent (at-edit:make-pl
                                   pts bulges nil nil nil T lyr nil 0.0))
                        (at-edit:rect-pts-put-layer ent layer)))))))))

(defun at-edit:rectang (/ p1 p2 p3 r ch ent)
  "交互入口：全能矩形。依次拾取一边两点和第三点确定宽度，
   再输入圆角半径或倒角距离（回车跳过）。"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:rectang)"
  (if (and (setq p1 (getpoint "\n矩形第一点: "))
           (setq p2 (getpoint p1 "\n第二点(定一边): "))
           (setq p3 (getpoint p2 "\n第三点(定宽度): ")))
      (progn
        (setq r (getdist p3 "\n圆角半径 <0>: "))
        (if (and (numberp r) (> r 0.0))
            nil
            (setq ch (getdist p2 "\n倒角距离 <0>: ")))
        (setq ent (at-edit:ai-rectang
                   p1 p2 p3
                   ch
                   (if (and (numberp r) (> r 0.0)) r nil)
                   (getvar "CLAYER")))
        ent)
      nil))

(defun c:3prect ()
  "命令入口：全能矩形（三点/倒角/圆角）。"
  nil
  "(c:3prect)"
  (at-edit:rectang)
  (princ))

(princ)
