;;; 斜矩形 / 三点自由矩形
;;; 斜矩形：拾取矩形对角点 + 参考边线角度，直接生成与参考边对齐的矩形。
;;; 三点矩形：先定一边（两点），再拖出垂直宽度。
;;; 命令: C:XREC / C:RECC
(@:add-menu "迷你编辑" "斜矩形" "(at-edit:rect-angled)")
(@:add-menu "迷你编辑" "三点矩形" "(at-edit:rect-3pt)")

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

(princ)
