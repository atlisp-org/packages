;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'at-3d:first 用于 应用包 at-3d 的 第一个配置项 first 
;; (@:define-config 'at-3d:first "我是配置项 at-3d:first 的值" "这个配置项的用途说明。")
;; (@:get-config 'at-3d:first) ;; 获取配置顶的值
;; (@:set-config 'at-3d:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单 
(@:add-menu "3D相关" "选点剖切" "(at-3d:slice-by-pts)")
(@:add-menu "3D相关" "路径剖切" "(at-3d:slice-by-route)")
(defpackage :at-3d
  (:use :cl)
  (:export :slice-by-pts
           :z-by-length
           :z-by-length-ui
           :slice-by-route) 
  )
;; ---- @lisp base 兼容层：老 base（无 perf/state）时安静降级 ----
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:state-save) '(SUBR USUBR)))
  (defun @:state-save (names) nil))
(if (not (member (type @:state-restore) '(SUBR USUBR)))
  (defun @:state-restore (saved) t))
(if (not (member (type @:view-save) '(SUBR USUBR)))
  (defun @:view-save () nil))
(if (not (member (type @:view-restore) '(SUBR USUBR)))
  (defun @:view-restore (saved) t))
;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------- 剖面填充 / 标注（F4/F5）

(@:define-config 'at-3d:hatch-pattern "ANSI31"
                 "剖切后剖面填充图案名（CAD 标准图案，如 ANSI31 / SOLID / ANSI37）。")
(@:define-config 'at-3d:hatch-scale 1.0 "剖面填充图案比例。")
(@:define-config 'at-3d:hatch-angle 0.0 "剖面填充图案旋转角度（度）。")
(@:define-config 'at-3d:section-half-size 100.0 "剖面填充/标注矩形半边长（图形单位）。")
(@:define-config 'at-3d:auto-hatch 1 "剖切后自动生成剖面填充：1 开 / 0 关。")
(@:define-config 'at-3d:auto-label 1 "剖切后自动标注剖面序号与位置：1 开 / 0 关。")
(@:define-config 'at-3d:label-height 2.5 "剖面标注文字高度。")
(@:define-config 'at-3d:label-prefix "剖面" "剖面标注序号前缀。")

(defun at-3d:cfg (sym default / v)
  "读取配置项，nil 或空字符串时回退默认值。"
  "配置值或默认值"
  "示例: (at-3d:cfg 'at-3d:hatch-pattern \"ANSI31\")"
  (setq v (@:get-config sym))
  (if (or (null v) (and (= 'STR (type v)) (= "" v))) default v))

(defun at-3d:cfg-on-p (sym default / v)
  "读取布尔配置，nil 时回退默认值。"
  "T 或 nil"
  "示例: (at-3d:cfg-on-p 'at-3d:auto-hatch 1)"
  (setq v (@:get-config sym))
  (cond
    ((null v) (if (and (numberp default) (/= 0 default)) t nil))
    ((numberp v) (/= 0 v))
    ((= 'STR (type v))
     (if (member (strcase v) '("1" "T" "TRUE" "Y" "YES" "是" "开")) t nil))
    (t (if v t nil))))

(defun at-3d:pt3 (pt / x y z)
  "把点补全为三维实数点；无效返回 nil。"
  "(x y z) 点或 nil"
  "示例: (at-3d:pt3 '(1 2)) => (1.0 2.0 0.0)"
  (if (and (listp pt) (numberp (car pt)) (numberp (cadr pt)))
      (progn
        (setq x (float (car pt))
              y (float (cadr pt))
              z (if (numberp (caddr pt)) (float (caddr pt)) 0.0))
        (list x y z))
      nil))

(defun at-3d:dot (a b)
  "三维向量点积。"
  "实数"
  "示例: (at-3d:dot '(1 0 0) '(0 1 0)) => 0.0"
  (+ (* (car a) (car b))
     (* (cadr a) (cadr b))
     (* (caddr a) (caddr b))))

(defun at-3d:cross (a b)
  "三维向量叉积。"
  "(x y z) 向量"
  "示例: (at-3d:cross '(1 0 0) '(0 1 0)) => (0.0 0.0 1.0)"
  (list (- (* (cadr a) (caddr b)) (* (caddr a) (cadr b)))
        (- (* (caddr a) (car b)) (* (car a) (caddr b)))
        (- (* (car a) (cadr b)) (* (cadr a) (car b)))))

(defun at-3d:vlen (v)
  "三维向量长度。"
  "实数"
  "示例: (at-3d:vlen '(3 4 0)) => 5.0"
  (sqrt (at-3d:dot v v)))

(defun at-3d:vunit (v / l)
  "三维向量单位化；零向量返回 nil。"
  "(x y z) 单位向量或 nil"
  "示例: (at-3d:vunit '(0 0 10)) => (0.0 0.0 1.0)"
  (setq l (at-3d:vlen v))
  (if (< l 1e-12)
      nil
      (list (/ (car v) l) (/ (cadr v) l) (/ (caddr v) l))))

(defun at-3d:vscale (v s)
  "三维向量数乘。"
  "(x y z) 向量"
  "示例: (at-3d:vscale '(1 2 3) 2.0) => (2.0 4.0 6.0)"
  (list (* (car v) s) (* (cadr v) s) (* (caddr v) s)))

(defun at-3d:vadd (a b)
  "三维向量相加。"
  "(x y z) 向量"
  "示例: (at-3d:vadd '(1 2 3) '(4 5 6)) => (5.0 7.0 9.0)"
  (mapcar '+ a b))

(defun at-3d:plane-normal (p1 p2 p3 / n)
  "由平面三点计算单位法向；共线或退化返回 nil。"
  "(x y z) 法向或 nil"
  "示例: (at-3d:plane-normal '(0 0 0) '(1 0 0) '(0 1 0)) => (0.0 0.0 1.0)"
  (setq n (at-3d:cross (mapcar '- p2 p1) (mapcar '- p3 p1)))
  (at-3d:vunit n))

(defun at-3d:plane-axes (n / ax ay)
  "按 AutoCAD 任意轴算法返回法向 n 对应的 OCS 平面基向量 (Ax Ay)。"
  "(Ax Ay) 向量表或 nil"
  "示例: (at-3d:plane-axes '(0 0 1))"
  (cond
    ((or (null n) (/= 3 (length n))) nil)
    (t
     (if (and (< (abs (car n)) 0.015625) (< (abs (cadr n)) 0.015625))
         (setq ax (at-3d:vunit (at-3d:cross '(0.0 1.0 0.0) n)))
         (setq ax (at-3d:vunit (at-3d:cross '(0.0 0.0 1.0) n))))
     (if ax (setq ay (at-3d:vunit (at-3d:cross n ax))))
     (if (and ax ay) (list ax ay) nil))))

(defun at-3d:section-frame (p1 n half / p axy ax ay h hx hy nhx nhy)
  "按切面法向和半边长生成矩形四角点（WCS，逆时针）。"
  "四点表或 nil"
  "示例: (at-3d:section-frame '(0 0 0) '(0 0 1) 10.0)"
  (setq p (at-3d:pt3 p1)
        axy (at-3d:plane-axes n))
  (if (and p axy (numberp half) (> half 0.0))
      (progn
        (setq ax (car axy)
              ay (cadr axy)
              h (float half)
              hx (at-3d:vscale ax h)
              hy (at-3d:vscale ay h)
              nhx (at-3d:vscale ax (- h))
              nhy (at-3d:vscale ay (- h)))
        (list (at-3d:vadd p (at-3d:vadd hx nhy))
              (at-3d:vadd p (at-3d:vadd hx hy))
              (at-3d:vadd p (at-3d:vadd nhx hy))
              (at-3d:vadd p (at-3d:vadd nhx nhy))))
      nil))

(defun at-3d:mode-plane (pt mode route / p firstdiv dist ang)
  "按切面方式 1..4 返回定义切面的三点（WCS）。
1 平行 XY / 2 平行 YZ / 3 平行 ZX / 4 垂直于导向线（需 route 曲线）。"
  "三点表或 nil"
  "示例: (at-3d:mode-plane '(0 0 0) 1 nil)"
  (setq p (at-3d:pt3 pt))
  (if (and p (numberp mode))
      (cond
        ((= mode 1)
         (list p
               (mapcar '+ p '(100.0 0.0 0.0))
               (mapcar '+ p '(0.0 100.0 0.0))))
        ((= mode 2)
         (list p
               (mapcar '+ p '(0.0 100.0 0.0))
               (mapcar '+ p '(0.0 0.0 100.0))))
        ((= mode 3)
         (list p
               (mapcar '+ p '(0.0 0.0 100.0))
               (mapcar '+ p '(100.0 0.0 0.0))))
        ((= mode 4)
         (if route
             (progn
               (setq dist (vl-catch-all-apply
                           'vlax-curve-getdistatpoint
                           (list (e2o route) p)))
               (if (vl-catch-all-error-p dist) (setq dist nil))
               (if dist
                   (setq firstdiv (vl-catch-all-apply
                                   'vlax-curve-getfirstderiv
                                   (list (e2o route) dist))))
               (if (vl-catch-all-error-p firstdiv) (setq firstdiv nil))
               (if firstdiv
                   (progn
                     (if (and (zerop (car firstdiv)) (zerop (cadr firstdiv)))
                         (setq ang 0.0)
                         (setq ang (+ (* 0.5 pi) (atan (cadr firstdiv) (car firstdiv)))))
                     (list p
                           (polar p ang 100.0)
                           (mapcar '+ p '(0.0 0.0 100.0))))
                   nil))
             nil))
        (t nil))
      nil))

(defun at-3d:std-patterns ()
  "返回 CAD 自带标准填充图案名表（无需 .pat 定义）。"
  "字符串表"
  "示例: (at-3d:std-patterns)"
  (list "SOLID" "ANSI31" "ANSI32" "ANSI33" "ANSI34" "ANSI35" "ANSI36"
        "ANSI37" "ANSI38" "ANSI39" "ANSI40" "ANSI50" "ANSI51" "ANSI52"
        "ANSI53" "ANSI54" "ANSI61" "ANSI62" "ANSI63" "BRICK" "CONCRETE"
        "GRID" "LINES" "DOTS" "GRASS" "CROSS" "DENSE" "DASHED"
        "STEEL" "INSUL" "SAND"))

(defun at-3d:to-ocs (pt ax ay)
  "把 WCS 点投影为填充 OCS 平面二维坐标。"
  "(x y) 二维点"
  "示例: (at-3d:to-ocs '(1 2 0) '(1 0 0) '(0 1 0)) => (1.0 2.0)"
  (list (at-3d:dot pt ax) (at-3d:dot pt ay)))

(defun at-3d:make-section-hatch (plane pattern scale ang half
                                 / p1 p2 p3 n axy ax ay corners ocs elev
                                   pat sc an h solid dxf r)
  "在由三点定义的切面上生成矩形剖面填充（entmake，不产生临时边界图元）。
pattern/scale/ang/half 为 nil 时取 at-3d 配置；图案非 CAD 标准名时回退 ANSI31。"
  "HATCH 图元名或 nil"
  "示例: (at-3d:make-section-hatch '((0 0 0) (100 0 0) (0 100 0)) \"ANSI31\" 1.0 0.0 100.0)"
  (if (or (null plane) (not (listp plane)) (< (length plane) 3))
      (progn (princ "\nat-3d: 切面定义无效。") nil)
      (progn
        (setq p1 (at-3d:pt3 (nth 0 plane))
              p2 (at-3d:pt3 (nth 1 plane))
              p3 (at-3d:pt3 (nth 2 plane)))
        (if (or (null p1) (null p2) (null p3))
            (progn (princ "\nat-3d: 切面点无效。") nil)
            (progn
              (setq n (at-3d:plane-normal p1 p2 p3))
              (if (null n)
                  (progn (princ "\nat-3d: 切面三点共线，无法生成填充。") nil)
                  (progn
                    (setq pat (if (and (= 'STR (type pattern)) (> (strlen pattern) 0))
                                  pattern
                                  (at-3d:cfg 'at-3d:hatch-pattern "ANSI31")))
                    (if (not (and (= 'STR (type pat)) (> (strlen pat) 0)))
                        (setq pat "ANSI31"))
                    (setq pat (strcase pat))
                    (if (not (member pat (at-3d:std-patterns)))
                        (progn
                          (princ (strcat "\nat-3d: 图案 " pat " 非 CAD 标准图案，已改用 ANSI31。"))
                          (setq pat "ANSI31")))
                    (setq sc (if (numberp scale)
                                 (float scale)
                                 (at-3d:cfg 'at-3d:hatch-scale 1.0))
                          an (if (numberp ang)
                                 (float ang)
                                 (at-3d:cfg 'at-3d:hatch-angle 0.0))
                          h (if (numberp half)
                                (float half)
                                (at-3d:cfg 'at-3d:section-half-size 100.0)))
                    (if (not (and (numberp sc) (> sc 0.0))) (setq sc 1.0))
                    (if (not (numberp an)) (setq an 0.0))
                    (if (not (and (numberp h) (> h 0.0))) (setq h 100.0))
                    (setq axy (at-3d:plane-axes n)
                          ax (car axy)
                          ay (cadr axy)
                          corners (at-3d:section-frame p1 n h)
                          elev (at-3d:dot p1 n))
                    (if (or (null corners) (null ax) (null ay))
                        (progn (princ "\nat-3d: 无法构建剖面矩形。") nil)
                        (progn
                          (setq ocs nil)
                          (foreach o corners
                            (setq ocs (append ocs (list (at-3d:to-ocs o ax ay)))))
                          (setq solid (= pat "SOLID"))
                          (setq dxf (list '(0 . "HATCH")
                                          '(100 . "AcDbEntity")
                                          (cons 8 (getvar "CLAYER"))
                                          '(100 . "AcDbHatch")
                                          (list 10 0.0 0.0 elev)
                                          (cons 210 n)
                                          (cons 2 pat)
                                          (cons 70 (if solid 1 0))
                                          '(71 . 0)
                                          '(91 . 1)
                                          '(92 . 3)
                                          '(72 . 1)
                                          '(73 . 1)
                                          '(93 . 4)))
                          (foreach o ocs
                            (setq dxf (append dxf
                                              (list (cons 10 o) (cons 42 0.0)))))
                          (setq dxf (append dxf (list '(97 . 0) '(75 . 0))))
                          (if solid
                              (setq dxf (append dxf (list '(76 . 1))))
                              (setq dxf (append dxf
                                                (list (cons 76 1)
                                                      (cons 52 (* pi (/ an 180.0)))
                                                      (cons 41 sc)
                                                      '(77 . 0)
                                                      '(78 . 0)))))
                          (setq dxf (append dxf
                                            (list '(98 . 1) (cons 10 (car ocs)))))
                          (setq r (entmakex (vl-remove nil dxf)))
                          (if (eq 'ename (type r)) r nil))))))))))

(defun at-3d:section-label-string (index pt / pfx p s)
  "生成剖面标注文字：前缀+序号+切点坐标。"
  "标注字符串"
  "示例: (at-3d:section-label-string 1 '(10 20 30))"
  (setq pfx (at-3d:cfg 'at-3d:label-prefix "剖面")
        p (at-3d:pt3 pt))
  (if (not (and (= 'STR (type pfx)) (> (strlen pfx) 0))) (setq pfx "剖面"))
  (if (null p) (setq p '(0.0 0.0 0.0)))
  (setq s (if (numberp index)
              (itoa (fix index))
              (if index (vl-princ-to-string index) "1")))
  (strcat pfx s
          " (" (rtos (car p) 2 2) ", "
          (rtos (cadr p) 2 2) ", "
          (rtos (caddr p) 2 2) ")"))

(defun at-3d:make-section-label (plane index text height
                                 / p1 p2 p3 n pt txt h half off label-pt
                                   res l tx)
  "为切面生成序号+位置标注（引线+文字）。已加载 at-dim 时复用其拉线标注。
text/height 为 nil 时自动生成文字/取配置。"
  "图元 ename 表或 nil"
  "示例: (at-3d:make-section-label '((0 0 0) (100 0 0) (0 100 0)) 1 nil nil)"
  (if (or (null plane) (not (listp plane)) (< (length plane) 3))
      (progn (princ "\nat-3d: 切面定义无效。") nil)
      (progn
        (setq p1 (at-3d:pt3 (nth 0 plane))
              p2 (at-3d:pt3 (nth 1 plane))
              p3 (at-3d:pt3 (nth 2 plane)))
        (if (or (null p1) (null p2) (null p3))
            (progn (princ "\nat-3d: 切面点无效。") nil)
            (progn
              (setq n (at-3d:plane-normal p1 p2 p3))
              (if (null n)
                  (progn (princ "\nat-3d: 切面三点共线，无法标注。") nil)
                  (progn
                    (setq pt p1
                          txt (if (and (= 'STR (type text)) (> (strlen text) 0))
                                  text
                                  (at-3d:section-label-string index pt))
                          h (if (and (numberp height) (> height 0.0))
                                (float height)
                                (at-3d:cfg 'at-3d:label-height 2.5))
                          half (at-3d:cfg 'at-3d:section-half-size 100.0))
                    (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))
                    (if (not (and (numberp half) (> half 0.0))) (setq half 100.0))
                    (setq off (max (* h 2.0) (* half 0.1))
                          label-pt (mapcar '+ pt (at-3d:vscale n off)))
                    (cond
                      ((member (type at-dim:ai-leader-note) '(SUBR USUBR EXRXSUBR))
                       (setq res (at-dim:ai-leader-note pt label-pt txt h nil))
                       res)
                      (t
                       (progn
                          (setq l (entmakex
                                   (vl-remove nil
                                              (list '(0 . "LINE")
                                                    '(100 . "AcDbEntity")
                                                    (cons 8 (getvar "CLAYER"))
                                                    '(100 . "AcDbLine")
                                                    (cons 10 pt)
                                                    (cons 11 label-pt)))))
                          (setq tx (entmakex
                                    (vl-remove nil
                                               (list '(0 . "TEXT")
                                                     '(100 . "AcDbEntity")
                                                     (cons 8 (getvar "CLAYER"))
                                                     '(100 . "AcDbText")
                                                     (cons 10 label-pt)
                                                     (cons 40 h)
                                                     (cons 1 txt)
                                                     (cons 7 (getvar "TEXTSTYLE"))
                                                     '(50 . 0.0)))))
                          (setq res nil)
                          (if (eq 'ename (type l)) (setq res (append res (list l))))
                          (if (eq 'ename (type tx)) (setq res (append res (list tx))))
                          res))))))))))

(defun at-3d:annotate-planes (planes / i nh nl res p1 p2 p3 n)
  "按配置为切面表列表批量生成剖面填充与序号/位置标注。
planes 元素为三点切面表；返回 T 表示至少生成一个图元。"
  "T 或 nil"
  "示例: (at-3d:annotate-planes (list (at-3d:mode-plane '(0 0 0) 1 nil)))"
  (setq i 0 nh 0 nl 0 res nil)
  (foreach pl planes
    (if (and pl (listp pl) (>= (length pl) 3)
             (setq p1 (at-3d:pt3 (nth 0 pl))
                   p2 (at-3d:pt3 (nth 1 pl))
                   p3 (at-3d:pt3 (nth 2 pl)))
             (setq n (at-3d:plane-normal p1 p2 p3)))
        (progn
          (setq i (1+ i))
          (if (at-3d:cfg-on-p 'at-3d:auto-hatch 1)
              (if (at-3d:make-section-hatch pl nil nil nil nil)
                  (setq nh (1+ nh))))
          (if (at-3d:cfg-on-p 'at-3d:auto-label 1)
              (if (at-3d:make-section-label pl i nil nil)
                  (setq nl (1+ nl)))))))
  (if (> i 0)
      (princ (strcat "\nat-3d: 剖面 " (itoa i) " 个（填充 "
                     (itoa nh) "，标注 " (itoa nl) "）。")))
  (if (> (+ nh nl) 0) t nil))

(defun at-3d:ai-hatch-section (pt mode route pattern scale ang half / plane)
  "AI 调用入口：在指定切面生成矩形剖面填充，返回 HATCH 图元名，失败 nil。
pt: 切点；mode: 1 平行XY / 2 平行YZ / 3 平行ZX / 4 垂直导向线；
route: mode=4 时的导向曲线 ename；pattern/scale/ang/half 为 nil 时取配置。
示例: (at-3d:ai-hatch-section '(0 0 0) 1 nil \"ANSI31\" 1.0 0.0 100.0)"
  "HATCH ename 或 nil"
  "示例: (at-3d:ai-hatch-section '(0 0 0) 1 nil \"ANSI31\" 1.0 0.0 100.0)"
  (setq plane (at-3d:mode-plane pt mode route))
  (if (null plane)
      (progn (princ "\nat-3d:ai-hatch-section: 无法确定切面（检查点或 mode=4 的路径）。") nil)
      (at-3d:make-section-hatch plane pattern scale ang half)))

(defun at-3d:ai-label-section (pt mode route index text height / plane)
  "AI 调用入口：为指定切面生成序号+位置标注，返回图元表，失败 nil。
pt: 切点；mode: 切面方式 1..4；route: mode=4 的导向曲线；
index: 序号（nil 当 1）；text: 自定义文字（nil 自动生成）；height: 字高（nil 取配置）。
示例: (at-3d:ai-label-section '(0 0 0) 1 nil 1 nil nil)"
  "图元 ename 表或 nil"
  "示例: (at-3d:ai-label-section '(0 0 0) 1 nil 1 nil nil)"
  (setq plane (at-3d:mode-plane pt mode route))
  (if (null plane)
      (progn (princ "\nat-3d:ai-label-section: 无法确定切面（检查点或 mode=4 的路径）。") nil)
      (at-3d:make-section-label plane index text height)))

(defun at-3d:slice-by-pts (/ sec-planes)
  (@:help '("将一个曲面用过多个点的平面剖切"))
  (@:prompt "请选择需要剖切的曲面:")
  (setq surfaces (ssget '((0 . "surface"))))
  
  (@:prompt "请选择用于剖切的控制的点:")
  (setq pts (pickset:to-list(ssget '((0 . "point")))))
  (setq slicesurfaces (mapcar 'read (ui:select-multi "请选择切面方式"
				      '("1 平行于xy面 " "2 平行于yz面" "3 平行于zx面" "4 垂直于导向线"))))
  ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
  ;; (if (and (setq route (ssget pt1))
  ;; 	   (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
  ;;     (setq surface-vr (list pt1

  ;; 			     ))
  ;;   (setq surface-vr nil)
  ;;   )
  (push-var nil)
  (setq sec-planes nil)
  (setq at-3d:*saved-view* (@:view-save))
  (foreach
   pt% pts
   (setq pt1 (entity:getdxf pt% 10))
   (setq surface-xy (list pt1
			  (mapcar '+ pt1 '(100 0 0))
			  (mapcar '+ pt1 '(0 100 0))))
   (setq surface-yz (list pt1
			  (mapcar '+ pt1 '(0 100 0 ))
			  (mapcar '+ pt1 '(0 0 100 ))))
   (setq surface-zx (list pt1
			  (mapcar '+ pt1 '(0 0 100))
			  (mapcar '+ pt1 '(100 0 0))))
   ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
   (if (and (setq route (car (pickset:to-list (ssget "c"(polar pt1 0 10) (polar pt1 pi 10) '((0 . "*line"))))))
    	    (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
       (setq surface-vr (list pt1
			      (polar pt1 (+ (* 0.5 pi)(atan (cadr firstdiv)(car firstdiv)))  100)
			      (mapcar '+ pt1 '(0 0 100 ))
    			     ))
      (setq surface-vr nil)
      )
   (setq ent-last (entity:make-point '(0 0 0)))
   (setvar "osmode" 0)
   (if (member 1 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-xy)
		  (cadr surface-xy)
		  (caddr surface-xy)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-xy)))))
   (if (member 2 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-yz)
		  (cadr surface-yz)
		  (caddr surface-yz)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-yz)))))
   
   (if (member 3 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-zx)
		  (cadr surface-zx)
		  (caddr surface-zx)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-zx)))))
   (if (member 4 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-vr)
		  (cadr surface-vr)
		  (caddr surface-vr)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (if surface-vr
	     (setq sec-planes (append sec-planes (list surface-vr))))))
   
   )
  (if sec-planes (at-3d:annotate-planes sec-planes))
  (entdel ent-last)
  (@:view-restore at-3d:*saved-view*)
  (pop-var)
  (princ)
  )

(defun at-3d:slice-by-route (/ sec-planes)
  (@:help '("将一个曲面用曲线路径剖切"))
  (@:prompt "请选择需要剖切的曲面:")
  (setq surfaces (ssget '((0 . "surface"))))
  
  (@:prompt "请选择用于剖切的路径曲线:")
  (setq route  (car (pickset:to-list (ssget ":S" '((0 . "*line"))))))
  (setq n (getint (@:prompt "请输入分段数:")))
  (setq len-pre (/ (curve:length route) n))
  (setq slicesurfaces (mapcar 'read (ui:select-multi "请选择切面方式"
   				      '("1 平行于xy面 " "2 平行于yz面" "3 平行于zx面" "4 垂直于导向线"))))
  (push-var nil)
  (setq sec-planes nil)
  (setq at-3d:*saved-view* (@:view-save))
  (setq i 0)
  (repeat
   (1- n)
   (setq pt1 (vlax-curve-getpointatdist (e2o route) (* (setq i (1+ i)) len-pre)))
   (setq surface-xy (list pt1
			  (mapcar '+ pt1 '(100 0 0))
			  (mapcar '+ pt1 '(0 100 0))))
   (setq surface-yz (list pt1
			  (mapcar '+ pt1 '(0 100 0 ))
			  (mapcar '+ pt1 '(0 0 100 ))))
   (setq surface-zx (list pt1
			  (mapcar '+ pt1 '(0 0 100))
			  (mapcar '+ pt1 '(100 0 0))))
   ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
   (if (and (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
       (setq surface-vr (list pt1
			      (polar pt1 (+ (* 0.5 pi)(atan (cadr firstdiv)(car firstdiv)))  100)
			      (mapcar '+ pt1 '(0 0 100 ))
    			      ))
      (setq surface-vr nil)
      )
   (setq ent-last (entity:make-point '(0 0 0)))
   (setvar "osmode" 0)
   (if (member 1 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-xy)
		  (cadr surface-xy)
		  (caddr surface-xy)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-xy)))))
   (if (member 2 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-yz)
		  (cadr surface-yz)
		  (caddr surface-yz)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-yz)))))
   
   (if (member 3 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-zx)
		  (cadr surface-zx)
		  (caddr surface-zx)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (setq sec-planes (append sec-planes (list surface-zx)))))
   (if (member 4 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-vr)
		  (cadr surface-vr)
		  (caddr surface-vr)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))
	 (if surface-vr
	     (setq sec-planes (append sec-planes (list surface-vr))))))
   
   )
  (if sec-planes (at-3d:annotate-planes sec-planes))
  (entdel ent-last)
  (@:view-restore at-3d:*saved-view*)
  (pop-var)
  (princ)
  )


;;; ---------------------------------------------------------------- 按水平长度分配高差

(@:add-menu "3D相关" "按长度分配高差" "(at-3d:z-by-length-ui)")

(defun at-3d:z-values (cum total z0 z1 / zs c)
  "按累计水平长度比例把 z0..z1 分配到各顶点。"
  "实数列表"
  "示例: (at-3d:z-values '(0.0 30.0 100.0) 100.0 10.0 20.0) => (10.0 13.0 20.0)"
  (setq zs nil)
  (foreach c cum
    (setq zs (append zs (list (if (zerop total)
                               z0
                               (+ z0 (* (- z1 z0) (/ c total))))))))
  zs)

(defun at-3d:z-line (ent z-start z-end
                     / p1 p2 z0 z1 dx dy total zs d)
  "直线端点按高差赋值。"
  "图元名或 nil"
  "示例: (at-3d:z-line (car (entsel)) 10.0 20.0)"
  (setq p1 (entity:getdxf ent 10)
        p2 (entity:getdxf ent 11)
        z0 (if z-start z-start (caddr p1))
        z1 (if z-end z-end (caddr p2))
        dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        total (sqrt (+ (* dx dx) (* dy dy))))
  (setq zs (if (zerop total) (list z0 z0) (list z0 z1)))
  (setq d (entget ent))
  (setq d (subst (cons 10 (list (car p1) (cadr p1) (car zs)))
                 (assoc 10 d) d))
  (setq d (subst (cons 11 (list (car p2) (cadr p2) (cadr zs)))
                 (assoc 11 d) d))
  (if (entmod d) (progn (entupd ent) ent) nil))

(defun at-3d:z-poly (ent z-start z-end
                     / e verts pts cum total i p zs z0 z1 dx dy seglen)
  "3D 多段线顶点按累计水平长度比例赋值。"
  "图元名或 nil"
  "示例: (at-3d:z-poly (car (entsel)) 10.0 20.0)"
  (setq e (entnext ent) verts nil pts nil)
  (while (and e (= "VERTEX" (entity:getdxf e 0)))
    (setq verts (append verts (list e)))
    (setq pts (append pts (list (entity:getdxf e 10))))
    (setq e (entnext e)))
  (if (< (length pts) 2)
      (progn (princ "\nat-3d:z-poly: 顶点不足。") nil)
      (progn
        (setq z0 (if z-start z-start (caddr (car pts)))
              z1 (if z-end z-end (caddr (car (reverse pts))))
              cum (list 0.0)
              total 0.0
              i 0)
        (while (< (1+ i) (length pts))
          (setq dx (- (car (nth (1+ i) pts)) (car (nth i pts)))
                dy (- (cadr (nth (1+ i) pts)) (cadr (nth i pts)))
                seglen (sqrt (+ (* dx dx) (* dy dy))))
          (setq total (+ total seglen))
          (setq cum (append cum (list total)))
          (setq i (1+ i)))
        (setq zs (at-3d:z-values cum total z0 z1)
              i 0)
        (foreach e verts
          (setq p (nth i pts))
          (entmod (subst (cons 10 (list (car p) (cadr p) (nth i zs)))
                         (assoc 10 (entget e))
                         (entget e)))
          (setq i (1+ i)))
        (entupd ent)
        (princ (strcat "\nat-3d:z-by-length: 总水平长 "
                       (rtos total 2 3) "，高差 " (rtos (- z1 z0) 2 3) "。"))
        ent)))

(defun at-3d:z-by-length (ent z-start z-end / typ flag)
  "按水平投影长度比例，把起末高差线性分配到 3D 多段线 / 直线的各顶点。
z-start/z-end 为 nil 时取当前首末 Z；闭合 3D 多段线、LWPOLYLINE 返回 nil 并提示。
返回 ent；失败 nil。"
  "图元名或 nil"
  "示例: (at-3d:z-by-length (car (entsel)) 10.0 20.0)"
  (if (null ent)
      (progn (princ "\nat-3d:z-by-length: 图元为空。") nil)
      (progn
        (setq typ (entity:getdxf ent 0))
        (cond
          ((= typ "LINE") (at-3d:z-line ent z-start z-end))
          ((= typ "LWPOLYLINE")
           (princ "\nat-3d:z-by-length: 这是二维多段线，请先转为 3D 多段线。")
           nil)
          ((= typ "POLYLINE")
           (setq flag (entity:getdxf ent 70))
           (if (and flag (= 1 (logand 1 flag)))
               (progn (princ "\nat-3d:z-by-length: 闭合 3D 多段线请先断开。") nil)
               (at-3d:z-poly ent z-start z-end)))
          (t
           (princ "\nat-3d:z-by-length: 只支持 LINE / 3D POLYLINE。")
           nil)))))

(defun at-3d:z-by-length-ui (/ ent z0 z1)
  "交互：按水平长度比例分配 3D 多段线/直线的高差。"
  "图元名或 nil"
  "示例: (at-3d:z-by-length-ui)"
  (setq ent (car (entsel "\n选择 3D 多段线或直线: ")))
  (if (null ent)
      (progn (princ "\n未选择对象。") nil)
      (progn
        (setq z0 (getreal "\n起点 Z <取当前>: ")
              z1 (getreal "\n终点 Z <取当前>: "))
        (at-3d:z-by-length ent z0 z1))))
