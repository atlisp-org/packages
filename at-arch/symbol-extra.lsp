;; ============================================================
;; at-arch/symbol-extra.lsp — 指引符号 / 序号球 / 剖切符 / 剖面号 /
;; 对称符 / 箭头 / 空心箭头 / 圆柱截断线
;; （复现三领设计 SLdesign 的符号类命令：slziyi / slxhq / gxxhq /
;;   pq / pmh / duichen / jt / kxjt / syp）
;; AI 入口：at-arch:ai-leader-symbol / ai-balloon / ai-balloon-set /
;;          ai-section-cut / ai-section-mark / ai-symmetry /
;;          ai-arrow / ai-cyl-break
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-arrow) (require 'entity:*))
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("建筑符号"
    ("指引符号" "(at-arch:leader-symbol)")
    ("序号球" "(at-arch:balloon)")
    ("改写序号球" "(at-arch:balloon-set)")
    ("--" "--")
    ("剖切符" "(at-arch:section-cut)")
    ("剖面号" "(at-arch:section-mark)")
    ("对称符" "(at-arch:symmetry)")
    ("--" "--")
    ("箭头" "(at-arch:arrow)")
    ("空心箭头" "(at-arch:hollow-arrow)")
    ("圆柱截断线" "(at-arch:cyl-break)"))))

;;; ---------------------------------------------------------------
;;; 内部工具
;;; ---------------------------------------------------------------

(defun at-arch:sym-layer (layer)
  "内部：符号图层（layer 为空时用 SYMBOL）。"
  "图层名"
  "(at-arch:sym-layer nil)"
  (at-arch:ensure-layer
   (if (and layer (/= layer "")) layer *at-arch:layer-symbol*) 7))

(defun at-arch:sym-normal (p1 p2)
  "内部：p1->p2 的单位法向量（二维，行进方向左侧）。"
  "二维向量"
  "(at-arch:sym-normal '(0 0) '(10 0)) => (0 1)"
  (at-arch:normal p1 p2))

(defun at-arch:sym-put (ents layer)
  "内部：把图元（或列表）放到符号图层，并把多段线颜色改为随层。"
  "图元或列表"
  "(at-arch:sym-put (entlast) nil)"
  (foreach e (if (listp ents) ents (list ents))
    (if (p:enamep e)
        (progn
          (if layer (entity:putdxf e 8 layer))
          (if (= "LWPOLYLINE" (entity:getdxf e 0))
              (entity:putdxf e 62 256)))))
  ents)

;;; ---------------------------------------------------------------
;;; 指引符号 / 序号球
;;; ---------------------------------------------------------------

(defun at-arch:ai-leader-symbol (pt1 pt2 text h layer / ang res te al)
  "AI 入口：指引符号（箭头指向 pt1，文字在 pt2 外侧），返回图元列表。
  pt1: 指引点（箭头尖）；pt2: 文字定位点；
  text: 文字内容；h: 字高（nil 取 2.5mmx比例）；
  layer: 图层名（nil 用 SYMBOL 层）。
  示例: (at-arch:ai-leader-symbol '(0 0) '(2000 1000) \"石材饰面\" nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-leader-symbol (getpoint) (getpoint) \"说明\" 250 nil)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 指引符号 - 缺少点")
     nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           h (if (numberp h) h (at-arch:ts 250))
           ang (angle pt1 pt2)
           res nil)
     (setq res (cons (entity:make-arrow pt1
                                        (polar pt1 ang (* 2.0 h))
                                        (* 0.8 h))
                     res))
     (setq res (cons (at-arch:line pt1 pt2 layer nil) res))
     (setq al (if (> (cos ang) 0.0) "LM" "RM"))
     (setq te (at-arch:text (if text text "")
                            (polar pt2 ang (* 0.6 h))
                            h 0 al layer))
     (if te (setq res (cons te res)))
     (setq res (vl-remove nil (reverse res)))
     (at-arch:sym-put res layer))))

(defun at-arch:ai-balloon (pt1 pt2 num radius layer / ang cen res r te edge)
  "AI 入口：序号球（指引线 + 圆 + 编号），返回图元列表。
  pt1: 指引点；pt2: 圆心；num: 编号（字符串或整数）；
  radius: 半径（nil 取 3.5mmx比例）；layer: 图层名（nil 用 SYMBOL 层）。
  示例: (at-arch:ai-balloon '(0 0) '(2000 0) 5 nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-balloon (getpoint) (getpoint) \"5\" nil nil)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 序号球 - 缺少点")
     nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           r (if (and (numberp radius) (> radius 0.0)) radius (at-arch:ts 350))
           ang (angle pt2 pt1)
           cen pt2
           edge (polar cen ang r)
           res nil)
     (setq res (cons (at-arch:line pt1 edge layer nil) res))
     (setq res (cons (at-arch:circle cen r layer) res))
     (setq te (at-arch:text (if num (if (eq 'str (type num)) num (itoa num)) "")
                            cen (* 0.9 r) 0 "M" layer))
     (if te (setq res (cons te res)))
     (setq res (vl-remove nil (reverse res)))
     (at-arch:sym-put res layer))))

(defun at-arch:ai-balloon-set (ent val / typ)
  "AI 入口：改写序号球编号（修改文字内容），返回修改后的图元。
  ent: 序号球中的 TEXT 图元；val: 新编号。
  示例: (at-arch:ai-balloon-set (car (entsel)) \"7\")"
  "图元或 nil"
  "(at-arch:ai-balloon-set (car (entsel)) \"7\")"
  (cond
    ((not (p:enamep ent)) (princ "at-arch: 改写序号球 - 图元无效") nil)
    ((not (member (setq typ (entity:getdxf ent 0)) '("TEXT" "MTEXT")))
     (princ "at-arch: 改写序号球 - 请选择序号球中的文字") nil)
    (t
     (entity:putdxf ent 1 (if val (if (eq 'str (type val)) val (itoa val)) ""))
     ent)))

;;; ---------------------------------------------------------------
;;; 剖切符 / 剖面号 / 对称符
;;; ---------------------------------------------------------------

(defun at-arch:ai-section-cut (p1 p2 side thick tick layer / u n ex1 ex2 res
                               a1 b1 a2 b2 dir)
  "AI 入口：剖切符号（粗剖切位置线 + 两端短粗线 + 投射方向箭头），返回图元列表。
  p1/p2: 剖切位置线两端点；side: 1 = 视线方向在左侧，-1 = 右侧；
  thick: 粗线宽度（nil 取 0.7mmx比例）；tick: 端部短线长度（nil 取 3mmx比例）；
  layer: 图层名（nil 用 SYMBOL 层）。
  示例: (at-arch:ai-section-cut '(0 0) '(5000 0) 1 nil nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-section-cut (getpoint) (getpoint) 1 nil nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-arch: 剖切符 - 缺少点") nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           u (at-arch:normal p1 p2)
           n (at-arch:vscale u (if (equal side -1) -1.0 1.0))
           thick (if (numberp thick) thick (at-arch:ts 70))
           tick (if (numberp tick) tick (at-arch:ts 300))
           res nil)
     ;; 剖切位置线（粗）
     (setq res (cons (entity:make-lwpolyline (list p1 p2) nil thick 0 0) res))
     ;; 两端短粗线（垂直于剖切方向，向视线方向伸出）
     (setq ex1 (at-arch:vadd p1 (at-arch:vscale n (/ tick 2.0)))
           ex2 (at-arch:vadd p1 (at-arch:vscale n (- (/ tick 2.0))))
           a1 (at-arch:vadd p2 (at-arch:vscale n (/ tick 2.0)))
           b1 (at-arch:vadd p2 (at-arch:vscale n (- (/ tick 2.0)))))
     (setq res (cons (entity:make-lwpolyline (list ex2 ex1) nil thick 0 0) res))
     (setq res (cons (entity:make-lwpolyline (list b1 a1) nil thick 0 0) res))
     ;; 投射方向线 + 箭头
     (setq dir (at-arch:vscale n tick))
     (setq a2 (at-arch:vadd ex1 dir))
     (setq res (cons (at-arch:line ex1 a2 layer nil) res))
     (setq res (cons (entity:make-arrow a2 ex1 (* 0.6 (at-arch:ts 100)))
                     res))
     (setq b2 (at-arch:vadd a1 dir))
     (setq res (cons (at-arch:line a1 b2 layer nil) res))
     (setq res (cons (entity:make-arrow b2 a1 (* 0.6 (at-arch:ts 100)))
                     res))
     (setq res (vl-remove nil res))
     (at-arch:sym-put res layer))))

(defun at-arch:ai-section-mark (p1 p2 num radius layer / ang res r te)
  "AI 入口：剖面号（引线 + 圆 + 编号），返回图元列表。
  p1: 引线起点（剖切位置）；p2: 圆心；num: 剖面号（如 \"1-1\"）；
  radius: 半径（nil 取 3.5mmx比例）；layer: 图层名（nil 用 SYMBOL 层）。
  示例: (at-arch:ai-section-mark '(0 0) '(1500 0) \"1-1\" nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-section-mark (getpoint) (getpoint) \"1-1\" nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-arch: 剖面号 - 缺少点") nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           r (if (and (numberp radius) (> radius 0.0)) radius (at-arch:ts 350))
           ang (angle p2 p1)
           res nil)
     (setq res (cons (at-arch:line p1 (polar p2 ang r) layer nil) res))
     (setq res (cons (at-arch:circle p2 r layer) res))
     (setq te (at-arch:text (if num (if (eq 'str (type num)) num (itoa num)) "")
                            p2 (* 0.8 r) 0 "M" layer))
     (if te (setq res (cons te res)))
     (setq res (vl-remove nil (reverse res)))
     (at-arch:sym-put res layer))))

(defun at-arch:ai-symmetry (p1 p2 gap len layer / n off dir res p a b)
  "AI 入口：对称符号（对称线 + 两端各两道短横线），返回图元列表。
  p1/p2: 对称线两端点；gap: 端部两道短线的间距（nil 取 2mmx比例）；
  len: 短线长度（nil 取 4mmx比例）；layer: 图层名（nil 用 SYMBOL 层）。
  示例: (at-arch:ai-symmetry '(0 0) '(3000 0) nil nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-symmetry (getpoint) (getpoint) nil nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-arch: 对称符 - 缺少点") nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           dir (at-arch:unit-vec p1 p2)
           n (at-arch:normal p1 p2)
           len (if (numberp len) len (at-arch:ts 400))
           gap (if (numberp gap) gap (at-arch:ts 200))
           n (at-arch:vscale n (/ len 2.0))
           res nil)
     (if (null dir)
         (progn (princ "at-arch: 对称符 - 两点重合") nil)
         (progn
           (setq res (cons (at-arch:line p1 p2 layer nil) res))
           (foreach p (list (list p1 1) (list p2 -1))
             (setq off (at-arch:polar-off (car p) dir (* (cadr p) gap)))
             (setq a (at-arch:vadd (car p) n)
                   b (at-arch:vsub (car p) n))
             (setq res (cons (at-arch:line a b layer nil) res))
             (setq a (at-arch:vadd off n)
                   b (at-arch:vsub off n))
             (setq res (cons (at-arch:line a b layer nil) res)))
           (setq res (vl-remove nil res))
           (at-arch:sym-put res layer))))))

(defun at-arch:unit-vec (p1 p2 / d)
  "内部：两点单位向量，重合返回 nil。"
  "二维向量或 nil"
  "(at-arch:unit-vec '(0 0) '(10 0)) => (1.0 0.0)"
  (setq d (distance p1 p2))
  (if (> d 1e-12)
      (list (/ (- (car p2) (car p1)) d) (/ (- (cadr p2) (cadr p1)) d))
      nil))

(defun at-arch:vsub (a b)
  "内部：二维向量减法。"
  "二维向量"
  "(at-arch:vsub '(3 4) '(1 1)) => (2 3)"
  (list (- (car a) (car b)) (- (cadr a) (cadr b))))

(defun at-arch:polar-off (pt dir dist)
  "内部：沿 dir 方向偏移 dist 的点。"
  "点"
  "(at-arch:polar-off '(0 0) '(1 0) 100) => (100.0 0.0 0.0)"
  (list (+ (car pt) (* dist (car dir)))
        (+ (cadr pt) (* dist (cadr dir)))
        (if (caddr pt) (caddr pt) 0.0)))

;;; ---------------------------------------------------------------
;;; 箭头 / 空心箭头 / 圆柱截断线
;;; ---------------------------------------------------------------

(defun at-arch:ai-arrow (pt1 pt2 filled width layer / ang res w p a b)
  "AI 入口：箭头（尖端在 pt1，尾在 pt2），返回图元列表。
  filled: 非 nil 画实心箭头，nil 画空心箭头；
  width: 箭头宽度（nil 取 1.2mmx比例）；layer: 图层名。
  示例: (at-arch:ai-arrow '(0 0) '(1000 0) T nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-arrow (getpoint) (getpoint) T nil nil)"
  (cond
    ((or (null pt1) (null pt2)) (princ "at-arch: 箭头 - 缺少点") nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           ang (angle pt1 pt2)
           w (if (numberp width) width (at-arch:ts 120))
           res nil)
     (if filled
         (setq res (list (entity:make-arrow pt1 pt2 w)))
         (progn
           (setq p (polar pt1 ang w))
           (setq a (polar p (+ ang (/ pi 2.0)) (/ w 2.0)))
           (setq b (polar p (- ang (/ pi 2.0)) (/ w 2.0)))
           (setq res (list (at-arch:line pt1 a layer nil)
                           (at-arch:line a b layer nil)
                           (at-arch:line b pt1 layer nil)))))
     (setq res (vl-remove nil res))
     (at-arch:sym-put res layer))))

(defun at-arch:ai-cyl-break (p1 p2 amp gap layer / u pts i par res a b)
  "AI 入口：圆柱截断线（沿 p1->p2 的 S 形折断线 + 平行第二条），返回图元列表。
  p1/p2: 截断线两端点；amp: 波幅（nil 取 1.5mmx比例）；
  gap: 两条线的间距（nil 取 3mmx比例）；layer: 图层名。
  示例: (at-arch:ai-cyl-break '(0 0) '(1000 0) nil nil nil)"
  "ename 列表或 nil"
  "(at-arch:ai-cyl-break (getpoint) (getpoint) nil nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-arch: 圆柱截断线 - 缺少点") nil)
    (t
     (setq layer (at-arch:sym-layer layer)
           u (at-arch:normal p1 p2)
           amp (if (numberp amp) amp (at-arch:ts 150))
           gap (if (numberp gap) gap (at-arch:ts 300))
           res nil
           i 0
           pts nil)
     (while (<= i 12)
       (setq par (/ i 12.0))
       (setq a (list (+ (car p1) (* par (- (car p2) (car p1))))
                     (+ (cadr p1) (* par (- (cadr p2) (cadr p1))))
                     0.0))
       (setq a (at-arch:vadd a (at-arch:vscale u (* amp (sin (* 2.0 pi par))))))
       (setq pts (cons a pts))
       (setq i (1+ i)))
     (setq pts (reverse pts))
     (setq res (cons (entity:make-lwpolyline pts nil 0 0 0) res))
     (setq b (mapcar (function (lambda (p)
                                 (at-arch:vadd p (at-arch:vscale u gap))))
                     pts))
     (setq res (cons (entity:make-lwpolyline b nil 0 0 0) res))
     (setq res (vl-remove nil res))
     (at-arch:sym-put res layer))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-arch:leader-symbol (/ p1 p2 txt)
  "交互入口：指引符号。"
  "ename 列表或 nil"
  "(at-arch:leader-symbol)"
  (if (and (setq p1 (getpoint "\n指引点: "))
           (setq p2 (getpoint p1 "\n文字位置: "))
           (setq txt (getstring T "\n文字: ")))
      (at-arch:ai-leader-symbol p1 p2 txt
                                (getdist p2 "\n字高 <2.5mmx比例>: ")
                                (getvar "CLAYER"))))

(defun at-arch:balloon (/ p1 p2 num)
  "交互入口：序号球。"
  "ename 列表或 nil"
  "(at-arch:balloon)"
  (if (and (setq p1 (getpoint "\n指引点: "))
           (setq p2 (getpoint p1 "\n圆心: "))
           (setq num (getstring T "\n编号: ")))
      (at-arch:ai-balloon p1 p2 num
                          (getdist p2 "\n半径 <3.5mmx比例>: ")
                          (getvar "CLAYER"))))

(defun at-arch:balloon-set (/ ent val ss)
  "交互入口：改写序号球编号（选文字后输入新编号）。"
  "图元或 nil"
  "(at-arch:balloon-set)"
  (if (setq ss (ssget ":S" '((0 . "TEXT,MTEXT"))))
      (progn
        (setq ent (ssname ss 0))
        (setq val (getstring T (strcat "\n新编号 <" (entity:getdxf ent 1) ">: ")))
        (if (= val "") (setq val (entity:getdxf ent 1)))
        (at-arch:ai-balloon-set ent val))))

(defun at-arch:section-cut (/ p1 p2 side)
  "交互入口：剖切符号。"
  "ename 列表或 nil"
  "(at-arch:section-cut)"
  (if (and (setq p1 (getpoint "\n剖切位置线起点: "))
           (setq p2 (getpoint p1 "\n终点: ")))
      (progn
        (setq side (getstring "\n视线方向 [左侧(L)/右侧(R)] <左>: "))
        (at-arch:ai-section-cut p1 p2 (if (= (strcase side) "R") -1 1)
                                nil nil (getvar "CLAYER")))))

(defun at-arch:section-mark (/ p1 p2 num)
  "交互入口：剖面号。"
  "ename 列表或 nil"
  "(at-arch:section-mark)"
  (if (and (setq p1 (getpoint "\n引线起点: "))
           (setq p2 (getpoint p1 "\n圆心: "))
           (setq num (getstring T "\n剖面号 <1-1>: ")))
      (at-arch:ai-section-mark p1 p2 (if (= num "") "1-1" num)
                               nil (getvar "CLAYER"))))

(defun at-arch:symmetry (/ p1 p2)
  "交互入口：对称符号。"
  "ename 列表或 nil"
  "(at-arch:symmetry)"
  (if (and (setq p1 (getpoint "\n对称线起点: "))
           (setq p2 (getpoint p1 "\n终点: ")))
      (at-arch:ai-symmetry p1 p2 nil nil (getvar "CLAYER"))))

(defun at-arch:arrow (/ p1 p2)
  "交互入口：实心箭头。"
  "ename 列表或 nil"
  "(at-arch:arrow)"
  (if (and (setq p1 (getpoint "\n箭头尖: "))
           (setq p2 (getpoint p1 "\n箭头尾: ")))
      (at-arch:ai-arrow p1 p2 t nil (getvar "CLAYER"))))

(defun at-arch:hollow-arrow (/ p1 p2)
  "交互入口：空心箭头。"
  "ename 列表或 nil"
  "(at-arch:hollow-arrow)"
  (if (and (setq p1 (getpoint "\n箭头尖: "))
           (setq p2 (getpoint p1 "\n箭头尾: ")))
      (at-arch:ai-arrow p1 p2 nil nil (getvar "CLAYER"))))

(defun at-arch:cyl-break (/ p1 p2)
  "交互入口：圆柱截断线。"
  "ename 列表或 nil"
  "(at-arch:cyl-break)"
  (if (and (setq p1 (getpoint "\n截断线起点: "))
           (setq p2 (getpoint p1 "\n终点: ")))
      (at-arch:ai-cyl-break p1 p2 nil nil (getvar "CLAYER"))))

(princ)
