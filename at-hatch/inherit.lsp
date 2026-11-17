;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-hatch 继承填充 inherit.lsp
;; 复现三领设计 SLdesign「继承填充 jctc」「涂黑 / 填充矩形 tcjx / 填充圆 tcyx」。
;; AI 入口：at-hatch:ai-inherit / at-hatch:ai-fill-rect / at-hatch:ai-fill-circle
;; 命令: C:JCTC / C:SLTH / C:TCJX / C:TCYX
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null entity:make-circle) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("填充"
    ("继承填充" "(at-hatch:inherit)")
    ("涂黑填充" "(at-hatch:fill-shapes)"))))

;; 需要继承的填充组码：图案名/比例/角度/图案定义/颜色
(setq at-hatch:*inherit-codes*
      '(2 41 52 70 71 62 78 53 43 44 45 46 79 49))

(defun at-hatch:hatch-p (ent)
  "内部：是否为 HATCH 图元。"
  "T 或 nil"
  "(at-hatch:hatch-p (entlast))"
  (and (p:enamep ent) (= "HATCH" (entity:getdxf ent 0))))

(defun at-hatch:src-pdefs (src / d k n pos lines ang bx by dx dy dn dashes i)
  "内部：从源填充 DXF 中提取图案定义行（数值表，角度为度）。
  用于把任意图案（含图内自定义图案）完整继承给目标填充。"
  "数值表列表"
  "(at-hatch:src-pdefs (car (entsel)))"
  (setq d (entget src) k 0 n 0 pos nil)
  (while (< k (length d))
    (if (= 78 (car (nth k d)))
        (setq n (cdr (nth k d)) pos (1+ k)))
    (setq k (1+ k)))
  (setq lines nil k pos)
  (repeat n
    (setq ang (cdr (nth k d))
          bx (cdr (nth (+ k 1) d))
          by (cdr (nth (+ k 2) d))
          dx (cdr (nth (+ k 3) d))
          dy (cdr (nth (+ k 4) d))
          dn (cdr (nth (+ k 5) d))
          k (+ k 6))
    (setq dashes nil i 0)
    (repeat dn
      (setq dashes (append dashes (list (cdr (nth k d)))))
      (setq k (1+ k)))
    (setq lines (append lines
                        (list (append (list (/ (* 180.0 ang) pi)
                                            bx by dx dy)
                                      dashes)))))
  lines)

(defun at-hatch:ai-inherit (src targets / pattern scale ang color pdefs recs
                            new lay n e)
  "AI 入口：把一个填充的图案/比例/角度/颜色继承给其它填充，返回修改个数。
  src: 源填充图元；targets: 目标填充（图元或选择集）。
  说明: 目标填充按原边界重建，原填充删除；图层保持目标填充自己的图层。
  示例: (at-hatch:ai-inherit (car (entsel)) (ssget))"
  "Int 或 nil"
  "(at-hatch:ai-inherit (car (entsel)) (ssget))"
  (cond
    ((not (at-hatch:hatch-p src))
     (princ "at-hatch: 继承填充 - 源对象不是填充") nil)
    ((null targets)
     (princ "at-hatch: 继承填充 - 未选择目标填充") nil)
    (t
     (setq pattern (entity:getdxf src 2)
           scale (entity:getdxf src 41)
           ang (/ (* 180.0 (entity:getdxf src 52)) pi)
           color (entity:getdxf src 62)
           pdefs (at-hatch:src-pdefs src)
           n 0)
     (foreach e (if (eq 'pickset (type targets)) (pickset:to-list targets) targets)
       (if (and (at-hatch:hatch-p e) (/= e src))
           (progn
             (setq lay (entity:getdxf e 8)
                   recs (at-hatch:hatch-recs e))
             (setq new (if recs
                           (at-hatch:make-hatch recs pattern scale ang
                                                lay color pdefs)))
             (if new
                 (progn
                   (entdel e)
                   (setq n (1+ n))))))
       )
     n)))

(defun at-hatch:ai-fill-rect (p1 p2 color layer / pts bnd h)
  "AI 入口：矩形区域涂黑（SOLID 填充），返回填充图元，失败返回 nil。
  p1/p2: 矩形对角点；color: 颜色号（nil 随层）；layer: 图层（nil 当前层）。
  示例: (at-hatch:ai-fill-rect '(0 0) '(1000 500) 8 nil)"
  "HATCH 图元或 nil"
  "(at-hatch:ai-fill-rect (getpoint) (getpoint) 8 nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-hatch: 填充矩形 - 缺少角点") nil)
    (t
     (setq pts (list (list (car p1) (cadr p1) 0.0)
                     (list (car p2) (cadr p1) 0.0)
                     (list (car p2) (cadr p2) 0.0)
                     (list (car p1) (cadr p2) 0.0)))
     (setq bnd (entity:make-lwpolyline pts nil 0 1 0))
     (setq h (at-hatch:ai-hatch bnd "SOLID" 1.0 0.0 layer color))
     (if bnd (entdel bnd))
     h)))

(defun at-hatch:ai-fill-circle (cen r color layer / bnd h)
  "AI 入口：圆形区域涂黑（SOLID 填充），返回填充图元，失败返回 nil。
  cen: 圆心；r: 半径；color: 颜色号（nil 随层）；layer: 图层（nil 当前层）。
  示例: (at-hatch:ai-fill-circle '(0 0) 500 8 nil)"
  "HATCH 图元或 nil"
  "(at-hatch:ai-fill-circle (getpoint) 500 8 nil)"
  (cond
    ((or (null cen) (not (numberp r)) (<= r 0.0))
     (princ "at-hatch: 填充圆 - 需要圆心与正半径") nil)
    (t
     (setq bnd (entity:make-circle cen r))
     (setq h (at-hatch:ai-hatch bnd "SOLID" 1.0 0.0 layer color))
     (if bnd (entdel bnd))
     h)))

(defun at-hatch:inherit (/ src ss)
  "交互入口：继承填充（选源填充，再选目标填充）。"
  "Int 或 nil"
  "(at-hatch:inherit)"
  (if (and (setq src (car (entsel "\n选择源填充: ")))
           (at-hatch:hatch-p src)
           (setq ss (ssget '((0 . "HATCH")))))
      (at-hatch:ai-inherit src ss)))

(defun at-hatch:fill-shapes (/ ss)
  "交互入口：选闭合对象后涂黑填充。"
  "ename 列表或 nil"
  "(at-hatch:fill-shapes)"
  (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,SPLINE"))))
      (mapcar (function
               (lambda (e) (at-hatch:ai-hatch e "SOLID" 1.0 0.0 nil nil)))
              (pickset:to-list ss))))

(defun c:jctc () "命令入口：继承填充。" (at-hatch:inherit) (princ))
(defun c:slth () "命令入口：选闭合对象涂黑。" (at-hatch:fill-shapes) (princ))
(defun c:tcjx ()
  "命令入口：矩形涂黑。"
  (setq at-hatch:*p1* (getpoint "\n矩形第一角点: "))
  (if at-hatch:*p1*
      (at-hatch:ai-fill-rect at-hatch:*p1* (getpoint at-hatch:*p1* "\n对角点: ")
                             8 (getvar "CLAYER")))
  (princ))
(defun c:tcyx ()
  "命令入口：圆涂黑。"
  (setq at-hatch:*c* (getpoint "\n圆心: "))
  (if at-hatch:*c*
      (at-hatch:ai-fill-circle at-hatch:*c* (getdist at-hatch:*c* "\n半径: ")
                               8 (getvar "CLAYER")))
  (princ))

(princ)
