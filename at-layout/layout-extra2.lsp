;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/layout-extra2.lsp — 布局补强：批量视口 / 视口拆分 / 视口旋转
;; 视口尺寸 / 关闭视口 / 对齐图纸
;; 参数化简化版（未 CAD 实测）：
;;   视口用 VLA AddPViewport 创建（command VPORTS 无法指定位置与尺寸）；
;;   拆分子视口沿用父视口比例，模型视图按图纸偏移 × 比例平移；
;;   视口旋转只改 TwistAngle，不联动图纸框。
;; 提供无交互 AI 入口 @layout:ai-*；失败返回 nil，提示只用 princ。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("布局2"
    ("批量视口网格" "(@layout:vports-grid)")
    ("视口拆分" "(@layout:vport-split)")
    ("视口旋转" "(@layout:vport-twist)")
    ("视口尺寸" "(@layout:vport-size)")
    ("关闭视口" "(@layout:vport-close)")
    ("对齐图纸" "(@layout:align-drawing)"))))

;; ============ 1. 批量视口网格 ============

(defun @layout:ai-vports-grid-ex (rows cols gap size mx my scale
                                 / r c g w h x0 y0 i j v res)
  "AI 调用入口：在当前布局按 rows×cols 创建视口网格（可指定模型中心与比例）。
  rows/cols 缺省 2×2；gap 为视口间距（缺省 20）；size 为 (宽 高) 或单宽；
  mx/my 为每个视口的模型中心（缺省 0）；scale 为 customscale（缺省 1）。
  成功返回视口 ename 表，失败返回 nil。"
  "视口 ename 表 / nil"
  "(@layout:ai-vports-grid-ex 2 2 20 (list 200 150) 1000 500 0.02)"
  (if (= 1 (getvar "tilemode"))
      (progn
        (princ "\n@layout:ai-vports-grid-ex: 请在布局(图纸空间)中调用")
        nil)
      (progn
        (setq r (if (and (numberp rows) (>= (fix rows) 1)) (fix rows) 2)
              c (if (and (numberp cols) (>= (fix cols) 1)) (fix cols) 2)
              g (if (and (numberp gap) (>= gap 0.0)) (float gap) 20.0)
              mx (if (numberp mx) (float mx) 0.0)
              my (if (numberp my) (float my) 0.0)
              scale (if (and (numberp scale) (> scale 0.0)) (float scale) 1.0))
        (cond
         ((and (listp size) (numberp (car size)))
          (setq w (float (car size)))
          (setq h (if (numberp (cadr size)) (float (cadr size)) (* 0.75 w))))
         ((numberp size)
          (setq w (float size) h (* 0.75 (float size))))
         (t (setq w 200.0 h 150.0)))
        (setq x0 10.0 y0 10.0 res nil i 0)
        (while (< i r)
          (setq j 0)
          (while (< j c)
            (setq v (@layout:make-vp (getvar "ctab")
                                     (list (+ x0 (* j (+ w g)))
                                           (+ y0 (* i (+ h g)))
                                           0.0)
                                     w h mx my scale))
            (if v (setq res (cons v res)))
            (setq j (1+ j)))
          (setq i (1+ i)))
        (if res
            (progn
              (princ (strcat "\n已创建 " (itoa (length res)) " 个视口网格"))
              (reverse res))
            (progn (princ "\n@layout:ai-vports-grid-ex: 创建失败") nil)))))

(defun @layout:ai-vports-grid (rows cols gap size / res)
  "AI 调用入口：在当前布局按 rows×cols 创建视口网格（模型中心 0、比例 1）。
   等价于 (@layout:ai-vports-grid-ex rows cols gap size 0 0 1)。
   成功返回视口 ename 表，失败返回 nil。"
  "视口 ename 表 / nil"
  "(@layout:ai-vports-grid 2 2 20 nil)"
  (setq res (@layout:ai-vports-grid-ex rows cols gap size 0.0 0.0 1.0))
  res)

(defun @layout:vports-grid (/ rows cols gap w h res dlg)
  "批量视口网格（交互）：按行列数与单个视口尺寸创建视口网格。"
  "视口 ename 表 / nil"
  "(@layout:vports-grid)"
  (setq dlg (@layout:dcl-form
             "批量视口网格"
             '(("edit" "rows" "行数" "2" 8)
               ("edit" "cols" "列数" "2" 8)
               ("edit" "gap" "视口间距" "20" 10)
               ("edit" "w" "单个视口宽" "200" 10)
               ("edit" "h" "单个视口高" "150" 10))))
  (if (not (eq dlg 'cancel))
      (progn
        (if dlg
            (setq rows (@layout:dcl-int dlg "rows" 2)
                  cols (@layout:dcl-int dlg "cols" 2)
                  gap (@layout:dcl-num dlg "gap" 20.0)
                  w (@layout:dcl-num dlg "w" 200.0)
                  h (@layout:dcl-num dlg "h" 150.0))
            (setq rows (getint "\n行数 <2>: ")
                  cols (getint "\n列数 <2>: ")
                  gap (getdist "\n视口间距 <20>: ")
                  w (getdist "\n单个视口宽 <200>: ")
                  h (getdist "\n单个视口高 <150>: ")))
        (command "_.UNDO" "Begin")
        (setq res (@layout:ai-vports-grid (if rows rows 2)
                                          (if cols cols 2)
                                          (if gap gap 20.0)
                                          (list (if w w 200.0)
                                                (if h h 150.0))))
        (command "_.UNDO" "End")))
  res)

;; ============ 2. 视口拆分 ============

(defun @layout:ai-vport-split (vport n / dat c w h cs mx my vid offs nw nh o v res)
  "AI 调用入口：把视口矩形按 n(2 或 4) 拆成 2 或 4 个子视口。
  n=2 左右对分，n=4 田字四分；子视口沿用父视口比例，模型视图按图纸偏移平移。
  父视口为图纸空间主视口(id=1)时不能拆分，返回 nil。
  成功返回新视口 ename 表（父视口已删除），失败返回 nil。
  示例: (@layout:ai-vport-split (car (@layout:vports)) 4)"
  "新视口 ename 表 / nil"
  "示例: (@layout:ai-vport-split (car (@layout:vports)) 2)"
  (if (not (@layout:vp-p vport))
      (progn (princ "\n@layout:ai-vport-split: 参数不是视口") nil)
      (if (not (and (numberp n) (member (fix n) '(2 4))))
          (progn (princ "\n@layout:ai-vport-split: n 只能为 2 或 4") nil)
          (progn
            (setq dat (entget vport)
                  c (cdr (assoc 10 dat))
                  w (cdr (assoc 40 dat))
                  h (cdr (assoc 41 dat))
                  vid (cdr (assoc 69 dat)))
            (if (or (null c) (not (numberp w)) (not (numberp h))
                    (<= w 0.0) (<= h 0.0))
                (progn
                  (princ "\n@layout:ai-vport-split: 视口尺寸无效")
                  nil)
                (if (and (numberp vid) (= 1 (fix vid)))
                    (progn
                      (princ "\n@layout:ai-vport-split: 图纸空间主视口不能拆分")
                      nil)
                    (progn
                      (setq cs (vl-catch-all-apply
                                'vla-get-customscale (list (e2o vport))))
                      (if (or (null cs) (vl-catch-all-error-p cs)
                              (not (numberp cs)) (<= cs 0.0))
                          (setq cs 1.0))
                      (setq mx (if (assoc 12 dat)
                                   (car (cdr (assoc 12 dat)))
                                   0.0)
                            my (if (assoc 12 dat)
                                   (cadr (cdr (assoc 12 dat)))
                                   0.0)
                            nw (/ w 2.0)
                            nh (if (= 4 (fix n)) (/ h 2.0) h)
                            offs (if (= 4 (fix n))
                                     (list '(-0.25 -0.25) '(0.25 -0.25)
                                           '(-0.25 0.25) '(0.25 0.25))
                                     (list '(-0.25 0.0) '(0.25 0.0)))
                            res nil)
                      (foreach o offs
                        (setq v (@layout:make-vp
                                 (getvar "ctab")
                                 (list (+ (car c) (* (car o) w) (- (/ nw 2.0)))
                                       (+ (cadr c) (* (cadr o) h) (- (/ nh 2.0)))
                                       0.0)
                                 nw nh
                                 (+ mx (* (car o) w cs))
                                 (+ my (* (cadr o) h cs))
                                 cs))
                        (if v
                            (progn
                              (if (member (type @layout:vp-transfer-style) '(SUBR USUBR))
                                  (@layout:vp-transfer-style vport v))
                              (setq res (cons v res)))))
                      (if res
                          (progn
                            (entdel vport)
                            (princ (strcat "\n已拆分为 " (itoa (length res))
                                           " 个子视口（继承图层/锁定/显示/图层状态）"))
                            (reverse res))
                          (progn
                            (princ "\n@layout:ai-vport-split: 创建子视口失败")
                            nil)))))))))

(defun @layout:vport-split (/ ent n res dlg op)
  "视口拆分（交互）：选择视口，指定拆分数(2/4)后拆分。"
  "新视口 ename 表 / nil"
  "(@layout:vport-split)"
  (setq ent (car (entsel "\n选择要拆分的视口: ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq dlg (@layout:dcl-form
                   "视口拆分"
                   '(("popup" "n" "拆分方式"
                      ("2 个（左右）" "4 个（田字）") 0))))
        (if (not (eq dlg 'cancel))
            (progn
              (if dlg
                  (setq op (@layout:dcl-str dlg "n" "2 个（左右）")
                        n (if (= op "4 个（田字）") 4 2))
                  (setq n (getint "\n拆分数 2=左右 4=田字 <2>: ")))
              (command "_.UNDO" "Begin")
              (setq res (@layout:ai-vport-split ent (if n n 2)))
              (command "_.UNDO" "End")
              res)))))

;; ============ 3. 视口旋转 ============

(defun @layout:ai-vport-twist (vport ang / a rad r)
  "AI 调用入口：设置视口 twist（视图旋转角，度）。
  vport: 视口 ename；ang: 旋转角(度，可负，内部归一到 0~360）。
  成功返回归一化后的角度（实数），失败返回 nil。
  示例: (@layout:ai-vport-twist (car (@layout:vports)) 30)"
  "归一化角度(度) / nil"
  "示例: (@layout:ai-vport-twist (car (@layout:vports)) -15)"
  (if (not (@layout:vp-p vport))
      (progn (princ "\n@layout:ai-vport-twist: 参数不是视口") nil)
      (if (not (numberp ang))
          (progn (princ "\n@layout:ai-vport-twist: 角度无效") nil)
          (progn
            (setq a (- (float ang) (* 360.0 (fix (/ (float ang) 360.0)))))
            (if (< a 0.0) (setq a (+ a 360.0)))
            (setq rad (* pi (/ a 180.0)))
            (setq r (vl-catch-all-apply
                     'vla-put-TwistAngle (list (e2o vport) rad)))
            (if (vl-catch-all-error-p r)
                (progn
                  (princ (strcat "\n@layout:ai-vport-twist: "
                                 (vl-catch-all-error-message r)))
                  nil)
                (progn
                  (princ (strcat "\n视口旋转已设为 " (rtos a 2 1) " 度"))
                  a))))))

(defun @layout:vport-twist (/ ent ang res dlg s)
  "视口旋转（交互）：选择视口，输入视图旋转角。"
  "角度 / nil"
  "(@layout:vport-twist)"
  (setq ent (car (entsel "\n选择视口: ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq dlg (@layout:dcl-form
                   "视口旋转"
                   '(("edit" "angle" "视图旋转角(度)" "0" 12))))
        (if (not (eq dlg 'cancel))
            (progn
              (if dlg
                  (progn
                    (setq s (@layout:dcl-str dlg "angle" "0"))
                    (setq ang (if (/= s "") (atof s) 0.0)))
                  (setq ang (getreal "\n视图旋转角(度) <0>: ")))
              (setq res (@layout:ai-vport-twist ent (if ang ang 0.0)))
              res)))))

;; ============ 4. 视口尺寸 ============

(defun @layout:ai-vport-size (vports w h / lst e dat res)
  "AI 调用入口：设置一组视口的图纸空间宽高（组码 40/41 + VLA 宽高）。
  vports: 视口 ename 表 / 选择集；w/h: 宽高（图纸单位，必须 > 0）。
  成功返回已修改视口 ename 表，失败返回 nil。
  示例: (@layout:ai-vport-size (@layout:vports) 200 150)"
  "已修改视口 ename 表 / nil"
  "示例: (@layout:ai-vport-size (@layout:vports) 200 150)"
  (setq lst (@layout:entlist vports))
  (if (or (null lst) (not (numberp w)) (not (numberp h))
          (<= w 0.0) (<= h 0.0))
      (progn (princ "\n@layout:ai-vport-size: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach e lst
          (if (@layout:vp-p e)
              (progn
                (setq dat (entget e))
                (if (assoc 40 dat)
                    (setq dat (subst (cons 40 (float w)) (assoc 40 dat) dat)))
                (if (assoc 41 dat)
                    (setq dat (subst (cons 41 (float h)) (assoc 41 dat) dat)))
                (entmod dat)
                (vl-catch-all-apply
                 'vla-put-Width (list (e2o e) (float w)))
                (vl-catch-all-apply
                 'vla-put-Height (list (e2o e) (float h)))
                (setq res (cons e res)))))
        (if res
            (progn
              (princ (strcat "\n已调整 " (itoa (length res)) " 个视口尺寸"))
              (reverse res))
            (progn (princ "\n@layout:ai-vport-size: 列表中没有视口") nil)))))

(defun @layout:vport-size (/ ss w h dlg res)
  "视口尺寸（交互）：选择视口，输入新宽高。"
  "已修改视口 ename 表 / nil"
  "(@layout:vport-size)"
  (setq ss (ssget (list (cons 0 "VIEWPORT"))))
  (if (null ss)
      (progn (princ "\n未选择视口。") nil)
      (progn
        (setq dlg (@layout:dcl-form
                   "视口尺寸"
                   '(("edit" "w" "视口宽" "200" 12)
                     ("edit" "h" "视口高" "150" 12))))
        (if (not (eq dlg 'cancel))
            (progn
              (if dlg
                  (setq w (@layout:dcl-num dlg "w" 200.0)
                        h (@layout:dcl-num dlg "h" 150.0))
                  (setq w (getdist "\n视口宽 <200>: ")
                        h (getdist "\n视口高 <150>: ")))
              (command "_.UNDO" "Begin")
              (setq res (@layout:ai-vport-size (@layout:ss-to-list ss)
                                               (if w w 200.0)
                                               (if h h 150.0)))
              (command "_.UNDO" "End")))
        res)))

;; ============ 5. 关闭视口 ============

(defun @layout:ai-vport-close (vports / lst e id n)
  "AI 调用入口：删除一组视口（保留图纸空间主视口 id=1）。
  vports: 视口 ename 表 / 选择集。返回删除的视口数（整数），
  没有有效视口时返回 nil。
  示例: (@layout:ai-vport-close (cdr (@layout:vports)))"
  "删除数 / nil"
  "示例: (@layout:ai-vport-close (@layout:vports))"
  (setq lst (@layout:entlist vports))
  (if (null lst)
      (progn (princ "\n@layout:ai-vport-close: 没有视口") nil)
      (progn
        (setq n 0)
        (foreach e lst
          (if (@layout:vp-p e)
              (progn
                (setq id (cdr (assoc 69 (entget e))))
                (if (not (and (numberp id) (= 1 (fix id))))
                    (progn
                      (vl-catch-all-apply 'entdel (list e))
                      (setq n (1+ n)))))))
        (princ (strcat "\n已删除 " (itoa n) " 个视口"))
        n)))

(defun @layout:vport-close (/ ss n)
  "关闭视口（交互）：选择视口后删除（主视口 id=1 保留）。"
  "删除数 / nil"
  "(@layout:vport-close)"
  (setq ss (ssget (list (cons 0 "VIEWPORT"))))
  (if (null ss)
      (progn (princ "\n未选择视口。") nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq n (@layout:ai-vport-close (@layout:ss-to-list ss)))
        (command "_.UNDO" "End")
        n)))

;; ============ 6. 对齐图纸 ============

(defun @layout:ai-align-drawing (ref pt / lay ss lst e dat ins dx dy res)
  "AI 调用入口：把图框/块参照按插入点平移到目标点 pt。
  ref: 块名（字符串）或 INSERT 的 ename；ref 为 nil 时取当前布局全部块参照。
  pt: 目标插入点 (x y [z])。成功返回已移动 INSERT ename 表，失败返回 nil。
  示例: (@layout:ai-align-drawing \"A3\" '(0 0 0))"
  "已移动 INSERT ename 表 / nil"
  "示例: (@layout:ai-align-drawing nil '(0 0 0))"
  (if (not (and (listp pt) (numberp (car pt)) (numberp (cadr pt))))
      (progn (princ "\n@layout:ai-align-drawing: 目标点无效") nil)
      (progn
        (setq lay (getvar "ctab")
              lst nil)
        (cond
         ((and (stringp ref) (/= "" ref))
          (setq ss (ssget "x" (list '(0 . "INSERT")
                                    (cons 410 lay)
                                    (cons 2 ref)))))
         ((@layout:ename-p ref)
          (setq lst (list ref)))
         (t
          (setq ss (ssget "x" (list '(0 . "INSERT") (cons 410 lay))))))
        (if (null lst) (setq lst (@layout:ss-to-list ss)))
        (if (null lst)
            (progn
              (princ "\n@layout:ai-align-drawing: 没找到块参照")
              nil)
            (progn
              (setq res nil)
              (foreach e lst
                (setq dat (entget e))
                (if (and dat (= "INSERT" (cdr (assoc 0 dat))))
                    (progn
                      (setq ins (cdr (assoc 10 dat))
                            dx (- (float (car pt)) (float (car ins)))
                            dy (- (float (cadr pt)) (float (cadr ins))))
                      (setq dat
                            (subst (cons 10
                                         (list (+ (car ins) dx)
                                               (+ (cadr ins) dy)
                                               (if (numberp (caddr ins))
                                                   (caddr ins)
                                                   0.0)))
                                   (assoc 10 dat)
                                   dat))
                      (entmod dat)
                      (entupd e)
                      (setq res (cons e res)))))
              (if res
                  (progn
                    (princ (strcat "\n已对齐 " (itoa (length res))
                                   " 个块参照"))
                    (reverse res))
                  (progn
                    (princ "\n@layout:ai-align-drawing: 没有可移动的 INSERT")
                    nil)))))))

(defun @layout:align-drawing (/ ref pt res dlg)
  "对齐图纸（交互）：输入块名（回车=全部块参照）与目标点后平移图框。"
  "已移动 INSERT ename 表 / nil"
  "(@layout:align-drawing)"
  (setq dlg (@layout:dcl-form
             "对齐图纸"
             '(("edit" "ref" "图框块名(留空=全部块参照)" "" 30))))
  (if (not (eq dlg 'cancel))
      (progn
        (setq ref (if dlg
                      (@layout:dcl-str dlg "ref" "")
                      (getstring t "\n图框块名 <全部块参照>: ")))
        (setq pt (getpoint "\n目标插入点: "))
        (if (null pt)
            (progn (princ "\n未指定点。") nil)
            (progn
              (command "_.UNDO" "Begin")
              (setq res (@layout:ai-align-drawing
                         (if (= "" ref) nil ref)
                         pt))
              (command "_.UNDO" "End")
              res)))))

(princ)

;; ============ 空间切换 / 详图符号（补充） ============

(defun @layout:ai-space (mode / )
  "空间切换：mode=\"model\" 进模型空间（MSPACE），\"paper\" 回图纸空间（PSPACE）。
   返回当前 CVPORT。"
  "整数或 nil"
  "(@layout:ai-space \"model\")"
  (setq mode (strcase (if (eq 'str (type mode)) mode "PAPER")))
  (if (= mode "MODEL")
      (command "_.MSPACE")
      (command "_.PSPACE"))
  (getvar "CVPORT"))

(defun @layout:ai-detail-symbol (pt r text layer / res c tx)
  "详图符号：圆 + 水平直径 + 上下文字（上 text，下图号）。返回图元表。"
  "ename 列表或 nil"
  "(@layout:ai-detail-symbol '(0 0) 500 '(\"A\" \"03\") nil)"
  (if (or (null pt) (null r) (<= r 0))
      (progn (princ "@layout:ai-detail-symbol: 参数无效") nil)
      (progn
        (setq res nil)
        (setq c (entmakex (list '(0 . "CIRCLE") (cons 10 pt) (cons 40 r))))
        (if c (progn (if layer (entity:putdxf c 8 layer)) (setq res (cons c res))))
        (setq tx (entmakex (list '(0 . "LINE")
                                (cons 10 (list (- (car pt) r) (cadr pt) 0.0))
                                (cons 11 (list (+ (car pt) r) (cadr pt) 0.0)))))
        (if tx (progn (if layer (entity:putdxf tx 8 layer)) (setq res (cons tx res))))
        (setq tx (entity:make-text (if (and (listp text) (car text)) (car text) "A")
                                  (list (- (car pt) (* 0.3 r)) (+ (cadr pt) (* 0.25 r)) 0.0)
                                  (* 0.4 r) 0.0 0.8 0.0 "LB"))
        (if tx (progn (if layer (entity:putdxf tx 8 layer)) (setq res (cons tx res))))
        (setq tx (entity:make-text (if (and (listp text) (cadr text)) (cadr text) "")
                                  (list (- (car pt) (* 0.3 r)) (- (cadr pt) (* 0.15 r)) 0.0)
                                  (* 0.35 r) 0.0 0.8 0.0 "LB"))
        (if tx (progn (if layer (entity:putdxf tx 8 layer)) (setq res (cons tx res))))
        (if res (reverse res) nil))))
