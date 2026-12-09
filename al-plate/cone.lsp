;; cone.lsp — 圆台/圆锥展开图（复现 SLdesign 圆台展开）
;; 输入下半径 R1、上半径 R2、高 H，生成内外同心圆弧 + 两条母线的闭合多段线。
;; R2=0 为完整圆锥；R1=R2 退化为圆柱矩形展开。
(vl-load-com)

(defun al-plate:cone-unfold-params (r1 r2 h / l rho1 rho2 alpha)
  "计算圆台/圆锥展开参数。
R1>R2>0：返回 (l rho1 rho2 alpha)；R2=0：返回 (l rho 0 alpha)；
R1=R2：返回 (宽 高)。参数非法返回 nil。"
  "list 或 nil"
  "(al-plate:cone-unfold-params 100 50 100)"
  (if (or (not (numberp r1)) (not (numberp r2)) (not (numberp h))
          (<= r1 0.0) (< r2 0.0) (<= h 0.0) (> r2 r1))
      (progn
        (princ "\n参数非法：需 R1>0、R2>=0、H>0、R2<=R1。")
        nil)
      (cond
        ((equal r1 r2 1e-12)
         (list (* 2 pi r1) h))
        ((<= r2 1e-12)
         (setq l (sqrt (+ (* r1 r1) (* h h)))
               alpha (/ (* 2 pi r1) l))
         (list l l 0.0 alpha))
        (t
         (setq l (sqrt (+ (* (- r1 r2) (- r1 r2)) (* h h)))
               rho1 (/ (* l r1) (- r1 r2))
               rho2 (/ (* l r2) (- r1 r2))
               alpha (/ (* 2 pi (- r1 r2)) l))
         (list l rho1 rho2 alpha)))))

(defun al-plate:cone-arc-pts (cen r a1 a2 n / res i da)
  "生成圆弧上的 n+1 个点（含两端）。"
  "点表"
  "(al-plate:cone-arc-pts '(0 0) 10.0 0.0 pi 2)"
  (setq da (/ (- a2 a1) n) i 0 res nil)
  (while (<= i n)
    (setq res (append res
                      (list (list (+ (car cen) (* r (cos (+ a1 (* da i)))))
                                  (+ (cadr cen) (* r (sin (+ a1 (* da i)))))
                                  0.0))))
    (setq i (1+ i)))
  res)

(defun al-plate:cone-rot-pt (pt x y ang)
  "把局部坐标 (x y) 绕插入点 pt 旋转 ang 后返回三维点。"
  "三维点"
  "(al-plate:cone-rot-pt '(0 0) 10 0 0)"
  (list (+ (car pt) (- (* x (cos ang)) (* y (sin ang))))
        (+ (cadr pt) (+ (* x (sin ang)) (* y (cos ang))))
        0.0))

(defun al-plate:cone-repeat (n val / res)
  "把 val 重复 n 次组成列表。"
  "列表"
  "(al-plate:cone-repeat 3 1.0)"
  (setq res nil)
  (repeat n (setq res (cons val res)))
  res)

(defun al-plate:cone-layer (layer / lay)
  "取展开图图层：nil 用 A-展开线；不存在则创建。"
  "图层名"
  "(al-plate:cone-layer nil)"
  (setq lay (if layer layer "A-展开线"))
  (if (not (tblsearch "LAYER" lay))
      (layer:make lay nil nil nil))
  lay)

(defun al-plate:ai-cone-unfold (r1 r2 h pt ang layer
                               / pr l rho1 rho2 alpha nseg da bulge
                                 outer inner pts bulges e lay w)
  "AI 入口：生成圆台/圆锥展开图，返回闭合多段线 ename；参数非法返回 nil。
r1/r2: 下/上半径；h: 高；pt: 插入点；ang: 旋转角(弧度，nil=0)；layer: 图层(nil=A-展开线)。
示例: (al-plate:ai-cone-unfold 100 50 100 '(0 0) 0.0 nil)"
  "ename 或 nil"
  "(al-plate:ai-cone-unfold 100 50 100 '(0 0) 0.0 nil)"
  (setq pr (al-plate:cone-unfold-params r1 r2 h))
  (if (null pr)
      nil
      (progn
        (setq ang (if (numberp ang) ang 0.0)
              lay (al-plate:cone-layer layer)
              l (nth 0 pr)
              rho1 (nth 1 pr)
              rho2 (nth 2 pr)
              alpha (nth 3 pr))
        (command "_.UNDO" "Begin")
        (if (equal r1 r2 1e-12)
            ;; 圆柱：矩形展开
            (progn
              (setq w (nth 0 pr))
              (setq pts (list (al-plate:cone-rot-pt pt 0.0 0.0 ang)
                              (al-plate:cone-rot-pt pt w 0.0 ang)
                              (al-plate:cone-rot-pt pt w h ang)
                              (al-plate:cone-rot-pt pt 0.0 h ang)))
              (setq e (entity:make-lwpolyline pts nil 0 1 nil)))
            ;; 圆台/圆锥：扇形
            (progn
              (setq nseg (max 2 (fix (1+ (/ alpha (/ pi 2))))))
              (setq da (/ alpha nseg)
                    bulge (/ (sin (/ da 4.0)) (cos (/ da 4.0))))
              (setq outer (al-plate:cone-arc-pts pt rho1 ang (+ ang alpha) nseg))
              (if (<= r2 1e-12)
                  ;; 完整圆锥：圆心 + 外弧
                  (progn
                    (setq pts (cons (list (car pt) (cadr pt) 0.0) outer))
                    (setq bulges (cons 0.0
                                       (append (al-plate:cone-repeat nseg bulge)
                                               (list 0.0)))))
                  ;; 圆台：外弧 + 内弧（反向）
                  (progn
                    (setq inner (al-plate:cone-arc-pts pt rho2 (+ ang alpha) ang nseg))
                    (setq pts (append outer inner))
                    (setq bulges (append
                                   (al-plate:cone-repeat nseg bulge)
                                   (list 0.0)
                                   (al-plate:cone-repeat nseg (- bulge))
                                   (list 0.0)))))
              (setq e (entity:make-lwpolyline pts bulges 0 1 nil))))
        (if e
            (progn
              (entity:putdxf e 8 lay)
              (entity:putdxf e 62 256)
              (command "_.UNDO" "End")
              (princ (strcat "\n圆台展开已生成，图层 " lay "。"))
              e)
            (progn
              (command "_.UNDO" "End")
              (princ "\n展开图创建失败。")
              nil)))))

(defun al-plate:cone-unfold (/ r1 r2 h pt ang layer)
  "交互入口：输入下/上半径与高，插入圆台/圆锥展开图。"
  "ename 或 nil"
  "(al-plate:cone-unfold)"
  (@:prompt "圆台/圆锥展开：输入下半径、上半径、高，点取插入点。")
  (setq r1 (getreal "\n下半径 R1: "))
  (setq r2 (getreal "\n上半径 R2（圆锥输入 0）: "))
  (setq h (getreal "\n高 H: "))
  (if (and r1 r2 h)
      (progn
        (setq pt (getpoint "\n插入点: "))
        (if pt
            (progn
              (setq ang (getreal "\n旋转角(度，回车 0): "))
              (setq ang (if (numberp ang) (* pi (/ ang 180.0)) 0.0))
              (setq layer (getstring "\n图层 <A-展开线>: "))
              (if (= layer "") (setq layer nil))
              (al-plate:ai-cone-unfold r1 r2 h pt ang layer))
            nil))
      (progn (princ "\n参数不完整。") nil)))

(defun c:cone ()
  "命令入口：圆台/圆锥展开图。"
  (al-plate:cone-unfold)
  (princ))
