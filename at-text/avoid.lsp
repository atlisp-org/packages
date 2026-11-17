;;; ============================================================
;;; at-text/avoid.lsp — 文字避让（复现 SLdesign `wzbr` 的方向/间距选项）
;;; AI 入口：@text:ai-text-avoid / @text:ai-overlap-list
;;; 命令：C:TXT-AVOID
;;; ============================================================
(vl-load-com)
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menu "文本" "文字避让(方向)" "(@text:text-avoid)")

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun @text:avoid-ents (ents / res e typ)
  "内部：取文字类图元（TEXT/MTEXT）。"
  "ename 列表"
  "(@text:avoid-ents (ssget))"
  (setq res nil)
  (foreach e (cond ((null ents) (pickset:to-list (ssget "_X" '((0 . "TEXT,MTEXT")))))
                   ((eq 'pickset (type ents)) (pickset:to-list ents))
                   ((p:enamep ents) (list ents))
                   ((listp ents) (vl-remove-if-not 'p:enamep ents)))
    (setq typ (entity:getdxf e 0))
    (if (member typ '("TEXT" "MTEXT")) (setq res (cons e res))))
  (reverse res))

(defun @text:avoid-box (e / b)
  "内部：文字包围盒（左下、右上），失败返回 nil。"
  "两点表或 nil"
  "(@text:avoid-box (car (entsel)))"
  (setq b (vl-catch-all-apply 'entity:getbox (list e 0.0)))
  (if (or (vl-catch-all-error-p b) (null b)) nil b))

(defun @text:boxes-overlap (b1 b2 gap / x1 y1 x2 y2 x3 y3 x4 y4)
  "内部：两个包围盒是否重叠（各向外扩 gap/2）。"
  "T 或 nil"
  "(@text:boxes-overlap b1 b2 100)"
  (setq x1 (- (car (car b1)) (/ gap 2.0))
        y1 (- (cadr (car b1)) (/ gap 2.0))
        x2 (+ (car (cadr b1)) (/ gap 2.0))
        y2 (+ (cadr (cadr b1)) (/ gap 2.0))
        x3 (- (car (car b2)) (/ gap 2.0))
        y3 (- (cadr (car b2)) (/ gap 2.0))
        x4 (+ (car (cadr b2)) (/ gap 2.0))
        y4 (+ (cadr (cadr b2)) (/ gap 2.0)))
  (and (< x1 x4) (> x2 x3) (< y1 y4) (> y2 y3)))

(defun @text:move-ent (e dx dy / obj r)
  "内部：平移图元（vla-move）。"
  "T 或 nil"
  "(@text:move-ent (car (entsel)) 100 0)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq r (vl-catch-all-apply
                 'vla-move
                 (list obj (vlax-3d-point '(0.0 0.0 0.0))
                       (vlax-3d-point (list (* 1.0 dx) (* 1.0 dy) 0.0)))))
        (if (vl-catch-all-error-p r) nil t))))

(defun @text:overlap-pair-info (b1 b2 / ox oy)
  "内部：两盒的重叠尺寸 (ox oy)。"
  "列表 (ox oy)"
  "(@text:overlap-pair-info b1 b2)"
  (setq ox (- (min (car (cadr b1)) (car (cadr b2)))
              (max (car (car b1)) (car (car b2))))
        oy (- (min (cadr (cadr b1)) (cadr (cadr b2)))
              (max (cadr (car b1)) (cadr (car b2)))))
  (list ox oy))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun @text:ai-overlap-list (ents gap / lst i j b1 b2 res)
  "AI 入口：列出互相重叠的文字对，返回 ((图元1 图元2) ...)。
  ents: 文字或选择集（nil 取全图文字）；gap: 判定间隙（nil 取 0）。
  示例: (@text:ai-overlap-list (ssget) 0.0)"
  "列表"
  "(@text:ai-overlap-list (ssget) 0)"
  (setq lst (@text:avoid-ents ents)
        gap (if (numberp gap) gap 0.0)
        i 0
        res nil)
  (while (< i (length lst))
    (setq j (1+ i))
    (while (< j (length lst))
      (setq b1 (@text:avoid-box (nth i lst))
            b2 (@text:avoid-box (nth j lst)))
      (if (and b1 b2 (@text:boxes-overlap b1 b2 gap))
          (setq res (cons (list (nth i lst) (nth j lst)) res)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (reverse res))

(defun @text:ai-text-avoid (ents dir gap maxpass
                            / lst moved total i j b1 b2 info dx dy d
                            pass)
  "AI 入口：按方向把重叠文字错开，返回被移动过的文字个数。
  ents: 文字或选择集（nil 取全图文字）；
  dir: \"right\" 向右(缺省) / \"left\" 向左 / \"up\" 向上 / \"down\" 向下 /
       \"auto\" 自动（取位移较小的方向：优先上下，其次左右）；
  gap: 错开后的最小间隙（图面单位，nil 取 0）；
  maxpass: 最大迭代轮数（nil 取 10）。
  示例: (@text:ai-text-avoid (ssget) \"down\" 100 10)"
  "Int"
  "(@text:ai-text-avoid (ssget) \"down\" 100 10)"
  (setq lst (@text:avoid-ents ents)
        dir (strcase (if (eq 'str (type dir)) dir "RIGHT"))
        gap (if (numberp gap) gap 0.0)
        maxpass (if (and (numberp maxpass) (> maxpass 0)) (fix maxpass) 10)
        moved nil
        pass 0)
  (if (< (length lst) 2)
      (progn (princ "@text: 文字避让 - 至少需要两个文字") nil)
      (progn
        (while (< pass maxpass)
          (setq pass (1+ pass)
                total 0
                i 0)
          (while (< i (length lst))
            (setq j (1+ i))
            (while (< j (length lst))
              (setq b1 (@text:avoid-box (nth i lst))
                    b2 (@text:avoid-box (nth j lst)))
              (if (and b1 b2 (@text:boxes-overlap b1 b2 gap))
                  (progn
                    (setq info (@text:overlap-pair-info b1 b2))
                    (cond
                      ((= dir "LEFT") (setq dx (- (+ (car info) gap)) dy 0.0))
                      ((= dir "UP") (setq dx 0.0 dy (+ (cadr info) gap)))
                      ((= dir "DOWN") (setq dx 0.0 dy (- (+ (cadr info) gap))))
                      ((= dir "AUTO")
                       (if (<= (cadr info) (car info))
                           (setq dx 0.0 dy (- (+ (cadr info) gap)))
                           (setq dx (+ (car info) gap) dy 0.0)))
                      (t (setq dx (+ (car info) gap) dy 0.0)))
                    (if (@text:move-ent (nth j lst) dx dy)
                        (progn
                          (setq total (1+ total))
                          (if (not (member (nth j lst) moved))
                              (setq moved (cons (nth j lst) moved)))))))
              (setq j (1+ j)))
            (setq i (1+ i)))
          (if (= total 0) (setq pass maxpass)))
        (setq d (length moved))
        (princ (strcat "\nat-text: 文字避让完成，移动 " (itoa d) " 个文字。"))
        d)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun @text:text-avoid (/ ss dir gap k)
  "交互入口：选文字后选择避让方向与间隙，自动错开重叠文字。"
  "Int 或 nil"
  "(@text:text-avoid)"
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if ss
      (progn
        (setq k (getstring "\n方向 [右(R)/左(L)/上(U)/下(D)/自动(A)] <R>: "))
        (setq dir (cond ((= (strcase k) "L") "left")
                        ((= (strcase k) "U") "up")
                        ((= (strcase k) "D") "down")
                        ((= (strcase k) "A") "auto")
                        (t "right")))
        (setq gap (getdist "\n最小间隙 <0>: "))
        (@text:ai-text-avoid ss dir gap 10))))

(defun c:txt-avoid () "命令入口：文字避让。" (@text:text-avoid) (princ))

(princ)
