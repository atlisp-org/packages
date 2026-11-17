;;; ============================================================
;;; at-edit/extend-both.lsp — 两端延伸（复现 SLdesign `sl-extend`）
;;; 对 LINE / ARC / 开放 LWPOLYLINE 的两端各延伸指定距离
;;; AI 入口：at-edit:ai-extend-both
;;; 命令：C:SL-EXTEND
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null point:mid) (require 'point:*))

(@:add-menu "迷你编辑" "两端延伸" "(at-edit:extend-both)")

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-edit:ext-ent (a)
  "内部：角度归一化到 0~2pi。"
  "Real"
  "(at-edit:ext-ent -0.5)"
  (while (< a 0.0) (setq a (+ a (* 2.0 pi))))
  (while (>= a (* 2.0 pi)) (setq a (- a (* 2.0 pi))))
  a)

(defun at-edit:ext-line (e dist / p1 p2 a)
  "内部：直线两端各延伸 dist，成功返回 T。"
  "T 或 nil"
  "(at-edit:ext-line (car (entsel)) 100)"
  (setq p1 (entity:getdxf e 10)
        p2 (entity:getdxf e 11))
  (if (and p1 p2 (> (distance p1 p2) 1e-9))
      (progn
        (setq a (angle p1 p2))
        (entity:putdxf e 10 (polar p1 (+ a pi) dist))
        (entity:putdxf e 11 (polar p2 a dist))
        t)
      nil))

(defun at-edit:ext-arc (e dist / c r a1 a2 d)
  "内部：圆弧两端按弧长 dist 延伸，成功返回 T。"
  "T 或 nil"
  "(at-edit:ext-arc (car (entsel)) 100)"
  (setq c (entity:getdxf e 10)
        r (entity:getdxf e 40)
        a1 (entity:getdxf e 50)
        a2 (entity:getdxf e 51))
  (if (and c (numberp r) (> r 1e-9) (numberp a1) (numberp a2))
      (progn
        (setq d (/ dist r))
        (entity:putdxf e 50 (at-edit:ext-ent (- a1 d)))
        (entity:putdxf e 51 (at-edit:ext-ent (+ a2 d)))
        t)
      nil))

(defun at-edit:ext-lwpl (e dist / d vs bs p0 p1 pn pm new0 newn cnt out ok)
  "内部：开放多段线首末段（直线段）两端延伸，成功返回 T。"
  "T 或 nil"
  "(at-edit:ext-lwpl (car (entsel)) 100)"
  (setq d (entget e))
  (if (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d)))))
      nil
      (progn
        (setq vs nil bs nil)
        (foreach x d
          (if (= 10 (car x)) (setq vs (append vs (list (cdr x)))))
          (if (= 42 (car x)) (setq bs (append bs (list (cdr x))))))
        (setq vs (vl-remove nil vs))
        (cond
          ((< (length vs) 2) nil)
          ((or (and (nth 0 bs) (/= 0.0 (nth 0 bs)))
               (and (nth (1- (length vs)) bs) (/= 0.0 (nth (1- (length vs)) bs))))
           (princ "\nat-edit: 两端延伸 - 首末段为弧段，已跳过")
           nil)
          (t
           (setq p0 (nth 0 vs)
                 p1 (nth 1 vs)
                 pn (nth (1- (length vs)) vs)
                 pm (nth (- (length vs) 2) vs)
                 new0 (polar p0 (angle p1 p0) dist)
                 newn (polar pn (angle pm pn) dist)
                 cnt 0
                 out nil)
           (foreach x d
             (if (= 10 (car x))
                 (progn
                   (setq cnt (1+ cnt))
                   (setq out (cons (cons 10
                                         (cond
                                           ((= cnt 1)
                                            (list (car new0) (cadr new0)))
                                           ((= cnt (length vs))
                                            (list (car newn) (cadr newn)))
                                           (t (cdr x))))
                                   out)))
                 (setq out (cons x out))))
           (setq ok (entmod (reverse out)))
           (if ok (progn (entupd e) t) nil))))))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-edit:ai-extend-both (ents dist / n e typ ok)
  "AI 入口：把直线/圆弧/开放多段线的两端各延伸 dist，返回处理个数。
  ents: 图元或选择集；dist: 延伸长度（图面单位，必须 > 0）。
  说明: 多段线只处理首末为直线段且未闭合的情形；圆不处理。
  示例: (at-edit:ai-extend-both (ssget) 100)"
  "Int 或 nil"
  "(at-edit:ai-extend-both (ssget) 100)"
  (cond
    ((or (null ents) (not (numberp dist)) (<= dist 0.0))
     (princ "at-edit: 两端延伸 - 需要图元与正的距离") nil)
    (t
     (setq n 0)
     (foreach e (at-edit:draft-ents ents)
       (setq typ (entity:getdxf e 0))
       (setq ok (cond
                  ((= typ "LINE") (at-edit:ext-line e dist))
                  ((= typ "ARC") (at-edit:ext-arc e dist))
                  ((= typ "LWPOLYLINE") (at-edit:ext-lwpl e dist))
                  (t nil)))
       (if ok (setq n (1+ n))))
     n)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-edit:extend-both (/ ss d n)
  "交互入口：选线与延伸距离，两端各延伸。"
  "Int 或 nil"
  "(at-edit:extend-both)"
  (setq d (getdist "\n两端延伸距离: "))
  (if (and d (> d 0.0))
      (progn
        (setq ss (ssget '((0 . "LINE,ARC,LWPOLYLINE"))))
        (setq n (at-edit:ai-extend-both ss d))
        (princ (strcat "\n已延伸 " (itoa n) " 个图元。"))
        n)))

(defun c:sl-extend () "命令入口：两端延伸。" (at-edit:extend-both) (princ))

(princ)
