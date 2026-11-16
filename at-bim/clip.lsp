;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / clip.lsp — M4-2 显示范围框（剖切盒）
;; ZWCAD 24.1s 实测没有 SECTIONPLANE / VIEWBASE（getcname 返回 nil），
;; 所以这里不做"活动剖切"，改为「只显示与长方体相交的构件 + 画范围线框」，
;; 效果上就是常用的"只看这一块"。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "显示范围框" "(at-bim:clip-box-ui)")
(@:add-menu "BIM" "显示全部" "(at-bim:ai-clip-reset)")
(@:add-menu "BIM" "清除范围框" "(at-bim:clip-clear)")

(defun at-bim:clip-line (p q layer color)
  "画一条范围线框边。"
  "ename 或 nil"
  "示例: (at-bim:clip-line '(0 0 0) '(1 0 0) \"BIM-CLIP\" 8)"
  (entmakex (list '(0 . "LINE") (cons 8 layer) (cons 62 color)
                  (cons 10 p) (cons 11 q))))

(defun at-bim:clip-draw-box (x0 y0 z0 x1 y1 z1 / c)
  "画长方体线框（12 条边）。"
  "边数"
  "示例: (at-bim:clip-draw-box 0 0 0 1000 1000 3000)"
  (setq c (list (list x0 y0 z0) (list x1 y0 z0) (list x1 y1 z0) (list x0 y1 z0)
                (list x0 y0 z1) (list x1 y0 z1) (list x1 y1 z1) (list x0 y1 z1)))
  (at-bim:clip-line (nth 0 c) (nth 1 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 1 c) (nth 2 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 2 c) (nth 3 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 3 c) (nth 0 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 4 c) (nth 5 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 5 c) (nth 6 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 6 c) (nth 7 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 7 c) (nth 4 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 0 c) (nth 4 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 1 c) (nth 5 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 2 c) (nth 6 c) "BIM-CLIP" 8)
  (at-bim:clip-line (nth 3 c) (nth 7 c) "BIM-CLIP" 8))

(defun at-bim:ai-clip-box (p1 p2 z0 z1 / x0 y0 x1 y1 n b vis)
  "AI 入口：只显示与长方体相交的 BIM 构件，并画范围线框；返回可见构件数。
p1/p2 为平面两角点；z0/z1 为标高范围（mm）。"
  "整数"
  "示例: (at-bim:ai-clip-box '(0 0) '(6000 4000) 0.0 3000.0)"
  (setq x0 (min (car p1) (car p2))
        x1 (max (car p1) (car p2))
        y0 (min (cadr p1) (cadr p2))
        y1 (max (cadr p1) (cadr p2)))
  (if (> z0 z1) (setq n z0 z0 z1 z1 n))
  (at-bim:ensure-layer "BIM-CLIP" 8)
  (at-bim:clip-draw-box x0 y0 z0 x1 y1 z1)
  (setq vis 0)
  (foreach e (at-bim:elems nil)
    (setq b (at-bim:elem-bbox (at-bim:get-data e)))
    (if b
        (if (and (< (nth 0 b) x1) (> (nth 3 b) x0)
                 (< (nth 1 b) y1) (> (nth 4 b) y0)
                 (< (nth 2 b) z1) (> (nth 5 b) z0))
            (progn (at-bim:set-visible e T) (setq vis (1+ vis)))
            (at-bim:set-visible e nil))))
  (princ (strcat "\n范围框内构件：" (itoa vis) " 个。"))
  vis)

(defun at-bim:ai-clip-reset (/ n)
  "AI 入口：显示全部 BIM 构件，返回数量。"
  "整数"
  "示例: (at-bim:ai-clip-reset)"
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (at-bim:set-visible e T)
    (setq n (1+ n)))
  (princ (strcat "\n已显示全部：" (itoa n) " 个构件。"))
  n)

(defun at-bim:clip-clear (/ ss i n)
  "清除图上的范围线框。"
  "整数"
  "示例: (at-bim:clip-clear)"
  (setq ss (ssget "X" '((8 . "BIM-CLIP"))) n 0)
  (if ss
      (progn
        (setq i 0)
        (repeat (sslength ss)
          (entdel (ssname ss i))
          (setq i (1+ i) n (1+ n)))))
  (princ (strcat "\n已删除 " (itoa n) " 条范围线。"))
  n)

(defun at-bim:clip-box-ui (/ p1 p2 z0 z1 z)
  "交互：框选范围生成显示盒。"
  "nil"
  "示例: (at-bim:clip-box-ui)"
  (@:help '("显示范围框：框选平面范围，再输入标高范围"))
  (setq p1 (getpoint "\n范围第一角点:"))
  (if p1
      (progn
        (setq p2 (getpoint (trans p1 1 0) "\n范围对角点:"))
        (if p2
            (progn
              (setq p1 (trans p1 1 0)
                    p2 (trans p2 1 0))
              (setq z (at-bim:level-z))
              (setq z0 (getdist (strcat "\n底标高<" (rtos z 2 0) ">:")))
              (if (null z0) (setq z0 z))
              (setq z1 (getdist (strcat "\n顶标高<" (rtos (+ z 3000.0) 2 0) ">:")))
              (if (null z1) (setq z1 (+ z 3000.0)))
              (at-bim:ai-clip-box p1 p2 z0 z1)))))
  (princ))

(princ)
