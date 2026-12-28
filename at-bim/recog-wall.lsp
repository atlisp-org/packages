;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / recog.lsp — M2-1 由双线识别墙
;; 从成对平行线识别墙中心线与厚度，批量生成 3D 墙。只做"直线对"，
;; 输入可为 ename 列表或选择集；弧段/多段线仍留待后续增量（PLAN 已标注）。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:line-info (en / p1 p2 dx dy len)
  "取直线信息：(起点 终点 角度 长度 单位方向)；非 LINE 返回 nil。"
  "list 或 nil"
  "示例: (at-bim:line-info (car (entsel)))"
  (if (equal (cdr (assoc 0 (entget en))) "LINE")
      (progn
        (setq p1 (cdr (assoc 10 (entget en)))
              p2 (cdr (assoc 11 (entget en))))
        (setq dx (- (car p2) (car p1))
              dy (- (cadr p2) (cadr p1))
              len (sqrt (+ (* dx dx) (* dy dy))))
        (if (< len 1e-6)
            nil
            (list (list (car p1) (cadr p1))
                  (list (car p2) (cadr p2))
                  (atan dy dx) len
                  (list (/ dx len) (/ dy len)))))
      nil))

(defun at-bim:angle-diff (a b / d)
  "两个角度的最小差（弧度，0..pi/2 归一）。"
  "实数"
  "示例: (at-bim:angle-diff 0.0 0.01)"
  (setq d (abs (- a b)))
  (while (> d pi) (setq d (- d pi)))
  (if (> d (/ pi 2.0)) (setq d (- pi d)))
  d)

(defun at-bim:line-overlap (a b / d tb1 tb2 lo hi lenb)
  "两平行线沿 a 方向的投影重叠比例（0..1）。"
  "实数"
  "示例: (at-bim:line-overlap l1 l2)"
  (setq d (nth 4 a))
  (setq tb1 (+ (* (- (car (car b)) (car (car a))) (car d))
               (* (- (cadr (car b)) (cadr (car a))) (cadr d))))
  (setq tb2 (+ (* (- (car (cadr b)) (car (car a))) (car d))
               (* (- (cadr (cadr b)) (cadr (car a))) (cadr d))))
  (setq lo (max 0.0 (min tb1 tb2)))
  (setq hi (min (nth 3 a) (max tb1 tb2)))
  (setq lenb (abs (- tb2 tb1)))
  (if (or (<= hi lo) (< lenb 1e-6))
      0.0
      (/ (- hi lo) (min (nth 3 a) lenb))))

(defun at-bim:line-pair-p (a b maxw / ang dist n mid ov)
  "判断两条线是否构成一对双线墙：角度相同、间距在 (1,maxw]、重叠够多。"
  "T / nil"
  "示例: (at-bim:line-pair-p l1 l2 600.0)"
  (setq ang (at-bim:angle-diff (nth 2 a) (nth 2 b)))
  (if (> ang 0.0175)
      nil
      (progn
        (setq n (list (- (cadr (nth 4 a))) (car (nth 4 a))))
        (setq dist (abs (+ (* (- (car (car b)) (car (car a))) (car n))
                           (* (- (cadr (car b)) (cadr (car a))) (cadr n)))))
        (setq ov (at-bim:line-overlap a b))
        (and (> dist 1.0) (<= dist maxw) (> ov 0.5)))))

(defun at-bim:pair-wall (a b h z opts / n d tb1 lo hi dir p1 p2)
  "由一对平行线生成一面墙（取两条线的公共重叠段作中心线），返回 ename 或 nil。"
  "ename 或 nil"
  "示例: (at-bim:pair-wall l1 l2 3000.0 0.0 nil)"
  (setq dir (nth 4 a))
  (setq n (list (- (cadr dir)) (car dir)))
  (setq d (+ (* (- (car (car b)) (car (car a))) (car n))
             (* (- (cadr (car b)) (cadr (car a))) (cadr n))))
  (setq tb1 (+ (* (- (car (car b)) (car (car a))) (car dir))
               (* (- (cadr (car b)) (cadr (car a))) (cadr dir))))
  (setq tb2 (+ (* (- (car (cadr b)) (car (car a))) (car dir))
               (* (- (cadr (cadr b)) (cadr (car a))) (cadr dir))))
  (setq lo (max 0.0 (min tb1 tb2)))
  (setq hi (min (nth 3 a) (max tb1 tb2)))
  (if (or (<= hi lo) (< (abs d) 1.0))
      nil
      (progn
        (setq p1 (at-bim:pt-add2 (car a) lo dir (/ d 2.0) n)
              p2 (at-bim:pt-add2 (car a) hi dir (/ d 2.0) n))
        (at-bim:ai-wall (list p1 p2) (abs d) h z opts))))

(defun at-bim:ai-wall-from-lines (ents h z opts / infos used i j a b n made)
  "AI 入口：从成对平行线批量生成 3D 墙，返回生成的 ename 列表。
ents: LINE 的 ename 列表或选择集；h: 墙高；z: 底标高；opts 同 ai-wall。"
  "ename 列表"
  "示例: (at-bim:ai-wall-from-lines (ssget) 3000.0 0.0 nil)"
  (setq infos nil)
  (foreach e (at-bim:ss-to-list ents)
    (setq a (at-bim:line-info e))
    (if a (setq infos (append infos (list (cons e a))))))
  (setq n (length infos)
        used nil
        made nil
        i 0)
  (while (< i n)
    (if (member (car (nth i infos)) used)
        (setq i (1+ i))
        (progn
          (setq j (1+ i)
                b nil)
          (while (and (< j n) (null b))
            (if (and (not (member (car (nth j infos)) used))
                     (at-bim:line-pair-p (cdr (nth i infos)) (cdr (nth j infos)) 600.0))
                (setq b j))
            (setq j (1+ j)))
          (if b
              (progn
                (setq a (at-bim:pair-wall (cdr (nth i infos)) (cdr (nth b infos))
                                          h z opts))
                (if a
                    (progn
                      (if (null (assoc "MATERIAL" opts))
                          (at-bim:apply-layer-material
                           a (cdr (assoc 8 (entget (car (nth i infos)))))))
                      (setq made (append made (list a)))))
                (setq used (append used (list (car (nth i infos))
                                              (car (nth b infos))))))
              (setq used (append used (list (car (nth i infos))))))
          (setq i (1+ i)))))
  (princ (strcat "\n双线识别：生成 " (itoa (length made)) " 面墙。"))
  made)

(defun at-bim:line-dist (a b / n)
  "两平行线间垂距。"
  "实数"
  "示例: (at-bim:line-dist l1 l2)"
  (setq n (list (- (cadr (nth 4 a))) (car (nth 4 a))))
  (abs (+ (* (- (car (car b)) (car (car a))) (car n))
          (* (- (cadr (car b)) (cadr (car a))) (cadr n)))))

(defun at-bim:wall-from-lines-ui (/ ss h z)
  "交互：框选双线墙，批量识别为 3D 墙。"
  "nil"
  "示例: (at-bim:wall-from-lines-ui)"
  (@:help '("框选双线墙（成对平行线），按墙高批量生成三维墙"))
  (if (null pickset:to-list) (require 'pickset:*))
  (setq ss (ssget '((0 . "LINE"))))
  (if (null ss)
      (princ "\n未选择线条。")
      (progn
        (setq h (getdist "\n墙高<3000>:"))
        (if (null h) (setq h 3000.0))
        (setq z (at-bim:level-elev (at-bim:default-level)))
        (if (null z) (setq z 0.0))
        (at-bim:ai-wall-from-lines (pickset:to-list ss) h z nil)))
  (princ))

(princ)

(@:add-menu "BIM" "双线识别墙" "(at-bim:wall-from-lines-ui)")
(princ)
