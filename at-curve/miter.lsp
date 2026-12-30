;; 45 度二维斜接：两条直线或多段线直段在交点处生成对称斜接缝。
;; 这是二维工程图斜接，不涉及三维钣金展开或激光切割路径。

(@:define-config '@curve:miter-leg 100.0 "45°斜接的默认退距")
(@:define-config '@curve:miter-tol 0.01 "批量斜接时判定交点落在直段上的容差")

(defun at-curve::angle2d (p1 p2)
  "返回两点连线在 XY 平面上的角度（弧度）。
示例: (at-curve::angle2d '(0.0 0.0) '(1.0 0.0))"
  (angle (point:2d->3d p1) (point:2d->3d p2)))

(defun at-curve::deg (rad)
  "把弧度转换为保留三位小数的角度文本。
示例: (at-curve::deg (/ pi 2.0))"
  (rtos (/ (* rad 180.0) pi) 2 3))

(defun at-curve::lw-vertices (ent / item cur res)
  "读取 LWPOLYLINE 的顶点及凸度。
返回表，每项为 (二维点 . 凸度)，无凸度时凸度为 nil。
示例: (at-curve::lw-vertices (car (entsel)))"
  (foreach item (entget ent)
    (cond
      ((= 10 (car item))
       (if cur (setq res (cons cur res)))
       (setq cur (cons (point:3d->2d (cdr item)) nil)))
      ((and cur (= 42 (car item)))
       (setq cur (cons (car cur) (cdr item))))))
  (if cur (setq res (cons cur res)))
  (reverse res))

(defun at-curve::segments (ent / typ elst verts n closed res i v1 v2 b)
  "返回图元的直线段表，每段为 (起点 终点 起点索引 终点索引)。
LINE 的索引为 nil；LWPOLYLINE 只返回凸度为 0 的直段。
示例: (at-curve::segments (car (entsel)))"
  (setq typ (entity:getdxf ent 0))
  (cond
    ((= typ "LINE")
     (list (list (point:3d->2d (entity:getdxf ent 10))
                 (point:3d->2d (entity:getdxf ent 11))
                 nil nil)))
    ((= typ "LWPOLYLINE")
     (setq elst (entget ent)
           verts (at-curve::lw-vertices ent)
           n (length verts)
           closed (if (cdr (assoc 70 elst))
                    (= 1 (logand 1 (cdr (assoc 70 elst)))))
           i 0)
     (while (< i (1- n))
       (setq v1 (nth i verts) v2 (nth (1+ i) verts))
       (setq b (cdr v1))
       (if (or (null b) (equal b 0.0 1e-12))
           (setq res (cons (list (car v1) (car v2) i (1+ i)) res)))
       (setq i (1+ i)))
     (if (and closed (> n 1))
         (progn
           (setq v1 (nth (1- n) verts) v2 (car verts))
           (setq b (cdr v1))
           (if (and (or (null b) (equal b 0.0 1e-12))
                    (> (distance (car v1) (car v2)) 1e-9))
               (setq res (cons (list (car v1) (car v2) (1- n) 0) res)))))
     (reverse res))
    (t nil)))

(defun at-curve::pt-seg-dist (pt p1 p2 / vx vy wx wy dd tt)
  "返回点到直线段的最近距离。
示例: (at-curve::pt-seg-dist '(0.0 0.0) '(1.0 0.0) '(1.0 1.0))"
  (setq vx (- (car p2) (car p1))
        vy (- (cadr p2) (cadr p1))
        wx (- (car pt) (car p1))
        wy (- (cadr pt) (cadr p1))
        dd (+ (* vx vx) (* vy vy)))
  (if (< dd 1e-12)
      (distance pt p1)
      (progn
        (setq tt (/ (+ (* wx vx) (* wy vy)) dd))
        (if (< tt 0.0) (setq tt 0.0))
        (if (> tt 1.0) (setq tt 1.0))
        (distance pt
                  (list (+ (car p1) (* tt vx))
                        (+ (cadr p1) (* tt vy)))))))

(defun at-curve::best-intersection (segs1 segs2 / best best-score s1 s2 p dd)
  "取两组直段中支撑线交点最贴近两段的一对。
返回 (段1 段2 交点 距离和)，平行或无直段时返回 nil。
示例: (at-curve::best-intersection segs1 segs2)"
  (foreach s1 segs1
    (foreach s2 segs2
      (setq p (inters (car s1) (cadr s1) (car s2) (cadr s2) nil))
      (if p
          (progn
            (setq dd (+ (at-curve::pt-seg-dist p (car s1) (cadr s1))
                        (at-curve::pt-seg-dist p (car s2) (cadr s2))))
            (if (or (null best) (< dd best-score))
                (setq best (list s1 s2 p dd) best-score dd))))))
  best)

(defun at-curve::near-info (seg p / a b da db)
  "返回直段上距交点较近的端点和指向远端的角度。
返回 (近端点 方向角)；seg 为 (起点 终点 起点索引 终点索引)。
示例: (at-curve::near-info seg pt)"
  (setq a (car seg) b (cadr seg)
        da (distance a p) db (distance b p))
  (if (>= da db)
      (list b (at-curve::angle2d p a))
      (list a (at-curve::angle2d p b))))

(defun at-curve::near-index (seg p)
  "返回直段上距交点较近端点的多段线顶点索引。
示例: (at-curve::near-index seg pt)"
  (if (<= (distance (car seg) p) (distance (cadr seg) p))
      (caddr seg)
      (cadddr seg)))

(defun at-curve::put-lw-vertex (ent idx pt / elst res i item)
  "用 entmod 更新 LWPOLYLINE 第 idx 个顶点的坐标。
成功返回图元名，索引无效时返回 nil。
示例: (at-curve::put-lw-vertex en 0 '(100.0 0.0))"
  (if (and idx (>= idx 0))
      (progn
        (setq elst (entget ent) res nil i 0)
        (foreach item elst
          (if (= 10 (car item))
              (progn
                (if (= i idx)
                    (setq res (cons (cons 10 (point:3d->2d pt)) res))
                    (setq res (cons item res)))
                (setq i (1+ i)))
              (setq res (cons item res))))
        (if (< idx i)
            (progn
              (entmod (reverse res))
              (entupd ent)
              ent)))))

(defun at-curve::trim-entity (ent seg p q / typ idx)
  "把 LINE 或 LWPOLYLINE 的较近端裁剪到退点 q。
成功返回图元名，失败返回 nil。
示例: (at-curve::trim-entity en seg pt q)"
  (setq typ (entity:getdxf ent 0))
  (cond
    ((= typ "LINE")
     (if (<= (distance (point:3d->2d (entity:getdxf ent 10)) p)
             (distance (point:3d->2d (entity:getdxf ent 11)) p))
         (entity:putdxf ent 10 (point:2d->3d q))
         (entity:putdxf ent 11 (point:2d->3d q)))
     ent)
    ((= typ "LWPOLYLINE")
     (setq idx (at-curve::near-index seg p))
     (at-curve::put-lw-vertex ent idx q))
    (t nil)))

(defun at-curve:ai-miter (e1 e2 leg mode / segs1 segs2 info seg1 seg2 p near1 near2
                          a1 a2 ang q1 q2 seam mode-str)
  "AI 调用入口：在两条直线或多段线直段的交点处生成对称斜接缝。
e1 e2 为 LINE/LWPOLYLINE 图元名；leg 为两边从交点退让的距离；
mode 为 \"cut\" 时裁剪原线并画接缝，为 \"mark\" 时只画接缝。
二维工程图斜接，不是三维钣金展开。"
  "接缝线图元名，失败返回 nil。"
  "示例: (at-curve:ai-miter (ssname (ssget \"X\" '((0 . \"LINE\"))) 0) (ssname (ssget \"X\" '((0 . \"LINE\"))) 1) 100.0 \"cut\")"
  (cond
    ((or (null e1) (null e2) (equal e1 e2))
     (princ "\n斜接需要两个不同的图元。")
     nil)
    ((or (null leg) (not (numberp leg)) (<= leg 0.0))
     (princ "\n斜接退距必须是正数。")
     nil)
    (t
     (setq segs1 (at-curve::segments e1)
           segs2 (at-curve::segments e2)
           info (at-curve::best-intersection segs1 segs2))
     (if (null info)
         (progn
           (princ "\n两线平行、重合或没有可用直段，无法斜接。")
           nil)
         (progn
           (setq seg1 (car info) seg2 (cadr info) p (caddr info)
                 near1 (at-curve::near-info seg1 p)
                 near2 (at-curve::near-info seg2 p)
                 a1 (cadr near1) a2 (cadr near2)
                 ang (abs (- a1 a2)))
           (if (> ang pi) (setq ang (- (* 2.0 pi) ang)))
           (if (or (< ang 1e-9) (> ang (- pi 1e-9)))
               (progn
                 (princ "\n两线共线，无法形成斜接角。")
                 nil)
               (progn
                 (setq q1 (point:3d->2d
                           (polar (point:2d->3d p) (cadr near1) leg))
                       q2 (point:3d->2d
                           (polar (point:2d->3d p) (cadr near2) leg)))
                 (setq mode-str (strcase (if mode mode "cut")))
                 (if (/= mode-str "MARK") (setq mode-str "CUT"))
                 (setq seam (entity:make-line
                             (point:2d->3d q1) (point:2d->3d q2)))
                 (if seam
                     (progn
                       (entity:putdxf seam 8 (entity:getdxf e1 8))
                       (if (= mode-str "CUT")
                           (progn
                             (at-curve::trim-entity e1 seg1 p q1)
                             (at-curve::trim-entity e2 seg2 p q2)))
                       (if (equal ang (/ pi 2.0) 1e-6)
                           (princ (strcat "\n夹角 " (at-curve::deg ang)
                                          "°，按 45° 斜接。"))
                           (princ
                            (strcat "\n夹角 " (at-curve::deg ang)
                                    "°，沿角平分线斜接，接缝与两边各成 "
                                    (at-curve::deg (* 0.5 (- pi ang))) "°。")))))
                 seam)))))))

(defun at-curve::miter-pairs (ents tol / i j e1 e2 segs1 segs2 info cands used res)
  "按实际相交关系把图元配对，返回 (图元1 图元2) 表。
tol 为交点偏离直段的最大距离；每个图元只参与一对。
示例: (at-curve::miter-pairs ents 0.01)"
  (if (null tol) (setq tol 0.01))
  (setq i 0)
  (while (< i (1- (length ents)))
    (setq e1 (nth i ents))
    (setq segs1 (at-curve::segments e1))
    (setq j (1+ i))
    (while (< j (length ents))
      (setq e2 (nth j ents))
      (setq segs2 (at-curve::segments e2))
      (setq info (at-curve::best-intersection segs1 segs2))
      (if (and info (<= (cadddr info) (* 2.0 tol)))
          (setq cands (cons (list (cadddr info) e1 e2) cands)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (setq cands (vl-sort cands (function (lambda (a b) (< (car a) (car b))))))
  (foreach cand cands
    (setq e1 (cadr cand) e2 (caddr cand))
    (if (and (not (member e1 used)) (not (member e2 used)))
        (setq res (cons (list e1 e2) res)
              used (cons e1 (cons e2 used)))))
  (reverse res))

(defun at-curve:miter (/ leg mode ss ents pairs cnt pair)
  "交互入口：在两条直线或多段线直段的交点处生成 45° 二维斜接。
选择两条时直接处理；选择更多时按交点自动配对批量处理。
示例: 菜单「曲线工具 → 45° 斜接」或 (at-curve:miter)。"
  (@::prompt '("在两条直线/多段线直段的交点处生成 45° 斜接。"))
  (setq leg (getdist (strcat "\n" (@:speak "输入斜接退距") " <"
                             (rtos (@:get-config '@curve:miter-leg) 2 3)
                             ">: ")))
  (if leg
      (@:set-config '@curve:miter-leg leg)
      (setq leg (@:get-config '@curve:miter-leg)))
  (initget "Cut Mark")
  (setq mode (getkword (strcat "\n" (@:speak "模式")
                               " [裁剪(Cut)/标记(Mark)] <Cut>: ")))
  (if (null mode) (setq mode "Cut"))
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE"))))
  (if ss
      (progn
        (setq ents (pickset:to-list ss) cnt 0)
        (cond
          ((= 2 (length ents))
           (command "_.UNDO" "Begin")
           (if (at-curve:ai-miter (car ents) (cadr ents) leg mode)
               (setq cnt 1))
           (command "_.UNDO" "End"))
          ((> (length ents) 2)
           (setq pairs (at-curve::miter-pairs
                        ents (@:get-config '@curve:miter-tol)))
           (if pairs
               (progn
                 (command "_.UNDO" "Begin")
                 (foreach pair pairs
                   (if (at-curve:ai-miter (car pair) (cadr pair) leg mode)
                       (setq cnt (1+ cnt))))
                 (command "_.UNDO" "End"))
               (princ "\n未找到相交的直线对。")))
          (t
           (princ "\n请至少选择两条直线或多段线。")))
        (if (> cnt 0)
            (princ (strcat "\n共生成 " (itoa cnt) " 条斜接缝。")))))
  (princ))
