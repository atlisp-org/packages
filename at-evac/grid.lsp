;;; ============================================================
;;; at-evac/grid.lsp — E4 网格/元胞自动机基础
;;; 栅格化可步行区域、障碍物、出口距离场（chamfer 近似欧氏距离）。
;;; 网格用二维行表存储；规模受 @evac:grid-max-cells 限制。
;;; ============================================================
(vl-load-com)

(defun at-evac:poly-points (e / ed typ pts pair)
  "取闭合边界/障碍物的顶点（LWPOLYLINE/LINE）。"
  "点表或 nil"
  "(at-evac:poly-points (car (entsel)))"
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LWPOLYLINE")
     (foreach pair ed
       (if (= (car pair) 10) (setq pts (cons (cdr pair) pts))))
     (reverse pts))
    ((= typ "LINE")
     (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))))
    (t nil)))

(defun at-evac:pt-in-poly (pt poly / x y n i j xi yi xj yj inside)
  "射线法判断点是否在闭合多边形内。"
  "T 或 nil"
  "(at-evac:pt-in-poly '(1 1) poly)"
  (setq x (car pt) y (cadr pt) n (length poly) inside nil
        i 0 j (1- n))
  (while (< i n)
    (setq xi (car (nth i poly)) yi (cadr (nth i poly))
          xj (car (nth j poly)) yj (cadr (nth j poly)))
    (if (and (or (and (> yi y) (<= yj y))
                 (and (> yj y) (<= yi y)))
             (< x (+ xi (/ (* (- xj xi) (- y yi))
                           (if (= yj yi) 1e-12 (- yj yi))))))
        (setq inside (not inside)))
    (setq j i i (1+ i)))
  inside)

(defun at-evac:any-poly (pt polys / hit p)
  "点是否在任一多边形内。"
  "T 或 nil"
  "(at-evac:any-poly pt polys)"
  (setq hit nil)
  (foreach p polys
    (if (and (null hit) p (at-evac:pt-in-poly pt p)) (setq hit T)))
  hit)

(defun at-evac:grid-get (grid key iy ix)
  "取网格二维表单元。"
  "值或 nil"
  "(at-evac:grid-get grid \"walk\" 0 0)"
  (nth ix (nth iy (cdr (assoc key grid)))))

(defun at-evac:grid-set (grid key iy ix val / rows row)
  "设置网格二维表单元，返回新 grid。"
  "alist"
  "(at-evac:grid-set grid \"dist\" 0 0 0.0)"
  (setq rows (cdr (assoc key grid))
        row (nth iy rows)
        rows (at-evac:list-set rows iy
                               (at-evac:list-set row ix val)))
  (at-evac:assoc-put grid key rows))

(defun at-evac:grid-cell-index (grid pt / ix iy nx ny)
  "点 → 网格索引；越界返回 nil。"
  "整数或 nil"
  "(at-evac:grid-cell-index grid '(0 0))"
  (setq nx (cdr (assoc "nx" grid)) ny (cdr (assoc "ny" grid)))
  (setq ix (fix (/ (- (car pt) (cdr (assoc "x0" grid)))
                   (cdr (assoc "cs" grid))))
        iy (fix (/ (- (cadr pt) (cdr (assoc "y0" grid)))
                   (cdr (assoc "cs" grid)))))
  (if (and (>= ix 0) (< ix nx) (>= iy 0) (< iy ny))
      (+ (* iy nx) ix)
    nil))

(defun at-evac:grid-cell-xy (grid idx / nx ix iy)
  "网格索引 → 单元中心点。"
  "点"
  "(at-evac:grid-cell-xy grid 0)"
  (setq nx (cdr (assoc "nx" grid))
        ix (rem idx nx)
        iy (fix (/ idx nx)))
  (list (+ (cdr (assoc "x0" grid))
           (* (+ ix 0.5) (cdr (assoc "cs" grid))))
        (+ (cdr (assoc "y0" grid))
           (* (+ iy 0.5) (cdr (assoc "cs" grid))))
        0.0))

(defun at-evac:grid-dist (grid idx / nx iy ix)
  "取单元到出口的 chamfer 距离（成本单位；nil=不可走）。"
  "实数或 nil"
  "(at-evac:grid-dist grid 0)"
  (setq nx (cdr (assoc "nx" grid))
        ix (rem idx nx)
        iy (fix (/ idx nx)))
  (at-evac:grid-get grid "dist" iy ix))

(defun at-evac:grid-neighbor-dist (grid iy ix dy dx cost / ny nx d)
  "取邻居单元距离 + cost；越界/阻挡返回 nil。"
  "实数或 nil"
  "(at-evac:grid-neighbor-dist grid 1 1 -1 0 10)"
  (setq ny (cdr (assoc "ny" grid)) nx (cdr (assoc "nx" grid)))
  (if (and (>= (+ iy dy) 0) (< (+ iy dy) ny)
           (>= (+ ix dx) 0) (< (+ ix dx) nx))
      (progn
        (setq d (at-evac:grid-get grid "dist" (+ iy dy) (+ ix dx)))
        (if (numberp d) (+ d cost) nil))
    nil))

(defun at-evac:grid-distance (grid / nx ny iy ix d old cand offsets off)
  "chamfer 距离场：从出口 0 开始，前向/后向两遍扫描。"
  "alist"
  "(at-evac:grid-distance grid)"
  (setq nx (cdr (assoc "nx" grid)) ny (cdr (assoc "ny" grid)))
  (setq offsets '((-1 0 10) (0 -1 10) (-1 -1 14) (1 -1 14)))
  (setq iy 0)
  (while (< iy ny)
    (setq ix 0)
    (while (< ix nx)
      (setq d (at-evac:grid-get grid "dist" iy ix))
      (if (and (numberp d) (> d 0.0))
          (progn
            (setq old d)
            (foreach off offsets
              (setq cand (at-evac:grid-neighbor-dist
                          grid iy ix (cadr off) (car off) (caddr off)))
              (if (and cand (< cand d)) (setq d cand)))
            (if (< d old) (setq grid (at-evac:grid-set grid "dist" iy ix d)))))
      (setq ix (1+ ix)))
    (setq iy (1+ iy)))
  (setq offsets '((1 0 10) (0 1 10) (1 1 14) (-1 1 14)))
  (setq iy (1- ny))
  (while (>= iy 0)
    (setq ix (1- nx))
    (while (>= ix 0)
      (setq d (at-evac:grid-get grid "dist" iy ix))
      (if (and (numberp d) (> d 0.0))
          (progn
            (setq old d)
            (foreach off offsets
              (setq cand (at-evac:grid-neighbor-dist
                          grid iy ix (cadr off) (car off) (caddr off)))
              (if (and cand (< cand d)) (setq d cand)))
            (if (< d old) (setq grid (at-evac:grid-set grid "dist" iy ix d)))))
      (setq ix (1- ix)))
    (setq iy (1- iy)))
  grid)

(defun at-evac:grid-nearest-cell (grid pt / nx ny iy ix best bestd d cx cy)
  "离点最近的可步走单元索引；无可用单元返回 nil。"
  "整数或 nil"
  "(at-evac:grid-nearest-cell grid '(0 0))"
  (setq nx (cdr (assoc "nx" grid)) ny (cdr (assoc "ny" grid))
        best nil bestd nil iy 0)
  (while (< iy ny)
    (setq ix 0)
    (while (< ix nx)
      (if (= 1 (at-evac:grid-get grid "walk" iy ix))
          (progn
            (setq cx (+ (cdr (assoc "x0" grid))
                        (* (+ ix 0.5) (cdr (assoc "cs" grid))))
                  cy (+ (cdr (assoc "y0" grid))
                        (* (+ iy 0.5) (cdr (assoc "cs" grid))))
                  d (at-evac:pt-dist pt (list cx cy)))
            (if (or (null best) (< d bestd))
                (setq best (+ (* iy nx) ix) bestd d))))
      (setq ix (1+ ix)))
    (setq iy (1+ iy)))
  best)

(defun at-evac:grid-exit-of (grid idx / hit)
  "取单元对应的出口索引。"
  "整数或 nil"
  "(at-evac:grid-exit-of grid 0)"
  (setq hit (assoc idx (cdr (assoc "exit" grid))))
  (if hit (cdr hit) nil))

(defun at-evac:grid-neighbor (grid idx dy dx / nx iy ix)
  "取指定偏移的邻居索引；越界 nil。"
  "整数或 nil"
  "(at-evac:grid-neighbor grid 0 -1 0)"
  (setq nx (cdr (assoc "nx" grid))
        ix (rem idx nx)
        iy (fix (/ idx nx)))
  (if (and (>= (+ iy dy) 0) (< (+ iy dy) (cdr (assoc "ny" grid)))
           (>= (+ ix dx) 0) (< (+ ix dx) nx))
      (+ (* (+ iy dy) nx) (+ ix dx))
    nil))

(defun at-evac:walkable-p (grid idx / nx iy ix)
  "单元是否可步走。"
  "T 或 nil"
  "(at-evac:walkable-p grid 0)"
  (if (null idx)
      nil
    (progn
      (setq nx (cdr (assoc "nx" grid))
            ix (rem idx nx)
            iy (fix (/ idx nx)))
      (= 1 (at-evac:grid-get grid "walk" iy ix)))))

(defun at-evac:best-neighbor (grid idx / d best bestd cand off offs
                              orth1 orth2 diag)
  "选择距离更小的邻居；对角线要求两侧正交单元可走。"
  "整数或 nil"
  "(at-evac:best-neighbor grid 0)"
  (setq d (at-evac:grid-dist grid idx) best nil bestd nil)
  (setq offs '((0 -1) (0 1) (-1 0) (1 0)
               (-1 -1) (1 -1) (-1 1) (1 1)))
  (foreach off offs
    (setq cand (at-evac:grid-neighbor grid idx (cadr off) (car off)))
    (if (and cand (at-evac:walkable-p grid cand)
             (numberp (at-evac:grid-dist grid cand))
             (< (at-evac:grid-dist grid cand) d))
        (progn
          (setq diag (and (/= 0 (car off)) (/= 0 (cadr off))))
          (if diag
              (progn
                (setq orth1 (at-evac:grid-neighbor grid idx 0 (car off))
                      orth2 (at-evac:grid-neighbor grid idx (cadr off) 0))
                (if (or (null orth1) (null orth2))
                    (setq cand nil)
                  (if (or (not (at-evac:walkable-p grid orth1))
                          (not (at-evac:walkable-p grid orth2)))
                      (setq cand nil)))))
          (if cand
              (if (or (null best)
                      (< (at-evac:grid-dist grid cand) bestd))
                  (setq best cand
                        bestd (at-evac:grid-dist grid cand)))))))
  best)

(defun at-evac:build-grid (boundaries obstacles exits cs units maxcells
                           / bpolys opolys pts p xmin xmax ymin ymax nx ny
                           iy ix row rows cx cy inside exit-map
                           distrows d idx grid)
  "从边界/障碍物/出口构建可步行网格与距离场；失败 nil。
boundaries/obstacles 为闭合 LWPOLYLINE/LINE ename 表；cs 为单元尺寸（图形单位）。"
  "alist 或 nil"
  "(at-evac:build-grid boundaries obstacles exits 500.0 1000.0 40000)"
  (setq bpolys nil opolys nil)
  (foreach e (at-evac:ent-list boundaries)
    (setq p (at-evac:poly-points e))
    (if (and p (>= (length p) 3)) (setq bpolys (cons p bpolys))))
  (foreach e (at-evac:ent-list obstacles)
    (setq p (at-evac:poly-points e))
    (if (and p (>= (length p) 3)) (setq opolys (cons p opolys))))
  (if (or (null bpolys) (not (numberp cs)) (<= cs 0.0))
      (progn (princ "\nat-evac: 边界为空或网格尺寸无效。") nil)
    (progn
      (setq xmin nil xmax nil ymin nil ymax nil)
      (foreach pp bpolys
        (foreach p pp
          (if (or (null xmin) (< (car p) xmin)) (setq xmin (car p)))
          (if (or (null xmax) (> (car p) xmax)) (setq xmax (car p)))
          (if (or (null ymin) (< (cadr p) ymin)) (setq ymin (cadr p)))
          (if (or (null ymax) (> (cadr p) ymax)) (setq ymax (cadr p)))))
      (setq nx (fix (+ (/ (- xmax xmin) cs) 0.999))
            ny (fix (+ (/ (- ymax ymin) cs) 0.999)))
      (if (< nx 1) (setq nx 1))
      (if (< ny 1) (setq ny 1))
      (if (> (* nx ny) maxcells)
          (progn
            (princ (strcat "\nat-evac: 网格 " (itoa nx) "x" (itoa ny)
                           " 超过上限 " (itoa maxcells) "，请增大 grid-size。"))
            nil)
        (progn
          (setq rows nil iy 0)
          (while (< iy ny)
            (setq ix 0 row nil)
            (while (< ix nx)
              (setq cx (+ xmin (* (+ ix 0.5) cs))
                    cy (+ ymin (* (+ iy 0.5) cs)))
              (setq inside (and (at-evac:any-poly (list cx cy) bpolys)
                                (not (at-evac:any-poly (list cx cy) opolys))))
              (setq row (cons (if inside 1 0) row))
              (setq ix (1+ ix)))
            (setq rows (cons (reverse row) rows))
            (setq iy (1+ iy)))
          (setq rows (reverse rows))
          (setq grid (list (cons "nx" nx) (cons "ny" ny)
                           (cons "x0" xmin) (cons "y0" ymin)
                           (cons "cs" cs) (cons "units" units)
                           (cons "walk" rows)))
          ;; 出口单元
          (setq exit-map nil idx 0)
          (foreach ex exits
            (setq p (at-evac:grid-nearest-cell grid (cdr (assoc "point" ex))))
            (if (and p (null (assoc p exit-map)))
                (setq exit-map (append exit-map (list (cons p idx)))))
            (setq idx (1+ idx)))
          (setq grid (append grid (list (cons "exit" exit-map))))
          ;; 距离场
          (setq distrows nil iy 0)
          (while (< iy ny)
            (setq ix 0 row nil)
            (while (< ix nx)
              (setq d (at-evac:grid-get grid "walk" iy ix)
                    idx (+ (* iy nx) ix))
              (setq row (cons (cond ((= d 0) nil)
                                    ((assoc idx exit-map) 0.0)
                                    (t 999999.0))
                              row))
              (setq ix (1+ ix)))
            (setq distrows (cons (reverse row) distrows))
            (setq iy (1+ iy)))
          (setq grid (append grid (list (cons "dist" (reverse distrows)))))
          (at-evac:grid-distance grid))))))
