;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / dxf-t3.lsp — 天正 T3 导出 DXF 的双线墙导入
;;
;; 原生天正 DXF 的 TCH_WALL 在部分导出器里只保留了水平墙段；T3 导出会把
;; TCH_WALL 炸成普通 LINE/LWPOLYLINE，东西向和南北向墙都在 WALL 图层上。
;; 本文件复用 recog-wall.lsp 的“双线配对”算法：
;;   DXF 墙线 → 临时 LINE → at-bim:ai-wall-from-lines → 3D 墙
;;
;; 用法：
;;   (at-bim:ai-dxf-t3-report "C:/tmp/arch-t3.dxf")
;;   (at-bim:ai-import-dxf-t3 "C:/tmp/arch-t3.dxf" nil)
;;   (at-bim:ai-import-dxf-t3 path
;;      '(("LEVELS" ("B1" "B1" -3900.0 3900.0) ("L1" "L1" 0.0 3600.0) ...)))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "T3 双线分析" "(at-bim:dxf-t3-report-ui)")
(@:add-menu "BIM" "导入 DXF(T3双线)" "(at-bim:dxf-t3-import-ui)")

(defun at-bim:dxf-t3-mid-y (s)
  "线段记录 (P1 P2 LAYER) 的 Y 中点。"
  "实数"
  "示例: (at-bim:dxf-t3-mid-y '((0 0) (1000 0) \"WALL\"))"
  (/ (+ (cadr (car s)) (cadr (cadr s))) 2.0))

(defun at-bim:dxf-t3-bands (segs / ys s)
  "由墙线中点 Y 聚类成楼层带。"
  "list"
  "示例: (at-bim:dxf-t3-bands segs)"
  (setq ys nil)
  (foreach s segs
    (setq ys (cons (at-bim:dxf-t3-mid-y s) ys)))
  (at-bim:dxf-bands ys))

(defun at-bim:dxf-t3-xmin (segs / xmin s p)
  "所有墙线的最小 X（作为局部原点 X）。"
  "实数"
  "示例: (at-bim:dxf-t3-xmin segs)"
  (setq xmin nil)
  (foreach s segs
    (foreach p (list (car s) (cadr s))
      (if (or (null xmin) (< (car p) xmin)) (setq xmin (car p)))))
  (if xmin xmin 0.0))

(defun at-bim:dxf-t3-band-align (b segs / first xmin xmax ymin ymax r p)
  "T3 楼层带 b 的对齐点：该带墙线端点的包围盒中心。"
  "二维点"
  "示例: (at-bim:dxf-t3-band-align 0 segs)"
  (setq first T)
  (foreach s segs
    (setq p (list (at-bim:dxf-t3-mid-y s) (car s) (cadr s)))
    (if (and (>= (car p) (car b)) (<= (car p) (cadr b)))
        (progn
          (setq r (at-bim:dxf-acc (car (cadr p)) (cadr (cadr p)) xmin xmax ymin ymax first))
          (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))
          (setq r (at-bim:dxf-acc (car (caddr p)) (cadr (caddr p)) xmin xmax ymin ymax first))
          (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r)))))
  (if first
      (list 0.0 0.0)
      (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0))))

(defun at-bim:dxf-t3-aligns (bands segs / b out)
  "逐楼层带计算 T3 墙线对齐点。"
  "list"
  "示例: (at-bim:dxf-t3-aligns bands segs)"
  (setq out nil)
  (foreach b bands
    (setq out (append out (list (at-bim:dxf-t3-band-align b segs)))))
  out)

;;; ---------------------------------------------------------------- 栅格自动对齐

(defun at-bim:dxf-t3-features (b segs gcols inserts / fx fy ncol s c i r py p)
  "提取 T3 楼层带 b 的对齐特征：墙线轴线 2、柱心 3、门窗块插入点 1。
返回 ((\"X\" . feats) (\"Y\" . feats) (\"COLUMNS\" . n))。"
  "alist"
  "示例: (at-bim:dxf-t3-features '(0.0 1000.0) segs gcols inserts)"
  (setq fx nil fy nil ncol 0)
  (foreach s segs
    (if (and (>= (at-bim:dxf-t3-mid-y s) (car b))
             (<= (at-bim:dxf-t3-mid-y s) (cadr b)))
        (setq r (at-bim:align-add-seg fx fy (car s) (cadr s) 2.0)
              fx (car r) fy (cadr r))))
  (foreach c gcols
    (setq py (at-bim:dxf-py c))
    (if (and (>= py (car b)) (<= py (cadr b)))
        (setq fx (at-bim:align-add-feature fx (at-bim:dxf-px c) 3.0)
              fy (at-bim:align-add-feature fy py 3.0)
              ncol (1+ ncol))))
  (foreach i inserts
    (setq p (cdr (assoc "PT" i)))
    (if (and p (>= (cadr p) (car b)) (<= (cadr p) (cadr b)))
        (setq fx (at-bim:align-add-feature fx (car p) 1.0)
              fy (at-bim:align-add-feature fy (cadr p) 1.0))))
  (list (cons "X" fx) (cons "Y" fy) (cons "COLUMNS" ncol)))

(defun at-bim:dxf-t3-grid-aligns (bands segs gcols inserts refwalls refcols refops
                                  origin
                                  / rows i b t3 ref refgrids aligns dx dy base align)
  "T3 栅格对齐：有 REFERENCE 时先按参考层算对齐点，再求 T3 本带到参考带的偏移；
没有参考时直接对 T3 墙线/柱投票。返回与 BANDS 等长的源图对齐点表。"
  "点表列表"
  "示例: (at-bim:dxf-t3-grid-aligns bands segs gcols inserts nil nil nil origin)"
  (if refwalls
      (progn
        (setq refgrids (at-bim:dxf-grid-aligns bands refwalls refcols refops origin)
              i 0
              aligns nil)
        (foreach b bands
          (setq t3 (at-bim:dxf-t3-features b segs gcols inserts)
                ref (at-bim:dxf-features b refwalls refcols refops)
                base (nth i refgrids)
                dx (at-bim:align-axis (cdr (assoc "X" ref))
                                      (cdr (assoc "X" t3)) 0.0)
                dy (at-bim:align-axis (cdr (assoc "Y" ref))
                                      (cdr (assoc "Y" t3)) 0.0))
          (setq align (if base
                          (list (- (car base) (if dx (car dx) 0.0))
                                (- (cadr base) (if dy (car dy) 0.0)))
                          (list (car origin) (car b)))
                aligns (append aligns (list align))
                i (1+ i)))
        aligns)
      (progn
        (setq rows nil
              i 0)
        (foreach b bands
          (setq rows (append rows
                             (list (cons i (at-bim:dxf-t3-features b segs gcols inserts))))
                i (1+ i)))
        (at-bim:grid-aligns-core bands rows origin))))


(defun at-bim:dxf-t3-default-levels (bands / nb i out id)
  "没有标高信息时给一个默认楼层表：L1..Ln，层高 3600。"
  "list"
  "示例: (at-bim:dxf-t3-default-levels bands)"
  (setq nb (length bands)
        i 0
        out nil)
  (while (< i nb)
    (setq id (strcat "L" (itoa (1+ i))))
    (setq out (cons (list id id (* i 3600.0) 3600.0) out))
    (setq i (1+ i)))
  (reverse out))

(defun at-bim:dxf-t3-levels (bands elevs opts / levels)
  "T3 楼层表：优先 opts 的 LEVELS，其次 TCH_ELEVATION，最后 L1..Ln/3600。"
  "list"
  "示例: (at-bim:dxf-t3-levels bands elevs nil)"
  (setq levels (at-bim:opt opts "LEVELS" nil))
  (cond
    (levels levels)
    (elevs (at-bim:dxf-levels bands elevs))
    (T (at-bim:dxf-t3-default-levels bands))))

(defun at-bim:ai-dxf-t3-report (path / ana segs gcols bands elevs levels)
  "AI 入口：只统计 T3 DXF 的墙线、楼层带与可用楼层表，不建实体。"
  "string"
  "示例: (at-bim:ai-dxf-t3-report \"C:/tmp/arch-t3.dxf\")"
  (setq ana (at-bim:dxf-analyze path))
  (if (null ana)
      (strcat "FAIL: 无法读取 " path)
      (progn
        (setq segs (cdr (assoc "LINES" ana))
              gcols (cdr (assoc "GCOLUMNS" ana))
              inserts (cdr (assoc "INSERTS" ana))
              grooms (cdr (assoc "GROOMS" ana))
              roomlabels (cdr (assoc "ROOMLABELS" ana)))
        (setq elevs (cdr (assoc "ELEVS" ana)))
        (setq bands (at-bim:dxf-t3-bands segs))
        (setq levels (at-bim:dxf-t3-levels bands elevs nil))
        (strcat "file=" path
                " t3lines=" (itoa (length segs))
                " bands=" (itoa (length bands))
                " levels=" (at-bim:ai-level-list-from levels)
                " gcolumns=" (itoa (length gcols))
                " inserts=" (itoa (length inserts))
                " xmin=" (rtos (at-bim:dxf-t3-xmin segs) 2 0)))))

(defun at-bim:ai-level-list-from (levels / r lv)
  "把 ((ID 名称 标高 层高)...) 拼成一行；供 dxf-t3 报告用。"
  "string"
  "示例: (at-bim:ai-level-list-from levels)"
  (setq r "")
  (foreach lv levels
    (setq r (strcat r (if (= r "") "" " | ")
                    (car lv) "@" (rtos (caddr lv) 2 0)
                    "(" (rtos (cadddr lv) 2 0) ")")))
  r)

(defun at-bim:t3-line-pt (s ux uy off)
  "由方向 u、法向偏移 off、沿线坐标 s 还原二维点。"
  "二维点"
  "示例: (at-bim:t3-line-pt 1000.0 1.0 0.0 100.0)"
  (list (+ (* s ux) (* off (- uy)))
        (+ (* s uy) (* off ux))))

(defun at-bim:t3-wall-line (e / d p pts p1 p2 dx dy len ux uy off s1 s2)
  "取墙中心线的 (ux uy off s1 s2)；不是两点墙返回 nil。"
  "list 或 nil"
  "示例: (at-bim:t3-wall-line wall)"
  (setq d (at-bim:get-data e))
  (setq p (if d (cdr (assoc "PARAMS" d)) nil))
  (setq pts (if p (cdr (assoc "PTS" p)) nil))
  (if (and pts (>= (length pts) 2))
      (progn
        (setq p1 (car pts)
              p2 (cadr pts)
              dx (- (car p2) (car p1))
              dy (- (cadr p2) (cadr p1))
              len (sqrt (+ (* dx dx) (* dy dy))))
        (if (> len 1.0)
            (progn
              (setq ux (/ dx len) uy (/ dy len))
              (if (or (< ux -1e-6)
                      (and (<= (abs ux) 1e-6) (< uy 0.0)))
                  (setq ux (- ux) uy (- uy)))
              (setq off (- (* (cadr p1) ux) (* (car p1) uy))
                    s1 (+ (* (car p1) ux) (* (cadr p1) uy))
                    s2 (+ (* (car p2) ux) (* (cadr p2) uy)))
              (list ux uy off (min s1 s2) (max s1 s2)))
            nil))
      nil))

(defun at-bim:t3-wall-key (e ln / d p)
  "共线墙分组键：楼层/厚度/高度/标高/方向/法向偏移。"
  "string"
  "示例: (at-bim:t3-wall-key wall ln)"
  (setq d (at-bim:get-data e)
        p (cdr (assoc "PARAMS" d)))
  (strcat (cdr (assoc "LEVEL" d)) "|"
          (rtos (cdr (assoc "TH" p)) 2 1) "|"
          (rtos (cdr (assoc "H" p)) 2 1) "|"
          (rtos (cdr (assoc "Z" p)) 2 1) "|"
          (rtos (nth 0 ln) 2 5) "|"
          (rtos (nth 1 ln) 2 5) "|"
          (rtos (nth 2 ln) 2 1)))

(defun at-bim:t3-merge-walls (walls opts
                              / groups key hit ln e items out nopen maxgap g
                              cur chains ch s0 s1 gap ws gaps first fd fp gapops
                              ux uy off level th h z pa pb nw kind sill oh p gp gw gc)
  "把共线且中间有缺口的 T3 墙合并成一面墙；MAX-GAP 默认 3000mm。
GAP-OPENINGS 为 T 时把缺口切成 T3-GAP 洞口；为 nil 时保留整墙，由门窗 INSERT 开洞。
返回 (新墙表 洞口数)。不会改动无缺口的单段墙。"
  "list"
  "示例: (at-bim:t3-merge-walls walls opts)"
  (setq groups nil)
  (foreach e walls
    (setq ln (at-bim:t3-wall-line e))
    (if ln
        (progn
          (setq key (at-bim:t3-wall-key e ln)
                hit (assoc key groups))
          (if hit
              (setq groups (cons (cons key (cons (cons e ln) (cdr hit)))
                                 (vl-remove hit groups)))
              (setq groups (cons (list key (cons e ln)) groups))))))
  (setq out nil nopen 0
        maxgap (at-bim:opt opts "MAX-GAP" 3000.0)
        gapops (at-bim:opt opts "GAP-OPENINGS" T))
  (foreach g groups
    (setq items (vl-sort (cdr g)
                         (function (lambda (a b)
                                     (< (nth 3 (cdr a)) (nth 3 (cdr b)))))))
    (setq cur nil chains nil)
    (foreach it items
      (setq e (car it) ln (cdr it) s0 (nth 3 ln) s1 (nth 4 ln))
      (if (null cur)
          (setq cur (list s0 s1 (list e) nil))
          (progn
            (setq gap (- s0 (cadr cur)))
            (cond
              ((<= gap 1.0)
               (setq cur (list (car cur) (max (cadr cur) s1)
                               (cons e (caddr cur)) (cadddr cur))))
              ((<= gap maxgap)
               (setq cur (list (car cur) (max (cadr cur) s1)
                               (cons e (caddr cur))
                               (cons (list (cadr cur) s0) (cadddr cur)))))
              (T
               (setq chains (cons cur chains))
               (setq cur (list s0 s1 (list e) nil)))))))
    (if cur (setq chains (cons cur chains)))
    (foreach ch (reverse chains)
      (setq ws (caddr ch) gaps (cadddr ch))
      (if (or (> (length ws) 1) gaps)
          (progn
            (setq first (car ws)
                  fd (at-bim:get-data first)
                  fp (cdr (assoc "PARAMS" fd))
                  ln (cdr (car items))
                  ux (nth 0 ln) uy (nth 1 ln) off (nth 2 ln)
                  level (cdr (assoc "LEVEL" fd))
                  th (cdr (assoc "TH" fp))
                  h (cdr (assoc "H" fp))
                  z (cdr (assoc "Z" fp))
                  pa (at-bim:t3-line-pt (car ch) ux uy off)
                  pb (at-bim:t3-line-pt (cadr ch) ux uy off))
            (setq nw (at-bim:ai-wall
                      (list pa pb) th h z
                      (list (cons "LEVEL" level)
                            (cons "TYPE" "WALL-T3")
                            (cons "PSET" (list (cons "Source" "T3-GAP")))
                            (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30")))))
            (if nw
                (progn
                  (setq out (cons nw out))
                  (foreach e ws (vl-catch-all-apply 'entdel (list e)))
                  (if gapops
                      (foreach gp gaps
                        (setq gw (- (cadr gp) (car gp))
                              gc (/ (+ (car gp) (cadr gp)) 2.0))
                        (if (> gw 50.0)
                            (progn
                              (setq p (at-bim:t3-line-pt gc ux uy off)
                                    kind (if (<= gw 1200.0) "DOOR" "WINDOW")
                                    sill (if (equal kind "DOOR") 0.0 900.0)
                                    oh (if (equal kind "DOOR")
                                           (min 2100.0 (- h 50.0))
                                           (min 1500.0 (- h sill 50.0))))
                              (if (and (> oh 300.0)
                                       (at-bim:ai-opening-ex
                                        nw p gw oh sill kind
                                        (list (cons "PSET" (list (cons "Source" "T3-GAP"))))))
                                  (setq nopen (1+ nopen))))))))
                (foreach e ws (setq out (cons e out)))))
          (foreach e ws (setq out (cons e out))))))
  (list (reverse out) nopen))

(defun at-bim:t3-nearest-wall (pt walls / best bestd e d params pts closed n i a b sc)
  "找离 pt 最近的 T3 墙，返回 (墙 ename 距离) 或 nil。"
  "list 或 nil"
  "示例: (at-bim:t3-nearest-wall pt walls)"
  (setq best nil bestd nil)
  (foreach e walls
    (setq params (cdr (assoc "PARAMS" (at-bim:get-data e)))
          pts (cdr (assoc "PTS" params))
          closed (cdr (assoc "CLOSED" params))
          n (length pts)
          i 0)
    (while (< i (if closed n (1- n)))
      (setq a (nth i pts)
            b (nth (rem (1+ i) n) pts)
            sc (at-bim:seg-closest pt a b))
      (if (and sc (or (null bestd) (< (nth 3 sc) bestd)))
          (setq best e bestd (nth 3 sc)))
      (setq i (1+ i))))
  (if best (list best bestd) nil))

(defun at-bim:t3-insert-opening (ins kind level z hh origin walls opts
                                 / sz w h sill pt p local wall hit dir cand ok id ps
                                   wd wp host th2 p1 p2 ang dir2 near)
  "把门窗 INSERT 做成墙洞口，返回洞口 ID 或 nil。
pt 是源图坐标；候选点依次尝试插入点、沿墙 ±w/2。
opts 的 INFILL-OPENINGS 为 T 时，无合适墙段则补一段窗墙/过梁宿主墙再开洞。"
  "洞口 ID 或 nil"
  "示例: (at-bim:t3-insert-opening ins \"DOOR\" \"L1\" 0.0 3600.0 origin walls nil)"
  (setq sz (at-bim:dxf-insert-size ins kind)
        w (car sz) h (cadr sz) sill (caddr sz)
        p (cdr (assoc "PT" ins))
        local (at-bim:dxf-local (car p) (cadr p) origin))
  ;; 窗高不超过墙高：高窗/落地窗按墙高反推窗台，避免 sill+h > 墙高 被拒
  (if (and (equal kind "WINDOW") (> (+ sill h) (- hh 20.0)))
      (progn
        (if (> h (- hh 20.0)) (setq h (- hh 20.0)))
        (setq sill (max 0.0 (- hh h 20.0)))))
  (setq hit (at-bim:t3-nearest-wall local walls))
  (if (and hit (> (cadr hit) 1200.0))
      (setq hit nil))
  (setq ps (list (cons "TypeMark" (if (cdr (assoc "NAME" ins)) (cdr (assoc "NAME" ins)) ""))
                 (cons "Width" w) (cons "Height" h))
        ok nil)
  ;; 1) 优先使用现有墙段及 ±w/2 候选点开洞
  (if hit
      (progn
        (setq dir nil
              wall (car hit)
              cand (list local)
              p (at-bim:get-data wall)
              hit (at-bim:wall-hit (cdr (assoc "PARAMS" p)) local))
        (if hit
            (progn
              (setq dir (at-bim:unit-vec (nth 3 hit) (nth 4 hit)))
              (if dir
                  (setq cand (append cand
                                     (list (list (+ (car local) (* (/ w 2.0) (car dir)))
                                                 (+ (cadr local) (* (/ w 2.0) (cadr dir))))
                                           (list (- (car local) (* (/ w 2.0) (car dir)))
                                                 (- (cadr local) (* (/ w 2.0) (cadr dir))))))))))
        (foreach c cand
          (if (null ok)
              (progn
                (setq id (at-bim:ai-opening-ex wall c w h sill kind
                                               (list (cons "PSET" ps))))
                (if id (setq ok id)))))))
  ;; 2) 现有墙段无法开洞（无墙/太远/端部）时，按旋转方向补宿主墙再开洞
  (if (and (null ok) (at-bim:opt opts "INFILL-OPENINGS" nil))
      (progn
        (setq th2 200.0
              near (at-bim:t3-nearest-wall local walls))
        (if (and near (setq wd (at-bim:get-data (car near)))
                 (setq wp (cdr (assoc "PARAMS" wd)))
                 (cdr (assoc "TH" wp)))
            (setq th2 (cdr (assoc "TH" wp))))
        (setq ang (rem (cdr (assoc "ROT" ins)) 180.0))
        (if (and (>= ang 45.0) (<= ang 135.0))
            (setq dir2 (list 0.0 1.0))
            (setq dir2 (list 1.0 0.0)))
        (setq p1 (list (- (car local)
                          (* (+ (/ w 2.0) 200.0) (car dir2)))
                       (- (cadr local)
                          (* (+ (/ w 2.0) 200.0) (cadr dir2))))
              p2 (list (+ (car local)
                          (* (+ (/ w 2.0) 200.0) (car dir2)))
                       (+ (cadr local)
                          (* (+ (/ w 2.0) 200.0) (cadr dir2))))
              host (at-bim:ai-wall
                    (list p1 p2) th2 hh z
                    (list (cons "LEVEL" level)
                          (cons "TYPE" "WALL-T3-INFILL")
                          (cons "PSET" (list (cons "Source" "T3-INFILL")))
                          (cons "MATERIAL" "C30"))))
        (if host
            (setq id (at-bim:ai-opening-ex
                      host local w h sill kind
                      (list (cons "PSET" ps))))
            (setq id nil))
        (if id (setq ok id))))
  ok)

(defun at-bim:pt-in-poly (p pts / x y n i j a b xi yi xj yj inside)
  "点是否在二维多边形内（射线法）。"
  "T / nil"
  "示例: (at-bim:pt-in-poly '(1 1) '((0 0) (2 0) (2 2) (0 2)))"
  (setq x (car p) y (cadr p) n (length pts) i 0 j (1- n) inside nil)
  (while (< i n)
    (setq a (nth i pts) b (nth j pts)
          xi (car a) yi (cadr a) xj (car b) yj (cadr b))
    (if (and (or (and (> yi y) (<= yj y)) (and (> yj y) (<= yi y)))
             (< x (+ xi (/ (* (- xj xi) (- y yi)) (- yj yi)))))
        (setq inside (not inside)))
    (setq j i i (1+ i)))
  inside)

(defun at-bim:t3-room-name (pts roomlabels origin band / n i cx cy p best bestd nm lx ly lp d pri)
  "在房间轮廓内找最近房间标签名称；没有返回 nil。
pts 为局部坐标；roomlabels 为源图 (名称 x y) 表。"
  (setq n (length pts) i 0 cx 0.0 cy 0.0)
  (foreach p pts (setq cx (+ cx (car p)) cy (+ cy (cadr p))))
  (if (> n 0) (setq cx (/ cx n) cy (/ cy n)))
  (setq best nil bestd nil)
  (foreach lab roomlabels
    (setq nm (car lab) lx (cadr lab) ly (caddr lab))
    (if (and nm (/= nm "")
             (or (null band) (and (>= ly (car band)) (<= ly (cadr band)))))
        (progn
          (setq lp (at-bim:dxf-local lx ly origin))
          (if (at-bim:pt-in-poly lp pts)
              (progn
                (setq d (if (cadddr lab) 0.0 (distance lp (list cx cy))))
                (if (or (null bestd) (< d bestd))
                    (setq bestd d best nm)))))))
  best)

(defun at-bim:ai-import-dxf-t3 (path opts
                                / ana segs bands elevs levels origin aligns auto-aligns align-mode
                                xmin ref refana refcols refwalls refops only-level
                                mode dx dy lv level-id nband b band-origin p1 p2 en tmplines
                                made nwall nline nseg maxseg hh z opts2 lvlist
                                gcols ncol c cy p inserts ins nopen kind mg
                                grooms roomlabels rname nspace g roompts)
  "AI 入口：导入天正 T3 DXF（LINE/LWPOLYLINE/ARC 双线）为 at-bim 墙。
opts:
  (\"DRY\" . T)        只统计
  (\"LEVELS\" . (...))  覆盖楼层表 ((ID 名称 标高 层高) ...)
  (\"LIMIT\" . n)       每个楼层最多保留 n 段墙线（调试用）
  (\"REFERENCE\" . path) 参考 TCH DXF（取楼层带/测量原点；补南北墙时必给）
  (\"MODE\" . \"ALL\")    ALL/VERTICAL/HORIZONTAL
  (\"ALIGN-MODE\" . \"AUTO\") 逐层对齐：AUTO/GRID(默认，结构栅格投票)/
                        NONE(旧带下限)/COLUMNS/WALLS/ALL(旧包围盒中心)
  (\"ALIGNS\" . ((\"L1\" x y) ...)) 显式源图对齐点
返回一行报告。"
  "string"
  "示例: (at-bim:ai-import-dxf-t3 \"C:/tmp/arch-t3.dxf\" nil)"
  (setq ana (at-bim:dxf-analyze path))
  (if (null ana)
      (strcat "FAIL: 无法读取 " path)
      (progn
        (setq segs (cdr (assoc "LINES" ana))
              gcols (cdr (assoc "GCOLUMNS" ana))
              inserts (cdr (assoc "INSERTS" ana))
              grooms (cdr (assoc "GROOMS" ana))
              roomlabels (cdr (assoc "ROOMLABELS" ana)))
        (if (null segs)
            (strcat "FAIL: " path " 没有 WALL 图层上的 LINE/LWPOLYLINE（请确认已做 T3 导出）")
            (progn
              (setq ref (at-bim:opt opts "REFERENCE" nil)
                    mode (at-bim:opt opts "MODE" "ALL")
                    only-level (at-bim:opt opts "LEVEL" nil))
              (if ref
                  (progn
                    (setq refana (at-bim:dxf-analyze ref))
                    (if (and refana (cdr (assoc "PLAN" refana)))
                        (setq bands (cdr (assoc "PLAN" refana))
                              elevs nil
                              levels (at-bim:opt opts "LEVELS"
                                                 (cdr (assoc "LEVELS" refana)))
                              auto-aligns (cdr (assoc "ALIGNS" refana))
                              refcols (cdr (assoc "COLUMNS" refana))
                              refwalls (cdr (assoc "WALLS" refana))
                              refops (cdr (assoc "OPENINGS" refana))
                              origin (at-bim:opt opts "ORIGIN"
                                                 (cdr (assoc "ORIGIN" refana))))
                        (setq bands (at-bim:dxf-t3-bands segs)
                              elevs (cdr (assoc "ELEVS" ana))
                              levels (at-bim:dxf-t3-levels bands elevs opts)
                              auto-aligns (at-bim:dxf-t3-aligns bands segs)
                              xmin (at-bim:dxf-t3-xmin segs)
                              origin (at-bim:opt opts "ORIGIN"
                                                 (list xmin (car (car bands)))))))
                  (setq bands (at-bim:dxf-t3-bands segs)
                        elevs (cdr (assoc "ELEVS" ana))
                        levels (at-bim:dxf-t3-levels bands elevs opts)
                        auto-aligns (at-bim:dxf-t3-aligns bands segs)
                        xmin (at-bim:dxf-t3-xmin segs)
                        origin (at-bim:opt opts "ORIGIN"
                                           (list xmin (car (car bands))))))
              (setq align-mode (strcase (at-bim:opt opts "ALIGN-MODE" "AUTO"))
                    aligns (at-bim:opt opts "ALIGNS" nil))
              ;; AUTO/GRID：参考 TCH 与 T3 都按结构栅格对齐（补墙与主体一致）
              (if (and (null aligns) (not (equal align-mode "NONE")))
                  (setq aligns
                        (cond
                          ((member align-mode '("AUTO" "GRID"))
                           (at-bim:dxf-t3-grid-aligns
                            bands segs gcols inserts
                            (if (and ref refana (cdr (assoc "PLAN" refana))) refwalls)
                            refcols refops origin))
                          ((member align-mode '("COLUMNS" "WALLS" "ALL"))
                           (if (and ref refana (cdr (assoc "PLAN" refana)))
                               (at-bim:dxf-aligns bands refcols refwalls align-mode)
                               auto-aligns))
                          (T auto-aligns))))
              (if aligns
                  (setq origin (at-bim:opt opts "ORIGIN"
                                           (at-bim:dxf-first-align aligns levels bands origin))))
              (if (at-bim:opt opts "DRY" nil)
                  (strcat "DRY " (at-bim:ai-dxf-t3-report path))
                  (progn
                    (at-bim:proj-init)
                    (setq lvlist nil)
                    (foreach lv levels
                      (setq lvlist (cons (list (cons "ID" (car lv))
                                               (cons "NAME" (cadr lv))
                                               (cons "ELEV" (float (caddr lv)))
                                               (cons "HEIGHT" (float (cadddr lv)))
                                               (cons "ALIGN" (list 0.0 0.0)))
                                         lvlist)))
                    (at-bim:proj-set "LEVELS" (reverse lvlist))
                    (at-bim:proj-set "ORIGIN" origin)
                    (if (null (at-bim:proj-get "NAME"))
                        (at-bim:proj-set "NAME" (vl-filename-base path)))
                    (setq nwall 0 nline 0 ncol 0 nopen 0 nspace 0 nband 0
                          maxseg (at-bim:opt opts "LIMIT" nil))
                    (foreach b bands
                      (setq band-origin (at-bim:dxf-align-of nband aligns levels bands origin)
                            lv (nth nband levels))
                      (if (and lv (or (null only-level) (equal (car lv) only-level)))
                          (progn
                            (setq hh (cadddr lv)
                                  z (caddr lv)
                                  tmplines nil
                                  nseg 0)
                            (foreach s segs
                              (setq dx (abs (- (car (cadr s)) (car (car s))))
                                    dy (abs (- (cadr (cadr s)) (cadr (car s)))))
                              (if (and (>= (at-bim:dxf-t3-mid-y s) (car b))
                                       (<= (at-bim:dxf-t3-mid-y s) (cadr b))
                                       (or (equal mode "ALL")
                                           (and (equal mode "VERTICAL") (> dy dx))
                                           (and (equal mode "HORIZONTAL") (>= dx dy)))
                                       (or (null maxseg) (< nseg maxseg)))
                                  (progn
                                    (setq p1 (at-bim:dxf-local (car (car s))
                                                               (cadr (car s)) band-origin)
                                          p2 (at-bim:dxf-local (car (cadr s))
                                                               (cadr (cadr s)) band-origin))
                                    (setq en (entmakex
                                              (list (cons 0 "LINE")
                                                    (cons 8 (if (nth 2 s) (nth 2 s) "0"))
                                                    (cons 10 (list (car p1) (cadr p1) 0.0))
                                                    (cons 11 (list (car p2) (cadr p2) 0.0)))))
                                    (if en
                                        (setq tmplines (cons en tmplines)
                                              nseg (1+ nseg))))))
                            (setq opts2 (list (cons "LEVEL" (car lv))
                                              (cons "TYPE" "WALL-T3")
                                              (cons "PSET" (list (cons "Source" "T3")))))
                            (if (assoc "MATERIAL" opts)
                                (setq opts2 (cons (cons "MATERIAL" (cdr (assoc "MATERIAL" opts)))
                                                  opts2)))
                            (setq made (at-bim:ai-wall-from-lines tmplines hh z opts2))
                            (if (at-bim:opt opts "INFER-OPENINGS" nil)
                                (progn
                                  (setq mg (at-bim:t3-merge-walls made opts)
                                        made (vl-remove-if
                                              (function (lambda (e)
                                                          (or (null e) (null (entget e)))))
                                              (car mg))
                                        nopen (+ nopen (cadr mg)))))
                            (setq nwall (+ nwall (length made))
                                  nline (+ nline nseg))
                            ;; 删除临时线，避免污染用户图
                            (foreach en tmplines
                              (vl-catch-all-apply 'entdel (list en)))
                            ;; COLUMN 图层上的闭合多段线 → 3D 柱
                            (if (at-bim:opt opts "COLUMNS" T)
                                (foreach c gcols
                                  (setq cy (at-bim:dxf-py c))
                                  (if (and (>= cy (car b)) (<= cy (cadr b)))
                                      (progn
                                        (setq p (at-bim:dxf-local (at-bim:dxf-px c) cy band-origin)
                                              opts2 (list (cons "LEVEL" (car lv))
                                                          (cons "TYPE" "COLUMN-T3")
                                                          (cons "PSET" (list (cons "Source" "T3_COLUMN")))
                                                          (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
                                        (if (at-bim:ai-column p
                                                              (cdr (assoc "SHAPE" c))
                                                              (cdr (assoc "W" c))
                                                              (cdr (assoc "D" c))
                                                              hh z opts2)
                                            (setq ncol (1+ ncol)))))))
                            ;; DOOR/WINDOW 图层块 → 墙洞口
                            (if (at-bim:opt opts "OPENINGS" T)
                                (foreach ins inserts
                                  (setq kind (at-bim:dxf-insert-kind ins))
                                  (if (and kind
                                           (or (null only-level)
                                               (equal (car lv) only-level))
                                           (>= (at-bim:dxf-py ins) (car b))
                                           (<= (at-bim:dxf-py ins) (cadr b)))
                                      (if (at-bim:t3-insert-opening
                                           ins kind (car lv) z hh band-origin made opts)
                                          (setq nopen (1+ nopen))))))
                            ;; ROOM 图层闭合多段线 → IfcSpace
                            (if (at-bim:opt opts "ROOMS" T)
                                (foreach g grooms
                                  (if (and (>= (at-bim:dxf-py g) (car b))
                                           (<= (at-bim:dxf-py g) (cadr b)))
                                      (progn
                                        (setq roompts
                                              (mapcar
                                               (function
                                                (lambda (p)
                                                  (at-bim:dxf-local (car p) (cadr p) band-origin)))
                                               (cdr (assoc "OUTLINE" g))))
                                        (setq rname (at-bim:t3-room-name
                                                      roompts roomlabels band-origin b)
                                              nspace (1+ nspace)
                                              opts2 (list (cons "LEVEL" (car lv))
                                                          (cons "PSET" (list (cons "Source" "T3_ROOM")))))
                                        (if (at-bim:ai-space-pts
                                             roompts hh z
                                             (if rname rname (strcat "ROOM-" (itoa nspace)))
                                             opts2)
                                            nil
                                            (setq nspace (1- nspace)))))))))
                      (setq nband (1+ nband)))
                    (strcat "file=" path
                            " levels=" (itoa (length levels))
                            " bands=" (itoa (length bands))
                            " segments=" (itoa nline)
                            " walls=" (itoa nwall)
                            " columns=" (itoa ncol)
                            " openings=" (itoa nopen)
                            " spaces=" (itoa nspace)
                            " mode=" mode
                            " align=" align-mode))))))))

;;; ---------------------------------------------------------------- 交互

(defun at-bim:dxf-t3-report-ui (/ path)
  "交互：选择 T3 DXF，统计墙线与楼层带。"
  "nil"
  "示例: (at-bim:dxf-t3-report-ui)"
  (@:help '("选择天正 T3 导出的 DXF，统计 WALL 图层双线与楼层带"))
  (setq path (getfiled "选择 T3 DXF 文件" "" "dxf" 8))
  (if path (princ (strcat "\n" (at-bim:ai-dxf-t3-report path))))
  (princ))

(defun at-bim:dxf-t3-import-ui (/ path)
  "交互：选择 T3 DXF，按楼层双线识别墙。"
  "nil"
  "示例: (at-bim:dxf-t3-import-ui)"
  (@:help '("把天正 T3 DXF 的 WALL 双线识别成 3D 墙"))
  (setq path (getfiled "选择 T3 DXF 文件" "" "dxf" 8))
  (if path
      (princ (strcat "\n" (at-bim:guard 'at-bim:ai-import-dxf-t3 (list path nil)))))
  (princ))

(princ)
