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

;;; ---------------------------------------------------------------
;;; 候选方向与空间网格（借鉴 AutoCAD-CS 的 PlanDrawing 标签避让）
;;; ---------------------------------------------------------------

(defun @text:list-set (lst idx val / i res)
  "返回把 lst 第 idx 项替换为 val 的新表。"
  (setq i 0 res nil)
  (foreach x lst
    (setq res (cons (if (= i idx) val x) res)
          i (1+ i)))
  (reverse res))

(defun @text:box-at (b dx dy)
  "把包围盒 b 平移 (dx,dy)。"
  (list (list (+ (car (car b)) dx) (+ (cadr (car b)) dy))
        (list (+ (car (cadr b)) dx) (+ (cadr (cadr b)) dy))))

(defun @text:box-overlap-area (a b gap / ax1 ay1 ax2 ay2 bx1 by1 bx2 by2 w h)
  "两个包围盒的重叠面积（各向外扩 gap/2）；不重叠返回 0.0。"
  (setq ax1 (- (car (car a)) (/ gap 2.0))
        ay1 (- (cadr (car a)) (/ gap 2.0))
        ax2 (+ (car (cadr a)) (/ gap 2.0))
        ay2 (+ (cadr (cadr a)) (/ gap 2.0))
        bx1 (- (car (car b)) (/ gap 2.0))
        by1 (- (cadr (car b)) (/ gap 2.0))
        bx2 (+ (car (cadr b)) (/ gap 2.0))
        by2 (+ (cadr (cadr b)) (/ gap 2.0))
        w (- (min ax2 bx2) (max ax1 bx1))
        h (- (min ay2 by2) (max ay1 by1)))
  (if (and (> w 0.0) (> h 0.0)) (* w h) 0.0))

(defun @text:grid-key (ix iy)
  "网格单元键（字符串，避免 assoc 对 list 键的平台差异）。"
  (strcat (itoa ix) ":" (itoa iy)))

(defun @text:grid-add (grid key idx / entry)
  "把索引 idx 加入网格单元 key，返回新 grid。"
  (setq entry (assoc key grid))
  (if entry
    (subst (cons key (cons idx (cdr entry))) entry grid)
    (cons (cons key (list idx)) grid)))

(defun @text:grid-build (boxes cell / grid i b x1 y1 x2 y2 ix iy ix2 iy2)
  "按 cell 大小把所有包围盒插入空间网格。"
  (setq grid nil i 0)
  (while (< i (length boxes))
    (setq b (nth i boxes))
    (if b
      (progn
        (setq x1 (car (car b)) y1 (cadr (car b))
              x2 (car (cadr b)) y2 (cadr (cadr b))
              ix (fix (/ x1 cell)) iy (fix (/ y1 cell))
              ix2 (fix (/ x2 cell)) iy2 (fix (/ y2 cell)))
        (while (<= ix ix2)
          (setq iy (fix (/ y1 cell)))
          (while (<= iy iy2)
            (setq grid (@text:grid-add grid (@text:grid-key ix iy) i))
            (setq iy (1+ iy)))
          (setq ix (1+ ix)))))
    (setq i (1+ i)))
  grid)

(defun @text:grid-query (grid cell b / res x1 y1 x2 y2 ix iy ix2 iy2 entry ids id)
  "查询与包围盒 b 所在单元重叠的索引表（可能有重复）。"
  (setq x1 (car (car b)) y1 (cadr (car b))
        x2 (car (cadr b)) y2 (cadr (cadr b))
        ix (fix (/ x1 cell)) iy (fix (/ y1 cell))
        ix2 (fix (/ x2 cell)) iy2 (fix (/ y2 cell))
        res nil)
  (while (<= ix ix2)
    (setq iy (fix (/ y1 cell)))
    (while (<= iy iy2)
      (setq entry (assoc (@text:grid-key ix iy) grid))
      (foreach id (cdr entry)
        (if (not (member id res)) (setq res (cons id res))))
      (setq iy (1+ iy)))
    (setq ix (1+ ix)))
  res)

(defun @text:cell-size (boxes / sum n b w h)
  "根据平均包围盒尺寸估算网格单元（至少 1.0）。"
  (setq sum 0.0 n 0)
  (foreach b boxes
    (if b
      (progn
        (setq w (- (car (cadr b)) (car (car b)))
              h (- (cadr (cadr b)) (cadr (car b))))
        (setq sum (+ sum (max w h)) n (1+ n)))))
  (max 1.0 (if (> n 0) (* 2.0 (/ sum n)) 1000.0)))

(defun @text:best-move (idx boxes partner gap grid cell
                        / b cands c best best-score dx dy moved score ids id)
  "为第 idx 个包围盒选择“离开 partner 且最少撞到其他盒”的位移。
候选 = 右/左/上/下 + 四个斜向；评分 = 重叠面积*1e6 + 位移距离。
返回 (dx . dy)；找不到返回 nil。"
  (setq b (nth idx boxes)
        cands (list
                (list (+ (- (car (cadr partner)) (car (car b))) gap) 0.0)
                (list (- (- (car (car partner)) (car (cadr b))) gap) 0.0)
                (list 0.0 (+ (- (cadr (cadr partner)) (cadr (car b))) gap))
                (list 0.0 (- (- (cadr (car partner)) (cadr (cadr b))) gap))
                (list (+ (- (car (cadr partner)) (car (car b))) gap)
                      (+ (- (cadr (cadr partner)) (cadr (car b))) gap))
                (list (- (- (car (car partner)) (car (cadr b))) gap)
                      (+ (- (cadr (cadr partner)) (cadr (car b))) gap))
                (list (+ (- (car (cadr partner)) (car (car b))) gap)
                      (- (- (cadr (car partner)) (cadr (cadr b))) gap))
                (list (- (- (car (car partner)) (car (cadr b))) gap)
                      (- (- (cadr (car partner)) (cadr (cadr b))) gap)))
        best nil best-score nil)
  (foreach c cands
    (setq dx (car c) dy (cadr c))
    (if (or (/= dx 0.0) (/= dy 0.0))
      (progn
        (setq moved (@text:box-at b dx dy)
              score (sqrt (+ (* dx dx) (* dy dy))))
        (setq ids (@text:grid-query grid cell moved))
        (foreach id ids
          (if (/= id idx)
            (setq score (+ score
                           (* 1.0e6
                              (@text:box-overlap-area
                                moved (@::nth-safe id boxes) gap))))))
        (if (or (null best-score) (< score best-score))
          (setq best-score score best (list dx dy))))))
  (if best
    (cons (car best) (cadr best))
    nil))

(defun @text:ai-text-avoid (ents dir gap maxpass
                            / lst moved total i ids id b1 b2 info dx dy d
                            pass boxes cell grid mv)
  "AI 入口：按方向把重叠文字错开，返回被移动过的文字个数。
  ents: 文字或选择集（nil 取全图文字）；
  dir: \"right\" 向右(缺省) / \"left\" 向左 / \"up\" 向上 / \"down\" 向下 /
       \"auto\" 自动（在右/左/上/下 + 四个斜向中选“最少撞到其他文字”的方向）；
  gap: 错开后的最小间隙（图面单位，nil 取 0）；
  maxpass: 最大迭代轮数（nil 取 10）。
  示例: (@text:ai-text-avoid (ssget) \"down\" 100 10)"
  "Int"
  "(@text:ai-text-avoid (ssget) \"auto\" 100 10)"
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
                boxes (mapcar '@text:avoid-box lst)
                cell (@text:cell-size boxes)
                grid (@text:grid-build boxes cell)
                i 0)
          (while (< i (length lst))
            (setq b1 (nth i boxes)
                  ids (if b1 (@text:grid-query grid cell b1) nil))
            (foreach id ids
              (if (> id i)
                (progn
                  (setq b2 (nth id boxes))
                  (if (and b1 b2 (@text:boxes-overlap b1 b2 gap))
                      (progn
                        (setq info (@text:overlap-pair-info b1 b2))
                        (cond
                          ((= dir "LEFT") (setq dx (- (+ (car info) gap)) dy 0.0))
                          ((= dir "UP") (setq dx 0.0 dy (+ (cadr info) gap)))
                          ((= dir "DOWN") (setq dx 0.0 dy (- (+ (cadr info) gap))))
                          ((= dir "AUTO")
                           (setq mv (@text:best-move id boxes b1 gap grid cell))
                           (if mv
                               (setq dx (car mv) dy (cdr mv))
                               (if (<= (cadr info) (car info))
                                   (setq dx 0.0 dy (- (+ (cadr info) gap)))
                                   (setq dx (+ (car info) gap) dy 0.0))))
                          (t (setq dx (+ (car info) gap) dy 0.0)))
                        (if (@text:move-ent (nth id lst) dx dy)
                            (progn
                              (setq total (1+ total)
                                    boxes (@text:list-set
                                            boxes id
                                            (@text:box-at b2 dx dy)))
                              (if (not (member (nth id lst) moved))
                                  (setq moved (cons (nth id lst) moved))))))))))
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

(defun @text:avoid-selftest (/ boxes partner grid cell mv moved ok)
  "纯几何自检（不绘图/不改图）：best-move 选出的位置应不再与同伴重叠。
返回 T/nil，并打印结果。"
  (setq boxes (list '((0.0 0.0) (10.0 5.0))
                    '((2.0 1.0) (12.0 6.0))
                    '((40.0 0.0) (50.0 5.0)))
        partner (nth 1 boxes)
        cell (@text:cell-size boxes)
        grid (@text:grid-build boxes cell)
        mv (@text:best-move 1 boxes (nth 0 boxes) 1.0 grid cell))
  (if (null mv)
    (progn (princ "\nat-text self-test: FAIL (no candidate)") nil)
    (progn
      (setq moved (@text:box-at partner (car mv) (cdr mv))
            ok (and (zerop (@text:box-overlap-area moved (nth 0 boxes) 1.0))
                    (zerop (@text:box-overlap-area moved (nth 2 boxes) 1.0))))
      (princ (strcat "\nat-text self-test: " (if ok "OK" "FAIL")
                     "  move=(" (rtos (car mv) 2 2) "," (rtos (cdr mv) 2 2) ")"))
      ok)))

(princ)
