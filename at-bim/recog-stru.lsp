;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / recognize.lsp — M2-2 柱/梁/轴网识别 + M2-3 门窗块识别
;; 算法移植自 private-packages/tg306/tg306-stru.lsp（平行线对、文字就近、尺寸解析），
;; 去掉 22TG306 的块名耦合，输出统一走 at-bim:ai-column / ai-beam / ai-opening。
;; 已含共线梁段合并、角度分组缓存（line-cache）与重线去重；识别高亮见本文件末尾。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "识别柱" "(at-bim:recognize-columns-ui)")
(@:add-menu "BIM" "识别梁" "(at-bim:recognize-beams-ui)")
(@:add-menu "BIM" "识别轴网" "(at-bim:recognize-grids-ui)")
(@:add-menu "BIM" "识别门窗" "(at-bim:recognize-openings-ui)")
(@:add-menu "BIM" "一键识别" "(at-bim:recognize-all-ui)")

;;; ---------------------------------------------------------------- 配置

(defun at-bim:recog-config ()
  "识别默认参数（图层/文字/尺寸范围）；需要定制时改这里。"
  "alist（字符串键）"
  "示例: (at-bim:recog-config)"
  '(("COL-LAYER" . "*柱*,*KZ*,COL*,*框架柱*")
    ("COL-TEXT" . "*KZ*,*YZ*,*GZ*,*柱*")
    ("BEAM-LAYER" . "*梁*,*KL*,BEAM*,*边线*,*梁线*")
    ("BEAM-TEXT" . "*KL*,*LL*,*L*,*WKL*,*梁*")
    ("GRID-LAYER" . "*轴*,*AXIS*,GRID*,*轴线*")
    ("DOOR" . "*门*,*DOOR*,*M_*")
    ("WINDOW" . "*窗*,*WINDOW*,*C_*")
    ("COL-MIN" . 200.0)
    ("COL-MAX" . 1200.0)
    ("BEAM-MIN-W" . 100.0)
    ("BEAM-MAX-W" . 600.0)
    ("SEARCH-DIST" . 1500.0)
    ("ANG-TOL" . 0.05)
    ("BEAM-DEF-H" . 600.0)
    ("WIN-SILL" . 900.0)
    ("HOST-DIST" . 800.0)))

(defun at-bim:cfg (key / c)
  "读识别配置项（字符串键）；未知键返回 nil。"
  "值"
  "示例: (at-bim:cfg \"COL-MIN\")"
  (setq c (assoc key (at-bim:recog-config)))
  (if c (cdr c) nil))

;;; ---------------------------------------------------------------- 通用工具

(defun at-bim:split (s sep / out i prev)
  "按分隔符拆分字符串。"
  "字符串列表"
  "示例: (at-bim:split \"a,b\" \",\") => (\"a\" \"b\")"
  (setq out nil prev 1 i (vl-string-search sep s))
  (while i
    (setq out (append out (list (substr s prev (1+ (- i prev))))))
    (setq prev (+ i (strlen sep) 1))
    (setq i (vl-string-search sep s (+ i (strlen sep)))))
  (append out (list (substr s prev))))

(defun at-bim:layer-match (layer pats / r)
  "图层名是否命中逗号分隔的通配符模式。"
  "T / nil"
  "示例: (at-bim:layer-match \"KL-1\" \"*KL*\")"
  (setq r nil)
  (foreach p (at-bim:split pats ",")
    (if (and (not r) (wcmatch (strcase layer) (strcase p)))
        (setq r T)))
  r)

(defun at-bim:ent-layer-ok (ent pats)
  "实体图层是否命中模式。"
  "T / nil"
  "示例: (at-bim:ent-layer-ok (car (entsel)) \"*梁*\")"
  (at-bim:layer-match (cdr (assoc 8 (entget ent))) pats))

(defun at-bim:ss-to-list (sel / i r n)
  "选择集或 ename 列表统一转 ename 列表。"
  "ename 列表"
  "示例: (at-bim:ss-to-list (ssget))"
  (cond ((null sel) nil)
        ((listp sel) sel)
        (T (setq i 0 n (sslength sel) r nil)
           (repeat n (setq r (cons (ssname sel i) r) i (1+ i)))
           (reverse r))))

(defun at-bim:text-content (ent / v)
  "取 TEXT/MTEXT 文字内容（MTEXT 去花括号）。"
  "字符串或 nil"
  "示例: (at-bim:text-content (car (entsel)))"
  (setq v (cdr (assoc 1 (entget ent))))
  (if (= (cdr (assoc 0 (entget ent))) "MTEXT")
      (progn
        (setq v (vl-string-subst "" "{" v))
        (setq v (vl-string-subst "" "}" v))
        v)
      v))

(defvar '*at-bim:text-index* nil "文字索引缓存：((x y 内容 图层) ...)")

(defun at-bim:text-index (/ ss i e c out)
  "建立全部 TEXT/MTEXT 的空间索引（ZWCAD 的 ssget 窗口模式选不到 entmake 文字，改用全库+距离）。"
  "list"
  "示例: (at-bim:text-index)"
  (setq ss (ssget "X" '((0 . "TEXT,MTEXT"))))
  (setq i 0 out nil)
  (if ss
      (repeat (sslength ss)
        (setq e (ssname ss i)
              i (1+ i))
        (setq c (cdr (assoc 10 (entget e))))
        (setq out (cons (list (car c) (cadr c) (at-bim:text-content e)
                              (cdr (assoc 8 (entget e))))
                        out))))
  (reverse out))

(defun at-bim:text-nearby (pt radius layer-pats / best bd d x)
  "取 pt 半径内最近的文字内容；layer-pats 为 nil 时不限图层。
首次调用会建文字索引，识别命令开始时置 *at-bim:text-index* 为 nil 以刷新。"
  "字符串或 nil"
  "示例: (at-bim:text-nearby '(0 0) 1500.0 nil)"
  (if (null *at-bim:text-index*)
      (setq *at-bim:text-index* (at-bim:text-index)))
  (setq best nil bd nil)
  (foreach x *at-bim:text-index*
    (if (or (null layer-pats) (at-bim:layer-match (nth 3 x) layer-pats))
        (progn
          (setq d (distance (list (car pt) (cadr pt)) (list (car x) (cadr x))))
          (if (and (<= d radius) (or (null bd) (< d bd)))
              (setq bd d best (nth 2 x))))))
  best)

(defun at-bim:parse-ints (s / out cur c)
  "取出字符串里的所有整数。"
  "整数列表"
  "示例: (at-bim:parse-ints \"KL1(3) 300x600\") => (1 3 300 600)"
  (setq out nil cur "")
  (foreach c (vl-string->list s)
    (if (and (>= c 48) (<= c 57))
        (setq cur (strcat cur (chr c)))
        (if (/= cur "")
            (setq out (append out (list (atoi cur)))
                  cur ""))))
  (if (/= cur "") (setq out (append out (list (atoi cur)))))
  out)

(defun at-bim:parse-dim (s / ints n)
  "从标注文字解析截面 (宽 高)：取最后两个整数。"
  "list 或 nil"
  "示例: (at-bim:parse-dim \"KL1(3) 300x600\") => (300 600)"
  (setq ints (at-bim:parse-ints s)
        n (length ints))
  (if (>= n 2)
      (list (nth (- n 2) ints) (nth (1- n) ints))
      nil))

(defun at-bim:bbox (ent / b)
  "实体包围盒 (xmin ymin xmax ymax)；失败 nil。"
  "list 或 nil"
  "示例: (at-bim:bbox (car (entsel)))"
  (if (null entity:getbox) (require 'entity:*))
  (setq b (vl-catch-all-apply 'entity:getbox (list ent 0)))
  (if (or (vl-catch-all-error-p b) (null b))
      nil
      (list (car (car b)) (cadr (car b)) (car (cadr b)) (cadr (cadr b)))))

(defun at-bim:line-info-stru (ent / p1 p2 dx dy len)
  "直线信息 (起点 终点 角度 长度 单位方向)。"
  "list 或 nil"
  "示例: (at-bim:line-info (car (entsel)))"
  (setq p1 (cdr (assoc 10 (entget ent)))
        p2 (cdr (assoc 11 (entget ent))))
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        len (sqrt (+ (* dx dx) (* dy dy))))
  (if (< len 1e-6)
      nil
      (list (list (car p1) (cadr p1)) (list (car p2) (cadr p2))
            (angle (list (car p1) (cadr p1)) (list (car p2) (cadr p2)))
            len (list (/ dx len) (/ dy len)))))

(defun at-bim:ang-eq (a b tol / d)
  "角度是否同向（模 π）。"
  "T / nil"
  "示例: (at-bim:ang-eq 0.0 0.01 0.05)"
  (setq d (rem (abs (- a b)) pi))
  (<= (min d (- pi d)) tol))

(defun at-bim:perp-dist (a b / d)
  "两条平行线垂距（a 的方向）。"
  "实数"
  "示例: (at-bim:perp-dist a b)"
  (setq d (nth 4 a))
  (abs (+ (* (- (car (car b)) (car (car a))) (- (cadr d)))
          (* (- (cadr (car b)) (cadr (car a))) (car d)))))

(defun at-bim:overlap-ratio (a b / d tb1 tb2 lo hi len)
  "两条平行线沿 a 方向的投影重叠比例。"
  "实数"
  "示例: (at-bim:overlap-ratio a b)"
  (setq d (nth 4 a))
  (setq tb1 (+ (* (- (car (car b)) (car (car a))) (car d))
               (* (- (cadr (car b)) (cadr (car a))) (cadr d))))
  (setq tb2 (+ (* (- (car (cadr b)) (car (car a))) (car d))
               (* (- (cadr (cadr b)) (cadr (car a))) (cadr d))))
  (setq lo (max 0.0 (min tb1 tb2))
        hi (min (nth 3 a) (max tb1 tb2))
        len (min (nth 3 a) (abs (- tb2 tb1))))
  (if (or (<= hi lo) (< len 1e-6)) 0.0 (/ (- hi lo) len)))

;;; ---------------------------------------------------------------- 柱

(defun at-bim:ai-recognize-columns (sel level h z
                                    / ents made bb w d cx cy label dims ww dd)
  "AI 入口：识别柱（SOLID/闭合多段线 + 柱号文字）并生成 3D 柱，返回 ename 列表。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID；h: 柱高；z: 柱底标高。"
  "ename 列表"
  "示例: (at-bim:ai-recognize-columns nil \"L1\" 3000.0 0.0)"
  (setq *at-bim:text-index* nil)
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" nil))))
  (setq made nil)
  (foreach e ents
    (if (and (member (cdr (assoc 0 (entget e))) '("SOLID" "LWPOLYLINE" "POLYLINE"))
             (at-bim:ent-layer-ok e (at-bim:cfg "COL-LAYER"))
             (or (not (member (cdr (assoc 0 (entget e))) '("LWPOLYLINE" "POLYLINE")))
                 (= 1 (logand 1 (cdr (assoc 70 (entget e)))))))
        (progn
          (setq bb (at-bim:bbox e))
          (if bb
              (progn
                (setq w (- (nth 2 bb) (nth 0 bb))
                      d (- (nth 3 bb) (nth 1 bb)))
                (if (and (>= w (at-bim:cfg "COL-MIN")) (>= d (at-bim:cfg "COL-MIN"))
                         (<= w (at-bim:cfg "COL-MAX")) (<= d (at-bim:cfg "COL-MAX")))
                    (progn
                      (setq cx (/ (+ (nth 0 bb) (nth 2 bb)) 2.0)
                            cy (/ (+ (nth 1 bb) (nth 3 bb)) 2.0))
                      (setq label (at-bim:text-nearby (list cx cy)
                                                      (at-bim:cfg "SEARCH-DIST")
                                                      nil))
                      (setq dims (if label (at-bim:parse-dim label) nil))
                      (setq ww w dd d)
                      (if dims
                          (setq ww (max (float (car dims)) w)
                                dd (max (float (cadr dims)) d)))
                      (setq e (at-bim:ai-column (list cx cy) "RECT" ww dd h z
                                                (list (cons "LEVEL" level)
                                                      (cons "TYPE" (if label label "COL")))))
                      (if e (setq made (append made (list e)))))))))))
  (princ (strcat "\n识别柱：" (itoa (length made)) " 个已生成。"))
  made)

;;; ---------------------------------------------------------------- 梁

(defun at-bim:pair->beam (a b / d tb1 tb2 lo hi tbmin p1 p2 q1 q2)
  "两条平行线的公共段中心线：返回 (起点 终点 宽) 或 nil。"
  "list 或 nil"
  "示例: (at-bim:pair->beam a b)"
  (setq d (nth 4 a))
  (setq tb1 (+ (* (- (car (car b)) (car (car a))) (car d))
               (* (- (cadr (car b)) (cadr (car a))) (cadr d))))
  (setq tb2 (+ (* (- (car (cadr b)) (car (car a))) (car d))
               (* (- (cadr (cadr b)) (cadr (car a))) (cadr d))))
  (setq lo (max 0.0 (min tb1 tb2))
        hi (min (nth 3 a) (max tb1 tb2))
        tbmin (min tb1 tb2))
  (if (<= hi lo)
      nil
      (progn
        (setq p1 (list (+ (car (car a)) (* lo (car d)))
                       (+ (cadr (car a)) (* lo (cadr d)))))
        (setq p2 (list (+ (car (car a)) (* hi (car d)))
                       (+ (cadr (car a)) (* hi (cadr d)))))
        (setq q1 (list (+ (car (car b)) (* (- lo tbmin) (car d)))
                       (+ (cadr (car b)) (* (- lo tbmin) (cadr d)))))
        (setq q2 (list (+ (car (car b)) (* (- hi tbmin) (car d)))
                       (+ (cadr (car b)) (* (- hi tbmin) (cadr d)))))
        (list (list (/ (+ (car p1) (car q1)) 2.0) (/ (+ (cadr p1) (cadr q1)) 2.0))
              (list (/ (+ (car p2) (car q2)) 2.0) (/ (+ (cadr p2) (cadr q2)) 2.0))
              (at-bim:perp-dist a b)))))

(defun at-bim:beam-union (a b tol / da db ang perp t1 t2 lo hi gap p1 p2)
  "两根平行且共线的梁合并为一段；不能合并返回 nil。a/b = (起点 终点 宽 高)。"
  "list 或 nil"
  "示例: (at-bim:beam-union a b 50.0)"
  (setq da (at-bim:unit-vec (car a) (cadr a))
        db (at-bim:unit-vec (car b) (cadr b)))
  (if (or (null da) (null db))
      nil
      (progn
        (setq ang (abs (+ (* (car da) (car db)) (* (cadr da) (cadr db)))))
        (if (< ang 0.999)
            nil
            (progn
              (setq perp (abs (+ (* (- (car (car b)) (car (car a))) (- (cadr da)))
                                 (* (- (cadr (car b)) (cadr (car a))) (car da)))))
              (if (> perp tol)
                  nil
                  (progn
                    (setq t1 (+ (* (- (car (car b)) (car (car a))) (car da))
                                (* (- (cadr (car b)) (cadr (car a))) (cadr da))))
                    (setq t2 (+ (* (- (car (cadr b)) (car (car a))) (car da))
                                (* (- (cadr (cadr b)) (cadr (car a))) (cadr da))))
                    (setq lo (min 0.0 t1 t2)
                          hi (max (distance (car a) (cadr a)) t1 t2))
                    (setq gap (- (max 0.0 (min t1 t2))
                                 (min (distance (car a) (cadr a)) (max t1 t2))))
                    (if (> gap tol)
                        nil
                        (progn
                          (setq p1 (at-bim:pt-add2 (car a) lo da 0.0 da)
                                p2 (at-bim:pt-add2 (car a) hi da 0.0 da))
                          (list p1 p2 (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))))))))))))

(defun at-bim:merge-beams (beams tol / pool cur out changed rest u)
  "把共线且首尾相接的梁段合并成一根；beams = ((起点 终点 宽 高) ...)。"
  "list"
  "示例: (at-bim:merge-beams beams 50.0)"
  (setq pool beams out nil)
  (while pool
    (setq cur (car pool) pool (cdr pool) changed T)
    (while changed
      (setq changed nil rest nil)
      (foreach o pool
        (setq u (if changed nil (at-bim:beam-union cur o tol)))
        (if u
            (setq cur u changed T)
            (setq rest (cons o rest))))
      (setq pool (reverse rest)))
    (setq out (cons cur out)))
  (reverse out))

(defun at-bim:ai-recognize-beams (sel level z-def / ents infos raw lv made e z b)
  "AI 入口：识别梁（平行线对 + 梁号文字）并生成 3D 梁，返回 ename 列表。
共线且首尾相接的梁段会先合并再出构件。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID；
z-def: 梁底标高（nil 时按层顶 - 梁高自动算）。"
  "ename 列表"
  "示例: (at-bim:ai-recognize-beams nil \"L1\" nil)"
  (setq *at-bim:text-index* nil)
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "LINE"))))))
  (setq ents (at-bim:unique-lines ents 1.0) infos nil)
  (foreach e ents
    (if (and (equal (cdr (assoc 0 (entget e))) "LINE")
             (at-bim:ent-layer-ok e (at-bim:cfg "BEAM-LAYER")))
        (progn
          (setq b (at-bim:line-info-stru e))
          (if b (setq infos (append infos (list (cons e b))))))))
  (setq raw (car (at-bim:beam-scan infos)) lv (at-bim:level-frame level))
  ;; 合并共线梁段
  (setq raw (at-bim:merge-beams raw 60.0) made nil)
  (foreach b raw
    (if z-def (setq z z-def) (setq z (- (+ (car lv) (cadr lv)) (nth 3 b))))
    (setq e (at-bim:ai-beam (car b) (cadr b) (nth 2 b) (nth 3 b) z
                            (list (cons "LEVEL" level)
                                  (cons "TYPE" (if (nth 4 b) (nth 4 b) "BEAM")))))
    (if e (setq made (append made (list e)))))
  (princ (strcat "\n识别梁：生成 " (itoa (length made)) " 根。"))
  made)
(defun at-bim:beam-scan (infos / groups used raw paired g n i j a b pair mid label dims perp bw bh)
  "扫描梁平行线对（按角度分组后只在同角度组内配对），返回 (梁段表 已配对实体表)。
梁段表元素：(起点 终点 宽 高 梁号文字)；已配对实体表为 ename 列表。"
  "list"
  "示例: (at-bim:beam-scan nil)"
  (setq groups (at-bim:group-line-infos infos (at-bim:cfg "ANG-TOL"))
        used nil raw nil paired nil)
  (foreach g groups
    (setq g (if (numberp (car g)) (cdr g) g) n (length g) i 0)
    (while (< i n)
      (if (member (car (nth i g)) used)
          (setq i (1+ i))
          (progn
            (setq j (1+ i) pair nil)
            (while (and (< j n) (null pair))
              (setq a (cdr (nth i g)) b (cdr (nth j g)))
              (if (and (not (member (car (nth j g)) used))
                       (>= (at-bim:perp-dist a b) (at-bim:cfg "BEAM-MIN-W"))
                       (<= (at-bim:perp-dist a b) (at-bim:cfg "BEAM-MAX-W"))
                       (> (at-bim:overlap-ratio a b) 0.5))
                  (setq pair (list a b)))
              (if (null pair) (setq j (1+ j))))
            (setq mid (if pair (at-bim:pair->beam (car pair) (cadr pair)) nil))
            (if mid
                (progn
                  (setq a (car pair) b (cadr pair) perp (at-bim:perp-dist a b))
                  (setq label (at-bim:text-nearby
                               (list (/ (+ (caar mid) (car (cadr mid))) 2.0)
                                     (/ (+ (cadr (car mid)) (cadr (cadr mid))) 2.0))
                               (at-bim:cfg "SEARCH-DIST") nil))
                  (setq dims (if label (at-bim:parse-dim label)))
                  (setq bw perp bh (if dims (float (cadr dims)) (at-bim:cfg "BEAM-DEF-H")))
                  (if dims (setq bw (max bw (float (car dims)))))
                  (setq raw (cons (list (car mid) (cadr mid) bw bh label) raw))
                  (setq paired (append paired (list (car (nth i g)) (car (nth j g)))))
                  (setq used (append used (list (car (nth i g)) (car (nth j g))))))
                (setq used (append used (list (car (nth i g))))))
            (setq i (1+ i))))))
  (list (reverse raw) paired))
;; tg306 识别内核移植（PLAN M2-2 / §2.4）：
;; - beam-scan 按方向角分组后配对，避免跨角度 O(n^2) 比较；
;; - unique-lines 去除重复线，merge-beams 合并共线首尾相接梁段；
;; - 角度分组缓存 at-bim:line-cache 与识别高亮 at-bim:recognize-highlight 在文件末尾。


;;; ---------------------------------------------------------------- 轴网

(defun at-bim:ai-recognize-grids (sel / ents made a x h v)
  "AI 入口：识别轴网（长直线按角度分水平/垂直），返回 (水平线表 垂直线表)。
只返回几何数据，不生成 3D 构件。"
  "list"
  "示例: (at-bim:ai-recognize-grids nil)"
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "LINE"))))))
  (setq h nil v nil)
  (foreach e ents
    (if (and (equal (cdr (assoc 0 (entget e))) "LINE")
             (at-bim:ent-layer-ok e (at-bim:cfg "GRID-LAYER")))
        (progn
          (setq a (at-bim:line-info-stru e))
          (if (and a (> (nth 3 a) 1000.0))
              (progn
                (setq x (rem (+ (nth 2 a) pi pi) pi))
                (cond
                  ((or (< x 0.1) (> x (- pi 0.1)))
                   (setq h (cons e h)))
                  ((or (< (abs (- x (/ pi 2.0))) 0.1)
                       (< (abs (- x (* 1.5 pi))) 0.1))
                   (setq v (cons e v)))))))))
  (setq made (list (reverse h) (reverse v)))
  (princ (strcat "\n轴网：水平 " (itoa (length (car made)))
                 " 条，垂直 " (itoa (length (cadr made))) " 条。"))
  made)

;;; ---------------------------------------------------------------- 门窗块

(defun at-bim:dist-to-wall (pt wall / data params pts n i cur best)
  "点到墙中心线的最近距离；非墙返回 nil。"
  "实数或 nil"
  "示例: (at-bim:dist-to-wall '(0 0) (car (at-bim:elems 1)))"
  (setq data (at-bim:get-data wall))
  (setq params (cdr (assoc "PARAMS" data)))
  (setq pts (cdr (assoc "PTS" params)))
  (setq n (length pts)
        i 0
        best nil)
  (while (< i (1- n))
    (setq cur (at-bim:seg-closest pt (nth i pts) (nth (1+ i) pts)))
    (if (and cur (or (null best) (< (nth 3 cur) best)))
        (setq best (nth 3 cur)))
    (setq i (1+ i)))
  best)

(defun at-bim:find-host-wall (pt walls / best bd d)
  "找离 pt 最近的墙，返回 (墙 . 距离) 或 nil。"
  "cons 或 nil"
  "示例: (at-bim:find-host-wall '(3000 0) (at-bim:elems 1))"
  (setq best nil bd nil)
  (foreach w walls
    (setq d (at-bim:dist-to-wall pt w))
    (if (and d (or (null bd) (< d bd)))
        (setq bd d best w)))
  (if best (cons best bd) nil))

(defun at-bim:ai-recognize-openings (sel level / ents walls made kind info host n bb w d)
  "AI 入口：识别门窗块并在最近的墙上开洞，返回洞口 ID 列表。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID。"
  "list"
  "示例: (at-bim:ai-recognize-openings nil \"L1\")"
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "INSERT"))))))
  (setq walls (at-bim:elems 1)
        made nil)
  (foreach e ents
    (if (equal (cdr (assoc 0 (entget e))) "INSERT")
        (progn
          (setq kind nil)
          (if (at-bim:ent-layer-ok e (at-bim:cfg "DOOR")) (setq kind "DOOR"))
          (if (null kind)
              (if (at-bim:ent-layer-ok e (at-bim:cfg "WINDOW")) (setq kind "WINDOW")))
          (if kind
              (progn
                (setq bb (at-bim:bbox e))
                (if bb
                    (progn
                      (setq w (- (nth 2 bb) (nth 0 bb))
                            d (- (nth 3 bb) (nth 1 bb)))
                      (setq info (list (list (/ (+ (nth 0 bb) (nth 2 bb)) 2.0)
                                             (/ (+ (nth 1 bb) (nth 3 bb)) 2.0))
                                       (max w d)
                                       (if (equal kind "DOOR") 2100.0 1500.0)
                                       (if (equal kind "DOOR") 0.0 (at-bim:cfg "WIN-SILL"))))
                      (setq host (at-bim:find-host-wall (car info) walls))
                      (if (and host (< (cdr host) (at-bim:cfg "HOST-DIST")))
                          (progn
                            (setq n (at-bim:ai-opening (car host) (car info)
                                                       (cadr info) (caddr info)
                                                       (cadddr info) kind))
                            (if n (setq made (append made (list n)))))))))))))
  (princ (strcat "\n识别门窗：开洞 " (itoa (length made)) " 个。"))
  made)

;;; ---------------------------------------------------------------- 一键 & 交互

(defun at-bim:ai-recognize-all (sel level h / cols beams grids opens)
  "AI 入口：一键识别柱/梁/轴网/门窗并生成构件，返回汇总字符串。"
  "string"
  "示例: (at-bim:ai-recognize-all nil \"L1\" 3000.0)"
  (setq cols (at-bim:ai-recognize-columns sel level h (at-bim:level-elev level)))
  (setq beams (at-bim:ai-recognize-beams sel level nil))
  (setq grids (at-bim:ai-recognize-grids sel))
  (setq opens (at-bim:ai-recognize-openings sel level))
  (strcat "柱=" (itoa (length cols))
          " 梁=" (itoa (length beams))
          " 轴网=" (itoa (+ (length (car grids)) (length (cadr grids))))
          " 洞口=" (itoa (length opens))))

(defun at-bim:recognize-columns-ui (/ ss level h z)
  "交互：框选柱，生成 3D 柱。"
  "nil"
  "示例: (at-bim:recognize-columns-ui)"
  (@:help '("框选结构平面上的柱（SOLID/闭合多段线），生成三维柱"))
  (setq ss (ssget '((0 . "SOLID,LWPOLYLINE,POLYLINE"))))
  (if ss
      (progn
        (setq level (at-bim:default-level))
        (setq h (getdist "\n柱高<3000>:"))
        (if (null h) (setq h 3000.0))
        (setq z (at-bim:level-elev level))
        (if (null z) (setq z 0.0))
        (at-bim:ai-recognize-columns (at-bim:ss-to-list ss) level h z)))
  (princ))

(defun at-bim:recognize-beams-ui (/ ss)
  "交互：框选梁线，生成 3D 梁。"
  "nil"
  "示例: (at-bim:recognize-beams-ui)"
  (@:help '("框选梁线（成对平行线），生成三维梁"))
  (setq ss (ssget '((0 . "LINE"))))
  (if ss
      (at-bim:ai-recognize-beams (at-bim:ss-to-list ss) (at-bim:default-level) nil))
  (princ))

(defun at-bim:recognize-grids-ui (/ ss)
  "交互：框选轴线并统计。"
  "nil"
  "示例: (at-bim:recognize-grids-ui)"
  (setq ss (ssget '((0 . "LINE"))))
  (if ss
      (at-bim:ai-recognize-grids (at-bim:ss-to-list ss)))
  (princ))

(defun at-bim:recognize-openings-ui (/ ss)
  "交互：框选门窗块，在最近的墙上开洞。"
  "nil"
  "示例: (at-bim:recognize-openings-ui)"
  (@:help '("框选门窗块，自动在最近的墙上开洞"))
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (at-bim:ai-recognize-openings (at-bim:ss-to-list ss) (at-bim:default-level)))
  (princ))

(defun at-bim:recognize-all-ui (/ ss level h)
  "交互：框选整个结构平面，一键识别柱/梁/轴网/门窗。"
  "nil"
  "示例: (at-bim:recognize-all-ui)"
  (@:help '("框选结构平面，一键识别柱/梁/轴网/门窗"))
  (setq ss (ssget))
  (if ss
      (progn
        (setq level (at-bim:default-level))
        (setq h (getdist "\n柱高<3000>:"))
        (if (null h) (setq h 3000.0))
        (princ (strcat "\n" (at-bim:ai-recognize-all (at-bim:ss-to-list ss) level h)))))
  (princ))


;;; ---------------------------------------------------------------- 识别内核（tg306 移植）

(defun at-bim:unique-lines (ents tol / out p1 p2 q1 q2 dup)
  "按端点重合去重 LINE 实体（忽略方向），保留先出现的实体。"
  "ename 列表"
  "示例: (at-bim:unique-lines (at-bim:ss-to-list (ssget \"_X\" '((0 . \"LINE\")))) 1.0)"
  (setq out nil)
  (foreach e ents
    (if (equal (cdr (assoc 0 (entget e))) "LINE")
        (progn
          (setq p1 (cdr (assoc 10 (entget e)))
                p2 (cdr (assoc 11 (entget e)))
                dup nil)
          (foreach o out
            (if (not dup)
                (progn
                  (setq q1 (cdr (assoc 10 (entget o)))
                        q2 (cdr (assoc 11 (entget o))))
                  (if (or (and (equal p1 q1 tol) (equal p2 q2 tol))
                          (and (equal p1 q2 tol) (equal p2 q1 tol)))
                      (setq dup T)))))
          (if (not dup) (setq out (append out (list e)))))))
  out)

(defun at-bim:group-line-infos (infos angle-tol / groups ang placed newg g)
  "按方向角分组线信息表 ((ename . 信息)...)；返回 ((基准角 项...)...)。"
  "分组列表"
  "示例: (at-bim:group-line-infos nil 0.05)"
  (setq groups nil)
  (foreach item infos
    (setq ang (nth 2 (cdr item)) placed nil newg nil)
    (foreach g groups
      (if (and (not placed) (at-bim:ang-eq ang (car g) angle-tol))
          (setq newg (append newg (list (append g (list item))))
                placed T)
          (setq newg (append newg (list g)))))
    (if (not placed)
        (setq newg (append newg (list (list ang item)))))
    (setq groups newg))
  groups)

(defun at-bim:line-cache (ents angle-tol / infos e a)
  "提取 LINE 实体信息并按方向角分组（移植 tg306 bim:line-cache 内核）。
返回 ((角度 (ename . 线信息) ...)...)，线信息同 at-bim:line-info-stru。"
  "分组列表"
  "示例: (at-bim:line-cache (at-bim:ss-to-list (ssget \"_X\" '((0 . \"LINE\")))) 0.05)"
  (setq infos nil)
  (foreach e ents
    (if (equal (cdr (assoc 0 (entget e))) "LINE")
        (progn
          (setq a (at-bim:line-info-stru e))
          (if a (setq infos (append infos (list (cons e a))))))))
  (at-bim:group-line-infos infos angle-tol))

(defun at-bim:set-entity-color (ent color / ed old)
  "设置图元颜色号（62 组码，256=随层）；成功返回 T。"
  "T 或 nil"
  "示例: (at-bim:set-entity-color (car (entsel)) 3)"
  (if (null (setq ed (entget ent)))
      nil
      (progn
        (setq old (assoc 62 ed))
        (if (entmod (if old
                        (subst (cons 62 color) old ed)
                        (append ed (list (cons 62 color)))))
            T))))

(defun at-bim:recognize-highlight (sel / ents lines e a infos scan paired green red)
  "识别结果高亮：已配对的梁线→绿色(3)，未配对→红色(1)，不改图层只改颜色。
sel 同 ai-recognize-beams；返回 (配对 未配对 总计)。"
  "list"
  "示例: (at-bim:recognize-highlight nil)"
  (setq *at-bim:text-index* nil)
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "LINE"))))))
  (setq lines nil)
  (foreach e ents
    (if (and (equal (cdr (assoc 0 (entget e))) "LINE")
             (at-bim:ent-layer-ok e (at-bim:cfg "BEAM-LAYER")))
        (setq lines (append lines (list e)))))
  (setq lines (at-bim:unique-lines lines 1.0)
        infos nil)
  (foreach e lines
    (setq a (at-bim:line-info-stru e))
    (if a (setq infos (append infos (list (cons e a))))))
  (setq scan (at-bim:beam-scan infos)
        paired (cadr scan)
        green 0
        red 0)
  (foreach e lines
    (if (member e paired)
        (progn (at-bim:set-entity-color e 3) (setq green (1+ green)))
        (progn (at-bim:set-entity-color e 1) (setq red (1+ red)))))
  (princ (strcat "\n识别高亮：绿色(配对)=" (itoa green)
                 " 红色(未配对)=" (itoa red)
                 " 总计=" (itoa (length lines))))
  (list green red (length lines)))

(defun at-bim:recognize-highlight-reset (sel / ents n e)
  "清除识别高亮：把梁线颜色恢复为随层(256)，返回恢复条数。"
  "整数"
  "示例: (at-bim:recognize-highlight-reset nil)"
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "LINE"))))))
  (setq n 0)
  (foreach e ents
    (if (and (equal (cdr (assoc 0 (entget e))) "LINE")
             (at-bim:ent-layer-ok e (at-bim:cfg "BEAM-LAYER")))
        (if (at-bim:set-entity-color e 256)
            (setq n (1+ n)))))
  (princ (strcat "\n识别高亮已清除 " (itoa n) " 条梁线。"))
  n)

(defun at-bim:recognize-highlight-ui (/ ss)
  "交互：框选梁线，按识别配对结果高亮（绿=配对，红=未配对）。"
  "nil"
  "示例: (at-bim:recognize-highlight-ui)"
  (@:help '("框选梁线：绿=已配对，红=未配对"))
  (setq ss (ssget '((0 . "LINE"))))
  (if ss
      (at-bim:recognize-highlight (at-bim:ss-to-list ss)))
  (princ))

(defun at-bim:recognize-highlight-reset-ui (/ ss)
  "交互：框选梁线，清除识别高亮（颜色恢复随层）。"
  "nil"
  "示例: (at-bim:recognize-highlight-reset-ui)"
  (setq ss (ssget '((0 . "LINE"))))
  (if ss
      (at-bim:recognize-highlight-reset (at-bim:ss-to-list ss)))
  (princ))

(@:add-menu "BIM" "高亮识别结果" "(at-bim:recognize-highlight-ui)")
(@:add-menu "BIM" "清除识别高亮" "(at-bim:recognize-highlight-reset-ui)")

(princ)
