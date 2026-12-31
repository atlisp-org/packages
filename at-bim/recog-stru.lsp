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
    ("HOST-DIST" . 800.0)
    ("REVIEW-THRESHOLD" . 0.7)))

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

(defun at-bim:ent-handle (e / h)
  "取实体 DXF 5 组码句柄字符串；无效实体返回 nil。"
  "字符串或 nil"
  "示例: (at-bim:ent-handle (car (entsel)))"
  (if e
      (progn
        (setq h (cdr (assoc 5 (entget e))))
        (if (and h (/= h "")) h nil))
      nil))

(defvar '*at-bim:text-index* nil "文字索引缓存：((x y 内容 图层 handle) ...)")

(defun at-bim:text-index (/ ss i e c out)
  "建立全部 TEXT/MTEXT 的空间索引（ZWCAD 的 ssget 窗口模式选不到 entmake 文字，改用全库+距离）。
每条记录为 (x y 内容 图层 handle)。"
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
                              (cdr (assoc 8 (entget e)))
                              (at-bim:ent-handle e))
                        out))))
  (reverse out))

(defun at-bim:text-nearby-info (pt radius layer-pats / best bd d x)
  "取 pt 半径内最近文字的信息 (内容 图层 handle 距离)；无命中返回 nil。
layer-pats 为 nil 时不限图层。"
  "list 或 nil"
  "示例: (at-bim:text-nearby-info '(0 0) 1500.0 nil)"
  (if (null *at-bim:text-index*)
      (setq *at-bim:text-index* (at-bim:text-index)))
  (setq best nil bd nil)
  (foreach x *at-bim:text-index*
    (if (or (null layer-pats) (at-bim:layer-match (nth 3 x) layer-pats))
        (progn
          (setq d (distance (list (car pt) (cadr pt)) (list (car x) (cadr x))))
          (if (and (<= d radius) (or (null bd) (< d bd)))
              (setq bd d best x)))))
  (if best (list (nth 2 best) (nth 3 best) (nth 4 best) bd) nil))

(defun at-bim:text-nearby (pt radius layer-pats / info)
  "取 pt 半径内最近的文字内容；layer-pats 为 nil 时不限图层。
首次调用会建文字索引，识别命令开始时置 *at-bim:text-index* 为 nil 以刷新。"
  "字符串或 nil"
  "示例: (at-bim:text-nearby '(0 0) 1500.0 nil)"
  (setq info (at-bim:text-nearby-info pt radius layer-pats))
  (if info (car info) nil))

;;; ---------------------------------------------------------------- 识别证据

(defvar '*at-bim:recog-evidence* nil
  "最近识别证据汇总 alist：((\"COLUMN\" . 记录表) ...)。记录表由分析函数生成，统一含
type/source_handles/basis/confidence/label/status/reviews/detail 等字符串键。")

(defun at-bim:recog-evidence-reset ()
  "清空最近识别证据汇总，返回 nil。"
  "nil"
  "示例: (at-bim:recog-evidence-reset)"
  (setq *at-bim:recog-evidence* nil))

(defun at-bim:recog-evidence-set (kind records / out)
  "写入某类识别（kind 为字符串）的证据记录表，保留其它类别。"
  "证据记录表"
  "示例: (at-bim:recog-evidence-set \"BEAM\" nil)"
  (setq out nil)
  (foreach p *at-bim:recog-evidence*
    (if (not (equal (car p) kind))
        (setq out (append out (list p)))))
  (setq *at-bim:recog-evidence*
        (append out (list (cons kind records))))
  records)

(defun at-bim:recog-evidence (kind / p)
  "读取最近识别证据：kind 为 \"COLUMN\"/\"BEAM\"/\"GRID\"/\"OPENING\" 返回该类记录表；
kind 为 nil 时返回全部类别 alist。"
  "list"
  "示例: (at-bim:recog-evidence \"BEAM\")"
  (if kind
      (progn
        (setq p (assoc kind *at-bim:recog-evidence*))
        (if p (cdr p) nil))
      *at-bim:recog-evidence*))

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

(defun at-bim:review-item (reason message suggestion)
  "构造识别复核项 alist（reason/message/suggestion 字符串键）。"
  "alist"
  "示例: (at-bim:review-item \"beam_no_label\" \"梁缺少编号\" \"补充梁号文字\")"
  (list (cons "reason" reason)
        (cons "message" message)
        (cons "suggestion" suggestion)))

;;; ---------------------------------------------------------------- 柱

(defun at-bim:analyze-columns (sel level h z
                               / ents out e bb w d cx cy info label dims ww dd
                                 handles conf basis reviews ptype detail)
  "只读分析柱候选：复用 ai-recognize-columns 的筛选/文字就近规则，不生成实体。
返回证据记录列表（含 type/source_handles/basis/confidence/label/status/reviews/detail）。"
  "list"
  "示例: (at-bim:analyze-columns nil \"L1\" 3000.0 0.0)"
  (setq *at-bim:text-index* nil)
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" nil))))
  (setq out nil)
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
                      (setq info (at-bim:text-nearby-info
                                  (list cx cy) (at-bim:cfg "SEARCH-DIST") nil))
                      (setq label (if info (car info) nil)
                            dims (if (and label (/= label ""))
                                     (at-bim:parse-dim label)
                                     nil))
                      (setq handles (list (at-bim:ent-handle e)))
                      (if (and info (nth 2 info))
                          (setq handles (append handles (list (nth 2 info)))))
                      (setq ptype (cdr (assoc 0 (entget e)))
                            ww w dd d)
                      (if dims
                          (setq ww (max (float (car dims)) w)
                                dd (max (float (cadr dims)) d)))
                      (setq conf (+ 0.6
                                    (if (and label (/= label "")) 0.15 0.0)
                                    (if dims 0.15 0.0)))
                      (setq basis (strcat "layer:" (cdr (assoc 8 (entget e)))
                                          "+shape:" ptype
                                          (if (and label (/= label ""))
                                              "+label" "+no-label")
                                          (if dims "+dims" "")))
                      (setq reviews nil)
                      (if (null dims)
                          (setq reviews (list
                                         (at-bim:review-item
                                          (if (and label (/= label ""))
                                              "column_no_dim" "column_no_label")
                                          (if (and label (/= label ""))
                                              "柱号文字未解析出截面尺寸，按几何包围盒回退"
                                              "柱缺少柱号/截面文字，按几何包围盒回退尺寸")
                                          "补充柱号与截面文字或核对柱图层"))))
                      (setq detail (list (cons "bbox" bb)
                                         (cons "center" (list cx cy))
                                         (cons "bbox_size" (list w d))
                                         (cons "width" ww)
                                         (cons "depth" dd)
                                         (cons "height" h)
                                         (cons "z" z)))
                      (setq out (append out
                                       (list
                                        (list (cons "type" "COLUMN")
                                              (cons "level" level)
                                              (cons "source_handles" handles)
                                              (cons "basis" basis)
                                              (cons "confidence" conf)
                                              (cons "label" (if label label ""))
                                              (cons "status" "recognized")
                                              (cons "reviews" reviews)
                                              (cons "detail" detail))))))))))))
  out)

(defun at-bim:ai-recognize-columns (sel level h z / recs made e detail rec label cx cy ww dd ev)
  "AI 入口：识别柱（SOLID/闭合多段线 + 柱号文字）并生成 3D 柱，返回 ename 列表。
识别证据（命中依据/置信度/源图元 handle）写入 (at-bim:recog-evidence \"COLUMN\")。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID；h: 柱高；z: 柱底标高。"
  "ename 列表"
  "示例: (at-bim:ai-recognize-columns nil \"L1\" 3000.0 0.0)"
  (setq recs (at-bim:analyze-columns sel level h z)
        made nil ev nil)
  (foreach rec recs
    (setq detail (cdr (assoc "detail" rec))
          label (cdr (assoc "label" rec))
          cx (car (cdr (assoc "center" detail)))
          cy (cadr (cdr (assoc "center" detail)))
          ww (cdr (assoc "width" detail))
          dd (cdr (assoc "depth" detail)))
    (setq e (at-bim:ai-column (list cx cy) "RECT" ww dd h z
                              (list (cons "LEVEL" level)
                                    (cons "TYPE" (if (and label (/= label ""))
                                                     label "COL")))))
    (if e (setq made (append made (list e))))
    (setq ev (append ev
                     (list (if e
                               (append rec (list (cons "made" (at-bim:ent-handle e))))
                               rec)))))
  (at-bim:recog-evidence-set "COLUMN" ev)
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
                          (list p1 p2 (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))
                                (if (and (nth 4 a) (/= (nth 4 a) ""))
                                    (nth 4 a) (nth 4 b))
                                (append (if (nth 5 a) (nth 5 a) nil)
                                        (if (nth 5 b) (nth 5 b) nil))))))))))))

(defun at-bim:merge-beams (beams tol / pool cur out changed rest u)
  "把共线且首尾相接的梁段合并成一根；beams = ((起点 终点 宽 高 梁号 源句柄) ...)。"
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

(defun at-bim:analyze-beams (sel level z-def
                             / ents infos raw lv out e b label dims handles conf basis
                               reviews detail z)
  "只读分析梁候选：复用 ai-recognize-beams 的平行线配对/合并/文字就近规则，不生成实体。
返回证据记录列表（含 type/source_handles/basis/confidence/label/status/reviews/detail）。"
  "list"
  "示例: (at-bim:analyze-beams nil \"L1\" nil)"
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
  (setq raw (at-bim:merge-beams raw 60.0) out nil)
  (foreach b raw
    (setq label (nth 4 b)
          dims (if (and label (/= label "")) (at-bim:parse-dim label) nil)
          handles (if (nth 5 b) (nth 5 b) nil))
    (if z-def
        (setq z z-def)
        (setq z (- (+ (car lv) (cadr lv)) (nth 3 b))))
    (setq conf (+ 0.6
                  (if (and label (/= label "")) 0.15 0.0)
                  (if dims 0.15 0.0)))
    (setq basis (strcat "layer+parallel-lines"
                        (if (and label (/= label "")) "+label" "+no-label")
                        (if dims "+dims" "")))
    (setq reviews nil)
    (if (null dims)
        (setq reviews
              (list
               (at-bim:review-item
                (if (and label (/= label "")) "beam_no_dims" "beam_no_label")
                (if (and label (/= label ""))
                    "梁号文字未解析出截面尺寸，按线距/默认梁高回退"
                    "梁无编号文字，按线距/默认梁高回退")
                "补充梁号与截面标注（如 KL1(1) 300x600）"))))
    (setq detail (list (cons "start" (car b))
                       (cons "end" (cadr b))
                       (cons "width" (nth 2 b))
                       (cons "height" (nth 3 b))
                       (cons "z" z)))
    (setq out (append out
                     (list
                      (list (cons "type" "BEAM")
                            (cons "level" level)
                            (cons "source_handles" handles)
                            (cons "basis" basis)
                            (cons "confidence" conf)
                            (cons "label" (if label label ""))
                            (cons "status" "recognized")
                            (cons "reviews" reviews)
                            (cons "detail" detail))))))
  out)

(defun at-bim:ai-recognize-beams (sel level z-def / recs made e detail rec label ev)
  "AI 入口：识别梁（平行线对 + 梁号文字）并生成 3D 梁，返回 ename 列表。
共线且首尾相接的梁段会先合并再出构件；识别证据（命中依据/置信度/源图元 handle）
写入 (at-bim:recog-evidence \"BEAM\")。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID；
z-def: 梁底标高（nil 时按层顶 - 梁高自动算）。"
  "ename 列表"
  "示例: (at-bim:ai-recognize-beams nil \"L1\" nil)"
  (setq recs (at-bim:analyze-beams sel level z-def)
        made nil ev nil)
  (foreach rec recs
    (setq detail (cdr (assoc "detail" rec))
          label (cdr (assoc "label" rec)))
    (setq e (at-bim:ai-beam (car (cdr (assoc "start" detail)))
                            (car (cdr (assoc "end" detail)))
                            (cdr (assoc "width" detail))
                            (cdr (assoc "height" detail))
                            (cdr (assoc "z" detail))
                            (list (cons "LEVEL" level)
                                  (cons "TYPE" (if (and label (/= label ""))
                                                   label "BEAM")))))
    (if e (setq made (append made (list e))))
    (setq ev (append ev
                     (list (if e
                               (append rec (list (cons "made" (at-bim:ent-handle e))))
                               rec)))))
  (at-bim:recog-evidence-set "BEAM" ev)
  (princ (strcat "\n识别梁：生成 " (itoa (length made)) " 根。"))
  made)

(defun at-bim:beam-scan (infos / groups used raw paired g n i j a b pair mid label dims perp
                                bw bh lblinfo handles)
  "扫描梁平行线对（按角度分组后只在同角度组内配对），返回 (梁段表 已配对实体表)。
梁段表元素：(起点 终点 宽 高 梁号文字 源句柄表)；已配对实体表为 ename 列表。"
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
                  (setq lblinfo (at-bim:text-nearby-info
                                 (list (/ (+ (caar mid) (car (cadr mid))) 2.0)
                                       (/ (+ (cadr (car mid)) (cadr (cadr mid))) 2.0))
                                 (at-bim:cfg "SEARCH-DIST") nil))
                  (setq label (if lblinfo (car lblinfo) nil))
                  (setq dims (if label (at-bim:parse-dim label)))
                  (setq bw perp bh (if dims (float (cadr dims)) (at-bim:cfg "BEAM-DEF-H")))
                  (if dims (setq bw (max bw (float (car dims)))))
                  (setq handles (list (at-bim:ent-handle (car (nth i g)))
                                      (at-bim:ent-handle (car (nth j g)))))
                  (if (and lblinfo (nth 2 lblinfo))
                      (setq handles (append handles (list (nth 2 lblinfo)))))
                  (setq raw (cons (list (car mid) (cadr mid) bw bh label handles) raw))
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

(defun at-bim:analyze-grids (sel / ents out e a x orient info label handles conf basis
                                  reviews detail)
  "只读分析轴网候选（长直线按角度分水平/垂直），不生成实体。
返回证据记录列表（含 type/source_handles/basis/confidence/label/status/reviews/detail）。"
  "list"
  "示例: (at-bim:analyze-grids nil)"
  (setq *at-bim:text-index* nil)
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "LINE"))))))
  (setq out nil)
  (foreach e ents
    (if (and (equal (cdr (assoc 0 (entget e))) "LINE")
             (at-bim:ent-layer-ok e (at-bim:cfg "GRID-LAYER")))
        (progn
          (setq a (at-bim:line-info-stru e))
          (if (and a (> (nth 3 a) 1000.0))
              (progn
                (setq x (rem (+ (nth 2 a) pi pi) pi)
                      orient nil)
                (cond
                  ((or (< x 0.1) (> x (- pi 0.1))) (setq orient "H"))
                  ((or (< (abs (- x (/ pi 2.0))) 0.1)
                       (< (abs (- x (* 1.5 pi))) 0.1))
                   (setq orient "V")))
                (if orient
                    (progn
                      (setq info (at-bim:text-nearby-info
                                  (car a) (at-bim:cfg "SEARCH-DIST") nil))
                      (if (null info)
                          (setq info (at-bim:text-nearby-info
                                      (cadr a) (at-bim:cfg "SEARCH-DIST") nil)))
                      (setq label (if info (car info) nil))
                      (setq handles (list (at-bim:ent-handle e)))
                      (if (and info (nth 2 info))
                          (setq handles (append handles (list (nth 2 info)))))
                      (setq conf (+ 0.6 (if (and label (/= label "")) 0.3 0.0)))
                      (setq basis (strcat "layer+long-line+" orient
                                          (if (and label (/= label ""))
                                              "+axis-label" "+no-label")))
                      (setq reviews nil)
                      (if (null (and label (/= label "")))
                          (setq reviews
                                (list
                                 (at-bim:review-item
                                  "grid_no_label"
                                  "轴线端部未找到轴号文字，仅凭图层与长线判定"
                                  "在轴线端部补充轴号圆圈/文字并核对轴线图层"))))
                      (setq detail (list (cons "start" (car a))
                                         (cons "end" (cadr a))
                                         (cons "length" (nth 3 a))
                                         (cons "orient" orient)))
                      (setq out (append out
                                       (list
                                        (list (cons "type" "GRID")
                                              (cons "level" "")
                                              (cons "_ename" e)
                                              (cons "orient" orient)
                                              (cons "source_handles" handles)
                                              (cons "basis" basis)
                                              (cons "confidence" conf)
                                              (cons "label" (if label label ""))
                                              (cons "status" "recognized")
                                              (cons "reviews" reviews)
                                              (cons "detail" detail))))))))))))
  out)

(defun at-bim:ai-recognize-grids (sel / recs h v made e)
  "AI 入口：识别轴网（长直线按角度分水平/垂直），返回 (水平线表 垂直线表)。
只返回几何数据，不生成 3D 构件；识别证据（命中依据/置信度/源图元 handle）
写入 (at-bim:recog-evidence \"GRID\")。"
  "list"
  "示例: (at-bim:ai-recognize-grids nil)"
  (setq recs (at-bim:analyze-grids sel)
        h nil v nil)
  (foreach rec recs
    (setq e (cdr (assoc "_ename" rec)))
    (if (equal (cdr (assoc "orient" rec)) "H")
        (setq h (append h (list e)))
        (setq v (append v (list e)))))
  (setq made (list h v))
  (at-bim:recog-evidence-set "GRID" recs)
  (princ (strcat "\n轴网：水平 " (itoa (length h))
                 " 条，垂直 " (itoa (length v)) " 条。"))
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

(defun at-bim:analyze-openings (sel level / ents walls out e kind bb w d info host dist
                                    handles conf basis reviews detail status)
  "只读分析门窗块候选：复用 ai-recognize-openings 的图层/包围盒/最近墙规则，不生成洞口。
未落到墙或超距的块记为 conflict 并附 review 项。返回证据记录列表。"
  "list"
  "示例: (at-bim:analyze-openings nil \"L1\")"
  (setq ents (at-bim:ss-to-list sel))
  (if (null ents) (setq ents (at-bim:ss-to-list (ssget "X" '((0 . "INSERT"))))))
  (setq walls (at-bim:elems 1)
        out nil)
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
                      (setq host (at-bim:find-host-wall (car info) walls)
                            dist (if host (cdr host) nil))
                      (setq handles (list (at-bim:ent-handle e))
                            reviews nil)
                      (if (and host (< dist (at-bim:cfg "HOST-DIST")))
                          (progn
                            (setq status "recognized"
                                  conf (cond ((<= dist 200.0) 0.9)
                                             ((<= dist 500.0) 0.8)
                                             (T 0.7))
                                  basis "layer+block-bbox+host-wall")
                            (if (at-bim:ent-handle (car host))
                                (setq handles (append handles
                                                      (list (at-bim:ent-handle (car host)))))))
                          (progn
                            (setq status "conflict" conf 0.25
                                  basis (if host
                                            "layer+block-bbox+host-too-far"
                                            "layer+block-bbox+no-host-wall"))
                            (setq reviews
                                  (list
                                   (at-bim:review-item
                                    "opening_no_wall"
                                    (if host
                                        (strcat "门窗块距最近墙 " (rtos dist 2 1)
                                                " 超过阈值 " (rtos (at-bim:cfg "HOST-DIST") 2 1))
                                        "门窗块未找到可开洞的墙")
                                    "将门窗块移动到墙中心线附近或检查墙/门窗图层")))))
                      (setq detail (list (cons "kind" kind)
                                         (cons "center" (car info))
                                         (cons "width" (cadr info))
                                         (cons "height" (caddr info))
                                         (cons "sill" (cadddr info))
                                         (cons "bbox" bb)
                                         (cons "host_dist" (if host dist nil))))
                      (setq out (append out
                                       (list
                                        (list (cons "type" "OPENING")
                                              (cons "level" level)
                                              (cons "_block" e)
                                              (cons "_host" (if host (car host) nil))
                                              (cons "source_handles" handles)
                                              (cons "basis" basis)
                                              (cons "confidence" conf)
                                              (cons "label" kind)
                                              (cons "status" status)
                                              (cons "reviews" reviews)
                                              (cons "detail" detail))))))))))))
  out)

(defun at-bim:ai-recognize-openings (sel level / recs made e detail rec ev)
  "AI 入口：识别门窗块并在最近的墙上开洞，返回洞口 ID 列表。
识别证据（命中依据/置信度/源图元 handle）写入 (at-bim:recog-evidence \"OPENING\")，
未落到墙/超过 HOST-DIST 的块以 conflict 记录并附复核原因。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID。"
  "list"
  "示例: (at-bim:ai-recognize-openings nil \"L1\")"
  (setq recs (at-bim:analyze-openings sel level)
        made nil ev nil)
  (foreach rec recs
    (setq e nil)
    (if (equal (cdr (assoc "status" rec)) "recognized")
        (progn
          (setq detail (cdr (assoc "detail" rec)))
          (setq e (at-bim:ai-opening
                   (cdr (assoc "_host" rec))
                   (car (cdr (assoc "center" detail)))
                   (cdr (assoc "width" detail))
                   (cdr (assoc "height" detail))
                   (cdr (assoc "sill" detail))
                   (cdr (assoc "kind" detail))))
          (if e (setq made (append made (list e))))))
    (setq ev (append ev
                     (list (if e
                               (append rec (list (cons "made" (at-bim:ent-handle e))))
                               rec)))))
  (at-bim:recog-evidence-set "OPENING" ev)
  (princ (strcat "\n识别门窗：开洞 " (itoa (length made)) " 个。"))
  made)

;;; ---------------------------------------------------------------- 识别报告

(defun at-bim:--rec-public (rec include-detail / out p k)
  "复制证据记录的公开字段（去掉 _ 内部键与 reviews，按需保留 detail）。"
  "alist"
  "示例: (at-bim:--rec-public nil nil)"
  (setq out nil)
  (foreach p rec
    (setq k (car p))
    (if (and (stringp k)
             (/= (substr k 1 1) "_")
             (not (equal k "reviews"))
             (or include-detail (not (equal k "detail"))))
        (setq out (append out (list p)))))
  out)

(defun at-bim:--conf-stats (recs threshold / n sum mn low c)
  "统计证据记录表的置信度（count/avg/min/low）。"
  "alist"
  "示例: (at-bim:--conf-stats nil 0.7)"
  (setq n (length recs) sum 0.0 mn nil low 0)
  (foreach rec recs
    (setq c (cdr (assoc "confidence" rec)))
    (if (numberp c)
        (progn
          (setq sum (+ sum c))
          (if (or (null mn) (< c mn)) (setq mn c))
          (if (< c threshold) (setq low (1+ low))))))
  (list (cons "count" n)
        (cons "avg" (if (> n 0) (/ sum n) 0.0))
        (cons "min" (if mn mn 0.0))
        (cons "low" low)))

(defun at-bim:--rec-review-items (rec threshold / type hs h conf reviews rv out)
  "把一条证据记录的 reviews 展开成报告 review_items；低置信且无专项复核时补 low_confidence。"
  "list"
  "示例: (at-bim:--rec-review-items nil 0.7)"
  (setq type (cdr (assoc "type" rec))
        hs (cdr (assoc "source_handles" rec))
        h (if (and hs (car hs)) (car hs) "")
        conf (cdr (assoc "confidence" rec))
        reviews (cdr (assoc "reviews" rec))
        out nil)
  (if (and (null reviews) (numberp conf) (< conf threshold))
      (setq reviews (list (at-bim:review-item
                           "low_confidence"
                           (strcat "识别置信度 " (rtos conf 2 2)
                                   " 低于阈值 " (rtos threshold 2 2))
                           "人工复核该识别结果"))))
  (foreach rv reviews
    (setq out (append out
                     (list
                      (list (cons "type" type)
                            (cons "handle" h)
                            (cons "source_handles" hs)
                            (cons "reason" (cdr (assoc "reason" rv)))
                            (cons "message" (cdr (assoc "message" rv)))
                            (cons "suggestion" (cdr (assoc "suggestion" rv)))
                            (cons "confidence" conf))))))
  out)

(defun at-bim:ai-recognize-report (sel level h opts
                                   / threshold include-detail z cols beams grids opens
                                     all objects review-items rec reviews nh nv counts
                                     overall confidence)
  "AI 入口：只读识别柱/梁/轴网/门窗并输出证据与低置信/冲突复核报告（不创建/修改图元）。
sel: 选择集/ename 列表/nil（全图）；level: 楼层 ID；h: 柱高。
opts: alist，字符串键可选 \"threshold\"（默认 0.7/REVIEW-THRESHOLD）、
\"include-detail\"（T 时 objects 附带 detail）、\"z\"（柱底标高，默认按楼层）。
返回 alist（字符串键）：schema/level/threshold/counts/objects/confidence/review_items。
低置信（< threshold）或冲突（门窗未落到墙、梁无编号/截面文字、柱缺文字、轴网缺轴号）
进入 review_items；old 识别入口返回值保持不变。证据元数据也可由
(at-bim:recog-evidence) 读取（各 ai-recognize-* 调用后自动写入）。"
  "alist"
  "示例: (at-bim:ai-recognize-report nil \"L1\" 3000.0 nil)"
  (setq threshold (if opts (cdr (assoc "threshold" opts)) nil))
  (if (not (numberp threshold))
      (setq threshold (at-bim:cfg "REVIEW-THRESHOLD")))
  (if (not (numberp threshold)) (setq threshold 0.7))
  (setq include-detail (if opts (cdr (assoc "include-detail" opts)) nil))
  (if (null h) (setq h 3000.0))
  (setq z (if opts (cdr (assoc "z" opts)) nil))
  (if (not (numberp z)) (setq z (at-bim:level-elev level)))
  (if (not (numberp z)) (setq z 0.0))
  (at-bim:recog-evidence-reset)
  (setq cols (at-bim:analyze-columns sel level h z)
        beams (at-bim:analyze-beams sel level nil)
        grids (at-bim:analyze-grids sel)
        opens (at-bim:analyze-openings sel level))
  (at-bim:recog-evidence-set "COLUMN" cols)
  (at-bim:recog-evidence-set "BEAM" beams)
  (at-bim:recog-evidence-set "GRID" grids)
  (at-bim:recog-evidence-set "OPENING" opens)
  (setq all (append cols beams grids opens)
        objects nil review-items nil nh 0 nv 0)
  (foreach rec grids
    (if (equal (cdr (assoc "orient" rec)) "H")
        (setq nh (1+ nh))
        (setq nv (1+ nv))))
  (foreach rec all
    (setq objects (append objects (list (at-bim:--rec-public rec include-detail))))
    (setq reviews (at-bim:--rec-review-items rec threshold))
    (if reviews
        (setq review-items (append review-items reviews))))
  (setq counts (list (cons "COLUMN" (length cols))
                     (cons "BEAM" (length beams))
                     (cons "GRID" (length grids))
                     (cons "GRID_H" nh)
                     (cons "GRID_V" nv)
                     (cons "OPENING" (length opens))
                     (cons "REVIEW" (length review-items))))
  (setq overall (at-bim:--conf-stats all threshold))
  (setq confidence
        (list (cons "threshold" threshold)
              (cons "overall" overall)
              (cons "by_type"
                    (list (cons "COLUMN" (at-bim:--conf-stats cols threshold))
                          (cons "BEAM" (at-bim:--conf-stats beams threshold))
                          (cons "GRID" (at-bim:--conf-stats grids threshold))
                          (cons "OPENING" (at-bim:--conf-stats opens threshold))))))
  (list (cons "schema" "atlisp.bim-recognize-report.v1")
        (cons "level" (if level level ""))
        (cons "threshold" threshold)
        (cons "counts" counts)
        (cons "objects" objects)
        (cons "confidence" confidence)
        (cons "review_items" review-items)))

;;; ---------------------------------------------------------------- 一键 & 交互

(defun at-bim:ai-recognize-all (sel level h / cols beams grids opens)
  "AI 入口：一键识别柱/梁/轴网/门窗并生成构件，返回汇总字符串。
调用后四类识别证据汇总在 (at-bim:recog-evidence)；只读报告用 at-bim:ai-recognize-report。"
  "string"
  "示例: (at-bim:ai-recognize-all nil \"L1\" 3000.0)"
  (at-bim:recog-evidence-reset)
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
