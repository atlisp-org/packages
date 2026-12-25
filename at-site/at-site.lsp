;;; at-site/at-site.lsp — 施工场地布置公共工具（图层/图元/JSON）
;;; 坐标单位 mm，角度为度；字符串键 alist，不弹模态框。

(setq *at-site:layer-crane* "SITE-CRANE"
      *at-site:layer-road* "SITE-ROAD"
      *at-site:layer-road-center* "SITE-ROAD-CENTER"
      *at-site:layer-fence* "SITE-FENCE"
      *at-site:layer-temp* "SITE-TEMP")

(defun at-site:--opt (opts key default / pair)
  "取 opts 字符串键值。"
  "值"
  "(at-site:--opt '((\"id\" . \"TC-01\")) \"id\" \"TC-01\")"
  (if (listp opts)
      (progn
        (setq pair (assoc key opts))
        (if pair (cdr pair) default))
      default))

(defun at-site:--ensure-layer (name color / e)
  "确保图层存在。"
  "字符串"
  "(at-site:--ensure-layer \"SITE-CRANE\" 1)"
  (if (null (tblsearch "LAYER" name))
      (progn
        (setq e (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                      '(100 . "AcDbLayerTableRecord") (cons 2 name)
                      '(70 . 0) (cons 62 (if color color 7)) '(6 . "Continuous")))
        (entmake e)))
  name)

(defun at-site:--line (p1 p2 layer)
  "创建直线，返回 ename 或 nil。"
  "ename 或 nil"
  "(at-site:--line '(0 0 0) '(1000 0 0) \"SITE-ROAD\")"
  (entmakex (list '(0 . "LINE") (cons 8 layer)
                  (cons 10 (list (car p1) (cadr p1) 0.0))
                  (cons 11 (list (car p2) (cadr p2) 0.0)))))

(defun at-site:--circle (pt r layer)
  "创建圆，返回 ename 或 nil。"
  "ename 或 nil"
  "(at-site:--circle '(0 0 0) 1000 \"SITE-CRANE\")"
  (entmakex (list '(0 . "CIRCLE") (cons 8 layer)
                  (cons 10 (list (car pt) (cadr pt) 0.0))
                  (cons 40 r))))

(defun at-site:--poly (pts closed layer / data)
  "创建轻量多段线，返回 ename 或 nil。"
  "ename 或 nil"
  "(at-site:--poly '((0 0) (1000 0) (1000 1000)) T \"SITE-TEMP\")"
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
                   '(100 . "AcDbPolyline") (cons 90 (length pts))
                   (cons 70 (if closed 1 0))))
  (foreach p pts
    (setq data (append data (list (cons 10 (list (car p) (cadr p)))))))
  (entmakex data))

(defun at-site:--text (pt h s layer / e)
  "创建文字，返回 ename 或 nil。"
  "ename 或 nil"
  "(at-site:--text '(0 0 0) 500 \"TC-01\" \"SITE-CRANE\")"
  (setq e (list '(0 . "TEXT") (cons 8 layer)
                (cons 10 (list (car pt) (cadr pt) 0.0))
                (cons 40 h) (cons 1 (vl-princ-to-string s))))
  (entmakex (append e (list '(72 . 1) (cons 11 (list (car pt) (cadr pt) 0.0)) '(73 . 2)))))

(defun at-site:--rect-pts (pt w h)
  "矩形四角点。"
  "点表"
  "(at-site:--rect-pts '(0 0 0) 1000 1000)"
  (list (list (car pt) (cadr pt))
        (list (+ (car pt) w) (cadr pt))
        (list (+ (car pt) w) (+ (cadr pt) h))
        (list (car pt) (+ (cadr pt) h))))

(defun at-site:--poly-len (pts closed / i n a b sum)
  "点表折线长度。"
  "实数"
  "(at-site:--poly-len '((0 0) (1000 0)) nil)"
  (setq n (length pts) i 0 sum 0.0)
  (while (< i (1- n))
    (setq a (nth i pts) b (nth (1+ i) pts))
    (setq sum (+ sum (distance (list (car a) (cadr a) 0.0)
                               (list (car b) (cadr b) 0.0))))
    (setq i (1+ i)))
  (if (and closed (> n 1))
      (setq sum (+ sum (distance (list (car (car (reverse pts))) (cadr (car (reverse pts))) 0.0)
                                 (list (car (car pts)) (cadr (car pts)) 0.0)))))
  sum)

(defun at-site:--poly-area (pts / i n x y sum a b)
  "多边形鞋带面积绝对值。"
  "实数"
  "(at-site:--poly-area '((0 0) (1000 0) (1000 1000) (0 1000)))"
  (setq n (length pts) i 0 sum 0.0)
  (while (< i n)
    (setq a (nth i pts) b (nth (rem (1+ i) n) pts))
    (setq sum (+ sum (- (* (car a) (cadr b)) (* (car b) (cadr a)))))
    (setq i (1+ i)))
  (abs (/ sum 2.0)))

(defun at-site:--ts (/ d)
  "当前时间字符串。"
  "字符串"
  "(at-site:--ts)"
  (setq d (getvar "CDATE"))
  (if (and d (> d 0)) (rtos d 2 6) ""))

(defun at-site:--json-esc (s / out i n ch c)
  "JSON 转义。"
  "字符串"
  "(at-site:--json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond ((= c 34) "\\\"") ((= c 92) "\\\\")
                                ((= c 10) "\\n") ((= c 13) "\\r")
                                ((= c 9) "\\t") ((< c 32) " ") (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-site:--json (v / out)
  "极简 JSON 编码。"
  "字符串"
  "(at-site:--json '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= (type v) 'STR) (at-site:--json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= (type v) 'SYM) (at-site:--json-esc (vl-symbol-name v)))
    ((listp v)
     (if (and (vl-consp v) (vl-consp (car v)) (equal (type (caar v)) 'STR))
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-site:--json-esc (car p)) ":"
                               (at-site:--json (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",") (at-site:--json x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun at-site:--write (path text / fp)
  "写 UTF-8 文件，返回路径或 nil。"
  "字符串或 nil"
  "(at-site:--write \"d:/tmp/site.txt\" \"x\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil
      (progn (write-line text fp) (close fp) path)))
