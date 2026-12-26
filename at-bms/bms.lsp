;;; at-bms/bms.lsp — 智能建筑公共规则/属性/房间归属/JSON 工具

(setq *at-bms:room-layer* "ROOM"
      *at-bms:layer-point* "BMS-POINT"
      *at-bms:layer-table* "BMS-TABLE")

(defun at-bms:--opt (opts key default / pair)
  "取 opts 字符串键值。"
  "值"
  "(at-bms:--opt '((\"rooms\" . \"ROOM\")) \"rooms\" \"ROOM\")"
  (if (listp opts)
      (progn (setq pair (assoc key opts)) (if pair (cdr pair) default))
      default))

(defun at-bms:--wild-p (str pat / s p i j star match n m ch pc ok)
  "通配符匹配（支持 * ?，跨 CAD 稳定实现）。"
  "T / nil"
  "(at-bms:--wild-p \"LIGHT-01\" \"LIGHT*\")"
  (setq s (strcase (vl-princ-to-string str))
        p (strcase (vl-princ-to-string pat))
        i 1 j 1 star 0 match 0 n (strlen s) m (strlen p) ok T)
  (while (and ok (<= i n))
    (cond
      ((and (<= j m) (or (= (substr p j 1) "?") (= (substr p j 1) (substr s i 1))))
       (setq i (1+ i) j (1+ j)))
      ((and (<= j m) (= (substr p j 1) "*"))
       (setq star j match i j (1+ j)))
      ((> star 0)
       (setq match (1+ match) i match j (1+ star)))
      (t (setq ok nil))))
  (while (and ok (<= j m) (= (substr p j 1) "*"))
    (setq j (1+ j)))
  (and ok (> j m)))

(defun at-bms:--rules ()
  "设备块类型规则表：((类型 模式...) ...)。"
  "(at-bms:--rules)"
  (list (list "照明" "LIGHT*" "灯*" "照明*")
        (list "空调" "AC*" "空调*" "HVAC*")
        (list "门禁" "ACS*" "门禁*")
        (list "摄像头" "CCTV*" "CAM*" "摄像*")
        (list "传感器" "SENSOR*" "传感*")
        (list "面板" "PANEL*" "面板*")
        (list "计量表计" "METER*" "电表*" "水表*")))

(defun at-bms:--attr-aliases ()
  "属性别名表：((规范字段 别名...)...)。"
  "(at-bms:--attr-aliases)"
  (list (list "id" "编号" "ID" "设备编号" "位号")
        (list "type" "类型" "TYPE")
        (list "floor" "楼层" "FLOOR")
        (list "room" "房间" "ROOM")
        (list "protocol" "协议" "PROTOCOL")
        (list "point" "点位" "POINT")
        (list "remark" "备注" "REMARK")
        (list "model" "型号" "MODEL")
        (list "qty" "数量" "QTY")
        (list "energy" "能耗类型" "ENERGY")))

(defun at-bms:--type-of (name rules / out hit)
  "按规则匹配块名，返回设备类型或 nil。"
  "字符串或 nil"
  "(at-bms:--type-of \"LIGHT-01\" (at-bms:--rules))"
  (setq out nil)
  (foreach r rules
    (if (null out)
        (foreach pat (cdr r)
          (if (and (null out) (at-bms:--wild-p name pat))
              (setq out (car r))))))
  out)

(defun at-bms:--attrs (ename / e d tag val out)
  "取 INSERT 的属性 alist（大写标签 . 值），无属性返回 nil。"
  "alist 或 nil"
  "(at-bms:--attrs (entlast))"
  (setq e (entnext ename) out nil)
  (while (and e (/= "SEQEND" (cdr (assoc 0 (entget e)))))
    (setq d (entget e))
    (if (= "ATTRIB" (cdr (assoc 0 d)))
        (progn
          (setq tag (strcase (vl-princ-to-string (cdr (assoc 2 d))))
                val (vl-string-trim " \t\r\n" (vl-princ-to-string (cdr (assoc 1 d)))))
          (setq out (cons (cons tag val) out))))
    (setq e (entnext e)))
  (reverse out))

(defun at-bms:--attr-val (attrs field / aliases hit out al)
  "按规范字段取属性值（匹配别名，大小写不敏感）。"
  "字符串或 nil"
  "(at-bms:--attr-val '( (\"编号\" . \"L1-LIGHT-01\") ) \"id\")"
  (setq al (cdr (assoc field (at-bms:--attr-aliases))) out nil)
  (foreach a al
    (if (null out)
        (progn
          (setq hit (assoc (strcase (vl-princ-to-string a)) attrs))
          (if hit (setq out (cdr hit))))))
  out)

(defun at-bms:--poly-pts (d / out)
  "取 LWPOLYLINE/POLYLINE 顶点表（二维点）。"
  "点表"
  "(at-bms:--poly-pts (entget (entlast)))"
  (setq out nil)
  (if (= (cdr (assoc 0 d)) "LWPOLYLINE")
      (foreach p d (if (= (car p) 10) (setq out (cons (cdr p) out))))
      (foreach p d (if (= (car p) 10) (setq out (cons (list (cadr p) (caddr p)) out)))))
  (reverse out))

(defun at-bms:--pt-in-poly-p (pt pts / inside n i j xi yi xj yj px py)
  "点是否在多边形内（射线法）。"
  "T / nil"
  "(at-bms:--pt-in-poly-p '(100 100) '((0 0) (1000 0) (1000 1000) (0 1000)))"
  (setq px (float (car pt)) py (float (cadr pt))
        n (length pts) i 0 j (1- n) inside nil)
  (while (< i n)
    (setq xi (float (car (nth i pts))) yi (float (cadr (nth i pts)))
          xj (float (car (nth j pts))) yj (float (cadr (nth j pts))))
    (if (and (not (= yi yj))
             (< (if (< yi yj) yi yj) py)
             (<= py (if (< yi yj) yj yi))
             (< px (+ (/ (* (- xj xi) (- py yi)) (- yj yi)) xi)))
        (setq inside (not inside)))
    (setq j i i (1+ i)))
  inside)

(defun at-bms:--room-data (layer / ss i d typ pts txt pt out)
  "收集房间边界（闭合多段线）与文字标签：((pts . 点表) (text . 名称)...)。"
  "房间表"
  "(at-bms:--room-data \"ROOM\")"
  (setq ss (ssget "_X" (list (cons 8 layer))) i 0 out nil)
  (if ss
      (while (< i (sslength ss))
        (setq d (entget (ssname ss i)) typ (cdr (assoc 0 d)))
        (cond
          ((and (= typ "LWPOLYLINE") (= 1 (logand 1 (cdr (assoc 70 d)))))
           (setq pts (at-bms:--poly-pts d))
           (if (>= (length pts) 3)
               (setq out (cons (list (cons "pts" pts) (cons "text" "")) out))))
          ((or (= typ "TEXT") (= typ "MTEXT"))
           (setq txt (cdr (assoc 1 d))
                 pt (cdr (assoc 10 d)))
           (if (and txt pt)
               (setq out (cons (list (cons "pts" nil) (cons "text" txt)
                                     (cons "pt" pt)) out)))))
        (setq i (1+ i))))
  (reverse out))

(defun at-bms:--room-at (pt opts / layer data rooms texts r found name n)
  "点所在房间名称：优先取房间闭合边界内的 TEXT 标签；无文字用 ROOM-n；不在房间返回 \"\"。"
  "字符串"
  "(at-bms:--room-at '(1000 1000 0) nil)"
  (setq layer (at-bms:--opt opts "rooms" *at-bms:room-layer*)
        data (at-bms:--room-data layer)
        rooms nil texts nil n 0)
  (foreach it data
    (if (cdr (assoc "pts" it))
        (setq rooms (cons it rooms))
        (setq texts (cons it texts))))
  (setq rooms (reverse rooms) texts (reverse texts))
  (foreach r rooms
    (if (and (null found) (at-bms:--pt-in-poly-p pt (cdr (assoc "pts" r))))
        (progn
          (setq n (1+ n))
          (setq name nil)
          (foreach tx texts
            (if (and (null name)
                     (at-bms:--pt-in-poly-p (cdr (assoc "pt" tx)) (cdr (assoc "pts" r))))
                (setq name (cdr (assoc "text" tx)))))
          (setq found (if name name (strcat "ROOM-" (itoa n)))))))
  (if found found ""))

(defun at-bms:--ents (ss / out i)
  "取选择集/全图图元列表。"
  "list"
  "(at-bms:--ents nil)"
  (setq ss (if ss ss (ssget "_X")))
  (setq out nil i 0)
  (if ss (while (< i (sslength ss)) (setq out (cons (ssname ss i) out) i (1+ i))))
  (reverse out))

(defun at-bms:--ts (/ d)
  "当前时间字符串。"
  "字符串"
  "(at-bms:--ts)"
  (setq d (getvar "CDATE"))
  (if (and d (> d 0)) (rtos d 2 6) ""))

(defun at-bms:--json-esc (s / out i n ch c)
  "JSON 转义。"
  "字符串"
  "(at-bms:--json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond ((= c 34) "\\\"") ((= c 92) "\\\\")
                                ((= c 10) "\\n") ((= c 13) "\\r")
                                ((= c 9) "\\t") ((< c 32) " ") (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-bms:--json (v / out)
  "极简 JSON 编码。"
  "字符串"
  "(at-bms:--json '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= (type v) 'STR) (at-bms:--json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= (type v) 'SYM) (at-bms:--json-esc (vl-symbol-name v)))
    ((listp v)
     (if (and (vl-consp v) (vl-consp (car v)) (equal (type (caar v)) 'STR))
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-bms:--json-esc (car p)) ":" (at-bms:--json (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",") (at-bms:--json x))))
           (strcat "[" out "]"))))
    (t "null")))
