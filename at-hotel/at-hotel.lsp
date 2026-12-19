;;; ============================================================
;;; at-hotel — 酒店室内装修设计
;;; 房型、饰面、FF&E、清单和检查的公共数据与几何工具。
;;; 单位：mm；房间数据通过 XDATA 存在房间边界多段线上。
;;; 公共 API 统一命名 at-hotel:ai-<动作>（无交互）+ at-hotel:<动作>。
;;; ============================================================

(vl-load-com)

(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null entity:addhatch) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(defun at-hotel:str (v)
  "把任意值转成字符串；nil 转为空串。"
  "字符串"
  "(at-hotel:str 12.5) => \"12.500\""
  (cond
    ((null v) "")
    ((stringp v) v)
    ((numberp v) (rtos v 2 3))
    (t (vl-princ-to-string v))
  )
)

(defun at-hotel:trim (s / v)
  "去掉字符串首尾空格。"
  "字符串"
  "(at-hotel:trim \"  abc \") => \"abc\""
  (setq v (at-hotel:str s))
  (while (and (> (strlen v) 0) (= (substr v 1 1) " "))
    (setq v (substr v 2))
  )
  (while (and (> (strlen v) 0) (= (substr v (strlen v) 1) " "))
    (setq v (substr v 1 (1- (strlen v))))
  )
  v
)

(defun at-hotel:to-real (s default / v)
  "字符串转实数；空串或非法返回 default。"
  "实数"
  "(at-hotel:to-real \"12.5\" 0.0)"
  (if (= (at-hotel:trim (at-hotel:str s)) "")
    default
    (progn
      (setq v (atof (at-hotel:trim (at-hotel:str s))))
      (if (numberp v) v default)
    )
  )
)

(defun at-hotel:to-int (s default / v)
  "字符串转整数；空串或非法返回 default。"
  "整数"
  "(at-hotel:to-int \"2\" 0)"
  (if (= (at-hotel:trim (at-hotel:str s)) "")
    default
    (progn
      (setq v (atoi (at-hotel:trim (at-hotel:str s))))
      (if (numberp v) v default)
    )
  )
)

(defun at-hotel:split (str sep / res cur i ch n)
  "按单字符分隔符拆分字符串，返回字符串表。"
  "字符串表"
  "(at-hotel:split \"a|b|c\" \"|\") => (\"a\" \"b\" \"c\")"
  (setq res nil cur "" n (strlen (at-hotel:str str)) i 1)
  (while (<= i n)
    (setq ch (substr str i 1))
    (if (= ch sep)
      (setq res (cons cur res) cur "")
      (setq cur (strcat cur ch))
    )
    (setq i (1+ i))
  )
  (reverse (cons cur res))
)

(defun at-hotel:join (lst sep / s x)
  "用分隔符拼接字符串表。"
  "字符串"
  "(at-hotel:join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (at-hotel:str x) (strcat s sep (at-hotel:str x))))
  )
  s
)

(defun at-hotel:csv-cell (x / s)
  "CSV 单元格转义：逗号、引号、换行替换为安全字符。"
  "字符串"
  "(at-hotel:csv-cell \"a,b\") => \"a，b\""
  (setq s (at-hotel:str x))
  (while (vl-string-search "," s) (setq s (vl-string-subst "，" "," s)))
  (while (vl-string-search "\"" s) (setq s (vl-string-subst "”" "\"" s)))
  (while (vl-string-search "\n" s) (setq s (vl-string-subst " " "\n" s)))
  (while (vl-string-search "\r" s) (setq s (vl-string-subst " " "\r" s)))
  s
)

(defun at-hotel:csv-split (line sep / res cur i ch n inq)
  "拆分一行 CSV，支持双引号包裹与双引号转义。"
  "字符串表"
  "(at-hotel:csv-split \"a,\\\"b,c\\\"\") => (\"a\" \"b,c\")"
  (if (or (null sep) (= (at-hotel:str sep) "")) (setq sep ","))
  (setq res nil cur "" n (strlen (at-hotel:str line)) i 1 inq nil)
  (while (<= i n)
    (setq ch (substr line i 1))
    (cond
      ((= ch "\"")
        (if (and inq (= (substr line (1+ i) 1) "\""))
          (progn (setq cur (strcat cur "\"")) (setq i (1+ i)))
          (setq inq (not inq))))
      ((and (= ch sep) (null inq))
        (setq res (cons cur res) cur ""))
      (t (setq cur (strcat cur ch)))
    )
    (setq i (1+ i))
  )
  (reverse (cons cur res))
)

(defun at-hotel:open-read-utf8 (file / fp r)
  "以 UTF-8 打开文件读模式；当前 CAD 不支持时回退默认编码。"
  "文件句柄或 nil"
  "(at-hotel:open-read-utf8 \"d:/ffe-catalog.csv\")"
  (setq r (vl-catch-all-apply 'open (list file "r" "utf8")))
  (if (vl-catch-all-error-p r)
    (setq fp (open file "r"))
    (setq fp r)
  )
  fp
)

(defun at-hotel:open-write-utf8 (file / fp r)
  "以 UTF-8 打开文件写模式；当前 CAD 不支持时回退默认编码。"
  "文件句柄或 nil"
  "(at-hotel:open-write-utf8 \"d:/a.csv\")"
  (setq r (vl-catch-all-apply 'open (list file "w" "utf8")))
  (if (vl-catch-all-error-p r)
    (setq fp (open file "w"))
    (setq fp r)
  )
  fp
)

(defun at-hotel:csv-write (rows file / fp row)
  "二维表写 UTF-8 CSV；成功返回文件路径，失败返回 nil。"
  "字符串或 nil"
  "(at-hotel:csv-write '(('(\"房号\" \"饰面\") (\"L1-101\" \"ST-01\"))) \"d:/finish.csv\")"
  (cond
    ((or (null rows) (null file) (= (at-hotel:str file) ""))
      (princ "\nat-hotel: 无数据或 CSV 路径为空。")
      nil
    )
    ((null (setq fp (at-hotel:open-write-utf8 file)))
      (princ (strcat "\nat-hotel: 无法写入 " file))
      nil
    )
    (t
      (foreach row rows
        (write-line
          (at-hotel:join (mapcar 'at-hotel:csv-cell row) ",")
          fp
        )
      )
      (close fp)
      (princ (strcat "\nat-hotel: 已写入 " file))
      file
    )
  )
)

;; ============================================================
;; XDATA 存储：键值对格式为字符串 "KEY=VALUE"
;; ============================================================

(defun at-hotel:xd-app-item (xd app / hit)
  "在 XDATA 应用列表中查找 app，返回对应项。"
  "列表或 nil"
  "(at-hotel:xd-app-item xd \"AT_HOTEL\")"
  (setq hit nil)
  (foreach item xd
    (if (and (not hit)
             (listp item)
             (stringp (car item))
             (= (strcase (car item)) (strcase app)))
      (setq hit item)
    )
  )
  hit
)

(defun at-hotel:xd-get (ent app / item)
  "读取图元上指定 app 的 XDATA 字符串值表。"
  "字符串表或 nil"
  "(at-hotel:xd-get ent \"AT_HOTEL\")"
  (if (null ent)
    nil
    (progn
      (setq item (at-hotel:xd-app-item
                   (cdr (assoc -3 (entget ent '("*"))))
                   app))
      (if item
        (mapcar (function (lambda (x) (at-hotel:str (cdr x)))) (cdr item))
        nil
      )
    )
  )
)

(defun at-hotel:xd-set (ent app vals / xd newvals)
  "覆盖写入图元上指定 app 的 XDATA 字符串值表；成功返回 ent。"
  "ename 或 nil"
  "(at-hotel:xd-set ent \"AT_HOTEL\" '(\"NO=L1-101\"))"
  (if (or (null ent) (null app))
    nil
    (progn
      (regapp (strcase app))
      (setq newvals (mapcar (function (lambda (v) (cons 1000 (at-hotel:str v)))) vals))
      (setq xd (cdr (assoc -3 (entget ent '("*")))))
      (setq xd (vl-remove-if
                 (function
                   (lambda (x)
                     (and (listp x) (stringp (car x))
                          (= (strcase (car x)) (strcase app)))))
                 xd))
      (setq xd (append xd (list (cons (strcase app) newvals))))
      (entmod (append (entget ent) (list (cons -3 xd))))
      ent
    )
  )
)

(defun at-hotel:xd-remove (ent app / xd)
  "清空图元上指定 app 的 XDATA 值（保留应用节点）；成功返回 ent。"
  "ename 或 nil"
  "(at-hotel:xd-remove ent \"AT_HOTEL_OPEN\")"
  (if (or (null ent) (null app))
    nil
    (progn
      (setq xd (cdr (assoc -3 (entget ent '("*")))))
      (setq xd (mapcar
                 (function
                   (lambda (x)
                     (if (and (listp x) (stringp (car x))
                              (= (strcase (car x)) (strcase app)))
                       (cons (car x) nil)
                       x)))
                 xd))
      (entmod (append (entget ent) (list (cons -3 xd))))
      ent
    )
  )
)

(defun at-hotel:kv-get (vals key / pfx v hit res klen)
  "从 KEY=VALUE 字符串表中读取 key 的值。"
  "字符串"
  "(at-hotel:kv-get '(\"NO=L1-101\") \"NO\") => \"L1-101\""
  (setq klen (strlen (at-hotel:str key))
        pfx (strcat (strcase key) "=")
        hit nil
        res "")
  (foreach v vals
    (if (and (not hit)
             (stringp v)
             (>= (strlen v) (strlen pfx))
             (= (strcase (substr v 1 (strlen pfx))) (strcase pfx)))
      (setq res (substr v (1+ (strlen pfx))) hit T)
    )
  )
  res
)

(defun at-hotel:kv-put (vals key val / pfx out found v)
  "返回更新 key=val 后的 KEY=VALUE 字符串表（不修改原表）。"
  "字符串表"
  "(at-hotel:kv-put '(\"NO=L1-101\") \"NO\" \"L1-102\")"
  (setq pfx (strcat (strcase key) "=")
        out nil
        found nil)
  (foreach v vals
    (if (and (stringp v)
             (>= (strlen v) (strlen pfx))
             (= (strcase (substr v 1 (strlen pfx))) (strcase pfx)))
      (progn
        (setq out (cons (strcat pfx (at-hotel:str val)) out) found T)
      )
      (setq out (cons v out))
    )
  )
  (if (not found)
    (setq out (cons (strcat pfx (at-hotel:str val)) out))
  )
  (reverse out)
)

(defun at-hotel:get-kv (ent app key / vals)
  "读取图元 XDATA 中某个键的值。"
  "字符串"
  "(at-hotel:get-kv ent \"AT_HOTEL\" \"NO\")"
  (setq vals (at-hotel:xd-get ent app))
  (if vals (at-hotel:kv-get vals key) "")
)

(defun at-hotel:set-kv (ent app key val / vals)
  "写入图元 XDATA 中某个键的值；成功返回 ent。"
  "ename 或 nil"
  "(at-hotel:set-kv ent \"AT_HOTEL\" \"NO\" \"L1-101\")"
  (if (null ent)
    nil
    (progn
      (setq vals (at-hotel:xd-get ent app))
      (setq vals (at-hotel:kv-put vals key val))
      (at-hotel:xd-set ent app vals)
    )
  )
)

;; ============================================================
;; 房间边界与几何
;; ============================================================

(defun at-hotel:poly-points (ent / ed typ pts v)
  "读取 LWPOLYLINE/POLYLINE 的顶点表；不支持返回 nil。"
  "点表或 nil"
  "(at-hotel:poly-points (car (entsel)))"
  (if (null ent)
    nil
    (progn
      (setq ed (entget ent) typ (cdr (assoc 0 ed)) pts nil)
      (cond
        ((= typ "LWPOLYLINE")
          (foreach code ed
            (if (= 10 (car code))
              (setq pts (cons (cdr code) pts))
            )
          )
          (reverse pts)
        )
        ((= typ "POLYLINE")
          (setq v (entnext ent))
          (while (and v (setq ed (entget v))
                      (= "VERTEX" (cdr (assoc 0 ed))))
            (if (assoc 10 ed)
              (setq pts (cons (cdr (assoc 10 ed)) pts))
            )
            (setq v (entnext v))
          )
          (reverse pts)
        )
        (t nil)
      )
    )
  )
)

(defun at-hotel:closed-poly-p (ent / ed typ flag pts p1 p2)
  "判断图元是否为闭合多段线。"
  "T 或 nil"
  "(at-hotel:closed-poly-p (car (entsel)))"
  (if (null ent)
    nil
    (progn
      (setq ed (entget ent) typ (cdr (assoc 0 ed)))
      (cond
        ((or (= typ "LWPOLYLINE") (= typ "POLYLINE"))
          (setq flag (cdr (assoc 70 ed)))
          (if (and flag (/= 0 (logand 1 flag)))
            T
            (progn
              (setq pts (at-hotel:poly-points ent))
              (if (and pts (>= (length pts) 3))
                (progn
                  (setq p1 (car pts) p2 (car (reverse pts)))
                  (if (and (equal (car p1) (car p2) 1e-6)
                           (equal (cadr p1) (cadr p2) 1e-6))
                    T
                    nil
                  )
                )
                nil
              )
            )
          )
        )
        (t nil)
      )
    )
  )
)

(defun at-hotel:poly-area (pts / n i p q sum)
  "按鞋带公式计算闭合点表的面积（mm²）。"
  "实数"
  "(at-hotel:poly-area '((0 0) (100 0) (100 100) (0 100))) => 10000.0"
  (if (or (null pts) (< (length pts) 3))
    0.0
    (progn
      (setq n (length pts) i 0 sum 0.0)
      (while (< i n)
        (setq p (nth i pts)
              q (nth (rem (1+ i) n) pts)
              sum (+ sum (- (* (car p) (cadr q)) (* (car q) (cadr p))))
              i (1+ i))
      )
      (abs (/ sum 2.0))
    )
  )
)

(defun at-hotel:poly-centroid (pts / n sx sy)
  "点表简单平均中心（用于房间标注）。"
  "点表或 nil"
  "(at-hotel:poly-centroid '((0 0) (100 0) (100 100) (0 100)))"
  (if (or (null pts) (= (length pts) 0))
    nil
    (progn
      (setq n (length pts) sx 0.0 sy 0.0)
      (foreach p pts
        (setq sx (+ sx (car p)) sy (+ sy (cadr p)))
      )
      (list (/ sx n) (/ sy n))
    )
  )
)

(defun at-hotel:poly-bbox (pts / p minx miny maxx maxy)
  "点表包围盒 (minx miny maxx maxy)；空表返回 nil。"
  "四元表或 nil"
  "(at-hotel:poly-bbox '((0 0) (100 50)))"
  (if (null pts)
    nil
    (progn
      (setq p (car pts)
            minx (car p) miny (cadr p)
            maxx (car p) maxy (cadr p))
      (foreach p (cdr pts)
        (if (< (car p) minx) (setq minx (car p)))
        (if (< (cadr p) miny) (setq miny (cadr p)))
        (if (> (car p) maxx) (setq maxx (car p)))
        (if (> (cadr p) maxy) (setq maxy (cadr p)))
      )
      (list minx miny maxx maxy)
    )
  )
)

(defun at-hotel:poly-perimeter (pts / n i p q sum)
  "计算闭合点表周长（mm）。"
  "实数"
  "(at-hotel:poly-perimeter '((0 0) (1000 0) (1000 1000) (0 1000))) => 4000.0"
  (if (or (null pts) (< (length pts) 2))
    0.0
    (progn
      (setq n (length pts) i 0 sum 0.0)
      (while (< i n)
        (setq p (nth i pts)
              q (nth (rem (1+ i) n) pts)
              sum (+ sum (distance p q))
              i (1+ i))
      )
      sum
    )
  )
)

(defun at-hotel:poly-area-m2 (pts)
  "计算闭合点表面积，单位 m²（输入坐标 mm）。"
  "实数"
  "(at-hotel:poly-area-m2 '((0 0) (1000 0) (1000 1000) (0 1000))) => 1.0"
  (/ (at-hotel:poly-area pts) 1000000.0)
)

(defun at-hotel:points-move (pts dx dy)
  "点表整体平移 (dx,dy)。"
  "点表或 nil"
  "(at-hotel:points-move '((0 0) (1 1)) 10 20)"
  (if (null pts)
    nil
    (mapcar
      (function (lambda (p)
         (list (+ (car p) dx) (+ (cadr p) dy))))
      pts)
  )
)

(defun at-hotel:point-reflect (p p1 p2 / dx dy den tpar fx fy)
  "点 p 关于直线 p1→p2 的镜像点。"
  "点表"
  "(at-hotel:point-reflect '(1 2) '(0 0) '(10 0))"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        den (+ (* dx dx) (* dy dy)))
  (if (or (null p) (= den 0.0))
    p
    (progn
      (setq tpar (/ (float (+ (* (- (car p) (car p1)) dx)
                               (* (- (cadr p) (cadr p1)) dy)))
                    (float den))
            fx (+ (car p1) (* tpar dx))
            fy (+ (cadr p1) (* tpar dy)))
      (list (- (* 2.0 fx) (car p))
            (- (* 2.0 fy) (cadr p)))
    )
  )
)

(defun at-hotel:points-reflect (pts p1 p2)
  "点表关于直线 p1→p2 镜像。"
  "点表或 nil"
  "(at-hotel:points-reflect '((1 2)) '(0 0) '(10 0))"
  (if (null pts)
    nil
    (mapcar (function (lambda (p) (at-hotel:point-reflect p p1 p2))) pts)
  )
)

(defun at-hotel:ensure-layer (name color)
  "确保图层存在（不存在则创建）；返回图层名。"
  "字符串"
  "(at-hotel:ensure-layer \"AT-HOTEL-FFE\" 3)"
  (if (not (tblsearch "LAYER" name))
    (layer:make name color "Continuous" 0)
  )
  name
)

(defun at-hotel:set-entity-layer (ent lay / ed old)
  "把图元 ent 移动到图层 lay；成功返回 ent。"
  "ename 或 nil"
  "(at-hotel:set-entity-layer ent \"AT-HOTEL-ROOM\")"
  (if (or (null ent) (null lay))
    nil
    (progn
      (setq ed (entget ent))
      (if (setq old (assoc 8 ed))
        (entmod (subst (cons 8 lay) old ed))
        (entmod (append ed (list (cons 8 lay))))
      )
      ent
    )
  )
)

(defun at-hotel:make-line (p1 p2 layer / ent)
  "创建两点直线并可选设置图层。"
  "ename 或 nil"
  "(at-hotel:make-line '(0 0) '(100 0) \"AT-HOTEL-ELEV\")"
  (setq ent (entity:make-line
              (list (car p1) (cadr p1) 0.0)
              (list (car p2) (cadr p2) 0.0)))
  (if (and ent layer)
    (at-hotel:set-entity-layer ent layer)
  )
  ent
)

(defun at-hotel:make-text (str pt h layer / ent)
  "创建居中对齐文本并可选设置图层。"
  "ename 或 nil"
  "(at-hotel:make-text \"L1-101\" '(0 0) 250 \"AT-HOTEL-ANNO\")"
  (setq ent (entity:make-text str pt h 0 0.8 0 "MM"))
  (if (and ent layer)
    (at-hotel:set-entity-layer ent layer)
  )
  ent
)

(defun at-hotel:marker-set (ent app room part)
  "给标注/填充图元写入 XDATA（ROOM、PART）。"
  "ename 或 nil"
  "(at-hotel:marker-set ent \"AT_HOTEL_FINISH\" \"L1-101\" \"FLOOR\")"
  (if (null ent)
    nil
    (at-hotel:xd-set ent app
      (list (strcat "ROOM=" (at-hotel:str room))
            (strcat "PART=" (at-hotel:str part))))
  )
)

(defun at-hotel:delete-room-markers (room-no app / want typ ss i ent vals out)
  "删除指定房间在某 XDATA 应用下的标注/填充图元，返回删除数量。"
  "整数"
  "(at-hotel:delete-room-markers \"L1-101\" \"AT_HOTEL_LABEL\")"
  (setq want (strcase (at-hotel:trim (at-hotel:str room-no))) out 0)
  (if (/= want "")
    (foreach typ '("HATCH" "TEXT" "MTEXT" "LWPOLYLINE" "LINE")
      (setq ss (ssget "X" (list (cons 0 typ))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  vals (at-hotel:xd-get ent app))
            (if (and vals
                     (= (strcase (at-hotel:kv-get vals "ROOM")) want))
              (progn (entdel ent) (setq out (1+ out)))
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  out
)

(defun at-hotel:delete-all-markers (app / ss i ent vals out)
  "删除某 XDATA 应用下的全部标注/填充图元，返回删除数量。"
  "整数"
  "(at-hotel:delete-all-markers \"AT_HOTEL_FINISH\")"
  (setq out 0)
  (foreach typ '("HATCH" "TEXT" "MTEXT" "LWPOLYLINE" "LINE")
    (setq ss (ssget "X" (list (cons 0 typ))))
    (if ss
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i)
                vals (at-hotel:xd-get ent app))
          (if vals (progn (entdel ent) (setq out (1+ out))))
          (setq i (1+ i))
        )
      )
    )
  )
  out
)

(defun at-hotel:room-match-p (rec floor rtype / f r ff rt)
  "房间选择条件匹配：floor/rtype 为空、"*" 或 "ALL" 视为不限。"
  "T 或 nil"
  "(at-hotel:room-match-p rec \"L1\" \"STD-K\")"
  (setq f (strcase (at-hotel:trim (at-hotel:str floor)))
        r (strcase (at-hotel:trim (at-hotel:str rtype)))
        ff (strcase (at-hotel:str (at-hotel:record-get rec "FLOOR")))
        rt (strcase (at-hotel:str (at-hotel:record-get rec "TYPE"))))
  (if (and (or (= f "") (= f "*") (= f "ALL") (= f ff))
           (or (= r "") (= r "*") (= r "ALL") (= r rt)))
    T
    nil
  )
)

(defun at-hotel:make-poly (pts layer / ent)
  "用点表创建闭合 LWPOLYLINE，并可选设置图层。"
  "ename 或 nil"
  "(at-hotel:make-poly '((0 0) (100 0) (100 100)) \"AT-HOTEL-ROOM\")"
  (setq ent (entity:make-lwpolyline pts nil 0 1 0))
  (if (and ent layer)
    (at-hotel:set-entity-layer ent layer)
  )
  ent
)

(defun at-hotel:entity-bbox (ent / obj p1 p3 box)
  "获取图元包围盒 (minp maxp)；失败返回 nil。"
  "两点表或 nil"
  "(at-hotel:entity-bbox (car (entsel)))"
  (if (null ent)
    nil
    (progn
      (setq obj (vlax-ename->vla-object ent))
      (setq box (vl-catch-all-apply
                  (function (lambda () (vla-getboundingbox obj 'p1 'p3)))))
      (if (vl-catch-all-error-p box)
        nil
        (progn
          (setq p1 (vlax-safearray->list p1)
                p3 (vlax-safearray->list p3))
          (list p1 p3)
        )
      )
    )
  )
)

(defun at-hotel:point-in-poly-p (pt pts / n i j inside xi yi xj yj px py)
  "判断点是否在多边形内（射线法）。"
  "T 或 nil"
  "(at-hotel:point-in-poly-p '(50 50) '((0 0) (100 0) (100 100) (0 100)))"
  (if (or (null pt) (null pts) (< (length pts) 3))
    nil
    (progn
      (setq n (length pts)
            px (car pt)
            py (cadr pt)
            i 0
            j (1- n)
            inside nil)
      (while (< i n)
        (setq xi (car (nth i pts)) yi (cadr (nth i pts))
              xj (car (nth j pts)) yj (cadr (nth j pts)))
        (if (and (or (and (> yi py) (<= yj py))
                     (and (> yj py) (<= yi py)))
                 (< px (+ xi (/ (* (- xj xi) (- py yi))
                                (float (- yj yi))))))
          (setq inside (not inside))
        )
        (setq j i i (1+ i))
      )
      (if inside T nil)
    )
  )
)

(defun at-hotel:point-seg-info (p p1 p2 / x1 y1 x2 y2 dx dy l2 tt px py)
  "点到线段 p1→p2 的距离与投影距 p1 的距离，返回 (距离 投影距)。"
  "两点表"
  "(at-hotel:point-seg-info '(0 50) '(0 0) '(100 0))"
  (setq x1 (car p1) y1 (cadr p1)
        x2 (car p2) y2 (cadr p2)
        dx (- x2 x1) dy (- y2 y1)
        l2 (+ (* dx dx) (* dy dy)))
  (if (zerop l2)
    (list (distance p p1) 0.0)
    (progn
      (setq tt (/ (float (+ (* (- (car p) x1) dx)
                            (* (- (cadr p) y1) dy)))
                  (float l2)))
      (if (< tt 0.0) (setq tt 0.0))
      (if (> tt 1.0) (setq tt 1.0))
      (setq px (+ x1 (* tt dx))
            py (+ y1 (* tt dy)))
      (list (distance p (list px py)) (* tt (sqrt (float l2))))
    )
  )
)

(defun at-hotel:room-at-point (pt / rooms rec pts hit)
  "返回包含 pt 的房间记录；找不到返回 nil。"
  "房间记录或 nil"
  "(at-hotel:room-at-point '(1000 1000))"
  (setq hit nil rooms (at-hotel:room-scan))
  (foreach rec rooms
    (if (and (not hit)
             (at-hotel:point-in-poly-p pt (at-hotel:poly-points (at-hotel:record-get rec "ENT"))))
      (setq hit rec)
    )
  )
  hit
)

(defun at-hotel:set-entity-color (ent color / ed old)
  "设置图元 ACI 颜色（1~255）；成功返回 ent。"
  "ename 或 nil"
  "(at-hotel:set-entity-color ent 3)"
  (if (or (null ent) (null color))
    nil
    (progn
      (setq ed (entget ent))
      (if (setq old (assoc 62 ed))
        (entmod (subst (cons 62 color) old ed))
        (entmod (append ed (list (cons 62 color))))
      )
      ent
    )
  )
)

(defun at-hotel:finish-style (code / s pat scale palette idx total)
  "按饰面编号返回 (("PATTERN" . pat) ("SCALE" . scale) ("COLOR" . aci))。"
  "alist"
  "(at-hotel:finish-style \"ST-01\")"
  (setq s (strcase (at-hotel:trim (at-hotel:str code)))
        pat "ANSI31"
        scale 100.0
        palette '(2 3 4 5 6 8 9 30 40 140 150 210)
        total 0)
  (cond
    ((or (vl-string-search "STONE" s) (vl-string-search "ST-" s)
         (vl-string-search "石材" s))
      (setq pat "ANSI32" scale 120.0))
    ((or (vl-string-search "WOOD" s) (vl-string-search "WD" s)
         (vl-string-search "木" s))
      (setq pat "ANSI31" scale 60.0))
    ((or (vl-string-search "TILE" s) (vl-string-search "TL" s)
         (vl-string-search "砖" s) (vl-string-search "瓷" s))
      (setq pat "ANSI37" scale 150.0))
    ((or (vl-string-search "PAINT" s) (vl-string-search "PT" s)
         (vl-string-search "涂料" s) (vl-string-search "漆" s))
      (setq pat "ANSI31" scale 200.0))
    ((or (vl-string-search "METAL" s) (vl-string-search "MT" s)
         (vl-string-search "金属" s))
      (setq pat "ANSI33" scale 100.0))
    (t nil)
  )
  (if (= s "")
    (setq idx 0)
    (progn
      (setq idx 0)
      (foreach ch (vl-string->list s)
        (setq total (+ total (if (numberp ch) ch 0)))
      )
      (setq idx (rem total (length palette)))
    )
  )
  (list (cons "PATTERN" pat)
        (cons "SCALE" scale)
        (cons "COLOR" (nth idx palette)))
)

(defun at-hotel:make-hatch (boundary pattern scale color layer app room part /
                            hobj h-obj)
  "在闭合边界 boundary 上创建 HATCH（图案缺失时回退 ANSI31），返回图元名或 nil。"
  "ename 或 nil"
  "(at-hotel:make-hatch ent \"ANSI31\" 100.0 3 \"AT-HOTEL-FIN-FLOOR\" \"AT_HOTEL_FINISH\" \"L1-101\" \"FLOOR\")"
  (if (null boundary)
    nil
    (progn
      (setq hobj (vl-catch-all-apply 'entity:addhatch
                    (list (list boundary) nil pattern)))
      (if (or (null hobj) (vl-catch-all-error-p hobj))
        (setq hobj (vl-catch-all-apply 'entity:addhatch
                      (list (list boundary) nil "ANSI31")))
      )
      (if (or (null hobj) (vl-catch-all-error-p hobj))
        nil
        (progn
          (if (numberp scale)
            (vl-catch-all-apply 'vla-put-patternscale (list hobj scale))
          )
          (setq h-obj (if (= (type hobj) 'VLA-OBJECT)
                        (vlax-vla-object->ename hobj)
                        hobj))
          (if (null h-obj)
            nil
            (progn
              (if layer (at-hotel:set-entity-layer h-obj layer))
              (if color (at-hotel:set-entity-color h-obj color))
              (if (and app room)
                (at-hotel:marker-set h-obj app room part)
              )
              h-obj
            )
          )
        )
      )
    )
  )
)

;; ============================================================
;; 记录工具（房间/FF&E 使用字符串键的 alist）
;; ============================================================

(defun at-hotel:record-get (rec key / p)
  "读取字符串键 alist 的值。"
  "任意或 nil"
  "(at-hotel:record-get rec \"NO\")"
  (if (setq p (assoc key rec)) (cdr p) nil)
)

(defun at-hotel:str-compare (a b / sa sb i n ca cb out)
  "不区分大小写的字符串比较，返回 -1/0/1。"
  "整数"
  "(at-hotel:str-compare \"a\" \"b\") => -1"
  (setq sa (strcase (at-hotel:str a))
        sb (strcase (at-hotel:str b))
        n (min (strlen sa) (strlen sb))
        i 1
        out 0)
  (while (and (<= i n) (= out 0))
    (setq ca (ascii (substr sa i 1))
          cb (ascii (substr sb i 1)))
    (cond
      ((< ca cb) (setq out -1))
      ((> ca cb) (setq out 1))
    )
    (setq i (1+ i))
  )
  (if (= out 0)
    (cond
      ((< (strlen sa) (strlen sb)) (setq out -1))
      ((> (strlen sa) (strlen sb)) (setq out 1))
    )
  )
  out
)

(defun at-hotel:str-less-p (a b)
  "不区分大小写的字符串小于比较。"
  "T 或 nil"
  "(at-hotel:str-less-p \"a\" \"b\")"
  (< (at-hotel:str-compare a b) 0)
)

(defun at-hotel:record-set (rec key val)
  "设置字符串键 alist 的键值（返回新表）。"
  "alist"
  "(at-hotel:record-set rec \"NO\" \"L1-102\")"
  (if (assoc key rec)
    (subst (cons key val) (assoc key rec) rec)
    (append rec (list (cons key val)))
  )
)

(defun at-hotel:entity-attribs (ent / sub ed res)
  "读取块参照属性表 ((TAG . VALUE) ...)，TAG 大写；非块或无属性返回 nil。"
  "alist 或 nil"
  "(at-hotel:entity-attribs (car (entsel)))"
  (if ent
    (progn
      (setq sub (entnext ent) res nil)
      (while (and sub (setq ed (entget sub))
                  (/= "SEQEND" (cdr (assoc 0 ed))))
        (if (= "ATTRIB" (cdr (assoc 0 ed)))
          (setq res (cons (cons (strcase (at-hotel:str (cdr (assoc 2 ed))))
                                (if (cdr (assoc 1 ed)) (at-hotel:str (cdr (assoc 1 ed))) ""))
                          res))
        )
        (setq sub (entnext sub))
      )
      (reverse res)
    )
  )
)

(defun at-hotel:attrib-get (ent tag / p)
  "读取块属性值（不区分大小写）；没有返回空串。"
  "字符串"
  "(at-hotel:attrib-get ent \"ROOM\")"
  (if (setq p (assoc (strcase (at-hotel:str tag)) (at-hotel:entity-attribs ent)))
    (at-hotel:str (cdr p))
    ""
  )
)

;; ============================================================
;; 房间数据
;; ============================================================

(defun at-hotel:room-vals (rec)
  "把房间记录转成 XDATA 的 KEY=VALUE 字符串表。"
  "字符串表"
  "(at-hotel:room-vals rec)"
  (list
    (strcat "NO=" (at-hotel:str (at-hotel:record-get rec "NO")))
    (strcat "TYPE=" (at-hotel:str (at-hotel:record-get rec "TYPE")))
    (strcat "FLOOR=" (at-hotel:str (at-hotel:record-get rec "FLOOR")))
    (strcat "SCHEME=" (at-hotel:str (at-hotel:record-get rec "SCHEME")))
    (strcat "BRAND=" (at-hotel:str (at-hotel:record-get rec "BRAND")))
    (strcat "FIN_FLOOR=" (at-hotel:str (at-hotel:record-get rec "FIN_FLOOR")))
    (strcat "FIN_WALL=" (at-hotel:str (at-hotel:record-get rec "FIN_WALL")))
    (strcat "FIN_CEILING=" (at-hotel:str (at-hotel:record-get rec "FIN_CEILING")))
    (strcat "FIN_SKIRTING=" (at-hotel:str (at-hotel:record-get rec "FIN_SKIRTING")))
    (strcat "FIN_WET=" (at-hotel:str (at-hotel:record-get rec "FIN_WET")))
    (strcat "FIN_TRIM=" (at-hotel:str (at-hotel:record-get rec "FIN_TRIM")))
  )
)

(defun at-hotel:room-record-from-vals (ent vals / no)
  "由房间 XDATA 值表和边界图元构造房间记录。"
  "alist 或 nil"
  "(at-hotel:room-record-from-vals ent vals)"
  (setq no (at-hotel:kv-get vals "NO"))
  (if (= no "")
    nil
    (list
      (cons "ENT" ent)
      (cons "NO" no)
      (cons "TYPE" (at-hotel:kv-get vals "TYPE"))
      (cons "FLOOR" (at-hotel:kv-get vals "FLOOR"))
      (cons "SCHEME" (at-hotel:kv-get vals "SCHEME"))
      (cons "BRAND" (at-hotel:kv-get vals "BRAND"))
      (cons "AREA" (at-hotel:poly-area-m2 (at-hotel:poly-points ent)))
      (cons "FIN_FLOOR" (at-hotel:kv-get vals "FIN_FLOOR"))
      (cons "FIN_WALL" (at-hotel:kv-get vals "FIN_WALL"))
      (cons "FIN_CEILING" (at-hotel:kv-get vals "FIN_CEILING"))
      (cons "FIN_SKIRTING" (at-hotel:kv-get vals "FIN_SKIRTING"))
      (cons "FIN_WET" (at-hotel:kv-get vals "FIN_WET"))
      (cons "FIN_TRIM" (at-hotel:kv-get vals "FIN_TRIM"))
    )
  )
)

(defun at-hotel:room-record (ent / vals)
  "读取房间边界图元上的房间记录；不是房间返回 nil。"
  "alist 或 nil"
  "(at-hotel:room-record (car (entsel)))"
  (setq vals (at-hotel:xd-get ent "AT_HOTEL"))
  (if vals (at-hotel:room-record-from-vals ent vals) nil)
)

(defun at-hotel:room-p (ent)
  "判断图元是否已登记为酒店房间。"
  "T 或 nil"
  "(at-hotel:room-p ent)"
  (if (at-hotel:room-record ent) T nil)
)

(defun at-hotel:room-less-p (a b / fa fb na nb)
  "房间按楼层、房号排序的比较函数。"
  "T 或 nil"
  "(at-hotel:room-less-p a b)"
  (setq fa (at-hotel:str (at-hotel:record-get a "FLOOR"))
        fb (at-hotel:str (at-hotel:record-get b "FLOOR"))
        na (at-hotel:str (at-hotel:record-get a "NO"))
        nb (at-hotel:str (at-hotel:record-get b "NO")))
  (if (not (= fa fb))
    (at-hotel:str-less-p fa fb)
    (at-hotel:str-less-p na nb)
  )
)

(defun at-hotel:room-insert (lst rec / before rest done)
  "把 rec 插入已排序房间表。"
  "房间记录表"
  "(at-hotel:room-insert lst rec)"
  (setq before nil rest lst done nil)
  (while (and rest (not done))
    (if (at-hotel:room-less-p rec (car rest))
      (setq before (append before (list rec)) done T)
      (setq before (append before (list (car rest))) rest (cdr rest))
    )
  )
  (if done
    (append before rest)
    (append before (list rec))
  )
)

(defun at-hotel:room-sort (lst / out rec)
  "房间记录表按楼层、房号排序。"
  "房间记录表"
  "(at-hotel:room-sort lst)"
  (setq out nil)
  (foreach rec lst
    (setq out (at-hotel:room-insert out rec))
  )
  out
)

(defun at-hotel:room-scan (/ out typ ss i ent rec)
  "扫描当前图形中所有酒店房间，返回按楼层/房号排序的记录表（内部）。"
  "房间记录表"
  "(at-hotel:room-scan)"
  (setq out nil)
  (foreach typ '("LWPOLYLINE" "POLYLINE")
    (setq ss (ssget "X" (list (cons 0 typ))))
    (if ss
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i))
          (if (setq rec (at-hotel:room-record ent))
            (setq out (cons rec out))
          )
          (setq i (1+ i))
        )
      )
    )
  )
  (at-hotel:room-sort out)
)

(defun at-hotel:room-find (room-no / want hit typ ss i ent rec no)
  "按房号查找房间记录（不区分大小写）。"
  "alist 或 nil"
  "(at-hotel:room-find \"L1-101\")"
  (setq want (strcase (at-hotel:trim (at-hotel:str room-no))) hit nil)
  (if (= want "")
    nil
    (progn
      (foreach typ '("LWPOLYLINE" "POLYLINE")
        (if (not hit)
          (progn
            (setq ss (ssget "X" (list (cons 0 typ))))
            (if ss
              (progn
                (setq i 0)
                (while (and (< i (sslength ss)) (not hit))
                  (setq ent (ssname ss i))
                  (setq rec (at-hotel:room-record ent))
                  (if rec
                    (progn
                      (setq no (strcase (at-hotel:str (at-hotel:record-get rec "NO"))))
                      (if (= no want) (setq hit rec))
                    )
                  )
                  (setq i (1+ i))
                )
              )
            )
          )
        )
      )
      hit
    )
  )
)

(defun at-hotel:next-room-no (room-no / s n i digits width num nxt c)
  "房号末尾数字 +1，保留补零宽度；无数字时追加 -1。"
  "字符串"
  "(at-hotel:next-room-no \"L1-101\") => \"L1-102\""
  (setq s (at-hotel:str room-no) n (strlen s) i n)
  (setq c (if (> i 0) (ascii (substr s i 1)) 0))
  (while (and (> i 0) (>= c 48) (<= c 57))
    (setq i (1- i))
    (setq c (if (> i 0) (ascii (substr s i 1)) 0))
  )
  (setq digits (substr s (+ i 1)) width (strlen digits))
  (if (= width 0)
    (strcat s "-1")
    (progn
      (setq num (atoi digits) nxt (itoa (1+ num)))
      (while (< (strlen nxt) width)
        (setq nxt (strcat "0" nxt))
      )
      (strcat (if (> i 0) (substr s 1 i) "") nxt)
    )
  )
)

(defun at-hotel:finish-key (key / k)
  "把饰面部位名称规范为 FLOOR/WALL/CEILING/SKIRTING/WET/TRIM。"
  "字符串或 nil"
  "(at-hotel:finish-key \"墙面\") => \"WALL\""
  (setq k (strcase (at-hotel:trim (at-hotel:str key))))
  (cond
    ((member k '("FLOOR" "地面" "楼地面")) "FLOOR")
    ((member k '("WALL" "墙面" "墙体")) "WALL")
    ((member k '("CEILING" "CEIL" "天花" "顶面")) "CEILING")
    ((member k '("SKIRTING" "SKIRT" "踢脚" "踢脚线")) "SKIRTING")
    ((member k '("WET" "防水" "卫生间")) "WET")
    ((member k '("TRIM" "收口" "收边")) "TRIM")
    (t nil)
  )
)

(defun at-hotel:finish-xkey (key / k)
  "饰面部位对应的 XDATA 键。"
  "字符串或 nil"
  "(at-hotel:finish-xkey \"wall\") => \"FIN_WALL\""
  (if (setq k (at-hotel:finish-key key))
    (strcat "FIN_" k)
    nil
  )
)

(defun at-hotel:room-finish-value (rec key / k)
  "读取房间记录中指定部位的饰面编号。"
  "字符串"
  "(at-hotel:room-finish-value rec \"floor\")"
  (if (setq k (at-hotel:finish-key key))
    (at-hotel:str (at-hotel:record-get rec (strcat "FIN_" k)))
    ""
  )
)

(princ "\n;; at-hotel 核心工具已加载。\n")
(princ)
