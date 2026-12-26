;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim/clash-report.lsp — 碰撞结构化报告（JSON/CSV）
;; 基于 at-bim:elem-bbox 的 AABB 粗检；schema atlisp.bim-clash.v1。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "碰撞报告" "(at-bim:clash-report-ui)")

(defun at-bim:--clash-opt (opts key default / p)
  "读取字符串键选项。"
  "任意值"
  "(at-bim:--clash-opt '((\"min-volume\" . 1.0)) \"min-volume\" 0.0)"
  (setq p (if (listp opts) (assoc key opts) nil))
  (if p (cdr p) default))

(defun at-bim:--clash-pad2 (n)
  "两位数补零。"
  "字符串"
  "(at-bim:--clash-pad2 3)"
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun at-bim:--clash-ts (/ c d tm)
  "本地时间 ISO 8601。"
  "字符串"
  "(at-bim:--clash-ts)"
  (setq c (getvar "CDATE") d (fix c) tm (fix (* (- c d) 1000000)))
  (strcat (itoa (/ d 10000)) "-" (at-bim:--clash-pad2 (rem (/ d 100) 100)) "-"
          (at-bim:--clash-pad2 (rem d 100)) "T" (at-bim:--clash-pad2 (/ tm 10000)) ":"
          (at-bim:--clash-pad2 (rem (/ tm 100) 100)) ":" (at-bim:--clash-pad2 (rem tm 100))))

(defun at-bim:clash-pairs (level / items b d n i j res x0 y0 z0 x1 y1 z1 vol)
  "返回碰撞对列表：((idA clsA enameA idB clsB enameB bbox overlap-volume level) ...)。
   level nil=全部楼层；排除 SPACE；AABB 粗检。"
  "list"
  "(at-bim:clash-pairs \"L1\")"
  (setq items nil)
  (foreach e (at-bim:elems nil)
    (setq d (at-bim:get-data e))
    (if (and d (not (equal (cdr (assoc "CLASS" d)) "SPACE")))
        (progn
          (setq b (at-bim:elem-bbox d))
          (if (and b (or (null level)
                         (equal (cdr (assoc "LEVEL" d)) level)))
              (setq items (cons (append b (list e
                                                (cdr (assoc "ID" d))
                                                (cdr (assoc "CLASS" d))
                                                (cdr (assoc "LEVEL" d))))
                                items))))))
  (setq items (vl-sort items (function (lambda (a b) (< (car a) (car b)))))
        n (length items)
        i 0
        res nil)
  (while (< i n)
    (setq j (1+ i))
    (while (and (< j n) (< (car (nth j items)) (nth 3 (nth i items))))
      (setq x0 (max (nth 0 (nth i items)) (nth 0 (nth j items)))
            y0 (max (nth 1 (nth i items)) (nth 1 (nth j items)))
            z0 (max (nth 2 (nth i items)) (nth 2 (nth j items)))
            x1 (min (nth 3 (nth i items)) (nth 3 (nth j items)))
            y1 (min (nth 4 (nth i items)) (nth 4 (nth j items)))
            z1 (min (nth 5 (nth i items)) (nth 5 (nth j items)))
            vol (if (and (> x1 x0) (> y1 y0) (> z1 z0))
                    (* (- x1 x0) (- y1 y0) (- z1 z0))
                    nil))
      (if vol
          (setq res (cons (list (nth 7 (nth i items))
                                (nth 8 (nth i items))
                                (nth 6 (nth i items))
                                (nth 7 (nth j items))
                                (nth 8 (nth j items))
                                (nth 6 (nth j items))
                                (list x0 y0 z0 x1 y1 z1)
                                vol
                                (nth 9 (nth i items)))
                          res)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (reverse res))

(defun at-bim:--clash-row (pair / bbox)
  "内部碰撞对 → 字符串键行 alist。"
  "alist"
  "(at-bim:--clash-row (car (at-bim:clash-pairs nil)))"
  (setq bbox (nth 6 pair))
  (list (cons "id-a" (nth 0 pair))
        (cons "handle-a" (cdr (assoc 5 (entget (nth 2 pair)))))
        (cons "class-a" (nth 1 pair))
        (cons "id-b" (nth 3 pair))
        (cons "handle-b" (cdr (assoc 5 (entget (nth 5 pair)))))
        (cons "class-b" (nth 4 pair))
        (cons "level" (if (nth 8 pair) (nth 8 pair) ""))
        (cons "overlap-volume" (nth 7 pair))
        (cons "bbox" bbox)))

(defun at-bim:ai-clash-report (level opts / pairs minv rows row)
  "AI 入口：碰撞结构化报告（schema atlisp.bim-clash.v1）。
   level: nil=全部楼层/楼层 ID；opts: alist，可传 \"min-volume\"。
   return: alist（schema/generated/level/total/pairs）。"
  "alist"
  "(at-bim:ai-clash-report nil nil)"
  (setq pairs (at-bim:clash-pairs level)
        minv (at-bim:--clash-opt opts "min-volume" 0.0)
        rows nil)
  (if (not (numberp minv)) (setq minv 0.0))
  (foreach p pairs
    (if (>= (nth 7 p) minv)
        (setq rows (cons (at-bim:--clash-row p) rows))))
  (list (cons "schema" "atlisp.bim-clash.v1")
        (cons "generated" (at-bim:--clash-ts))
        (cons "level" (if level level ""))
        (cons "total" (length rows))
        (cons "pairs" (reverse rows))))

;; ---------- JSON/CSV 导出（内置编码） ----------

(defun at-bim:--clash-json-esc (s / out i n c ch)
  "JSON 字符串转义。"
  "字符串"
  "(at-bim:--clash-json-esc \"a\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond ((= c 34) "\\\"") ((= c 92) "\\\\")
                                ((= c 10) "\\n") ((= c 13) "\\r")
                                ((= c 9) "\\t") (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-bim:--clash-json-alist-p (v / ok p)
  "字符串键 alist 判断。"
  "T 或 nil"
  "(at-bim:--clash-json-alist-p '((\"a\" . 1)))"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (foreach p v
        (if (not (and (vl-consp p) (stringp (car p)))) (setq ok nil))))
  ok)

(defun at-bim:--clash-json-encode (v / out)
  "极简 JSON 编码。"
  "字符串"
  "(at-bim:--clash-json-encode '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= 'str (type v)) (at-bim:--clash-json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= 'sym (type v)) (at-bim:--clash-json-esc (vl-symbol-name v)))
    ((listp v)
     (if (at-bim:--clash-json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-bim:--clash-json-esc (car p)) ":"
                               (at-bim:--clash-json-encode (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-bim:--clash-json-encode x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun at-bim:--clash-open-write (path / fp)
  "UTF-8 写打开（失败回退）。"
  "文件对象或 nil"
  "(at-bim:--clash-open-write \"d:/a.json\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-bim:--clash-csv-cell (v / s)
  "CSV 单元格。"
  "字符串"
  "(at-bim:--clash-csv-cell \"a\")"
  (setq s (cond ((null v) "")
                ((stringp v) v)
                ((numberp v) (rtos v 2 2))
                (t (vl-princ-to-string v))))
  (if (vl-string-search "," s)
      (strcat "\"" (vl-string-translate "\"" "\"\"" s) "\"")
      s))

(defun at-bim:ai-clash-export (path level opts / rep fp rows)
  "AI 入口：碰撞报告导出 JSON/CSV，返回路径；失败 nil。"
  "字符串或 nil"
  "(at-bim:ai-clash-export \"d:/clash.json\" nil nil)"
  (if (or (null path) (not (stringp path)) (= path ""))
      (progn (princ "\nat-bim:ai-clash-export: 路径无效。") nil)
      (progn
        (setq rep (at-bim:ai-clash-report level opts)
              fp (at-bim:--clash-open-write path))
        (if (null fp)
            (progn (princ (strcat "\nat-bim:ai-clash-export: 无法写入 " path)) nil)
            (if (= ".CSV" (strcase (if (vl-filename-extension path)
                                       (vl-filename-extension path) "")))
                (progn
                  (write-line "id-a,class-a,id-b,class-b,level,overlap-volume,handle-a,handle-b" fp)
                  (foreach r (cdr (assoc "pairs" rep))
                    (write-line
                     (strcat (at-bim:--clash-csv-cell (cdr (assoc "id-a" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "class-a" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "id-b" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "class-b" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "level" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "overlap-volume" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "handle-a" r))) ","
                             (at-bim:--clash-csv-cell (cdr (assoc "handle-b" r))))
                     fp))
                  (close fp)
                  path)
                (progn
                  (write-line (at-bim:--clash-json-encode rep) fp)
                  (close fp)
                  path))))))

(defun at-bim:clash-report-ui (/ res)
  "交互：打印碰撞结构化报告摘要，返回报告 alist。"
  "alist"
  "(at-bim:clash-report-ui)"
  (setq res (at-bim:ai-clash-report nil nil))
  (princ (strcat "\n[BIM 碰撞] " (itoa (cdr (assoc "total" res))) " 对"))
  (foreach r (cdr (assoc "pairs" res))
    (princ (strcat "\n  " (cdr (assoc "id-a" r)) "[" (cdr (assoc "class-a" r))
                   "] × " (cdr (assoc "id-b" r)) "[" (cdr (assoc "class-b" r))
                   "] 重叠体积 " (rtos (cdr (assoc "overlap-volume" r)) 2 1))))
  res)

(princ)
