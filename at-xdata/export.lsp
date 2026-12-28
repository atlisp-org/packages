;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-xdata 导出：把扩展数据导出为 CSV / JSON，供外部核对
;; 无交互入口，方便 MCP eval_lisp / Agent 直接调用。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require '(xdata:*))

(defun at-xdata:ss-to-list (ss / i out)
  "把选择集转为图元名列表。"
  "ename 列表"
  "(at-xdata:ss-to-list (ssget))"
  (setq i 0
        out nil)
  (while (< i (sslength ss))
    (setq out (cons (ssname ss i) out)
          i (1+ i)))
  (reverse out))

(defun at-xdata:collect-ents (ents / ss)
  "把 ename/选择集/ename 列表/nil 规范化为 ename 列表；nil 表示图中所有含 XData 的图元。"
  "ename 列表或 nil"
  "(at-xdata:collect-ents (ssget))"
  (cond
    ((null ents)
     (setq ss (ssget "x" '((-3 ("*")))))
     (if ss (at-xdata:ss-to-list ss)))
    ((eq 'ENAME (type ents))
     (list ents))
    ((eq 'PICKSET (type ents))
     (at-xdata:ss-to-list ents))
    ((vl-consp ents)
     ents)
    (t nil)))

(defun at-xdata:value-type-name (value)
  "返回扩展数据值的类型名称字符串。"
  "类型字符串"
  "(at-xdata:value-type-name \"hi\") => \"string\""
  (cond
    ((eq 'STR (type value)) "string")
    ((eq 'INT (type value)) "int")
    ((eq 'REAL (type value)) "real")
    ((vl-consp value) "list")
    ((null value) "null")
    (t "unknown")))

(defun at-xdata:value->text (value)
  "把扩展数据值转为文本（列表用 prin1 表示）。"
  "字符串"
  "(at-xdata:value->text 3.5) => \"3.5\""
  (cond
    ((null value) "")
    ((eq 'STR (type value)) value)
    ((eq 'INT (type value)) (itoa value))
    ((eq 'REAL (type value)) (vl-princ-to-string value))
    (t (vl-prin1-to-string value))))

(defun at-xdata:string-replace-all (str old new / pos out start)
  "把字符串 str 中所有 old 替换为 new。"
  "字符串"
  "(at-xdata:string-replace-all \"a\\\"b\" \"\\\"\" \"\\\"\\\"\")"
  (if (or (null str) (null old) (= old ""))
      str
      (progn
        (setq out ""
              start 0)
        (while (setq pos (vl-string-search old str start))
          (setq out (strcat out (substr str (1+ start) (- pos start)) new)
                start (+ pos (strlen old))))
        (strcat out
                (if (< start (strlen str))
                    (substr str (1+ start))
                    "")))))

(defun at-xdata:csv-cell (value / s)
  "把单元格转为 CSV 字段（始终加双引号并转义内部引号）。"
  "带引号的字符串"
  "(at-xdata:csv-cell \"a,b\") => \"\\\"a,b\\\"\""
  (setq s (at-xdata:value->text value))
  (strcat "\""
          (at-xdata:string-replace-all s "\"" "\"\"")
          "\""))

(defun at-xdata:entity-xdata-rows (ent / info data handle etype rows)
  "生成单个图元的 CSV 行数据（不含表头），每行对应一个 XData 值。"
  "字符串列表"
  "(at-xdata:entity-xdata-rows (car (entsel)))"
  (setq info (entget ent))
  (if info
      (progn
        (setq handle (cdr (assoc 5 info))
              etype (cdr (assoc 0 info))
              data (at-xdata:ai-get ent)
              rows nil)
        (foreach app data
          (foreach pair (cdr app)
            (setq rows
                  (cons
                    (strcat
                      (at-xdata:csv-cell handle) ","
                      (at-xdata:csv-cell etype) ","
                      (at-xdata:csv-cell (car app)) ","
                      (itoa (car pair)) ","
                      (at-xdata:csv-cell (at-xdata:value-type-name (cdr pair))) ","
                      (at-xdata:csv-cell (cdr pair)))
                    rows))))
        (reverse rows))))

(defun at-xdata:csv-lines (ents / outs)
  "生成扩展数据 CSV 文本行列表（含表头）。"
  "字符串列表"
  "(at-xdata:csv-lines (at-xdata:collect-ents nil))"
  (setq outs (list "handle,entity_type,appid,code,value_type,value"))
  (foreach ent (at-xdata:collect-ents ents)
    (foreach ln (at-xdata:entity-xdata-rows ent)
      (setq outs (append outs (list ln)))))
  outs)

(defun at-xdata:hex2 (n / digits hi lo)
  "把 0-255 的整数转为两位十六进制字符串。"
  "两位十六进制字符串"
  "(at-xdata:hex2 10) => \"0a\""
  (setq digits "0123456789abcdef"
        hi (/ n 16)
        lo (rem n 16))
  (strcat (substr digits (1+ hi) 1)
          (substr digits (1+ lo) 1)))

(defun at-xdata:json-escape (str / i ch code out)
  "转义 JSON 字符串中的双引号、反斜杠与控制字符。"
  "转义后的字符串"
  "(at-xdata:json-escape \"a\\\"b\") => \"a\\\\\\\"b\""
  (setq out ""
        i 1)
  (if (eq 'STR (type str))
      (while (<= i (strlen str))
        (setq ch (substr str i 1)
              code (ascii ch))
        (setq out
              (strcat
                out
                (cond
                  ((= code 34) "\\\"")
                  ((= code 92) "\\\\")
                  ((= code 8) "\\b")
                  ((= code 12) "\\f")
                  ((= code 10) "\\n")
                  ((= code 13) "\\r")
                  ((= code 9) "\\t")
                  ((and (< code 32) (>= code 0))
                   (strcat "\\u00" (at-xdata:hex2 code)))
                  (t ch))))
        (setq i (1+ i))))
  out)

(defun at-xdata:json-quote (str)
  "返回带双引号的 JSON 字符串字面量。"
  "JSON 字符串"
  "(at-xdata:json-quote \"hi\") => \"\\\"hi\\\"\""
  (strcat "\"" (at-xdata:json-escape str) "\""))

(defun at-xdata:json-value (value)
  "把扩展数据值序列化为 JSON 值文本。"
  "JSON 文本"
  "(at-xdata:json-value 3.5) => \"3.5\""
  (cond
    ((null value) "null")
    ((eq 'STR (type value)) (at-xdata:json-quote value))
    ((eq 'INT (type value)) (itoa value))
    ((eq 'REAL (type value)) (vl-princ-to-string value))
    (t (at-xdata:json-quote (vl-prin1-to-string value)))))

(defun at-xdata:entity-json (ent / info handle etype data app-parts value-parts)
  "生成单个图元的 JSON 对象文本。"
  "JSON 字符串"
  "(at-xdata:entity-json (car (entsel)))"
  (setq info (entget ent))
  (if info
      (progn
        (setq handle (cdr (assoc 5 info))
              etype (cdr (assoc 0 info))
              data (at-xdata:ai-get ent)
              app-parts nil)
        (foreach app data
          (setq value-parts nil)
          (foreach pair (cdr app)
            (setq value-parts
                  (append value-parts
                          (list
                            (strcat
                              "{\"code\":" (itoa (car pair))
                              ",\"type\":" (at-xdata:json-quote (at-xdata:value-type-name (cdr pair)))
                              ",\"value\":" (at-xdata:json-value (cdr pair))
                              "}")))))
          (setq app-parts
                (append app-parts
                        (list
                          (strcat
                            "{\"appid\":" (at-xdata:json-quote (car app))
                            ",\"values\":[" (at-xdata:join value-parts ",") "]}")))
                value-parts nil))
        (strcat
          "{\"handle\":" (at-xdata:json-quote handle)
          ",\"type\":" (at-xdata:json-quote etype)
          ",\"xdata\":[" (at-xdata:join app-parts ",") "]}"))))

(defun at-xdata:join (lst sep / out first)
  "用分隔符连接字符串列表。"
  "字符串"
  "(at-xdata:join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq out ""
        first t)
  (foreach item lst
    (if first
        (setq out item
              first nil)
        (setq out (strcat out sep item))))
  out)

(defun at-xdata:ai-export-csv (ents filename / lines)
  "AI 入口：把图元扩展数据导出为 CSV。
  ents 可以是 ename、选择集、ename 列表或 nil（图中所有含 XData 的图元）。
  filename 为 nil 时返回 CSV 文本字符串；否则写入文件并返回文件路径，失败返回 nil。"
  "CSV 字符串或文件路径，失败返回 nil"
  "(at-xdata:ai-export-csv nil \"/tmp/xdata.csv\")"
  (setq lines (at-xdata:csv-lines ents))
  (if filename
      (at-xdata:write-lines filename lines)
      (at-xdata:join lines "\n")))

(defun at-xdata:ai-export-json (ents filename / objs obj content)
  "AI 入口：把图元扩展数据导出为 JSON 数组。
  ents 可以是 ename、选择集、ename 列表或 nil（图中所有含 XData 的图元）。
  filename 为 nil 时返回 JSON 文本字符串；否则写入文件并返回文件路径，失败返回 nil。"
  "JSON 字符串或文件路径，失败返回 nil"
  "(at-xdata:ai-export-json nil \"/tmp/xdata.json\")"
  (setq objs nil)
  (foreach ent (at-xdata:collect-ents ents)
    (setq obj (at-xdata:entity-json ent))
    (if obj
        (setq objs (append objs (list obj)))))
  (setq content (strcat "[" (at-xdata:join objs ",") "]"))
  (if filename
      (at-xdata:write-lines filename (list content))
      content))

(defun at-xdata:write-lines (filename lines / fp)
  "把字符串列表逐行写入文件，成功返回文件名，失败返回 nil。"
  "文件名或 nil"
  "(at-xdata:write-lines \"/tmp/a.txt\" '(\"abc\"))"
  (setq fp (open filename "w"))
  (if fp
      (progn
        (foreach ln lines
          (write-line ln fp))
        (close fp)
        filename)))
