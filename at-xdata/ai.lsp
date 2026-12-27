;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-xdata AI 入口：无交互读取/写入/删除扩展数据
;; 供 MCP eval_lisp / Agent 直接调用，不依赖 DCL 或选择集。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require '(xdata:* entity:*))

(defun at-xdata:ai-get (ent)
  "AI 入口：读取图元的全部扩展数据。
  返回 ((APPID . ((码 . 值) ...)) ...)，无扩展数据返回 nil。"
  "扩展数据 alist 或 nil"
  "(at-xdata:ai-get (car (entsel)))"
  (if ent
      (cdr (assoc -3 (entget ent '("*"))))
      nil))

(defun at-xdata:ai-set (ent appid values / normalized pairs)
  "AI 入口：向图元写入扩展数据（已有 APPID 时追加）。
  values 可以是单值或值列表（字符串/整数/实数）；
  也可用 (组码 . 值) 或 (组码 值) 显式指定 DXF 组码，
  按 1000/1040/1070/1071 做类型转换后写入。
  返回写入后的扩展数据 alist，转换或写入失败返回 nil 且不改图元。"
  "扩展数据 alist 或 nil"
  "(at-xdata:ai-set (car (entsel)) \"MYAPP\" '((1070 . \"42\") (1040 . \"3.5\") (1000 . \"hi\")))"
  (if (and ent appid)
      (progn
        (setq normalized (at-xdata:normalize-values values))
        (if (eq 'ok (car normalized))
            (progn
              (setq pairs (cdr normalized))
              (if (at-xdata:write-xdata ent appid pairs)
                  (at-xdata:ai-get ent)
                  (progn
                    (princ "at-xdata:ai-set 写入失败")
                    nil)))
            (progn
              (princ (cdr normalized))
              nil)))
      (progn
        (princ "at-xdata:ai-set ent/appid 不能为空")
        nil)))

(defun at-xdata:ai-remove (ent appid)
  "AI 入口：删除图元指定 APPID 的扩展数据，返回剩余扩展数据 alist。"
  "扩展数据 alist 或 nil"
  "(at-xdata:ai-remove (car (entsel)) \"MYAPP\")"
  (if (and ent appid)
      (progn
        (xdata:remove-appid ent appid)
        (at-xdata:ai-get ent))
      nil))

(defun at-xdata:ai-remove-all (ent)
  "AI 入口：删除图元全部扩展数据，返回 t。"
  "T 或 nil"
  "(at-xdata:ai-remove-all (car (entsel)))"
  (if ent
      (progn (xdata:remove-all ent) t)
      nil))

(defun at-xdata:ai-appids (ent / data)
  "AI 入口：返回图元上所有扩展数据 APPID 字符串列表。"
  "字符串列表或 nil"
  "(at-xdata:ai-appids (car (entsel)))"
  (setq data (at-xdata:ai-get ent))
  (if data (mapcar 'car data) nil))

;; ---------------------------------------------------------------------------
;; DXF 组码类型转换：1000 字符串 / 1040 实数 / 1070 短整数 / 1071 长整数
;; ---------------------------------------------------------------------------

(defun at-xdata:dxf-code (code / s)
  "将 DXF 组码规范化为整数：1000/1040/1070/1071。"
  "整数或 nil"
  "(at-xdata:dxf-code \"1070\") => 1070"
  (cond
    ((eq 'INT (type code))
     (if (member code '(1000 1040 1070 1071)) code nil))
    ((eq 'STR (type code))
     (setq s (vl-string-trim " \t\r\n" code))
     (cond
       ((= s "1000") 1000)
       ((= s "1040") 1040)
       ((= s "1070") 1070)
       ((= s "1071") 1071)
       (t nil)))
    (t nil)))

(defun at-xdata:normalize-decimal (s / sign rest)
  "规范数字字符串为 atof 可解析形式（补 0 前缀/后缀、去正号）。"
  "字符串"
  "(at-xdata:normalize-decimal \"+.5\") => \"0.5\""
  (setq s (vl-string-trim " \t\r\n" s))
  (cond
    ((= (substr s 1 1) "-")
     (setq sign "-"
           rest (substr s 2)))
    ((= (substr s 1 1) "+")
     (setq sign ""
           rest (substr s 2)))
    (t
     (setq sign ""
           rest s)))
  (if (and (> (strlen rest) 0) (= (substr rest 1 1) "."))
      (setq rest (strcat "0" rest)))
  (if (and (> (strlen rest) 0)
           (= (substr rest (strlen rest) 1) "."))
      (setq rest (strcat rest "0")))
  (strcat sign rest))

(defun at-xdata:number-string-p (s / i len ch prev digits dot-seen exp-seen
                                   exp-digits ok)
  "判断字符串是否为合法十进制数字（可带符号、小数与指数）。"
  "T 或 nil"
  "(at-xdata:number-string-p \" -12.5 \") => T"
  (setq s (vl-string-trim " \t\r\n" s)
        len (strlen s))
  (if (= len 0)
      nil
      (progn
        (setq i 1 digits 0 dot-seen nil exp-seen nil exp-digits 0
              prev "" ok t)
        (if (or (= (substr s 1 1) "+") (= (substr s 1 1) "-"))
            (setq i 2))
        (while (and ok (<= i len))
          (setq ch (substr s i 1))
          (cond
            ((not (null (vl-string-search ch "0123456789")))
             (setq digits (1+ digits))
             (if exp-seen (setq exp-digits (1+ exp-digits))))
            ((and (or (= ch "+") (= ch "-"))
                  exp-seen
                  (= exp-digits 0)
                  (or (= prev "e") (= prev "E")))
             nil)
            ((and (= ch ".") (not dot-seen) (not exp-seen))
             (setq dot-seen t))
            ((and (or (= ch "e") (= ch "E"))
                  (not exp-seen)
                  (> digits 0))
             (setq exp-seen t))
            (t
             (setq ok nil)))
          (setq prev ch)
          (setq i (1+ i)))
        (if (and ok (> digits 0) (or (not exp-seen) (> exp-digits 0)))
            t
            nil))))

(defun at-xdata:string->real (s / up pos mant exp-part)
  "将数字字符串转换为实数，支持小数与指数，非法字符串返回 nil。"
  "实数或 nil"
  "(at-xdata:string->real \"-12.5e1\") => -125.0"
  (setq s (vl-string-trim " \t\r\n" s))
  (if (at-xdata:number-string-p s)
      (progn
        (setq up (strcase s)
              pos (vl-string-search "E" up))
        (if pos
            (progn
              (setq mant (substr s 1 pos)
                    exp-part (substr s (+ pos 2)))
              (if (= (substr exp-part 1 1) "+")
                  (setq exp-part (substr exp-part 2)))
              (* (atof (at-xdata:normalize-decimal mant))
                 (expt 10.0 (atoi exp-part))))
            (atof (at-xdata:normalize-decimal s))))
      nil))

(defun at-xdata:to-real (value / s)
  "将整数/实数/数字字符串转为实数，失败返回 nil。"
  "实数或 nil"
  "(at-xdata:to-real \"3.5\") => 3.5"
  (cond
    ((eq 'REAL (type value)) value)
    ((eq 'INT (type value)) (float value))
    ((eq 'STR (type value))
     (setq s (vl-string-trim " \t\r\n" value))
     (if (at-xdata:number-string-p s)
         (at-xdata:string->real s)
         nil))
    (t nil)))

(defun at-xdata:to-int (value min-value max-value / n)
  "按范围把整数/整数值实数/数字字符串转为整数，失败返回 nil。"
  "整数或 nil"
  "(at-xdata:to-int \"42\" -32768 32767) => 42"
  (cond
    ((eq 'INT (type value))
     (setq n value))
    ((eq 'REAL (type value))
     (if (and (>= value min-value) (<= value max-value)
              (= value (fix value)))
         (setq n (fix value))
         (setq n nil)))
    ((eq 'STR (type value))
     (setq n (at-xdata:string->real value))
     (if (and n (>= n min-value) (<= n max-value)
              (= n (fix n)))
         (setq n (fix n))
         (setq n nil)))
    (t
     (setq n nil)))
  (if (and n (>= n min-value) (<= n max-value)) n nil))

(defun at-xdata:dxf-pair (code value / c n)
  "按 DXF 组码将值转换为 (组码 . 值) 对，转换失败返回 nil。"
  "(组码 . 值) 或 nil"
  "(at-xdata:dxf-pair 1070 \"42\") => (1070 . 42)"
  (setq c (at-xdata:dxf-code code))
  (cond
    ((null c) nil)
    ((= c 1000)
     (cond
       ((eq 'STR (type value)) (cons 1000 value))
       ((eq 'INT (type value)) (cons 1000 (itoa value)))
       ((eq 'REAL (type value)) (cons 1000 (vl-princ-to-string value)))
       (t nil)))
    ((= c 1040)
     (setq n (at-xdata:to-real value))
     (if n (cons 1040 n) nil))
    ((= c 1070)
     (setq n (at-xdata:to-int value -32768 32767))
     (if n (cons 1070 n) nil))
    ((= c 1071)
     (setq n (at-xdata:to-int value -2147483648 2147483647))
     (if n (cons 1071 n) nil))
    (t nil)))

(defun at-xdata:infer-pair (value)
  "按值类型推断 DXF 组码（字符串 1000/短整数 1070/长整数 1071/实数 1040）。"
  "(组码 . 值) 或 nil"
  "(at-xdata:infer-pair 3.5) => (1040 . 3.5)"
  (cond
    ((eq 'STR (type value)) (cons 1000 value))
    ((eq 'INT (type value))
     (cond
       ((and (>= value -32768) (<= value 32767)) (cons 1070 value))
       ((and (>= value -2147483648) (<= value 2147483647)) (cons 1071 value))
       (t nil)))
    ((eq 'REAL (type value)) (cons 1040 value))
    (t nil)))

(defun at-xdata:dxf-pair-p (x)
  "判断 x 是否为组码可识别的点对 (组码 . 值)。"
  "T 或 nil"
  "(at-xdata:dxf-pair-p '(1070 . \"42\")) => T"
  (if (and (vl-consp x)
           (not (vl-list-length x))
           (cdr x)
           (at-xdata:dxf-code (car x)))
      t
      nil))

(defun at-xdata:typed-entry-p (x / len)
  "判断列表元素是否为显式组码对：(组码 . 值) 或 (组码 值)。"
  "T 或 nil"
  "(at-xdata:typed-entry-p '(1070 \"42\")) => T"
  (cond
    ((at-xdata:dxf-pair-p x) t)
    ((and (vl-consp x)
          (setq len (vl-list-length x))
          (= len 2)
          (at-xdata:dxf-code (car x)))
     t)
    (t nil)))

(defun at-xdata:convert-entry (x)
  "将显式组码条目 (组码 . 值) 或 (组码 值) 转为合法 DXF 对。"
  "(组码 . 值) 或 nil"
  "(at-xdata:convert-entry '(1070 \"42\")) => (1070 . 42)"
  (if (vl-list-length x)
      (at-xdata:dxf-pair (car x) (car (cdr x)))
      (at-xdata:dxf-pair (car x) (cdr x))))

(defun at-xdata:normalize-values (values / out item pair ok msg)
  "把 ai-set 的 values 规范为 ((组码 . 值) ...)，返回 (ok . pairs) 或 (err . 说明)。"
  "(ok . pairs) 或 (err . 说明)"
  "(at-xdata:normalize-values '((1070 . \"42\")))"
  (cond
    ((null values) (cons 'ok nil))
    ((at-xdata:typed-entry-p values)
     (setq pair (at-xdata:convert-entry values))
     (if pair
         (cons 'ok (list pair))
         (cons 'err (strcat "at-xdata:ai-set 值转换失败: "
                            (vl-prin1-to-string values)))))
    ((atom values)
     (setq pair (at-xdata:infer-pair values))
     (cons 'ok (if pair (list pair) nil)))
    ((and (vl-consp values) (vl-list-length values))
     (setq out nil ok t msg nil)
     (foreach item values
       (cond
         ((null item) nil)
         ((at-xdata:typed-entry-p item)
          (setq pair (at-xdata:convert-entry item))
          (if pair
              (setq out (cons pair out))
              (progn
                (setq ok nil)
                (setq msg (strcat "at-xdata:ai-set 值转换失败: "
                                  (vl-prin1-to-string item))))))
         ((atom item)
          (setq pair (at-xdata:infer-pair item))
          (if pair (setq out (cons pair out))))
         (t
          (setq ok nil)
          (setq msg (strcat "at-xdata:ai-set 值类型不支持: "
                            (vl-prin1-to-string item))))))
     (if ok (cons 'ok (reverse out)) (cons 'err msg)))
    (t
     (cons 'err (strcat "at-xdata:ai-set 值类型不支持: "
                        (vl-prin1-to-string values))))))

(defun at-xdata:write-xdata (ent appid pairs / appid-u data ent-list)
  "向图元写入已转换为 (组码 . 值) 的扩展数据，返回 entmod 结果。"
  "entmod 结果或 nil"
  "(at-xdata:write-xdata ent \"MYAPP\" '((1070 . 42)))"
  (setq appid-u (strcase appid)
        data (cdr (assoc -3 (entget ent '("*")))))
  (regapp appid-u)
  (if (assoc appid-u data)
      (setq data (subst
                   (cons appid-u
                         (append (cdr (assoc appid-u data)) pairs))
                   (assoc appid-u data)
                   data))
      (setq data (append data (list (cons appid-u pairs)))))
  (setq ent-list (entget ent))
  (entmod (append ent-list (list (cons -3 data)))))
