(defun @lab:split-text-align (n str / flag)
  "把字符串 str 用空格补齐/居中到字节宽度 n，返回补齐后的字符串。"
  (if (null str) (setq str ""))
  (setq flag nil)
  (while (< (string:bytelength str) n)
    (if flag
      (setq str (strcat " " str))
      (setq str (strcat str " ")))
    (setq flag (not flag)))
  str)

(defun @lab:split-text-parse-row (str sepa trim)
  "按分隔符串 sepa 与删减字符串 trim 解析一行文本，返回非空字段列表。
sepa 中以 &&& 分隔不同的分隔符，trim 为要删除的首尾字符集合。"
  (if (null str) (setq str ""))
  (if (null sepa) (setq sepa ""))
  (if (null trim) (setq trim ""))
  (vl-remove ""
             (mapcar (function (lambda (x) (vl-string-trim trim x)))
                     (string:parse-by-lst str (string:to-list sepa "&&")))))

(defun @lab:split-text-summary (lst-str rows / i row n maxcols status detail summary)
  "根据原始文本列表与解析结果生成结果表（每行：序号、原文、字段数、状态、说明）。"
  (setq maxcols 0)
  (foreach row rows
    (if (> (length row) maxcols) (setq maxcols (length row))))
  (setq i 0)
  (foreach row rows
    (setq i (1+ i)
          n (length row))
    (cond
      ((= n 0)
       (setq status "失败"
             detail "无有效字段"))
      ((< n maxcols)
       (setq status "警告"
             detail (strcat "字段数 " (itoa n) "/" (itoa maxcols))))
      (t
       (setq status "成功"
             detail "")))
    (setq summary
          (cons (list (itoa i)
                      (if (nth (1- i) lst-str) (nth (1- i) lst-str) "")
                      (itoa n)
                      status
                      detail)
                summary)))
  (reverse summary))

(defun @lab:split-text-table-data (rows / maxcols cols data)
  "纯逻辑：根据拆分后的字段行表生成结果表列名与补齐后的数据行，返回 (列名表 数据行表)。
rows 中不足最大列数的行用空字符串补齐；rows 为空或无字段时返回 (nil nil)。
示例: (@lab:split-text-table-data '(("A" "B") ("C")))"
  (setq maxcols 0)
  (foreach row rows
    (if (> (length row) maxcols) (setq maxcols (length row))))
  (if (> maxcols 0)
    (progn
      (setq cols (mapcar 'chr
                         (list:range (ascii "A")
                                     (+ (ascii "A") maxcols -1)
                                     1))
            data
            (mapcar
             (function
              (lambda (row / r j)
                (setq r nil j 0)
                (repeat maxcols
                  (setq r (cons (if (nth j row) (nth j row) "") r)
                        j (1+ j)))
                (reverse r)))
             rows))))
  (list cols data))

(defun @lab:split-text-run (lst-str sepa trim dry-run pt
                            / rows summary nfail nwarn tbl)
  "非交互入口：按分隔符解析文本列表，可选绘制结果表并返回拆分结果表。
lst-str: 原始字符串列表；sepa/trim: 分隔符与删减字符；
dry-run: T 只预演不绘图；pt: 表格插入点（dry-run 或 nil 时不绘图）。
返回结果表 ((序号 原文 字段数 状态 说明) ...)，同时更新 @:tmp-result 供汇总使用。
示例: (@lab:split-text-run '(\"A-100\") \"-\" \"\" T nil)"
  (setq rows (mapcar (function (lambda (s)
                                 (@lab:split-text-parse-row s sepa trim)))
                     lst-str))
  (setq summary (@lab:split-text-summary lst-str rows)
        @:tmp-result rows
        nfail 0
        nwarn 0)
  (foreach r summary
    (cond
      ((= (nth 3 r) "失败") (setq nfail (1+ nfail)))
      ((= (nth 3 r) "警告") (setq nwarn (1+ nwarn)))))
  (princ (strcat "\n@lab:split-text: "
                 (if dry-run "预演(dry-run) " "已处理 ")
                 (itoa (length lst-str)) " 行，失败 "
                 (itoa nfail) " 行，字段不一致 "
                 (itoa nwarn) " 行。"))
  (foreach r summary
    (if (or dry-run (/= (nth 3 r) "成功"))
      (princ (strcat "\n  " (nth 0 r) ". "
                     (nth 1 r) " -> " (nth 3 r)
                     (if (/= "" (nth 4 r))
                       (strcat "：" (nth 4 r))
                       "")))))
  (setq tbl (@lab:split-text-table-data rows))
  (if (and (not dry-run) pt (listp pt) (car tbl))
    (table:make pt "分隔结果" (car tbl) (cadr tbl)))
  summary)

(defun @lab:split-text (/ dcl-fp strs ss lst-str i width dry res pt sepa trim)
  "交互入口：批量选择单行文本，按分隔符/删减字符拆分后绘制表格。
支持对话框中勾选只预演(dry-run)，并输出失败汇总与结果表。"
  (@::prompt "批量将单行文本按规律分隔并绘制表格，")
  (setq ss
        (pickset:sort
         (pickset:to-list (ssget '((0 . "text"))))
         "Yx" 0.01))
  (setq lst-str (mapcar (function (lambda (x) (entity:getdxf x 1))) ss))
  (setq strs lst-str)
  (if (null strs) (progn (@:log "INFO" "none text selected!") (exit)))
  (dcl:dialog "example")
  (progn
    (dcl:begin-cluster "column" "")
    (write-line (strcat ":text{label=\""
                        "说明:不同的分隔符之间用 &&& 断开。删减字符用于删除字串中前后不需要的字符。"
                        "\";}")
                dcl-fp)
    (write-line (strcat ":edit_box{key=\"sepa\";label=\"分隔符:\";}")
                dcl-fp)
    (write-line (strcat ":edit_box{key=\"trim\";label=\"删减字符:\";}")
                dcl-fp)
    (write-line (strcat ":toggle{key=\"dry\";label=\"只预演(dry-run，不绘图)\";}")
                dcl-fp)
    (dcl:hr 0.08)
    (setq i 0)
    (setq width (+ 30 (apply 'max (mapcar 'string:bytelength lst-str))))
    (foreach str lst-str
      (write-line (strcat ":text{key=\"str" (itoa (setq i (1+ i))) "\";label=\""
                          str "\";width=" (itoa width) ";}")
                  dcl-fp))
    (dcl:hr 0.08)
    (dcl:end-cluster))
  (dcl:dialog-end-ok-cancel)
  (dcl:new "example")
  ;; MVCNIS
  (defun @lab:split-text-parse (str)
    "按当前对话框中的分隔符/删减字符解析一行文本，返回字段列表。"
    (@lab:split-text-parse-row str (get_tile "sepa") (get_tile "trim")))
  (defun @lab:split-text-update (/ lens j)
    "按当前分隔符重新解析并刷新对话框中的文本预览。"
    (setq strs (mapcar '@lab:split-text-parse lst-str))
    (setq lens nil j 0)
    (repeat (if strs (apply 'max (mapcar 'length strs)) 0)
      (setq lens
            (cons
             (apply 'max
                    (mapcar (function (lambda (x)
                                        (if (nth j x)
                                          (string:bytelength (nth j x))
                                          0)))
                            strs))
             lens))
      (setq j (1+ j)))
    (setq lens (reverse lens))
    (setq i 0)
    (foreach str strs
      (set_tile (strcat "str" (itoa (setq i (1+ i))))
                (string:from-lst
                 (mapcar (function (lambda (y z) (@lab:split-text-align y z))) lens str)
                 " | "))))
  (action_tile "sepa" "(@lab:split-text-update)")
  (action_tile "trim" "(@lab:split-text-update)")
  (action_tile "dry" "(@lab:split-text-update)")
  (set_tile "title" "文本转表格")
  (dcl:show)
  (setq sepa (get_tile "sepa")
        trim (get_tile "trim")
        dry (= "1" (get_tile "dry")))
  (cond
    ((and (not dry) (not (setq pt (getpoint "表格插入点:"))))
     (princ "\n未指定表格插入点，已取消。")
     nil)
    (t
     (setq res (@lab:split-text-run lst-str sepa trim dry pt))
     (if (and (not dry) res)
       (@:log "INFO" (strcat "拆分结果表已绘制，共 " (itoa (length res)) " 行。")))
     res)))

(defun @lab:summary-lst (/ res lst-ge)
  "交互入口：对 @lab:split-text 生成的结果按项目汇总金额与孔数并绘制总价表/孔数表。"
  (@::prompt "分类汇总字符串分隔的结果")
  (if (null @:tmp-result)
    (progn (@:log "INFO" "没有生成结果数据用于汇总。") (exit)))
  (setq lst-ge (vl-remove-if-not (function (lambda (x) (member "金额" x))) @:tmp-result))
  (setq res nil)
  (foreach ge lst-ge
    (if (assoc (car ge) res)
      (setq res
            (subst
             (cons (car ge)
                   (+ (cdr (assoc (car ge) res))
                      (atof (cadr (string:parse-by-lst (cadr (member "金额" ge)) '("(" ")"))))))
             (assoc (car ge) res)
             res))
      (setq res
            (cons
             (cons (car ge)
                   (atof (cadr (string:parse-by-lst (cadr (member "金额" ge)) '("(" ")")))))
             res))))
  (setq res (reverse res))
  (table:make (getpoint "总价表插入点:")
              "总价表"
              '("项目" "总价")
              (mapcar (function (lambda (x) (list (car x) (cdr x)))) res))
  (setq lst-ge (vl-remove-if-not (function (lambda (x) (member "孔数" x))) @:tmp-result))
  (setq res nil)
  (foreach ge lst-ge
    (if (assoc (car ge) res)
      (setq res
            (subst
             (cons (car ge)
                   (+ (cdr (assoc (car ge) res))
                      (atoi (cadr (member "孔数" ge)))))
             (assoc (car ge) res)
             res))
      (setq res
            (cons
             (cons (car ge)
                   (atoi (cadr (member "孔数" ge))))
             res))))
  (setq res (reverse res))
  (table:make (getpoint "孔数表插入点:")
              "孔数表"
              '("项目" "孔数")
              (mapcar (function (lambda (x) (list (car x) (cdr x)))) res)))
