(defun @lab:split-text (/ dcl-fp strs ss lst-str i width)
  "交互入口：批量选择单行文本，按分隔符/删减字符拆分后绘制表格。"
  (@::prompt "批量将单行文本按规律分隔并绘制表格，")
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
  (setq ss
        (pickset:sort
         (pickset:to-list (ssget '((0 . "text"))))
         "Yx" 0.01))
  (setq lst-str (mapcar (function (lambda (x) (entity:getdxf x 1))) ss))
  (setq strs lst-str)
  (if (null strs) (progn (@:log "INFO" "none text selected!") (exit)))
  ;;(mapcar '(lambda(x)(string:parse-by-lst x '(":" " " "("")"))) lst-str)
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
    (vl-remove ""
               (mapcar (function (lambda (x) (vl-string-trim (get_tile "trim") x)))
                       (string:parse-by-lst str (string:to-list (get_tile "sepa") "&&")))))
  (defun @lab:split-text-update (/ lens j)
    "按当前分隔符重新解析并刷新对话框中的文本预览。"
    (setq strs (mapcar '@lab:split-text-parse lst-str))
    (setq lens nil j 0)
    (repeat (apply 'max (mapcar 'length strs))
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
    (mapcar (function (lambda (x)
                        (mapcar (function (lambda (y z)
                                            (@lab:split-text-align y z)))
                                lens x)))
            strs)
    (setq i 0)
    (foreach str strs
      (set_tile (strcat "str" (itoa (setq i (1+ i))))
                (string:from-lst
                 (mapcar (function (lambda (y z) (@lab:split-text-align y z))) lens str)
                 " | "))))
  (action_tile "sepa" "(@lab:split-text-update)")
  (action_tile "trim" "(@lab:split-text-update)")
  (set_tile "title" "文本转表格")
  (dcl:show)
  (setq @:tmp-result strs)
  (if (and (listp strs) (> (length strs) 0))
    (table:make
     (getpoint "表格插入点:")
     "分隔结果"
     (mapcar 'chr
             (list:range (ascii "A")
                         (+ (ascii "A")
                            (apply 'max (mapcar 'length strs))
                            -1)
                         1))
     strs)))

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
