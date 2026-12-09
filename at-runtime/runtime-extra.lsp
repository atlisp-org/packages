;;; ============================================================
;;; at-runtime/runtime-extra.lsp — 系统参数（sysvar）读写
;;; 菜单「系统」→「系统参数」；AI 入口 @runtime:ai-sysvars，无交互。
;;; ============================================================
(vl-load-com)

(@:add-menu "系统" "系统参数" "(@runtime:sysvars)")

(defun @runtime:sysvar-get (name / v)
  "读取系统变量，变量不存在或名称非法返回 nil。"
  "任意值或 nil"
  "(@runtime:sysvar-get \"osmode\")"
  (if (eq 'str (type name))
      (progn
        (setq v (vl-catch-all-apply 'getvar (list name)))
        (if (vl-catch-all-error-p v) nil v))))

(defun @runtime:show (v)
  "把系统变量值转成可打印字符串（整数/实数/字符串/nil）。"
  "string"
  "(@runtime:show 25) => \"25\""
  (cond
    ((eq 'str (type v)) v)
    ((eq 'int (type v)) (itoa v))
    ((eq 'real (type v)) (rtos v 2 6))
    ((null v) "nil")
    (t (vl-princ-to-string v))))

(defun @runtime:val-convert (s / n)
  "把交互输入的字符串转成合适类型（整数/实数/字符串）。"
  "整数/实数/字符串"
  "(@runtime:val-convert \"25\") => 25"
  (setq n (distof s))
  (cond
    ((and n (= s (itoa (fix n)))) (fix n))
    (n n)
    (t s)))

(defun @runtime:ai-sysvars (names values / lst vals res nm val old r i)
  "读取/设置系统变量（AI 入口，无交互）。
   names: 系统变量名/名表；
   values: nil 时返回 ((name . 当前值) ...)；
           非 nil 时按位置设置对应变量（整数/实数/字符串），
           返回 ((name . 旧值) ...)，设置失败的变量跳过。
   示例: (@runtime:ai-sysvars '(\"osmode\" \"cmdecho\"))
         (@runtime:ai-sysvars '(\"cmdecho\") '(0))"
  "点对表或 nil"
  "(@runtime:ai-sysvars '(\"osmode\"))"
  (setq lst (cond ((eq 'str (type names)) (list names))
                  ((listp names) names)
                  (t nil)))
  (if (null lst)
      (progn (princ " @runtime:ai-sysvars: 变量名表为空") nil)
      (if (null values)
          (progn
            (setq res nil)
            (foreach nm lst
              (if (eq 'str (type nm))
                  (progn
                    (setq val (@runtime:sysvar-get nm))
                    (if val (setq res (cons (cons nm val) res))))))
            (if res (reverse res) nil))
          (progn
            (setq vals (if (listp values) values (list values))
                  res nil i 0)
            (foreach nm lst
              (setq val (if (< i (length vals)) (nth i vals)))
              (setq i (1+ i))
              (if (and (eq 'str (type nm)) (/= nm "") val)
                  (progn
                    (setq old (@runtime:sysvar-get nm)
                          r (vl-catch-all-apply 'setvar (list nm val)))
                    (if (not (vl-catch-all-error-p r))
                        (setq res (cons (cons nm old) res))))))
            (if res (reverse res) nil)))))

(defun @runtime:sysvars (/ nm cur new val res)
  "系统参数：输入系统变量名查看当前值，再输入新值设置（回车不改）。
   返回 nil。"
  "nil"
  "(@runtime:sysvars)"
  (setq nm (vl-string-trim " \t" (getstring t "\n系统变量名: ")))
  (if (= nm "")
      (princ "\n未输入变量名，命令取消。")
      (progn
        (setq cur (@runtime:sysvar-get nm))
        (if (null cur)
            (princ (strcat "\n没有系统变量 " nm))
            (progn
              (princ (strcat "\n  " nm " 当前值 = " (@runtime:show cur)))
              (setq new (getstring t "\n新值 (回车不改): "))
              (if (/= new "")
                  (progn
                    (setq val (@runtime:val-convert new)
                          res (@runtime:ai-sysvars (list nm) (list val)))
                    (if res
                        (princ (strcat "\n" nm " 已设为 "
                                       (@runtime:show val)
                                       "（旧值 " (@runtime:show cur) "）"))
                        (princ (strcat "\n设置失败: " nm)))))))))
  (princ))

(princ)
