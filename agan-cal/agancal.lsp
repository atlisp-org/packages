;阿甘计算器(命令:ag或agg，ag可修改)-2021.2.24
(setq GL-precision 3)  ;小数保留位数，默认3位，自己可根据需要修改
(setq GL-texthight 400)  ;插入文字高度400，自己可根据需要修改

;以下为快捷键（c:后为快捷键，;号后为注释），自己可根据需要修改
(defun c:ag() (vl-cmdf "agg")(princ));启动命令ag,可修改
(defun c:ad() (GL:jiafa)) ;加
(defun c:a2() (GL:jianfa)) ;减
(defun c:a3() (GL:chengfa)) ;乘
(defun c:a4() (GL:chufa)) ;除
(defun c:sq() (c:shiqutxt)) ;拾取
(defun c:css() (command "GC:agcalcss")) ;插算式

;以下为快捷键（计算并插入结果），自己可根据需要修改
(defun c:ys() (if (GL:jiafa)(GL:crjswz GL-result))(princ)) ;加
(defun c:y2() (if (GL:jianfa)(GL:crjswz GL-result))(princ)) ;减
(defun c:y3() (if (GL:chengfa)(GL:crjswz GL-result))(princ)) ;乘
(defun c:y4() (if (GL:chufa)(GL:crjswz GL-result))(princ)) ;除

;以下为快捷键（计算并插入算式），自己可根据需要修改
(defun c:dd() (if (GL:jiafa)(GL:crjswz GL-formula))(princ)) ;加
(defun c:d2() (if (GL:jianfa)(GL:crjswz GL-formula))(princ)) ;减
(defun c:d3() (if (GL:chengfa)(GL:crjswz GL-formula))(princ)) ;乘
(defun c:d4() (if (GL:chufa)(GL:crjswz GL-formula))(princ)) ;除

;↓↓↓以下内容尽量不要修改(有一定lisp编程基础除外)↓↓↓
(vl-load-com)
;; (setq cadpath (vla-get-Path (vlax-get-acad-object))) ;获取CAD安装路径
(setq vers (substr (getvar "acadver") 1 2))
(if (< (atoi vers) 19)
    (command "netload" (strcat (@:package-path "agan-cal") "AganCal18.dll")) ;DLL文件位置，可修改
    (command "netload" (strcat (@:package-path "agan-cal") "AganCal.dll"))) ;DLL文件位置，可修改
(GC:agrecord (strcat (@:package-path "agan-cal") "历史记录.txt")) ;历史记录txt文件位置，可修改

(command "cal")(command)     ;先调用cal，否则后面cal函数无法使用
(setq GL-result "")          ;计算结果，全局变量
(setq GL-formula "")         ;算式

;c#调用lisp命令
(defun c:GL-ad() (GL:jiafa)) ;加
(defun c:GL-a2() (GL:jianfa)) ;减
(defun c:GL-a3() (GL:chengfa)) ;乘
(defun c:GL-a4() (GL:chufa)) ;除

(defun GL:jiafa ()(GL:Galculate (GL:GetNumber "+")))
(defun GL:jianfa ()(GL:Galculate (GL:GetNumber "-")))
(defun GL:chengfa ()(GL:Galculate (GL:GetNumber "*")))
(defun GL:chufa ()(GL:Galculate (GL:GetNumber "/")))

;选择文字
(defun GL:GetNumber (ope / *error* en en-lst lst n num pt ss ss_data)
  (defun *error* (x) ;出错函数
    (HighLight en-lst 4)
    (setvar "ErrNo" 0)
    (princ x)
  )
  (setvar "ErrNo" 0)
  (setq en-lst (list))
  (while (/= (getvar "ErrNo") 52)
    (if (setq ss (ssget ":S" '((0 . "*TEXT,DIMENSION,INSERT,ATTDEF,ACAD_TABLE,TCH_ELEVATION,TCH_SPACE,TCH_DRAWINGNAME")))) ; 拾取文字、尺寸标注、属性字、CAD表格、天正：标高、面积、图名
    (progn
	(if (= (caar (setq ss_data (ssnamex ss 0))) 1)
	  (progn ;点选时
	    (setq pt (trans (cadr (last (car ss_data))) 0 1)
		      en (car (nentselp pt))
		      en-lst (reverse en-lst);表倒序
		      en-lst (cons en en-lst)
		      en-lst (list:remove-duplicates en-lst)
		      en-lst (reverse en-lst);表倒序
		      n (itoa (length en-lst))
	    )
	    (HighLight (list en) 3)
	    (princ (strcat "\n已拾取 " n " 个对象：" (GL:Formula en-lst ope)))
	  )
	  (progn ;框选时
	    (setq lst (pickset:to-list ss)
		      lst (reverse lst)
		      en-lst (append en-lst lst)
		      en-lst (list:remove-duplicates en-lst)
		      n (itoa (length en-lst))
	    )
	    (HighLight lst 3)
	    (princ (strcat "\n已拾取" n "个对象：" (GL:Formula en-lst ope)))
	  )
	)
	))
  )
  (if en-lst
    (progn
      (setq Num (GL:Formula en-lst ope))
      (HighLight en-lst 4)
    )
  )
  (setvar "ErrNo" 0)
  Num
)

;提取算式
(defun GL:Formula (lst ope / ed en ent i num regex text tn)
  (setq regex (vlax-create-object "Vbscript.RegExp")) ;引用正则表达式控件
  (vlax-put-property regex "IgnoreCase" 0)            ;不忽略大小写
  (vlax-put-property regex "Global" 1)                ;全文匹配，而不是只匹配第一处
  (setq i 0 Num "")
  (repeat (length lst)
    (setq en (nth i lst)
          ed (entget en)
          ent (cdr (assoc 0 ed))
    )
    (cond
      ((wcmatch ent "MTEXT") (setq text (cdr (assoc 1 ed))) (setq text (text:remove-fmt text)));多行文字
      ((wcmatch ent "*TEXT,TCH_ELEVATION,TCH_DRAWINGNAME") (setq text (cdr (assoc 1 ed))));文字、天正：标高、图名
      ((wcmatch ent "TCH_SPACE") (setq text (cdr (assoc 41 ed))));天正面积
      ((wcmatch ent "DIMENSION") (setq text (cdr (assoc 42 ed))));尺寸标注(测量值)
      ((wcmatch ent "ATTDEF") (setq text (cdr (assoc 2 ed))));属性字(提取“标记” 组码2)
    )
    (if text
     (progn
      (vlax-put-property regex "Pattern" "[^0-9\\+\\-\\*\\/\\.\\(\\)\\=]") ;匹配数字和运算符
      (setq text (vlax-invoke-method regex "Replace" text ""))
      (if (/= text "")
       (if (= Num "");表达式加括号 
        (if (wcmatch text "*`+*,*`-*,*`**,*`/*")
         (setq Num (strcat"(" text ")") TN nil)
         (setq Num text TN nil)
        )
        (if (wcmatch text "*`+*,*`-*,*`**,*`/*")
          (setq Num (strcat Num ope "(" text ")"))
          (setq Num (strcat Num ope text))
        )
       )
      )
      (setq text "")
      )
     )
    (setq i (1+ i))
  )
  Num
)

;计算
(defun GL:Galculate (Num / regex)
  (setq regex (vlax-create-object "Vbscript.RegExp")) ;引用正则表达式控件
  (vlax-put-property regex "IgnoreCase" 0)            ;不忽略大小写
  (vlax-put-property regex "Global" 1)                ;全文匹配，而不是只匹配第一处
  (if (and num (/= num ""))
   (progn
    (if (setq GL-result (cal (strcat Num "*" "1.0"))) ;*1.0将整数转换为小数，整数只能介于-32768和32767之间
      (progn
	    (setq GL-result (rtos GL-result 2 GL-precision))
	    (if (wcmatch GL-result "*.*") ;去掉小数点后多余0
	      (progn
	        (vlax-put-property regex "Pattern" ".0+?$") ;去掉.后多余的0
	        (setq GL-result (vlax-invoke-method regex "Replace" GL-result ""))
	        (vlax-put-property regex "Pattern" "[.]$") ;如最后一位是.则去掉
	        (setq GL-result (vlax-invoke-method regex "Replace" GL-result ""))
	    ))
	    (setq GL-formula (strcat Num "=" GL-result))
	    (if (= (car (GC:agform T)) "True")
	      (progn
            (GC:agjsjg GL-result Num) ;c#计算器窗口显示结果
            (princ (strcat "\n表达式：" Num "=" GL-result "  >>>>计算结果：" GL-result))
          )
          (princ (strcat "\n表达式：" Num "=" GL-result "  >>>>计算结果：" GL-result  "       !!!!!计算器窗口未启动，无法保存历史记录!!!!!"))
        )
      )
      (progn
        (setq GL-result "")
        (setq GL-formula "")
        (alert (strcat Num " 表达式错误" "\n\n或数据太大超出计算范围" "\n(数据须介于2147483647和-2147483648 之间>"))
    )))
    (progn
      (setq GL-result "")
      (setq GL-formula "")
  ))
  (princ)
)

;c#计算
(defun GCGalculate (str / jg num regex)
  (setq regex (vlax-create-object "Vbscript.RegExp")) ;引用正则表达式控件
  (vlax-put-property regex "IgnoreCase" 0)            ;不忽略大小写
  (vlax-put-property regex "Global" 1)                ;全文匹配，而不是只匹配第一处
  (vlax-put-property regex "Pattern" "[^0-9\\+\\-\\*\\/\\.\\(\\)\\=]")
  (setq str (vlax-invoke-method regex "Replace" str ""))
  (if str
   (progn
     (setq jg (cal (strcat "(" str ")*1.0"))) ;表达式*1.0将整数转换为小数，整数只能介于-32768和32767之间,否则大整数计算回出错
     (setq GL-result (rtos jg 2 GL-precision))
	    (if (wcmatch GL-result "*.*") ;去掉小数点后多余0
	      (progn
	        (vlax-put-property regex "Pattern" ".0+?$") ;去掉.后多余的0
	        (setq GL-result (vlax-invoke-method regex "Replace" GL-result ""))
	        (vlax-put-property regex "Pattern" "[.]$") ;如最后一位是.则去掉
	        (setq GL-result (vlax-invoke-method regex "Replace" GL-result ""))
	    ))
     (GC:agjsjg GL-result str) ;c#计算器窗口显示结果
     (princ (strcat "\n表达式：" str "=" GL-result "  >>>>计算结果：" GL-result))
   )
   (alert (strcat Num " 表达式错误" "\n\n或数据太大超出计算范围" "\n(数据须介于2147483647和-2147483648 之间>"))
  )
  (princ)
)

;拾取数字和运算符到C#窗口
(defun c:shiqutxt (/ num)
  (setq num (GL:GetNumber "+"))
  (GC:agjsxs num) ;c#计算器窗口显示
  (princ (princ (strcat "\n表达式：" num)))
  (princ)
)

;批量设置图元亮显状态（status: 3 亮显，4 取消亮显）
(defun HighLight (en-lst status / en)
  "批量设置图元亮显状态。status 为 3 表示亮显、4 表示取消亮显，缺省 3。"
  (if (null status) (setq status 3))
  (foreach en en-lst
    (if en (redraw en status))
  )
  (princ)
)

;取消亮显对象（兼容旧接口，委托 HighLight）
(defun UnHighLight (en-lst)
  "批量取消图元亮显（HighLight 的兼容入口）。"
  (HighLight en-lst 4)
)

;选择集->图元列表（兼容旧接口，委托 lib 的 pickset:to-list）
(defun ss->lst (ss)
  "选择集转图元列表（兼容旧接口，委托 pickset:to-list）。"
  (pickset:to-list ss)
)

;删除表中相同图元（兼容旧接口，委托 lib 的 list:remove-duplicates）
(defun MJ:delsame (L)
  "删除表中重复元素并保持首次出现顺序（兼容旧接口，委托 list:remove-duplicates）。"
  (list:remove-duplicates L)
)

;提取多行文字,去除无用格式符号（兼容旧接口，委托 lib 的 text:remove-fmt）
(defun mtext2text (MTextString)
  "去除多行文字格式码（兼容旧接口，委托 text:remove-fmt）。"
  (text:remove-fmt MTextString)
)

;插入文字-动态插入
(defun GL:crjswz (GL-result / boolean code en endate motion pt pt2 text-jiaodu TorN)
  (if (/= GL-result "")
    (progn
      (setq pt (cadr (grread 1)));取得当前光标坐标
      (entmake (list
          '(0 . "TEXT")
           (cons 1 GL-result)
           (cons 10 pt)
           (cons 40 GL-texthight) ;文字高度
           )
      )
      (setq en (entlast))
      (if en ;动态文字
        (progn
                (setq TorN t)
                (setq endate (entget en))
				(princ "\n点取位置或[转90度(A)/右键退出]")
				(setq boolean t)
				(setq text-jiaodu 0)
				(while boolean
					 (setq motion (grread T 8));grread 函数返回一个表，其中第一个元素说明输入类型的代码，第二个元素既可能是整数，又可能是点
					 (setq code (car motion)) ;grread表第一个元素输入类型的代码
					 (setq pt2 (cadr motion)) ;grread表第二个元素 拖动模式坐标
					 (cond
					  ((= code 5)   ;鼠标拖动模式
						 (entmod (setq endate (subst (cons 10 (trans pt2 1 0)) (assoc 10 endate) endate)));动态改文字坐标
					  )
					  ((= code 3)   ;鼠标左鍵按下
					  (setq boolean nil)
					  )
					  ((= code 11)
					   (setq boolean nil)
					   (entdel en)
					   (setq TorN nil)
					  )
					  ((= code 25)
					   (setq boolean nil)
					   (entdel en)
					   (setq TorN nil)
					  )
					  ((equal motion '(2 32))
					   (setq boolean nil)
					  )
					  ((equal motion '(2 13))
					   (setq boolean nil)
					  )
					  ((equal motion '(2 27))
					   (setq boolean nil)
					   (entdel en)
					   (setq TorN nil)
					  )
					  ((equal motion '(2 65))
						 (setq text-jiaodu (+ text-jiaodu (/ pi 2)))
						 (entmod (setq endate (subst (cons 50 text-jiaodu) (assoc 50 endate) endate)));动态改文字角度
					  )
					  ((equal motion '(2 97))
						 (setq text-jiaodu (+ text-jiaodu (/ pi 2)))
						 (entmod (setq endate (subst (cons 50 text-jiaodu) (assoc 50 endate) endate)));动态改文字角度
					  )
					 )
                );end while
  ))))
  (princ)
)

;;; ================= F3 结果转多行文字/表格 =================
(defun agan-cal:formula-of-entity (en / f)
  "内部：提取单个图元的算式字符串，失败返回 nil。"
  (if (= 'ename (type en))
    (progn
      (setq f (GL:Formula (list en) "+"))
      (if (and f (/= f "")) f nil))
    nil))

(defun agan-cal:eval-expr (expr / res)
  "内部：计算算式字符串 expr，成功返回格式化结果字符串，失败返回 nil（不弹框、不写历史）。"
  (if (and expr (/= expr ""))
    (progn
      (setq res (vl-catch-all-apply 'cal (list (strcat "(" expr ")*1.0"))))
      (if (vl-catch-all-error-p res)
        nil
        (if (numberp res)
          (agan-cal:format-number res GL-precision)
          nil)))
    nil))

(defun agan-cal:report-rows (lst / items rows i item formula result)
  "内部：把图元/算式列表转换为报告行矩阵 ((序号 算式 结果 算式=结果) ...)。"
  (if (= 'pickset (type lst))
    (setq items (pickset:to-list lst))
    (setq items lst))
  (setq i 0)
  (foreach item items
    (setq formula nil
          result nil)
    (cond
      ((= (type item) 'str) (setq formula item))
      ((= (type item) 'ename) (setq formula (agan-cal:formula-of-entity item)))
      (t nil))
    (if (and formula (/= formula ""))
      (progn
        (setq result (agan-cal:eval-expr formula))
        (if (null result) (setq result "计算失败"))
        (setq i (1+ i))
        (setq rows (cons (list (itoa i) formula result (strcat formula "=" result)) rows)))))
  (reverse rows))

(defun agan-cal:make-report-text (rows pt / line ent last-ent h p)
  "内部：table:make 不可用时的降级输出，用多行 TEXT 写出报告。"
  (setq h (if GL-texthight GL-texthight 400.0)
        p (list (car pt) (cadr pt) (if (caddr pt) (caddr pt) 0.0)))
  (foreach row rows
    (setq line "")
    (foreach cell row
      (setq line (strcat line (if (= line "") "" "  ") (if cell cell ""))))
    (setq ent (entmakex (list '(0 . "TEXT")
                              (cons 1 line)
                              (cons 10 p)
                              (cons 40 h)
                              (cons 8 (getvar "clayer"))
                              (cons 7 (getvar "textstyle")))))
    (if ent (setq last-ent ent))
    (setq p (list (car p) (- (cadr p) (* 1.6 h)) (caddr p))))
  last-ent)

(defun agan-cal:report-at (rows pt / ent p)
  "内部：用已构建的行矩阵在插入点 pt 创建\"算式=结果\"对照表。"
  (if (and rows pt)
    (progn
      (setq p (list (car pt) (cadr pt) (if (caddr pt) (caddr pt) 0.0)))
      (if table:make
        (setq ent (table:make p "算式=结果对照表" '("序号" "算式" "结果" "算式=结果") rows))
        (setq ent (agan-cal:make-report-text rows p)))
      ent)
    nil))

(defun agan-cal:ai-report (lst pt / rows)
  "AI 入口：批量生成\"算式=结果\"对照表（优先 ACAD_TABLE，不可用时退回 TEXT），无交互、不弹框。
参数: lst: 图元列表 / 选择集 / 算式字符串列表；pt: 表格插入点（WCS）。"
  "成功返回创建的表格或文字图元 ename；无有效图元/算式、未指定插入点或创建失败返回 nil。"
  "(agan-cal:ai-report '(\"1+2\" \"3*4\") '(0 0 0))"
  (setq rows (agan-cal:report-rows lst))
  (if (and rows pt)
    (agan-cal:report-at rows pt)
    (progn
      (princ "\nagan-cal:ai-report: 无有效图元/算式或未指定插入点。")
      nil)))

(defun agan-cal:report (lst / rows pt)
  "批量拾取后生成\"算式=结果\"对照表（ACAD_TABLE）。
lst: 图元列表 / 选择集 / 算式字符串列表；交互指定表格插入点。
返回表格图元 ename，无有效算式或取消返回 nil。
示例: (agan-cal:report (pickset:to-list (ssget)))"
  (setq rows (agan-cal:report-rows lst))
  (if rows
    (progn
      (setq pt (getpoint "\n指定对照表插入点: "))
      (if pt (agan-cal:report-at rows pt) nil))
    (progn
      (princ "\nagan-cal:report: 没有可生成报告的算式。")
      nil)))

;;; ================= F4 历史记录面板 =================
(defun agan-cal:history-file nil
  "返回历史记录文件完整路径。"
  (strcat (@:package-path "agan-cal") "历史记录.txt"))

(defun agan-cal:history-read (n / fp line lines i out path)
  "读取历史记录文件最近 n 条非空记录，按从旧到新顺序返回列表；无记录返回 nil。"
  (setq path (agan-cal:history-file))
  (if (setq fp (open path "r"))
    (progn
      (while (setq line (read-line fp))
        (setq line (vl-string-trim " \t\r" line))
        (if (/= line "")
          (setq lines (cons line lines))))
      (close fp)
      (setq lines (reverse lines))
      (if (and n (> n 0) (> (length lines) n))
        (progn
          (setq i 0)
          (foreach line lines
            (if (>= i (- (length lines) n))
              (setq out (cons line out)))
            (setq i (1+ i)))
          (reverse out))
        lines))
    nil))

(defun agan-cal:history-show (n / lst i)
  "打印最近 n 条历史记录并返回记录列表。"
  (setq lst (agan-cal:history-read n)
        i 0)
  (if lst
    (progn
      (princ (strcat "\n最近 " (itoa (length lst)) " 条历史记录："))
      (foreach line lst
        (setq i (1+ i))
        (princ (strcat "\n  " (itoa i) ". " line))))
    (princ "\n暂无历史记录。"))
  (princ)
  lst)

(defun agan-cal:history-pick (lst idx)
  "内部：按 1 起始序号取历史记录，越界返回 nil。"
  (if (and (numberp idx) (>= idx 1) (<= idx (length lst)))
    (nth (1- idx) lst)
    nil))

(defun agan-cal:ai-history (n / lst)
  "AI 入口：读取最近 n 条计算历史记录（默认 20），不弹框、不等待输入。
参数:
  n: 读取最近记录条数；nil、非数值或 <=0 时按 20 处理"
  "返回历史记录字符串列表（从旧到新顺序，最多 n 条）；无记录或历史文件无法读取时返回 nil。"
  "(agan-cal:ai-history 5)"
  (if (or (null n) (not (numberp n)) (<= n 0))
    (setq n 20))
  (setq lst (agan-cal:history-read n))
  (princ (strcat "\n历史记录条数：" (itoa (length lst))))
  (princ)
  lst)

(defun agan-cal:clipboard-set (str / res)
  "内部：将字符串写入系统剪贴板，成功返回 str，失败返回 nil。"
  (if (null clipboard:setdata)
    (vl-catch-all-apply 'require (list 'clipboard:*)))
  (if (and clipboard:setdata (= (type str) 'str))
    (progn
      (setq res (vl-catch-all-apply 'clipboard:setdata (list str)))
      (if (vl-catch-all-error-p res) nil str))
    nil))

(defun agan-cal:insert-text (str pt)
  "内部：在 WCS 点 pt 插入单行 TEXT（当前层/当前文字样式），返回 ename，失败 nil。"
  (if (and str pt (/= str ""))
    (entmakex (list '(0 . "TEXT")
                    (cons 1 str)
                    (cons 10 (list (car pt) (cadr pt) (if (caddr pt) (caddr pt) 0.0)))
                    (cons 40 (if GL-texthight GL-texthight 400.0))
                    (cons 7 (getvar "textstyle"))
                    (cons 8 (getvar "clayer"))))
    nil))

(defun c:agls (/ n lst sel mode idx item pt en)
  "查看最近 N 条计算历史；输入序号重新插入文字，输入 C+序号 复制到剪贴板。"
  (setq n (getint "\n读取最近多少条历史记录 <20>: "))
  (if (or (null n) (<= n 0)) (setq n 20))
  (setq lst (agan-cal:history-show n))
  (if lst
    (progn
      (setq sel (vl-string-trim " \t" (getstring T "\n输入序号重新插入 / C+序号复制到剪贴板 / 回车退出: ")))
      (if (/= sel "")
        (progn
          (if (= (strcase (substr sel 1 1)) "C")
            (progn (setq mode "copy") (setq idx (atoi (substr sel 2))))
            (progn (setq mode "insert") (setq idx (atoi sel))))
          (setq item (agan-cal:history-pick lst idx))
          (cond
            ((null item) (princ "\n序号无效。"))
            ((= mode "copy")
             (if (agan-cal:clipboard-set item)
               (princ (strcat "\n已复制到剪贴板：" item))
               (princ "\n复制失败：剪贴板不可用。")))
            ((= mode "insert")
             (setq pt (getpoint "\n指定文字插入点: "))
             (if pt
               (progn
                 (setq en (agan-cal:insert-text item (trans pt 1 0)))
                 (if en
                   (princ (strcat "\n已插入历史记录：" item))
                   (princ "\n插入失败。"))))))))))
  (princ))

;;; ================= F5 单位换算 =================
(defun agan-cal:unit-factor (unit / u)
  "返回单位到毫米的换算系数，未知单位返回 nil。
支持 mm/毫米、inch/in/英寸、尺/市尺、m/米。"
  (setq u (strcase (vl-string-trim " \t" (if unit unit ""))))
  (cond
    ((member u '("MM" "毫米")) 1.0)
    ((member u '("IN" "INCH" "INCHES" "英寸" "\"")) 25.4)
    ((member u '("尺" "市尺" "CHI")) (/ 1000.0 3.0))
    ((member u '("M" "METER" "METRE" "米" "公尺")) 1000.0)
    (t nil)))

(defun agan-cal:format-number (val prec / s)
  "按指定小数位格式化数值并去掉末尾多余的 0 和小数点。"
  (if (numberp val)
    (progn
      (setq s (rtos val 2 (if (and (numberp prec) (>= prec 0)) prec GL-precision)))
      (if (vl-string-search "." s)
        (progn
          (while (and (> (strlen s) 1) (= (substr s (strlen s) 1) "0"))
            (setq s (substr s 1 (1- (strlen s)))))
          (if (= (substr s (strlen s) 1) ".")
            (setq s (substr s 1 (1- (strlen s)))))))
      s)
    ""))

(defun agan-cal:convert (val from to / f1 f2)
  "单位换算：把数值 val 从 from 单位换算为 to 单位，返回数值；参数无效返回 nil。
支持 mm/毫米、inch/in/英寸、尺/市尺、m/米。
示例: (agan-cal:convert 100 \"mm\" \"inch\")"
  (if (numberp val)
    (progn
      (setq f1 (agan-cal:unit-factor from)
            f2 (agan-cal:unit-factor to))
      (if (and f1 f2)
        (/ (* val f1) f2)
        nil))
    nil))

(defun agan-cal:ai-convert (val from to / res)
  "AI 入口：单位换算并返回格式化结果字符串（无交互）。
参数:
  val: 待换算的数值
  from: 源单位，支持 mm/毫米、inch/in/英寸、尺/市尺、m/米
  to: 目标单位，支持 mm/毫米、inch/in/英寸、尺/市尺、m/米"
  "格式化后的换算结果字符串；数值或单位无效返回 nil。"
  "(agan-cal:ai-convert 100 \"mm\" \"inch\")"
  (setq res (agan-cal:convert val from to))
  (if res (agan-cal:format-number res GL-precision) nil))

(defun agan-cal:parse-quantity (str / s len i ch num unit)
  "解析带单位数值字符串（如 \"100mm\"、\"2.5in\"、\"3尺\"）为 (数值 单位)；失败返回 nil。"
  (setq s (vl-string-trim " \t" (if str str ""))
        len (strlen s)
        i 1)
  (while (and (<= i len)
              (setq ch (substr s i 1))
              (member ch '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "." "+" "-")))
    (setq i (1+ i)))
  (if (> i 1)
    (progn
      (setq num (atof (substr s 1 (1- i)))
            unit (vl-string-trim " \t" (substr s i)))
      (if (> (strlen unit) 0)
        (list num unit)
        nil))
    nil))

(defun c:hd (/ s q from to to-in res)
  "单位换算命令：输入带单位数值（如 100mm），再输入目标单位（mm/inch/尺/米）。"
  (setq s (getstring T "\n输入数值和单位(mm/inch/尺/米，如 100mm): "))
  (setq q (agan-cal:parse-quantity s))
  (if (null q)
    (princ "\n输入格式无效，应为数值+单位，如 100mm。")
    (progn
      (setq from (cadr q))
      (if (null (agan-cal:unit-factor from))
        (princ "\n不支持的单位，支持 mm/inch/尺/米。")
        (progn
          (setq to (getstring T "\n转换为(mm/inch/尺/米) <mm>: "))
          (setq to (vl-string-trim " \t" to))
          (if (= to "") (setq to "mm"))
          (if (null (agan-cal:unit-factor to))
            (princ "\n不支持的目标单位，支持 mm/inch/尺/米。")
            (progn
              (setq res (agan-cal:convert (car q) from to))
              (setq to-in (agan-cal:format-number (car q) GL-precision))
              (setq GL-result (agan-cal:format-number res GL-precision))
              (setq GL-formula (strcat to-in from "=" GL-result to))
              (princ (strcat "\n换算结果：" to-in from " = " GL-result to))))))))
  (princ))
