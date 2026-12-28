;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 向系统中添加菜单 
(@:add-menu "@试验室" "关于NLP" '(@nlp:about))
(defun @nlp:about ()
  (@:help (strcat "使用自然语言与 CAD 进行交互，如 绘图，修改颜色等\n"
		  "NLP的初始尝试。\n"
		  "示例:\n 选择所有坐标大于0,0的图元\n"
		  "选择所有半径等于5的圆\n"
		  "修改直径为200\n"
		  "修改为绿色\n"
		  ))
  (princ)
  )
(defun @nlp:flatten (lst / lst1)
    "将多层点对列表展平为一维。"
    (foreach x lst
	     (cond ((or (and
			 x
			 (atom x)
			 (/= "" x))
			(p:dotpairp x)
			(and (listp x)
			     (= (length x) 1)
			     (atom (car x))
			     (/= "" (car x))
			     ))
		    (setq lst1 (append lst1 (list x))))
		   ((listp x)
		    (setq lst1 (append lst1 (@nlp:flatten x))))
		   )))
(defun at-nlp:parse-corpus (lst-str )
  "词语分段并注词性"
  (if (= 'str (type lst-str))
      (setq lst-str (list lst-str)))
  (@nlp:flatten
   (mapcar '(lambda (x / res)
	      (if (and x (/= "" x))
		  (progn
		    (setq flag nil)
		    (setq res x)
		    (foreach
		     verb (append at-nlp:*verb* at-nlp:*entity*
				  at-nlp:*attribute* at-nlp:*color*
				  at-nlp:*bool* at-nlp:*compare* at-nlp:*prep*
				  at-nlp:*tangent* at-nlp:*tangent-attribute*
				  )
		     (if (null flag)
			 (cond
			  ((= (car verb) x)
			   (setq flag t)
			   (setq res (cons (car verb) (cdr verb))))
			  ((vl-string-search (car verb) x)
			   (setq lst-str (string:to-list x (car verb)))
			   (setq flag t)
			   (if (> (length lst-str) 1)
			       (progn
				 (setq res
				       (list (at-nlp:parse-corpus (list(car lst-str)))
					     (cons (car verb) (cdr verb))
					     (at-nlp:parse-corpus (cdr lst-str)))))
			     (setq res x)))
			  )))
		    res)
		x))
	   lst-str))
  )
(defun at-nlp:lst-sym (res-corpus)
  (vl-remove-if '(lambda (x)
		   (= 'str (type x)))
		(mapcar '(lambda(x)
			   (if (and
				(listp x)
				(listp (cdr x))
				(cddr x))
			       (cons (cddr x)
				     (cadr x))
			     x)
			   )
			res-corpus)))
(defun at-nlp:parse-attribute (att / lst-att )
  (setq att (@nlp:flatten
	     (mapcar '(lambda(x)
		       (if(= 'color (car x))
			  (list
			   (cons 'attribute 62)
			   (cons 'compare "=")
			   (cons (itoa (cdr x)) nil))
			 x))
		     att)))
  (while (setq att (member (assoc 'attribute att) att))
    (setq curr-att-dxf (cdr (car att)))
    (setq att (cdr att))
    (setq curr-bool "and")
    (setq curr-att nil)
    (while (and att
		(or (/= 'attribute (caar att))
		    (and (= 'attribute (caar att))
			 (= curr-att-dxf (cdr (car att))))
		    ))
      (if (and (= 'attribute (caar att))
	       (= curr-att-dxf (cdar att)))
	  (setq att (cdr att)))
      (cond
	((and (= 'compare (car (nth 0 att)))
	      (null (cadr (nth 1 att))))
	 (cond
	   ((= "=" (cdr (nth 0 att)))
	    (setq curr-att
		  (cons
		   (dxf-pair curr-att-dxf
			     (car (nth 1 att)))
		   curr-att))
	    )
	   (t
	    (setq curr-att
		  (cons
		   (if (= curr-att-dxf 10)
		       (cons -4 (strcat (cdr (nth 0 att))","(cdr (nth 0 att))",*"))
		       (cons -4 (cdr (nth 0 att))))
		   (cons
		    (dxf-pair curr-att-dxf
			      (car (nth 1 att)))
		    curr-att)))))
	 (setq att (cddr att))
	 )
	((=  'bool  (car (nth 0 att)))
	 (setq curr-bool (cdr (nth 0 att)))
	 (setq att (cdr att)))
	(t (setq att (cdr att)))
	))
    (setq lst-att
	  (if(> (length curr-att) 1)
	     (append
	      (list (cons -4  (strcat "<" curr-bool)))
	      curr-att
	      (list (cons -4 (strcat curr-bool">")))
	      lst-att)
	     (append
	      curr-att
	      lst-att)))
    )
  lst-att)
(defun dxf-pair (dxf str)
  (cond
   ((or (<= 0 dxf 9)
	(<= 100 dxf 101)
	(<= 300 dxf 309)
	(<= 410 dxf 419)
	(<= 430 dxf 439)
	(<= 470 dxf 479)
	(<= 999 dxf 1009))
    (cons dxf str))
   ((or (<= 40 dxf 59)
	(<= 110 dxf 149)
	(<= 210 dxf 239)
	(<= 460 dxf 469)
	(<= 1010 dxf 1059)
	)
    (cons dxf (atof str)))
   ((or (<= 60 dxf 99)
	(<= 160 dxf 179)
	(<= 270 dxf 289)
	(<= 370 dxf 389)
	(<= 400 dxf 409)
	(<= 420 dxf 429)
	(<= 440 dxf 459)
	(<= 1060 dxf 1071)
	)
    (cons dxf (atoi str)))
   ((<= 10 dxf 39)
    (cons dxf (point:2d->3d(mapcar 'atof (string:to-list str ",")))))
   (t 
    (cons dxf str))))

(defun at-nlp:gen-code (res-corpus / res)
  (setq res (at-nlp:lst-sym res-corpus))
  "更新选择集"
  (defun at-nlp:entmod (res / att-pairs)
    (setq att-pairs (at-nlp:parse-attribute res))
    (mapcar 'entmod 
	    (mapcar '(lambda(lst-ent)
		       (foreach att-pair att-pairs
				(if (assoc (car att-pair) lst-ent)
				    (setq lst-ent (subst att-pair (assoc (car att-pair) lst-ent) lst-ent))
				  (setq lst-ent (append lst-ent (list att-pair)))
				  ))
		       lst-ent)
		    (mapcar 'entget (pickset:to-list (ssget "I"))))
	    )
    (command "regen"))
  (cond
   ((string-equal (cdr (assoc 'verb res)) "ssget")
    (list
     'sssetfirst
     nil
     (list 'setq 'tmp-ss
	   (append
	    (list 'ssget)
	    (if (= "x" (cdr (assoc 'prep res)))
		(list (cdr (assoc 'prep res))))
	    (list 
	     (cons 'quote
		   (list
		    (append
		     (if (cdr (assoc 'entity res))
			 (list (cons 0 (cdr (assoc 'entity res)))))
		     (at-nlp:parse-attribute res)
		     )))))))
    )
   ((string-equal (cdr (assoc 'verb res)) "entmod")
    (cons 'at-nlp:entmod
	  (list (cons 'quote (list res))))
    )
   ))
(defun at-nlp:verb-names (only-supported / out)
  "返回语料库中的动词候选；ONLY-SUPPORTED 为真时仅返回已实现的动词。"
  (setq out nil)
  (foreach item at-nlp:*verb*
    (if (and (listp item)
             (car item)
             (if only-supported
                 (member (cadr item) '("ssget" "entmod"))
               t))
        (setq out (append out (list (car item))))))
  out)
(defun at-nlp:verb-word (handler / out)
  "根据处理函数名反查语料库中的动词词条。"
  (setq out nil)
  (foreach item at-nlp:*verb*
    (if (and (null out)
             (listp item)
             (equal (cadr item) handler))
        (setq out (car item))))
  out)
(defun at-nlp:join-parts (parts sep / res)
  "用分隔符 SEP 连接字符串列表 PARTS。"
  (setq res "")
  (foreach part parts
    (setq res (if (= res "") part (strcat res sep part))))
  res)
(defun at-nlp:unique-append (base extra / out)
  "合并 BASE 与 EXTRA 两个字符串列表并去重。"
  (setq out base)
  (foreach item extra
    (if (and item (not (member item out)))
        (setq out (append out (list item)))))
  out)
(defun at-nlp:char-overlap-p (a b / i n hit)
  "判断字符串 A 与 B 是否至少共享一个字符。"
  (setq i 1
        n (strlen a)
        hit nil)
  (while (and (<= i n) (null hit))
    (if (vl-string-search (substr a i 1) b)
        (setq hit t))
    (setq i (1+ i)))
  hit)
(defun at-nlp:unknown-words (parsed / words)
  "提取解析结果中未被语料识别的原始字符串词条。"
  (setq words nil)
  (foreach item parsed
    (if (and (= 'str (type item))
             (/= "" item)
             (not (member item words)))
        (setq words (cons item words))))
  (reverse words))
(defun at-nlp:suggest-terms (text / candidates)
  "从语料库中按字符重合度为输入 TEXT 推荐候选词。"
  (setq candidates nil)
  (foreach group (list at-nlp:*verb* at-nlp:*entity* at-nlp:*attribute*
                       at-nlp:*color* at-nlp:*bool* at-nlp:*compare*
                       at-nlp:*prep* at-nlp:*tangent* at-nlp:*tangent-attribute*)
    (if group
        (foreach item group
          (if (and (listp item)
                   (stringp (car item))
                   (< (length candidates) 12)
                   (at-nlp:char-overlap-p (car item) text)
                   (not (member (car item) candidates)))
              (setq candidates (append candidates (list (car item))))))))
  candidates)
(defun at-nlp:print-hint (title candidates examples)
  "输出解析失败标题、候选词与示例提示，返回 nil。"
  (princ (strcat "\n[NLP] " title))
  (if candidates
      (princ (strcat "\n  候选: " (at-nlp:join-parts candidates " / "))))
  (if examples
      (princ (strcat "\n  示例: " examples)))
  (princ "\n")
  (princ)
  nil)
(defun at-nlp:parse-failure-hint (parsed text / res verb words candidates verb-word)
  "解析失败时输出候选词与示例提示，不静默返回 nil。"
  (setq res (if parsed (at-nlp:lst-sym parsed)))
  (setq verb (if res (cdr (assoc 'verb res))))
  (setq words (at-nlp:unknown-words parsed))
  (setq candidates (at-nlp:suggest-terms text))
  (cond
    ((null parsed)
     (at-nlp:print-hint "输入为空，未生成代码。"
                        (at-nlp:verb-names nil)
                        "选择所有半径等于5的圆；修改为绿色"))
    ((null verb)
     (at-nlp:print-hint
      (if words
          (strcat "无法识别的指令（未找到动词）: "
                  (at-nlp:join-parts words " "))
        "无法识别的指令（未找到动词）。")
      (at-nlp:unique-append (at-nlp:verb-names nil) candidates)
      "选择所有半径等于5的圆；修改为绿色"))
    ((not (member verb '("ssget" "entmod")))
     (setq verb-word (at-nlp:verb-word verb))
     (at-nlp:print-hint
      (strcat "暂不支持的动词: "
              (if verb-word verb-word verb))
      (at-nlp:unique-append (at-nlp:verb-names t) candidates)
      "选择所有半径等于5的圆；修改为绿色"))
    (t
     (at-nlp:print-hint
      "无法生成可执行代码，请检查指令格式。"
      (at-nlp:unique-append (at-nlp:verb-names t) candidates)
      "选择所有半径等于5的圆；修改为绿色"))))
(defun at-nlp:paren-balanced-p (s / i n ch depth in-str esc)
  "检查字符串 S 的圆括号与双引号是否配对。"
  (setq i 1
        n (strlen s)
        depth 0
        in-str nil
        esc nil)
  (while (and (<= i n) (>= depth 0))
    (setq ch (substr s i 1))
    (cond
      (esc
       (setq esc nil))
      (in-str
       (cond
         ((= ch "\\")
          (setq esc t))
         ((= ch "\"")
          (setq in-str nil))))
      ((= ch "\"")
       (setq in-str t))
      ((= ch ";")
       (while (and (<= i n) (/= (substr s i 1) "\n"))
         (setq i (1+ i)))
       (setq i (1- i)))
      ((= ch "(")
       (setq depth (1+ depth)))
      ((= ch ")")
       (setq depth (1- depth))))
    (setq i (1+ i)))
  (and (zerop depth) (null in-str)))

(defun at-nlp:function-p (sym / name specials res found item)
  "判断符号 SYM 是否为特殊形式或已定义函数。"
  (setq specials '("QUOTE" "SETQ" "IF" "PROGN" "COND" "AND" "OR" "NOT"
                   "WHILE" "FOREACH" "REPEAT" "LAMBDA" "FUNCTION" "DEFUN"))
  (setq name (strcase (vl-symbol-name sym)))
  (if (member name specials)
      t
    (progn
      (setq res (vl-catch-all-apply 'atoms-family (list 1 (list name))))
      (cond
        ((vl-catch-all-error-p res)
         (if (member name '("SSGET" "SSSETFIRST" "ENTMOD" "AT-NLP:ENTMOD"
                            "LIST" "CONS" "APPEND" "MAPCAR" "CAR" "CDR"))
             t))
        (t
         (setq found nil)
         (foreach item res
           (cond
             ((and item (= 'sym (type item))
                   (= name (strcase (vl-symbol-name item))))
              (setq found t))
             ((and item (= 'str (type item))
                   (= name (strcase item)))
              (setq found t))))
         found)))))

(defun at-nlp:check-list (items / found)
  "递归检查列表 ITEMS 中各子表单的调用。"
  (setq found nil)
  (while (and (null found) (listp items) items)
    (if (listp (car items))
        (setq found (at-nlp:check-calls (car items))))
    (if (atom (cdr items))
        (setq items nil)
      (setq items (cdr items))))
  found)

(defun at-nlp:check-calls (form / op)
  "递归检查表单 FORM 中调用的函数是否已定义；返回首个未定义函数名或 nil。"
  (if (or (null form) (not (listp form)))
      nil
    (if (= 'sym (type (car form)))
        (progn
          (setq op (vl-symbol-name (car form)))
          (if (= "QUOTE" (strcase op))
              nil
            (if (at-nlp:function-p (car form))
                (at-nlp:check-list (cdr form))
              op)))
      (at-nlp:check-list form))))

(defun at-nlp:check-code (code / s err bad)
  "检查生成的 AutoLISP 代码 CODE：括号/字符串配对与函数存在性；通过返回 nil，否则返回错误信息。"
  (if (null code)
      "生成结果为空。"
    (progn
      (setq s (vl-prin1-to-string code))
      (setq err (if (at-nlp:paren-balanced-p s) nil "括号或字符串不配对。"))
      (if (null err)
          (progn
            (setq bad (at-nlp:check-calls code))
            (if bad
                (strcat "调用了未定义的函数: " bad)))
        err))))

(defun @nlp:nlp (str / parsed code err)
  "解析中文指令并生成 AutoLISP 代码；解析失败或代码检查未通过时输出提示并返回 nil。"
  (setq str (if (stringp str) str ""))
  (setq parsed (if (/= str "")
                   (at-nlp:parse-corpus (string:to-list str ";"))))
  (setq code (if parsed (at-nlp:gen-code parsed)))
  (setq err (if code (at-nlp:check-code code)))
  (if code
      (if err
          (at-nlp:print-hint
           (strcat "生成代码未通过检查: " err)
           (at-nlp:verb-names t)
           "选择所有半径等于5的圆；修改为绿色")
        code)
    (at-nlp:parse-failure-hint parsed str)))
