;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-text/text-content.lsp — 文字内容批处理
;; 复现贱人工具箱 6.6 的文字类命令：拆分文字、只留字符、文字反转、
;; 小数补零、文本矩阵行列翻转。
;; AI 入口统一 @text:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:reverse) (require 'string:*))
(if (null entity:make-text) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("文本3"
    ("拆分文字" "(@text:split-text)")
    ("只留字符" "(@text:keep-only)")
    ("文字反转" "(@text:reverse)")
    ("小数补零" "(@text:pad-decimal)")
    ("行列翻转" "(@text:transpose)"))))

;; ============ 字符级公共函数 ============

(defun @text:code-class (c)
  "按字符编码返回类别：digit/alpha/chinese/space/punct。
   c: string:s2l-ansi 返回的单个字符编码。
   返回类别字符串。"
  "string"
  "(@text:code-class 65) => \"alpha\""
  (cond
    ((and (>= c 48) (<= c 57)) "digit")
    ((or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))) "alpha")
    ((> c 127) "chinese")
    ((= c 32) "space")
    (t "punct")))

(defun @text:code-str (c)
  "把单个字符编码转回字符串（DBCS/Unicode 安全）。
   返回单字符字符串。"
  "string"
  "(@text:code-str 20013)"
  (string:l2s-ansi (list c)))

(defun @text:text-codes (str)
  "把字符串拆成字符编码表（DBCS/Unicode 安全）。
   返回整数表。"
  "list"
  "(@text:text-codes \"中a\")"
  (string:s2l-ansi str))

(defun @text:keep-codes (str mode custom / keep res c cls cs)
  "按类别过滤字符，返回保留字符编码表。
   mode: digit/alpha/alnum/chinese/space/punct/custom。"
  "整数表"
  "(@text:keep-codes \"a1中\" \"digit\" nil)"
  (setq mode (strcase (@text:str mode)))
  (foreach c (@text:text-codes str)
    (setq cls (@text:code-class c))
    (setq keep
          (cond
            ((= mode "DIGIT") (= cls "digit"))
            ((= mode "ALPHA") (= cls "alpha"))
            ((= mode "ALNUM") (or (= cls "digit") (= cls "alpha")))
            ((= mode "CHINESE") (= cls "chinese"))
            ((= mode "SPACE") (= cls "space"))
            ((= mode "PUNCT") (= cls "punct"))
            ((= mode "CUSTOM")
             (setq cs (@text:code-str c))
             (if (and custom (vl-string-search cs custom)) t nil))
            (t nil)))
    (if keep
        (setq res (cons c res))))
  (reverse res))

(defun @text:mode-valid-p (mode / m)
  "判断只留字符模式是否受支持。"
  "T 或 nil"
  "(@text:mode-valid-p \"digit\")"
  (setq m (strcase (@text:str mode)))
  (if (member m (list "DIGIT" "ALPHA" "ALNUM" "CHINESE" "SPACE" "PUNCT" "CUSTOM"))
      t
      nil))

(defun @text:split-content (str delim / res i rest n)
  "按分隔符拆分字符串；delim 为 nil 或空时按字符拆。
   返回字符串列表。"
  "list"
  "(@text:split-content \"a,b\" \",\") => (\"a\" \"b\")"
  (cond
    ((or (null delim) (= delim ""))
     (mapcar '@text:code-str (@text:text-codes str)))
    (t
     (setq res nil
           rest str
           n (strlen delim))
     (while (setq i (vl-string-search delim rest))
       (setq res (cons (substr rest 1 i) res))
       (setq rest (substr rest (+ i n 1))))
     (reverse (cons rest res)))))

;; ============ 拆分文字 ============

(defun @text:ai-split (ents delim gap / infos res info content parts n total w step i pt
                       dx h ang kgb qx lay sty e acc)
  "拆分文字（AI 入口，无交互）。
   ents: 文字 ename 列表；delim: 分隔符（nil/空=按字符拆）；
   gap: 每字符步距（nil=按原文字宽度均分）。
   删除原文字，生成多个单行文字，保留样式、图层、字高、角度。
   返回新文字 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(@text:ai-split ents nil nil)"
  (if (null ents)
      (progn (princ "@text:ai-split: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos ents))
        (if (null infos)
            (progn (princ "@text:ai-split: 无有效文字") nil)
            (progn
              (command "_.UNDO" "Begin")
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info))
                      content (cdr (assoc 'content info))
                      parts (@text:split-content content delim))
                (if (< (length parts) 2)
                    (setq acc nil)
                    (progn
                      (setq dx (entget e)
                            pt (cdr (assoc 'pt info))
                            h (if (cdr (assoc 'height info))
                                  (cdr (assoc 'height info))
                                  2.5)
                            ang (if (cdr (assoc 50 dx)) (cdr (assoc 50 dx)) 0.0)
                            kgb (if (cdr (assoc 41 dx)) (cdr (assoc 41 dx)) 0.8)
                            qx (if (cdr (assoc 51 dx)) (cdr (assoc 51 dx)) 0.0)
                            lay (cdr (assoc 'layer info))
                            sty (cdr (assoc 'style info))
                            total (apply '+ (mapcar 'string:length parts)))
                      (setq w (@text:width e))
                      (if (or (null w) (<= w 0.0))
                          (setq w (* h total)))
                      (setq step (if gap gap (/ w total)))
                      (setq acc nil
                            i 0)
                      (foreach part parts
                        (setq pt (polar (cdr (assoc 'pt info)) ang (* i step)))
                        (setq n (entity:make-text part pt h ang kgb qx "LB"))
                        (if n
                            (progn
                              (entity:putdxf n 8 lay)
                              (if sty (entity:putdxf n 7 sty))
                              (setq acc (cons n acc))))
                        (setq i (+ i (string:length part))))
                      (if acc
                          (progn
                            (entdel e)
                            (setq res (append res (reverse acc)))))))
              (command "_.UNDO" "End")
              (if res
                  (progn
                    (princ (strcat "\n已拆分出 " (itoa (length res)) " 个文字"))
                    res)
                  (progn
                    (princ "\n没有可拆分的文字")
                    nil))))))))

(defun @text:split-text (/ ss delim)
  "拆分文字：选择文字，输入分隔符（回车按字符拆），拆成多个单行文字。
   返回 nil。"
  "nil"
  "(@text:split-text)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq delim (getstring t "\n分隔符 (回车按字符拆): "))
        (@text:ai-split (@text:infos-to-ents (@text:get-text-ents ss))
                        (if (= delim "") nil delim)
                        nil))
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 只留字符 ============

(defun @text:ai-keep-only (ents mode custom / infos res info content codes new e)
  "只保留指定类别的字符（AI 入口，无交互）。
   ents: 文字 ename 列表；mode: digit/alpha/alnum/chinese/space/punct/custom；
   custom: mode 为 custom 时保留的字符集合。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(@text:ai-keep-only ents \"digit\" nil)"
  (if (null ents)
      (progn (princ "@text:ai-keep-only: ents 为空") nil)
      (if (null (@text:mode-valid-p mode))
          (progn (princ (strcat "@text:ai-keep-only: 未知模式 " (@text:str mode))) nil)
          (progn
            (setq infos (@text:ents-to-infos ents))
            (if (null infos)
                (progn (princ "@text:ai-keep-only: 无有效文字") nil)
                (progn
                  (command "_.UNDO" "Begin")
                  (setq res nil)
                  (foreach info infos
                    (setq e (cdr (assoc 'ent info))
                          content (cdr (assoc 'content info))
                          codes (@text:keep-codes content mode custom)
                          new (string:l2s-ansi codes))
                    (if (/= new content)
                        (progn
                          (@text:set-content e new)
                          (setq res (cons e res)))))
                  (command "_.UNDO" "End")
                  (princ (strcat "\n已处理 " (itoa (length res)) " 个文字"))
                  (if res (reverse res) nil)))))))

(defun @text:keep-only (/ ss mode custom)
  "只留字符：选择文字，按类别只保留数字/字母/汉字等字符。
   返回 nil。"
  "nil"
  "(@text:keep-only)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (initget "Digit Alpha Alnum Chinese Space Punct Custom")
        (setq mode (getkword
                    "\n保留 [数字(D)/字母(A)/数字字母(N)/汉字(C)/空格(S)/标点(P)/自定义(U)] <数字>: "))
        (if (null mode) (setq mode "Digit"))
        (if (= mode "Custom")
            (setq custom (getstring t "\n要保留的字符: ")))
        (@text:ai-keep-only (@text:infos-to-ents (@text:get-text-ents ss))
                            mode custom))
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 文字反转 ============

(defun @text:ai-reverse (ents / infos res info content new e)
  "文字反转（AI 入口，无交互）。
   ents: 文字 ename 列表，内容首尾颠倒（中文安全）。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(@text:ai-reverse ents)"
  (if (null ents)
      (progn (princ "@text:ai-reverse: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos ents))
        (if (null infos)
            (progn (princ "@text:ai-reverse: 无有效文字") nil)
            (progn
              (command "_.UNDO" "Begin")
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info))
                      content (cdr (assoc 'content info))
                      new (string:reverse content))
                (if (/= new content)
                    (progn
                      (@text:set-content e new)
                      (setq res (cons e res)))))
              (command "_.UNDO" "End")
              (princ (strcat "\n已反转 " (itoa (length res)) " 个文字"))
              (if res (reverse res) nil))))))

(defun @text:reverse (/ ss)
  "文字反转：选择文字，把内容首尾颠倒。
   返回 nil。"
  "nil"
  "(@text:reverse)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (@text:ai-reverse (@text:infos-to-ents (@text:get-text-ents ss)))
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 小数补零 ============

(defun @text:pad-dec-str (s n / sign dot int frac res v)
  "把数字字符串统一到 n 位小数（不足补 0，超出四舍五入）。
   返回字符串。"
  "string"
  "(@text:pad-dec-str \"3.5\" 2) => \"3.50\""
  (setq sign "")
  (if (= "-" (substr s 1 1))
      (setq sign "-" s (substr s 2)))
  (setq dot (vl-string-search "." s))
  (if (= n 0)
      (setq res (rtos (atof s) 2 0))
      (progn
        (if dot
            (progn
              (setq int (substr s 1 dot)
                    frac (substr s (+ dot 2)))
              (if (> (strlen frac) n)
                  (progn
                    (setq v (rtos (atof (strcat "0." frac)) 2 n))
                    (setq dot (vl-string-search "." v))
                    (if dot
                        (setq frac (substr v (+ dot 2)))
                        (setq frac "")))))
            (setq int s
                  frac ""))
        (if (or (null int) (= int "")) (setq int "0"))
        (while (< (strlen frac) n)
          (setq frac (strcat frac "0")))
        (setq res (strcat int "." frac))))
  (strcat sign res))

(defun @text:ai-pad-decimal (ents n / infos res info content new e)
  "小数补零（AI 入口，无交互）。
   ents: 文字 ename 列表；n: 统一保留的小数位数。
   只处理内容为纯数字的文字。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(@text:ai-pad-decimal ents 2)"
  (if (or (null ents) (null n) (not (numberp n)) (< n 0))
      (progn (princ "@text:ai-pad-decimal: 参数无效") nil)
      (progn
        (setq n (fix n)
              infos (@text:ents-to-infos ents))
        (if (null infos)
            (progn (princ "@text:ai-pad-decimal: 无有效文字") nil)
            (progn
              (command "_.UNDO" "Begin")
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info))
                      content (@text:trim (cdr (assoc 'content info))))
                (if (string:numberp content)
                    (progn
                      (setq new (@text:pad-dec-str content n))
                      (if (/= new content)
                          (progn
                            (@text:set-content e new)
                            (setq res (cons e res)))))))
              (command "_.UNDO" "End")
              (princ (strcat "\n已格式化 " (itoa (length res)) " 个数字文字"))
              (if res (reverse res) nil))))))

(defun @text:pad-decimal (/ ss n)
  "小数补零：选择文字，把其中的纯数字统一到指定小数位。
   返回 nil。"
  "nil"
  "(@text:pad-decimal)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq n (getint "\n保留小数位数 <2>: "))
        (if (null n) (setq n 2))
        (@text:ai-pad-decimal (@text:infos-to-ents (@text:get-text-ents ss)) n))
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 文本矩阵行列翻转 ============

(defun @text:ai-transpose (ents rows cols / infos contents res i idx info e new)
  "文本矩阵行列翻转（AI 入口，无交互）。
   ents: 文字 ename 列表（按位置排成 rows×cols 网格）；
   rows/cols: 网格行数/列数。
   位置不变，把原行列内容翻转后写回。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(@text:ai-transpose ents 3 4)"
  (cond
    ((null ents) (princ "@text:ai-transpose: ents 为空") nil)
    ((or (null rows) (null cols) (<= rows 0) (<= cols 0))
     (princ "@text:ai-transpose: rows/cols 无效") nil)
    (t
     (setq infos (@text:sort-by-position (@text:ents-to-infos ents)))
     (if (/= (length infos) (* rows cols))
         (progn
           (princ (strcat "@text:ai-transpose: 文字数 " (itoa (length infos))
                          " 与 rows*cols 不符"))
           nil)
         (progn
           (setq contents (mapcar '(lambda (x) (cdr (assoc 'content x))) infos))
           (command "_.UNDO" "Begin")
           (setq res nil
                 i 0)
           (foreach info infos
             (setq idx (+ (* (rem i rows) cols) (/ (- i (rem i rows)) rows)))
             (setq new (nth idx contents)
                   e (cdr (assoc 'ent info)))
             (if (and new (/= new (cdr (assoc 'content info))))
                 (progn
                   (@text:set-content e new)
                   (setq res (cons e res))))
             (setq i (1+ i)))
           (command "_.UNDO" "End")
           (princ (strcat "\n已翻转 " (itoa (length res)) " 个文字"))
           (if res (reverse res) nil))))))

(defun @text:transpose (/ ss rows cols)
  "文本矩阵行列翻转：选择按网格排列的文字，输入行数、列数后翻转内容。
   返回 nil。"
  "nil"
  "(@text:transpose)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq rows (getint "\n行数: "))
        (setq cols (getint "\n列数: "))
        (@text:ai-transpose (@text:infos-to-ents (@text:get-text-ents ss))
                            rows cols))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(princ)
