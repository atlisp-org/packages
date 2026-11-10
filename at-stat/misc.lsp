;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat 杂项（misc）
;; 标注线段长度 / 文字输出Excel / 文字计算
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ---------- 标注线段长度 ----------

(defun at-stat:mark-lengths (ents prefix suffix layer / res ent l pt te)
  "标注线段长度：为每条线型实体在中点绘制 前缀+长度+后缀 文字。
  ents: 线型图元列表；prefix/suffix: 前后缀（nil = 无）；
  layer: 文字图层（nil = 当前图层）。"
  "((实体 长度 文字图元) ...) 列表"
  "示例: (at-stat:mark-lengths (at-stat:pick-ents \"选: \" '((0 . \"LINE\"))) \"L=\" \"\" nil)"
  (if (null entity:make-text) (require 'entity:*))
  (if (null curve:midpoint) (require 'curve:*))
  (setq res nil)
  (foreach ent ents
    (if (setq l (at-stat:ent-length ent))
        (progn
          (setq pt (curve:midpoint ent))
          (setq te (entity:make-text
                    (strcat (if prefix prefix "")
                           (at-stat:fmt l 2)
                           (if suffix suffix ""))
                    pt (@:scale 2.5) 0 1.0 0 "M"))
          (if te
              (progn
                (if layer (at-stat:ent-layer te layer))
                (setq res (cons (list ent l te) res)))))))
  (reverse res))

(defun at-stat:text-length (/ ents prefix suffix layer)
  "标注线段长度：选择线型实体后，在中点绘制长度文字（可加前后缀）。"
  ""
  ""
  (setq ents (at-stat:pick-ents "选择线/曲线: "
              '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE"))))
  (if ents
      (progn
        (setq prefix (getstring t "\n前缀<无>: "))
        (setq suffix (getstring t "\n后缀<无>: "))
        (setq layer (getstring t "\n文字图层<当前>: "))
        (if (null std:startundo) (require 'std:*))
        (std:startundo *doc*)
        (at-stat:mark-lengths ents
                                (if (> (strlen prefix) 0) prefix nil)
                                (if (> (strlen suffix) 0) suffix nil)
                                (if (> (strlen layer) 0) layer nil))
        (std:endundo *doc*)))
  (princ))

(defun at-stat:ai-text-length (ents prefix suffix layer / res)
  "AI 调用入口：标注线段长度（中点长度文字），无交互、不弹窗。
  ents: 线型图元列表（选择集或 ename 列表）；prefix: 前缀（nil = 无）；
  suffix: 后缀（nil = 无）；layer: 文字图层（nil = 当前图层）。
  return: ((实体 长度 文字图元) ...) 列表；无线型实体返回 nil。
  示例: (at-stat:ai-text-length (ssget \"x\" '((0 . \"LINE\"))) \"L=\" \"\" nil)"
  (setq res (at-stat:mark-lengths (at-stat:to-ents ents) prefix suffix layer))
  (if res res nil))

;; ---------- 文字输出Excel ----------

(defun at-stat:transpose (m / n res i r row)
  "二维矩阵转置（缺项补空串）。"
  "二维矩阵"
  "示例: (at-stat:transpose '((1 2) (3 4) (5))) => ((1 3 5) (2 4 \"\"))"
  (if (null m)
      nil
      (progn
        (setq n (apply 'max (mapcar 'length m))
              res nil i 0)
        (while (< i n)
          (setq row nil)
          (foreach r m
            (if (nth i r)
                (setq row (cons (nth i r) row))
                (setq row (cons "" row))))
          (setq res (cons (reverse row) res))
          (setq i (1+ i)))
        (reverse res))))

(defun at-stat:text2excel-data (ents rows cols / lst res ent content)
  "文字输出Excel数据：提取 TEXT/MTEXT 内容，按 Y 降序 → X 升序排列。
  ents: 文字图元列表；cols: 列数（rows 为 nil 时按每行 cols 个分行）；
  rows: 行数（cols 为 nil 时按列填充，列数 = ceil(n/rows)）；
  两者皆 nil → 单行。
  返回: 文字内容二维矩阵。"
  "二维矩阵"
  "示例: (at-stat:text2excel-data (at-stat:pick-ents \"选: \" '((0 . \"TEXT\"))) nil 5)"
  (if (null text:get-mtext) (require 'text:*))
  (setq lst nil)
  (foreach ent ents
    (cond
     ((null ent) nil)
     ((= "TEXT" (entity:getdxf ent 0))
      (setq content (at-stat:clean-text (entity:getdxf ent 1)))
      (if content
          (setq lst (cons (cons (entity:getdxf ent 10) content) lst))))
     ((= "MTEXT" (entity:getdxf ent 0))
      (setq content (at-stat:clean-text (text:get-mtext ent)))
      (if content
          (setq lst (cons (cons (entity:getdxf ent 10) content) lst))))
     (t nil)))
  (if lst
      (progn
        (setq lst
             (sort lst
                   (function (lambda (a b)
                               (if (/= (cadr (car a)) (cadr (car b)))
                                   (> (cadr (car a)) (cadr (car b)))
                                   (< (car (car a)) (car (car b))))))))
        (setq res (mapcar 'cdr lst))
        (cond
         ((and (numberp cols) (> cols 0) (null rows))
          (at-stat:chunk res cols))
         ((and (numberp rows) (> rows 0) (null cols))
          (at-stat:transpose (at-stat:chunk res rows)))
         (t (list res))))
      nil))

(defun at-stat:pick-file (msg / file)
  "交互选择保存文件（csv/xlsx），返回路径；取消返回 nil。"
  "字符串"
  "示例: (at-stat:pick-file \"另存为:\")"
  (setq file (getfiled msg (strcat (getvar "dwgprefix") "stat.")
                       "CSV 文件 (*.csv)|*.csv|Excel 文件 (*.xlsx)|*.xlsx|所有文件 (*.*)|*.*||"))
  (if file file nil))

(defun at-stat:text2excel (/ ents cols rows file data)
  "文字输出Excel：选择文字后按位置排列，导出为 Excel/CSV 文件。"
  ""
  ""
  (setq ents (at-stat:pick-ents "选择文字(TEXT/MTEXT): "
                                  '((0 . "TEXT,MTEXT"))))
  (if ents
      (progn
        (setq cols (getint "\n列数<0=按行数自动>: "))
        (setq rows (getint "\n行数<0=自动>: "))
        (if (setq file (at-stat:pick-file "另存为:"))
            (progn
              (setq data (at-stat:text2excel-data ents
                                                     (if (and (numberp rows) (> rows 0))
                                                         rows nil)
                                                     (if (and (numberp cols) (> cols 0))
                                                         cols nil)))
              (if (null data)
                  (princ "\nat-stat: 无有效文字。")
                  (at-stat:write-table-file data file))))))
  (princ))

(defun at-stat:ai-text2excel (ents out-file rows cols / data)
  "AI 调用入口：文字输出Excel（按 Y 降序 → X 升序排列），无交互、不弹窗。
  ents: 文字图元列表（选择集或 ename 列表）；out-file: 输出路径（.csv/.xlsx）；
  rows: 行数（cols 为 nil 时按列填充）；cols: 列数（rows 为 nil 时按行分行）；
  两者皆 nil → 单行。
  return: 文字内容二维矩阵；无有效文字返回 nil。
  示例: (at-stat:ai-text2excel (ssget \"x\" '((0 . \"TEXT\"))) \"d:/t.csv\" nil 5)"
  (setq data (at-stat:text2excel-data (at-stat:to-ents ents) rows cols))
  (if data
      (progn
        (if out-file (at-stat:write-table-file data out-file))
        data)
      nil))

;; ---------- 文字计算 ----------

(defun at-stat:eval-txt-num (str / s i c ok r)
  "安全计算文字数值表达式：仅允许 0-9 . + - * / ( ) 空格。
  str: 文字内容。"
  "数值；含其他字符或表达式非法返回 nil"
  "示例: (at-stat:eval-txt-num \"1+2*3\") => 7.0"
  (if (null str)
      nil
      (progn
        (setq s (at-stat:trim str))
        (if (= 0 (strlen s))
            nil
            (progn
              (setq ok t i 1)
              (while (and ok (<= i (strlen s)))
                (setq c (substr s i 1))
                (if (not (member c '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9"
                                    "." "+" "-" "*" "/" "(" ")" " ")))
                    (setq ok nil))
                (setq i (1+ i)))
              (if ok
                  (progn
                    (setq s (at-stat:str-replace " " "" s))
                    (if (= 0 (strlen s))
                        nil
                        (progn
                          (setq r (vl-catch-all-apply 'read (list s)))
                          (if (and (not (vl-catch-all-error-p r))
                                   (or (numberp r) (listp r)))
                              (progn
                                (setq r (vl-catch-all-apply 'eval (list r)))
                                (if (and (not (vl-catch-all-error-p r))
                                         (numberp r))
                                    r
                                    nil))
                              nil))))
        nil))))))

(defun at-stat:cale-data (ents op / res n first ent str val)
  "文字计算：提取每个文字中的数值表达式值（安全 eval）并求和/连乘。
  ents: 文字图元列表；op: \"sum\" 求和 / \"prod\" 连乘（其他 = 求和）。
  返回: (结果值 有效个数)；无有效数值文字返回 nil。"
  "(数值 整数)"
  "示例: (at-stat:cale-data (at-stat:pick-ents \"选: \" '((0 . \"TEXT\"))) \"sum\")"
  (if (null text:get-mtext) (require 'text:*))
  (setq res 0.0 n 0 first t)
  (foreach ent ents
    (cond
     ((null ent) nil)
     ((= "TEXT" (entity:getdxf ent 0))
      (setq str (entity:getdxf ent 1)))
     ((= "MTEXT" (entity:getdxf ent 0))
      (setq str (text:get-mtext ent)))
     (t nil))
    (if (setq val (at-stat:eval-txt-num str))
        (progn
          (setq n (1+ n))
          (if first
              (progn
                (setq res val)
                (setq first nil))
              (if (= "prod" op)
                  (setq res (* res val))
                  (setq res (+ res val)))))))
  (if (> n 0)
      (list res n)
      nil))

(defun at-stat:cale-mark (ents op result-pt layer / d res te)
  "文字计算：计算文字数值之和/积，result-pt 给定时在图中绘制结果文字。
  ents: 文字图元列表；op: \"sum\"/\"prod\"；result-pt: 结果点（nil = 不绘制）；
  layer: 结果文字图层（nil = 当前图层）。"
  "(结果值 有效个数 结果文字图元或nil)；无有效数值文字返回 nil"
  "示例: (at-stat:cale-mark (at-stat:pick-ents \"选: \" '((0 . \"TEXT\"))) \"sum\" nil nil)"
  (if (null (setq d (at-stat:cale-data ents op)))
      (progn
        (princ "\nat-stat: 未找到有效数值文字。")
        nil)
      (progn
        (setq te nil)
        (if result-pt
            (progn
              (if (null entity:make-text) (require 'entity:*))
              (setq te (entity:make-text (at-stat:fmt (car d) 4)
                                          result-pt (@:scale 2.5) 0 1.0 0 "M"))
              (if (and te layer) (at-stat:ent-layer te layer))))
        (princ (strcat "\nat-stat: 计算结果: " (at-stat:fmt (car d) 4)
                       " (共 " (itoa (cadr d)) " 项)"))
        (list (car d) (cadr d) te))))

(defun at-stat:cale-txt (/ ents op pt)
  "文字计算：选择含数值表达式的文字，求和/连乘并标注结果。"
  ""
  ""
  (setq ents (at-stat:pick-ents "选择文字: " '((0 . "TEXT,MTEXT"))))
  (if ents
      (progn
        (setq op (getkword "\n计算方式 [求和(S)/连乘(P)]<S>: " "S P"))
        (if (= "P" op) (setq op "prod"))
        (setq pt (getpoint "\n指定结果点(Esc跳过): "))
        (if (null std:startundo) (require 'std:*))
        (std:startundo *doc*)
        (at-stat:cale-mark ents (if op op "sum") pt nil)
        (std:endundo *doc*)))
  (princ))

(defun at-stat:ai-cale-txt (ents op result-pt / d)
  "AI 调用入口：文字计算（文字中数值表达式安全 eval），无交互、不弹窗。
  ents: 文字图元列表（选择集或 ename 列表）；op: \"sum\" 求和 / \"prod\" 连乘；
  result-pt: 结果点（绘制结果文字，nil = 不绘制）。
  return: (结果值 有效个数 结果文字图元或nil)；无有效数值文字返回 nil。
  示例: (at-stat:ai-cale-txt (ssget \"x\" '((0 . \"TEXT\"))) \"sum\" '(0 0 0))"
  (setq d (at-stat:cale-mark (at-stat:to-ents ents) op result-pt nil))
  (if d d nil))

;; ---------- 文字筛选导出 ----------

(defun at-stat:text-rows (ents / res ent typ content pt layer style height)
  "提取文字逐条信息：内容、图层、样式、字高、X、Y，按 Y 降序、X 升序排序。
  ents: TEXT/MTEXT 图元列表。
  返回二维列表 ((内容 图层 样式 字高 X Y) ...)；无有效文字返回 nil。"
  "list 或 nil"
  "示例: (at-stat:text-rows (at-stat:pick-ents \"选: \" '((0 . \"TEXT\"))))"
  (if (null text:get-mtext) (require 'text:*))
  (setq res nil)
  (foreach ent ents
    (cond
     ((null ent) nil)
     ((= "TEXT" (entity:getdxf ent 0))
      (setq content (at-stat:clean-text (entity:getdxf ent 1))))
     ((= "MTEXT" (entity:getdxf ent 0))
      (setq content (at-stat:clean-text (text:get-mtext ent))))
     (t (setq content nil)))
    (if (and content (/= "" content))
        (progn
          (setq pt (entity:getdxf ent 10))
          (setq layer (entity:getdxf ent 8))
          (setq style (entity:getdxf ent 7))
          (setq height (entity:getdxf ent 40))
          (if pt
              (setq res (cons (list content layer style height
                                    (car pt) (cadr pt))
                              res))))))
  (setq res (reverse res))
  (if res
      (sort res
            (function
             (lambda (a b)
               (if (/= (nth 5 a) (nth 5 b))
                   (> (nth 5 a) (nth 5 b))
                   (< (nth 4 a) (nth 4 b))))))
      nil))

(defun at-stat:text-keyword-hit-p (content keywords / hit kw)
  "判断文字内容是否命中任一关键字（不区分大小写，OR）。
  keywords 为空表示全部命中。
  返回 t 或 nil。"
  "t 或 nil"
  "示例: (at-stat:text-keyword-hit-p \"DN100\" '(\"dn\")) => T"
  (if (null keywords)
      t
      (progn
        (setq hit nil)
        (foreach kw keywords
          (if (and (not hit) kw (/= "" (at-stat:to-str kw)))
              (if (vl-string-search (strcase (at-stat:to-str kw))
                                    (strcase content))
                  (setq hit t))))
        hit)))

(defun at-stat:text-row-pass-p (row layers keywords mode / layer content hit)
  "判断一行文字是否通过图层/关键字筛选。
  row: (内容 图层 样式 字高 X Y)；layers: 图层列表（nil=全部，精确匹配）；
  keywords: 关键字列表（nil=全部）；mode: \"include\"/\"exclude\"。
  返回 t 或 nil。"
  "t 或 nil"
  "示例: (at-stat:text-row-pass-p '(\"DN100\" \"PIPE\" nil nil 0 0)
          '(\"PIPE\") '(\"DN\") \"include\") => T"
  (setq layer (nth 1 row) content (car row))
  (setq hit (if layers (if (member layer layers) t nil) t))
  (if hit
      (progn
        (setq hit (at-stat:text-keyword-hit-p content keywords))
        (if (= "EXCLUDE" (strcase (if mode (at-stat:to-str mode) "INCLUDE")))
            (setq hit (if hit nil t)))))
  hit)

(defun at-stat:ai-text-export (ss out-file layers keywords mode / rows data)
  "AI 入口：按图层/关键字筛选文字并导出 CSV/XLSX，无交互、不弹窗。
  ss: 选择集或 ename 列表；out-file: 输出路径（.csv/.xlsx，nil=只返回数据）；
  layers: 图层名列表（nil/空=全部，精确匹配）；
  keywords: 关键字列表（nil/空=全部，不区分大小写，任一命中）；
  mode: \"include\"（默认，任一关键字命中）/\"exclude\"（排除关键字）。
  返回二维矩阵（含表头：内容/图层/样式/字高/X/Y）；无数据返回 nil 且不写文件。"
  "list 或 nil"
  "示例: (at-stat:ai-text-export (ssget \"x\" '((0 . \"TEXT\"))) \"d:/t.csv\"
          '(\"PIPE\") '(\"DN\") \"include\")"
  (setq rows (at-stat:text-rows (at-stat:to-ents ss)))
  (setq data nil)
  (foreach row rows
    (if (at-stat:text-row-pass-p row layers keywords mode)
        (setq data (cons row data))))
  (setq data (reverse data))
  (if data
      (progn
        (setq data (cons (list "内容" "图层" "样式" "字高" "X" "Y") data))
        (if out-file (at-stat:write-table-file data out-file))
        data)
      (progn (princ "\nat-stat: 没有符合筛选条件的文字。") nil)))

(defun at-stat:text-export (/ ents layer-str kw-str layers keywords mode file)
  "文字筛选导出：选择文字后按图层/关键字筛选，导出 CSV/XLSX。
  返回 nil。"
  "nil"
  (setq ents (at-stat:pick-ents "选择文字(TEXT/MTEXT): "
                                '((0 . "TEXT,MTEXT"))))
  (if ents
      (progn
        (if (null string:split) (require 'string:*))
        (setq layer-str (getstring t "\n图层(逗号分隔, 回车=全部): "))
        (setq layers (if (= "" layer-str)
                         nil
                         (vl-remove ""
                                    (string:split layer-str
                                                  '("," "，" ";")))))
        (setq kw-str (getstring t "\n关键字(逗号分隔, 回车=全部): "))
        (setq keywords (if (= "" kw-str)
                           nil
                           (vl-remove ""
                                      (string:split kw-str
                                                    '("," "，" ";")))))
        (setq mode (getkword "\n筛选方式 [包含(I)/排除(E)] <I>: "))
        (if (= mode "E") (setq mode "exclude") (setq mode "include"))
        (if (setq file (at-stat:pick-file "另存为:"))
            (if (at-stat:ai-text-export ents file layers keywords mode)
                (princ "\nat-stat: 导出完成。")
                (princ "\nat-stat: 没有符合筛选条件的文字。")))))
  (princ))

