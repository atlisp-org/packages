;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-math/math-extra.lsp — 面积单位换算（平方米 → 亩）
;; 1 亩 = 2000/3 m² ≈ 666.6667 m²
;; AI 入口全参数、无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:numberp) (require 'string:*))
(if (null entity:getdxf) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null text:get-mtext) (require 'text:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("数学2"
    ("平方转亩" "(at-math:sqm-to-mu)"))))

;; ============ 换算核心 ============

(defun at-math:ai-sqm-to-mu (value)
  "平方米转亩：1 亩 = 2000/3 m² ≈ 666.6667 m²。
   value: 平方米数值（整数或实数）。
   返回亩值（实数），参数不是数字时返回 nil。"
  "real 或 nil"
  "(at-math:ai-sqm-to-mu 1333.3333) => 2.0"
  (if (numberp value)
      (/ (float value) (/ 2000.0 3.0))))

(defun @math:num->str (v digits / dz s)
  "按固定小数位格式化数值（保留末尾 0，不受 DIMZIN 影响）。
   返回 string。"
  "string"
  "(@math:num->str 3.5 2) => \"3.50\""
  (setq dz (getvar "dimzin"))
  (setvar "dimzin" 0)
  (setq s (rtos v 2 digits))
  (setvar "dimzin" dz)
  s)

(defun @math:ent-content (e / typ)
  "取文字内容（TEXT/ATTRIB/TCH_TEXT 用组码 1，MTEXT 去格式）。
   返回 string，非文字图元返回 nil。"
  "string 或 nil"
  "(@math:ent-content (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
    ((member typ '("TEXT" "ATTRIB" "TCH_TEXT"))
     (entity:getdxf e 1))
    ((= typ "MTEXT")
     (if (null text:get-mtext) (require 'text:*))
     (text:get-mtext e))
    (t nil)))

(defun @math:ent-set-content (e s / typ obj r)
  "写文字内容（TEXT/ATTRIB 用 entmod，MTEXT 用 TextString，TCH_TEXT 尽力 entmod）。
   返回 t，失败返回 nil。"
  "t 或 nil"
  "(@math:ent-set-content (car (entsel)) \"123\")"
  (setq typ (entity:getdxf e 0))
  (cond
    ((member typ '("TEXT" "ATTRIB"))
     (entity:putdxf e 1 s)
     t)
    ((= typ "MTEXT")
     (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
     (if (vl-catch-all-error-p obj)
         nil
         (not (vl-catch-all-error-p
               (vl-catch-all-apply 'vla-put-TextString (list obj s))))))
    ((= typ "TCH_TEXT")
     (setq r (vl-catch-all-apply
              (function
               (lambda ()
                 (entmod (subst (cons 1 s) (assoc 1 (entget e)) (entget e)))))))
     (not (vl-catch-all-error-p r)))
    (t nil)))

;; ============ AI 入口 ============

(defun at-math:ai-text-sqm-to-mu (ents digits / lst res e content v new)
  "把选中的纯数字文字改成亩值（AI 入口，无交互）。
   ents: 文字 ename 列表或选择集；digits: 保留小数位（nil=2）。
   只处理 TEXT/MTEXT/ATTRIB/TCH_TEXT 中内容为纯数字的文字，
   写回换算后的亩值（不追加单位）。
   返回 (ename . 亩值) 列表，失败返回 nil。
   示例: (at-math:ai-text-sqm-to-mu ents 2)"
  "list 或 nil"
  "(at-math:ai-text-sqm-to-mu (pickset:to-list (ssget)) 2)"
  (setq lst (cond ((eq 'pickset (type ents)) (pickset:to-list ents))
                  ((listp ents) ents)
                  ((p:enamep ents) (list ents))
                  (t nil)))
  (if (null lst)
      (progn (princ "at-math:ai-text-sqm-to-mu: ents 为空") nil)
      (progn
        (setq digits (if (and (numberp digits) (>= digits 0)) (fix digits) 2))
        (setq res nil)
        (foreach e lst
          (setq content (if (p:enamep e) (@math:ent-content e)))
          (if (and content (string:numberp (vl-string-trim " \t" content)))
              (progn
                (setq v (atof (vl-string-trim " \t" content)))
                (setq v (at-math:ai-sqm-to-mu v))
                (setq new (@math:num->str v digits))
                (if (and (@math:ent-set-content e new)
                         (= new (@math:ent-content e)))
                    (setq res (cons (cons e v) res))))))
        (if res
            (progn
              (princ (strcat "\n已换算 " (itoa (length res)) " 个文字为亩值"))
              (reverse res))))))

;; ============ 交互入口 ============

(defun at-math:sqm-to-mu (/ ss digits res x)
  "平方转亩：选纯数字文字，按 1 亩 = 2000/3 m² 换算后写回。
   返回 (ename . 亩值) 列表或 nil。"
  "list 或 nil"
  "(at-math:sqm-to-mu)"
  (@::prompt "平方转亩：把选中的平方米数值换算为亩（1 亩 ≈ 666.667 m²）")
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,TCH_TEXT"))))
      (progn
        (setq digits (getint "\n保留小数位数 <2>: "))
        (if (null digits) (setq digits 2))
        (setq res (at-math:ai-text-sqm-to-mu (pickset:to-list ss) digits))
        (if res
            (progn
              (princ (strcat "\n已换算 " (itoa (length res)) " 个文字："))
              (foreach x res
                (princ (strcat "\n  " (@math:num->str (cdr x) digits) " 亩"))))
            (princ "\n没有可换算的纯数字文字。")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 双列运算 / 双列统计（补充） ============

(defun at-math:num-of (e / s)
  "取文字数值。"
  "实数或 nil"
  "(at-math:num-of (car (entsel)))"
  (setq s (entity:getdxf e 1))
  (if (and (eq 'str (type s)) (string:numberp s)) (atof s) nil))

(defun at-math:fmt-num (v digits)
  "格式化数值。"
  "字符串"
  "(at-math:fmt-num 3.5 2)"
  (if (and (numberp digits) (>= digits 0))
      (rtos v 2 digits)
      (if (= v (fix v)) (itoa (fix v)) (rtos v 2 2))))

(defun at-math:ai-two-col (col1 col2 op digits out / l1 l2 i n a b v res s o)
  "双列运算：两列数字逐行运算（add/sub/mul/div/merge）。
   col1/col2: 两列文字 ename 表；op: 运算；digits: 小数位；
   out: 结果写入的文字表（可 nil，nil 时只返回结果）。
   返回结果表（数字或字符串），失败返回 nil。"
  "list 或 nil"
  "(at-math:ai-two-col col1 col2 \"add\" 2 out-ents)"
  (setq l1 (if (eq 'pickset (type col1)) (pickset:to-list col1) col1)
        l2 (if (eq 'pickset (type col2)) (pickset:to-list col2) col2)
        op (strcase (if (eq 'str (type op)) op "ADD")))
  (if (or (null l1) (null l2))
      (progn (princ "at-math:ai-two-col: 两列不能为空") nil)
      (progn
        (setq n (min (length l1) (length l2))
              i 0
              res nil)
        (while (< i n)
          (setq a (at-math:num-of (nth i l1))
                b (at-math:num-of (nth i l2)))
          (setq v (cond
                    ((or (null a) (null b)) nil)
                    ((= op "ADD") (+ a b))
                    ((= op "SUB") (- a b))
                    ((= op "MUL") (* a b))
                    ((= op "DIV") (if (equal b 0.0 0.000001) nil (/ a b)))
                    ((= op "MERGE")
                     (strcat (if (eq 'str (type (entity:getdxf (nth i l1) 1)))
                                 (entity:getdxf (nth i l1) 1) "")
                             (if (eq 'str (type (entity:getdxf (nth i l2) 1)))
                                 (entity:getdxf (nth i l2) 1) "")))
                    (t nil)))
          (if v
              (progn
                (setq s (if (= op "MERGE") v (at-math:fmt-num v digits)))
                (if (and out (< i (length out)))
                    (progn
                      (setq o (nth i out))
                      (if (entity:getdxf o 0)
                          (progn
                            (entity:putdxf o 1 s)
                            (setq res (cons s res))))
                      )
                    (setq res (cons (if (= op "MERGE") v (atof s)) res)))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(defun at-math:ai-two-col-stat (col1 col2 / l1 l2 i n a b s1 s2 sd cnt)
  "双列统计：返回 (第一列和 第二列和 差的和 行数)。"
  "list 或 nil"
  "(at-math:ai-two-col-stat col1 col2)"
  (setq l1 (if (eq 'pickset (type col1)) (pickset:to-list col1) col1)
        l2 (if (eq 'pickset (type col2)) (pickset:to-list col2) col2))
  (if (or (null l1) (null l2))
      (progn (princ "at-math:ai-two-col-stat: 两列不能为空") nil)
      (progn
        (setq n (min (length l1) (length l2))
              i 0 s1 0.0 s2 0.0 sd 0.0 cnt 0)
        (while (< i n)
          (setq a (at-math:num-of (nth i l1))
                b (at-math:num-of (nth i l2)))
          (if (and a b)
              (setq s1 (+ s1 a) s2 (+ s2 b) sd (+ sd (- a b)) cnt (1+ cnt)))
          (setq i (1+ i)))
        (list s1 s2 sd cnt))))

(@:add-menus
 '(("数学3"
    ("双列运算" "(at-math:two-col)")
    ("双列统计" "(at-math:two-col-stat)"))))

(defun at-math:two-col (/ s1 s2 op dg out)
  (if (and (setq s1 (ssget '((0 . "TEXT"))))
           (progn (princ "\n选择第二列: ") (setq s2 (ssget '((0 . "TEXT"))))))
      (progn
        (initget "Add Sub Mul Div Merge")
        (setq op (getkword "\n运算 [加(A)/减(S)/乘(M)/除(D)/合并(G)] <加>: "))
        (setq dg (getint "\n小数位 <2>: "))
        (princ "\n选择结果文字（回车只输出）: ")
        (setq out (ssget '((0 . "TEXT"))))
        (at-math:ai-two-col (pickset:to-list s1) (pickset:to-list s2)
                            (if op op "Add") (if dg dg 2)
                            (if out (pickset:to-list out) nil))))
  (princ))

(defun at-math:two-col-stat (/ s1 s2 r)
  (if (and (setq s1 (ssget '((0 . "TEXT"))))
           (progn (princ "\n选择第二列: ") (setq s2 (ssget '((0 . "TEXT"))))))
      (progn
        (setq r (at-math:ai-two-col-stat (pickset:to-list s1) (pickset:to-list s2)))
        (if r
            (princ (strcat "\n第一列和 " (rtos (car r) 2 2)
                           "，第二列和 " (rtos (cadr r) 2 2)
                           "，差和 " (rtos (caddr r) 2 2)
                           "，行数 " (itoa (cadddr r)))))))
  (princ))

;; ============ 范围数字 / 带缀求和（补充） ============

(defun at-math:ai-range-numbers (ents lo hi / res e v)
  "范围数字：返回数值落在 [lo,hi] 内的文字表。"
  "ename 列表或 nil"
  "(at-math:ai-range-numbers (ssget '((0 . \"TEXT\"))) 10 100)"
  (setq res nil)
  (foreach e (if (eq 'pickset (type ents)) (pickset:to-list ents) ents)
    (setq v (at-math:num-of e))
    (if (and v
             (or (null lo) (>= v lo))
             (or (null hi) (<= v hi)))
        (setq res (cons e res))))
  (if res (reverse res) nil))

(defun at-math:ai-sum-prefix (ents prefix / s e txt)
  "带缀求和：只对内容以 prefix 开头的文字取数字求和。返回实数。"
  "实数"
  "(at-math:ai-sum-prefix (ssget '((0 . \"TEXT\"))) \"L=\")"
  (setq s 0.0)
  (foreach e (if (eq 'pickset (type ents)) (pickset:to-list ents) ents)
    (setq txt (entity:getdxf e 1))
    (if (and (eq 'str (type txt)) (eq 'str (type prefix))
             (= 0 (vl-string-search prefix txt)))
        (progn
          (setq txt (substr txt (1+ (strlen prefix))))
          (if (string:numberp (vl-string-trim " \t" txt))
              (setq s (+ s (atof txt)))))))
  s)
