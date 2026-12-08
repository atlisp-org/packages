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
