;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / pset.lsp — M3-1/2 属性集：类型模板 + 单构件/批量编辑
;; 属性存构件 LData 的 PSET（alist，字符串键）；类型模板存项目 TYPES。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "属性编辑" "(at-bim:pset-edit-ui)")

(defun at-bim:type-def (name props / types)
  "定义/覆盖构件类型模板（PSet 默认值），存项目 TYPES，返回模板。
之后创建该 TYPE 的构件会自动带上这些属性。"
  "alist"
  "示例: (at-bim:type-def \"WALL-200\" '((\"FireRating\" . \"2h\") (\"IsExternal\" . T)))"
  (at-bim:proj-init)
  (setq types (at-bim:proj-get "TYPES"))
  (setq types (cons (cons name props)
                    (vl-remove-if (function (lambda (p) (equal (car p) name))) types)))
  (at-bim:proj-set "TYPES" types)
  (princ (strcat "\n类型模板 " name "：" (itoa (length props)) " 项。"))
  props)

(defun at-bim:type-get (name / p)
  "取类型模板；没有返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:type-get \"WALL-200\")"
  (setq p (assoc name (at-bim:proj-get "TYPES")))
  (if p (cdr p) nil))

(defun at-bim:type-list ()
  "列出已定义的类型模板名。"
  "字符串列表"
  "示例: (at-bim:type-list)"
  (mapcar 'car (at-bim:proj-get "TYPES")))

(defun at-bim:ai-pset-get (ent)
  "AI 入口：读构件属性集。"
  "alist"
  "示例: (at-bim:ai-pset-get (car (entsel)))"
  (cdr (assoc "PSET" (at-bim:get-data ent))))

(defun at-bim:ai-pset-set (ent key val / data ps)
  "AI 入口：设置构件的一个属性（覆盖同名），返回更新后的属性集。"
  "alist"
  "示例: (at-bim:ai-pset-set (car (entsel)) \"FireRating\" \"2h\")"
  (setq data (at-bim:get-data ent))
  (if (null data)
      (progn (princ "\nat-bim:ai-pset-set: 不是 BIM 构件。") nil)
      (progn
        (setq ps (cdr (assoc "PSET" data)))
        (setq ps (cons (cons key val)
                       (vl-remove-if (function (lambda (p) (equal (car p) key))) ps)))
        (setq data (cons (cons "PSET" ps)
                         (vl-remove-if (function (lambda (p) (equal (car p) "PSET"))) data)))
        (at-bim:set-data ent data)
        ps)))

(defun at-bim:ai-pset-batch (sel key val / n data)
  "AI 入口：给一批构件设置同一属性，返回处理数量。"
  "整数"
  "示例: (at-bim:ai-pset-batch (ssget) \"FireRating\" \"2h\")"
  (setq n 0)
  (foreach e (at-bim:ss-to-list sel)
    (setq data (at-bim:get-data e))
    (if data
        (progn (at-bim:ai-pset-set e key val) (setq n (1+ n)))))
  (princ (strcat "\n批量属性：" key " = " (vl-princ-to-string val)
                 "，共 " (itoa n) " 个构件。"))
  n)

(defun at-bim:ai-pset-apply-type (ent tname / tpl data ps)
  "AI 入口：把类型模板合并进构件属性集（已有同名属性以构件为准）。"
  "alist"
  "示例: (at-bim:ai-pset-apply-type (car (entsel)) \"WALL-200\")"
  (setq tpl (at-bim:type-get tname))
  (if (null tpl)
      (progn (princ (strcat "\nat-bim:ai-pset-apply-type: 没有类型 " tname "。")) nil)
      (progn
        (setq data (at-bim:get-data ent))
        (setq ps (append (cdr (assoc "PSET" data)) tpl))
        (setq data (cons (cons "PSET" ps)
                         (vl-remove-if (function (lambda (p) (equal (car p) "PSET"))) data)))
        (at-bim:set-data ent data)
        ps)))

(defun at-bim:ai-pset-text (ent / ps r)
  "AI 入口：属性集转一行文本。"
  "string"
  "示例: (at-bim:ai-pset-text (car (entsel)))"
  (setq ps (at-bim:ai-pset-get ent)
        r "")
  (foreach p ps
    (setq r (strcat r (if (= r "") "" " ") (car p) "=" (vl-princ-to-string (cdr p)))))
  r)

(defun at-bim:parse-value (s / n)
  "把输入字符串转成 数字/布尔/字符串。"
  "值"
  "示例: (at-bim:parse-value \"2h\")"
  (cond ((or (equal s "true") (equal s "T") (equal s "是")) T)
        ((or (equal s "false") (equal s "nil") (equal s "否")) nil)
        ((and (setq n (atof s)) (/= n 0.0) (numberp n)) n)
        (T s)))

(defun at-bim:pset-edit-ui (/ sel key val n data)
  "交互：选中构件 → 输入属性名/值 → 批量写入。"
  "nil"
  "示例: (at-bim:pset-edit-ui)"
  (@:help '("属性编辑：选择构件，输入属性名和值（批量生效）"))
  (setq sel (ssget))
  (if (null sel)
      (princ "\n未选择构件。")
      (progn
        (setq key (getstring "\n属性名(如 FireRating):"))
        (if (= key "")
            (princ "\n已取消。")
            (progn
              (setq val (getstring "\n属性值:"))
              (setq val (at-bim:parse-value val))
              (setq n 0)
              (foreach e (at-bim:ss-to-list sel)
                (setq data (at-bim:get-data e))
                (if data
                    (progn (at-bim:ai-pset-set e key val) (setq n (1+ n)))))
              (princ (strcat "\n已写入 " (itoa n) " 个构件：" key " = "
                             (vl-princ-to-string val) "。"))))))
  (princ))

(princ)
