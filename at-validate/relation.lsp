;;; ============================================================
;;; at-validate/relation.lsp — 关系型/属性数据规则引擎（P1-3）
;;; 与 rules.lsp 的 check-rules 兼容：违规表 ((规则序号 代码 ename 实测值 期望值) ...)
;;; 支持规则类型（字符串键 alist）：
;;;   attribute-required: ("patterns" . ("块名通配"...)) ("required" . ("标签"...))
;;;   attribute-unique:   ("patterns" . ...) ("tags" . ("标签"...)) 或 ("tag" . "标签")
;;;   attribute-format:   ("patterns" . ...) ("tag" . "标签")
;;;                       ("min" . n) ("max" . n) ("chars" . "允许字符集")
;;;   attribute-ref:      ("source-patterns" . ...) ("source-tag" . "源标签")
;;;                       ("target-patterns" . ...) ("target-tag" . "目标标签")
;;;                       ("required" . T|nil)
;;; 别名：duplicate-value -> attribute-unique；missing-reference -> attribute-ref
;;; 违规码：ATTR-REQUIRED / ATTR-DUPLICATE / ATTR-FORMAT / REF-MISSING
;;; 入口：at-validate:relation-check / at-validate:ai-relation-check
;;;       （由 relations.lsp 的 check-rules 通过 check-relation-rule 分发）
;;; ============================================================
(vl-load-com)
(if (null string:from-list) (require 'string:*))

(@:define-config '@validate:relation-rules-file "" "关系规则文件(.lsp，末表达式返回规则表)；空=不加载")

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-validate:rel-norm-pats (pats)
  "内部：规范化模式表（字符串转单元素表，nil/空返回 nil=匹配全部）。"
  "表 或 nil"
  "(at-validate:rel-norm-pats \"M-*\") => (\"M-*\")"
  (cond ((null pats) nil)
        ((stringp pats) (list pats))
        ((listp pats) (if (> (length pats) 0) pats nil))
        (t nil)))

(defun at-validate:rel-matched-inserts (ents pats / res e nm p)
  "收集 ents 中块名匹配 patterns 的 INSERT；patterns nil/空表示全部 INSERT。"
  "ename 列表"
  "(at-validate:rel-matched-inserts ents '(\"M-*\"))"
  (setq p (at-validate:rel-norm-pats pats)
        res nil)
  (foreach e ents
    (if (and e (= "INSERT" (entity:getdxf e 0)))
        (progn
          (setq nm (entity:getdxf e 2))
          (if (or (null p) (at-validate:any-pat-match nm p))
              (setq res (cons e res))))))
  (reverse res))

(defun at-validate:rel-att-get (atts tag / hit a)
  "内部：按标签大小写不敏感读取属性值，缺失返回 nil。"
  "字符串 或 nil"
  "(at-validate:rel-att-get '(("L" . \"10\")) \"l\") => \"10\""
  (setq hit nil)
  (foreach a atts
    (if (and (null hit) (= (strcase (car a)) (strcase tag)))
        (setq hit (cdr a))))
  hit)

(defun at-validate:rel-att-val (atts tag / v)
  "内部：读取属性值并去首尾空白，缺失/非字符串返回空串。"
  "字符串"
  "(at-validate:rel-att-val '(("L" . \" 10 \")) \"L\") => \"10\""
  (setq v (at-validate:rel-att-get atts tag))
  (if (stringp v) (vl-string-trim " \t" v) ""))

(defun at-validate:rel-tag-list (r key single / tags)
  "内部：规范化标签列表（\"tags\" 或单值 \"tag\" 字符串/列表）。"
  "字符串列表 或 nil"
  "(at-validate:rel-tag-list r \"tags\" \"tag\")"
  (setq tags (at-validate:rule-value r key nil))
  (if (null tags)
      (setq tags (at-validate:rule-value r single nil)))
  (cond ((null tags) nil)
        ((stringp tags) (list tags))
        ((listp tags) tags)
        (t nil)))

(defun at-validate:rel-format-desc (mn mx chars / s)
  "内部：构造格式规则的期望说明字符串。"
  "字符串"
  "(at-validate:rel-format-desc 6 20 \"0123456789\")"
  (setq s "")
  (if (and (numberp mn) (> mn 0))
      (setq s (strcat "长度>=" (itoa mn))))
  (if (and (numberp mx) (> mx 0))
      (setq s (strcat s (if (= s "") "" " ") "长度<=" (itoa mx))))
  (if (and (stringp chars) (> (strlen chars) 0))
      (setq s (strcat s (if (= s "") "" " ") "字符集=" chars)))
  (if (= s "") "格式校验" s))

;;; ---------------------------------------------------------------
;;; 各规则类型
;;; ---------------------------------------------------------------

(defun at-validate:rel-attr-required (r ri ents / inserts req res e atts tag)
  "内部：attribute-required 规则，缺失/空值报 ATTR-REQUIRED。"
  "违规表"
  "(at-validate:rel-attr-required r 1 ents)"
  (setq inserts (at-validate:rel-matched-inserts
                 ents (at-validate:rule-value r "patterns" nil))
        req (at-validate:rule-value r "required" nil)
        res nil)
  (if (stringp req) (setq req (list req)))
  (foreach e inserts
    (setq atts (at-validate:attribs e))
    (foreach tag req
      (if (= "" (at-validate:rel-att-val atts tag))
          (setq res (cons (list ri "ATTR-REQUIRED" e
                                (strcat tag " 为空") tag) res)))))
  (reverse res))

(defun at-validate:rel-attr-unique (r ri ents / inserts tags res e atts tag val seen)
  "内部：attribute-unique 规则，同标签值重复时从第 2 条起报 ATTR-DUPLICATE（空值忽略）。"
  "违规表"
  "(at-validate:rel-attr-unique r 1 ents)"
  (setq inserts (at-validate:rel-matched-inserts
                 ents (at-validate:rule-value r "patterns" nil))
        tags (at-validate:rel-tag-list r "tags" "tag")
        res nil)
  (foreach tag tags
    (setq seen nil)
    (foreach e inserts
      (setq atts (at-validate:attribs e)
            val (at-validate:rel-att-val atts tag))
      (if (/= val "")
          (if (member val seen)
              (setq res (cons (list ri "ATTR-DUPLICATE" e
                                    (strcat tag "=" val) tag) res))
            (setq seen (cons val seen))))))
  (reverse res))

(defun at-validate:rel-attr-format (r ri ents / inserts tag mn mx chars res
                                    e val bad expect atts)
  "内部：attribute-format 规则，min/max 按字符长度、chars 按字符集，非法报 ATTR-FORMAT。"
  "违规表"
  "(at-validate:rel-attr-format r 1 ents)"
  (setq inserts (at-validate:rel-matched-inserts
                 ents (at-validate:rule-value r "patterns" nil))
        tag (at-validate:rule-value r "tag" nil)
        mn (at-validate:rule-value r "min" 0)
        mx (at-validate:rule-value r "max" 0)
        chars (at-validate:rule-value r "chars" nil)
        expect (at-validate:rel-format-desc mn mx chars)
        res nil)
  (if (and (stringp tag) (/= tag ""))
      (foreach e inserts
        (setq atts (at-validate:attribs e)
              val (at-validate:rel-att-val atts tag)
              bad nil)
        (if (and (numberp mn) (> mn 0) (< (strlen val) mn)) (setq bad T))
        (if (and (numberp mx) (> mx 0) (> (strlen val) mx)) (setq bad T))
        (if (not (at-validate:chars-ok val chars)) (setq bad T))
        (if bad
            (setq res (cons (list ri "ATTR-FORMAT" e
                                  (strcat tag "=" val) expect) res)))))
  (reverse res))

(defun at-validate:rel-attr-ref (r ri ents / src-ins tgt-ins stag ttag req
                                 tgt-vals res e atts val)
  "内部：attribute-ref 规则，源块属性值须能在目标块同/指定标签集合中找到，否则报 REF-MISSING。
   required 非 nil 时源值为空也报 REF-MISSING；否则空值跳过。"
  "违规表"
  "(at-validate:rel-attr-ref r 1 ents)"
  (setq stag (at-validate:rule-value r "source-tag" nil)
        ttag (at-validate:rule-value r "target-tag" nil))
  (if (null ttag) (setq ttag stag))
  (if (and (stringp stag) (/= stag ""))
      (progn
        (setq src-ins (at-validate:rel-matched-inserts
                       ents (at-validate:rule-value r "source-patterns" nil))
              tgt-ins (at-validate:rel-matched-inserts
                       ents (at-validate:rule-value r "target-patterns" nil))
              req (at-validate:rule-value r "required" nil)
              tgt-vals nil
              res nil)
        (foreach e tgt-ins
          (setq atts (at-validate:attribs e)
                val (at-validate:rel-att-val atts ttag))
          (if (and (/= val "") (null (member val tgt-vals)))
              (setq tgt-vals (cons val tgt-vals))))
        (foreach e src-ins
          (setq atts (at-validate:attribs e)
                val (at-validate:rel-att-val atts stag))
          (cond
            ((= val "")
             (if req
                 (setq res (cons (list ri "REF-MISSING" e
                                       (strcat stag " 为空") ttag) res))))
            ((null (member val tgt-vals))
             (setq res (cons (list ri "REF-MISSING" e
                                   (strcat stag "=" val) ttag) res)))))
        (reverse res))
    nil))

;;; ---------------------------------------------------------------
;;; 单条分发与入口
;;; ---------------------------------------------------------------

(defun at-validate:check-relation-rule (r rule-index ents / rtype)
  "执行单条关系规则（供 rules.lsp 的 check-rules 分发调用）。
   r: 关系规则 alist；rule-index: 原规则表 1 起始序号；ents: 图元 ename 列表。
   支持 attribute-required / attribute-unique / attribute-format / attribute-ref
   及别名 duplicate-value / missing-reference。
   返回违规表 ((rule-index 代码 ename 实测值 期望值) ...)。"
  "违规表或 nil"
  "(at-validate:check-relation-rule r 1 ents)"
  (setq rtype (at-validate:rule-value r "type" ""))
  (cond
    ((= rtype "attribute-required")
     (at-validate:rel-attr-required r rule-index ents))
    ((member rtype '("attribute-unique" "duplicate-value"))
     (at-validate:rel-attr-unique r rule-index ents))
    ((= rtype "attribute-format")
     (at-validate:rel-attr-format r rule-index ents))
    ((member rtype '("attribute-ref" "missing-reference"))
     (at-validate:rel-attr-ref r rule-index ents))
    (t nil)))

(defun at-validate:relation-check (rules ss / eff ri ents res rel v)
  "按关系规则表检查图元，返回与 check-rules 兼容的违规表
   ((规则序号 代码 ename 实测值 期望值) ...)。
   rules: 关系规则列表（也接受单条规则 alist）；ss: 选择集/ename/ename 列表/nil=全图。"
  "违规表或 nil"
  "(at-validate:relation-check rules (ssget \"_X\"))"
  (if (null rules)
      nil
    (progn
      (setq eff (if (and (listp rules) (assoc "type" rules))
                    (list rules)
                  rules))
      (if (null ss)
          (setq ents (at-validate:ent-list (ssget "_X")))
        (setq ents (at-validate:ent-list ss)))
      (setq res nil ri 0)
      (foreach r eff
        (setq ri (1+ ri)
              rel (at-validate:check-relation-rule r ri ents))
        (foreach v rel
          (setq res (cons v res))))
      (reverse res))))

(defun at-validate:ai-relation-check (rules ss / eff viol rows)
  "AI 入口：按关系规则检查并返回报告行（二维表，首行表头）。
   rules=nil 时从 @validate:relation-rules-file 加载；ss=nil 检查全图。"
  "二维表 或 nil"
  "(at-validate:ai-relation-check nil nil)"
  (setq eff (if rules rules (at-validate:relation-load nil)))
  (if (null eff)
      nil
    (progn
      (if (and (listp eff) (assoc "type" eff))
          (setq eff (list eff)))
      (setq viol (at-validate:relation-check eff ss)
            rows (at-validate:report-rows viol eff))
      rows)))

(defun at-validate:relation-load (file / res)
  "从 .lsp 文件加载关系规则表（末表达式返回规则表）；失败返回 nil。
   file 为空时读配置 @validate:relation-rules-file。"
  "规则表或 nil"
  "(at-validate:relation-load \"rules-sample.lsp\")"
  (if (and (stringp file) (= file "")) (setq file nil))
  (if (null file) (setq file (@:get-config '@validate:relation-rules-file)))
  (cond
    ((or (null file) (= file "")) nil)
    ((null (findfile file))
     (princ (strcat "\nat-validate: 关系规则文件不存在 " file))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (and (not (vl-catch-all-error-p res)) (listp res))
         res
       (progn
         (princ (strcat "\nat-validate: 关系规则文件无效 " file))
         nil)))))

(defun at-validate:relation-help ()
  "命令行打印关系规则格式说明。"
  "nil"
  "(at-validate:relation-help)"
  (princ "\n关系规则类型（字符串键 alist）：")
  (princ "\n  attribute-required: patterns required")
  (princ "\n  attribute-unique:   patterns tags|tag（重复值从第 2 条起报）")
  (princ "\n  attribute-format:   patterns tag min max chars")
  (princ "\n  attribute-ref:      source-patterns source-tag target-patterns target-tag required")
  (princ "\n  别名：duplicate-value / missing-reference")
  (princ "\n违规码：ATTR-REQUIRED / ATTR-DUPLICATE / ATTR-FORMAT / REF-MISSING")
  (princ "\n入口：(at-validate:relation-check rules ss) / (at-validate:ai-relation-check rules ss)")
  (princ))

(princ)
