;;; ============================================================
;;; at-wire/wire-rules.lsp — 线束 BOM 规则引擎、电线长度计算、适配属性补全
;;; 依赖：wire.lsp / wire-bom.lsp（rows-from-entities / catalog-load / table-make）
;;; 约定：规则为字符串键 alist；字段映射用 "field-map"（逻辑名 -> 行字段）
;;;       或 "<逻辑名>-field"（如 "code-field"）；列表类选项可用列表或分隔串。
;;; 入口：at-wire:ai-bom-pipeline / at-wire:ai-bom-pipeline-table /
;;;       at-wire:ai-wire-lengths / at-wire:ai-adapter-match /
;;;       at-wire:ai-autofill-adapters
;;; ============================================================
(vl-load-com)

(@:define-config '@wire:bom-rules ""
                 "BOM 规则覆盖：规则名列表（逗号/分号分隔），或完整规则描述（CSV 长表 rule,key,value / 宽表 rule,选项列 / 字符串 rule=...;key=value 每行/竖线一条），或规则 CSV 文件路径（.csv）；空=内置默认")

;;; ---------------------------------------------------------------
;;; 行字段与规则基础工具
;;; ---------------------------------------------------------------

(defun at-wire:row-put (row key val / pair)
  "内部：设置行 alist 的字段值（已存在则替换，不存在追加）。"
  "新行 alist"
  "(at-wire:row-put '( (\"编码\" . \"A\") ) \"数量\" \"2\")"
  (setq pair (assoc key row))
  (if pair
      (subst (cons key val) pair row)
    (append row (list (cons key val)))))

(defun at-wire:row-remove-field (row key / out p)
  "内部：移除行 alist 中的字段。"
  "新行 alist"
  "(at-wire:row-remove-field '((\"A\" . 1)) \"A\")"
  (setq out nil)
  (foreach p row
    (if (or (not (listp p)) (/= (car p) key))
        (setq out (cons p out))))
  (reverse out))

(defun at-wire:rule-opt (rule key default / pair)
  "内部：取规则选项值（字符串键大小写不敏感）。"
  "任意值"
  "(at-wire:rule-opt rule \"types\" nil)"
  (setq pair (at-wire:alist-pair-ci rule key))
  (if pair (cdr pair) default))

(defun at-wire:rule-type (rule / v)
  "内部：取规则类型字符串（\"rule\"/\"type\"/\"op\" 键）。"
  "字符串"
  "(at-wire:rule-type '( (\"rule\" . \"exclude-ids\") ))"
  (setq v (at-wire:rule-opt rule "rule" nil))
  (if (null v) (setq v (at-wire:rule-opt rule "type" nil)))
  (if (null v) (setq v (at-wire:rule-opt rule "op" nil)))
  (if (stringp v) (at-wire:trim v) ""))

(defun at-wire:rule-field (rule logical default / fm pair)
  "内部：取规则字段映射（\"field-map\" 或 \"<逻辑名>-field\"），缺省 default。"
  "字符串"
  "(at-wire:rule-field '( (\"field-map\" . ((\"code\" . \"料号\"))) ) \"code\" \"编码\")"
  (setq fm (at-wire:rule-opt rule "field-map" nil)
        pair (if (listp fm) (at-wire:alist-pair-ci fm logical) nil))
  (cond
    (pair (at-wire:trim (cdr pair)))
    ((at-wire:alist-pair-ci rule (strcat logical "-field"))
     (at-wire:trim (cdr (at-wire:alist-pair-ci rule (strcat logical "-field")))))
    (t default)))

(defun at-wire:rule-list (rule key default / pair v out x)
  "内部：取规则列表选项（列表或分隔串），缺省返回 default 规格化列表。"
  "字符串列表或 nil"
  "(at-wire:rule-list rule \"types\" '(\"电线\"))"
  (setq pair (at-wire:alist-pair-ci rule key))
  (setq v (if pair (cdr pair) default))
  (cond
    ((null v) nil)
    ((listp v)
     (setq out nil)
     (foreach x v
       (setq x (cond ((stringp x) (at-wire:trim x))
                     ((numberp x) (at-wire:num-str x))
                     (t (if x (vl-princ-to-string x) ""))))
       (if (/= x "") (setq out (append out (list x)))))
     out)
    ((stringp v) (at-wire:split-tokens v))
    ((numberp v) (list (at-wire:num-str v)))
    (t nil)))

(defun at-wire:rule-type-p (row rule types / typ)
  "内部：行类型是否匹配 types（nil=不限制）。"
  "T 或 nil"
  "(at-wire:rule-type-p row rule '(\"电线\"))"
  (if (null types) T
    (progn
      (setq typ (at-wire:row-field row (at-wire:rule-field rule "type" "类型")))
      (if (at-wire:member-ci typ types) T nil))))

(defun at-wire:rule-where-p (row rule / fld pair val targets kw)
  "内部：可选条件过滤（where-field + where-equals/where-in/where-contains/where-nonempty）。"
  "T 或 nil"
  "(at-wire:rule-where-p row '( (\"where-field\" . \"类型\") (\"where-equals\" . \"电线\") ))"
  (setq pair (at-wire:alist-pair-ci rule "where-field"))
  (if (null pair) T
    (progn
      (setq fld (at-wire:trim (cdr pair))
            val (at-wire:row-field row fld))
      (cond
        ((at-wire:alist-pair-ci rule "where-equals")
         (setq targets (at-wire:rule-list rule "where-equals" nil))
         (if (at-wire:member-ci val targets) T nil))
        ((at-wire:alist-pair-ci rule "where-in")
         (setq targets (at-wire:rule-list rule "where-in" nil))
         (if (at-wire:member-ci val targets) T nil))
        ((at-wire:alist-pair-ci rule "where-contains")
         (setq kw (at-wire:rule-opt rule "where-contains" ""))
         (if (and (stringp kw) (/= (at-wire:trim kw) "")
                  (vl-string-search (strcase (at-wire:trim kw)) (strcase val)))
             T nil))
        ((at-wire:alist-pair-ci rule "where-nonempty")
         (if (/= (at-wire:trim val) "") T nil))
        (t T)))))

(defun at-wire:rule-match-row-p (row rule)
  "内部：行是否满足规则的 types 与 where 条件。"
  "T 或 nil"
  "(at-wire:rule-match-row-p row rule)"
  (if (null (at-wire:rule-where-p row rule)) nil
    (if (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil)) T nil)))

;;; ---------------------------------------------------------------
;;; 规则实现
;;; ---------------------------------------------------------------

(defun at-wire:rule-exclude-parent (rows rule
                                    / pfield cfield types mode parent-codes
                                      codes pfrom out row code pval match par tok)
  "规则：按父编码/编码关系排除电线或其他物料。
选项：types（默认 (\"电线\")）、parent-field（默认 \"父编码\"）、code-field（默认 \"编码\"）、
parent-codes（显式父编码列表）、mode（\"child\" 默认：行父编码指向已有编码则排除；
\"parent\"：行编码被其他行引用为父编码则排除）。"
  "新行列表"
  "(at-wire:rule-exclude-parent rows '((\"rule\" . \"exclude-parent-code\")))"
  (setq pfield (at-wire:rule-field rule "parent" "父编码")
        cfield (at-wire:rule-field rule "code" "编码")
        types (at-wire:rule-list rule "types" '("电线"))
        mode (strcase (at-wire:trim (at-wire:rule-opt rule "mode" "child")))
        parent-codes nil
        codes nil
        pfrom nil
        out nil)
  (foreach tok (at-wire:rule-list rule "parent-codes" nil)
    (setq parent-codes (cons (strcase tok) parent-codes)))
  (foreach row rows
    (setq code (at-wire:row-field row cfield))
    (if (/= code "") (setq codes (cons (strcase code) codes)))
    (setq pval (at-wire:row-field row pfield))
    (if (/= pval "")
        (foreach tok (at-wire:split-tokens pval)
          (setq pfrom (cons (strcase tok) pfrom)))))
  (foreach row rows
    (setq match (if (and (at-wire:rule-type-p row rule types)
                         (at-wire:rule-where-p row rule))
                    T nil))
    (cond
      ((null match)
       (setq out (cons row out)))
      ((= mode "PARENT")
       (setq code (at-wire:row-field row cfield))
       (if (or (and (/= code "") (member (strcase code) pfrom))
               (and (/= code "") (member (strcase code) parent-codes)))
           nil
         (setq out (cons row out))))
      (t
       (setq pval (at-wire:row-field row pfield)
             par nil)
       (if (/= pval "")
           (foreach tok (at-wire:split-tokens pval)
             (if (or (member (strcase tok) codes)
                     (member (strcase tok) parent-codes))
                 (setq par T))))
       (if par nil (setq out (cons row out))))))
  (reverse out))

(defun at-wire:rule-exclude-virtual (rows rule
                                     / vtypes posfield cascadefield cascade
                                       out row cval pos tok)
  "规则：排除虚拟连接器（当虚拟连接器位置也是级联时）。
选项：types（默认 (\"虚拟连接器\")）、position-field（默认 \"位置\"）、
cascade-field（默认 \"级联\"）。级联位置来自各行级联字段的 token 及级联字段为真的行的位置。"
  "新行列表"
  "(at-wire:rule-exclude-virtual rows '((\"rule\" . \"exclude-virtual-connector\")))"
  (setq vtypes (at-wire:rule-list rule "types" '("虚拟连接器"))
        posfield (at-wire:rule-field rule "position" "位置")
        cascadefield (at-wire:rule-field rule "cascade" "级联")
        cascade nil
        out nil)
  (foreach row rows
    (setq cval (at-wire:row-field row cascadefield))
    (if (and (/= cval "") (at-wire:truthy-p cval))
        (progn
          (foreach tok (at-wire:split-tokens cval)
            (setq cascade (cons (strcase tok) cascade)))
          (setq pos (at-wire:row-field row posfield))
          (if (/= pos "") (setq cascade (cons (strcase pos) cascade))))))
  (foreach row rows
    (if (and (at-wire:rule-type-p row rule vtypes)
             (at-wire:rule-where-p row rule))
        (progn
          (setq pos (at-wire:row-field row posfield)
                cval (at-wire:row-field row cascadefield))
          (if (or (and (/= pos "") (member (strcase pos) cascade))
                  (and (/= cval "") (at-wire:truthy-p cval)))
              nil
            (setq out (cons row out))))
      (setq out (cons row out))))
  (reverse out))

(defun at-wire:rule-exclude-assembly (rows rule
                                      / afield pfield cfield tfield atypes keep
                                        viaparent codes out row code
                                        aval pval)
  "规则：统计小总成时排除小总成下的物料。
选项：assembly-field（默认 \"小总成\"）、parent-field（默认 \"父编码\"）、
code-field（默认 \"编码\"）、assembly-types（默认 (\"小总成\" \"总成\")）、
assemblies（显式小总成编码列表）、keep-children、via-parent（默认 T）。"
  "新行列表"
  "(at-wire:rule-exclude-assembly rows '((\"rule\" . \"exclude-small-assembly\")))"
  (setq afield (at-wire:rule-field rule "assembly" "小总成")
        pfield (at-wire:rule-field rule "parent" "父编码")
        cfield (at-wire:rule-field rule "code" "编码")
        tfield (at-wire:rule-field rule "type" "类型")
        atypes (at-wire:rule-list rule "assembly-types" '("小总成" "总成"))
        keep (at-wire:truthy-p (at-wire:rule-opt rule "keep-children" nil))
        viaparent (if (at-wire:alist-pair-ci rule "via-parent")
                      (at-wire:truthy-p (at-wire:rule-opt rule "via-parent" T))
                    T)
        codes nil
        out nil)
  (foreach tok (at-wire:rule-list rule "assemblies" nil)
    (setq codes (cons (strcase tok) codes)))
  (foreach row rows
    (if (at-wire:member-ci (at-wire:row-field row tfield) atypes)
        (progn
          (setq code (at-wire:row-field row cfield))
          (if (/= code "") (setq codes (cons (strcase code) codes))))))
  (foreach row rows
    (if (and (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil))
             (at-wire:rule-where-p row rule))
        (progn
          (setq code (at-wire:row-field row cfield)
                aval (at-wire:row-field row afield)
                pval (at-wire:row-field row pfield))
          (if (or (and (not keep) (/= aval "") (at-wire:truthy-p aval))
                  (and (/= code "") (member (strcase code) codes))
                  (and viaparent pval (/= pval "") (member (strcase pval) codes)))
              nil
            (setq out (cons row out))))
      (setq out (cons row out))))
  (reverse out))

(defun at-wire:rule-exclude-ids (rows rule
                                 / ids targets fields idx out row hit fld v)
  "规则：排除指定 ID 列表（匹配行序号、handle、编码/名称/位置/线号等）。
选项：ids（列表或分隔串，也可用 id）、fields（默认 (\"ID\" \"序号\" \"编码\" \"名称\" \"位置\" \"线号\" \"handle\")）。"
  "新行列表"
  "(at-wire:rule-exclude-ids rows '((\"rule\" . \"exclude-ids\") (\"ids\" . \"A,B\")))"
  (setq ids (at-wire:rule-list rule "ids" nil))
  (if (null ids)
      (setq ids (at-wire:rule-list rule "id" nil)))
  (if (null ids)
      rows
    (progn
      (setq targets nil)
      (foreach x ids (setq targets (cons (strcase x) targets)))
      (setq fields (at-wire:rule-list rule "fields" '("ID" "序号" "编码" "名称" "位置" "线号" "handle"))
            idx 0
            out nil)
      (foreach row rows
        (setq idx (1+ idx)
              hit nil)
        (if (member (strcase (itoa idx)) targets) (setq hit T))
        (foreach fld fields
          (if (null hit)
              (progn
                (setq v (at-wire:row-field row fld))
                (if (and (/= v "") (member (strcase v) targets))
                    (setq hit T)))))
        (if (null hit) (setq out (cons row out))))
      (reverse out))))

(defun at-wire:rule-exclude-terminal (rows rule
                                      / types keywords fields tfield out row typ
                                        fld v kw hit)
  "规则：排除端子/防水栓附件。
选项：types（默认 (\"端子\" \"防水栓\" \"防水塞\")）、keywords（默认 端子/防水栓/防水塞/SEAL/TERMINAL）、
fields（默认 (\"类型\" \"名称\" \"规格\")）。"
  "新行列表"
  "(at-wire:rule-exclude-terminal rows '((\"rule\" . \"exclude-terminal-seal-accessory\")))"
  (setq types (at-wire:rule-list rule "types" '("端子" "防水栓" "防水塞"))
        keywords (at-wire:rule-list rule "keywords" '("端子" "防水栓" "防水塞" "SEAL" "TERMINAL"))
        fields (at-wire:rule-list rule "fields" '("类型" "名称" "规格"))
        tfield (at-wire:rule-field rule "type" "类型")
        out nil)
  (foreach row rows
    (if (at-wire:rule-where-p row rule)
        (progn
          (setq typ (at-wire:row-field row tfield)
                hit nil)
          (if (at-wire:member-ci typ types) (setq hit T))
          (foreach fld fields
            (if (null hit)
                (progn
                  (setq v (strcase (at-wire:row-field row fld)))
                  (foreach kw keywords
                    (if (and (null hit) (/= v "")
                             (vl-string-search (strcase kw) v))
                        (setq hit T))))))
          (if (null hit) (setq out (cons row out))))
      (setq out (cons row out))))
  (reverse out))

(defun at-wire:rule-supplier-aliases (field / f)
  "内部：供应商相关目标字段的目录列别名列表。"
  "字符串列表"
  "(at-wire:rule-supplier-aliases \"供应商\")"
  (setq f (strcase (at-wire:trim field)))
  (cond
    ((= f (strcase "供应商")) '("供应商" "厂商" "供方" "VENDOR" "SUPPLIER"))
    ((= f (strcase "供方编码")) '("供方编码" "供应商编码" "供方代码" "SUPPLIER-CODE" "VENDOR-CODE"))
    ((= f (strcase "ERP编码")) '("ERP编码" "ERP码" "ERP" "ERP-CODE"))
    (t (list field))))

(defun at-wire:rule-supplier-value (src field / out a v)
  "内部：从目录行 src 取目标字段值（带别名）。"
  "字符串"
  "(at-wire:rule-supplier-value src \"供应商\")"
  (setq out "")
  (foreach a (at-wire:rule-supplier-aliases field)
    (if (= out "")
        (progn
          (setq v (at-wire:row-field src a))
          (if (/= v "") (setq out v)))))
  out)

(defun at-wire:rule-map-lookup (map code / hit p)
  "内部：在 code -> 值 映射 alist 中按编码查找（大小写不敏感）。"
  "配对或 nil"
  "(at-wire:rule-map-lookup '( (\"W1\" . \"厂A\") ) \"w1\")"
  (setq hit nil)
  (if (listp map)
      (foreach p map
        (if (and (null hit) (listp p) (stringp (car p))
                 (= (strcase (at-wire:trim (car p)))
                    (strcase (at-wire:trim code))))
            (setq hit p))))
  hit)

(defun at-wire:rule-add-supplier (rows rule
                                  / cfield fields catarg map catrows out row
                                    code src val cur overwrite mapentry fld)
  "规则：按编码从目录/映射补供应商/供方编码/ERP 编码（只修改行数据，不写图元）。
选项：catalog（目录行表/CSV 路径/nil 读 @wire:catalog-file）、map（code -> 供应商 或
code -> 行 alist，或目录行表）、fields（默认 (\"供应商\" \"供方编码\" \"ERP编码\")）、overwrite。"
  "新行列表"
  "(at-wire:rule-add-supplier rows '((\"rule\" . \"add-supplier\") (\"map\" . ((\"W1\" . \"厂A\")))))"
  (setq cfield (at-wire:rule-field rule "code" "编码")
        fields (at-wire:rule-list rule "fields" '("供应商" "供方编码" "ERP编码"))
        catarg (at-wire:rule-opt rule "catalog" nil)
        map (at-wire:rule-opt rule "map" nil)
        overwrite (at-wire:truthy-p (at-wire:rule-opt rule "overwrite" nil)))
  (setq catrows (if catarg
                    (at-wire:catalog-rows catarg)
                  (at-wire:catalog-rows nil)))
  (setq out nil)
  (foreach row rows
    (if (and (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil))
             (at-wire:rule-where-p row rule))
        (progn
          (setq code (at-wire:row-field row cfield)
                src nil)
          (if (/= code "")
              (progn
                (if catrows (setq src (at-wire:catalog-match code catrows)))
                (if (and (null src) map)
                    (progn
                      (setq mapentry (at-wire:rule-map-lookup map code))
                      (if mapentry
                          (cond
                            ((and (listp (cdr mapentry))
                                  (listp (car (cdr mapentry))))
                             (setq src (cdr mapentry)))
                            ((null (cdr mapentry)) nil)
                            (t
                             (setq src (list (cons "供应商"
                                                   (at-wire:num-str (cdr mapentry))))))))))
                (if (and (null src) (listp map))
                    (setq src (at-wire:catalog-match code map)))))
          (if src
              (foreach fld fields
                (setq val (at-wire:rule-supplier-value src fld))
                (if (/= val "")
                    (progn
                      (setq cur (at-wire:row-field row fld))
                      (if (or overwrite (= cur ""))
                          (setq row (at-wire:row-put row fld val)))))))))
    (setq out (cons row out)))
  (reverse out))

(defun at-wire:rule-unit (rows rule kind
                          / field srcfield factorval mode digits out row qty
                            fldval factor new cur pair k)
  "规则：unit-qty / unit-usage 按单位数量/用量换算数量。
选项：field（默认 \"数量\"）、source-field（默认 单位数量 / 单件用量）、
factor/value/usage/unit-qty/unit-usage（常量因子）、mode（multiply 默认/set/add）、round（小数位，默认 3）。"
  "新行列表"
  "(at-wire:rule-unit rows '((\"rule\" . \"unit-qty\") (\"factor\" . 2)) \"unit-qty\")"
  (setq field (at-wire:rule-field rule "qty" "数量"))
  (if (at-wire:alist-pair-ci rule "field")
      (setq field (at-wire:trim (at-wire:rule-opt rule "field" field))))
  (setq srcfield (at-wire:rule-opt rule "source-field" ""))
  (if (or (not (stringp srcfield)) (= (at-wire:trim srcfield) ""))
      (setq srcfield (if (member-ci kind '("unit-usage")) "单件用量" "单位数量")))
  (setq factorval nil)
  (foreach k '("factor" "value" "usage" "unit-qty" "unit-usage")
    (if (null factorval)
        (progn
          (setq pair (at-wire:alist-pair-ci rule k))
          (if pair (setq factorval (cdr pair))))))
  (setq mode (strcase (at-wire:trim (at-wire:rule-opt rule "mode" "multiply")))
        digits (at-wire:parse-number (at-wire:rule-opt rule "round" 3) 3.0))
  (if (or (< digits 0.0) (> digits 8.0)) (setq digits 3.0))
  (setq out nil)
  (foreach row rows
    (if (and (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil))
             (at-wire:rule-where-p row rule))
        (progn
          (setq cur (at-wire:row-field row field)
                qty (at-wire:parse-number cur 0.0)
                fldval factorval)
          (if (null fldval)
              (progn
                (setq fldval (at-wire:row-field row srcfield))
                (if (= fldval "")
                    (progn
                      (setq fldval (at-wire:row-field row "usage"))
                      (if (= fldval "") (setq fldval (at-wire:row-field row "用量")))))))
          (if (or (null fldval)
                  (and (stringp fldval) (= (at-wire:trim fldval) "")))
              nil
            (progn
              (setq factor (at-wire:parse-number fldval 1.0))
              (cond
                ((= mode "SET") (setq new factor))
                ((= mode "ADD") (setq new (+ qty factor)))
                (t (setq new (* qty factor))))
              (setq row (at-wire:row-put row field
                                         (at-wire:num-str
                                          (at-wire:round-num new digits))))))))
    (setq out (cons row out)))
  (reverse out))

(defun at-wire:rule-set-field (rows rule / field pair value srcfield out row v)
  "规则：按条件设置字段值。选项：field、value 或 source-field、types/where-*。"
  "新行列表"
  "(at-wire:rule-set-field rows '((\"rule\" . \"set-field\") (\"field\" . \"单位\") (\"value\" . \"米\")))"
  (setq field (at-wire:trim (at-wire:rule-opt rule "field" "")))
  (if (= field "")
      rows
    (progn
      (setq pair (at-wire:alist-pair-ci rule "value")
            value (if pair (cdr pair) nil)
            srcfield (at-wire:trim (at-wire:rule-opt rule "source-field" ""))
            out nil)
      (foreach row rows
        (if (and (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil))
                 (at-wire:rule-where-p row rule))
            (progn
              (setq v (cond
                        (pair value)
                        ((/= srcfield "") (at-wire:row-field row srcfield))
                        (t nil)))
              (if v
                  (setq row (at-wire:row-put row field
                                             (if (stringp v) v (at-wire:num-str v)))))))
        (setq out (cons row out)))
      (reverse out))))

(defun at-wire:rule-rename-field (rows rule / from to out row pair val)
  "规则：重命名字段。选项：from/old-field、to/new-field。"
  "新行列表"
  "(at-wire:rule-rename-field rows '((\"rule\" . \"rename-field\") (\"from\" . \"型号\") (\"to\" . \"规格\")))"
  (setq from (at-wire:trim (at-wire:rule-opt rule "from" "")))
  (if (= from "") (setq from (at-wire:trim (at-wire:rule-opt rule "old-field" ""))))
  (setq to (at-wire:trim (at-wire:rule-opt rule "to" "")))
  (if (= to "") (setq to (at-wire:trim (at-wire:rule-opt rule "new-field" ""))))
  (if (or (= from "") (= to ""))
      rows
    (progn
      (setq out nil)
      (foreach row rows
        (if (and (at-wire:rule-type-p row rule (at-wire:rule-list rule "types" nil))
                 (at-wire:rule-where-p row rule))
            (progn
              (setq pair (at-wire:alist-pair-ci row from))
              (if pair
                  (progn
                    (setq val (cdr pair)
                          row (at-wire:row-remove-field row from)
                          row (at-wire:row-put row to val)))))
          nil)
        (setq out (cons row out)))
      (reverse out))))

(defun at-wire:rule-filter (rows rule / field mode out row val hit kw)
  "规则：按字段过滤行。选项：field、contains/equals/in、mode（keep 默认/exclude）、where-*。"
  "新行列表"
  "(at-wire:rule-filter rows '((\"rule\" . \"filter\") (\"field\" . \"类型\") (\"equals\" . \"电线\")))"
  (setq field (at-wire:trim (at-wire:rule-opt rule "field" ""))
        mode (strcase (at-wire:trim (at-wire:rule-opt rule "mode" "keep")))
        out nil)
  (if (= field "")
      rows
    (progn
      (foreach row rows
        (if (at-wire:rule-where-p row rule)
            (progn
              (setq val (at-wire:row-field row field)
                    hit nil)
              (cond
                ((at-wire:alist-pair-ci rule "contains")
                 (setq kw (at-wire:rule-opt rule "contains" ""))
                 (if (and (stringp kw) (/= (at-wire:trim kw) "")
                          (vl-string-search (strcase (at-wire:trim kw)) (strcase val)))
                     (setq hit T)))
                ((at-wire:alist-pair-ci rule "equals")
                 (if (at-wire:member-ci val (at-wire:rule-list rule "equals" nil))
                     (setq hit T)))
                ((at-wire:alist-pair-ci rule "in")
                 (if (at-wire:member-ci val (at-wire:rule-list rule "in" nil))
                     (setq hit T)))
                (t (if (/= val "") (setq hit T))))
              (if (= mode "EXCLUDE")
                  (if (null hit) (setq out (cons row out)))
                (if hit (setq out (cons row out)))))
          (setq out (cons row out))))
      (reverse out))))

(defun at-wire:rule-apply (rows rule / rt)
  "内部：把单条规则应用到行列表。未知规则类型告警并原样返回。"
  "新行列表"
  "(at-wire:rule-apply rows '((\"rule\" . \"exclude-ids\")))"
  (setq rt (at-wire:rule-type rule))
  (cond
    ((= rt "") rows)
    ((at-wire:member-ci rt '("exclude-parent-code" "exclude-parent"))
     (at-wire:rule-exclude-parent rows rule))
    ((at-wire:member-ci rt '("exclude-virtual-connector"))
     (at-wire:rule-exclude-virtual rows rule))
    ((at-wire:member-ci rt '("exclude-small-assembly"))
     (at-wire:rule-exclude-assembly rows rule))
    ((at-wire:member-ci rt '("exclude-ids"))
     (at-wire:rule-exclude-ids rows rule))
    ((at-wire:member-ci rt '("exclude-terminal-seal-accessory"))
     (at-wire:rule-exclude-terminal rows rule))
    ((at-wire:member-ci rt '("add-supplier"))
     (at-wire:rule-add-supplier rows rule))
    ((at-wire:member-ci rt '("unit-qty" "unit-usage"))
     (at-wire:rule-unit rows rule rt))
    ((at-wire:member-ci rt '("set-field"))
     (at-wire:rule-set-field rows rule))
    ((at-wire:member-ci rt '("rename-field"))
     (at-wire:rule-rename-field rows rule))
    ((at-wire:member-ci rt '("filter"))
     (at-wire:rule-filter rows rule))
    ((at-wire:member-ci rt '("group-by"))
     rows)
    (t
     (princ (strcat "\nat-wire: 未知 BOM 规则: " rt))
     rows)))

(defun at-wire:apply-bom-rules (rows rules / out rule)
  "按顺序应用 BOM 规则列表到行列表，纯逻辑函数。"
  "新行列表或 nil"
  "(at-wire:apply-bom-rules rows (at-wire:bom-rules))"
  (setq out rows)
  (if (listp rules)
      (foreach rule rules
        (if (and out (listp rule))
            (setq out (at-wire:rule-apply out rule)))))
  out)

;;; ---------------------------------------------------------------
;;; 规则描述解析（CSV / 字符串 -> 规则列表）
;;; ---------------------------------------------------------------

(defun at-wire:rule-split-chars (str delims / out cur i n ch)
  "内部：按字符集合 delims 拆分字符串，去首尾空白并丢弃空项。"
  "字符串列表或 nil"
  "(at-wire:rule-split-chars \"a;b\" \";\")"
  (setq out nil cur "" i 1 n (if (stringp str) (strlen str) 0))
  (while (<= i n)
    (setq ch (substr str i 1))
    (if (vl-string-search ch delims)
        (progn
          (setq ch (at-wire:trim cur))
          (if (/= ch "") (setq out (cons ch out)))
          (setq cur ""))
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (setq cur (at-wire:trim cur))
  (if (/= cur "") (setq out (cons cur out)))
  (reverse out))

(defun at-wire:rule-option-kind (key / k)
  "内部：规则选项键的类型分类（list/map/field-map/bool/number/scalar）。"
  "字符串"
  "(at-wire:rule-option-kind \"types\")"
  (setq k (strcase (at-wire:trim key)))
  (cond
    ((= k "MAP") "map")
    ((member k '("FIELD-MAP" "FIELDMAP" "字段映射")) "field-map")
    ((member k '("TYPES" "FIELDS" "IDS" "ID" "KEYWORDS" "PARENT-CODES"
                 "ASSEMBLIES" "ASSEMBLY-TYPES" "WHERE-EQUALS" "WHERE-IN"
                 "GROUP-BY" "GROUPBY" "组字段"))
     "list")
    ((member k '("OVERWRITE" "KEEP-CHILDREN" "VIA-PARENT")) "bool")
    ((member k '("FACTOR" "ROUND" "UNIT-QTY" "UNIT-USAGE" "USAGE")) "number")
    (t "scalar")))

(defun at-wire:rule-parse-list (val / out tok)
  "内部：解析列表型选项值（列表/逗号分号顿号竖线分隔字符串）。"
  "字符串列表或 nil"
  "(at-wire:rule-parse-list \"a;b,c\")"
  (cond
    ((null val) nil)
    ((listp val) val)
    ((stringp val)
     (setq out nil)
     (foreach tok (at-wire:rule-split-chars val ",;，；、|")
       (if (/= tok "") (setq out (append out (list tok)))))
     (if out out nil))
    (t (list val))))

(defun at-wire:rule-parse-pairs (text / out seg pos k v)
  "内部：解析 map/field-map 选项（\"a:b;c=d\" -> ((a . b) (c . d))）。"
  "配对列表或 nil"
  "(at-wire:rule-parse-pairs \"W1:厂A;W2:厂B\")"
  (setq out nil)
  (if (stringp text)
      (foreach seg (at-wire:rule-split-chars text ";|，；\r\n")
        (setq pos (vl-string-search "=" seg))
        (if (null pos) (setq pos (vl-string-search ":" seg)))
        (if pos
            (progn
              (setq k (at-wire:trim (substr seg 1 pos))
                    v (at-wire:trim (substr seg (+ pos 2))))
              (if (/= k "")
                  (setq out (append out (list (cons k v)))))))))
  (if out out nil))

(defun at-wire:rule-parse-value (key raw / v kind)
  "内部：按选项键类型把规则描述中的原始文本转成规则选项值。"
  "任意值"
  "(at-wire:rule-parse-value \"ids\" \"C1;W2\")"
  (setq v (at-wire:trim raw)
        kind (at-wire:rule-option-kind key))
  (cond
    ((= kind "map") (at-wire:rule-parse-pairs v))
    ((= kind "field-map") (at-wire:rule-parse-pairs v))
    ((= kind "list") (at-wire:rule-parse-list v))
    ((= kind "bool") (if (at-wire:truthy-p v) T nil))
    (t v)))

(defun at-wire:rule-put-opt (rule key val / k)
  "内部：把选项写入规则 alist（空键/空值忽略，已存在则替换）。"
  "规则 alist"
  "(at-wire:rule-put-opt '((\"rule\" . \"exclude-ids\")) \"ids\" \"C1\")"
  (setq k (at-wire:trim key))
  (if (or (null rule) (= k "")
          (and (stringp val) (= (at-wire:trim val) "")))
      rule
    (at-wire:row-put rule k (at-wire:rule-parse-value k val))))

(defun at-wire:rule-parse-inline (lines / rev cur line seg item eqpos k v)
  "内部：解析内联规则串（每段 rule=类型;key=value，竖线/换行分规则）。"
  "规则列表或 nil"
  "(at-wire:rule-parse-inline '(\"rule=exclude-ids;ids=C1\"))"
  (setq rev nil cur nil)
  (foreach line lines
    (foreach seg (at-wire:rule-split-chars line "|")
      (foreach item (at-wire:rule-split-chars seg ";；")
        (setq eqpos (vl-string-search "=" item))
        (cond
          ((null eqpos)
           (setq cur (list (cons "rule" item))
                 rev (cons cur rev)))
          (t
           (setq k (at-wire:trim (substr item 1 eqpos))
                 v (at-wire:trim (substr item (+ eqpos 2))))
           (cond
             ((at-wire:member-ci k '("rule" "type" "op" "规则" "类型"))
              (setq cur (list (cons "rule" v))
                    rev (cons cur rev)))
             (cur
              (setq cur (at-wire:rule-put-opt cur k v)
                    rev (cons cur (cdr rev))))))))))
  (if rev (reverse rev) nil))

(defun at-wire:rule-parse-csv (lines / header h0 h1 long data rev cur cells
                               i n row key val optname)
  "内部：解析规则 CSV（长表 rule,key,value 或宽表 rule,选项列...）。"
  "规则列表或 nil"
  "(at-wire:rule-parse-csv '(\"rule,key,value\" \"exclude-ids,ids,C1\"))"
  (setq header (mapcar 'at-wire:trim (at-wire:csv-split (car lines)))
        h0 (at-wire:trim (nth 0 header))
        h1 (at-wire:trim (nth 1 header))
        long (if (and (>= (length header) 3)
                      (at-wire:member-ci h1 '("key" "option" "param" "name"
                                              "选项" "参数" "键" "配置项")))
                 T nil)
        data (cdr lines)
        rev nil
        cur nil)
  (if long
      (foreach line data
        (setq cells (mapcar 'at-wire:trim (at-wire:csv-split line))
              row (nth 0 cells)
              key (nth 1 cells)
              val (nth 2 cells))
        (cond
          ((and (/= row "")
                (or (null cur)
                    (/= (strcase row) (strcase (at-wire:rule-type cur)))))
           (setq cur (list (cons "rule" row))
                 rev (cons cur rev)))
          ((and (= row "") cur)
           nil))
        (if cur
            (progn
              (setq cur (at-wire:rule-put-opt cur key val)
                    rev (cons cur (cdr rev))))))
    (progn
      (setq n (length header)
            i 1)
      (foreach line data
        (setq cells (mapcar 'at-wire:trim (at-wire:csv-split line))
              row (nth 0 cells))
        (if (/= row "")
            (progn
              (setq cur (list (cons "rule" row))
                    i 1)
              (while (< i n)
                (setq optname (nth i header)
                      val (nth i cells))
                (if (and (/= optname "")
                         (stringp val) (/= (at-wire:trim val) ""))
                    (setq cur (at-wire:rule-put-opt cur optname val)))
                (setq i (1+ i)))
              (setq rev (cons cur rev)))))))
  (if rev (reverse rev) nil))

(defun at-wire:bom-rules-parse (spec / lines first header h0)
  "纯逻辑：把 BOM 规则描述（CSV/字符串）解析成完整规则（字符串键 alist 列表）。
支持：规则名列表（逗号/分号分隔）；内联串 rule=类型;key=value（换行或 | 分规则，
可省略 rule= 直接写 类型;key=value）；CSV 长表首行 rule,key,value（或 选项/参数）；
CSV 宽表首行 rule,选项列名...。空/nil 返回 nil。"
  "规则列表或 nil"
  "(at-wire:bom-rules-parse \"rule=exclude-ids;ids=C1,W2\")"
  (if (or (null spec) (not (stringp spec)) (= (at-wire:trim spec) ""))
      nil
    (progn
      (setq lines (at-wire:rule-split-chars spec "\n\r")
            first (if lines (car lines) ""))
      (cond
        ((null lines) nil)
        ((vl-string-search "=" first)
         (at-wire:rule-parse-inline lines))
        ((vl-string-search "," first)
         (setq header (mapcar 'at-wire:trim (at-wire:csv-split first))
               h0 (if header (at-wire:trim (car header)) ""))
         (if (at-wire:member-ci h0 '("rule" "type" "op" "规则" "类型"))
             (at-wire:rule-parse-csv lines)
           (at-wire:rule-parse-inline
            (list (at-wire:list-join lines ",")))))
        (t
         (at-wire:rule-parse-inline lines))))))

(defun at-wire:rule-file-p (spec / s n)
  "内部：判断规则描述是否看起来是 .csv 文件路径。"
  "T 或 nil"
  "(at-wire:rule-file-p \"rules.csv\")"
  (setq s (at-wire:trim spec))
  (if (and (/= s "")
           (null (vl-string-search "=" s))
           (null (vl-string-search "\n" s))
           (null (vl-string-search "\r" s))
           (>= (strlen s) 4)
           (= (strcase (substr s (- (strlen s) 3) 4)) ".CSV"))
      T nil))

(defun at-wire:bom-rules-load (file / fp text line)
  "读取规则 CSV 文件（UTF-8）并解析为完整 BOM 规则列表；失败返回 nil。"
  "规则列表或 nil"
  "(at-wire:bom-rules-load \"d:/bom-rules.csv\")"
  (if (or (null file) (not (stringp file)) (= (at-wire:trim file) ""))
      nil
    (progn
      (setq fp (open (at-wire:trim file) "r"))
      (if (null fp)
          (progn
            (princ (strcat "\nat-wire: 无法打开规则文件 " file))
            nil)
        (progn
          (setq text "")
          (while (setq line (read-line fp))
            (setq text (strcat text line "\n")))
          (close fp)
          (if (= (at-wire:trim text) "")
              nil
            (at-wire:bom-rules-parse text)))))))

(defun at-wire:bom-rules-from-spec (spec / s)
  "内部：从规则描述或规则 CSV 文件路径生成规则表。"
  "规则列表或 nil"
  "(at-wire:bom-rules-from-spec \"rules.csv\")"
  (setq s (at-wire:trim spec))
  (cond
    ((= s "") nil)
    ((at-wire:rule-file-p s) (at-wire:bom-rules-load s))
    (t (at-wire:bom-rules-parse s))))

(defun at-wire:ai-bom-rules-parse (spec)
  "AI 调用入口：解析 BOM 规则描述（CSV/字符串/规则 CSV 文件路径）为规则表。无交互。
spec 为空返回 nil；规则列表原样返回。"
  "规则列表或 nil"
  "(at-wire:ai-bom-rules-parse \"rule=exclude-ids;ids=C1,W2\")"
  (cond
    ((null spec) nil)
    ((listp spec) spec)
    ((stringp spec) (at-wire:bom-rules-from-spec spec))
    (t nil)))

;;; ---------------------------------------------------------------
;;; 规则表 / 分组汇总 / Pipeline
;;; ---------------------------------------------------------------

(defun at-wire:default-bom-rules ()
  "内置默认 BOM 规则表（字符串键 alist 列表）。"
  "规则列表"
  "(at-wire:default-bom-rules)"
  '((("rule" . "exclude-virtual-connector"))
    (("rule" . "exclude-terminal-seal-accessory"))))

(defun at-wire:bom-rules (/ cfg out)
  "取当前 BOM 规则表：配置 @wire:bom-rules 非空时解析（规则名列表/CSV/完整规则串/
规则 CSV 文件路径），空或无效则内置默认。返回字符串键 alist 列表。"
  "规则列表"
  "(at-wire:bom-rules)"
  (setq cfg (@:get-config '@wire:bom-rules))
  (cond
    ((and (listp cfg) cfg) cfg)
    ((and (stringp cfg) (/= (at-wire:trim cfg) ""))
     (setq out (at-wire:bom-rules-from-spec cfg))
     (if out out (at-wire:default-bom-rules)))
    (t (at-wire:default-bom-rules))))

(defun at-wire:ai-bom-rules (rules)
  "AI 调用入口：返回 BOM 规则表。rules 可为规则列表、CSV/字符串规则描述、
规则 CSV 文件路径，nil 时取 at-wire:bom-rules（配置/内置默认）。无交互。
示例: (at-wire:ai-bom-rules nil)
      (at-wire:ai-bom-rules \"rule=exclude-ids;ids=C1,W2\")"
  "规则列表"
  "(at-wire:ai-bom-rules nil)"
  (cond
    ((and (listp rules) rules) rules)
    ((and (stringp rules) (/= (at-wire:trim rules) ""))
     (at-wire:bom-rules-from-spec rules))
    (t (at-wire:bom-rules))))

(defun at-wire:bom-group-fields (rules / fields rule pair v)
  "内部：从规则列表中提取分组字段（group-by 规则或 \"group-by\" 选项）。
默认字段：编码/规格/型号/单位。"
  "字符串列表"
  "(at-wire:bom-group-fields (at-wire:bom-rules))"
  (setq fields '("编码" "规格" "型号" "单位"))
  (if (listp rules)
      (foreach rule rules
        (if (listp rule)
            (progn
              (setq pair (at-wire:alist-pair-ci rule "group-by"))
              (if pair
                  (progn
                    (setq v (at-wire:to-list (cdr pair) nil))
                    (if v (setq fields v))))
              (if (at-wire:member-ci (at-wire:rule-type rule) '("group-by"))
                  (progn
                    (setq v (at-wire:rule-list rule "fields" nil))
                    (if v (setq fields v))))))))
  fields)

(defun at-wire:aggregate-bom-rows (rows group-fields
                                   / groups order row key found rec fld qty lval
                                     out tpl)
  "按 group-fields 分组汇总行列表：数量求和、线长（或长度）求和，
输出标准 BOM 行（字段至少 编码/名称/规格/型号/数量/单位/供应商/线长）。"
  "行 alist 列表或 nil"
  "(at-wire:aggregate-bom-rows rows '(\"编码\" \"规格\" \"型号\" \"单位\"))"
  (setq groups nil order nil)
  (foreach row rows
    (setq key "")
    (foreach fld group-fields
      (setq key (strcat key (at-wire:row-field row fld) "|")))
    (setq qty (at-wire:parse-number (at-wire:row-field row "数量") 0.0))
    (setq lval (at-wire:row-field row "线长"))
    (if (= lval "") (setq lval (at-wire:row-field row "长度")))
    (setq lval (at-wire:parse-number lval 0.0))
    (setq found (assoc key groups))
    (if found
        (progn
          (setq rec (cdr found)
                rec (at-wire:row-put rec "qty" (+ (cdr (assoc "qty" rec)) qty))
                rec (at-wire:row-put rec "len" (+ (cdr (assoc "len" rec)) lval))
                rec (at-wire:row-put rec "count" (1+ (cdr (assoc "count" rec)))))
          (setq groups (subst (cons key rec) found groups)))
      (progn
        (setq rec (list (cons "tpl" row)
                        (cons "qty" qty)
                        (cons "len" lval)
                        (cons "count" 1)))
        (setq groups (append groups (list (cons key rec)))
              order (append order (list key))))))
  (setq out nil)
  (foreach key order
    (setq found (assoc key groups)
          rec (cdr found)
          tpl (cdr (assoc "tpl" rec))
          row tpl)
    (foreach fld '("编码" "名称" "规格" "型号" "单位" "供应商")
      (if (null (assoc fld row))
          (setq row (at-wire:row-put row fld (if (= fld "单位") "个" "")))))
    (if (null (assoc "数量" row)) (setq row (at-wire:row-put row "数量" "0")))
    (if (null (assoc "线长" row)) (setq row (at-wire:row-put row "线长" "0")))
    (setq row (at-wire:row-put row "数量"
                                (at-wire:num-str (at-wire:round-num
                                                  (cdr (assoc "qty" rec)) 4))))
    (setq row (at-wire:row-put row "线长"
                                (at-wire:num-str (at-wire:round-num
                                                  (cdr (assoc "len" rec)) 4))))
    (setq out (append out (list row))))
  (if out out nil))

(defun at-wire:ai-bom-pipeline (ents rules
                                / rowlist ruleset filtered groupfields res)
  "AI 调用入口：图元行 -> BOM 规则引擎（过滤/归一化/补全）-> 分组汇总行 alist 表。无交互。
ents 可为选择集/ename/列表/nil（扫全图 INSERT）；rules 为规则列表或 nil（用 at-wire:bom-rules）。
返回汇总行 alist 列表（编码/名称/规格/型号/数量/单位/供应商/线长 等），无数据返回 nil。
示例: (at-wire:ai-bom-pipeline nil nil)
      (at-wire:ai-bom-pipeline nil '((\"rule\" . \"exclude-ids\") (\"ids\" . \"W1\")))"
  "行 alist 列表或 nil"
  "(at-wire:ai-bom-pipeline nil nil)"
  (setq rowlist (at-wire:rows-from-entities ents))
  (if (null rowlist)
      (progn (princ "\nat-wire: 无物料行数据。") nil)
    (progn
      (setq ruleset (if rules rules (at-wire:bom-rules))
            filtered (at-wire:apply-bom-rules rowlist ruleset))
      (if (null filtered)
          (progn (princ "\nat-wire: 应用规则后无物料行。") nil)
        (progn
          (setq groupfields (at-wire:bom-group-fields ruleset)
                res (at-wire:aggregate-bom-rows filtered groupfields))
          (if res res (progn (princ "\nat-wire: 无汇总结果。") nil)))))))

(defun at-wire:ai-bom-pipeline-table (ents rules pt
                                      / rows tpl table res title)
  "AI 调用入口：执行 BOM 规则引擎并把汇总结果按默认物料表模板落表
（lazy require at-stat/table）。无交互。pt 为表格插入点；
成功返回表格 ename，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-bom-pipeline-table nil nil '(0 0 0))"
  "ename 或 nil"
  "(at-wire:ai-bom-pipeline-table nil nil '(0 0 0))"
  (if (null pt)
      (progn (princ "\nat-wire: 缺少表格插入点。") nil)
    (progn
      (setq rows (at-wire:ai-bom-pipeline ents rules))
      (if (null rows)
          nil
        (progn
          (setq tpl (at-wire:bom-template nil)
                table (at-wire:bom-rows->table rows tpl)
                title (at-wire:alist-get-ci tpl "title" "线束BOM统计")
                res (at-wire:table-make title (car table) (cdr table) pt))
          (if res res nil))))))

(defun at-wire:ai-bom-template-table (ents rules pt template
                                      / rows tpl table res title)
  "AI 调用入口：按物料表模板把 BOM 规则统计结果落表（无交互）。
ents/rules 同 at-wire:ai-bom-pipeline；pt 为表格插入点；
template 为模板 alist/描述串/nil（nil 取 @wire:bom-template 或默认模板）。
成功返回表格 ename，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-bom-template-table nil nil '(0 0 0) \"title=采购BOM,编码=料号,名称,数量\")"
  "ename 或 nil"
  "(at-wire:ai-bom-template-table nil nil '(0 0 0) nil)"
  (if (null pt)
      (progn (princ "\nat-wire: 缺少表格插入点。") nil)
    (progn
      (setq rows (at-wire:ai-bom-pipeline ents rules))
      (if (null rows)
          nil
        (progn
          (setq tpl (at-wire:bom-template template)
                table (at-wire:bom-rows->table rows tpl)
                title (at-wire:alist-get-ci tpl "title" "线束BOM统计")
                res (at-wire:table-make title (car table) (cdr table) pt))
          (if res res nil))))))

(defun at-wire:ai-bom-template-csv (ents rules file template
                                    / rows tpl table path)
  "AI 调用入口：执行 BOM 规则统计并按物料表模板导出 CSV（UTF-8 无 BOM，首行表头）。无交互。
ents/rules 同 at-wire:ai-bom-pipeline；file 为目标路径（nil/空取 @wire:bom-file）；
template 为模板 alist/描述串/nil（nil 取 @wire:bom-template 或默认模板）。
成功返回写入的文件路径，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-bom-template-csv nil nil \"d:/线束BOM.csv\" nil)"
  "文件路径或 nil"
  "(at-wire:ai-bom-template-csv nil nil \"d:/线束BOM.csv\" nil)"
  (setq rows (at-wire:ai-bom-pipeline ents rules))
  (if (null rows)
      nil
    (progn
      (setq path (if (and (stringp file) (/= (at-wire:trim file) ""))
                     (at-wire:trim file)
                   (at-wire:trim (@:get-config '@wire:bom-file))))
      (if (= path "")
          (progn
            (princ "\nat-wire: 未指定 CSV 路径（传入 file 或配置 @wire:bom-file）。")
            nil)
        (progn
          (setq tpl (at-wire:bom-template template)
                table (at-wire:bom-rows->table rows tpl))
          (at-wire:csv-save table path))))))

(defun at-wire:ai-bom-export-csv (rows file template / table)
  "AI 调用入口：把物料行 alist 列表按物料表模板导出 CSV（对齐 at-stat / at-material 格式）。
rows: 行 alist 列表；file: 输出路径；template: 模板 alist/描述串/nil。
成功返回文件路径，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-bom-export-csv (at-wire:rows-from-entities nil) \"d:/bom.csv\" nil)"
  "文件路径或 nil"
  "(at-wire:ai-bom-export-csv rows \"d:/bom.csv\" nil)"
  (if (null rows)
      (progn (princ "\nat-wire: 无物料行数据，未导出 CSV。") nil)
    (progn
      (setq table (at-wire:bom-rows->table rows template))
      (at-wire:csv-save table file))))

;;; ---------------------------------------------------------------
;;; 电线长度计算
;;; ---------------------------------------------------------------

(defun at-wire:opt-tags (opts key base / pair out)
  "内部：opts 指定字段名覆盖在 base 标签列表前面。"
  "标签列表"
  "(at-wire:opt-tags nil \"left-field\" '(\"左余量\"))"
  (setq pair (at-wire:alist-pair-ci opts key)
        out base)
  (if (and pair (stringp (cdr pair)) (/= (at-wire:trim (cdr pair)) ""))
      (setq out (cons (at-wire:trim (cdr pair)) base)))
  out)

(defun at-wire:opt-num (opts key / pair)
  "内部：取数字型选项，缺省返回 nil。"
  "实数或 nil"
  "(at-wire:opt-num '((\"twist-factor\" . 1.1)) \"twist-factor\")"
  (setq pair (at-wire:alist-pair-ci opts key))
  (if pair (at-wire:parse-number (cdr pair) 0.0) nil))

(defun at-wire:wire-length-row (attrs opts
                                / wireno base left right ratio ratio-mode
                                  ratio-amt allow-val use-allow total cut-val cut
                                  tf twisted)
  "纯逻辑：按属性 alist 计算单根电线的长度行。
公式：总长 = 原始长度 + 左余量 + 右余量 + 比例余量；裁线长度默认=总长
（裁线模式为否定值时为 0）；绞后长度 = 总长 × 绞合系数。
opts 可覆盖字段名与数值：length-field/left-field/right-field/ratio-field/
allow-field/cut-mode-field/twist-field/wire-field、left-margin/right-margin/
ratio、ratio-mode（percent 默认 / multiplier / absolute）、twist-factor、
use-allow（默认 T：允许值为否定时余量按 0 计）。"
  "行 alist"
  "(at-wire:wire-length-row '( (\"L\" . \"100\") ) nil)"
  (setq wireno (at-wire:attr-any attrs (at-wire:opt-tags opts "wire-field"
                                                       '("线号" "线号1" "线号2" "WIRE" "WIRENO" "编号")))
        base (at-wire:parse-number
              (at-wire:attr-any attrs (at-wire:opt-tags opts "length-field"
                                                        '("L" "长度" "LENGTH" "线长")))
              0.0)
        left (at-wire:parse-number
              (at-wire:attr-any attrs (at-wire:opt-tags opts "left-field"
                                                        '("左端余量" "左余量" "左余" "LEFT-ALLOW"
                                                          "LEFT-ALLOWANCE" "LEFT-MARGIN" "左端余")))
              0.0)
        right (at-wire:parse-number
               (at-wire:attr-any attrs (at-wire:opt-tags opts "right-field"
                                                         '("右端余量" "右余量" "右余" "RIGHT-ALLOW"
                                                           "RIGHT-ALLOWANCE" "RIGHT-MARGIN" "右端余")))
               0.0)
        ratio (at-wire:parse-number
               (at-wire:attr-any attrs (at-wire:opt-tags opts "ratio-field"
                                                         '("比例余量" "比例" "RATIO-ALLOW"
                                                           "RATIO" "RATIO-MARGIN")))
               0.0)
        ratio-mode (strcase (at-wire:trim
                             (at-wire:alist-get-ci opts "ratio-mode" "percent")))
        allow-val (at-wire:attr-any attrs (at-wire:opt-tags opts "allow-field"
                                                            '("允许" "允许余量" "ALLOW" "ALLOWED")))
        cut-val (at-wire:attr-any attrs (at-wire:opt-tags opts "cut-mode-field"
                                                          '("裁线模式" "裁线" "CUT-MODE" "CUTMODE" "CUT-MOD"))))
  ;; 数值选项覆盖属性
  (setq tf (at-wire:opt-num opts "left-margin"))
  (if tf (setq left tf))
  (setq tf (at-wire:opt-num opts "right-margin"))
  (if tf (setq right tf))
  (setq tf (at-wire:opt-num opts "ratio"))
  (if tf (setq ratio tf))
  ;; 允许值为否定时余量按 0
  (setq use-allow (at-wire:alist-get-ci opts "use-allow" T))
  (if (and use-allow allow-val (at-wire:false-like-p allow-val))
      (setq left 0.0 right 0.0 ratio 0.0))
  ;; 比例余量换算
  (cond
    ((= ratio-mode "MULTIPLIER") (setq ratio-amt (* base ratio)))
    ((= ratio-mode "ABSOLUTE") (setq ratio-amt ratio))
    (t (setq ratio-amt (/ (* base ratio) 100.0))))
  (setq total (+ base left right ratio-amt))
  ;; 裁线长度
  (setq cut total)
  (if (and cut-val (at-wire:false-like-p cut-val))
      (setq cut 0.0))
  (if (and (at-wire:alist-pair-ci opts "allow-cut")
           (not (at-wire:truthy-p (at-wire:alist-get-ci opts "allow-cut" T))))
      (setq cut 0.0))
  ;; 绞后长度
  (setq tf (at-wire:opt-num opts "twist-factor"))
  (if (null tf)
      (setq tf (at-wire:parse-number
                (at-wire:attr-any attrs (at-wire:opt-tags opts "twist-field"
                                                          '("绞合系数" "TWIST-FACTOR" "TWIST")))
                1.0)))
  (if (<= tf 0.0) (setq tf 1.0))
  (setq twisted (* total tf))
  (list (cons "线号" (if wireno (at-wire:trim wireno) ""))
        (cons "原始长度" base)
        (cons "左余量" left)
        (cons "右余量" right)
        (cons "比例余量" ratio-amt)
        (cons "总长" total)
        (cons "裁线长度" cut)
        (cons "绞后长度" twisted)
        (cons "允许" (if allow-val (at-wire:trim allow-val) ""))
        (cons "裁线模式" (if cut-val (at-wire:trim cut-val) ""))))

(defun at-wire:ai-wire-lengths (ents opts
                                / lst types rows e typ attrs row
                                  count tlen tcut ttw tbase totals)
  "AI 调用入口：计算每根电线的原始长度/余量/总长/裁线长度/绞后长度及合计。无交互。
ents 可为选择集/ename/列表/nil（扫全图 INSERT）；opts 可选（见 at-wire:wire-length-row，
另 \"types\" 默认 (\"电线\")）。
返回 alist：ok/count/total-length/total-cut/total-twisted/rows/totals；
rows 为每根线的行 alist（数值为实数）；totals 含 count/total-length/total-cut/
total-twisted/total-base。无电线对象返回 nil 并 princ 原因。
示例: (at-wire:ai-wire-lengths nil nil)"
  "alist 或 nil"
  "(at-wire:ai-wire-lengths nil nil)"
  (setq lst (at-wire:scan ents)
        types (at-wire:to-list (at-wire:alist-get-ci opts "types" nil) '("电线"))
        rows nil
        count 0
        tlen 0.0
        tcut 0.0
        ttw 0.0
        tbase 0.0)
  (foreach e lst
    (setq typ (at-wire:type e))
    (if (member-ci typ types)
        (progn
          (setq attrs (at-wire:attribs e)
                row (at-wire:wire-length-row attrs opts)
                count (1+ count)
                tlen (+ tlen (cdr (assoc "总长" row)))
                tcut (+ tcut (cdr (assoc "裁线长度" row)))
                ttw (+ ttw (cdr (assoc "绞后长度" row)))
                tbase (+ tbase (cdr (assoc "原始长度" row))))
          (setq rows (cons row rows)))))
  (if (null rows)
      (progn (princ "\nat-wire: 未找到电线对象。") nil)
    (progn
      (setq rows (reverse rows)
            totals (list (cons "count" count)
                         (cons "total-length" tlen)
                         (cons "total-cut" tcut)
                         (cons "total-twisted" ttw)
                         (cons "total-base" tbase)))
      (list (cons "ok" T)
            (cons "count" count)
            (cons "total-length" tlen)
            (cons "total-cut" tcut)
            (cons "total-twisted" ttw)
            (cons "rows" rows)
            (cons "totals" totals)))))

;;; ---------------------------------------------------------------
;;; 适配器匹配 / 适配属性补全
;;; ---------------------------------------------------------------

(defun at-wire:adapter-code (attrs / code tags)
  "内部：取连接器用于匹配目录的编码/型号（依次尝试 编码/型号/规格/名称）。"
  "字符串或 nil"
  "(at-wire:adapter-code attrs)"
  (setq code nil)
  (foreach tags '("编码" "型号" "规格" "名称")
    (if (null code)
        (progn
          (setq code (at-wire:attr-exact attrs (list tags)))
          (if (and code (= (at-wire:trim code) "")) (setq code nil))
          (if (null code) (setq code (at-wire:attr-by-tag attrs tags)))
          (if (and code (= (at-wire:trim code) "")) (setq code nil)))))
  (if code (at-wire:trim code) nil))

(defun at-wire:ai-adapter-match (connector-ent catalog / rows attrs code tags row)
  "AI 调用入口：根据连接器块的 编码/型号/规格/名称 在目录行表/CSV 中匹配连接器行。无交互。
catalog 可为行 alist 表 / CSV 路径 / nil（读 @wire:catalog-file）。
返回匹配行 alist 或 nil；失败 princ 原因。
示例: (at-wire:ai-adapter-match (car (entsel)) nil)"
  "行 alist 或 nil"
  "(at-wire:ai-adapter-match (car (entsel)) nil)"
  (setq rows (at-wire:catalog-rows catalog))
  (cond
    ((null rows)
     (princ "\nat-wire: 无可用目录（检查 @wire:catalog-file 或传入目录表）。")
     nil)
    (t
     (setq attrs (at-wire:attribs connector-ent)
           row nil)
     (if (null attrs)
         (progn (princ "\nat-wire: 对象无属性，无法匹配目录。") nil)
       (progn
         (foreach tags '("编码" "型号" "规格" "名称")
           (if (null row)
               (progn
                 (setq code (at-wire:attr-exact attrs (list tags)))
                 (if (and code (= (at-wire:trim code) "")) (setq code nil))
                 (if (null code) (setq code (at-wire:attr-by-tag attrs tags)))
                 (if (and code (= (at-wire:trim code) "")) (setq code nil))
                 (if code (setq row (at-wire:catalog-match (at-wire:trim code) rows))))))
         (if row row (progn (princ "\nat-wire: 目录中未找到匹配连接器。") nil)))))))

(defun at-wire:adapter-field-tags (fld / base al)
  "内部：目录字段对应的块属性候选标签列表（含常见别名）。"
  "字符串列表"
  "(at-wire:adapter-field-tags \"适配孔径\")"
  (setq base (list fld))
  (cond
    ((= (strcase fld) (strcase "适配孔径")) (append base '("孔径" "适配孔")))
    ((= (strcase fld) (strcase "最小外径")) (append base '("最小线径" "MIN-OD")))
    ((= (strcase fld) (strcase "最大外径")) (append base '("最大线径" "MAX-OD")))
    ((= (strcase fld) (strcase "供方编码")) (append base '("供应商编码" "SUPPLIER-CODE")))
    ((= (strcase fld) (strcase "ERP编码")) (append base '("ERP" "ERP-CODE")))
    (t
     (setq al (at-wire:alias-list fld))
     (if al (append base al) base))))

(defun at-wire:attr-pair-any (attrs tags / hit p tg)
  "内部：在属性 alist 中找匹配 tags 的首个配对（大小写不敏感 + 别名）。"
  "配对或 nil"
  "(at-wire:attr-pair-any attrs '(\"端子\"))"
  (setq hit nil)
  (foreach tg tags
    (if (null hit)
        (foreach p attrs
          (if (and (null hit) (listp p) (stringp (car p))
                   (at-wire:tag-matches-p (car p) tg))
              (setq hit p)))))
  hit)

(defun at-wire:adapter-fill-one (ent attrs fld value
                                 / tags pair cur chg toks i tag wanted)
  "内部：按目录字段 fld 补全块属性（仅当属性存在且为空时写入）。
支持多值：值含分隔符时优先写入 字段1/字段2...，否则写基础字段。
返回变更列表（(\"tag\" . ..) (\"value\" . ..)）或 nil。"
  "变更列表或 nil"
  "(at-wire:adapter-fill-one ent attrs \"端子\" \"T1\")"
  (setq toks nil chg nil)
  (if (member-ci fld '("端子" "防水栓" "防水塞" "附件" "卡扣"
                       "TERMINAL" "SEAL" "ACCESSORY" "CLIP"))
      (setq toks (at-wire:split-tokens value)))
  (cond
    ((and toks (> (length toks) 1))
     (setq i 0)
     (foreach tag toks
       (setq i (1+ i)
             wanted (strcat fld (itoa i))
             tags (at-wire:adapter-field-tags wanted)
             pair (at-wire:attr-pair-any attrs tags))
       (if pair
           (progn
             (setq cur (at-wire:trim (cdr pair)))
             (if (and (= cur "")
                      (at-wire:set-attrib ent (car pair) tag))
                 (setq chg (append chg (list (list (cons "tag" (car pair))
                                                   (cons "value" tag)))))))))
     (if chg chg
       ;; 无编号属性时回退基础字段
       (progn
         (setq tags (at-wire:adapter-field-tags fld)
               pair (at-wire:attr-pair-any attrs tags))
         (if (and pair (= (at-wire:trim (cdr pair)) "")
                  (at-wire:set-attrib ent (car pair) value))
             (list (list (cons "tag" (car pair)) (cons "value" value)))
           nil))))
    (t
     (setq tags (at-wire:adapter-field-tags fld)
           pair (at-wire:attr-pair-any attrs tags))
     (if (and pair (= (at-wire:trim (cdr pair)) "")
              (at-wire:set-attrib ent (car pair) value))
         (list (list (cons "tag" (car pair)) (cons "value" value)))
       nil))))

(defun at-wire:ai-autofill-adapters (connector-ent catalog
                                     / rows row attrs count val chg
                                       changes fld)
  "AI 调用入口：按目录匹配行补全连接器块上已存在的适配属性
（端子/防水栓/附件/卡扣/适配孔径/最小最大外径线径/供应商/供方编码/ERP编码 等）。无交互。
仅修改块上已有且为空的属性，不新增属性，不写图元以外的数据。
返回 alist：((\"ok\" . T/nil) (\"count\" . 修改数) (\"row\" . 匹配行) (\"changes\" . 变更列表))；
无匹配返回 nil 并 princ 原因。
示例: (at-wire:ai-autofill-adapters (car (entsel)) nil)"
  "alist 或 nil"
  "(at-wire:ai-autofill-adapters (car (entsel)) nil)"
  (setq rows (at-wire:catalog-rows catalog))
  (cond
    ((null rows)
     (princ "\nat-wire: 无可用目录（检查 @wire:catalog-file 或传入目录表）。")
     nil)
    (t
     (setq row (at-wire:ai-adapter-match connector-ent rows))
     (cond
       ((null row) nil)
       (t
        (setq attrs (at-wire:attribs connector-ent)
              count 0
              changes nil)
        (foreach pair row
          (setq fld (at-wire:row-field row (car pair))
                val (if (stringp (cdr pair))
                        (at-wire:trim (cdr pair))
                      (at-wire:num-str (cdr pair))))
          (if (/= val "")
              (progn
                (setq chg (at-wire:adapter-fill-one connector-ent attrs
                                                    (car pair) val))
                (if chg
                    (progn
                      (setq count (+ count (length chg)))
                      (foreach c chg
                        (setq changes (append changes (list c)))))))))
        (list (cons "ok" T)
              (cons "count" count)
              (cons "row" row)
              (cons "changes" changes)))))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-wire:bom-rules-show (/ ss rows)
  "交互入口：选择线束块，按 BOM 规则引擎统计并打印汇总行。"
  "汇总行列表或 nil"
  "(at-wire:bom-rules-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq rows (at-wire:ai-bom-pipeline ss nil))
      (if rows
          (progn
            (princ (strcat "\nBOM 规则统计: " (itoa (length rows)) " 行"))
            (foreach r rows
              (princ (strcat "\n  " (at-wire:row-field r "编码") " "
                             (at-wire:row-field r "名称") " x "
                             (at-wire:row-field r "数量") " "
                             (at-wire:row-field r "单位"))))
            rows)
        (progn (princ "\n无 BOM 数据。") nil)))))

(defun at-wire:wire-lengths-show (/ ss res)
  "交互入口：选择线束块，计算电线长度并打印合计。"
  "结果 alist 或 nil"
  "(at-wire:wire-lengths-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq res (at-wire:ai-wire-lengths ss nil))
      (if res
          (progn
            (princ (strcat "\n电线长度: " (itoa (cdr (assoc "count" res)))
                           " 根, 总长 "
                           (at-wire:num-str (cdr (assoc "total-length" res)))
                           ", 裁线 "
                           (at-wire:num-str (cdr (assoc "total-cut" res)))))
            res)
        nil))))

(defun at-wire:adapter-autofill-show (/ ss lst total res)
  "交互入口：选择连接器块，按默认目录补全适配属性并打印修改数。"
  "总修改数（整数）或 nil"
  "(at-wire:adapter-autofill-show)"
  (princ "\n选择连接器块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq lst (at-wire:ss->list ss)
            total 0)
      (foreach e lst
        (setq res (at-wire:ai-autofill-adapters e nil))
        (if res
            (setq total (+ total (cdr (assoc "count" res))))))
      (princ (strcat "\n适配属性补全完成，共修改 " (itoa total) " 处。"))
      total)))

(defun at-wire:bom-csv-show (/ ss file)
  "交互入口：选择线束块，按物料表模板汇总并通过文件对话框导出 CSV。"
  "文件路径或 nil"
  "(at-wire:bom-csv-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq file (getfiled "导出线束物料表 CSV" "线束物料表.csv" "csv" 1))
      (if (or (null file) (= (at-wire:trim file) ""))
          (progn (princ "\n已取消。") nil)
        (at-wire:ai-bom-template-csv ss nil file nil)))))
