;;; ============================================================
;;; at-material/catalog-extra.lsp — 结构化目录 / 字段适配 / 规则流水线
;;; 在保留 material.lsp 既有函数与 CSV 兼容的基础上增强：
;;; - 字段别名与目录行规范化（编码/名称/规格/型号/类别/厂商/状态/依据/单位/
;;;   适配最小外径/适配最大外径/适配孔径/适配最小线径/适配最大线径/版本/生效日期/来源）
;;; - 多键匹配评分与适配范围过滤（catalog-find）
;;; - 目录版本信息 / 可选 catalog-save
;;; - 适配范围检查（fits-p）与块属性自动填充（auto-fill，只改已有标签）
;;; - ai-bom-pipeline：调用 at-stat 流水线汇总（未加载时内置汇总）
;;; ============================================================

;;; ---------------------------------------------------------------
;;; 字段别名 / 规范化
;;; ---------------------------------------------------------------

(defun at-material:val-str (v)
  "目录值转字符串（nil→空串，字符串去首尾空白）。"
  "字符串"
  "(at-material:val-str \"  A \") => \"A\""
  (cond
    ((null v) "")
    ((stringp v) (at-material:trim v))
    ((numberp v) (vl-princ-to-string v))
    (t (at-material:trim (vl-princ-to-string v)))))

(defun at-material:field-aliases nil
  "目录字段别名表：每项首元素为规范键，其余为可识别列名/别名。"
  "((规范键 别名...) ...)"
  "(at-material:field-aliases)"
  '(("code" "编码" "编码1" "物料编码" "材料编码" "编号" "code")
    ("name" "名称" "物料名称" "材料名称" "品名" "name")
    ("spec" "规格" "规格型号" "spec")
    ("model" "型号" "model")
    ("category" "类别" "分类" "type" "category")
    ("vendor" "厂商" "供应商" "厂家" "供应商名称" "vendor" "supplier")
    ("status" "状态" "status")
    ("basis" "依据" "basis")
    ("unit" "单位" "计量单位" "unit")
    ("min-od" "适配最小外径" "最小外径" "min-od" "minod")
    ("max-od" "适配最大外径" "最大外径" "max-od" "maxod")
    ("hole" "适配孔径" "孔径" "hole")
    ("min-wd" "适配最小线径" "最小线径" "min-wd" "minwd")
    ("max-wd" "适配最大线径" "最大线径" "max-wd" "maxwd")
    ("version" "版本" "版本号" "version")
    ("effective-date" "生效日期" "生效时间" "effective-date" "effective")
    ("source" "来源" "发布单位" "source")))

(defun at-material:schema nil
  "目录规范化字段（规范键）列表，顺序固定。"
  "字符串列表"
  "(at-material:schema)"
  '("code" "name" "spec" "model" "category" "vendor" "status" "basis"
    "unit" "min-od" "max-od" "hole" "min-wd" "max-wd"
    "version" "effective-date" "source"))

(defun at-material:canonical-key (key / k res hit entry pair nm)
  "把字段名/别名/规范键解析为规范键（大小写不敏感）；无法识别返回 nil。"
  "规范键字符串或 nil"
  "(at-material:canonical-key \"物料编码\") => \"code\""
  (setq k (strcase (at-material:trim (at-material:val-str key)))
        hit nil res nil)
  (foreach entry (at-material:field-aliases)
    (if (null hit)
        (progn
          (setq pair entry)
          (foreach nm pair
            (if (and (null hit)
                     (= k (strcase (at-material:trim (at-material:val-str nm)))))
                (progn (setq hit T) (setq res (car entry))))))))
  (if (and (null res) (/= k "") (vl-string-search "名称" k))
      (setq res "name"))
  res)

(defun at-material:field-direct (row ck / pair pk hit res)
  "内部：按规范键 ck 直接取值（不做规格/型号互回退）。"
  "字段值或 nil"
  "(at-material:field-direct row \"name\")"
  (if (or (null row) (not (listp row)) (null ck))
      nil
      (progn
        (setq hit nil res nil)
        (foreach pair row
          (if (and (null hit) (consp pair))
              (progn
                (setq pk (at-material:canonical-key (car pair)))
                (if (null pk)
                    (setq pk (strcase (at-material:trim (at-material:val-str (car pair)))))
                    (setq pk (strcase pk)))
                (if (= pk (strcase ck))
                    (progn (setq hit T) (setq res (cdr pair)))))))
        (if hit res nil))))

(defun at-material:field (row key / ck v)
  "取目录行字段值：key 可为规范键/中文列名/别名（大小写不敏感）。
  规格与型号互为回退（仅一方存在时也能取到）；找不到返回 nil。
  示例: (at-material:field row \"名称\") / (at-material:field row \"spec\")"
  "字段值或 nil"
  "(at-material:field row \"名称\")"
  (if (or (null row) (null key))
      nil
      (progn
        (setq ck (at-material:canonical-key key))
        (if (null ck)
            (setq ck (strcase (at-material:trim (at-material:val-str key)))))
        (setq v (at-material:field-direct row ck))
        (if (or (null v)
                (= "" (at-material:trim (at-material:val-str v))))
            (cond
             ((= (strcase ck) "MODEL")
              (setq v (at-material:field-direct row "spec")))
             ((= (strcase ck) "SPEC")
              (setq v (at-material:field-direct row "model")))))
        v)))

(defun at-material:normalize-row (row / newrow f v pair pk ck)
  "内部：规范化单行（补齐 schema 字段，未命中空串，状态空=未标注；保留未知字段）。"
  "规范化行 alist"
  "(at-material:normalize-row row)"
  (setq newrow nil)
  (foreach f (at-material:schema)
    (setq v (at-material:val-str (at-material:field-direct row f)))
    (if (and (= f "status") (= v "")) (setq v "未标注"))
    (setq newrow (reverse (cons (cons f v) (reverse newrow)))))
  (foreach pair row
    (if (and (consp pair) (null (at-material:canonical-key (car pair))))
        (progn
          (setq ck (at-material:trim (at-material:val-str (car pair))))
          (if (and (/= ck "")
                   (null (assoc ck newrow)))
              (setq newrow
                    (reverse (cons (cons ck
                                         (at-material:val-str (cdr pair)))
                                   (reverse newrow))))))))
  newrow)

(defun at-material:catalog-normalize (catalog / out row)
  "把目录行表规范化为统一 schema（规范键：code/name/spec/model/category/
  vendor/status/basis/unit/min-od/max-od/hole/min-wd/max-wd/version/
  effective-date/source）。未命中的字段填 \"\"，status 空填 \"未标注\"；
  未知列保留在末尾。catalog 为 nil 返回 nil。"
  "规范化行 alist 表"
  "(at-material:catalog-normalize catalog)"
  (if (or (null catalog) (not (listp catalog)))
      nil
      (progn
        (setq out nil)
        (foreach row catalog
          (if (and row (listp row))
              (setq out (cons (at-material:normalize-row row) out))))
        (reverse out))))

;;; ---------------------------------------------------------------
;;; 匹配评分 / 适配范围 / 查找
;;; ---------------------------------------------------------------

(defun at-material:num (v / s n i ch ok r)
  "数值化：numberp 或形如数字的字符串转实数，其余 nil。"
  "实数或 nil"
  "(at-material:num \"3.5\") => 3.5"
  (cond
    ((numberp v) (float v))
    ((not (stringp v)) nil)
    (t
     (setq s (at-material:trim v) n (strlen s))
     (if (= n 0)
         nil
         (progn
           (setq i 1 ok T)
           (while (and ok (<= i n))
             (setq ch (substr s i 1))
             (if (not (or (and (>= (ascii ch) 48) (<= (ascii ch) 57))
                          (= ch ".") (= ch "-") (= ch "+")
                          (= ch "e") (= ch "E")))
                 (setq ok nil))
             (setq i (1+ i)))
           (if ok
               (progn
                 (setq r (vl-catch-all-apply 'atof (list s)))
                 (if (and r (not (vl-catch-all-error-p r)) (numberp r))
                     r
                     nil))
               nil))))))

(defun at-material:match-score (row text / q score fw f v add pair k)
  "计算目录行与查询文本 text 的匹配分（0=不匹配，越高越匹配）。
  按 编码/型号/名称/规格/厂商/类别/单位 加权，支持双向包含（块文本包含
  字段值或字段包含查询），另检查键名含「别名/alias」的附加字段。"
  "实数（0 表示不匹配）"
  "(at-material:match-score row \"C65 铝合金窗\")"
  (setq q (strcase (at-material:trim (at-material:val-str text))))
  (if (= q "")
      0
      (progn
        (setq score 0.0)
        (foreach fw '(("code" . 100) ("model" . 90) ("name" . 80)
                      ("spec" . 70) ("vendor" . 30) ("category" . 20)
                      ("unit" . 10))
          (setq f (car fw)
                v (strcase (at-material:trim
                            (at-material:val-str (at-material:field row f)))))
          (if (/= v "")
              (progn
                (setq add 0)
                (cond
                  ((= v q) (setq add (cdr fw)))
                  ((= 0 (vl-string-search q v)) (setq add (* 0.8 (cdr fw))))
                  ((= 0 (vl-string-search v q)) (setq add (* 0.7 (cdr fw))))
                  ((vl-string-search q v) (setq add (* 0.5 (cdr fw))))
                  ((vl-string-search v q) (setq add (* 0.4 (cdr fw))))
                  (t nil))
                (setq score (+ score add)))))
        ;; 附加别名字段（键名含 别名 或 ALIAS）
        (foreach pair row
          (if (consp pair)
              (progn
                (setq k (strcase (at-material:val-str (car pair))))
                (if (or (vl-string-search "别名" k)
                        (vl-string-search "ALIAS" k))
                    (progn
                      (setq v (strcase (at-material:trim
                                        (at-material:val-str (cdr pair)))))
                      (if (/= v "")
                          (cond
                            ((= v q) (setq score (+ score 40.0)))
                            ((vl-string-search q v) (setq score (+ score 20.0)))
                            ((vl-string-search v q) (setq score (+ score 15.0))))))))))
        score)))

(defun at-material:range-ok (row mink maxk val / mn mx ok)
  "内部：检查数值 val 是否落在行 min/max 范围内（缺失字段不限制）。"
  "T / nil"
  "(at-material:range-ok row \"min-od\" \"max-od\" 5.0)"
  (if (null val)
      nil
      (progn
        (setq mn (at-material:num (at-material:field row mink))
              mx (at-material:num (at-material:field row maxk))
              ok T)
        (if (and mn (< val mn)) (setq ok nil))
        (if (and mx (> val mx)) (setq ok nil))
        (if ok T nil))))

(defun at-material:fits-p (row opts / ok pair k v qn rs fn)
  "检查目录行是否满足适配/过滤选项 opts（字符串键 alist），返回 T / nil。
  数值键：w/wd/线径 → 适配最小线径~最大线径；od/外径 → 最小外径~最大外径；
  hole/孔径 → 适配孔径数值相等；其他键按字段等值/包含（数值则数值相等）。
  行中缺少对应适配字段时不排除（视为未限制）；字符串字段缺失时不匹配。"
  "T / nil"
  "(at-material:fits-p row '((\"w\" . 3.0) (\"hole\" . 5.0)))"
  (if (or (null row) (null opts) (not (listp opts)))
      T
      (progn
        (setq ok T)
        (foreach pair opts
          (if (and ok (consp pair))
              (progn
                (setq k (strcase (at-material:trim (at-material:val-str (car pair))))
                      v (cdr pair)
                      qn (at-material:num v))
                (cond
                  ((member k '("W" "WD" "线径"))
                   (if (and qn (not (at-material:range-ok row "min-wd" "max-wd" qn)))
                       (setq ok nil)))
                  ((member k '("OD" "外径"))
                   (if (and qn (not (at-material:range-ok row "min-od" "max-od" qn)))
                       (setq ok nil)))
                  ((member k '("HOLE" "孔径"))
                   (setq rs (at-material:field row "hole"))
                   (if (and rs (/= (at-material:trim (at-material:val-str rs)) ""))
                       (progn
                         (setq fn (at-material:num rs))
                         (if (and fn qn)
                             (if (not (equal fn qn 1e-6)) (setq ok nil))
                             (if (not (at-material:contains-p
                                       (at-material:val-str rs)
                                       (at-material:val-str v)))
                                 (setq ok nil))))))
                  ((member k '("LIMIT" "SOURCE" "META" "META-FILE" "ROOTS"))
                   nil)
                  (t
                   (setq rs (at-material:field row (car pair)))
                   (if (null rs)
                       (setq ok nil)
                       (progn
                         (setq fn (at-material:num rs))
                         (if (and fn qn)
                             (if (not (equal fn qn 1e-6)) (setq ok nil))
                             (if (not (at-material:contains-p
                                       (at-material:val-str rs)
                                       (at-material:val-str v)))
                                 (setq ok nil))))))))))
        (if ok T nil))))

(defun at-material:sort-hits (hits / out newout h ex placed)
  "内部：按 (score . row) 分数降序稳定排序（保留同分项）。"
  "排序后的 (score . row) 表"
  "(at-material:sort-hits hits)"
  (setq out nil)
  (foreach h hits
    (setq newout nil placed nil)
    (foreach ex out
      (if (and (not placed) (> (car h) (car ex)))
          (progn
            (setq newout (append newout (list h ex)))
            (setq placed T))
          (setq newout (append newout (list ex)))))
    (if (not placed) (setq newout (append newout (list h))))
    (setq out newout))
  out)

(defun at-material:catalog-find (catalog query opts / row sc hits res item)
  "在目录中按 query 匹配 + opts 适配/字段过滤，返回按匹配分降序的行表。
  query 为空时返回全部满足 opts 的行；无匹配返回 nil。
  opts 同 fits-p（数值键按适配范围过滤，字符串键按字段匹配）。"
  "行 alist 表或 nil"
  "(at-material:catalog-find catalog \"C65\" '((\"w\" . 3.0)))"
  (if (or (null catalog) (not (listp catalog)))
      nil
      (progn
        (setq hits nil)
        (foreach row catalog
          (if (at-material:fits-p row opts)
              (progn
                (setq sc (if (or (null query)
                                 (= (at-material:trim
                                     (at-material:val-str query)) ""))
                             1.0
                             (at-material:match-score row query)))
                (if (> sc 0) (setq hits (cons (cons sc row) hits))))))
        (setq hits (at-material:sort-hits (reverse hits)))
        (foreach item hits
          (setq res (cons (cdr item) res)))
        (reverse res))))

;;; ---------------------------------------------------------------
;;; 目录版本 / 保存
;;; ---------------------------------------------------------------

(defun at-material:catalog-version (catalog / version ed source row v out)
  "返回目录版本信息 alist：version/effective-date/source/count（同时带中文键
  版本/生效日期/来源）。catalog 为空返回 nil。取各行中首个非空值。"
  "alist 或 nil"
  "(at-material:catalog-version catalog)"
  (if (or (null catalog) (not (listp catalog)))
      nil
      (progn
        (setq version "" ed "" source "")
        (foreach row catalog
          (if (and (= version "")
                   (/= (setq v (at-material:val-str
                                (at-material:field row "version"))) ""))
              (setq version v))
          (if (and (= ed "")
                   (/= (setq v (at-material:val-str
                                (at-material:field row "effective-date"))) ""))
              (setq ed v))
          (if (and (= source "")
                   (/= (setq v (at-material:val-str
                                (at-material:field row "source"))) ""))
              (setq source v)))
        (setq out
              (list (cons "version" version)
                    (cons "effective-date" ed)
                    (cons "source" source)
                    (cons "count" (length catalog))
                    (cons "版本" version)
                    (cons "生效日期" ed)
                    (cons "来源" source)))
        out)))

(defun at-material:catalog-save (catalog file / rows hdr row out)
  "可选：把目录行表按规范列写回 CSV（UTF-8）。成功返回文件路径，失败 nil。"
  "文件路径或 nil"
  "(at-material:catalog-save catalog \"d:/catalog-out.csv\")"
  (if (or (null catalog) (not (listp catalog))
          (null file) (= (at-material:trim file) ""))
      (progn (princ "\nat-material:catalog-save: 参数无效或目录为空") nil)
      (progn
        (setq hdr '("编码" "名称" "规格" "型号" "类别" "厂商" "状态" "依据"
                    "单位" "适配最小外径" "适配最大外径" "适配孔径"
                    "适配最小线径" "适配最大线径" "版本" "生效日期" "来源"))
        (setq rows (list hdr))
        (foreach row catalog
          (setq rows
                (append rows
                        (list
                         (list (at-material:val-str (at-material:field row "code"))
                               (at-material:val-str (at-material:field row "name"))
                               (at-material:val-str (at-material:field row "spec"))
                               (at-material:val-str (at-material:field row "model"))
                               (at-material:val-str (at-material:field row "category"))
                               (at-material:val-str (at-material:field row "vendor"))
                               (at-material:val-str (at-material:field row "status"))
                               (at-material:val-str (at-material:field row "basis"))
                               (at-material:val-str (at-material:field row "unit"))
                               (at-material:val-str (at-material:field row "min-od"))
                               (at-material:val-str (at-material:field row "max-od"))
                               (at-material:val-str (at-material:field row "hole"))
                               (at-material:val-str (at-material:field row "min-wd"))
                               (at-material:val-str (at-material:field row "max-wd"))
                               (at-material:val-str (at-material:field row "version"))
                               (at-material:val-str (at-material:field row "effective-date"))
                               (at-material:val-str (at-material:field row "source")))))))
        (if at-material:csv-save
            (at-material:csv-save rows file)
            (progn (princ "\nat-material:catalog-save: 缺少 csv-save") nil)))))

;;; ---------------------------------------------------------------
;;; 块属性自动填充（只修改已有属性标签）
;;; ---------------------------------------------------------------

(defun at-material:attr-value (row tag / ck v)
  "内部：按属性标签 tag 从目录行取要写入的值（空串/nil 返回 nil）。"
  "字符串或 nil"
  "(at-material:attr-value row \"名称\")"
  (setq ck (at-material:canonical-key tag))
  (if (null ck)
      nil
      (progn
        (setq v (at-material:field-direct row ck))
        (if (or (null v)
                (= (at-material:trim (at-material:val-str v)) ""))
            (cond
              ((= (strcase ck) "MODEL")
               (setq v (at-material:field-direct row "spec")))
              ((= (strcase ck) "SPEC")
               (setq v (at-material:field-direct row "model")))))
        (if (and v (/= (at-material:trim (at-material:val-str v)) ""))
            (at-material:trim (at-material:val-str v))
            nil))))

(defun at-material:auto-fill (ent row / n sub ed tag val cur newed)
  "根据目录行 row 自动补全块参照 ent 的已有属性值（只改已有 ATTRIB 标签，
  不新增属性定义，不弹框）。返回修改的属性个数（未修改返回 0）。"
  "整数"
  "(at-material:auto-fill (car (entsel)) (car catalog))"
  (if (or (null ent) (null row) (not (listp row)))
      0
      (if (or (null (entget ent))
              (/= "INSERT" (cdr (assoc 0 (entget ent)))))
          0
          (progn
            (setq n 0 sub (entnext ent))
            (while (and sub
                        (setq ed (entget sub))
                        (/= "SEQEND" (cdr (assoc 0 ed))))
              (if (= "ATTRIB" (cdr (assoc 0 ed)))
                  (progn
                    (setq tag (cdr (assoc 2 ed))
                          val (if tag (at-material:attr-value row tag) nil))
                    (if val
                        (progn
                          (setq cur (cdr (assoc 1 ed)))
                          (if (/= cur val)
                              (progn
                                (setq newed
                                      (if (assoc 1 ed)
                                          (subst (cons 1 val) (assoc 1 ed) ed)
                                          (append ed (list (cons 1 val)))))
                                (if (entmod newed)
                                    (setq n (1+ n)))))))))
              (setq sub (entnext sub)))
            (if (> n 0)
                (vl-catch-all-apply 'entupd (list ent)))
            n))))

;;; ---------------------------------------------------------------
;;; 流水线材料表（at-stat 可用时调用，否则内置汇总）
;;; ---------------------------------------------------------------

(defun at-material:builtin-bom-group (rowrows / groups row key fields vals
                                      pair grp out c v)
  "内部：无 at-stat 时的内置分组计数汇总（category/name/spec/vendor/unit）。"
  "行 alist 表"
  "(at-material:builtin-bom-group rowrows)"
  (setq fields '("category" "name" "spec" "vendor" "unit")
        groups nil)
  (foreach row rowrows
    (setq key "")
    (foreach c fields
      (setq key (strcat key "\t"
                        (at-material:val-str (at-material:field row c)))))
    (if (setq pair (assoc key groups))
        (setq groups (subst (cons key (1+ (cdr pair))) pair groups))
        (setq groups (append groups (list (cons key 1))))))
  (setq out nil)
  (foreach grp groups
    (setq vals (at-material:split-simple (car grp) "\t"))
    (setq out
          (cons (list (cons "category" (if (nth 0 vals) (nth 0 vals) ""))
                      (cons "name" (if (nth 1 vals) (nth 1 vals) ""))
                      (cons "spec" (if (nth 2 vals) (nth 2 vals) ""))
                      (cons "vendor" (if (nth 3 vals) (nth 3 vals) ""))
                      (cons "unit" (if (nth 4 vals) (nth 4 vals) ""))
                      (cons "数量" (cdr grp)))
                out)))
  (reverse out))

(defun at-material:ai-bom-pipeline (ss catalog / report rowrows pair res)
  "AI 入口：目录检查 + 材料表汇总，返回行 alist 表（category/name/spec/
  vendor/unit/数量）。at-stat 已安装/加载时延迟 require 并调用
  at-stat:group-sum，否则使用内置汇总。失败返回 nil。"
  "行 alist 表或 nil"
  "(at-material:ai-bom-pipeline (ssget '((0 . \"INSERT\"))) catalog)"
  (setq report (at-material:ai-check ss catalog))
  (if (null report)
      nil
      (progn
        (setq rowrows nil)
        (foreach pair (cdr (assoc "hits" report))
          (setq rowrows (cons (cdr pair) rowrows)))
        (setq rowrows (at-material:catalog-normalize (reverse rowrows)))
        (if (null rowrows)
            nil
            (progn
              (if (null at-stat:group-sum)
                  (vl-catch-all-apply 'require (list 'at-stat:*)))
              (if at-stat:group-sum
                  (setq res
                        (at-stat:group-sum
                         rowrows
                         '("category" "name" "spec" "vendor" "unit")
                         '(("数量" . "count"))))
                  (setq res (at-material:builtin-bom-group rowrows)))
              res)))))

;;; ---------------------------------------------------------------
;;; 交互包装 / 菜单
;;; ---------------------------------------------------------------

(defun at-material:load-config-catalog (/ file)
  "内部：按配置（空则提示选择）加载目录。"
  "行 alist 表或 nil"
  "(at-material:load-config-catalog)"
  (setq file (@:get-config '@material:catalog-file))
  (if (or (null file) (= file ""))
      (setq file (getfiled "选择材料设备目录 CSV" "" "csv" 0)))
  (if (and file (/= file ""))
      (at-material:catalog-load file)
      nil))

(defun at-material:catalog-version-show (/ catalog info pair)
  "菜单：加载目录并打印版本/生效日期/来源信息，返回信息 alist。"
  "alist 或 nil"
  "(at-material:catalog-version-show)"
  (setq catalog (at-material:load-config-catalog))
  (setq info (at-material:catalog-version catalog))
  (if info
      (progn
        (princ "\n=== 材料设备目录版本 ===")
        (foreach pair info
          (princ (strcat "\n  " (car pair) ": "
                         (cond ((stringp (cdr pair)) (cdr pair))
                               ((numberp (cdr pair)) (itoa (cdr pair)))
                               (t (vl-princ-to-string (cdr pair)))))))
        info)
      (progn (princ "\nat-material: 未加载目录或目录为空。") nil)))

(defun at-material:auto-fill-interactive (/ catalog ss e row n total)
  "菜单：加载目录并给选中块参照自动填写属性（已有标签），返回修改数。"
  "整数"
  "(at-material:auto-fill-interactive)"
  (setq catalog (at-material:load-config-catalog))
  (if (null catalog)
      (progn (princ "\nat-material: 未加载目录。") 0)
      (progn
        (setq ss (ssget '((0 . "INSERT"))))
        (if (null ss)
            (progn (princ "\nat-material: 未选择块参照。") 0)
            (progn
              (setq total 0)
              (foreach e (at-material:ent-list ss)
                (setq row (at-material:find-row (at-material:ent-text e) catalog))
                (if row
                    (setq total (+ total (at-material:auto-fill e row)))))
              (princ (strcat "\nat-material: 已修改 " (itoa total) " 个属性值。"))
              total)))))

(defun at-material:bom-pipeline-interactive (/ catalog ss rows row)
  "菜单：目录检查 + 流水线汇总材料表并打印，返回行 alist 表。"
  "行 alist 表或 nil"
  "(at-material:bom-pipeline-interactive)"
  (setq catalog (at-material:load-config-catalog))
  (if (null catalog)
      (progn (princ "\nat-material: 未加载目录。") nil)
      (progn
        (setq ss (ssget '((0 . "INSERT"))))
        (if (null ss)
            (progn (princ "\nat-material: 未选择块参照。") nil)
            (progn
              (setq rows (at-material:ai-bom-pipeline ss catalog))
              (if rows
                  (progn
                    (princ "\n=== 流水线材料表 ===")
                    (foreach row rows
                      (princ (strcat "\n  "
                                     (at-material:join
                                      (list (at-material:val-str (at-material:field row "category"))
                                            (at-material:val-str (at-material:field row "name"))
                                            (at-material:val-str (at-material:field row "spec"))
                                            (at-material:val-str (at-material:field row "vendor"))
                                            (at-material:val-str (at-material:field row "unit"))
                                            (at-material:val-str (at-material:field row "数量")))
                                      " | "))))
                    rows)
                  (progn (princ "\nat-material: 没有可汇总的已登记项。") nil)))))))

(princ)
