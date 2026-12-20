;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @图库 (at-library) — 我的图库：元数据目录 / 规格适配筛选 / 三源搜索 / 属性填充
;; 元数据文件：CSV 或 LSP（末表达式返回 alist/list；JSON 可选）。
;; 字段约定（字符串键）：编码/名称/规格/型号/供应商/适配孔径/最小外径/最大外径/
;; 最小线径/最大线径/类别/文件/描述（兼容常见别名）。
;; 所有入口无交互、不弹模态框；失败返回 nil 并 princ。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(vl-load-com)

(@:define-config '@library:catalog-file ""
                 "我的图库元数据文件（CSV/LSP/JSON）；空=不启用元数据。")
(@:define-config '@library:source "local"
                 "三源搜索默认来源：online / local / all（local 含本地文件夹与元数据）。")

(@:add-menu "@图库" "我的图库：元数据搜索" "(at-library:meta-search-cmd)")
(@:add-menu "@图库" "按规格适配筛选" "(at-library:meta-filter-cmd)")

;; ================= 基础工具 =================

(defun at-library:meta-trim (s)
  "内部：去字符串首尾空白，非字符串转字符串后去空白。"
  "字符串"
  "(at-library:meta-trim \"  a \") => \"a\""
  (if (stringp s)
      (vl-string-trim " \t\r\n" s)
      (if (null s) "" (vl-string-trim " \t\r\n" (vl-princ-to-string s)))))

(defun at-library:meta-val (v)
  "内部：元数据值转字符串（nil→空串，数字保留）。"
  "字符串"
  "(at-library:meta-val 3.5) => \"3.5\""
  (cond
   ((null v) "")
   ((stringp v) (at-library:meta-trim v))
   ((numberp v)
    (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
   (t (at-library:meta-trim (vl-princ-to-string v)))))

(defun at-library:meta-opt (opts key default / pair found p)
  "内部：从字符串键 alist opts 大小写不敏感取 key，缺省 default。"
  "值或 default"
  "(at-library:meta-opt opts \"limit\" 30)"
  (if (or (null opts) (not (listp opts)))
      default
      (progn
        (setq found nil p nil)
        (foreach pair opts
          (if (and (null found) (consp pair)
                   (= (strcase (at-library:meta-trim (at-library:meta-val (car pair))))
                      (strcase key)))
              (progn (setq found T) (setq p pair))))
        (if found (cdr p) default))))

(defun at-library:meta-attach (item key val / out replaced pair k)
  "内部：在条目 alist 上设置 key→val（已存在则替换，否则追加）。"
  "新条目 alist"
  "(at-library:meta-attach item \"source\" \"local\")"
  (setq out nil replaced nil k (strcase key))
  (foreach pair (if (listp item) item nil)
    (if (and (not replaced) (consp pair)
             (= (strcase (at-library:meta-val (car pair))) k))
        (progn
          (setq out (cons (cons (car pair) val) out)
                replaced T))
        (setq out (cons pair out))))
  (if replaced
      (reverse out)
      (reverse (cons (cons key val) out))))

;; ================= 字段别名 / 规范化 =================

(defun at-library:meta-aliases nil
  "元数据字段别名表：首项为规范键（中文），其余为可识别列名/英文别名。"
  "((规范键 别名...) ...)"
  "(at-library:meta-aliases)"
  '(("编码" "编码" "编码1" "物料编码" "编号" "code" "id")
    ("名称" "名称" "物料名称" "材料名称" "品名" "name")
    ("规格" "规格" "规格型号" "spec")
    ("型号" "型号" "model")
    ("供应商" "供应商" "厂商" "厂家" "supplier" "vendor")
    ("适配孔径" "适配孔径" "孔径" "hole")
    ("最小外径" "最小外径" "适配最小外径" "min-od" "minod")
    ("最大外径" "最大外径" "适配最大外径" "max-od" "maxod")
    ("最小线径" "最小线径" "适配最小线径" "min-wd" "minwd" "min-w")
    ("最大线径" "最大线径" "适配最大线径" "max-wd" "maxwd" "max-w")
    ("类别" "类别" "分类" "type" "category")
    ("文件" "文件" "file" "dwg" "path")
    ("描述" "描述" "说明" "desc" "description")))

(defun at-library:meta-schema nil
  "元数据规范化字段（规范键）列表。"
  "字符串列表"
  "(at-library:meta-schema)"
  (mapcar 'car (at-library:meta-aliases)))

(defun at-library:meta-canonical (key / k res hit entry nm)
  "把字段名/别名解析为规范键（大小写不敏感）；无法识别返回 nil。"
  "规范键或 nil"
  "(at-library:meta-canonical \"厂商\") => \"供应商\""
  (setq k (strcase (at-library:meta-trim (at-library:meta-val key)))
        res nil hit nil)
  (foreach entry (at-library:meta-aliases)
    (if (null hit)
        (progn
          (foreach nm entry
            (if (and (null hit)
                     (= k (strcase (at-library:meta-trim (at-library:meta-val nm)))))
                (progn (setq hit T) (setq res (car entry))))))))
  res)

(defun at-library:meta-field-direct (row ck / pair pk hit res)
  "内部：按规范键 ck 直接取元数据行值（不做规格/型号互回退）。"
  "值或 nil"
  "(at-library:meta-field-direct row \"名称\")"
  (if (or (null row) (not (listp row)) (null ck))
      nil
      (progn
        (setq hit nil res nil)
        (foreach pair row
          (if (and (null hit) (consp pair))
              (progn
                (setq pk (at-library:meta-canonical (car pair)))
                (if (null pk)
                    (setq pk (strcase (at-library:meta-trim
                                       (at-library:meta-val (car pair)))))
                    (setq pk (strcase pk)))
                (if (= pk (strcase ck))
                    (progn (setq hit T) (setq res (cdr pair)))))))
        (if hit res nil))))

(defun at-library:meta-field (row key / ck v)
  "取元数据行字段值：key 可为规范键/中文列名/别名（大小写不敏感）；
  规格与型号互为回退；找不到返回 nil。"
  "字段值或 nil"
  "(at-library:meta-field row \"规格\") / (at-library:meta-field row \"spec\")"
  (if (or (null row) (null key))
      nil
      (progn
        (setq ck (at-library:meta-canonical key))
        (if (null ck)
            (setq ck (at-library:meta-trim (at-library:meta-val key))))
        (setq v (at-library:meta-field-direct row ck))
        (if (or (null v) (= "" (at-library:meta-val v)))
            (cond
             ((= (strcase ck) (strcase "型号"))
              (setq v (at-library:meta-field-direct row "规格")))
             ((= (strcase ck) (strcase "规格"))
              (setq v (at-library:meta-field-direct row "型号")))))
        v)))

(defun at-library:meta-normalize-row (row / newrow f v pair ck)
  "内部：规范化单行元数据（补齐 schema 字段，未命中空串；未知列保留）。"
  "规范化行 alist"
  "(at-library:meta-normalize-row row)"
  (setq newrow nil)
  (foreach f (at-library:meta-schema)
    (setq v (at-library:meta-val (at-library:meta-field-direct row f)))
    (setq newrow (reverse (cons (cons f v) (reverse newrow)))))
  (foreach pair row
    (if (and (consp pair) (null (at-library:meta-canonical (car pair))))
        (progn
          (setq ck (at-library:meta-trim (at-library:meta-val (car pair))))
          (if (and (/= ck "") (null (assoc ck newrow)))
              (setq newrow
                    (reverse (cons (cons ck (at-library:meta-val (cdr pair)))
                                   (reverse newrow))))))))
  newrow)

;; ================= 文件读取（CSV / TSV / LSP / JSON） =================

(defun at-library:meta-csv-split (line / res cur inq i n c nxt)
  "内部：按逗号拆 CSV 行，支持双引号包裹与 \"\" 转义。"
  "字符串列表"
  "(at-library:meta-csv-split \"a,\\\"b,c\\\"\")"
  (setq res nil cur "" inq nil i 1 n (strlen (if (stringp line) line "")))
  (while (<= i n)
    (setq c (substr line i 1)
          nxt (if (< i n) (substr line (1+ i) 1) ""))
    (cond
     (inq
      (if (= c "\"")
          (if (= nxt "\"")
              (progn (setq cur (strcat cur "\"")) (setq i (1+ i)))
              (setq inq nil))
          (setq cur (strcat cur c))))
     ((= c "\"") (setq inq T))
     ((= c ",") (setq res (cons (at-library:meta-trim cur) res) cur ""))
     (t (setq cur (strcat cur c))))
    (setq i (1+ i)))
  (reverse (cons (at-library:meta-trim cur) res)))

(defun at-library:meta-split-tab (line / res cur i n c)
  "内部：按 Tab 拆分一行。"
  "字符串列表"
  "(at-library:meta-split-tab \"a\\tb\")"
  (setq res nil cur "" i 1 n (strlen (if (stringp line) line "")))
  (while (<= i n)
    (setq c (substr line i 1))
    (if (= c "\t")
        (setq res (cons (at-library:meta-trim cur) res) cur "")
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (reverse (cons (at-library:meta-trim cur) res)))

(defun at-library:meta-delimited-read (file tabp / fp line res first cells)
  "内部：读取 CSV（tabp=nil）或 TSV（tabp=T）为二维表。"
  "二维表或 nil"
  "(at-library:meta-delimited-read file nil)"
  (setq fp (if file (vl-catch-all-apply 'open (list file "r")) nil))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (progn (princ (strcat "\nat-library:meta-load: 无法打开 "
                            (if file file ""))) nil)
      (progn
        (setq res nil first T)
        (while (setq line (read-line fp))
          (if (and first (>= (strlen line) 3)
                   (= 239 (ascii (substr line 1 1))))
              (setq line (substr line 4)))
          (setq first nil)
          (if (/= (at-library:meta-trim line) "")
              (progn
                (setq cells (if tabp
                                (at-library:meta-split-tab line)
                                (at-library:meta-csv-split line)))
                (setq res (cons cells res)))))
        (close fp)
        (if res (reverse res) nil))))

(defun at-library:meta-file-text (file / fp line out)
  "内部：读取文本文件为字符串（去 UTF-8 BOM），失败 nil。"
  "字符串或 nil"
  "(at-library:meta-file-text file)"
  (setq fp (if file (vl-catch-all-apply 'open (list file "r")) nil))
  (if (or (null fp) (vl-catch-all-error-p fp))
      nil
      (progn
        (setq out "")
        (while (setq line (read-line fp))
          (if (and (= out "") (>= (strlen line) 3)
                   (= 239 (ascii (substr line 1 1))))
              (setq line (substr line 4)))
          (setq out (strcat out "\n" line)))
        (close fp)
        out)))

(defun at-library:meta-read-lisp (path / res txt)
  "内部：读取 LSP 元数据文件（load 取末表达式值，失败回退读首个表达式）。"
  "list 或 nil"
  "(at-library:meta-read-lisp path)"
  (setq res (vl-catch-all-apply 'load (list path)))
  (if (or (null res) (vl-catch-all-error-p res) (not (listp res)))
      (progn
        (setq txt (at-library:meta-file-text path))
        (if txt
            (progn
              (setq res (vl-catch-all-apply 'read (list txt)))
              (if (or (null res) (vl-catch-all-error-p res))
                  nil
                  (progn
                    (if (and (listp res) (= (car res) 'quote))
                        (setq res (cadr res)))
                    res)))
            nil))
      res))

(defun at-library:meta-read-json (path / txt res)
  "内部：读取 JSON 元数据文件（依赖 lib json:parse，失败 nil）。"
  "list 或 nil"
  "(at-library:meta-read-json path)"
  (if (null json:parse)
      (vl-catch-all-apply 'require (list 'json:*)))
  (if (null json:parse)
      (progn (princ "\nat-library:meta-load: 缺少 json:parse，无法读取 JSON。") nil)
      (progn
        (setq txt (at-library:meta-file-text path))
        (if (null txt)
            nil
            (progn
              (setq res (vl-catch-all-apply 'json:parse (list txt)))
              (if (or (null res) (vl-catch-all-error-p res)) nil res))))))

(defun at-library:meta-ext (file / e)
  "内部：取大写扩展名（不含点），无扩展名返回空串。"
  "字符串"
  "(at-library:meta-ext \"a.CSV\") => \"CSV\""
  (setq e (if (stringp file) (vl-filename-extension file) nil))
  (if (and e (> (strlen e) 1)) (strcase (substr e 2)) ""))

(defun at-library:meta-row-empty-p (row / empty)
  "内部：一行是否全为空。"
  "T / nil"
  "(at-library:meta-row-empty-p '(\"\" \"\"))"
  (setq empty T)
  (foreach c row
    (if (/= "" (at-library:meta-trim (at-library:meta-val c)))
        (setq empty nil)))
  (if empty T nil))

(defun at-library:meta-normalize-data (data / rows first row headers cells raw out i)
  "内部：把 LSP/JSON/二维表数据规范化为元数据行 alist 表。"
  "行 alist 表或 nil"
  "(at-library:meta-normalize-data data)"
  (cond
   ((or (null data) (not (listp data))) nil)
   ;; 行 alist 列表：首元素本身是 alist（其首项是 cons 键值对）
   ((and (listp (car data)) (consp (car (car data))))
    (setq out nil)
    (foreach row data
      (if (and row (listp row))
          (setq out (cons (at-library:meta-normalize-row row) out))))
    (reverse out))
   ;; 单行 alist（点对）：首元素是 (键 . 值) 且值非列表
   ((and (consp (car data))
         (stringp (car (car data)))
         (not (listp (cdr (car data)))))
    (list (at-library:meta-normalize-row data)))
   ;; 二维表：首行表头
   ((and (listp (car data)) (vl-list-length (car data)))
    (setq first (car data)
          headers (mapcar 'at-library:meta-val first)
          out nil)
    (foreach cells (cdr data)
      (if (and (listp cells) (not (at-library:meta-row-empty-p cells)))
          (progn
            (setq raw nil i 0)
            (foreach h headers
              (if (/= h "")
                  (setq raw (cons (cons h (if (nth i cells) (nth i cells) ""))
                                  raw)))
              (setq i (1+ i)))
            (if raw
                (setq out (cons (at-library:meta-normalize-row (reverse raw))
                                out))))))
    (reverse out))
   (t nil)))

(defun at-library:meta-load (file / cfg path ext res data)
  "读取元数据文件（CSV / TSV / LSP / JSON），返回规范化行 alist 表。
  file 为空/nil 时读取配置 @library:catalog-file；文件不存在或不支持返回 nil。"
  "行 alist 表或 nil"
  "(at-library:meta-load \"d:/my-library.csv\")"
  (if (or (null file)
          (= (at-library:meta-trim (if (stringp file) file "")) ""))
      (setq file (@:get-config '@library:catalog-file)))
  (if (or (null file)
          (= (at-library:meta-trim (if (stringp file) file "")) ""))
      (progn (princ "\nat-library:meta-load: 未配置 @library:catalog-file") nil)
      (progn
        (setq path (findfile file))
        (if (null path)
            (progn
              (princ (strcat "\nat-library:meta-load: 文件不存在 " file))
              nil)
            (progn
              (setq ext (at-library:meta-ext path))
              (cond
               ((or (= ext "CSV") (= ext "TXT"))
                (setq data (at-library:meta-delimited-read path nil)))
               ((= ext "TSV")
                (setq data (at-library:meta-delimited-read path T)))
               ((or (= ext "LSP") (= ext "L") (= ext "PRJ"))
                (setq data (at-library:meta-read-lisp path)))
               ((= ext "JSON")
                (setq data (at-library:meta-read-json path)))
               (t
                (setq data (at-library:meta-delimited-read path nil))))
              (if data
                  (setq res (at-library:meta-normalize-data data))
                  nil)
              res)))))

;; ================= 匹配评分 / 适配过滤 =================

(defun at-library:meta-num (v / s n i ch ok r)
  "内部：数值化（numberp 或数字字符串），失败 nil。"
  "实数或 nil"
  "(at-library:meta-num \"3.5\") => 3.5"
  (cond
   ((numberp v) (float v))
   ((not (stringp v)) nil)
   (t
    (setq s (at-library:meta-trim v) n (strlen s))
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
                (if (and r (not (vl-catch-all-error-p r)) (numberp r)) r nil))
              nil))))))

(defun at-library:meta-split-ws (s / res cur i n ch)
  "内部：按空白拆成词列表（去空项）。"
  "字符串列表"
  "(at-library:meta-split-ws \"a  b\") => (\"a\" \"b\")"
  (setq res nil cur "" i 1 n (strlen (if (stringp s) s "")))
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
     ((or (= ch " ") (= ch "\t") (= ch "\r") (= ch "\n"))
      (if (/= cur "") (setq res (cons cur res)))
      (setq cur ""))
     (t (setq cur (strcat cur ch))))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (cons cur res)))
  (reverse res))

(defun at-library:meta-score-one (row q / score fw f v add)
  "内部：单个查询词的匹配分。"
  "实数"
  "(at-library:meta-score-one row \"门\")"
  (setq score 0.0)
  (foreach fw '(("编码" . 100) ("名称" . 90) ("规格" . 60) ("型号" . 60)
                ("类别" . 40) ("文件" . 30) ("供应商" . 20) ("描述" . 20))
    (setq f (car fw)
          v (strcase (at-library:meta-trim
                      (at-library:meta-val (at-library:meta-field-direct row f)))))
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
  score)

(defun at-library:meta-score (row query / q sc toks total ok tk one)
  "元数据行与查询文本匹配分（0=不匹配）；支持多词（空格分隔，全部命中）。"
  "实数（0 表示不匹配）"
  "(at-library:meta-score row \"门 双开\")"
  (setq q (strcase (at-library:meta-trim (at-library:meta-val query))))
  (if (= q "")
      0
      (progn
        (setq sc (at-library:meta-score-one row q))
        (if (> sc 0)
            sc
            (progn
              (setq toks (at-library:meta-split-ws q))
              (if (<= (length toks) 1)
                  0
                  (progn
                    (setq total 0.0 ok T)
                    (foreach tk toks
                      (if ok
                          (progn
                            (setq one (at-library:meta-score-one row tk))
                            (if (> one 0)
                                (setq total (+ total one))
                                (setq ok nil)))))
                    (if ok total 0))))))))

(defun at-library:meta-range-ok (row mink maxk val / mn mx ok)
  "内部：检查数值 val 是否落在行 min/max 范围内（缺失字段不限制）。"
  "T / nil"
  "(at-library:meta-range-ok row \"最小线径\" \"最大线径\" 3.0)"
  (if (null val)
      nil
      (progn
        (setq mn (at-library:meta-num (at-library:meta-field row mink))
              mx (at-library:meta-num (at-library:meta-field row maxk))
              ok T)
        (if (and mn (< val mn)) (setq ok nil))
        (if (and mx (> val mx)) (setq ok nil))
        (if ok T nil))))

(defun at-library:meta-opts-ok-p (row opts / ok pair k v qn rs fn)
  "内部：元数据行是否满足筛选 opts（w/hole/od/type 等）。"
  "T / nil"
  "(at-library:meta-opts-ok-p row '((\"hole\" . 5.0)))"
  (if (or (null row) (null opts) (not (listp opts)))
      T
      (progn
        (setq ok T)
        (foreach pair opts
          (if (and ok (consp pair))
              (progn
                (setq k (strcase (at-library:meta-trim (at-library:meta-val (car pair))))
                      v (cdr pair)
                      qn (at-library:meta-num v))
                (cond
                  ((member k '("W" "WD" "线径"))
                   (if (and qn
                            (not (at-library:meta-range-ok row "最小线径" "最大线径" qn)))
                       (setq ok nil)))
                  ((member k '("OD" "外径"))
                   (if (and qn
                            (not (at-library:meta-range-ok row "最小外径" "最大外径" qn)))
                       (setq ok nil)))
                  ((member k '("HOLE" "孔径"))
                   (setq rs (at-library:meta-field row "适配孔径"))
                   (if (and rs (/= "" (at-library:meta-val rs)))
                       (progn
                         (setq fn (at-library:meta-num rs))
                         (if (and fn qn)
                             (if (not (equal fn qn 1e-6)) (setq ok nil))
                             (if (not (vl-string-search
                                       (strcase (at-library:meta-val v))
                                       (strcase (at-library:meta-val rs))))
                                 (setq ok nil))))))
                  ((member k '("LIMIT" "SOURCE" "META" "META-FILE" "ROOTS"))
                   nil)
                  (t
                   (setq rs (at-library:meta-field row (car pair)))
                   (if (or (null rs) (= "" (at-library:meta-val rs)))
                       (setq ok nil)
                       (progn
                         (setq fn (at-library:meta-num rs))
                         (if (and fn qn)
                             (if (not (equal fn qn 1e-6)) (setq ok nil))
                             (if (not (vl-string-search
                                       (strcase (at-library:meta-val v))
                                       (strcase (at-library:meta-val rs))))
                                 (setq ok nil))))))))))
        (if ok T nil)))

(defun at-library:meta-sort-hits (hits / out newout h ex placed)
  "内部：按 (score . row) 分数降序稳定排序。"
  "列表"
  "(at-library:meta-sort-hits hits)"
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

(defun at-library:meta-has-filters-p (opts / pair k hit)
  "内部：opts 是否包含除控制键外的过滤条件。"
  "T / nil"
  "(at-library:meta-has-filters-p '((\"w\" . 3.0))) => T"
  (setq hit nil)
  (if (and opts (listp opts))
      (foreach pair opts
        (if (and (not hit) (consp pair))
            (progn
              (setq k (strcase (at-library:meta-trim
                                (at-library:meta-val (car pair)))))
              (if (not (member k '("LIMIT" "SOURCE" "META" "META-FILE" "ROOTS")))
                  (setq hit T))))))
  (if hit T nil))

(defun at-library:meta-search (meta query opts / row sc hits res item limit emptyq)
  "按关键字 + 规格/适配范围过滤元数据，返回匹配行 alist 表（按匹配分降序，
  编码/名称前缀优先）。opts 支持 ((\"w\" . 数值) (\"hole\" . 数值)
  (\"type\" . \"连接器\") (\"limit\" . n) ...)；无匹配返回 nil。"
  "元数据行 alist 表或 nil"
  "(at-library:meta-search meta \"门\" '((\"w\" . 3.0)))"
  (if (or (null meta) (not (listp meta)))
      nil
      (progn
        (setq emptyq (or (null query)
                         (= "" (at-library:meta-trim
                                (at-library:meta-val query)))))
        (setq hits nil)
        (foreach row meta
          (if (at-library:meta-opts-ok-p row opts)
              (progn
                (setq sc (if emptyq 0.0 (at-library:meta-score row query)))
                (if (or emptyq (> sc 0))
                    (setq hits (cons (cons sc row) hits))))))
        (setq hits (at-library:meta-sort-hits (reverse hits)))
        (foreach item hits
          (setq res (cons (cdr item) res)))
        (setq res (reverse res))
        (setq limit (at-library:meta-opt opts "limit" nil))
        (if (and (numberp limit) (> limit 0))
            (at-library:local-take res (fix limit))
            res))))

;; ================= 元数据与本地条目关联 =================

(defun at-library:meta-from-opts (opts / m file)
  "内部：从 opts（meta/meta-file）或配置加载元数据列表。"
  "元数据行表或 nil"
  "(at-library:meta-from-opts nil)"
  (setq m (at-library:meta-opt opts "meta" nil))
  (if (and m (listp m))
      m
      (progn
        (setq file (at-library:meta-opt opts "meta-file" nil))
        (if (or (null file) (= (at-library:meta-trim
                                (at-library:meta-val file)) ""))
            (setq file (@:get-config '@library:catalog-file)))
        (if (and file (stringp file)
                 (/= (at-library:meta-trim file) ""))
            (at-library:meta-load file)
            nil))))

(defun at-library:meta-path-base (path / p)
  "内部：取路径文件名主干（统一斜杠，无扩展名）。"
  "字符串"
  "(at-library:meta-path-base \"D:/lib/门/双开门.dwg\") => \"双开门\""
  (setq p (at-library:meta-trim (at-library:meta-val path)))
  (if (= p "")
      ""
      (vl-filename-base (vl-string-translate "\\" "/" p))))

(defun at-library:meta-row-matches-item-p (row item / mf ibase iname iid irel
                                           mpath ipath)
  "内部：元数据行是否对应当地条目 item（按文件路径/文件名/编码/名称）。"
  "T / nil"
  "(at-library:meta-row-matches-item-p row item)"
  (setq mf (at-library:meta-val (at-library:meta-field row "文件"))
        iname (at-library:meta-val (cdr (assoc "name" item)))
        iid (at-library:meta-val (cdr (assoc "id" item)))
        irel (at-library:meta-val (cdr (assoc "rel" item)))
        ibase (at-library:meta-path-base (cdr (assoc "file" item))))
  (cond
   ((and (/= mf "") (/= ibase ""))
    (setq mpath (strcase (vl-string-translate "\\" "/" mf))
          ipath (strcase (vl-string-translate
                          "\\" "/" (at-library:meta-val (cdr (assoc "file" item))))))
    (if (or (= mpath ipath)
            (= (strcase (at-library:meta-path-base mf)) (strcase ibase))
            (= (strcase (at-library:meta-path-base mf)) (strcase iname))
            (and (/= irel "")
                 (= (strcase (at-library:meta-path-base mf))
                    (strcase (at-library:meta-path-base irel)))))
        T
        nil))
   ((and (/= mf "") (= ibase ""))
    (if (= (strcase mf) (strcase iid)) T nil))
   (t
    (cond
     ((and (/= iname "") (= (strcase (at-library:meta-val
                                      (at-library:meta-field row "名称")))
                            (strcase iname)))
      T)
     ((and (/= iid "") (= (strcase (at-library:meta-val
                                    (at-library:meta-field row "编码")))
                          (strcase iid)))
      T)
     (t nil)))))

(defun at-library:meta-find-for-item (meta item / hit row)
  "内部：在元数据表中找与本地条目 item 对应的行。"
  "元数据行或 nil"
  "(at-library:meta-find-for-item meta item)"
  (setq hit nil)
  (foreach row meta
    (if (and (null hit) (at-library:meta-row-matches-item-p row item))
        (setq hit row)))
  hit)

(defun at-library:ai-local-search-filter (kw limit roots opts / roots2 loc meta
                                          item metarow sc filters res metarow0)
  "AI 调用入口：在 local-search-multi 结果上叠加元数据匹配/过滤。
  kw/limit/roots 同 ai-local-search；opts 支持 w/hole/od/type 及
  \"meta\"（元数据表）/\"meta-file\"。返回条目表（保留原结构并附 \"meta\"
  与 \"score\"）；元数据不可用时返回原结果。"
  "条目表或 nil"
  "(at-library:ai-local-search-filter \"门\" 10 nil '((\"w\" . 3.0)))"
  (setq roots2 (at-library:local-norm-roots roots))
  (setq loc (if (cdr roots2)
                (at-library:local-search-multi kw limit roots2)
                (if roots2 (at-library:local-search kw limit (car roots2)) nil)))
  (if (null loc)
      nil
      (progn
        (setq meta (at-library:meta-from-opts opts))
        (if (null meta)
            loc
            (progn
              (setq filters (at-library:meta-has-filters-p opts)
                    res nil)
              (foreach item loc
                (setq metarow (at-library:meta-find-for-item meta item)
                      item (if metarow
                               (at-library:meta-attach
                                (at-library:meta-attach item "meta" metarow)
                                "score"
                                (if kw
                                    (at-library:meta-score metarow kw)
                                    0.0))
                               item))
                (if filters
                    (if (and metarow (at-library:meta-opts-ok-p metarow opts))
                        (setq res (cons item res)))
                    (setq res (cons item res))))
              (reverse res)))))))

;; ================= 插入 + 自动属性填充 =================

(defun at-library:meta-attr-value (row tag / ck v)
  "内部：按块属性标签 tag 从元数据行取值（空返回 nil）。"
  "字符串或 nil"
  "(at-library:meta-attr-value row \"编码\")"
  (setq ck (at-library:meta-canonical tag))
  (if (null ck)
      nil
      (progn
        (setq v (at-library:meta-field row ck))
        (if (and v (/= "" (at-library:meta-val v)))
            (at-library:meta-val v)
            nil))))

(defun at-library:meta-fill-attribs (ref row / n sub ed tag val cur newed)
  "内部：把元数据行写入块参照 ref 的已有属性标签（不新增属性定义）。"
  "修改个数"
  "(at-library:meta-fill-attribs ref row)"
  (setq n 0 sub (entnext ref))
  (while (and sub
              (setq ed (entget sub))
              (/= "SEQEND" (cdr (assoc 0 ed))))
    (if (= "ATTRIB" (cdr (assoc 0 ed)))
        (progn
          (setq tag (cdr (assoc 2 ed))
                val (if tag (at-library:meta-attr-value row tag) nil))
          (if val
              (progn
                (setq cur (cdr (assoc 1 ed)))
                (if (/= cur val)
                    (progn
                      (setq newed
                            (if (assoc 1 ed)
                                (subst (cons 1 val) (assoc 1 ed) ed)
                                (append ed (list (cons 1 val)))))
                      (if (entmod newed) (setq n (1+ n)))))))))
    (setq sub (entnext sub)))
  (if (> n 0) (vl-catch-all-apply 'entupd (list ref)))
  n)

(defun at-library:meta-row-p (x)
  "内部：判断 x 是否为单个元数据行 alist（而非行表）。"
  "T / nil"
  "(at-library:meta-row-p '((\"编码\" . \"A\")))"
  (if (or (null x) (not (listp x)) (null (car x)))
      nil
      (if (and (consp (car x)) (consp (car (car x))))
          ;; 首元素为 alist → 是行表
          nil
          T)))

(defun at-library:meta-resolve-row (meta-or-row file kw / row hit pair)
  "内部：从单行或行表中解析出与 file/kw 对应的元数据行。"
  "元数据行或 nil"
  "(at-library:meta-resolve-row meta row file kw)"
  (if (or (null meta-or-row) (not (listp meta-or-row)))
      nil
      (if (at-library:meta-row-p meta-or-row)
          meta-or-row
          (progn
            (setq hit nil)
            (if file
                (foreach row meta-or-row
                  (if (and (null hit)
                           (at-library:meta-row-matches-item-p
                            row (list (cons "file" file)) ))
                      (setq hit row))))
            (if (and (null hit) kw (stringp kw))
                (foreach row meta-or-row
                  (if (and (null hit) (> (at-library:meta-score row kw) 0))
                      (setq hit row))))
            (if (and (null hit) (= (length meta-or-row) 1))
                (setq hit (car meta-or-row)))
            hit))))

(defun at-library:insert-with-attrs (file pt meta-or-row / ref row changed)
  "插入本地 dwg 到 pt，若块参照有属性则按元数据行/元数据表补全同名/别名
  属性标签（只改已有属性标签，不新增定义）。返回 (ename . 修改个数)；
  文件不存在或插入失败返回 nil。"
  "(ename . 修改个数) 或 nil"
  "(at-library:insert-with-attrs \"D:/lib/门/双开门.dwg\" '(0 0) row)"
  (if (or (null file) (null pt) (null (findfile file)))
      (progn
        (princ (strcat "at-library:insert-with-attrs 找不到文件: "
                       (at-library:meta-val file)))
        nil)
      (progn
        (setq ref (at-library:local-insert-file file pt 1.0 0.0))
        (if (null ref)
            nil
            (progn
              (setq row (at-library:meta-resolve-row meta-or-row file nil))
              (setq changed
                    (if row (at-library:meta-fill-attribs ref row) 0))
              (if (> changed 0)
                  (princ (strcat "\nat-library:insert-with-attrs: 已填写 "
                                 (itoa changed) " 个属性。")))
              (cons ref changed))))))

(defun at-library:ai-insert-with-attrs (kw pt roots meta / file roots2 rows item
                                        orig-file row res)
  "AI 调用入口：按名称/路径插入本地图库 dwg 并按元数据填写已有属性。
  kw: 关键字或 dwg 全路径；pt: 插入点；roots: 根目录（nil=配置）；
  meta: 元数据行、元数据表或 nil（nil 时读配置 @library:catalog-file）。
  返回 (ename . 修改个数)，失败返回 nil。"
  "(ename . 修改个数) 或 nil"
  "(at-library:ai-insert-with-attrs \"双开门\" '(0 0) nil nil)"
  (setq file (if (and kw (stringp kw) (findfile kw)) (findfile kw) nil))
  (if (null file)
      (progn
        (setq roots2 (at-library:local-norm-roots roots))
        (setq rows (if (cdr roots2)
                       (at-library:local-search-multi kw 1 roots2)
                       (if roots2
                           (at-library:local-search kw 1 (car roots2))
                           nil)))
        (if rows (setq file (cdr (assoc "file" (car rows)))))))
  (if (null file)
      (progn
        (princ (strcat "at-library:ai-insert-with-attrs 没有匹配: "
                       (at-library:meta-val kw)))
        nil)
      (progn
        (if (null meta)
            (setq meta (at-library:meta-from-opts nil)))
        (setq row (if meta
                      (at-library:meta-resolve-row meta file kw)
                      nil))
        (setq res (at-library:insert-with-attrs file pt row))
        (if res
            res
            nil))))

;; ================= 三源搜索 =================

(defun at-library:meta-to-item (row / item code name mfile)
  "内部：元数据行转统一搜索条目（附 source=meta 与 id/name/file 兼容键）。"
  "条目 alist"
  "(at-library:meta-to-item row)"
  (setq code (at-library:meta-val (at-library:meta-field row "编码"))
        name (at-library:meta-val (at-library:meta-field row "名称"))
        mfile (at-library:meta-val (at-library:meta-field row "文件"))
        item (at-library:meta-attach row "source" "meta"))
  (if (and (/= code "") (null (assoc "id" item)))
      (setq item (at-library:meta-attach item "id" code)))
  (if (and (/= name "") (null (assoc "name" item)))
      (setq item (at-library:meta-attach item "name" name)))
  (if (and (/= mfile "") (null (assoc "file" item)))
      (setq item (at-library:meta-attach item "file" mfile)))
  item)

(defun at-library:ai-search-all (kw limit roots opts / src lim items
                                 loc row meta mrows ores it)
  "AI 调用入口：三源（本地文件夹 / 元数据目录 / 在线图库）统一搜索。
  返回合并条目列表，每条附 \"source\" 字段（local / meta / online）。
  kw: 关键字；limit: 最多返回条数（缺省 30）；roots: 本地根目录；
  opts 支持 source=online|local|all|meta（缺省读配置 @library:source）、
  meta/meta-file、w/hole/od/type 等过滤；在线失败自动降级为本地结果。"
  "合并条目列表或 nil"
  "(at-library:ai-search-all \"门\" 10 nil '((\"source\" . \"all\")))"
  (if (null kw) (setq kw ""))
  (setq src (at-library:meta-opt opts "source" nil))
  (if (or (null src) (= "" (at-library:meta-trim (at-library:meta-val src))))
      (setq src (@:get-config '@library:source)))
  (if (or (null src) (not (stringp src)) (= "" (at-library:meta-trim src)))
      (setq src "local"))
  (setq src (strcase (at-library:meta-trim src))
        lim (at-library:meta-opt opts "limit" limit))
  (if (or (null lim) (not (numberp lim)) (<= lim 0)) (setq lim 30))
  (setq items nil)
  ;; 1) 本地文件夹
  (if (member src '("LOCAL" "ALL"))
      (progn
        (setq loc (at-library:ai-local-search kw lim roots))
        (foreach it loc
          (setq items
                (append items
                        (list (at-library:meta-attach it "source" "local")))))))
  ;; 2) 元数据目录（local 模式也包含我的图库）
  (if (member src '("LOCAL" "ALL" "META"))
      (progn
        (setq meta (at-library:meta-from-opts opts))
        (if meta
            (progn
              (setq mrows (at-library:meta-search meta kw opts))
              (foreach row mrows
                (setq items
                      (append items
                              (list (at-library:meta-to-item row)))))))))
  ;; 3) 在线图库（lazy，失败降级）
  (if (member src '("ONLINE" "ALL"))
      (progn
        (if (null library:search)
            (vl-catch-all-apply 'require (list 'library:*)))
        (if (null library:search)
            (princ "\nat-library:ai-search-all: 在线图库未加载，已降级为本地结果。")
            (progn
              (setq ores (vl-catch-all-apply 'library:search
                                             (list kw lim nil)))
              (if (or (null ores) (vl-catch-all-error-p ores))
                  (progn
                    (princ (strcat "\nat-library:ai-search-all: 在线图库不可用"
                                   (if (vl-catch-all-error-p ores)
                                       (strcat "（"
                                               (vl-catch-all-error-message ores)
                                               "）")
                                       "")
                                   "，已降级为本地结果。"))
                    nil)
                  (foreach it ores
                    (setq items
                          (append items
                                  (list (at-library:meta-attach
                                         it "source" "online"))))))))))
  (if items
      (at-library:local-take items (fix lim))
      nil))

;; ================= 菜单交互入口 =================

(defun at-library:meta-search-cmd (/ file meta kw rows i row)
  "菜单：选择/读取元数据文件，按关键字搜索并打印结果。"
  "元数据行表或 nil"
  "(at-library:meta-search-cmd)"
  (setq file (@:get-config '@library:catalog-file))
  (if (or (null file) (= (at-library:meta-trim file) ""))
      (setq file (getfiled "选择我的图库元数据文件"
                           "" "csv;lsp;json" 0)))
  (setq meta (if file (at-library:meta-load file) nil))
  (if (null meta)
      (progn (princ "\nat-library: 未加载元数据。") nil)
      (progn
        (setq kw (getstring T "\n关键字（空=全部）: "))
        (setq rows (at-library:meta-search meta kw nil))
        (if rows
            (progn
              (setq i 0)
              (foreach row rows
                (setq i (1+ i))
                (princ (strcat "\n  " (itoa i) ". "
                               (at-library:meta-val (at-library:meta-field row "编码"))
                               " | "
                               (at-library:meta-val (at-library:meta-field row "名称"))
                               " | "
                               (at-library:meta-val (at-library:meta-field row "规格"))
                               " | "
                               (at-library:meta-val (at-library:meta-field row "文件")))))
              (princ (strcat "\n共 " (itoa (length rows)) " 条"))
              rows)
            (progn (princ "\n没有匹配的条目。") nil)))))

(defun at-library:meta-filter-cmd (/ file meta sw sh st opts rows i row)
  "菜单：按规格适配筛选元数据（输入线径/孔径/类别可选）。"
  "元数据行表或 nil"
  "(at-library:meta-filter-cmd)"
  (setq file (@:get-config '@library:catalog-file))
  (if (or (null file) (= (at-library:meta-trim file) ""))
      (setq file (getfiled "选择我的图库元数据文件"
                           "" "csv;lsp;json" 0)))
  (setq meta (if file (at-library:meta-load file) nil))
  (if (null meta)
      (progn (princ "\nat-library: 未加载元数据。") nil)
      (progn
        (setq sw (getstring T "\n线径 w（空=不限）: ")
              sh (getstring T "\n孔径 hole（空=不限）: ")
              st (getstring T "\n类别 type（空=不限）: ")
              opts nil)
        (if (/= (at-library:meta-trim sw) "")
            (setq opts (cons (cons "w" (atof sw)) opts)))
        (if (/= (at-library:meta-trim sh) "")
            (setq opts (cons (cons "hole" (atof sh)) opts)))
        (if (/= (at-library:meta-trim st) "")
            (setq opts (cons (cons "type" st) opts)))
        (setq rows (at-library:meta-search meta "" (reverse opts)))
        (if rows
            (progn
              (setq i 0)
              (foreach row rows
                (setq i (1+ i))
                (princ (strcat "\n  " (itoa i) ". "
                               (at-library:meta-val (at-library:meta-field row "编码"))
                               " | "
                               (at-library:meta-val (at-library:meta-field row "名称"))
                               " | "
                               (at-library:meta-val (at-library:meta-field row "规格")))))
              (princ (strcat "\n共 " (itoa (length rows)) " 条"))
              rows)
            (progn (princ "\n没有符合条件的条目。") nil)))))

(princ)
