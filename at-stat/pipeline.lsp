;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat/pipeline.lsp — 数据整理流水线
;; 行数据统一约定：行 = 字符串键 alist，如 (("名称" . "A") ("数量" . "2"))。
;; 提供无交互纯函数：字段规范化、二维表互转、过滤/排除、分组汇总、合并、
;; 排序、流水线执行；以及剪贴板 TSV 读取/校验/绘制表格（复用 excel-draw）。
;; 查询/筛选大小写不敏感；规则、阶段、选项全部使用字符串键 alist。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@stat:field-map-default ""
                 "数据流水线字段别名映射：空=内置默认；可填 LISP 文件路径或映射表 (((标准字段 别名...)...))。")

(@:add-menus
 '(("数据流水线"
    ("剪贴板转表格" "(at-stat:clipboard2table nil nil)")
    ("示例分组统计" "(at-stat:demo-group)"))))

;; ================= 通用辅助 =================

(defun at-stat:pipe-key-str (k)
  "键转字符串（字符串原样，符号取名称，其他 prin1 化）。"
  "字符串"
  "(at-stat:pipe-key-str \"编码\") => \"编码\""
  (cond
   ((null k) "")
   ((stringp k) k)
   ((symbolp k) (vl-symbol-name k))
   (t (vl-princ-to-string k))))

(defun at-stat:pipe-cell-str (v)
  "单元格值转字符串（nil→空串，数字不带多余小数）。"
  "字符串"
  "(at-stat:pipe-cell-str 3.0) => \"3\""
  (cond
   ((null v) "")
   ((stringp v) v)
   ((numberp v)
    (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
   (t (vl-princ-to-string v))))

(defun at-stat:pipe-split (s sep / res cur i n ch)
  "按单字符 sep 拆分字符串（保留空段；s 为 nil 时返回 nil）。"
  "字符串列表"
  "(at-stat:pipe-split \"a,b\" \",\") => (\"a\" \"b\")"
  (if (null s)
      nil
      (progn
        (setq res nil cur "" i 1 n (strlen s))
        (while (<= i n)
          (setq ch (substr s i 1))
          (if (= ch sep)
              (setq res (cons cur res) cur "")
              (setq cur (strcat cur ch)))
          (setq i (1+ i)))
        (reverse (cons cur res)))))

(defun at-stat:pipe-split-lines (s / res cur i n ch)
  "按换行拆分字符串（兼容 \\r\\n / \\r / \\n）。"
  "字符串列表"
  "(at-stat:pipe-split-lines \"a\\r\\nb\") => (\"a\" \"b\")"
  (if (null s)
      nil
      (progn
        (setq res nil cur "" i 1 n (strlen s))
        (while (<= i n)
          (setq ch (substr s i 1))
          (cond
           ((= ch "\n") (setq res (cons cur res) cur ""))
           ((= ch "\r") nil)
           (t (setq cur (strcat cur ch))))
          (setq i (1+ i)))
        (reverse (cons cur res)))))

(defun at-stat:pipe-row-empty-p (row / empty)
  "二维表的一行是否全为空（nil 或空串）。"
  "T / nil"
  "(at-stat:pipe-row-empty-p '(\"\" \"\")) => T"
  (setq empty T)
  (foreach c row
    (if (/= "" (at-stat:trim (at-stat:pipe-cell-str c)))
        (setq empty nil)))
  (if empty T nil))

(defun at-stat:pipe-numish-p (x / s n i ch ok v digit dot exp expdigit)
  "值是否可作数值比较（numberp 或形如数字的字符串）。"
  "T / nil"
  "(at-stat:pipe-numish-p \" -3.5 \") => T"
  (cond
   ((numberp x) T)
   ((not (stringp x)) nil)
   (t
    (setq s (at-stat:trim x) n (strlen s))
    (if (= n 0)
        nil
        (progn
          (setq i 1 ok T digit nil dot nil exp nil expdigit nil)
          (while (and ok (<= i n))
            (setq ch (substr s i 1))
            (cond
             ((and (>= (ascii ch) 48) (<= (ascii ch) 57))
              (setq digit T)
              (if exp (setq expdigit T)))
             ((= ch ".")
              (if (or dot exp) (setq ok nil) (setq dot T)))
             ((and (or (= ch "-") (= ch "+")) (= i 1)) nil)
             ((and (or (= ch "-") (= ch "+"))
                   (> i 1)
                   (member (substr s (1- i) 1) '("e" "E"))) nil)
             ((and (or (= ch "e") (= ch "E")) digit (null exp))
              (setq exp T))
             (t (setq ok nil)))
            (setq i (1+ i)))
          (if (and ok digit (or (null exp) expdigit))
              (progn
                (setq v (vl-catch-all-apply 'atof (list s)))
                (if (and v (not (vl-catch-all-error-p v)) (numberp v)) T nil))
              nil))))))

(defun at-stat:pipe-num (x)
  "数值化（可数值字符串用 atof，其余返回 nil）。"
  "实数或 nil"
  "(at-stat:pipe-num \"2.5\") => 2.5"
  (cond
   ((numberp x) (float x))
   ((at-stat:pipe-numish-p x) (atof (at-stat:trim x)))
   (t nil)))

;; ================= 字段读写 =================

(defun at-stat:get-field (row field default / f hit v pair)
  "取行字段值（大小写不敏感）；未找到或值为 nil 返回 default。
  row: 字符串键 alist；field: 字段名；default: 缺省值。"
  "字段值或 default"
  "(at-stat:get-field '((\"名称\" . \"A\")) \"名称\" \"-\") => \"A\""
  (if (or (null row) (not (listp row)))
      default
      (progn
        (setq f (at-stat:pipe-key-str field) hit nil v nil)
        (foreach pair row
          (if (and (not hit) (consp pair)
                   (= (strcase (at-stat:pipe-key-str (car pair)))
                      (strcase f)))
              (progn (setq hit T) (setq v (cdr pair)))))
        (if (and hit (not (null v))) v default))))

(defun at-stat:set-field (row field val / f res replaced pair)
  "设置行字段（函数式，返回新 alist；已有键原样替换值，否则追加到末尾）。
  row 为 nil 时新建单字段行。"
  "新行 alist"
  "(at-stat:set-field '((\"名称\" . \"A\")) \"数量\" 2)"
  (setq f (at-stat:pipe-key-str field) res nil replaced nil)
  (if (or (null row) (not (listp row)))
      (list (cons f val))
      (progn
        (foreach pair row
          (if (and (not replaced) (consp pair)
                   (= (strcase (at-stat:pipe-key-str (car pair)))
                      (strcase f)))
              (progn
                (setq res
                      (cons (cons (at-stat:pipe-key-str (car pair)) val) res))
                (setq replaced T))
              (setq res (cons pair res))))
        (if replaced
            (reverse res)
            (reverse (cons (cons f val) res))))))

;; ================= 字段映射与规范化 =================

(defun at-stat:default-field-map nil
  "内置默认字段别名表（标准字段 + 别名）。"
  "映射表 list"
  "(at-stat:default-field-map)"
  '(("编码" "编码1" "物料编码" "材料编码" "编号" "code")
    ("名称" "物料名称" "材料名称" "品名" "name")
    ("数量" "用量" "数目" "qty" "quantity" "count")
    ("单位" "计量单位" "unit")
    ("规格" "规格型号" "型号" "spec" "model")
    ("供应商" "厂商" "厂家" "供应商名称" "supplier" "vendor")
    ("备注" "说明" "备注说明" "remark" "note")))

(defun at-stat:pipe-file-text (file / fp line out)
  "内部：读取文本文件为字符串（去 UTF-8 BOM），失败 nil。"
  "字符串或 nil"
  "(at-stat:pipe-file-text file)"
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

(defun at-stat:field-map-read (file / v path txt)
  "读取 LISP 字段映射文件（load 取末表达式值；失败回退读取文件表达式）。"
  "映射表或 nil"
  "(at-stat:field-map-read \"d:/field-map.lsp\")"
  (setq path (if file (findfile file) nil))
  (if (or (null path) (= (at-stat:trim file) ""))
      nil
      (progn
        (setq v (vl-catch-all-apply 'load (list path)))
        (if (or (null v) (vl-catch-all-error-p v) (not (listp v)))
            (progn
              (setq txt (at-stat:pipe-file-text path))
              (setq v (if txt (vl-catch-all-apply 'read (list txt)) nil))
              (if (and v (not (vl-catch-all-error-p v))
                       (listp v) (= (car v) 'quote))
                  (setq v (cadr v)))))
        (if (or (null v) (vl-catch-all-error-p v) (not (listp v)))
            (progn
              (princ (strcat "\nat-stat: 字段映射文件无效: " file))
              nil)
            v))))

(defun at-stat:field-map-load (file / cfg res)
  "加载字段别名映射：file 非空则读取该 LISP 文件；否则读配置
  @stat:field-map-default（可为路径或直接映射表），配置为空时返回内置默认表。
  失败返回 nil 并 princ。"
  "映射表或 nil"
  "(at-stat:field-map-load nil)"
  (setq cfg (@:get-config '@stat:field-map-default))
  (cond
   ((and (null file) (listp cfg) cfg)
    (setq res cfg))
   ((or (null file) (= (at-stat:trim (at-stat:pipe-key-str file)) ""))
    (setq file (if (stringp cfg) cfg ""))
    (if (= (at-stat:trim file) "")
        (setq res (at-stat:default-field-map))
        (setq res (at-stat:field-map-read file))))
   (t
    (setq res (at-stat:field-map-read file))))
  (cond
   ((null res)
    (if (or (null file) (= (at-stat:trim file) ""))
        (setq res (at-stat:default-field-map))
        res))
   (t res)))

(defun at-stat:pipe-lookup-row (row names / hit pair found k v)
  "在 row 中按 names 顺序大小写不敏感查找，返回 (原键 . 值) 或 nil。"
  "(原键 . 值) 或 nil"
  "(at-stat:pipe-lookup-row '((\"名称\" . \"A\")) '(\"品名\" \"名称\"))"
  (setq hit nil found nil)
  (foreach nm names
    (if (null hit)
        (progn
          (setq k (strcase (at-stat:pipe-key-str nm)))
          (foreach pair row
            (if (and (null hit) (consp pair)
                     (= k (strcase (at-stat:pipe-key-str (car pair)))))
                (setq hit T found pair))))))
  (if hit found nil))

(defun at-stat:normalize-rows (rows field-map / out row newrow fm entry names hit pair
                               consumed std val unmapped)
  "按 field-map 把行表规范化为标准字段 alist 行表。
  field-map: ((标准字段 别名1 别名2 ...) ...)；nil 时原样返回。
  查找行内键大小写不敏感（标准字段名优先，再按别名顺序）。
  未命中的标准字段填入空串 \"\"；行内未被任何字段/别名消费的字段原样保留在末尾。"
  "规范化后的行 alist 表"
  "(at-stat:normalize-rows '((\"物料名称\" . \"A\")) '((\"名称\" \"物料名称\")))"
  (if (or (null rows) (not (listp rows)))
      nil
      (if (or (null field-map) (not (listp field-map)))
          rows
          (progn
            (setq out nil)
            (foreach row rows
              (if (or (null row) (not (listp row)))
                  (progn
                    (setq newrow nil)
                    (foreach entry field-map
                      (setq std (at-stat:pipe-key-str (car entry)))
                      (setq newrow (reverse (cons (cons std "") (reverse newrow)))))
                    (setq out (cons newrow out)))
                  (progn
                    (setq newrow nil consumed nil)
                    (foreach entry field-map
                      (setq std (at-stat:pipe-key-str (car entry)))
                      (setq names (if (listp (cdr entry))
                                      (cons std (cdr entry))
                                      (list std (cdr entry))))
                      (setq hit (at-stat:pipe-lookup-row row names))
                      (if hit
                          (progn
                            (setq val (cdr hit))
                            (if (null val) (setq val ""))
                            (setq consumed
                                  (cons (strcase (at-stat:pipe-key-str (car hit)))
                                        consumed)))
                          (setq val ""))
                      (setq newrow (reverse (cons (cons std val) (reverse newrow)))))
                    ;; 保留未映射字段
                    (foreach pair row
                      (if (and (consp pair)
                               (not (member (strcase (at-stat:pipe-key-str (car pair)))
                                            consumed)))
                          (setq newrow
                                (reverse (cons (cons (at-stat:pipe-key-str (car pair))
                                                     (cdr pair))
                                               (reverse newrow))))))
                    (setq out (cons newrow out)))))
            (reverse out)))))

;; ================= 二维表互转 =================

(defun at-stat:pipe-row-vals (row headers / res f)
  "内部：按 headers 顺序取一行字段值，返回列表（缺省空串）。"
  "值列表"
  "(at-stat:pipe-row-vals row '(\"名称\"))"
  (setq res nil)
  (foreach f headers
    (setq res (cons (at-stat:get-field row (at-stat:pipe-key-str f) "") res)))
  (reverse res))

(defun at-stat:rows->table (rows headers / hdr out)
  "alist 行表 → 二维数据表（按 headers 顺序取值，缺省空串）。
  headers 为 nil 时取首行的键作为表头。返回不含表头行的数据二维表。"
  "二维表"
  "(at-stat:rows->table '((\"名称\" . \"A\") (\"数量\" . \"1\")) '(\"名称\" \"数量\"))"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (if (null headers)
            (setq hdr (mapcar 'at-stat:pipe-key-str (mapcar 'car (car rows))))
            (setq hdr (mapcar 'at-stat:pipe-key-str headers)))
        (setq out nil)
        (foreach row rows
          (setq out (cons (at-stat:pipe-row-vals row hdr) out)))
        (reverse out))))

(defun at-stat:table->rows (table / headers rows out row cells i v newrow)
  "首行为表头的二维表 → 行 alist 表（字符串键）。
  空表头列忽略；全空数据行跳过；字符串单元格去首尾空白。"
  "行 alist 表"
  "(at-stat:table->rows '((\"名称\" \"数量\") (\"A\" \"1\")))"
  (if (or (null table) (not (listp table)) (null (car table)))
      nil
      (progn
        (setq headers (mapcar 'at-stat:pipe-key-str (car table)))
        (setq rows nil)
        (foreach cells (cdr table)
          (if (and (listp cells) (not (at-stat:pipe-row-empty-p cells)))
              (progn
                (setq newrow nil i 0)
                (foreach h headers
                  (if (/= h "")
                      (progn
                        (setq v (if (nth i cells) (nth i cells) ""))
                        (if (stringp v) (setq v (at-stat:trim v)))
                        (setq newrow (reverse (cons (cons h v) (reverse newrow))))))
                  (setq i (1+ i)))
                (if newrow (setq rows (cons newrow rows))))))
        (reverse rows))))

;; ================= 过滤 / 排除 =================

(defun at-stat:pipe-eq-vals-p (a b / na nb)
  "值相等判断：均为 numberp 时按数值，否则按字符串大小写不敏感。"
  "T / nil"
  "(at-stat:pipe-eq-vals-p \"A\" \"a\") => T"
  (cond
   ((and (numberp a) (numberp b))
    (if (equal (float a) (float b) 1e-9) T nil))
   (t
    (if (= (strcase (at-stat:pipe-cell-str a))
           (strcase (at-stat:pipe-cell-str b)))
        T nil))))

(defun at-stat:pipe-cmp-vals (a b / na nb sa sb)
  "值比较：可数值化按数值返回 -1/0/1，否则字符串（大写）字典序。"
  "整数"
  "(at-stat:pipe-cmp-vals \"2\" \"10\") => -1"
  (cond
   ((and (at-stat:pipe-numish-p a) (at-stat:pipe-numish-p b))
    (setq na (at-stat:pipe-num a) nb (at-stat:pipe-num b))
    (cond ((< na nb) -1) ((> na nb) 1) (t 0)))
   (t
    (setq sa (strcase (at-stat:pipe-cell-str a))
          sb (strcase (at-stat:pipe-cell-str b)))
    (cond ((< sa sb) -1) ((> sa sb) 1) (t 0)))))

(defun at-stat:pipe-contains-p (hay needle / h n)
  "字符串包含（大小写不敏感）；needle 为空返回 nil。"
  "T / nil"
  "(at-stat:pipe-contains-p \"AbC\" \"bc\") => T"
  (setq h (strcase (at-stat:pipe-cell-str hay))
        n (strcase (at-stat:pipe-cell-str needle)))
  (if (= (at-stat:trim n) "")
      nil
      (if (vl-string-search n h) T nil)))

(defun at-stat:pipe-startswith-p (hay prefix / h p)
  "字符串前缀（大小写不敏感）；空前缀返回 T。"
  "T / nil"
  "(at-stat:pipe-startswith-p \"AbC\" \"ab\") => T"
  (setq h (strcase (at-stat:pipe-cell-str hay))
        p (strcase (at-stat:pipe-cell-str prefix)))
  (if (= (strlen p) 0)
      T
      (if (> (strlen p) (strlen h))
          nil
          (if (= (substr h 1 (strlen p)) p) T nil))))

(defun at-stat:pipe-in-p (cell val / hit vals v)
  "cell 是否在列表 val 中（val 非表时按单元素表处理）。"
  "T / nil"
  "(at-stat:pipe-in-p \"B\" '(\"A\" \"B\")) => T"
  (setq vals (if (listp val) val (list val)) hit nil)
  (foreach v vals
    (if (and (null hit) (at-stat:pipe-eq-vals-p cell v))
        (setq hit T)))
  (if hit T nil))

(defun at-stat:pipe-rule-match-p (row rule / field op val cell)
  "判断单条规则 ((字段 运算符 值) 或 (字段 运算符)) 是否匹配行。"
  "T / nil"
  "(at-stat:pipe-rule-match-p '((\"数量\" . 2)) '(\"数量\" \">\" 1)) => T"
  (if (or (null rule) (not (listp rule)) (null (car rule)))
      nil
      (progn
        (setq field (at-stat:pipe-key-str (car rule))
              op (strcase (at-stat:pipe-cell-str (if (cadr rule) (cadr rule) "")))
              val (caddr rule)
              cell (at-stat:get-field row field ""))
        (cond
         ((= op "=") (at-stat:pipe-eq-vals-p cell val))
         ((= op "!=") (if (at-stat:pipe-eq-vals-p cell val) nil T))
         ((= op ">") (if (> (at-stat:pipe-cmp-vals cell val) 0) T nil))
         ((= op ">=") (if (>= (at-stat:pipe-cmp-vals cell val) 0) T nil))
         ((= op "<") (if (< (at-stat:pipe-cmp-vals cell val) 0) T nil))
         ((= op "<=") (if (<= (at-stat:pipe-cmp-vals cell val) 0) T nil))
         ((= op "CONTAINS") (at-stat:pipe-contains-p cell val))
         ((= op "STARTSWITH") (at-stat:pipe-startswith-p cell val))
         ((= op "EMPTY") (= "" (at-stat:trim (at-stat:pipe-cell-str cell))))
         ((= op "NOTEMPTY") (/= "" (at-stat:trim (at-stat:pipe-cell-str cell))))
         ((= op "IN") (at-stat:pipe-in-p cell val))
         (t nil)))))

(defun at-stat:pipe-rules-list (rules)
  "内部：统一规则表（单条规则自动包成一条规则的表）。"
  "规则表"
  "(at-stat:pipe-rules-list '(\"名称\" \"=\" \"A\"))"
  (cond
   ((null rules) nil)
   ((not (listp rules)) nil)
   ((stringp (car rules)) (list rules))
   ((symbolp (car rules)) (list rules))
   (t rules)))

(defun at-stat:pipe-row-match-all-p (row rules / ok r)
  "内部：行是否同时满足全部规则（空规则表视为满足）。"
  "T / nil"
  "(at-stat:pipe-row-match-all-p row rules)"
  (setq ok T)
  (foreach r rules
    (if (and ok (not (at-stat:pipe-rule-match-p row r)))
        (setq ok nil)))
  (if ok T nil))

(defun at-stat:filter-rows (rows rules / list out)
  "按规则过滤行表，保留同时满足全部规则的行。
  rules 形如 ((字段 运算符 值) ...)，运算符支持 = != > >= < <=
  contains startswith empty notempty in（值可为列表）；数值按数值比较，
  字符串大小写不敏感；rules 为空返回原表。"
  "行 alist 表（可能为空表）"
  "(at-stat:filter-rows rows '((\"状态\" \"=\" \"允许\")))"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (setq list (at-stat:pipe-rules-list rules))
        (if (null list)
            rows
            (progn
              (setq out nil)
              (foreach row rows
                (if (at-stat:pipe-row-match-all-p row list)
                    (setq out (cons row out))))
              (reverse out))))))

(defun at-stat:exclude-rows (rows rules / list out)
  "排除行表：移除同时满足全部规则的行（filter-rows 的补集）。
  rules 同 filter-rows；rules 为空返回原表。"
  "行 alist 表"
  "(at-stat:exclude-rows rows '((\"状态\" \"=\" \"禁止\")))"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (setq list (at-stat:pipe-rules-list rules))
        (if (null list)
            rows
            (progn
              (setq out nil)
              (foreach row rows
                (if (not (at-stat:pipe-row-match-all-p row list))
                    (setq out (cons row out))))
              (reverse out))))))

;; ================= 分组汇总 / 合并 =================

(defun at-stat:pipe-key-fields (key-field)
  "内部：key-field 规范化成字段名列表。"
  "字符串列表"
  "(at-stat:pipe-key-fields \"名称\")"
  (cond
   ((null key-field) nil)
   ((listp key-field) (mapcar 'at-stat:pipe-key-str key-field))
   (t (list (at-stat:pipe-key-str key-field)))))

(defun at-stat:pipe-key-vals (row fields / vals)
  "内部：取行在 fields 上的值列表。"
  "值列表"
  "(at-stat:pipe-key-vals row '(\"名称\"))"
  (setq vals nil)
  (foreach f fields
    (setq vals (cons (at-stat:get-field row f "") vals)))
  (reverse vals))

(defun at-stat:pipe-group-key (vals / s v)
  "内部：分组键值列表 → 大小写不敏感的比较键字符串。"
  "字符串"
  "(at-stat:pipe-group-key '(\"A\" 1))"
  (setq s "")
  (foreach v vals
    (setq s (strcat s "\t" (strcase (at-stat:pipe-cell-str v)))))
  s)

(defun at-stat:pipe-agg-value (rows spec / p op rest q field sep vals v n
                               has total best cur uniq out)
  "内部：对组内 rows 计算一个聚合规格的值。"
  "聚合值"
  "(at-stat:pipe-agg-value rows \"count\")"
  (setq spec (at-stat:trim (at-stat:pipe-cell-str spec)))
  (setq p (vl-string-search ":" spec))
  (if p
      (setq op (strcase (substr spec 1 p))
            rest (substr spec (+ p 2)))
      (setq op (strcase spec) rest ""))
  (cond
   ((= op "COUNT") (length rows))
   ((= op "SUM")
    (setq total 0.0 has nil)
    (foreach row rows
      (setq v (at-stat:pipe-num (at-stat:get-field row rest "")))
      (if v (progn (setq has T) (setq total (+ total v)))))
    (if has total 0.0))
   ((= op "MIN")
    (setq has nil best nil)
    (foreach row rows
      (setq v (at-stat:pipe-num (at-stat:get-field row rest "")))
      (if v
          (progn
            (if (or (null best) (< v best)) (setq best v))
            (setq has T))))
    (if has best ""))
   ((= op "MAX")
    (setq has nil best nil)
    (foreach row rows
      (setq v (at-stat:pipe-num (at-stat:get-field row rest "")))
      (if v
          (progn
            (if (or (null best) (> v best)) (setq best v))
            (setq has T))))
    (if has best ""))
   ((= op "FIRST")
    (if rows
        (at-stat:pipe-cell-str (at-stat:get-field (car rows) rest ""))
        ""))
   ((= op "UNIQUE")
    (setq uniq nil out "")
    (foreach row rows
      (setq v (at-stat:pipe-cell-str (at-stat:get-field row rest "")))
      (setq cur (strcase v))
      (if (and (/= (at-stat:trim v) "")
               (not (member cur (mapcar 'strcase uniq))))
          (setq uniq (cons v uniq))))
    (setq uniq (reverse uniq))
    (foreach v uniq
      (setq out (if (= out "") v (strcat out "," v))))
    out)
   ((= op "JOIN")
    (setq q (vl-string-search ":" rest))
    (if q
        (setq field (substr rest 1 q) sep (substr rest (+ q 2)))
        (setq field rest sep ","))
    (setq out "")
    (foreach row rows
      (setq v (at-stat:pipe-cell-str (at-stat:get-field row field "")))
      (if (/= (at-stat:trim v) "")
          (setq out (if (= out "") v (strcat out sep v)))))
    out)
   (t "")))

(defun at-stat:group-sum (rows key-field agg-spec / kfields kvals key groups
                          pair row out newrow agg name spec i f)
  "按 key-field 分组汇总，返回行 alist 表（含分组键字段与输出列）。
  key-field: 字段字符串或字段列表；agg-spec: ((输出列名 . 规格字符串) ...)。
  规格支持 \"count\"、\"sum:字段\"、\"min:字段\"、\"max:字段\"、\"first:字段\"、
  \"unique:字段\"（去重后用英文逗号连接）、\"join:字段:分隔符\"。
  输出顺序按分组键首次出现顺序；count/sum/min/max 返回数值，其余返回字符串。"
  "行 alist 表"
  "(at-stat:group-sum rows '(\"名称\") '((\"数量合计\" . \"sum:数量\")))"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (setq kfields (at-stat:pipe-key-fields key-field))
        (setq groups nil)
        (foreach row rows
          (setq kvals (at-stat:pipe-key-vals row kfields)
                key (at-stat:pipe-group-key kvals)
                pair (assoc key groups))
          (if pair
              (setq groups
                    (subst (list key (cadr pair) (cons row (caddr pair)))
                           pair groups))
              (setq groups
                    (cons (list key kvals (list row)) groups))))
        (setq groups (reverse groups)
              out nil)
        (foreach grp groups
          (setq kvals (cadr grp)
                row (reverse (caddr grp))
                newrow nil)
          (setq i 0)
          (foreach f kfields
            (setq newrow
                  (reverse (cons (cons f (if (nth i kvals) (nth i kvals) ""))
                                 (reverse newrow))))
            (setq i (1+ i)))
          (foreach agg agg-spec
            (setq name (at-stat:pipe-key-str (car agg))
                  spec (cdr agg))
            (if (and (listp spec) spec)
                (setq spec (car spec)))
            (setq newrow
                  (reverse (cons (cons name (at-stat:pipe-agg-value row spec))
                                 (reverse newrow)))))
          (setq out (cons newrow out)))
        (reverse out))))

(defun at-stat:merge-rows (rows key-field sum-fields / kfields key groups pair
                           kvals grp row newrow sf v total has r out)
  "按键合并重复行：key-field 相同的行合并为一行，sum-fields 中字段求和，
  其余字段取组内首行值。输出按分组键首次出现顺序；无重复时也返回一行一组。
  sum-fields 无任何可求和数值时保留首行值。"
  "行 alist 表"
  "(at-stat:merge-rows rows '(\"编码\") '(\"数量\"))"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (setq kfields (at-stat:pipe-key-fields key-field)
              sum-fields (cond ((null sum-fields) nil)
                               ((listp sum-fields) (mapcar 'at-stat:pipe-key-str sum-fields))
                               (t (list (at-stat:pipe-key-str sum-fields)))))
        (setq groups nil)
        (foreach row rows
          (setq kvals (at-stat:pipe-key-vals row kfields)
                key (at-stat:pipe-group-key kvals)
                pair (assoc key groups))
          (if pair
              (setq groups
                    (subst (list key (cadr pair) (cons row (caddr pair)))
                           pair groups))
              (setq groups
                    (cons (list key kvals (list row)) groups))))
        (setq groups (reverse groups)
              out nil)
        (foreach grp groups
          (setq row (car (reverse (caddr grp)))
                newrow row)
          (foreach sf sum-fields
            (setq total 0.0 has nil)
            (foreach r (reverse (caddr grp))
              (setq v (at-stat:pipe-num (at-stat:get-field r sf "")))
              (if v (progn (setq has T) (setq total (+ total v)))))
            (if has (setq newrow (at-stat:set-field newrow sf total))))
          (setq out (cons newrow out)))
        (reverse out))))

;; ================= 排序 / 流水线 =================

(defun at-stat:pipe-row-less-p (a b flist desc / f cmp done res)
  "内部：比较两行在 flist 字段上是否 a 应排在 b 前（稳定无损排序用）。"
  "T / nil"
  "(at-stat:pipe-row-less-p a b '(\"数量\") nil)"
  (setq done nil res nil)
  (foreach f flist
    (if (not done)
        (progn
          (setq cmp (at-stat:pipe-cmp-vals
                     (at-stat:get-field a f "")
                     (at-stat:get-field b f "")))
          (if (/= cmp 0)
              (progn
                (setq res (if desc (> cmp 0) (< cmp 0)))
                (setq done T))))))
  res)

(defun at-stat:pipe-merge-rows (left right flist desc / res)
  "内部：归并两个已排序行表（保留重复行）。"
  "行表"
  "(at-stat:pipe-merge-rows left right flist nil)"
  (setq res nil)
  (while (and left right)
    (if (at-stat:pipe-row-less-p (car right) (car left) flist desc)
        (setq res (cons (car right) res) right (cdr right))
        (setq res (cons (car left) res) left (cdr left))))
  (while left
    (setq res (cons (car left) res) left (cdr left)))
  (while right
    (setq res (cons (car right) res) right (cdr right)))
  (reverse res))

(defun at-stat:pipe-msort-rows (lst flist desc / n half i left right x)
  "内部：行表归并排序（不删除相等元素，稳定）。"
  "行表"
  "(at-stat:pipe-msort-rows lst '(\"名称\") nil)"
  (setq n (length lst))
  (if (<= n 1)
      lst
      (progn
        (setq half (/ n 2) i 0 left nil right nil)
        (foreach x lst
          (if (< i half)
              (setq left (cons x left))
              (setq right (cons x right)))
          (setq i (1+ i)))
        (at-stat:pipe-merge-rows
         (at-stat:pipe-msort-rows (reverse left) flist desc)
         (at-stat:pipe-msort-rows (reverse right) flist desc)
         flist desc))))

(defun at-stat:sort-rows (rows fields desc / flist)
  "按字段列表排序行表（fields 可为字符串或列表；desc 非 nil 降序）。
  数值字段按数值比较，字符串大小写不敏感；稳定且不删除重复行。"
  "行 alist 表"
  "(at-stat:sort-rows rows '(\"数量\") T)"
  (if (or (null rows) (not (listp rows)))
      nil
      (progn
        (setq flist (at-stat:pipe-key-fields fields))
        (if (null flist)
            rows
            (at-stat:pipe-msort-rows rows flist desc)))))

(defun at-stat:run-stage (rows stage / op fm rules key-field agg-spec
                          sum-fields field desc)
  "内部：执行单个流水线阶段，返回 (T . 结果行表) 或 (nil . 错误信息)。"
  "结果 alist"
  "(at-stat:run-stage rows '((\"op\" . \"filter\")))"
  (if (or (null stage) (not (listp stage)))
      (cons nil "阶段必须是字符串键 alist")
      (progn
        (setq op (strcase (at-stat:pipe-cell-str
                           (at-stat:get-field stage "op" ""))))
        (cond
         ((= op "")
          (cons nil "阶段缺少 op"))
         ((= op "NORMALIZE")
          (setq fm (at-stat:get-field stage "field-map" nil))
          (if (null fm) (setq fm (at-stat:field-map-load nil)))
          (if (null fm)
              (cons nil "normalize: 无法加载字段映射")
              (cons T (at-stat:normalize-rows rows fm))))
         ((= op "FILTER")
          (setq rules (at-stat:get-field stage "rules" nil))
          (cons T (at-stat:filter-rows rows rules)))
         ((= op "EXCLUDE")
          (setq rules (at-stat:get-field stage "rules" nil))
          (cons T (at-stat:exclude-rows rows rules)))
         ((= op "GROUP")
          (setq key-field (at-stat:get-field stage "key-field" nil))
          (if (null key-field)
              (setq key-field (at-stat:get-field stage "key" nil)))
          (setq agg-spec (at-stat:get-field stage "agg-spec" nil))
          (if (null agg-spec)
              (setq agg-spec (at-stat:get-field stage "agg" nil)))
          (cons T (at-stat:group-sum rows key-field agg-spec)))
         ((= op "MERGE")
          (setq key-field (at-stat:get-field stage "key-field" nil))
          (if (null key-field)
              (setq key-field (at-stat:get-field stage "key" nil)))
          (setq sum-fields (at-stat:get-field stage "sum-fields" nil))
          (cons T (at-stat:merge-rows rows key-field sum-fields)))
         ((= op "SORT")
          (setq field (at-stat:get-field stage "field" nil))
          (if (null field)
              (setq field (at-stat:get-field stage "by" nil)))
          (setq desc (at-stat:get-field stage "desc" nil))
          (cons T (at-stat:sort-rows rows field desc)))
         (t
          (cons nil (strcat "未知操作: " op)))))))

(defun at-stat:run-pipeline (rows stages / r fail msg stage)
  "执行数据流水线。stages: 阶段列表，每阶段为字符串键 alist：
  ((\"op\" . \"normalize\") (\"field-map\" . ...)) ;
  ((\"op\" . \"filter\") (\"rules\" . ...)) ;
  ((\"op\" . \"exclude\") (\"rules\" . ...)) ;
  ((\"op\" . \"group\") (\"key-field\" . ...) (\"agg-spec\" . ...)) ;
  ((\"op\" . \"merge\") (\"key-field\" . ...) (\"sum-fields\" . ...)) ;
  ((\"op\" . \"sort\") (\"field\" . ...) (\"desc\" . T/nil))。
  成功返回结果行表（可为 nil）；失败返回 nil 并 princ 原因。"
  "行 alist 表或 nil"
  "(at-stat:run-pipeline rows '(((\"op\" . \"filter\") (\"rules\" . ((\"数量\" \">\" 1))))))"
  (cond
   ((and rows (not (listp rows)))
    (princ "\nat-stat:run-pipeline: rows 必须是行表")
    nil)
   ((or (null stages) (not (listp stages)))
    rows)
   (t
    (setq fail nil msg nil)
    (foreach stage stages
      (if (not fail)
          (progn
            (setq r (vl-catch-all-apply 'at-stat:run-stage (list rows stage)))
            (cond
             ((or (null r) (vl-catch-all-error-p r))
              (setq fail T)
              (princ (strcat "\nat-stat:run-pipeline: 阶段执行出错: "
                             (if (vl-catch-all-error-p r)
                                 (vl-catch-all-error-message r)
                                 "无返回"))))
             ((car r)
              (setq rows (cdr r)))
             (t
              (setq fail T msg (cdr r))
              (princ (strcat "\nat-stat:run-pipeline: " msg)))))))
    (if fail nil rows))))

;; ================= 行表 → CAD 表格 =================

(defun at-stat:rows-to-cad-table (rows headers title pt / hdr tbl res)
  "把行 alist 表按 headers 转二维表并调用 at-stat:make-table 绘制。
  headers 为 nil 时取首行键；失败返回 nil 并 princ。"
  "表格 ename 或 nil"
  "(at-stat:rows-to-cad-table rows '(\"名称\" \"数量\") \"统计\" '(0 0 0))"
  (if (or (null rows) (not (listp rows)) (null pt))
      (progn (princ "\nat-stat:rows-to-cad-table: 行数据或插入点为空") nil)
      (progn
        (setq hdr (if headers headers (mapcar 'car (car rows))))
        (setq tbl (at-stat:rows->table rows hdr))
        (if (or (null tbl) (null at-stat:make-table))
            (progn
              (if (null at-stat:make-table)
                  (princ "\nat-stat:rows-to-cad-table: 缺少 at-stat:make-table"))
              nil)
            (progn
              (setq res (vl-catch-all-apply
                         'at-stat:make-table
                         (list (if title title "") hdr tbl pt)))
              (if (or (null res) (vl-catch-all-error-p res))
                  (progn
                    (if (vl-catch-all-error-p res)
                        (princ (strcat "\nat-stat:rows-to-cad-table: "
                                       (vl-catch-all-error-message res))))
                    nil)
                  res))))))

(defun at-stat:ai-rows2table (rows headers title pt)
  "AI 调用入口：行 alist 表 → CAD 表格（同 rows-to-cad-table）。
  返回表格 ename，失败 nil。"
  "表格 ename 或 nil"
  "(at-stat:ai-rows2table rows '(\"名称\" \"数量\") \"统计\" '(0 0 0))"
  (at-stat:rows-to-cad-table rows headers title pt))

(defun at-stat:demo-group (/ rows fm norm res pt)
  "菜单示例：内置两行样例做规范化 + 分组统计并绘制到图。"
  "表格 ename 或 nil"
  "(at-stat:demo-group)"
  (setq rows
        (list (list (cons "物料编码" "A001") (cons "物料名称" "钢筋")
                    (cons "用量" "10") (cons "单位" "t"))
              (list (cons "物料编码" "A001") (cons "物料名称" "钢筋")
                    (cons "用量" "5") (cons "单位" "t"))
              (list (cons "物料编码" "B002") (cons "物料名称" "水泥")
                    (cons "用量" "20") (cons "单位" "t"))))
  (setq fm (at-stat:field-map-load nil))
  (setq norm (at-stat:normalize-rows rows fm))
  (setq res (at-stat:group-sum norm "名称"
                               '(("数量合计" . "sum:数量")
                                 ("单位" . "first:单位"))))
  (setq pt (getpoint "\n示例统计表插入点: "))
  (if pt
      (at-stat:rows-to-cad-table res '("名称" "数量合计" "单位")
                                 "示例分组统计" pt)
      (progn (princ "\n已取消。") nil)))

;; ================= 剪贴板 TSV =================

(defun at-stat:clipboard-rows (/ s lines line row rows out)
  "读取剪贴板文本，按换行与 Tab 解析为二维表（去空行/行尾空列）。
  剪贴板不可用或无有效数据返回 nil 并 princ。"
  "二维表或 nil"
  "(at-stat:clipboard-rows)"
  (if (null clipboard:getdata)
      (vl-catch-all-apply 'require (list 'clipboard:*)))
  (setq s (if clipboard:getdata
              (vl-catch-all-apply 'clipboard:getdata nil)
              nil))
  (if (or (null s) (vl-catch-all-error-p s) (not (stringp s))
          (= (at-stat:trim s) ""))
      (progn (princ "\nat-stat:clipboard-rows: 剪贴板为空或不可读") nil)
      (progn
        (setq lines (at-stat:pipe-split-lines s) rows nil)
        (foreach line lines
          (if (/= (at-stat:trim line) "")
              (progn
                (setq row
                      (mapcar 'at-stat:trim (at-stat:pipe-split line "\t")))
                ;; 去掉行尾空列
                (while (and row (= "" (at-stat:last1 row)))
                  (setq row (reverse (cdr (reverse row)))))
                (if (and row (not (at-stat:pipe-row-empty-p row)))
                    (setq rows (cons row rows))))))
        (if rows
            (progn (setq out (reverse rows)) out)
            (progn (princ "\nat-stat:clipboard-rows: 剪贴板没有有效数据行") nil)))))

(defun at-stat:pipe-looks-header-p (row / has nonnum c)
  "粗判一行是否像表头：存在非空单元格且均非数值。"
  "T / nil"
  "(at-stat:pipe-looks-header-p '(\"名称\" \"数量\")) => T"
  (setq has nil nonnum T)
  (foreach c row
    (setq c (at-stat:trim (at-stat:pipe-cell-str c)))
    (if (/= c "")
        (progn
          (setq has T)
          (if (at-stat:pipe-numish-p c) (setq nonnum nil)))))
  (if (and has nonnum) T nil))

(defun at-stat:clipboard2table (pt opts / matrix pt2 th rh layer cw header
                              looks maxc r i n row bad res)
  "从剪贴板导入 TSV 并绘制为 CAD 表格（复用 at-stat:excel-draw）。
  检测表头/空数据/列数不一致并 princ 提示。
  pt: 插入点（nil 时交互提示）；opts: 字符串键 alist，可含
  \"header\"(T=首行为表头)、\"text-height\"、\"row-height\"、\"layer\"、
  \"col-widths\"。无数据或失败返回 nil。"
  "ename 列表或 nil"
  "(at-stat:clipboard2table '(0 0) nil)"
  (setq matrix (at-stat:clipboard-rows))
  (if (null matrix)
      nil
      (progn
        (setq header (at-stat:get-field opts "header" nil))
        (setq looks (at-stat:pipe-looks-header-p (car matrix)))
        (if (or header looks)
            (princ "\nat-stat:clipboard2table: 提示：首行疑似表头（将按普通行绘制）。"))
        (if (and (= (length matrix) 1) (or header looks))
            (progn
              (princ "\nat-stat:clipboard2table: 只有表头，缺少数据行。")
              nil)
            (progn
              (setq maxc 0)
              (foreach r matrix
                (if (> (length r) maxc) (setq maxc (length r))))
              (setq bad nil i 0)
              (foreach r matrix
                (setq i (1+ i))
                (if (/= (length r) maxc)
                    (progn
                      (setq bad (cons i bad))
                      (princ (strcat "\nat-stat:clipboard2table: 第 " (itoa i)
                                     " 行列数 " (itoa (length r))
                                     " 与最大列数 " (itoa maxc) " 不一致（已按空串补齐）")))))
              (setq pt2 pt)
              (if (null pt2)
                  (setq pt2 (getpoint "\n插入点(左上角): ")))
              (if (null pt2)
                  (progn (princ "\n已取消。") nil)
                  (progn
                    (setq th (at-stat:get-field opts "text-height" nil)
                          rh (at-stat:get-field opts "row-height" nil)
                          layer (at-stat:get-field opts "layer" nil)
                          cw (at-stat:get-field opts "col-widths" nil))
                    (if (null at-stat:excel-draw)
                        (progn
                          (princ "\nat-stat:clipboard2table: 缺少 at-stat:excel-draw")
                          nil)
                        (progn
                          (setq res
                                (vl-catch-all-apply
                                 'at-stat:excel-draw
                                 (list matrix nil pt2 cw rh th layer)))
                          (if (or (null res) (vl-catch-all-error-p res))
                              (progn
                                (princ (strcat "\nat-stat:clipboard2table: 绘制失败"
                                               (if (vl-catch-all-error-p res)
                                                   (strcat ": "
                                                           (vl-catch-all-error-message res))
                                                   "")))
                                nil)
                              (progn
                                (princ (strcat "\nat-stat:clipboard2table: 已绘制 "
                                               (itoa (length res)) " 个图元"
                                               (if bad
                                                   (strcat "，注意 "
                                                           (itoa (length bad))
                                                           " 行列数不一致")
                                                   "")))
                                res)))))))))))

(defun at-stat:ai-clipboard2table (pt opts)
  "AI 调用入口：剪贴板 TSV → CAD 表格（无交互，不弹模态框）。
  pt 为插入点（必填）；opts 同 clipboard2table。返回 ename 列表，失败 nil。"
  "ename 列表或 nil"
  "(at-stat:ai-clipboard2table '(0 0) nil)"
  (if (null pt)
      (progn (princ "\nat-stat:ai-clipboard2table: 缺少插入点") nil)
      (at-stat:clipboard2table pt opts)))

(princ)
