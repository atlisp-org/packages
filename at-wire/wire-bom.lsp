;;; ============================================================
;;; at-wire/wire-bom.lsp — 线束物料行、分组汇总、表格与目录补全
;;; 依赖：wire.lsp（at-wire:scan / at-wire:attrib 等）
;;; 可选 lazy require：at-stat（at-stat:make-table）、table（table:make）
;;; 入口：at-wire:rows-from-entities / at-wire:ai-bom /
;;;       at-wire:ai-bom-table / at-wire:ai-autofill
;;; ============================================================
(vl-load-com)

(@:define-config '@wire:catalog-file ""
                 "线束物料目录 CSV 路径（含 编码/型号/名称/规格/供应商 等列）；空=未配置")
(@:define-config '@wire:bom-file ""
                 "线束物料表 CSV 输出路径；空=导出时需传入路径")
(@:define-config '@wire:bom-template ""
                 "物料表模板：列用逗号分隔（如 编码,名称,规格,型号,数量,单位,供应商,线长；字段=表头 可重命名，title=标题 设标题）；空=内置默认")

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-wire:bom-types ()
  "参与物料统计的线束对象类型列表。"
  "字符串列表"
  "(at-wire:bom-types)"
  '("连接器" "虚拟连接器" "护套" "电线" "附件" "管" "物料"))

(defun at-wire:row-field (row key / pair)
  "取物料行 alist 中字段值（去空白，键先精确后大小写不敏感），不存在返回空串。"
  "字符串"
  "(at-wire:row-field row \"编码\")"
  (setq pair (assoc key row))
  (if (null pair) (setq pair (at-wire:alist-pair-ci row key)))
  (if pair (at-wire:trim (if (stringp (cdr pair)) (cdr pair) (if (numberp (cdr pair)) (at-wire:num-str (cdr pair)) (if (cdr pair) (vl-princ-to-string (cdr pair)) "")))) ""))

(defun at-wire:try-require (ns / res)
  "内部：尝试加载命名空间，失败不报错（返回 T/nil）。"
  "T 或 nil"
  "(at-wire:try-require 'at-stat:*)"
  (setq res (vl-catch-all-apply 'require (list ns)))
  (if (vl-catch-all-error-p res) nil T))

(defun at-wire:table-make (title header data pt / res)
  "内部：绘制统计表（优先 at-stat:make-table，回退 table:make）。
title 标题、header 表头列表、data 二维数据、pt 插入点；成功返回表格 ename。"
  "ename 或 nil"
  "(at-wire:table-make \"标题\" '(\"列\") '((\"值\")) '(0 0 0))"
  (if (null data)
      (progn (princ "\nat-wire: 无表格数据。") nil)
    (progn
      (setq res nil)
      (if (null at-stat:make-table) (at-wire:try-require 'at-stat:*))
      (if at-stat:make-table
          (progn
            (setq res (vl-catch-all-apply 'at-stat:make-table
                                          (list title header data pt)))
            (if (vl-catch-all-error-p res) (setq res nil))))
      (if (null res)
          (progn
            (if (null table:make) (at-wire:try-require 'table:*))
            (if table:make
                (progn
                  (setq res (vl-catch-all-apply 'table:make
                                                (list pt title header data)))
                  (if (vl-catch-all-error-p res) (setq res nil))))))
      res)))

;;; ---------------------------------------------------------------
;;; 物料表模板与 CSV 导出（对齐 at-stat / at-material 格式）
;;; ---------------------------------------------------------------

(defun at-wire:bom-template-default ()
  "默认物料表模板（字符串键 alist：title/columns/fields/header）。
列：编码 名称 规格 型号 数量 单位 供应商 线长，标题 线束BOM统计。"
  "alist"
  "(at-wire:bom-template-default)"
  (list (cons "title" "线束BOM统计")
        (cons "columns" '(("编码" . "编码") ("名称" . "名称") ("规格" . "规格")
                          ("型号" . "型号") ("数量" . "数量") ("单位" . "单位")
                          ("供应商" . "供应商") ("线长" . "线长")))
        (cons "fields" '("编码" "名称" "规格" "型号" "数量" "单位" "供应商" "线长"))
        (cons "header" '("编码" "名称" "规格" "型号" "数量" "单位" "供应商" "线长"))))

(defun at-wire:bom-template-split (str / out cur i n ch)
  "内部：按逗号/中文逗号/换行拆分模板描述。"
  "字符串列表或 nil"
  "(at-wire:bom-template-split \"编码,名称\")"
  (setq out nil cur "" i 1 n (if (stringp str) (strlen str) 0))
  (while (<= i n)
    (setq ch (substr str i 1))
    (if (member ch '("," "，" "\n" "\r"))
        (progn
          (if (/= (at-wire:trim cur) "")
              (setq out (cons (at-wire:trim cur) out)))
          (setq cur ""))
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (if (/= (at-wire:trim cur) "")
      (setq out (cons (at-wire:trim cur) out)))
  (if out (reverse out) nil))

(defun at-wire:bom-template-column (item / s pos field header)
  "内部：把单个列描述规范化为 (字段 . 表头)；支持 \"字段=表头\" 或配对。"
  "配对或 nil"
  "(at-wire:bom-template-column \"编码=料号\") => (\"编码\" . \"料号\")"
  (cond
    ((stringp item)
     (setq s (at-wire:trim item))
     (if (= s "")
         nil
       (progn
         (setq pos (vl-string-search "=" s))
         (if pos
             (progn
               (setq field (at-wire:trim (substr s 1 pos))
                     header (at-wire:trim (substr s (+ pos 2))))
               (if (= field "") nil (cons field (if (= header "") field header))))
           (cons s s)))))
    ((and (listp item) (stringp (car item)))
     (progn
       (setq field (at-wire:trim (car item))
             header (cond
                      ((stringp (cdr item)) (at-wire:trim (cdr item)))
                      ((and (listp (cdr item)) (stringp (cadr item)))
                       (at-wire:trim (cadr item)))
                      (t field)))
       (if (= field "") nil (cons field (if (= header "") field header)))))
    (t nil)))

(defun at-wire:bom-template-parse (spec
                                   / title cols tok pos item fp hp fields
                                     headers fld hdr idx)
  "解析物料表模板描述为规范 alist（title/columns/fields/header），纯逻辑。
spec 可为描述串（逗号/换行分隔，\"字段=表头\" 重命名，title=标题）或模板 alist/列列表。"
  "模板 alist 或 nil"
  "(at-wire:bom-template-parse \"title=采购BOM,编码=料号,名称,数量\")"
  (setq title "线束BOM统计" cols nil)
  (cond
    ((stringp spec)
     (foreach tok (at-wire:bom-template-split spec)
       (setq pos (vl-string-search "=" tok))
       (if (and pos (= (strcase (at-wire:trim (substr tok 1 pos))) "TITLE"))
           (setq title (at-wire:trim (substr tok (+ pos 2))))
         (progn
           (setq item (at-wire:bom-template-column tok))
           (if item (setq cols (append cols (list item))))))))
    ((listp spec)
     (if (or (at-wire:alist-pair-ci spec "columns")
             (at-wire:alist-pair-ci spec "fields")
             (at-wire:alist-pair-ci spec "header")
             (at-wire:alist-pair-ci spec "title"))
         (progn
           (setq fp (at-wire:alist-pair-ci spec "title"))
           (if (and fp (stringp (cdr fp)) (/= (at-wire:trim (cdr fp)) ""))
               (setq title (at-wire:trim (cdr fp))))
           (setq fp (at-wire:alist-pair-ci spec "columns"))
           (if (and fp (listp (cdr fp)))
               (foreach item (cdr fp)
                 (setq item (at-wire:bom-template-column item))
                 (if item (setq cols (append cols (list item)))))
             (progn
               (setq fp (at-wire:alist-pair-ci spec "fields")
                     hp (at-wire:alist-pair-ci spec "header")
                     fields (if (and fp (listp (cdr fp))) (cdr fp) nil)
                     headers (if (and hp (listp (cdr hp))) (cdr hp) nil))
               (if (null fields) (setq fields headers))
               (if (null headers) (setq headers fields))
               (if fields
                   (progn
                     (setq idx 0)
                     (foreach fld fields
                       (setq hdr (if (nth idx headers) (nth idx headers) fld))
                       (setq item (at-wire:bom-template-column (cons fld hdr)))
                       (if item (setq cols (append cols (list item))))
                       (setq idx (1+ idx))))))))
         (foreach item spec
           (setq item (at-wire:bom-template-column item))
           (if item (setq cols (append cols (list item))))))))
  (if cols
      (progn
        (setq fields nil headers nil)
        (foreach item cols
          (setq fields (append fields (list (car item)))
                headers (append headers (list (cdr item)))))
        (list (cons "title" title)
              (cons "columns" cols)
              (cons "fields" fields)
              (cons "header" headers)))
    nil))

(defun at-wire:bom-template (spec / cfg tpl)
  "取物料表模板：spec 优先，其次配置 @wire:bom-template，空/无效时用内置默认。"
  "模板 alist"
  "(at-wire:bom-template nil)"
  (setq cfg (@:get-config '@wire:bom-template)
        tpl nil)
  (cond
    ((and spec (not (and (stringp spec) (= (at-wire:trim spec) ""))))
     (setq tpl (at-wire:bom-template-parse spec)))
    ((and (stringp cfg) (/= (at-wire:trim cfg) ""))
     (setq tpl (at-wire:bom-template-parse (at-wire:trim cfg)))))
  (if tpl tpl (at-wire:bom-template-default)))

(defun at-wire:bom-rows->table (rows template
                                 / tpl fields header out row cells fld v)
  "物料行 alist 列表 → 二维表（首行表头，按模板取列，缺省空串），对齐 at-material:bom-rows。
rows: 行 alist 列表；template: 模板 alist/描述串/nil（取配置或默认）。"
  "二维表（首行表头，含表头行）"
  "(at-wire:bom-rows->table rows nil)"
  (setq tpl (at-wire:bom-template template)
        fields (at-wire:alist-get-ci tpl "fields"
                                     '("编码" "名称" "规格" "型号" "数量"
                                       "单位" "供应商" "线长"))
        header (at-wire:alist-get-ci tpl "header" fields)
        out (list (mapcar (function (lambda (h)
                                      (cond ((stringp h) h)
                                            ((numberp h) (at-wire:num-str h))
                                            ((null h) "")
                                            (t (vl-princ-to-string h)))))
                          header)))
  (foreach row rows
    (if (listp row)
        (progn
          (setq cells nil)
          (foreach fld fields
            (setq v (at-wire:row-field row fld))
            (setq cells (append cells (list v))))
          (setq out (append out (list cells))))))
  out)

(defun at-wire:csv-cell (x / s)
  "CSV 单元格转字符串并转义（逗号/引号/换行替换为安全字符，对齐 at-material:csv-cell）。"
  "字符串"
  "(at-wire:csv-cell \"a,b\") => \"a，b\""
  (setq s (cond ((null x) "")
                ((stringp x) x)
                ((numberp x) (at-wire:num-str x))
                (t (vl-princ-to-string x))))
  (while (vl-string-search "," s) (setq s (vl-string-subst "，" "," s)))
  (while (vl-string-search "\"" s) (setq s (vl-string-subst "”" "\"" s)))
  (while (vl-string-search "\n" s) (setq s (vl-string-subst " " "\n" s)))
  (while (vl-string-search "\r" s) (setq s (vl-string-subst " " "\r" s)))
  s)

(defun at-wire:csv-save (rows file / fp row path)
  "二维表写 CSV（UTF-8 无 BOM，首行表头，逗号分隔，对齐 at-material:csv-save）。
rows: 二维表；file: 输出路径。成功返回文件路径，失败返回 nil。"
  "字符串或 nil"
  "(at-wire:csv-save (list (list \"名称\" \"数量\") (list \"A\" \"1\")) \"d:/bom.csv\")"
  (setq path (if (stringp file) (at-wire:trim file) ""))
  (if (or (null rows) (= path ""))
      (progn (princ "\nat-wire: 无数据或路径为空，未写 CSV。") nil)
    (progn
      (setq fp (open path "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-wire: 无法写入 " path)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-wire:list-join (mapcar 'at-wire:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-wire: 已写入 " path))
          path)))))

;;; ---------------------------------------------------------------
;;; 实体 -> 标准物料行
;;; ---------------------------------------------------------------

(defun at-wire:row-from-entity (ent / typ attrs name spec qty)
  "把单个线束块转成标准物料行 alist；非物料类型返回 nil。
字段（字符串键）：类型/编码/名称/规格/数量/供应商/位置/线号/线径/颜色/长度。"
  "alist 或 nil"
  "(at-wire:row-from-entity (car (entsel)))"
  (setq typ (at-wire:type ent))
  (if (not (member typ (at-wire:bom-types)))
      nil
    (progn
      (setq attrs (at-wire:attribs ent)
            name (at-wire:trim (at-wire:attr-or attrs "名称" ""))
            spec (at-wire:trim (at-wire:attr-or attrs "规格" ""))
            qty (at-wire:trim (at-wire:attr-or attrs "数量" "")))
      (if (= name "")
          (setq name (if (at-wire:block-name ent)
                         (at-wire:block-name ent)
                       "")))
      (if (= spec "")
          (setq spec (at-wire:trim (at-wire:attr-or attrs "线径" ""))))
      (if (= qty "") (setq qty "1"))
      (list (cons "类型" typ)
            (cons "编码" (at-wire:trim (at-wire:attr-or attrs "编码" "")))
            (cons "名称" name)
            (cons "规格" spec)
            (cons "数量" qty)
            (cons "供应商" (at-wire:trim (at-wire:attr-or attrs "供应商" "")))
            (cons "位置" (at-wire:trim (at-wire:attr-or attrs "位置" "")))
            (cons "线号" (at-wire:trim (at-wire:attr-or attrs "线号" "")))
            (cons "线径" (at-wire:trim (at-wire:attr-or attrs "线径" "")))
            (cons "颜色" (at-wire:trim (at-wire:attr-or attrs "颜色" "")))
            (cons "长度" (at-wire:trim (at-wire:attr-or attrs "L" "")))))))

(defun at-wire:rows-from-entities (ents / lst rows e row)
  "把线束块集合转成标准物料行 alist 列表（仅连接器/护套/电线/附件/管/物料）。
ents 可为选择集 / ename / ename 列表 / nil（nil 扫全图 INSERT）。"
  "行 alist 列表或 nil"
  "(at-wire:rows-from-entities (at-wire:scan nil))"
  (setq lst (at-wire:scan ents)
        rows nil)
  (foreach e lst
    (setq row (at-wire:row-from-entity e))
    (if row (setq rows (cons row rows))))
  (if rows (reverse rows) nil))

;;; ---------------------------------------------------------------
;;; 分组汇总
;;; ---------------------------------------------------------------

(defun at-wire:group-counts (rows key-field / groups found key)
  "内部：按字段 key-field 统计行数，返回 ((值 . 计数) ...)（保持首次出现顺序）。"
  "((值 . 整数) ...) 或 nil"
  "(at-wire:group-counts rows \"编码\")"
  (setq groups nil)
  (foreach row rows
    (setq key (at-wire:row-field row key-field))
    (setq found (assoc key groups))
    (if found
        (setq groups (subst (cons key (1+ (cdr found))) found groups))
      (setq groups (cons (cons key 1) groups))))
  (if groups (reverse groups) nil))

(defun at-wire:ai-bom (ents key-field / rows fields)
  "AI 调用入口：线束物料按 key-field（默认 \"编码\"）分组汇总，无交互。
返回 ((值 . 计数) ...)；无物料行返回 nil。"
  "((值 . 整数) ...) 或 nil"
  "(at-wire:ai-bom (at-wire:scan nil) \"编码\")"
  (setq fields (if (and (stringp key-field) (/= (at-wire:trim key-field) ""))
                   (at-wire:trim key-field)
                 "编码")
        rows (at-wire:rows-from-entities ents))
  (if rows (at-wire:group-counts rows fields) nil))

(defun at-wire:ai-bom-table (ents pt key-field / fields rows groups title header data
                             pair res key-str)
  "AI 调用入口：按 key-field（默认 \"编码\"）分组绘制物料统计表，
无交互；返回表格 ename，失败返回 nil。pt 为插入点。
优先调用 at-stat:make-table，不可用时回退 table:make（lazy require）。"
  "ename 或 nil"
  "(at-wire:ai-bom-table (at-wire:scan nil) '(0 0 0) \"编码\")"
  (if (null pt)
      nil
    (progn
      (setq fields (if (and (stringp key-field) (/= (at-wire:trim key-field) ""))
                       (at-wire:trim key-field)
                     "编码")
            rows (at-wire:rows-from-entities ents)
            groups (if rows (at-wire:group-counts rows fields) nil)
            title "线束物料统计"
            header (list fields "数量")
            data nil)
      (foreach pair groups
        (setq key-str (if (stringp (car pair))
                          (car pair)
                        (vl-princ-to-string (car pair))))
        (setq data (append data
                           (list (list key-str (itoa (cdr pair)))))))
      (if (null data)
          (progn (princ "\nat-wire: 无物料数据，未绘制表格。") nil)
        (progn
          (setq res nil)
          (if (null at-stat:make-table) (at-wire:try-require 'at-stat:*))
          (if at-stat:make-table
              (progn
                (setq res (vl-catch-all-apply 'at-stat:make-table
                                              (list title header data pt)))
                (if (vl-catch-all-error-p res) (setq res nil))))
          (if (null res)
              (progn
                (if (null table:make) (at-wire:try-require 'table:*))
                (if table:make
                    (progn
                      (setq res (vl-catch-all-apply 'table:make
                                                    (list pt title header data)))
                      (if (vl-catch-all-error-p res) (setq res nil))))))
          (if res res nil))))))

;;; ---------------------------------------------------------------
;;; 目录 CSV / 匹配 / 自动补全属性
;;; ---------------------------------------------------------------

(defun at-wire:csv-split (line / out cur i n ch inq)
  "内部：解析一行 CSV（支持双引号包裹与双引号转义）。"
  "字段列表"
  "(at-wire:csv-split \"a,b\") => (\"a\" \"b\")"
  (setq out nil cur "" i 1 n (strlen line) inq nil)
  (while (<= i n)
    (setq ch (substr line i 1))
    (cond
      ((= ch "\"")
       (if inq
           (progn
             (if (and (< i n) (= (substr line (1+ i) 1) "\""))
                 (setq cur (strcat cur "\"")
                       i (1+ i))
               (setq inq nil)))
         (setq inq T)))
      ((and (= ch ",") (not inq))
       (setq out (cons cur out)
             cur ""))
      (t (setq cur (strcat cur ch))))
    (setq i (1+ i)))
  (setq out (cons cur out))
  (reverse out))

(defun at-wire:catalog-load (file / fp line header rows vals row i n)
  "读取线束物料目录 CSV（UTF-8，首行表头），返回行 alist 列表。
每行以表头字段名为字符串键。文件不存在或打不开返回 nil。"
  "行 alist 列表或 nil"
  "(at-wire:catalog-load \"d:/wire-catalog.csv\")"
  (if (or (null file) (not (stringp file)) (= (at-wire:trim file) ""))
      nil
    (progn
      (setq fp (open (at-wire:trim file) "r"))
      (if (null fp)
          (progn
            (princ (strcat "\nat-wire: 无法打开目录文件 " file))
            nil)
        (progn
          (setq line (read-line fp))
          (if (null line)
              (progn (close fp) nil)
            (progn
              (setq header (mapcar 'at-wire:trim (at-wire:csv-split line))
                    rows nil
                    n (length header))
              (while (setq line (read-line fp))
                (if (/= (at-wire:trim line) "")
                    (progn
                      (setq vals (at-wire:csv-split line)
                            row nil
                            i 0)
                      (while (< i n)
                        (setq row (cons (cons (nth i header)
                                              (if (< i (length vals))
                                                  (at-wire:trim (nth i vals))
                                                ""))
                                        row)
                              i (1+ i)))
                      (setq rows (cons (reverse row) rows)))))
              (close fp)
              (if rows (reverse rows) nil))))))))

(defun at-wire:catalog-match (code catalog / hit row fld val)
  "在目录行表中按编码/型号/规格/名称查找匹配行（不区分大小写）。"
  "行 alist 或 nil"
  "(at-wire:catalog-match \"W-001\" catalog)"
  (setq hit nil)
  (if (and (stringp code) (/= (at-wire:trim code) "") (listp catalog))
      (foreach row catalog
        (if (null hit)
            (foreach fld '("编码" "型号" "规格" "名称")
              (setq val (at-wire:row-field row fld))
              (if (and (null hit) (/= val "")
                       (= (strcase val) (strcase (at-wire:trim code))))
                  (setq hit row))))))
  hit)

(defun at-wire:catalog-rows (catalog / path)
  "内部：把目录参数（行表 / CSV 路径 / nil）统一成行表。"
  "行 alist 列表或 nil"
  "(at-wire:catalog-rows catalog)"
  (cond
    ((and (listp catalog) catalog) catalog)
    ((and (stringp catalog) (/= (at-wire:trim catalog) ""))
     (at-wire:catalog-load (at-wire:trim catalog)))
    (t
     (setq path (at-wire:trim (@:get-config '@wire:catalog-file)))
     (if (/= path "") (at-wire:catalog-load path) nil))))

(defun at-wire:ai-catalog-match (code catalog / rows)
  "AI 调用入口：按编码/型号查找目录行，返回行 alist 或 nil。
catalog 可为行 alist 表 / CSV 路径 / nil（nil 读取配置 @wire:catalog-file）。"
  "行 alist 或 nil"
  "(at-wire:ai-catalog-match \"W-001\" nil)"
  (setq rows (at-wire:catalog-rows catalog))
  (if (null rows)
      (progn
        (if (and (null catalog)
                 (= (at-wire:trim (@:get-config '@wire:catalog-file)) ""))
            (princ "\nat-wire: 未配置 @wire:catalog-file，也没有传入目录表。"))
        nil)
    (at-wire:catalog-match code rows)))

(defun at-wire:tag-matches-p (attr-tag wanted / grp)
  "内部：属性标签是否匹配指定标签/规范名（大小写不敏感 + 别名）。"
  "T 或 nil"
  "(at-wire:tag-matches-p \"端点1\" \"E1\") => T"
  (cond
    ((or (null attr-tag) (null wanted)) nil)
    ((= (strcase (at-wire:trim attr-tag)) (strcase (at-wire:trim wanted))) T)
    (t
     (setq grp (at-wire:alias-list wanted))
     (if (and grp (at-wire:member-ci (at-wire:trim attr-tag) grp)) T nil))))

(defun at-wire:set-attrib (ent tag value / e ed typ sub pair val changed)
  "把图元中匹配 tag（大小写不敏感 + 别名）的属性值设为 value。
只修改已有属性（不新增属性），成功修改返回 T，否则 nil。"
  "T 或 nil"
  "(at-wire:set-attrib (car (entsel)) \"编码\" \"W-001\")"
  (setq e (at-wire:to-ename ent)
        val (if (stringp value) value (vl-princ-to-string value))
        changed nil)
  (if (null e)
      nil
    (progn
      (setq ed (entget e)
            typ (cdr (assoc 0 ed)))
      (cond
        ((= typ "ATTRIB")
         (if (at-wire:tag-matches-p (cdr (assoc 2 ed)) tag)
             (progn
               (setq pair (assoc 1 ed))
               (if pair
                   (setq ed (subst (cons 1 val) pair ed))
                 (setq ed (append ed (list (cons 1 val)))))
               (if (entmod ed) (setq changed T)))))
        ((= typ "INSERT")
         (setq sub (entnext e))
         (while (and sub
                     (setq ed (entget sub))
                     (= "ATTRIB" (cdr (assoc 0 ed))))
           (if (at-wire:tag-matches-p (cdr (assoc 2 ed)) tag)
               (progn
                 (setq pair (assoc 1 ed))
                 (if pair
                     (setq ed (subst (cons 1 val) pair ed))
                   (setq ed (append ed (list (cons 1 val)))))
                 (if (entmod ed) (setq changed T))))
           (setq sub (entnext sub)))))
      (if changed
          (progn (entupd e) T)
        nil))))

(defun at-wire:attrib-entities (e / sub ed out)
  "内部：取 INSERT 下已有 ATTRIB 的 DXF 列表（entget 结果），无属性返回 nil。"
  "DXF 列表或 nil"
  "(at-wire:attrib-entities (car (entsel)))"
  (setq sub (entnext e)
        out nil)
  (while (and sub
              (setq ed (entget sub))
              (= "ATTRIB" (cdr (assoc 0 ed))))
    (setq out (cons ed out)
          sub (entnext sub)))
  (if out (reverse out) nil))

(defun at-wire:dxf-strip-entity (ed / out p)
  "内部：去掉图元 DXF 中的句柄/属主/扩展字典等运行时组码，供 entmake 复用。"
  "DXF 列表"
  "(at-wire:dxf-strip-entity (entget (entlast)))"
  (setq out nil)
  (foreach p ed
    (if (not (member (car p) '(-1 5 330 102 360)))
        (setq out (cons p out))))
  (reverse out))

(defun at-wire:attrib-height (attribs / h v)
  "内部：从已有 ATTRIB DXF 列表推断文字高度（无则 2.5）。"
  "实数"
  "(at-wire:attrib-height (at-wire:attrib-entities (car (entsel))))"
  (setq h nil)
  (foreach a attribs
    (setq v (cdr (assoc 40 a)))
    (if (and (null h) (numberp v) (> v 0.0))
        (setq h v)))
  (if h h 2.5))

(defun at-wire:attrib-style (attribs / s v)
  "内部：从已有 ATTRIB DXF 列表取文字样式名（无则 Standard）。"
  "字符串"
  "(at-wire:attrib-style (at-wire:attrib-entities (car (entsel))))"
  (setq s nil)
  (foreach a attribs
    (setq v (cdr (assoc 7 a)))
    (if (and (null s) (stringp v) (/= (at-wire:trim v) ""))
        (setq s v)))
  (if s s "Standard"))

(defun at-wire:next-attrib-point (ed attribs height / base minx miny p z)
  "内部：计算新增 ATTRIB 的插入点（置于已有属性下方，无属性用块插入点）。"
  "三维点"
  "(at-wire:next-attrib-point ed nil 2.5)"
  (setq base (cdr (assoc 10 ed)))
  (if (not (listp base)) (setq base '(0.0 0.0 0.0)))
  (setq z (if (numberp (caddr base)) (caddr base) 0.0)
        minx nil
        miny nil)
  (foreach a attribs
    (setq p (cdr (assoc 10 a)))
    (if (listp p)
        (progn
          (if (null minx) (setq minx (car p)) (setq minx (min minx (car p))))
          (if (null miny) (setq miny (cadr p)) (setq miny (min miny (cadr p)))))))
  (if (and minx miny)
      (list minx (- miny (* height 1.6)) z)
    (list (car base) (cadr base) z)))

(defun at-wire:new-attrib-dxf (tag value pt height style layer)
  "内部：构造新增 ATTRIB 的 entmake DXF 列表（可见、可编辑）。"
  "DXF 列表"
  "(at-wire:new-attrib-dxf \"供应商\" \"示例厂\" '(0 0 0) 2.5 \"Standard\" \"0\")"
  (list '(0 . "ATTRIB")
        '(100 . "AcDbEntity")
        (cons 8 layer)
        '(100 . "AcDbText")
        (cons 10 pt)
        (cons 40 height)
        (cons 1 value)
        '(50 . 0.0)
        '(41 . 1.0)
        '(51 . 0.0)
        (cons 7 style)
        '(71 . 0)
        '(72 . 0)
        (cons 11 pt)
        '(100 . "AcDbAttribute")
        (cons 2 tag)
        '(70 . 0)
        '(73 . 0)
        '(74 . 0)))

(defun at-wire:ref-add-attrib-activex (e tag val / obj pt res)
  "内部：尝试用 ActiveX AddAttribute 给块参照追加属性，成功返回 T。"
  "T 或 nil"
  "(at-wire:ref-add-attrib-activex (car (entsel)) \"供应商\" \"示例厂\")"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (or (null obj) (vl-catch-all-error-p obj))
      nil
    (progn
      (setq pt (cdr (assoc 10 (entget e))))
      (if (not (listp pt)) (setq pt '(0.0 0.0 0.0)))
      (setq res (vl-catch-all-apply
                 'vla-AddAttribute
                 (list obj 2.5 0 (strcat tag ":")
                       (vlax-3d-point pt) tag val)))
      (if (or (null res) (vl-catch-all-error-p res))
          nil
        (progn (entupd e) T)))))

(defun at-wire:rebuild-with-attribs (e specs / ed attribs height style layer ed2
                                     ok newins allattribs pt d tag val sub aed)
  "内部：用 entmake 重建 INSERT 并追加缺失 ATTRIB（ActiveX 不可用时的回退）。
成功返回新 INSERT ename（旧块参照已替换），失败返回 nil 且不改动原图元。"
  "ename 或 nil"
  "(at-wire:rebuild-with-attribs (car (entsel)) '((\"供应商\" . \"示例厂\")))"
  (setq ed (entget e)
        attribs (at-wire:attrib-entities e)
        height (at-wire:attrib-height attribs)
        style (at-wire:attrib-style attribs)
        layer (cdr (assoc 8 ed)))
  (if (not (stringp layer)) (setq layer (getvar "CLAYER")))
  (setq ed2 (at-wire:dxf-strip-entity ed))
  (if (assoc 66 ed2)
      (setq ed2 (subst (cons 66 1) (assoc 66 ed2) ed2))
    (setq ed2 (append ed2 (list (cons 66 1)))))
  (setq ok (entmake ed2))
  (if (null ok)
      nil
    (progn
      (setq newins (entlast)
            allattribs attribs)
      (if (or (null newins)
              (/= "INSERT" (cdr (assoc 0 (entget newins)))))
          (setq ok nil))
      (foreach aed attribs
        (if (and ok (null (entmake (at-wire:dxf-strip-entity aed))))
            (setq ok nil)))
      (foreach sp specs
        (if ok
            (progn
              (setq tag (car sp)
                    val (cdr sp)
                    pt (at-wire:next-attrib-point ed allattribs height)
                    d (at-wire:new-attrib-dxf tag val pt height style layer))
              (if (entmake d)
                  (setq allattribs (append allattribs (list d)))
                (setq ok nil)))))
      (if (and ok
               (null (entmake (list '(0 . "SEQEND")
                                    '(100 . "AcDbEntity")
                                    (cons 8 layer)
                                    '(100 . "AcDbSequenceEnd")))))
          (setq ok nil))
      (if ok
          (progn
            (setq sub (entget newins))
            (if (and sub (= "INSERT" (cdr (assoc 0 sub))))
                (progn (entdel e) (entupd newins) newins)
              (setq ok nil)))
        (progn
          (if (and newins
                   (setq sub (entget newins))
                   (= "INSERT" (cdr (assoc 0 sub))))
              (entdel newins))
          nil)))))

(defun at-wire:append-attribs (ent specs / e attrs clean sp tag val existing
                               pt attribs height allattribs failed remaining newent)
  "给块参照追加缺失 ATTRIB（已存在同名/别名属性则跳过，不覆盖值）。
优先 ActiveX AddAttribute，失败回退 entmake 重建块参照。
成功返回 INSERT ename（回退重建时为新 ename），失败返回 nil。"
  "ename 或 nil"
  "(at-wire:append-attribs (car (entsel)) '((\"供应商\" . \"示例厂\")))"
  (setq e (at-wire:to-ename ent))
  (if (or (null e)
          (/= "INSERT" (cdr (assoc 0 (entget e)))))
      nil
    (progn
      (setq attrs (at-wire:attribs e)
            clean nil)
      (foreach sp specs
        (setq tag (if (stringp (car sp)) (at-wire:trim (car sp)) "")
              val (if (stringp (cdr sp))
                      (cdr sp)
                    (vl-princ-to-string (cdr sp))))
        (if (and (/= tag "")
                 (null (at-wire:attr-by-tag attrs tag)))
            (setq clean (append clean (list (cons tag val))))))
      (cond
        ((null clean) e)
        (t
         (setq failed nil
               allattribs (at-wire:attrib-entities e)
               height (at-wire:attrib-height allattribs)
               pt (at-wire:next-attrib-point (entget e) allattribs height)
               remaining clean)
         (foreach sp clean
           (if (null failed)
               (if (at-wire:ref-add-attrib-activex e (car sp) (cdr sp))
                   (setq remaining (cdr remaining))
                 (setq failed T))))
         (if (null failed)
             (progn (entupd e) e)
           (progn
             (setq newent (at-wire:rebuild-with-attribs e remaining))
             newent)))))))

(defun at-wire:autofill-fields ()
  "返回 ai-autofill 参与补全的目录字段名列表。"
  "字符串列表"
  "(at-wire:autofill-fields)"
  '("编码" "名称" "规格" "供应商" "线径" "颜色" "长度" "线号" "数量"))

(defun at-wire:autofill-plan (attrs row / sets adds fld val cur)
  "纯逻辑：根据块属性 alist 与目录行计算补全计划。
返回 alist：(\"set\" . ((字段 . 值) ...)) 为已有空值属性，
(\"add\" . ((标签 . 值) ...)) 为缺失需新增 ATTRIB 的属性。"
  "alist"
  "(at-wire:autofill-plan attrs row)"
  (setq sets nil
        adds nil)
  (foreach fld (at-wire:autofill-fields)
    (setq val (at-wire:row-field row fld))
    (if (/= val "")
        (progn
          (setq cur (at-wire:attr-by-tag attrs fld))
          (cond
            ((null cur)
             (setq adds (cons (cons fld val) adds)))
            ((= (at-wire:trim cur) "")
             (setq sets (cons (cons fld val) sets)))))))
  (list (cons "set" (reverse sets))
        (cons "add" (reverse adds))))

(defun at-wire:add-attrib (ent tag value / e val attrs cur)
  "写入属性：属性存在时改值，缺失时新增 ATTRIB（不修改块定义）。
成功返回 T，否则 nil。"
  "T 或 nil"
  "(at-wire:add-attrib (car (entsel)) \"供应商\" \"示例厂\")"
  (setq e (at-wire:to-ename ent)
        val (if (stringp value) value (vl-princ-to-string value)))
  (if (and e (stringp tag) (/= (at-wire:trim tag) ""))
      (progn
        (setq attrs (at-wire:attribs e)
              cur (at-wire:attr-by-tag attrs tag))
        (cond
          (cur (at-wire:set-attrib e tag val))
          ((= "ATTRIB" (cdr (assoc 0 (entget e))))
           (at-wire:set-attrib e tag val))
          (t
           (if (at-wire:append-attribs e
                                       (list (cons (at-wire:trim tag) val)))
               T
             nil))))
    nil))

(defun at-wire:ai-autofill (ent catalog / rows attrs code row count plan
                             sets adds sp newent)
  "AI 调用入口：按目录行补全块属性：已有为空的属性改值，缺失的属性新增 ATTRIB。
返回被修改/新增的属性数量。catalog 可为行 alist 表 / CSV 路径 / nil
（读取配置 @wire:catalog-file）。块上编码缺省时用名称匹配。
注：采用 ActiveX 新增失败时会重建块参照，调用方持有的旧 ename 可能失效。"
  "整数"
  "(at-wire:ai-autofill (car (entsel)) nil)"
  (setq rows (at-wire:catalog-rows catalog))
  (cond
    ((null rows)
     (princ "\nat-wire: 无可用目录（检查 @wire:catalog-file 或传入目录表）。")
     0)
    (t
     (setq attrs (at-wire:attribs ent)
           code (at-wire:trim (at-wire:attr-or attrs "编码" ""))
           count 0)
     (if (= code "")
         (setq code (at-wire:trim (at-wire:attr-or attrs "名称" ""))))
     (cond
       ((= code "")
        (princ "\nat-wire: 对象缺少编码/名称，无法匹配目录。")
        0)
       (t
        (setq row (at-wire:catalog-match code rows))
        (cond
          ((null row)
           (princ (strcat "\nat-wire: 目录中未找到匹配项: " code))
           0)
          (t
           (setq plan (at-wire:autofill-plan attrs row)
                 sets (cdr (assoc "set" plan))
                 adds (cdr (assoc "add" plan)))
           (foreach sp sets
             (if (at-wire:set-attrib ent (car sp) (cdr sp))
                 (setq count (1+ count))))
           (if adds
               (progn
                 (setq newent (at-wire:append-attribs ent adds))
                 (if newent
                     (setq count (+ count (length adds))
                           ent newent))))
           count)))))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-wire:bom (/ ss res pair)
  "交互入口：选择线束块，按编码分组汇总物料数量并打印结果。"
  "分组 alist 或 nil"
  "(at-wire:bom)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq res (at-wire:ai-bom ss "编码"))
      (princ (strcat "\n物料分组（编码）: " (itoa (length res)) " 组"))
      (foreach pair res
        (princ (strcat "\n  "
                       (if (stringp (car pair))
                           (car pair)
                         (vl-princ-to-string (car pair)))
                       " x " (itoa (cdr pair)))))
      res)))

(defun at-wire:bom-show (/ ss pt res)
  "交互入口：选择线束块并指定插入点，按编码分组绘制物料表。"
  "表格 ename 或 nil"
  "(at-wire:bom-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq pt (getpoint "\n表格插入点: "))
      (if pt
          (progn
            (setq res (at-wire:ai-bom-table ss pt "编码"))
            res)
        nil))))
