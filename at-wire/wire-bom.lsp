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

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-wire:bom-types ()
  "参与物料统计的线束对象类型列表。"
  "字符串列表"
  "(at-wire:bom-types)"
  '("连接器" "虚拟连接器" "护套" "电线" "附件" "管" "物料"))

(defun at-wire:row-field (row key / pair)
  "取物料行 alist 中字段值（去空白），不存在返回空串。"
  "字符串"
  "(at-wire:row-field row \"编码\")"
  (setq pair (assoc key row))
  (if pair (at-wire:trim (cdr pair)) ""))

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

(defun at-wire:ai-autofill (ent catalog / rows attrs code row count val fld cur)
  "AI 调用入口：按目录行补全块属性（仅填补当前为空的已有属性），
返回被修改的属性数量。catalog 可为行 alist 表 / CSV 路径 / nil
（读取配置 @wire:catalog-file）。块上编码缺省时用名称匹配。"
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
           (foreach pair row
             (setq fld (car pair)
                   val (at-wire:trim (cdr pair)))
             (cond
               ((and (member fld '("编码" "名称" "规格" "供应商" "线径"
                                   "颜色" "长度" "线号" "数量"))
                     (/= val ""))
                (setq cur (at-wire:attrib ent fld))
                (cond
                  ((and (or (null cur) (= (at-wire:trim cur) ""))
                        (at-wire:set-attrib ent fld val))
                   (setq count (1+ count)))))))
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
