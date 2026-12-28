;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 图块 / 目录 → LISP 源码（批量导出）
;;
;; 与 embed.lsp 的区别：
;;   embed.lsp        导出“当前图中已有”的单个块定义；
;;   source-export    批量读取 dwg 文件（临时插入），把每个 dwg 的模型空间内容
;;                    导出为同名块定义，并递归导出嵌套块，最后生成 Lisp 源码。
;;
;; 生成的源码不依赖 @lisp 内核，可单独分发；块定义用 entmake 重建。
;; 用法见 @block:ai-blocks->lisp 的 docstring。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:add-menu (strcat (_ "Block") "2") (_ "Batch blocks to Lisp source") "(@block:blocks->lisp)")

;; 默认重建函数前缀，可用 @block:ai-blocks->lisp 的 prefix 参数覆盖
(setq @block:*export-prefix* "MakeBlock-")

;; 允许进入源码的图元类型（未列出的类型跳过并记录）
(setq @block:*export-types*
      '("LINE" "CIRCLE" "ARC" "LWPOLYLINE" "POLYLINE" "VERTEX" "SEQEND"
        "TEXT" "MTEXT" "SOLID" "POINT" "INSERT" "ATTRIB" "ATTDEF"
        "ELLIPSE" "SPLINE" "HATCH" "3DFACE" "TRACE" "SHAPE"))

;; 单次导出使用的动态状态
(setq @block:*exp-seen* nil)
(setq @block:*exp-order* nil)
(setq @block:*exp-fns* nil)
(setq @block:*exp-blocks* nil)
(setq @block:*exp-fnmap* nil)
(setq @block:*exp-dups* nil)
(setq @block:*exp-entries* nil)
(setq @block:*exp-prefix* "MakeBlock-")
(setq @block:*exp-skipped* nil)

(defun @block:export-str (s / i c out)
  "把字符串转成可嵌入 Lisp 源码的双引号形式。"
  "字符串"
  "(@block:export-str \"A\\\"B\")"
  (if (null s)
      "\"\""
      (progn
        (setq out "\"" i 1)
        (while (<= i (strlen s))
          (setq c (substr s i 1))
          (cond
            ((= c "\\") (setq out (strcat out "\\\\")))
            ((= c "\"") (setq out (strcat out "\\\"")))
            (t (setq out (strcat out c))))
          (setq i (1+ i)))
        (strcat out "\""))))

(defun @block:export-sym (s / i c code out)
  "把任意字符串转成合法的 AutoLISP 符号名片段。
保留字母、数字、下划线、连字符、$ 和非 ASCII 字符，其余替换为下划线。"
  "字符串"
  "(@block:export-sym \"门 01\")"
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (setq code (ascii c))
    (cond
      ((or (and (>= code 48) (<= code 57))
           (and (>= code 65) (<= code 90))
           (and (>= code 97) (<= code 122))
           (= code 95) (= code 45) (= code 36) (> code 127))
       (setq out (strcat out c)))
      (t (setq out (strcat out "_"))))
    (setq i (1+ i)))
  (cond
    ((= out "") (setq out "BLOCK"))
    ((or (and (>= (ascii (substr out 1 1)) 48)
              (<= (ascii (substr out 1 1)) 57))
         (= (substr out 1 1) "-"))
     (setq out (strcat "_" out))))
  out)

(defun @block:export-block-name (name / i c out)
  "把文件名转成合法的块名（去掉块名禁用字符）。"
  "字符串"
  "(@block:export-block-name \"门,01\")"
  (setq out "" i 1)
  (while (<= i (strlen name))
    (setq c (substr name i 1))
    (cond
      ((vl-string-search c "*?<>/\\\":;=,|") (setq out (strcat out "_")))
      (t (setq out (strcat out c))))
    (setq i (1+ i)))
  (setq out (vl-string-trim " " out))
  (cond ((= out "") "BLOCK")
        ((= (substr out 1 1) "*") (strcat "B_" (substr out 2)))
        (t out)))

(defun @block:export-unique-name (base used / i try done)
  "生成不重复名字，返回名字；调用方负责把结果加入 used。"
  "字符串"
  "(@block:export-unique-name \"A\" '(\"A\" \"A_2\"))"
  (setq i 1 try base done nil)
  (while (and (not done) (< i 1000))
    (cond
      ((not (member (strcase try) used)) (setq done t))
      (t (setq i (1+ i) try (strcat base "_" (itoa i))))))
  try)

(defun @block:export-skip-block-p (name / rec flags)
  "判断块是否应跳过：匿名块、布局、外部参照、不存在的块。
外部参照用块记录组码 70 的 4/8/16/32/64 位判断；部分 CAD 的普通块
也会写组码 1（不是 xref 路径），不能只看组码 1。"
  "T 或 nil"
  "(@block:export-skip-block-p \"*U1\")"
  (cond
    ((null name) t)
    ((= (substr name 1 1) "*") t)
    ((null (setq rec (tblobjname "block" name))) t)
    (t
     (setq rec (entget rec))
     (setq flags (cdr (assoc 70 rec)))
     (if (null flags) (setq flags 0))
     (or (/= 0 (logand 4 flags))
         (/= 0 (logand 8 flags))
         (/= 0 (logand 16 flags))
         (/= 0 (logand 32 flags))
         (/= 0 (logand 64 flags))))))

(defun @block:export-clean-dxf (dxf / res x code skip)
  "去掉句柄/所有者/反应器/XData/布局等不应进入 entmake 的组码。"
  "DXF 点对表"
  "(@block:export-clean-dxf (entget (car (entsel))))"
  (setq res nil skip nil)
  (foreach x dxf
    (setq code (car x))
    (cond
      (skip
       (if (and (= code 102) (= (cdr x) "}"))
           (setq skip nil)))
      ((and (= code 102) (= (substr (cdr x) 1 1) "{"))
       (setq skip t))
      ((member code '(-1 5 330 360 -2 102 67 410 347 348 390))
       nil)
      ((and (numberp code) (>= code 1000) (<= code 1071))
       nil)
      (t (setq res (cons x res)))))
  (reverse res))

(defun @block:export-note-skip (typ)
  "记录被跳过的图元类型。"
  "T"
  "(@block:export-note-skip \"VIEWPORT\")"
  (if (and typ (not (member typ @block:*exp-skipped*)))
      (setq @block:*exp-skipped* (cons typ @block:*exp-skipped*)))
  t)

(defun @block:export-deps (name / e dxf typ blk out)
  "取块定义内引用的嵌套块名（保持出现顺序，跳过匿名/外部参照）。"
  "字符串列表"
  "(@block:export-deps \"DOOR\")"
  (setq out nil)
  (if (tblobjname "block" name)
      (progn
        (setq e (entnext (tblobjname "block" name)))
        (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
          (setq dxf (entget e))
          (setq typ (cdr (assoc 0 dxf)))
          (if (= typ "INSERT")
              (progn
                (setq blk (cdr (assoc 2 dxf)))
                (if (and (not (@block:export-skip-block-p blk))
                         (not (member blk out)))
                    (setq out (append out (list blk))))))
          (setq e (entnext e)))))
  out)

(defun @block:export-att-p (dxf)
  "判断 INSERT 是否带后续 ATTRIB 序列（组码 66=1）。"
  "T 或 nil"
  "(@block:export-att-p (entget (car (entsel))))"
  (if (and (assoc 66 dxf) (= 1 (cdr (assoc 66 dxf)))) t nil))

(defun @block:export-entities (name / e dxf typ blk out att-mode poly-mode)
  "取块定义内实体的清理后 DXF 表；跳过布局、视口、外部参照、标注块。"
  "DXF 表列表"
  "(@block:export-entities \"DOOR\")"
  (setq out nil att-mode nil poly-mode nil)
  (if (tblobjname "block" name)
      (progn
        (setq e (entnext (tblobjname "block" name)))
        (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
          (setq dxf (entget e))
          (setq typ (cdr (assoc 0 dxf)))
          (cond
            ((= typ "ATTRIB")
             (if (= att-mode "keep")
                 (setq out (cons (@block:export-clean-dxf dxf) out))))
            ((= typ "VERTEX")
             (if (= poly-mode "keep")
                 (setq out (cons (@block:export-clean-dxf dxf) out))))
            ((= typ "SEQEND")
             (cond
               ((= att-mode "keep")
                (setq out (cons (@block:export-clean-dxf dxf) out)))
               ((= poly-mode "keep")
                (setq out (cons (@block:export-clean-dxf dxf) out)))
               (t nil))
             (setq att-mode nil poly-mode nil))
            ((= typ "INSERT")
             (setq poly-mode nil)
             (setq blk (cdr (assoc 2 dxf)))
             (cond
               ((@block:export-skip-block-p blk)
                (@block:export-note-skip blk)
                (setq att-mode (if (@block:export-att-p dxf) "drop" nil)))
               (t
                (setq out (cons (@block:export-clean-dxf dxf) out))
                (setq att-mode (if (@block:export-att-p dxf) "keep" nil)))))
            ((= typ "POLYLINE")
             (setq att-mode nil)
             (cond
               ((member typ @block:*export-types*)
                (setq out (cons (@block:export-clean-dxf dxf) out))
                (setq poly-mode "keep"))
               (t
                (@block:export-note-skip typ)
                (setq poly-mode "drop"))))
            (t
             (setq att-mode nil poly-mode nil)
             (cond
               ((= typ "VIEWPORT") (@block:export-note-skip typ))
               ((= typ "DIMENSION") (@block:export-note-skip typ))
               ((member typ @block:*export-types*)
                (setq out (cons (@block:export-clean-dxf dxf) out)))
               (t (@block:export-note-skip typ)))))
          (setq e (entnext e)))))
  (reverse out))

(defun @block:export-record-name (rec name / lay flags base)
  "把 BLOCK 记录改名并整理为可 entmake 的形式。"
  "DXF 点对表"
  "(@block:export-record-name nil \"DOOR\")"
  (setq lay (cdr (assoc 8 rec)))
  (setq flags (cdr (assoc 70 rec)))
  (setq base (cdr (assoc 10 rec)))
  (list (cons 0 "BLOCK")
        (cons 100 "AcDbEntity")
        (cons 8 (if lay lay "0"))
        (cons 100 "AcDbBlockBegin")
        (cons 2 name)
        (cons 70 (logand 2 (if flags flags 0)))
        (cons 10 (if base base '(0.0 0.0 0.0)))
        (cons 3 name)))

(defun @block:export-record (name)
  "取块表记录并整理为可 entmake 的 BLOCK 记录。"
  "DXF 点对表"
  "(@block:export-record \"DOOR\")"
  (@block:export-record-name (entget (tblobjname "block" name)) name))

(defun @block:export-put (dxf code val / x out)
  "替换 DXF 表中的指定组码值（保持原有位置）。"
  "DXF 点对表"
  "(@block:export-put '((0 . \"BLOCK\") (70 . 0)) 70 2)"
  (setq out nil)
  (foreach x dxf
    (if (= (car x) code)
        (setq out (cons (cons code val) out))
      (setq out (cons x out))))
  (reverse out))

(defun @block:export-has-attdef (ents / res)
  "判断实体列表里是否含 ATTDEF。"
  "T 或 nil"
  "(@block:export-has-attdef nil)"
  (setq res nil)
  (foreach dxf ents
    (if (= (cdr (assoc 0 dxf)) "ATTDEF")
        (setq res t)))
  res)

(defun @block:export-collect (name)
  "递归收集块及嵌套块，依赖在前、自身在后，写入全局顺序表。"
  "T"
  "(@block:export-collect \"DOOR\")"
  (if (and name
           (not (member (strcase name) @block:*exp-seen*))
           (not (@block:export-skip-block-p name)))
      (progn
        (setq @block:*exp-seen* (cons (strcase name) @block:*exp-seen*))
        (foreach dep (@block:export-deps name)
          (@block:export-collect dep))
        (setq @block:*exp-order* (append @block:*exp-order* (list name)))))
  t)

(defun @block:export-block-snapshot (/ blocks item res)
  "取当前图中所有块名（小写），用于插入前后的差异清理。"
  "字符串列表"
  "(@block:export-block-snapshot)"
  (setq res nil)
  (setq blocks (vla-get-Blocks (vla-get-ActiveDocument (vlax-get-acad-object))))
  (vlax-for item blocks
    (setq res (cons (strcase (vla-get-Name item)) res)))
  res)

(defun @block:export-tmp-file (src / dir sep tmp n)
  "生成一个不与现有块/文件重名的临时 dwg 路径。"
  "字符串或 nil"
  "(@block:export-tmp-file \"C:/lib/door.dwg\")"
  (setq dir (getvar "TEMPPATH"))
  (if (or (null dir) (= dir ""))
      (setq dir (vl-filename-directory src)))
  (setq dir (vl-string-right-trim "\\/" dir))
  ;; COM 的 InsertBlock 只认反斜杠路径；Windows 盘符/UNC 路径统一转换
  (if (or (and (>= (strlen dir) 2) (= (substr dir 2 1) ":"))
          (= (substr dir 1 2) "//")
          (findfile "C:\\"))
      (setq dir (vl-string-translate "/" "\\" dir)))
  (setq sep (if (vl-string-search "\\" dir) "\\" "/"))
  (setq n 1)
  (setq tmp (strcat dir sep "atlx" (itoa n) ".dwg"))
  (while (or (findfile tmp)
             (tblsearch "block" (vl-filename-base tmp)))
    (setq n (1+ n))
    (setq tmp (strcat dir sep "atlx" (itoa n) ".dwg")))
  tmp)

(defun @block:export-import (src / tmp ms res)
  "临时把 dwg 插入当前图（不弹对话框），返回 (块参照 . 临时文件)。"
  "点对表或 nil"
  "(@block:export-import \"C:/lib/door.dwg\")"
  (setq tmp (@block:export-tmp-file src))
  (cond
    ((null tmp) nil)
    ((null (vl-file-copy src tmp)) nil)
    (t
     (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))
     (setq res (vl-catch-all-apply
                'vla-InsertBlock
                (list ms (vlax-3d-point 0.0 0.0 0.0) tmp 1.0 1.0 1.0 0.0)))
     (cond
       ((or (null res) (vl-catch-all-error-p res))
        (if (findfile tmp) (vl-file-delete tmp))
        nil)
       (t (cons res tmp))))))

(defun @block:export-cleanup (snap / blocks names item n pass pending next)
  "删除本次插入产生、且不在 snap 中的块定义。"
  "T"
  "(@block:export-cleanup '(\"0\"))"
  (setq blocks (vla-get-Blocks (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq names nil)
  (vlax-for item blocks
    (if (not (member (strcase (vla-get-Name item)) snap))
        (setq names (cons (vla-get-Name item) names))))
  (setq pending names pass 0)
  (while (and pending (< pass 5))
    (setq next nil)
    (foreach n pending
      (setq item (vl-catch-all-apply 'vla-Item (list blocks n)))
      (cond
        ((vl-catch-all-error-p item)
         (setq next (cons n next)))
        ((vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list item)))
         (setq next (cons n next)))))
    (setq pending next pass (1+ pass)))
  t)

(defun @block:export-read-dwg (src / snap pair ref tmp ent bname data)
  "临时插入一个 dwg，取出其块及嵌套块的 DXF 数据后清理现场。"
  "点对表"
  "(@block:export-read-dwg \"C:/lib/door.dwg\")"
  (setq snap (@block:export-block-snapshot))
  (setq pair (@block:export-import src))
  (cond
    ((null pair)
     (list (cons "file" src) (cons "error" "insert-failed")))
    (t
     (setq ref (car pair) tmp (cdr pair))
     (setq ent (entlast))
     (cond
       ((or (null ent)
            (/= "INSERT" (cdr (assoc 0 (entget ent)))))
        (setq ent (vl-catch-all-apply 'vlax-vla-object->ename (list ref))))
       (t nil))
     (cond
       ((or (null ent) (vl-catch-all-error-p ent))
        (setq bname nil))
       (t (setq bname (cdr (assoc 2 (entget ent))))))
     (setq data nil)
     (if bname
         (progn
           (setq @block:*exp-seen* nil @block:*exp-order* nil)
           (@block:export-collect bname)
           (foreach bname @block:*exp-order*
             (setq data (cons (list bname
                                    (@block:export-record bname)
                                    (@block:export-entities bname))
                              data)))
           (setq data (reverse data))))
     (vl-catch-all-apply 'vla-Delete (list ref))
     (if (and ref (not (vlax-object-released-p ref)))
         (vlax-release-object ref))
     (if (findfile tmp) (vl-file-delete tmp))
     (@block:export-cleanup snap)
     (cond
       ((null data)
        (list (cons "file" src) (cons "error" "no-block")))
       (t (list (cons "file" src) (cons "data" data)))))))

(defun @block:export-layer-info (lay / rec col ltype)
  "取图层颜色与线型，供生成源码时恢复图层。"
  "点对表"
  "(@block:export-layer-info \"0\")"
  (setq col 7 ltype "Continuous")
  (if (setq rec (tblobjname "layer" lay))
      (progn
        (setq rec (entget rec))
        (if (assoc 62 rec) (setq col (abs (cdr (assoc 62 rec)))))
        (if (assoc 6 rec) (setq ltype (cdr (assoc 6 rec))))))
  (cons col ltype))

(defun @block:export-layers (ents / res lay)
  "收集实体列表里用到的图层名。"
  "字符串列表"
  "(@block:export-layers nil)"
  (setq res nil)
  (foreach dxf ents
    (setq lay (cdr (assoc 8 dxf)))
    (if (and lay (/= lay "0") (not (member lay res)))
        (setq res (cons lay res))))
  (reverse res))

(defun @block:export-ent-code (dxf)
  "把一个 DXF 表转成 (entmake '(...)) 源码行。"
  "字符串"
  "(@block:export-ent-code '((0 . \"POINT\") (10 0.0 0.0 0.0)))"
  (strcat "(entmake '" (vl-prin1-to-string dxf) ")"))

(defun @block:export-block-code (entry prefix helper
                                 / name rec ents deps fn cfn out dep dmap lay info)
  "生成单个块的重建函数与 create 函数源码行。"
  "字符串列表"
  "(@block:export-block-code nil \"MakeBlock-\" \"MakeBlock-Ensure-Layer\")"
  (setq name (car entry) rec (cadr entry) ents (caddr entry))
  (setq rec (@block:export-record-name rec name))
  (if (@block:export-has-attdef ents)
      (setq rec (@block:export-put rec 70
                                   (logior 2 (cdr (assoc 70 rec))))))
  (setq dmap (assoc (strcase name) @block:*exp-fnmap*))
  (cond
    (dmap (setq fn (cadr dmap) cfn (cddr dmap)))
    (t (setq fn (strcat prefix "Block")
             cfn (strcat "Create-" name))))
  (setq deps (@block:export-deps-from-ents ents))
  (setq out (list (strcat "(defun " fn " ()")
                  (strcat "  \"重建块 " name " 的块定义；已存在则直接返回块名。\"")
                  "  \"块名\""
                  (strcat "  \"(" fn ")\"")))
  (foreach lay (@block:export-layers ents)
    (setq info (@block:export-layer-info lay))
    (setq out (append out
                      (list (strcat "  (" helper " "
                                    (@block:export-str lay) " "
                                    (itoa (car info)) " "
                                    (@block:export-str (cdr info)) ")")))))
  (foreach dep deps
    (setq dmap (assoc (strcase dep) @block:*exp-fnmap*))
    (if dmap
        (setq out (append out (list (strcat "  (" (cadr dmap) ")"))))))
  (setq out (append out
                    (list (strcat "  (if (not (tblsearch \"block\" "
                                  (@block:export-str name) "))")
                          "      (progn")))
  (setq out (append out
                    (list (strcat "        " (@block:export-ent-code rec)))))
  (foreach dxf ents
    (setq out (append out
                      (list (strcat "        " (@block:export-ent-code dxf))))))
  (setq out (append out
                    (list
                     (strcat "        (entmake '((0 . \"ENDBLK\") "
                             "(100 . \"AcDbEntity\") (8 . \"0\") "
                             "(100 . \"AcDbBlockEnd\")))")
                     "        )"
                     "      )"
                     (strcat "  (if (tblsearch \"block\" "
                             (@block:export-str name) ") "
                             (@block:export-str name) " nil))")
                     ""
                     (strcat "(defun " cfn " (pt scl rot)")
                     (strcat "  \"确保块 " name " 已定义，并在 pt 插入一个参照；失败 nil。\"")
                     "  \"ename 或 nil\""
                     (strcat "  \"(" cfn " '(0.0 0.0 0.0) 1.0 0.0)\"")
                     (strcat "  (" fn ")")
                     "  (if (entmake (list '(0 . \"INSERT\")"
                     (strcat "                 (cons 2 " (@block:export-str name) ")")
                     "                 (cons 10 (if pt pt '(0.0 0.0 0.0)))"
                     "                 (cons 41 (if scl scl 1.0))"
                     "                 (cons 42 (if scl scl 1.0))"
                     "                 (cons 43 (if scl scl 1.0))"
                     "                 (cons 50 (if rot rot 0.0))))"
                     "      (entlast)"
                     "    nil))"
                     "")))
  out)

(defun @block:export-deps-from-ents (ents / res blk)
  "从已清理的实体 DXF 列表中取 INSERT 引用的块名。"
  "字符串列表"
  "(@block:export-deps-from-ents nil)"
  (setq res nil)
  (foreach dxf ents
    (if (= (cdr (assoc 0 dxf)) "INSERT")
        (progn
          (setq blk (cdr (assoc 2 dxf)))
          (if (and blk (not (member blk res)))
              (setq res (append res (list blk)))))))
  res)

(defun @block:export-helper-code (prefix / h)
  "生成确保图层存在的辅助函数源码。"
  "字符串列表"
  "(@block:export-helper-code \"MakeBlock-\")"
  (setq h (strcat prefix "Ensure-Layer"))
  (list (strcat "(defun " h " (lay col ltype)")
        "  \"确保图层存在（不存在时按原颜色/线型创建），返回图层名。\""
        "  \"图层名\""
        (strcat "  \"(" h " \\\"0\\\" 7 \\\"Continuous\\\")\"")
        "  (if (and lay (/= lay \"0\") (not (tblsearch \"layer\" lay)))"
        "      (entmake (list '(0 . \"LAYER\")"
        "                     '(100 . \"AcDbSymbolTableRecord\")"
        "                     '(100 . \"AcDbLayerTableRecord\")"
        "                     (cons 2 lay)"
        "                     '(70 . 0)"
        "                     (cons 62 (if col col 7))"
        "                     (cons 6 (if (and ltype (tblsearch \"ltype\" ltype))"
        "                                 ltype \"Continuous\")))))"
        "  lay)"))

(defun @block:export-source (entries prefix / out h name)
  "把已收集的块数据生成完整 Lisp 源码。"
  "字符串"
  "(@block:export-source nil \"MakeBlock-\")"
  (setq h (strcat prefix "Ensure-Layer"))
  (setq out (list ";;; -*- coding: utf-8 -*-"
                  ";;; 由 @lisp at-block 批量导出的块定义源码。"
                  (strcat ";;; 生成时间: " (rtos (getvar "CDATE") 2 6))
                  (strcat ";;; 块数量: " (itoa (length entries)))
                  ";;; 用法:"
                  ";;;   (load \"本文件.lsp\")"
                  (strcat ";;;   (" prefix "<块名>)  ; 重建块定义并返回块名")
                  ";;;   (Create-<块名> '(0.0 0.0 0.0) 1.0 0.0)  ; 重建后插入参照"
                  ""))
  (setq out (append out (@block:export-helper-code prefix)))
  (foreach name entries
    (setq out (append out (@block:export-block-code name prefix h))))
  (apply 'strcat
         (mapcar (function (lambda (x) (strcat x "\n"))) out)))

(defun @block:export-write (path text / fp)
  "以 UTF-8 写文件（运行时不支持时退回系统编码）。"
  "T 或 nil"
  "(@block:export-write \"C:/tmp/a.lsp\" \"(princ)\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (open path "w")))
  (cond
    ((null fp) nil)
    (t
     (princ text fp)
     (close fp)
     t)))

(defun @block:export-files (src / res f)
  "把文件/目录/列表参数展开为 dwg 文件列表。"
  "字符串列表"
  "(@block:export-files \"C:/lib/\")"
  (cond
    ((null src) nil)
    ((listp src)
     (setq res nil)
     (foreach f src
       (setq res (append res (@block:export-files f))))
     res)
    ((= (type src) 'STR)
     (cond
       ((vl-file-directory-p src)
        (setq res nil)
        (foreach f (vl-directory-files src nil 1)
          (if (and (not (member f '("." "..")))
                   (member (strcase (vl-filename-extension f))
                           '(".DWG" "DWG")))
              (setq res (append res
                                (list (strcat (vl-string-right-trim "\\/" src)
                                              "/" f))))))
        (vl-sort res (function (lambda (a b) (< a b)))))
       ((findfile src) (list (findfile src)))
       (t nil)))
    (t nil)))

(defun @block:export-add-entry (entry src top / name key fn cfn)
  "把一个块数据条目加入全局导出列表；同名块去重并记录。"
  "T 或 nil"
  "(@block:export-add-entry nil nil nil)"
  (setq name (car entry))
  (cond
    ((equal name (car top))
     (setq name (@block:export-block-name (vl-filename-base src))))
    (t nil))
  (setq key (strcase name))
  (cond
    ((member key @block:*exp-blocks*)
     (if (not (member name @block:*exp-dups*))
         (setq @block:*exp-dups* (append @block:*exp-dups* (list name))))
     nil)
    (t
     (setq fn (@block:export-unique-name
               (@block:export-sym (strcat @block:*exp-prefix* name))
               @block:*exp-fns*))
     (setq cfn (@block:export-unique-name
                (@block:export-sym (strcat "Create-" name))
                @block:*exp-fns*))
     (if (= (strcase fn) (strcase cfn))
         (setq cfn (@block:export-unique-name
                    (strcat cfn "-Insert") @block:*exp-fns*)))
     (setq @block:*exp-fns* (cons (strcase fn)
                                  (cons (strcase cfn) @block:*exp-fns*)))
     (setq @block:*exp-blocks* (cons key @block:*exp-blocks*))
     (setq @block:*exp-fnmap* (cons (cons key (cons fn cfn))
                                    @block:*exp-fnmap*))
     (setq @block:*exp-entries*
           (append @block:*exp-entries*
                   (list (list name (cadr entry) (caddr entry)))))
     t)))

(defun @block:ai-blocks->lisp (files-or-dir outfile prefix
                               / files src res pair data top entry)
  "AI 入口：批量把 dwg 文件（或目录）导出为可重建块定义的 Lisp 源码。
files-or-dir: dwg 文件路径、目录路径或文件列表。
outfile:      输出 .lsp 文件；为 nil 时返回源码字符串。
prefix:       重建函数前缀，默认 MakeBlock-（生成 (MakeBlock-<块名>)）。
返回点对表：file/source/blocks/count/duplicates/skipped/failed；无可导出块时 nil。
示例: (@block:ai-blocks->lisp \"C:/lib/doors\" \"C:/tmp/doors.lsp\" \"MakeBlock-\")"
  "点对表或 nil"
  "(@block:ai-blocks->lisp \"C:/lib/doors\" nil nil)"
  (setq files (@block:export-files files-or-dir))
  (cond
    ((null files)
     (princ "at-block: 未找到 dwg 文件")
     nil)
    (t
     (setq @block:*exp-prefix* (if (and prefix (/= prefix ""))
                                   (@block:export-sym prefix)
                                 @block:*export-prefix*))
     (setq @block:*exp-fns* nil
           @block:*exp-blocks* nil
           @block:*exp-fnmap* nil
           @block:*exp-skipped* nil
           @block:*exp-entries* nil
           @block:*exp-dups* nil)
     (setq res nil)
     (foreach src files
       (setq pair (@block:export-read-dwg src))
       (cond
         ((cdr (assoc "error" pair))
          (setq res (append res (list src))))
         (t
          (setq data (cdr (assoc "data" pair)))
          (setq top (car (reverse data)))
          (cond
            ((null top)
             (setq res (append res (list src))))
            (t
             (foreach entry data
               (@block:export-add-entry entry src top)))))))
     (cond
       ((null @block:*exp-entries*)
        (princ "at-block: 没有可导出的块")
        nil)
       (t
        (setq src (@block:export-source @block:*exp-entries*
                                        @block:*exp-prefix*))
        (setq res (list (cons "blocks" (mapcar 'car @block:*exp-entries*))
                        (cons "count" (length @block:*exp-entries*))
                        (cons "duplicates" @block:*exp-dups*)
                        (cons "skipped" (reverse @block:*exp-skipped*))
                        (cons "failed" res)))
        (cond
          ((null outfile)
           (append res (list (cons "source" src))))
          (t
           (if (and (vl-filename-directory outfile)
                    (not (vl-file-directory-p
                          (vl-filename-directory outfile))))
               (vl-mkdir (vl-filename-directory outfile)))
           (cond
             ((@block:export-write outfile src)
              (append res (list (cons "file" outfile))))
             (t
              (princ "at-block: 无法写入文件")
              nil)))))))))

(defun @block:blocks->lisp (/ f dir out prefix res)
  "交互：选择 dwg 或目录，批量导出为可重建块定义的 Lisp 源码。"
  "点对表或 nil"
  "(@block:blocks->lisp)"
  (@:help "选择一个 dwg 文件；取消后输入目录，批量导出为 Lisp 源码")
  (setq f (getfiled "选择 dwg 文件（取消则改为输入目录）" "" "dwg" 0))
  (if (null f)
      (setq dir (getstring T "输入 dwg 目录: ")))
  (cond
    ((and (null f) (or (null dir) (= dir "")))
     (princ "未选择文件或目录")
     nil)
    (t
     (setq out (getfiled "保存 Lisp 源码" "blocks.lsp" "lsp" 1))
     (cond
       ((null out) (princ "未指定输出文件") nil)
       (t
        (setq prefix (getstring T (strcat "函数名前缀 <"
                                          @block:*export-prefix* ">: ")))
        (if (or (null prefix) (= prefix ""))
            (setq prefix @block:*export-prefix*))
        (setq res (@block:ai-blocks->lisp (if f f dir) out prefix))
        (cond
          (res
           (princ (strcat "\n已生成 " (itoa (cdr (assoc "count" res)))
                          " 个块 → " (cdr (assoc "file" res))))
           res)
          (t (princ "\n导出失败") nil)))))))

(princ)
