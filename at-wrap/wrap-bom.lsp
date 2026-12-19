;;; ============================================================
;;; at-wrap/wrap-bom.lsp — 包覆长度汇总 / 物料分组 / 统计表
;;; 入口：at-wrap:ai-length-summary / ai-wrap-bom / ai-wrap-bom-table
;;; 可选 lazy require：at-stat（at-stat:make-table）、table（table:make）
;;; ============================================================
(vl-load-com)
(if (null pickset:to-list) (require 'pickset:*))

(defun at-wrap:scan-ents (ents / e i n out)
  "内部：选择集 / ename / ename 表统一规范化为 ename 表。"
  "ename 表或 nil"
  "(at-wrap:scan-ents (ssget))"
  (cond
    ((null ents) nil)
    ((= 'pickset (type ents))
     (setq i 0 n (sslength ents) out nil)
     (while (< i n)
       (setq out (cons (ssname ents i) out)
             i (1+ i)))
     (if out (reverse out) nil))
    ((= 'ENAME (type ents)) (list ents))
    ((= 'VLA-OBJECT (type ents))
     (setq e (at-wrap:to-ename ents))
     (if e (list e) nil))
    ((listp ents)
     (setq out nil)
     (foreach x ents
       (setq e (at-wrap:to-ename x))
       (if e (setq out (cons e out))))
     (if out (reverse out) nil))
    (t nil)))

(defun at-wrap:ent-layer (ent / e ed)
  "内部：取图元图层名（无则返回 \"0\"）。"
  "字符串"
  "(at-wrap:ent-layer (entlast))"
  (setq e (at-wrap:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if (and ed (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
    "0"))

(defun at-wrap:ent-linetype (ent / e ed)
  "内部：取图元线型名（无则返回 \"BYLAYER\"）。"
  "字符串"
  "(at-wrap:ent-linetype (entlast))"
  (setq e (at-wrap:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if (and ed (assoc 6 ed)) (cdr (assoc 6 ed)) "BYLAYER"))
    "BYLAYER"))

(defun at-wrap:kind-from-layer (lay / k)
  "内部：按默认图层名推断包覆材料类型。"
  "字符串或 nil"
  "(at-wrap:kind-from-layer \"WRAP-PVC\") => \"pvc\""
  (setq k (strcase (at-wrap:trim (if (stringp lay) lay ""))))
  (cond
    ((= k "WRAP-PVC") "pvc")
    ((= k "WRAP-CLOTH") "cloth")
    ((= k "WRAP-CORR") "corrugated")
    ((= k "WRAP-CORR-CLOSED") "closed-corrugated")
    ((= k "WRAP-SPONGE") "sponge")
    ((= k "WRAP-TUBE") "tube")
    (t nil)))

(defun at-wrap:ent-kind (ent / e ed pa app val kind)
  "取图元包覆材料类型：优先读 AT-WRAP xdata，其次按图层推断，最后退回 DXF 类型。
  ent: 图元 ename / VLA 对象。
  返回: 字符串（如 \"pvc\"/\"corrugated\"/\"LINE\"）；无效图元返回 \"\"。
  示例: (at-wrap:ent-kind (car (entsel)))"
  "字符串"
  "(at-wrap:ent-kind (car (entsel)))"
  (setq e (at-wrap:to-ename ent))
  (if (null e)
      ""
    (progn
      (setq ed (entget e))
      (if (null ed)
          ""
        (progn
          (setq pa (assoc -3 ed)
                kind nil)
          (if pa
              (foreach app (cdr pa)
                (if (and (null kind) (listp app)
                         (stringp (car app))
                         (= (strcase (car app)) "AT-WRAP"))
                    (setq val (assoc 1000 (cdr app)))
                    (if (and val (stringp (cdr val)))
                        (setq kind (cdr val))))))
          (if (null kind)
              (setq kind (at-wrap:kind-from-layer
                          (cdr (assoc 8 ed)))))
          (if (null kind)
              (setq kind (strcase (cdr (assoc 0 ed)))))
          (if (stringp kind) kind ""))))))

(defun at-wrap:ai-length-summary (ents
                                  / lst rows e lay typ len key found
                                    item)
  "AI 调用入口：按图层/类型汇总图元数量与曲线长度，无交互。
  ents: 选择集 / ename / ename 表。
  说明: 非曲线图元也计数，长度计 0.0；按图层+DXF 类型分组。
  返回: 行 alist 表，每行 ((\"layer\" . 层) (\"type\" . 类型)
        (\"count\" . 个数) (\"length\" . 总长))；无对象返回 nil。
  示例: (at-wrap:ai-length-summary (ssget))"
  "行 alist 表或 nil"
  "(at-wrap:ai-length-summary (ssget))"
  (setq lst (at-wrap:scan-ents ents)
        rows nil)
  (if (null lst)
      (progn (princ "\nat-wrap:ai-length-summary: 未选择对象") nil)
    (progn
      (setq e nil)
      (foreach one lst
        (setq e one
              lay (at-wrap:ent-layer e)
              typ (at-wrap:dxftype e)
              len (at-wrap:curve-length e)
              key (strcat lay "|" (if typ typ "?"))
              found (assoc key rows))
        (if found
            (setq rows (subst (list key lay
                                    (if typ typ "?")
                                    (1+ (nth 3 found))
                                    (+ (nth 4 found) (if len len 0.0)))
                              found rows))
          (setq rows (cons (list key lay (if typ typ "?") 1
                                 (if len len 0.0))
                           rows))))
      (setq rows (reverse rows))
      (foreach item rows
        (princ (strcat "\n" (nth 1 item) " / " (nth 2 item)
                       ": " (itoa (nth 3 item)) " 个, 长度 "
                       (rtos (nth 4 item) 2 2))))
      (setq item nil)
      (foreach g rows
        (setq item (cons
                    (list (cons "layer" (nth 1 g))
                          (cons "type" (nth 2 g))
                          (cons "count" (nth 3 g))
                          (cons "length" (nth 4 g)))
                    item)))
      (if item (reverse item) nil))))

(defun at-wrap:key-label (key / k)
  "内部：物料汇总键的中文列名。"
  "字符串"
  "(at-wrap:key-label \"layer\") => \"图层\""
  (setq k (strcase (at-wrap:trim (if (stringp key) key "layer"))))
  (cond
    ((= k "LAYER") "图层")
    ((= k "TYPE") "类型")
    ((= k "DXFTYPE") "DXF类型")
    ((= k "LINETYPE") "线型")
    ((= k "KIND") "材料")
    (t (if (stringp key) key "图层"))))

(defun at-wrap:bom-key-of (ent kf / k)
  "内部：按 key-field 计算单个图元的分组键字符串。"
  "字符串"
  "(at-wrap:bom-key-of (car (entsel)) \"layer\")"
  (setq k (strcase (at-wrap:trim (if (stringp kf) kf "layer"))))
  (cond
    ((member k '("LAYER" "图层")) (at-wrap:ent-layer ent))
    ((member k '("TYPE" "类型")) (at-wrap:ent-kind ent))
    ((= k "DXFTYPE") (at-wrap:dxftype ent))
    ((member k '("LINETYPE" "线型")) (at-wrap:ent-linetype ent))
    ((member k '("KIND" "材料")) (at-wrap:ent-kind ent))
    (t (at-wrap:ent-layer ent))))

(defun at-wrap:ai-wrap-bom (ents key-field / lst kf groups key found
                            pair res)
  "AI 调用入口：按 key-field 分组汇总包覆图元数量，无交互。
  ents: 选择集 / ename / ename 表；
  key-field: 分组字段，支持 \"layer\"（默认）/\"type\"/\"dxftype\"/
             \"linetype\"；中文别名 图层/类型/线型/材料 亦可。
  返回: ((值 . 计数) ...)，保持首次出现顺序；无对象返回 nil。
  示例: (at-wrap:ai-wrap-bom (ssget) \"layer\")
        (at-wrap:ai-wrap-bom (ssget) nil) => 按图层分组"
  "((值 . 整数) ...) 或 nil"
  "(at-wrap:ai-wrap-bom (ssget) \"layer\")"
  (setq lst (at-wrap:scan-ents ents))
  (if (null lst)
      (progn (princ "\nat-wrap:ai-wrap-bom: 未选择对象") nil)
    (progn
      (setq kf (if (and (stringp key-field)
                        (/= (at-wrap:trim key-field) ""))
                   (at-wrap:trim key-field)
                 "layer")
            groups nil)
      (foreach e lst
        (setq key (at-wrap:bom-key-of e kf)
              found (assoc key groups))
        (if found
            (setq groups (subst (cons key (1+ (cdr found)))
                                found groups))
          (setq groups (cons (cons key 1) groups))))
      (setq res (if groups (reverse groups) nil))
      (foreach pair res
        (princ (strcat "\n" (if (stringp (car pair))
                                (car pair)
                              (vl-princ-to-string (car pair)))
                       ": " (itoa (cdr pair)))))
      res)))

(defun at-wrap:ai-wrap-bom-table (ents pt key-field
                                  / lst kf groups data title header
                                    res pair key-str lab)
  "AI 调用入口：按 key-field 分组绘制包覆材料统计表，无交互。
  ents: 选择集 / ename / ename 表；pt: 表格插入点；
  key-field: 分组字段（默认 layer，见 at-wrap:ai-wrap-bom）。
  说明: 优先调用 at-stat:make-table，不可用时回退 table:make（lazy require）。
  返回: 表格 ename；无数据/缺少表格库/失败返回 nil并 princ。
  示例: (at-wrap:ai-wrap-bom-table (ssget) '(0 0 0) \"layer\")"
  "ename 或 nil"
  "(at-wrap:ai-wrap-bom-table (ssget) '(0 0 0) \"layer\")"
  (if (null pt)
      (progn (princ "\nat-wrap:ai-wrap-bom-table: 缺少插入点") nil)
    (progn
      (setq lst (at-wrap:scan-ents ents))
      (if (null lst)
          (progn (princ "\nat-wrap:ai-wrap-bom-table: 未选择对象") nil)
        (progn
          (setq kf (if (and (stringp key-field)
                            (/= (at-wrap:trim key-field) ""))
                       (at-wrap:trim key-field)
                     "layer")
                groups (at-wrap:ai-wrap-bom lst kf)
                data nil)
          (foreach pair groups
            (setq key-str (if (stringp (car pair))
                              (car pair)
                            (vl-princ-to-string (car pair))))
            (setq data (append data
                               (list (list key-str (itoa (cdr pair)))))))
          (if (null data)
              (progn (princ "\nat-wrap:ai-wrap-bom-table: 无数据") nil)
            (progn
              (setq lab (at-wrap:key-label kf)
                    title "包覆材料统计"
                    header (list lab "数量")
                    res nil)
              (if (null at-stat:make-table)
                  (vl-catch-all-apply 'require (list 'at-stat:*)))
              (if at-stat:make-table
                  (progn
                    (setq res (vl-catch-all-apply
                               'at-stat:make-table
                               (list title header data pt)))
                    (if (vl-catch-all-error-p res) (setq res nil))))
              (if (null res)
                  (progn
                    (if (null table:make)
                        (vl-catch-all-apply 'require (list 'table:*)))
                    (if table:make
                        (progn
                          (setq res (vl-catch-all-apply
                                     'table:make
                                     (list pt title header data)))
                          (if (vl-catch-all-error-p res) (setq res nil))))))
              (if (null res)
                  (progn
                    (princ "\nat-wrap:ai-wrap-bom-table: 绘制表格失败（缺少表格库）")
                    nil)
                res))))))))

(princ)
