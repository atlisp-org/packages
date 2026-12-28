;;; ============================================================
;;; at-number/pile-coords.lsp — 工程桩自动编号与坐标提取联动
;;; 一次排序、一份列表：桩号文字/块属性与坐标表点号严格一致。
;;; 无交互入口：at-number:ai-pile-coords（别名 @at-number:ai-pile-coords）
;;; 交互入口：@at-number:pile-coords（别名 at-number:pile-coords）
;;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))
(if (null point:centroid) (require 'point:*))
(if (null block:get-attributes) (require 'block:*))
(if (null block:set-attributes) (require 'block:*))
(if (null table:make) (require 'table:*))
(if (null table:write-csv) (require 'table:*))

(@:define-config '@number:pile-title "桩号坐标表"
                 "工程桩编号与坐标表的默认标题。")
(@:add-menu "编号工具" "桩编号+坐标" "(@at-number:pile-coords)")

;;; ------------------------------------------------------------
;;; 内部辅助
;;; ------------------------------------------------------------

(defun at-number:pile-alist-p (opts / ok x)
  "内部：opts 是否为合法的点对/二元表 alist（nil 视为合法空表）。
   opts: 待检查值。
   return: T 或 nil。
   示例: (at-number:pile-alist-p '((\"order\" . \"snake\"))) => T"
  "T 或 nil"
  "(at-number:pile-alist-p nil) => T"
  (setq ok T)
  (if (not (listp opts))
      (setq ok nil)
    (foreach x opts
      (if (not (consp x)) (setq ok nil))))
  ok)

(defun at-number:pile-opt (opts key / pair sym)
  "内部：从 opts alist 读取配置值，字符串键为主并兼容同名符号键。
   opts: alist 或 nil；key: 字符串键名。
   return: 值或 nil。
   示例: (at-number:pile-opt '((\"order\" . \"snake\")) \"order\")"
  "值或 nil"
  "(at-number:pile-opt '((\"order\" . \"snake\")) \"order\")"
  (if (not (at-number:pile-alist-p opts))
      nil
    (progn
      (setq pair (assoc key opts))
      (if (null pair)
          (progn
            (setq sym (cond
                        ((= key "prefix") 'prefix)
                        ((= key "suffix") 'suffix)
                        ((= key "start") 'start)
                        ((= key "step") 'step)
                        ((= key "order") 'order)
                        ((= key "label-mode") 'label-mode)
                        ((= key "coord-mode") 'coord-mode)
                        ((= key "csv") 'csv)
                        ((= key "table-pt") 'table-pt)
                        ((= key "tag") 'tag)
                        ((= key "attrib-tag") 'attrib-tag)
                        ((= key "attrib") 'attrib)
                        ((= key "title") 'title)
                        (t nil)))
            (if sym (setq pair (assoc sym opts)))))
      (if pair (cdr pair)))))

(defun at-number:pile-ename-list (ents / out i n x)
  "内部：把选择集 / ename / ename 表规范化为 ename 表。
   ents: 选择集、单个 ename 或 ename 表。
   return: ename 表或 nil。
   示例: (at-number:pile-ename-list (ssget))"
  "ename 表或 nil"
  "(at-number:pile-ename-list (ssget))"
  (cond
    ((null ents) nil)
    ((= 'pickset (type ents))
     (setq i 0 n (sslength ents) out nil)
     (while (< i n)
       (setq out (cons (ssname ents i) out)
             i (1+ i)))
     (if out (reverse out)))
    ((= 'ENAME (type ents)) (list ents))
    ((listp ents)
     (setq out nil)
     (foreach x ents
       (if (= 'ENAME (type x)) (setq out (cons x out))))
     (if out (reverse out)))
    (t nil)))

(defun at-number:pile-digits (/ v)
  "内部：坐标小数位数，遵循 @dim:units 规则（0~6，默认 3）。"
  "整数"
  "(at-number:pile-digits) => 3"
  (setq v (vl-catch-all-apply '@::get-config (list '@dim:units)))
  (if (and (numberp v) (>= v 0) (<= v 6)) (fix v) 3))

(defun at-number:pile-fmt (v digits / old s)
  "内部：按指定小数位格式化坐标值（临时关闭 DIMZIN，保留末尾 0）。
   v: 数值；digits: 小数位数。
   return: 字符串。
   示例: (at-number:pile-fmt 1.23456 3) => \"1.235\""
  "字符串"
  "(at-number:pile-fmt 1.23456 3) => \"1.235\""
  (setq old (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (rtos v 2 digits))
  (setvar "DIMZIN" old)
  s)

(defun at-number:pile-3d (p)
  "内部：规范化点为三维点；非法点返回 nil。"
  "点表或 nil"
  "(at-number:pile-3d '(1.0 2.0)) => (1.0 2.0 0.0)"
  (if (and p (listp p) (numberp (car p)) (numberp (cadr p)))
      (list (car p) (cadr p)
            (if (numberp (caddr p)) (caddr p) 0.0))
    nil))

(defun at-number:pile-coord-pt (en mode / p box)
  "内部：按坐标模式取点，insert 取插入点，center 取包围盒中心。
   en: 对象 ename；mode: \"INSERT\" 或 \"CENTER\"。
   return: 三维点或 nil。
   示例: (at-number:pile-coord-pt (car (entsel)) \"CENTER\")"
  "点表或 nil"
  "(at-number:pile-coord-pt (car (entsel)) \"INSERT\")"
  (if (= mode "CENTER")
      (progn
        (setq box (vl-catch-all-apply 'entity:getbox (list en 0)))
        (if (and box (listp box) (cadr box)
                 (not (vl-catch-all-error-p box))
                 point:centroid)
            (setq p (point:centroid box))
          (setq p (at-number:insertion-point en))))
    (setq p (at-number:insertion-point en)))
  (at-number:pile-3d p))

(defun at-number:pile-desc (en / d typ s)
  "内部：取图元说明（块名 / 文字内容 / 类型名）。
   en: 对象 ename。
   return: 字符串。
   示例: (at-number:pile-desc (car (entsel)))"
  "字符串"
  "(at-number:pile-desc (car (entsel)))"
  (setq d (entget en))
  (cond
    ((null d) "")
    ((member (cdr (assoc 0 d)) '("TEXT" "MTEXT" "ATTRIB"))
     (setq s (cdr (assoc 1 d)))
     (if (stringp s) s ""))
    ((= "INSERT" (cdr (assoc 0 d)))
     (setq typ (cdr (assoc 2 d)))
     (if (stringp typ) typ ""))
    (t
     (setq s (cdr (assoc 0 d)))
     (if (stringp s) s ""))))

(defun at-number:pile-attrib-tag (en tag / attrs actual pair)
  "内部：返回块上与 tag 匹配的实际属性标签（大小写不敏感），无则 nil。
   en: 对象 ename；tag: 属性标签。
   return: 实际标签字符串或 nil。
   示例: (at-number:pile-attrib-tag (car (entsel)) \"NO\")"
  "字符串或 nil"
  "(at-number:pile-attrib-tag (car (entsel)) \"NO\")"
  (setq attrs nil)
  (if (and (not (null en))
           (= 'ENAME (type en))
           (= "INSERT" (cdr (assoc 0 (entget en)))))
      (progn
        (if (null block:get-attributes)
            (vl-catch-all-apply 'require (list 'block:*)))
        (if block:get-attributes
            (setq attrs (vl-catch-all-apply
                          'block:get-attributes (list en))))))
  (if (and attrs (listp attrs) (not (vl-catch-all-error-p attrs)))
      (progn
        (foreach pair attrs
          (if (and (null actual) (consp pair) (stringp (car pair))
                   (= (strcase (car pair)) (strcase tag)))
              (setq actual (car pair))))
        actual)
    nil))

(defun at-number:pile-set-attrib (en actual value / r)
  "内部：写入块已有属性值；成功返回 T，失败返回 nil。
   en: 块 ename；actual: 属性实际标签；value: 新值。
   return: T 或 nil。
   示例: (at-number:pile-set-attrib blk \"NO\" \"Z1\")"
  "T 或 nil"
  "(at-number:pile-set-attrib blk \"NO\" \"Z1\")"
  (if (null block:set-attributes)
      (vl-catch-all-apply 'require (list 'block:*)))
  (if block:set-attributes
      (progn
        (setq r (vl-catch-all-apply
                  'block:set-attributes
                  (list en (list (cons actual value)))))
        (not (vl-catch-all-error-p r)))
    nil))

(defun at-number:pile-csv-cell (s / q)
  "内部：CSV 字段转义（含逗号或引号时加双引号）。
   s: 字段内容。
   return: 字符串。
   示例: (at-number:pile-csv-cell \"A,B\") => \"\\\"A,B\\\"\""
  "字符串"
  "(at-number:pile-csv-cell \"AX\")"
  (setq q (if (stringp s) s (if s (vl-princ-to-string s) "")))
  (if (or (vl-string-search "," q) (vl-string-search "\"" q))
      (strcat "\"" (vl-string-subst "\"\"" "\"" q) "\"")
    q))

;;; ------------------------------------------------------------
;;; AI 无交互入口
;;; ------------------------------------------------------------

(defun at-number:ai-pile-coords (ents opts / lst v order prefix suffix start step
                                 label-mode coord-mode tag csv-path table-pt
                                 title err actual sorted work e i num label
                                 items lay offset dg x y z desc lbl rows
                                 label-ents csv-data table-data r table-ent
                                 cpt w it row)
  "AI 调用入口：工程桩按同一份排序列表编号，并导出/绘制坐标表，无交互、不弹窗。
   ents: 桩块/点/圆等选择集、单个 ename 或 ename 表。
   opts: 字符串键 alist，支持：
     \"prefix\" 前缀（默认配置 @number:prefix）；
     \"suffix\" 后缀（默认配置 @number:suffix）；
     \"start\" 起始号（默认 1）；\"step\" 步长（大于 0，默认 1）；
     \"order\" 排序：\"x\"（默认）/\"y\"/\"snake\"；
     \"label-mode\" \"text\"（旁置文字，默认）或 \"attrib\"（写入块已有属性）；
     \"tag\"/\"attrib-tag\"/\"attrib\" attrib 模式的属性标签（也支持 \"attrib:TAG\"）；
     \"coord-mode\" \"insert\"（插入点，默认）或 \"center\"（包围盒中心）；
     \"csv\" 输出路径（表头 点号,X,Y,Z,说明）；
     \"table-pt\" 坐标表插入点（nil 不绘表）；\"title\" 表格标题。
   return: (结果表 csv路径 表格ename) 或 nil；失败时 princ 原因。
     结果表每行: (桩号 ename (x y z) 说明 X字符串 Y字符串 Z字符串 编号文字ename)。
     第 n 行点号与第 n 个对象写入的桩号始终一致；attrib 模式下缺少该属性的块
     跳过且不占号。X/Y 小数位遵循 at-dim:coord-digits（默认 3），Z 固定 3 位。
   示例: (at-number:ai-pile-coords (ssget '((0 . \"INSERT\")))
             '((\"prefix\" . \"Z\") (\"order\" . \"snake\")
               (\"label-mode\" . \"attrib\") (\"tag\" . \"NO\")
               (\"csv\" . \"C:/piles.csv\") (\"table-pt\" . (0 0 0))))"
  "list 或 nil"
  "(at-number:ai-pile-coords (ssget) '((\"order\" . \"snake\")))"
  (setq lst (at-number:pile-ename-list ents))
  (setq lst (vl-remove-if-not (function (lambda (x) (entget x))) lst))
  (cond
    ((null lst)
     (princ "\nat-number:ai-pile-coords: 未提供有效对象") nil)
    ((not (at-number:pile-alist-p opts))
     (princ "\nat-number:ai-pile-coords: opts 必须为 alist") nil)
    (t
     (setq err nil)
     ;; order
     (setq v (at-number:pile-opt opts "order"))
     (cond
       ((null v) (setq order "X"))
       ((stringp v) (setq order (strcase (vl-string-trim " \t\r\n" v))))
       (t (setq order nil)))
     (if (not (member order '("X" "Y" "SNAKE")))
         (setq err (if err err "order 仅支持 x/y/snake")))
     ;; prefix / suffix
     (setq v (at-number:pile-opt opts "prefix"))
     (cond
       ((null v) (setq prefix (at-number:cfg '@number:prefix "")))
       ((stringp v) (setq prefix v))
       (t (setq prefix "")
          (setq err (if err err "prefix 必须为字符串"))))
     (setq v (at-number:pile-opt opts "suffix"))
     (cond
       ((null v) (setq suffix (at-number:cfg '@number:suffix "")))
       ((stringp v) (setq suffix v))
       (t (setq suffix "")
          (setq err (if err err "suffix 必须为字符串"))))
     ;; start / step
     (setq v (at-number:pile-opt opts "start"))
     (cond
       ((null v) (setq start 1))
       ((numberp v) (setq start v))
       (t (setq start 1)
          (setq err (if err err "start 必须为数值"))))
     (setq v (at-number:pile-opt opts "step"))
     (cond
       ((null v) (setq step 1))
       ((and (numberp v) (> v 0)) (setq step v))
       (t (setq step 1)
          (setq err (if err err "step 必须为大于 0 的数值"))))
     ;; label-mode / tag
     (setq v (at-number:pile-opt opts "label-mode"))
     (cond
       ((null v) (setq label-mode "TEXT"))
       ((stringp v)
        (setq label-mode (strcase (vl-string-trim " \t\r\n" v))))
       (t (setq label-mode nil)))
     (setq tag (at-number:pile-opt opts "tag"))
     (if (null tag) (setq tag (at-number:pile-opt opts "attrib-tag")))
     (if (null tag) (setq tag (at-number:pile-opt opts "attrib")))
     (if (and (stringp label-mode) (> (strlen label-mode) 7)
              (= "ATTRIB:" (substr label-mode 1 7)))
         (progn
           (if (null tag) (setq tag (substr label-mode 8)))
           (setq label-mode "ATTRIB")))
     (cond
       ((null label-mode)
        (setq err (if err err "label-mode 无效")))
       ((not (member label-mode '("TEXT" "ATTRIB")))
        (setq err (if err err "label-mode 仅支持 text/attrib")))
       ((= label-mode "ATTRIB")
        (setq tag (if (stringp tag)
                      (vl-string-trim " \t\r\n" tag)
                    ""))
        (if (= tag "")
            (setq err (if err err "attrib 模式缺少属性标签 tag")))))
     ;; coord-mode
     (setq v (at-number:pile-opt opts "coord-mode"))
     (cond
       ((null v) (setq coord-mode "INSERT"))
       ((stringp v)
        (setq coord-mode (strcase (vl-string-trim " \t\r\n" v))))
       (t (setq coord-mode nil)))
     (if (not (member coord-mode '("INSERT" "CENTER")))
         (setq err (if err err "coord-mode 仅支持 insert/center")))
     ;; csv
     (setq v (at-number:pile-opt opts "csv"))
     (setq csv-path nil)
     (if v
         (cond
           ((stringp v)
            (setq csv-path (vl-string-trim " \t\r\n" v))
            (if (= csv-path "") (setq csv-path nil)))
           (t (setq err (if err err "csv 必须为字符串")))))
     ;; table-pt / title
     (setq v (at-number:pile-opt opts "table-pt"))
     (setq table-pt nil)
     (if v
         (if (and (listp v) (numberp (car v)) (numberp (cadr v)))
             (setq table-pt (list (car v) (cadr v)
                                  (if (numberp (caddr v))
                                      (caddr v)
                                    0.0)))
           (setq err (if err err "table-pt 无效"))))
     (setq v (at-number:pile-opt opts "title"))
     (setq title (if (and (stringp v) (/= v ""))
                     v
                   (at-number:cfg '@number:pile-title "桩号坐标表")))
     (cond
       (err
        (princ (strcat "\nat-number:ai-pile-coords: " err)) nil)
       (t
        (if (and (= label-mode "ATTRIB") (null block:get-attributes))
            (vl-catch-all-apply 'require (list 'block:*)))
        (cond
          ((and (= label-mode "ATTRIB") (null block:get-attributes))
           (princ "\nat-number:ai-pile-coords: 缺少 block 属性函数") nil)
          (t
           (setq sorted
                 (cond
                   ((= order "Y") (at-number:sort-by-y lst))
                   ((= order "SNAKE") (at-number:sort-by-snake lst))
                   (t (at-number:sort-by-x lst))))
           (setq work nil)
           (if (= label-mode "ATTRIB")
               (progn
                 (foreach e sorted
                   (if (= "INSERT" (cdr (assoc 0 (entget e))))
                       (progn
                         (setq actual (at-number:pile-attrib-tag e tag))
                         (if actual
                             (setq work (cons (cons e actual) work))))))
                 (setq work (reverse work)))
             (setq work (mapcar (function (lambda (x) (cons x nil)))
                                sorted)))
           (cond
             ((null work)
              (princ "\nat-number:ai-pile-coords: 无可编号对象（attrib 模式需含指定属性）")
              nil)
             (t
              (setq lay (at-number:cfg '@number:layer "编号")
                    offset (at-number:default-offset))
              (if (and (= label-mode "TEXT")
                       (null (tblsearch "layer" lay)))
                  (layer:make lay 1 nil nil))
              (setq i 0 items nil)
              (foreach w work
                (setq e (car w)
                      actual (cdr w)
                      cpt (at-number:pile-coord-pt e coord-mode))
                (if cpt
                    (progn
                      (setq num (+ start (* i step))
                            label (strcat prefix
                                          (at-number:number-string num)
                                          suffix)
                            items (cons (list label e actual cpt) items)
                            i (1+ i)))))
              (setq items (reverse items))
              (cond
                ((null items)
                 (princ "\nat-number:ai-pile-coords: 无法获取坐标点") nil)
                (t
                 (setq dg (at-number:pile-digits)
                       label-ents nil
                       rows nil)
                 (command "_.UNDO" "Begin")
                 (foreach it items
                   (setq label (car it)
                         e (cadr it)
                         actual (caddr it)
                         cpt (cadddr it)
                         lbl nil)
                   (if (= label-mode "TEXT")
                       (progn
                         (setq lbl
                               (entity:make-text
                                label
                                (mapcar '+ (at-number:insertion-point e)
                                        offset)
                                (@::scale
                                 (at-number:cfg '@number:fontsize 3.5))
                                0 0.72 0 "LM"))
                         (if lbl
                             (progn
                               (entity:putdxf lbl 8 lay)
                               (setq label-ents (cons lbl label-ents)))))
                     (at-number:pile-set-attrib e actual label))
                   (setq x (at-number:pile-fmt (car cpt) dg)
                         y (at-number:pile-fmt (cadr cpt) dg)
                         z (at-number:pile-fmt (caddr cpt) 3)
                         desc (at-number:pile-desc e)
                         rows (cons (list label e cpt desc x y z lbl) rows)))
                 (command "_.UNDO" "End")
                 (setq rows (reverse rows)
                       csv-data (list (list "点号" "X" "Y" "Z" "说明"))
                       table-data nil)
                 (foreach row rows
                   (setq csv-data
                         (append csv-data
                                 (list
                                  (list
                                   (at-number:pile-csv-cell (car row))
                                   (nth 4 row) (nth 5 row) (nth 6 row)
                                   (at-number:pile-csv-cell (nth 3 row)))))
                         table-data
                         (append table-data
                                 (list
                                  (list (car row) (nth 4 row) (nth 5 row)
                                        (nth 6 row) (nth 3 row))))))
                 (if csv-path
                     (progn
                       (if (null table:write-csv)
                           (vl-catch-all-apply
                            'require (list 'table:*)))
                       (cond
                         ((null table:write-csv)
                          (setq err "缺少 table:write-csv"))
                         (t
                          (setq r (vl-catch-all-apply
                                    'table:write-csv
                                    (list csv-data csv-path)))
                          (if (or (vl-catch-all-error-p r) (null r))
                              (setq err
                                    (strcat "CSV 写入失败: "
                                            (if (vl-catch-all-error-p r)
                                                (vl-catch-all-error-message r)
                                              csv-path))))))))
                 (setq table-ent nil)
                 (if (and table-pt (null err))
                     (progn
                       (if (null table:make)
                           (vl-catch-all-apply
                            'require (list 'table:*)))
                       (cond
                         ((null table:make)
                          (setq err "缺少 table:make"))
                         (t
                          (setq r (vl-catch-all-apply
                                    'table:make
                                    (list table-pt title
                                          '("点号" "X" "Y" "Z" "说明")
                                          table-data)))
                          (cond
                            ((vl-catch-all-error-p r)
                             (setq err
                                   (strcat "绘制坐标表失败: "
                                           (vl-catch-all-error-message r))))
                            ((null r) (setq err "绘制坐标表失败"))
                            (t (setq table-ent r)))))))
                 (cond
                   (err
                    (princ (strcat "\nat-number:ai-pile-coords: " err))
                    nil)
                   (t
                    (princ
                     (strcat "\nat-number:ai-pile-coords: 已编号 "
                             (itoa (length rows)) " 个桩"
                             (if csv-path
                                 (strcat "，CSV: " csv-path)
                               "")
                             (if table-ent "，已绘制坐标表" "")))
                    (list rows csv-path table-ent))))))))))))))

(defun @at-number:ai-pile-coords (ents opts)
  "AI 调用入口别名（@at-number: 命名空间），转发到 at-number:ai-pile-coords。
   ents/opts 与 at-number:ai-pile-coords 相同。
   return: 同 at-number:ai-pile-coords。
   示例: (@at-number:ai-pile-coords (ssget) '((\"order\" . \"snake\")))"
  "list 或 nil"
  "(@at-number:ai-pile-coords (ssget) '((\"order\" . \"snake\")))"
  (at-number:ai-pile-coords ents opts))

;;; ------------------------------------------------------------
;;; 交互入口
;;; ------------------------------------------------------------

(defun @at-number:pile-coords (/ ents order prefix start step csv-path pt opts res)
  "交互入口：选择桩对象，按排序编号并输出 CSV 与图上坐标表。
   操作流程：选桩 → 选排序方式 → 输入前缀/起始号/步长 → CSV 路径 → 表格插入点。
   return: (结果表 csv路径 表格ename) 或 nil。
   示例: 在命令行执行 (@at-number:pile-coords)"
  "list 或 nil"
  "(@at-number:pile-coords)"
  (@::prompt '("桩编号+坐标：选中桩对象，按顺序编号并导出/绘制坐标表。"))
  (if (null (setq ents (cadr (ssgetfirst))))
      (setq ents (ssget)))
  (cond
    ((null ents)
     (princ "\n[桩坐标] 未选择对象。") nil)
    (t
     (initget "X Y Snake")
     (setq order (getkword
                  "排序方式 [X(从左到右)/Y(从上到下)/Snake(蛇形)] <X>: "))
     (if (null order) (setq order "X"))
     (setq prefix (getstring t
                             (strcat "编号前缀 <"
                                     (at-number:cfg '@number:prefix "") ">: ")))
     (if (= "" prefix)
         (setq prefix (at-number:cfg '@number:prefix "")))
     (setq start (getint "起始编号 <1>: "))
     (if (null start) (setq start 1))
     (setq step (getint "步长 <1>: "))
     (if (null step) (setq step 1))
     (setq csv-path (getstring t "\nCSV 输出路径 (回车跳过): "))
     (if (= csv-path "") (setq csv-path nil))
     (setq pt (getpoint "\n坐标表插入点 (回车跳过): "))
     (setq opts
           (list (cons "prefix" prefix)
                 (cons "start" start)
                 (cons "step" step)
                 (cons "order" order)
                 (cons "label-mode" "text")
                 (cons "coord-mode" "insert")))
     (if csv-path
         (setq opts (append opts (list (cons "csv" csv-path)))))
     (if pt
         (setq opts (append opts (list (cons "table-pt" pt)))))
     (setq res (at-number:ai-pile-coords ents opts))
     (if res
         (progn
           (princ (strcat "\n[桩坐标] 已编号 "
                          (itoa (length (car res))) " 个桩。"))
           res)
       (progn
         (princ "\n[桩坐标] 处理失败或已取消。")
         nil)))))

(defun at-number:pile-coords ()
  "交互入口别名（at-number: 命名空间），转发到 @at-number:pile-coords。
   return: 同 @at-number:pile-coords。
   示例: 在命令行执行 (at-number:pile-coords)"
  "list 或 nil"
  "(at-number:pile-coords)"
  (@at-number:pile-coords))

(princ)
