;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-dim/coord-io.lsp — 坐标导出/导入与无交互坐标标注
;; 复现贱人工具箱 6.6 的坐标类命令：坐标导出、坐标导入、坐标标注（AI 版）。
;; AI 入口统一 at-dim:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:make-text) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null string:numberp) (require 'string:*))

(@:add-menu "标注" "坐标导出" "(@dim:coord-export)")
(@:add-menu "标注" "坐标导入" "(@dim:coord-import)")
(@:add-menu "标注" "坐标标注AI" "(@dim:coord-label)")

;; ============ 公共辅助 ============

(defun at-dim:coord-config (key default / v)
  "读 at-dim 配置，失败或为空时返回 default。"
  "任意"
  "(at-dim:coord-config '@dim:units 3)"
  (setq v (vl-catch-all-apply '@:get-config (list key)))
  (if (or (vl-catch-all-error-p v) (null v) (and (eq 'str (type v)) (= v "")))
      default
      v))

(defun at-dim:coord-digits (/ n)
  "坐标小数位数（0~6，默认 3）。"
  "整数"
  "(at-dim:coord-digits) => 3"
  (setq n (at-dim:coord-config '@dim:units 3))
  (if (and (numberp n) (>= n 0) (<= n 6)) (fix n) 3))

(defun at-dim:coord-3d (p)
  "把点规范化为 3 维；非法点返回 nil。"
  "点表或 nil"
  "(at-dim:coord-3d '(1.0 2.0)) => (1.0 2.0 0.0)"
  (if (and p (listp p) (numberp (car p)))
      (list (car p) (cadr p) (if (numberp (caddr p)) (caddr p) 0.0))
      nil))

(defun at-dim:coord-pt (en / d)
  "取图元的坐标点（组码 10），失败返回 nil。"
  "点表或 nil"
  "(at-dim:coord-pt (car (entsel)))"
  (setq d (entget en))
  (if d
      (at-dim:coord-3d (cdr (assoc 10 d)))
      nil))

(defun at-dim:coord-label-of (en / d typ s)
  "取图元的说明文字（文字内容/块名/类型名）。"
  "字符串"
  "(at-dim:coord-label-of (car (entsel)))"
  (setq d (entget en))
  (cond
    ((null d) "")
    ((and (member (cdr (assoc 0 d)) (list "TEXT" "MTEXT" "ATTRIB"))
          (eq 'str (type (cdr (assoc 1 d)))))
     (cdr (assoc 1 d)))
    ((= "INSERT" (cdr (assoc 0 d)))
     (setq typ (cdr (assoc 2 d)))
     (if (eq 'str (type typ)) typ ""))
    (t
     (setq s (cdr (assoc 0 d)))
     (if (eq 'str (type s)) s ""))))

(defun at-dim:coord-fmt (v digits / old s)
  "按小数位格式化坐标值（临时关闭 DIMZIN，保留末尾 0）。"
  "字符串"
  "(at-dim:coord-fmt 1.23456 3) => \"1.235\""
  (setq old (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (rtos v 2 digits))
  (setvar "DIMZIN" old)
  s)

(defun at-dim:csv-split (line / res cur i n c inq)
  "拆分一行 CSV（支持双引号转义）。"
  "字符串表"
  "(at-dim:csv-split \"a,\\\"b,c\\\"\")"
  (setq res nil cur "" i 1 n (strlen line) inq nil)
  (while (<= i n)
    (setq c (substr line i 1))
    (cond
      (inq
       (if (= c "\"")
           (if (= "\"" (substr line (1+ i) 1))
               (progn (setq cur (strcat cur "\"") i (1+ i)))
               (setq inq nil))
           (setq cur (strcat cur c))))
      ((= c "\"") (setq inq t))
      ((= c ",") (setq res (cons cur res) cur ""))
      (t (setq cur (strcat cur c))))
    (setq i (1+ i)))
  (reverse (cons cur res)))

(defun at-dim:csv-quote (s / q)
  "CSV 字段需要时加引号并转义。"
  "字符串"
  "(at-dim:csv-quote \"a,b\") => \"\\\"a,b\\\"\""
  (setq q (if (eq 'str (type s)) s (if s (vl-princ-to-string s) "")))
  (if (or (vl-string-search "," q) (vl-string-search "\"" q))
      (strcat "\"" (vl-string-subst "\"\"" "\"" q) "\"")
      q))

;; ============ 坐标列表 / 导出 ============

(defun at-dim:ai-coord-list (ents / lst res en pt i)
  "取一批图元的坐标点（AI 入口，无交互）。
   ents: ename 列表/选择集；每个图元取组码 10。
   返回 ((序号 ename x y z 说明) ...)，失败返回 nil。"
  "list 或 nil"
  "(at-dim:ai-coord-list (ssget))"
  (setq lst (cond ((null ents) nil)
                  ((eq 'pickset (type ents)) (pickset:to-list ents))
                  ((listp ents) ents)
                  (t (list ents))))
  (setq res nil
        i 0)
  (foreach en lst
    (setq pt (at-dim:coord-pt en))
    (if pt
        (setq i (1+ i)
              res (cons (list i en (car pt) (cadr pt) (caddr pt)
                              (at-dim:coord-label-of en))
                        res))))
  (if res (reverse res) nil))

(defun at-dim:ai-coord-export (ents file / rows f dg x y z lab n)
  "把图元坐标导出为 CSV（AI 入口，无交互）。
   ents: ename 列表/选择集；file: 输出路径。
   表头：点号,X,Y,Z,说明。返回写入的点数，失败返回 nil。"
  "整数或 nil"
  "(at-dim:ai-coord-export (ssget) \"C:/coords.csv\")"
  (setq rows (at-dim:ai-coord-list ents))
  (cond
    ((or (null rows) (null file) (= file ""))
     (princ "at-dim:ai-coord-export: 没有可导出的点或路径为空") nil)
    ((null (setq f (open file "w")))
     (princ "at-dim:ai-coord-export: 无法写入文件") nil)
    (t
     (setq dg (at-dim:coord-digits))
     (write-line "点号,X,Y,Z,说明" f)
     (foreach r rows
       (setq x (at-dim:coord-fmt (caddr r) dg)
             y (at-dim:coord-fmt (cadddr r) dg)
             z (at-dim:coord-fmt (car (cddddr r)) dg)
             lab (at-dim:csv-quote (car (cdr (cddddr r)))))
       (write-line (strcat (itoa (car r)) "," x "," y "," z "," lab) f))
     (close f)
     (setq n (length rows))
     (princ (strcat "\n已导出 " (itoa n) " 个坐标点到 " file))
     n)))

;; ============ 坐标导入 ============

(defun at-dim:ai-coord-import (file height layer / f line cols n x y z lab
                                pt tn res)
  "从 CSV 导入坐标点（AI 入口，无交互）。
   file: CSV 路径（表头 点号,X,Y,Z,说明，表头可缺）；height: 点旁文字高度；
   layer: 图层名（nil=当前层）。
   每行生成一个 POINT，并在旁边写说明（无说明写点号）。返回新建图元表。"
  "ename 列表或 nil"
  "(at-dim:ai-coord-import \"C:/coords.csv\" 1.0 \"坐标\")"
  (cond
    ((or (null file) (not (findfile file)))
     (princ "at-dim:ai-coord-import: 文件不存在") nil)
    ((null (setq f (open file "r")))
     (princ "at-dim:ai-coord-import: 无法打开文件") nil)
    (t
     (setq res nil
           height (if (and (numberp height) (> height 0)) height 1.0))
     (command "_.UNDO" "Begin")
     (while (setq line (read-line f))
       (setq line (vl-string-trim " \t\r" line)
             cols (at-dim:csv-split line))
       (if (and (/= line "")
                (string:numberp (vl-string-trim " \t" (nth 0 cols))))
           (progn
             (setq n (atoi (nth 0 cols))
                   x (atof (nth 1 cols))
                   y (atof (nth 2 cols))
                   z (if (string:numberp (vl-string-trim " \t" (nth 3 cols)))
                         (atof (nth 3 cols))
                         0.0)
                   lab (nth 4 cols)
                   lab (if (and (eq 'str (type lab)) (/= lab ""))
                           lab
                           (itoa n))
                   pt (list x y z))
             (setq tn (entmakex (list '(0 . "POINT") (cons 10 pt))))
             (if tn
                 (progn
                   (if layer (entity:putdxf tn 8 layer))
                   (setq res (cons tn res))))
             (setq tn (entity:make-text lab
                                       (list (+ x (* 2.0 height))
                                             (+ y height)
                                             0.0)
                                       height 0.0 0.8 0.0 "LB"))
             (if tn
                 (progn
                   (if layer (entity:putdxf tn 8 layer))
                   (setq res (cons tn res)))))))
     (close f)
     (command "_.UNDO" "End")
     (princ (strcat "\n已导入 " (itoa (length res)) " 个坐标图元"))
     (if res (reverse res) nil))))

;; ============ 坐标标注（AI 版） ============

(defun at-dim:ai-coord-label (pt dx dy height layer / pfx l1 l2 swap
                              dg x y t1 t2 tn res)
  "在指定点旁标注 X/Y 坐标（AI 入口，无交互）。
   pt: 坐标点；dx/dy: 文字偏移；height: 字高；layer: 图层（nil=当前层）。
   前缀、精度、XY 是否互换沿用 at-dim 配置
   （@dim:prefix/@dim:units/@dim:switch-xy）。
   返回两个文字的 ename 表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-dim:ai-coord-label '(100.0 200.0 0.0) 5.0 5.0 2.5 \"坐标\")"
  (cond
    ((or (null pt) (not (listp pt)))
     (princ "at-dim:ai-coord-label: pt 无效") nil)
    (t
     (setq pfx (at-dim:coord-config '@dim:prefix "XY"))
     (if (or (not (eq 'str (type pfx))) (< (strlen pfx) 2)) (setq pfx "XY"))
     (setq l1 (substr pfx 1 1)
           l2 (substr pfx 2 1)
           swap (= 1 (at-dim:coord-config '@dim:switch-xy 1))
           dg (at-dim:coord-digits)
           x (car pt)
           y (cadr pt)
           height (if (and (numberp height) (> height 0)) height 2.5))
     (if swap
         (setq t1 (strcat l1 "=" (at-dim:coord-fmt y dg))
               t2 (strcat l2 "=" (at-dim:coord-fmt x dg)))
         (setq t1 (strcat l1 "=" (at-dim:coord-fmt x dg))
               t2 (strcat l2 "=" (at-dim:coord-fmt y dg))))
     (setq res nil)
     (setq tn (entity:make-text t1
                                (list (+ x dx) (+ y dy) 0.0)
                                height 0.0 0.8 0.0 "LB"))
     (if tn
         (progn
           (if layer (entity:putdxf tn 8 layer))
           (setq res (cons tn res))))
     (setq tn (entity:make-text t2
                                (list (+ x dx) (+ y dy (* -1.6 height)) 0.0)
                                height 0.0 0.8 0.0 "LB"))
     (if tn
         (progn
           (if layer (entity:putdxf tn 8 layer))
           (setq res (cons tn res))))
     (if res (reverse res) nil))))

;; ============ 交互命令 ============

(defun @dim:coord-label (/ pt dx dy h lay res)
  "坐标标注AI：输入坐标点、偏移、字高，标注 X/Y 坐标。
   返回 nil。"
  "nil"
  "(@dim:coord-label)"
  (setq pt (getpoint "\n坐标点: "))
  (if pt
      (progn
        (setq dx (getreal "\n文字 X 偏移 <5>: "))
        (if (null dx) (setq dx 5.0))
        (setq dy (getreal "\n文字 Y 偏移 <5>: "))
        (if (null dy) (setq dy 5.0))
        (setq h (getreal "\n字高 <2.5>: "))
        (setq lay (at-dim:coord-config '@dim:layer nil))
        (setq res (at-dim:ai-coord-label pt dx dy h lay))
        (if res (princ "\n坐标已标注。") (princ "\n标注失败。")))
      (princ "\n未取到点，命令取消。"))
  (princ))

(defun @dim:coord-export (/ ss file n)
  "坐标导出：选择图元，导出组码 10 坐标到 CSV。
   返回 nil。"
  "nil"
  "(@dim:coord-export)"
  (if (setq ss (ssget))
      (progn
        (setq file (getstring t "\nCSV 输出路径: "))
        (setq n (at-dim:ai-coord-export (pickset:to-list ss) file))
        (if n (princ (strcat "\n已导出 " (itoa n) " 个点。"))))
      (princ "\n未选择图元，命令取消。"))
  (princ))

(defun @dim:coord-import (/ file h lay n)
  "坐标导入：从 CSV 读坐标，生成 POINT 与说明文字。
   返回 nil。"
  "nil"
  "(@dim:coord-import)"
  (setq file (getstring t "\nCSV 路径: "))
  (setq h (getreal "\n点旁文字高度 <1>: "))
  (setq lay (getstring t "\n图层 (回车=当前层): "))
  (setq n (at-dim:ai-coord-import file h (if (= lay "") nil lay)))
  (if n (princ (strcat "\n已导入 " (itoa (length n)) " 个图元。")))
  (princ))


;;; at-dim: 前缀别名（双前缀并存）
(defun at-dim:coord-label ()
  "坐标标注交互入口（@dim:coord-label 别名）。"
  (@dim:coord-label))

(defun at-dim:coord-export ()
  "坐标导出交互入口（@dim:coord-export 别名）。"
  (@dim:coord-export))

(defun at-dim:coord-import ()
  "坐标导入交互入口（@dim:coord-import 别名）。"
  (@dim:coord-import))

(princ)
