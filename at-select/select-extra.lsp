;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-select/select-extra.lsp — 按填充/标注/文样选择
;; 复现贱人工具箱 6.6 的选择类命令：填充内选择、按标注选、按文样选、
;; 按填充图案选。
;; AI 入口统一 at-select:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null list:split-by) (require 'list:*))
(if (null string:to-list) (require 'string:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))

(@:add-menus
 '(("@lisp选择3"
    ("填充内选择" "(@select:by-hatch)")
    ("按标注选" "(c:sel-dim)")
    ("按文样选" "(c:sel-style)")
    ("按填充图案选" "(@select:by-hatch-pattern)"))))

;; ============ 填充边界 ============

(defun at-select:hatch-loops (hatch / d res paths outer inner pts)
  "解析填充图元的边界路径，返回 (外部点表 内部点表)。
   外部点表/内部点表都是点列表的列表（每个环一个点表）。"
  "list 或 nil"
  "(at-select:hatch-loops (car (entsel)))"
  (setq d (entget hatch))
  (if (null d)
      nil
      (progn
        (setq res (cadr (list:split-by d '(lambda (x) (= (car x) 91)))))
        (if (null res)
            nil
            (progn
              (setq res (car (list:split-by res '(lambda (x) (= (car x) 75)))))
              (setq paths (cdr (list:split-by res '(lambda (x) (= (car x) 92)))))
              (setq outer nil
                    inner nil)
              (foreach p paths
                (setq pts (boundarypath2pts p))
                (if (and pts (>= (length pts) 3))
                    (if (= 1 (boole 1 1 (cdr (assoc 92 p))))
                        (setq outer (cons pts outer))
                        (setq inner (cons pts inner)))))
              (list (reverse outer) (reverse inner)))))))

(defun at-select:hatch-list (hatches / lst)
  "把 nil/填充 ename/选择集/列表 规范化为填充 ename 表；nil 表示全图填充。"
  "ename 列表"
  "(at-select:hatch-list nil)"
  (setq lst (cond
              ((null hatches) (pickset:to-list (ssget "_X" '((0 . "HATCH")))))
              ((eq 'pickset (type hatches)) (pickset:to-list hatches))
              ((p:enamep hatches) (list hatches))
              ((listp hatches) hatches)
              (t nil)))
  lst)

(defun at-select:ai-by-hatch (hatches mode filter / lst res ins loops pts)
  "选择填充边界内的图元（AI 入口，无交互）。
   hatches: nil(全图填充)/填充 ename/选择集/ename 表；
   mode: \"cp\"(交叉，默认) 或 \"wp\"(窗口)；
   filter: 额外 ssget 过滤表（可 nil），如 '((0 . \"INSERT\"))。
   填充本身和内部孤岛（孔洞）里的图元会被排除。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-hatch nil \"cp\" '((0 . \"INSERT\")))"
  (setq lst (at-select:hatch-list hatches))
  (if (null lst)
      (progn (princ "at-select:ai-by-hatch: 图中没有填充") nil)
      (progn
        (setq res nil
              mode (if (and (eq 'str (type mode)) (= "WP" (strcase mode))) "wp" "cp"))
        (foreach h lst
          (setq loops (at-select:hatch-loops h))
          (if loops
              (progn
                (foreach pts (car loops)
                  (setq res (list:union
                             res
                             (pickset:to-list (ssget mode pts filter)))))
                (setq ins nil)
                (foreach pts (cadr loops)
                  (setq ins (list:union
                             ins
                             (pickset:to-list
                              (ssget (if (= mode "cp") "wp" "cp") pts filter)))))
                (if ins (setq res (list:difference res ins))))))
        (setq res (vl-remove-if '(lambda (x) (member x lst)) res))
        (if res (reverse res) nil))))

;; ============ 按标注选 ============

(defun at-select:dim-type-num (dimtype / s)
  "把标注类型名转成组码 70 的低 3 位值；未知返回 nil。"
  "整数或 nil"
  "(at-select:dim-type-num \"aligned\") => 1"
  (setq s (strcase (if (eq 'str (type dimtype)) dimtype "")))
  (cond
    ((= s "LINEAR") 0)
    ((= s "ALIGNED") 1)
    ((= s "ANGULAR") 2)
    ((= s "DIAMETER") 3)
    ((= s "RADIUS") 4)
    ((= s "ANGULAR3PT") 5)
    ((= s "ORDINATE") 6)
    (t nil)))

(defun at-select:ai-by-dim (sel dimtype style lo hi / lst res en d tn v mv)
  "按标注类型/样式/测量值选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   dimtype: linear/aligned/angular/diameter/radius/angular3pt/ordinate，nil=不限；
   style: 标注样式名（不区分大小写），nil=不限；
   lo/hi: 测量值范围（组码 42），nil=不限。
   返回 DIMENSION 的 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-dim nil \"aligned\" nil 100.0 nil)"
  (setq tn (at-select:dim-type-num dimtype))
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (= "DIMENSION" (cdr (assoc 0 d))))
        (progn
          (setq v (cdr (assoc 70 d))
                v (if (numberp v) (boole 1 v 7) 0)
                mv (cdr (assoc 42 d)))
          (if (and (or (null tn) (= tn v))
                   (or (null style) (= "" style)
                       (= (strcase style)
                          (strcase (if (eq 'str (type (cdr (assoc 3 d))))
                                       (cdr (assoc 3 d))
                                       ""))))
                   (if (null mv)
                       (and (null lo) (null hi))
                       (@select:in-range mv lo hi)))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

;; ============ 按文样选 ============

(defun at-select:ai-by-style (sel style types / lst res en d typ)
  "按文字样式选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；style: 文字样式名（不区分大小写）；
   types: 逗号分隔的图元类型（默认 TEXT,MTEXT,ATTRIB）。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-style nil \"Standard\" nil)"
  (if (or (null style) (= style ""))
      (progn (princ "at-select:ai-by-style: style 为空") nil)
      (progn
        (setq lst (@select:sel-ents sel)
              res nil)
        (foreach en lst
          (setq d (entget en))
          (if d
              (progn
                (setq typ (cdr (assoc 0 d)))
                (if (and (member typ (string:to-list
                                      (if (eq 'str (type types))
                                          types
                                          "TEXT,MTEXT,ATTRIB")
                                      ","))
                         (eq 'str (type (cdr (assoc 7 d))))
                         (= (strcase (cdr (assoc 7 d))) (strcase style)))
                    (setq res (cons en res))))))
        (if res (reverse res) nil))))

;; ============ 按填充图案选 ============

(defun at-select:ai-by-hatch-pattern (pattern lo hi / res en d pn sc)
  "按填充图案名/比例选择填充（AI 入口，无交互）。
   pattern: 图案名（不区分大小写），nil/空=不限；
   lo/hi: 填充比例（组码 41）范围，nil=不限。
   返回 HATCH 的 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-hatch-pattern \"ANSI31\" nil nil)"
  (setq pn (strcase (if (eq 'str (type pattern)) pattern "")))
  (setq res nil)
  (foreach en (pickset:to-list (ssget "_X" '((0 . "HATCH"))))
    (setq d (entget en))
    (if d
        (progn
          (setq sc (cdr (assoc 41 d)))
          (if (and (or (= pn "") (= pn (strcase (if (eq 'str (type (cdr (assoc 2 d))))
                                                       (cdr (assoc 2 d))
                                                       ""))))
                   (@select:in-range sc lo hi))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

;; ============ 交互命令 ============

(defun @select:by-hatch (/ ss res)
  "填充内选择：选择填充，再选择填充内的全部图元（不含填充本身与孔洞内图元）。
   返回 nil。"
  "nil"
  "(@select:by-hatch)"
  (if (setq ss (ssget '((0 . "HATCH"))))
      (progn
        (setq res (at-select:ai-by-hatch (pickset:to-list ss) "cp" nil))
        (@select:show-result res "填充内已有"))
      (princ "\n未选择填充，命令取消。"))
  (princ))

(defun @select:by-hatch-pattern (/ e d res)
  "按填充图案选：点选一个填充，选中图中所有同图案的填充。
   返回 nil。"
  "nil"
  "(@select:by-hatch-pattern)"
  (setq e (car (entsel "\n点选一个填充: ")))
  (if (and e (= "HATCH" (cdr (assoc 0 (entget e)))))
      (progn
        (setq d (entget e))
        (setq res (at-select:ai-by-hatch-pattern (cdr (assoc 2 d)) nil nil))
        (@select:show-result res (strcat "图案 " (cdr (assoc 2 d)) " 共")))
      (princ "\n未选中填充，命令取消。"))
  (princ))

(defun c:sel-dim (/ ss type lo hi res)
  "按标注选：按标注类型和测量值范围选择 DIMENSION。"
  "无返回值（交互命令）"
  "(c:sel-dim)"
  (initget "Any Linear Aligned Angular Diameter Radius Angular3pt Ordinate")
  (setq type (getkword
              "\n类型 [不限(A)/线性(L)/对齐(A)/角度(G)/直径(D)/半径(R)/三点角度(T)/坐标(O)] <不限>: "))
  (if (or (null type) (= type "Any")) (setq type nil))
  (setq lo (getreal "\n最小测量值 (回车不限): "))
  (setq hi (getreal "\n最大测量值 (回车不限): "))
  (setq ss (ssget '((0 . "DIMENSION"))))
  (if ss
      (progn
        (setq res (at-select:ai-by-dim (pickset:to-list ss) type nil lo hi))
        (@select:show-result res "已选择标注"))
      (princ "\n未选择标注"))
  (princ))

(defun c:sel-style (/ e d res)
  "按文样选：点选一个文字，选中图中所有同文字样式的文字。"
  "无返回值（交互命令）"
  "(c:sel-style)"
  (setq e (car (entsel "\n点选一个文字: ")))
  (if (and e (member (cdr (assoc 0 (entget e))) (list "TEXT" "MTEXT" "ATTRIB")))
      (progn
        (setq d (entget e))
        (setq res (at-select:ai-by-style nil (cdr (assoc 7 d)) nil))
        (@select:show-result res (strcat "样式 " (cdr (assoc 7 d)) " 共")))
      (princ "\n未选中文字，命令取消。"))
  (princ))

(princ)
