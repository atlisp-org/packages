;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-select/select-extra2.lsp — 按直径/动态块/匿名块选择
;; AI 入口统一 at-select:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null pickset:to-list) (require 'pickset:*))
(vl-load-com)

(@:add-menus
 '(("@lisp选择4"
    ("直径选圆" "(c:sel-diameter)")
    ("动态块选择" "(c:sel-dynblk)")
    ("匿名块选择" "(c:sel-anonblk)"))))

;; ============ 直径选圆 ============

(defun at-select:ai-by-diameter (sel lo hi / lst res en d r)
  "按圆的直径范围选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   lo/hi: 直径下限/上限（半径×2，可 nil 表示不限）。
   返回 CIRCLE 的 ename 列表，失败返回 nil。
   示例: (at-select:ai-by-diameter nil 10.0 50.0)"
  "ename 列表或 nil"
  "(at-select:ai-by-diameter nil 10.0 50.0)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (= "CIRCLE" (cdr (assoc 0 d))))
        (progn
          (setq r (cdr (assoc 40 d)))
          (if (and (numberp r) (@select:in-range (* 2.0 r) lo hi))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

;; ============ 动态块 ============

(defun at-select:ai-dynamic-blocks (sel / lst res en d obj b)
  "选择动态块参照（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表。
   逐个 INSERT 取 vla-get-IsDynamicBlock，为真才入选（属性不可用则跳过）。
   返回 INSERT 的 ename 列表，失败返回 nil。
   示例: (at-select:ai-dynamic-blocks nil)"
  "ename 列表或 nil"
  "(at-select:ai-dynamic-blocks nil)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (= "INSERT" (cdr (assoc 0 d))))
        (progn
          (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
          (if (not (vl-catch-all-error-p obj))
              (progn
                (setq b (vl-catch-all-apply 'vla-get-IsDynamicBlock (list obj)))
                (if (and (not (vl-catch-all-error-p b)) (= b :vlax-true))
                    (setq res (cons en res))))))))
  (if res (reverse res) nil))

;; ============ 匿名块 ============

(defun at-select:anon-name-p (nm / s)
  "判断块名是否为匿名块（*U/*D/*E 开头）。
   示例: (at-select:anon-name-p \"*U12\") => T"
  "T 或 nil"
  "(at-select:anon-name-p \"*U12\")"
  (setq s (if (eq 'str (type nm)) (strcase nm) ""))
  (if (or (= "*U" (substr s 1 2))
          (= "*D" (substr s 1 2))
          (= "*E" (substr s 1 2)))
      t nil))

(defun at-select:ai-anonymous-blocks (sel / lst res en d)
  "选择匿名块参照（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；块名以 *U/*D/*E 开头的 INSERT 入选。
   返回 INSERT 的 ename 列表，失败返回 nil。
   示例: (at-select:ai-anonymous-blocks nil)"
  "ename 列表或 nil"
  "(at-select:ai-anonymous-blocks nil)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (= "INSERT" (cdr (assoc 0 d)))
             (at-select:anon-name-p (cdr (assoc 2 d))))
        (setq res (cons en res))))
  (if res (reverse res) nil))

;; ============ 交互命令 ============

(defun c:sel-diameter (/ ss lo hi res)
  "直径选圆：按直径范围选择圆。"
  "无返回值（交互命令）"
  "(c:sel-diameter)"
  (setq lo (getreal "\n最小直径: "))
  (setq hi (getreal "\n最大直径 (回车不限): "))
  (setq ss (ssget '((0 . "CIRCLE"))))
  (if ss
      (progn
        (setq res (at-select:ai-by-diameter (pickset:to-list ss) lo hi))
        (@select:show-result res "已选择圆"))
      (princ "\n未选择圆"))
  (princ))

(defun c:sel-dynblk (/ ss res)
  "动态块选择：选出选择集中的动态块参照。"
  "无返回值（交互命令）"
  "(c:sel-dynblk)"
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq res (at-select:ai-dynamic-blocks (pickset:to-list ss)))
        (@select:show-result res "已选择动态块"))
      (princ "\n未选择图块"))
  (princ))

(defun c:sel-anonblk (/ ss res)
  "匿名块选择：选出选择集中的匿名块参照（*U/*D/*E）。"
  "无返回值（交互命令）"
  "(c:sel-anonblk)"
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq res (at-select:ai-anonymous-blocks (pickset:to-list ss)))
        (@select:show-result res "已选择匿名块"))
      (princ "\n未选择图块"))
  (princ))

(princ)
