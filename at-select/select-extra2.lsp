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
    ("匿名块选择" "(c:sel-anonblk)")
    ("按多值选" "(c:sel-multi)"))))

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

;; ============ 多值组合选择（类型/图层/颜色/块名） ============

(defun at-select:ai-by-multi (sel kind values / lst vals res en d v)
  "按多值选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   kind: type/layer/color/block（大小写不敏感）；
   values: 单值或值表（type 如 \"LINE\"，layer 如 (\"A\" \"B\")，
           color 如 (1 3)，block 为块名表）。
   返回匹配任一值的 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-multi nil \"layer\" '(\"WALL\" \"COLUMN\"))"
  (setq lst (@select:sel-ents sel)
        vals (if (listp values) values (list values))
        kind (strcase (if (eq 'str (type kind)) kind "type"))
        res nil)
  (if (or (null lst) (null vals))
      (progn (princ "at-select:ai-by-multi: 参数无效") nil)
      (progn
        (foreach en lst
          (setq d (entget en))
          (if d
              (progn
                (setq v (cond
                          ((= kind "TYPE") (cdr (assoc 0 d)))
                          ((= kind "LAYER") (cdr (assoc 8 d)))
                          ((= kind "COLOR") (cdr (assoc 62 d)))
                          ((= kind "BLOCK")
                           (if (= "INSERT" (cdr (assoc 0 d)))
                               (cdr (assoc 2 d))
                               nil))
                          (t nil)))
                (if v
                    (foreach x vals
                      (if (cond ((numberp v) (= v x))
                                ((eq 'str (type v))
                                 (= (strcase v) (strcase (if (eq 'str (type x)) x (vl-princ-to-string x)))))
                                (t nil))
                          (setq res (cons en res))))))))
        (if res (reverse res) nil))))

(defun c:sel-multi (/ sel kind vals)
  "按多值选：输入类别与值表，选择匹配的图元。"
  "无返回值（交互命令）"
  "(c:sel-multi)"
  (initget "Type Layer Color Block")
  (setq kind (getkword "\n类别 [类型(T)/图层(L)/颜色(C)/块名(B)] <图层>: "))
  (if (null kind) (setq kind "Layer"))
  (setq vals (getstring t "\n值（逗号分隔）: "))
  (setq sel (at-select:ai-by-multi nil kind (string:to-list vals ",")))
  (@select:show-result sel (strcat kind " 匹配")))
(princ)

;; ============ 反向选择（补充） ============

(defun at-select:ai-invert (sel / lst res en)
  "反向选择：返回图中不在给定选择里的图元。
   sel: 选择集/ename 列表（nil 时返回 nil，避免与全图相同）。"
  "ename 列表或 nil"
  "(at-select:ai-invert (pickset:to-list (ssget)))"
  (setq lst (@select:sel-ents sel))
  (if (null lst)
      (progn (princ "at-select:ai-invert: 请传入当前选择") nil)
      (progn
        (foreach en (pickset:to-list (ssget "_X"))
          (if (not (member en lst)) (setq res (cons en res))))
        (if res (reverse res) nil))))

(@:add-menus
 '(("@lisp选择5"
    ("反向选择" "(at-select:invert)"))))

(defun at-select:invert (/ ss lst r)
  (if (setq ss (ssget))
      (progn
        (setq lst (pickset:to-list ss)
              r (at-select:ai-invert lst))
        (@select:show-result r "反向选择"))
      (princ "\n先选择要排除的图元"))
  (princ))
