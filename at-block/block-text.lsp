;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-block/block-text.lsp — 块内文字（属性/块定义文字）批处理
;; 复现贱人工具箱 6.6 的块类命令：块内字高、块内字宽、块内加减。
;;   - 属性（ATTRIB）是每个块参照自己的图元，可按参照单独改；
;;   - 块定义里的 TEXT/ATTDEF 由所有参照共享，改一次全部参照生效。
;; AI 入口统一 @block:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:numberp) (require 'string:*))
(if (null block:get-attrib-ents) (require 'block:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null p:enamep) (require 'p:*))

(@:add-menus
 '((_ "Block Text")
    ((_ "Attribute height") "(@block:attrib-height)")
    ((_ "Attribute width") "(@block:attrib-width)")
    ((_ "Attribute add/sub") "(@block:attrib-addsub)")
    ((_ "Block text height") "(@block:deftext-height)")
    ((_ "Block text width") "(@block:deftext-width)")
    ((_ "Block text add/sub") "(@block:deftext-addsub)")))

;; ============ 公共辅助 ============

(defun @block:dec-count (s / p)
  "数字字符串的小数位数（没有小数点返回 0）。"
  "整数"
  "(@block:dec-count \"12.50\") => 2"
  (setq p (vl-string-search "." s))
  (if p (- (strlen s) p 1) 0))

(defun @block:num-format (v digits)
  "按小数位数格式化数字；digits 为 nil 时整数用 itoa、实数保留 2 位。"
  "字符串"
  "(@block:num-format 3.5 2) => \"3.50\""
  (cond
    ((and (numberp digits) (>= digits 0)) (rtos v 2 digits))
    ((= v (fix v)) (itoa (fix v)))
    (t (rtos v 2 2))))

(defun @block:content-add (content delta digits / s d)
  "把数字字符串加 delta，返回新字符串；非数字返回 nil。
   digits 为 nil 时沿用原字符串的小数位数。"
  "字符串或 nil"
  "(@block:content-add \"12.50\" 1.5 nil) => \"14.00\""
  (setq s (if (eq 'str (type content)) (vl-string-trim " \t" content) nil))
  (if (and s (string:numberp s))
      (progn
        (setq d (if (numberp digits) digits (@block:dec-count s)))
        (@block:num-format (+ (atof s) delta) d))
      nil))

(defun @block:attrib-ents (blks / res a)
  "取一批块参照上的属性实体表（块名会展开为全部同名参照）。"
  "ename 列表或 nil"
  "(@block:attrib-ents (ssget '((0 . \"INSERT\"))))"
  (foreach e (@block:blk-refs blks)
    (foreach a (block:get-attrib-ents e)
      (if (not (member a res))
          (setq res (cons a res)))))
  (reverse res))

(defun @block:def-ents (name / e res typ)
  "取块定义内的图元 ename 表（不含 ENDBLK 与嵌套块内部）。"
  "ename 列表或 nil"
  "(@block:def-ents \"图框\")"
  (if (tblobjname "block" name)
      (progn
        (setq e (entnext (tblobjname "block" name)))
        (setq res nil)
        (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
          (setq typ (cdr (assoc 0 (entget e))))
          (if (member typ (list "TEXT" "MTEXT" "ATTDEF"))
              (setq res (cons e res)))
          (setq e (entnext e)))
        (reverse res))
      nil))

(defun @block:def-set (names dxf value / res e n)
  "批量写块定义内文字图元的 DXF 组码（内部函数）。"
  "ename 列表或 nil"
  "(@block:def-set '(\"图框\") 40 3.0)"
  (setq res nil)
  (foreach n (@block:blk-names names)
    (foreach e (@block:def-ents n)
      (if (and (assoc dxf (entget e))
               (entity:putdxf e dxf value))
          (setq res (cons e res)))))
  (if res (reverse res) nil))

;; ============ 属性：字高 ============

(defun @block:ai-attrib-height (blks height / res a)
  "设置块参照内属性的字高（AI 入口，无交互）。
   blks: 块参照 ename/ename 表/选择集/块名；height: 字高（>0）。
   返回被修改的属性 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-attrib-height (ssget '((0 . \"INSERT\"))) 2.5)"
  (if (or (null blks) (null height) (not (numberp height)) (<= height 0))
      (progn (princ "@block:ai-attrib-height: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach a (@block:attrib-ents blks)
          (if (entity:putdxf a 40 height)
              (setq res (cons a res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个属性的字高"))
        (if res (reverse res) nil))))

(defun @block:attrib-height (/ ss h)
  "属性字高：选择带属性的块，统一属性字高。
   返回 nil。"
  "nil"
  "(@block:attrib-height)"
  (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
      (progn
        (setq h (getreal "\n新字高: "))
        (if (and h (> h 0))
            (@block:ai-attrib-height (pickset:to-list ss) h)
            (princ "\n字高无效，命令取消。")))
      (princ "\n未选择带属性的块，命令取消。"))
  (princ))

;; ============ 属性：字宽 ============

(defun @block:ai-attrib-width (blks factor / res a cur)
  "设置块参照内属性的宽度因子（AI 入口，无交互）。
   blks: 块参照 ename/ename 表/选择集/块名；factor: 宽度因子（>0）。
   返回被修改的属性 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-attrib-width (ssget '((0 . \"INSERT\"))) 0.8)"
  (if (or (null blks) (null factor) (not (numberp factor)) (<= factor 0))
      (progn (princ "@block:ai-attrib-width: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach a (@block:attrib-ents blks)
          (setq cur (cdr (assoc 41 (entget a))))
          (if (and (numberp cur) (/= cur factor)
                   (entity:putdxf a 41 factor))
              (setq res (cons a res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个属性的宽度因子"))
        (if res (reverse res) nil))))

(defun @block:attrib-width (/ ss f)
  "属性字宽：选择带属性的块，统一属性宽度因子。
   返回 nil。"
  "nil"
  "(@block:attrib-width)"
  (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
      (progn
        (setq f (getreal "\n新宽度因子 <0.8>: "))
        (if (null f) (setq f 0.8))
        (@block:ai-attrib-width (pickset:to-list ss) f))
      (princ "\n未选择带属性的块，命令取消。"))
  (princ))

;; ============ 属性：数值加减 ============

(defun @block:ai-attrib-addsub (blks delta digits / res a c new)
  "把块参照内的数字属性值加 delta（AI 入口，无交互）。
   blks: 块参照 ename/ename 表/选择集/块名；delta: 加数（负数即减）；
   digits: 保留小数位（nil=沿用原值小数位）。
   非数字的属性跳过。返回被修改的属性 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-attrib-addsub (ssget '((0 . \"INSERT\"))) 1 nil)"
  (if (or (null blks) (null delta) (not (numberp delta)))
      (progn (princ "@block:ai-attrib-addsub: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach a (@block:attrib-ents blks)
          (setq c (cdr (assoc 1 (entget a))))
          (if (setq new (@block:content-add c delta digits))
              (if (entity:putdxf a 1 new)
                  (setq res (cons a res)))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个属性值"))
        (if res (reverse res) nil))))

(defun @block:attrib-addsub (/ ss delta digits)
  "属性加减：选择带属性的块，把数字属性值统一加/减一个数。
   返回 nil。"
  "nil"
  "(@block:attrib-addsub)"
  (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
      (progn
        (setq delta (getreal "\n加数（负数即减）: "))
        (setq digits (getint "\n保留小数位 (回车沿用原值): "))
        (if delta
            (@block:ai-attrib-addsub (pickset:to-list ss) delta digits)
            (princ "\n未输入加数，命令取消。")))
      (princ "\n未选择带属性的块，命令取消。"))
  (princ))

;; ============ 块定义文字：字高 ============

(defun @block:ai-deftext-height (names height / res)
  "设置块定义内 TEXT/ATTDEF/MTEXT 的字高（AI 入口，无交互）。
   names: 块名/块参照/ename 表/选择集；height: 字高（>0）。
   注意：块定义由所有参照共享，修改后全部参照生效。
   返回被修改的定义图元 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-deftext-height (list \"图框\") 3.0)"
  (if (or (null names) (null height) (not (numberp height)) (<= height 0))
      (progn (princ "@block:ai-deftext-height: 参数无效") nil)
      (progn
        (setq res (@block:def-set names 40 height))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个块内文字的字高"))
        res)))

(defun @block:deftext-height (/ ss h)
  "块内字高：选择块，统一块定义内文字的字高（全部参照生效）。
   返回 nil。"
  "nil"
  "(@block:deftext-height)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq h (getreal "\n新字高: "))
        (if (and h (> h 0))
            (progn
              (@block:ai-deftext-height (pickset:to-list ss) h)
              (command "_.REGEN"))
            (princ "\n字高无效，命令取消。")))
      (princ "\n未选择块，命令取消。"))
  (princ))

;; ============ 块定义文字：字宽 ============

(defun @block:ai-deftext-width (names factor / res)
  "设置块定义内 TEXT/ATTDEF 的宽度因子（AI 入口，无交互）。
   names: 块名/块参照/ename 表/选择集；factor: 宽度因子（>0）。
   MTEXT 没有宽度因子，跳过。全部参照生效。
   返回被修改的定义图元 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-deftext-width (list \"图框\") 0.8)"
  (if (or (null names) (null factor) (not (numberp factor)) (<= factor 0))
      (progn (princ "@block:ai-deftext-width: 参数无效") nil)
      (progn
        (setq res (@block:def-set names 41 factor))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个块内文字的宽度因子"))
        res)))

(defun @block:deftext-width (/ ss f)
  "块内字宽：选择块，统一块定义内文字的宽度因子（全部参照生效）。
   返回 nil。"
  "nil"
  "(@block:deftext-width)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq f (getreal "\n新宽度因子 <0.8>: "))
        (if (null f) (setq f 0.8))
        (if (> f 0)
            (progn
              (@block:ai-deftext-width (pickset:to-list ss) f)
              (command "_.REGEN"))
            (princ "\n宽度因子无效，命令取消。")))
      (princ "\n未选择块，命令取消。"))
  (princ))

;; ============ 块定义文字：数值加减 ============

(defun @block:ai-deftext-addsub (names delta digits / res e c new)
  "把块定义内数字文字加 delta（AI 入口，无交互）。
   names: 块名/块参照/ename 表/选择集；delta: 加数（负数即减）；
   digits: 保留小数位（nil=沿用原值小数位）。
   只处理 TEXT；ATTDEF 改的是默认值，不影响已插入的属性。
   全部参照生效。返回被修改的定义图元 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(@block:ai-deftext-addsub (list \"轴号\") 1 nil)"
  (if (or (null names) (null delta) (not (numberp delta)))
      (progn (princ "@block:ai-deftext-addsub: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach n (@block:blk-names names)
          (foreach e (@block:def-ents n)
            (if (= "TEXT" (cdr (assoc 0 (entget e))))
                (progn
                  (setq c (cdr (assoc 1 (entget e))))
                  (if (setq new (@block:content-add c delta digits))
                      (if (entity:putdxf e 1 new)
                          (setq res (cons e res))))))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个块内文字"))
        (if res (reverse res) nil))))

(defun @block:deftext-addsub (/ ss delta digits)
  "块内加减：选择块，把块定义内数字文字统一加/减一个数（全部参照生效）。
   返回 nil。"
  "nil"
  "(@block:deftext-addsub)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq delta (getreal "\n加数（负数即减）: "))
        (setq digits (getint "\n保留小数位 (回车沿用原值): "))
        (if delta
            (progn
              (@block:ai-deftext-addsub (pickset:to-list ss) delta digits)
              (command "_.REGEN"))
            (princ "\n未输入加数，命令取消。")))
      (princ "\n未选择块，命令取消。"))
  (princ))

;; ============ 查看 ============

(defun @block:ai-attrib-list (blks / res a d)
  "列出块参照内的属性（AI 入口，无交互）。
   blks: 块参照 ename/ename 表/选择集/块名。
   返回 ((属性ename 标记 值 字高 字宽) ...)，无属性返回 nil。"
  "list 或 nil"
  "(@block:ai-attrib-list (ssget '((0 . \"INSERT\"))))"
  (foreach a (@block:attrib-ents blks)
    (setq d (entget a))
    (setq res (cons (list a
                          (cdr (assoc 2 d))
                          (cdr (assoc 1 d))
                          (cdr (assoc 40 d))
                          (cdr (assoc 41 d)))
                    res)))
  (if res (reverse res) nil))

(princ)
