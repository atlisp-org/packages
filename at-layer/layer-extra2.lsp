;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layer/layer-extra2.lsp — 图层扩展2：关块内层 / 前缀关闭 / 自动换层
;; AI 入口统一 @layer:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null std:layers) (require 'std:*))
(if (null layer:list) (require 'layer:*))
(if (null pickset:to-list) (require 'pickset:*))
(vl-load-com)

(@:add-menus
 '(("图层扩展2"
    ("关块内层" "(@layer:off-in-block)")
    ("前缀关闭" "(@layer:off-prefix)")
    ("自动换层" "(@layer:match-layer)"))))

;; ============ 公共辅助 ============

(defun @layer:ent-list (ents / lst)
  "内部：把 nil/ename/选择集/ename 表规范化为 ename 表；nil 取当前选择集。"
  "ename 表或 nil"
  "(@layer:ent-list (ssget))"
  (setq lst (cond ((null ents) (pickset:to-list (ssget "_I")))
                  ((eq 'ename (type ents)) (list ents))
                  ((eq 'pickset (type ents)) (pickset:to-list ents))
                  ((listp ents) ents)
                  (t nil)))
  lst)

(defun @layer:blk-def-layers (nm depth / b res d lay)
  "内部：递归收集块定义内实体（含嵌套块）用到的图层名表。"
  "字符串表或 nil"
  "(@layer:blk-def-layers \"图框\" 0)"
  (if (and (< depth 6) (eq 'str (type nm)) (tblobjname "BLOCK" nm))
      (progn
        (setq b (entnext (tblobjname "BLOCK" nm)))
        (while (and b (/= "ENDBLK" (cdr (assoc 0 (setq d (entget b))))))
          (if (setq lay (cdr (assoc 8 d)))
              (setq res (cons lay res)))
          (if (= "INSERT" (cdr (assoc 0 d)))
              (foreach x (@layer:blk-def-layers (cdr (assoc 2 d)) (1+ depth))
                (setq res (cons x res))))
          (setq b (entnext b)))
        res)))

(defun @layer:blk-ref-layers (blk / d nm res lay sub)
  "内部：收集一个块参照（块定义实体 + 属性）用到的图层名表。"
  "字符串表或 nil"
  "(@layer:blk-ref-layers (car (entsel)))"
  (setq d (entget blk))
  (if (and d (= "INSERT" (cdr (assoc 0 d))))
      (progn
        (if (setq lay (cdr (assoc 8 d))) (setq res (cons lay res)))
        (setq nm (cdr (assoc 2 d)))
        (foreach x (@layer:blk-def-layers nm 0)
          (setq res (cons x res)))
        (setq sub (entnext blk))
        (while (and sub (= "ATTRIB" (cdr (assoc 0 (setq d (entget sub))))))
          (if (setq lay (cdr (assoc 8 d)))
              (setq res (cons lay res)))
          (setq sub (entnext sub)))
        res)))

;; ============ 关块内层 ============

(defun @layer:ai-off-in-block (blks / lst cur names res b lay obj)
  "关闭选中块参照内部用到的图层（AI 入口，无交互）。
   blks: 块参照 ename/选择集/ename 表/nil(当前选择)；
   统计块定义实体、嵌套块和属性（组码 8）用到的图层，当前层跳过。
   返回被关闭的图层名表，失败返回 nil。
   示例: (@layer:ai-off-in-block (pickset:to-list (ssget)))"
  "字符串表或 nil"
  "(@layer:ai-off-in-block (pickset:to-list (ssget)))"
  (setq lst (@layer:ent-list blks))
  (if (null lst)
      (progn (princ " @layer:ai-off-in-block: 未选择块参照") nil)
      (progn
        (setq cur (getvar "clayer") names nil res nil)
        (foreach b lst
          (foreach lay (@layer:blk-ref-layers b)
            (if (and lay (/= lay "")
                     (not (member (strcase lay) (mapcar 'strcase names))))
                (setq names (cons lay names)))))
        (foreach lay names
          (if (and (/= (strcase lay) (strcase cur))
                   (setq obj (@layer:find-obj lay))
                   (@layer:vla-true-p (vla-get-layeron obj)))
              (if (@layer:set-layer-on obj nil)
                  (setq res (cons lay res)))))
        (princ (strcat " 已关闭 " (itoa (length res)) " 个图层"))
        (if res (reverse res) nil))))

(defun @layer:off-in-block (/ ss)
  "关块内层：选择块参照，关闭其内部实体（含属性）用到的图层。
   返回 nil。"
  "nil"
  "(@layer:off-in-block)"
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (command "_.UNDO" "Begin")
        (@layer:ai-off-in-block (pickset:to-list ss))
        (command "_.UNDO" "End"))
      (princ "\n未选择块参照，命令取消。"))
  (princ))

;; ============ 前缀关闭 ============

(defun @layer:ai-off-prefix (prefix / cur n res obj name)
  "关闭所有以 prefix 开头的图层（AI 入口，无交互，不区分大小写）。
   当前层无法关闭，自动跳过。
   返回被关闭的图层名表，失败返回 nil。
   示例: (@layer:ai-off-prefix \"标注\")"
  "字符串表或 nil"
  "(@layer:ai-off-prefix \"标注\")"
  (if (or (null prefix) (not (eq 'str (type prefix))) (= "" prefix))
      (progn (princ " @layer:ai-off-prefix: 前缀为空") nil)
      (progn
        (setq cur (getvar "clayer") n (strlen prefix) res nil)
        (vlax-for obj (std:layers)
          (setq name (vla-get-name obj))
          (if (and (>= (strlen name) n)
                   (= (strcase prefix) (substr (strcase name) 1 n))
                   (/= (strcase name) (strcase cur))
                   (@layer:vla-true-p (vla-get-layeron obj)))
              (if (@layer:set-layer-on obj nil)
                  (setq res (cons name res)))))
        (princ (strcat " 已关闭 " (itoa (length res)) " 个以 "
                       prefix " 开头的图层"))
        (if res (reverse res) nil))))

(defun @layer:off-prefix (/ prefix)
  "前缀关闭：输入图层名前缀，关闭所有匹配图层（当前层自动跳过）。
   返回 nil。"
  "nil"
  "(@layer:off-prefix)"
  (setq prefix (getstring t "\n图层名前缀: "))
  (if (= prefix "")
      (princ "\n前缀为空，命令取消。")
      (progn
        (command "_.UNDO" "Begin")
        (@layer:ai-off-prefix prefix)
        (command "_.UNDO" "End")))
  (princ))

;; ============ 自动换层 ============

(defun @layer:ai-match-layer (ents / lst res en d lay)
  "把当前层设为第一个选中实体的图层（AI 入口，无交互）。
   ents: ename/选择集/ename 表/nil(当前选择)。
   返回图层名，失败返回 nil。
   示例: (@layer:ai-match-layer (pickset:to-list (ssget)))"
  "string 或 nil"
  "(@layer:ai-match-layer (pickset:to-list (ssget)))"
  (setq lst (@layer:ent-list ents))
  (if (null lst)
      (progn (princ " @layer:ai-match-layer: 未选择实体") nil)
      (progn
        (setq res nil)
        (foreach en lst
          (if (and (null res)
                   (setq d (entget en))
                   (setq lay (cdr (assoc 8 d))))
              (setq res lay)))
        (cond
          ((null res)
           (princ " @layer:ai-match-layer: 实体没有图层")
           nil)
          ((null (tblsearch "LAYER" res))
           (princ (strcat " @layer:ai-match-layer: 图层不存在 " res))
           nil)
          (t
           (setvar "clayer" res)
           (princ (strcat " 当前层已设为 " res))
           res)))))

(defun @layer:match-layer (/ ss)
  "自动换层：选择对象，把当前层设为第一个对象的图层。
   返回 nil。"
  "nil"
  "(@layer:match-layer)"
  (setq ss (ssget))
  (if ss
      (@layer:ai-match-layer (pickset:to-list ss))
      (princ "\n未选择对象，命令取消。"))
  (princ))

(princ)

;; ============ 全部图层状态批量设置 ============

(defun @layer:ai-set-all (on freeze lock / res name obj cur changed)
  "批量设置全部图层状态（AI 入口，无交互）。
   on: 1=打开 / 0=关闭 / nil=不改；
   freeze: 1=冻结 / 0=解冻 / nil=不改（当前层跳过冻结）；
   lock: 1=锁定 / 0=解锁 / nil=不改。
   返回被修改的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-set-all 1 0 0)"
  (setq cur (strcase (getvar "clayer"))
        res nil)
  (vlax-for obj (std:layers)
    (setq name (vla-get-name obj)
          changed nil)
    (cond
      ((= on 1) (if (@layer:set-layer-on obj t) (setq changed t)))
      ((= on 0) (if (@layer:set-layer-on obj nil) (setq changed t))))
    (cond
      ((= freeze 1)
       (if (/= (strcase name) cur)
           (if (not (vl-catch-all-error-p
                     (vl-catch-all-apply 'vla-put-freeze (list obj :vlax-true))))
               (setq changed t))))
      ((= freeze 0)
       (if (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-put-freeze (list obj :vlax-false))))
           (setq changed t))))
    (cond
      ((= lock 1)
       (if (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-put-lock (list obj :vlax-true))))
           (setq changed t)))
      ((= lock 0)
       (if (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-put-lock (list obj :vlax-false))))
           (setq changed t))))
    (if changed (setq res (cons name res))))
  (princ (strcat "\n已修改 " (itoa (length res)) " 个图层状态"))
  (if res (reverse res) nil))

(defun @layer:all-state (on freeze lock label / r)
  (setq r (@layer:ai-set-all on freeze lock))
  (princ (strcat "\n" label ": " (itoa (if r (length r) 0)) " 个图层"))
  (princ))

(defun @layer:all-on () "全部图层打开" "nil" "(@layer:all-on)" (@layer:all-state 1 nil nil "全部打开"))
(defun @layer:all-off () "全部图层关闭" "nil" "(@layer:all-off)" (@layer:all-state 0 nil nil "全部关闭"))
(defun @layer:all-freeze () "全部图层冻结（当前层跳过）" "nil" "(@layer:all-freeze)" (@layer:all-state nil 1 nil "全部冻结"))
(defun @layer:all-thaw () "全部图层解冻" "nil" "(@layer:all-thaw)" (@layer:all-state nil 0 nil "全部解冻"))
(defun @layer:all-lock () "全部图层锁定" "nil" "(@layer:all-lock)" (@layer:all-state nil nil 1 "全部锁定"))
(defun @layer:all-unlock () "全部图层解锁" "nil" "(@layer:all-unlock)" (@layer:all-state nil nil 0 "全部解锁"))
(defun @layer:all-reset () "全部打开/解冻/解锁" "nil" "(@layer:all-reset)" (@layer:all-state 1 0 0 "全部复位"))

(@:add-menus
 '(("图层扩展3"
    ("全部打开" "(@layer:all-on)")
    ("全部关闭" "(@layer:all-off)")
    ("全部冻结" "(@layer:all-freeze)")
    ("全部解冻" "(@layer:all-thaw)")
    ("全部锁定" "(@layer:all-lock)")
    ("全部解锁" "(@layer:all-unlock)")
    ("全部复位" "(@layer:all-reset)"))))

;; ============ 快速建层 / 刷层 / 置入当前（补充） ============

(defun @layer:ai-make-layers (names color ltype / res n)
  "快速建层：批量创建缺失图层。返回新建层名表。"
  "字符串表或 nil"
  "(@layer:ai-make-layers (list \"A\" \"B\") 7 \"Continuous\")"
  (if (null names)
      (progn (princ "@layer:ai-make-layers: 名称表为空") nil)
      (progn
        (setq res nil)
        (foreach n (if (eq 'str (type names)) (list names) names)
          (if (and (eq 'str (type n)) (/= n "")
                   (null (tblsearch "layer" n)))
              (progn
                (layer:make n (if (numberp color) color 7)
                            (if (and (eq 'str (type ltype)) (/= ltype ""))
                                ltype "Continuous")
                            0)
                (if (tblsearch "layer" n) (setq res (cons n res))))))
        (if res (reverse res) nil))))

(defun @layer:ai-brush-layer (src ents / lay res e)
  "刷层：把源图元的图层刷给目标图元。返回修改表。"
  "ename 列表或 nil"
  "(@layer:ai-brush-layer (car (entsel)) (ssget))"
  (setq lay (entity:getdxf src 8))
  (if (null lay)
      (progn (princ "@layer:ai-brush-layer: 源对象无图层") nil)
      (progn
        (setq res nil)
        (foreach e (pickset:to-list (if (eq 'pickset (type ents))
                                        ents
                                        (pickset:from-list ents)))
          (if (entity:putdxf e 8 lay)
              (setq res (cons e res))))
        (if res (reverse res) nil))))

(defun @layer:ai-ent-to-current (ents / cur res e)
  "置入当前：把图元移到当前图层。返回修改表。"
  "ename 列表或 nil"
  "(@layer:ai-ent-to-current (ssget))"
  (setq cur (getvar "clayer")
        res nil)
  (foreach e (pickset:to-list (if (eq 'pickset (type ents))
                                  ents
                                  (pickset:from-list ents)))
    (if (entity:putdxf e 8 cur)
        (setq res (cons e res))))
  (if res (reverse res) nil))

;; ============ 快捷图层（补充） ============

(defun @layer:ai-set-current (name / lay)
  "快捷图层：按名称设为当前层，不存在则创建。返回图层名，失败 nil。"
  "字符串或 nil"
  "(@layer:ai-set-current \\"WALL\\")"
  (if (or (null name) (not (eq 'str (type name))) (= name ""))
      (progn (princ "@layer:ai-set-current: 图层名无效") nil)
      (progn
        (if (null (tblsearch "layer" name))
            (layer:make name 7 "Continuous" 0))
        (if (tblsearch "layer" name)
            (progn (setvar "clayer" name) name)
            nil))))

(@:add-menus
 '(("图层快捷"
    ("设为当前层" "(@layer:set-current)"))))

(defun @layer:set-current (/ n r)
  (setq n (getstring t "\\n图层名: "))
  (setq r (@layer:ai-set-current n))
  (if r (princ (strcat "\\n当前层: " r)))
  (princ))
