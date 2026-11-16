;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / level.lsp — M2-5 楼层体系与 M4-1 楼层显隐
;; 项目楼层表存在图形扩展字典（ATBIM-PROJ 的 LEVELS），构件按 LEVEL 归属。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:level-raw ()
  "项目楼层表原始数据（每层一个 alist）。"
  "alist 列表"
  "示例: (at-bim:level-raw)"
  (at-bim:proj-get "LEVELS"))

(defun at-bim:level-get (id / lv hit)
  "按楼层 ID 取楼层数据；没有返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:level-get \"L1\")"
  (setq lv (at-bim:level-raw))
  (foreach l lv
    (if (and (null hit) (equal (cdr (assoc "ID" l)) id))
        (setq hit l)))
  hit)

(defun at-bim:level-frame (id / l)
  "楼层 (标高 层高)；没有该层返回 (0.0 3000.0)。"
  "list"
  "示例: (at-bim:level-frame \"L1\")"
  (setq l (at-bim:level-get id))
  (if l
      (list (if (cdr (assoc "ELEV" l)) (cdr (assoc "ELEV" l)) 0.0)
            (if (cdr (assoc "HEIGHT" l)) (cdr (assoc "HEIGHT" l)) 3000.0))
      (list 0.0 3000.0)))

(defun at-bim:level-elev (id / l)
  "楼层标高；没有返回 nil。"
  "实数或 nil"
  "示例: (at-bim:level-elev \"L2\")"
  (setq l (at-bim:level-get id))
  (if l (cdr (assoc "ELEV" l)) nil))

(defun at-bim:level-add (id name elev height / lv new)
  "新增或覆盖楼层（按 ID），返回更新后的楼层表。"
  "alist 列表"
  "示例: (at-bim:level-add \"L2\" \"二层\" 3600.0 3000.0)"
  (at-bim:proj-init)
  (setq lv (at-bim:level-raw))
  (setq new (list (cons "ID" id) (cons "NAME" name)
                  (cons "ELEV" (float elev)) (cons "HEIGHT" (float height))))
  (setq lv (cons new
                 (vl-remove-if (function (lambda (l) (equal (cdr (assoc "ID" l)) id)))
                               lv)))
  (setq lv (vl-sort lv (function (lambda (a b)
                                   (< (cdr (assoc "ELEV" a)) (cdr (assoc "ELEV" b)))))))
  (at-bim:proj-set "LEVELS" lv)
  (princ (strcat "\n楼层 " id " " name " 标高 " (rtos elev 2 0) "。"))
  lv)

(defun at-bim:ai-level-list (/ lv r)
  "AI 入口：返回楼层表的一行式描述（ID/名称/标高/层高）。"
  "string"
  "示例: (at-bim:ai-level-list)"
  (setq lv (at-bim:level-raw))
  (if (null lv)
      "（无楼层）"
      (progn
        (setq r "")
        (foreach l lv
          (setq r (strcat r (if (= r "") "" " | ")
                          (cdr (assoc "ID" l)) "/"
                          (cdr (assoc "NAME" l)) "/"
                          (rtos (cdr (assoc "ELEV" l)) 2 0) "/"
                          (rtos (cdr (assoc "HEIGHT" l)) 2 0))))
        r)))

(defun at-bim:set-visible (en flag / d)
  "设置实体可见性（不依赖 ActiveX，直接改 60 组码）。"
  "T / nil"
  "示例: (at-bim:set-visible (car (entsel)) nil)"
  (setq d (entget en))
  (setq d (vl-remove-if (function (lambda (p) (= (car p) 60))) d))
  (if (not flag) (setq d (append d (list (cons 60 1)))))
  (entmod d))

(defun at-bim:ai-level-visibility (level / n data)
  "AI 入口：只显示指定楼层的构件，其余隐藏；level 为 nil 时全部显示。返回处理数量。"
  "整数"
  "示例: (at-bim:ai-level-visibility \"L2\")"
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" data)) level))
        (progn (at-bim:set-visible e T) (setq n (1+ n)))
        (at-bim:set-visible e nil)))
  (princ (strcat "\n显示 " (if level level "全部") "：" (itoa n) " 个构件。"))
  n)

(princ)
