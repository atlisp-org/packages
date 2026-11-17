;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / level.lsp — M2-5 楼层体系与 M4-1 楼层显隐
;; 项目楼层表存在图形扩展字典（ATBIM-PROJ 的 LEVELS），构件按 LEVEL 归属。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "复制到楼层" "(at-bim:level-copy-ui)");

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

;;; ---------------------------------------------------------------- 标准层复制

(defun at-bim:shift-pt (p dz)
  "三维点沿 Z 平移 dz；二维点原样返回。"
  "点表"
  "示例: (at-bim:shift-pt '(0 0 3000) 3600.0) => (0 0 6600.0)"
  (if (and (listp p) (= (length p) 3) (numberp (caddr p)))
      (list (car p) (cadr p) (+ (caddr p) dz))
      p))

(defun at-bim:shift-param (key val dz)
  "按参数名调整标高：Z 加 dz；PTS / P1 / P2 中的三维点加 dz。"
  "调整后的值"
  "示例: (at-bim:shift-param \"Z\" 0.0 3600.0) => 3600.0"
  (cond
    ((equal key "Z") (if (numberp val) (+ val dz) val))
    ((equal key "PTS")
     (if (listp val)
         (mapcar (function (lambda (p) (at-bim:shift-pt p dz))) val)
         val))
    ((or (equal key "P1") (equal key "P2")) (at-bim:shift-pt val dz))
    (T val)))

(defun at-bim:shift-data (d id to dz / params)
  "复制构件参数表：换 ID/楼层、清 GUID、按 dz 调整 Z 向数据。"
  "新的 alist"
  "示例: (at-bim:shift-data data \"W-L2-0007\" \"L2\" 3600.0)"
  (setq params (cdr (assoc "PARAMS" d)))
  (if params
      (setq params (mapcar (function (lambda (kv)
                                       (cons (car kv)
                                             (at-bim:shift-param (car kv) (cdr kv) dz))))
                           params)))
  (setq d (vl-remove-if (function (lambda (p)
                                    (member (car p) '("PARAMS" "ID" "LEVEL" "GUID"))))
                        d))
  (cons (cons "PARAMS" params)
        (cons (cons "ID" id)
              (cons (cons "LEVEL" to) d))))

(defun at-bim:copy-ent (e dz / obj cp)
  "复制实体并沿 Z 平移 dz，返回新 ename；失败 nil。"
  "ename 或 nil"
  "示例: (at-bim:copy-ent (car (entsel)) 3600.0)"
  (setq cp nil)
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (not (vl-catch-all-error-p obj))
      (progn
        (setq cp (vl-catch-all-apply 'vla-Copy (list obj)))
        (if (not (vl-catch-all-error-p cp))
            (progn
              (vl-catch-all-apply 'vla-Move
                                  (list cp (vlax-3d-point 0.0 0.0 0.0)
                                        (vlax-3d-point 0.0 0.0 dz)))
              (setq cp (vlax-vla-object->ename cp)))
            (setq cp nil))))
  (if (null cp)
      (progn
        (command "_.copy" e "" (list 0.0 0.0 0.0) (list 0.0 0.0 dz))
        (setq cp (entlast))
        (if (equal cp e) (setq cp nil))))
  cp)

(defun at-bim:ai-level-copy (from to dz / out n e d cls id en)
  "AI 入口：把 from 楼层全部构件复制到 to 楼层，并沿 Z 平移 dz。
洞口随墙参数一起复制；新构件重新编号、清空 GUID。
返回新 ename 表；参数不合法返回 nil。"
  "ename 列表或 nil"
  "示例: (at-bim:ai-level-copy \"L1\" \"L2\" 3600.0)"
  (cond
    ((or (null from) (null to) (null dz)) (princ "\nat-bim:ai-level-copy: 楼层或标高差为空。") nil)
    ((equal from to) (princ "\nat-bim:ai-level-copy: 源楼层与目标楼层相同。") nil)
    ((zerop dz) (princ "\nat-bim:ai-level-copy: 标高差为 0。") nil)
    (T
     (setq out nil n 0)
     (foreach e (at-bim:elems nil)
       (setq d (at-bim:get-data e))
       (if (equal (cdr (assoc "LEVEL" d)) from)
           (progn
             (setq cls (cdr (assoc "CLASS" d)))
             (setq en (if cls (at-bim:copy-ent e dz)))
             (if en
                 (progn
                   (setq id (at-bim:new-id cls to))
                   (at-bim:tag en id (at-bim:class-code cls))
                   (at-bim:set-data en (at-bim:shift-data d id to dz))
                   (setq out (cons en out) n (1+ n)))))))
     (princ (strcat "\nat-bim:ai-level-copy: " from " → " to " 复制 " (itoa n) " 个构件。"))
     (reverse out))))

(defun at-bim:level-copy-ui ( / from to dz)
  "交互：把某一层的全部构件复制到另一层并抬高。"
  "ename 列表或 nil"
  "示例: (at-bim:level-copy-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n现有楼层：" (at-bim:ai-level-list)))
  (setq from (getstring "\n源楼层 ID: "))
  (setq to (getstring "\n目标楼层 ID: "))
  (setq dz (getreal "\n标高差（mm）: "))
  (at-bim:guard 'at-bim:ai-level-copy (list from to dz)))

(princ)
