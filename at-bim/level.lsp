;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / level.lsp — M2-5 楼层体系与 M4-1 楼层显隐
;; 项目楼层表存在图形扩展字典（ATBIM-PROJ 的 LEVELS），构件按 LEVEL 归属。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "复制到楼层" "(at-bim:level-copy-ui)")
(@:add-menu "BIM" "定义对齐点" "(at-bim:level-align-ui)")
(@:add-menu "BIM" "自动对齐点" "(at-bim:level-align-auto-ui)")
(@:add-menu "BIM" "对齐楼层" "(at-bim:level-align-apply-ui)")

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

(defun at-bim:level-align-get (id / l)
  "取某楼层的对齐点 (x y)；没有返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:level-align-get \"L1\")"
  (setq l (at-bim:level-get id))
  (if l (cdr (assoc "ALIGN" l)) nil))

(defun at-bim:level-align-set (id pt / lv l new)
  "设置某楼层的对齐点 (x y)，返回更新后的楼层表；楼层不存在返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:level-align-set \"L1\" (list 1000.0 2000.0))"
  (setq l (at-bim:level-get id))
  (if (null l)
      (progn (princ (strcat "\nat-bim:level-align-set: 没有楼层 " id "。")) nil)
      (progn
        (setq new (cons (cons "ALIGN" (list (float (car pt)) (float (cadr pt))))
                        (vl-remove-if (function (lambda (p) (equal (car p) "ALIGN"))) l)))
        (setq lv (at-bim:level-raw))
        (setq lv (mapcar (function (lambda (x)
                                     (if (equal (cdr (assoc "ID" x)) id) new x)))
                         lv))
        (at-bim:proj-set "LEVELS" lv)
        lv)))

(defun at-bim:ai-level-align-list (/ lv r a)
  "AI 入口：返回各楼层对齐点的一行式描述。"
  "string"
  "示例: (at-bim:ai-level-align-list)"
  (setq lv (at-bim:level-raw)
        r "")
  (foreach l lv
    (setq a (cdr (assoc "ALIGN" l)))
    (setq r (strcat r (if (= r "") "" " | ")
                    (cdr (assoc "ID" l)) "@"
                    (if a
                        (strcat "(" (rtos (car a) 2 0) "," (rtos (cadr a) 2 0) ")")
                        "未设"))))
  (if (= r "") "（无楼层）" r))

(defun at-bim:ai-level-align (id pt)
  "AI 入口：设置楼层对齐点 (x y)，返回点；楼层不存在返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:ai-level-align \"L1\" (list 0.0 0.0))"
  (if (and id pt (numberp (car pt)) (numberp (cadr pt)))
      (if (at-bim:level-align-set id pt) pt nil)
      (progn (princ "\nat-bim:ai-level-align: 需要楼层 ID 与 (x y)。") nil)))

(defun at-bim:level-align-apply-ui (/ p target)
  "交互：把所有楼层按各自对齐点平移到共同目标点（默认 (0 0)）。"
  "整数"
  "示例: (at-bim:level-align-apply-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n当前对齐点：" (at-bim:ai-level-align-list)))
  (setq p (getpoint "\n目标点 <0,0>:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq target (list (car p) (cadr p))))
      (setq target (list 0.0 0.0)))
  (at-bim:ai-level-align-apply target))

(defun at-bim:level-align-ui (/ id p)
  "交互：输入楼层 ID，在图中拾取该层的对齐点。"
  "二维点或 nil"
  "示例: (at-bim:level-align-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq id (getstring "\n楼层 ID <L1>:"))
  (if (= id "") (setq id (at-bim:default-level)))
  (setq p (getpoint "\n拾取该层对齐点（轴线交点/角点）:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq p (list (car p) (cadr p)))
        (at-bim:level-align-set id p)
        (princ (strcat "\n" id " 对齐点：" (rtos (car p) 2 0) ", " (rtos (cadr p) 2 0))))
      (princ "\n已取消。"))
  p)

(defun at-bim:align-bbox-center (els / first xmin ymin xmax ymax e d pts p)
  "一组构件的 OUTLINE 包围盒中心；没有轮廓返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:align-bbox-center (at-bim:level-elems \"L1\"))"
  (setq first T)
  (foreach e els
    (setq d (at-bim:get-data e)
          pts (cdr (assoc "OUTLINE" d)))
    (if pts
        (foreach p pts
          (if first
              (setq xmin (car p) xmax (car p) ymin (cadr p) ymax (cadr p) first nil)
              (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                    ymin (min ymin (cadr p)) ymax (max ymax (cadr p)))))))
  (if first nil (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0))))

(defun at-bim:align-filter (els classes / e out)
  "按 CLASS 过滤构件。"
  "ename 列表"
  "示例: (at-bim:align-filter els '(\"WALL\" \"COLUMN\"))"
  (setq out nil)
  (foreach e els
    (if (member (cdr (assoc "CLASS" (at-bim:get-data e))) classes)
        (setq out (cons e out))))
  (reverse out))

(defun at-bim:ai-level-align-auto (level mode / lv classes els c n out)
  "AI 入口：按构件包围盒中心自动设置楼层对齐点，返回设置数量。
level 为 nil 时处理所有楼层；mode: COLUMNS（默认）/WALLS/SPACES/ALL。"
  "整数"
  "示例: (at-bim:ai-level-align-auto nil \"COLUMNS\")"
  (setq classes (cond ((equal mode "WALLS") '("WALL"))
                      ((equal mode "SPACES") '("SPACE"))
                      ((equal mode "ALL") '("WALL" "COLUMN" "SPACE"))
                      (T '("COLUMN"))))
  (setq lv (at-bim:level-raw)
        n 0)
  (foreach l lv
    (if (or (null level) (equal (cdr (assoc "ID" l)) level))
        (progn
          (setq els (at-bim:align-filter (at-bim:level-elems (cdr (assoc "ID" l))) classes))
          (setq c (at-bim:align-bbox-center els))
          (if c
              (progn
                (at-bim:level-align-set (cdr (assoc "ID" l)) c)
                (setq n (1+ n)))))))
  (princ (strcat "\n自动对齐点：" (itoa n) " 层。"))
  n)

(defun at-bim:level-align-auto-ui (/ level mode)
  "交互：选择楼层与对齐模式，自动设置对齐点。"
  "整数"
  "示例: (at-bim:level-align-auto-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq level (getstring "\n楼层 ID（回车=全部）:"))
  (if (= level "") (setq level nil))
  (setq mode (getstring "\n对齐模式 [COLUMNS/WALLS/SPACES/ALL] <COLUMNS>:"))
  (if (= mode "") (setq mode "COLUMNS"))
  (at-bim:ai-level-align-auto level mode))

(defun at-bim:pt-shift-xy (p dx dy)
  "二维/三维点平移 X/Y。"
  "点表"
  "示例: (at-bim:pt-shift-xy '(0 0 3000) 100.0 200.0)"
  (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
      (if (and (numberp (caddr p)))
          (list (+ (car p) dx) (+ (cadr p) dy) (caddr p))
          (list (+ (car p) dx) (+ (cadr p) dy)))
      p))

(defun at-bim:shift-xy-param (key val dx dy)
  "按参数名平移 X/Y：PTS/P1/P2/PT。"
  "值"
  "示例: (at-bim:shift-xy-param \"PT\" '(0 0) 100.0 200.0)"
  (cond ((equal key "PTS") (if (listp val) (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy))) val) val))
        ((or (equal key "P1") (equal key "P2") (equal key "PT"))
         (at-bim:pt-shift-xy val dx dy))
        (T val)))

(defun at-bim:shift-xy-data (data dx dy / params ops out)
  "平移构件 LData 中的平面坐标：PARAMS、OUTLINE/INNER、OPENINGS.PT。"
  "alist"
  "示例: (at-bim:shift-xy-data data 100.0 200.0)"
  (setq params (cdr (assoc "PARAMS" data)))
  (if params
      (setq params (mapcar (function (lambda (kv)
                                       (cons (car kv)
                                             (at-bim:shift-xy-param (car kv) (cdr kv) dx dy))))
                           params)))
  (setq out (vl-remove-if (function (lambda (p) (member (car p) '("PARAMS" "OUTLINE" "INNER" "OPENINGS")))) data))
  (setq out (cons (cons "PARAMS" params) out))
  (if (cdr (assoc "OUTLINE" data))
      (setq out (cons (cons "OUTLINE" (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy)))
                                              (cdr (assoc "OUTLINE" data))))
                      out)))
  (if (cdr (assoc "INNER" data))
      (setq out (cons (cons "INNER" (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy)))
                                            (cdr (assoc "INNER" data))))
                      out)))
  (if (cdr (assoc "OPENINGS" data))
      (progn
        (setq ops nil)
        (foreach op (cdr (assoc "OPENINGS" data))
          (setq ops (cons (mapcar (function (lambda (p)
                                              (if (equal (car p) "PT")
                                                  (cons "PT" (at-bim:pt-shift-xy (cdr p) dx dy))
                                                  p)))
                                  op)
                          ops)))
        (setq out (cons (cons "OPENINGS" (reverse ops)) out))))
  out)

(defun at-bim:shift-xy-ent (e dx dy / obj d r)
  "把实体和它的 LData 一起平移 X/Y；实体移动失败时不动 LData，返回 nil。"
  "T / nil"
  "示例: (at-bim:shift-xy-ent (car (entsel)) 100.0 200.0)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq r (vl-catch-all-apply 'vla-Move
                                    (list obj (vlax-3d-point 0.0 0.0 0.0)
                                          (vlax-3d-point dx dy 0.0))))
        (if (vl-catch-all-error-p r)
            nil
            (progn
              (setq d (at-bim:get-data e))
              (if d (at-bim:set-data e (at-bim:shift-xy-data d dx dy)))
              T)))))

(defun at-bim:ai-level-align-apply (target / lv l id a dx dy c n)
  "AI 入口：把所有楼层按各自 ALIGN 点平移到 target（默认 (0 0)），返回移动构件数。
先 at-bim:ai-level-align-auto 或 level-align-set 定义对齐点，再调用本函数。"
  "整数"
  "示例: (at-bim:ai-level-align-apply '(0.0 0.0))"
  (if (null target) (setq target (list 0.0 0.0)))
  (setq lv (at-bim:level-raw)
        n 0)
  (foreach l lv
    (setq id (cdr (assoc "ID" l))
          a (cdr (assoc "ALIGN" l)))
    (if a
        (progn
          (setq dx (- (car target) (car a))
                dy (- (cadr target) (cadr a)))
          (if (or (> (abs dx) 0.01) (> (abs dy) 0.01))
              (progn
                (foreach e (at-bim:level-elems id)
                  (if (at-bim:shift-xy-ent e dx dy) (setq n (1+ n))))
                (at-bim:level-align-set id target)))
          (if (and (= dx 0.0) (= dy 0.0))
              (at-bim:level-align-set id target)))))
  (princ (strcat "\n按对齐点平移 " (itoa n) " 个构件。"))
  n)

(defun at-bim:level-add (id name elev height / lv new old)
  "新增或覆盖楼层（按 ID），返回更新后的楼层表。"
  "alist 列表"
  "示例: (at-bim:level-add \"L2\" \"二层\" 3600.0 3000.0)"
  (at-bim:proj-init)
  (setq lv (at-bim:level-raw))
  (setq new (list (cons "ID" id) (cons "NAME" name)
                  (cons "ELEV" (float elev)) (cons "HEIGHT" (float height))))
  (setq old (at-bim:level-get id))
  (if (and old (cdr (assoc "ALIGN" old)))
      (setq new (cons (cons "ALIGN" (cdr (assoc "ALIGN" old))) new)))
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
