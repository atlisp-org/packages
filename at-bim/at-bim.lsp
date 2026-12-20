;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / at-bim.lsp — BIM 三维建模基础设施（M0）
;; 能力探测 / 环境保存恢复 / 构件语义存取（XData 索引 + LData 载荷）
;; 详见同目录 PLAN.md
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "能力探测" "(progn (princ (at-bim:ai-probe)))")

(defvar '*at-bim:appid* "ATBIM" "构件索引 XData 的应用名")
(defvar '*at-bim:ldata-key* "ATBIM-ELEM" "构件参数在实体扩展字典中的键")
(defvar '*at-bim:proj-key* "ATBIM-PROJ" "项目数据在图形扩展字典中的键")
(defvar '*at-bim:cap* nil "方法能力探测结果缓存，见 at-bim:probe")
(defvar '*at-bim:bool-map* nil "布尔操作码映射，见 at-bim:probe-boolean")
(defvar '*at-bim:export-last* nil "最近一次导出处理的构件 ID；出错时用于定位")

(defvar '*at-bim:class-codes*
  '(("WALL" . 1) ("COLUMN" . 2) ("BEAM" . 3) ("SLAB" . 4)
    ("DOOR" . 5) ("WINDOW" . 6) ("STAIR" . 7) ("OPENING" . 8)
    ("PIPE" . 9) ("EQUIPMENT" . 10) ("SPACE" . 11) ("FLOOR" . 12)
    ("SENSOR" . 13) ("DUCT" . 14) ("CABLE" . 15) ("TRAY" . 16) ("LIGHT" . 17))
  "构件类型码，写入 XData 1070 组，用于 ssget 后按类型筛选")

(defvar '*at-bim:class-prefix*
  '(("WALL" . "W") ("COLUMN" . "C") ("BEAM" . "B") ("SLAB" . "S")
    ("DOOR" . "D") ("WINDOW" . "N") ("STAIR" . "T") ("OPENING" . "O")
    ("PIPE" . "P") ("EQUIPMENT" . "E") ("SPACE" . "SP") ("FLOOR" . "F")
    ("SENSOR" . "SNS") ("DUCT" . "DU") ("CABLE" . "CA") ("TRAY" . "TR")
    ("LIGHT" . "LT"))
  "构件编号前缀")

;;; ---------------------------------------------------------------- 环境管理

(defun at-bim:env-save (/ r)
  "保存建模过程会改动的系统变量。"
  "((变量名 . 值) ...)"
  "示例: (setq env (at-bim:env-save)) ... (at-bim:env-restore env)"
  (setq r nil)
  (foreach v '("DELOBJ" "OSMODE" "CMDECHO" "CLAYER" "INSUNITS" "MEASUREMENT" "REGENMODE")
    (setq r (cons (cons v (getvar v)) r)))
  (reverse r))

(defun at-bim:env-restore (env)
  "恢复 at-bim:env-save 保存的系统变量。"
  "nil"
  "示例: (at-bim:env-restore env)"
  (foreach p env
    (if (and p (car p) (not (null (cdr p))))
        (vl-catch-all-apply 'setvar (list (car p) (cdr p)))))
  (princ))

;;; ---------------------------------------------------------------- 能力探测

(defun at-bim:probe-boolean (/ ms a b r vol tol res)
  "实测 vla-Boolean 的操作码：用两个已知体积的立方体分别做并/交/差，按体积判定。
会在当前空间短暂创建并删除两个 1000 立方体。"
  "(\"UNION\" . 0) (\"INTERSECTION\" . 1) (\"SUBTRACT\" . 2)；探测失败返回 nil"
  "示例: (at-bim:probe-boolean)"
  (setq tol 1000000.0)
  (if (or (null vla-AddBox) (null vla-Boolean))
      nil
      (progn
        (setq ms (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
        (setq res nil)
        (foreach op '(0 1 2)
          (setq a (vl-catch-all-apply 'vla-AddBox
                    (list ms (vlax-3d-point 0.0 0.0 0.0) 1000.0 1000.0 1000.0)))
          (setq b (vl-catch-all-apply 'vla-AddBox
                    (list ms (vlax-3d-point 500.0 500.0 500.0) 1000.0 1000.0 1000.0)))
          (if (and a b (not (vl-catch-all-error-p a)) (not (vl-catch-all-error-p b)))
              (progn
                (setq r (vl-catch-all-apply 'vla-Boolean (list a op b)))
                (setq vol (if (vl-catch-all-error-p r)
                              nil
                              (vl-catch-all-apply 'vla-get-Volume (list a))))
                (if (vl-catch-all-error-p vol) (setq vol nil))
                (cond ((and vol (< (abs (- vol 1875000000.0)) tol))
                       (setq res (cons (cons "UNION" op) res)))
                      ((and vol (< (abs (- vol 125000000.0)) tol))
                       (setq res (cons (cons "INTERSECTION" op) res)))
                      ((and vol (< (abs (- vol 875000000.0)) tol))
                       (setq res (cons (cons "SUBTRACT" op) res))))
                (vl-catch-all-apply 'vla-Delete (list a))
                (vl-catch-all-apply 'vla-Delete (list b)))))
        (if (= (length res) 3) (reverse res)))))

(defun at-bim:probe (/ r v)
  "探测当前 CAD 的三维建模能力，结果缓存到 *at-bim:cap* 与 *at-bim:bool-map*。"
  "alist，如 ((vla-AddBox . T) (COMMAND-S . T) ...)"
  "示例: (at-bim:probe)"
  (if *at-bim:cap*
      *at-bim:cap*
      (progn
        (setq r (list (cons 'CAD (strcat (getvar "PROGRAM") " " (getvar "ACADVER")))))
        (foreach s '(vla-AddBox vla-AddRegion vla-AddExtrudedSolid
                     vla-AddExtrudedSolidAlongPath vla-AddRevolvedSolid
                     vla-AddLoftedSolid vla-AddSweptSolid vla-Boolean
                     vla-CheckInterference vla-get-Volume vlax-ldata-put)
          (setq v (vl-catch-all-apply 'eval (list s)))
          (setq r (cons (cons s (if (or (vl-catch-all-error-p v) (null v)) nil T)) r)))
        (setq r (cons (cons 'COMMAND-S (if command-s T)) r))
        (setq *at-bim:cap* (reverse r))
        (setq *at-bim:bool-map* (at-bim:probe-boolean))
        *at-bim:cap*)))

(defun at-bim:join (lst sep / r)
  "把字符串表用分隔符连成一个字符串。"
  "字符串"
  "示例: (at-bim:join '(\"a\" \"b\") \" \") => \"a b\""
  (setq r "")
  (foreach s lst
    (setq r (if (= r "") s (strcat r sep s))))
  r)

(defun at-bim:ai-probe (/ tks)
  "AI 调用入口：返回当前 CAD 的 3D 能力报告（单行字符串）。
方法名后 += 表示存在、-= 表示不存在；BOOL-* 是实测的操作码。"
  "string"
  "示例: (at-bim:ai-probe)"
  (at-bim:probe)
  (setq tks (list (strcat "CAD=" (cdr (assoc 'CAD *at-bim:cap*)))))
  (foreach p *at-bim:cap*
    (if (not (eq (car p) 'CAD))
        (setq tks (cons (strcat (vl-princ-to-string (car p))
                                (if (cdr p) "=+" "=-"))
                        tks))))
  (foreach p *at-bim:bool-map*
    (setq tks (cons (strcat "BOOL-" (car p) "=" (itoa (cdr p))) tks)))
  (at-bim:join (reverse tks) " "))

;;; ---------------------------------------------------------------- 构件语义

(defun at-bim:->obj (ent)
  "把 ename / VLA 对象统一转成 VLA 对象。"
  "VLA 对象"
  "示例: (at-bim:->obj (entlast))"
  (if (= (type ent) 'VLA-OBJECT) ent (vlax-ename->vla-object ent)))

(defun at-bim:set-data (ent data)
  "给构件写入 BIM 参数表（存扩展字典，无 XData 长度限制）。"
  "data"
  "示例: (at-bim:set-data (entlast) '((\"CLASS\" . \"WALL\") (\"ID\" . \"W-L1-0001\")))"
  (vlax-ldata-put (at-bim:->obj ent) *at-bim:ldata-key* data)
  data)

(defun at-bim:get-data (ent / d)
  "读取构件 BIM 参数表；没有则返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:get-data (car (entsel)))"
  (setq d (vl-catch-all-apply 'vlax-ldata-get
            (list (at-bim:->obj ent) *at-bim:ldata-key*)))
  (if (vl-catch-all-error-p d) nil d))

(defun at-bim:tag (ent id code / d)
  "给构件打 XData 索引：ID + 类型码，供 ssget 快速筛选。"
  "id"
  "示例: (at-bim:tag (entlast) \"W-L1-0001\" 1)"
  (if (null (tblsearch "APPID" *at-bim:appid*)) (regapp *at-bim:appid*))
  (setq d (vl-remove-if (function (lambda (p) (= (car p) -3))) (entget ent)))
  (entmod (append d
                  (list (list -3 (list *at-bim:appid*
                                       (cons 1000 id)
                                       (cons 1070 (if code code 0)))))))
  id)

(defun at-bim:class-of (ent / x a)
  "读取构件的类型码（1070）；无索引返回 nil。"
  "整数或 nil"
  "示例: (at-bim:class-of (entlast))"
  (setq x (cdr (assoc -3 (entget ent (list *at-bim:appid*)))))
  (setq a (cdr (assoc *at-bim:appid* x)))
  (cdr (assoc 1070 a)))

(defun at-bim:elems (code / ss i e r)
  "返回图中全部 BIM 构件（可按类型码过滤）。
注意 ssget 的 XData 过滤必须写成 (-3 (\"ATBIM\"))，写成 (1001 . \"ATBIM\") 会报列表值错误。"
  "ename 列表"
  "示例: (at-bim:elems 1) ; 全部墙"
  (setq ss (ssget "X" (list (list -3 (list *at-bim:appid*)))))
  (setq i 0
        r nil)
  (if ss
      (repeat (sslength ss)
        (setq e (ssname ss i)
              i (1+ i))
        (if (or (null code) (= code (at-bim:class-of e)))
            (setq r (cons e r)))))
  (reverse r))

;;; ---------------------------------------------------------------- 项目数据

(defun at-bim:proj-all (/ d)
  "读取图形级 BIM 项目数据；没有则返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:proj-all)"
  (setq d (vl-catch-all-apply 'vlax-ldata-get
            (list (namedobjdict) *at-bim:proj-key*)))
  (if (vl-catch-all-error-p d) nil d))

(defun at-bim:proj-get (key / d)
  "读取项目数据中的一项。"
  "值或 nil"
  "示例: (at-bim:proj-get \"UNITS\")"
  (setq d (at-bim:proj-all))
  (cdr (assoc key d)))

(defun at-bim:proj-set (key val / d)
  "写入项目数据中的一项（覆盖同名项）。"
  "val"
  "示例: (at-bim:proj-set \"UNITS\" \"mm\")"
  (setq d (at-bim:proj-all))
  (setq d (cons (cons key val)
                (vl-remove-if (function (lambda (p) (equal (car p) key))) d)))
  (vlax-ldata-put (namedobjdict) *at-bim:proj-key* d)
  val)

(defun at-bim:proj-init (/ lv)
  "初始化项目数据（单位 mm、空楼层表、序号计数器）；逐项检查，缺什么补什么，不覆盖已有值。"
  "项目数据 alist"
  "示例: (at-bim:proj-init)"
  (if (null (at-bim:proj-get "VERSION")) (at-bim:proj-set "VERSION" 1))
  (if (null (at-bim:proj-get "UNITS")) (at-bim:proj-set "UNITS" "mm"))
  (if (null (at-bim:proj-get "LEVELS"))
      (progn
        (setq lv (list (list (cons "ID" "L1") (cons "NAME" "一层")
                             (cons "ELEV" 0.0) (cons "HEIGHT" 3000.0))))
        (at-bim:proj-set "LEVELS" lv)))
  (if (null (at-bim:proj-get "SEQ")) (at-bim:proj-set "SEQ" 0))
  (at-bim:proj-all))

(defun at-bim:pad (n w / s)
  "数字左补零到指定宽度。"
  "字符串"
  "示例: (at-bim:pad 7 4) => \"0007\""
  (setq s (itoa n))
  (while (< (strlen s) w) (setq s (strcat "0" s)))
  s)

(defun at-bim:new-id (class level / n p)
  "生成构件编号：<前缀>-<楼层>-<4 位序号>，序号由项目计数器递增，不复用。"
  "字符串"
  "示例: (at-bim:new-id \"WALL\" \"L1\") => \"W-L1-0001\""
  (at-bim:proj-init)
  (setq p (cdr (assoc class *at-bim:class-prefix*)))
  (if (null p) (setq p "X"))
  (setq n (at-bim:proj-get "SEQ"))
  (if (null n) (setq n 0))
  (setq n (1+ n))
  (at-bim:proj-set "SEQ" n)
  (strcat p "-" level "-" (at-bim:pad n 4)))

;;; ---------------------------------------------------------------- 布尔运算

(defun at-bim:bool (op a b / code r)
  "对两个实体做布尔运算，操作码由 at-bim:probe-boolean 实测得到。
op: \"UNION\" / \"INTERSECTION\" / \"SUBTRACT\"（a 减去 b）。
失败时打印原因并返回 nil，不抛错。"
  "a（运算后的实体对象）或 nil"
  "示例: (at-bim:bool \"SUBTRACT\" wall opening)"
  (if (null *at-bim:bool-map*) (at-bim:probe))
  (setq code (cdr (assoc op *at-bim:bool-map*)))
  (if (null code)
      (progn
        (princ (strcat "\nat-bim:bool: 未知操作 " (vl-princ-to-string op) "。"))
        nil)
      (progn
        (setq r (vl-catch-all-apply 'vla-Boolean
                  (list (at-bim:->obj a) code (at-bim:->obj b))))
        (if (vl-catch-all-error-p r)
            (progn
              (princ (strcat "\nat-bim:bool: 布尔运算失败 - "
                             (vl-catch-all-error-message r)))
              nil)
            (at-bim:->obj a)))))

;;; ---------------------------------------------------------------- 异常处理

(defun at-bim:guard (fn args / r)
  "执行 (fn . args)，捕获异常；失败打印一行原因并返回 nil，不中断 CAD。
fn: 函数符号；args: 参数表。
只应在 AI / UI 入口的顶层使用，不要包内部函数。"
  "函数返回值；异常时 nil"
  "示例: (at-bim:guard 'at-bim:ai-level-copy (list \"L1\" \"L2\" 3600.0))"
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r)
      (progn
        (princ (strcat "\nat-bim: " (vl-catch-all-error-message r)))
        nil)
      r))

(princ)
