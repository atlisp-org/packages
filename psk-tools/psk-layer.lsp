;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; psk-tools/psk-layer.lsp — 图层/线型模板：按介质自动取层与线型
;;
;; 按管道介质（冷冻水供水/回水、冷却水、热水、冷媒、冷凝水等）提供模板：
;;   - 图层索引 id（如 "CS-PIPE"）复用 psk-get-customlayername 解析为配置图层名；
;;   - 自动确保线型存在（entmake 标准线型定义，不依赖 acad.lin / VLA）；
;;   - 自动创建/复用图层（颜色、线型、线宽）并把图元归层且线型设为 ByLayer。
;; 提供无交互 AI 入口 psk:ai-* 与交互命令；失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; 模板表： (显示名 别名表 图层索引id 颜色 线型 线宽(0.01mm) 说明)
;; 别名含英文代号与菜单里的介质名，均大小写不敏感。
(defun psk:layer-templates ()
  "返回内置介质图层/线型模板表。"
  "模板表"
  "(psk:layer-templates)"
  '(("冷冻水供水" ("冷冻水供水" "冷冻水供水管" "冷冻水" "CS" "CS-PIPE")
      "CS-PIPE" 5 "Continuous" 30 "冷冻水供水管")
    ("冷冻水回水" ("冷冻水回水" "冷冻水回水管" "CR" "CR-PIPE")
      "CR-PIPE" 5 "DASHED" 30 "冷冻水回水管")
    ("热水供水" ("热水供水" "热水供水管" "HS" "HS-PIPE")
      "HS-PIPE" 1 "Continuous" 30 "热水供水管")
    ("热水回水" ("热水回水" "热水回水管" "HR" "HR-PIPE")
      "HR-PIPE" 1 "DASHED" 30 "热水回水管")
    ("冷热水供水" ("冷热水供水" "冷、热水供水管" "CHS" "CHS-PIPE")
      "CHS-PIPE" 6 "Continuous" 30 "冷热水供水管")
    ("冷热水回水" ("冷热水回水" "冷、热水回水管" "CHR" "CHR-PIPE")
      "CHR-PIPE" 6 "DASHED" 30 "冷热水回水管")
    ("冷却水供水" ("冷却水供水" "冷却水供水管" "CTS" "CTS-PIPE")
      "CTS-PIPE" 3 "Continuous" 30 "冷却水供水管")
    ("冷却水回水" ("冷却水回水" "冷却水回水管" "CTR" "CTR-PIPE")
      "CTR-PIPE" 3 "DASHED" 30 "冷却水回水管")
    ("冷媒" ("冷媒" "冷媒管" "REF" "REF-PIPE")
      "REF-PIPE" 6 "Continuous" 30 "冷媒管")
    ("冷凝水" ("冷凝水" "冷凝水管" "CD" "CD-PIPE")
      "CD-PIPE" 4 "CENTER" 25 "冷凝水管")))

(defun psk:layer-trim (s)
  "内部：去首尾空白并把字符串转大写（用于别名比较）。"
  "字符串"
  "(psk:layer-trim \" cs \")"
  (strcase (vl-string-trim " \t" s)))

(defun psk:layer-find-row (medium / key rows row hit)
  "内部：按介质名/代号/图层索引查找模板原始行。"
  "模板行 / nil"
  "(psk:layer-find-row \"CS\")"
  (if (and (= 'str (type medium)) (/= "" (vl-string-trim " \t" medium)))
      (progn
        (setq key (psk:layer-trim medium)
              rows (psk:layer-templates))
        (foreach row rows
          (if (null hit)
              (foreach a (cadr row)
                (if (and (null hit) (= key (psk:layer-trim a)))
                    (setq hit row)))))
        hit)
    nil))

(defun psk:layer-standard-ltype (name / spec)
  "内部：标准线型的图案定义 (总长 (长度...))，未内置返回 nil。"
  "(总长 图案表) / nil"
  "(psk:layer-standard-ltype \"DASHED\")"
  (setq spec
        (cond
         ((= name "DASHED") (list "Dashed __ __ __" 0.75 '(0.5 -0.25)))
         ((= name "CENTER") (list "Center ____ _ ____ _"
                                  2.0 '(1.25 -0.25 0.25 -0.25)))
         ((= name "HIDDEN") (list "Hidden _ _ _ _ _ _ _"
                                  0.375 '(0.25 -0.125)))
         ((= name "DASHDOT") (list "Dash dot __ . __ . __ ."
                                   1.0 '(0.5 -0.25 0.0 -0.25)))))
  spec)

(defun psk:layer-ltype-ensure (lt / spec r pats)
  "内部：确保线型 lt 存在（已存在或 Continuous 直接返回 T），失败返回 nil。"
  "T / nil"
  "(psk:layer-ltype-ensure \"DASHED\")"
  (if (or (null lt) (= "" lt))
      (setq lt "Continuous"))
  (cond
   ((= (strcase lt) "CONTINUOUS") T)
   ((tblsearch "LTYPE" lt) T)
   (t
    (setq spec (psk:layer-standard-ltype (strcase lt)))
    (if spec
        (progn
          (setq pats nil)
          (foreach d (caddr spec)
            (setq pats (append pats (list (cons 49 d) (cons 74 0)))))
          (setq r (entmake (append
                            (list '(0 . "LTYPE")
                                  '(100 . "AcDbSymbolTableRecord")
                                  '(100 . "AcDbLinetypeTableRecord")
                                  (cons 2 lt)
                                  '(70 . 0)
                                  (cons 3 (car spec))
                                  '(72 . 65)
                                  (cons 73 (length (caddr spec)))
                                  (cons 40 (cadr spec)))
                            pats))))
        (setq r nil))
    (if (and (null r) p-linetype-get)
        (vl-catch-all-apply 'p-linetype-get (list lt)))
    (if (tblsearch "LTYPE" lt) T nil))))

(defun psk:layer-ensure (name color lt weight / ltype dxf)
  "内部：确保图层 name 存在（已有则直接复用），不存在按参数创建。"
  "图层名 / nil"
  "(psk:layer-ensure \"CS-PIPE\" 5 \"Continuous\" 30)"
  (if (or (null name) (= "" name))
      nil
      (if (tblsearch "LAYER" name)
          name
          (progn
            (setq ltype (if (psk:layer-ltype-ensure lt) lt "Continuous"))
            (setq dxf (list '(0 . "LAYER")
                            '(100 . "AcDbSymbolTableRecord")
                            '(100 . "AcDbLayerTableRecord")
                            '(70 . 0)
                            (cons 2 name)
                            (cons 6 ltype)
                            (cons 62 (if (and (numberp color) (> color 0))
                                        (fix color)
                                        7))
                            (cons 370 (if (and (numberp weight) (>= weight 0))
                                        (fix weight)
                                        -3))))
            (entmake dxf)
            (if (tblsearch "LAYER" name) name nil)))))

(defun psk:layer-resolve-name (id / nm)
  "内部：用 psk-get-customlayername 把图层索引解析为配置图层名，缺失时退回 id。"
  "图层名"
  "(psk:layer-resolve-name \"CS-PIPE\")"
  (if psk-get-customlayername
      (setq nm (vl-catch-all-apply 'psk-get-customlayername (list id))))
  (if (and (= 'str (type nm)) (/= "" nm))
      nm
      id))

(defun psk:layer-row->alist (row / name)
  "内部：把模板原始行转成字符串键 alist。"
  "alist / nil"
  "(psk:layer-row->alist (psk:layer-find-row \"CS\"))"
  (if row
      (progn
        (setq name (psk:layer-resolve-name (caddr row)))
        (list (cons "medium" (car row))
              (cons "aliases" (cadr row))
              (cons "id" (caddr row))
              (cons "layer" name)
              (cons "color" (cadddr row))
              (cons "linetype" (car (cddddr row)))
              (cons "lineweight" (cadr (cddddr row)))
              (cons "description" (caddr (cddddr row)))))
      nil))

;; ============ AI 调用入口 ============

(defun psk:ai-layer-template-get (medium)
  "AI 调用入口：按介质返回图层/线型模板信息（字符串键 alist），未匹配返回 nil。
  medium 可为中文介质名（如 \"冷冻水\" / \"冷凝水\" / \"冷媒\"）或代号
  （CS/CR/HS/HR/CHS/CHR/CTS/CTR/REF/CD）。
  返回键：medium id layer color linetype lineweight description。
  示例: (psk:ai-layer-template-get \"CS\")"
  "alist / nil"
  "示例: (psk:ai-layer-template-get \"冷冻水\")"
  (psk:layer-row->alist (psk:layer-find-row medium)))

(defun psk:ai-layer-ensure (medium / tpl layer)
  "AI 调用入口：按介质确保图层存在（含颜色/线型/线宽），返回图层名，失败 nil。
  图层名优先复用 psk-get-customlayername 的配置；已存在图层保持原属性不变。
  示例: (psk:ai-layer-ensure \"冷冻水\")"
  "图层名 / nil"
  "示例: (psk:ai-layer-ensure \"CS\")"
  (setq tpl (psk:layer-row->alist (psk:layer-find-row medium)))
  (if (null tpl)
      (progn
        (princ (strcat "\npsk:ai-layer-ensure: 未知介质 "
                       (vl-princ-to-string medium)))
        nil)
      (progn
        (setq layer (psk:layer-ensure (cdr (assoc "layer" tpl))
                                      (cdr (assoc "color" tpl))
                                      (cdr (assoc "linetype" tpl))
                                      (cdr (assoc "lineweight" tpl))))
        (if layer
            (progn
              (princ (strcat "\n图层模板: " layer " ("
                             (cdr (assoc "linetype" tpl)) ")"))
              layer)
            (progn
              (princ "\npsk:ai-layer-ensure: 图层创建失败")
              nil)))))

(defun psk:ai-layer-apply (medium enames / layer ents cnt e d nd)
  "AI 调用入口：把图元按介质归入模板图层并把线型设为 ByLayer，返回修改数量。
  enames 可为单个 ename、ename 表或选择集；介质无效或无有效图元返回 nil。
  示例: (psk:ai-layer-apply \"冷凝水\" (pickset:to-list (ssget)))"
  "整数 / nil"
  "示例: (psk:ai-layer-apply \"CD\" (pickset:to-list (ssget)))"
  (setq layer (psk:ai-layer-ensure medium))
  (if (null layer)
      nil
      (progn
        (setq ents
              (cond
               ((= 'pickset (type enames))
                (if pickset:to-list (pickset:to-list enames) nil))
               ((listp enames) enames)
               (enames (list enames))))
        (setq cnt 0)
        (foreach e ents
          (if (and (= 'ename (type e)) (entget e))
              (progn
                (setq d (entget e)
                      nd (subst (cons 8 layer) (assoc 8 d) d))
                (if (assoc 6 nd)
                    (setq nd (subst '(6 . "BYLAYER") (assoc 6 nd) nd))
                    (setq nd (append nd (list '(6 . "BYLAYER")))))
                (if (entmod nd) (setq cnt (1+ cnt))))))
        (if (> cnt 0)
            (progn
              (princ (strcat "\n已归入图层 " layer "：" (itoa cnt) " 个图元"))
              cnt)
            (progn
              (princ "\npsk:ai-layer-apply: 无有效图元")
              nil)))))

(defun psk:ai-pl-to-pipe-medium (pl width medium / layer res)
  "AI 调用入口：按介质把多段线转成双线管道（自动取层与线型），返回 4 个图元表。
  pl: 多段线图元或点表；width: 管宽（缺省 200）；medium: 介质名或代号。
  示例: (psk:ai-pl-to-pipe-medium (car (entsel)) 200 \"冷冻水\")"
  "(左线 右线 起封口 终封口) / nil"
  "示例: (psk:ai-pl-to-pipe-medium (car (entsel)) 200 \"CS\")"
  (setq layer (psk:ai-layer-ensure medium))
  (if (null layer)
      nil
      (if (null psk:ai-pl-to-pipe)
          (progn
            (princ "\npsk:ai-pl-to-pipe-medium: 需要先加载 psk-extra.lsp")
            nil)
          (progn
            (setq res (psk:ai-pl-to-pipe pl width layer))
            (if res
                (progn
                  (psk:ai-layer-apply medium res)
                  res)
                nil)))))

;; ============ 交互命令 ============

(defun psk:layer-preset (/ medium layer)
  "按介质图层模板（交互）：输入介质后创建/切换为对应图层。"
  "图层名 / nil"
  "(psk:layer-preset)"
  (setq medium (getstring t
                         "\n介质 (冷冻水/冷冻水回水/冷凝水/冷媒 或 CS/CR/CD/REF <冷媒>): "))
  (if (= "" medium) (setq medium "冷媒"))
  (setq layer (psk:ai-layer-ensure medium))
  (if layer
      (progn
        (setvar "CLAYER" layer)
        (princ (strcat "\n当前图层: " layer))
        layer)
      nil))

(defun psk:layer-apply-medium (/ medium ss tous res)
  "按介质归层（交互）：选择图元后按模板图层归层并设置线型。"
  "修改数量 / nil"
  "(psk:layer-apply-medium)"
  (setq medium (getstring t
                         "\n介质 (冷冻水/冷冻水回水/冷凝水/冷媒 或 CS/CR/CD/REF <冷媒>): "))
  (if (= "" medium) (setq medium "冷媒"))
  (setq ss (ssget))
  (if (null ss)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (setq tous (pickset:to-list ss))
        (command "_.UNDO" "Begin")
        (setq res (psk:ai-layer-apply medium tous))
        (command "_.UNDO" "End")
        res)))

(princ)
