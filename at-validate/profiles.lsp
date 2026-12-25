;;; at-validate/profiles.lsp — 专业治理规则包（建筑/结构/暖通/电气/给排水）
;;; 规则值为示例/可配置参数，来源字段 source/status 标明未专业校核；不冒充规范强条。

(defun at-validate:--profile-meta (rules source / out r)
  "给规则表逐条附加 source/status 元数据（若未提供）。"
  "规则表"
  "(at-validate:--profile-rows nil \"示例\")"
  (setq out nil)
  (foreach r rules
    (setq r (if (assoc "source" r) r (append r (list (cons "source" source)))))
    (setq r (if (assoc "status" r) r (append r (list (cons "status" "example-not-verified")))))
    (setq out (cons r out)))
  (reverse out))

(defun at-validate:governance-profiles ()
  "可用专业规则包名称列表。"
  "字符串列表"
  "(at-validate:governance-profiles)"
  '("arch" "struct" "mep" "elec" "plumb"))

(defun at-validate:governance-profile-rules (profile)
  "返回专业规则包规则表；profile 支持名称或别名，未知返回 nil。
规则参数为示例值，使用前须项目专业负责人校核；source/status 标明来源。"
  "规则表或 nil"
  "(at-validate:governance-profile-rules \"arch\")"
  (setq profile (strcase (vl-princ-to-string (if profile profile ""))))
  (cond
    ((member profile '("ARCH" "建筑" "A"))
     (at-validate:--profile-meta
      (list
       (list (cons "type" "layer-pattern")
             (cons "patterns" '("0" "DEFPOINTS" "A-*" "DIM-*" "TEXT-*" "PUB_*" "*"))
             (cons "required" '("0" "A-WALL" "A-DOOR" "A-WIND" "A-TEXT" "A-DIM")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("TEXT" "MTEXT")) (cons "layers" '("A-TEXT" "A-ANNO" "A-DIM" "0")))
       (list (cons "type" "dim-style") (cons "styles" '("Standard" "A-DIM*" "DIM-*")))
       (list (cons "type" "title-version")
             (cons "patterns" '("*图框*" "TK-*" "TITLE-*"))
             (cons "required" '("工程名称" "图号" "版次" "日期")))
       (list (cons "type" "block-library") (cons "patterns" '("*")) (cons "allow" '("*"))
             (cons "use-library" nil))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("DIMENSION")) (cons "layers" '("A-DIM" "DIM-*" "0"))))
      "建筑专业示例包（待专业校核）"))
    ((member profile '("STRUCT" "结构" "S"))
     (at-validate:--profile-meta
      (list
       (list (cons "type" "layer-pattern")
             (cons "patterns" '("0" "DEFPOINTS" "S-*" "DIM-*" "TEXT-*" "*"))
             (cons "required" '("0" "S-WALL" "S-COL" "S-BEAM" "S-SLAB" "S-TEXT")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("TEXT" "MTEXT")) (cons "layers" '("S-TEXT" "S-NOTE" "0")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("LINE" "LWPOLYLINE" "POLYLINE" "CIRCLE" "ARC"))
             (cons "layers" '("S-WALL" "S-COL" "S-BEAM" "S-SLAB" "S-FOUND" "S-REBAR" "S-*" "0")))
       (list (cons "type" "dim-style") (cons "styles" '("Standard" "S-DIM*" "DIM-*")))
       (list (cons "type" "title-version")
             (cons "patterns" '("*图框*" "TK-*" "TITLE-*"))
             (cons "required" '("工程名称" "图号" "版次" "日期")))
       (list (cons "type" "block-library") (cons "patterns" '("*")) (cons "allow" '("*"))
             (cons "use-library" nil)))
      "结构专业示例包（待专业校核）"))
    ((member profile '("MEP" "暖通" "H" "HVAC"))
     (at-validate:--profile-meta
      (list
       (list (cons "type" "layer-pattern")
             (cons "patterns" '("0" "DEFPOINTS" "H-*" "DIM-*" "TEXT-*" "*"))
             (cons "required" '("0" "H-DUCT" "H-PIPE" "H-EQUIP" "H-TEXT" "H-DIM")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("TEXT" "MTEXT")) (cons "layers" '("H-TEXT" "H-NOTE" "0")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("LINE" "LWPOLYLINE" "POLYLINE" "CIRCLE" "ARC"))
             (cons "layers" '("H-DUCT" "H-PIPE" "H-EQUIP" "H-VALVE" "H-*" "0")))
       (list (cons "type" "dim-style") (cons "styles" '("Standard" "H-DIM*" "DIM-*")))
       (list (cons "type" "title-version")
             (cons "patterns" '("*图框*" "TK-*" "TITLE-*"))
             (cons "required" '("工程名称" "图号" "版次" "日期")))
       (list (cons "type" "block-library") (cons "patterns" '("*")) (cons "allow" '("*"))
             (cons "use-library" nil)))
      "暖通专业示例包（待专业校核）"))
    ((member profile '("ELEC" "电气" "E"))
     (at-validate:--profile-meta
      (list
       (list (cons "type" "layer-pattern")
             (cons "patterns" '("0" "DEFPOINTS" "E-*" "DIM-*" "TEXT-*" "*"))
             (cons "required" '("0" "E-WIRE" "E-LIGHT" "E-EQUIP" "E-TEXT" "E-DIM")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("TEXT" "MTEXT")) (cons "layers" '("E-TEXT" "E-NOTE" "0")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("LINE" "LWPOLYLINE" "POLYLINE" "CIRCLE" "ARC" "INSERT"))
             (cons "layers" '("E-WIRE" "E-LIGHT" "E-EQUIP" "E-SOCKET" "E-*" "0")))
       (list (cons "type" "dim-style") (cons "styles" '("Standard" "E-DIM*" "DIM-*")))
       (list (cons "type" "title-version")
             (cons "patterns" '("*图框*" "TK-*" "TITLE-*"))
             (cons "required" '("工程名称" "图号" "版次" "日期")))
       (list (cons "type" "block-library") (cons "patterns" '("*")) (cons "allow" '("*"))
             (cons "use-library" nil)))
      "电气专业示例包（待专业校核）"))
    ((member profile '("PLUMB" "给排水" "P" "W"))
     (at-validate:--profile-meta
      (list
       (list (cons "type" "layer-pattern")
             (cons "patterns" '("0" "DEFPOINTS" "P-*" "W-*" "DIM-*" "TEXT-*" "*"))
             (cons "required" '("0" "P-PIPE" "P-EQUIP" "P-TEXT" "P-DIM")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("TEXT" "MTEXT")) (cons "layers" '("P-TEXT" "P-NOTE" "0")))
       (list (cons "type" "entity-in-layer")
             (cons "types" '("LINE" "LWPOLYLINE" "POLYLINE" "CIRCLE" "ARC" "INSERT"))
             (cons "layers" '("P-PIPE" "P-EQUIP" "P-VALVE" "P-*" "W-*" "0")))
       (list (cons "type" "dim-style") (cons "styles" '("Standard" "P-DIM*" "DIM-*")))
       (list (cons "type" "title-version")
             (cons "patterns" '("*图框*" "TK-*" "TITLE-*"))
             (cons "required" '("工程名称" "图号" "版次" "日期")))
       (list (cons "type" "block-library") (cons "patterns" '("*")) (cons "allow" '("*"))
             (cons "use-library" nil)))
      "给排水专业示例包（待专业校核）"))
    (t nil)))

(defun at-validate:rules-validate (rules / out i r typ errs ok-types)
  "校验规则表结构与冲突，返回 ((valid . T/nil) (count . n) (issues . (字符串...)))。
检查：规则为 alist、含 type、type 为支持类型、关键字段类型正确。"
  "alist"
  "(at-validate:rules-validate (at-validate:governance-default-rules))"
  (setq ok-types '("layer-pattern" "block-library" "dim-style" "title-version" "entity-in-layer")
        out nil i 0)
  (if (null rules)
      (setq out (cons "规则表为空" out)))
  (foreach r rules
    (setq i (1+ i)
          typ (if (listp r) (cdr (assoc "type" r)) nil))
    (cond
      ((not (listp r)) (setq out (cons (strcat "第 " (itoa i) " 条不是 alist") out)))
      ((null typ) (setq out (cons (strcat "第 " (itoa i) " 条缺少 type") out)))
      ((not (member typ ok-types)) (setq out (cons (strcat "第 " (itoa i) " 条未知 type: " typ) out)))
      ((and (= typ "layer-pattern") (null (cdr (assoc "required" r))) (null (cdr (assoc "patterns" r))))
       (setq out (cons (strcat "第 " (itoa i) " 条 layer-pattern 缺少 patterns/required") out)))
      ((and (= typ "dim-style") (null (cdr (assoc "styles" r))))
       (setq out (cons (strcat "第 " (itoa i) " 条 dim-style 缺少 styles") out)))
      ((and (= typ "entity-in-layer") (null (cdr (assoc "layers" r))))
       (setq out (cons (strcat "第 " (itoa i) " 条 entity-in-layer 缺少 layers") out)))
      ((and (= typ "title-version") (null (cdr (assoc "required" r))))
       (setq out (cons (strcat "第 " (itoa i) " 条 title-version 缺少 required") out)))))
  (list (cons "valid" (if out nil T))
        (cons "count" i)
        (cons "issues" (reverse out))))
