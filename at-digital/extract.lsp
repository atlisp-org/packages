;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-digital/extract.lsp — 图纸深度抽取（图层/块/Xref/图签/标注/文字统计）
;; 依赖 digital.lsp（基础记录/JSON 编码器）与 base 函数。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@digital:title-block-patterns "*图框*,TK-*,TITLE-*"
                 "图签块名模式，逗号分隔")
(@:define-config '@digital:title-tags
                 "工程名称;子项名称;图名;图号;版次;日期;专业"
                 "图签必填/抽取字段，分号分隔")
(@:define-config '@digital:layer-name-pattern "A-Z0-9_-"
                 "合规图层名字符集（字母/数字/_/-，不含中文与空格）")

;; ---------- 通用辅助 ----------

(defun at-digital:--opt-pair (opts key / kn p res cn)
  "查找选项 alist 中的键（字符串/符号键均可，大小写不敏感），返回 (key . value) 或 nil。"
  "list 或 nil"
  "(at-digital:--opt-pair '((\"detail\" . 0)) \"detail\")"
  (setq kn (strcase (cond ((eq 'str (type key)) key)
                          ((eq 'sym (type key)) (vl-symbol-name key))
                          (t ""))))
  (if (listp opts)
      (foreach p opts
        (if (and (consp p) (null res))
            (progn
              (setq cn (cond ((eq 'str (type (car p))) (car p))
                             ((eq 'sym (type (car p))) (vl-symbol-name (car p)))
                             (t "")))
              (if (= kn (strcase cn)) (setq res p))))))
  res)

(defun at-digital:--opt (opts key default / p)
  "读取选项值；未提供返回 default（显式 nil 会返回 nil）。"
  "任意值"
  "(at-digital:--opt '((\"detail\" . 0)) \"detail\" 1) => 0"
  (setq p (at-digital:--opt-pair opts key))
  (if p (cdr p) default))

(defun at-digital:--split (s sep / res cur pos n)
  "按分隔字符串 sep 拆分字符串（不依赖 string:to-list）。"
  "字符串列表"
  "(at-digital:--split \"a;b\" \";\") => (\"a\" \"b\")"
  (setq s (if (stringp s) s "")
        n (strlen sep)
        res nil)
  (if (= n 0)
      (list s)
      (progn
        (while (setq pos (vl-string-search sep s))
          (setq cur (substr s 1 pos))
          (if (/= cur "") (setq res (cons cur res)))
          (setq s (substr s (+ pos n 1))))
        (if (/= s "") (setq res (cons s res)))
        (reverse res))))

(defun at-digital:--wild-p (str pat / s p i j star match n m ch pc ok)
  "大小写不敏感通配符匹配（* 任意串，? 单字符）。"
  "T 或 nil"
  "(at-digital:--wild-p \"TK-A3\" \"TK-*\")"
  (setq s (strcase (if (eq 'str (type str)) str ""))
        p (strcase (if (eq 'str (type pat)) pat ""))
        i 1 j 1 star 0 match 0 n (strlen s) m (strlen p) ok T)
  (while (and ok (<= i n))
    (setq ch (substr s i 1)
          pc (if (<= j m) (substr p j 1) ""))
    (cond
      ((and (<= j m) (or (= pc "?") (= pc ch)))
       (setq i (1+ i) j (1+ j)))
      ((and (<= j m) (= pc "*"))
       (setq star j match i j (1+ j)))
      ((> star 0)
       (setq match (1+ match) i match j (1+ star)))
      (t (setq ok nil))))
  (while (and ok (<= j m) (= (substr p j 1) "*"))
    (setq j (1+ j)))
  (if (and ok (> j m)) T nil))

(defun at-digital:--any-pat-p (str pats / hit p)
  "字符串是否命中任一模式。"
  "T 或 nil"
  "(at-digital:--any-pat-p \"TK-A3\" '(\"TK-*\" \"*图框*\")) => T"
  (foreach p pats
    (if (and (null hit) (at-digital:--wild-p str p)) (setq hit T)))
  (if hit T nil))

(defun at-digital:--ents (ss / res i n)
  "把 nil(全图)/选择集/ename 列表规范为 ename 列表。"
  "ename 列表或 nil"
  "(at-digital:--ents (ssget \"_X\"))"
  (cond
    ((null ss)
     (setq ss (ssget "_X")))
    ((eq 'ename (type ss)) (setq ss (list ss)))
    ((listp ss) (setq res ss)))
  (if (and ss (eq 'pickset (type ss)))
      (progn
        (setq i 0 n (sslength ss) res nil)
        (while (< i n)
          (setq res (cons (ssname ss i) res)
                i (1+ i)))
        (setq res (reverse res))))
  res)

;; ---------- 图层 / 块 / 外部参照 ----------

(defun at-digital:layer-records (/ e name color lin lw flags out)
  "读取全部图层记录（字符串键 alist 列表）。"
  "alist 列表"
  "(at-digital:layer-records)"
  (setq e (tblnext "LAYER" T)
        out nil)
  (while e
    (setq name (cdr (assoc 2 e))
          color (cdr (assoc 62 e))
          lin (cdr (assoc 6 e))
          lw (cdr (assoc 370 e))
          flags (cdr (assoc 70 e)))
    (setq out (cons
               (list (cons "name" (if name name ""))
                     (cons "color" (if (numberp color) (abs color) 7))
                     (cons "linetype" (if (and lin (/= lin "")) lin "Continuous"))
                     (cons "lineweight" (if (numberp lw) lw -3))
                     (cons "flags" (if (numberp flags) flags 0))
                     (cons "frozen" (if (and (numberp flags) (= 1 (logand flags 1))) 1 0))
                     (cons "locked" (if (and (numberp flags) (= 4 (logand flags 4))) 1 0))
                     (cons "on" (if (and (numberp color) (< color 0)) 0 1)))
               out))
    (setq e (tblnext "LAYER")))
  (reverse out))

(defun at-digital:--insert-count-map (/ ss i n name tbl hit)
  "全图 INSERT 按块名计数，返回 ((块名 . 数量) ...)。"
  "alist"
  "(at-digital:--insert-count-map)"
  (setq ss (ssget "_X" '((0 . "INSERT")))
        i 0
        tbl nil)
  (if ss
      (while (< i (sslength ss))
        (setq name (cdr (assoc 2 (entget (ssname ss i)))))
        (if (and name (/= name ""))
            (if (setq hit (assoc name tbl))
                (setq tbl (subst (cons name (1+ (cdr hit))) hit tbl))
                (setq tbl (cons (cons name 1) tbl))))
        (setq i (1+ i))))
  (reverse tbl))

(defun at-digital:block-records (/ e name flags path anon cnt blk n ents nmap out)
  "读取块定义记录（排除 Model/Paper 空间；含匿名块/xref/插入数）。"
  "alist 列表"
  "(at-digital:block-records)"
  (setq nmap (at-digital:--insert-count-map)
        e (tblnext "BLOCK" T)
        out nil)
  (while e
    (setq name (cdr (assoc 2 e))
          flags (if (numberp (cdr (assoc 70 e))) (cdr (assoc 70 e)) 0)
          path (cdr (assoc 1 e))
          anon (if (or (= 1 (logand flags 1))
                       (and (stringp name) (= "*" (substr name 1 1))))
                   T nil))
    (if (or (null name)
            (not (member (strcase name)
                         '("*MODEL_SPACE" "*PAPER_SPACE"
                           "MODEL_SPACE" "PAPER_SPACE"))))
        (progn
          (setq blk (tblobjname "BLOCK" name)
                cnt 0)
          (setq cnt 0
                ents (if blk (entnext blk) nil))
          (while (and ents (/= "ENDBLK" (cdr (assoc 0 (entget ents)))))
            (setq cnt (1+ cnt)
                  ents (entnext ents)))
          (setq out
                (cons
                 (list (cons "name" (if name name ""))
                       (cons "entity_count" cnt)
                       (cons "xref" (if (or (= 4 (logand flags 4))
                                            (= 8 (logand flags 8))) 1 0))
                       (cons "path" (if (and path (= 'str (type path))) path ""))
                       (cons "flag" flags)
                       (cons "inserts" (if (setq cnt (cdr (assoc name nmap))) cnt 0))
                       (cons "anonymous" (if anon 1 0)))
                 out))))
    (setq e (tblnext "BLOCK")))
  (reverse out))

(defun at-digital:xref-records (/ recs out name path flags resolved)
  "外部参照记录（从块定义 flag 推导 loaded/unloaded/unresolved）。"
  "alist 列表"
  "(at-digital:xref-records)"
  (setq recs (at-digital:block-records)
        out nil)
  (foreach rec recs
    (if (= 1 (cdr (assoc "xref" rec)))
        (progn
          (setq name (cdr (assoc "name" rec))
                path (cdr (assoc "path" rec))
                flags (cdr (assoc "flag" rec))
                resolved (if (= 32 (logand flags 32)) T nil))
          (setq out (cons (list (cons "name" name)
                                (cons "path" path)
                                (cons "status"
                                      (cond
                                        ((not (and (stringp path) (/= path ""))) "unresolved")
                                        (resolved "loaded")
                                        (t "unloaded"))))
                          out)))))
  (reverse out))

;; ---------- 图签 / 标注 / 文字统计 ----------

(defun at-digital:--title-tags (opts / tags)
  "取图签字段列表（opts \"title-tags\" 优先，其次配置）。"
  "字符串列表"
  "(at-digital:--title-tags nil)"
  (setq tags (at-digital:--opt opts "title-tags" nil))
  (if (null tags)
      (setq tags (@:get-config '@digital:title-tags)))
  (if (eq 'str (type tags))
      (at-digital:--split tags ";")
      (if (listp tags) tags nil)))

(defun at-digital:--title-patterns (opts / pats)
  "取图签块名模式列表（opts \"title-block-patterns\" 优先，其次配置）。"
  "字符串列表"
  "(at-digital:--title-patterns nil)"
  (setq pats (at-digital:--opt opts "title-block-patterns" nil))
  (if (null pats)
      (setq pats (@:get-config '@digital:title-block-patterns)))
  (if (eq 'str (type pats))
      (at-digital:--split pats ",")
      (if (listp pats) pats nil)))

(defun at-digital:--attr-first (attrs tags / hit f res)
  "按别名顺序取第一个非空属性值。"
  "字符串或 nil"
  "(at-digital:--attr-first '(("图号" . \"A-1\")) '(\"图号\"))"
  (setq res nil)
  (foreach f tags
    (if (null res)
        (progn
          (setq hit (cdr (assoc f attrs)))
          (if (and (stringp hit) (/= hit ""))
              (setq res hit)))))
  res)

(defun at-digital:--alias-val (tag attrs / hit)
  "按规范字段名在图签属性中取值（支持常见别名）。"
  "字符串或 nil"
  "(at-digital:--alias-val \"图号\" '(("图纸编号" . \"A-101\")))"
  (setq hit (at-digital:--attr-first attrs (list tag)))
  (if (null hit)
      (cond
        ((= tag "工程名称") (setq hit (at-digital:--attr-first attrs '("项目名称" "工程名"))))
        ((= tag "子项名称") (setq hit (at-digital:--attr-first attrs '("子项" "子项名"))))
        ((= tag "图名") (setq hit (at-digital:--attr-first attrs '("图纸名称" "图纸名"))))
        ((= tag "图号") (setq hit (at-digital:--attr-first attrs '("图纸编号" "图号编号"))))
        ((= tag "版次") (setq hit (at-digital:--attr-first attrs '("版本" "版本号"))))
        ((= tag "日期") (setq hit (at-digital:--attr-first attrs '("出图日期" "设计日期"))))
        ((= tag "专业") (setq hit (at-digital:--attr-first attrs '("图别" "专业名称"))))))
  hit)

(defun at-digital:title-record (opts / ents rec pats tags attrs fields missing val)
  "读取图签块与字段；无匹配图签返回 nil。"
  "alist 或 nil"
  "(at-digital:title-record nil)"
  (setq pats (at-digital:--title-patterns opts)
        tags (at-digital:--title-tags opts)
        rec nil)
  (foreach e (at-digital:--ents nil)
    (if (and (null rec) (= "INSERT" (cdr (assoc 0 (entget e))))
             (at-digital:--any-pat-p (cdr (assoc 2 (entget e))) pats))
        (progn
          (setq attrs (at-digital:attribs e)
                fields nil
                missing nil)
          (foreach tag tags
            (setq val (at-digital:--alias-val tag attrs))
            (if (or (null val) (= val ""))
                (setq missing (cons tag missing))
                (setq fields (cons (cons tag val) fields))))
          (setq rec (list (cons "block" (cdr (assoc 2 (entget e))))
                          (cons "fields" (reverse fields))
                          (cons "missing" (reverse missing)))))))
  rec)

(defun at-digital:dimension-stats (ss / ents e d style stypes over types hit cnt)
  "标注统计：总数/样式分布/文字覆盖数/类型分布。"
  "alist"
  "(at-digital:dimension-stats (ssget \"_X\" '((0 . \"DIMENSION\"))))"
  (setq ents (at-digital:--ents ss)
        over 0
        cnt 0
        stypes nil
        types nil)
  (foreach e ents
    (setq d (entget e))
    (if (and d (= "DIMENSION" (cdr (assoc 0 d))))
        (progn
          (setq cnt (1+ cnt))
          (setq style (cdr (assoc 3 d)))
          (if (or (null style) (= style "")) (setq style "Standard"))
          (if (setq hit (assoc style stypes))
              (setq stypes (subst (cons style (1+ (cdr hit))) hit stypes))
              (setq stypes (cons (cons style 1) stypes)))
          (if (and (setq style (cdr (assoc 1 d)))
                   (stringp style) (/= style ""))
              (setq over (1+ over)))
          (setq style (cdr (assoc 70 d)))
          (if (numberp style)
              (progn
                (setq style (logand style 7))
                (if (setq hit (assoc style types))
                    (setq types (subst (cons style (1+ (cdr hit))) hit types))
                    (setq types (cons (cons style 1) types))))))))
  (list (cons "count" cnt)
        (cons "by_style"
              (mapcar '(lambda (p) (list (cons "style" (car p))
                                         (cons "count" (cdr p))))
                      (reverse stypes)))
        (cons "overrides" over)
        (cons "types"
              (mapcar '(lambda (p) (list (cons "type" (car p))
                                         (cons "count" (cdr p))))
                      (reverse types)))))

(defun at-digital:text-stats (ss / ents e d typ style h stypes cnt mn mx hit)
  "文字统计：总数/样式分布/最小最大字高（TEXT/MTEXT/ATTRIB）。"
  "alist"
  "(at-digital:text-stats (ssget \"_X\" '((0 . \"TEXT,MTEXT,ATTRIB\"))))"
  (setq ents (at-digital:--ents ss)
        stypes nil
        cnt 0)
  (foreach e ents
    (setq d (entget e)
          typ (if d (cdr (assoc 0 d)) nil))
    (if (member typ '("TEXT" "MTEXT" "ATTRIB"))
        (progn
          (setq style (cdr (assoc 7 d)))
          (if (or (null style) (= style "")) (setq style "Standard"))
          (if (setq hit (assoc style stypes))
              (setq stypes (subst (cons style (1+ (cdr hit))) hit stypes))
              (setq stypes (cons (cons style 1) stypes)))
          (setq h (cdr (assoc 40 d)))
          (if (numberp h)
              (progn
                (if (or (null mn) (< h mn)) (setq mn h))
                (if (or (null mx) (> h mx)) (setq mx h))))
          (setq cnt (1+ cnt)))))
  (list (cons "count" cnt)
        (cons "by_style"
              (mapcar '(lambda (p) (list (cons "style" (car p))
                                         (cons "count" (cdr p))))
                      (reverse stypes)))
        (cons "min_height" mn)
        (cons "max_height" mx)))

;; ---------- 语义事实抽取（rooms/doors/windows/grids + 证据与复核） ----------
;; 设计：纯函数 at-digital:derive-semantics 只接收规范化图元记录（alist），
;; 便于离线夹具在 SBCL 中直接回归；CAD 侧 at-digital:--sem-prim 从 ename 归一化。
;; 保守原则：证据不足时留空名称/宽度并写入 review_items，不臆造事实。

;; SEMANTICS-BEGIN
(defun at-digital:--sem-str (v)
  "任意值转字符串（nil -> 空串）。"
  "字符串"
  "(at-digital:--sem-str \"A\")"
  (cond ((null v) "")
        ((stringp v) v)
        ((numberp v) (vl-princ-to-string v))
        (t (vl-princ-to-string v))))

(defun at-digital:--sem-trim (s)
  "去除首尾空白。"
  "字符串"
  "(at-digital:--sem-trim \"  a \")"
  (vl-string-trim " \t\r\n" (at-digital:--sem-str s)))

(defun at-digital:--sem-contains-p (s sub / a b)
  "大小写不敏感子串判断。"
  "T 或 nil"
  "(at-digital:--sem-contains-p \"A-DOOR\" \"door\")"
  (setq a (strcase (at-digital:--sem-str s))
        b (strcase (at-digital:--sem-str sub)))
  (if (= b "") nil (if (vl-string-search b a) T nil)))

(defun at-digital:--sem-any-p (s pats / hit)
  "字符串是否包含任一模式（大小写不敏感）。"
  "T 或 nil"
  "(at-digital:--sem-any-p \"A-GRID\" '(\"GRID\" \"AXIS\"))"
  (setq hit nil)
  (foreach p pats
    (if (and (null hit) (at-digital:--sem-contains-p s p)) (setq hit T)))
  (if hit T nil))

(defun at-digital:--sem-num-char-p (c / code)
  "字符是否数值/单位常见字符。"
  "T 或 nil"
  "(at-digital:--sem-num-char-p \"5\")"
  (setq code (ascii c))
  (if (or (and (>= code 48) (<= code 57))
          (member c '("." "," "-" "+" "/" "*" " " "=" "~" "%" "(" ")"
                      "m" "M" "x" "X" "²" "㎡")))
      T nil))

(defun at-digital:--sem-numeric-text-p (s / i n c ok)
  "是否纯数值/面积单位文字（用于排除房间名候选）。"
  "T 或 nil"
  "(at-digital:--sem-numeric-text-p \"24.0 m²\")"
  (setq s (at-digital:--sem-trim s)
        n (strlen s)
        i 1
        ok (if (> n 0) T nil))
  (while (and ok (<= i n))
    (setq c (substr s i 1))
    (if (not (at-digital:--sem-num-char-p c)) (setq ok nil))
    (setq i (1+ i)))
  (if ok T nil))

(defun at-digital:--sem-attr-first (attrs tags / res hit pair key)
  "按标签别名顺序取第一个非空属性值（大小写不敏感）。"
  "字符串或 nil"
  "(at-digital:--sem-attr-first '(((\"TYPE\" . \"M1021\"))) '(\"型号\" \"TYPE\"))"
  (setq res nil)
  (foreach tag tags
    (if (null res)
        (foreach pair attrs
          (if (and (null res) (consp pair))
              (progn
                (setq key (at-digital:--sem-str (car pair)))
                (if (and (= (strcase key) (strcase tag))
                         (stringp (cdr pair))
                         (/= (at-digital:--sem-trim (cdr pair)) ""))
                    (setq res (at-digital:--sem-trim (cdr pair)))))))))
  res)

(defun at-digital:--sem-attr-type (attrs / v)
  "从属性中取门窗类型/编号。"
  "字符串或 nil"
  "(at-digital:--sem-attr-type nil)"
  (setq v (at-digital:--sem-attr-first
           attrs '("门编号" "窗编号" "编号" "型号" "类型" "TYPE" "CODE" "NAME" "MARK" "NUMBER")))
  v)

(defun at-digital:--sem-attr-width (attrs / v)
  "从属性中取门窗宽度数值（无则 nil）。"
  "数字或 nil"
  "(at-digital:--sem-attr-width nil)"
  (setq v (at-digital:--sem-attr-first
           attrs '("宽度" "洞宽" "门宽" "窗宽" "宽" "WIDTH" "W" "WID" "DW")))
  (if (and v (stringp v))
      (progn
        (setq v (atof v))
        (if (and (numberp v) (> v 0.0)) v nil))
      nil))

(defun at-digital:--sem-code-width (s / i n c run started d1 d2 done)
  "从门窗编号/块名解析宽度（如 M1021/C1515 取前两位*100）；失败 nil。"
  "数字或 nil"
  "(at-digital:--sem-code-width \"M1021\")"
  (setq s (at-digital:--sem-str s)
        n (strlen s)
        i 1
        run ""
        started nil)
  (setq done nil)
  (while (and (<= i n) (null done))
    (setq c (substr s i 1))
    (if (and (>= (ascii c) 48) (<= (ascii c) 57))
        (setq run (strcat run c) started T)
        (if started (setq done T)))
    (setq i (1+ i)))
  (if (>= (strlen run) 4)
      (progn
        (setq d1 (atoi (substr run 1 2))
              d2 (atoi (substr run 3 2)))
        (if (> d1 0) (float (* d1 100)) nil))
      nil))

(defun at-digital:--sem-digit-after-p (s prefix / n c)
  "字符串是否以 prefix 开头且紧跟数字（用于 M1021/C1515 编码判断）。"
  "T 或 nil"
  "(at-digital:--sem-digit-after-p \"M1021\" \"M\")"
  (setq s (strcase (at-digital:--sem-str s))
        prefix (strcase prefix)
        n (strlen prefix))
  (if (and (>= (strlen s) (1+ n))
           (= (substr s 1 n) prefix))
      (progn
        (setq c (ascii (substr s (1+ n) 1)))
        (if (and (>= c 48) (<= c 57)) T nil))
      nil))

(defun at-digital:--sem-door-evidence (layer block typ / score)
  "门窗判定：返回 (得分 . 0/1/2)，2=图层命中，1=块名/属性编码命中。"
  "整数"
  "(at-digital:--sem-door-evidence \"DOOR\" \"M1021\" \"M1021\")"
  (setq score 0)
  (if (at-digital:--sem-any-p layer '("DOOR" "门")) (setq score 2))
  (if (and (> score 0) (< score 2))
      (if (at-digital:--sem-any-p block '("DOOR" "门")) (setq score 2)))
  (if (= score 0)
      (if (or (at-digital:--sem-any-p block '("DOOR" "门"))
              (at-digital:--sem-any-p typ '("DOOR" "门"))
              (at-digital:--sem-digit-after-p block "M")
              (at-digital:--sem-digit-after-p typ "M")
              (at-digital:--sem-primary-p block "FM")
              (at-digital:--sem-primary-p typ "FM"))
          (setq score 1)))
  score)

(defun at-digital:--sem-primary-p (s prefix / a b n)
  "字符串是否以 prefix 开头（大小写不敏感）。"
  "T 或 nil"
  "(at-digital:--sem-primary-p \"FM1021\" \"FM\")"
  (setq a (strcase (at-digital:--sem-str s))
        b (strcase (at-digital:--sem-str prefix))
        n (strlen b))
  (if (and (> n 0) (>= (strlen a) n) (= (substr a 1 n) b)) T nil))

(defun at-digital:--sem-window-evidence (layer block typ / score)
  "窗判定：返回 0/1/2，2=图层命中，1=块名/属性编码命中。"
  "整数"
  "(at-digital:--sem-window-evidence \"WINDOW\" \"C1515\" \"C1515\")"
  (setq score 0)
  (if (at-digital:--sem-any-p layer '("WINDOW" "WIN" "窗")) (setq score 2))
  (if (= score 0)
      (if (or (at-digital:--sem-any-p block '("WINDOW" "窗"))
              (at-digital:--sem-any-p typ '("WINDOW" "窗"))
              (at-digital:--sem-digit-after-p block "C")
              (at-digital:--sem-digit-after-p typ "C"))
          (setq score 1)))
  score)

(defun at-digital:--sem-insert-class (prim / layer block attrs typ de we dp wp)
  "判断 INSERT 是门/窗；返回 (类型 . 证据得分) 或 nil（不臆造）。"
  "cons 或 nil"
  "(at-digital:--sem-insert-class nil)"
  (setq layer (at-digital:--sem-str (cdr (assoc "layer" prim)))
        block (at-digital:--sem-str (cdr (assoc "block" prim)))
        attrs (cdr (assoc "attributes" prim))
        typ (at-digital:--sem-attr-type attrs))
  (if (or (null typ) (= typ "")) (setq typ block))
  (setq de (at-digital:--sem-door-evidence layer block typ)
        we (at-digital:--sem-window-evidence layer block typ))
  (cond
    ((and (> de we) (> de 0)) (cons "door" de))
    ((and (> we de) (> we 0)) (cons "window" we))
    (t nil)))

(defun at-digital:--sem-insert-width-info (typ attrs / w)
  "返回宽度信息 (宽度 . 来源)；无宽度返回 nil。"
  "cons 或 nil"
  "(at-digital:--sem-insert-width-info \"M1021\" nil)"
  (setq w (at-digital:--sem-attr-width attrs))
  (if (and w (> w 0.0))
      (cons w "attribute")
      (progn
        (setq w (at-digital:--sem-code-width typ))
        (if (and w (> w 0.0)) (cons w "block_name") nil))))

(defun at-digital:--sem-bbox-ok-p (bb)
  "bbox (xmin ymin xmax ymax) 是否有效。"
  "T 或 nil"
  "(at-digital:--sem-bbox-ok-p '(0 0 10 10))"
  (if (and (listp bb) (>= (length bb) 4)
           (numberp (nth 0 bb)) (numberp (nth 1 bb))
           (numberp (nth 2 bb)) (numberp (nth 3 bb)))
      T nil))

(defun at-digital:--sem-point-in-bbox-p (pt bb)
  "点 (x y) 是否在 bbox 内（含边界）。"
  "T 或 nil"
  "(at-digital:--sem-point-in-bbox-p '(1 1) '(0 0 10 10))"
  (if (and (listp pt) (at-digital:--sem-bbox-ok-p bb)
           (numberp (nth 0 pt)) (numberp (nth 1 pt))
           (<= (nth 0 bb) (nth 0 pt)) (<= (nth 0 pt) (nth 2 bb))
           (<= (nth 1 bb) (nth 1 pt)) (<= (nth 1 pt) (nth 3 bb)))
      T nil))

(defun at-digital:--sem-bbox-center (bb)
  "bbox 中心点 (x y)。"
  "list"
  "(at-digital:--sem-bbox-center '(0 0 10 10))"
  (list (/ (+ (nth 0 bb) (nth 2 bb)) 2.0)
        (/ (+ (nth 1 bb) (nth 3 bb)) 2.0)))

(defun at-digital:--sem-dist2 (p q)
  "两点距离平方。"
  "数字"
  "(at-digital:--sem-dist2 '(0 0) '(3 4))"
  (+ (expt (- (nth 0 p) (nth 0 q)) 2)
     (expt (- (nth 1 p) (nth 1 q)) 2)))

(defun at-digital:--sem-poly-area (pts / n i x1 y1 x2 y2 a)
  "闭合多边形面积（鞋带公式，取绝对值）。"
  "数字或 nil"
  "(at-digital:--sem-poly-area '((0 0) (10 0) (10 10) (0 10)))"
  (setq n (length pts))
  (if (< n 3)
      nil
      (progn
        (setq i 0 a 0.0)
        (while (< i n)
          (setq x1 (nth 0 (nth i pts))
                y1 (nth 1 (nth i pts))
                x2 (nth 0 (nth (rem (1+ i) n) pts))
                y2 (nth 1 (nth (rem (1+ i) n) pts)))
          (setq a (+ a (- (* x1 y2) (* x2 y1))))
          (setq i (1+ i)))
        (abs (/ a 2.0)))))

(defun at-digital:--sem-room-layer-p (layer)
  "房间边界图层判断：ROOM/SPACE/WALL/AREA/房间/墙/空间。"
  "T 或 nil"
  "(at-digital:--sem-room-layer-p \"A-WALL\")"
  (at-digital:--sem-any-p layer '("ROOM" "SPACE" "WALL" "AREA" "房间" "墙" "空间")))

(defun at-digital:--sem-review (path kind handle reason conf suggestion)
  "构造一条语义复核项（字符串键 alist）。"
  "alist"
  "(at-digital:--sem-review \"semantics.rooms[0].name\" \"room\" \"1A\" \"missing-name\" 0.6 \"补充房间名称\")"
  (list (cons "path" path)
        (cons "kind" kind)
        (cons "handle" (at-digital:--sem-str handle))
        (cons "reason" reason)
        (cons "confidence" conf)
        (cons "suggestion" suggestion)))

(defun at-digital:--sem-room-text (prims bb / best bestd besth pid ptyp ptxt ppos d)
  "在 bbox 内寻找非数值文字作为房间名；返回 (文字 . handle) 或 nil。"
  "cons 或 nil"
  "(at-digital:--sem-room-text nil '(0 0 10 10))"
  (setq best nil bestd nil besth nil)
  (foreach p prims
    (setq ptyp (at-digital:--sem-str (cdr (assoc "type" p)))
          ptxt (at-digital:--sem-trim (cdr (assoc "text" p)))
          ppos (cdr (assoc "pos" p)))
    (if (and (member ptyp '("TEXT" "MTEXT"))
             (/= ptxt "")
             (null (at-digital:--sem-numeric-text-p ptxt))
             (at-digital:--sem-point-in-bbox-p ppos bb))
        (progn
          (setq d (at-digital:--sem-dist2 ppos (at-digital:--sem-bbox-center bb)))
          (if (or (null bestd) (< d bestd))
              (setq bestd d best ptxt besth (at-digital:--sem-str (cdr (assoc "handle" p))))))))
  (if best (cons best besth) nil))

(defun at-digital:--sem-rooms (prims / recs reviews n p typ layer bb area pts closed
                                     txtinfo txt th id name conf rec rr)
  "推导房间列表与复核项，返回 (房间表 复核表)。"
  "list"
  "(at-digital:--sem-rooms nil)"
  (setq recs nil reviews nil n 0)
  (foreach p prims
    (setq typ (at-digital:--sem-str (cdr (assoc "type" p)))
          layer (at-digital:--sem-str (cdr (assoc "layer" p)))
          bb (cdr (assoc "bbox" p))
          closed (cdr (assoc "closed" p))
          pts (cdr (assoc "points" p))
          area (cdr (assoc "area" p)))
    (if (and (member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE" "REGION"))
             (at-digital:--sem-room-layer-p layer)
             (at-digital:--sem-bbox-ok-p bb)
             (or (not (member typ '("LWPOLYLINE" "POLYLINE"))) closed))
        (progn
          (if (and (null area) pts (listp pts))
              (setq area (at-digital:--sem-poly-area pts)))
          (if (and (numberp area) (> area 0.0))
              (progn
                (setq n (1+ n)
                      id (strcat "R" (itoa n))
                      txtinfo (at-digital:--sem-room-text prims bb)
                      txt (if txtinfo (car txtinfo) "")
                      th (if txtinfo (cdr txtinfo) nil)
                      conf (if (/= txt "") 0.9 0.6)
                      rec (list (cons "id" id)
                                (cons "name" txt)
                                (cons "type" "room")
                                (cons "handle" (at-digital:--sem-str (cdr (assoc "handle" p))))
                                (cons "layer" layer)
                                (cons "bbox" bb)
                                (cons "area" area)
                                (cons "confidence" conf)
                                (cons "source_handles"
                                      (if (and th (/= th ""))
                                          (list (at-digital:--sem-str (cdr (assoc "handle" p))) th)
                                          (list (at-digital:--sem-str (cdr (assoc "handle" p))))))))
                (setq recs (cons rec recs))
                (if (= txt "")
                    (setq reviews
                          (cons (at-digital:--sem-review
                                 (strcat "semantics.rooms[" (itoa (1- n)) "].name")
                                 "room" (cdr (assoc "handle" p)) "missing-name" conf
                                 "补充房间名称文字或确认空间用途")
                                reviews))))))))
  (list (reverse recs) (reverse reviews)))

(defun at-digital:--sem-find-room (pt rooms / best bestarea bb a)
  "查找包含 pt 的最小面积房间；无则 nil。"
  "alist 或 nil"
  "(at-digital:--sem-find-room '(1 1) nil)"
  (setq best nil bestarea nil)
  (foreach r rooms
    (setq bb (cdr (assoc "bbox" r))
          a (cdr (assoc "area" r)))
    (if (and (at-digital:--sem-point-in-bbox-p pt bb) (numberp a))
        (if (or (null best) (< a bestarea))
            (setq best r bestarea a))))
  best)

(defun at-digital:--sem-room-ref (room / nm)
  "房间引用：优先名称，缺名时退回 id。"
  "字符串或 nil"
  "(at-digital:--sem-room-ref nil)"
  (if (null room)
      nil
      (progn
        (setq nm (at-digital:--sem-trim (cdr (assoc "name" room))))
        (if (/= nm "") nm (at-digital:--sem-str (cdr (assoc "id" room)))))))

(defun at-digital:--sem-openings (prims rooms want / recs reviews n p typ kind
                                              cls ev layer attrs block tval
                                              winfo width wsrc bb pos pt room
                                              id conf handle rec rp)
  "推导门或窗（want=\"door\"/\"window\"），返回 (记录表 复核表)。"
  "list"
  "(at-digital:--sem-openings nil nil \"door\")"
  (setq recs nil reviews nil n 0)
  (foreach p prims
    (setq typ (at-digital:--sem-str (cdr (assoc "type" p))))
    (if (= typ "INSERT")
        (progn
          (setq cls (at-digital:--sem-insert-class p))
          (if (and cls (= (car cls) want))
              (progn
                (setq ev (cdr cls)
                      layer (at-digital:--sem-str (cdr (assoc "layer" p)))
                      attrs (cdr (assoc "attributes" p))
                      block (at-digital:--sem-str (cdr (assoc "block" p)))
                      tval (at-digital:--sem-attr-type attrs))
                (if (or (null tval) (= tval "")) (setq tval (if (/= block "") block layer)))
                (setq winfo (at-digital:--sem-insert-width-info tval attrs)
                      width (if winfo (car winfo) nil)
                      wsrc (if winfo (cdr winfo) nil)
                      bb (cdr (assoc "bbox" p))
                      pos (cdr (assoc "pos" p))
                      pt (cond ((and (listp pos) (numberp (nth 0 pos))) pos)
                               ((at-digital:--sem-bbox-ok-p bb) (at-digital:--sem-bbox-center bb))
                               (t nil))
                      room (if pt (at-digital:--sem-find-room pt rooms) nil)
                      n (1+ n)
                      id (strcat (if (= want "door") "D" "W") (itoa n))
                      handle (at-digital:--sem-str (cdr (assoc "handle" p)))
                      conf (+ 0.6 (* ev 0.1))
                      conf (if width (+ conf 0.05) conf)
                      conf (if room conf (- conf 0.15))
                      conf (if (> conf 0.95) 0.95 conf)
                      rec (list (cons "id" id)
                                (cons "name" tval)
                                (cons "type" tval)
                                (cons "handle" handle)
                                (cons "layer" layer)))
                (if (at-digital:--sem-bbox-ok-p bb)
                    (setq rec (append rec (list (cons "bbox" bb)))))
                (if width
                    (setq rec (append rec
                                      (list (cons "width" width)
                                            (cons "width_source" wsrc)))))
                (setq rec (append rec
                                  (list (cons "room" (at-digital:--sem-room-ref room))
                                        (cons "confidence" conf)
                                        (cons "source_handles" (list handle)))))
                (setq recs (cons rec recs))
                (if (null width)
                    (setq reviews
                          (cons (at-digital:--sem-review
                                 (strcat "semantics." (if (= want "door") "doors" "windows")
                                         "[" (itoa (1- n)) "].width")
                                 want handle "missing-width" conf
                                 "宽度缺失：请检查门窗属性或编号规则")
                                reviews)))
                (if (null room)
                    (setq reviews
                          (cons (at-digital:--sem-review
                                 (strcat "semantics." (if (= want "door") "doors" "windows")
                                         "[" (itoa (1- n)) "].room")
                                 want handle "unassigned-room" conf
                                 "未落入住房间边界，请确认房间闭合边界或归属")
                                reviews))))))))
  (list (reverse recs) (reverse reviews)))

(defun at-digital:--sem-grid-layer-p (layer)
  "轴网图层判断：GRID/AXIS/轴网/轴线/轴号/轴。"
  "T 或 nil"
  "(at-digital:--sem-grid-layer-p \"A-GRID\")"
  (at-digital:--sem-any-p layer '("GRID" "AXIS" "轴网" "轴线" "轴号" "轴")))

(defun at-digital:--sem-line-geom (prim / pts bb x1 y1 x2 y2 dx dy len dir coord)
  "从 LINE 图元记录取几何；返回 (方向 坐标 长度 点表) 或 nil（非正交/缺数据）。"
  "list 或 nil"
  "(at-digital:--sem-line-geom nil)"
  (setq pts (cdr (assoc "points" prim))
        bb (cdr (assoc "bbox" prim)))
  (if (and (listp pts) (>= (length pts) 2))
      (setq x1 (nth 0 (car pts)) y1 (nth 1 (car pts))
            x2 (nth 0 (car (cdr pts))) y2 (nth 1 (car (cdr pts))))
      (if (at-digital:--sem-bbox-ok-p bb)
          (setq x1 (nth 0 bb) y1 (nth 1 bb)
                x2 (nth 2 bb) y2 (nth 3 bb))
          (setq x1 nil)))
  (if (null x1)
      nil
      (progn
        (setq dx (abs (- x2 x1))
              dy (abs (- y2 y1))
              len (sqrt (+ (* dx dx) (* dy dy))))
        (cond
          ((and (> dy 0.0) (<= dx (* dy 0.05)))
           (list "vertical" (/ (+ x1 x2) 2.0) len pts))
          ((and (> dx 0.0) (<= dy (* dx 0.05)))
           (list "horizontal" (/ (+ y1 y2) 2.0) len pts))
          (t nil)))))

(defun at-digital:--sem-text-line-dist (pt dir coord / d)
  "文字点到轴线的垂直距离。"
  "数字"
  "(at-digital:--sem-text-line-dist '(0 1) \"vertical\" 0)"
  (if (= dir "vertical")
      (abs (- (nth 0 pt) coord))
      (abs (- (nth 1 pt) coord))))

(defun at-digital:--sem-axis-label (prims dir coord len used / best bestd besth pid ptyp
                                                             ptxt ppos d lim ph)
  "在轴线附近寻找短轴号文字（排除已分配 used）；返回 (文字 . handle) 或 nil。"
  "cons 或 nil"
  "(at-digital:--sem-axis-label nil \"vertical\" 0 1000 nil)"
  (setq best nil bestd nil besth nil
        lim (* len 0.30))
  (if (< lim 1.0) (setq lim 1.0))
  (foreach p prims
    (setq ptyp (at-digital:--sem-str (cdr (assoc "type" p)))
          ptxt (at-digital:--sem-trim (cdr (assoc "text" p)))
          ppos (cdr (assoc "pos" p)))
    (if (and (member ptyp '("TEXT" "MTEXT"))
             (/= ptxt "")
             (<= (strlen ptxt) 6)
             (listp ppos)
             (not (at-digital:--sem-contains-p ptxt " "))
             (not (at-digital:--sem-contains-p ptxt ".")))
        (progn
          (setq d (at-digital:--sem-text-line-dist ppos dir coord)
                ph (at-digital:--sem-str (cdr (assoc "handle" p))))
          (if (and (<= d lim) (not (member ph used))
                   (or (null bestd) (< d bestd)))
              (setq bestd d best ptxt besth ph)))))
  (if best (cons best besth) nil))

(defun at-digital:--sem-grids (prims / recs reviews n p typ layer geom dir coord len
                                      bb label txt th conf handle id rec used)
  "推导轴网列表与复核项，返回 (轴网表 复核表)。"
  "list"
  "(at-digital:--sem-grids nil)"
  (setq recs nil reviews nil n 0 used nil)
  (foreach p prims
    (setq typ (at-digital:--sem-str (cdr (assoc "type" p)))
          layer (at-digital:--sem-str (cdr (assoc "layer" p))))
    (if (and (= typ "LINE") (at-digital:--sem-grid-layer-p layer))
        (progn
          (setq geom (at-digital:--sem-line-geom p))
          (if geom
              (progn
                (setq dir (nth 0 geom)
                      coord (nth 1 geom)
                      len (nth 2 geom)
                      bb (cdr (assoc "bbox" p))
                      label (at-digital:--sem-axis-label prims dir coord len used)
                      txt (if label (car label) "")
                      th (if label (cdr label) nil)
                      conf (if (/= txt "") 0.85 0.5)
                      handle (at-digital:--sem-str (cdr (assoc "handle" p)))
                      n (1+ n)
                      id (strcat "G" (itoa n))
                      rec (list (cons "id" id)
                                (cons "name" txt)
                                (cons "type" "grid")
                                (cons "direction" dir)
                                (cons "coordinate" coord)
                                (cons "handle" handle)
                                (cons "layer" layer)))
                (if (at-digital:--sem-bbox-ok-p bb)
                    (setq rec (append rec (list (cons "bbox" bb)))))
                (setq rec (append rec
                                  (list (cons "confidence" conf)
                                        (cons "source_handles"
                                              (if (and th (/= th ""))
                                                  (list handle th)
                                                  (list handle))))))
                (if (and th (/= th "")) (setq used (cons th used)))
                (setq recs (cons rec recs))
                (if (= txt "")
                    (setq reviews
                          (cons (at-digital:--sem-review
                                 (strcat "semantics.grids[" (itoa (1- n)) "].name")
                                 "grid" handle "missing-axis-label" conf
                                 "轴号缺失：请确认轴线端部轴号文字或图层")
                                reviews))))))))
  (list (reverse recs) (reverse reviews)))

(defun at-digital:derive-semantics (prims / rroom ropen rwin rgrid rooms reviews)
  "纯函数：从规范化图元记录推导保守语义事实（rooms/doors/windows/grids + review_items）。
prims 为字符串键 alist 列表（type/handle/layer/bbox/points/closed/text/pos/block/attributes）。
返回 semantics alist；证据不足写入 review_items，不臆造对象。"
  "alist"
  "(at-digital:derive-semantics nil)"
  (setq rroom (at-digital:--sem-rooms prims)
        rooms (car rroom)
        reviews (cadr rroom)
        ropen (at-digital:--sem-openings prims rooms "door")
        rwin (at-digital:--sem-openings prims rooms "window")
        rgrid (at-digital:--sem-grids prims))
  (setq reviews (append reviews (cadr ropen) (cadr rwin) (cadr rgrid)))
  (list (cons "schema" "atlisp.digital.semantics.v1")
        (cons "rooms" rooms)
        (cons "doors" (car ropen))
        (cons "windows" (car rwin))
        (cons "grids" (car rgrid))
        (cons "review_items" reviews)
        (cons "counts"
              (list (cons "rooms" (length rooms))
                    (cons "doors" (length (car ropen)))
                    (cons "windows" (length (car rwin)))
                    (cons "grids" (length (car rgrid)))
                    (cons "review_items" (length reviews))))))
;; SEMANTICS-END

;; ---------- CAD 图元 → 规范化记录 ----------

(defun at-digital:--sem-lw-pts (d / pts g)
  "提取 LWPOLYLINE 顶点表 ((x y) ...)。"
  "点表或 nil"
  "(at-digital:--sem-lw-pts (entget (entlast)))"
  (foreach g d
    (if (= 10 (car g))
        (setq pts (cons (list (nth 0 (cdr g)) (nth 1 (cdr g))) pts))))
  (reverse pts))

(defun at-digital:--sem-pl-pts (ent / e pts p)
  "提取 POLYLINE 顶点表 ((x y) ...)。"
  "点表或 nil"
  "(at-digital:--sem-pl-pts (entlast))"
  (setq e (entnext ent))
  (while (and e (= "VERTEX" (cdr (assoc 0 (entget e)))))
    (setq p (cdr (assoc 10 (entget e))))
    (if p (setq pts (cons (list (car p) (cadr p)) pts)))
    (setq e (entnext e)))
  (reverse pts))

(defun at-digital:--sem-pts-bbox (pts / xmin ymin xmax ymax p)
  "点集包围盒 (xmin ymin xmax ymax)。"
  "list 或 nil"
  "(at-digital:--sem-pts-bbox '((0 0) (10 5)))"
  (foreach p pts
    (setq xmin (if xmin (min xmin (car p)) (car p))
          xmax (if xmax (max xmax (car p)) (car p))
          ymin (if ymin (min ymin (cadr p)) (cadr p))
          ymax (if ymax (max ymax (cadr p)) (cadr p))))
  (if xmin (list xmin ymin xmax ymax) nil))

(defun at-digital:--sem-vla-bbox (ent / obj res mn mx a b)
  "通过 ActiveX 获取图元包围盒；不可用返回 nil。"
  "list 或 nil"
  "(at-digital:--sem-vla-bbox (entlast))"
  (if ent
      (progn
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (not (vl-catch-all-error-p obj))
            (progn
              (setq res (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
              (if (not (vl-catch-all-error-p res))
                  (progn
                    (setq a (vlax-safearray->list (vlax-variant-value mn))
                          b (vlax-safearray->list (vlax-variant-value mx)))
                    (list (car a) (cadr a) (car b) (cadr b)))))))))

(defun at-digital:--sem-ent-bbox (ent d typ / p1 p2 pts c r bb)
  "图元包围盒（ActiveX 优先，几何兜底）。"
  "list 或 nil"
  "(at-digital:--sem-ent-bbox (entlast) nil nil)"
  (setq bb (at-digital:--sem-vla-bbox ent))
  (if bb
      bb
      (cond
        ((= typ "LINE")
         (setq p1 (cdr (assoc 10 d)) p2 (cdr (assoc 11 d)))
         (if (and p1 p2)
             (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2))
                   (max (car p1) (car p2)) (max (cadr p1) (cadr p2)))))
        ((= typ "LWPOLYLINE")
         (at-digital:--sem-pts-bbox (at-digital:--sem-lw-pts d)))
        ((= typ "POLYLINE")
         (at-digital:--sem-pts-bbox (at-digital:--sem-pl-pts ent)))
        ((member typ '("CIRCLE" "ARC"))
         (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d)))
         (if (and c (numberp r))
             (list (- (car c) r) (- (cadr c) r) (+ (car c) r) (+ (cadr c) r))))
        ((member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF" "INSERT"))
         (setq p1 (cdr (assoc 10 d)))
         (if p1 (list (car p1) (cadr p1) (car p1) (cadr p1)))))))

(defun at-digital:--sem-prim (ent / d typ layer handle bb pts closed area p txt
                                   pos block attrs prim)
  "把 CAD 图元归一化为语义推导用记录（字符串键 alist）。"
  "alist 或 nil"
  "(at-digital:--sem-prim (entlast))"
  (setq d (entget ent))
  (if (null d)
      nil
      (progn
        (setq typ (cdr (assoc 0 d))
              layer (cdr (assoc 8 d))
              handle (cdr (assoc 5 d))
              bb (at-digital:--sem-ent-bbox ent d typ)
              prim (list (cons "type" (at-digital:--sem-str typ))
                         (cons "handle" (at-digital:--sem-str handle))
                         (cons "layer" (at-digital:--sem-str layer))))
        (if (at-digital:--sem-bbox-ok-p bb)
            (setq prim (append prim (list (cons "bbox" bb)))))
        (cond
          ((= typ "LINE")
           (setq p (cdr (assoc 10 d)))
           (if p
               (setq pts (list (list (car p) (cadr p))
                               (list (car (cdr (assoc 11 d)))
                                     (cadr (cdr (assoc 11 d)))))))
           (if (and pts bb)
               (setq prim (append prim
                                  (list (cons "points" pts)
                                        (cons "area" 0.0))))))
          ((member typ '("LWPOLYLINE" "POLYLINE"))
           (setq pts (if (= typ "LWPOLYLINE")
                         (at-digital:--sem-lw-pts d)
                         (at-digital:--sem-pl-pts ent))
                 closed (if (and (numberp (cdr (assoc 70 d)))
                                 (= 1 (logand 1 (cdr (assoc 70 d)))))
                            T nil)
                 area (at-digital:--sem-poly-area pts))
           (setq prim (append prim
                              (list (cons "points" pts)
                                    (cons "closed" closed))))
           (if (numberp area)
               (setq prim (append prim (list (cons "area" area))))))
          ((= typ "CIRCLE")
           (setq p (cdr (assoc 10 d)))
           (if (and p (numberp (cdr (assoc 40 d))))
               (setq prim (append prim
                                  (list (cons "closed" T)
                                        (cons "area"
                                              (* pi (expt (cdr (assoc 40 d)) 2))))))))
          ((member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
           (setq txt (cdr (assoc 1 d))
                 p (cdr (assoc 10 d)))
           (setq prim (append prim
                              (list (cons "text" (at-digital:--sem-str txt)))))
           (if p
               (setq prim (append prim (list (cons "pos" (list (car p) (cadr p))))))))
          ((= typ "INSERT")
           (setq block (cdr (assoc 2 d))
                 p (cdr (assoc 10 d))
                 attrs (at-digital:attribs ent))
           (setq prim (append prim
                              (list (cons "block" (at-digital:--sem-str block))
                                    (cons "attributes" attrs))))
           (if p
               (setq prim (append prim (list (cons "pos" (list (car p) (cadr p)))))))))
        prim)))

(defun at-digital:semantics-summary (ents / prims)
  "从 ename 列表推导语义事实（rooms/doors/windows/grids + review_items）。
不修改图纸；供 ai-extract 与无交互调用。"
  "alist"
  "(at-digital:semantics-summary (at-digital:--ents nil))"
  (setq prims nil)
  (foreach e (if (listp ents) ents nil)
    (if e
        (progn
          (setq prims (cons (at-digital:--sem-prim e) prims)))))
  (at-digital:derive-semantics (reverse prims)))

;; ---------- 总入口 ----------

(defun at-digital:drawing-meta (/ u)
  "当前图纸基础元数据。"
  "alist"
  "(at-digital:drawing-meta)"
  (setq u (getvar "INSUNITS"))
  (list (cons "dwgname" (getvar "DWGNAME"))
        (cons "dwgprefix" (getvar "DWGPREFIX"))
        (cons "acadver" (getvar "ACADVER"))
        (cons "clayer" (getvar "CLAYER"))
        (cons "units" (if (numberp u) u 0))))

(defun at-digital:--type-counts-ents (ents / res typ hit)
  "对 ename 列表按类型计数，返回 ((类型 . 数量) ...)。"
  "alist"
  "(at-digital:--type-counts-ents (at-digital:--ents nil))"
  (foreach e ents
    (setq typ (cdr (assoc 0 (entget e))))
    (if (setq hit (assoc typ res))
        (setq res (subst (cons typ (1+ (cdr hit))) hit res))
        (setq res (cons (cons typ 1) res))))
  (reverse res))

(defun at-digital:ai-extract (ss opts / ents rec detail q sem)
  "AI 入口：图纸深度抽取（图层/块/Xref/图签/标注/文字/质量/语义事实），兼容 atlisp.digital.v1。
   ss: 选择集/nil=全图；opts 字符串键：detail（0/1，默认 1 含 entities）、
   title-tags、title-block-patterns、quality（默认 T）、use-library、
   semantics（默认 T，nil 跳过语义推导）。
   新增 semantics 字段：rooms/doors/windows/grids + 证据（handle/bbox/source_handles/
   confidence）与 review_items（低置信/缺名/缺宽/未归属复核项），并镜像顶层
   review_items；旧字段保持不变。返回完整 alist，不修改图纸。
   示例: (at-digital:ai-extract nil '((\"detail\" . 0)))，
   取语义: (cdr (assoc \"semantics\" (at-digital:ai-extract nil nil)))"
  "alist 或 nil"
  "(at-digital:ai-extract nil nil)"
  (setq ents (at-digital:--ents ss)
        detail (at-digital:--opt opts "detail" 1))
  (setq q (if (at-digital:--opt opts "quality" T)
              (at-digital:quality-summary ss opts)
              nil))
  (setq sem (if (at-digital:--opt opts "semantics" T)
                (at-digital:semantics-summary ents)
                nil))
  (setq rec
        (list (cons "schema" "atlisp.digital.v1")
              (cons "schema_minor" 1)
              (cons "generated" (at-digital:timestamp))
              (cons "drawing" (getvar "DWGNAME"))
              (cons "drawing_meta" (at-digital:drawing-meta))
              (cons "count" (if ents (length ents) 0))
              (cons "summary" (if ents
                                  (at-digital:--type-counts-ents ents)
                                  nil))
              (cons "layers" (at-digital:layer-records))
              (cons "blocks" (at-digital:block-records))
              (cons "xrefs" (at-digital:xref-records))
              (cons "title" (at-digital:title-record opts))
              (cons "dimensions" (at-digital:dimension-stats ss))
              (cons "text_stats" (at-digital:text-stats ss))
              (cons "quality" q)
              (cons "semantics" sem)
              (cons "review_items" (cdr (assoc "review_items" sem)))
              (cons "entities"
                    (if (or (null ents) (equal detail 0))
                        nil
                        (mapcar 'at-digital:entity-record ents)))))
  (if at-digital:apply-privacy
      (setq rec (at-digital:apply-privacy rec opts)))
  rec)

(defun at-digital:ai-export-rich (ss path opts / rec enc json fp dir)
  "AI 入口：把深度抽取结果导出为 JSON 文件，返回路径；失败返回 nil。"
  "字符串或 nil"
  "(at-digital:ai-export-rich nil \"d:/out/a.json\" nil)"
  (if (or (null path) (not (stringp path)) (= path ""))
      (progn (princ "\nat-digital:ai-export-rich: 路径无效。") nil)
      (progn
        (setq rec (at-digital:ai-extract ss opts)
              enc (at-digital:json-encoder)
              json (apply enc (list rec))
              dir (vl-filename-directory path))
        (if (and dir (> (strlen dir) 0) (not (findfile dir)))
            (vl-mkdir dir))
        (if (setq fp (at-digital:open-write path))
            (progn (write-line json fp) (close fp) path)
            (progn (princ (strcat "\nat-digital: 无法写入 " path)) nil)))))

(defun at-digital:quality-check (/ ss res issues i)
  "命令入口：检查当前图纸数据质量并打印摘要，返回 quality alist。"
  "alist 或 nil"
  "(at-digital:quality-check)"
  (setq ss (if (ssget "_I") (ssget "_I") (ssget "_X")))
  (setq res (at-digital:quality-summary ss nil))
  (princ (strcat "\n[数据质量] 评分 " (itoa (cdr (assoc "score" res)))
                 " / 问题 " (itoa (length (cdr (assoc "issues" res)))) " 条"))
  (setq i 0)
  (foreach it (cdr (assoc "issues" res))
    (if (< i 20)
        (princ (strcat "\n  " (cdr (assoc "code" it)) ": "
                       (cdr (assoc "message" it))
                       (if (and (cdr (assoc "value" it))
                                (/= "" (cdr (assoc "value" it))))
                           (strcat " [" (cdr (assoc "value" it)) "]")
                           ""))))
    (setq i (1+ i)))
  res)

(princ)
