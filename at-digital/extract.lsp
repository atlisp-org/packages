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

(defun at-digital:ai-extract (ss opts / ents rec detail q)
  "AI 入口：图纸深度抽取（图层/块/Xref/图签/标注/文字/质量），兼容 atlisp.digital.v1。
   ss: 选择集/nil=全图；opts 字符串键：detail（0/1，默认 1 含 entities）、
   title-tags、title-block-patterns、quality（默认 T）、use-library。
   返回完整 alist，不修改图纸。"
  "alist 或 nil"
  "(at-digital:ai-extract nil nil)"
  (setq ents (at-digital:--ents ss)
        detail (at-digital:--opt opts "detail" 1))
  (setq q (if (at-digital:--opt opts "quality" T)
              (at-digital:quality-summary ss opts)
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
