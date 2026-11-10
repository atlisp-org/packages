;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 文字刷：把源文字的格式复制到目标文字，支持 TEXT/MTEXT/ATTRIB/ATTDEF，
;; 目标为块参照时递归刷块内文字（改的是块定义，影响所有同名参照）。
;; 天正 TCH_TEXT/TCH_MTEXT 尽力而为，其余 TCH 类型跳过并计数。
;; 不调用 _.MATCHPROP：直接写 DXF 组码，才能到块内并统计数量。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; 块遍历状态（动态作用域，每次 AI 调用开始时重置）
(setq @text:*paint-visited* nil)
(setq @text:*paint-defmap* nil)
(setq @text:*paint-changed-defs* nil)

(defun @text:paint-text-type-p (typ)
  "判断 DXF 类型是否为文字刷支持的文字类图元。
   typ: DXF 组码 0 的值。
   返回 t 或 nil。"
  "t 或 nil"
  (if (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"
                    "TCH_TEXT" "TCH_MTEXT"))
      t
      nil))

(defun @text:paint-content-p (opts / pair)
  "判断 opts 是否要求同时复制文字内容（content 键为真）。
   opts: 选项关联表，nil 表示只刷格式。
   返回 t 或 nil。"
  "t 或 nil"
  (if (and opts (setq pair (assoc 'content opts)) (cdr pair))
      t
      nil))

(defun @text:paint-defs-p (opts / pair)
  "判断是否处理块定义内的文字（defs 键缺省为真）。
   opts: 选项关联表；((defs)) 或 ((defs . nil)) 表示只刷可见属性。
   返回 t 或 nil。"
  "t 或 nil"
  (if (and opts (setq pair (assoc 'defs opts)))
      (if (cdr pair) t nil)
      t))

(defun @text:paint-enabled-p (aspect opts / pair)
  "判断某一格式项是否允许复制（opts 中同名键缺省为真）。
   aspect: style/height/width/rotation/oblique/color/layer。
   opts: 选项关联表，nil 表示全部格式。
   返回 t 或 nil。"
  "t 或 nil"
  (if (null opts)
      t
      (if (setq pair (assoc aspect opts))
          (if (cdr pair) t nil)
          t)))

(defun @text:text-props (ent / dx typ res g)
  "取文字的格式组码（不含插入点和对齐方式，避免目标文字跳位）。
   ent: TEXT/MTEXT/ATTRIB/ATTDEF/TCH_TEXT/TCH_MTEXT 的 ename。
   返回 ((7 . style)(40 . h)(41 . w)(50 . rot)(51 . obl)(62 . color)(8 . layer))，
   只包含源图元实际存在的组码；非文字图元返回 nil。"
  "list 或 nil"
  "(@text:text-props (car (entsel)))"
  (if (and (setq dx (entget ent))
           (@text:paint-text-type-p (setq typ (cdr (assoc 0 dx)))))
      (progn
        (setq res nil)
        (foreach code '(7 40 41 50 51 62 8)
          (if (setq g (assoc code dx))
              (setq res (append res (list g)))))
        res)
      nil))

(defun @text:paint-content-merge (dx groups / res inserted g)
  "把文字内容组码 groups 放到 dx 中原组码 1/3 的位置（替换，不追加到末尾）。
   位置很关键：ATTRIB 的组码 1 必须留在 AcDbAttribute 段之前，追加到末尾会被忽略。
   返回新的 DXF 表。"
  "list"
  (setq res nil)
  (setq inserted nil)
  (foreach g dx
    (if (member (car g) '(1 3))
        (if (not inserted)
            (progn
              (setq res (append res groups))
              (setq inserted t)))
        (setq res (append res (list g)))))
  (if inserted
      res
      (append res groups)))

(defun @text:paint-merge (dx updates / res done g u)
  "把 updates 合并进 DXF 表 dx：同组码替换，缺失的追加。
   updates 中每个组码只应出现一次。
   返回新的 DXF 表。"
  "list"
  (setq res nil)
  (setq done nil)
  (foreach g dx
    (if (setq u (assoc (car g) updates))
        (if (not (member (car g) done))
            (progn
              (setq res (cons u res))
              (setq done (cons (car g) done))))
        (setq res (cons g res))))
  (foreach u updates
    (if (not (member (car u) done))
        (progn
          (setq res (cons u res))
          (setq done (cons (car u) done)))))
  (reverse res))

(defun @text:paint-content-groups (str mtext-p / res n)
  "生成写入文字内容的 DXF 组码列表。
   str: 文字内容；mtext-p: 目标为 MTEXT 时按 250 字符分段写组码 3。
   返回 DXF 点对表列表。"
  "list"
  (if (and mtext-p (> (strlen str) 250))
      (progn
        (setq res (list (cons 1 (substr str 1 250))))
        (setq str (substr str 251))
        (while (> (strlen str) 0)
          (setq n (if (> (strlen str) 250) 250 (strlen str)))
          (setq res (append res (list (cons 3 (substr str 1 n)))))
          (setq str (substr str (1+ n))))
        res)
      (list (cons 1 str))))

(defun @text:paint-content-of (ent / dx typ res g)
  "读取文字内容（MTEXT 会拼合组码 1 和 3 的分段内容）。
   ent: 文字图元 ename。
   返回 string 或 nil。"
  "string 或 nil"
  (if (setq dx (entget ent))
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((member typ '("MTEXT" "TCH_MTEXT"))
           (setq res "")
           (foreach g dx
             (if (member (car g) '(1 3))
                 (if (cdr g)
                     (setq res (strcat res (cdr g))))))
           res)
          ((@text:paint-text-type-p typ)
           (cdr (assoc 1 dx)))))))

(defun @text:attr-ents (ins / e dx res)
  "取块参照自身携带的可见属性实体（entnext 到 SEQEND 之前）。
   ins: INSERT 的 ename。
   返回 ATTRIB ename 列表，无属性返回 nil。"
  "list 或 nil"
  (setq res nil)
  (setq e (entnext ins))
  (while (and e (setq dx (entget e))
              (= "ATTRIB" (cdr (assoc 0 dx))))
    (setq res (cons e res))
    (setq e (entnext e)))
  (reverse res))

(defun @text:def-ents (name / blk e dx typ bn res a)
  "收集块定义 name 内的文字实体，并递归处理嵌套块。
   块名写入 @text:*paint-defmap*（实体 . 块名），用于统计涉及的块定义；
   @text:*paint-visited* 防止循环块导致无限递归。
   返回文字实体 ename 列表。"
  "list 或 nil"
  (setq name (strcase name))
  (if (member name @text:*paint-visited*)
      nil
      (progn
        (setq @text:*paint-visited* (cons name @text:*paint-visited*))
        (if (setq blk (tblobjname "block" name))
            (progn
              (setq res nil)
              (setq e (entnext blk))
              (while (and e (setq dx (entget e))
                          (/= "ENDBLK" (cdr (assoc 0 dx))))
                (setq typ (cdr (assoc 0 dx)))
                (cond
                  ((= typ "INSERT")
                   (foreach a (@text:attr-ents e)
                     (setq res (cons a res))
                     (setq @text:*paint-defmap*
                           (cons (cons a name) @text:*paint-defmap*)))
                   (if (setq bn (cdr (assoc 2 dx)))
                       (setq res (append res (@text:def-ents bn)))))
                  ((@text:paint-text-type-p typ)
                   (setq res (cons e res))
                   (setq @text:*paint-defmap*
                         (cons (cons e name) @text:*paint-defmap*))))
                (setq e (entnext e)))
              res)
            nil))))

(defun @text:text-ents (target opts / dx typ res bn)
  "列出目标对象上可以刷格式的文字实体。
   target: 文字 ename，或 INSERT 的 ename（会展开块内文字）。
   opts: 选项关联表；((defs)) 表示只取块参照可见属性，不遍历块定义。
   返回文字 ename 列表；不支持的类型返回 nil。"
  "list 或 nil"
  "(@text:text-ents (car (entsel)) nil)"
  (setq res nil)
  (if (and target (setq dx (entget target)))
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((@text:paint-text-type-p typ)
           (setq res (list target)))
          ((= typ "INSERT")
           (setq res (@text:attr-ents target))
           (if (@text:paint-defs-p opts)
               (if (setq bn (cdr (assoc 2 dx)))
                   (setq res (append res (@text:def-ents bn))))))))
  res))

(defun @text:def-contains-p (name target / blk e dx found)
  "判断块定义 name 中是否直接包含图元 target（不进入嵌套块）。
   用于 nentsel 点选块内文字时确定所属块定义。
   返回 t 或 nil。"
  "t 或 nil"
  (setq found nil)
  (if (and name (setq blk (tblobjname "block" name)))
      (progn
        (setq e (entnext blk))
        (while (and e (not found) (setq dx (entget e))
                    (/= "ENDBLK" (cdr (assoc 0 dx))))
          (if (equal e target)
              (setq found t))
          (setq e (entnext e)))))
  found)

(defun @text:paint-one (src-props ent opts / dx etype updates g content r typ)
  "把源文字格式刷到单个目标图元。
   src-props: @text:text-props 的返回值（需要复制内容时另含 (1 . 内容)）。
   ent: 目标图元 ename；opts: 选项关联表（nil 为全部格式且不改内容）。
   按类型 entmod + entupd；TCH 及普通文字都包在 vl-catch-all-apply 内。
   返回 t 表示已刷，nil 表示跳过（类型不支持或 entmod 失败）。"
  "t 或 nil"
  (if (setq dx (entget ent))
      (progn
        (setq etype (cdr (assoc 0 dx)))
        (if (@text:paint-text-type-p etype)
            (progn
              (setq updates nil)
              (foreach g '((7 . style) (40 . height) (41 . width)
                           (50 . rotation) (51 . oblique)
                           (62 . color) (8 . layer))
                (if (and (@text:paint-enabled-p (cdr g) opts)
                         (not (and (= 51 (car g))
                                   (member etype '("MTEXT" "TCH_MTEXT"))))
                         (setq typ (assoc (car g) src-props)))
                    (setq updates (append updates (list typ)))))
              (setq content nil)
              (if (@text:paint-content-p opts)
                  (if (setq g (assoc 1 src-props))
                      (setq content (cdr g))))
              (if (or updates content)
                  (progn
                    (setq dx (@text:paint-merge dx updates))
                    (if content
                        (setq dx (@text:paint-content-merge
                                  dx
                                  (@text:paint-content-groups
                                   content
                                   (if (member etype '("MTEXT" "TCH_MTEXT"))
                                       t
                                       nil)))))
                    (setq r (vl-catch-all-apply 'entmod (list dx)))
                    (if (or (vl-catch-all-error-p r) (null r))
                        nil
                        (progn
                          (vl-catch-all-apply 'entupd (list ent))
                          t)))
                  nil))
            nil))))

(defun @text:paint-ents (targets opts / tops res pre i tgt e x)
  "把目标参数统一展开成文字实体列表。
   targets: ename、ename 列表或选择集。
   返回 (文字实体列表 无法展开的目标数)。"
  "list"
  (setq tops nil)
  (cond
    ((null targets))
    ((= (type targets) 'PICKSET)
     (setq i 0)
     (while (< i (sslength targets))
       (setq tops (cons (ssname targets i) tops))
       (setq i (1+ i)))
     (setq tops (reverse tops)))
    ((= (type targets) 'ENAME)
     (setq tops (list targets)))
    ((listp targets)
     (setq tops targets)))
  (setq res nil)
  (setq pre 0)
  (foreach tgt tops
    (if (setq e (@text:text-ents tgt opts))
        (foreach x e
          (if (not (member x res))
              (setq res (cons x res))))
        (setq pre (1+ pre))))
  (list (reverse res) pre))

(defun @text:ai-paint-text (src targets opts / props styp content ee ents pre
                                 e updated skipped changed bn defs)
  "文字刷（AI 入口，无交互）：把源文字格式复制到目标文字。
   src: 源文字 ename；targets: 目标 ename、ename 列表或选择集；
   opts: 选项关联表，nil = 全部格式且不改内容；可用键：
     content=t 复制内容；defs=nil 只刷块参照可见属性、不进入块定义；
     style/height/width/rotation/oblique/color/layer=nil 可关闭对应格式项。
   目标为 INSERT 时先刷自己的可见 ATTRIB，再递归遍历块定义内文字。
   返回 ((updated . n)(skipped . n)(definitions . n))。
   注意：块内文字修改的是块定义，影响所有同名参照。"
  "association list"
  "(@text:ai-paint-text src (list tgt) (list (cons 'content t)))"
  (setq @text:*paint-visited* nil)
  (setq @text:*paint-defmap* nil)
  (setq @text:*paint-changed-defs* nil)
  (cond
    ((null src)
     (princ "@text:ai-paint-text: 源图元为空")
     nil)
    ((null targets)
     (princ "@text:ai-paint-text: 目标为空")
     nil)
    ((null (setq styp (cdr (assoc 0 (entget src)))))
     (princ "@text:ai-paint-text: 源图元无效")
     nil)
    ((not (@text:paint-text-type-p styp))
     (princ (strcat "@text:ai-paint-text: 源对象 " styp " 不是文字"))
     nil)
    ((null (setq props (@text:text-props src)))
     (princ "@text:ai-paint-text: 无法读取源文字格式")
     nil)
    (t
     (if (@text:paint-content-p opts)
         (if (setq content (@text:paint-content-of src))
             (setq props (append props (list (cons 1 content))))))
     (setq ee (@text:paint-ents targets opts))
     (setq ents (car ee))
     (setq pre (cadr ee))
     (setq updated 0)
     (setq skipped pre)
     (foreach e ents
       (if (@text:paint-one props e opts)
           (progn
             (setq updated (1+ updated))
             (if (setq bn (cdr (assoc e @text:*paint-defmap*)))
                 (if (not (member bn @text:*paint-changed-defs*))
                     (setq @text:*paint-changed-defs*
                           (cons bn @text:*paint-changed-defs*)))))
           (setq skipped (1+ skipped))))
     (setq changed @text:*paint-changed-defs*)
     (setq defs (length changed))
     (princ (strcat "\n文字刷：已刷 " (itoa updated)
                    " / 跳过 " (itoa skipped)))
     (if (> defs 0)
         (progn
           (princ (strcat " / 涉及 " (itoa defs) " 个块定义"))
           (princ "\n注意：块内文字修改的是块定义，影响所有同名参照。")))
     (list (cons 'updated updated)
           (cons 'skipped skipped)
           (cons 'definitions defs)))))

(defun @text:paint-text (/ sel src kw mode ss tops extra-defs opts res
                             updated skipped changed defs bn pn p)
  "文字刷：选源文字后选择目标，复制样式/字高/宽度/旋转/倾斜/颜色/图层。
   目标可选选择集（顶层）或逐点（可点块内文字）；块内文字改的是块定义，
   会影响所有同名参照。可选用 Y 同时复制内容。命令内 UNDO Begin/End。
   返回 nil。"
  "nil"
  (@::prompt "文字刷：选择源文字，再选择目标（支持块内文字）")
  (setq sel (nentsel "\n选择源文字: "))
  (setq src (if sel (car sel) nil))
  (if (null src)
      (princ "\n未选择源文字，命令取消。")
      (if (null (@text:text-props src))
          (princ "\n源对象不是可识别的文字。")
          (progn
            (setq kw (getkword "\n同时复制文字内容? [Y是/N否] <N>: "))
            (setq opts (if (and kw (member (strcase kw) '("Y" "YES")))
                           (list (cons 'content t))
                           nil))
            (setq mode (getkword
                        "\n目标选择方式 [S选择集/P逐点可点块内] <S>: "))
            (setq mode (if mode (substr (strcase mode) 1 1) "S"))
            (setq tops nil)
            (setq extra-defs nil)
            (if (= mode "P")
                (progn
                  (while (setq sel (nentsel
                                    "\n点选目标文字或块，回车结束: "))
                    (setq tops (cons (car sel) tops))
                    (if (and (nth 3 sel)
                             (@text:paint-text-type-p
                              (cdr (assoc 0 (entget (car sel))))))
                        (progn
                          (setq bn nil)
                          (foreach p (nth 3 sel)
                            (if (and (null bn)
                                     (setq pn (cdr (assoc 2 (entget p))))
                                     (@text:def-contains-p pn (car sel)))
                                (setq bn (strcase pn))))
                          (if (and bn (not (member bn extra-defs)))
                              (setq extra-defs (cons bn extra-defs)))))
                    (princ (strcat "\n已选 " (itoa (length tops))
                                   " 个目标"))))
                (progn
                  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,INSERT,TCH_TEXT,TCH_MTEXT"))))
                  (setq tops ss)))
            (if (null tops)
                (princ "\n未选择目标，命令取消。")
                (progn
                  (command "_.UNDO" "Begin")
                  (setq res (vl-catch-all-apply
                             '@text:ai-paint-text
                             (list src tops opts)))
                  (command "_.UNDO" "End")
                  (if (vl-catch-all-error-p res)
                      (princ (strcat "\n文字刷失败: "
                                     (vl-catch-all-error-message res)))
                      (if res
                          (progn
                            (setq updated (cdr (assoc 'updated res)))
                            (setq skipped (cdr (assoc 'skipped res)))
                            (setq changed @text:*paint-changed-defs*)
                            (foreach bn extra-defs
                              (if (not (member bn changed))
                                  (setq changed (cons bn changed))))
                            (setq defs (length changed))
                            (princ (strcat "\n已刷 " (itoa updated)
                                           " / 跳过 " (itoa skipped)
                                           " / 涉及 " (itoa defs)
                                           " 个块定义"))
                            (if (and (> defs 0)
                                     (null @text:*paint-changed-defs*))
                                (princ
                                 "\n注意：块内文字修改的是块定义，影响所有同名参照。")))
                          (princ "\n没有可刷的目标。"))))))))
  (princ))
