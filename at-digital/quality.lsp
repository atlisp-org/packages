;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-digital/quality.lsp — 图纸数据质量检查与确定性评分
;; 依赖 extract.lsp（--ents/--opt/--split/layer-records）与 digital.lsp。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@digital:quality-weights "layer=5;empty-attr=3;duplicate-block=3;unknown-block=2;proxy=1"
                 "质量扣分权重：layer/empty-attr/duplicate-block/unknown-block/proxy，分号分隔")
(@:define-config '@digital:quality-ignore-tags "" "质量检查忽略的属性标签，分号分隔")
(@:define-config '@digital:quality-cap 20 "每类质量问题最大扣分")

(defun at-digital:--quality-weights (/ cfg res res2 txt pos k v d)
  "解析质量扣分权重配置，返回 ((LAYER-NAME . 5.0) ...)。"
  "alist"
  "(at-digital:--quality-weights)"
  (setq cfg (@:get-config '@digital:quality-weights))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "layer=5;empty-attr=3;duplicate-block=3;unknown-block=2;proxy=1"))
  (foreach txt (at-digital:--split cfg ";")
    (setq pos (vl-string-search "=" txt))
    (if pos
        (progn
          (setq k (strcase (substr txt 1 pos))
                v (atof (substr txt (+ pos 2))))
          (if (numberp v) (setq res (cons (cons k v) res))))))
  (foreach d '(("LAYER" "LAYER-NAME" 5.0) ("EMPTY-ATTR" "EMPTY-ATTR" 3.0)
               ("DUPLICATE-BLOCK" "DUPLICATE-BLOCK" 3.0) ("UNKNOWN-BLOCK" "UNKNOWN-BLOCK" 2.0)
               ("PROXY" "PROXY" 1.0))
    (setq res2 (cons (cons (cadr d)
                           (if (assoc (car d) res)
                               (cdr (assoc (car d) res))
                               (caddr d)))
                     res2)))
  (reverse res2))

(defun at-digital:--weight-for (code weights / hit w)
  "取某质量问题代码的扣分权重。"
  "数字"
  "(at-digital:--weight-for \"EMPTY-ATTR\" (at-digital:--quality-weights))"
  (setq w 0.0)
  (if (setq hit (assoc code weights))
      (if (numberp (cdr hit)) (setq w (float (cdr hit)))))
  w)

(defun at-digital:--issue (code value entity message)
  "构造一条质量 issue（字符串键 alist）。"
  "alist"
  "(at-digital:--issue \"LAYER-NAME\" \"墙\" \"\" \"图层名不符合命名规则\")"
  (list (cons "code" code)
        (cons "value" (if (stringp value) value (if value (vl-princ-to-string value) "")))
        (cons "entity" (if (stringp entity) entity ""))
        (cons "message" message)))

(defun at-digital:--layer-name-ok-p (name / s i c ok)
  "判断图层名是否符合 ASCII 字母/数字/_/- 命名规则。"
  "T 或 nil"
  "(at-digital:--layer-name-ok-p \"A-WALL\") => T"
  (setq s (if (stringp name) name "")
        i 1
        ok (if (> (strlen s) 0) T nil))
  (while (and ok (<= i (strlen s)))
    (setq c (ascii (substr s i 1)))
    (if (not (or (and (>= c 65) (<= c 90))
                 (and (>= c 97) (<= c 122))
                 (and (>= c 48) (<= c 57))
                 (= c 95)
                 (= c 45)))
        (setq ok nil))
    (setq i (1+ i)))
  (if ok T nil))

(defun at-digital:--empty-attr-issues (ents ignore-tags / issues d ins pair tag val)
  "检查 INSERT 空属性，返回 issue 列表。"
  "list"
  "(at-digital:--empty-attr-issues nil nil)"
  (setq issues nil)
  (foreach e ents
    (setq d (entget e))
    (if (and d (= "INSERT" (cdr (assoc 0 d))))
        (progn
          (setq ins (cdr (assoc 5 d)))
          (foreach pair (at-digital:attribs e)
            (setq tag (car pair)
                  val (cdr pair))
            (if (and (not (member tag ignore-tags))
                     (or (null val) (and (stringp val) (= val ""))))
                (setq issues
                      (cons (at-digital:--issue
                             "EMPTY-ATTR" tag ins
                             (strcat "块属性为空：" tag))
                            issues)))))))
  (reverse issues))

(defun at-digital:--proxy-issues (ents / issues d)
  "统计代理实体并生成 issue 列表。"
  "list"
  "(at-digital:--proxy-issues nil)"
  (setq issues nil)
  (foreach e ents
    (setq d (entget e))
    (if (and d (= "ACAD_PROXY_ENTITY" (cdr (assoc 0 d))))
        (setq issues
              (cons (at-digital:--issue
                     "PROXY" (cdr (assoc 5 d)) (cdr (assoc 5 d))
                     "存在代理实体，需确认可解析性")
                    issues))))
  (reverse issues))

(defun at-digital:--unknown-block-issues (opts / issues res)
  "图库可用时检查未入库块；未加载图库则跳过（不主动联网/装包）。"
  "list"
  "(at-digital:--unknown-block-issues nil)"
  (setq issues nil)
  (if (and (at-digital:--opt opts "use-library" nil)
           at-library:ai-audit-drawing)
      (setq res (vl-catch-all-apply 'at-library:ai-audit-drawing nil)))
  (if (and res (not (vl-catch-all-error-p res)))
      (foreach it (cdr (assoc "items" res))
        (if (= "unknown" (cdr (assoc "status" it)))
            (setq issues
                  (cons (at-digital:--issue
                         "UNKNOWN-BLOCK" (cdr (assoc "name" it))
                         "" "图块未入库/未命中标准节点")
                        issues)))))
  (reverse issues))

(defun at-digital:--score-issues (issues weights cap / bycode hit sum w cnt)
  "按代码汇总 issue 扣分（单类上限 cap），返回 (score counts)。"
  "list"
  "(at-digital:--score-issues nil nil 20)"
  (setq bycode nil sum 0.0)
  (foreach it issues
    (setq hit (assoc (cdr (assoc "code" it)) bycode))
    (if hit
        (setq bycode (subst (cons (car hit) (1+ (cdr hit))) hit bycode))
        (setq bycode (cons (cons (cdr (assoc "code" it)) 1) bycode))))
  (foreach p bycode
    (setq cnt (cdr p)
          w (at-digital:--weight-for (car p) weights))
    (if (> w 0.0)
        (setq sum (+ sum (min (* cnt w) (float cap))))))
  (list (max 0 (fix (- 100.0 sum))) (reverse bycode)))

(defun at-digital:quality-summary (ss opts / ents issues ignore w cap dup-tol res)
  "图纸数据质量检查：返回 score/counts/issues（确定性评分，不修改图纸）。"
  "alist"
  "(at-digital:quality-summary nil nil)"
  (setq ents (at-digital:--ents ss)
        issues nil
        ignore (at-digital:--split (@:get-config '@digital:quality-ignore-tags) ";")
        w (at-digital:--quality-weights)
        cap (@:get-config '@digital:quality-cap)
        dup-tol (@:get-config '@digital:quality-dup-tol))
  (if (or (null cap) (not (numberp cap)) (<= cap 0))
      (setq cap 20))
  (if (or (null dup-tol) (not (numberp dup-tol)) (<= dup-tol 0.0))
      (setq dup-tol 1e-4))
  ;; 图层命名（图纸级）
  (foreach l (at-digital:layer-records)
    (if (not (at-digital:--layer-name-ok-p (cdr (assoc "name" l))))
        (setq issues
              (cons (at-digital:--issue
                     "LAYER-NAME" (cdr (assoc "name" l)) ""
                     "图层名不符合命名规则（仅允许 ASCII 字母/数字/_/-）")
                    issues))))
  ;; 空属性
  (foreach it (at-digital:--empty-attr-issues ents ignore)
    (setq issues (cons it issues)))
  ;; 重复块（同块名同插入点）
  (foreach it (at-digital:--duplicate-block-issues ents dup-tol)
    (setq issues (cons it issues)))
  ;; 未知块（可选图库）
  (foreach it (at-digital:--unknown-block-issues opts)
    (setq issues (cons it issues)))
  ;; 代理实体
  (foreach it (at-digital:--proxy-issues ents)
    (setq issues (cons it issues)))
  (setq issues (reverse issues))
  (setq res (at-digital:--score-issues issues w cap))
  (list (cons "score" (car res))
        (cons "counts" (mapcar '(lambda (p) (list (car p) (cdr p)))
                               (cadr res)))
        (cons "issues" issues)))


(defun at-digital:ai-quality-summary (ss opts)
  "AI 入口：返回图纸数据质量摘要（score/counts/issues），不修改图纸。"
  "alist 或 nil"
  "(at-digital:ai-quality-summary nil nil)"
  (at-digital:quality-summary ss opts))


(@:define-config '@digital:quality-dup-tol 1e-4 "重复块位置判定容差（图纸单位）")

(defun at-digital:--round-coord (x tol / v)
  "按容差把坐标取整为整数键（容差非法时默认 1e-4）。"
  "整数"
  "(at-digital:--round-coord 1.00001 1e-4)"
  (if (or (null tol) (not (numberp tol)) (<= tol 0.0))
      (setq tol 1e-4))
  (setq v (/ (float x) (float tol)))
  (fix (if (>= v 0.0) (+ v 0.5) (- v 0.5))))

(defun at-digital:--duplicate-block-issues (ents tol / issues seen d ins blk pt key hit)
  "检查同一块名在同一插入点重复插入（位置按 tol 取整），返回 issue 列表。"
  "list"
  "(at-digital:--duplicate-block-issues nil 1e-4)"
  (setq issues nil seen nil)
  (foreach e ents
    (setq d (entget e))
    (if (and d
             (= "INSERT" (cdr (assoc 0 d)))
             (listp (cdr (assoc 10 d)))
             (numberp (car (cdr (assoc 10 d))))
             (numberp (cadr (cdr (assoc 10 d)))))
        (progn
          (setq ins (cdr (assoc 5 d))
                blk (cdr (assoc 2 d))
                pt (cdr (assoc 10 d))
                key (strcat (if (stringp blk) blk "")
                            "@"
                            (itoa (at-digital:--round-coord (car pt) tol))
                            ","
                            (itoa (at-digital:--round-coord (cadr pt) tol))
                            ","
                            (itoa (at-digital:--round-coord
                                   (if (numberp (caddr pt)) (caddr pt) 0.0)
                                   tol))))
          (if (setq hit (assoc key seen))
              (progn
                (setq seen (subst (cons key (1+ (cdr hit))) hit seen))
                (setq issues
                      (cons (at-digital:--issue
                             "DUPLICATE-BLOCK" blk ins
                             (strcat "重复插入块：" blk " @ "
                                     (vl-princ-to-string pt)))
                            issues)))
              (setq seen (cons (cons key 1) seen))))))
  (reverse issues))

(princ)
