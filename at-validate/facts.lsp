;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-validate/facts.lsp — 语义事实复核清单（DV-P0-5）
;; 兼容 at-digital semantics 与 atlisp.drawing-facts.v1 顶层 rooms/doors/
;; windows/grids/review_items 字段，只做只读一致性复核，不修改图纸。
;; 入口：at-validate:ai-review-facts (facts opts)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ---------- 通用读取辅助（字符串键/符号键、顶层/semantics 嵌套均兼容） ----------

(defun at-validate:--fact-get (alist key default / hit k kname)
  "读取 alist 字段；键支持字符串或符号且大小写不敏感，未找到返回 default。"
  "任意值"
  "(at-validate:--fact-get '((\"name\" . \"R1\")) \"name\" nil)"
  (setq hit nil)
  (if (listp alist)
      (foreach p alist
        (if (and (null hit) (consp p))
            (progn
              (setq k (car p)
                    kname (cond ((stringp k) k)
                                ((= 'SYM (type k)) (vl-symbol-name k))
                                (t "")))
              (if (= (strcase kname) (strcase key))
                  (setq hit p))))))
  (if hit (cdr hit) default))

(defun at-validate:--fact-coll (facts name / sem v)
  "读取语义集合：优先 facts.semantics.<name>，其次顶层 <name>。"
  "list 或 nil"
  "(at-validate:--fact-coll '((\"rooms\" . nil)) \"rooms\")"
  (setq sem (at-validate:--fact-get facts "semantics" nil))
  (setq v (if (listp sem) (at-validate:--fact-get sem name nil) nil))
  (if (null v)
      (setq v (at-validate:--fact-get facts name nil)))
  (if (listp v) v nil))

(defun at-validate:--fact-text (v)
  "把字段值转成去除首尾空白的字符串；nil/其他类型返回空串。"
  "字符串"
  "(at-validate:--fact-text \"  R1 \") => \"R1\""
  (cond
    ((stringp v) (vl-string-trim " \t\r\n" v))
    ((numberp v) (vl-princ-to-string v))
    (t "")))

(defun at-validate:--fact-conf (item / c)
  "读取对象 confidence；非数值返回 nil。"
  "数值或 nil"
  "(at-validate:--fact-conf '((\"confidence\" . 0.8)))"
  (setq c (at-validate:--fact-get item "confidence" nil))
  (if (and (numberp c) (>= c 0.0) (<= c 1.0)) c nil))

(defun at-validate:--fact-path (coll idx)
  "生成集合对象路径，如 rooms[0]。"
  "字符串"
  "(at-validate:--fact-path \"rooms\" 0) => \"rooms[0]\""
  (strcat coll "[" (itoa idx) "]"))

(defun at-validate:--fact-ev (path item / ev h sh)
  "构造标准 evidence 基础项（path/handle/source_handles）。"
  "alist"
  "(at-validate:--fact-ev \"rooms[0]\" '((\"handle\" . \"A1\")))"
  (setq ev (list (cons "path" path)))
  (setq h (at-validate:--fact-get item "handle" nil))
  (if (stringp h)
      (if (/= (at-validate:--fact-text h) "")
          (setq ev (append ev (list (cons "handle" h))))))
  (setq sh (at-validate:--fact-get item "source_handles" nil))
  (if (listp sh)
      (setq ev (append ev (list (cons "source_handles" sh)))))
  ev)

(defun at-validate:--fact-ev-add (ev key val)
  "向 evidence alist 追加字段，返回新 alist。"
  "alist"
  "(at-validate:--fact-ev-add '((\"path\" . \"rooms[0]\")) \"name\" \"A\")"
  (append ev (list (cons key val))))

(defun at-validate:--fact-issue (rule severity message evidence confidence suggestion)
  "构造标准问题项 alist（rule_id/severity/message/evidence/confidence/suggestion）。"
  "alist"
  "(at-validate:--fact-issue \"FACT-X\" \"warning\" \"msg\" nil 1.0 \"fix\")"
  (list (cons "rule_id" rule)
        (cons "severity" severity)
        (cons "message" message)
        (cons "evidence" evidence)
        (cons "confidence" confidence)
        (cons "suggestion" suggestion)))

(defun at-validate:--fact-ambiguous-source-p (src / s)
  "判断 width_source 是否来自含混/推测来源。"
  "T 或 nil"
  "(at-validate:--fact-ambiguous-source-p \"block_name\") => T"
  (if (/= src "")
      (progn
        (setq s (strcase src))
        (if (or (member s '("BLOCK_NAME" "BLOCK-NAME" "NAME" "GUESS"
                            "GUESSED" "INFERRED" "HEURISTIC" "AMBIGUOUS"
                            "UNKNOWN"))
                (vl-string-search "AMBIG" s)
                (vl-string-search "GUESS" s)
                (vl-string-search "INFER" s))
            T nil))
      nil))

;; ---------- 规则：rooms ----------

(defun at-validate:--fact-room-issues (rooms / issues names seen i rm path nm hit ev)
  "复核 rooms：空房名与重复房名；返回 (issues . non-empty-room-names)。"
  "cons"
  "(at-validate:--fact-room-issues nil)"
  (setq issues nil names nil seen nil i 0)
  (foreach rm rooms
    (setq path (at-validate:--fact-path "rooms" i)
          nm (at-validate:--fact-text (at-validate:--fact-get rm "name" nil)))
    (if (= nm "")
        (progn
          (setq ev (at-validate:--fact-ev-add
                    (at-validate:--fact-ev path rm) "name" ""))
          (setq issues
                (cons (at-validate:--fact-issue
                       "FACT-ROOM-NAME-EMPTY" "warning"
                       (strcat "房间名称为空（" path "）")
                       ev 1.0 "补充房间名称或确认该房间是否为误识别")
                      issues)))
        (progn
          (setq names (cons nm names))
          (setq hit (assoc nm seen))
          (if hit
              (progn
                (setq ev (at-validate:--fact-ev-add
                          (at-validate:--fact-ev path rm) "name" nm))
                (setq ev (at-validate:--fact-ev-add
                          ev "first_index" (cdr hit)))
                (setq ev (at-validate:--fact-ev-add
                          ev "first_path"
                          (at-validate:--fact-path "rooms" (cdr hit))))
                (setq issues
                      (cons (at-validate:--fact-issue
                             "FACT-ROOM-NAME-DUPLICATE" "warning"
                             (strcat "房间名称重复：" nm "（首次出现于 rooms["
                                     (itoa (cdr hit)) "]）")
                             ev 1.0 "核对重复房间名称，必要时改用唯一名称或编号")
                            issues)))
              (setq seen (cons (cons nm i) seen)))))
    (setq i (1+ i)))
  (cons (reverse issues) (reverse names)))

;; ---------- 规则：doors / windows ----------

(defun at-validate:--fact-opening-issues (kind items room-names
                                          / issues i it path label prefix
                                          hname room w num w-ok src ev conf)
  "复核 doors/windows：未关联房间、关联未知房间、宽度缺失或含混来源。"
  "issues 列表"
  "(at-validate:--fact-opening-issues \"door\" nil nil)"
  (setq issues nil i 0)
  (if (= kind "door")
      (setq label "门" prefix "FACT-DOOR")
      (setq label "窗" prefix "FACT-WINDOW"))
  (foreach it items
    (setq path (at-validate:--fact-path (if (= kind "door") "doors" "windows") i))
    (setq hname (at-validate:--fact-text (at-validate:--fact-get it "handle" nil)))
    (if (= hname "")
        (setq hname (at-validate:--fact-text (at-validate:--fact-get it "type" nil))))
    (setq room (at-validate:--fact-text (at-validate:--fact-get it "room" nil)))
    (setq conf (at-validate:--fact-conf it))
    ;; 未关联房间 / 关联不存在的房间
    (cond
      ((= room "")
       (setq ev (at-validate:--fact-ev-add
                 (at-validate:--fact-ev path it) "room" nil))
       (setq issues
             (cons (at-validate:--fact-issue
                    (strcat prefix "-ROOM-MISSING") "warning"
                    (strcat label "未关联房间（" path
                            (if (/= hname "") (strcat "，对象 " hname) "") "）")
                    ev (if conf conf 1.0) "补充所属房间关联后再复核")
                   issues)))
      ((not (member room room-names))
       (setq ev (at-validate:--fact-ev-add
                 (at-validate:--fact-ev path it) "room" room))
       (setq issues
             (cons (at-validate:--fact-issue
                    (strcat prefix "-ROOM-UNKNOWN") "warning"
                    (strcat label "关联的房间不存在：" room "（" path "）")
                    ev (if conf conf 1.0) "核对所属房间名称或房间识别结果")
                   issues))))
    ;; 宽度缺失 / 来自含混来源
    (setq w (at-validate:--fact-get it "width" nil)
          w-ok nil
          num nil)
    (cond
      ((and (numberp w) (> w 0.0)) (setq w-ok T num w))
      ((stringp w)
       (if (/= (at-validate:--fact-text w) "")
           (progn
             (setq num (atof w))
             (if (and (numberp num) (> num 0.0)) (setq w-ok T))))))
    (if (not w-ok)
        (progn
          (setq ev (at-validate:--fact-ev-add
                    (at-validate:--fact-ev path it) "width" w))
          (setq issues
                (cons (at-validate:--fact-issue
                       (strcat prefix "-WIDTH-MISSING") "warning"
                       (strcat label "宽度缺失或非法（" path "）")
                       ev (if conf conf 1.0) "补充门窗宽度或明确尺寸来源")
                      issues)))
        (progn
          (setq src (at-validate:--fact-text
                     (at-validate:--fact-get it "width_source" nil)))
          (if (at-validate:--fact-ambiguous-source-p src)
              (progn
                (setq ev (at-validate:--fact-ev-add
                          (at-validate:--fact-ev path it) "width" num))
                (setq ev (at-validate:--fact-ev-add ev "width_source" src))
                (setq issues
                      (cons (at-validate:--fact-issue
                             (strcat prefix "-WIDTH-AMBIGUOUS") "warning"
                             (strcat label "宽度来自含混来源 " src "（" path "）")
                             ev (if conf conf 1.0)
                             "核对块名/属性中的宽度，必要时改由属性或标注确认")
                            issues))))))
    (setq i (1+ i)))
  (reverse issues))

;; ---------- 规则：grids ----------

(defun at-validate:--fact-grid-issues (grids / issues seen i gr path nm hit ev)
  "复核 grids：轴号缺失与重复。"
  "issues 列表"
  "(at-validate:--fact-grid-issues nil)"
  (setq issues nil seen nil i 0)
  (foreach gr grids
    (setq path (at-validate:--fact-path "grids" i)
          nm (at-validate:--fact-text (at-validate:--fact-get gr "name" nil)))
    (if (= nm "")
        (progn
          (setq ev (at-validate:--fact-ev-add
                    (at-validate:--fact-ev path gr) "name" ""))
          (setq issues
                (cons (at-validate:--fact-issue
                       "FACT-GRID-NAME-MISSING" "warning"
                       (strcat "轴网缺少轴号（" path "）")
                       ev 1.0 "补充轴号文字或人工确认该轴网对象")
                      issues)))
        (progn
          (setq hit (assoc nm seen))
          (if hit
              (progn
                (setq ev (at-validate:--fact-ev-add
                          (at-validate:--fact-ev path gr) "name" nm))
                (setq ev (at-validate:--fact-ev-add
                          ev "first_index" (cdr hit)))
                (setq ev (at-validate:--fact-ev-add
                          ev "first_path"
                          (at-validate:--fact-path "grids" (cdr hit))))
                (setq issues
                      (cons (at-validate:--fact-issue
                             "FACT-GRID-NAME-DUPLICATE" "warning"
                             (strcat "轴网轴号重复：" nm "（首次出现于 grids["
                                     (itoa (cdr hit)) "]）")
                             ev 1.0 "核对重复轴号，区分不同方向轴线或修正轴号")
                            issues)))
              (setq seen (cons (cons nm i) seen)))))
    (setq i (1+ i)))
  (reverse issues))

;; ---------- 规则：confidence 阈值 ----------

(defun at-validate:--fact-conf-issues (coll items threshold
                                       / issues i it path conf ev)
  "复核集合内 confidence 低于阈值的对象。"
  "issues 列表"
  "(at-validate:--fact-conf-issues \"rooms\" nil 0.7)"
  (setq issues nil i 0)
  (foreach it items
    (setq conf (at-validate:--fact-conf it))
    (if (and conf (< conf threshold))
        (progn
          (setq path (at-validate:--fact-path coll i)
                ev (at-validate:--fact-ev-add
                    (at-validate:--fact-ev path it) "collection" coll))
          (setq ev (at-validate:--fact-ev-add ev "confidence" conf))
          (setq ev (at-validate:--fact-ev-add ev "threshold" threshold))
          (setq issues
                (cons (at-validate:--fact-issue
                       "FACT-CONFIDENCE-LOW" "warning"
                       (strcat coll " 对象置信度 "
                               (vl-princ-to-string conf)
                               " 低于阈值 "
                               (vl-princ-to-string threshold)
                               "（" path "）")
                       ev conf "人工复核该对象并补充证据后再采用")
                      issues))))
    (setq i (1+ i)))
  (reverse issues))

;; ---------- 规则：review_items 转标准问题项 ----------

(defun at-validate:--fact-review-issues (items
                                         / issues i it path kind handle reason
                                         conf sugg ev msg)
  "把 facts.review_items 转为标准 issues 问题项。"
  "issues 列表"
  "(at-validate:--fact-review-issues nil)"
  (setq issues nil i 0)
  (foreach it items
    (if (listp it)
        (progn
          (setq path (at-validate:--fact-text
                      (at-validate:--fact-get it "path" nil)))
          (if (= path "")
              (setq path (at-validate:--fact-path "review_items" i)))
          (setq kind (at-validate:--fact-text
                      (at-validate:--fact-get it "kind" nil)))
          (setq handle (at-validate:--fact-text
                        (at-validate:--fact-get it "handle" nil)))
          (setq reason (at-validate:--fact-text
                        (at-validate:--fact-get it "reason" nil)))
          (setq conf (at-validate:--fact-conf it))
          (if (null conf) (setq conf 0.5))
          (setq sugg (at-validate:--fact-text
                      (at-validate:--fact-get it "suggestion" nil)))
          (if (= sugg "") (setq sugg "人工复核该识别结果并补充证据"))
          (setq ev (at-validate:--fact-ev path it))
          (if (/= kind "") (setq ev (at-validate:--fact-ev-add ev "kind" kind)))
          (if (/= reason "") (setq ev (at-validate:--fact-ev-add ev "reason" reason)))
          (if (and (/= handle "")
                   (null (at-validate:--fact-get ev "handle" nil)))
              (setq ev (at-validate:--fact-ev-add ev "handle" handle)))
          (setq msg (strcat "待人工复核"
                            (if (/= kind "") (strcat "（" kind "）") "")
                            (if (/= reason "") (strcat "：" reason) "")
                            (if (/= path "") (strcat " " path) "")))
          (setq issues
                (cons (at-validate:--fact-issue
                       "FACT-REVIEW-ITEM" "warning" msg ev conf sugg)
                      issues)))
        (setq i (1+ i)))
    (setq i (1+ i)))
  (reverse issues))

;; ---------- 可选：合并 ai-governance-check 违规行 ----------

(defun at-validate:--fact-gov-issues (rows / issues row code handle layer val exp note rule ev msg)
  "把 ai-governance-check 的 violations 行转为标准 issues。"
  "issues 列表"
  "(at-validate:--fact-gov-issues nil)"
  (setq issues nil)
  (foreach row rows
    (if (listp row)
        (progn
          (setq code (at-validate:--fact-text
                      (at-validate:--fact-get row "code" nil)))
          (if (= code "") (setq code "GOV-UNKNOWN"))
          (setq handle (at-validate:--fact-text
                        (at-validate:--fact-get row "handle" nil)))
          (setq layer (at-validate:--fact-text
                       (at-validate:--fact-get row "layer" nil)))
          (setq val (at-validate:--fact-get row "value" nil))
          (setq exp (at-validate:--fact-get row "expected" nil))
          (setq note (at-validate:--fact-text
                      (at-validate:--fact-get row "note" nil)))
          (setq rule (at-validate:--fact-get row "rule" nil))
          (setq ev (list (cons "handle" handle)
                         (cons "layer" layer)
                         (cons "value" val)
                         (cons "expected" exp)))
          (if rule (setq ev (append ev (list (cons "rule" rule)))))
          (setq msg (strcat "治理检查 " code
                            (if (/= note "") (strcat "：" note) "")
                            (if (/= handle "") (strcat " [" handle "]") "")))
          (setq issues
                (cons (at-validate:--fact-issue
                       code "warning" msg ev 1.0 "按治理规则修正后重新检查")
                      issues)))))
  (reverse issues))

;; ---------- 汇总计数 ----------

(defun at-validate:--fact-bump-pair (tbl key / hit)
  "alist 计数 +1（字符串键）。"
  "alist"
  "(at-validate:--fact-bump-pair nil \"FACT-X\")"
  (if (setq hit (assoc key tbl))
      (subst (cons key (1+ (cdr hit))) hit tbl)
      (cons (cons key 1) tbl)))

;; ---------- 主入口 ----------

(defun at-validate:ai-review-facts (facts opts
                                    / threshold rooms doors windows grids
                                    reviews room-res room-issues room-names
                                    issues all-issues
                                    by-sev by-rule sev-hit rule-hit
                                    gov gov-opts gov-issues skipped merge
                                    counts total)
  "AI 入口：对语义事实做一致性复核，返回结构化 issues 与 summary（只读、不弹框）。
   facts: 语义事实 alist，兼容 at-digital semantics（顶层或 semantics 子对象）与
          atlisp.drawing-facts.v1 顶层 rooms/doors/windows/grids/review_items 字段；
          键可用字符串或符号，集合元素为字符串键 alist。
   opts: 可选 alist（或直接传数值作为置信度阈值），字符串键：
         threshold（默认 0.7，低于该值的 confidence 记入问题）、
         include-governance（非 nil 时合并 ai-governance-check 违规行）、
         governance-opts（透传给 ai-governance-check 的 opts）。
   复核规则：房间空名/重名；门窗未关联房间/关联未知房间/宽度缺失或含混来源；
   轴网缺号/重号；confidence 低于阈值；review_items 转标准问题项。
   每条 issue 含 rule_id/severity/message/evidence/confidence/suggestion；
   summary 含 total/issue_count/by_severity/by_rule/threshold/counts。
   失败（facts 为空或非 alist）返回 nil。"
  "alist 或 nil"
  "(at-validate:ai-review-facts '((\"rooms\" . ((\"name\" . \"办公室\") (\"name\" . \"办公室\"))) (\"doors\" . ((\"room\" . \"\") (\"width\" . nil)))) nil)"
  (if (or (null facts) (not (listp facts)))
      (progn
        (princ "\nat-validate:ai-review-facts: 语义事实 alist 为空或无效。")
        nil)
      (progn
        ;; 解析阈值（opts 可直接为数值）
        (setq threshold 0.7)
        (cond
          ((numberp opts) (setq threshold opts))
          ((listp opts)
           (setq threshold (at-validate:--fact-get opts "threshold" 0.7))))
        (if (stringp threshold)
            (setq threshold (atof threshold)))
        (if (or (not (numberp threshold)) (<= threshold 0.0) (> threshold 1.0))
            (setq threshold 0.7))
        ;; 读取集合
        (setq rooms (at-validate:--fact-coll facts "rooms")
              doors (at-validate:--fact-coll facts "doors")
              windows (at-validate:--fact-coll facts "windows")
              grids (at-validate:--fact-coll facts "grids")
              reviews (at-validate:--fact-coll facts "review_items"))
        ;; 各规则
        (setq room-res (at-validate:--fact-room-issues rooms)
              room-issues (car room-res)
              room-names (cdr room-res))
        (setq issues (append room-issues
                             (at-validate:--fact-opening-issues
                              "door" doors room-names)
                             (at-validate:--fact-opening-issues
                              "window" windows room-names)
                             (at-validate:--fact-grid-issues grids)
                             (at-validate:--fact-conf-issues
                              "rooms" rooms threshold)
                             (at-validate:--fact-conf-issues
                              "doors" doors threshold)
                             (at-validate:--fact-conf-issues
                              "windows" windows threshold)
                             (at-validate:--fact-conf-issues
                              "grids" grids threshold)
                             (at-validate:--fact-review-issues reviews)))
        ;; 可选合并治理检查（不改变 ai-governance-check 旧行为）
        (setq merge nil gov nil gov-opts nil gov-issues nil skipped nil)
        (if (listp opts)
            (if (or (at-validate:--fact-get opts "include-governance" nil)
                    (at-validate:--fact-get opts "governance" nil))
                (setq merge T)))
        (if merge
            (progn
              (setq gov-opts (at-validate:--fact-get opts "governance-opts" nil))
              (if at-validate:ai-governance-check
                  (progn
                    (setq gov (vl-catch-all-apply
                               'at-validate:ai-governance-check (list gov-opts)))
                    (if (or (vl-catch-all-error-p gov) (null gov))
                        (setq skipped
                              (list (list (cons "capability" "governance")
                                          (cons "reason" "at-validate:ai-governance-check failed")))
                              gov nil)
                        (setq gov-issues
                              (at-validate:--fact-gov-issues
                               (at-validate:--fact-get gov "violations" nil)))))
                  (setq skipped
                        (list (list (cons "capability" "governance")
                                    (cons "reason" "at-validate:ai-governance-check not loaded"))))))
            (setq gov nil gov-issues nil))
        (setq all-issues (append issues gov-issues))
        ;; 汇总
        (setq total (length all-issues)
              by-sev nil
              by-rule nil)
        (foreach it all-issues
          (setq sev-hit (at-validate:--fact-get it "severity" "warning")
                rule-hit (at-validate:--fact-get it "rule_id" "UNKNOWN"))
          (setq by-sev (at-validate:--fact-bump-pair by-sev sev-hit))
          (setq by-rule (at-validate:--fact-bump-pair by-rule rule-hit)))
        (setq counts
              (list (cons "rooms" (length rooms))
                    (cons "doors" (length doors))
                    (cons "windows" (length windows))
                    (cons "grids" (length grids))
                    (cons "review_items" (length reviews))))
        (list (cons "schema" "atlisp.facts-review.v1")
              (cons "issues" all-issues)
              (cons "summary"
                    (list (cons "total" total)
                          (cons "issue_count" total)
                          (cons "threshold" threshold)
                          (cons "by_severity"
                                (mapcar '(lambda (p)
                                           (list (cons "severity" (car p))
                                                 (cons "count" (cdr p))))
                                        (reverse by-sev)))
                          (cons "by_rule"
                                (mapcar '(lambda (p)
                                           (list (cons "rule_id" (car p))
                                                 (cons "count" (cdr p))))
                                        (reverse by-rule)))
                          (cons "counts" counts)
                          (cons "governance_merged" (if merge T nil))
                          (cons "governance_issue_count" (length gov-issues))))
              (cons "governance" gov)
              (cons "skipped" (reverse skipped))))))

(princ)
