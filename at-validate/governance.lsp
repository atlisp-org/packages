;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-validate/governance.lsp — 图纸治理规则包与统一检查报告
;; 新规则类型：layer-pattern / block-library / dim-style / title-version / entity-in-layer
;; 入口：at-validate:ai-governance-check / ai-governance-json / ai-governance-sheet
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@validate:governance-rules-file ""
                 "图纸治理规则文件(.lsp，末表达式返回规则表)；空=内置示例")
(@:define-config '@validate:governance-report-file ""
                 "图纸治理检查报告输出路径(.json)；空=交互时不写文件")
(@:define-config '@validate:governance-weight-default 1
                 "治理规则默认违规权重（每条扣分）")

(@:add-menu "图审引导" "图纸治理检查" "(at-validate:governance-check)")
(@:add-menu "图审引导" "治理检查出图" "(at-validate:governance-sheet)")

;; ---------- 通用辅助 ----------

(defun at-validate:--gov-opt (opts key default / p)
  "读取治理检查 opts 字符串键；未提供返回 default。"
  "任意值"
  "(at-validate:--gov-opt '((\"ss\" . nil)) \"ss\" nil)"
  (setq p (if (listp opts) (assoc key opts) nil))
  (if p (cdr p) default))

(defun at-validate:--gov-pad2 (n)
  "两位数补零。"
  "字符串"
  "(at-validate:--gov-pad2 3) => \"03\""
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun at-validate:--gov-ts (/ c d tm)
  "本地时间 ISO 8601 字符串。"
  "字符串"
  "(at-validate:--gov-ts)"
  (setq c (getvar "CDATE")
        d (fix c)
        tm (fix (* (- c d) 1000000)))
  (strcat (itoa (/ d 10000)) "-"
          (at-validate:--gov-pad2 (rem (/ d 100) 100)) "-"
          (at-validate:--gov-pad2 (rem d 100)) "T"
          (at-validate:--gov-pad2 (/ tm 10000)) ":"
          (at-validate:--gov-pad2 (rem (/ tm 100) 100)) ":"
          (at-validate:--gov-pad2 (rem tm 100))))

(defun at-validate:--gov-date-ok-p (val / s n i c ok)
  "判断图签日期是否为 YYYYMMDD 或 YYYY-MM-DD（仅格式，不校验闰年）。"
  "T 或 nil"
  "(at-validate:--gov-date-ok-p \"2026-12-25\") => T"
  (setq s (if (stringp val) (vl-string-trim " \t" val) "")
        n (strlen s)
        ok (if (or (= n 8) (= n 10)) T nil)
        i 1)
  (while (and ok (<= i n))
    (setq c (ascii (substr s i 1)))
    (cond
      ((and (= n 10) (or (= i 5) (= i 8)))
       (if (/= c 45) (setq ok nil)))
      ((not (and (>= c 48) (<= c 57))) (setq ok nil)))
    (setq i (1+ i)))
  (if ok T nil))

(defun at-validate:--gov-vrow (ri code ename val exp / d)
  "构造治理检查违规行（内部格式与 check-rules 一致）。"
  "list"
  "(at-validate:--gov-vrow 1 \"GOV-LAYER-NAME\" nil \"墙\" \"A-*\")"
  (list ri code ename val exp))

;; ---------- 新规则检查（由 check-rules 分发调用） ----------

(defun at-validate:check-governance-rule (r ri ents / rtype res pats req p
                                          allow use-lib amap e typ nm row
                                          styles scale cur style atts tags found
                                          tag val vtag dtag vchars)
  "检查单条治理规则，返回违规表 ((规则序号 代码 ename 值 期望) ...)。"
  "违规表或 nil"
  "(at-validate:check-governance-rule r 1 ents)"
  (setq rtype (at-validate:rule-value r "type" "")
        res nil)
  (cond
    ;; 图层命名/必需图层
    ((= rtype "layer-pattern")
     (setq pats (at-validate:rule-value r "patterns" nil)
           req (at-validate:rule-value r "required" nil))
     (if pats
         (progn
           (setq row (tblnext "LAYER" T))
           (while row
             (setq nm (cdr (assoc 2 row)))
             (if (and nm (/= nm "")
                      (not (at-validate:any-pat-match nm pats)))
                 (setq res (cons (at-validate:--gov-vrow
                                  ri "GOV-LAYER-NAME" nil nm (car pats))
                                 res)))
             (setq row (tblnext "LAYER")))))
     (foreach p req
       (if (not (at-validate:layer-exists-p p))
           (setq res (cons (at-validate:--gov-vrow
                            ri "GOV-LAYER-MISSING" nil p p)
                           res)))))
    ;; 块名/图库允许清单
    ((= rtype "block-library")
     (setq pats (at-validate:rule-value r "patterns" '("*"))
           allow (at-validate:rule-value r "allow" nil)
           use-lib (at-validate:rule-value r "use-library" nil)
           amap nil)
     (if (and use-lib at-library:ai-audit-drawing)
         (progn
           (setq row (vl-catch-all-apply 'at-library:ai-audit-drawing nil))
           (if (and row (not (vl-catch-all-error-p row)))
               (foreach it (cdr (assoc "items" row))
                 (if (member (cdr (assoc "status" it))
                             '("standard-candidate" "library"))
                     (setq amap (cons (cdr (assoc "name" it)) amap)))))))
     (foreach e ents
       (setq typ (entity:getdxf e 0))
       (if (= typ "INSERT")
           (progn
             (setq nm (entity:getdxf e 2))
             (if (and nm (at-validate:any-pat-match nm pats))
                 (if (not (or (and allow (at-validate:any-pat-match nm allow))
                              (member nm amap)))
                     (setq res (cons (at-validate:--gov-vrow
                                      ri "GOV-BLOCK-UNKNOWN" e nm
                                      (if allow (car allow) "图库/标准节点"))
                                     res))))))))
    ;; 标注样式 + 全局比例
    ((= rtype "dim-style")
     (setq styles (at-validate:rule-value r "styles" nil)
           scale (at-validate:rule-value r "scale" nil))
     (if styles
         (foreach e ents
           (if (= "DIMENSION" (entity:getdxf e 0))
               (progn
                 (setq style (entity:getdxf e 3))
                 (if (or (null style) (= style "")) (setq style "Standard"))
                 (if (not (at-validate:any-pat-match style styles))
                     (setq res (cons (at-validate:--gov-vrow
                                      ri "GOV-DIM-STYLE" e style (car styles))
                                     res)))))))
     (if (and (numberp scale) (> scale 0.0))
         (progn
           (setq cur (getvar "DIMSCALE"))
           (if (and (numberp cur) (not (equal cur scale 1e-6)))
               (setq res (cons (at-validate:--gov-vrow
                                ri "GOV-DIM-SCALE" nil (rtos cur 2 4) scale)
                               res))))))
    ;; 图签必填/版次/日期
    ((= rtype "title-version")
     (setq pats (at-validate:rule-value r "patterns" '("*图框*" "TK-*"))
           tags (at-validate:rule-value r "required" nil)
           vtag (at-validate:rule-value r "version-tag" "版次")
           dtag (at-validate:rule-value r "date-tag" "日期")
           vchars (at-validate:rule-value
                   r "version-chars"
                   "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_.")
           found nil)
     (foreach e ents
       (if (and (= "INSERT" (entity:getdxf e 0))
                (at-validate:any-pat-match (entity:getdxf e 2) pats))
           (progn
             (setq found T
                   atts (at-validate:attribs e))
             (foreach tag tags
               (setq val (cdr (assoc tag atts)))
               (if (or (null val) (= val ""))
                   (setq res (cons (at-validate:--gov-vrow
                                    ri "GOV-TITLE-MISSING" e tag "非空")
                                   res))))
             (setq val (cdr (assoc vtag atts)))
             (if (and (stringp val) (> (strlen val) 0)
                      (not (at-validate:chars-ok val vchars)))
                 (setq res (cons (at-validate:--gov-vrow
                                  ri "GOV-TITLE-VERSION" e val vchars)
                                 res)))
             (setq val (cdr (assoc dtag atts)))
             (if (and (stringp val) (> (strlen val) 0)
                      (not (at-validate:--gov-date-ok-p val)))
                 (setq res (cons (at-validate:--gov-vrow
                                  ri "GOV-TITLE-DATE" e val "YYYYMMDD/YYYY-MM-DD")
                                 res))))))
     (if (null found)
         (setq res (cons (at-validate:--gov-vrow
                          ri "GOV-TITLE-MISSING" nil "未找到图框"
                          (if (car pats) (car pats) "*图框*"))
                         res))))
    ;; 实体必须在指定图层
    ((= rtype "entity-in-layer")
     (setq typ (at-validate:rule-value r "types" nil)
           pats (at-validate:rule-value r "layers" nil))
     (if pats
         (foreach e ents
           (setq nm (entity:getdxf e 0))
           (if (or (null typ) (member nm typ))
               (if (not (at-validate:any-pat-match (entity:getdxf e 8) pats))
                   (setq res (cons (at-validate:--gov-vrow
                                    ri "GOV-ENTITY-LAYER" e
                                    (entity:getdxf e 8) (car pats))
                                   res))))))))
  (reverse res))

;; ---------- 默认规则/加载 ----------

(defun at-validate:governance-default-rules ()
  "内置图纸治理示例规则（示例值，不冒充规范强条）。"
  "规则表"
  "(at-validate:governance-default-rules)"
  (list '(("type" . "layer-pattern") ("patterns" . ("0" "A-*" "DIM-*" "TEXT-*" "*")) ("required" . ("0")))
        '(("type" . "block-library") ("patterns" . ("*")) ("allow" . ("*")) ("use-library" . nil))
        '(("type" . "dim-style") ("styles" . ("Standard" "DIM-*")))
        '(("type" . "title-version")
          ("patterns" . ("*图框*" "TK-*"))
          ("required" . ("工程名称" "图号" "版次" "日期"))
          ("version-chars" . "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_.")
          ("date-min" . 8) ("date-max" . 10))
        '(("type" . "entity-in-layer") ("types" . ("TEXT" "MTEXT")) ("layers" . ("*")))))

(defun at-validate:governance-rules-load (file / res)
  "加载治理规则表；参数 nil/空时读配置，配置空用内置示例。"
  "规则表或 nil"
  "(at-validate:governance-rules-load nil)"
  (if (and (stringp file) (= file "")) (setq file nil))
  (if (null file) (setq file (@:get-config '@validate:governance-rules-file)))
  (cond
    ((or (null file) (= file ""))
     (at-validate:governance-default-rules))
    ((null (findfile file))
     (princ (strcat "\nat-validate: 治理规则文件不存在 " file "，改用内置示例。"))
     (at-validate:governance-default-rules))
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (and (not (vl-catch-all-error-p res)) (listp res))
         res
         (progn
           (princ (strcat "\nat-validate: 治理规则文件无效 " file "，改用内置示例。"))
           (at-validate:governance-default-rules))))))

;; ---------- JSON 编码（内置，不依赖 json:encode） ----------

(defun at-validate:--gov-json-esc (s / out i n ch c)
  "JSON 字符串转义（含引号）。"
  "字符串"
  "(at-validate:--gov-json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out
                      (cond ((= c 34) "\\\"")
                            ((= c 92) "\\\\")
                            ((= c 10) "\\n")
                            ((= c 13) "\\r")
                            ((= c 9) "\\t")
                            (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-validate:--gov-json-alist-p (v / ok p)
  "字符串键 alist 判断（对象/数组）。"
  "T 或 nil"
  "(at-validate:--gov-json-alist-p '((\"a\" . 1)))"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (progn
        (setq ok T)
        (foreach p v
          (if (not (and (vl-consp p) (stringp (car p)))) (setq ok nil)))))
  ok)

(defun at-validate:--gov-json-encode (v / out)
  "极简 JSON 编码。"
  "字符串"
  "(at-validate:--gov-json-encode '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= 'str (type v)) (at-validate:--gov-json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= 'sym (type v)) (at-validate:--gov-json-esc (vl-symbol-name v)))
    ((listp v)
     (if (at-validate:--gov-json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-validate:--gov-json-esc (car p)) ":"
                               (at-validate:--gov-json-encode (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-validate:--gov-json-encode x))))
           (strcat "[" out "]"))))
    (t "null")))

;; ---------- 汇总入口 ----------

(defun at-validate:--gov-violation-rows (viols rules / rows v ri r d row val)
  "把内部违规表转为字符串键行（含规则/类型/句柄/图层/实测/期望）。"
  "alist 列表"
  "(at-validate:--gov-violation-rows nil nil)"
  (setq rows nil)
  (foreach v viols
    (setq ri (nth 0 v)
          r (if (and rules (>= ri 1) (<= ri (length rules)))
                (nth (1- ri) rules)
                nil)
          d (if (and (nth 2 v) (eq 'ename (type (nth 2 v))))
                (entget (nth 2 v))
                nil))
    (setq row (list (cons "index" ri)
                    (cons "rule" (at-validate:rule-value r "type" ""))
                    (cons "code" (nth 1 v))
                    (cons "entity" (if d (cdr (assoc 0 d)) ""))
                    (cons "handle" (if d (cdr (assoc 5 d)) ""))
                    (cons "layer" (if d (cdr (assoc 8 d)) ""))
                    (cons "value" (at-validate:fmt (nth 3 v)))
                    (cons "expected" (at-validate:fmt (nth 4 v)))
                    (cons "note" (at-validate:rule-note (nth 1 v)))))
    (setq rows (cons row rows)))
  (reverse rows))

(defun at-validate:--gov-add-count (tbl key / hit)
  "alist 计数 +1，返回新表。"
  "alist"
  "(at-validate:--gov-add-count nil \"A\")"
  (if (setq hit (assoc key tbl))
      (subst (cons key (1+ (cdr hit))) hit tbl)
      (cons (cons key 1) tbl)))

(defun at-validate:--gov-pick-rules (opts / rules profile)
  "解析规则来源：opts rules（规则表/路径）> opts profile（专业包）> 配置/默认。"
  "规则表"
  "(at-validate:--gov-pick-rules nil)"
  (setq rules (at-validate:--gov-opt opts "rules" nil)
        profile (at-validate:--gov-opt opts "profile" nil))
  (if (and (stringp rules) (/= rules ""))
      (setq rules (at-validate:governance-rules-load rules)))
  (if (and (null rules) profile)
      (setq rules (at-validate:governance-profile-rules profile)))
  (if (and (null rules) profile)
      (princ (strcat "\nat-validate: 未知治理规则包 " (vl-princ-to-string profile))))
  (if (null rules) (setq rules (at-validate:governance-rules-load nil)))
  rules)

(defun at-validate:ai-governance-check (opts / rules profile ss viols rows v ri r
                                        total byrule bycode score defw w
                                        proxy quality skipped res hit)
  "AI 入口：图纸治理规则检查（统一报告，兼容现有规则引擎）。
  opts 字符串键：rules（规则表/文件路径）、ss（选择集/nil=全图）、
  include-proxy（懒加载 at-proxy 风险诊断）、include-quality（懒加载 at-digital 质量）。
  return: alist（schema atlisp.governance.v1 / summary / violations / proxy / quality / skipped）。"
  "alist"
  "(at-validate:ai-governance-check nil)"
  (setq rules (at-validate:--gov-pick-rules opts)
        profile (at-validate:--gov-opt opts "profile" nil))
  (setq ss (at-validate:--gov-opt opts "ss" nil))
  (if (null ss) (setq ss (ssget "_X")))
  (setq viols (at-validate:check-rules rules ss)
        rows (at-validate:--gov-violation-rows viols rules)
        total (length viols)
        byrule nil
        bycode nil
        score 100.0
        defw (@:get-config '@validate:governance-weight-default))
  (if (or (null defw) (not (numberp defw)) (< defw 0)) (setq defw 1))
  (foreach v viols
    (setq ri (nth 0 v)
          r (if (and (>= ri 1) (<= ri (length rules))) (nth (1- ri) rules) nil)
          w (at-validate:rule-value r "weight" defw))
    (if (not (numberp w)) (setq w defw))
    (if (> w 0) (setq score (- score w)))
    (setq byrule (at-validate:--gov-add-count byrule ri)
          bycode (at-validate:--gov-add-count bycode (nth 1 v))))
  (if (< score 0) (setq score 0))
  (setq skipped nil proxy nil quality nil)
  (if (at-validate:--gov-opt opts "include-proxy" nil)
      (if at-proxy:ai-risk-report
          (progn
            (setq hit (vl-catch-all-apply 'at-proxy:ai-risk-report (list nil nil)))
            (if (or (vl-catch-all-error-p hit) (null hit))
                (setq skipped (cons (list (cons "capability" "proxy")
                                          (cons "reason" "at-proxy risk failed"))
                                    skipped))
                (setq proxy hit)))
          (setq skipped (cons (list (cons "capability" "proxy")
                                    (cons "reason" "at-proxy not loaded"))
                              skipped))))
  (if (at-validate:--gov-opt opts "include-quality" nil)
      (if at-digital:ai-quality-summary
          (progn
            (setq hit (vl-catch-all-apply 'at-digital:ai-quality-summary
                                          (list nil nil)))
            (if (or (vl-catch-all-error-p hit) (null hit))
                (setq skipped (cons (list (cons "capability" "quality")
                                          (cons "reason" "at-digital quality failed"))
                                    skipped))
                (setq quality hit)))
          (setq skipped (cons (list (cons "capability" "quality")
                                    (cons "reason" "at-digital not loaded"))
                              skipped))))
  (setq res
        (list (cons "schema" "atlisp.governance.v1")
              (cons "generated" (at-validate:--gov-ts))
              (cons "profile" (if profile profile "default"))
              (cons "summary"
                    (list (cons "total" total)
                          (cons "score" (fix score))
                          (cons "by_rule"
                                (mapcar '(lambda (p)
                                           (list (cons "rule" (car p))
                                                 (cons "type"
                                                       (at-validate:rule-value
                                                        (if (and (>= (car p) 1)
                                                                 (<= (car p) (length rules)))
                                                            (nth (1- (car p)) rules)
                                                            nil)
                                                        "type" ""))
                                                 (cons "count" (cdr p))))
                                        (reverse byrule)))
                          (cons "by_code"
                                (mapcar '(lambda (p)
                                           (list (cons "code" (car p))
                                                 (cons "count" (cdr p))))
                                        (reverse bycode)))))
              (cons "violations" rows)
              (cons "proxy" proxy)
              (cons "quality" quality)
              (cons "skipped" (reverse skipped))))
  res)

(defun at-validate:ai-governance-json (opts)
  "AI 入口：图纸治理检查并返回 JSON 字符串。"
  "字符串"
  "(at-validate:ai-governance-json nil)"
  (at-validate:--gov-json-encode (at-validate:ai-governance-check opts)))

(defun at-validate:ai-governance-sheet (opts pt pdf / rules profile ss viols rows sheet)
  "AI 入口：图纸治理检查并生成意见书（复用 report.lsp 表格/图框/PDF）。"
  "alist 或 nil"
  "(at-validate:ai-governance-sheet nil '(0 0 0) nil)"
  (setq rules (at-validate:--gov-pick-rules opts)
        profile (at-validate:--gov-opt opts "profile" nil))
  (setq ss (at-validate:--gov-opt opts "ss" nil))
  (if (null ss) (setq ss (ssget "_X")))
  (setq viols (at-validate:check-rules rules ss))
  (setq rows (at-validate:report-rows viols rules))
  (if (null (cdr rows))
      (progn (princ "\nat-validate: 治理检查未发现违规，未生成意见书。") nil)
      (progn
        (setq sheet (at-validate:ai-report-sheet rows
                                                 "图纸治理检查意见书"
                                                 (if pt pt '(0 0 0)) T))
        (if (and sheet pdf (stringp pdf) (/= pdf ""))
            (at-validate:report-plot sheet pdf))
        sheet)))

(defun at-validate:--gov-open-write (path / fp)
  "以 UTF-8 写打开文件；不支持编码参数时回退默认编码。"
  "文件对象或 nil"
  "(at-validate:--gov-open-write \"d:/out/gov.json\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-validate:governance-check (/ res i f)
  "交互命令：执行图纸治理检查，打印摘要，可选写 JSON 报告。"
  "alist 或 nil"
  "(at-validate:governance-check)"
  (setq res (at-validate:ai-governance-check nil))
  (princ (strcat "\n[图纸治理] 违规 " (itoa (cdr (assoc "total"
                                                         (cdr (assoc "summary" res)))))
                 " 条，评分 "
                 (itoa (cdr (assoc "score" (cdr (assoc "summary" res)))))))
  (foreach row (cdr (assoc "violations" res))
    (princ (strcat "\n  " (cdr (assoc "code" row)) " "
                   (cdr (assoc "note" row))
                   (if (/= "" (cdr (assoc "handle" row)))
                       (strcat " [" (cdr (assoc "handle" row)) "]") "")
                   " 值=" (cdr (assoc "value" row))
                   " 期望=" (cdr (assoc "expected" row)))))
  (setq f (@:get-config '@validate:governance-report-file))
  (if (and (stringp f) (/= f ""))
      (progn
        (setq i (at-validate:--gov-open-write f))
        (if i
            (progn (write-line (at-validate:ai-governance-json nil) i)
                   (close i)
                   (princ (strcat "\n治理报告已写入 " f))))))
  res)

(defun at-validate:governance-sheet (/ pt sheet pdf)
  "交互命令：图纸治理检查并生成意见书（可选 PDF）。"
  "alist 或 nil"
  "(at-validate:governance-sheet)"
  (setq pt (getpoint "\n图纸治理意见书插入点（图框左下角）: "))
  (if (null pt)
      (progn (princ "\nat-validate: 已取消。") nil)
      (progn
        (setq pdf (getstring T "\nPDF 输出路径（回车=不导出）: "))
        (if (= pdf "") (setq pdf nil))
        (setq sheet (at-validate:ai-governance-sheet nil pt pdf))
        (if sheet
            (princ (strcat "\nat-validate: 已生成治理意见书，表体 "
                           (itoa (length (cdr (assoc "table" sheet))))
                           " 个图元。")))
        sheet)))

(princ)
