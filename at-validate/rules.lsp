;;; ============================================================
;;; at-validate/rules.lsp — 规则驱动图审引擎（住建局职责 7/12）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R2.1
;;; 规则与代码分离：规则是 alist 表，可从 .lsp 文件加载，也可整表覆盖。
;;; 规则格式（字符串键与点对，除 "type" 外均可省略）：
;;;   (("type" . "text-height") ("min" . 2.5) ("max" . 0.0) ("layers" . ("A-*")))
;;;   (("type" . "layer-whitelist") ("layers" . ("0" "A-*" "DIM-*")))
;;;   (("type" . "lineweight") ("value" . 0.25))
;;;   (("type" . "required-layers") ("layers" . ("A-WALL" "A-WINDOW")))
;;;   (("type" . "block-name") ("mode" . "deny") ("patterns" . ("*禁用*")))
;;;   (("type" . "forbidden-text") ("words" . ("待定" "待补充")))
;;;   (("type" . "title-block") ("patterns" . ("*图框*" "TK-*"))
;;;    ("required" . ("图号" "工程名称"))
;;;    ("format" . (("证书编号" 8 20 "0123456789-") ...)))
;;; 入口：at-validate:dwg-check-rules（交互）/ at-validate:ai-check（AI，无交互）
;;; ============================================================
(vl-load-com)
(if (null string:from-list) (require 'string:*))

(@:define-config '@validate:rules-file "" "图审规则文件(.lsp，末表达式返回规则表)；空=用内置示例规则")
(@:define-config '@validate:report-file "" "图审意见 CSV 输出路径；空=不写文件")

(@:add-menus
 '(("图审规则"
    ("规则检查" "(at-validate:dwg-check-rules)")
    ("显示规则" "(at-validate:rules-show)")
    ("规则格式说明" "(at-validate:rules-help)"))))

;;; ---------------------------------------------------------------
;;; 通配匹配（自带实现，规避 wcmatch 跨 CAD 参数差异）
;;; ---------------------------------------------------------------

(defun at-validate:pat-match (str pat / s p)
  "简单通配匹配，支持 * 与 ?，不区分大小写。"
  "T 或 nil"
  "(at-validate:pat-match \"A-TEXT\" \"A-*\") => T"
  (setq s (strcase (if (stringp str) str "")))
  (setq p (strcase (if (stringp pat) pat "")))
  (cond
    ((= p "") (= s ""))
    ((= (substr p 1 1) "*")
     (if (= (strlen p) 1)
         T
       (if (at-validate:pat-match s (substr p 2))
           T
         (if (= s "") nil (at-validate:pat-match (substr s 2) p)))))
    ((= s "") nil)
    ((or (= (substr p 1 1) "?")
         (= (substr p 1 1) (substr s 1 1)))
     (at-validate:pat-match (substr s 2) (substr p 2)))
    (t nil)))

(defun at-validate:any-pat-match (str pats / hit p)
  "字符串是否命中任一模式（模式表为空返回 nil）。"
  "T 或 nil"
  "(at-validate:any-pat-match \"A-TEXT\" '(\"A-*\" \"DIM-*\"))"
  (setq hit nil)
  (foreach p pats
    (if (and (null hit) (at-validate:pat-match str p)) (setq hit T)))
  (if hit T nil))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-validate:ent-list (ss / res i n)
  "内部：选择集 / ename / ename 列表统一成 ename 列表。"
  "ename 列表或 nil"
  "(at-validate:ent-list (ssget))"
  (cond
    ((null ss) nil)
    ((listp ss) ss)
    ((= (type ss) 'ENAME) (list ss))
    ((= (type ss) 'PICKSET)
     (setq res nil i 0 n (sslength ss))
     (while (< i n)
       (setq res (cons (ssname ss i) res))
       (setq i (1+ i)))
     (reverse res))
    (t nil)))

(defun at-validate:rule-value (rule key default)
  "取规则字段值，缺省返回 default。"
  "任意值"
  "(at-validate:rule-value '((\"type\" . \"text-height\")) \"min\" 0.0) => 0.0"
  (if (assoc key rule) (cdr (assoc key rule)) default))

(defun at-validate:layer-ok (lay rule / pats)
  "图层是否满足规则的 "layers" 过滤（未设置则通过）。"
  "T 或 nil"
  "(at-validate:layer-ok \"A-TEXT\" '(("layers" . (\"A-*\"))))"
  (setq pats (at-validate:rule-value rule "layers" nil))
  (if pats
      (if (at-validate:any-pat-match lay pats) T nil)
    T))

(defun at-validate:layer-exists-p (pat / tbl name hit)
  "图名中是否存在匹配模式的图层。"
  "T 或 nil"
  "(at-validate:layer-exists-p \"A-WALL\")"
  (setq tbl (tblnext "LAYER" T) hit nil)
  (while (and tbl (null hit))
    (setq name (cdr (assoc 2 tbl)))
    (if (at-validate:pat-match name pat) (setq hit T))
    (setq tbl (tblnext "LAYER")))
  (if hit T nil))

(defun at-validate:attribs (e / sub ed res)
  "读取块参照的属性表 ((标签 . 值) ...)，非块或无属性返回 nil。"
  "alist 或 nil"
  "(at-validate:attribs (car (entsel)))"
  (setq sub (entnext e) res nil)
  (while (and sub (setq ed (entget sub))
              (/= "SEQEND" (cdr (assoc 0 ed))))
    (if (= "ATTRIB" (cdr (assoc 0 ed)))
        (setq res (cons (cons (cdr (assoc 2 ed))
                              (if (cdr (assoc 1 ed)) (cdr (assoc 1 ed)) ""))
                        res)))
    (setq sub (entnext sub)))
  (reverse res))

(defun at-validate:chars-ok (val chars / i ok n)
  "字符串的每个字符是否都在允许字符集内；字符集为空视为通过。"
  "T 或 nil"
  "(at-validate:chars-ok \"2026-01\" \"0123456789-\") => T"
  (if (or (null chars) (= chars ""))
      T
    (progn
      (setq ok T i 1 n (strlen val))
      (while (and ok (<= i n))
        (if (null (vl-string-search (substr val i 1) chars)) (setq ok nil))
        (setq i (1+ i)))
      ok)))

(defun at-validate:text-content (e / typ tx)
  "取图元文字内容（TEXT/MTEXT/ATTRIB），无文字返回空串。"
  "字符串"
  "(at-validate:text-content (car (entsel)))"
  (setq typ (entity:getdxf e 0)
        tx (entity:getdxf e 1))
  (if (and (member typ '("TEXT" "MTEXT" "ATTRIB")) (stringp tx)) tx ""))

(defun at-validate:fmt (x)
  "把值转成报告用字符串。"
  "字符串"
  "(at-validate:fmt 2.5) => \"2.500\""
  (cond ((null x) "")
        ((stringp x) x)
        ((numberp x) (rtos x 2 3))
        (t (vl-princ-to-string x))))

(defun at-validate:csv-cell (x)
  "CSV 单元格转义：逗号/引号/换行替换为安全字符。"
  "字符串"
  "(at-validate:csv-cell \"a,b\") => \"a，b\""
  (setq x (at-validate:fmt x))
  (while (vl-string-search "," x) (setq x (vl-string-subst "，" "," x)))
  (while (vl-string-search "\"" x) (setq x (vl-string-subst "”" "\"" x)))
  (while (vl-string-search "\n" x) (setq x (vl-string-subst " " "\n" x)))
  x)

;;; ---------------------------------------------------------------
;;; 检查
;;; ---------------------------------------------------------------

(defun at-validate:check-rules (rules ss / res ri r rtype ents e typ lay
                                       v mn mx tx w nm pats mode p
                                       atts req fmt found val tag chars f)
  "按规则表检查图元，返回违规表 ((规则序号 代码 ename 实测值 期望值) ...)。"
  "违规表或 nil"
  "(at-validate:check-rules at-validate:default-rules (ssget \"_X\"))"
  (setq res nil ri 0 ents (at-validate:ent-list ss))
  (foreach r rules
    (setq ri (1+ ri) rtype (at-validate:rule-value r "type" ""))
    (cond
      ;; 图纸级：必需图层
      ((= rtype "required-layers")
       (foreach p (at-validate:rule-value r "layers" nil)
         (if (not (at-validate:layer-exists-p p))
             (setq res (cons (list ri "LAYER-MISSING" nil p nil) res)))))
      ;; 图纸级：图框 / 标题栏属性
      ((= rtype "title-block")
       (setq req (at-validate:rule-value r "required" nil)
             fmt (at-validate:rule-value r "format" nil)
             pats (at-validate:rule-value r "patterns" nil)
             found nil)
       (foreach e ents
         (if (and (= (entity:getdxf e 0) "INSERT")
                  (at-validate:any-pat-match (entity:getdxf e 2) pats))
             (progn
               (setq found T
                     atts (at-validate:attribs e))
               (foreach tag req
                 (setq val (cdr (assoc tag atts)))
                 (if (or (null val) (= val ""))
                     (setq res (cons (list ri "TB-EMPTY" e
                                           (strcat tag " 为空") nil) res))))
               (foreach f fmt
                 (setq tag (car f)
                       mn (nth 1 f)
                       mx (nth 2 f)
                       chars (nth 3 f)
                       val (cdr (assoc tag atts)))
                 (if (and (stringp val) (> (strlen val) 0))
                     (if (or (and (numberp mn) (> mn 0) (< (strlen val) mn))
                             (and (numberp mx) (> mx 0) (> (strlen val) mx))
                             (not (at-validate:chars-ok val chars)))
                         (setq res (cons (list ri "TB-FORMAT" e
                                               (strcat tag "=" val) nil) res))))))))
       (if (null found)
           (setq res (cons (list ri "TB-MISSING" nil
                                 (if (car pats) (car pats) "图框") nil) res))))
      ;; 关系/属性型规则：交 relation.lsp 的通用关系规则引擎
      ((member rtype '("attribute-required" "attribute-unique" "attribute-format"
                       "attribute-ref" "duplicate-value" "missing-reference"))
       (if at-validate:check-relation-rule
           (foreach v (at-validate:check-relation-rule r ri ents)
             (setq res (cons v res)))
         (princ (strcat "\nat-validate: 未加载 relation.lsp，跳过关系规则 "
                        (itoa ri) "。"))))
      ;; 治理规则（governance.lsp）：图层命名/块库/标注样式/图签版本/实体图层
      ((member rtype '("layer-pattern" "block-library" "dim-style"
                       "title-version" "entity-in-layer"))
       (if at-validate:check-governance-rule
           (foreach v (at-validate:check-governance-rule r ri ents)
             (setq res (cons v res)))
         (princ (strcat "\nat-validate: 未加载 governance.lsp，跳过治理规则 "
                        (itoa ri) "。"))))
      ;; 图元级
      (t
       (foreach e ents
         (setq typ (entity:getdxf e 0)
               lay (entity:getdxf e 8))
         (cond
           ((= rtype "text-height")
            (if (and (member typ '("TEXT" "MTEXT" "ATTRIB"))
                     (at-validate:layer-ok lay r))
                (progn
                  (setq v (entity:getdxf e 40)
                        mn (at-validate:rule-value r "min" 0.0)
                        mx (at-validate:rule-value r "max" 0.0))
                  (if (and (numberp v) (numberp mn) (> mn 0.0) (< v mn))
                      (setq res (cons (list ri "TEXT-MIN" e v mn) res)))
                  (if (and (numberp v) (numberp mx) (> mx 0.0) (> v mx))
                      (setq res (cons (list ri "TEXT-MAX" e v mx) res))))))
           ((= rtype "layer-whitelist")
            (setq pats (at-validate:rule-value r "layers" nil))
            (if (and pats (not (at-validate:any-pat-match lay pats)))
                (setq res (cons (list ri "LAYER" e lay (car pats)) res))))
           ((= rtype "lineweight")
            (setq v (at-validate:rule-value r "value" 0.0))
            (if (and (numberp v) (> v 0.0))
                (progn
                  (setq w (entity:getdxf e 370))
                  (if (and (numberp w)
                           (> (abs (- (abs w) (* 100.0 v))) 1.0))
                      (setq res (cons (list ri "LINEWEIGHT" e w v) res))))))
           ((= rtype "block-name")
            (if (= typ "INSERT")
                (progn
                  (setq nm (entity:getdxf e 2)
                        pats (at-validate:rule-value r "patterns" nil)
                        mode (at-validate:rule-value r "mode" "deny"))
                  (if (at-validate:any-pat-match nm pats)
                      (if (= mode "deny")
                          (setq res (cons (list ri "BLOCK-DENY" e nm nil) res)))
                    (if (= mode "allow")
                        (setq res (cons (list ri "BLOCK-NOT-ALLOWED"
                                              e nm nil) res)))))))
           ((= rtype "forbidden-text")
            (if (member typ '("TEXT" "MTEXT" "ATTRIB"))
                (progn
                  (setq tx (at-validate:text-content e))
                  (foreach w (at-validate:rule-value r "words" nil)
                    (if (and (stringp w) (> (strlen w) 0)
                             (vl-string-search (strcase w) (strcase tx)))
                        (setq res (cons (list ri "TEXT-FORBIDDEN"
                                              e w nil) res))))))))))))
  (reverse res))

;;; ---------------------------------------------------------------
;;; 报告
;;; ---------------------------------------------------------------

(defun at-validate:report-rows (violations rules / rows v ri r)
  "把违规表转成报告行（首行为表头）。"
  "二维表"
  "(at-validate:report-rows viols rules)"
  (setq rows (list (list "序号" "规则" "代码" "对象" "图层" "实测值" "期望值" "说明")))
  (foreach v violations
    (setq ri (car v)
          r (nth (1- ri) rules))
    (setq rows (append rows (list (list (itoa ri)
                                        (at-validate:rule-value r "type" "")
                                        (nth 1 v)
                                        (if (nth 2 v) "图元" "图纸")
                                        (if (nth 2 v) (entity:getdxf (nth 2 v) 8) "")
                                        (at-validate:fmt (nth 3 v))
                                        (at-validate:fmt (nth 4 v))
                                        (at-validate:rule-note (nth 1 v)))))))
  rows)

(defun at-validate:rule-note (code)
  "违规代码的中文说明。"
  "字符串"
  "(at-validate:rule-note \"TEXT-MIN\")"
  (cond ((= code "TEXT-MIN") "文字字高小于下限")
        ((= code "TEXT-MAX") "文字字高大于上限")
        ((= code "LAYER") "图层不在允许清单")
        ((= code "LAYER-MISSING") "缺少必需图层")
        ((= code "LINEWEIGHT") "线宽与规定不符")
        ((= code "BLOCK-DENY") "块名命中禁用目录")
        ((= code "BLOCK-NOT-ALLOWED") "块名不在允许清单")
        ((= code "TEXT-FORBIDDEN") "文字包含禁用词")
        ((= code "TB-MISSING") "未找到匹配的图框/标题栏块")
        ((= code "TB-EMPTY") "标题栏属性为空")
        ((= code "TB-FORMAT") "标题栏属性长度或字符不符合规则")
        ((= code "ATTR-REQUIRED") "块属性必填项为空或缺失")
        ((= code "ATTR-DUPLICATE") "块属性值在同类块中重复")
        ((= code "ATTR-FORMAT") "块属性长度或字符不符合规则")
        ((= code "REF-MISSING") "引用的属性值在目标块中不存在")
        ((= code "GOV-LAYER-NAME") "图层名不符合命名规则")
        ((= code "GOV-LAYER-MISSING") "缺少要求的图层")
        ((= code "GOV-BLOCK-UNKNOWN") "块名未入库/未命中允许清单")
        ((= code "GOV-DIM-STYLE") "标注样式不在允许清单")
        ((= code "GOV-DIM-SCALE") "标注全局比例 DIMSCALE 与要求不符")
        ((= code "GOV-TITLE-MISSING") "图签必填字段缺失或未找到图签")
        ((= code "GOV-TITLE-VERSION") "图签版次格式不合法")
        ((= code "GOV-TITLE-DATE") "图签日期格式不合法")
        ((= code "GOV-ENTITY-LAYER") "图元所在图层不符合要求")
        (t "其它")))

(defun at-validate:report-save (rows file / fp)
  "二维表写 CSV（UTF-8，无 BOM）。成功返回文件路径。"
  "字符串或 nil"
  "(at-validate:report-save rows \"d:/review.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-validate: 无报告数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-validate: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line (string:from-list (mapcar 'at-validate:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-validate: 已写入 " file))
          file)))))

(defun at-validate:print-rows (rows / n)
  "命令行打印报告行（前 30 条）。"
  "nil"
  "(at-validate:print-rows rows)"
  (setq n 0)
  (foreach row rows
    (if (and (> n 0) (<= n 30))
        (princ (strcat "\n  " (string:from-list (mapcar 'at-validate:fmt row) " | "))))
    (setq n (1+ n)))
  (if (> n 31) (princ (strcat "\n  ...（共 " (itoa (1- n)) " 条，完整内容见 CSV）")))
  (princ (strcat "\n  合计 " (itoa (1- n)) " 条不符合项。"))
  (princ))

;;; ---------------------------------------------------------------
;;; 规则加载与入口
;;; ---------------------------------------------------------------

(defun at-validate:default-rules ()
  "内置示例规则（保守：字高、禁用块名、禁用词）。"
  "规则表"
  "(at-validate:default-rules)"
  (list '(("type" . "text-height") ("min" . 2.5) ("max" . 0.0) ("layers" . ("*")))
        '(("type" . "block-name") ("mode" . "deny")
          ("patterns" . ("*禁用*" "*淘汰*")))
        '(("type" . "forbidden-text") ("words" . ("待定" "待补充")))))

(defun at-validate:rules-load (file / res)
  "从 .lsp 文件加载规则表（文件末表达式须返回规则表）。"
  "规则表或 nil"
  "(at-validate:rules-load \"d:/rules.lsp\")"
  (if (and (stringp file) (= file "")) (setq file nil))
  (if (null file) (setq file (@:get-config '@validate:rules-file)))
  (cond
    ((or (null file) (= file ""))
     (at-validate:default-rules))
    ((null (findfile file))
     (princ (strcat "\nat-validate: 规则文件不存在 " file "，改用内置规则。"))
     (at-validate:default-rules))
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (and (not (vl-catch-all-error-p res)) (listp res))
         res
       (progn
         (princ (strcat "\nat-validate: 规则文件无效 " file "，改用内置规则。"))
         (at-validate:default-rules))))))

(defun at-validate:ai-check (rules / rows)
  "AI 入口：按规则检查全图并返回意见行（不取点、不弹框）。
rules 为 nil 时读取 @validate:rules-file（空则用内置规则）；
@validate:report-file 非空时同时写 CSV。"
  "二维表（报告行）或 nil"
  "(at-validate:ai-check nil)"
  (setq rules (if rules rules (at-validate:rules-load nil)))
  (if (null rules)
      nil
      (progn
        (setq rows (at-validate:report-rows
                    (at-validate:check-rules rules (ssget "_X"))
                    rules))
        (if (and (@:get-config '@validate:report-file)
                 (/= (@:get-config '@validate:report-file) ""))
            (at-validate:report-save rows (@:get-config '@validate:report-file)))
        (if rows rows nil))))

(defun at-validate:rules-show (/ rules n r)
  "命令行显示当前规则摘要。"
  "nil"
  "(at-validate:rules-show)"
  (setq rules (at-validate:rules-load nil) n 0)
  (princ "\n=== 当前图审规则 ===")
  (foreach r rules
    (setq n (1+ n))
    (princ (strcat "\n  " (itoa n) ". " (at-validate:rule-value r "type" "")))
    (if (at-validate:rule-value r "layers" nil)
        (princ (strcat " 图层=" (string:from-list
                                 (at-validate:rule-value r "layers" nil) ","))))
    (if (at-validate:rule-value r "patterns" nil)
        (princ (strcat " 模式=" (string:from-list
                                 (at-validate:rule-value r "patterns" nil) ","))))
    (if (at-validate:rule-value r "words" nil)
        (princ (strcat " 禁用词=" (string:from-list
                                   (at-validate:rule-value r "words" nil) ",")))))
  (princ))

(defun at-validate:rules-help ()
  "命令行打印规则格式说明。"
  "nil"
  "(at-validate:rules-help)"
  (princ "\n图审规则：规则表由 alist 组成，键为字符串，文件末表达式返回该表。")
  (princ "\n支持类型：text-height / layer-whitelist / lineweight / required-layers")
  (princ "\n           block-name（mode=allow|deny）/ forbidden-text / title-block")
  (princ "\n治理规则：layer-pattern / block-library / dim-style / title-version / entity-in-layer")
  (princ "\n关系规则：attribute-required（patterns required）")
  (princ "\n           attribute-unique（patterns tags|tag，重复值从第 2 条起报）")
  (princ "\n           attribute-format（patterns tag min max chars）")
  (princ "\n           attribute-ref（source-patterns source-tag target-patterns target-tag required）")
  (princ "\n           别名 duplicate-value / missing-reference；违规码 ATTR-*/REF-MISSING")
  (princ "\n示例：(list '((\"type\" . \"text-height\") (\"min\" . 2.5)))")
  (princ "\n示例：(list '((\"type\" . \"attribute-required\") (\"patterns\" . (\"M-*\")) (\"required\" . (\"编号\"))))")
  (princ "\n配置：@validate:rules-file 指规则文件，@validate:report-file 指 CSV 输出。")
  (princ))

(defun at-validate:dwg-check-rules (/ file rules rows)
  "交互命令：按规则检查全图，打印摘要并按配置导出 CSV。"
  "报告行或 nil"
  "(at-validate:dwg-check-rules)"
  (setq file (getfiled "选择图审规则文件（取消=用配置/内置）" "" "lsp" 0))
  (setq rules (at-validate:rules-load file))
  (setq rows (at-validate:report-rows
              (at-validate:check-rules rules (ssget "_X"))
              rules))
  (at-validate:print-rows rows)
  (if (and (@:get-config '@validate:report-file)
           (/= (@:get-config '@validate:report-file) ""))
      (at-validate:report-save rows (@:get-config '@validate:report-file)))
  rows)
