;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-digital/handover.lsp — 数字化竣工交付包（atlisp.handover.v1）
;; 生成 manifest + 图纸 JSON/IFC/审查/BOM 等 + 文件摘要；校验文件完整性。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@digital:handover-digest-alg "djb2-line32"
                 "交付包文件摘要算法标识（内置本地 djb2-line32）")

(@:add-menus
 '(("数字化交付"
    ("竣工交付包" "(at-digital:handover-build)")
    ("校验交付包" "(at-digital:handover-verify-ui)"))))

;; ---------- 文件工具 ----------

(defun at-digital:--dir-create (dir / s)
  "确保目录存在（不抛错）。"
  "T 或 nil"
  "(at-digital:--dir-create \"d:/out/dir\")"
  (if (or (null dir) (not (stringp dir)) (= dir ""))
      nil
      (progn
        (setq s (vl-catch-all-apply 'vl-file-directory-p (list dir)))
        (if (or (vl-catch-all-error-p s) (null s))
            (vl-catch-all-apply 'vl-mkdir (list dir)))
        (setq s (vl-catch-all-apply 'vl-file-directory-p (list dir)))
        (if (and (not (vl-catch-all-error-p s)) s) T nil))))

(defun at-digital:--open-read (path / fp)
  "以 UTF-8 读打开文件；不支持编码参数时回退默认编码。"
  "文件对象或 nil"
  "(at-digital:--open-read \"d:/out/a.json\")"
  (setq fp (vl-catch-all-apply 'open (list path "r" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "r"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-digital:--read-all (path / fp line res)
  "读取整个文本文件为字符串；失败返回 nil。"
  "字符串或 nil"
  "(at-digital:--read-all \"d:/out/manifest.json\")"
  (setq fp (at-digital:--open-read path))
  (if (null fp)
      nil
      (progn
        (setq res "")
        (while (setq line (read-line fp))
          (setq res (strcat res line "\n")))
        (close fp)
        res)))

(defun at-digital:--hex (n / digits out d)
  "非负整数转大写十六进制。"
  "字符串"
  "(at-digital:--hex 255) => \"FF\""
  (setq digits "0123456789ABCDEF" out "" n (fix n))
  (if (= n 0)
      (setq out "0")
      (while (> n 0)
        (setq d (rem n 16)
              out (strcat (substr digits (1+ d) 1) out)
              n (/ n 16))))
  out)

(defun at-digital:file-digest (path / size fp line h i n c)
  "计算文件本地摘要：djb2-line32 + 字节大小；失败返回 nil。
   return: ((\"algorithm\" . \"djb2-line32\") (\"size\" . n) (\"value\" . hex))"
  "alist 或 nil"
  "(at-digital:file-digest \"d:/out/manifest.json\")"
  (setq size (vl-catch-all-apply 'vl-file-size (list path)))
  (if (or (null size) (vl-catch-all-error-p size))
      nil
      (progn
        (setq fp (at-digital:--open-read path))
        (if (null fp)
            nil
            (progn
              (setq h (rem (+ (* 5381.0 33.0) (float size)) 2147483647.0))
              (while (setq line (read-line fp))
                (setq n (strlen line) i 1)
                (while (<= i n)
                  (setq c (ascii (substr line i 1))
                        h (rem (+ (* h 33.0) (float c)) 2147483647.0)
                        i (1+ i)))
                (setq h (rem (+ (* h 33.0) 10.0) 2147483647.0)))
              (close fp)
              (list (cons "algorithm" "djb2-line32")
                    (cons "size" size)
                    (cons "value" (at-digital:--hex (fix h)))))))))

;; ---------- 简易 JSON 解析（仅用于读回自家 manifest） ----------

(setq *at-digital:jpos* 1)

(defun at-digital:--jskip (/ s n c)
  "跳过 JSON 空白，更新 *at-digital:jpos*。"
  "nil"
  "(at-digital:--jskip)"
  (setq s *at-digital:json-buf*
        n *at-digital:jpos*)
  (while (and (<= n (strlen s))
              (member (substr s n 1) '(" " "\t" "\r" "\n")))
    (setq n (1+ n)))
  (setq *at-digital:jpos* n))

(defun at-digital:--jstr (/ s n c res)
  "解析 JSON 字符串（当前位置为引号），返回解码后的字符串。"
  "字符串"
  "(at-digital:--jstr)"
  (setq s *at-digital:json-buf*
        n (1+ *at-digital:jpos*)
        res "")
  (while (and (<= n (strlen s)) (/= (substr s n 1) "\""))
    (setq c (substr s n 1))
    (if (= c "\\")
        (progn
          (setq n (1+ n) c (substr s n 1))
          (setq res (strcat res
                            (cond ((= c "\"") "\"")
                                  ((= c "\\") "\\")
                                  ((= c "/") "/")
                                  ((= c "n") (chr 10))
                                  ((= c "r") (chr 13))
                                  ((= c "t") (chr 9))
                                  ((= c "b") (chr 8))
                                  ((= c "f") (chr 12))
                                  ((= c "u")
                                   (setq c (chr (atoi (substr s (+ n 1) 4))))
                                   (setq n (+ n 4))
                                   c)
                                  (t c)))))
        (setq res (strcat res c)))
    (setq n (1+ n)))
  (setq *at-digital:jpos* (1+ n))
  res)

(defun at-digital:--jnum (/ s n start c)
  "解析 JSON 数字。"
  "数字"
  "(at-digital:--jnum)"
  (setq s *at-digital:json-buf*
        n *at-digital:jpos*
        start n)
  (while (and (<= n (strlen s))
              (not (member (substr s n 1) '(" " "\t" "\r" "\n" "," "}" "]"))))
    (setq n (1+ n)))
  (setq c (substr s start (- n start))
        *at-digital:jpos* n)
  (if (vl-string-search "." c) (atof c) (atoi c)))

(defun at-digital:--jval (/ c s)
  "解析 JSON 值（递归）。"
  "任意值"
  "(at-digital:--jval)"
  (at-digital:--jskip)
  (setq s *at-digital:json-buf*
        c (substr s *at-digital:jpos* 1))
  (cond
    ((= c "\"") (at-digital:--jstr))
    ((= c "{") (at-digital:--jobj))
    ((= c "[") (at-digital:--jarr))
    ((= (substr s *at-digital:jpos* 4) "true")
     (setq *at-digital:jpos* (+ *at-digital:jpos* 4)) T)
    ((= (substr s *at-digital:jpos* 5) "false")
     (setq *at-digital:jpos* (+ *at-digital:jpos* 5)) nil)
    ((= (substr s *at-digital:jpos* 4) "null")
     (setq *at-digital:jpos* (+ *at-digital:jpos* 4)) nil)
    (t (at-digital:--jnum))))

(defun at-digital:--jobj (/ res k v)
  "解析 JSON 对象为字符串键 alist。"
  "alist"
  "(at-digital:--jobj)"
  (setq *at-digital:jpos* (1+ *at-digital:jpos*)
        res nil)
  (at-digital:--jskip)
  (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) "}")
      (setq *at-digital:jpos* (1+ *at-digital:jpos*))
      (progn
        (while (and (<= *at-digital:jpos* (strlen *at-digital:json-buf*))
                    (/= (substr *at-digital:json-buf* *at-digital:jpos* 1) "}"))
          (at-digital:--jskip)
          (setq k (at-digital:--jstr))
          (at-digital:--jskip)
          (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) ":")
              (setq *at-digital:jpos* (1+ *at-digital:jpos*)))
          (setq v (at-digital:--jval))
          (setq res (cons (cons k v) res))
          (at-digital:--jskip)
          (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) ",")
              (setq *at-digital:jpos* (1+ *at-digital:jpos*))))
        (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) "}")
            (setq *at-digital:jpos* (1+ *at-digital:jpos*)))))
  (reverse res))

(defun at-digital:--jarr (/ res)
  "解析 JSON 数组。"
  "list"
  "(at-digital:--jarr)"
  (setq *at-digital:jpos* (1+ *at-digital:jpos*)
        res nil)
  (at-digital:--jskip)
  (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) "]")
      (setq *at-digital:jpos* (1+ *at-digital:jpos*))
      (progn
        (while (and (<= *at-digital:jpos* (strlen *at-digital:json-buf*))
                    (/= (substr *at-digital:json-buf* *at-digital:jpos* 1) "]"))
          (setq res (cons (at-digital:--jval) res))
          (at-digital:--jskip)
          (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) ",")
              (setq *at-digital:jpos* (1+ *at-digital:jpos*))))
        (if (= (substr *at-digital:json-buf* *at-digital:jpos* 1) "]")
            (setq *at-digital:jpos* (1+ *at-digital:jpos*)))))
  (reverse res))

(defun at-digital:json-parse (s / old res)
  "解析 JSON 字符串（支持对象/数组/字符串/数字/布尔/null）。"
  "任意值或 nil"
  "(at-digital:json-parse \"{\\\"a\\\":1}\")"
  (if (not (stringp s))
      nil
      (progn
        (setq old *at-digital:jpos*
              *at-digital:json-buf* s
              *at-digital:jpos* 1
              res (vl-catch-all-apply 'at-digital:--jval nil))
        (setq *at-digital:jpos* old)
        (if (vl-catch-all-error-p res) nil res))))

;; ---------- 交付包清单 ----------

(defun at-digital:--artifact-row (dir rel kind / full dig)
  "构造 artifact/report 行（含大小与摘要）。"
  "alist 或 nil"
  "(at-digital:--artifact-row \"d:/out\" \"a.json\" \"digital\")"
  (setq full (at-digital:--join dir rel)
        dig (at-digital:file-digest full))
  (if dig
      (list (cons "type" kind)
            (cons "path" rel)
            (cons "size" (cdr (assoc "size" dig)))
            (cons "hash" (list (cons "algorithm" (cdr (assoc "algorithm" dig)))
                               (cons "value" (cdr (assoc "value" dig))))))
      nil))

(defun at-digital:--manifest-find (artifacts kind / hit)
  "在 artifacts 中按类型找路径。"
  "字符串或 nil"
  "(at-digital:--manifest-find nil \"digital\")"
  (setq hit nil)
  (foreach a artifacts
    (if (and (null hit) (= kind (cdr (assoc "type" a))))
        (setq hit (cdr (assoc "path" a)))))
  hit)

(defun at-digital:--handover-do (opts dir / project drawing disc rev ss
                                     artifacts reports skipped rec art
                                     manifest fp path enc json digital-path
                                     ifc-path check-json bom bom-path p r)
  "内部：执行交付包构建（目录已创建）。"
  "字符串或 nil"
  "(at-digital:--handover-do nil \"d:/out\")"
  (setq ss (at-digital:--opt opts "ss" nil)
        project (at-digital:--opt opts "project"
                                  (vl-filename-base (getvar "DWGNAME")))
        drawing (at-digital:--opt opts "drawing" (getvar "DWGNAME"))
        disc (at-digital:--opt opts "discipline" "")
        rev (at-digital:--opt opts "revision" "")
        artifacts nil reports nil skipped nil
        digital-path nil ifc-path nil bom nil bom-path nil)
            ;; 图纸 JSON
            (if (not (equal (at-digital:--opt opts "include-digital" T) nil))
                (progn
                  (setq p (at-digital:--join dir "drawing.digital.json"))
                  (if (at-digital:ai-export-rich ss p opts)
                      (progn
                        (setq digital-path "drawing.digital.json"
                              art (at-digital:--artifact-row dir digital-path "digital"))
                        (if art (setq artifacts (cons art artifacts))))))
                nil)
            ;; IFC
            (if (not (equal (at-digital:--opt opts "include-ifc" T) nil))
                (if (null at-bim:ai-export-ifc)
                    (setq skipped (cons (list (cons "capability" "ifc")
                                              (cons "reason" "at-bim not loaded")) skipped))
                    (if (and at-bim:elems (= 0 (length (at-bim:elems nil))))
                        (setq skipped (cons (list (cons "capability" "ifc")
                                                  (cons "reason" "no bim elements")) skipped))
                        (progn
                          (setq ifc-path "model.ifc"
                                r (vl-catch-all-apply
                                   'at-bim:ai-export-ifc
                                   (list (at-digital:--join dir ifc-path))))
                          (if (and r (not (vl-catch-all-error-p r)))
                              (progn
                                (setq art (at-digital:--artifact-row dir ifc-path "ifc"))
                                (if art (setq artifacts (cons art artifacts))))
                              (setq skipped (cons (list (cons "capability" "ifc")
                                                        (cons "reason" "ifc export failed")) skipped)
                                    ifc-path nil)))))
                nil)
            ;; 图纸治理检查
            (if (not (equal (at-digital:--opt opts "include-check" T) nil))
                (if (null at-validate:ai-governance-json)
                    (setq skipped (cons (list (cons "capability" "check")
                                              (cons "reason" "at-validate not loaded")) skipped))
                    (progn
                      (setq check-json (vl-catch-all-apply 'at-validate:ai-governance-json (list nil)))
                      (if (or (vl-catch-all-error-p check-json) (null check-json))
                          (setq skipped (cons (list (cons "capability" "check")
                                                    (cons "reason" "governance check failed")) skipped))
                          (progn
                            (setq fp (at-digital:open-write
                                      (at-digital:--join dir "check.json")))
                            (if fp
                                (progn
                                  (write-line check-json fp)
                                  (close fp)
                                  (setq art (at-digital:--artifact-row dir "check.json" "report"))
                                  (if art
                                      (setq artifacts (cons art artifacts)
                                            reports (cons art reports)))))))))
                nil)
            ;; 装配式 BOM
            (if (not (equal (at-digital:--opt opts "include-prefab" T) nil))
                (if (null prefabricated-building:ai-prefab-bom)
                    (setq skipped (cons (list (cons "capability" "prefab")
                                              (cons "reason" "prefabricated-building not loaded")) skipped))
                    (progn
                      (setq bom (vl-catch-all-apply 'prefabricated-building:ai-prefab-bom (list nil nil)))
                      (if (or (vl-catch-all-error-p bom) (null bom))
                          (setq skipped (cons (list (cons "capability" "prefab")
                                                    (cons "reason" "no prefab components")) skipped))
                          (progn
                            (setq bom-path "bom.json"
                                  fp (at-digital:open-write (at-digital:--join dir bom-path)))
                            (if fp
                                (progn
                                  (write-line (apply (at-digital:json-encoder) (list bom)) fp)
                                  (close fp)
                                  (setq art (at-digital:--artifact-row dir bom-path "bom"))
                                  (if art (setq artifacts (cons art artifacts))))
                                (setq bom-path nil))))))
                nil)
            ;; 智能建筑点位（可选 include-bms）
            (if (not (equal (at-digital:--opt opts "include-bms" nil) nil))
                (if (null at-bms:ai-export)
                    (setq skipped (cons (list (cons "capability" "bms")
                                              (cons "reason" "at-bms not loaded")) skipped))
                    (progn
                      (setq r (vl-catch-all-apply 'at-bms:ai-export
                                                  (list (at-digital:--join dir "bms.json") opts)))
                      (if (and r (not (vl-catch-all-error-p r)))
                          (setq art (at-digital:--artifact-row dir "bms.json" "bms"))
                          (setq skipped (cons (list (cons "capability" "bms")
                                                    (cons "reason" "bms export failed")) skipped)))
                      (if art (setq artifacts (cons art artifacts))))))
            ;; 施工场地（可选 include-site）
            (if (not (equal (at-digital:--opt opts "include-site" nil) nil))
                (if (null at-site:ai-site-export)
                    (setq skipped (cons (list (cons "capability" "site")
                                              (cons "reason" "at-site not loaded")) skipped))
                    (progn
                      (setq r (vl-catch-all-apply 'at-site:ai-site-export
                                                  (list (at-digital:--join dir "site.json"))))
                      (if (and r (not (vl-catch-all-error-p r)))
                          (setq art (at-digital:--artifact-row dir "site.json" "site"))
                          (setq skipped (cons (list (cons "capability" "site")
                                                    (cons "reason" "site export failed")) skipped)))
                      (if art (setq artifacts (cons art artifacts))))))
            ;; 数字孪生清单（可选 include-twin）
            (if (not (equal (at-digital:--opt opts "include-twin" nil) nil))
                (if (null at-bim:ai-export-twin)
                    (setq skipped (cons (list (cons "capability" "twin")
                                              (cons "reason" "at-bim twin export not loaded")) skipped))
                    (progn
                      (setq r (vl-catch-all-apply 'at-bim:ai-export-twin
                                                  (list (at-digital:--join dir "twin.json"))))
                      (if (and r (not (vl-catch-all-error-p r)))
                          (setq art (at-digital:--artifact-row dir "twin.json" "twin"))
                          (setq skipped (cons (list (cons "capability" "twin")
                                                    (cons "reason" "twin export failed")) skipped)))
                      (if art (setq artifacts (cons art artifacts))))))
            (setq artifacts (reverse artifacts)
                  reports (reverse reports))
            (setq manifest
                  (list (cons "schema" "atlisp.handover.v1")
                        (cons "generated" (at-digital:timestamp))
                        (cons "project" project)
                        (cons "security" (list (cons "level"
                                                      (at-digital:--opt opts "security-level" "internal"))
                                               (cons "redact_text"
                                                     (if (at-digital:--opt opts "redact-text" nil) T nil))))
                        (cons "drawing" (list (cons "name" drawing)
                                              (cons "discipline" disc)
                                              (cons "revision" rev)
                                              (cons "digital" digital-path)
                                              (cons "ifc" ifc-path)))
                        (cons "artifacts" artifacts)
                        (cons "reports" reports)
                        (cons "bom" (if bom
                                        (list (cons "count" (cdr (assoc "count" bom)))
                                              (cons "path" bom-path)
                                              (cons "summary" (cdr (assoc "summary" bom))))
                                        nil))
                        (cons "skipped" (reverse skipped))
                        (cons "summary" (list (cons "artifacts" (length artifacts))
                                              (cons "reports" (length reports))
                                              (cons "skipped" (length skipped))))))
            (setq path (at-digital:--join dir "manifest.json")
                  fp (at-digital:open-write path))
            (if (null fp)
                (progn (princ (strcat "\nat-digital:ai-handover-build: 无法写入 " path)) nil)
                (progn
                  (setq enc (at-digital:json-encoder)
                        json (apply enc (list manifest)))
                  (write-line json fp)
                  (close fp)
                  (princ (strcat "\nat-digital: 已生成交付包 " path
                                 "（artifacts " (itoa (length artifacts))
                                 "，skipped " (itoa (length skipped)) "）"))
                  path)))

(defun at-digital:ai-handover-build (opts dir)
  "AI 入口：生成数字化竣工交付包（manifest.json + 图纸 JSON/IFC/审查/BOM）。
   opts 字符串键：project/drawing/discipline/revision/ss/include-ifc/include-check/
   include-prefab/include-digital（默认 T）。
   dir: 输出目录。return: manifest 路径或 nil；失败原因用 princ 提示。"
  "字符串或 nil"
  "(at-digital:ai-handover-build '((\"project\" . \"示例工程\")) \"d:/out/ho\")"
  (cond
    ((or (null dir) (not (stringp dir)) (= dir ""))
     (princ "\nat-digital:ai-handover-build: 目录无效。")
     nil)
    ((not (at-digital:--dir-create dir))
     (princ (strcat "\nat-digital:ai-handover-build: 无法创建目录 " dir))
     nil)
    (t (at-digital:--handover-do opts dir))))

;; ---------- 校验 ----------

(defun at-digital:ai-handover-verify (dir / mpath txt man errs checked
                                      arts a rel full dig size hash algo val
                                      rows)
  "AI 入口：校验交付包 manifest 与文件完整性。
   dir: 交付包目录或 manifest.json 路径。
   return: alist ((\"ok\" . T/nil) (\"checked\" . n) (\"errors\" . rows))。"
  "alist"
  "(at-digital:ai-handover-verify \"d:/out/ho\")"
  (if (or (null dir) (not (stringp dir)) (= dir ""))
      (list (cons "ok" nil) (cons "checked" 0)
            (cons "errors" (list (list (cons "path" "")
                                       (cons "reason" "dir-invalid")))))
      (progn
        (setq mpath (if (= ".JSON" (strcase (if (vl-filename-extension dir)
                                               (vl-filename-extension dir) "")))
                        dir
                        (at-digital:--join dir "manifest.json"))
              txt (at-digital:--read-all mpath)
              checked 0 errs nil)
        (cond
          ((null txt)
           (list (cons "ok" nil) (cons "checked" 0)
                 (cons "errors" (list (list (cons "path" mpath)
                                            (cons "reason" "manifest-missing"))))))
          (t
           (setq man (at-digital:json-parse txt))
           (cond
             ((or (null man) (not (listp man)))
              (list (cons "ok" nil) (cons "checked" 0)
                    (cons "errors" (list (list (cons "path" mpath)
                                               (cons "reason" "manifest-invalid-json"))))))
             ((not (= "atlisp.handover.v1" (cdr (assoc "schema" man))))
              (setq errs (cons (list (cons "path" mpath)
                                     (cons "reason" "schema-mismatch")) errs))
              (list (cons "ok" nil) (cons "checked" 0) (cons "errors" (reverse errs))))
             (t
              (foreach key '("generated" "project" "drawing" "artifacts")
                (if (null (assoc key man))
                    (setq errs (cons (list (cons "path" mpath)
                                           (cons "reason" (strcat "missing-" key)))
                                     errs))))
              (setq arts (append (cdr (assoc "artifacts" man))
                                 (cdr (assoc "reports" man))))
              (foreach a arts
                (setq rel (cdr (assoc "path" a))
                      full (if (and rel (stringp rel))
                               (at-digital:--join (vl-filename-directory mpath) rel)
                               "")
                      size (cdr (assoc "size" a))
                      hash (cdr (assoc "hash" a)))
                (setq checked (1+ checked))
                (if (or (null rel) (= rel "") (null (findfile full))
                        (null (vl-file-size full)))
                    (setq errs (cons (list (cons "path" rel)
                                           (cons "reason" "file-missing")) errs))
                    (progn
                      (setq dig (at-digital:file-digest full))
                      (if (or (null dig)
                              (not (equal (cdr (assoc "size" dig)) size)))
                          (setq errs (cons (list (cons "path" rel)
                                                 (cons "reason" "size-mismatch")) errs))
                          (progn
                            (setq val (if (and (listp hash) (assoc "value" hash))
                                          (cdr (assoc "value" hash)) nil))
                            (if (not (equal (cdr (assoc "value" dig)) val))
                                (setq errs (cons (list (cons "path" rel)
                                                       (cons "reason" "hash-mismatch")) errs))))))))
              (list (cons "ok" (if (null errs) T nil))
                    (cons "checked" checked)
                    (cons "errors" (reverse errs))))))))))

;; ---------- 交互 ----------

(defun at-digital:handover-build (/ dir res)
  "交互：输入输出目录并生成交付包。"
  "字符串或 nil"
  "(at-digital:handover-build)"
  (setq dir (getstring T "\n输入交付包输出目录: "))
  (if (or (null dir) (= dir ""))
      (progn (princ "\n已取消。") nil)
      (progn
        (setq res (at-digital:ai-handover-build nil dir))
        (if res (princ (strcat "\n交付包 manifest: " res)))
        res)))

(defun at-digital:handover-verify-ui (/ dir res)
  "交互：输入交付包目录并校验。"
  "alist 或 nil"
  "(at-digital:handover-verify-ui)"
  (setq dir (getstring T "\n输入交付包目录或 manifest.json: "))
  (if (or (null dir) (= dir ""))
      (progn (princ "\n已取消。") nil)
      (progn
        (setq res (at-digital:ai-handover-verify dir))
        (princ (strcat "\n交付包校验 " (if (cdr (assoc "ok" res)) "通过" "失败")
                       "（检查 " (itoa (cdr (assoc "checked" res))) " 项，错误 "
                       (itoa (length (cdr (assoc "errors" res)))) "）"))
        (foreach e (cdr (assoc "errors" res))
          (princ (strcat "\n  " (cdr (assoc "path" e)) ": "
                         (cdr (assoc "reason" e)))))
        res)))

(princ)
