;;; std-details/std-meta.lsp — 标准节点元数据 / 审核状态 / 检索与导出
;;; 字符串键 alist；不改变 *std-catalog* 8 元组结构，旧 std:search/info/insert 保持兼容。
;;; 状态：candidate（候选）→ reviewed（已审）→ approved（已批准）；
;;; 标准节点仅作参考，正式施工前须项目专业负责人按现行规范复核。

(setq *std-meta-statuses* '("candidate" "reviewed" "approved"))

(defun std:--meta-opt (opts key default / pair found)
  "取 opts 字符串键值（兼容 alist / plist 风格）。"
  "值"
  "(std:--meta-opt '((\"status\" . \"reviewed\")) \"status\" nil)"
  (if (listp opts)
      (progn
        (setq found nil)
        (foreach pair opts
          (if (and (listp pair)
                   (or (equal (car pair) key) (equal (car pair) (strcase key))))
              (setq found (cdr pair))))
        (if found found default))
      default))

(defun std:--meta-ts (/ d)
  "当前日期时间字符串（YYYY-MM-DD HH:MM:SS 粗略）。"
  "字符串"
  "(std:--meta-ts)"
  (setq d (getvar "CDATE"))
  (if (and d (> d 0))
      (strcat (substr (rtos d 2 6) 1 4) "-" (substr (rtos d 2 6) 5 2)
              "-" (substr (rtos d 2 6) 7 2) " "
              (substr (rtos d 2 6) 10 2) ":" (substr (rtos d 2 6) 12 2)
              ":" (substr (rtos d 2 6) 14 2))
      (rtos (getvar "CDATE") 2 6)))

(defun std:--meta-row (id)
  "按 ID 取目录行，未找到返回 nil。"
  "list 或 nil"
  "(std:--meta-row \"PAV-TPZ-PED-001\")"
  (if (boundp '*std-catalog*)
      (assoc (strcase id) (mapcar '(lambda (r) (cons (strcase (car r)) r)) *std-catalog*))))

(defun std:--meta-default (id / row)
  "构造节点的缺省元数据 alist。"
  "alist"
  "(std:--meta-default \"PAV-TPZ-PED-001\")"
  (setq row (std:find id))
  (if row
      (list (cons "id" (car row))
            (cons "name" (cadr row))
            (cons "discipline" (caddr row))
            (cons "category" (cadddr row))
            (cons "tags" (nth 4 row))
            (cons "description" (nth 5 row))
            (cons "params" (nth 6 row))
            (cons "quantity" (nth 7 row))
            (cons "status" "candidate")
            (cons "version" (if (boundp '*std-version*) *std-version* "0.1.0"))
            (cons "source" "std-details")
            (cons "reviewed_by" nil)
            (cons "reviewed_at" nil)
            (cons "note" ""))))

(defun std:meta-init (/ out row m)
  "初始化全部节点的元数据表（保留已有状态/审核信息）。"
  "alist"
  "(std:meta-init)"
  (if (boundp '*std-catalog*)
      (progn
        (setq out nil)
        (foreach row *std-catalog*
          (setq m (cdr (assoc (car row) *std-meta*)))
          (if (null m) (setq m (std:--meta-default (car row))))
          (setq out (cons (cons (car row) m) out)))
        (setq *std-meta* (reverse out))))
  *std-meta*)

(defun std:meta-get (id / m)
  "取节点元数据 alist；节点不存在返回 nil。"
  "alist 或 nil"
  "(std:meta-get \"PAV-TPZ-PED-001\")"
  (if (null *std-meta*) (std:meta-init))
  (setq m (cdr (assoc id *std-meta*)))
  (if (null m)
      (setq m (std:--meta-default id)))
  m)

(defun std:meta-set (id key val / m)
  "设置节点元数据字段 KEY=VAL，返回更新后的元数据 alist。
允许字段：status/version/source/reviewed_by/reviewed_at/note。
status 仅支持 candidate/reviewed/approved；切到 reviewed/approved 时若未填
reviewed_at 自动补当前时间。失败返回 nil。"
  "alist 或 nil"
  "(std:meta-set \"PAV-TPZ-PED-001\" \"status\" \"reviewed\")"
  (setq m (std:meta-get id))
  (if (null m)
      nil
      (progn
        (setq key (vl-princ-to-string key)
              val (if (null val) "" (vl-princ-to-string val)))
        (cond
          ((= key "status")
           (if (not (member val *std-meta-statuses*))
               (progn (princ (strcat "\nstd:meta-set: 非法状态 " val)) nil)
               (progn
                 (setq m (std:--meta-assoc m "status" val))
                 (if (and (member val '("reviewed" "approved"))
                          (or (null (cdr (assoc "reviewed_at" m)))
                              (= "" (cdr (assoc "reviewed_at" m)))))
                     (setq m (std:--meta-assoc m "reviewed_at" (std:--meta-ts))))
                 (setq *std-meta* (std:--meta-put id m))
                 m)))
          ((member key '("version" "source" "reviewed_by" "reviewed_at" "note"))
           (setq m (std:--meta-assoc m key val))
           (setq *std-meta* (std:--meta-put id m))
           m)
          (t (princ (strcat "\nstd:meta-set: 不支持字段 " key)) nil)))))

(defun std:--meta-assoc (alist key val / out pair)
  "返回替换/追加 KEY 后的 alist。"
  "alist"
  "(std:--meta-assoc nil \"status\" \"reviewed\")"
  (setq out nil)
  (foreach pair alist
    (setq out (cons (if (equal (car pair) key) (cons key val) pair) out)))
  (reverse (if (assoc key out) out (cons (cons key val) out))))

(defun std:--meta-put (id m / out pair)
  "把 ID 的元数据写回 *std-meta*。"
  "alist"
  "(std:--meta-put \"PAV-TPZ-PED-001\" (std:meta-get \"PAV-TPZ-PED-001\"))"
  (setq out nil)
  (foreach pair *std-meta*
    (setq out (cons (if (equal (car pair) id) (cons id m) pair) out)))
  (if (not (assoc id out)) (setq out (cons (cons id m) out)))
  (reverse out))

(defun std:--meta-match-p (m kw / k hit)
  "元数据是否匹配关键词（ID/名称/专业/类别/标签/说明）。"
  "T / nil"
  "(std:--meta-match-p (std:meta-get \"PAV-TPZ-PED-001\") \"铺装\")"
  (setq k (strcase (if kw kw "")))
  (if (= k "")
      T
      (progn
        (setq hit nil)
        (foreach f '("id" "name" "discipline" "category" "description")
          (if (and (null hit) (vl-string-search k (strcase (vl-princ-to-string (cdr (assoc f m))))))
              (setq hit T)))
        (if (and (null hit) (listp (cdr (assoc "tags" m))))
            (foreach tx (cdr (assoc "tags" m))
              (if (vl-string-search k (strcase (vl-princ-to-string t))) (setq hit T))))
        hit)))

(defun std:meta-filter (kw status limit / out n m)
  "按关键词/状态筛选节点元数据，返回元数据 alist 列表。"
  "list"
  "(std:meta-filter \"铺装\" \"candidate\" 10)"
  (std:meta-init)
  (setq out nil n 0)
  (foreach row *std-catalog*
    (setq m (std:meta-get (car row)))
    (if (and (or (null status) (= status "") (equal (cdr (assoc "status" m)) status))
             (std:--meta-match-p m kw))
        (if (or (null limit) (<= limit 0) (< n limit))
            (progn (setq out (cons m out) n (1+ n))))))
  (reverse out))

(defun std:ai-search (kw opts / status limit)
  "AI 调用入口：标准节点检索（元数据级）。
opts 字符串键：status（candidate/reviewed/approved）、limit（默认 20）。
返回 ((id name discipline category status version tags ...) ...)，失败返回 nil。"
  "list 或 nil"
  "(std:ai-search \"铺装\" '((\"status\" . \"candidate\") (\"limit\" . 10)))"
  (setq status (std:--meta-opt opts "status" nil)
        limit (std:--meta-opt opts "limit" 20))
  (if (and (stringp status) (= status "")) (setq status nil))
  (std:meta-filter kw status limit))

(defun std:--meta-json-esc (s / out i n ch c)
  "JSON 转义（含引号）。"
  "字符串"
  "(std:--meta-json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond ((= c 34) "\\\"") ((= c 92) "\\\\")
                                ((= c 10) "\\n") ((= c 13) "\\r")
                                ((= c 9) "\\t") ((< c 32) " ") (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun std:--meta-json (v / out)
  "极简 JSON 编码（字符串/数字/nil/字符串键 alist/列表）。"
  "字符串"
  "(std:--meta-json '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= (type v) 'STR) (std:--meta-json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= (type v) 'SYM) (std:--meta-json-esc (vl-symbol-name v)))
    ((listp v)
     (if (and (vl-consp v) (vl-consp (car v))
              (equal (type (caar v)) 'STR))
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (std:--meta-json-esc (car p)) ":"
                               (std:--meta-json (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",") (std:--meta-json x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun std:--meta-write (path text / fp)
  "UTF-8 写文件，返回路径或 nil。"
  "字符串或 nil"
  "(std:--meta-write \"d:/tmp/a.txt\" \"x\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil
      (progn (write-line text fp) (close fp) path)))

(defun std:--csv-tags (tags / out)
  "标签列表拼成 | 分隔字符串。"
  "字符串"
  "(std:--csv-tags '(\"a\" \"b\"))"
  (setq out "")
  (foreach tx tags
    (setq out (if (= out "") (vl-princ-to-string tx)
                 (strcat out "|" (vl-princ-to-string tx)))))
  out)

(defun std:export-catalog (path opts / fmt rows fp m)
  "导出节点元数据目录（CSV 或 JSON，按扩展名自动判断），返回路径或 nil。
opts 字符串键：status（可选筛选）。"
  "字符串或 nil"
  "(std:export-catalog \"d:/out/std.json\" nil)"
  (setq fmt (strcase (vl-filename-extension (if path path "")))
        rows (std:meta-filter nil (std:--meta-opt opts "status" nil) nil))
  (cond
    ((or (null path) (= path ""))
     (princ "\nstd:export-catalog: 路径无效。")
     nil)
    ((member fmt '(".JSON" ".JSN"))
     (std:--meta-write path (std:--meta-json rows)))
    (t
     (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
     (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
     (cond
       ((or (null fp) (vl-catch-all-error-p fp))
        (princ (strcat "\nstd:export-catalog: 无法写入 " path))
        nil)
       (t
        (write-line "id,name,discipline,category,status,version,source,reviewed_by,reviewed_at,tags" fp)
        (foreach m rows
          (write-line
           (strcat (cdr (assoc "id" m)) ",\""
                   (cdr (assoc "name" m)) "\","
                   (cdr (assoc "discipline" m)) ","
                   (cdr (assoc "category" m)) ","
                   (cdr (assoc "status" m)) ","
                   (cdr (assoc "version" m)) ","
                   (cdr (assoc "source" m)) ","
                   (if (cdr (assoc "reviewed_by" m)) (cdr (assoc "reviewed_by" m)) "") ","
                   (if (cdr (assoc "reviewed_at" m)) (cdr (assoc "reviewed_at" m)) "") ","
                   (std:--csv-tags (cdr (assoc "tags" m))))
           fp))
        (close fp)
        path)))))

(defun std:ai-export-review (path / rows)
  "AI 入口：导出标准节点审核清单（CSV），返回路径或 nil。"
  "字符串或 nil"
  "(std:ai-export-review \"d:/out/std-review.csv\")"
  (setq rows (std:meta-filter nil nil nil))
  (std:export-catalog path nil))

(if (null *std-meta*) (setq *std-meta* nil))
(std:meta-init)
