;;; ============================================================
;;; at-digital/digital.lsp — 图纸数字化交付（智改数转网联·数字化转型）
;;; 选择集 → 结构化记录（atlisp.digital.v1）→ JSON 文件 / HTTP 推送。
;;; 入口：at-digital:export / at-digital:push / at-digital:summary（交互）
;;;       at-digital:ai-export / at-digital:ai-push（无交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@digital:endpoint ""
                 "数字化交付平台地址，如 https://example.com/api/digital/deliver")
(@:define-config '@digital:token ""
                 "平台访问令牌（Bearer），只写入请求头，不写日志")
(@:define-config '@digital:export-dir ""
                 "默认导出目录；空则使用图纸所在目录")

(@:add-menus
 '(("数字化交付"
    ("导出 JSON" "(at-digital:export)")
    ("上传平台" "(at-digital:push)")
    ("数据摘要" "(at-digital:summary)"))))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-digital:cfg (key default / v)
  "安全读取配置，失败或为空时返回默认值。"
  "配置值或默认值"
  "(at-digital:cfg '@digital:endpoint \"\")"
  (setq v (vl-catch-all-apply '@::get-config (list key)))
  (if (or (vl-catch-all-error-p v) (null v)) default v))

(defun at-digital:pad2 (n)
  "把 0-99 的整数补成两位字符串。"
  "字符串"
  "(at-digital:pad2 3) => \"03\""
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun at-digital:timestamp (/ c d tm)
  "返回本地时间 ISO 8601 字符串（YYYY-MM-DDTHH:MM:SS）。"
  "字符串"
  "(at-digital:timestamp)"
  (setq c (getvar "CDATE")
        d (fix c)
        tm (fix (* (- c d) 1000000)))
  (strcat (itoa (/ d 10000)) "-"
          (at-digital:pad2 (rem (/ d 100) 100)) "-"
          (at-digital:pad2 (rem d 100)) "T"
          (at-digital:pad2 (/ tm 10000)) ":"
          (at-digital:pad2 (rem (/ tm 100) 100)) ":"
          (at-digital:pad2 (rem tm 100))))

(defun at-digital:point-list (pt)
  "把点转为数值列表（缺 Z 时补 0.0）。"
  "数值列表"
  "(at-digital:point-list '(1.0 2.0 3.0)) => (1.0 2.0 3.0)"
  (list (car pt)
        (cadr pt)
        (if (caddr pt) (caddr pt) 0.0)))

;;; ---------------------------------------------------------------
;;; 结构化记录
;;; ---------------------------------------------------------------

(defun at-digital:attribs (ent / att d tag val res)
  "读取块参照的属性表，返回 ((标签 . 值) ...)；无属性返回 nil。"
  "关联表或 nil"
  "(at-digital:attribs (car (entsel)))"
  (setq att (entnext ent))
  (while (and att (= "ATTRIB" (cdr (assoc 0 (entget att)))))
    (setq d (entget att)
          tag (cdr (assoc 2 d))
          val (cdr (assoc 1 d)))
    (if tag
        (setq res (cons (cons tag (if val val "")) res)))
    (setq att (entnext att)))
  (reverse res))

(defun at-digital:entity-record (ent / d typ rec)
  "把单个图元转为结构化记录（关联表）。"
  "关联表"
  "(at-digital:entity-record (entlast))"
  (setq d (entget ent)
        typ (cdr (assoc 0 d))
        rec (list (cons "handle" (cdr (assoc 5 d)))
                  (cons "type" typ)
                  (cons "layer" (cdr (assoc 8 d)))))
  (cond
    ((= typ "INSERT")
     (setq rec (append rec
                       (list (cons "block" (cdr (assoc 2 d)))
                             (cons "position"
                                   (at-digital:point-list (cdr (assoc 10 d)))))))
     (if (= 1 (cdr (assoc 66 d)))
         (setq rec (append rec
                           (list (cons "attributes" (at-digital:attribs ent)))))))
    ((member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
     (setq rec (append rec
                       (list (cons "text" (cdr (assoc 1 d)))))))
    ((= typ "LINE")
     (setq rec (append rec
                       (list (cons "start"
                                   (at-digital:point-list (cdr (assoc 10 d))))
                             (cons "end"
                                   (at-digital:point-list (cdr (assoc 11 d))))))))
    ((= typ "CIRCLE")
     (setq rec (append rec
                       (list (cons "center"
                                   (at-digital:point-list (cdr (assoc 10 d))))
                             (cons "radius" (cdr (assoc 40 d)))))))
    ((member typ '("LWPOLYLINE" "POLYLINE" "ARC" "ELLIPSE" "SPLINE"))
     (setq rec (append rec
                       (list (cons "start"
                                   (at-digital:point-list (cdr (assoc 10 d))))))))
    (t nil))
  rec)

(defun at-digital:type-counts (ss / i typ counts p)
  "统计选择集内各类型图元数量，返回 ((类型 . 数量) ...)。"
  "关联表"
  "(at-digital:type-counts (ssget \"X\"))"
  (setq i 0 counts nil)
  (if ss
      (while (< i (sslength ss))
        (setq typ (cdr (assoc 0 (entget (ssname ss i)))))
        (setq p (assoc typ counts))
        (if p
            (setq counts (subst (cons typ (1+ (cdr p))) p counts))
          (setq counts (cons (cons typ 1) counts)))
        (setq i (1+ i))))
  (reverse counts))

(defun at-digital:drawing-record (ss / i items)
  "构建整份数字化交付记录（schema atlisp.digital.v1）。"
  "关联表"
  "(at-digital:drawing-record (ssget \"X\"))"
  (setq i 0 items nil)
  (if ss
      (while (< i (sslength ss))
        (setq items (cons (at-digital:entity-record (ssname ss i)) items)
              i (1+ i))))
  (setq items (reverse items))
  (list (cons "schema" "atlisp.digital.v1")
        (cons "generated" (at-digital:timestamp))
        (cons "drawing" (getvar "DWGNAME"))
        (cons "count" (length items))
        (cons "summary" (at-digital:type-counts ss))
        (cons "entities" items)))

;;; ---------------------------------------------------------------
;;; JSON 编码（优先函数库 json:encode；云端缺函数时用内置实现兜底）
;;; ---------------------------------------------------------------
;;; 2026-12-23：autopost 实拍在 CAD 里报 no function definition: JSON:ENCODE ——
;;; 云端函数库的 json:* 只含 parse/encode-from-alist/encode-json-alist/
;;; decode-json-from-string，没有 json:encode（也没有 json:decode/json:escape），
;;; (require 'json:*) 之后仍不可用。交付记录结构固定且简单，内置一份最小编码器
;;; 兜底，保证 ai-export/ai-push 不依赖云端函数库。

(defun at-digital:json-esc (s / i c out)
  "JSON 字符串转义：引号、反斜杠、换行。"
  "字符串"
  "(at-digital:json-esc \"a\\\"b\")"
  (setq i 1 out "")
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (cond
      ((= c "\"") (setq out (strcat out "\\\"")))
      ((= c "\\") (setq out (strcat out "\\\\")))
      ((= (ascii c) 10) (setq out (strcat out "\\n")))
      ((= (ascii c) 13) (setq out (strcat out "\\r")))
      (t (setq out (strcat out c))))
    (setq i (1+ i)))
  out)

(defun at-digital:alist-p (v / ok)
  "判断是否为可编码成 JSON 对象的关联表（键为字符串或符号）。"
  "T 或 nil"
  "(at-digital:alist-p '((\"a\" . 1))) => T"
  (setq ok T)
  (foreach p v
    (if (not (and (vl-consp p)
                  (or (stringp (car p)) (= (type (car p)) 'SYM))))
        (setq ok nil)))
  (and ok v))

(defun at-digital:json-encode (data / num enc out)
  "内置 JSON 编码：nil/T/数字/字符串/符号/关联表/嵌套列表。"
  "字符串"
  "(at-digital:json-encode '((\"n\" . 1) (\"s\" . \"a\"))) => \"{\\\"n\\\":1,\\\"s\\\":\\\"a\\\"}\""
  (defun num (n / s)
    (if (= n (fix n))
        (itoa (fix n))
      (progn
        (setq s (rtos n 2 8))
        (while (and (> (strlen s) 0)
                    (= (substr s (strlen s) 1) "0"))
          (setq s (substr s 1 (1- (strlen s)))))
        (if (and (> (strlen s) 0)
                 (= (substr s (strlen s) 1) "."))
            (setq s (substr s 1 (1- (strlen s)))))
        s)))
  (defun enc (v)
    (cond
      ((null v) "null")
      ((eq v 'T) "true")
      ((numberp v) (num v))
      ((stringp v) (strcat "\"" (at-digital:json-esc v) "\""))
      ((= (type v) 'SYM) (strcat "\"" (vl-symbol-name v) "\""))
      ((listp v)
       (if (at-digital:alist-p v)
           (progn
             (setq out "")
             (foreach p v
               (setq out (strcat out
                                 (if (= out "") "" ",")
                                 "\""
                                 (at-digital:json-esc
                                  (if (stringp (car p)) (car p)
                                    (vl-symbol-name (car p))))
                                 "\":" (enc (cdr p)))))
             (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",") (enc x))))
           (strcat "[" out "]"))))
      (t (strcat "\"" (at-digital:json-esc (vl-princ-to-string v)) "\""))))
  (enc data))

(defun at-digital:json-encoder (/ r)
  "返回可用的 JSON 编码函数符号：优先函数库 json:encode（尝试 require 加载），
否则用内置 at-digital:json-encode 兜底。"
  "符号"
  "(apply (at-digital:json-encoder) (list '((\"a\" . 1))))"
  (if (null json:encode)
      (progn
        (setq r (vl-catch-all-apply 'require (list 'json:*)))
        (if (vl-catch-all-error-p r)
            (princ (strcat "\nat-digital: 函数库加载失败："
                           (vl-catch-all-error-message r)
                           "（改用内置编码器）")))))
  (if (null json:encode) 'at-digital:json-encode 'json:encode))

;;; ---------------------------------------------------------------
;;; 导出与上传
;;; ---------------------------------------------------------------

(defun at-digital:open-write (path / fp)
  "以 UTF-8 写方式打开文件；CAD 不支持编码参数时回退默认编码。"
  "文件对象或 nil"
  "(at-digital:open-write \"d:/out/a.json\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-digital:ai-export (ss path / rec enc json fp dir)
  "把选择集导出为 JSON 文件，返回文件路径；失败返回 nil。"
  "字符串或 nil"
  "(at-digital:ai-export (ssget \"X\") \"D:/out/drawing.json\")"
  (setq enc (at-digital:json-encoder))
  (if (and ss path (stringp path) (> (strlen path) 0))
      (progn
        (setq dir (vl-filename-directory path))
        (if (and dir (> (strlen dir) 0) (not (findfile dir)))
            (vl-mkdir dir))
        (setq rec (at-digital:drawing-record ss)
              json (apply enc (list rec)))
        (if (setq fp (at-digital:open-write path))
            (progn (write-line json fp) (close fp) path)
          (progn (princ "\nat-digital: 无法写入文件。") nil)))
    (progn
      (princ "\nat-digital: 选择集或路径无效。")
      nil)))

(defun at-digital:ai-push (ss url token / enc target body headers resp)
  "把选择集结构化记录 POST 到平台，返回响应文本；失败返回 nil。"
  "字符串或 nil"
  "(at-digital:ai-push (ssget \"X\") \"https://example.com/deliver\" \"token\")"
  (if (null net:http-request) (require 'net:*))
  (setq enc (at-digital:json-encoder))
  (setq target (if (and url (stringp url) (> (strlen url) 0))
                   url
                 (at-digital:cfg '@digital:endpoint "")))
  (if (and ss target (stringp target) (> (strlen target) 0))
      (progn
        (setq body (apply enc (list (at-digital:drawing-record ss))))
        (setq token (if (and token (stringp token) (> (strlen token) 0))
                        token
                      (at-digital:cfg '@digital:token "")))
        (if (and token (stringp token) (> (strlen token) 0))
            (setq headers
                  (list (cons "Authorization" (strcat "Bearer " token)))))
        (setq resp (net:http-request "POST" target body
                                     "application/json" headers 30))
        (if resp
            resp
          (progn (princ "\nat-digital: 上传失败或无响应。") nil)))
    (progn (princ "\nat-digital: 选择集或平台地址无效。") nil)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-digital:pick (/ ss)
  "交互选择对象；直接回车时返回整图。"
  "选择集或 nil"
  "(at-digital:pick)"
  (setq ss (ssget "选择要交付的对象 <全部>: "))
  (if (null ss) (setq ss (ssget "X")))
  ss)

(defun at-digital:export (/ ss path dir)
  "交互：选择对象并导出 JSON 文件。"
  "文件路径或 nil"
  "(at-digital:export)"
  (setq ss (at-digital:pick))
  (if (null ss)
      (progn (princ "\nat-digital: 未选择到对象。") nil)
    (progn
      (setq dir (at-digital:cfg '@digital:export-dir ""))
      (if (or (null dir) (= dir ""))
          (setq dir (getvar "DWGPREFIX")))
      (setq path (getfiled "保存数字化交付 JSON"
                           (strcat dir
                                   (vl-filename-base (getvar "DWGNAME"))
                                   ".digital.json")
                           "json" 1))
      (if path
          (progn
            (princ (strcat "\nat-digital: 已导出 " path))
            (at-digital:ai-export ss path))
        nil))))

(defun at-digital:push (/ ss url resp)
  "交互：选择对象并上传到配置的平台。"
  "响应文本或 nil"
  "(at-digital:push)"
  (setq ss (at-digital:pick))
  (if (null ss)
      (progn (princ "\nat-digital: 未选择到对象。") nil)
    (progn
      (setq url (at-digital:cfg '@digital:endpoint ""))
      (if (or (null url) (= url ""))
          (setq url (getstring "\n输入平台地址: ")))
      (setq resp (at-digital:ai-push ss url nil))
      (if resp
          (progn (princ (strcat "\nat-digital: 上传成功: " resp)) resp)
        nil))))

(defun at-digital:summary (/ ss counts)
  "交互：显示当前图纸的结构化数据摘要。"
  "关联表或 nil"
  "(at-digital:summary)"
  (setq ss (at-digital:pick))
  (if ss
      (progn
        (setq counts (at-digital:type-counts ss))
        (princ (strcat "\n对象总数: " (itoa (sslength ss))))
        (foreach p counts
          (princ (strcat "\n  " (car p) ": " (itoa (cdr p)))))
        (princ)
        counts)
    nil))
