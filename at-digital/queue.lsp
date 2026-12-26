;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-digital/queue.lsp — 离线上传队列（断网/上传失败时落盘，恢复后补传）
;; 依赖 digital.lsp（JSON/配置/记录）与 handover.lsp（json-parse/工具）。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@digital:queue-file "" "离线队列文件路径；空=图纸目录下 .atlisp-digital-queue.jsonl")

(@:add-menus
 '(("数字化交付"
    ("离线队列" "(at-digital:queue-list-ui)"))))

(defun at-digital:--queue-path (/ f)
  "当前离线队列文件路径。"
  "字符串"
  "(at-digital:--queue-path)"
  (setq f (@:get-config '@digital:queue-file))
  (if (and (stringp f) (/= f ""))
      f
      (at-digital:--join (getvar "DWGPREFIX")
                         ".atlisp-digital-queue.jsonl")))

(defun at-digital:--open-append (path / fp)
  "以追加方式打开文件（优先 UTF-8）。"
  "文件对象或 nil"
  "(at-digital:--open-append \"d:/out/q.jsonl\")"
  (setq fp (vl-catch-all-apply 'open (list path "a" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "a"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-digital:--net-post (url body headers / r)
  "POST 请求（net 函数不可用或失败时返回 nil，不抛未捕获错误）。"
  "字符串或 nil"
  "(at-digital:--net-post \"http://127.0.0.1/post\" \"{}\" nil)"
  (if (member 'net:http-request
              (vl-catch-all-apply 'atoms-family
                                  (list 1 '("NET:HTTP-REQUEST"))))
      (progn
        (setq r (vl-catch-all-apply
                 'net:http-request
                 (list "POST" url body "application/json" headers 30)))
        (if (and r (not (vl-catch-all-error-p r))) r nil))
      nil))

(defun at-digital:--queue-lines (/ path fp line res)
  "读取队列所有非空行。"
  "字符串列表"
  "(at-digital:--queue-lines)"
  (setq path (at-digital:--queue-path)
        fp (at-digital:--open-read path)
        res nil)
  (if fp
      (progn
        (while (setq line (read-line fp))
          (setq line (vl-string-trim " \t\r\n" line))
          (if (/= line "") (setq res (cons line res))))
        (close fp)))
  (reverse res))

(defun at-digital:--queue-write (lines / path fp)
  "重写队列文件（空列表则清空）。"
  "T 或 nil"
  "(at-digital:--queue-write nil)"
  (setq path (at-digital:--queue-path)
        fp (at-digital:open-write path))
  (if (null fp)
      nil
      (progn
        (foreach line lines
          (write-line line fp))
        (close fp)
        T)))

(defun at-digital:ai-queue-add (ss url token / enc target body resp qpath
                                 lines item json fp count headers tok)
  "AI 入口：尝试上传；失败则把请求写入本地离线队列（不保存 token）。
   ss: 选择集/nil=全图；url/token 可 nil（取配置）。
   return: ((\"queued\" . 0/1) (\"sent\" . T/nil) (\"count\" . n)
            (\"response\" . resp/nil) (\"queue\" . path))。"
  "alist 或 nil"
  "(at-digital:ai-queue-add nil \"http://127.0.0.1:9/x\" nil)"
  (setq enc (at-digital:json-encoder)
        qpath (at-digital:--queue-path)
        target (if (and url (stringp url) (> (strlen url) 0))
                   url
                   (at-digital:cfg '@digital:endpoint "")))
  (if (or (null ss) (null target) (not (stringp target)) (= target ""))
      (progn (princ "\nat-digital:ai-queue-add: 选择集或 URL 无效。") nil)
      (progn
        (setq body (apply enc (list (at-digital:drawing-record ss)))
              tok (if (and token (stringp token) (> (strlen token) 0))
                      token
                      (at-digital:cfg '@digital:token ""))
              headers (if (and tok (stringp tok) (> (strlen tok) 0))
                          (list (cons "Authorization" (strcat "Bearer " tok)))
                          nil))
        (setq resp (at-digital:--net-post target body headers))
        (if resp
            (list (cons "queued" 0)
                  (cons "sent" T)
                  (cons "count" (length (at-digital:--queue-lines)))
                  (cons "response" resp)
                  (cons "queue" qpath))
            (progn
              (setq item (list (cons "time" (at-digital:timestamp))
                               (cons "url" target)
                               (cons "body" body))
                    json (apply enc (list item))
                    lines (at-digital:--queue-lines)
                    lines (append lines (list json))
                    fp (at-digital:--open-append qpath))
              (if (null fp)
                  (progn (princ (strcat "\nat-digital:ai-queue-add: 无法写队列 " qpath)) nil)
                  (progn
                    (write-line json fp)
                    (close fp)
                    (list (cons "queued" 1)
                          (cons "sent" nil)
                          (cons "count" (length lines))
                          (cons "response" nil)
                          (cons "queue" qpath)))))))))

(defun at-digital:ai-queue-list (/ lines items it old path)
  "AI 入口：列出离线队列条数与摘要。"
  "alist"
  "(at-digital:ai-queue-list)"
  (setq lines (at-digital:--queue-lines)
        path (at-digital:--queue-path)
        items nil)
  (foreach line lines
    (setq it (at-digital:json-parse line))
    (if (listp it)
        (setq items (cons (list (cons "time" (if (assoc "time" it)
                                                 (cdr (assoc "time" it)) ""))
                                (cons "url" (if (assoc "url" it)
                                                (cdr (assoc "url" it)) ""))
                                (cons "body-size"
                                      (if (and (assoc "body" it)
                                               (stringp (cdr (assoc "body" it))))
                                          (strlen (cdr (assoc "body" it)))
                                          0)))
                          items))
        (setq items (cons (list (cons "time" "")
                                (cons "url" "")
                                (cons "body-size" 0))
                          items))))
  (list (cons "path" path)
        (cons "count" (length lines))
        (cons "items" (reverse items))))

(defun at-digital:ai-queue-flush (url token / lines total sent failed kept
                                  errors it target body resp line n headers)
  "AI 入口：逐条补传离线队列；成功出队，失败保留并记录。
   url/token 可 nil（条目的 url 优先，url 参数为回退）。
   return: ((\"sent\" . n) (\"remaining\" . m) (\"failed\" . k)
            (\"errors\" . rows) (\"queue\" . path))。"
  "alist 或 nil"
  "(at-digital:ai-queue-flush \"http://127.0.0.1:9/x\" nil)"
  (setq lines (at-digital:--queue-lines)
        total (length lines)
        sent 0 failed 0 kept nil errors nil
        n 0
        headers (if (and token (stringp token) (/= token ""))
                    (list (cons "Authorization" (strcat "Bearer " token)))
                    nil))
  (foreach line lines
    (setq n (1+ n)
          it (at-digital:json-parse line))
    (if (not (listp it))
        (progn
          (setq failed (1+ failed)
                kept (cons line kept)
                errors (cons (list (cons "index" n)
                                   (cons "reason" "invalid-json"))
                             errors)))
        (progn
          (setq target (cdr (assoc "url" it))
                body (cdr (assoc "body" it)))
          (if (or (null target) (= target "") (null body))
              (setq target (if (and url (stringp url)) url "")))
          (if (or (null target) (= target ""))
              (progn
                (setq failed (1+ failed)
                      kept (cons line kept)
                      errors (cons (list (cons "index" n)
                                         (cons "reason" "url-missing"))
                                   errors)))
              (progn
                (setq resp (at-digital:--net-post target body headers))
                (if resp
                    (setq sent (1+ sent))
                    (setq failed (1+ failed)
                          kept (cons line kept)
                          errors (cons (list (cons "index" n)
                                             (cons "reason" "post-failed"))
                                       errors))))))))
  (if (null kept)
      (at-digital:--queue-write nil)
      (at-digital:--queue-write (reverse kept)))
  (list (cons "sent" sent)
        (cons "remaining" (length kept))
        (cons "failed" failed)
        (cons "errors" (reverse errors))
        (cons "queue" (at-digital:--queue-path))))

(defun at-digital:queue-list-ui (/ res)
  "交互：显示离线队列摘要。"
  "alist"
  "(at-digital:queue-list-ui)"
  (setq res (at-digital:ai-queue-list))
  (princ (strcat "\n离线队列 " (cdr (assoc "count" res)) " 条："
                 (cdr (assoc "path" res))))
  (foreach it (cdr (assoc "items" res))
    (princ (strcat "\n  " (cdr (assoc "time" it)) " "
                   (cdr (assoc "url" it)) " ("
                   (itoa (cdr (assoc "body-size" it))) " chars)")))
  res)

(princ)
