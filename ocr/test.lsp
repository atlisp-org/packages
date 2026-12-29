;; ocr/test.lsp — 纯逻辑自测（不依赖 CAD 图元/交互/OCR 服务，不加入包 :FILES）
;; 用法（CAD 中，先安装/加载 ocr 包）:
;;   (load "ocr/test.lsp")
;;   (ocr:test-run)
;; 返回值：T 全部通过 / nil 有失败。

(setq ocr:*test-pass* 0
      ocr:*test-fail* 0
      ocr:*test-fails* nil)

(defun ocr:test-check (name cond)
  "内部：记录一条断言结果，返回 T 或 nil。"
  "T 或 nil"
  "(ocr:test-check \"示例\" T)"
  (if cond
    (progn (setq ocr:*test-pass* (1+ ocr:*test-pass*)) T)
    (progn
      (setq ocr:*test-fail* (1+ ocr:*test-fail*)
            ocr:*test-fails* (cons name ocr:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun ocr:test-run (/ old-url r)
  "运行 ocr 纯逻辑自测，返回 T 表示全部通过，nil 表示有失败。"
  "T 或 nil"
  "(ocr:test-run)"
  (setq ocr:*test-pass* 0
        ocr:*test-fail* 0
        ocr:*test-fails* nil)
  (princ "\n=== ocr 纯逻辑自测 ===")

  ;; 保存用户配置，测试结束后恢复
  (setq old-url (@:get-config 'ocr:service-url))

  ;; JSON 转义与请求体构造
  (ocr:test-check "普通路径请求体"
                  (= (ocr:make-request "/tmp/a.BMP")
                     "{\"filepath\":\"/tmp/a.BMP\"}"))
  (ocr:test-check "Windows 路径请求体"
                  (= (ocr:make-request "C:/tmp/ocr.BMP")
                     "{\"filepath\":\"C:/tmp/ocr.BMP\"}"))
  (ocr:test-check "反斜杠转义"
                  (= (ocr:json-escape "a\\b") "a\\\\b"))
  (ocr:test-check "双引号转义"
                  (= (ocr:json-escape "a\"b") "a\\\"b"))
  (ocr:test-check "混合转义"
                  (= (ocr:make-request "a\\b\"c")
                     "{\"filepath\":\"a\\\\b\\\"c\"}"))
  (ocr:test-check "nil 视为空串"
                  (= (ocr:make-request nil)
                     "{\"filepath\":\"\"}"))
  (ocr:test-check "非字符串转义为空串"
                  (= (ocr:json-escape 123) ""))

  ;; 服务地址配置与默认回退
  (@:set-config 'ocr:service-url "http://127.0.0.1:5000/ocr/ocr")
  (ocr:test-check "读取自定义服务地址"
                  (= (ocr:service-url) "http://127.0.0.1:5000/ocr/ocr"))
  (@:set-config 'ocr:service-url "")
  (ocr:test-check "空地址回退默认"
                  (= (ocr:service-url) "http://localhost:5000/ocr/ocr"))

  ;; 恢复配置
  (if (and old-url (stringp old-url) (/= old-url ""))
    (@:set-config 'ocr:service-url old-url)
    (@:set-config 'ocr:service-url "http://localhost:5000/ocr/ocr"))

  (setq r (zerop ocr:*test-fail*))
  (princ (strcat "\n结果: " (itoa ocr:*test-pass*) " 通过 / "
                 (itoa ocr:*test-fail*) " 失败"))
  (if (not r)
    (princ (strcat "\n失败项: "
                   (apply 'strcat
                          (mapcar '(lambda (x) (strcat x " "))
                                  (reverse ocr:*test-fails*))))))
  (princ)
  r)

(princ "\n;; ocr tests loaded. Run (ocr:test-run).\n")
