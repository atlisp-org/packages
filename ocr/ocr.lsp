;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'ocr:first 用于 应用包 ocr 的 第一个配置项 first 
(@:define-config 'ocr:first "我是配置项 ocr:first 的值" "这个配置项的用途说明。")
;; (@:get-config 'ocr:first) ;; 获取配置顶的值
;; (@:set-config 'ocr:first  "新设的值") ;; 设置配置顶的值
;; OCR 服务地址（默认与 routes.py 挂载在 /ocr 前缀下的路由一致）
(@:define-config 'ocr:service-url "http://localhost:5000/ocr/ocr" "OCR 服务接口地址（完整 URL，POST JSON: {\"filepath\":\"...\"}）。")
;; 向系统中添加菜单 
(@:add-menu "ocr" "识别文字" "(ocr:viewport)" )

(defun ocr:json-escape (s / i c out)
  "把字符串中的反斜杠和双引号转义，用于拼 JSON 字符串值；非字符串按空串处理。"
  "转义后的字符串"
  "(ocr:json-escape \"a\\\"b\")"
  (if (not (stringp s)) (setq s ""))
  (setq i 1 out "")
  (repeat (strlen s)
    (setq c (substr s i 1))
    (setq out (strcat out
                      (cond ((= c "\\") "\\\\")
                            ((= c "\"") "\\\"")
                            (t c))))
    (setq i (1+ i)))
  out)

(defun ocr:make-request (filepath)
  "构造 OCR 服务的 JSON 请求体（纯函数，不发送请求）。"
  "JSON 字符串，例如 {\"filepath\":\"/tmp/a.BMP\"}"
  "(ocr:make-request \"/tmp/a.BMP\")"
  (strcat "{\"filepath\":\"" (ocr:json-escape filepath) "\"}"))

(defun ocr:service-url (/ url)
  "返回当前 OCR 服务地址；配置为空时回退到默认 localhost:5000/ocr/ocr。"
  "服务地址字符串"
  "(ocr:service-url)"
  (setq url (@:get-config 'ocr:service-url))
  (if (and url (stringp url) (/= url ""))
    url
    "http://localhost:5000/ocr/ocr"))

(defun ocr:viewport (/ sset req out filepath)
  (@::prompt '("识别当前视口中的文字"))
  ;; 以下部分为你为实现某一功能所编写的代码。
  (setq sset (vla-Add (vla-get-SelectionSets *doc*) (strcat "TEST_OCR1"  (@::timestamp))))
  (vla-SelectOnScreen sset)
  (setq out (strcat @::*prefix* "tmp/ocr"))
  (vla-export *DOC* out "BMP" sset)
  (setq filepath (@::path-unix-format (strcat out ".BMP")))
  (setq req (@::postjson (ocr:service-url) (ocr:make-request filepath)))
  (vla-delete sset)
  (princ req)
  req
  )
