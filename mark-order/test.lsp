;; mark-order/test.lsp — 纯逻辑自测（不依赖 CAD 图元/交互，不加入包 :FILES）
;; 用法（CAD 中，先安装/加载 mark-order 包）:
;;   (load "mark-order/test.lsp")
;;   (mark-order:test-run)
;; 返回值：T 全部通过 / nil 有失败。

(setq mark-order:*test-pass* 0
      mark-order:*test-fail* 0
      mark-order:*test-fails* nil)

(defun mark-order:test-check (name cond)
  "内部：记录一条断言结果，返回 T 或 nil。"
  "T 或 nil"
  "(mark-order:test-check \"示例\" T)"
  (if cond
    (progn (setq mark-order:*test-pass* (1+ mark-order:*test-pass*)) T)
    (progn
      (setq mark-order:*test-fail* (1+ mark-order:*test-fail*)
            mark-order:*test-fails* (cons name mark-order:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun mark-order:test-run (/ old-matchs old-notmatchs r)
  "运行 mark-order 纯逻辑自测，返回 T 表示全部通过，nil 表示有失败。"
  "T 或 nil"
  "(mark-order:test-run)"
  (setq mark-order:*test-pass* 0
        mark-order:*test-fail* 0
        mark-order:*test-fails* nil)
  (princ "\n=== mark-order 纯逻辑自测 ===")

  ;; 保存用户配置，测试结束后恢复
  (setq old-matchs (@:get-config 'mark-order:matchs)
        old-notmatchs (@:get-config 'mark-order:notmatchs))

  ;; 默认配置：*M*,*C*，排除 *MM*,*CC*,*%C*
  (@:set-config 'mark-order:matchs "*M*,*C*")
  (@:set-config 'mark-order:notmatchs "*MM*,*CC*,*%C*")
  (mark-order:test-check "默认匹配 M1" (mark-order:check-str "M1"))
  (mark-order:test-check "默认匹配 C2" (mark-order:check-str "C2"))
  (mark-order:test-check "默认小写 m3" (mark-order:check-str "m3"))
  (mark-order:test-check "默认排除 MM" (null (mark-order:check-str "MM")))
  (mark-order:test-check "默认排除 CC" (null (mark-order:check-str "CC")))
  (mark-order:test-check "默认排除 %C" (null (mark-order:check-str "%C")))
  (mark-order:test-check "默认不匹配 X1" (null (mark-order:check-str "X1")))
  (mark-order:test-check "非字符串返回 nil" (null (mark-order:check-str nil)))

  ;; 自定义配置：通配符前缀 + 排除
  (@:set-config 'mark-order:matchs "A*,*B*")
  (@:set-config 'mark-order:notmatchs "AB*,*BB*")
  (mark-order:test-check "自定义匹配 A1" (mark-order:check-str "A1"))
  (mark-order:test-check "自定义匹配 XB" (mark-order:check-str "XB"))
  (mark-order:test-check "自定义排除 AB1" (null (mark-order:check-str "AB1")))
  (mark-order:test-check "自定义排除 BB" (null (mark-order:check-str "BB")))
  (mark-order:test-check "自定义不匹配 Z9" (null (mark-order:check-str "Z9")))

  ;; 恢复配置
  (@:set-config 'mark-order:matchs old-matchs)
  (@:set-config 'mark-order:notmatchs old-notmatchs)

  (setq r (zerop mark-order:*test-fail*))
  (princ (strcat "\n结果: " (itoa mark-order:*test-pass*) " 通过 / "
                 (itoa mark-order:*test-fail*) " 失败"))
  (if (not r)
    (princ (strcat "\n失败项: "
                   (apply 'strcat
                          (mapcar '(lambda (x) (strcat x " "))
                                  (reverse mark-order:*test-fails*))))))
  (princ)
  r)

(princ "\n;; mark-order tests loaded. Run (mark-order:test-run).\n")
