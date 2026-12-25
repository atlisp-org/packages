;;; 演示案例 03：AI 审图 / 图纸治理
;;; 入口：(haozhuyi-demo:case03 "w:/tmp/demo03")
(defun haozhuyi-demo:case03 (out-dir / gov json path risk audit)
  "运行案例 03，返回摘要 alist；失败返回 nil。"
  "alist 或 nil"
  "(haozhuyi-demo:case03 \"w:/tmp/demo03\")"
  (if (null at-validate:ai-governance-check)
      (progn (princ "\n[case03] 缺少 at-validate。") nil)
      (progn
        (setq gov (at-validate:ai-governance-check
                   (list (cons "include-proxy" T) (cons "include-quality" T)))
              json (at-validate:ai-governance-json
                    (list (cons "include-proxy" T) (cons "include-quality" T))))
        (setq path (strcat out-dir "/governance.json"))
        (if (and json (setq fp (open path "w")))
            (progn (write-line json fp) (close fp)))
        (setq risk (if at-proxy:ai-risk-report (at-proxy:ai-risk-report nil nil) nil))
        (setq audit (if at-library:ai-audit-drawing (at-library:ai-audit-drawing) nil))
        (list (cons "violations" (if gov (cdr (assoc "total" (cdr (assoc "summary" gov)))) 0))
              (cons "score" (if gov (cdr (assoc "score" (cdr (assoc "summary" gov)))) 0))
              (cons "proxy_total" (if risk (cdr (assoc "total" risk)) 0))
              (cons "blocks_unknown" (if audit (cdr (assoc "unknown" audit)) 0))
              (cons "json" path)))))
