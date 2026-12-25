;;; 演示案例 02：PLM 图纸版本/修订审计 → 数字交付 + 离线队列
;;; 入口：(haozhuyi-demo:case02 "w:/tmp/demo02")
(defun haozhuyi-demo:case02 (out-dir / meta audit json manifest verify q path)
  "运行案例 02，返回摘要 alist；失败返回 nil。"
  "alist 或 nil"
  "(haozhuyi-demo:case02 \"w:/tmp/demo02\")"
  (if (null at-digital:ai-handover-build)
      (progn (princ "\n[case02] 缺少 at-digital。") nil)
      (progn
        (setq meta (if @pm:ai-drawing-meta (@pm:ai-drawing-meta nil nil) nil)
              audit (if @pm:ai-revision-audit (@pm:ai-revision-audit nil nil) nil))
        (setq manifest (at-digital:ai-handover-build
                        (list (cons "project" "好逐易案例02-PLM交付")
                              (cons "include-ifc" nil)
                              (cons "include-prefab" T)
                              (cons "include-bms" nil)
                              (cons "include-site" nil))
                        out-dir))
        (setq verify (if manifest (at-digital:ai-handover-verify out-dir) nil))
        (setq q (if at-digital:ai-queue-add
                    (at-digital:ai-queue-add "http://127.0.0.1:1/demo" "{}" nil) nil))
        (list (cons "frames" (if meta (length meta) 0))
              (cons "violations" (if audit (length (cdr (assoc "violations" audit))) 0))
              (cons "manifest" manifest)
              (cons "verify_ok" (if verify (cdr (assoc "ok" verify)) nil))
              (cons "queue" (if q (cdr (assoc "id" q)) nil))))))
