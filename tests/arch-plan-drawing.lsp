;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/arch-plan-drawing.lsp — CD-P0-4A 建筑平面施工图组合 smoke 自测
;; 加载 at-arch/arch-plan.lsp 后调用 (@tests:arch-plan-p0-4a)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @tests:arch-plan-p0-4a (/ r)
  "运行建筑平面组合自测，返回 alist（ok/entities/recall/precision/dim_ok）。"
  "alist"
  "(@tests:arch-plan-p0-4a)"
  (setq r (vl-catch-all-apply 'at-arch:ai-arch-selftest nil))
  (if (vl-catch-all-error-p r)
      (list (cons "ok" nil) (cons "error" (vl-catch-all-error-message r)))
      r))
