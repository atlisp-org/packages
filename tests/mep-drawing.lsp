;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/mep-drawing.lsp — CD-P1-5 机电施工图基础 smoke 自测
;; 加载 at-wsad/at-hvac/at-elec 的 mep/elec-system 后调用 (@tests:mep-p1-5)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @tests:mep-p1-5 (/ r)
  "运行给排水/暖通/电气系统图 smoke 自测，返回 ((名称 结果) ...)。"
  "list"
  "(@tests:mep-p1-5)"
  (setq r nil)
  (foreach item
           (list (list "wsad" '@wsad:ai-mep-selftest)
                 (list "hvac" '@hvac:ai-mep-selftest)
                 (list "elec" '@elec:ai-mep-selftest))
    (setq r (cons (list (car item)
                        (if (vl-catch-all-apply (cadr item) nil) "OK" "NIL"))
                  r)))
  (reverse r))
