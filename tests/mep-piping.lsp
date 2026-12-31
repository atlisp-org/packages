;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/mep-piping.lsp — MUCAD-P2-1 机电管线深化自测
;; 加载 at-wsad/mep.lsp、at-wsad/piping.lsp、at-elec/elec-system.lsp、
;; at-elec/elec-route.lsp 后调用 (@tests:mep-p2-1)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @tests:mep-p2-1 (/ r)
  "运行给排水/电气管线深化自测，返回 ((名称 结果) ...)。"
  "list"
  "(@tests:mep-p2-1)"
  (setq r nil)
  (foreach item
           (list (list "wsad-piping" '@wsad:ai-piping-selftest)
                 (list "elec-route" '@elec:ai-route-selftest))
    (setq r (cons (list (car item)
                        (vl-catch-all-apply (cadr item) nil))
                  r)))
  (reverse r))
