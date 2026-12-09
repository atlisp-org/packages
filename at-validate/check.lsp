;; check.lsp — 图审规则检查（SLdesign P1）
(vl-load-com)

(@:define-config '@validate:text-min 2.5 "图审：文字最小字高（0=不检查）。")
(@:define-config '@validate:text-max 0 "图审：文字最大字高（0=不检查）。")
(@:define-config '@validate:lineweight 0 "图审：期望线宽(mm)，0=不检查。")

(defun at-validate:ai-dwg-check (rules / ss n i e typ lay h lw res code)
  "AI 入口：按规则检查全图，返回违规表 ((code ename value expected) ...)。
rules: alist，支持 text-height-min / text-height-max / allowed-layers / lineweight。"
  "list 或 nil"
  "(at-validate:ai-dwg-check '((\"text-height-min\" . 2.5)))"
  (setq ss (ssget "_X"))
  (if (null ss)
      (progn (princ "\n当前图纸没有图元。") nil)
      (progn
        (setq n (sslength ss) i 0 res nil)
        (while (< i n)
          (setq e (ssname ss i)
                typ (entity:getdxf e 0)
                lay (entity:getdxf e 8))
          ;; 图层白名单
          (setq code (cdr (assoc "allowed-layers" rules)))
          (if (and code (not (member lay code)))
              (setq res (cons (list "LAYER" e lay code) res)))
          ;; 文字字高
          (if (member typ '("TEXT" "MTEXT" "ATTRIB"))
              (progn
                (setq h (entity:getdxf e 40))
                (if (and (numberp h)
                         (numberp (cdr (assoc "text-height-min" rules)))
                         (> (cdr (assoc "text-height-min" rules)) 0.0)
                         (< h (cdr (assoc "text-height-min" rules))))
                    (setq res (cons (list "TEXT-MIN" e h
                                          (cdr (assoc "text-height-min" rules))) res)))
                (if (and (numberp h)
                         (numberp (cdr (assoc "text-height-max" rules)))
                         (> (cdr (assoc "text-height-max" rules)) 0.0)
                         (> h (cdr (assoc "text-height-max" rules))))
                    (setq res (cons (list "TEXT-MAX" e h
                                          (cdr (assoc "text-height-max" rules))) res)))))
          ;; 线宽
          (setq lw (cdr (assoc "lineweight" rules)))
          (if (and (numberp lw) (> lw 0.0))
              (progn
                (setq code (entity:getdxf e 370))
                (if (and (numberp code)
                         (> (abs (- (abs code) (* 100 lw))) 1))
                    (setq res (cons (list "LINEWEIGHT" e code lw) res)))
                (if (and (null code) (/= typ "VIEWPORT"))
                    (setq res (cons (list "LINEWEIGHT" e "ByLayer" lw) res)))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(defun at-validate:dwg-check (/ rules res n)
  "交互入口：按配置规则检查全图，打印前 20 条违规。"
  "违规表或 nil"
  "(at-validate:dwg-check)"
  (@:prompt "图审：检查文字字高与线宽。")
  (setq rules (list (cons "text-height-min" (@:get-config '@validate:text-min))
                    (cons "text-height-max" (@:get-config '@validate:text-max))
                    (cons "lineweight" (@:get-config '@validate:lineweight))))
  (setq res (at-validate:ai-dwg-check rules))
  (if (null res)
      (progn (princ "\n图审通过：未发现违规。") nil)
      (progn
        (setq n 0)
        (princ (strcat "\n图审发现 " (itoa (length res)) " 条违规："))
        (foreach r res
          (if (< n 20)
              (progn
                (princ (strcat "\n  [" (car r) "] " (vl-princ-to-string (cadr r))
                               " = " (vl-princ-to-string (caddr r))
                               "，期望 " (vl-princ-to-string (cadddr r))))
                (setq n (1+ n)))))
        res)))

(@:add-menu "验证" "图审规则检查" "(at-validate:dwg-check)")

(defun c:dwgcheck ()
  "命令入口：图审规则检查。"
  (at-validate:dwg-check)
  (princ))
