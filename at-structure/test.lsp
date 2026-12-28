;; test.lsp — at-structure 纯逻辑自测（不绘图）
(setq at-structure:*test-pass* 0
      at-structure:*test-fail* 0
      at-structure:*test-fails* nil)

(defun at-structure:test-check (name cond)
  (if cond
      (progn (setq at-structure:*test-pass* (1+ at-structure:*test-pass*)) T)
      (progn
        (setq at-structure:*test-fail* (1+ at-structure:*test-fail*)
              at-structure:*test-fails* (cons name at-structure:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun at-structure:test-near (name got exp tol)
  (at-structure:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun at-structure:test-run (/ c pr)
  (setq at-structure:*test-pass* 0
        at-structure:*test-fail* 0
        at-structure:*test-fails* nil)
  (princ "\n=== at-structure 纯逻辑自测 ===")

  (setq c (at-structure:poly-centroid
            '((0 0) (10 0) (10 10) (0 10))))
  (at-structure:test-near "poly-centroid X" (car c) 5.0 1e-9)
  (at-structure:test-near "poly-centroid Y" (cadr c) 5.0 1e-9)

  (at-structure:test-check "slab-kind bottom"
    (= (at-structure:slab-kind* "bottom") "bottom"))
  (at-structure:test-check "slab-kind TOP"
    (= (at-structure:slab-kind* "TOP") "top"))
  (at-structure:test-check "slab-kind ban-fj"
    (= (at-structure:slab-kind* "ban-fj") "top"))
  (at-structure:test-check "slab-kind 负筋"
    (= (at-structure:slab-kind* "负筋") "top"))
  (at-structure:test-check "slab-kind nil"
    (= (at-structure:slab-kind* nil) "bottom"))
  (at-structure:test-check "slab-text-str"
    (= (at-structure:slab-text-str 3 8 200) "%%1328@200"))
  (at-structure:test-check "slab-text-str no spacing"
    (= (at-structure:slab-text-str 3 8 nil) "%%1328"))

  (setq pr (at-structure:anchor-parse "M12x100"))
  (at-structure:test-check "anchor-parse M12x100"
    (equal pr '(12 100)))
  (at-structure:test-check "anchor-parse 非法" (null (at-structure:anchor-parse "M7x30")))

  (setq pr (at-structure:fastener-parse "BOLT" "M12x50"))
  (at-structure:test-check "fastener-parse BOLT" (equal pr '(12 50)))
  (at-structure:test-near "bolt-b M12x50" (at-structure:fastener-bolt-b 12 50) 30.0 1e-9)
  (at-structure:test-near "bolt-b M12x150" (at-structure:fastener-bolt-b 12 150) 36.0 1e-9)

  (setq c (at-structure:ai-steel-section "L100x10"))
  (at-structure:test-near "L100x10 A"
    (cdr (assoc "A" c)) 1900.0 1.0)

  (princ)
  (princ (strcat "\n结果: " (itoa at-structure:*test-pass*) " 通过 / "
                 (itoa at-structure:*test-fail*) " 失败"))
  (zerop at-structure:*test-fail*))

(princ "\n;; at-structure tests loaded. Run (at-structure:test-run).\n")
