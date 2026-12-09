;; test.lsp — al-plate 纯逻辑自测（不绘图）
(setq al-plate:*test-pass* 0
      al-plate:*test-fail* 0
      al-plate:*test-fails* nil)

(defun al-plate:test-check (name cond)
  (if cond
      (progn (setq al-plate:*test-pass* (1+ al-plate:*test-pass*)) T)
      (progn
        (setq al-plate:*test-fail* (1+ al-plate:*test-fail*)
              al-plate:*test-fails* (cons name al-plate:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun al-plate:test-near (name got exp tol)
  (al-plate:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun al-plate:test-run (/ p)
  (setq al-plate:*test-pass* 0
        al-plate:*test-fail* 0
        al-plate:*test-fails* nil)
  (princ "\n=== al-plate 纯逻辑自测 ===")

  (setq p (al-plate:cone-unfold-params 100 50 100))
  (al-plate:test-near "frustum l" (nth 0 p) 111.803398875 1e-6)
  (al-plate:test-near "frustum rho1" (nth 1 p) 223.60679775 1e-6)
  (al-plate:test-near "frustum rho2" (nth 2 p) 111.803398875 1e-6)
  (al-plate:test-near "frustum alpha" (nth 3 p) 2.809925892 1e-6)

  (setq p (al-plate:cone-unfold-params 100 0 100))
  (al-plate:test-near "cone l" (nth 0 p) 141.421356237 1e-6)
  (al-plate:test-near "cone rho" (nth 1 p) 141.421356237 1e-6)
  (al-plate:test-near "cone alpha" (nth 3 p) 4.442882938 1e-6)

  (setq p (al-plate:cone-unfold-params 50 50 100))
  (al-plate:test-near "cylinder width" (nth 0 p) 314.159265359 1e-6)
  (al-plate:test-near "cylinder height" (nth 1 p) 100.0 1e-9)

  (al-plate:test-check "invalid R2>R1"
    (null (al-plate:cone-unfold-params 50 100 100)))
  (al-plate:test-check "invalid H=0"
    (null (al-plate:cone-unfold-params 100 50 0)))

  (princ (strcat "\n结果: " (itoa al-plate:*test-pass*) " 通过 / "
                 (itoa al-plate:*test-fail*) " 失败"))
  (zerop al-plate:*test-fail*))

(princ "\n;; al-plate tests loaded. Run (al-plate:test-run).\n")
