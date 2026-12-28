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

  (at-structure:test-check "takeoff-zone 1区"
    (= (at-structure:takeoff-zone "1区 GJ-1 H400x200x8x13 L=6000 x2") "1"))
  (at-structure:test-check "takeoff-zone 区隔A"
    (= (at-structure:takeoff-zone "区隔A C20a L=3000") "A"))
  (at-structure:test-check "takeoff-zone 区隔 空格"
    (= (at-structure:takeoff-zone "区隔 2 I16 L=6000") "2"))
  (at-structure:test-check "takeoff-zone none"
    (null (at-structure:takeoff-zone "GJ-1 H400x200x8x13 L=6000 x2")))
  (setq pr (at-structure:takeoff-reorder-rows
            '("2区 C20a L=3000 x1"
              "1区 GJ-1 H400x200x8x13 L=6000 x2"
              "1区 GJ-2 H400x200x8x13 L=6000 x1"
              "H400x200x8x13 L=4000 x1")))
  (at-structure:test-check "takeoff-reorder count" (= (length pr) 3))
  (at-structure:test-check "takeoff-reorder first zone"
    (and pr (= (car (car pr)) "1")))
  (at-structure:test-check "takeoff-reorder qty merged"
    (and pr (= (nth 3 (car pr)) 3.0)))
  (at-structure:test-check "takeoff-reorder last no zone"
    (and pr (= (car (car (reverse pr))) "未分区")))

  (at-structure:test-near "overlimit height framework 7"
    (at-structure:overlimit-height-limit "框架结构" 7) 50.0 1e-9)
  (at-structure:test-near "overlimit height framework 8d 0.20g"
    (at-structure:overlimit-height-limit-accel "框架结构" 8 0.20) 40.0 1e-9)
  (at-structure:test-near "overlimit height framework 8d 0.30g"
    (at-structure:overlimit-height-limit-accel "框架结构" 8 0.30) 35.0 1e-9)
  (at-structure:test-near "overlimit height coretube 8d 0.20g"
    (at-structure:overlimit-height-limit-accel "框架-核心筒结构" 8 0.20) 100.0 1e-9)
  (at-structure:test-near "overlimit height coretube 8d 0.30g"
    (at-structure:overlimit-height-limit-accel "框架-核心筒结构" 8 0.30) 90.0 1e-9)
  (at-structure:test-near "overlimit height coretube 9"
    (at-structure:overlimit-height-limit "框架-核心筒结构" 9) 70.0 1e-9)
  (at-structure:test-near "overlimit height tube 8d 0.20g"
    (at-structure:overlimit-height-limit-accel "筒中筒结构" 8 0.20) 120.0 1e-9)
  (at-structure:test-near "overlimit height tube 8d 0.30g"
    (at-structure:overlimit-height-limit-accel "筒中筒结构" 8 0.30) 100.0 1e-9)
  (at-structure:test-near "overlimit ratio coretube 8d 0.30g"
    (at-structure:overlimit-ratio-limit-accel "框架-核心筒结构" 8 0.30) 7.0 1e-9)
  (at-structure:test-check "overlimit legacy 8.5 alias"
    (and (equal (at-structure:overlimit-resolve-key 8.5 nil) "8.5")
         (equal (at-structure:overlimit-resolve-key 8 0.30) "8.5")))
  (at-structure:test-check "overlimit 7.5 alias same as 7"
    (equal (at-structure:overlimit-resolve-key 7.5 nil)
           (at-structure:overlimit-resolve-key 7 nil)))
  (at-structure:test-check "overlimit percent accel 30"
    (equal (at-structure:overlimit-resolve-key 8 30) "8.5"))
  (at-structure:test-check "overlimit invalid accel"
    (null (at-structure:ai-overlimit-accel "框架结构" 8 38.0 15.0 0.40)))
  (setq pr (at-structure:ai-overlimit-accel "框架结构" 8 38.0 15.0 0.30))
  (at-structure:test-check "overlimit check 8d 0.30g height severe"
    (and pr
         (equal (cdr (assoc "height-limit" pr)) 35.0)
         (= (length (cdr (assoc "violations" pr))) 1)
         (equal (cdr (assoc "liedu-label" pr)) "8 度(0.30g)")
         (numberp (cdr (assoc "accel" pr)))
         (stringp (cdr (assoc "basis" pr)))))
  (at-structure:test-check "overlimit tables valid"
    (at-structure:overlimit-limits-valid-p
     at-structure:height-limits at-structure:ratio-limits))
  (at-structure:test-check "overlimit limits-set rejects bad"
    (null (at-structure:overlimit-limits-set '(("框架结构" . (("6" . "x")))) nil)))

  (princ)
  (princ (strcat "\n结果: " (itoa at-structure:*test-pass*) " 通过 / "
                 (itoa at-structure:*test-fail*) " 失败"))
  (zerop at-structure:*test-fail*))

(princ "\n;; at-structure tests loaded. Run (at-structure:test-run).\n")
