;; at-cnc/test.lsp — 纯逻辑自测（不绘图）
;; 用法（CAD 中）:
;;   (load "at-cnc/test.lsp")
;;   (at-cnc:test-run)
;;
;; 只测齿轮几何（渐开线函数、采样半径、齿廓点范围），全部是纯函数。

(setq at-cnc:*test-pass* 0
      at-cnc:*test-fail* 0
      at-cnc:*test-fails* nil)

(defun at-cnc:test-check (name cond)
  (if cond
    (progn (setq at-cnc:*test-pass* (1+ at-cnc:*test-pass*)) T)
    (progn
      (setq at-cnc:*test-fail* (1+ at-cnc:*test-fail*)
            at-cnc:*test-fails* (cons name at-cnc:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun at-cnc:test-near (name got exp tol)
  (at-cnc:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun at-cnc:test-run (/ rad pts rr mn mx ok inv20 n)
  (setq at-cnc:*test-pass* 0
        at-cnc:*test-fail* 0
        at-cnc:*test-fails* nil)
  (princ "\n=== at-cnc 齿轮纯逻辑自测 ===")

  ;; tan / inv 已知值
  (at-cnc:test-near "tan(pi/4)" (at-cnc:tan (/ pi 4.0)) 1.0 1e-9)
  (at-cnc:test-near "inv(20deg)" (at-cnc:inv (* pi (/ 20.0 180.0))) 0.0149044 1e-6)

  ;; 采样半径：rf=40, rb=47, ra=52 → 8 个点，首尾为 rf/ra
  (setq rad (at-cnc:gear-radii 40.0 47.0 52.0))
  (at-cnc:test-check "gear-radii 数量" (= 8 (length rad)))
  (at-cnc:test-near "gear-radii 首值" (car rad) 40.0 1e-9)
  (at-cnc:test-near "gear-radii 末值" (last rad) 52.0 1e-9)

  ;; 齿廓点表：m=2, z=20, alpha=20°
  (setq pts (at-cnc:gear-points 2.0 20 (* pi (/ 20.0 180.0)))
        rr (mapcar (function (lambda (p) (sqrt (+ (* (car p) (car p)) (* (cadr p) (cadr p)))))) pts)
        mn (apply 'min rr)
        mx (apply 'max rr))
  (at-cnc:test-check "gear-points 有点" (and pts (> (length pts) 10)))
  (at-cnc:test-check "齿根半径下限" (>= mn (- 17.4 1e-6)))
  (at-cnc:test-check "齿顶半径上限" (<= mx (+ 22.0 1e-6)))

  ;; F3 后处理器解析（纯逻辑）
  (at-cnc:test-check "post auto syntek=0" (= "GENERIC" (at-cnc::post-resolve "auto" 0)))
  (at-cnc:test-check "post auto syntek=1" (= "SYNTEK" (at-cnc::post-resolve "auto" 1)))
  (at-cnc:test-check "post 空值兼容" (= "SYNTEK" (at-cnc::post-resolve "" 1)))
  (at-cnc:test-check "post 显式 syntek" (= "SYNTEK" (at-cnc::post-resolve "syntek" 0)))
  (at-cnc:test-check "post 显式 generic 覆盖" (= "GENERIC" (at-cnc::post-resolve "Generic" 1)))
  (at-cnc:test-check "post candle" (= "CANDLE" (at-cnc::post-resolve " candle " 1)))
  (at-cnc:test-check "post 未知回退" (= "GENERIC" (at-cnc::post-resolve "foo" 1)))
  (at-cnc:test-check "post 注册表三项" (= 3 (length at-cnc:*posts*)))
  (at-cnc:test-check "post candle 头部"
    (= "G21 G90 G17" (cdr (assoc "init" (cdr (assoc "CANDLE" at-cnc:*posts*))))))
  (at-cnc:test-check "post syntek U 子程序"
    (= T (cdr (assoc "u-sub" (cdr (assoc "SYNTEK" at-cnc:*posts*))))))

  (setq ok (zerop at-cnc:*test-fail*))
  (princ (strcat "\n结果: " (itoa at-cnc:*test-pass*) " 通过 / "
                 (itoa at-cnc:*test-fail*) " 失败"))
  (if (not ok)
    (progn (princ "\n失败项: ") (foreach x (reverse at-cnc:*test-fails*) (princ (strcat x " ")))))
  (princ)
  ok)

(princ "\n;; at-cnc tests loaded. Run (at-cnc:test-run).\n")
