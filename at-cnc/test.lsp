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

(defun at-cnc:test-run (/ rad pts rr mn mx ok inv20 n glines stats
                          tmp blines blines2 spts rpts slines ulines plines
                          f5buf)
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

  ;; F4 加工预览估算（纯逻辑）
  (setq glines (list
                "G90 G00 X0.0 Y0.0 "
                "G90 G01 Z-10.0 F50 "
                "G90 G01 X10.0 Y0.0 Z-10.0 F50 "
                "G17 G90 G03 X0.0 Y10.0 R10.0 Z-10.0 F50 "))
  (setq stats (at-cnc::gcode-stats glines))
  (at-cnc:test-near "F4 直线+圆弧路径长" (cdr (assoc "length" stats))
                    (+ 10.0 (* 10.0 (/ pi 2.0))) 1e-6)
  (at-cnc:test-near "F4 直线+圆弧估算时长" (cdr (assoc "seconds" stats))
                    (* 60.0 (/ (+ 10.0 (* 10.0 (/ pi 2.0))) 50.0)) 1e-6)
  (at-cnc:test-check "F4 切削段数" (= 2 (cdr (assoc "moves" stats))))
  (setq glines (list
                "G90 G01 X5.0 Y0.0 F100 "
                "G90 G02 X-5.0 Y0.0 I-5.0 F100 "
                "G90 G02 X5.0 Y0.0 I5.0 F100 "))
  (setq stats (at-cnc::gcode-stats glines))
  (at-cnc:test-near "F4 圆弧 I/J 路径长" (cdr (assoc "length" stats))
                    (+ 5.0 (* 10.0 pi)) 1e-6)
  (at-cnc:test-near "F4 圆弧估算时长" (cdr (assoc "seconds" stats))
                    (* 60.0 (/ (+ 5.0 (* 10.0 pi)) 100.0)) 1e-6)
  (at-cnc:test-check "F4 时长格式 3661" (= "01:01:01" (at-cnc::format-duration 3661)))
  (at-cnc:test-check "F4 时长格式 0" (= "00:00:00" (at-cnc::format-duration 0)))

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

  ;; R2 G 代码构建器（缓冲区 + 一次性写盘，纯逻辑）
  (at-cnc::gc-reset)
  (at-cnc::gc "G90")
  (at-cnc::gc "G01 X1.0 Y2.0 F50 ")
  (setq blines (at-cnc::gc-lines))
  (at-cnc:test-check "R2 缓冲行数" (= 2 (length blines)))
  (at-cnc:test-check "R2 缓冲顺序" (= "G90" (car blines)))
  (at-cnc:test-check "R2 缓冲末行" (= "G01 X1.0 Y2.0 F50 " (cadr blines)))
  (at-cnc:test-check "R2 非字符串忽略" (null (at-cnc::gc 123)))
  (setq tmp (vl-filename-mktemp "at-cnc-test" nil ".nc"))
  (at-cnc:test-check "R2 emit 写盘" (= 2 (at-cnc::emit tmp)))
  (setq blines2 (at-cnc::gcode-read-lines tmp))
  (at-cnc:test-check "R2 emit 往返内容"
    (and (= 2 (length blines2))
         (= "G90" (car blines2))
         (= "G01 X1.0 Y2.0 F50 " (cadr blines2))))
  (if (findfile tmp) (vl-file-delete tmp))
  (at-cnc::gc-reset)
  (at-cnc:test-check "R2 gc-reset 清空" (null (at-cnc::gc-lines)))

  ;; F5 曲面 U 轴支持（斜面/鼓面采样与刀路，纯逻辑）
  (at-cnc:test-near "F5 斜面高度起点" (at-cnc::surface-z "SLOPE" 0.0 0.0 10.0) 0.0 1e-9)
  (at-cnc:test-near "F5 斜面高度终点" (at-cnc::surface-z "SLOPE" 1.0 0.0 10.0) 10.0 1e-9)
  (at-cnc:test-near "F5 斜面高度中点" (at-cnc::surface-z "SLOPE" 0.5 0.0 10.0) 5.0 1e-9)
  (at-cnc:test-near "F5 鼓面高度端点" (at-cnc::surface-z "DOME" 0.0 0.0 5.0) 0.0 1e-9)
  (at-cnc:test-near "F5 鼓面高度顶点" (at-cnc::surface-z "DOME" 0.5 0.0 5.0) 5.0 1e-9)
  (at-cnc:test-check "F5 曲面类型未知返回 nil" (null (at-cnc::surface-mode "foo")))

  (setq spts (at-cnc::surface-samples "SLOPE" 100.0 4 0.0 10.0))
  (at-cnc:test-check "F5 斜面采样点数" (= 5 (length spts)))
  (at-cnc:test-near "F5 斜面采样起点 X" (car (car spts)) 0.0 1e-9)
  (at-cnc:test-near "F5 斜面采样终点 X" (car (nth 4 spts)) 100.0 1e-9)
  (at-cnc:test-near "F5 斜面采样中点 Z" (caddr (nth 2 spts)) 5.0 1e-9)

  (setq rpts (at-cnc::surface-resample '((0 0 0) (10 0 10)) 2))
  (at-cnc:test-check "F5 重采样点数" (= 3 (length rpts)))
  (at-cnc:test-near "F5 重采样中点 X" (car (nth 1 rpts)) 5.0 1e-9)
  (at-cnc:test-near "F5 重采样中点 Z" (caddr (nth 1 rpts)) 5.0 1e-9)
  (at-cnc:test-check "F5 单点无法重采样" (null (at-cnc::surface-resample '((0 0 0)) 2)))

  (setq slines (at-cnc::surface-path-lines spts '(0 0 0) 10.0 50 T))
  (at-cnc:test-check "F5 U 轴刀路行数" (= 5 (length slines)))
  (at-cnc:test-check "F5 U 轴含 U 坐标" (and (vl-string-search " U" (nth 2 slines)) T))
  (at-cnc:test-check "F5 U 轴中点高度"
    (and (vl-string-search " U5.0" (nth 2 slines)) T))
  (at-cnc:test-check "F5 U 轴保持切削深度 Z"
    (and (vl-string-search " Z-10.0" (nth 2 slines)) T))
  (setq ulines (at-cnc::surface-path-lines spts '(0 0 0) 10.0 50 nil))
  (at-cnc:test-check "F5 无 U 轴不含 U 坐标" (null (vl-string-search " U" (nth 2 ulines))))
  (at-cnc:test-check "F5 无 U 轴高度折算到 Z"
    (and (vl-string-search " Z-5.0" (nth 2 ulines)) T))

  (setq plines (at-cnc::surface-profile-gcode "DOME" 100.0 2 0.0 5.0
                                              '(0 0 0) 10.0 50 T))
  (at-cnc:test-check "F5 鼓面刀路行数" (= 3 (length plines)))
  (at-cnc:test-check "F5 鼓面顶点 U=5"
    (and (vl-string-search " U5.0" (nth 1 plines)) T))
  (at-cnc:test-check "F5 鼓面端点 U=0"
    (and (vl-string-search " U0.0" (car plines)) T))

  (at-cnc::gc-reset)
  (at-cnc:test-check "F5 surface2gcode 写入缓冲"
    (and (at-cnc::surface2gcode '((0 0 0) (100 0 10)) '(0 0 0)) T))
  (setq f5buf (at-cnc::gc-lines))
  (at-cnc:test-check "F5 surface2gcode 含定位与退刀"
    (and (> (length f5buf) 2)
         (vl-string-search "G90 G00 X" (car f5buf))
         (vl-string-search "G90 G00 " (last f5buf))))
  (at-cnc:test-check "F5 surface2gcode 非点表返回 nil"
    (null (at-cnc::surface2gcode 123 nil)))
  (at-cnc::gc-reset)

  (setq ok (zerop at-cnc:*test-fail*))
  (princ (strcat "\n结果: " (itoa at-cnc:*test-pass*) " 通过 / "
                 (itoa at-cnc:*test-fail*) " 失败"))
  (if (not ok)
    (progn (princ "\n失败项: ") (foreach x (reverse at-cnc:*test-fails*) (princ (strcat x " ")))))
  (princ)
  ok)

(princ "\n;; at-cnc tests loaded. Run (at-cnc:test-run).\n")
