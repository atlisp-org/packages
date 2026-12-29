;; saw-blade/test.lsp — 纯逻辑自测（不绘图、不点选、不写图元）
;; 用法（CAD 中，先安装/加载本包使 saw-blade.lsp 已加载）:
;;   (load "saw-blade/test.lsp")
;;   (saw-blade:test-run)
;;
;; 只测配置项可读与圆角交点纯几何函数，不调用任何 entmake / getpoint。
;; 返回值：T 全部通过 / nil 有失败或依赖未加载。

(setq saw-blade:*test-pass* 0
      saw-blade:*test-fail* 0
      saw-blade:*test-fails* nil)

(defun saw-blade:test-check (name ok)
  (if ok
    (progn (setq saw-blade:*test-pass* (1+ saw-blade:*test-pass*)) T)
    (progn
      (setq saw-blade:*test-fail* (1+ saw-blade:*test-fail*)
            saw-blade:*test-fails* (cons name saw-blade:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun saw-blade:test-point-near (p q tol)
  (and (listp p)
       (listp q)
       (numberp (car p))
       (numberp (cadr p))
       (numberp (car q))
       (numberp (cadr q))
       (<= (distance (list (car p) (cadr p) 0.0)
                     (list (car q) (cadr q) 0.0))
           tol)))

(defun saw-blade:test-points-near (ps qs tol / ok)
  (setq ok (= (length ps) (length qs)))
  (if ok
    (progn
      (setq ok T)
      (while (and ok ps)
        (if (not (saw-blade:test-point-near (car ps) (car qs) tol))
          (setq ok nil))
        (setq ps (cdr ps)
              qs (cdr qs)))))
  ok)

(defun saw-blade:test-all-dist (ps c r tol / ok)
  (setq ok T)
  (foreach p ps
    (if (> (abs (- (distance c p) r)) tol)
      (setq ok nil)))
  ok)

(defun saw-blade:test-run (/ r rad pts rr c hs hd)
  (setq saw-blade:*test-pass* 0
        saw-blade:*test-fail* 0
        saw-blade:*test-fails* nil)
  (if (or (null saw-blade:calc-fillet-3pts)
          (null saw-blade:calc-fillet-pts)
          (null saw-blade:hole-dist-radius)
          (null saw-blade:hole-center-pts)
          (null geometry:turn-right-p)
          (null m:sign)
          (null @::get-config))
      (progn
        (princ "\nsaw-blade:test-run: 请先加载 saw-blade.lsp（安装本包后自动加载）。")
        nil)
      (progn
        (princ "\n=== saw-blade 纯逻辑自测 ===")

        ;; 配置项可读
        (saw-blade:test-check "配置 outer-diameter 可读"
          (numberp (@::get-config 'saw-blade:outer-diameter)))
        (saw-blade:test-check "配置 inner-diameter 可读"
          (numberp (@::get-config 'saw-blade:inner-diameter)))
        (saw-blade:test-check "配置 hole-diameter 可读"
          (numberp (@::get-config 'saw-blade:hole-diameter)))
        (saw-blade:test-check "配置 hole-number 可读"
          (numberp (@::get-config 'saw-blade:hole-number)))
        (saw-blade:test-check "配置 tooth-number 可读"
          (numberp (@::get-config 'saw-blade:tooth-number)))
        (saw-blade:test-check "配置 tooth-height 可读"
          (numberp (@::get-config 'saw-blade:tooth-height)))
        (saw-blade:test-check "配置 tooth-step 可读"
          (numberp (@::get-config 'saw-blade:tooth-step)))
        (saw-blade:test-check "配置 radius 可读"
          (numberp (@::get-config 'saw-blade:radius)))

        ;; 定位孔圆心分布式圆：半径为 hole-diameter/2，随配置变化
        (setq hd (@::get-config 'saw-blade:hole-diameter))
        (setq c '(100.0 200.0 0.0))
        (setq hs (saw-blade:hole-center-pts c 6))
        (saw-blade:test-check "定位孔圆心数量为 m+1（现有闭区间行为）"
          (and (listp hs) (= (length hs) 7)))
        (saw-blade:test-check "定位孔圆心在 hole-diameter/2 分布圆上"
          (and (numberp hd)
               (saw-blade:test-all-dist hs c (* 0.5 hd) 1.0e-6)))
        (saw-blade:test-check "定位孔圆心分布半径跟随 hole-diameter"
          (and (numberp hd)
               (<= (abs (- (saw-blade:hole-dist-radius) (* 0.5 hd))) 1.0e-6)))

        ;; 角度配置兼容数值/字符串，非法值回退默认 80°/20°
        (saw-blade:test-check "angle-value 数值按弧度直接使用"
          (and (saw-blade:angle-value 1.25 80.0)
               (<= (abs (- (saw-blade:angle-value 1.25 80.0) 1.25)) 1.0e-9)))
        (setq rr (angtof "80.0"))
        (saw-blade:test-check "angle-value 合法字符串与 angtof 一致"
          (and (numberp rr)
               (<= (abs (- (saw-blade:angle-value "80.0" 80.0) rr)) 1.0e-9)))
        (saw-blade:test-check "angle-value 非法值回退默认角度"
          (and (<= (abs (- (saw-blade:angle-value "abc" 80.0) (* pi (/ 80.0 180.0)))) 1.0e-9)
               (<= (abs (- (saw-blade:angle-value nil 20.0) (* pi (/ 20.0 180.0)))) 1.0e-9)
               (<= (abs (- (saw-blade:angle-value 0 80.0) (* pi (/ 80.0 180.0)))) 1.0e-9)
               (<= (abs (- (saw-blade:angle-value -1.0 20.0) (* pi (/ 20.0 180.0)))) 1.0e-9)))

        ;; 三点圆角：直角外角，rad 为动态绑定（见已知问题）
        (setq rad 1.0)
        (setq pts (saw-blade:calc-fillet-3pts
                    '((0.0 0.0 0.0) . 0)
                    '((10.0 0.0 0.0) . 0)
                    '((10.0 10.0 0.0) . 0)))
        (saw-blade:test-check "calc-fillet-3pts 返回三点"
          (and (= (length pts) 3)))
        (saw-blade:test-check "calc-fillet-3pts 直角切点与圆心"
          (saw-blade:test-points-near
            pts
            '((9.0 0.0 0.0) (10.0 1.0 0.0) (9.0 1.0 0.0))
            1.0e-6))

        ;; 改变动态 rad 后切点随之变化
        (setq rad 2.0)
        (setq pts (saw-blade:calc-fillet-3pts
                    '((0.0 0.0 0.0) . 0)
                    '((10.0 0.0 0.0) . 0)
                    '((10.0 10.0 0.0) . 0)))
        (saw-blade:test-check "calc-fillet-3pts rad=2 切点"
          (saw-blade:test-points-near
            pts
            '((8.0 0.0 0.0) (10.0 2.0 0.0) (8.0 2.0 0.0))
            1.0e-6))

        ;; 未动态绑定 rad 时回退到配置 saw-blade:radius
        (setq rad nil)
        (setq rr (@::get-config 'saw-blade:radius))
        (setq pts (saw-blade:calc-fillet-3pts
                    '((0.0 0.0 0.0) . 0)
                    '((10.0 0.0 0.0) . 0)
                    '((10.0 10.0 0.0) . 0)))
        (saw-blade:test-check "calc-fillet-3pts 未绑定 rad 时取配置半径"
          (and (numberp rr)
               (listp pts)
               (= (length pts) 3)
               (<= (abs (- (distance (car pts) (caddr pts)) rr)) 1.0e-6)))
        (setq pts (saw-blade:calc-fillet-pts
                    '((0.0 0.0 0.0) . 0)
                    '((10.0 0.0 0.0) . 0)
                    '((10.0 1.0 0.0) . 0)
                    '((11.0 11.0 0.0) . 0)))
        (saw-blade:test-check "calc-fillet-pts 未绑定 rad 时取配置半径"
          (and (numberp rr)
               (listp pts)
               (= (length pts) 3)
               (<= (abs (- (distance (car pts) (caddr pts)) rr)) 1.0e-6)))

        ;; 共线三点无圆角
        (setq rad 1.0)
        (saw-blade:test-check "calc-fillet-3pts 共线返回 nil"
          (null (saw-blade:calc-fillet-3pts
                  '((0.0 0.0 0.0) . 0)
                  '((10.0 0.0 0.0) . 0)
                  '((20.0 0.0 0.0) . 0))))

        ;; 四点圆角：中段短边（相邻两转角合并圆角）
        (setq pts (saw-blade:calc-fillet-pts
                    '((0.0 0.0 0.0) . 0)
                    '((10.0 0.0 0.0) . 0)
                    '((10.0 1.0 0.0) . 0)
                    '((11.0 11.0 0.0) . 0)))
        (saw-blade:test-check "calc-fillet-pts 返回三列表"
          (and (listp pts) (= (length pts) 3)))
        (saw-blade:test-check "calc-fillet-pts 圆心距切点为 rad"
          (and (listp pts)
               (= (length pts) 3)
               (<= (abs (- (distance (car pts) (car (reverse pts))) rad))
                   1.0e-6)))

        ;; 参数校验与事务辅助函数（不绘图）
        (saw-blade:test-check "point-p 识别有效/无效点"
          (and (saw-blade:point-p '(0.0 0.0 0.0))
               (saw-blade:point-p '(1.0 2.0))
               (not (saw-blade:point-p nil))
               (not (saw-blade:point-p '(1.0)))))
        (saw-blade:test-check "positive-number-p 识别正数"
          (and (saw-blade:positive-number-p 6)
               (saw-blade:positive-number-p 0.5)
               (not (saw-blade:positive-number-p 0))
               (not (saw-blade:positive-number-p -2))
               (not (saw-blade:positive-number-p nil))))
        (saw-blade:test-check "hole-center-pts 孔数为 0 返回 nil"
          (null (saw-blade:hole-center-pts '(0.0 0.0 0.0) 0)))
        (saw-blade:test-check "draw-circle-by-params 校验圆心/孔数/齿数"
          (and (null (saw-blade:draw-circle-by-params nil 6 12))
               (null (saw-blade:draw-circle-by-params '(0.0 0.0 0.0) 0 12))
               (null (saw-blade:draw-circle-by-params '(0.0 0.0 0.0) 6 0))))
        (saw-blade:test-check "sawtooth 点数 < 3 返回 nil"
          (and (null (saw-blade:sawtooth nil))
               (null (saw-blade:sawtooth '((0.0 0.0 0.0))))
               (null (saw-blade:sawtooth '((0.0 0.0 0.0) (1.0 0.0 0.0))))))
        (saw-blade:test-check "事务包装函数已加载"
          (and saw-blade:with-undo saw-blade:point-p
               saw-blade:points-valid-p saw-blade:positive-number-p
               saw-blade:angle-value))

        ;; AI 无交互入口：校验失败即返回 nil，不取点、不绘图
        (saw-blade:test-check "AI 入口函数已加载"
          (and saw-blade:ai-draw-circle
               saw-blade:ai-draw-sawtooth
               saw-blade:ename-list))
        (saw-blade:test-check "ai-draw-circle 非法参数返回 nil"
          (and (null (saw-blade:ai-draw-circle nil 6 12))
               (null (saw-blade:ai-draw-circle '(0.0 0.0 0.0) 0 12))
               (null (saw-blade:ai-draw-circle '(0.0 0.0 0.0) 6 0))))
        (saw-blade:test-check "ai-draw-sawtooth 非法参数返回 nil"
          (and (null (saw-blade:ai-draw-sawtooth nil '(50.0 0.0 0.0) 10))
               (null (saw-blade:ai-draw-sawtooth '(0.0 0.0 0.0) nil 10))
               (null (saw-blade:ai-draw-sawtooth '(0.0 0.0 0.0) '(50.0 0.0 0.0) 0))))

        (setq r (zerop saw-blade:*test-fail*))
        (princ (strcat "\n结果: " (itoa saw-blade:*test-pass*) " 通过 / "
                       (itoa saw-blade:*test-fail*) " 失败"))
        (if (not r)
          (progn (princ "\n失败项: ")
                 (foreach x (reverse saw-blade:*test-fails*)
                   (princ (strcat x " ")))))
        (princ)
        r)))

(princ "\n;; saw-blade tests loaded. Run (saw-blade:test-run).\n")
