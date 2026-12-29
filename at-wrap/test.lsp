;; at-wrap/test.lsp — 纯逻辑自测（不依赖 CAD 图元/交互，不加入包 :FILES）
;; 用法（CAD 中，先安装/加载 at-wrap 包）:
;;   (load "at-wrap/test.lsp")
;;   (at-wrap:test-run)
;; 返回值：T 全部通过 / nil 有失败。

(setq at-wrap:*test-pass* 0
      at-wrap:*test-fail* 0
      at-wrap:*test-fails* nil)

(defun at-wrap:test-check (name cond)
  "内部：记录一条断言结果。"
  "T 或 nil"
  "(at-wrap:test-check \"示例\" T)"
  (if cond
      (progn (setq at-wrap:*test-pass* (1+ at-wrap:*test-pass*)) T)
    (progn
      (setq at-wrap:*test-fail* (1+ at-wrap:*test-fail*)
            at-wrap:*test-fails* (cons name at-wrap:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun at-wrap:test-near (name got exp tol)
  "内部：数值近似断言。"
  "T 或 nil"
  "(at-wrap:test-near \"长度\" 12.5 12.5 1e-9)"
  (at-wrap:test-check name
                      (and (numberp got)
                           (<= (abs (- got exp)) tol))))

(defun at-wrap:test-run (/ res pts left right)
  "运行 at-wrap 纯逻辑自测，返回 T 表示全部通过。"
  "T 或 nil"
  "(at-wrap:test-run)"
  (setq at-wrap:*test-pass* 0
        at-wrap:*test-fail* 0
        at-wrap:*test-fails* nil)
  (princ "\n=== at-wrap 纯逻辑自测 ===")

  ;; 点/插值/选项
  (at-wrap:test-check "pt3 2d" (equal '(1.0 2.0 0.0) (at-wrap:pt3 '(1 2))))
  (at-wrap:test-check "pt3 3d" (equal '(1.0 2.0 3.0) (at-wrap:pt3 '(1 2 3))))
  (at-wrap:test-check "lerp"
                      (equal '(5.0 0.0 0.0)
                             (at-wrap:lerp '(0 0 0) '(10 0 0) 0.5)))
  (at-wrap:test-check "opt 字符串键"
                      (equal "left"
                             (at-wrap:opt '(("side" . "left"))
                                          "side" "both")))
  (at-wrap:test-check "opt 大小写键"
                      (equal 80.0
                             (at-wrap:opt '(("INTERVAL" . 80.0))
                                          "interval" nil)))
  (at-wrap:test-check "opt 缺省"
                      (equal "both" (at-wrap:opt nil "side" "both")))

  ;; 距离采样
  (at-wrap:test-check "sample-distances"
                      (equal '(0.0 5.0 10.0)
                             (at-wrap:sample-distances 0.0 10.0 5.0)))
  (at-wrap:test-check "sample-distances 非法"
                      (null (at-wrap:sample-distances 10.0 5.0 1.0)))

  ;; 折线长度/行走
  (at-wrap:test-near "poly-length 开放"
                     (at-wrap:poly-length '((0 0) (10 0) (10 10)) nil)
                     20.0 1e-9)
  (at-wrap:test-near "poly-length 闭合"
                     (at-wrap:poly-length '((0 0) (10 0) (10 10)) T)
                     34.142135 1e-4)
  (at-wrap:test-check "walk-poly 中点"
                      (equal '(50.0 0.0 0.0)
                             (at-wrap:walk-poly '((0 0) (100 0)) 50.0 nil)))

  ;; 偏移
  (setq res (at-wrap:offset-points '((0 0) (100 0)) 20.0 "both")
        left (car res)
        right (cadr res))
  (at-wrap:test-check "offset both 左边界"
                      (equal '(0.0 10.0 0.0) (car left)))
  (at-wrap:test-check "offset both 右边界"
                      (equal '(0.0 -10.0 0.0) (car right)))
  (setq res (at-wrap:offset-points '((0 0) (100 0)) 20.0 "left"))
  (at-wrap:test-check "offset left 返回点表"
                      (and (listp res) (equal '(0.0 10.0 0.0) (car res))))
  (at-wrap:test-check "offset 非法宽度"
                      (null (at-wrap:offset-points '((0 0) (100 0)) 0 nil)))

  ;; 椭圆采样/弧长（纯逻辑兜底）
  (at-wrap:test-check "ellipse-point 起点"
                      (equal '(100.0 0.0 0.0)
                             (at-wrap:ellipse-point
                              '(0 0 0) '(100 0 0) '(0 50 0) 0.0)))
  (at-wrap:test-check "ellipse-point 1/4"
                      (equal '(0.0 50.0 0.0)
                             (at-wrap:ellipse-point
                              '(0 0 0) '(100 0 0) '(0 50 0) (/ pi 2.0))))
  (at-wrap:test-near "ellipse-arc-length 周长"
                     (at-wrap:ellipse-arc-length
                      '(0 0 0) '(100 0 0) '(0 50 0) 0.0 (* 2.0 pi))
                     484.422 0.5)

  ;; 闭合斜接（内部函数）
  (setq pts (at-wrap:offset-one-side
             '((0 0 0) (100 0 0) (100 100 0) (0 100 0)) 10.0 T))
  (at-wrap:test-check "offset-one-side 闭合顶点数"
                      (= 4 (length pts)))

  ;; 材料用量换算
  (setq res (at-wrap:calc-usage 1000.0 100.0 1.0 0.0 1.4 25.0 "kg"))
  (at-wrap:test-near "用量-面积 m²"
                     (cdr (assoc "area" res)) 0.1 1e-9)
  (at-wrap:test-near "用量-米数"
                     (cdr (assoc "meters" res)) 1.0 1e-9)
  (at-wrap:test-near "用量-重量 kg"
                     (cdr (assoc "weight" res)) 0.14 1e-9)
  (at-wrap:test-near "用量-金额"
                     (cdr (assoc "cost" res)) 3.5 1e-9)
  (setq res (at-wrap:calc-usage 1000.0 100.0 1.0 100.0 1.0 0.0 "m2"))
  (at-wrap:test-check "用量-节距折算带长"
                      (> (cdr (assoc "tape-length" res)) 1000.0))
  (at-wrap:test-check "用量-非法长度"
                      (null (at-wrap:calc-usage -1.0 100.0 1.0 0.0 1.0 0.0 "kg")))
  (setq res (at-wrap:usage-opts nil))
  (at-wrap:test-near "用量-默认宽度回退"
                     (cdr (assoc "width" res)) 100.0 1e-9)
  (setq res (at-wrap:usage-opts '(("width" . 200.0) ("density" . 2.5))))
  (at-wrap:test-near "用量-opts 覆盖宽度"
                     (cdr (assoc "width" res)) 200.0 1e-9)
  (at-wrap:test-near "用量-opts 覆盖密度"
                     (cdr (assoc "density" res)) 2.5 1e-9)

  ;; 波纹节蛇形点表
  (setq res (at-wrap:ripple-points '(0 -10 0) '(0 10 0) '(1 0 0) 2.0 8 2))
  (at-wrap:test-check "ripple 点数" (= 9 (length res)))
  (at-wrap:test-check "ripple 起点"
                      (equal '(0.0 -10.0 0.0) (car res)))
  (at-wrap:test-check "ripple 终点"
                      (equal '(0.0 10.0 0.0) (car (reverse res))))
  (at-wrap:test-near "ripple 波峰偏移" (car (nth 1 res)) 2.0 1e-9)
  (at-wrap:test-near "ripple 波谷偏移" (car (nth 3 res)) -2.0 1e-9)
  (at-wrap:test-check "ripple 非法参数"
                      (null (at-wrap:ripple-points '(0 0 0) '(0 1 0)
                                                   '(1 0 0) 0.0 8 2)))

  (princ (strcat "\n=== 自测完成: 通过 "
                 (itoa at-wrap:*test-pass*)
                 " / 失败 " (itoa at-wrap:*test-fail*)
                 " ==="))
  (if (= 0 at-wrap:*test-fail*) T nil))

(princ)
