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
  (setq res (at-wrap:ellipse-point
             '(0 0 0) '(100 0 0) '(0 50 0) (/ pi 2.0)))
  (at-wrap:test-near "ellipse-point 1/4 x" (car res) 0.0 1e-6)
  (at-wrap:test-near "ellipse-point 1/4 y" (cadr res) 50.0 1e-6)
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
  (setq left (car (reverse res)))
  (at-wrap:test-check "ripple 终点"
                      (< (distance left '(0.0 10.0 0.0)) 1e-6))
  (at-wrap:test-near "ripple 波峰偏移" (car (nth 1 res)) 2.0 1e-6)
  (at-wrap:test-near "ripple 波谷偏移" (car (nth 3 res)) -2.0 1e-6)
  (at-wrap:test-check "ripple 非法参数"
                      (null (at-wrap:ripple-points '(0 0 0) '(0 1 0)
                                                   '(1 0 0) 0.0 8 2)))
  (at-wrap:test-check "ripple 非法分段"
                      (null (at-wrap:ripple-points '(0 0 0) '(0 1 0)
                                                   '(1 0 0) 1.0 8.5 2)))

  ;; 碰撞/重叠检测几何（纯逻辑）
  (at-wrap:test-near "cross2" (at-wrap:cross2 '(0 0) '(10 0) '(5 5))
                     50.0 1e-9)
  (at-wrap:test-check "seg 相交"
                      (at-wrap:seg-intersect-p '(0 0) '(10 0) '(5 -5) '(5 5)))
  (at-wrap:test-check "seg 平行不相交"
                      (null (at-wrap:seg-intersect-p
                             '(0 0) '(10 0) '(0 5) '(10 5))))
  (at-wrap:test-check "seg 端点接触"
                      (at-wrap:seg-intersect-p '(0 0) '(10 0) '(10 0) '(10 5)))
  (at-wrap:test-check "seg 共线重叠"
                      (at-wrap:seg-intersect-p '(0 0) '(10 0) '(5 0) '(15 0)))
  (at-wrap:test-near "pt-seg-dist" (at-wrap:pt-seg-dist '(5 5) '(0 0) '(10 0))
                     5.0 1e-9)
  (at-wrap:test-near "pt-seg-dist 延长线"
                     (at-wrap:pt-seg-dist '(-5 0) '(0 0) '(10 0))
                     5.0 1e-9)
  (at-wrap:test-near "seg-dist 平行"
                     (at-wrap:seg-dist '(0 0) '(10 0) '(0 5) '(10 5))
                     5.0 1e-9)
  (at-wrap:test-near "seg-dist 相交"
                     (at-wrap:seg-dist '(0 0) '(10 0) '(5 -5) '(5 5))
                     0.0 1e-9)
  (setq res (at-wrap:pts-box '((0 0) (10 5) (-2 3))))
  (at-wrap:test-check "pts-box"
                      (and (= -2.0 (nth 0 res)) (= 0.0 (nth 1 res))
                           (= 10.0 (nth 2 res)) (= 5.0 (nth 3 res))))
  (at-wrap:test-check "boxes-hit-p 重叠"
                      (at-wrap:boxes-hit-p '(0 0 10 10) '(8 8 20 20) 0.0))
  (at-wrap:test-check "boxes-hit-p 不相交"
                      (null (at-wrap:boxes-hit-p '(0 0 10 10) '(20 20 30 30) 0.0)))
  (at-wrap:test-check "poly-segs 开放"
                      (= 1 (length (at-wrap:poly-segs '((0 0) (10 0)) nil))))
  (at-wrap:test-check "poly-segs 闭合"
                      (= 2 (length (at-wrap:poly-segs '((0 0) (10 0)) T))))
  (at-wrap:test-check "polys-collide-p 相交"
                      (at-wrap:polys-collide-p
                       '((0 0) (10 0)) nil '((5 -5) (5 5)) nil 0.0))
  (at-wrap:test-check "polys-collide-p 远离"
                      (null (at-wrap:polys-collide-p
                             '((0 0) (10 0)) nil '((0 100) (10 100)) nil 0.0)))
  (at-wrap:test-check "polys-collide-p 容差"
                      (at-wrap:polys-collide-p
                       '((0 0) (10 0)) nil '((0 1) (10 1)) nil 1.5))
  (at-wrap:test-check "pts-near-poly-p 带内"
                      (at-wrap:pts-near-poly-p
                       '((5 3)) '((0 0) (10 0)) nil 4.0))
  (at-wrap:test-check "check-overlap-enabled 默认"
                      (at-wrap:check-overlap-enabled nil))
  (at-wrap:test-check "check-overlap-enabled off"
                      (null (at-wrap:check-overlap-enabled
                             '(("check-overlap" . "off")))))
  (at-wrap:test-check "check-overlap-enabled 0"
                      (null (at-wrap:check-overlap-enabled
                             '(("check-overlap" . 0)))))

  (princ (strcat "\n=== 自测完成: 通过 "
                 (itoa at-wrap:*test-pass*)
                 " / 失败 " (itoa at-wrap:*test-fail*)
                 " ==="))
  (if (= 0 at-wrap:*test-fail*) T nil))

;;
;; CAD 集成自测（需要 CAD 环境与已加载的 at-wrap 包；会创建临时图元并清理）
;; 验证 ARC / CIRCLE / SPLINE / 闭合多段线的边界、纹理与 UNDO 分组。
;;

(defun at-wrap:test-cad-parts (ents / polys closed openn lines other ed typ f)
  "内部：统计图元表中 LWPOLYLINE 边界（闭合/开放）、LINE 与其它图元数量。"
  "列表 (多段线 闭合 开放 直线 其它)"
  "(at-wrap:test-cad-parts ents)"
  (setq polys 0 closed 0 openn 0 lines 0 other 0)
  (foreach e ents
    (setq ed (if (and e (entget e)) (entget e) nil))
    (if (null ed)
        (setq other (1+ other))
      (progn
        (setq typ (strcase (cdr (assoc 0 ed))))
        (cond
          ((= typ "LWPOLYLINE")
           (setq polys (1+ polys)
                 f (cdr (assoc 70 ed)))
           (if (and (numberp f) (= 1 (logand 1 f)))
               (setq closed (1+ closed))
             (setq openn (1+ openn))))
          ((= typ "LINE") (setq lines (1+ lines)))
          (t (setq other (1+ other)))))))
  (list polys closed openn lines other))

(defun at-wrap:test-cad-kind-ok (ents kind / ok)
  "内部：检查结果图元是否都写入指定 AT-WRAP xdata 材料类型。"
  "T 或 nil"
  "(at-wrap:test-cad-kind-ok ents \"pvc\")"
  (setq ok T)
  (foreach e ents
    (if (not (and e (entget e) (equal (at-wrap:ent-kind e) kind)))
        (setq ok nil)))
  ok)

(defun at-wrap:test-cad-radii-ok (ents cen r1 r2 tol
                                 / ok n ed typ d)
  "内部：检查多段线边界顶点到圆心的半径是否落在 r1/r2 附近（容差 tol）。"
  "T 或 nil"
  "(at-wrap:test-cad-radii-ok ents '(0 0 0) 80.0 120.0 1.0)"
  (setq ok T n 0)
  (foreach e ents
    (setq ed (if (and e (entget e)) (entget e) nil))
    (if (and ed (= "LWPOLYLINE" (strcase (cdr (assoc 0 ed)))))
        (foreach x ed
          (if (= 10 (car x))
              (progn
                (setq n (1+ n)
                      d (distance (list (cadr x) (caddr x) 0.0) cen))
                (if (not (or (<= (abs (- d r1)) tol)
                             (<= (abs (- d r2)) tol)))
                    (setq ok nil)))))))
  (if (> n 0) ok nil))

(defun at-wrap:test-cad-undo (src ents / ok)
  "内部：执行一次 UNDO，检查新建图元全部撤销且源曲线保留。"
  "T 或 nil"
  "(at-wrap:test-cad-undo src ents)"
  (command "_.U")
  (setq ok T)
  (foreach e ents
    (if (and e (entget e)) (setq ok nil)))
  (if (or (null src) (null (entget src))) (setq ok nil))
  ok)

(defun at-wrap:test-cad-drop (src ents)
  "内部：清理集成自测临时源曲线与新建图元。"
  "nil"
  "(at-wrap:test-cad-drop src ents)"
  (foreach e ents
    (if (and e (entget e)) (entdel e)))
  (if (and src (entget src)) (entdel src))
  (princ))

(defun at-wrap:test-cad (/ src r parts ok src2 res usage)
  "CAD 真机集成自测：ARC/CIRCLE/SPLINE/闭合多段线的边界、纹理与 UNDO 分组。
  会在当前图纸创建临时曲线，验证后撤销并删除临时图元。
  返回 T 表示全部通过；失败明细见 at-wrap:*test-fails*。
  示例: (at-wrap:test-cad)"
  "T 或 nil"
  "(at-wrap:test-cad)"
  (setq at-wrap:*test-pass* 0
        at-wrap:*test-fail* 0
        at-wrap:*test-fails* nil)
  (princ "\n=== at-wrap CAD 集成自测 ===")

  ;; ARC：2 条开放边界 + 2 封口 + 7 条斜线纹理，边界半径 80/120
  (setq src (entmakex
             '((0 . "ARC") (100 . "AcDbEntity")
               (100 . "AcDbCircle") (10 0.0 0.0 0.0) (40 . 100.0)
               (100 . "AcDbArc") (50 . 0.0) (51 . 1.5707963267948966)))
        r (if src (at-wrap:ai-draw
                   src "pvc"
                   '(("width" . 40.0) ("interval" . 20.0)))
          nil)
        parts (if r (at-wrap:test-cad-parts r) nil))
  (at-wrap:test-check "CAD ARC 生成"
                      (and src r (= (length r) 11)))
  (at-wrap:test-check "CAD ARC 边界/封口/纹理"
                      (and parts (= 2 (nth 0 parts)) (= 0 (nth 1 parts))
                           (= 2 (nth 2 parts)) (= 9 (nth 3 parts))
                           (= 0 (nth 4 parts))))
  (at-wrap:test-check "CAD ARC 偏移半径"
                      (at-wrap:test-cad-radii-ok r '(0 0 0) 80.0 120.0 1.0))
  (at-wrap:test-check "CAD ARC xdata"
                      (and r (at-wrap:test-cad-kind-ok r "pvc")))
  (if (and src r)
      (at-wrap:test-check "CAD ARC UNDO 分组"
                          (at-wrap:test-cad-undo src r)))
  (at-wrap:test-cad-drop src r)

  ;; CIRCLE：2 条闭合边界（无封口）+ 25 条横线纹理，边界半径 65/95
  (setq src (entmakex
             '((0 . "CIRCLE") (100 . "AcDbEntity")
               (100 . "AcDbCircle") (10 0.0 0.0 0.0) (40 . 80.0)))
        r (if src (at-wrap:ai-draw
                   src "cloth"
                   '(("width" . 30.0) ("interval" . 20.0)))
          nil)
        parts (if r (at-wrap:test-cad-parts r) nil))
  (at-wrap:test-check "CAD CIRCLE 生成"
                      (and src r (= (length r) 27)))
  (at-wrap:test-check "CAD CIRCLE 闭合边界/纹理"
                      (and parts (= 2 (nth 0 parts)) (= 2 (nth 1 parts))
                           (= 0 (nth 2 parts)) (= 25 (nth 3 parts))
                           (= 0 (nth 4 parts))))
  (at-wrap:test-check "CAD CIRCLE 偏移半径"
                      (at-wrap:test-cad-radii-ok r '(0 0 0) 65.0 95.0 1.0))
  (at-wrap:test-check "CAD CIRCLE xdata"
                      (and r (at-wrap:test-cad-kind-ok r "cloth")))
  (if (and src r)
      (at-wrap:test-check "CAD CIRCLE UNDO 分组"
                          (at-wrap:test-cad-undo src r)))
  (at-wrap:test-cad-drop src r)

  ;; SPLINE：2 条开放边界 + 2 封口 + 横线纹理
  (setq src (entmakex
             (list '(0 . "SPLINE") '(100 . "AcDbEntity")
                   '(100 . "AcDbSpline")
                   '(70 . 8) '(71 . 3) '(72 . 4) '(73 . 4) '(74 . 0)
                   '(42 . 0.0000001) '(43 . 0.0000001)
                   '(40 . 0.0) '(40 . 0.0)
                   '(40 . 0.0) '(40 . 0.0)
                   '(40 . 1.0) '(40 . 1.0)
                   '(40 . 1.0) '(40 . 1.0)
                   '(10 0.0 0.0 0.0) '(10 50.0 80.0 0.0)
                   '(10 100.0 -40.0 0.0) '(10 150.0 30.0 0.0)))
        r (if src (at-wrap:ai-draw
                   src "corrugated"
                   '(("width" . 20.0) ("interval" . 30.0)))
          nil)
        parts (if r (at-wrap:test-cad-parts r) nil))
  (at-wrap:test-check "CAD SPLINE 生成"
                      (and src r (> (length r) 4)))
  (at-wrap:test-check "CAD SPLINE 边界/纹理"
                      (and parts (= 2 (nth 0 parts)) (= 0 (nth 1 parts))
                           (= 2 (nth 2 parts)) (>= (nth 3 parts) 3)
                           (= 0 (nth 4 parts))))
  (at-wrap:test-check "CAD SPLINE xdata"
                      (and r (at-wrap:test-cad-kind-ok r "corrugated")))
  (if (and src r)
      (at-wrap:test-check "CAD SPLINE UNDO 分组"
                          (at-wrap:test-cad-undo src r)))
  (at-wrap:test-cad-drop src r)

  ;; 闭合 LWPOLYLINE：pvc 纹理
  (setq src (entmakex
             '((0 . "LWPOLYLINE") (100 . "AcDbEntity")
               (100 . "AcDbPolyline") (90 . 4) (70 . 1)
               (10 0.0 0.0) (10 200.0 0.0)
               (10 200.0 100.0) (10 0.0 100.0)))
        r (if src (at-wrap:ai-draw
                   src "pvc"
                   '(("width" . 20.0) ("interval" . 30.0)))
          nil)
        parts (if r (at-wrap:test-cad-parts r) nil))
  (at-wrap:test-check "CAD 闭合多段线 PVC 生成"
                      (and src r (> (length r) 2)))
  (at-wrap:test-check "CAD 闭合多段线 PVC 边界/纹理"
                      (and parts (= 2 (nth 0 parts)) (= 2 (nth 1 parts))
                           (= 0 (nth 2 parts)) (> (nth 3 parts) 0)
                           (= 0 (nth 4 parts))))
  (at-wrap:test-check "CAD 闭合多段线 PVC xdata"
                      (and r (at-wrap:test-cad-kind-ok r "pvc")))
  (if (and src r)
      (at-wrap:test-check "CAD 闭合多段线 PVC UNDO 分组"
                          (at-wrap:test-cad-undo src r)))
  (at-wrap:test-cad-drop src r)

  ;; 闭合 LWPOLYLINE：闭口波纹管（闭合边界 + 中线 + 蛇形波纹 LWPOLYLINE）
  (setq src (entmakex
             '((0 . "LWPOLYLINE") (100 . "AcDbEntity")
               (100 . "AcDbPolyline") (90 . 4) (70 . 1)
               (10 0.0 0.0) (10 200.0 0.0)
               (10 200.0 100.0) (10 0.0 100.0)))
        r (if src (at-wrap:ai-draw
                   src "closed-corrugated"
                   '(("width" . 20.0) ("interval" . 30.0)))
          nil)
        parts (if r (at-wrap:test-cad-parts r) nil))
  (at-wrap:test-check "CAD 闭合多段线波纹生成"
                      (and src r (> (length r) 3)))
  (at-wrap:test-check "CAD 闭合多段线波纹边界/波纹节"
                      (and parts (= 3 (nth 1 parts)) (> (nth 2 parts) 0)
                           (= 0 (nth 3 parts)) (= 0 (nth 4 parts))))
  (at-wrap:test-check "CAD 闭合多段线波纹 xdata"
                      (and r (at-wrap:test-cad-kind-ok
                              r "closed-corrugated")))
  (if (and src r)
      (at-wrap:test-check "CAD 闭合多段线波纹 UNDO 分组"
                          (at-wrap:test-cad-undo src r)))
  (at-wrap:test-cad-drop src r)

  ;; 批量包覆：两条直线按同一配置生成并汇总用量
  (setq src (entmakex
             '((0 . "LINE") (100 . "AcDbEntity")
               (100 . "AcDbLine") (10 0.0 0.0 0.0) (11 100.0 0.0 0.0)))
        src2 (entmakex
              '((0 . "LINE") (100 . "AcDbEntity")
                (100 . "AcDbLine") (10 0.0 50.0 0.0) (11 100.0 50.0 0.0)))
        res (if (and src src2)
                (at-wrap:ai-batch-draw
                 (list src src2) "tube"
                 '(("width" . 20.0) ("interval" . 50.0)))
              nil)
        r (if res (cdr (assoc "entities" res)) nil)
        usage (if res (car (cdr (assoc "usage" res))) nil))
  (at-wrap:test-check "CAD 批量生成"
                      (and src src2 res (= 2 (cdr (assoc "drawn" res)))
                           (= 0 (cdr (assoc "skipped" res)))
                           (listp r) (> (length r) 0)))
  (at-wrap:test-check "CAD 批量用量汇总"
                      (and usage (= 2 (cdr (assoc "count" usage)))
                           (numberp (cdr (assoc "length" usage)))
                           (<= (abs (- (cdr (assoc "length" usage))
                                       200.0)) 1e-6)))
  (at-wrap:test-check "CAD 批量 xdata"
                      (and r (at-wrap:test-cad-kind-ok r "tube")))
  (if (and src src2 res r)
      (progn
        (command "_.U")
        (setq ok T)
        (foreach e r
          (if (and e (entget e)) (setq ok nil)))
        (if (or (null (entget src)) (null (entget src2)))
            (setq ok nil))
        (at-wrap:test-check "CAD 批量 UNDO 分组" ok)))
  (foreach e r
    (if (and e (entget e)) (entdel e)))
  (if (and src (entget src)) (entdel src))
  (if (and src2 (entget src2)) (entdel src2))

  ;; 同图层碰撞/重叠检测：已绘制包覆带被检出，远离曲线不误报
  (setq src (entmakex
             '((0 . "LINE") (100 . "AcDbEntity")
               (100 . "AcDbLine") (10 0.0 0.0 0.0) (11 100.0 0.0 0.0)))
        r (if src (at-wrap:ai-draw
                   src "pvc"
                   '(("width" . 40.0) ("interval" . 50.0)))
          nil)
        src2 (entmakex
              '((0 . "LINE") (100 . "AcDbEntity")
                (100 . "AcDbLine") (10 0.0 1000.0 0.0) (11 100.0 1000.0 0.0)))
        res (if (and src r)
                (at-wrap:ai-overlap-check
                 src "pvc" '(("width" . 40.0)))
              nil)
        usage (if (and src2 r)
                  (at-wrap:ai-overlap-check
                   src2 "pvc" '(("width" . 40.0)))
                T))
  (at-wrap:test-check "CAD 重叠检测命中同图层包覆"
                      (and res (>= (cdr (assoc "count" res)) 1)
                           (= (cdr (assoc "layer" res)) "WRAP-PVC")
                           (listp (cdr (assoc "entities" res)))))
  (at-wrap:test-check "CAD 重叠检测远离不误报"
                      (null usage))
  (at-wrap:test-cad-drop src r)
  (if (and src2 (entget src2)) (entdel src2))

  (princ (strcat "\n=== CAD 集成自测完成: 通过 "
                 (itoa at-wrap:*test-pass*)
                 " / 失败 " (itoa at-wrap:*test-fail*)
                 " ==="))
  (if (= 0 at-wrap:*test-fail*) T nil))

(princ)
