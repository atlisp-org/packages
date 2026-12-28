;;; ============================================================
;;; at-interior/detail2.lsp — 室内细部补充（补 iMini 缺口）
;;;   drawer-sec   抽屉/层板剖面
;;;   ceiling-step 跌级吊顶剖面（灯槽）
;;;   wall-pad     墙面垫板（木方垫板）
;;;   pipe-break   圆管剖断线
;;; AI 入口：at-interior:ai-drawer-sec / ai-ceiling-step / ai-wall-pad /
;;;          ai-pipe-break
;;; ============================================================

(@:add-menus
  '(("装修工具"
     ("抽屉剖面" "(at-interior:drawer-sec)")
     ("跌级吊顶剖面" "(at-interior:ceiling-step)")
     ("墙面垫板" "(at-interior:wall-pad)")
     ("圆管剖断线" "(at-interior:pipe-break)"))))

;;; ---------------------------------------------------------------
;;; 抽屉 / 层板剖面
;;; ---------------------------------------------------------------

(defun at-interior:ai-drawer-sec (p1 p2 height n depth / u ents i yi front
                                 top bot lay)
  "AI 入口：柜体抽屉/层板剖面，返回图元表。
  p1 p2: 柜体底边（p1→p2 为宽度方向）；height: 柜高（缺省 800）；
  n: 抽屉层数（缺省 3）；depth: 柜深（缺省 500）。
  画法：柜体矩形 + 每层抽屉面板（内缩 20）+ 拉手短线 + 层板线。
  示例: (at-interior:ai-drawer-sec '(0 0) '(600 0) 800 3 500)"
  "图元表或 nil"
  "(at-interior:ai-drawer-sec p1 p2 800 3 500)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (or height (setq height 800.0))
        (or n (setq n 3))
        (or depth (setq depth 500.0))
        (setq lay (mi-ensure-layer "mi-gj" 8 nil))
        (if lay (setvar "CLAYER" lay))
        (setq u (mi-perp (mi-vec p1 p2) 0))
        (setq ents (list (mi-rect p1 p2 height 0)))
        (setq i 0)
        (while (< i n)
          (setq bot (* (/ (float i) n) height)
                top (* (/ (float (1+ i)) n) height))
          ;; 抽屉面板（内缩 20，留缝 5）
          (setq front (mi-rect
                       (mi-off p1 (mi-scale u (+ bot 5.0)))
                       (mi-off p2 (mi-scale u (+ bot 5.0)))
                       (- (- top bot) 10.0) 0))
          (if front (setq ents (cons front ents)))
          ;; 拉手（面板中部短横线）
          (setq ents (cons (mi-line
                            (mi-off (mi-off p1 (mi-scale (mi-vec p1 p2) (* 0.6
                                                                (mi-len (mi-vec p1 p2)))))
                                    (mi-scale u (+ bot (/ (- top bot) 2.0))))
                            (mi-off (mi-off p1 (mi-scale (mi-vec p1 p2)
                                                         (+ (* 0.6 (mi-len (mi-vec p1 p2))) 60.0)))
                                    (mi-scale u (+ bot (/ (- top bot) 2.0)))))
                          ents))
          (setq i (1+ i)))
        ;; 柜深线（侧面）
        (setq ents (cons (mi-line p1 (mi-off p1 (mi-scale u (- depth)))) ents))
        (setq ents (cons (mi-line p2 (mi-off p2 (mi-scale u (- depth)))) ents))
        (vl-remove nil ents))))

(defun at-interior:drawer-sec (/ p1 p2 h n d)
  "交互：抽屉/层板剖面（底边→柜高→层数→柜深）。"
  "图元表或 nil"
  "(at-interior:drawer-sec)"
  (setq p1 (getpoint "\n柜体底边起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n柜体底边终点: "))
        (if p2
            (progn
              (setq h (getreal "\n柜体高度 <800>: "))
              (setq n (getint "\n抽屉层数 <3>: "))
              (setq d (getreal "\n柜深 <500>: "))
              (command "_.UNDO" "Begin")
              (at-interior:ai-drawer-sec p1 p2 h n d)
              (command "_.UNDO" "End")
              (princ))))))

;;; ---------------------------------------------------------------
;;; 跌级吊顶剖面（灯槽）
;;; ---------------------------------------------------------------

(defun at-interior:ai-ceiling-step (p1 p2 drop step-width step-drop
                                   / ents u w a b lay h1 h2 d1 d2)
  "AI 入口：跌级吊顶剖面（两级+灯槽），返回图元表。
  p1 p2: 板底线；drop: 总下吊（缺省 300）；step-width: 跌级宽（缺省 600）；
  step-drop: 二级下吊（缺省 150，≤drop）。
  画法：顶板线、一级吊杆、二级吊板、灯槽口、石膏板厚线。
  示例: (at-interior:ai-ceiling-step '(0 0) '(6000 0) 300 600 150)"
  "图元表或 nil"
  "(at-interior:ai-ceiling-step p1 p2 300 600 150)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (or drop (setq drop 300.0))
        (or step-width (setq step-width 600.0))
        (or step-drop (setq step-drop 150.0))
        (if (> step-drop drop) (setq step-drop drop))
        (setq lay (mi-ensure-layer "mi-ceil" 8 nil))
        (if lay (setvar "CLAYER" lay))
        (setq u (mi-perp (mi-vec p1 p2) 0)
              w (mi-len (mi-vec p1 p2)))
        (setq h1 drop h2 (- drop step-drop))
        (setq ents
              (list
               ;; 原顶/板底线
               (mi-line p1 p2)
               ;; 一级吊板（设计标高）
               (mi-line (mi-off p1 (mi-scale u h1)) (mi-off p2 (mi-scale u h1)))
               ;; 二级吊板（跌级，距 p1 端 step-width）
               (mi-line (mi-off (mi-off p1 (mi-scale (mi-vec p1 p2)
                                                     step-width))
                                (mi-scale u h2))
                        (mi-off (mi-off p2 (mi-scale (mi-vec p1 p2) (- w step-width)))
                                (mi-scale u h2)))
               ;; 灯槽口（跌级立面）
               (mi-line (mi-off (mi-off p1 (mi-scale (mi-vec p1 p2) step-width))
                                (mi-scale u h1))
                        (mi-off (mi-off p1 (mi-scale (mi-vec p1 p2) step-width))
                                (mi-scale u h2)))
               (mi-line (mi-off (mi-off p2 (mi-scale (mi-vec p1 p2) (- w step-width)))
                                (mi-scale u h1))
                        (mi-off (mi-off p2 (mi-scale (mi-vec p1 p2) (- w step-width)))
                                (mi-scale u h2)))))
        ;; 吊杆（两级各两根，示意）
        (foreach a (list (mi-off p1 (mi-scale (mi-vec p1 p2) (/ w 4.0)))
                         (mi-off p1 (mi-scale (mi-vec p1 p2) (/ (* 3.0 w) 4.0))))
          (setq ents (cons (mi-line a (mi-off a (mi-scale u h1))) ents)))
        (foreach a (list (mi-off p1 (mi-scale (mi-vec p1 p2) (+ step-width 200.0)))
                         (mi-off p2 (mi-scale (mi-vec p1 p2) (+ step-width 200.0))))
          (setq ents (cons (mi-line (mi-off a (mi-scale u h1))
                                    (mi-off a (mi-scale u h2)))
                           ents)))
        (vl-remove nil ents))))

(defun at-interior:ceiling-step (/ p1 p2 d sw sd)
  "交互：跌级吊顶剖面（板底线→总下吊→跌级宽→二级下吊）。"
  "图元表或 nil"
  "(at-interior:ceiling-step)"
  (setq p1 (getpoint "\n板底线起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n板底线终点: "))
        (if p2
            (progn
              (setq d (getreal "\n总下吊 <300>: "))
              (setq sw (getreal "\n跌级宽 <600>: "))
              (setq sd (getreal "\n二级下吊 <150>: "))
              (command "_.UNDO" "Begin")
              (at-interior:ai-ceiling-step p1 p2 d sw sd)
              (command "_.UNDO" "End")
              (princ))))))

;;; ---------------------------------------------------------------
;;; 墙面垫板（木方垫板）
;;; ---------------------------------------------------------------

(defun at-interior:ai-wall-pad (p1 p2 height pad-w gap thick / u ents i n
                                a b lay)
  "AI 入口：墙面垫板（沿墙线布置木方垫板），返回图元表。
  p1 p2: 墙线；height: 垫板高度（缺省 200）；pad-w: 单块宽（缺省 400）；
  gap: 间距（缺省 600）；thick: 板厚（缺省 18）。
  示例: (at-interior:ai-wall-pad '(0 0) '(3000 0) 200 400 600 18)"
  "图元表或 nil"
  "(at-interior:ai-wall-pad p1 p2 200 400 600 18)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (or height (setq height 200.0))
        (or pad-w (setq pad-w 400.0))
        (or gap (setq gap 600.0))
        (or thick (setq thick 18.0))
        (setq lay (mi-ensure-layer "mi-gj" 8 nil))
        (if lay (setvar "CLAYER" lay))
        (setq u (mi-perp (mi-vec p1 p2) 0))
        (setq ents (list (mi-line p1 p2)))
        (setq i 0)
        (while (< (+ i pad-w) (mi-len (mi-vec p1 p2)))
          (setq a (mi-off p1 (mi-scale (mi-vec p1 p2) i))
                b (mi-off p1 (mi-scale (mi-vec p1 p2) (+ i pad-w))))
          (setq ents (cons (mi-rect a b height 0) ents))
          (setq ents (cons (mi-line (mi-off a (mi-scale u (- thick)))
                                    (mi-off b (mi-scale u (- thick))))
                           ents))
          (setq i (+ i pad-w gap)))
        (vl-remove nil ents))))

(defun at-interior:wall-pad (/ p1 p2 h pw gap tk)
  "交互：墙面垫板（墙线→高度→板宽→间距→板厚）。"
  "图元表或 nil"
  "(at-interior:wall-pad)"
  (setq p1 (getpoint "\n墙线起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n墙线终点: "))
        (if p2
            (progn
              (setq h (getreal "\n垫板高度 <200>: "))
              (setq pw (getreal "\n单块宽 <400>: "))
              (setq gap (getreal "\n间距 <600>: "))
              (setq tk (getreal "\n板厚 <18>: "))
              (command "_.UNDO" "Begin")
              (at-interior:ai-wall-pad p1 p2 h pw gap tk)
              (command "_.UNDO" "End")
              (princ))))))


;;; ---------------------------------------------------------------
;;; 圆管剖断线
;;; ---------------------------------------------------------------

(defun at-interior:ai-pipe-break (p1 p2 amp gap / len u v i par base off
                                  pts1 pts2 res)
  "AI 入口：圆管剖断线（沿 p1→p2 的双 S 形波浪断线），返回图元表。
  p1 p2: 剖断线两端点（通常为圆管直径两端）；
  amp: 波幅（缺省 线长/12）；gap: 双线间距（缺省 线长/8）。
  画法：中心线按正弦波起伏，再沿垂直方向对称偏移 ±gap/2 生成两条
  平行折断线（LWPOLYLINE），用于圆管剖切后的断线表达。
  示例: (at-interior:ai-pipe-break '(0 0) '(100 0) 8 12)"
  "图元表或 nil"
  "(at-interior:ai-pipe-break p1 p2 nil nil)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (setq len (mi-len (mi-vec p1 p2)))
        (if (< len 0.1)
            (progn (princ "\n两点距离过小") nil)
            (progn
              (if (or (null amp) (not (numberp amp)))
                  (setq amp (/ len 12.0)))
              (if (or (null gap) (not (numberp gap)))
                  (setq gap (/ len 8.0)))
              (if (or (< amp 0.0) (< gap 0.0))
                  (progn (princ "\n波幅和双线间距不能为负") nil)
                  (progn
                    (mi-ensure-layer "mi-tube" 8 nil)
                    (setvar "CLAYER" "mi-tube")
                    (setq u (mi-perp (mi-vec p1 p2) 0)
                          v (mi-vec p1 p2)
                          i 0
                          pts1 '()
                          pts2 '())
                    (while (<= i 12)
                      (setq par (/ i 12.0)
                            base (mi-off p1 (mi-scale v par))
                            off (mi-scale u (* amp (sin (* 2.0 pi par)))))
                      (setq pts1 (append pts1
                                         (list (mi-off (mi-off base off)
                                                       (mi-scale u (/ gap 2.0))))))
                      (setq pts2 (append pts2
                                         (list (mi-off (mi-off base off)
                                                       (mi-scale u (- (/ gap 2.0)))))))
                      (setq i (1+ i)))
                    (setq res (list (mi-pline pts1 0) (mi-pline pts2 0)))
                    (vl-remove nil res))))))))

(defun at-interior:pipe-break (/ p1 p2 amp gap)
  "交互：圆管剖断线（起点→终点→波幅→双线间距）。"
  "图元表或 nil"
  "(at-interior:pipe-break)"
  (setq p1 (getpoint "\n圆管剖断线起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n圆管剖断线终点: "))
        (if p2
            (progn
              (setq amp (getreal "\n波幅 <线长/12>: "))
              (setq gap (getreal "\n双线间距 <线长/8>: "))
              (command "_.UNDO" "Begin")
              (at-interior:ai-pipe-break p1 p2 amp gap)
              (command "_.UNDO" "End")
              (princ))))))

(defun c:drawer-sec () "抽屉/层板剖面。" (at-interior:drawer-sec) (princ))
(defun c:ceiling-step () "跌级吊顶剖面。" (at-interior:ceiling-step) (princ))
(defun c:wall-pad () "墙面垫板。" (at-interior:wall-pad) (princ))
(defun c:pipe-break () "圆管剖断线。" (at-interior:pipe-break) (princ))

(princ)
