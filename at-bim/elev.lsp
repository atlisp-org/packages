;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / elev.lsp — M2-5 立面图 / 剖面图
;; 按构件参数（OUTLINE + Z + H）投影，不依赖 ACIS 消隐：
;;   · 立面：水平方向取包围范围，竖向上取 Z..Z+H → 矩形
;;   · 剖面：求轮廓与剖切线的交点区间，竖向上取 Z..Z+H → 矩形
;; 输出是"示意立/剖面"（无遮挡消隐），用于快速核对体量与标高。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "立面图" "(at-bim:elevation-ui)")
(@:add-menu "BIM" "剖面图" "(at-bim:section-ui)")

(defun at-bim:elev-axis (dir)
  "立面方向 → (取轴 符号)：S/N 取 X 轴，W/E 取 Y 轴。"
  "list"
  "示例: (at-bim:elev-axis \"S\") => (\"X\" 1.0)"
  (cond ((equal dir "S") (list "X" 1.0))
        ((equal dir "N") (list "X" -1.0))
        ((equal dir "W") (list "Y" 1.0))
        ((equal dir "E") (list "Y" -1.0))
        (T (list "X" 1.0))))

(defun at-bim:u-of (pt axis sign)
  "世界点取投影坐标 u（立面水平方向）。"
  "实数"
  "示例: (at-bim:u-of '(100 200) \"X\" 1.0) => 100.0"
  (if (equal axis "X")
      (* sign (car pt))
      (* sign (cadr pt))))

(defun at-bim:draw-rect (u0 u1 v0 v1 layer color / pl)
  "在 (u,v) 平面画矩形（闭合多段线，z=0）。"
  "ename 或 nil"
  "示例: (at-bim:draw-rect 0.0 1000.0 0.0 3000.0 \"BIM-ELEV\" 7)"
  (setq pl (at-bim:make-pline (list (list u0 v0) (list u1 v0)
                                    (list u1 v1) (list u0 v1)) 0.0))
  (if pl
      (entmod (append (entget pl)
                      (list (cons 8 layer) (cons 62 color)))))
  pl)

(defun at-bim:ai-elevation (dir level origin
                            / ax sign ox oy n data cls out u0 u1 z h i u)
  "AI 入口：生成示意立面图，返回矩形数量。
dir: \"S\"/\"N\"/\"E\"/\"W\"（观察方向）；level: nil=全部楼层；
origin: 图面基点（二维点，nil → (0,0)）。"
  "整数"
  "示例: (at-bim:ai-elevation \"S\" nil '(0 0))"
  (setq ax (car (at-bim:elev-axis dir))
        sign (cadr (at-bim:elev-axis dir)))
  (setq ox (if origin (car origin) 0.0)
        oy (if origin (cadr origin) 0.0))
  (at-bim:ensure-layer "BIM-ELEV" 7)
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" data)) level))
        (progn
          (setq out (cdr (assoc "OUTLINE" data))
                cls (cdr (assoc "CLASS" data)))
          (setq z (cdr (assoc "Z" (cdr (assoc "PARAMS" data))))
                h (cdr (assoc "H" (cdr (assoc "PARAMS" data)))))
          (if (and out z h)
              (progn
                (setq i 0 u0 nil u1 nil)
                (foreach pt out
                  (setq u (at-bim:u-of pt ax sign))
                  (if (or (null u0) (< u u0)) (setq u0 u))
                  (if (or (null u1) (> u u1)) (setq u1 u)))
                (at-bim:draw-rect (+ ox u0) (+ ox u1) (+ oy z) (+ oy (+ z h))
                                  "BIM-ELEV" (at-bim:plan-color cls))
                (setq n (1+ n)))))))
  (princ (strcat "\n立面图（" dir "）：" (itoa n) " 个矩形。"))
  n)

(defun at-bim:poly-cross (pts axis pos / n i p q a b tt x out)
  "轮廓与轴线（x=pos 或 y=pos）的交点坐标表；axis 为另一轴的名字。"
  "实数列表"
  "示例: (at-bim:poly-cross pts \"Y\" 0.0)"
  (setq n (length pts) i 0 out nil)
  (while (< i n)
    (setq p (nth i pts) q (nth (rem (1+ i) n) pts))
    (if (equal axis "Y")
        (progn (setq a (cadr p) b (cadr q))
               (if (/= a b)
                   (if (or (and (<= a pos) (>= b pos)) (and (>= a pos) (<= b pos)))
                       (progn
                         (setq tt (/ (- pos a) (- b a)))
                         (setq x (+ (car p) (* tt (- (car q) (car p)))))
                         (setq out (cons x out))))))
        (progn (setq a (car p) b (car q))
               (if (/= a b)
                   (if (or (and (<= a pos) (>= b pos)) (and (>= a pos) (<= b pos)))
                       (progn
                         (setq tt (/ (- pos a) (- b a)))
                         (setq x (+ (cadr p) (* tt (- (cadr q) (cadr p)))))
                         (setq out (cons x out)))))))
    (setq i (1+ i)))
  out)

(defun at-bim:ai-section (axis pos level origin
                          / ox oy n data cls out z h xs u0 u1)
  "AI 入口：生成示意剖面图（剖切线 x=pos 或 y=pos），返回矩形数量。
axis: \"X\"（切 x=pos，图面横轴取 Y）或 \"Y\"（切 y=pos，图面横轴取 X）。"
  "整数"
  "示例: (at-bim:ai-section \"Y\" 2000.0 nil '(0 0))"
  (setq ox (if origin (car origin) 0.0)
        oy (if origin (cadr origin) 0.0))
  (at-bim:ensure-layer "BIM-SECT" 2)
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" data)) level))
        (progn
          (setq out (cdr (assoc "OUTLINE" data))
                cls (cdr (assoc "CLASS" data)))
          (setq z (cdr (assoc "Z" (cdr (assoc "PARAMS" data))))
                h (cdr (assoc "H" (cdr (assoc "PARAMS" data)))))
          (if (and out z h)
              (progn
                (setq xs (at-bim:poly-cross out axis pos))
                (if xs
                    (progn
                      (setq u0 (apply 'min xs)
                            u1 (apply 'max xs))
                      (if (> (- u1 u0) 1e-6)
                          (progn
                            (at-bim:draw-rect (+ ox u0) (+ ox u1) (+ oy z) (+ oy (+ z h))
                                              "BIM-SECT" (at-bim:plan-color cls))
                            (setq n (1+ n)))))))))))
  (princ (strcat "\n剖面图（" axis "=" (rtos pos 2 0) "）：" (itoa n) " 个矩形。"))
  n)

(defun at-bim:elevation-ui (/ d level o p)
  "交互：选方向与基点，生成立面图。"
  "nil"
  "示例: (at-bim:elevation-ui)"
  (@:help '("生成立面图：选择观察方向与图面基点"))
  (setq d (getstring "\n观察方向 [南S/北N/西W/东E]<S>:"))
  (if (= d "") (setq d "S"))
  (setq level (getstring "\n楼层 ID（回车=全部）:"))
  (if (= level "") (setq level nil))
  (setq p (getpoint "\n图面基点<0,0>:"))
  (setq o (if p (list (car p) (cadr p)) (list 0.0 0.0)))
  (at-bim:ai-elevation d level o)
  (princ))

(defun at-bim:section-ui (/ ax pos level o p)
  "交互：选剖切轴/位置与基点，生成剖面图。"
  "nil"
  "示例: (at-bim:section-ui)"
  (@:help '("生成剖面图：输入剖切线位置与图面基点"))
  (setq ax (getstring "\n剖切轴 [X 或 Y]<Y>:"))
  (if (= ax "") (setq ax "Y"))
  (setq pos (getdist "\n剖切线位置:"))
  (setq level (getstring "\n楼层 ID（回车=全部）:"))
  (if (= level "") (setq level nil))
  (setq p (getpoint "\n图面基点<0,0>:"))
  (setq o (if p (list (car p) (cadr p)) (list 0.0 0.0)))
  (if pos (at-bim:ai-section ax pos level o))
  (princ))

(princ)
