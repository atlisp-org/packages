;;; 渐开线标准直齿轮（参数化）
;;; 输入模数、齿数、压力角，生成渐开线齿廓闭合多段线。
;;; 命令: C:GEAR
(@:add-menu "机械" "齿轮" "(at-cnc:gear)")

(defun at-cnc:tan (x)
  "内部：正切（本运行时没有全局 tan）。"
  "实数"
  "(at-cnc:tan (/ pi 4.0))"
  (/ (sin x) (cos x)))

(defun at-cnc:inv (a)
  "内部：渐开线函数 inv(a)=tan(a)-a。"
  "实数"
  "(at-cnc:inv (* pi (/ 20.0 180.0)))"
  (- (at-cnc:tan a) a))

(defun at-cnc:gear-theta (r rb halfpitch invalpha / a)
  "内部：半径 r 处齿厚半角；r 小于基圆时按基圆角度取定值。"
  "弧度"
  "(at-cnc:gear-theta 50.0 47.0 0.05 0.0149)"
  (if (<= r rb)
      (+ halfpitch invalpha)
      (progn
        (setq a (atan (/ (sqrt (max 0.0 (- (* r r) (* rb rb)))) rb)))
        (+ halfpitch invalpha (- (at-cnc:inv a))))))

(defun at-cnc:gear-radii (rf rb ra / res r k n)
  "内部：齿廓采样半径表（从齿根到齿顶）。"
  "实数列表"
  "(at-cnc:gear-radii 40.0 47.0 52.0)"
  (setq res (list rf))
  (if (> rb (+ rf 1e-9))
      (setq res (append res (list rb)))
      (setq rb rf))
  (setq n 6
        k 1)
  (while (<= k n)
    (setq r (+ rb (* (- ra rb) (/ (float k) n))))
    (setq res (append res (list r)))
    (setq k (1+ k)))
  res)

(defun at-cnc:gear-points
  (m z alpha / rp ra rf rb halfpitch invalpha tf tra rs pts
   i phi ang r k n)
  "内部：计算齿轮齿廓点表（以原点为中心，未旋转）。"
  "点表"
  "(at-cnc:gear-points 2.0 20 (* pi (/ 20.0 180.0)))"
  (setq rp (* 0.5 m z)
        ra (+ rp m)
        rf (- rp (* 1.25 m))
        rb (* rp (cos alpha)))
  (if (<= rf (* 0.15 rp)) (setq rf (* 0.15 rp)))
  (setq halfpitch (/ pi (* 2.0 z))
        invalpha (at-cnc:inv alpha)
        tf (at-cnc:gear-theta (max rf rb) rb halfpitch invalpha)
        tra (at-cnc:gear-theta ra rb halfpitch invalpha)
        rs (at-cnc:gear-radii rf rb ra)
        pts nil
        i 0)
  (while (< i z)
    (setq phi (* 2.0 pi (/ (float i) z)))
    ;; 齿根圆弧中点（前一个齿槽）
    (setq ang (- phi (/ pi z)))
    (setq pts (cons (list (* rf (cos ang)) (* rf (sin ang))) pts))
    ;; 左侧齿廓：齿根 -> 齿顶
    (foreach r rs
      (setq ang (- phi (at-cnc:gear-theta (max r rb) rb halfpitch invalpha)))
      (setq pts (cons (list (* r (cos ang)) (* r (sin ang))) pts)))
    ;; 齿顶圆弧
    (setq k 1 n 3)
    (while (< k n)
      (setq ang (- phi (* tra (- 1.0 (/ (* 2.0 k) n)))))
      (setq pts (cons (list (* ra (cos ang)) (* ra (sin ang))) pts))
      (setq k (1+ k)))
    ;; 右侧齿廓：齿顶 -> 齿根
    (foreach r (reverse rs)
      (setq ang (+ phi (at-cnc:gear-theta (max r rb) rb halfpitch invalpha)))
      (setq pts (cons (list (* r (cos ang)) (* r (sin ang))) pts)))
    (setq i (1+ i)))
  (reverse pts))

(defun at-cnc:ai-gear (pt m z alpha rot layer / pts pts2 ent old)
  "AI 入口：生成渐开线标准直齿轮，返回多段线图元，失败返回 nil。
   pt: 齿轮中心点（点表）。
   m: 模数（>0）；z: 齿数（>=6）；alpha: 压力角（弧度，缺省 20°）。
   rot: 旋转角（弧度，缺省 0）；layer: 图层名，nil/空串用当前图层。
   示例: (at-cnc:ai-gear '(0 0) 2.0 20 (* pi (/ 20.0 180.0)) 0 \"gear\")"
  "LWPOLYLINE 图元或 nil"
  "(at-cnc:ai-gear '(0 0) 2.0 20 0.349 0)"
  (cond
    ((or (null pt) (not (listp pt)))
     (princ "at-cnc: 齿轮 - 缺少中心点")
     nil)
    ((or (not (numberp m)) (<= m 0.0))
     (princ "at-cnc: 齿轮 - 模数必须大于 0")
     nil)
    ((or (not (numberp z)) (< z 6))
     (princ "at-cnc: 齿轮 - 齿数必须 >= 6")
     nil)
    (t
     (if (null entity:make-lwpolyline) (require 'entity:*))
     (if (null layer:make) (require 'layer:*))
     (setq alpha (if (and (numberp alpha) (> alpha 0.0) (< alpha 0.7854))
                     alpha
                     (* pi (/ 20.0 180.0))))
     (setq rot (if (numberp rot) rot 0.0))
     (setq pts (at-cnc:gear-points m (fix z) alpha))
     (setq pts2
           (mapcar
            '(lambda (p)
               (list (+ (car pt)
                        (- (* (car p) (cos rot)) (* (cadr p) (sin rot))))
                     (+ (cadr pt)
                        (+ (* (car p) (sin rot)) (* (cadr p) (cos rot))))))
            pts))
     (setq old (getvar "CLAYER"))
     (setq ent (entity:make-lwpolyline pts2 nil 0 1 0))
     (if (and ent (stringp layer) (/= layer ""))
         (progn
           (if (null (tblsearch "layer" layer))
               (layer:make layer 7 nil nil))
           (entity:putdxf ent 8 layer)))
     (setvar "CLAYER" old)
     ent)))

(defun at-cnc:gear (/ pt m z pa rot layer)
  "交互入口：输入模数、齿数、压力角，生成渐开线直齿轮。"
  "图元名或 nil"
  "(at-cnc:gear)"
  (setq pt (getpoint "\n齿轮中心点: "))
  (if pt
      (progn
        (setq m (getreal "\n模数 m <2.0>: "))
        (setq z (getint "\n齿数 z <20>: "))
        (setq pa (getreal "\n压力角(度) <20>: "))
        (setq rot (getreal "\n旋转角(度) <0>: "))
        (setq layer (getvar "CLAYER"))
        (at-cnc:ai-gear
         pt (if m m 2.0) (if z z 20)
         (if pa (* pi (/ pa 180.0)) (* pi (/ 20.0 180.0)))
         (if rot (* pi (/ rot 180.0)) 0.0)
         layer))
      nil))

(defun c:gear ()
  "命令入口：渐开线直齿轮。"
  (at-cnc:gear)
  (princ))

(princ)
