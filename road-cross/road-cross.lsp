;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'road-cross:first for package road-cross 's configitem first 

(@:define-config 'road-cross:first "I'm th default value for road-cross:first" "This Item 's Explain.")
;; (@:get-config 'road-cross:first) 
;; (@:set-config 'road-cross:first  "New Value")
;; Add menu in @lisp panel
(@:add-menu "十字路口" "绘制道路1" "(road-cross:rd)" )
(@:add-menu "十字路口" "绘制道路2" "(road-cross:srd)" )
(@:add-menu "十字路口" "画线补路" "(road-cross:sld)" )
(@:add-menu "十字路口" "容差设定" "(road-cross:std)" )
(@:add-menu "十字路口" "列道路宽" "(road-cross:prd)" )
(@:add-menu "十字路口" "帮助" "(road-cross:help)" )

(defun road-cross:hello ()
  (@:help (strcat "The content can show in user interface .\n"
  	  		  ))
  (alert (strcat "十字路口生成器 's first function.\n"
		 "Created a config item road-cross:first .\n"
		 "THe config ietm th family is this item: " (@:get-config 'road-cross:first)
		 ))
  (princ)
  )
(@:define-hotkey  "rd" "(road-cross:rd)" )
(@:define-hotkey "srd" "(road-cross:srd)" )
(@:define-hotkey "sld" "(road-cross:sld)" )
(@:define-hotkey "std" "(road-cross:std)" )
(@:define-hotkey "prd" "(road-cross:prd)" )

;; ============ 参数化道路（AI 入口，补充） ============

(defun road-cross:offset (pts d / n i prev cur nxt n1 n2 bx by bl dot res p)
  "内部：折线按距离 d 偏移（斜接），返回偏移后的点表。"
  "点表 / nil"
  "(road-cross:offset '((0 0) (100 0) (100 100)) 10)"
  (setq n (length pts))
  (if (< n 2)
      nil
      (progn
        (setq res nil i 0)
        (while (< i n)
          (setq cur (nth i pts))
          (cond
            ((= i 0)
             (setq nxt (nth 1 pts)
                   n1 (list (/ (- (cadr cur) (cadr nxt))
                              (max 1e-9 (distance cur nxt)))
                            (/ (- (car nxt) (car cur))
                              (max 1e-9 (distance cur nxt)))))
             (setq p (list (+ (car cur) (* d (car n1)))
                           (+ (cadr cur) (* d (cadr n1))))))
            ((= i (1- n))
             (setq prev (nth (1- i) pts)
                   n1 (list (/ (- (cadr prev) (cadr cur))
                              (max 1e-9 (distance prev cur)))
                            (/ (- (car cur) (car prev))
                              (max 1e-9 (distance prev cur)))))
             (setq p (list (+ (car cur) (* d (car n1)))
                           (+ (cadr cur) (* d (cadr n1))))))
            (t
             (setq prev (nth (1- i) pts) nxt (nth (1+ i) pts))
             (setq n1 (list (/ (- (cadr prev) (cadr cur))
                              (max 1e-9 (distance prev cur)))
                            (/ (- (car cur) (car prev))
                              (max 1e-9 (distance prev cur))))
                   n2 (list (/ (- (cadr cur) (cadr nxt))
                              (max 1e-9 (distance cur nxt)))
                            (/ (- (car nxt) (car cur))
                              (max 1e-9 (distance cur nxt)))))
             (setq bx (+ (car n1) (car n2))
                   by (+ (cadr n1) (cadr n2))
                   bl (sqrt (+ (* bx bx) (* by by))))
             (if (< bl 1e-6)
                 (setq p (list (+ (car cur) (* d (car n1)))
                               (+ (cadr cur) (* d (cadr n1)))))
                 (progn
                   (setq bx (/ bx bl) by (/ by bl))
                   (setq dot (+ (* bx (car n1)) (* by (cadr n1))))
                   (if (< (abs dot) 1e-6)
                       (setq dot 1.0))
                   (setq p (list (+ (car cur) (* (/ d dot) bx))
                                 (+ (cadr cur) (* (/ d dot) by))))))))
          (setq res (cons p res))
          (setq i (1+ i)))
        (reverse res))))

(defun road-cross:make-pl (pts layer / dxf p)
  "内部：建 LWPOLYLINE。"
  "ename / nil"
  "(road-cross:make-pl '((0 0) (100 0)) \"ROAD\")"
  (setq dxf (list '(0 . "LWPOLYLINE")
                  '(100 . "AcDbEntity")
                  (cons 8 layer)
                  '(100 . "AcDbPolyline")
                  (cons 90 (length pts))
                  '(70 . 0)))
  (foreach p pts
    (setq dxf (append dxf (list (cons 10 (list (car p) (cadr p)))))))
  (entmakex dxf))

(defun road-cross:ai-road (pts width sidewalk layer
                           / lay w sw res cl lb rb ls rs)
  "参数化道路：按中心线生成两侧边线、中心线和可选人行道线。
   pts 中心线点表（>=2），width 路宽，sidewalk 人行道宽（nil/0 不画），
   layer 图层（nil 用 ROAD）。
   返回 (左边线 右边线 中心线 左人行道 右人行道) 中成功生成的表，失败 nil。"
  "ename 列表或 nil"
  "(road-cross:ai-road '((0 0) (5000 0) (5000 4000)) 4000 800 nil)"
  (if (or (null pts) (< (length pts) 2)
          (not (numberp width)) (<= width 0))
      (progn (princ "road-cross:ai-road: 参数无效") nil)
      (progn
        (setq lay (if (and (eq 'str (type layer)) (/= layer "")) layer "ROAD"))
        (if (not (tblsearch "layer" lay))
            (progn
              (if (null layer:make) (require 'layer:*))
              (layer:make lay 7 "Continuous" 0)))
        (setq w (/ width 2.0)
              sw (if (and (numberp sidewalk) (> sidewalk 0)) sidewalk 0.0)
              res nil)
        (setq cl (road-cross:make-pl pts lay))
        (if cl (setq res (cons cl res)))
        (setq lb (road-cross:make-pl (road-cross:offset pts w) lay))
        (if lb (setq res (cons lb res)))
        (setq rb (road-cross:make-pl (road-cross:offset pts (- w)) lay))
        (if rb (setq res (cons rb res)))
        (if (> sw 0)
            (progn
              (setq ls (road-cross:make-pl (road-cross:offset pts (+ w sw)) lay))
              (if ls (setq res (cons ls res)))
              (setq rs (road-cross:make-pl (road-cross:offset pts (- (+ w sw))) lay))
              (if rs (setq res (cons rs res)))))
        (if res (reverse res) nil))))

(@:add-menu "十字路口" "直线道路" "(road-cross:road)")

(defun road-cross:road (/ pts w sw p res)
  (setq pts (list (getpoint "\n道路起点: ")))
  (while (setq p (getpoint (car pts) "\n下一点(回车结束): "))
    (setq pts (cons p pts)))
  (if (>= (length pts) 2)
      (progn
        (setq w (getdist "\n路宽 <4000>: "))
        (setq sw (getdist "\n人行道宽 <800>: "))
        (setq res (road-cross:ai-road (reverse pts)
                                      (if w w 4000.0)
                                      (if sw sw 800.0) nil))
        (princ (strcat "\n道路已生成，图元 "
                       (itoa (if res (length res) 0)) " 个"))))
  (princ))
