(@:define-config '@lab:disx 300 "X向间距，梅花布置时应为列距的2倍")
(@:define-config '@lab:disy 300 "Y向间距，梅花布置时应为列距的2倍")
(@:define-config '@lab:r  "10,50" "半径。以逗号分为不同的圆")
(defun @lab:array-circle-points (pt-begin pt-end disx disy)
  "纯逻辑：按梅花形计算圆阵列插入点表。
pt-begin/pt-end 为范围左下与右上角，disx/disy 为 X/Y 间距；
返回 ((x y) ...) 点表。示例: (@lab:array-circle-points '(0 0) '(10 10) 10 10)"
  (append ;; 梅花
   (apply
    'append
    (mapcar
     (function (lambda (x)
                 (mapcar
                  (function (lambda (y)
                              (list x y)))
                  (list:range (cadr pt-begin) (cadr pt-end) disy))))
     (list:range (car pt-begin) (car pt-end) disx)))
   (apply
    'append
    (mapcar
     (function (lambda (x)
                 (mapcar
                  (function (lambda (y)
                              (list x y)))
                  (list:range (+ (* 0.5 disy) (cadr pt-begin))
                              (cadr pt-end) disy))))
     (list:range (+ (* 0.5 disx) (car pt-begin)) (car pt-end) disx)))))
(defun @lab:array-circle-pts (pt-begin pt-end disx disy r)
  "按梅花形阵列布置圆，pt-begin/pt-end 为范围左下与右上角，disx/disy 为 X/Y 间距，
r 为半径表或单一半径。返回 entity:make-circle 的创建结果。"
  (entity:make-circle
   (@lab:array-circle-points pt-begin pt-end disx disy)
   r)) ;; 半径表
(defun array-circle (pt-begin pt-end disx disy r)
  "兼容旧调用：等价于 (@lab:array-circle-pts ...)。
示例: (array-circle '(100 100) '(2300 1500) 400 400 '(120))"
  (@lab:array-circle-pts pt-begin pt-end disx disy r))
(defun @lab:array-circle (/ pt-start pt-end res)
  "交互入口：输入 X/Y 间距与半径，指定范围后梅花布置圆。"
  (setq res
        (ui:input
         "请输入圆阵参数"
         (list
          (list "disx" (@:get-config '@lab:disx) "X向间距，梅花布置时应为列距的2倍")
          (list "disy" (@:get-config '@lab:disy) "Y向间距，梅花布置时应为行距的2倍")
          (list "r" (@:get-config '@lab:r) "半径。以逗号分为不同的圆"))))
  (@:set-config '@lab:disx (cdr (assoc "disx" res)))
  (@:set-config '@lab:disy (cdr (assoc "disy" res)))
  (@:set-config '@lab:r (cdr (assoc "r" res)))
  (setq pt-start (getpoint (@:speak "请输入左下角:")))
  (setq pt-end (getcorner pt-start (@:speak "请输入右上角:")))
  (@lab:array-circle-pts
   pt-start pt-end
   (cdr (assoc "disx" res))
   (cdr (assoc "disy" res))
   (mapcar 'atof (string:to-list (cdr (assoc "r" res)) ","))))
