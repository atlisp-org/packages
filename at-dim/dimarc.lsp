(@:define-config '@dim:dimarc-gap 1000 "弧长标注到弧线的距离")
(defun at-dim:dimarc (pt-cen pt1 pt2 pt-arc)
  "标注弧长"
  (vla-adddimarc  *ms*
	       (point:to-ax  pt-cen)
	       (point:to-ax  pt1)
	       (point:to-ax  pt2)
	       (point:to-ax pt-arc)))
(defun at-dim:menu-dimarc-div (/ arc n ang-s arc-r pt-c pt-s pt-e ang-all
                               ang-per i pt-step gap0 gap1 gap)
  "交互：选择圆弧并按等分数逐段标注弧长，可设置标注到弧线的距离。"
  "nil"
  "(at-dim:menu-dimarc-div)"
  (@:help "等分标注圆弧")
  (setq arc (car (pickset:to-list (ssget ":S:E" '((0 . "ARC"))))))
  (if (null arc)
      (princ "\n未选择圆弧。")
      (progn
        (setq n (getint (@:speak "请输入要等分的数量:")))
        (if (or (null n) (< n 1))
            (princ "\n未输入有效的等分数，已取消。")
            (progn
              (setq gap0 (@:get-config '@dim:dimarc-gap))
              (if (not (and (numberp gap0) (> gap0 0))) (setq gap0 1000.0))
              (setq gap (getdist (strcat "\n弧长标注到弧线的距离 <"
                                         (rtos gap0 2 2) ">: ")))
              (if (and (numberp gap) (> gap 0))
                  (progn
                    (setq gap1 gap)
                    (@:set-config '@dim:dimarc-gap gap1))
                  (setq gap1 gap0))
              (setq ang-s (entity:getdxf arc 50)
                    arc-r (entity:getdxf arc 40)
                    pt-c (entity:getdxf arc 10)
                    pt-s (polar pt-c ang-s arc-r)
                    pt-e (polar pt-c (entity:getdxf arc 51) arc-r))
              ;; dimarc
              (setq ang-all
                    (- (entity:getdxf arc 51) ang-s))
              (if (< ang-all 0)
                  (setq ang-all (+ (* 2 pi) ang-all)))
              (if (<= ang-all 0)
                  (princ "\n圆弧角度无效，已取消。")
                  (progn
                    (setq ang-per (/ ang-all n))
                    (setq i 0)
                    (repeat n
                      (at-dim:dimarc
                       pt-c
                       pt-s
                       (setq pt-step
                             (polar pt-c
                                    (m:fix-angle
                                     (setq ang-s (+ ang-per ang-s)))
                                    arc-r))
                       (polar pt-c
                              (m:fix-angle
                               (- ang-s (* 0.5 ang-per)))
                              (+ arc-r gap1)))
                      (setq pt-s pt-step))
                    (princ)))))
        (princ)))
  (princ))
