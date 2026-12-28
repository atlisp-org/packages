(vl-load-com)

(defun at-curve:spline2lwpl
  (/ ent layerName sta obj bisclose param pntcount segcount count subparam
     rblist inp segnpt subcount subrblist vex pl)
  "样条曲线转二维多段线；取消选择或创建失败时返回 nil，不终止 LISP 运行时。"
  "多段线 ename 或 nil"
  "示例: (at-curve:spline2lwpl)"
  (setq ent (entsel "\n选择一个样条曲线:"))
  (cond
    ((null ent)
     (princ "\n未选择对象。")
     nil)
    ((= 4 (logand 4
                  (cdr (assoc 70
                              (tblsearch
                                "layer"
                                (setq layerName
                                      (cdr (assoc 8 (entget (car ent))))))))))
     (princ "\n图层已锁定，无法继续。")
     nil)
    ((/= "SPLINE" (cdr (assoc 0 (entget (car ent)))))
     (princ "\n选择的不是样条曲线!")
     nil)
    (t
     (initget 2 "Yes No")
     (setq sta (getkword "\n要删除样条曲线吗? [是(Y)/否(N)]:"))
     (setq obj (vlax-ename->vla-object (car ent))
           bisclose (vlax-curve-isclosed (car ent))
           param (vlax-curve-getEndParam obj)
           pntcount (vla-get-NumberOfControlPoints obj))
     (setq segcount (getint (strcat "\n选择段数<"
                                    (rtos (* pntcount 8) 2 0) ">:")))
     (if (null segcount)
         (setq segcount (* pntcount 8)))
     (if (< segcount 1)
         (progn (princ "\n段数必须大于 0。") nil)
         (progn
           ;; 开口：起点 + segcount 个采样点；闭口：起点 + (segcount-1) 个采样点，
           ;; 末点由 70=1 自动闭合，避免重复起点。
           (setq count (if bisclose segcount (1+ segcount))
                 subparam (/ param segcount)
                 rblist (append
                          (list '(0 . "LWPOLYLINE")
                                '(100 . "AcDbEntity")
                                '(67 . 0)
                                '(100 . "AcDbPolyline")
                                (cons 90 count)
                                (cons 70 (if bisclose 1 0))
                                '(43 . 0.0)
                                '(38 . 0.0)
                                '(39 . 0.0)
                                (cons 10 (vlax-curve-getStartPoint obj))))
                 inp 1
                 segnpt 100)
           (while (< inp count)
             (setq subcount (min segnpt (- count inp))
                   subrblist nil)
             (repeat subcount
               (setq vex (vlax-curve-getPointAtParam obj subparam)
                     subrblist (append subrblist (list (cons 10 vex)))
                     subparam (+ subparam (/ param segcount))))
             (setq rblist (append rblist subrblist)
                   inp (+ inp subcount)))
           (setq rblist (append rblist '((210 0.0 0.0 1.0))))
           (cond
             ((not (entmake rblist))
              (princ "\n多段线创建失败。")
              nil)
             ((null (setq pl (entlast)))
              (princ "\n未取得多段线。")
              nil)
             (t
              (if (= sta "Yes")
                  (entdel (car ent)))
              (princ (strcat "\n已生成多段线，共 "
                             (itoa count) " 个顶点。"))
              pl)))))))
(defun @curve:spline2lwpl ()
  "兼容别名：等同于 at-curve:spline2lwpl。"
  (at-curve:spline2lwpl))
