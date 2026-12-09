;;悬空线检查
(vl-load-com)

(defun at-curve:noclosed-endpt (/ pts-end pts ss-curves curves flags)
  "检查未闭合曲线的悬空端点，并在 @temp 图层用圆标记。"
  "找到的悬空端点数"
  "(at-curve:noclosed-endpt)"
  (if (null (tblsearch "layer" "@temp"))
      (progn
        (layer:make "@temp" nil nil nil)
        (layer:plotable "@temp" nil)))
  (setq ss-curves (ssget '((0 . "arc,*line,ELLIPSE")
                           (-4 . "<not") (-4 . "&") (70 . 1) (-4 . "not>"))))
  (if (null ss-curves)
      (progn (princ "\n未选择曲线。") 0)
      (progn
        (setq pts-end
              (apply 'append
                     (mapcar '(lambda (x)
                                (list (vlax-curve-getStartPoint x)
                                      (vlax-curve-getEndPoint x)))
                             (pickset:to-vlalist ss-curves))))
        ;; 捕捉影响，需要缩放
        (foreach pt pts-end
          (vla-ZoomWindow *ACAD*
                          (point:to-ax (mapcar '- pt '(0.001 0.001)))
                          (point:to-ax (mapcar '+ pt '(0.001 0.001))))
          (setq curves (ssget "C" pt pt))
          (if (and curves (= 1 (sslength curves)))
              (setq pts (cons pt pts))))
        (if (null pts)
            (progn (princ "\n未找到孤点。") 0)
            (progn
              (setq flags (entity:make-circle
                            pts (* 0.05 (cadr (getvar "screensize")))))
              (mapcar '(lambda (x)
                         (entity:putdxf x 62 240)
                         (entity:putdxf x 8 "@temp"))
                      flags)
              (pickset:zoom (pickset:from-list flags))
              (sssetfirst nil (pickset:from-list flags))
              (princ (strcat "\n找到孤点" (itoa (length pts)) "个。"))
              (length pts))))))
(defun at-curve:rm-flagpts ()
  "删除 @temp 图层上由悬空检查生成的标记圆。"
  "被删除的圆数量"
  "(at-curve:rm-flagpts)"
  (mapcar 'entdel
          (pickset:to-list
            (ssget "x" '((0 . "CIRCLE") (8 . "`@temp")))))
  )
