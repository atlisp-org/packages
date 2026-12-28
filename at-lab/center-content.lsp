;;表格实体居中------
(defun @lab:center-content (/ content flt)
  "交互入口：选择文字/曲线/填充等图元，按包围盒形心把所选内容移到其外框中心。"
  (setq flt (strcat "TEXT,CIRCLE,ARC,ELLIPSE,DIMENSION,LEADER,INSERT,"
                    "ATTDEF,TCH_ARROW,TCH_TEXT,TCH_DRAWINGNAME,"
                    "TCH_MULTILEADER,TCH_ELEVATION,SPLINE"))
  (if (setq content (ssget (list (cons 0 flt))))
    (@lab:center-ss-in-rectangle content)))
(defun @lab:center-ss-in-rectangle (s1 / elis tp n en p0 p1 pts pls ss nam)
  "把选择集 s1 中每组封闭包围盒内的图元移动到包围盒形心，返回 nil。"
  (setq elis (pickset:to-list s1)) ;选择集转为图元表
  (while (setq en (car elis))
    (setq tp (cdr (assoc 0 (entget en))))
    (cond
     ((= tp "CIRCLE")
      (setq pts
            (curve:circle2pts en 32)))
     ((= tp "ELLIPSE")
      (earc->pline en) ;;转拟合多段线
      (setq pts (entity:getbox (entlast) 0)))
     (t
      (setq pts (entity:getbox en 0))
      (entdel en)
      (if (setq nam
                (bpoly (point:centroid pts)))
        (progn
          (setq pts (curve:get-points nam))
          (entdel nam)))
      (entdel en)))
    (if pts
      (progn
        (setq p0 (mapcar (function (lambda (x y) (* (+ x y) 0.5)))
                         (apply 'mapcar (cons 'min pts))
                         (apply 'mapcar (cons 'max pts))))
        (setq ss (ssget "WP" pts))
        (if (and ss (> (sslength ss) 0))
          (progn
            (setq n -1)
            (while (setq nam (ssname ss (setq n (1+ n))))
              (if (not (ssmemb nam s1)) (ssdel nam ss)))
            (setq pls (pickset:getbox ss 0)
                  p1 (point:centroid pls))
            (if (> (distance p1 p0) 0.01)
              (mapcar (function (lambda (x)
                                  (vla-move
                                   (e2o x)
                                   (point:to-ax p1)
                                   (point:to-ax p0))))
                      (pickset:to-list ss)))
            (setq n -1)
            (while (setq nam (ssname ss (setq n (1+ n))))
              (if (member (cdr (assoc 0 (entget nam))) '("ELLIPSE" "CIRCLE"))
                (setq elis (append elis (list nam)))
                (vl-remove nam elis)))))))
    (setq elis (cdr elis))))
(defun at-lab:center-content ()
  "兼容旧入口：等价于 (@lab:center-content)。"
  (@lab:center-content))
(defun at-lab:center-ss-in-rectangle (s1)
  "兼容旧入口：等价于 (@lab:center-ss-in-rectangle s1)。"
  (@lab:center-ss-in-rectangle s1))
