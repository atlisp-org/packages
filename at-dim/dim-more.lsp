;; dim-more.lsp — 逐点标注 / 平行线间距 / 角度标注 / 尺寸界线（SLdesign 复现）
(vl-load-com)

(defun at-dim:line-pts (e / typ d)
  "取直线/多段线的两端点；失败返回 nil。"
  "两点表或 nil"
  "(at-dim:line-pts (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
    ((= typ "LINE")
     (list (entity:getdxf e 10) (entity:getdxf e 11)))
    ((member typ '("LWPOLYLINE" "POLYLINE"))
     (setq d (curve:get-points e))
     (if (>= (length d) 2)
         (list (car d) (car (reverse d)))))
    (t nil)))

(defun at-dim:line-x (a1 a2 b1 b2 / d1 d2 cr k)
  "两条无限直线交点；平行返回 nil。"
  "三维点或 nil"
  "(at-dim:line-x '(0 0) '(10 0) '(5 -5) '(5 5))"
  (setq d1 (mapcar '- a2 a1)
        d2 (mapcar '- b2 b1)
        cr (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2))))
  (if (< (abs cr) 1e-9)
      nil
      (progn
        (setq k (/ (- (* (car (mapcar '- b1 a1)) (cadr d2))
                      (* (cadr (mapcar '- b1 a1)) (car d2)))
                   cr))
        (list (+ (car a1) (* k (car d1)))
              (+ (cadr a1) (* k (cadr d1)))
              0.0))))

(defun at-dim:ai-dim-points (pts offset layer / i p1 p2 mid a txt en res)
  "AI 入口：逐点连续标注，返回标注 ename 表。
pts: 点表（至少 2 点）；offset: 标注线偏移（nil=300）；layer: 图层（nil=当前）。"
  "ename 表或 nil"
  "(at-dim:ai-dim-points '((0 0)(1000 0)(1000 800)) 300 nil)"
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "\n至少需要两个点。") nil)
      (progn
        (setq i 0 res nil
              offset (if (numberp offset) offset 300.0))
        (while (< i (1- (length pts)))
          (setq p1 (nth i pts) p2 (nth (1+ i) pts)
                mid (point:mid p1 p2)
                a (angle p1 p2)
                txt (polar mid (+ a (/ pi 2)) offset))
          (setq en (at-dim:make-aligned p1 p2 txt))
          (if en
              (progn
                (if (and (= 'str (type layer)) (/= layer ""))
                    (entity:putdxf en 8 layer))
                (setq res (cons en res))))
          (setq i (1+ i)))
        (if res
            (progn (princ (strcat "\n逐点标注完成，" (itoa (length res))
                                  " 个标注。"))
                   (reverse res))
            nil))))

(defun at-dim:ai-dim-parallel (l1 l2 offset layer / a b c d p1 p2
                               o mid ang txt en)
  "AI 入口：两条平行线之间自动标注间距，返回标注 ename 或 nil。
offset: 文字偏离（nil=200）；layer: 图层（nil=当前）。"
  "ename 或 nil"
  "(at-dim:ai-dim-parallel (car (entsel)) (car (entsel)) 200 nil)"
  (setq a (at-dim:line-pts l1)
        b (at-dim:line-pts l2))
  (if (or (null a) (null b))
      (progn (princ "\n需要两条直线/多段线。") nil)
      (progn
        (setq p1 (point:mid (car a) (cadr a))
              o (vlax-ename->vla-object l2)
              p2 (vl-catch-all-apply
                   'vlax-curve-getclosestpointto (list o p1)))
        (if (vl-catch-all-error-p p2)
            (progn (princ "\n无法求另一条线的最近点。") nil)
            (progn
              (setq mid (point:mid p1 p2)
                    ang (angle (car a) (cadr a))
                    txt (polar mid (+ ang (/ pi 2))
                               (if (numberp offset) offset 200.0))
                    en (at-dim:make-aligned p1 p2 txt))
              (if en
                  (progn
                    (if (and (= 'str (type layer)) (/= layer ""))
                        (entity:putdxf en 8 layer))
                    (princ "\n平行线间距标注完成。")
                    en)
                  nil))))))

(defun at-dim:ai-dim-angle (l1 l2 offset layer / a b v p1 p2 a1 a2
                            amid arcpt doc ms dim en)
  "AI 入口：两条线夹角标注，返回标注 ename 或 nil。
offset: 标注弧位置（nil=500）；layer: 图层（nil=当前）。"
  "ename 或 nil"
  "(at-dim:ai-dim-angle (car (entsel)) (car (entsel)) 500 nil)"
  (setq a (at-dim:line-pts l1)
        b (at-dim:line-pts l2))
  (if (or (null a) (null b))
      (progn (princ "\n需要两条直线/多段线。") nil)
      (if (null (setq v (at-dim:line-x (car a) (cadr a) (car b) (cadr b))))
          (progn (princ "\n两条线平行，无法标注角度。") nil)
          (progn
            (setq p1 (if (> (distance v (car a)) (distance v (cadr a)))
                         (car a) (cadr a))
                  p2 (if (> (distance v (car b)) (distance v (cadr b)))
                         (car b) (cadr b))
                  a1 (angle v p1)
                  a2 (angle v p2)
                  amid (/ (+ a1 a2) 2.0)
                  arcpt (polar v amid (if (numberp offset) offset 500.0))
                  doc (vla-get-activedocument (vlax-get-acad-object))
                  ms (vla-get-block (vla-get-activelayout doc)))
            ;; VLA AddDimAngular：不进入命令等待，测量值由 CAD 计算
            (setq dim (vl-catch-all-apply
                        'vla-AddDimAngular
                        (list ms
                              (vlax-3d-point v)
                              (vlax-3d-point p1)
                              (vlax-3d-point p2)
                              (vlax-3d-point arcpt))))
            (if (vl-catch-all-error-p dim)
                (progn (princ "\n角度标注创建失败。") nil)
                (progn
                  (setq en (vlax-vla-object->ename dim))
                  (if (and en (= 'str (type layer)) (/= layer ""))
                      (entity:putdxf en 8 layer))
                  (princ "\n角度标注完成。")
                  en))))))

(defun at-dim:ai-dim-ext (mode / m)
  "AI 入口：设置当前标注样式的尺寸界线显示（影响后续新建标注）。
mode: BOTH / NONE / 1（只第一界线）/ 2（只第二界线）。返回 T。"
  "T"
  "(at-dim:ai-dim-ext \"NONE\")"
  (setq m (strcase (if mode mode "BOTH")))
  (cond
    ((= m "NONE") (setvar "DIMSE1" 1) (setvar "DIMSE2" 1))
    ((= m "1") (setvar "DIMSE1" 1) (setvar "DIMSE2" 0))
    ((= m "2") (setvar "DIMSE1" 0) (setvar "DIMSE2" 1))
    (t (setvar "DIMSE1" 0) (setvar "DIMSE2" 0)))
  (princ (strcat "\n尺寸界线设置: " m "（对后续新建标注生效）。"))
  T)

(defun at-dim:dim-points (/ pts p off res)
  "交互入口：逐点连续标注。"
  "ename 表或 nil"
  "(at-dim:dim-points)"
  (@:prompt "逐点标注：连续点取点，回车结束。")
  (while (setq p (getpoint "\n点: "))
    (setq pts (cons p pts)))
  (if pts
      (progn
        (setq off (getreal "\n标注偏移 <300>: "))
        (setq res (at-dim:ai-dim-points (reverse pts)
                                        (if (numberp off) off 300.0) nil))
        res)
      (progn (princ "\n未取点。") nil)))

(defun at-dim:dim-parallel (/ l1 l2 off res)
  "交互入口：平行线间距标注。"
  "ename 或 nil"
  "(at-dim:dim-parallel)"
  (if (and (setq l1 (car (entsel "\n第一条线: ")))
           (setq l2 (car (entsel "\n第二条线: "))))
      (progn
        (setq off (getreal "\n文字偏移 <200>: "))
        (setq res (at-dim:ai-dim-parallel l1 l2 (if (numberp off) off 200.0) nil))
        res)
      (progn (princ "\n未选择两条线。") nil)))

(defun at-dim:dim-angle (/ l1 l2 off res)
  "交互入口：角度标注。"
  "ename 或 nil"
  "(at-dim:dim-angle)"
  (if (and (setq l1 (car (entsel "\n第一条线: ")))
           (setq l2 (car (entsel "\n第二条线: "))))
      (progn
        (setq off (getreal "\n弧位置 <500>: "))
        (setq res (at-dim:ai-dim-angle l1 l2 (if (numberp off) off 500.0) nil))
        res)
      (progn (princ "\n未选择两条线。") nil)))

(defun c:dimm (/ kw)
  "命令入口：标注扩展（逐点/平行线/角度/尺寸界线）。"
  (initget "Point Parallel Angle Ext")
  (setq kw (getkword "\n[逐点(P)/平行线(L)/角度(A)/尺寸界线(E)] <逐点>: "))
  (cond
    ((= kw "Parallel") (at-dim:dim-parallel))
    ((= kw "Angle") (at-dim:dim-angle))
    ((= kw "Ext") (at-dim:ai-dim-ext "NONE"))
    (t (at-dim:dim-points)))
  (princ))
