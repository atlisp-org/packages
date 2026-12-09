;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / geom.lsp — 构件几何基元
;; 轮廓偏移（斜接）、面积、多段线、由轮廓拉伸成实体。
;; 只处理 WCS 平面轮廓；坐标单位 mm。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:pt-2d (p)
  "取点的前两维（二维点）。"
  "二维点"
  "示例: (at-bim:pt-2d '(1 2 3)) => (1 2)"
  (list (float (car p)) (float (cadr p))))

(defun at-bim:poly-area (pts / s n i p q)
  "闭合多边形面积（鞋带公式，返回绝对值）。pts 为二维点表，不重复首点。"
  "实数（mm²）"
  "示例: (at-bim:poly-area '((0 0) (1000 0) (1000 1000)))"
  (setq n (length pts)
        s 0.0
        i 0)
  (while (< i n)
    (setq p (nth i pts)
          q (nth (rem (1+ i) n) pts))
    (setq s (+ s (- (* (car p) (cadr q)) (* (car q) (cadr p)))))
    (setq i (1+ i)))
  (abs (/ s 2.0)))

(defun at-bim:pt-add2 (p a u b v)
  "二维点 p + a*u + b*v（u/v 为单位方向）。"
  "二维点"
  "示例: (at-bim:pt-add2 '(0 0) 2.0 '(1 0) 3.0 '(0 1)) => (2.0 3.0)"
  (list (+ (car p) (* a (car u)) (* b (car v)))
        (+ (cadr p) (* a (cadr u)) (* b (cadr v)))))

(defun at-bim:poly-signed-area (pts / s n i p q)
  "闭合多边形有向面积（鞋带公式）：逆时针为正、顺时针为负。"
  "实数"
  "示例: (at-bim:poly-signed-area '((0 0) (1000 0) (1000 1000)))"
  (setq n (length pts)
        s 0.0
        i 0)
  (while (< i n)
    (setq p (nth i pts)
          q (nth (rem (1+ i) n) pts))
    (setq s (+ s (- (* (car p) (cadr q)) (* (car q) (cadr p)))))
    (setq i (1+ i)))
  (/ s 2.0))

(defun at-bim:path-len (pts / n i l)
  "三维点表折线总长。"
  "实数"
  "示例: (at-bim:path-len '((0 0 0) (3000 0 0)))"
  (setq n (length pts) i 0 l 0.0)
  (while (< i (1- n))
    (setq l (+ l (distance (nth i pts) (nth (1+ i) pts))))
    (setq i (1+ i)))
  l)

(defun at-bim:seg-normal (p1 p2 / dx dy len)
  "线段左侧单位法向；零长度返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:seg-normal '(0 0) '(1000 0)) => (0.0 1.0)"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        len (sqrt (+ (* dx dx) (* dy dy))))
  (if (< len 1e-9)
      nil
      (list (/ (- dy) len) (/ dx len))))

(defun at-bim:dot2 (a b)
  "二维点积。"
  "实数"
  "示例: (at-bim:dot2 '(1 0) '(0 1)) => 0.0"
  (+ (* (car a) (car b)) (* (cadr a) (cadr b))))

(defun at-bim:offset-side (pts d closed / n segs out i p n1 n2 den vx vy vlen maxd)
  "把折线向左侧偏移 d（d 可为负），转角按斜接（miter）求交。
closed 为真时首尾相连。返回偏移后的二维点表。"
  "二维点表"
  "示例: (at-bim:offset-side '((0 0) (1000 0)) 100.0 nil)"
  (setq n (length pts))
  (if (or (< n 2) (= d 0.0))
      (mapcar 'at-bim:pt-2d pts)
      (progn
        ;; 每段左法向
        (setq segs nil
              i 0)
        (while (< i (if closed n (1- n)))
          (setq n1 (at-bim:seg-normal (nth i pts) (nth (rem (1+ i) n) pts)))
          (setq segs (append segs (list n1)))
          (setq i (1+ i)))
        (setq maxd (* 5.0 (abs d)))
        (setq out nil
              i 0)
        (while (< i n)
          (setq p (at-bim:pt-2d (nth i pts)))
          (cond
            ;; 开放折线端点：只用一段法向，平头封口
            ((and (not closed) (= i 0))
             (setq n1 (nth 0 segs)
                   out (append out (list (list (+ (car p) (* d (car n1)))
                                               (+ (cadr p) (* d (cadr n1))))))))
            ((and (not closed) (= i (1- n)))
             (setq n1 (nth (1- (length segs)) segs)
                   out (append out (list (list (+ (car p) (* d (car n1)))
                                               (+ (cadr p) (* d (cadr n1))))))))
            (T
             (setq n1 (nth (rem (+ i (length segs) -1) (length segs)) segs))
             (setq n2 (nth (rem i (length segs)) segs))
             (setq den (+ 1.0 (at-bim:dot2 n1 n2)))
             (if (< (abs den) 1e-6)
                 ;; 180° 折返，斜接退化：取第一段法向
                 (setq out (append out (list (list (+ (car p) (* d (car n1)))
                                                   (+ (cadr p) (* d (cadr n1)))))))
                 (progn
                   (setq vx (/ (* d (+ (car n1) (car n2))) den)
                         vy (/ (* d (+ (cadr n1) (cadr n2))) den)
                         vlen (sqrt (+ (* vx vx) (* vy vy))))
                   ;; 尖角处限制斜接长度，避免长刺
                   (if (> vlen maxd)
                       (setq vx (* (/ maxd vlen) vx)
                             vy (* (/ maxd vlen) vy)))
                   (setq out (append out (list (list (+ (car p) vx)
                                                     (+ (cadr p) vy)))))))))
          (setq i (1+ i)))
        out)))

(defun at-bim:wall-outline (pts th justify closed / dl dr left right)
  "墙的底面轮廓：中心线两侧偏移后拼成闭合多边形。
justify: \"CENTER\"（默认，中心线居中）/ \"LEFT\" / \"RIGHT\"。"
  "二维点表"
  "示例: (at-bim:wall-outline '((0 0) (6000 0)) 200.0 \"CENTER\" nil)"
  (cond ((= justify "LEFT") (setq dl 0.0 dr th))
        ((= justify "RIGHT") (setq dl th dr 0.0))
        (T (setq dl (/ th 2.0) dr (/ th 2.0))))
  (setq left (at-bim:offset-side pts dl closed))
  (setq right (at-bim:offset-side pts (- dr) closed))
  (append left (reverse right)))

(defun at-bim:make-pline (pts z / d)
  "按二维点表 + 标高建闭合 LWPOLYLINE，返回 ename。"
  "ename 或 nil"
  "示例: (at-bim:make-pline '((0 0) (1000 0) (1000 1000)) 0.0)"
  (setq d (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
                (cons 90 (length pts)) '(70 . 1) (cons 38 z)))
  (foreach p pts
    (setq d (append d (list (cons 10 (list (float (car p)) (float (cadr p))))))))
  (entmakex (vl-remove nil d)))

(defun at-bim:ensure-layer (name color)
  "确保图层存在并返回图层名。"
  "图层名"
  "示例: (at-bim:ensure-layer \"BIM-WALL\" 7)"
  (if (null layer:make) (require 'layer:*))
  (if (null (tblsearch "LAYER" name))
      (layer:make name color nil nil))
  name)

(defun at-bim:clean-pts (pts / out prev p)
  "去掉相邻重复点（1mm 容差），返回二维点表；用于 region 前清理退化轮廓。"
  "二维点表"
  "示例: (at-bim:clean-pts '((0 0) (0 0) (1000 0) (1000 1000)))"
  (setq out nil
        prev nil)
  (foreach p pts
    (setq p (at-bim:pt-2d p))
    (if (or (null prev) (> (distance p prev) 1.0))
        (setq out (cons p out)
              prev p)))
  (reverse out))

(defun at-bim:make-solid (pts z h layer / env pl rg solid ms typ)
  "由二维轮廓 + 标高 z 竖向拉伸 h 生成 3DSOLID，返回 ename；失败 nil。
过程中会保存/恢复 DELOBJ、OSMODE；region 前清理重复点与退化轮廓。"
  "ename 或 nil"
  "示例: (at-bim:make-solid '((0 0) (1000 0) (1000 1000)) 0.0 3000.0 \"BIM-WALL\")"
  (if (and pts (>= (length pts) 3)) (setq pts (at-bim:clean-pts pts)))
  (if (or (null pts) (< (length pts) 3) (null h) (<= h 0.0)
          (<= (at-bim:poly-area pts) 1.0))
      (progn (princ "\nat-bim:make-solid: 轮廓点不足/面积过小/高度不合法。") nil)
      (progn
        (setq env (at-bim:env-save))
        (setvar "DELOBJ" 0)
        (setvar "OSMODE" 0)
        (setq pl (at-bim:make-pline pts z))
        (if (null pl)
            (progn (at-bim:env-restore env)
                   (princ "\nat-bim:make-solid: 轮廓多段线创建失败。")
                   nil)
            (progn
              (command "_.region" pl "")
              (setq rg (entlast))
              (setq typ (cdr (assoc 0 (entget rg))))
              (cond
                ((/= typ "REGION")
                 (if pl (entdel pl))
                 (at-bim:env-restore env)
                 (princ "\nat-bim:make-solid: 轮廓自交，无法生成面域。")
                 nil)
                (T
                 (setq ms (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
                 (setq solid (vl-catch-all-apply 'vla-AddExtrudedSolid
                                                 (list ms (vlax-ename->vla-object rg)
                                                       h 0.0)))
                 (entdel rg)
                 (if pl (entdel pl))
                 (at-bim:env-restore env)
                 (if (vl-catch-all-error-p solid)
                     (progn
                       (princ (strcat "\nat-bim:make-solid: 拉伸失败 - "
                                      (vl-catch-all-error-message solid)))
                       nil)
                     (progn
                       (setq solid (vlax-vla-object->ename solid))
                       (if layer
                           (entmod (append (entget solid)
                                           (list (cons 8 (at-bim:ensure-layer layer 7))))))
                       solid)))))))))

;;; ---------------------------------------------------------------- 快速体量

(defun at-bim:make-box (pt w d h z layer / ms p solid en)
  "用 vla-AddBox 快速创建轴对齐长方体（矩形柱/快速体量），返回 ename；失败 nil。
pt 为中心点，w/d/h 为长宽高，z 为底面标高。比 region+extrude 快一个数量级。"
  "ename 或 nil"
  "示例: (at-bim:make-box '(0 0) 400 400 3000 0.0 \"BIM-COLUMN\")"
  (if (or (null pt) (null w) (null d) (null h) (<= h 0.0))
      (progn (princ "\nat-bim:make-box: 参数不合法。") nil)
      (progn
        (setq ms (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
        (setq p (vlax-3d-point (- (car pt) (/ w 2.0))
                               (- (cadr pt) (/ d 2.0))
                               (if z z 0.0)))
        (setq solid (vl-catch-all-apply 'vla-AddBox (list ms p w d h)))
        (if (vl-catch-all-error-p solid)
            (progn
              (princ (strcat "\nat-bim:make-box: 创建失败 - "
                             (vl-catch-all-error-message solid)))
              nil)
            (progn
              (setq en (vlax-vla-object->ename solid))
              (if layer
                  (entmod (append (entget en)
                                  (list (cons 8 (at-bim:ensure-layer layer 7))))))
              en)))))

(princ)
