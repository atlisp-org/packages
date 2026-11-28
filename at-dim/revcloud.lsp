;;; 修订云线（审图批注）
;;; 沿闭合多段线/圆生成连续弧云线，自动归入打印图层；可选非打印图层。
;;; 命令: C:REVCLOUDX ；AI 入口: (at-dim:ai-revcloud ent arc-len layer color)
(defun at-dim:revcloud-layer (name plot / dx r)
  "内部：创建/返回云线图层；plot 为 nil 时设置图层不打印。"
  "图层名或 nil"
  "(at-dim:revcloud-layer \"REVCLOUD\" t)"
  (if (and (stringp name) (/= name ""))
      (progn
        (if (null (tblsearch "layer" name))
            (progn
              (setq dx (list '(0 . "LAYER")
                             '(100 . "AcDbSymbolTableRecord")
                             '(100 . "AcDbLayerTableRecord")
                             (cons 2 name)
                             '(70 . 0)
                             '(62 . 1)
                             '(6 . "Continuous")))
              (if (null plot) (setq dx (append dx (list '(290 . 0)))))
              (setq r (vl-catch-all-apply 'entmakex (list dx)))
              (if (or (vl-catch-all-error-p r) (null r))
                  (progn
                    (if (null layer:make) (require 'layer:*))
                    (layer:make name 1 nil nil)))))
        name)
      nil))

(defun at-dim:revcloud-outline (ent / typ dx pts i c r n a)
  "内部：取闭合图元的顶点表（多段线取顶点，圆按 72 边形近似）。"
  "点表或 nil"
  "(at-dim:revcloud-outline (car (entsel)))"
  (if (null (setq dx (entget ent)))
      nil
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((= typ "LWPOLYLINE")
           (if (= 0 (logand 1 (if (assoc 70 dx)
                                                     (cdr (assoc 70 dx)) 0)))
               nil
               (progn
                 (setq pts nil)
                 (foreach g dx
                   (if (and (= 10 (car g)) (listp (cdr g)))
                       (setq pts (cons (list (car (cdr g))
                                             (cadr (cdr g)))
                                       pts))))
                 (reverse pts))))
          ((= typ "CIRCLE")
           (setq c (cdr (assoc 10 dx))
                 r (cdr (assoc 40 dx))
                 n 72
                 i 0
                 pts nil)
           (repeat n
             (setq a (* 2.0 pi (/ i (float n))))
             (setq pts (cons (list (+ (car c) (* r (cos a)))
                                   (+ (cadr c) (* r (sin a))))
                             pts))
             (setq i (1+ i)))
           (reverse pts))
          (t nil)))))

(defun at-dim:revcloud-area (pts / s p q i n)
  "内部：闭合点表的有向面积（正值 = 逆时针）。"
  "实数"
  "(at-dim:revcloud-area '((0 0) (1 0) (1 1) (0 1)))"
  (setq s 0.0 n (length pts) i 0)
  (while (< i n)
    (setq p (nth i pts)
          q (nth (rem (1+ i) n) pts)
          s (+ s (- (* (car p) (cadr q)) (* (car q) (cadr p))))
          i (1+ i)))
  (* 0.5 s))

(defun at-dim:revcloud-scallop (pts arc-len / sign res i p q n len seg k tt)
  "内部：把点表细分成带凸度的云线，返回 (点表 凸度表)。"
  "(点表 凸度表)"
  "(at-dim:revcloud-scallop '((0 0) (10 0) (10 10)) 4.0)"
  (setq sign (if (> (at-dim:revcloud-area pts) 0.0) 1.0 -1.0))
  (setq res nil
        i 0
        n (length pts))
  (while (< i n)
    (setq p (nth i pts)
          q (nth (rem (1+ i) n) pts)
          len (distance p q))
    (if (> len 1e-9)
        (progn
          (setq seg (max 1 (fix (+ (/ len (max arc-len 1e-6)) 0.999999)))
                k 0)
          (while (< k seg)
            (setq tt (/ (float k) seg))
            (setq res (cons (list (+ (car p) (* tt (- (car q) (car p))))
                                  (+ (cadr p) (* tt (- (cadr q) (cadr p))))
                                  (* sign 0.41421356))
                            res))
            (setq k (1+ k))))
        nil)
    (setq i (1+ i)))
  (list (mapcar '(lambda (p) (list (car p) (cadr p)))
                (reverse res))
        (mapcar 'caddr (reverse res))))

(defun at-dim:ai-revcloud (ent arc-len layer color / pts pts2 old new)
  "AI 入口：沿闭合多段线（或圆）生成修订云线，返回云线图元，失败返回 nil。
   ent: 闭合 LWPOLYLINE 或 CIRCLE 的 ename。
   arc-len: 单个云弧的弦长（绘图单位），缺省 4.0。
   layer: 图层名，nil/空串使用 \"REVCLOUD\"。
   color: ACI 颜色号，nil 用 1（红）。
   示例: (at-dim:ai-revcloud (car (entsel)) 4.0 \"REVCLOUD\" 1)"
  "LWPOLYLINE 图元或 nil"
  "(at-dim:ai-revcloud (car (entsel)) 4.0 \"REVCLOUD\" 1)"
  (cond
    ((null (setq pts (at-dim:revcloud-outline ent)))
     (princ "at-dim: 云线 - 请选择闭合多段线或圆")
     nil)
    ((< (length pts) 3)
     (princ "at-dim: 云线 - 顶点不足")
     nil)
    (t
     (if (null entity:make-lwpolyline) (require 'entity:*))
     (if (null layer:make) (require 'layer:*))
     (setq pts2 (at-dim:revcloud-scallop pts (if (numberp arc-len) arc-len 4.0)))
     (setq old (getvar "CLAYER"))
     (setq layer (if (and (stringp layer) (/= layer "")) layer "REVCLOUD"))
     (at-dim:revcloud-layer layer t)
     (setq new (entity:make-lwpolyline (car pts2) (cadr pts2) 0 1 0))
     (if new
         (progn
           (entity:putdxf new 8 layer)
           (entity:putdxf new 62 (if (numberp color) color 1))
           (setvar "CLAYER" old)
           new)
         (progn
           (setvar "CLAYER" old)
           nil)))))

(defun at-dim:revcloud (/ ent arc-len layer color)
  "交互入口：修订云线。选择闭合多段线/圆，输入云弧弦长后生成。"
  "图元名或 nil"
  "(at-dim:revcloud)"
  (setq ent (car (entsel "\n选择闭合多段线或圆: ")))
  (if (and ent (at-dim:revcloud-outline ent))
      (progn
        (setq arc-len (getreal
                       (strcat "\n云弧弦长 <"
                               (rtos (@::scale 4.0) 2 1) ">: ")))
        (setq layer (@::get-config '@dim:revcloud-layer)
              color (@::get-config '@dim:revcloud-color))
        (at-dim:ai-revcloud
         ent
         (if arc-len arc-len (@::scale 4.0))
         (if (and (stringp layer) (/= layer "")) layer "REVCLOUD")
         (if (numberp color) color 1)))
      (progn
        (princ "\n未选择有效的闭合多段线或圆。")
        nil)))

(defun c:revcloudx ()
  "命令入口：修订云线。"
  (at-dim:revcloud)
  (princ))

(princ)
