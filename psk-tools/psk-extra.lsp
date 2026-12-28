;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; psk-tools/psk-extra.lsp — 管道图形补强：PL转管道 / 剖管符 / 跨越弯头
;; 参数化简化版（未 CAD 实测）：
;;   PL转管道按折线两侧平移（转角斜接，斜接比限 5 倍）+ 两端封口；
;;   剖管符为两个同心圆 + 4 条斜向示意剖面线（壁厚取外径的 7.5%）；
;;   跨越弯头只画中心线 + 90° 圆弧倒角，不生成双线管壁。
;; 提供无交互 AI 入口 psk:ai-* 与菜单「管道2」的交互命令；失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-circle) (require 'entity:*))

(@:add-menus
 '(("管道2"
    ("PL转管道" "(psk:pl-to-pipe)")
    ("剖管符号" "(psk:pipe-section)")
    ("跨越弯头" "(psk:crossing-elbow)")
    ("管网连通检查" "(psk:network-check)")
    ("按介质归层" "(psk:layer-apply-medium)")
    ("介质图层预设" "(psk:layer-preset)"))))

;; ============ 公共辅助 ============

(defun psk:extra-2d (pt)
  "点归一化为二维点。"
  "二维点"
  "(psk:extra-2d '(1 2 3))"
  (list (float (car pt)) (float (cadr pt))))

(defun psk:extra-pts (pl / typ res next)
  "把 LWPOLYLINE / POLYLINE / 点表统一成二维点表。"
  "二维点表 / nil"
  "(psk:extra-pts (car (entsel)))"
  (cond
   ((listp pl) (mapcar 'psk:extra-2d pl))
   ((eq 'ename (type pl))
    (setq typ (cdr (assoc 0 (entget pl))))
    (cond
     ((= typ "LWPOLYLINE")
      (mapcar 'psk:extra-2d
              (mapcar 'cdr
                      (vl-remove-if-not '(lambda (x) (= 10 (car x)))
                                        (entget pl)))))
     ((= typ "POLYLINE")
      (setq next (entnext pl)
            res nil)
      (while (and next (= "VERTEX" (cdr (assoc 0 (entget next)))))
        (setq res (append res (list (psk:extra-2d (cdr (assoc 10 (entget next)))))))
        (setq next (entnext next)))
      res)))))

(defun psk:extra-unit (v / d)
  "二维向量归一化。"
  "单位向量"
  "(psk:extra-unit '(3 4))"
  (setq d (distance '(0 0) v))
  (if (> d 1e-9) (list (/ (car v) d) (/ (cadr v) d)) v))

(defun psk:extra-offset (pts d / n i cur prev next n1 n2 u k res)
  "点表按距离 d 偏移（左正右负，顶点取斜接，斜接比限 5 倍）。"
  "偏移后的点表 / nil"
  "(psk:extra-offset '((0 0) (10 0) (10 10)) 1.0)"
  (setq n (length pts))
  (if (< n 2)
      nil
      (progn
        (setq i 0 res nil)
        (while (< i n)
          (setq cur (nth i pts))
          (if (> i 0)
              (setq prev (nth (1- i) pts))
              (setq prev nil))
          (if (< i (1- n))
              (setq next (nth (1+ i) pts))
              (setq next nil))
          (cond
           ((and prev next)
            (setq n1 (psk:extra-line-normal prev cur)
                  n2 (psk:extra-line-normal cur next)))
           (next (setq n1 (psk:extra-line-normal cur next)
                       n2 n1))
           (prev (setq n1 (psk:extra-line-normal prev cur)
                       n2 n1)))
          (setq u (psk:extra-unit (list (+ (car n1) (car n2))
                                        (+ (cadr n1) (cadr n2)))))
          (setq k (if (> (distance '(0 0) u) 1e-6)
                      (/ 1.0 (max 0.2 (+ (* (car u) (car n1))
                                         (* (cadr u) (cadr n1)))))
                      1.0))
          (setq k (min k 5.0))
          (setq res (cons (list (+ (car cur) (* d k (car u)))
                                (+ (cadr cur) (* d k (cadr u))))
                          res))
          (setq i (1+ i)))
        (reverse res))))

(defun psk:extra-line-normal (p1 p2 / dx dy d)
  "线段 p1→p2 的左法向单位向量。"
  "二维单位向量"
  "(psk:extra-line-normal '(0 0) '(10 0))"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        d (distance p1 p2))
  (if (> d 1e-9)
      (list (/ (- dy) d) (/ dx d))
      (list 0.0 1.0)))

(defun psk:extra-line (p1 p2 lay / r)
  "内部：创建直线（可带图层）。"
  "ename / nil"
  "(psk:extra-line '(0 0) '(10 0) nil)"
  (setq r (entmakex (vl-remove nil
                               (list '(0 . "LINE")
                                     '(100 . "AcDbEntity")
                                     (if lay (cons 8 lay))
                                     '(100 . "AcDbLine")
                                     (cons 10 p1)
                                     (cons 11 p2)))))
  (if (eq 'ename (type r)) r nil))

(defun psk:extra-lwpl (pts closed lay / dxf p r)
  "内部：按点表创建 LWPOLYLINE（可带图层）。"
  "ename / nil"
  "(psk:extra-lwpl '((0 0) (10 0)) 0 nil)"
  (setq dxf (list '(0 . "LWPOLYLINE")
                  '(100 . "AcDbEntity")
                  (if lay (cons 8 lay))
                  '(100 . "AcDbPolyline")
                  (cons 90 (length pts))
                  (cons 70 (if (numberp closed) (logand 1 closed) 0))))
  (foreach p pts
    (setq dxf (append dxf (list (cons 10 (psk:extra-2d p))
                                (cons 42 0.0)))))
  (setq r (entmakex (vl-remove nil dxf)))
  (if (eq 'ename (type r)) r nil))

(defun psk:extra-circle (c rad lay / r)
  "内部：创建圆（可带图层）。"
  "ename / nil"
  "(psk:extra-circle '(0 0 0) 100 nil)"
  (setq r (entmakex (vl-remove nil
                               (list '(0 . "CIRCLE")
                                     '(100 . "AcDbEntity")
                                     (if lay (cons 8 lay))
                                     '(100 . "AcDbCircle")
                                     (cons 10 c)
                                     (cons 40 rad)))))
  (if (eq 'ename (type r)) r nil))

;; ============ 1. PL 转管道 ============

(defun psk:ai-pl-to-pipe (pl width layer / pts w hw l r c1 c2 res)
  "AI 调用入口：把多段线转成双线管道（两侧偏移 width/2 + 两端封口，简化版）。
  pl: LWPOLYLINE / POLYLINE 图元或点表；width: 管宽（缺省 200）；
  layer: 输出图层名（nil=当前层）。原多段线保留不删。
  成功返回 (左线 右线 起封口 终封口) ename 表，失败返回 nil。
  示例: (psk:ai-pl-to-pipe (car (entsel)) 200 \"PIPE\")"
  "(左线 右线 起封口 终封口) / nil"
  "示例: (psk:ai-pl-to-pipe (car (entsel)) 200 nil)"
  (setq pts (psk:extra-pts pl))
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "\npsk:ai-pl-to-pipe: 多段线点不足两点") nil)
      (progn
        (setq w (if (and (numberp width) (> width 0.0)) (float width) 200.0)
              hw (/ w 2.0)
              l (psk:extra-offset pts hw)
              r (psk:extra-offset pts (- hw)))
        (if (or (null l) (null r))
            (progn (princ "\npsk:ai-pl-to-pipe: 偏移失败") nil)
            (progn
              (setq res (list (psk:extra-lwpl l 0 layer)
                              (psk:extra-lwpl r 0 layer)))
              (setq c1 (psk:extra-line (psk:extra-2d (car l))
                                       (psk:extra-2d (car r)) layer)
                    c2 (psk:extra-line (psk:extra-2d (car (reverse l)))
                                       (psk:extra-2d (car (reverse r))) layer))
              (setq res (append res (list c1 c2)))
              (setq res (vl-remove nil res))
              (if (= 4 (length res))
                  (progn
                    (princ (strcat "\n管道生成：管宽 " (rtos w 2 0)))
                    res)
                  (progn (princ "\npsk:ai-pl-to-pipe: 生成失败") nil)))))))

(defun psk:pl-to-pipe (/ ent w lay res)
  "PL转管道（交互）：选择多段线，输入管宽与图层后转成双线管道并删除原线。"
  "图元 ename 表 / nil"
  "(psk:pl-to-pipe)"
  (setq ent (car (entsel "\n选择多段线(管道中心线): ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq w (getdist "\n管宽 <200>: "))
        (setq lay (getstring t "\n输出图层 <当前>: "))
        (command "_.UNDO" "Begin")
        (setq res (psk:ai-pl-to-pipe ent
                                     (if w w 200.0)
                                     (if (= "" lay) nil lay)))
        (if res (entdel ent))
        (command "_.UNDO" "End")
        res)))

;; ============ 2. 剖管符号 ============

(defun psk:ai-pipe-section (pt width / c w r ri res a p1 p2 i)
  "AI 调用入口：绘制剖管符号（两个同心圆 + 4 条斜剖面线，简化版）。
  pt: 圆心点；width: 管道外径（缺省 200），内圆半径取外圆 85%。
  成功返回 (外圆 内圆 剖面线...) ename 表，失败返回 nil。
  示例: (psk:ai-pipe-section '(0 0 0) 200)"
  "图元 ename 表 / nil"
  "示例: (psk:ai-pipe-section '(0 0 0) 200)"
  (if (or (null pt) (not (numberp (car pt))) (not (numberp (cadr pt))))
      (progn (princ "\npsk:ai-pipe-section: 圆心点无效") nil)
      (progn
        (setq c (list (float (car pt)) (float (cadr pt)) 0.0)
              w (if (and (numberp width) (> width 0.0)) (float width) 200.0)
              r (/ w 2.0)
              ri (* r 0.85)
              res (list (psk:extra-circle c r nil)
                        (psk:extra-circle c ri nil))
              i 0)
        (while (< i 4)
          (setq a (* i (/ pi 2.0))
                p1 (list (+ (car c) (* ri (cos a)))
                         (+ (cadr c) (* ri (sin a)))
                         0.0)
                p2 (list (+ (car c) (* r (cos (+ a (/ pi 4.0)))))
                         (+ (cadr c) (* r (sin (+ a (/ pi 4.0)))))
                         0.0))
          (setq res (append res (list (psk:extra-line p1 p2 nil))))
          (setq i (1+ i)))
        (setq res (vl-remove nil res))
        (if res
            (progn (princ "\n剖管符号已生成") res)
            (progn (princ "\npsk:ai-pipe-section: 生成失败") nil)))))

(defun psk:pipe-section (/ pt width res)
  "剖管符号（交互）：指定圆心与管径后绘制剖管符号。"
  "图元 ename 表 / nil"
  "(psk:pipe-section)"
  (setq pt (getpoint "\n指定管中心: "))
  (if (null pt)
      (progn (princ "\n未指定点。") nil)
      (progn
        (setq width (getdist pt "\n管外径 <200>: "))
        (command "_.UNDO" "Begin")
        (setq res (psk:ai-pipe-section pt (if width width 200.0)))
        (command "_.UNDO" "End")
        res)))

;; ============ 3. 跨越弯头 ============

(defun psk:ai-crossing-elbow (pt1 pt2 r / p1 p2 c l1 l2 rc u1 u2 t1 t2 cen dd
                                 arc res)
  "AI 调用入口：绘制 90° 跨越弯头（两段管道 + 圆弧倒角，简化为中心线）。
  pt1 / pt2 为两段管道的外端点，拐角取 (pt2.x, pt1.y)；
  r 为弯头半径（nil 或 <=0 时取较短段的 1/4，且不超过短段一半）。
  成功返回 (第一段 圆弧 第二段) ename 表，失败返回 nil。
  示例: (psk:ai-crossing-elbow '(0 0 0) '(500 300 0) 80)"
  "(第一段 圆弧 第二段) / nil"
  "示例: (psk:ai-crossing-elbow '(0 0) '(500 300) 80)"
  (if (or (null pt1) (null pt2) (not (numberp (car pt1)))
          (not (numberp (car pt2)))
          (not (numberp (cadr pt1))) (not (numberp (cadr pt2))))
      (progn (princ "\npsk:ai-crossing-elbow: 端点无效") nil)
      (progn
        (setq p1 (list (float (car pt1)) (float (cadr pt1)) 0.0)
              p2 (list (float (car pt2)) (float (cadr pt2)) 0.0))
        (setq c (list (car p2) (cadr p1) 0.0)
              l1 (distance p1 c)
              l2 (distance c p2))
        (if (or (< l1 1e-6) (< l2 1e-6))
            (progn (princ "\npsk:ai-crossing-elbow: 两段管道长度为零") nil)
            (progn
              (setq rc (if (and (numberp r) (> r 0.0))
                           (float r)
                           (/ (min l1 l2) 4.0)))
              (setq rc (min rc (/ (min l1 l2) 2.0)))
              (setq u1 (psk:extra-unit (list (- (car c) (car p1))
                                            (- (cadr c) (cadr p1))))
                    u2 (psk:extra-unit (list (- (car p2) (car c))
                                            (- (cadr p2) (cadr c)))))
              (setq t1 (list (- (car c) (* rc (car u1)))
                             (- (cadr c) (* rc (cadr u1)))
                             0.0)
                    t2 (list (+ (car c) (* rc (car u2)))
                             (+ (cadr c) (* rc (cadr u2)))
                             0.0))
              (setq cen (list (+ (- (car c) (* rc (car u1)))
                                 (* rc (car u2)))
                              (+ (- (cadr c) (* rc (cadr u1)))
                                 (* rc (cadr u2)))
                              0.0))
              (setq dd (- (angle cen t2) (angle cen t1)))
              (while (> dd pi) (setq dd (- dd (* 2.0 pi))))
              (while (< dd (- pi)) (setq dd (+ dd (* 2.0 pi))))
              (if (< dd 0.0)
                  (setq arc (entity:make-arc cen rc t2 t1))
                  (setq arc (entity:make-arc cen rc t1 t2)))
              (setq res (list (psk:extra-line p1 t1 nil)
                              arc
                              (psk:extra-line t2 p2 nil)))
              (setq res (vl-remove nil res))
              (if (= 3 (length res))
                  (progn
                    (princ (strcat "\n跨越弯头已生成，倒角半径 "
                                   (rtos rc 2 1)))
                    res)
                  (progn (princ "\npsk:ai-crossing-elbow: 生成失败") nil)))))))

(defun psk:crossing-elbow (/ p1 p2 r res)
  "跨越弯头（交互）：依次指定两段管道外端点与倒角半径后绘制弯头。"
  "图元 ename 表 / nil"
  "(psk:crossing-elbow)"
  (setq p1 (getpoint "\n第一段管道外端点: "))
  (if (null p1)
      (progn (princ "\n未指定点。") nil)
      (progn
        (setq p2 (getpoint p1 "\n第二段管道外端点: "))
        (if (null p2)
            (progn (princ "\n未指定点。") nil)
            (progn
              (setq r (getdist p1 "\n倒角半径 <短段1/4>: "))
              (command "_.UNDO" "Begin")
              (setq res (psk:ai-crossing-elbow p1 p2 r))
              (command "_.UNDO" "End")
              res)))))

(princ)
