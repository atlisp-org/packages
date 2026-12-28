;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-dim/station.lsp — 标高符号与里程桩号
;; 复现贱人工具箱 6.6 的「标高」「里程桩号」类命令。
;; AI 入口统一 at-dim:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:make-text) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null p:enamep) (require 'p:*))
(vl-load-com)

(@:add-menu "标注" "标高符号" "(@dim:elevation)")
(@:add-menu "标注" "里程桩号" "(@dim:station)")

;; ============ 公共辅助 ============

(defun at-dim:curve-length (curve / d)
  "取曲线总长，失败返回 nil。"
  "数字或 nil"
  "(at-dim:curve-length (car (entsel)))"
  (setq d (vl-catch-all-apply
           'vlax-curve-getDistAtParam
           (list curve (vl-catch-all-apply
                        'vlax-curve-getEndParam (list curve)))))
  (if (or (vl-catch-all-error-p d) (null d)) nil d))

(defun at-dim:curve-dir (curve d len / p1 p2 a b)
  "取曲线在里程 d 处的切线方向角（用相邻点近似）。"
  "实数"
  "(at-dim:curve-dir (car (entsel)) 0.0 100.0)"
  (setq a (max 0.0 (- d 0.001))
        b (min len (+ d 0.001))
        p1 (vl-catch-all-apply 'vlax-curve-getPointAtDist (list curve a))
        p2 (vl-catch-all-apply 'vlax-curve-getPointAtDist (list curve b)))
  (if (and (listp p1) (listp p2) (not (equal p1 p2 0.000001)))
      (angle p1 p2)
      0.0))

(defun at-dim:station-str (d / km m ms)
  "把里程数转成 K{km}+{m} 形式（米取整，不足三位补 0）。"
  "字符串"
  "(at-dim:station-str 1234.5) => \"K1+235\""
  (setq km (fix (/ (abs d) 1000.0))
        m (- (abs d) (* km 1000.0))
        ms (rtos m 2 0))
  (while (< (strlen ms) 3)
    (setq ms (strcat "0" ms)))
  (strcat (if (< d 0) "-K" "K") (itoa km) "+" ms))

(defun at-dim:make-line (p1 p2 layer / n)
  "建一条直线并设置图层，返回 ename。"
  "ename 或 nil"
  "(at-dim:make-line '(0 0 0) '(1 0 0) nil)"
  (setq n (entmakex (list '(0 . "LINE")
                          (cons 10 p1)
                          (cons 11 p2))))
  (if n
      (progn
        (if layer (entity:putdxf n 8 layer))
        n)
      nil))

;; ============ 标高符号 ============

(defun at-dim:ai-elevation (pt value height layer / h p1 p2 p3 res tn txt)
  "在指定点画标高符号（AI 入口，无交互）。
   pt: 标高位置；value: 标高值（字符串或数字）；height: 字高/符号大小；
   layer: 图层（nil=当前层）。
   符号为倒三角 + 顶横线，文字写在横线上方。
   返回符号图元表（3 条线 + 1 个文字），失败返回 nil。"
  "ename 列表或 nil"
  "(at-dim:ai-elevation '(0.0 0.0 0.0) \"±0.000\" 2.5 nil)"
  (cond
    ((or (null pt) (not (listp pt)))
     (princ "at-dim:ai-elevation: pt 无效") nil)
    (t
     (setq h (if (and (numberp height) (> height 0)) height 2.5)
           txt (if (eq 'str (type value)) value (rtos value 2 3))
           p1 (list (- (car pt) h) (cadr pt) (caddr pt))
           p2 (list (+ (car pt) h) (cadr pt) (caddr pt))
           p3 (list (car pt) (- (cadr pt) h) (caddr pt))
           res nil)
     (setq tn (at-dim:make-line p1 p2 layer))
     (if tn (setq res (cons tn res)))
     (setq tn (at-dim:make-line p2 p3 layer))
     (if tn (setq res (cons tn res)))
     (setq tn (at-dim:make-line p3 p1 layer))
     (if tn (setq res (cons tn res)))
     (setq tn (entity:make-text txt
                                (list (car pt) (+ (cadr pt) (* 0.35 h)) 0.0)
                                (* 0.7 h) 0.0 0.8 0.0 "LB"))
     (if tn
         (progn
           (if layer (entity:putdxf tn 8 layer))
           (setq res (cons tn res))))
     (if (>= (length res) 2) (reverse res) nil))))

(defun @dim:elevation (/ pt val h lay res)
  "标高符号：点取位置，输入标高值，画倒三角标高符号。
   返回 nil。"
  "nil"
  "(@dim:elevation)"
  (setq pt (getpoint "\n标高位置: "))
  (if pt
      (progn
        (setq val (getstring t "\n标高值 <±0.000>: "))
        (if (= val "") (setq val "±0.000"))
        (setq h (getreal "\n字高/符号大小 <2.5>: "))
        (setq lay (at-dim:coord-config '@dim:layer nil))
        (setq res (at-dim:ai-elevation pt val h lay))
        (if res (princ "\n标高已标注。") (princ "\n标注失败。")))
      (princ "\n未取到点，命令取消。"))
  (princ))

;; ============ 里程桩号 ============

(defun at-dim:ai-station (curve interval height layer start / len d p pa res
                          lab tn tn2)
  "沿曲线按里程等距标注桩号（AI 入口，无交互）。
   curve: 曲线 ename（LINE/LWPOLYLINE/ARC/SPLINE 等）；
   interval: 桩号间距；height: 字高；layer: 图层（nil=当前层）；
   start: 起始里程（nil=0）。
   每个桩号画一条垂直短线并写 K{km}+{m} 文字，文字沿线方向。
   返回 ((桩号 文字ename) ...)，失败返回 nil。"
  "list 或 nil"
  "(at-dim:ai-station (car (entsel)) 20.0 2.0 nil 0.0)"
  (setq len (at-dim:curve-length curve))
  (cond
    ((null len)
     (princ "at-dim:ai-station: 不是可测长曲线") nil)
    ((or (null interval) (not (numberp interval)) (<= interval 0))
     (princ "at-dim:ai-station: 间距无效") nil)
    (t
     (setq height (if (and (numberp height) (> height 0)) height 2.0)
           d (if (and (numberp start) (> start 0)) (float start) 0.0)
           res nil)
     (command "_.UNDO" "Begin")
     (while (<= d (+ len 0.000001))
       (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist (list curve d)))
       (if (listp p)
           (progn
             (setq pa (at-dim:curve-dir curve d len)
                   lab (at-dim:station-str d)
                   tn (at-dim:make-line
                       p
                       (polar p (+ pa (/ pi 2.0)) (* 2.0 height))
                       layer)
                   tn2 (entity:make-text
                        lab
                        (polar p (+ pa (/ pi 2.0)) (* 3.2 height))
                        height pa 0.8 0.0 "LB"))
             (if tn2
                 (progn
                   (if layer (entity:putdxf tn2 8 layer))
                   (setq res (cons (list lab tn2) res))))))
       (setq d (+ d interval)))
     (command "_.UNDO" "End")
     (princ (strcat "\n已标注 " (itoa (length res)) " 个桩号"))
     (if res (reverse res) nil))))

(defun @dim:station (/ e interval h lay start res)
  "里程桩号：选择曲线，输入桩号间距，沿线标注桩号。
   返回 nil。"
  "nil"
  "(@dim:station)"
  (setq e (car (entsel "\n选择曲线(道路/管线中心线): ")))
  (if (and e (p:enamep e) (at-dim:curve-length e))
      (progn
        (setq interval (getreal "\n桩号间距 <20>: "))
        (if (or (null interval) (<= interval 0)) (setq interval 20.0))
        (setq h (getreal "\n字高 <2>: "))
        (setq start (getreal "\n起始里程 <0>: "))
        (setq lay (at-dim:coord-config '@dim:layer nil))
        (setq res (at-dim:ai-station e interval h lay start))
        (if res (princ (strcat "\n共 " (itoa (length res)) " 个桩号。"))))
      (princ "\n未选中有效曲线，命令取消。"))
  (princ))


;;; at-dim: 前缀别名（双前缀并存）
(defun at-dim:elevation ()
  "标高符号交互入口（@dim:elevation 别名）。"
  (@dim:elevation))

(defun at-dim:station ()
  "里程桩号交互入口（@dim:station 别名）。"
  (@dim:station))

(princ)
