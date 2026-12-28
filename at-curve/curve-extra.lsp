;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-curve/curve-extra.lsp — 最近连线 / 多段线倒角（贱人 6.6 补缺）
;; AI 入口 at-curve:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:getdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(vl-load-com)

(defun at-curve::endpoints (e / s p)
  "取曲线起终点。"
  "点表或 nil"
  "(at-curve::endpoints (car (entsel)))"
  (setq s (vl-catch-all-apply 'vlax-curve-getStartPoint (list e))
        p (vl-catch-all-apply 'vlax-curve-getEndPoint (list e)))
  (if (or (vl-catch-all-error-p s) (vl-catch-all-error-p p) (null s) (null p))
      nil
      (list s p)))

(defun at-curve:ai-connect-nearest (e1 e2 layer / a b best d p q pp qq res)
  "最近连线：连接两条曲线最近的两个端点。返回线表。"
  "ename 列表或 nil"
  "(at-curve:ai-connect-nearest (car (entsel)) (car (entsel)) nil)"
  (setq a (at-curve::endpoints e1) b (at-curve::endpoints e2))
  (if (or (null a) (null b))
      (progn (princ "at-curve:ai-connect-nearest: 参数无效") nil)
      (progn
        (setq best 1.0e99
              p (car a) q (car b))
        (foreach pp a
          (foreach qq b
            (setq d (distance pp qq))
            (if (< d best) (setq best d p pp q qq))))
        (setq res (entmakex (list '(0 . "LINE") (cons 10 p) (cons 11 q))))
        (if res
            (progn (if layer (entity:putdxf res 8 layer))
                   (list res))
            nil))))

(defun at-curve:ai-pl-chamfer (pl idx d layer / pts prev cur nxt p1 p2 n
                               closed newpts i e)
  "PL倒角：把多段线内部顶点 idx 处换成距离 d 的斜切（两切点直线连接）。
   返回新多段线。"
  "ename 或 nil"
  "(at-curve:ai-pl-chamfer (car (entsel)) 1 10 nil)"
  (setq pts (vl-remove-if-not
             '(lambda (x) (= 10 (car x)))
             (entget pl)))
  (setq pts (mapcar 'cdr pts)
        n (length pts))
  (if (or (null pts) (< n 3) (null idx) (<= idx 0) (>= idx (1- n))
          (null d) (<= d 0))
      (progn (princ "at-curve:ai-pl-chamfer: 参数无效") nil)
      (progn
        (setq prev (nth (1- idx) pts) cur (nth idx pts) nxt (nth (1+ idx) pts))
        (if (or (> d (distance cur prev)) (> d (distance cur nxt)))
            (progn (princ "at-curve:ai-pl-chamfer: 距离过大") nil)
            (progn
              (setq p1 (polar cur (angle cur prev) d)
                    p2 (polar cur (angle cur nxt) d)
                    closed (= 1 (logand 1 (cdr (assoc 70 (entget pl)))))
                    newpts nil i 0)
              (while (< i idx)
                (setq newpts (append newpts (list (nth i pts))))
                (setq i (1+ i)))
              (setq newpts (append newpts (list p1 p2)))
              (setq i (1+ idx))
              (while (< i n)
                (setq newpts (append newpts (list (nth i pts))))
                (setq i (1+ i)))
              (setq e (entmakex (append (list '(0 . "LWPOLYLINE")
                                              '(100 . "AcDbEntity")
                                              (cons 8 (if layer layer (getvar "clayer")))
                                              '(100 . "AcDbPolyline")
                                              (cons 90 (length newpts))
                                              (cons 70 (if closed 1 0)))
                                        (mapcar '(lambda (p) (list 10 (car p) (cadr p)))
                                                newpts))))
              (if e (progn (entdel pl) e) nil))))))
