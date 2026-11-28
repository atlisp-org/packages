;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat 查询 inspect.lsp
;; 复现三领设计 SLdesign 的：显示实体 dxf 码 printdxf / 信息显示 slinfo /
;; 查点距 sldd / 查线距 ss-ll
;; AI 入口：at-stat:ai-dxf / ai-entity-info / ai-measure / ai-line-gap
;; 命令: C:PRINTDXF / C:SLINFO / C:SLDD / C:SS-LL
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:getdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '(("统计表格"
    ("显示实体DXF码" "(at-stat:dxf-print)")
    ("实体信息" "(at-stat:entity-info)")
    ("--" "--")
    ("查点距" "(at-stat:measure)")
    ("查平行线间距" "(at-stat:line-gap)"))))

;;; ---------------------------------------------------------------
;;; DXF / 实体信息
;;; ---------------------------------------------------------------

(defun at-stat:ai-dxf (ent / d)
  "AI 入口：返回图元的 DXF 组码表（并逐行打印到命令行）。
  ent: 图元名（单行文字 TEXT/块 INSERT 等任意图元）。
  返回值: ((组码 . 值) ...) 或 nil。
  示例: (at-stat:ai-dxf (car (entsel)))"
  "list 或 nil"
  "(at-stat:ai-dxf (car (entsel)))"
  (cond
    ((not (p:enamep ent))
     (princ "at-stat: 显示 DXF - 图元无效") nil)
    ((null (setq d (entget ent)))
     (princ "at-stat: 显示 DXF - 读取失败") nil)
    (t
     (princ (strcat "\n--- " (vl-princ-to-string (cdr (assoc 0 d)))
                    " handle=" (vl-princ-to-string (cdr (assoc 5 d))) " ---"))
     (foreach x d
       (princ (strcat "\n" (at-stat:dxf-code x) " = "
                      (vl-princ-to-string (cdr x)))))
     (princ)
     d)))

(defun at-stat:dxf-code (pair / c)
  "内部：组码补空格对齐。"
  "字符串"
  "(at-stat:dxf-code '(0 . \"TEXT\"))"
  (setq c (itoa (car pair)))
  (while (< (strlen c) 4) (setq c (strcat " " c)))
  c)

(defun at-stat:ai-entity-info (ent / typ res len area lay col lt h)
  "AI 入口：返回图元摘要信息（类型/图层/颜色/线型/长度/面积等）。
  ent: 图元名；返回值: 关联表或 nil。
  示例: (at-stat:ai-entity-info (car (entsel)))"
  "关联表或 nil"
  "(at-stat:ai-entity-info (car (entsel)))"
  (cond
    ((not (p:enamep ent))
     (princ "at-stat: 实体信息 - 图元无效") nil)
    (t
     (setq typ (entity:getdxf ent 0)
           lay (entity:getdxf ent 8)
           col (entity:getdxf ent 62)
           lt (entity:getdxf ent 6)
           len (vl-catch-all-apply 'at-stat:curve-len (list ent)))
     (if (vl-catch-all-error-p len) (setq len nil))
     (setq area (vl-catch-all-apply 'vla-get-Area
                                    (list (vlax-ename->vla-object ent))))
     (if (or (vl-catch-all-error-p area) (null area)) (setq area nil))
     (setq h (entity:getdxf ent 40))
     (setq res (list (cons "type" typ)
                     (cons "layer" lay)
                     (cons "color" (if (numberp col) col "BYLAYER"))
                     (cons "linetype" lt)))
     (if (numberp len) (setq res (append res (list (cons "length" len)))))
     (if (numberp area) (setq res (append res (list (cons "area" area)))))
     (if (numberp h) (setq res (append res (list (cons "height" h)))))
     (foreach x res
       (princ (strcat "\n" (car x) " = " (vl-princ-to-string (cdr x)))))
     (princ)
     res)))

(defun at-stat:curve-len (ent / obj r)
  "内部：图元长度（不支持的类型返回 nil）。"
  "Real 或 nil"
  "(at-stat:curve-len (entlast))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq r (vl-catch-all-apply 'vlax-curve-getDistAtParam
                                    (list obj (vlax-curve-getEndParam obj))))
        (if (vl-catch-all-error-p r) nil r))))

;;; ---------------------------------------------------------------
;;; 距离查询
;;; ---------------------------------------------------------------

(defun at-stat:ai-measure (p1 p2 / d a)
  "AI 入口：两点距离与角度（打印并返回关联表）。
  p1/p2: 两个点；返回值: ((\"dist\" . ) (\"angle\" . 度) (\"dx\" . ) (\"dy\" . ))。
  示例: (at-stat:ai-measure '(0 0) '(3000 4000))"
  "关联表或 nil"
  "(at-stat:ai-measure (getpoint) (getpoint))"
  (cond
    ((or (null p1) (null p2)) (princ "at-stat: 查点距 - 缺少点") nil)
    (t
     (setq d (distance p1 p2)
           a (/ (* 180.0 (angle p1 p2)) pi))
     (princ (strcat "\n距离 " (rtos d 2 2)
                    "   角度 " (rtos a 2 2) "deg"
                    "   ΔX " (rtos (- (car p2) (car p1)) 2 2)
                    "   ΔY " (rtos (- (cadr p2) (cadr p1)) 2 2)))
     (list (cons "dist" d) (cons "angle" a)
           (cons "dx" (- (car p2) (car p1)))
           (cons "dy" (- (cadr p2) (cadr p1)))))))

(defun at-stat:ai-line-gap (e1 e2 / p q d)
  "AI 入口：两条线（或曲线）之间的最小距离，返回实数。
  e1/e2: 图元名（直线/多段线/圆/弧等）。
  示例: (at-stat:ai-line-gap (car (entsel)) (car (entsel)))"
  "Real 或 nil"
  "(at-stat:ai-line-gap (car (entsel)) (car (entsel)))"
  (cond
    ((or (not (p:enamep e1)) (not (p:enamep e2)))
     (princ "at-stat: 查线距 - 图元无效") nil)
    (t
     (setq p (vl-catch-all-apply 'at-stat:curve-mid (list e1)))
     (setq d (vl-catch-all-apply 'vlax-curve-getClosestPointTo
                                 (list (vlax-ename->vla-object e2) p)))
     (cond
       ((or (vl-catch-all-error-p p) (null p)
            (vl-catch-all-error-p d) (null d))
        (princ "at-stat: 查线距 - 无法计算") nil)
       (t
        (setq q (distance p d))
        (princ (strcat "\n间距 " (rtos q 2 2)))
        q)))))

(defun at-stat:curve-mid (ent / obj par)
  "内部：曲线中点坐标。"
  "点或 nil"
  "(at-stat:curve-mid (entlast))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq par (vl-catch-all-apply 'vlax-curve-getPointAtDist
                                      (list obj (/ (at-stat:curve-len ent) 2.0))))
        (if (vl-catch-all-error-p par) nil par))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-stat:dxf-print (/ ent)
  "交互入口：显示实体 DXF 码。"
  "list 或 nil"
  "(at-stat:dxf-print)"
  (if (setq ent (car (entsel "\n选择图元: ")))
      (at-stat:ai-dxf ent)))

(defun at-stat:entity-info (/ ent)
  "交互入口：显示实体信息。"
  "关联表或 nil"
  "(at-stat:entity-info)"
  (if (setq ent (car (entsel "\n选择图元: ")))
      (at-stat:ai-entity-info ent)))

(defun at-stat:measure (/ p1 p2)
  "交互入口：查点距。"
  "关联表或 nil"
  "(at-stat:measure)"
  (if (and (setq p1 (getpoint "\n第一点: "))
           (setq p2 (getpoint p1 "\n第二点: ")))
      (at-stat:ai-measure p1 p2)))

(defun at-stat:line-gap (/ e1 e2)
  "交互入口：查两条线的间距。"
  "Real 或 nil"
  "(at-stat:line-gap)"
  (if (and (setq e1 (car (entsel "\n第一条线: ")))
           (setq e2 (car (entsel "\n第二条线: "))))
      (at-stat:ai-line-gap e1 e2)))

(defun c:printdxf () "命令入口：显示实体 DXF 码。" (at-stat:dxf-print) (princ))
(defun c:slinfo () "命令入口：显示实体信息。" (at-stat:entity-info) (princ))
(defun c:sldd () "命令入口：查点距。" (at-stat:measure) (princ))
(defun c:ss-ll () "命令入口：查平行线间距。" (at-stat:line-gap) (princ))

(princ)
