;; ============================================================
;; at-interior/interior-extra.lsp — 室内辅助绘图（参数化简化版）
;; 岩棉保温示意（矩形框 + 锯齿线）。
;; 说明：简化版，几何轮廓正确、参数齐全，未做 CAD 实测。
;; AI 入口：@interior:ai-<动作>；交互入口：@interior:<动作>。
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 菜单注册 ====================

(@:add-menus
 '(("室内2"
    ("岩棉" "(@interior:rock-wool)"))))

;; ==================== 岩棉 ====================

(defun @interior:ai-rock-wool (pt1 pt2 hatch / x1 y1 x2 y2 w h step
                               rows i y amp sx nx k px py pts ents rect hf)
  "简化版：岩棉保温示意（矩形框 + 内部锯齿线），返回图元表，失败 nil。
  pt1/pt2: 矩形对角点；hatch: 锯齿行距（数值，缺省 300）；
  为字符串时按该图案名额外填充（图案不存在则不填充）。
  矩形画在默认图层 mi-insu（不存在则创建并置为当前层）。
  示例: (@interior:ai-rock-wool '(0 0) '(2400 600) 300)"
  "ename 列表或 nil"
  "(@interior:ai-rock-wool '(0 0) '(2400 600) 300)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-interior: 岩棉 - 缺少点") nil)
    (t
     (setq x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
           x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
           w (- x2 x1) h (- y2 y1))
     (if (or (<= w 0.0) (<= h 0.0))
         (progn (princ "at-interior: 岩棉 - 矩形宽高需大于 0") nil)
         (progn
           (mi-ensure-layer "mi-insu" 8 nil)
           (setvar "CLAYER" "mi-insu")
           (setq step (if (and (numberp hatch) (> hatch 0.0)) hatch 300.0)
                 rect (mi-axis-rect pt1 pt2)
                 ents (list rect)
                 rows (fix (/ h step)))
           (if (< rows 1) (setq rows 1 step h))
           (setq amp (* step 0.2)
                 sx (/ step 2.0))
           (if (< sx (/ w 20.0)) (setq sx (/ w 20.0)))
           (setq i 1)
           (while (<= i rows)
             (setq y (+ y1 (* i step)))
             (if (<= y y2)
                 (progn
                   (setq nx (fix (/ w sx)))
                   (if (< nx 2) (setq nx 2))
                   (setq k 0 pts nil)
                   (while (<= k nx)
                     (setq px (+ x1 (* w (/ (float k) (float nx))))
                           py (+ y (if (= 0 (rem k 2)) amp (- amp))))
                     (setq pts (cons (list px py) pts))
                     (setq k (1+ k)))
                   (setq ents (cons (mi-pline (reverse pts) 0) ents))))
             (setq i (1+ i)))
           (if (and (stringp hatch) (/= hatch ""))
               (progn
                 (setq hf (vl-catch-all-apply 'mi-hatch (list rect hatch 1.0)))
                 (if (not (vl-catch-all-error-p hf))
                     (setq ents (cons hf ents)))))
           (vl-remove nil (reverse ents)))))))

;; ==================== 交互入口 ====================

(defun @interior:rock-wool (/ p1 p2 sp)
  "交互入口：岩棉。"
  "ename 列表或 nil"
  "(@interior:rock-wool)"
  (if (and (setq p1 (getpoint "\n矩形第一角点: "))
           (setq p2 (getpoint p1 "\n矩形对角点: ")))
      (progn
        (setq sp (getreal "\n锯齿行距 <300>: "))
        (@interior:ai-rock-wool p1 p2 (if sp sp 300.0)))))

(princ)
