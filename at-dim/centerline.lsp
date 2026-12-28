;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; at-dim:centerline - 圆弧/圆/椭圆中心线工具
;;; 基于 Lee Mac Centerline v1.2
;;; MIT License - Copyright 2013 Lee Mac
;;; 重构为 at-dim: 命名空间，保留 c:centerline 兼容入口
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; 创建圆弧/圆/椭圆的中心线（交互）
(defun at-dim:centerline (/ ang dis ent pt1 pt1u pt2 pt2w)
  "命令入口：选择圆弧/圆/椭圆并指定中心线长度与方向，生成十字中心线。"
  "nil"
  "(at-dim:centerline)"
  (if
      (and
       (progn
         (while
             (progn (setvar 'errno 0)
               (setq ent (car (entsel "\n选择圆弧、圆或椭圆: ")))
               (cond
                 ((= 7 (getvar 'errno))
                  (princ "\n未选中，请重试。"))
                 ((= 'ename (type ent))
                  (if (not (member (cdr (assoc 0 (entget ent)))
                                       '("CIRCLE" "ARC" "ELLIPSE")))
                      (princ "\n无效对象。"))))))
         (= 'ename (type ent)))
       ;; 先在 WCS 取中心点，getpoint 时转回当前 UCS 显示
       (setq pt1 (trans (cdr (assoc 10 (entget ent))) ent 0))
       (setq pt1u (trans pt1 0 1))
       (setq pt2 (getpoint "\n指定中心线长度和方向: " pt1u))
       (setq pt2w (trans pt2 1 0)
             ang (angle pt1 pt2w)
             dis (distance pt1 pt2w)))
      (repeat 2
        (entmake
         (list
          '(0 . "LINE")
          (cons 10 (polar pt1 ang dis))
          (cons 11 (polar pt1 ang (- dis)))))
        (setq ang (+ ang (/ pi 2.0))
              dis (- dis))))
  (princ))

;;; 兼容旧命令名与 @dim: 前缀
(defun c:centerline ()
  "命令入口：at-dim:centerline 的兼容别名。"
  (at-dim:centerline))

(defun @dim:centerline ()
  "命令入口：at-dim:centerline 的 @dim: 前缀别名。"
  (at-dim:centerline))
(princ)
