;;; 表格图元对齐：按表格线的单元格对齐文字/图块/图元
;;; 先选表格线（LINE/LWPOLYLINE），再选要对齐的图元；支持左/中/右对齐，
;;; 垂直方向统一居中。命令: C:BGGJ ；AI 入口: (@text:ai-table-align lines ents mode margin)
(@:add-menu "文本" "表格对齐" "(@text:table-align)")

(defun @text:line-segments (ent / typ dx pts p i res)
  "内部：把 LINE/LWPOLYLINE 拆成二维线段表，其它类型返回 nil。"
  "((p1 p2) ...) 或 nil"
  "(@text:line-segments (car (entsel)))"
  (if (null (setq dx (entget ent)))
      nil
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((= typ "LINE")
           (list (list (cdr (assoc 10 dx)) (cdr (assoc 11 dx)))))
          ((= typ "LWPOLYLINE")
           (setq pts nil)
           (foreach g dx
             (if (and (= 10 (car g)) (listp (cdr g)))
                 (setq pts (cons (cdr g) pts))))
           (setq pts (reverse pts)
                 res nil
                 i 0)
           (while (< i (1- (length pts)))
             (setq p (nth i pts))
             (setq res (cons (list p (nth (1+ i) pts)) res))
             (setq i (1+ i)))
           (reverse res))
          (t nil)))))

(defun @text:uniq-nums (lst tol / res x)
  "内部：数字列表升序去重（相邻差值小于 tol 视为同一个）。"
  "数字列表"
  "(@text:uniq-nums '(3 1 2 2.0001) 0.01)"
  (setq res nil)
  (foreach x (vl-sort lst (function (lambda (a b) (< a b))))
    (if (or (null res) (> (abs (- x (car res))) tol))
        (setq res (cons x res))))
  (reverse res))

(defun @text:grid-lines (ents tol / xs ys)
  "内部：从表格线图元提取 X / Y 网格坐标，返回 (xs ys)。"
  "(xs ys)"
  "(@text:grid-lines (pickset:to-list (ssget)) 0.01)"
  (setq xs nil ys nil)
  (foreach ent ents
    (foreach seg (@text:line-segments ent)
      (if (<= (abs (- (cadr (car seg)) (cadr (cadr seg)))) tol)
          (setq ys (cons (/ (+ (cadr (car seg)) (cadr (cadr seg))) 2.0) ys)))
      (if (<= (abs (- (car (car seg)) (car (cadr seg)))) tol)
          (setq xs (cons (/ (+ (car (car seg)) (car (cadr seg))) 2.0) xs)))))
  (list (@text:uniq-nums xs tol) (@text:uniq-nums ys tol)))

(defun @text:cell-index (v nums tol / i n res)
  "内部：值 v 落在 nums 的哪个区间，返回区间起点下标；范围外返回 nil。"
  "整数或 nil"
  "(@text:cell-index 5.0 '(0 10 20) 0.01)"
  (setq i 0 n (length nums) res nil)
  (while (and (< i (1- n)) (null res))
    (if (and (>= v (- (nth i nums) tol))
             (<= v (+ (nth (1+ i) nums) tol)))
        (setq res i))
    (setq i (1+ i)))
  res)

(defun @text:move-entity (ent from to / obj r)
  "内部：把图元从 from 平移到 to（VLA，保持文字对齐方式）。"
  "T 或 nil"
  "(@text:move-entity (car (entsel)) '(0 0) '(1 1))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq r (vl-catch-all-apply
                 'vla-move
                 (list obj (vlax-3d-point from) (vlax-3d-point to))))
        (not (vl-catch-all-error-p r)))))

(defun @text:ai-table-align (lines ents mode margin / xs ys grid box p1 p2 cx cy
                             i j bx by bw bh tx ty moved tol)
  "AI 入口：把图元按表格单元格对齐，返回移动的图元个数。
   lines: 表格线图元列表（LINE/LWPOLYLINE）。
   ents: 需对齐的图元列表（文字、块、圆、多段线等）。
   mode: \"L\" 左对齐 / \"C\" 居中（缺省） / \"R\" 右对齐。
   margin: 左右边距，缺省 0。
   图元按包围盒中心判断所属单元格，垂直方向统一居中。
   示例: (@text:ai-table-align (pickset:to-list (ssget)) (pickset:to-list (ssget)) \"C\" 0.0)"
  "整数"
  "(@text:ai-table-align lines ents \"C\" 0.0)"
  (setq tol 0.01
        grid (@text:grid-lines lines tol)
        xs (car grid)
        ys (cadr grid))
  (cond
    ((or (< (length xs) 2) (< (length ys) 2))
     (princ "@text: 表格对齐 - 未识别到完整表格网格")
     0)
    (t
     (setq mode (if (and (stringp mode) (/= mode ""))
                    (strcase (substr mode 1 1))
                    "C")
           margin (if (numberp margin) margin 0.0)
           moved 0)
     (foreach ent ents
       (if (setq box (entity:getbox ent 0))
           (progn
             (setq p1 (car box)
                   p2 (cadr box)
                   cx (/ (+ (car p1) (car p2)) 2.0)
                   cy (/ (+ (cadr p1) (cadr p2)) 2.0)
                   bw (- (car p2) (car p1))
                   bh (- (cadr p2) (cadr p1)))
             (setq i (@text:cell-index cx xs tol)
                   j (@text:cell-index cy ys tol))
             (if (and i j)
                 (progn
                   (setq bx (nth i xs)
                         by (nth j ys))
                   (cond
                     ((= mode "L")
                      (setq tx (+ bx margin (/ bw 2.0))))
                     ((= mode "R")
                      (setq tx (- (nth (1+ i) xs) margin (/ bw 2.0))))
                     (t
                      (setq tx (/ (+ bx (nth (1+ i) xs)) 2.0))))
                   (setq ty (/ (+ by (nth (1+ j) ys)) 2.0))
                   (if (@text:move-entity ent
                                          (list cx cy)
                                          (list tx ty))
                       (setq moved (1+ moved))))))))
     (princ (strcat "\n表格对齐: 移动 " (itoa moved) " 个图元。"))
     moved)))

(defun @text:table-align (/ ss-lines ss-ents lines ents mode m)
  "交互入口：表格图元对齐。先选表格线，再选内容图元。"
  "整数"
  "(@text:table-align)"
  (setq ss-lines (ssget '((0 . "LINE,LWPOLYLINE"))))
  (if (null ss-lines)
      (progn (princ "\n未选择表格线。") 0)
      (progn
        (setq ss-ents (ssget '((0 . "*"))))
        (if (null ss-ents)
            (progn (princ "\n未选择要对齐的图元。") 0)
            (progn
              (setq m (getstring T "\n对齐方式 [L左/C中/R右] <C>: "))
              (setq mode (if (= m "") "C" (strcase (substr m 1 1))))
              (setq lines (pickset:to-list ss-lines)
                    ents (vl-remove-if
                          '(lambda (e) (vl-position e lines))
                          (pickset:to-list ss-ents)))
              (@text:ai-table-align lines ents mode (@::scale 1.0)))))))

(defun c:bggj ()
  "命令入口：表格图元对齐。"
  (@text:table-align)
  (princ))

(princ)
