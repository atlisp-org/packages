;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; divide-map.lsp — 模型空间图元分图到布局（F7：提取公共放置辅助）
;; 交互入口统一收敛说明见 PLAN.md F7：布局级拆分用 @layout:layout-isolate，
;; 本文件负责模型空间图元/分堆/矩形框/图块 → 目标布局视口。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @layout:divide-prepare (layout-name / ss box)
  "确保分图目标布局存在并切换，返回已有内容的放置起点 (x y z)"
  "(x y z)"
  "示例: (@layout:divide-prepare \"分图结果\")"
  (or (member layout-name (layout:list))
      (vla-add *layouts* layout-name))
  (setvar "ctab" layout-name)
  (if (and (setq ss (@layout:ssgetx layout-name))
           (setq box (pickset:getbox ss 0)))
      (polar (car box) 0 (* 1.1 (- (caadr box) (caar box))))
      (list 0.0 0.0 0.0)))

(defun @layout:divide-place (layout-name pt-base width height rotation center gap
                             / corner)
  "在 layout-name 的 pt-base 放置一个分图视口，返回下一个放置点 (x y z)"
  "(x y z)"
  "示例: (@layout:divide-place \"分图结果\" '(0 0 0) 100 80 0 '(50 40 0) 100)"
  (setq corner (polar pt-base 0 (* 0.5 width)))
  (layout:make-viewport layout-name corner width height rotation center)
  (polar corner 0 (+ gap (* 0.5 width))))

(defun @layout:divide-map (/ margin gap box width height ents pt-base)
  (@::prompt "单个图形分图到布局")
  (setq margin (@::get-config '@layout:divide-margin)
        gap (@::get-config '@layout:divide-gap)
        ents (pickset:to-list (ssget)))
  ;; 排序
  (setq ents
        (pickset:sort-by-box ents "xy" 0))
  (setq pt-base (@layout:divide-prepare
                 (@::get-config '@layout:divide-layout)))
  ;; 去捕捉
  (std:osmode-off)
  (foreach x ents
    (setq box (entity:getbox x margin)
          width (- (caadr box) (caar box))
          height (- (cadadr box) (cadar box))
          pt-base (@layout:divide-place
                    (@::get-config '@layout:divide-layout)
                    pt-base width height 0.0 (point:centroid box) gap)))
  (std:osmode-on))

(defun @layout:divide-cluster (/ clusters margin gap box width height ents pt-base)
  (@::prompt "图形分堆然后分图到布局")
  (setq margin (@::get-config '@layout:divide-margin)
        gap (@::get-config '@layout:divide-gap))
  (setq clusters (pickset:cluster (ssget) margin))
  (setq pt-base (@layout:divide-prepare
                 (@::get-config '@layout:divide-layout)))
  (std:osmode-off)
  (foreach x clusters
    (setq box x
          width (- (caadr box) (caar box))
          height (- (cadadr box) (cadar box))
          pt-base (@layout:divide-place
                    (@::get-config '@layout:divide-layout)
                    pt-base width height 0.0 (point:centroid box) gap)))
  (std:osmode-on))

(defun @layout:divide-rectangle (/ margin gap box width height ents pt-base pts)
  (@::prompt "矩形框转正分图到布局")
  (setq margin (@::get-config '@layout:divide-margin)
        gap (@::get-config '@layout:divide-gap))
  (setq ents (vl-remove-if-not 'curve:rectanglep
                               (pickset:to-list
                                (ssget '((0 . "lwpolyline") (90 . 4))))))
  (sssetfirst nil (pickset:from-list ents))
  (setq ents
        (pickset:sort-by-box ents "xy" 0))
  (setq pt-base (@layout:divide-prepare
                 (@::get-config '@layout:divide-layout)))
  ;; 去捕捉
  (std:osmode-off)
  (foreach x ents
    (setq pts (curve:get-points x)
          width (max (distance (car pts) (cadr pts))
                     (distance (cadr pts) (caddr pts)))
          height (min (distance (car pts) (cadr pts))
                      (distance (cadr pts) (caddr pts)))
          pt-base (@layout:divide-place
                    (@::get-config '@layout:divide-layout)
                    pt-base width height
                    (- (* 2 pi) (angle (car pts) (cadr pts)))
                    (point:centroid pts) gap)))
  (std:osmode-on))

(defun @layout:divide-insert (/ margin gap box width height ents pt-base pts
                              layout-no)
  (@::prompt "矩形框图块分图到布局")
  (setq margin (@::get-config '@layout:divide-margin)
        gap (@::get-config '@layout:divide-gap))
  (if (= (@::get-config '@layout:blkrefname) "")
      (progn (@::prompt "请设置图框块名") (exit)))
  (setq ents (pickset:to-list
              (ssget (list '(0 . "insert")
                           (cons 2
                                 (@::get-config '@layout:blkrefname))))))
  (sssetfirst nil (pickset:from-list ents))
  (setq ents
        (pickset:sort-by-box ents "xy" 0))
  (setq pt-base (@layout:divide-prepare
                 (@::get-config '@layout:divide-layout)))
  ;; 去捕捉
  (std:osmode-off)
  (if (> (@::get-config '@layout:divide-per-layout) 0)
      (setq layout-no 1)
      (setq layout-no 0))
  (foreach x ents
    (setq pts (apply 'point:rec-2pt->4pt (entity:getbox x 0))
          width (distance (car pts) (cadr pts))
          height (distance (cadr pts) (caddr pts)))
    (if (> layout-no 0)
        (setq pt-base '(0.0 0.0 0.0)))
    (setq pt-base
          (@layout:divide-place
           (strcat (@::get-config '@layout:divide-layout)
                   (if (> layout-no 0)
                       (strcat "-" (itoa layout-no))
                       ""))
           pt-base
           width
           height
           (- (* 2 pi) (angle (car pts) (cadr pts)))
           (point:centroid pts)
           gap))
    (if (> layout-no 0)
        (setq layout-no (1+ layout-no))))
  (std:osmode-on))
