;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-landscape/landscape-extra.lsp — 景观补强：河道线 / 铁路 / 示坡线
;; 参数化简化版（未 CAD 实测）：
;;   河道两侧按折线平移 + 转角斜接（斜接比限 5 倍），不生成河底/护岸；
;;   铁路只画两条轨线与枕木短线，无道床与曲线超高；
;;   示坡线按弦长等距布垂直于曲线的短线，不区分坡度方向。
;; 提供无交互 AI 入口 @land:ai-* 与菜单「景观2」的交互命令；失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null curve:length) (require 'curve:*))
(if (null entity:make-line) (require 'entity:*))

(@:add-menus
 '(("景观2"
    ("河道线" "(@land:river)")
    ("铁路" "(@land:railway)")
    ("示坡线" "(@land:slope-ticks)"))))

;; ============ 公共辅助 ============

(defun @land:pl-pts (x / )
  "把点表 / LWPOLYLINE / POLYLINE 统一成二维点表。"
  "二维点表 / nil"
  "(@land:pl-pts '((0 0) (10 0)))"
  (cond
   ((eq 'ename (type x)) (at-landscape:pts x))
   ((listp x) (mapcar 'at-landscape:2d x))
   ((eq 'vla-object (type x)) (at-landscape:pts (vlax-vla-object->ename x)))))

;; ============ 1. 河道线 ============

(defun @land:ai-river (pts width / pl w d a b)
  "AI 调用入口：沿折线两侧各偏移 width/2 画河道两条边线（简化版）。
  pts: 折线点表 ((x y) ...) 或 LWPOLYLINE / POLYLINE 图元；
  width: 河宽（缺省 20000）。返回值：两条 LWPOLYLINE 的 ename 表，失败 nil。
  示例: (@land:ai-river '((0 0) (1000 0) (1000 1000)) 20000)"
  "两条 LWPOLYLINE ename 表 / nil"
  "示例: (@land:ai-river (car (entsel)) 20000)"
  (setq pl (@land:pl-pts pts))
  (if (or (null pl) (< (length pl) 2))
      (progn (princ "\n@land:ai-river: 点表不足两点") nil)
      (progn
        (setq w (if (and (numberp width) (> width 0.0)) (float width) 20000.0)
              d (/ w 2.0)
              a (at-landscape:offset-pts pl d nil)
              b (at-landscape:offset-pts pl (- d) nil))
        (if (and a b)
            (progn
              (princ (strcat "\n已生成河道边线，河宽 " (rtos w 2 0)))
              (list (at-landscape:pl a 0) (at-landscape:pl b 0)))
            (progn (princ "\n@land:ai-river: 偏移失败") nil)))))

(defun @land:river (/ ent w res)
  "河道线（交互）：选择折线，输入河宽后生成两侧边线。"
  "两条多段线 ename 表 / nil"
  "(@land:river)"
  (setq ent (car (entsel "\n选择河道中线(多段线): ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq w (getdist "\n河宽 <20000>: "))
        (command "_.UNDO" "Begin")
        (setq res (@land:ai-river ent (if w w 20000.0)))
        (command "_.UNDO" "End")
        res)))

;; ============ 2. 铁路 ============

(defun @land:ai-railway (pts gauge sleeper-gap /
                              pl cl temp g gap d hg len pos p u n p1 p2
                              r1 r2 res s)
  "AI 调用入口：画铁路（两条平行轨线 + 等距枕木短线，简化版）。
  pts: 线路中线点表或 LWPOLYLINE / POLYLINE 图元；gauge: 轨距（缺省 1435）；
  sleeper-gap: 枕木间距（缺省 600）。轨线与中线平行，枕木垂直线路。
  成功返回图元表（轨线1 轨线2 枕木...），失败返回 nil。
  示例: (@land:ai-railway '((0 0) (5000 0)) 1435 600)"
  "图元 ename 表 / nil"
  "示例: (@land:ai-railway (car (entsel)) 1435 600)"
  (setq pl (@land:pl-pts pts))
  (if (or (null pl) (< (length pl) 2))
      (progn (princ "\n@land:ai-railway: 点表不足两点") nil)
      (progn
        (setq temp (if (eq 'ename (type pts)) nil t)
              cl (if temp (at-landscape:pl pl 0) pts))
        (if (null cl)
            (progn (princ "\n@land:ai-railway: 无法创建线路中线") nil)
            (progn
              (setq g (if (and (numberp gauge) (> gauge 0.0)) (float gauge) 1435.0)
                    gap (if (and (numberp sleeper-gap) (> sleeper-gap 0.0))
                            (float sleeper-gap) 600.0)
                    d (/ g 2.0)
                    hg d
                    r1 (at-landscape:pl (at-landscape:offset-pts pl hg nil) 0)
                    r2 (at-landscape:pl (at-landscape:offset-pts pl (- hg) nil) 0)
                    len (curve:length cl)
                    pos 0.0
                    res (list r1 r2))
              (while (<= pos len)
                (setq p (at-landscape:pt-at cl pos)
                      u (at-landscape:unit (at-landscape:tangent cl pos))
                      n (list (- (cadr u)) (car u))
                      p1 (list (+ (car p) (* d (car n)))
                               (+ (cadr p) (* d (cadr n))))
                      p2 (list (- (car p) (* d (car n)))
                               (- (cadr p) (* d (cadr n)))))
                (setq s (at-landscape:on-layer (entity:make-line p1 p2)))
                (if s (setq res (append res (list s))))
                (setq pos (+ pos gap)))
              (if temp (entdel cl))
              (if (and r1 r2)
                  (progn
                    (princ (strcat "\n铁路生成：轨距 " (rtos g 2 0)
                                   "，枕木 " (itoa (- (length res) 2)) " 根"))
                    res)
                  (progn (princ "\n@land:ai-railway: 轨道偏移失败") nil)))))))

(defun @land:railway (/ ent gauge gap res)
  "铁路（交互）：选择线路中线，输入轨距与枕木间距后绘制铁路。"
  "图元 ename 表 / nil"
  "(@land:railway)"
  (setq ent (car (entsel "\n选择铁路中线(多段线): ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq gauge (getdist "\n轨距 <1435>: ")
              gap (getdist "\n枕木间距 <600>: "))
        (command "_.UNDO" "Begin")
        (setq res (@land:ai-railway ent
                                    (if gauge gauge 1435.0)
                                    (if gap gap 600.0)))
        (command "_.UNDO" "End")
        res)))

;; ============ 3. 示坡线 ============

(defun @land:ai-slope-ticks (curve tick-len gap side / len l g sd pos p u n p2 res s)
  "AI 调用入口：沿曲线按 gap 等距绘制垂直曲线的示坡短线（简化版）。
  curve: 曲线图元 ename；length: 短线长度（缺省曲线长的 2%）；
  gap: 间距（缺省曲线长的 5%）；side: 1=左侧 / -1=右侧（缺省 1）。
  成功返回短线 ename 表，失败返回 nil。
  示例: (@land:ai-slope-ticks (car (entsel)) 500 1000 1)"
  "短线 ename 表 / nil"
  "示例: (@land:ai-slope-ticks (car (entsel)) 500 1000 -1)"
  (if (or (null curve) (null (entity:getdxf curve 0)))
      (progn (princ "\n@land:ai-slope-ticks: 曲线无效") nil)
      (progn
        (setq len (curve:length curve))
        (if (or (null len) (<= len 0.0))
            (progn (princ "\n@land:ai-slope-ticks: 曲线长度无效") nil)
            (progn
              (setq l (if (and (numberp tick-len) (> tick-len 0.0))
                          (float tick-len)
                          (* 0.02 len))
                    g (if (and (numberp gap) (> gap 0.0))
                          (float gap)
                          (* 0.05 len))
                    sd (if (and (numberp side) (< side 0.0)) -1.0 1.0)
                    pos g
                    res nil)
              (while (<= pos len)
                (setq p (at-landscape:pt-at curve pos)
                      u (at-landscape:unit (at-landscape:tangent curve pos))
                      n (list (* sd (- (cadr u))) (* sd (car u)))
                      p2 (list (+ (car p) (* l (car n)))
                               (+ (cadr p) (* l (cadr n)))))
                (setq s (at-landscape:on-layer (entity:make-line p p2)))
                (if s (setq res (append res (list s))))
                (setq pos (+ pos g)))
              (if res
                  (progn
                    (princ (strcat "\n示坡线生成 " (itoa (length res)) " 条"))
                    res)
                  (progn (princ "\n@land:ai-slope-ticks: 曲线太短") nil)))))))

(defun @land:slope-ticks (/ ent l g sd res)
  "示坡线（交互）：选择曲线，输入短线长度、间距与方向后绘制。"
  "短线 ename 表 / nil"
  "(@land:slope-ticks)"
  (setq ent (car (entsel "\n选择曲线: ")))
  (if (null ent)
      (progn (princ "\n未选择。") nil)
      (progn
        (setq l (getdist "\n短线长度 <曲线长2%>: ")
              g (getdist "\n间距 <曲线长5%>: ")
              sd (getreal "\n方向 1=左 -1=右 <1>: "))
        (command "_.UNDO" "Begin")
        (setq res (@land:ai-slope-ticks ent l g (if sd sd 1.0)))
        (command "_.UNDO" "End")
        res)))

(princ)
