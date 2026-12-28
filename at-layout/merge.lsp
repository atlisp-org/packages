;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; merge.lsp — 布局合并（F7：统一内核 @layout:merge-core + 旧入口兼容封装）
;;   mode "view" → 主视口网格合并（@layout:layout-merge / @layout:ai-layout-merge）
;;   mode "copy" → 图纸空间内容复制合并（旧 @layout:merge* 系列，保留兼容）
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @layout:ssgetx (layout)
  "选择布局中除主视口外的所有图元"
  (ssget "x" (list (cons 410 layout)
                   '(-4 . "<NOT") '(-4 . "<AND")
                   '(0 . "viewport") '(69 . 1)
                   '(-4 . "AND>") '(-4 . "NOT>"))))

(defun @layout:merge-start-pt (layoutname / ss box)
  "计算复制合并时目标布局中已有内容的右侧放置起点"
  "(x y z)"
  "示例: (@layout:merge-start-pt \"布局1\")"
  (if (and (setq ss (@layout:ssgetx layoutname))
           (setq box (pickset:getbox ss 0)))
      (polar (car box) 0 (* 1.1 (- (caadr box) (caar box))))
      (list 0.0 0.0 0.0)))

(defun @layout:merge-copy-one (srclayout target-obj pt / ss bname box bref)
  "把 srclayout 的图纸空间内容以块复制并炸开到目标布局的 pt 位置，返回下一个放置点"
  "(x y z)"
  "示例: 内部辅助，由 @layout:merge-copy 调用"
  (if (and (setq ss (@layout:ssgetx srclayout))
           (setq box (pickset:getbox ss 0))
           (setq bname (strcat srclayout "-" (@:timestamp)))
           (entity:block ss bname (car box)))
      (if (setq bref (vla-InsertBlock (vla-get-block target-obj)
                                      (point:to-ax pt)
                                      bname
                                      1 1 1 0))
          (progn
            (vla-explode bref)
            (vl-catch-all-apply
             '(lambda ()
                (vla-delete bref)))
            (setq pt (polar pt 0 (* 1.1 (- (caadr box) (caar box))))))))
  pt)

(defun @layout:merge-open-vports (/ ss)
  "打开图纸空间内除主视口外的所有视口"
  "t"
  "示例: 内部辅助，由合并流程调用"
  (if (setq ss (ssget "x"
                      (list '(0 . "viewport")
                            '(-4 . "<NOT") '(69 . 1) '(-4 . "NOT>"))))
      (foreach x (pickset:to-vlalist ss)
        (vl-catch-all-apply
         '(lambda ()
            (vla-put-viewporton x :vlax-true)))))
  t)

(defun @layout:merge-copy (target srclist / lobj pt)
  "复制合并实现：把 srclist 各布局的图纸空间内容复制到 target 布局。
保留旧 @layout:merge* 的行为：源布局不删除，内容以块复制后炸开。
成功返回目标布局名，失败返回 nil。
示例: (@layout:merge-copy \"布局1\" '(\"布局2\" \"布局3\"))"
  "目标布局名 / nil"
  "示例: (@layout:merge-copy \"布局1\" '(\"布局2\"))"
  (if (and (stringp target) (listp srclist))
      (progn
        (setq lobj (vl-catch-all-apply 'vla-item (list *layouts* target)))
        (if (vl-catch-all-error-p lobj)
            (progn
              (princ (strcat "\n错误: 目标布局 [" target "] 不存在"))
              nil)
            (progn
              (setq pt (@layout:merge-start-pt target))
              (foreach name srclist
                (setq pt (@layout:merge-copy-one name lobj pt)))
              (vl-catch-all-apply 'vla-purgeall (list *doc*))
              (@layout:merge-open-vports)
              (setvar "ctab" target)
              (princ)
              target)))
      nil))

(defun @layout:merge-view (target srclist / lst views srcs gap maxw maxh
                                    i cols src vps2 v vw best bestarea
                                    w h c r vps pv)
  "主视口网格合并实现：收集各源布局主视口模型视图，在目标布局按网格重建视口并删除源布局。
成功返回目标布局名，失败返回 nil。
示例: (@layout:merge-view \"合并布局\" '(\"布局1\" \"布局2\"))"
  "目标布局名 / nil"
  "示例: (@layout:merge-view \"合并布局\" '(\"布局1\" \"布局2\"))"
  (setq lst (if (listp srclist) srclist (list srclist))
        views nil
        srcs nil
        gap 500.0
        maxw 0.0
        maxh 0.0
        i 0
        cols 1)
  (setq lst (vl-remove target lst))
  (if (null lst)
      (progn (princ "\n错误: 没有可合并的源布局") nil)
      (progn
        ;; 收集每个源布局主视口的模型视图
        (foreach src lst
          (setq vps2 (@layout:vp-list src)
                best nil
                bestarea 0.0)
          (foreach v vps2
            (setq vw (@layout:vp-view v))
            (if (> (* (nth 2 vw) (nth 3 vw)) bestarea)
                (progn
                  (setq best vw)
                  (setq bestarea (* (nth 2 vw) (nth 3 vw))))))
          (if best
              (progn
                (setq views (cons (list src best) views))
                (setq srcs (cons src srcs))
                (if (> (nth 2 best) maxw) (setq maxw (nth 2 best)))
                (if (> (nth 3 best) maxh) (setq maxh (nth 3 best))))
              (progn
                (princ (strcat "\n警告: 布局 [" src "] 没有视口，跳过")))))
        (if (null views)
            (progn (princ "\n错误: 源布局都没有视口，无法合并") nil)
            (progn
              (setq views (reverse views))
              ;; 目标布局（不存在则创建），并清掉其中已有视口
              (@layout:ensure-layout target)
              (setq vps (@layout:vp-list target))
              (if vps (@layout:erase-ents vps))
              ;; 网格排布
              (setq cols (fix (sqrt (float (length views)))))
              (if (< cols 1) (setq cols 1))
              (foreach pv views
                (setq vw (cadr pv)
                      w (nth 2 vw)
                      h (nth 3 vw)
                      c (mod i cols)
                      r (fix (/ i cols)))
                (@layout:make-vp target
                                 (list (* (+ 1 c) (+ maxw gap))
                                       (* (+ 1 r) (+ maxh gap))
                                       0.0)
                                 w h
                                 (car vw) (cadr vw)
                                 (nth 4 vw))
                (setq i (1+ i)))
              (princ (strcat "\n已把 " (itoa (length views))
                             " 个布局合并到 [" target "]"))
              ;; 删除源布局（先切到目标布局）
              (setvar "ctab" target)
              (foreach src srcs
                (@layout:del-layout src))
              (princ (strcat "\n合并完成: " target))
              target)))))

(defun @layout:merge-core (mode target srclist / m)
  "统一布局合并内核（F7）：mode \"view\"=主视口网格合并，\"copy\"=复制图纸内容。
mode 为 nil 时默认 \"view\"。成功返回目标布局名，失败返回 nil。
示例: (@layout:merge-core \"view\" \"合并布局\" '(\"布局1\" \"布局2\"))"
  "目标布局名 / nil"
  "示例: (@layout:merge-core \"copy\" \"布局1\" '(\"布局2\"))"
  (setq m (if (stringp mode) (strcase mode) "VIEW"))
  (cond
   ((or (= m "VIEW") (= m ""))
    (@layout:merge-view target srclist))
   ((= m "COPY")
    (@layout:merge-copy target srclist))
   (t
    (princ (strcat "\n错误: 未知合并方式 [" m "]"))
    nil)))

;; ===================== 兼容入口（旧契约，薄封装） =====================

(defun @layout:merge-selelected (/ layouts layoutnames layouts-sel target srcs)
  "合并选中的布局内容到选中的第一个布局中（兼容入口，委托 @layout:merge-core）。"
  (setq layouts (layout:vla-list)
        layoutnames (mapcar 'vla-get-name layouts)
        layouts-sel (reverse (ui:select-multi "请选择要合并的布局" layoutnames))
        target (car layouts-sel)
        srcs (cdr layouts-sel))
  (if target
      (@layout:merge-core "copy" target srcs)
      (progn (princ "\n未选择布局") nil)))

(defun @layout:merge (/ layoutnames target srcs)
  "合并布局内容到第一个布局中（兼容入口，委托 @layout:merge-core）。"
  (setq layoutnames (mapcar 'vla-get-name (layout:vla-list))
        target (car layoutnames)
        srcs (cdr layoutnames))
  (if target
      (progn
        (@layout:merge-core "copy" target srcs)
        (princ))
      (progn (princ "\n没有可合并的布局") nil)))

(defun @layout:merge-next (/ layoutnames layoutname1 layoutname2)
  "将当前布局后面相邻的第一个布局内容移到当前布局中（兼容入口）。"
  (@::prompt '("将当前布局后面相邻的第一个布局内容移到当前布局中。"))
  (setq layoutnames (member (getvar "ctab")
                            (mapcar 'vla-get-name (layout:vla-list))))
  (if (and layoutnames (setq layoutname2 (cadr layoutnames)))
      (progn
        (setq layoutname1 (car layoutnames))
        (@layout:merge-core "copy" layoutname1 (list layoutname2)))
      (princ))
  (princ))
