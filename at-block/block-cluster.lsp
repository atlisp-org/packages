(defun @block:set-clustergap (/ gap)
  "设置分堆建块的分堆间隙值。"
  "数值或 nil"
  "(@block:set-clustergap)"
  (setq gap (getdist "\n输入适当的分堆间隙值:"))
  (if (and (numberp gap) (> gap 0))
      (setq @:cluster-gap gap)
      (princ "\n间隙值必须大于 0。")))

(defun @block:ai-block-cluster (ss gap / ents clusters i cluster%
                                   ss% pt0 blkname k base m res e bx)
  "AI 调用入口：按间隙将图元分堆，每堆建一个块并原位插入。
ss 可为选择集、图元名、图元名列表或 nil（当前空间全部图元）；
gap 为分堆间隙，缺省 1。"
  "新建块参照图元名列表，失败返回 nil"
  "(@block:ai-block-cluster (ssget) 1000)"
  (setq gap (if (and (numberp gap) (> gap 0))
                gap
                (if (and (numberp @:cluster-gap) (> @:cluster-gap 0))
                    @:cluster-gap
                    1)))
  (cond
   ((null ss)
    (setq ss (ssget "_X" (list '(0 . "~VIEWPORT")
                               (cons 410 (getvar "CTAB"))))))
   ((= 'ename (type ss))
    (setq ss (list ss))))
  (if (p:picksetp ss)
      (setq ss (pickset:to-list ss)))
  (if (and ss (setq clusters (pickset:cluster ss gap)))
      (progn
        ;; 预先计算每个所选图元的包围盒中心，仅按原始选择集分配图元，
        ;; 避免窗口选择把未选中的图元一起建块；无有效包围盒的图元跳过。
        (setq ents nil)
        (foreach e ss
          (setq bx (vl-catch-all-apply 'entity:getbox (list e 0)))
          (if (and bx (not (vl-catch-all-error-p bx))
                   (listp bx) (car bx) (cadr bx))
              (setq ents (cons (list e (point:mid (car bx) (cadr bx))) ents))))
        (setq ents (reverse ents))
        (setq i 0)
        (foreach cluster% clusters
          (setq ss% (ssadd))
          (foreach m ents
            (if (point:in-box (cadr m) (car cluster%) (cadr cluster%))
                (ssadd (car m) ss%)))
          (if (> (sslength ss%) 0)
              (progn
                (setq pt0 (point:centroid (pickset:getbox ss% 0.1)))
                (setq k 0
                      base (strcat "Autoblock" (itoa i) "-" (@::timestamp)))
                (while (tblsearch "BLOCK"
                                  (setq blkname
                                        (if (= k 0)
                                            base
                                            (strcat base "-" (itoa k)))))
                  (setq k (1+ k)))
                (command "_.-block" blkname pt0 ss% "")
                (if (setq m (block:insert blkname "" pt0 0 1))
                    (setq res (cons m res)))
                (setq i (1+ i)))))
        (reverse res))))

(defun @block:block-cluster (/ gap ss)
  "分堆建块：按间隙将选中对象分堆，每堆创建一个同名块并原位插入。"
  "块参照图元名列表或 nil"
  "(@block:block-cluster)"
  (@::prompt "分堆建块")
  (or (and (numberp @:cluster-gap) (> @:cluster-gap 0))
      (setq @:cluster-gap (getdist "\n输入适当的分堆间隙值:")))
  (setq gap (if (and (numberp @:cluster-gap) (> @:cluster-gap 0))
                @:cluster-gap
                1))
  (if (setq ss (ssget))
      (@block:ai-block-cluster ss gap)
      (princ "\n未选择对象。"))
  (princ))
