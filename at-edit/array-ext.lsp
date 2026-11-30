;; array-ext.lsp — 参数化阵列 / 镜像移动 / 相同刷 / 粘贴成块 / 比例圆（SLdesign 复现）
(vl-load-com)

(defun at-edit:ai-array-param (ents rows cols dx dy
                               / lst r c new res vec)
  "AI 入口：按行列参数化阵列复制图元（不含原图元），返回新图元表。
rows/cols: 行列数（>=1）；dx/dy: 列/行间距。"
  "ename 表或 nil"
  "(at-edit:ai-array-param (pickset:to-list (ssget)) 3 4 1000 800)"
  (setq lst (at-edit:norm-ents ents))
  (if (or (null lst) (not (numberp rows)) (not (numberp cols))
          (< rows 1) (< cols 1))
      (progn (princ "\n参数无效：需要图元与行列数。") nil)
      (progn
        (setq dx (if (numberp dx) dx 0.0)
              dy (if (numberp dy) dy 0.0)
              r 0)
        (while (< r rows)
          (setq c 0)
          (while (< c cols)
            (if (not (and (= r 0) (= c 0)))
                (progn
                  (setq vec (list (* c dx) (* r dy) 0.0)
                        new (at-edit:clone-ents lst))
                  (at-edit:translate-ents new vec)
                  (setq res (append res new))))
            (setq c (1+ c)))
          (setq r (1+ r)))
        (if res
            (progn (princ (strcat "\n阵列完成，" (itoa (length res))
                                  " 个新图元。"))
                   res)
            nil))))

(defun at-edit:ai-mirror-move (ents mp1 mp2 base to
                               / new vec)
  "AI 入口：镜像并移动定位。返回镜像后的新图元表；base/to 非 nil 时按向量移动。"
  "ename 表或 nil"
  "(at-edit:ai-mirror-move (pickset:to-list (ssget)) '(0 0) '(0 10) '(0 0) '(1000 0))"
  (setq new (at-edit:ai-exmirror ents mp1 mp2 t))
  (if (and new base to)
      (progn
        (setq vec (list (- (car to) (car base))
                        (- (cadr to) (cadr base))
                        0.0))
        (at-edit:translate-ents new vec)
        new)
      new))

(defun at-edit:ai-match-props (src ents props
                               / lst pairs codes d res n)
  "AI 入口：把源图元特性刷到目标图元，返回处理数。
props: nil=layer/color/linetype/lineweight/ltscale；可含 height/rotation/width。"
  "整数"
  "(at-edit:ai-match-props (car (entsel)) (pickset:to-list (ssget)) nil)"
  (setq lst (at-edit:norm-ents ents)
        d (if src (entget src) nil))
  (if (or (null d) (null lst))
      (progn (princ "\n源图元或目标为空。") 0)
      (progn
        (setq codes (list (cons "layer" 8) (cons "color" 62)
                          (cons "linetype" 6) (cons "lineweight" 370)
                          (cons "ltscale" 48)))
        (if (member "height" props) (setq codes (append codes (list (cons "height" 40)))))
        (if (member "rotation" props) (setq codes (append codes (list (cons "rotation" 50)))))
        (if (member "width" props) (setq codes (append codes (list (cons "width" 41)))))
        (setq pairs nil)
        (foreach c codes
          (if (assoc (cdr c) d)
              (setq pairs (append pairs (list (cons (cdr c) (cdr (assoc (cdr c) d))))))))
        (setq n 0)
        (foreach e lst
          (foreach p pairs
            (entity:putdxf e (car p) (cdr p)))
          (setq n (1+ n)))
        (princ (strcat "\n特性刷完成，" (itoa n) " 个图元。"))
        n)))

(defun at-edit:ai-paste-block (ents pt name / lst clones ss e ins r)
  "AI 入口：把图元做成块并插入到 pt（保留原图元），返回块参照 ename。"
  "ename 或 nil"
  "(at-edit:ai-paste-block (pickset:to-list (ssget)) '(0 0) \"NEWBLK\")"
  (setq lst (at-edit:norm-ents ents))
  (if (or (null lst) (null pt) (null name) (= "" name))
      (progn (princ "\n图元/插入点/块名不完整。") nil)
      (progn
        (setq clones (at-edit:clone-ents lst))
        (if (null clones)
            (progn (princ "\n复制图元失败。") nil)
            (progn
              (setq ss (ssadd))
              (foreach e clones (ssadd e ss))
              (if (tblsearch "BLOCK" name)
                  (progn
                    (foreach e clones
                      (vl-catch-all-apply 'entdel (list e)))
                    (setq r (vl-catch-all-apply
                              (function
                               (lambda ()
                                 (command "_.-INSERT" name pt 1.0 1.0 0.0)))
                              nil)))
                  (progn
                    (setq r (vl-catch-all-apply
                              (function
                               (lambda ()
                                 (command "_.-BLOCK" name pt ss "")))
                              nil))
                    (if (vl-catch-all-error-p r)
                        (setq r nil)
                        (setq r (vl-catch-all-apply
                                  (function
                                   (lambda ()
                                     (command "_.-INSERT" name pt 1.0 1.0 0.0)))
                                  nil)))))
              (setq ins (if (vl-catch-all-error-p r) nil (entlast)))
              (if (and ins (= "INSERT" (at-edit:ent-type ins)))
                  (progn
                    (princ (strcat "\n已粘贴为块 " name "。"))
                    ins)
                  (progn (princ "\n粘贴成块失败。") nil)))))))

(defun at-edit:ai-scaled-circle (pt r layer / s rad e)
  "AI 入口：按绘图比例画圆（r 为图面/打印半径），返回 ename。
比例取 @::draw-scale，取不到按 1。"
  "ename 或 nil"
  "(at-edit:ai-scaled-circle '(0 0) 5.0 nil)"
  (if (or (null pt) (not (numberp r)) (<= r 0.0))
      (progn (princ "\n圆心或半径无效。") nil)
      (progn
        (setq s (vl-catch-all-apply '@:get-config (list '@::draw-scale)))
        (if (or (vl-catch-all-error-p s) (not (numberp s)) (<= s 0.0))
            (setq s 1.0))
        (setq rad (* r s)
              e (entity:make-circle (list (car pt) (cadr pt) 0.0) rad))
        (if e
            (progn
              (if (and (= 'str (type layer)) (/= layer ""))
                  (entity:putdxf e 8 layer))
              (princ (strcat "\n比例圆完成，半径 " (rtos rad 2 2) "。"))
              e)
            nil))))

(defun at-edit:array-param (/ ents rows cols dx dy)
  "交互入口：参数化矩形阵列。"
  "ename 表或 nil"
  "(at-edit:array-param)"
  (if (setq ents (ssget))
      (progn
        (setq rows (getint "\n行数 <3>: "))
        (setq cols (getint "\n列数 <3>: "))
        (setq dx (getreal "\n列间距 <1000>: "))
        (setq dy (getreal "\n行间距 <1000>: "))
        (at-edit:ai-array-param
          (pickset:to-list ents)
          (if (numberp rows) rows 3)
          (if (numberp cols) cols 3)
          (if (numberp dx) dx 1000.0)
          (if (numberp dy) dy 1000.0)))
      (progn (princ "\n未选择图元。") nil)))

(defun at-edit:mirror-move (/ ents p1 p2 base to)
  "交互入口：镜像并移动定位。"
  "ename 表或 nil"
  "(at-edit:mirror-move)"
  (if (and (setq ents (ssget))
           (setq p1 (getpoint "\n镜像轴第一点: "))
           (setq p2 (getpoint p1 "\n镜像轴第二点: ")))
      (progn
        (setq base (getpoint "\n基点（回车不移动）: "))
        (if base (setq to (getpoint base "\n目标点: ")))
        (at-edit:ai-mirror-move (pickset:to-list ents) p1 p2 base to))
      (progn (princ "\n参数不完整。") nil)))

(defun at-edit:match-props (/ src ents)
  "交互入口：相同刷（源图元特性刷到目标）。"
  "整数"
  "(at-edit:match-props)"
  (if (and (setq src (car (entsel "\n源图元: ")))
           (setq ents (ssget "\n目标图元: ")))
      (at-edit:ai-match-props src (pickset:to-list ents) nil)
      (progn (princ "\n未选择源/目标。") 0)))

(defun at-edit:paste-block (/ ents pt name)
  "交互入口：把选中图元做成块并插入到指定点。"
  "ename 或 nil"
  "(at-edit:paste-block)"
  (if (setq ents (ssget))
      (progn
        (setq pt (getpoint "\n块插入点: "))
        (setq name (getstring "\n块名: "))
        (if (and pt (/= name ""))
            (at-edit:ai-paste-block (pickset:to-list ents) pt name)
            (progn (princ "\n插入点或块名为空。") nil)))
      (progn (princ "\n未选择图元。") nil)))

(defun at-edit:scaled-circle (/ pt r layer res)
  "交互入口：按绘图比例画圆。"
  "ename 或 nil"
  "(at-edit:scaled-circle)"
  (if (setq pt (getpoint "\n圆心: "))
      (progn
        (setq r (getreal "\n打印半径 <5>: "))
        (setq layer (getstring "\n图层 <当前>: "))
        (if (= layer "") (setq layer nil))
        (setq res (at-edit:ai-scaled-circle
                    pt (if (numberp r) r 5.0) layer))
        res)
      (progn (princ "\n未取圆心。") nil)))

(defun c:arrayparam () "命令入口：参数化阵列。" (at-edit:array-param) (princ))
(defun c:mirrormove () "命令入口：镜像并移动定位。" (at-edit:mirror-move) (princ))
(defun c:matchprops () "命令入口：相同刷。" (at-edit:match-props) (princ))
(defun c:pasteblock () "命令入口：粘贴成块。" (at-edit:paste-block) (princ))
(defun c:scaledcircle () "命令入口：比例圆。" (at-edit:scaled-circle) (princ))
