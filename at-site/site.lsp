;;; at-site/site.lsp — 施工道路 / 围挡 / 临建堆场

(defun at-site:--offset-pair (pts w / n i a b ang dx dy left right)
  "给折线生成左右偏移双线点表（逐顶点法线），返回 (left right)。"
  (setq n (length pts) i 0 left nil right nil)
  (while (< i n)
    (setq a (nth i pts)
          b (if (< i (1- n)) (nth (1+ i) pts) (nth (1- i) pts)))
    (setq ang (angle a b)
          dx (* (/ w 2.0) (sin ang))
          dy (* (/ w 2.0) (cos ang)))
    (setq left (cons (list (- (car a) dx) (+ (cadr a) dy)) left)
          right (cons (list (+ (car a) dx) (- (cadr a) dy)) right))
    (setq i (1+ i)))
  (list (reverse left) (reverse right)))

(defun at-site:ai-site-road (pts width opts / layer w l r lw center)
  "AI 入口：绘制施工道路（双线路缘 + 中心线）。
pts: 中心线点表（>=2）；width: 路宽(mm，默认 6000)；opts：layer（默认 SITE-ROAD）。
返回 ((\"left\" . ename) (\"right\" . ename) (\"center\" . ename))；失败 nil。"
  "alist 或 nil"
  "(at-site:ai-site-road '((0 0) (20000 0)) 6000 nil)"
  (if (or (null pts) (< (length pts) 2)) nil
      (progn
        (setq layer (at-site:--opt opts "layer" *at-site:layer-road*)
              w (if (and width (numberp width) (> width 0)) width 6000.0))
        (at-site:--ensure-layer layer 2)
        (at-site:--ensure-layer *at-site:layer-road-center* 8)
        (setq lw (at-site:--offset-pair pts w)
              l (car lw)
              r (cadr lw)
              center (at-site:--poly pts nil *at-site:layer-road-center*))
        (list (cons "left" (at-site:--poly l nil layer))
              (cons "right" (at-site:--poly r nil layer))
              (cons "center" center)))))

(defun at-site:ai-site-fence (pts opts / layer e len label pt)
  "AI 入口：绘制施工围挡折线（SITE-FENCE）+ 可选长度标注。
pts 点表；opts：layer、height-label（T 时标长度）。返回 ((\"fence\" . ename) [(\"label\" . ename)])。"
  "alist 或 nil"
  "(at-site:ai-site-fence '((0 0) (30000 0) (30000 20000)) nil)"
  (if (or (null pts) (< (length pts) 2)) nil
      (progn
        (setq layer (at-site:--opt opts "layer" *at-site:layer-fence*))
        (at-site:--ensure-layer layer 3)
        (setq e (at-site:--poly pts nil layer)
              len (at-site:--poly-len pts nil)
              label nil)
        (if (at-site:--opt opts "height-label" nil)
            (progn
              (setq pt (list (+ (/ (+ (car (car pts)) (car (car (reverse pts)))) 2.0))
                             (+ (/ (+ (cadr (car pts)) (cadr (car (reverse pts)))) 2.0) 500.0)
                             0.0))
              (setq label (at-site:--text pt 300 (strcat "围挡 L=" (rtos len 2 0) "mm") layer))))
        (if label
            (list (cons "fence" e) (cons "label" label))
            (list (cons "fence" e))))))

(defun at-site:ai-site-temp-area (pt w h kind opts / layer e label)
  "AI 入口：绘制临建/堆场/加工棚/办公区域矩形 + 名称文字。
pt 左下角点，w/h 尺寸(mm)，kind 名称，opts：layer（默认 SITE-TEMP）。
返回 ((\"area\" . ename) (\"label\" . ename))；失败 nil。"
  "alist 或 nil"
  "(at-site:ai-site-temp-area '(0 0 0) 6000 4000 \"堆场\" nil)"
  (if (or (null pt) (null w) (null h) (<= w 0) (<= h 0)) nil
      (progn
        (setq layer (at-site:--opt opts "layer" *at-site:layer-temp*))
        (at-site:--ensure-layer layer 4)
        (setq e (at-site:--poly (at-site:--rect-pts pt w h) T layer)
              label (at-site:--text (list (+ (car pt) (* w 0.5)) (+ (cadr pt) (* h 0.5)) 0.0)
                                    (max 200.0 (min 500.0 (* 0.1 (min w h))))
                                    (if kind (vl-princ-to-string kind) "临建") layer))
        (list (cons "area" e) (cons "label" label)))))
