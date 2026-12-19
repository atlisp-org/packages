;;; ============================================================
;;; at-wire/wire-housing.lsp — 护套参数化建模（矩形护套 + 排/孔 + 标注）
;;; 依赖：wire.lsp（at-wire:trim / at-wire:parse-number / at-wire:alist-get-ci 等）
;;; 入口：at-wire:ai-housing-spec / at-wire:ai-housing-generate /
;;;       at-wire:ai-housing-block / at-wire:housing（交互）
;;; 说明：默认直接生成 LWPOLYLINE/TEXT 图元；opts 含 "block-name"/"块名" 时
;;;       创建块定义并插入。所有 AI 入口无交互、不弹模态框。
;;; ============================================================
(vl-load-com)

(@:define-config '@wire:housing-opts ""
                 "护套默认选项：每行 \"key=value\"（width/height/margin/col-gap/row-gap/layer/color/text-height/shape/lock-pos/hole-direction/block-name）；空=内置默认")
(@:define-config '@wire:housing-layer "0"
                 "矩形护套生成图元的默认图层（opts 的 layer/图层 可覆盖）")

;;; ---------------------------------------------------------------
;;; 选项与参数工具
;;; ---------------------------------------------------------------

(defun at-wire:repeat-list (val n / out i)
  "内部：把值 val 重复 n 次组成列表。"
  "列表"
  "(at-wire:repeat-list 2 3) => (2 2 2)"
  (setq out nil i 0)
  (while (< i n)
    (setq out (cons val out) i (1+ i)))
  (reverse out))

(defun at-wire:housing-index-list (n / out i)
  "内部：生成 1..n 整数列表。"
  "整数列表"
  "(at-wire:housing-index-list 3) => (1 2 3)"
  (setq out nil i 0)
  (while (< i n)
    (setq i (1+ i))
    (setq out (cons i out)))
  (reverse out))

(defun at-wire:housing-int (val / num)
  "内部：把正整数（数字或数字字符串）转成整数；非法返回 nil。"
  "整数或 nil"
  "(at-wire:housing-int \"3\") => 3"
  (cond
    ((null val) nil)
    ((numberp val)
     (if (and (> val 0) (equal val (fix val) 0.000001)) (fix val)))
    ((stringp val)
     (setq num (at-wire:parse-number val -1.0))
     (if (and (>= num 1.0) (equal num (fix num) 0.000001)) (fix num)))
    (t nil)))

(defun at-wire:housing-color (val / num)
  "内部：解析 ACI 颜色号（0..256），非法返回 7。"
  "整数"
  "(at-wire:housing-color \"1\") => 1"
  (cond
    ((null val) 7)
    ((numberp val)
     (if (and (>= val 0) (<= val 256)) (fix val) 7))
    ((stringp val)
     (setq num (at-wire:parse-number val -1.0))
     (if (and (>= num 0.0) (<= num 256.0)) (fix num) 7))
    (t 7)))

(defun at-wire:housing-config-opts (/ cfg out lines line parts)
  "内部：解析 @wire:housing-opts 配置为字符串键 alist。"
  "alist 或 nil"
  "(at-wire:housing-config-opts)"
  (setq cfg (@:get-config '@wire:housing-opts)
        out nil)
  (if (and (stringp cfg) (/= (at-wire:trim cfg) ""))
      (progn
        (setq cfg (vl-string-translate ";" "\n" cfg)
              lines (at-wire:str-split cfg "\n"))
        (foreach line lines
          (setq line (at-wire:trim line))
          (if (/= line "")
              (progn
                (setq parts (at-wire:str-split line "="))
                (if (= 2 (length parts))
                    (setq out (cons (cons (at-wire:trim (car parts))
                                          (at-wire:trim (cadr parts)))
                                    out))))))))
  (if out (reverse out) nil))

(defun at-wire:housing-alist-remove-ci (alist key / out p)
  "内部：移除 alist 中匹配 key 的项（大小写不敏感）。"
  "alist"
  "(at-wire:housing-alist-remove-ci '(("A" . 1)) \"a\")"
  (setq out nil)
  (foreach p alist
    (if (or (not (listp p)) (not (stringp (car p)))
            (/= (strcase (at-wire:trim (car p))) (strcase (at-wire:trim key))))
        (setq out (cons p out))))
  (reverse out))

(defun at-wire:housing-merge-opts (base over / out p)
  "内部：合并两个选项 alist（over 覆盖 base，大小写不敏感）。"
  "alist"
  "(at-wire:housing-merge-opts nil '(("width" . 10)))"
  (setq out base)
  (if (listp over)
      (foreach p over
        (if (and (listp p) (stringp (car p)))
            (progn
              (setq out (at-wire:housing-alist-remove-ci out (car p)))
              (setq out (cons p out))))))
  out)

(defun at-wire:housing-opt (opts keys default / hit p k)
  "内部：按 keys 顺序从 opts 取第一个存在的值（大小写不敏感）；缺省 default。"
  "任意值"
  "(at-wire:housing-opt '(("width" . 10)) '(\"W\" \"width\") 0) => 10"
  (setq hit nil)
  (if (listp opts)
      (foreach k keys
        (if (null hit)
            (foreach p opts
              (if (and (null hit) (listp p) (stringp (car p)) (stringp k)
                       (= (strcase (at-wire:trim (car p)))
                          (strcase (at-wire:trim k))))
                  (setq hit (cons T (cdr p))))))))
  (if hit (cdr hit) default))

(defun at-wire:housing-style (opts / layer cfg)
  "内部：取图层与颜色（列表 (图层 颜色)）。"
  "(字符串 整数)"
  "(at-wire:housing-style nil)"
  (setq layer (at-wire:housing-opt opts '("layer" "图层") "")
        cfg (at-wire:trim (@:get-config '@wire:housing-layer)))
  (if (= layer "") (setq layer (if (and (/= cfg "") (stringp cfg)) cfg "0")))
  (list layer
        (at-wire:housing-color (at-wire:housing-opt opts '("color" "颜色") nil))))

;;; ---------------------------------------------------------------
;;; 护套规格（纯逻辑）
;;; ---------------------------------------------------------------

(defun at-wire:ai-housing-spec (rows holes-per-row
                                / r per-row ok err n v rowidx cnt col idx
                                  positions hitem)
  "AI 调用入口：校验/计算矩形护套排数与每行孔数，无交互。
rows 为排数（正整数或数字字符串）；holes-per-row 为每行孔数（整数，或
每排孔数列表，支持混合型如 '(2 3 2)，列表长度需等于排数或为 1）。
返回字符串键 alist：
  ((\"ok\" . T/nil) (\"error\" . \"\") (\"rows\" . n) (\"holes\" . 总孔数)
   (\"per-row\" . (每排孔数...)) (\"positions\" . (孔位 alist 列表)))
孔位 alist：\"row\"（1-based 排）、\"col\"（1-based 列）、\"index\"（序号）、
\"label\"（如 \"R1C1\"）。
示例: (at-wire:ai-housing-spec 2 3) => 总孔数 6"
  "(alist)"
  "(at-wire:ai-housing-spec 2 3)"
  (setq r (at-wire:housing-int rows)
        per-row nil ok T err "")
  (cond
    ((null r)
     (setq ok nil err "排数无效：需为正整数"))
    (t
     (cond
       ((listp holes-per-row)
        (foreach v holes-per-row
          (setq n (at-wire:housing-int v))
          (if (null n)
              (if ok (setq ok nil err "每行孔数列表含非法项：需为正整数"))
            (setq per-row (append per-row (list n)))))
        (if ok
            (cond
              ((= (length per-row) r) nil)
              ((= (length per-row) 1)
               (setq per-row (at-wire:repeat-list (car per-row) r)))
              (t (setq ok nil err "每行孔数列表长度与排数不一致")))))
       (t
        (setq n (at-wire:housing-int holes-per-row))
        (if (null n)
            (setq ok nil err "每行孔数无效：需为正整数或正整数列表")
          (setq per-row (at-wire:repeat-list n r)))))
     (if (and ok (> r 200))
         (setq ok nil err "排数过大（>200）"))
     (if (and ok (> (apply '+ per-row) 5000))
         (setq ok nil err "孔数过多（>5000）"))))
  (setq positions nil)
  (if ok
      (progn
        (setq idx 0 rowidx 0)
        (foreach cnt per-row
          (setq rowidx (1+ rowidx))
          (setq col 0)
          (while (< col cnt)
            (setq col (1+ col) idx (1+ idx))
            (setq hitem (list (cons "row" rowidx)
                              (cons "col" col)
                              (cons "index" idx)
                              (cons "label" (strcat "R" (itoa rowidx)
                                                    "C" (itoa col)))))
            (setq positions (cons hitem positions))))
        (setq positions (reverse positions))))
  (list (cons "ok" (if ok T nil))
        (cons "error" err)
        (cons "rows" (if r r 0))
        (cons "holes" (if ok idx 0))
        (cons "per-row" per-row)
        (cons "positions" positions)))

;;; ---------------------------------------------------------------
;;; 图元 DXF 构造
;;; ---------------------------------------------------------------

(defun at-wire:entmake-safe (dxf / res)
  "内部：entmakex 创建图元（自动移除 nil 组码），失败返回 nil。"
  "ename 或 nil"
  "(at-wire:entmake-safe '((0 . \"LINE\") (10 0.0 0.0 0.0) (11 1.0 0.0 0.0)))"
  (setq res (vl-catch-all-apply 'entmakex (list (vl-remove nil dxf))))
  (if (or (vl-catch-all-error-p res) (null res)) nil res))

(defun at-wire:housing-rect-dxf (x1 y1 x2 y2 layer color)
  "内部：矩形 LWPOLYLINE 的 DXF 列表。"
  "DXF 列表"
  "(at-wire:housing-rect-dxf 0 0 10 5 \"0\" 7)"
  (list '(0 . "LWPOLYLINE")
        '(100 . "AcDbEntity")
        (cons 8 layer)
        (cons 62 color)
        '(100 . "AcDbPolyline")
        '(90 . 4)
        '(70 . 1)
        (cons 10 (list x1 y1 0.0))
        (cons 10 (list x2 y1 0.0))
        (cons 10 (list x2 y2 0.0))
        (cons 10 (list x1 y2 0.0))))

(defun at-wire:housing-circle-dxf (cx cy r layer color)
  "内部：圆孔的 DXF 列表。"
  "DXF 列表"
  "(at-wire:housing-circle-dxf 5 5 1 \"0\" 7)"
  (list '(0 . "CIRCLE")
        (cons 8 layer)
        (cons 62 color)
        (cons 10 (list cx cy 0.0))
        (cons 40 r)))

(defun at-wire:housing-text-dxf (x y h txt layer color center)
  "内部：单行 TEXT 的 DXF 列表；center 非空时以 (x y) 为中心对齐。"
  "DXF 列表"
  "(at-wire:housing-text-dxf 0 0 2.5 \"排数:1\" \"0\" 7 nil)"
  (if center
      (list '(0 . "TEXT")
            (cons 8 layer)
            (cons 62 color)
            (cons 10 (list x y 0.0))
            (cons 40 h)
            (cons 1 txt)
            '(7 . "Standard")
            '(72 . 1)
            '(73 . 2)
            (cons 11 (list x y 0.0)))
    (list '(0 . "TEXT")
          (cons 8 layer)
          (cons 62 color)
          (cons 10 (list x y 0.0))
          (cons 40 h)
          (cons 1 txt)
          '(7 . "Standard"))))

(defun at-wire:housing-lock-dxfs (side px py w h lw ld th layer color)
  "内部：生成锁紧标记（小矩形 + \"锁紧\" 文字）DXF 列表。"
  "DXF 列表或 nil"
  "(at-wire:housing-lock-dxfs \"TOP\" 0 0 20 10 4 2 2.5 \"0\" 7)"
  (setq side (strcase (at-wire:trim side)))
  (cond
    ((or (= side "") (= side "NONE") (= side "无") (= side "NIL")) nil)
    ((or (= side "TOP") (= side "顶部") (= side "上") (= side "上侧"))
     (list (at-wire:housing-rect-dxf (- (+ px (/ w 2.0)) (/ lw 2.0))
                                     (+ py h)
                                     (+ (+ px (/ w 2.0)) (/ lw 2.0))
                                     (+ (+ py h) ld)
                                     layer color)
           (at-wire:housing-text-dxf (+ px (/ w 2.0)) (+ (+ py h) ld (* th 0.7))
                                     th "锁紧" layer color T)))
    ((or (= side "BOTTOM") (= side "底部") (= side "下") (= side "下侧"))
     (list (at-wire:housing-rect-dxf (- (+ px (/ w 2.0)) (/ lw 2.0))
                                     (- py ld)
                                     (+ (+ px (/ w 2.0)) (/ lw 2.0))
                                     py layer color)
           (at-wire:housing-text-dxf (+ px (/ w 2.0)) (- (- py ld) (* th 0.7))
                                     th "锁紧" layer color T)))
    ((or (= side "LEFT") (= side "左侧") (= side "左"))
     (list (at-wire:housing-rect-dxf (- px ld) (- (+ py (/ h 2.0)) (/ lw 2.0))
                                     px (+ (+ py (/ h 2.0)) (/ lw 2.0))
                                     layer color)
           (at-wire:housing-text-dxf (- (- px ld) (* th 1.2)) (+ py (/ h 2.0))
                                     th "锁紧" layer color T)))
    ((or (= side "RIGHT") (= side "右侧") (= side "右"))
     (list (at-wire:housing-rect-dxf (+ px w) (- (+ py (/ h 2.0)) (/ lw 2.0))
                                     (+ (+ px w) ld) (+ (+ py (/ h 2.0)) (/ lw 2.0))
                                     layer color)
           (at-wire:housing-text-dxf (+ (+ px w) ld (* th 1.2)) (+ py (/ h 2.0))
                                     th "锁紧" layer color T)))
    (t nil)))

;;; ---------------------------------------------------------------
;;; 几何生成（返回 DXF 列表，便于图元/块两用）
;;; ---------------------------------------------------------------

(defun at-wire:housing-geometry (pt spec hole-w hole-h opts
                                 / ocfg o style layer color hw hh eff-h th
                                   shape margin colgap rowgap maxcols minner
                                   inner-h wopt hopt width height
                                   per-row rows total dir byrows bycols row-order
                                   out rowidx cnt inner-row-w x0 cy cx
                                   j k lblh colord side)
  "内部：按 pt/spec/hole-w/hole-h/opts 计算护套几何，返回 DXF 列表与尺寸。
返回 alist：ok/error/dxf/width/height/holes/rows。"
  "alist"
  "(at-wire:housing-geometry '(0 0 0) (at-wire:ai-housing-spec 1 2) 6 nil nil)"
  (setq ocfg (at-wire:housing-config-opts)
        o (at-wire:housing-merge-opts ocfg opts)
        style (at-wire:housing-style o)
        layer (car style)
        color (cadr style))
  (setq hw (cond
             ((null hole-w) 6.0)
             (t (at-wire:parse-number hole-w -1.0))))
  (setq hh (cond
             ((null hole-h) 0.0)
             (t (at-wire:parse-number hole-h -1.0))))
  (cond
    ((<= hw 0.0)
     (list (cons "ok" nil) (cons "error" "孔径/孔宽无效：需为正数") (cons "dxf" nil)))
    ((< hh 0.0)
     (list (cons "ok" nil) (cons "error" "孔高无效：不能为负数") (cons "dxf" nil)))
    (t
     (setq eff-h (if (> hh 0.0) hh hw))
     ;; 形状：circle / rect（未指定时 hh>0 且不等于 hw 视为方孔）
     (setq shape (at-wire:housing-opt o '("shape" "形状" "孔形") ""))
     (if (stringp shape) (setq shape (strcase (at-wire:trim shape))))
     (cond
       ((member shape '("CIRCLE" "圆" "圆孔" "ROUND"))
        (setq colord "circle"))
       ((member shape '("SQUARE" "RECT" "方" "方形" "方孔" "矩形"))
        (setq colord "rect"))
       ((and (> hh 0.0) (> (abs (- hh hw)) 0.000001))
        (setq colord "rect"))
       (t (setq colord "circle")))
     (setq th (at-wire:parse-number (at-wire:housing-opt o '("text-height" "textheight" "字高" "文字高度") 2.5) 2.5))
     (if (<= th 0.0) (setq th 2.5))
     ;; 边距/间距
     (setq margin (at-wire:parse-number (at-wire:housing-opt o '("margin" "边距") hw) hw))
     (if (<= margin 0.0) (setq margin hw))
     (setq colgap (at-wire:parse-number (at-wire:housing-opt o '("col-gap" "列间距" "孔间距" "hole-gap" "spacing" "间距") hw) hw))
     (if (< colgap 0.0) (setq colgap hw))
     (setq rowgap (at-wire:parse-number (at-wire:housing-opt o '("row-gap" "排间距" "spacing" "间距") eff-h) eff-h))
     (if (< rowgap 0.0) (setq rowgap eff-h))
     (setq per-row (cdr (assoc "per-row" spec))
           rows (cdr (assoc "rows" spec))
           total (cdr (assoc "holes" spec)))
     ;; 最大列数
     (setq maxcols 0)
     (foreach cnt per-row
       (if (> cnt maxcols) (setq maxcols cnt)))
     (setq minner (+ (* maxcols hw) (* (1- maxcols) colgap))
           inner-h (+ (* rows eff-h) (* (1- rows) rowgap)))
     ;; 外形尺寸（opts 给定时居中，不足则按所需尺寸）
     (setq wopt (at-wire:parse-number (at-wire:housing-opt o '("width" "宽" "总宽" "W") nil) 0.0))
     (if (and (> wopt 0.0) (>= wopt minner))
         (setq width wopt)
       (setq width (+ minner (* 2.0 margin))))
     (setq hopt (at-wire:parse-number (at-wire:housing-opt o '("height" "高" "总高" "H") nil) 0.0))
     (if (and (> hopt 0.0) (>= hopt inner-h))
         (setq height hopt)
       (setq height (+ inner-h (* 2.0 margin))))
     ;; 孔位方向：lr/rl/tb/bt（影响孔位序号）
     (setq dir (at-wire:housing-opt o '("hole-direction" "direction" "孔位方向" "孔方向" "numbering") "LR"))
     (if (stringp dir) (setq dir (strcase (at-wire:trim dir))) (setq dir "LR"))
     (setq byrows (if (or (vl-string-search "BT" dir) (vl-string-search "BOTTOM" dir)) T nil)
           bycols (if (or (vl-string-search "RL" dir) (vl-string-search "RIGHT" dir)) T nil))
     (setq out nil)
     ;; 外轮廓
     (setq out (cons (at-wire:housing-rect-dxf
                      (car pt) (cadr pt)
                      (+ (car pt) width) (+ (cadr pt) height)
                      layer color)
                     out))
     ;; 孔位与编号
     (setq k 0 rowidx 0)
     (foreach cnt per-row
       (setq rowidx (1+ rowidx))
       (setq inner-row-w (+ (* cnt hw) (* (1- cnt) colgap))
             x0 (+ (car pt) (/ (- width inner-row-w) 2.0))
             cy (+ (cadr pt)
                   (/ (- height inner-h) 2.0)
                   (* (- rows rowidx) (+ eff-h rowgap))
                   (/ eff-h 2.0)))
       (setq j 0)
       (while (< j cnt)
         (setq cx (+ x0 (* j (+ hw colgap)) (/ hw 2.0)))
         (if colord
             (if (= colord "circle")
                 (setq out (cons (at-wire:housing-circle-dxf cx cy (/ hw 2.0) layer color) out))
               (setq out (cons (at-wire:housing-rect-dxf
                                (- cx (/ hw 2.0)) (- cy (/ eff-h 2.0))
                                (+ cx (/ hw 2.0)) (+ cy (/ eff-h 2.0))
                                layer color)
                               out))))
         (setq j (1+ j))))
     ;; 孔位文字标注（按方向编号）
     (if (> th 0.0)
         (progn
           ;; 排标注
           (setq rowidx 0)
           (foreach cnt per-row
             (setq rowidx (1+ rowidx))
             (setq cy (+ (cadr pt)
                         (/ (- height inner-h) 2.0)
                         (* (- rows rowidx) (+ eff-h rowgap))
                         (/ eff-h 2.0)))
             (setq out (cons (at-wire:housing-text-dxf
                              (+ (car pt) width (* th 1.2)) cy th
                              (strcat "排" (itoa rowidx)) layer color T)
                             out)))
           ;; 总标注
           (setq out (cons (at-wire:housing-text-dxf
                            (car pt) (- (cadr pt) (* th 1.6)) th
                            (strcat "排数:" (itoa rows) " 孔数:" (itoa total))
                            layer color nil)
                           out))))
     ;; 锁紧位置
     (setq lblh (at-wire:min2 th (at-wire:min2 (* eff-h 0.45) (* hw 0.45))))
     (setq side (at-wire:housing-opt o '("lock-pos" "lock" "锁紧位置" "锁紧") "TOP"))
     (if (and (stringp side) (/= (at-wire:trim side) ""))
         (setq out (append (at-wire:housing-lock-dxfs
                            side (car pt) (cadr pt) width height
                            (at-wire:max2 2.0 (at-wire:min2 (/ width 5.0) (* hw 2.0)))
                            (at-wire:max2 1.0 (* eff-h 0.4))
                            th layer color)
                           out)))
     ;; 孔位编号文字（按方向编号）
     (if (and (> th 0.0) (> lblh 0.2))
         (progn
           (setq k 0)
           (setq row-order (at-wire:housing-index-list rows))
           (if byrows (setq row-order (reverse row-order)))
           (foreach rowidx row-order
             (setq cnt (nth (1- rowidx) per-row))
             (setq inner-row-w (+ (* cnt hw) (* (1- cnt) colgap))
                   x0 (+ (car pt) (/ (- width inner-row-w) 2.0))
                   cy (+ (cadr pt)
                         (/ (- height inner-h) 2.0)
                         (* (- rows rowidx) (+ eff-h rowgap))
                         (/ eff-h 2.0)))
             (setq j (if bycols (1- cnt) 0))
             (while (if bycols (>= j 0) (< j cnt))
               (setq cx (+ x0 (* j (+ hw colgap)) (/ hw 2.0))
                     k (1+ k))
               (setq out (cons (at-wire:housing-text-dxf
                                cx cy lblh (itoa k) layer color T)
                               out))
               (setq j (if bycols (1- j) (1+ j)))))))
     (list (cons "ok" T)
           (cons "error" "")
           (cons "dxf" (reverse out))
           (cons "width" width)
           (cons "height" height)
           (cons "holes" total)
           (cons "rows" rows)))))

;;; ---------------------------------------------------------------
;;; 图元 / 块 生成
;;; ---------------------------------------------------------------

(defun at-wire:ai-housing-generate (pt rows holes-per-row hole-w hole-h opts
                                     / spec geom dxf en enames block-name o)
  "AI 调用入口：在 pt 生成参数化矩形护套（外轮廓 + 排/孔 + 文字标注），无交互。
pt 左下角点；rows 排数；holes-per-row 每行孔数（整数或列表，如 2 或 '(2 3 2)）；
hole-w 孔径/孔宽；hole-h 孔高（0/nil = 圆孔/等于孔宽）。
opts 为可选字符串键 alist（可覆盖默认值）：
  \"width\"/\"宽\"、\"height\"/\"高\"、\"margin\"/\"边距\"、\"col-gap\"/\"列间距\"、
  \"row-gap\"/\"排间距\"、\"shape\"/\"形状\"（circle/rect）、
  \"layer\"/\"图层\"、\"color\"/\"颜色\"、\"text-height\"/\"字高\"、
  \"lock-pos\"/\"锁紧位置\"（top/bottom/left/right/none）、
  \"hole-direction\"/\"孔位方向\"（lr/rl/tb/bt）、\"block-name\"/\"块名\"。
返回创建的图元 ename 列表（块模式下为 INSERT 的列表），失败返回 nil 并 princ 原因。
示例: (at-wire:ai-housing-generate '(0 0 0) 2 3 6.0 0.0 nil)"
  "(ename 列表) 或 nil"
  "(at-wire:ai-housing-generate '(0 0 0) 2 3 6.0 nil nil)"
  (cond
    ((or (null pt) (not (listp pt)) (< (length pt) 2))
     (princ "\nat-wire: 护套插入点无效。")
     nil)
    (t
     (setq spec (at-wire:ai-housing-spec rows holes-per-row))
     (cond
       ((null (cdr (assoc "ok" spec)))
        (princ (strcat "\nat-wire: 护套参数无效: " (cdr (assoc "error" spec))))
        nil)
       (t
        (setq o (at-wire:housing-merge-opts (at-wire:housing-config-opts) opts)
              block-name (at-wire:housing-opt o '("block-name" "块名" "输出块名") ""))
        (if (and (stringp block-name) (/= (at-wire:trim block-name) ""))
            (at-wire:ai-housing-block pt rows holes-per-row hole-w hole-h opts)
          (progn
            (setq geom (at-wire:housing-geometry pt spec hole-w hole-h opts))
            (cond
              ((null (cdr (assoc "ok" geom)))
               (princ (strcat "\nat-wire: " (cdr (assoc "error" geom))))
               nil)
              (t
               (setq enames nil)
               (foreach dxf (cdr (assoc "dxf" geom))
                 (setq en (at-wire:entmake-safe dxf))
                 (if en (setq enames (cons en enames))))
               (if enames
                   (reverse enames)
                 (progn (princ "\nat-wire: 护套图元创建失败。") nil)))))))))))

(defun at-wire:ai-housing-block (pt rows holes-per-row hole-w hole-h opts
                                 / spec geom o block-name name n style layer color
                                   okblock dxf insert-en)
  "AI 调用入口：创建参数化矩形护套块定义并插入到 pt，无交互。
参数同 at-wire:ai-housing-generate；块名取 opts \"block-name\"/\"块名\"，
缺省 \"护套_参数化\"（重名时自动追加 _2/_3...）。
返回 INSERT ename 列表，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-housing-block '(0 0 0) 2 3 6.0 nil '((\"block-name\" . \"护套A\")))"
  "(ename 列表) 或 nil"
  "(at-wire:ai-housing-block '(0 0 0) 1 2 6.0 nil nil)"
  (cond
    ((or (null pt) (not (listp pt)) (< (length pt) 2))
     (princ "\nat-wire: 护套插入点无效。")
     nil)
    (t
     (setq spec (at-wire:ai-housing-spec rows holes-per-row))
     (cond
       ((null (cdr (assoc "ok" spec)))
        (princ (strcat "\nat-wire: 护套参数无效: " (cdr (assoc "error" spec))))
        nil)
       (t
        (setq o (at-wire:housing-merge-opts (at-wire:housing-config-opts) opts)
              geom (at-wire:housing-geometry '(0.0 0.0 0.0) spec hole-w hole-h opts))
        (cond
          ((null (cdr (assoc "ok" geom)))
           (princ (strcat "\nat-wire: " (cdr (assoc "error" geom))))
           nil)
          (t
           (setq block-name (at-wire:housing-opt o '("block-name" "块名" "输出块名") "护套_参数化"))
           (if (or (not (stringp block-name)) (= (at-wire:trim block-name) ""))
               (setq block-name "护套_参数化")
             (setq block-name (at-wire:trim block-name)))
           (setq name block-name n 1)
           (while (and (tblsearch "BLOCK" name) (< n 1000))
             (setq n (1+ n))
             (setq name (strcat block-name "_" (itoa n))))
           (if (tblsearch "BLOCK" name)
               (progn (princ "\nat-wire: 无法找到可用的块名。") nil)
             (progn
               (setq style (at-wire:housing-style o)
                     layer (car style)
                     color (cadr style))
               (setq okblock (entmake (list '(0 . "BLOCK")
                                            (cons 2 name)
                                            '(70 . 0)
                                            '(10 0.0 0.0 0.0))))
               (if (null okblock)
                   (progn (princ "\nat-wire: 块定义创建失败。") nil)
                 (progn
                   (foreach dxf (cdr (assoc "dxf" geom))
                     (entmake (vl-remove nil dxf)))
                   (entmake '((0 . "ENDBLK")))
                   (setq insert-en
                         (at-wire:entmake-safe
                          (list '(0 . "INSERT")
                                (cons 2 name)
                                (cons 8 layer)
                                (cons 62 color)
                                (cons 10 (list (car pt) (cadr pt) 0.0)))))
                   (if insert-en
                       (list insert-en)
                     (progn (princ "\nat-wire: 块插入失败。") nil)))))))))))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-wire:parse-int-list (str / toks out n)
  "内部：把逗号/空格分隔的整数串解析为整数列表。"
  "整数列表"
  "(at-wire:parse-int-list \"2,3\") => (2 3)"
  (setq toks (at-wire:split-tokens str)
        out nil)
  (foreach tg toks
    (setq n (at-wire:housing-int tg))
    (if n (setq out (append out (list n)))))
  out)

(defun at-wire:housing (/ pt rows holes-str hlist hole-w hole-h res)
  "交互入口：按提示输入排数/孔数/孔径/孔高，生成矩形护套。"
  "图元 ename 列表或 nil"
  "(at-wire:housing)"
  (setq pt (getpoint "\n护套左下角点: "))
  (if (null pt)
      nil
    (progn
      (setq rows (getint "\n排数 <1>: "))
      (if (null rows) (setq rows 1))
      (setq holes-str (getstring T "\n每行孔数（整数或逗号分隔列表，如 2 或 2,3,2）<2>: "))
      (if (or (null holes-str) (= (at-wire:trim holes-str) ""))
          (setq holes-str "2"))
      (setq hlist (at-wire:parse-int-list holes-str))
      (if (= (length hlist) 1)
          (setq hlist (car hlist)))
      (setq hole-w (getreal "\n孔径/孔宽 <6>: "))
      (if (or (null hole-w) (<= hole-w 0.0)) (setq hole-w 6.0))
      (setq hole-h (getreal "\n孔高（0=圆孔/等于孔宽）<0>: "))
      (if (null hole-h) (setq hole-h 0.0))
      (setq res (at-wire:ai-housing-generate pt rows hlist hole-w hole-h nil))
      (if res
          (princ (strcat "\n已生成护套图元 " (itoa (length res)) " 个。")))
      res)))
