;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-structure 型钢与钢筋 steel.lsp
;; 复现三领设计 SLdesign 的结构小工具：
;;   钢板重量 amkg / 钢构件截面特征 sl-xgjm / 插入型钢 xgcr /
;;   选筋表 sl-gjb / 改写n根m级钢筋 1-3 2-3 3-3 4-3
;; AI 入口：at-structure:ai-plate-weight / ai-steel-section /
;;          ai-steel-section-text / ai-steel-draw / ai-rebar-table / ai-rebar-set
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null string:to-list) (require 'string:*))
(if (null layer:make) (require 'layer:*))
(if (null pickset:to-list) (require 'pickset:*))

(@::define-config '@structure:steel-density 7.85 "钢材密度(g/cm3)，用于重量计算")
(@::define-config '@structure:steel-layer "STEEL" "型钢截面图层")
(@::define-config '@structure:rebar-layer "REBAR" "选筋表图层")

(@:add-menus
 '(("结构工具"
    ("钢板重量" "(at-structure:plate-weight)")
    ("型钢截面特征" "(at-structure:steel-section)")
    ("插入型钢截面" "(at-structure:steel-draw)")
    ("选筋表" "(at-structure:rebar-table)")
    ("改写钢筋" "(at-structure:rebar-set)"))))

;;; ---------------------------------------------------------------
;;; 通用
;;; ---------------------------------------------------------------

(defun at-structure:num-scale (/ s)
  "内部：绘图比例（1:100 -> 100.0）。"
  "Real"
  "(at-structure:num-scale)"
  (setq s (@::get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) (* 1.0 s) 1.0))

(defun at-structure:fmt (v d / s)
  "内部：格式化数值（d 位小数，去掉末尾 0）。"
  "字符串"
  "(at-structure:fmt 1234.567 2) => \"1234.57\""
  (setq s (rtos (* 1.0 v) 2 (if (numberp d) d 2)))
  (while (and (> (strlen s) 0) (= "0" (substr s (strlen s) 1))
              (vl-string-search "." s))
    (setq s (substr s 1 (1- (strlen s)))))
  (if (and (> (strlen s) 0) (= "." (substr s (strlen s) 1)))
      (setq s (substr s 1 (1- (strlen s)))))
  s)

(defun at-structure:ensure-lay (name color)
  "内部：确保图层存在，返回图层名。"
  "图层名"
  "(at-structure:ensure-lay \"STEEL\" 7)"
  (if (and name (stringp name) (/= name ""))
      (progn
        (if (null layer:make) (require 'layer:*))
        (if (null (tblsearch "layer" name)) (layer:make name color nil nil))
        name)
      (getvar "CLAYER")))

;;; ---------------------------------------------------------------
;;; 钢板重量
;;; ---------------------------------------------------------------

(defun at-structure:ai-plate-weight (thick width len num density)
  "AI 入口：钢板重量（kg），参数单位 mm。
  thick: 板厚；width: 板宽；len: 板长；num: 数量（nil 取 1）；
  density: 密度 g/cm3（nil 取配置 7.85）。
  返回值: Real（kg）。
  示例: (at-structure:ai-plate-weight 10 2000 6000 2 nil) => 1884.0"
  "Real 或 nil"
  "(at-structure:ai-plate-weight 10 2000 6000 1 nil)"
  (cond
    ((or (null thick) (null width) (null len))
     (princ "at-structure: 钢板重量 - 需要板厚/板宽/板长(mm)") nil)
    (t
     (if (null (numberp num)) (setq num 1))
     (if (or (null num) (<= num 0)) (setq num 1))
     (if (not (numberp density)) (setq density (@::get-config '@structure:steel-density)))
     (* 1.0 thick width len num density 0.000001))))

;;; ---------------------------------------------------------------
;;; 型钢截面
;;; ---------------------------------------------------------------

(defun at-structure:spec-kind (spec / s)
  "内部：解析截面类型（H/BOX/L/C/PL/PIPE/ROUND/CCOLD/ZCOLD），无法识别按 H 处理。"
  "字符串"
  "(at-structure:spec-kind \"HN400x200x8x13\") => \"H\""
  (setq s (strcase (if (eq 'str (type spec)) spec "")))
  (cond
    ((or (= 1 (at-structure:str-prefix-p s "H"))
         (= 1 (at-structure:str-prefix-p s "I"))) "H")
    ((= 1 (at-structure:str-prefix-p s "BOX")) "BOX")
    ((= 1 (at-structure:str-prefix-p s "口")) "BOX")
    ((= 1 (at-structure:str-prefix-p s "PIPE")) "PIPE")
    ((= 1 (at-structure:str-prefix-p s "Φ")) "PIPE")
    ((= 1 (at-structure:str-prefix-p s "CC")) "CCOLD")
    ((= 1 (at-structure:str-prefix-p s "ZZ")) "ZCOLD")
    ((= 1 (at-structure:str-prefix-p s "ROUND")) "ROUND")
    ((and (= 1 (at-structure:str-prefix-p s "D"))
          (at-structure:digits-p (substr s 2))) "ROUND")
    ((= 1 (at-structure:str-prefix-p s "PL")) "PL")
    ((= 1 (at-structure:str-prefix-p s "-")) "PL")
    ((= 1 (at-structure:str-prefix-p s "L")) "L")
    ((= 1 (at-structure:str-prefix-p s "C")) "C")
    (t "H")))
(defun at-structure:digits-p (str / i ch ok)
  "内部：字符串是否全为数字（可含小数点）。"
  "T 或 nil"
  "(at-structure:digits-p \"100\")"
  (setq ok (> (strlen str) 0) i 1)
  (while (and ok (<= i (strlen str)))
    (setq ch (substr str i 1))
    (if (null (vl-string-search ch "0123456789.")) (setq ok nil))
    (setq i (1+ i)))
  ok)

(defun at-structure:str-prefix-p (str pre)
  "内部：str 是否以 pre 开头，是返回 1。"
  "Int 或 nil"
  "(at-structure:str-prefix-p \"HN400\" \"H\") => 1"
  (if (and (eq 'str (type str)) (eq 'str (type pre))
           (>= (strlen str) (strlen pre))
           (= pre (substr str 1 (strlen pre))))
      1
      nil))

(defun at-structure:spec-nums (spec / s i ch parts cur res)
  "内部：从截面规格中取出数值表，如 \"HN400x200x8x13\" -> (400 200 8 13)。"
  "实数列表"
  "(at-structure:spec-nums \"HN400x200x8x13\") => (400.0 200.0 8.0 13.0)"
  (setq s (strcase (if (eq 'str (type spec)) spec ""))
        s (vl-string-translate "x*X" "xxx" s)
        parts (string:to-list s "x"))
  (setq res nil)
  (foreach p parts
    (setq cur "")
    (setq i 1)
    (while (<= i (strlen p))
      (setq ch (substr p i 1))
      (if (or (and (>= ch "0") (<= ch "9")) (= ch "."))
          (setq cur (strcat cur ch)))
      (setq i (1+ i)))
    (if (/= cur "") (setq res (append res (list (atof cur))))))
  res)

(defun at-structure:nth (n lst)
  "内部：安全 nth（部分 CAD 对 (nth n nil) 会报 consp 错误）。"
  "任意或 nil"
  "(at-structure:nth 0 nil) => nil"
  (if lst (nth n lst) nil))

(defun at-structure:rect-props (rects / a sx sy ax ay r w h x y ix0 iy0 ymax)
  "内部：由若干矩形 (x y w h) 求组合截面 (A xbar ybar Ix Iy ymax)。
  坐标系原点在截面左下角，单位为图面单位（mm）。"
  "列表 (A xbar ybar Ix Iy ymax)"
  "(at-structure:rect-props '((0 0 100 10)))"
  (setq a 0.0 sx 0.0 sy 0.0 ax 0.0 ay 0.0)
  (foreach r rects
    (setq x (car r) y (cadr r) w (caddr r) h (cadddr r))
    (setq a (+ a (* w h))
          sx (+ sx (* w h (+ x (/ w 2.0))))
          sy (+ sy (* w h (+ y (/ h 2.0))))))
  (if (< a 1e-12)
      nil
      (progn
        (setq ax (/ sx a) ay (/ sy a))
        (setq ix0 0.0 iy0 0.0 ymax 0.0)
        (foreach r rects
          (setq x (car r) y (cadr r) w (caddr r) h (cadddr r))
          (setq ix0 (+ ix0 (/ (* w h h h) 12.0)
                       (* w h (expt (- (+ y (/ h 2.0)) ay) 2))))
          (setq iy0 (+ iy0 (/ (* h w w w) 12.0)
                       (* w h (expt (- (+ x (/ w 2.0)) ax) 2))))
          (if (> (+ y h) ymax) (setq ymax (+ y h))))
        (list a ax ay ix0 iy0 ymax))))

(defun at-structure:norm-nums (kind nums / h b tw tf)
  "内部：把规格数值统一成 (h b tw tf)；角钢/矩形管/圆管等少写尺寸时自动补齐。"
  "实数列表"
  "(at-structure:norm-nums \"L\" '(100 10)) => (100 100 10 nil)"
  (setq h (at-structure:nth 0 nums)
        b (at-structure:nth 1 nums)
        tw (at-structure:nth 2 nums)
        tf (at-structure:nth 3 nums))
  (cond
    ((member kind '("L" "BOX"))
     (if (and (null tw) (not (eq kind "BOX"))) (setq tw b b h))
     (if (and (eq kind "BOX") (null tw)) (setq tw b b h))
     (if (null b) (setq b h))
     (list h b tw tf))
    ((= kind "C") (if (null tf) (setq tf tw)) (list h b tw tf))
    ((= kind "CCOLD") (list h b tf tw))
    ((= kind "ZCOLD") (list h b tf tw))
    ((= kind "PIPE") (list h b nil nil))
    ((= kind "ROUND") (list h nil nil nil))
    ((= kind "PL") (list h b nil nil))
    (t (list h b tw tf))))

(defun at-structure:section-rects (kind nums / h b tw tf c)
  "内部：按截面类型生成矩形组合 (x y w h)，无法解析返回 nil。
  说明：H/BOX/L/C/PL 与冷弯 C/Z（CCOLD/ZCOLD）用矩形组合；PIPE/ROUND 走解析式。"
  "矩形列表或 nil"
  "(at-structure:section-rects \"H\" '(400 200 8 13))"
  (setq nums (at-structure:norm-nums kind nums))
  (setq h (at-structure:nth 0 nums)
        b (at-structure:nth 1 nums)
        tw (at-structure:nth 2 nums)
        tf (at-structure:nth 3 nums))
  (cond
    ((= kind "H")
     (if (or (null h) (null b) (null tw) (null tf))
         nil
         (list (list 0.0 (- h tf) b tf)
               (list 0.0 0.0 b tf)
               (list (/ (- b tw) 2.0) tf tw (- h (* 2.0 tf))))))
    ((= kind "BOX")
     (if (or (null h) (null b) (null tw))
         nil
         (list (list 0.0 0.0 tw h)
               (list (- b tw) 0.0 tw h)
               (list tw 0.0 (- b (* 2.0 tw)) tw)
               (list tw (- h tw) (- b (* 2.0 tw)) tw))))
    ((= kind "L")
     (if (or (null h) (null b) (null tw))
         nil
         (list (list 0.0 0.0 tw h)
               (list tw 0.0 (- b tw) tw))))
    ((= kind "C")
     (progn
       (if (null tf) (setq tf tw))
       (if (or (null h) (null b) (null tw))
           nil
           (list (list 0.0 0.0 tw h)
                 (list tw 0.0 (- b tw) tf)
                 (list tw (- h tf) (- b tw) tf)))))
    ((= kind "CCOLD")
     ;; 冷弯内卷边槽钢：(h b c t)，c 为卷边长度
     (cond
       ((or (null h) (null b) (null tw) (null tf)) nil)
       (t
        (setq c tf)
        (list (list 0.0 0.0 tw h)
              (list tw 0.0 (- b tw) tw)
              (list tw (- h tw) (- b tw) tw)
              (list (- b tw) 0.0 tw c)
              (list (- b tw) (- h c) tw c)))))
    ((= kind "ZCOLD")
     (cond
       ((or (null h) (null b) (null tw) (null tf)) nil)
       (t
        (setq c tf)
        (list (list 0.0 0.0 tw h)
              (list tw 0.0 (- b tw) tw)
              (list (- 0.0 (- b tw)) (- h tw) (- b tw) tw)
              (list (- b tw) 0.0 tw c)
              (list (- 0.0 (- b tw)) (- h c) tw c)))))
    ((= kind "PL")
     (if (or (null h) (null b)) nil (list (list 0.0 0.0 h b))))
    (t nil)))

(defun at-structure:ai-steel-section (spec / kind nums rects props b res
                                      D tt di A I)
  "AI 入口：计算型钢/钢板/圆管截面特征，返回关联表（长度单位 mm）。
  spec: 截面规格字符串，支持：
        \"H400x200x8x13\"（H/工字钢 h b tw tf）
        \"BOX200x200x8\"（矩形管 h b t）
        \"L100x10\"（等边角钢 a t）/ \"L125x80x12\"（不等边角钢 B b t）
        \"C200x75x9\"（槽钢 h b tw tf）
        \"PIPE108x4\" 或 \"Φ108x4\"（圆管 D t）
        \"ROUND20\" 或 \"D20\"（圆钢 d）
        \"CC120x50x20x2.5\"（冷弯内卷边槽钢 h b c t）
        \"ZZ160x60x20x2.5\"（冷弯 Z 型钢 h b c t）
        \"PL10x300\"（板厚×板宽）
  返回值: ((\"kind\" . \"H\") (\"A\" . mm2) (\"Ix\" . mm4) (\"Iy\" . mm4)
           (\"Wx\" . mm3) (\"Wy\" . mm3) (\"ix\" . mm) (\"iy\" . mm)
           (\"g\" . kg/m) (\"xbar\" . mm) (\"ybar\" . mm) (\"h\" . mm))或 nil。
  示例: (at-structure:ai-steel-section \"H400x200x8x13\")"
  "关联表或 nil"
  "(at-structure:ai-steel-section \"HN400x200x8x13\")"
  (setq kind (at-structure:spec-kind spec))
  (setq nums (at-structure:spec-nums spec))
  (cond
    ((member kind '("PIPE" "ROUND"))
     (setq D (at-structure:nth 0 nums)
           tt (at-structure:nth 1 nums))
     (cond
       ((or (null D) (<= D 0.0))
        (princ "at-structure: 圆管/圆钢规格无法解析")
        nil)
       ((= kind "PIPE")
        (if (or (null tt) (<= tt 0.0) (>= (* 2.0 tt) D))
            (progn (princ "at-structure: 圆管壁厚无效") nil)
            (progn
              (setq di (- D (* 2.0 tt)))
              (setq A (/ (* pi (- (* D D) (* di di))) 4.0)
                    I (/ (* pi (- (* D D D D) (* di di di di))) 64.0))
              (list (cons "kind" kind)
                    (cons "A" A)
                    (cons "xbar" (/ D 2.0))
                    (cons "ybar" (/ D 2.0))
                    (cons "Ix" I) (cons "Iy" I)
                    (cons "h" D)
                    (cons "Wx" (/ (* 2.0 I) D))
                    (cons "Wy" (/ (* 2.0 I) D))
                    (cons "ix" (sqrt (/ I A)))
                    (cons "iy" (sqrt (/ I A)))
                    (cons "g" (* 0.00785 A))))))
       (t
        (setq A (/ (* pi D D) 4.0)
              I (/ (* pi D D D D) 64.0))
        (list (cons "kind" kind)
              (cons "A" A)
              (cons "xbar" (/ D 2.0))
              (cons "ybar" (/ D 2.0))
              (cons "Ix" I) (cons "Iy" I)
              (cons "h" D)
              (cons "Wx" (/ I (/ D 2.0)))
              (cons "Wy" (/ I (/ D 2.0)))
              (cons "ix" (sqrt (/ I A)))
              (cons "iy" (sqrt (/ I A)))
              (cons "g" (* 0.00785 A))))))
    (t
     (setq rects (at-structure:section-rects kind nums))
     (setq props (if rects (at-structure:rect-props rects)))
     (if (or (null rects) (null props))
         (progn
           (princ (strcat "at-structure: 截面规格无法解析 " spec
                          "（示例 H400x200x8x13 / L100x10 / C200x75x9 / "
                          "BOX200x200x8 / PIPE108x4 / PL10x300）"))
           nil)
         (progn
           (setq b (at-structure:nth 1 (at-structure:norm-nums kind nums)))
           (setq res (list
                      (cons "kind" kind)
                      (cons "A" (at-structure:nth 0 props))
                      (cons "xbar" (at-structure:nth 1 props))
                      (cons "ybar" (at-structure:nth 2 props))
                      (cons "Ix" (at-structure:nth 3 props))
                      (cons "Iy" (at-structure:nth 4 props))
                      (cons "h" (at-structure:nth 5 props))
                      (cons "Wx" (/ (at-structure:nth 3 props)
                                    (max (at-structure:nth 2 props)
                                         (- (at-structure:nth 5 props)
                                            (at-structure:nth 2 props)))))
                      (cons "Wy" (if (and (numberp b) (> b 0.0))
                                     (/ (at-structure:nth 4 props)
                                        (/ b 2.0))
                                     (at-structure:nth 4 props)))
                      (cons "ix" (sqrt (/ (at-structure:nth 3 props)
                                          (at-structure:nth 0 props))))
                      (cons "iy" (sqrt (/ (at-structure:nth 4 props)
                                          (at-structure:nth 0 props))))
                      (cons "g" (* 0.00785 (at-structure:nth 0 props)))))
           res)))))

(defun at-structure:ai-steel-section-text (spec pt h layer / d s2 rows y i e res
                                          lay)
  "AI 入口：在 pt 处竖向绘制型钢截面特征文字，返回文字图元列表。
  spec: 同 at-structure:ai-steel-section；pt: 文字左上角基准点；
  h: 字高（nil 取 2.5mmx比例）；layer: 图层（nil 用 STEEL 层）。
  示例: (at-structure:ai-steel-section-text \"H400x200x8x13\" '(0 0) 250 nil)"
  "ename 列表或 nil"
  "(at-structure:ai-steel-section-text \"H400x200x8x13\" (getpoint) 250 nil)"
  (setq d (at-structure:ai-steel-section spec))
  (if (null d)
      nil
      (progn
        (setq h (if (numberp h) h (* 2.5 (at-structure:num-scale)))
              lay (at-structure:ensure-lay
                   (if (and layer (/= layer "")) layer
                       (@::get-config '@structure:steel-layer)) 7)
              rows (list (strcat spec "  截面特征")
                         (strcat "A=" (at-structure:fmt (cdr (assoc "A" d)) 0)
                                 "mm2  g=" (at-structure:fmt
                                            (cdr (assoc "g" d)) 2) "kg/m")
                         (strcat "Ix=" (at-structure:fmt
                                        (cdr (assoc "Ix" d)) 0)
                                 "mm⁴  Wx=" (at-structure:fmt
                                             (cdr (assoc "Wx" d)) 0) "mm3")
                         (strcat "Iy=" (at-structure:fmt
                                        (cdr (assoc "Iy" d)) 0)
                                 "mm⁴  Wy=" (at-structure:fmt
                                             (cdr (assoc "Wy" d)) 0) "mm3")
                         (strcat "ix=" (at-structure:fmt
                                        (cdr (assoc "ix" d)) 1)
                                 "mm  iy=" (at-structure:fmt
                                            (cdr (assoc "iy" d)) 1) "mm"))
              y (cadr pt)
              i 0
              res nil)
        (foreach s2 rows
          (setq e (entity:make-text s2
                                    (list (car pt) (- y (* i 1.6 h)) 0.0)
                                    h 0 1.0 0 "LM"))
          (if e
              (progn
                (entity:putdxf e 8 lay)
                (setq res (cons e res))))
          (setq i (1+ i)))
        (reverse res))))

(defun at-structure:outline (kind nums / h b tw tf c pts)
  "内部：截面外轮廓点表（局部坐标，左下角为原点）；PIPE/ROUND 返回 nil（画圆）。"
  "点表"
  "(at-structure:outline \"H\" '(400 200 8 13))"
  (setq nums (at-structure:norm-nums kind nums))
  (setq h (at-structure:nth 0 nums)
        b (at-structure:nth 1 nums)
        tw (at-structure:nth 2 nums)
        tf (at-structure:nth 3 nums))
  (cond
    ((= kind "H")
     (if (or (null h) (null b) (null tw) (null tf)) nil
         (list (list 0.0 0.0) (list b 0.0) (list b tf)
               (list (+ (/ b 2.0) (/ tw 2.0)) tf)
               (list (+ (/ b 2.0) (/ tw 2.0)) (- h tf))
               (list b (- h tf)) (list b h) (list 0.0 h)
               (list 0.0 (- h tf))
               (list (- (/ b 2.0) (/ tw 2.0)) (- h tf))
               (list (- (/ b 2.0) (/ tw 2.0)) tf)
               (list 0.0 tf))))
    ((= kind "L")
     (if (or (null h) (null b) (null tw)) nil
         (list (list 0.0 0.0) (list b 0.0) (list b tw)
               (list tw tw) (list tw h) (list 0.0 h))))
    ((= kind "C")
     (if (or (null h) (null b) (null tw)) nil
         (progn
           (if (null tf) (setq tf tw))
           (list (list 0.0 0.0) (list b 0.0) (list b tf)
                 (list tw tf) (list tw (- h tf)) (list b (- h tf))
                 (list b h) (list 0.0 h)))))
    ((= kind "CCOLD")
     (cond
       ((or (null h) (null b) (null tw) (null tf)) nil)
       (t
        (setq c tf)
        (list (list 0.0 0.0) (list b 0.0) (list b c)
              (list (- b tw) c) (list (- b tw) (- h c))
              (list b (- h c)) (list b h) (list 0.0 h)))))
    ((= kind "ZCOLD")
     (cond
       ((or (null h) (null b) (null tw) (null tf)) nil)
       (t
        (setq c tf)
        (list (list (- 0.0 (- b tw)) h) (list 0.0 h) (list 0.0 (- h c))
              (list tw (- h c)) (list tw c) (list (- 0.0 (- b tw)) c)
              (list (- 0.0 (- b tw)) 0.0) (list tw 0.0)))))
    ((= kind "BOX")
     (if (or (null h) (null b) (null tw)) nil
         (list (list 0.0 0.0) (list b 0.0) (list b h) (list 0.0 h))))
    ((= kind "PL")
     (if (or (null h) (null b)) nil
         (list (list 0.0 0.0) (list h 0.0) (list h b) (list 0.0 b))))
    (t nil)))

(defun at-structure:place (pts pt ang / res c s)
  "内部：把局部点表旋转 ang 并平移到 pt。"
  "点表"
  "(at-structure:place '((0 0) (10 0)) '(100 100) 0.0)"
  (setq c (cos ang) s (sin ang))
  (mapcar (function
           (lambda (p)
             (list (+ (car pt) (- (* (car p) c) (* (cadr p) s)))
                   (+ (cadr pt) (+ (* (car p) s) (* (cadr p) c)))
                   0.0)))
          pts))

(defun at-structure:ai-steel-draw (spec pt ang layer
                                   / kind nums pts lay res inner b h tw D tt)
  "AI 入口：绘制型钢截面轮廓（H/C/L/BOX/PL/冷弯 C/Z/圆管/圆钢），返回图元列表。
  spec: 截面规格（同 ai-steel-section）；pt: 截面左下角点；
  ang: 旋转角（弧度，nil 取 0）；layer: 图层（nil 用 STEEL 层）。
  示例: (at-structure:ai-steel-draw \"C200x75x9\" '(0 0) 0.0 nil)"
  "ename 列表或 nil"
  "(at-structure:ai-steel-draw \"C200x75x9\" (getpoint) 0.0 nil)"
  (setq kind (at-structure:spec-kind spec))
  (setq nums (at-structure:spec-nums spec))
  (setq lay (at-structure:ensure-lay
             (if (and layer (/= layer "")) layer
                 (@::get-config '@structure:steel-layer)) 7)
        ang (if (numberp ang) ang 0.0)
        res nil)
  (cond
    ((= kind "ROUND")
     (setq D (at-structure:nth 0 nums))
     (if (and D (> D 0.0))
         (progn
           (setq res (list (entity:make-circle pt (/ D 2.0))))
           (foreach e res (entity:putdxf e 8 lay))
           res)
         nil))
    ((= kind "PIPE")
     (setq D (at-structure:nth 0 nums)
           tt (at-structure:nth 1 nums))
     (if (and D tt (> D (* 2.0 tt)))
         (progn
           (setq res (list (entity:make-circle pt (/ D 2.0))
                           (entity:make-circle pt (- (/ D 2.0) tt))))
           (foreach e res (entity:putdxf e 8 lay))
           res)
         nil))
    ((null (setq pts (at-structure:outline kind nums)))
     (princ "at-structure: 插入型钢 - 截面规格无法解析")
     nil)
    (t
     (setq res (cons (entity:make-lwpolyline
                      (at-structure:place pts pt ang) nil 0 1 0)
                     res))
     (if (= kind "BOX")
         (progn
           (setq b (at-structure:nth 1 nums)
                 h (at-structure:nth 0 nums)
                 tw (at-structure:nth 2 nums))
           (setq inner (list (list tw tw) (list (- b tw) tw)
                             (list (- b tw) (- h tw)) (list tw (- h tw))))
           (setq res (cons (entity:make-lwpolyline
                            (at-structure:place inner pt ang) nil 0 1 0)
                           res))))
     (setq res (vl-remove nil res))
     (foreach e res
       (entity:putdxf e 8 lay)
       (entity:putdxf e 62 256))
     res)))

(defun at-structure:rebar-area (n d)
  "内部：n 根直径 d(mm) 钢筋面积(mm2)。"
  "Real"
  "(at-structure:rebar-area 4 20) => 1256.64"
  (if (and (numberp n) (numberp d)) (* n pi 0.25 d d) 0.0))

(defun at-structure:ai-rebar-table (pt row-h col-w layer / dia counts i j
                                    lay x y e res h s rows cols)
  "AI 入口：绘制钢筋选筋表（直径 x 根数 -> 面积 mm2），返回图元列表。
  pt: 表格左上角点；row-h: 行高（nil 取 8mmx比例）；
  col-w: 列宽（nil 取 18mmx比例）；layer: 图层（nil 用 REBAR 层）。
  表头第一列是直径，第一行是根数 1~8。
  示例: (at-structure:ai-rebar-table '(0 0) nil nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-rebar-table (getpoint) nil nil nil)"
  (setq s (at-structure:num-scale)
        lay (at-structure:ensure-lay
             (if (and layer (/= layer "")) layer
                 (@::get-config '@structure:rebar-layer)) 7)
        row-h (if (and (numberp row-h) (> row-h 0.0)) row-h (* 8.0 s))
        col-w (if (and (numberp col-w) (> col-w 0.0)) col-w (* 18.0 s))
        h (* 2.5 s)
        dia '(6 8 10 12 14 16 18 20 22 25 28 32)
        counts '(1 2 3 4 5 6 7 8)
        res nil
        x (car pt)
        y (cadr pt))
  (setq rows (1+ (length dia))
        cols (1+ (length counts)))
  ;; 表格线
  (setq i 0)
  (while (<= i rows)
    (setq res (cons (entity:make-line (list x (- y (* i row-h)) 0.0)
                                      (list (+ x (* cols col-w))
                                            (- y (* i row-h)) 0.0))
                    res))
    (setq i (1+ i)))
  (setq j 0)
  (while (<= j cols)
    (setq res (cons (entity:make-line (list (+ x (* j col-w)) y 0.0)
                                      (list (+ x (* j col-w))
                                            (- y (* rows row-h)) 0.0))
                    res))
    (setq j (1+ j)))
  ;; 表头
  (setq res (cons (entity:make-text "直径/根数" (list (+ x (* 0.15 col-w))
                                                    (- y (* 0.5 row-h)) 0.0)
                                   h 0 1.0 0 "LM") res))
  (setq j 0)
  (foreach c counts
    (setq res (cons (entity:make-text (itoa c)
                                      (list (+ x (* (1+ j) col-w) (* 0.35 col-w))
                                            (- y (* 0.5 row-h)) 0.0)
                                      h 0 1.0 0 "LM") res))
    (setq j (1+ j)))
  ;; 直径 + 面积
  (setq i 0)
  (foreach d dia
    (setq res (cons (entity:make-text (itoa d)
                                      (list (+ x (* 0.25 col-w))
                                            (- y (* (1+ i) row-h) (* 0.5 row-h))
                                            0.0)
                                      h 0 1.0 0 "LM") res))
    (setq j 0)
    (foreach c counts
      (setq e (entity:make-text
               (at-structure:fmt (at-structure:rebar-area c d) 0)
               (list (+ x (* (1+ j) col-w) (* 0.08 col-w))
                     (- y (* (1+ i) row-h) (* 0.5 row-h)) 0.0)
               h 0 1.0 0 "LM"))
      (setq res (cons e res))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (setq res (vl-remove nil res))
  (foreach e res (entity:putdxf e 8 lay))
  res)

;;; ---------------------------------------------------------------
;;; 改写钢筋文字
;;; ---------------------------------------------------------------

(defun at-structure:grade-sym (grade)
  "内部：钢筋级别对应的符号（1~4 级 -> %%130~%%133）。"
  "字符串"
  "(at-structure:grade-sym 3) => \"%%132\""
  (cond ((= grade 1) "%%130")
        ((= grade 2) "%%131")
        ((= grade 3) "%%132")
        ((= grade 4) "%%133")
        (t "%%132")))

(defun at-structure:rebar-rest (str pos n)
  "内部：取 str 从 0 基位置 pos 起 n 个字符之后的剩余部分。"
  "字符串"
  "(at-structure:rebar-rest \"4%%13220\" 1 4) => \"20\""
  (if (>= (+ pos n) (strlen str))
      ""
      (substr str (+ pos n 1))))

(defun at-structure:rebar-rewrite (str count grade / sym pos best rest)
  "内部：把钢筋文字改写成 count 根 grade 级，保留直径与后缀。
  支持原文字含 %%130~%%133（级别符号）或 %%c（直径符号）。"
  "字符串"
  "(at-structure:rebar-rewrite \"4%%13220@200\" 2 3) => \"2%%13220@200\""
  (setq sym (at-structure:grade-sym grade))
  (setq best nil)
  (foreach s '("%%130" "%%131" "%%132" "%%133")
    (setq pos (vl-string-search s str))
    (if (and pos (or (null best) (< pos best))) (setq best pos)))
  (cond
    ((and best (> best 0))
     (strcat (itoa count) sym (at-structure:rebar-rest str best 5)))
    ((setq pos (vl-string-search "%%c" str))
     (strcat (itoa count) sym (at-structure:rebar-rest str pos 3)))
    (t (strcat (itoa count) sym))))

(defun at-structure:ai-rebar-set (ents count grade / res e str)
  "AI 入口：把选中文字改成 count 根 grade 级钢筋，返回修改个数。
  ents: 文字图元/选择集；count: 根数；grade: 级别 1~4（3 为三级钢）。
  说明: 保留原直径与 @ 间距；原文字无级别符号时按 \"根数+级别符号\" 生成。
  示例: (at-structure:ai-rebar-set (ssget) 2 3)"
  "Int"
  "(at-structure:ai-rebar-set (ssget) 2 3)"
  (cond
    ((or (null ents) (not (numberp count)) (not (numberp grade)))
     (princ "at-structure: 改写钢筋 - 需要文字、根数、级别") nil)
    (t
     (setq res 0)
     (foreach e (if (eq 'pickset (type ents)) (pickset:to-list ents) ents)
       (if (p:enamep e)
           (progn
             (setq str (entity:getdxf e 1))
             (if (and str (/= str ""))
                 (progn
                   (entity:putdxf e 1
                                  (at-structure:rebar-rewrite str
                                                              (fix count)
                                                              (fix grade)))
                   (setq res (1+ res)))))))
     res)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:plate-weight (/ t1 w l n)
  "交互入口：钢板重量（mm 输入，输出 kg）。"
  "Real 或 nil"
  "(at-structure:plate-weight)"
  (if (and (setq t1 (getdist "\n板厚(mm): "))
           (setq w (getdist "\n板宽(mm): "))
           (setq l (getdist "\n板长(mm): ")))
      (progn
        (setq n (getint "\n数量 <1>: "))
        (setq n (at-structure:ai-plate-weight t1 w l n nil))
        (if n
            (princ (strcat "\n重量 " (at-structure:fmt n 2) " kg")))
        n)))

(defun at-structure:steel-section (/ spec pt h)
  "交互入口：输入型钢规格，插入截面特征文字。"
  "ename 列表或 nil"
  "(at-structure:steel-section)"
  (if (and (setq spec (getstring T "\n截面规格(如 H400x200x8x13): "))
           (/= spec "")
           (setq pt (getpoint "\n文字插入点: ")))
      (progn
        (setq h (getdist pt "\n字高 <2.5mmx比例>: "))
        (at-structure:ai-steel-section-text spec pt h nil))))

(defun at-structure:steel-draw (/ spec pt ang)
  "交互入口：插入型钢截面轮廓。"
  "ename 列表或 nil"
  "(at-structure:steel-draw)"
  (if (and (setq spec (getstring T "\n截面规格(如 C200x75x9): "))
           (/= spec "")
           (setq pt (getpoint "\n插入点: "))
           (setq ang (getangle pt "\n旋转角 <0>: ")))
      (at-structure:ai-steel-draw spec pt ang nil)))

(defun at-structure:rebar-table (/ pt)
  "交互入口：绘制选筋表。"
  "ename 列表或 nil"
  "(at-structure:rebar-table)"
  (if (setq pt (getpoint "\n表格左上角点: "))
      (at-structure:ai-rebar-table pt nil nil nil)))

(defun at-structure:rebar-set (/ ents cnt grade)
  "交互入口：改写钢筋文字。"
  "Int 或 nil"
  "(at-structure:rebar-set)"
  (if (and (setq ents (ssget '((0 . "TEXT,MTEXT"))))
           (setq cnt (getint "\n根数: "))
           (setq grade (getint "\n级别 1~4 <3>: ")))
      (at-structure:ai-rebar-set ents cnt (if grade grade 3))))

(defun c:amkg () "命令入口：钢板重量。" (at-structure:plate-weight) (princ))
(defun c:slxgjm () "命令入口：型钢截面特征。" (at-structure:steel-section) (princ))
(defun c:xgcr () "命令入口：插入型钢截面。" (at-structure:steel-draw) (princ))
(defun c:slgjb () "命令入口：绘制选筋表。" (at-structure:rebar-table) (princ))
(defun c:1-3 () "命令入口：改写 1 根三级钢。" (at-structure:ai-rebar-set (ssget '((0 . "TEXT,MTEXT"))) 1 3) (princ))
(defun c:2-3 () "命令入口：改写 2 根三级钢。" (at-structure:ai-rebar-set (ssget '((0 . "TEXT,MTEXT"))) 2 3) (princ))
(defun c:3-3 () "命令入口：改写 3 根三级钢。" (at-structure:ai-rebar-set (ssget '((0 . "TEXT,MTEXT"))) 3 3) (princ))
(defun c:4-3 () "命令入口：改写 4 根三级钢。" (at-structure:ai-rebar-set (ssget '((0 . "TEXT,MTEXT"))) 4 3) (princ))

(princ)
