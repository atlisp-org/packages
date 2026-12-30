;;; ============================================================
;;; at-wrap/wrap.lsp — 包覆带绘制（边界/封口/纹理）与菜单/AI 入口
;;; 材料类型 kind: pvc / cloth / corrugated / closed-corrugated /
;;;                sponge / tube
;;; AI 入口：at-wrap:ai-strip / ai-draw（无交互，失败返回 nil 并 princ）
;;; 交互入口：at-wrap:cmd-draw / cmd-stats（菜单「线束包覆」）
;;; ============================================================
(vl-load-com)
(if (null entity:getdxf) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(@:define-config '@wrap:width 100.0
                 "默认包覆带宽度（绘图单位），两侧各偏移宽度的一半。")
(@:define-config '@wrap:layer ""
                 "包覆图层覆盖；空字符串=按材料类型使用默认图层(WRAP-*)。")
(@:define-config '@wrap:linetype ""
                 "包覆线型覆盖；空字符串=按材料类型默认线型。")
(@:define-config '@wrap:interval 0.0
                 "纹理/波节间距；0 或负数=自动（取包覆带宽度）。")
(@:define-config '@wrap:thickness 1.0
                 "材料厚度（图纸单位 mm），材料用量换算默认值。")
(@:define-config '@wrap:pitch 0.0
                 "缠绕节距（图纸单位 mm）；大于 0 时按螺旋缠绕折算带材长度，0=不折算。")
(@:define-config '@wrap:density 1.0
                 "材料密度（g/cm³），材料用量换算重量用。")
(@:define-config '@wrap:price 0.0
                 "材料单价；默认元/千克，可用 price-unit 指定元/米² 或元/米。")

(@:add-menus
 '(("线束包覆"
    ("PVC花缠" "(at-wrap:cmd-draw \"pvc\")")
    ("绒布花缠" "(at-wrap:cmd-draw \"cloth\")")
    ("波纹管" "(at-wrap:cmd-draw \"corrugated\")")
    ("闭口波纹管" "(at-wrap:cmd-draw \"closed-corrugated\")")
    ("海绵/袖套" "(at-wrap:cmd-draw \"sponge\")")
    ("通用管" "(at-wrap:cmd-draw \"tube\")")
    ("批量包覆" "(at-wrap:cmd-batch-draw nil)")
    ("包覆材料统计" "(at-wrap:cmd-stats)")
    ("材料用量换算" "(at-wrap:cmd-usage)"))))

;;; ---------------------------------------------------------------
;;; 配置 / 材料类型默认值
;;; ---------------------------------------------------------------

(defun at-wrap:cfg (key default / v)
  "内部：安全读取配置；配置缺失或失败时返回 default。"
  "配置值或默认值"
  "(at-wrap:cfg '@wrap:width 100.0)"
  (setq v (vl-catch-all-apply '@::get-config (list key)))
  (if (or (vl-catch-all-error-p v) (null v)) default v))

(defun at-wrap:normalize-kind (kind / k)
  "内部：规范材料类型名为小写标准名；未知返回 nil。
  支持 pvc / cloth / corrugated / closed-corrugated / sponge / tube。"
  "小写字符串或 nil"
  "(at-wrap:normalize-kind \"PVC\") => \"pvc\""
  (setq k (strcase (at-wrap:trim (if (stringp kind) kind ""))))
  (cond
    ((= k "PVC") "pvc")
    ((= k "CLOTH") "cloth")
    ((= k "CORRUGATED") "corrugated")
    ((= k "CLOSED-CORRUGATED") "closed-corrugated")
    ((= k "SPONGE") "sponge")
    ((= k "TUBE") "tube")
    (t nil)))

(defun at-wrap:kind-defaults (kind / k)
  "内部：返回材料类型的默认选项 alist（字符串键：layer/color/linetype/style）。"
  "选项 alist 或 nil"
  "(at-wrap:kind-defaults \"pvc\")"
  (setq k (strcase (at-wrap:trim (if (stringp kind) kind ""))))
  (cond
    ((= k "PVC")
     '(("layer" . "WRAP-PVC") ("color" . 1)
       ("linetype" . "Continuous") ("style" . "wrap")))
    ((= k "CLOTH")
     '(("layer" . "WRAP-CLOTH") ("color" . 6)
       ("linetype" . "Continuous") ("style" . "wrap")))
    ((= k "CORRUGATED")
     '(("layer" . "WRAP-CORR") ("color" . 4)
       ("linetype" . "DASHED") ("style" . "wrap")))
    ((= k "CLOSED-CORRUGATED")
     '(("layer" . "WRAP-CORR-CLOSED") ("color" . 4)
       ("linetype" . "Continuous") ("style" . "tube")))
    ((= k "SPONGE")
     '(("layer" . "WRAP-SPONGE") ("color" . 3)
       ("linetype" . "Continuous") ("style" . "wrap")))
    ((= k "TUBE")
     '(("layer" . "WRAP-TUBE") ("color" . 7)
       ("linetype" . "Continuous") ("style" . "tube")))
    (t nil)))

(defun at-wrap:resolve-width (width opts / w)
  "内部：解析包覆带宽度（参数 > opts \"width\" > 配置 @wrap:width > 100）。"
  "正实数"
  "(at-wrap:resolve-width nil '((\"width\" . 200.0))) => 200.0"
  (setq w (if (and (numberp width) (> width 0.0))
              (float width)
            (at-wrap:opt opts "width" nil)))
  (if (not (and (numberp w) (> w 0.0)))
      (setq w (at-wrap:cfg '@wrap:width 100.0)))
  (if (and (numberp w) (> w 0.0)) (float w) 100.0))

(defun at-wrap:resolve-interval (opts width / iv)
  "内部：解析纹理/波节间距（opts \"interval\" > 配置 @wrap:interval > 带宽）。"
  "正实数"
  "(at-wrap:resolve-interval '((\"interval\" . 50.0)) 100.0) => 50.0"
  (setq iv (at-wrap:opt opts "interval" nil))
  (if (not (and (numberp iv) (> iv 0.0)))
      (setq iv (at-wrap:cfg '@wrap:interval 0.0)))
  (if (not (and (numberp iv) (> iv 0.0)))
      (setq iv (max 1e-6 (float width))))
  (float iv))

;;; ---------------------------------------------------------------
;;; 图元创建 / xdata 标记
;;; ---------------------------------------------------------------

(defun at-wrap:ensure-layer (name color / res)
  "内部：图层不存在时创建；成功返回图层名，失败/空名返回 nil。"
  "字符串或 nil"
  "(at-wrap:ensure-layer \"WRAP-PVC\" 1)"
  (if (and (stringp name) (/= (at-wrap:trim name) ""))
      (progn
        (if (null (tblsearch "layer" name))
            (progn
              (if (null layer:make) (require 'layer:*))
              (if layer:make
                  (setq res (vl-catch-all-apply
                             'layer:make
                             (list name (if (numberp color) color 7)
                                   "Continuous" nil))))))
        (if (tblsearch "layer" name) name nil))
    nil))

(defun at-wrap:common (opts / layer color lt)
  "内部：从选项解析并准备通用图元属性，返回 (图层 颜色 线型)。"
  "(列表)"
  "(at-wrap:common '((\"layer\" . \"WRAP-PVC\")))"
  (setq layer (at-wrap:opt opts "layer" (at-wrap:cfg '@wrap:layer ""))
        color (at-wrap:opt opts "color" nil)
        lt (at-wrap:opt opts "linetype" (at-wrap:cfg '@wrap:linetype "")))
  (if (stringp layer)
      (setq layer (at-wrap:trim layer)))
  (if (and (stringp layer) (= layer "")) (setq layer nil))
  (if (stringp lt)
      (setq lt (at-wrap:trim lt)))
  (if (and (stringp lt) (= lt "")) (setq lt nil))
  (if (not (numberp color)) (setq color nil))
  (if layer
      (setq layer (at-wrap:ensure-layer layer color)))
  (if (and (stringp lt) (not (tblsearch "ltype" lt)))
      (setq lt nil))
  (list layer color lt))

(defun at-wrap:make-line (p1 p2 layer color lt / dxf res)
  "内部：entmakex 创建直线，成功返回 ename，失败 nil。"
  "ename 或 nil"
  "(at-wrap:make-line '(0 0 0) '(10 0 0) nil nil nil)"
  (setq dxf (append
             (list '(0 . "LINE") '(100 . "AcDbEntity"))
             (if (and (stringp layer) (tblsearch "layer" layer))
                 (list (cons 8 layer)))
             (if (numberp color) (list (cons 62 color)))
             (if (and (stringp lt) (tblsearch "ltype" lt))
                 (list (cons 6 lt)))
             (list '(100 . "AcDbLine")
                   (cons 10 (at-wrap:pt3 p1))
                   (cons 11 (at-wrap:pt3 p2)))))
  (setq res (vl-catch-all-apply 'entmakex (list (vl-remove nil dxf))))
  (if (and res (not (vl-catch-all-error-p res))) res nil))

(defun at-wrap:make-lwpoly (pts layer color lt closed
                            / dxf res)
  "内部：entmakex 创建 LWPOLYLINE，成功返回 ename，失败 nil。"
  "ename 或 nil"
  "(at-wrap:make-lwpoly '((0 0 0) (10 0 0)) nil nil nil nil)"
  (if (or (null pts) (< (length pts) 2))
      nil
    (progn
      (setq dxf (append
                 (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity"))
                 (if (and (stringp layer) (tblsearch "layer" layer))
                     (list (cons 8 layer)))
                 (if (numberp color) (list (cons 62 color)))
                 (if (and (stringp lt) (tblsearch "ltype" lt))
                     (list (cons 6 lt)))
                 (list '(100 . "AcDbPolyline")
                       (cons 90 (length pts))
                       (cons 70 (if closed 1 0)))
                 (mapcar '(lambda (p)
                            (list 10 (car p) (cadr p)))
                         pts)))
      (setq res (vl-catch-all-apply 'entmakex (list (vl-remove nil dxf))))
      (if (and res (not (vl-catch-all-error-p res))) res nil))))

(defun at-wrap:ensure-app (/ res)
  "内部：确保 xdata 应用名 AT-WRAP 已注册。"
  "T 或 nil"
  "(at-wrap:ensure-app)"
  (if (tblsearch "appid" "AT-WRAP")
      T
    (progn
      (setq res (vl-catch-all-apply
                 'entmake (list (list '(0 . "REGAPP")
                                      '(2 . "AT-WRAP")))))
      (if (vl-catch-all-error-p res) nil T))))

(defun at-wrap:tag-kind (ent kind / ed xd res)
  "内部：给图元写入 AT-WRAP xdata 材料类型（失败忽略，返回 ent）。"
  "ename"
  "(at-wrap:tag-kind ent \"pvc\")"
  (if (and ent (stringp kind) (/= kind ""))
      (progn
        (if (at-wrap:ensure-app)
            (progn
              (setq ed (entget ent))
              (if ed
                  (progn
                    (setq xd (list -3 (list "AT-WRAP"
                                            (cons 1000 kind))))
                    (setq res (vl-catch-all-apply
                               'entmod (list (append ed (list xd)))))
                    (if (vl-catch-all-error-p res) nil T))
                nil)))
        ent)
    ent))

(defun at-wrap:tag-all (ents kind / res)
  "内部：给一组图元写入材料类型标记，返回 ename 表。"
  "ename 表或 nil"
  "(at-wrap:tag-all ents \"pvc\")"
  (setq res nil)
  (foreach e ents
    (if e (setq res (cons (at-wrap:tag-kind e kind) res))))
  (if res (reverse res) nil))

;;; ---------------------------------------------------------------
;;; 绘制范围 / 纹理 / 包覆带
;;; ---------------------------------------------------------------

(defun at-wrap:range (ent opts / e len s en sub)
  "内部：解析绘制范围，返回 (ename 总长 起始距离 结束距离 闭合标志) 或 nil。
   显式指定 start/end 时按开放子段处理（闭合标志 nil）。"
  "列表或 nil"
  "(at-wrap:range (car (entsel)) nil)"
  (setq e (at-wrap:to-ename ent))
  (if (or (null e) (not (at-wrap:curve-p e)))
      nil
    (progn
      (setq len (at-wrap:curve-length e))
      (if (or (null len) (<= len 0.0))
          nil
        (progn
          (setq s (at-wrap:opt opts "start" nil)
                en (at-wrap:opt opts "end" nil)
                sub (if (or (numberp s) (numberp en)) T nil))
          (if sub
              (setq s (if (numberp s)
                          (max 0.0 (min (float s) len))
                        0.0)
                    en (if (numberp en)
                           (max 0.0 (min (float en) len))
                         len))
            (setq s 0.0 en len))
          (if (<= en s)
              nil
            (list e len s en (if sub nil (at-wrap:closed-p e)))))))))

(defun at-wrap:texture-lines (ent opts width mode
                              / rg e len s en loop side interval
                                slant d d2 cnt half typ offA offB
                                layer color lt res loc p1 p2)
  "内部：沿带内生成纹理线；mode 为 \"cross\"/\"zigzag\"/\"diag\"。"
  "ename 表或 nil"
  "(at-wrap:texture-lines ent nil 100.0 \"cross\")"
  (setq rg (at-wrap:range ent opts))
  (if (or (null rg) (not (stringp mode)))
      nil
    (progn
      (setq e (nth 0 rg)
            len (nth 1 rg)
            s (nth 2 rg)
            en (nth 3 rg)
            loop (nth 4 rg)
            side (strcase (at-wrap:trim
                           (if (stringp (at-wrap:opt opts "side" nil))
                               (at-wrap:opt opts "side" "both")
                             "both")))
            interval (at-wrap:resolve-interval opts width)
            half (/ (float width) 2.0)
            typ (at-wrap:dxftype e)
            mode (strcase mode))
      (if (not (member side '("LEFT" "RIGHT")))
          (setq side "BOTH"))
      (setq offA (if (= side "BOTH") half 0.0)
            offB (if (= side "LEFT") half (- half)))
      (setq loc (at-wrap:common opts)
            layer (nth 0 loc)
            color (nth 1 loc)
            lt (nth 2 loc))
      (setq slant (if (or (= mode "ZIGZAG") (= mode "DIAG"))
                      (* interval 0.5)
                    0.0))
      (setq d (+ s interval)
            cnt 0
            res nil)
      (while (and (< cnt 2000) (< d en))
        (setq p1 nil p2 nil)
        (cond
          ((= mode "CROSS")
           (setq p1 (at-wrap:side-point e d len typ offA)
                 p2 (at-wrap:side-point e d len typ offB)))
          ((= mode "DIAG")
           (setq d2 (+ d slant))
           (if (<= d2 en)
               (setq p1 (at-wrap:side-point e d len typ offB)
                     p2 (at-wrap:side-point e d2 len typ offA))))
          ((= mode "ZIGZAG")
           (setq d2 (+ d slant))
           (if (<= d2 en)
               (if (= 0 (rem cnt 2))
                   (setq p1 (at-wrap:side-point e d len typ offA)
                         p2 (at-wrap:side-point e d2 len typ offB))
                 (setq p1 (at-wrap:side-point e d len typ offB)
                       p2 (at-wrap:side-point e d2 len typ offA))))))
        (if (and p1 p2)
            (progn
              (setq p1 (at-wrap:make-line p1 p2 layer color lt))
              (if p1 (setq res (cons p1 res)))))
        (setq d (+ d interval)
              cnt (1+ cnt)))
      (if res (reverse res) nil))))

(defun at-wrap:ripple-points (p1 p2 dir amp segs cycles
                               / n i f base ang off p res)
  "内部：生成一个波纹节的蛇形点表（纯逻辑，跨带方向 p1→p2，沿切向 dir 起伏）。
  p1/p2: 波纹节两端三维点（带两侧边界点）；dir: 单位切向量；
  amp: 波动幅值（沿切向）；segs: 分段数（>=2）；cycles: 波动周期数。
  返回: 点表（segs+1 个三维点），参数无效返回 nil。
  示例: (at-wrap:ripple-points '(0 -10 0) '(0 10 0) '(1 0 0) 2.0 8 2)"
  "点表或 nil"
  "(at-wrap:ripple-points '(0 -10 0) '(0 10 0) '(1 0 0) 2.0 8 2)"
  (if (or (null p1) (null p2) (null dir)
          (not (numberp amp)) (<= amp 0.0)
          (not (numberp segs)) (/= segs (fix segs)) (< segs 2)
          (not (numberp cycles)) (<= cycles 0.0))
      nil
    (progn
      (setq n (fix segs)
            i 0
            res nil)
      (while (<= i n)
        (setq f (/ (float i) (float n))
              base (at-wrap:lerp p1 p2 f)
              ang (* 2.0 pi cycles f)
              off (* amp (sin ang)))
        (setq p (list (+ (car base) (* (car dir) off))
                      (+ (cadr base) (* (cadr dir) off))
                      (+ (caddr base) (* (caddr dir) off))))
        (setq res (cons p res)
              i (1+ i)))
      (reverse res))))

(defun at-wrap:ripple-lines (ent opts width
                             / rg e len s en loop side interval half typ
                               loc layer color lt amp segs cycles
                               offA offB d cnt res p1 p2 tx pts pl)
  "内部：沿带内按节距生成波纹节（蛇形短线 LWPOLYLINE，替代直线横线）。
  ent: 曲线；opts: 选项 alist（同 ai-strip，可含 interval/side）；
  width: 包覆带宽度。
  返回: 新建波纹节 ename 表（最多 2000 条）或 nil。
  示例: (at-wrap:ripple-lines (car (entsel)) nil 100.0)"
  "ename 表或 nil"
  "(at-wrap:ripple-lines (car (entsel)) nil 100.0)"
  (setq rg (at-wrap:range ent opts))
  (if (or (null rg) (not (numberp width)) (<= width 0.0))
      nil
    (progn
      (setq e (nth 0 rg)
            len (nth 1 rg)
            s (nth 2 rg)
            en (nth 3 rg)
            loop (nth 4 rg)
            side (strcase (at-wrap:trim
                           (if (stringp (at-wrap:opt opts "side" nil))
                               (at-wrap:opt opts "side" "both")
                             "both")))
            interval (at-wrap:resolve-interval opts width)
            half (/ (float width) 2.0)
            typ (at-wrap:dxftype e))
      (if (not (member side '("LEFT" "RIGHT")))
          (setq side "BOTH"))
      (setq offA (if (= side "BOTH") half 0.0)
            offB (if (= side "LEFT") half (- half)))
      (setq loc (at-wrap:common opts)
            layer (nth 0 loc)
            color (nth 1 loc)
            lt (nth 2 loc))
      (setq amp (min (* width 0.08) (* interval 0.25))
            segs 8
            cycles 2.0)
      (if (<= amp 1e-6) (setq amp (* width 0.05)))
      (setq d (+ s interval)
            cnt 0
            res nil)
      (while (and (< cnt 2000) (< d en))
        (setq p1 (at-wrap:side-point e d len typ offA)
              p2 (at-wrap:side-point e d len typ offB))
        (if (and p1 p2)
            (progn
              (setq tx (at-wrap:tangent-at e d len typ)
                    pts (at-wrap:ripple-points p1 p2 tx amp segs cycles))
              (if pts
                  (progn
                    (setq pl (at-wrap:make-lwpoly
                              pts layer color lt nil))
                    (if pl (setq res (cons pl res)))))))
        (setq d (+ d interval)
              cnt (1+ cnt)))
      (if res (reverse res) nil))))

(defun at-wrap:ai-strip (ent width opts
                         / e w opts2 rg len s en loop side style
                           half step pts left right loc layer color
                           lt res ent-list cap1 cap2)
  "AI 调用入口：沿曲线绘制包覆带（双线边界 LWPOLYLINE + 两端封口线），无交互。
  ent: 曲线 ename / VLA（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE/HELIX）；
  width: 包覆带宽度（nil/<=0 时取 opts \"width\" 或配置 @wrap:width）；
  opts: 字符串键 alist，可含
        (\"layer\" . 层) (\"color\" . 整型颜色) (\"linetype\" . 线型)
        (\"side\" . \"both\"/\"left\"/\"right\")
        (\"start\" . 起始距离) (\"end\" . 结束距离)
        (\"style\" . \"wrap\"/\"tube\"/\"spiral\")
        (\"interval\" . 纹理间距) (\"width\" . 宽度)
  说明: side=both 时生成左右两条边界多段线与两端封口线；
        side=left/right 只生成单侧边界；闭合曲线生成闭合边界无误封口；
        style=tube 额外生成中线；style=spiral 额外生成斜向缠绕线。
  返回: 新建图元 ename 表（边界+封口+中线等）；失败返回 nil 并 princ。
  示例: (at-wrap:ai-strip (car (entsel)) 100.0
            '((\"layer\" . \"WRAP-PVC\") (\"side\" . \"both\")))"
  "ename 表或 nil"
  "(at-wrap:ai-strip (car (entsel)) 100.0 '((\"side\" . \"both\")))"
  (setq opts2 (if (listp opts) opts nil)
        e (at-wrap:to-ename ent))
  (cond
    ((or (null e) (not (at-wrap:curve-p e)))
     (princ "\nat-wrap:ai-strip: 需要曲线图元(支持 LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE/HELIX)")
     nil)
    (t
     (setq w (at-wrap:resolve-width width opts2)
           rg (at-wrap:range e opts2))
     (if (or (null rg) (<= w 0.0))
         (progn
           (princ "\nat-wrap:ai-strip: 曲线或范围无效")
           nil)
       (progn
         (setq len (nth 1 rg)
               s (nth 2 rg)
               en (nth 3 rg)
               loop (nth 4 rg)
               side (strcase (at-wrap:trim
                              (if (stringp (at-wrap:opt opts2 "side" nil))
                                  (at-wrap:opt opts2 "side" "both")
                                "both")))
               style (strcase (at-wrap:trim
                               (if (stringp (at-wrap:opt opts2 "style" nil))
                                   (at-wrap:opt opts2 "style" "wrap")
                                 "wrap")))
               half (/ w 2.0)
               step (max 0.01 (/ (- en s) 64.0))
               pts (if loop
                       (at-wrap:curve-points e step)
                     (at-wrap:sub-curve-points e s en step)))
         (if (or (null pts) (< (length pts) 2))
             (progn
               (princ "\nat-wrap:ai-strip: 无法采样曲线")
               nil)
           (progn
             (setq left (at-wrap:offset-one-side pts half loop)
                   right (at-wrap:offset-one-side pts (- half) loop)
                   loc (at-wrap:common opts2)
                   layer (nth 0 loc)
                   color (nth 1 loc)
                   lt (nth 2 loc)
                   res nil)
             (cond
               ((= side "LEFT")
                (setq res (at-wrap:make-lwpoly left layer color lt loop)))
               ((= side "RIGHT")
                (setq res (at-wrap:make-lwpoly right layer color lt loop)))
               (t
                (setq ent-list nil)
                (setq cap1 (at-wrap:make-lwpoly left layer color lt loop))
                (if cap1 (setq ent-list (append ent-list (list cap1))))
                (setq cap2 (at-wrap:make-lwpoly right layer color lt loop))
                (if cap2 (setq ent-list (append ent-list (list cap2))))
                (if (and (not loop)
                         (>= (length left) 2) (>= (length right) 2))
                    (progn
                      (setq cap1 (at-wrap:make-line
                                  (car left) (car right) layer color lt))
                      (if cap1 (setq ent-list (append ent-list (list cap1))))
                      (setq cap2 (at-wrap:make-line
                                  (car (reverse left))
                                  (car (reverse right))
                                  layer color lt))
                      (if cap2 (setq ent-list (append ent-list (list cap2))))))
                (setq res ent-list)))
             ;; res 规范化为 ename 表
             (if (and res (not (listp res)))
                 (setq res (list res)))
             (if (null res)
                 (progn
                   (princ "\nat-wrap:ai-strip: 图元创建失败")
                   nil)
               (progn
                 ;; style=tube 加中线
                 (if (or (= style "TUBE") (= style "CENTER"))
                     (progn
                       (setq cap1 (at-wrap:make-lwpoly
                                   pts layer color lt loop))
                       (if cap1 (setq res (append res (list cap1))))))
                 ;; style=spiral 加斜向缠绕线
                 (if (= style "SPIRAL")
                     (progn
                       (setq cap2 (at-wrap:texture-lines
                                   e opts2 w "diag"))
                       (if cap2 (setq res (append res cap2)))))
                 ;; 可选的 kind 标记
                 (if (and res (stringp (at-wrap:opt opts2 "kind" nil)))
                     (setq res (at-wrap:tag-all
                                res (at-wrap:opt opts2 "kind" ""))))
                 res)))))))))

(defun at-wrap:draw-impl (ent kname eff / w base style tex res)
  "内部：按材料类型绘制包覆带与纹理，返回新建图元表。"
  "ename 表或 nil"
  "(at-wrap:draw-impl ent \"pvc\" nil)"
  (setq w (at-wrap:resolve-width nil eff))
  (setq base (at-wrap:ai-strip ent w eff))
  (if (null base)
      nil
    (progn
      (setq res base)
      (setq style (at-wrap:opt eff "style" "wrap"))
      (if (stringp style)
          (setq style (strcase (at-wrap:trim style)))
        (setq style "WRAP"))
      (if (/= style "NONE")
          (progn
            (setq tex nil)
            (cond
              ((= kname "pvc")
               (setq tex (at-wrap:texture-lines ent eff w "zigzag")))
              ((= kname "cloth")
               (setq tex (at-wrap:texture-lines ent eff w "cross")))
              ((= kname "corrugated")
               (setq tex (at-wrap:texture-lines ent eff w "cross")))
              ((= kname "closed-corrugated")
               (setq tex (at-wrap:ripple-lines ent eff w)))
              (t (setq tex nil)))
            (if tex (setq res (append res tex)))))
      res)))

(defun at-wrap:ai-draw (ent kind opts / k defs eff r ovl)
  "AI 调用入口：沿曲线绘制包覆材料，无交互、不弹窗；失败返回 nil 并 princ。
  ent: 曲线 ename / VLA（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE/HELIX）；
  kind: 材料类型字符串：
        \"pvc\"（PVC花缠，带内交替斜线纹理）
        \"cloth\"（绒布花缠，带内横向纹理）
        \"corrugated\"（波纹管，双线+封口+波节横线）
        \"closed-corrugated\"（闭口波纹管，双线+封口+中线+蛇形波纹节）
        \"sponge\"（海绵/袖套，双线带）
        \"tube\"（通用管，双线+封口+中线）
  opts: 字符串键 alist（可为 nil），键同 at-wrap:ai-strip，另有
        (\"width\" . 带宽)；未给时用该材料类型默认图层/颜色/线型/样式。
  说明: 整体置于 UNDO Begin/End 中（vl-catch-all 保护）；创建的图元写入
        AT-WRAP xdata 材料类型标记，便于物料统计。
  返回: 新建图元 ename 表（带边界+纹理+封口等）；失败返回 nil。
  示例: (at-wrap:ai-draw (car (entsel)) \"pvc\" nil)
        (at-wrap:ai-draw (car (entsel)) \"corrugated\"
                         '((\"width\" . 120.0) (\"interval\" . 60.0)))"
  "ename 表或 nil"
  "(at-wrap:ai-draw (car (entsel)) \"pvc\" nil)"
  (setq k (at-wrap:normalize-kind kind))
  (cond
    ((null k)
     (princ "\nat-wrap:ai-draw: kind 不支持(pvc/cloth/corrugated/closed-corrugated/sponge/tube)")
     nil)
    ((null (at-wrap:to-ename ent))
     (princ "\nat-wrap:ai-draw: 图元无效")
     nil)
    ((not (at-wrap:curve-p ent))
     (princ "\nat-wrap:ai-draw: 需要曲线图元")
     nil)
    (t
     (setq defs (at-wrap:kind-defaults k)
           eff (append (if (listp opts) opts nil) defs))
     ;; 同图层重复绘制/碰撞提示（仅提示不阻断；opts "check-overlap" 可关闭）
     (if (at-wrap:check-overlap-enabled eff)
         (progn
           (setq ovl (at-wrap:overlap-impl
                      (at-wrap:to-ename ent)
                      (at-wrap:resolve-width nil eff) eff))
           (if ovl
               (princ (strcat "\nat-wrap:ai-draw: 提示: 图层 "
                              (cdr (assoc "layer" ovl))
                              " 上检测到 "
                              (itoa (cdr (assoc "count" ovl)))
                              " 个重叠/相交的既有图元(同图层重复绘制或碰撞)。")))))
     (command "_.UNDO" "Begin")
     (setq r (vl-catch-all-apply
              'at-wrap:draw-impl (list ent k eff)))
     (command "_.UNDO" "End")
     (cond
       ((vl-catch-all-error-p r)
        (princ (strcat "\nat-wrap:ai-draw: "
                       (vl-catch-all-error-message r)))
        nil)
       ((null r)
        (princ "\nat-wrap:ai-draw: 绘制失败")
        nil)
       (t
        (setq r (at-wrap:tag-all r k))
        (princ (strcat "\nat-wrap:ai-draw: 已生成 "
                       (itoa (length r)) " 个图元(" k ")。"))
        r)))))

(defun at-wrap:usage-table (rows pt title / data header tmp calc kind cnt)
  "内部：将材料用量行 alist 写入表格（lazy require at-stat/table）；失败返回 nil。
  rows: at-wrap:ai-material-usage / usage-row 返回的行 alist 表；
  pt: 表格插入点；title: 表标题。
  返回: 表格 ename 或 nil。
  示例: (at-wrap:usage-table rows '(0 0 0) \"包覆材料汇总\")"
  "表格 ename 或 nil"
  "(at-wrap:usage-table rows '(0 0 0) \"包覆材料汇总\")"
  (if (or (null rows) (null pt))
      nil
    (progn
      (setq data nil)
      (foreach calc rows
        (setq kind (cdr (assoc "kind" calc))
              cnt (cdr (assoc "count" calc)))
        (if (not (stringp kind)) (setq kind "?"))
        (if (not (numberp cnt)) (setq cnt 1))
        (setq data (append
                    data
                    (list
                     (list kind
                           (itoa (fix cnt))
                           (rtos (cdr (assoc "length" calc)) 2 2)
                           (rtos (cdr (assoc "meters" calc)) 2 3)
                           (rtos (cdr (assoc "area" calc)) 2 4)
                           (rtos (cdr (assoc "weight" calc)) 2 3)
                           (rtos (cdr (assoc "cost" calc)) 2 2))))))
      (setq header (list "材料" "数量" "长度(mm)" "米数"
                         "面积(m²)" "重量(kg)" "金额"))
      (if (not (stringp title)) (setq title "包覆材料汇总"))
      (if (null at-stat:make-table)
          (vl-catch-all-apply 'require (list 'at-stat:*)))
      (if at-stat:make-table
          (progn
            (setq tmp (vl-catch-all-apply
                       'at-stat:make-table
                       (list title header data pt)))
            (if (vl-catch-all-error-p tmp) (setq tmp nil))))
      (if (null tmp)
          (progn
            (if (null table:make)
                (vl-catch-all-apply 'require (list 'table:*)))
            (if table:make
                (progn
                  (setq tmp (vl-catch-all-apply
                             'table:make
                             (list pt title header data)))
                  (if (vl-catch-all-error-p tmp) (setq tmp nil))))))
      tmp)))

(defun at-wrap:ai-batch-draw (ents kind opts
                              / k src curves e r all drawn skipped
                                total elen usage)
  "AI 调用入口：一次处理多条曲线，按同一材料类型与选项批量生成包覆并汇总用量。
  ents: 选择集 / ename / ename 表（非曲线图元自动跳过）；
  kind: 材料类型（同 at-wrap:ai-draw）；
  opts: 字符串键 alist（同 at-wrap:ai-draw，全部曲线共用同一配置）。
  说明: 整体置于一个 UNDO Begin/End 分组中；逐条调用 at-wrap:ai-draw，
        成功曲线计入用量汇总（按总长度换算米数/面积/重量/金额）。
  返回: 字符串键 alist：
        \"kind\" 材料类型，\"drawn\" 成功条数，\"skipped\" 跳过条数，
        \"curves\" 成功曲线 ename 表，\"entities\" 新建图元 ename 表，
        \"usage\" 用量行 alist 表（结构同 ai-material-usage）；失败返回 nil。
  示例: (at-wrap:ai-batch-draw (ssget) \"pvc\"
            '((\"width\" . 80.0) (\"interval\" . 40.0)))"
  "字符串键 alist 或 nil"
  "(at-wrap:ai-batch-draw (ssget) \"pvc\" nil)"
  (setq k (at-wrap:normalize-kind kind))
  (cond
    ((null k)
     (princ "\nat-wrap:ai-batch-draw: kind 不支持(pvc/cloth/corrugated/closed-corrugated/sponge/tube)")
     nil)
    ((null (setq src (at-wrap:scan-ents ents)))
     (princ "\nat-wrap:ai-batch-draw: 未选择对象")
     nil)
    (t
     (setq curves nil skipped 0)
     (foreach e src
       (if (at-wrap:curve-p e)
           (setq curves (append curves (list e)))
         (setq skipped (1+ skipped))))
     (if (null curves)
         (progn
           (princ "\nat-wrap:ai-batch-draw: 未找到曲线图元")
           nil)
       (progn
         (setq all nil drawn 0 total 0.0)
         (command "_.UNDO" "Begin")
         (foreach e curves
           (setq r (vl-catch-all-apply
                    'at-wrap:ai-draw (list e k opts)))
           (if (and (not (vl-catch-all-error-p r))
                    (listp r) r)
               (progn
                 (setq drawn (1+ drawn)
                       all (append all r)
                       elen (at-wrap:curve-length e))
                 (if (and (numberp elen) (> elen 0.0))
                     (setq total (+ total elen))))))
         (command "_.UNDO" "End")
         (setq usage (if (and (> drawn 0) (> total 0.0))
                         (at-wrap:usage-row k drawn total opts)
                       nil))
         (princ (strcat "\nat-wrap:ai-batch-draw: 生成 "
                        (itoa drawn) " 条曲线, 跳过 "
                        (itoa skipped) " 个非曲线图元, 共 "
                        (itoa (length all)) " 个图元(" k ")。"))
         (if usage
             (princ (strcat "\n  合计长度 "
                            (rtos (cdr (assoc "length" usage)) 2 2)
                            " mm, 米数 "
                            (rtos (cdr (assoc "meters" usage)) 2 3)
                            " m, 面积 "
                            (rtos (cdr (assoc "area" usage)) 2 4)
                            " m², 重量 "
                            (rtos (cdr (assoc "weight" usage)) 2 3)
                            " kg, 金额 "
                            (rtos (cdr (assoc "cost" usage)) 2 2)
                            " 元。")))
         (list (cons "kind" k)
               (cons "drawn" drawn)
               (cons "skipped" skipped)
               (cons "curves" curves)
               (cons "entities" all)
               (cons "usage" (if usage (list usage) nil))))))))

;;; ---------------------------------------------------------------
;;; 包覆带与既有图元碰撞/重叠检测（同图层重复绘制提示）
;;; ---------------------------------------------------------------

(defun at-wrap:target-layer (opts / layer res)
  "内部：解析包覆带的目标图层名（不创建图层；空时取当前图层 CLAYER）。"
  "字符串"
  "(at-wrap:target-layer '((\"layer\" . \"WRAP-PVC\")))"
  (setq layer (at-wrap:opt opts "layer" (at-wrap:cfg '@wrap:layer "")))
  (if (stringp layer)
      (setq layer (at-wrap:trim layer)))
  (if (or (null layer) (not (stringp layer)) (= layer ""))
      (progn
        (setq res (vl-catch-all-apply 'getvar (list "CLAYER")))
        (setq layer (if (and (stringp res) (/= res "")) res "0"))))
  layer)

(defun at-wrap:strip-geom (ent width opts
                           / w rg e len s en loop side half step pts
                             left right bnd-segs bnd-pts)
  "内部：计算待绘制包覆带的边界/中线几何，供碰撞重叠检测使用。
  返回列表 (边界线段表 边界点表 中线点表 半宽 侧向 闭合标志) 或 nil。"
  "列表或 nil"
  "(at-wrap:strip-geom (car (entsel)) 100.0 nil)"
  (setq w (at-wrap:resolve-width width opts)
        rg (at-wrap:range ent opts))
  (if (null rg)
      nil
    (progn
      (setq e (nth 0 rg)
            len (nth 1 rg)
            s (nth 2 rg)
            en (nth 3 rg)
            loop (nth 4 rg)
            side (strcase (at-wrap:trim
                           (if (stringp (at-wrap:opt opts "side" nil))
                               (at-wrap:opt opts "side" "both")
                             "both"))))
      (if (not (member side '("LEFT" "RIGHT")))
          (setq side "BOTH"))
      (setq half (/ w 2.0)
            step (max 0.01 (/ (- en s) 64.0))
            pts (if loop
                    (at-wrap:curve-points e step)
                  (at-wrap:sub-curve-points e s en step)))
      (if (or (null pts) (< (length pts) 2))
          nil
        (progn
          (setq left (at-wrap:offset-one-side pts half loop)
                right (at-wrap:offset-one-side pts (- half) loop)
                bnd-segs nil
                bnd-pts (append left right))
          (if (or (= side "LEFT") (= side "BOTH"))
              (setq bnd-segs
                    (append bnd-segs (at-wrap:poly-segs left loop))))
          (if (or (= side "RIGHT") (= side "BOTH"))
              (setq bnd-segs
                    (append bnd-segs (at-wrap:poly-segs right loop))))
          (if bnd-segs
              (list bnd-segs bnd-pts pts half side loop)
            nil))))))

(defun at-wrap:candidate-pts (e / typ ed len)
  "内部：取既有图元的近似折线点表（用于重叠检测；LINE/多段线取顶点，其它曲线采样）。"
  "点表或 nil"
  "(at-wrap:candidate-pts (entlast))"
  (setq typ (at-wrap:dxftype e))
  (cond
    ((null typ) nil)
    ((= typ "LINE")
     (setq ed (entget e))
     (if ed
         (list (at-wrap:pt3 (cdr (assoc 10 ed)))
               (at-wrap:pt3 (cdr (assoc 11 ed))))
       nil))
    ((member typ '("LWPOLYLINE" "POLYLINE"))
     (at-wrap:poly-vertices e typ))
    (t
     (setq len (at-wrap:curve-length e))
     (if (and (numberp len) (> len 0.0))
         (at-wrap:curve-points e (max 0.01 (/ len 64.0)))
       nil))))

(defun at-wrap:check-overlap-enabled (opts / v s)
  "内部：判断是否启用重叠检测（opts \"check-overlap\" 为 nil/0/off/no 时关闭，默认启用）。"
  "T 或 nil"
  "(at-wrap:check-overlap-enabled nil) => T"
  (setq v (at-wrap:opt opts "check-overlap" T))
  (cond
    ((null v) nil)
    ((stringp v)
     (setq s (strcase (at-wrap:trim v)))
     (if (member s '("0" "OFF" "NO" "N" "NIL" "FALSE")) nil T))
    ((numberp v) (if (= v 0) nil T))
    (t (if v T nil))))

(defun at-wrap:overlap-impl (ent width eff
                             / e geom layer flt ss i cand hits tol ctab
                               segs1 segs2 cpts cl cbox sbox hit n)
  "内部：检测待绘制包覆带与目标图层上既有曲线图元是否碰撞/重叠。
  ent: 源曲线；width: 带宽；eff: 生效选项 alist（含 layer/side/tolerance）。
  返回: 命中时 ((\"count\" . n) (\"layer\" . 层) (\"entities\" . ename 表))，否则 nil。"
  "alist 或 nil"
  "(at-wrap:overlap-impl (car (entsel)) 100.0 nil)"
  (setq e (at-wrap:to-ename ent)
        geom (if e (at-wrap:strip-geom e width eff) nil))
  (if (null geom)
      nil
    (progn
      (setq layer (at-wrap:target-layer eff)
            tol (at-wrap:opt eff "tolerance" nil))
      (if (not (and (numberp tol) (>= tol 0.0)))
          (setq tol 1e-4))
      (setq ctab (vl-catch-all-apply 'getvar (list "CTAB")))
      (if (or (vl-catch-all-error-p ctab) (not (stringp ctab)) (= ctab ""))
          (setq ctab nil))
      (setq flt (append
                 (list (cons 8 layer)
                       '(0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE,HELIX"))
                 (if ctab (list (cons 410 ctab)) nil))
            ss (vl-catch-all-apply 'ssget (list "X" flt)))
      (if (or (null ss) (vl-catch-all-error-p ss))
          (setq ss nil))
      (setq segs1 (nth 0 geom)
            sbox (at-wrap:pts-box (nth 1 geom))
            i 0
            hits nil)
      (if ss
          (progn
            (setq n (sslength ss))
            (while (< i n)
              (setq cand (ssname ss i)
                    i (1+ i))
              (if (not (eq cand e))
                  (progn
                    (setq cpts (at-wrap:candidate-pts cand))
                    (if (and cpts (>= (length cpts) 2))
                        (progn
                          (setq cbox (at-wrap:pts-box cpts)
                                cl (at-wrap:closed-p cand))
                          (if (at-wrap:boxes-hit-p sbox cbox tol)
                              (progn
                                (setq segs2 (at-wrap:poly-segs cpts cl)
                                      hit (at-wrap:segs-collide-p
                                           segs1 segs2 tol))
                                ;; 双侧包覆：既有图元采样点落在带内也算重叠
                                (if (and (not hit)
                                         (= (nth 4 geom) "BOTH"))
                                    (if (at-wrap:pts-near-poly-p
                                         cpts (nth 2 geom) (nth 5 geom)
                                         (+ (nth 3 geom) tol))
                                        (setq hit T)))
                                (if hit
                                    (setq hits (cons cand hits))))))))))
            (if hits
                (setq hits (reverse hits))))
          nil)
      (if hits
          (list (cons "count" (length hits))
                (cons "layer" layer)
                (cons "entities" hits))
        nil))))

(defun at-wrap:ai-overlap-check (ent kind opts
                                 / k defs eff e r lay cnt)
  "AI 调用入口：检测沿曲线绘制包覆带时与同图层既有图元的碰撞/重叠（无交互、不弹窗）。
  ent: 曲线 ename / VLA；
  kind: 材料类型（同 at-wrap:ai-draw，nil 时按 opts \"layer\"/当前图层检测）；
  opts: 字符串键 alist（支持 width/side/start/end/layer/tolerance；
        \"tolerance\" 为线段距离容差，默认 1e-4）。
  说明: 按待绘制包覆带的边界与带内区域，与目标图层上的既有曲线图元比对；
        用于同图层重复绘制提示。仅检测，不修改图纸。
  返回: 命中时字符串键 alist：\"count\" 命中数量、\"layer\" 目标图层、
        \"entities\" 命中的既有图元 ename 表；无重叠返回 nil。
  示例: (at-wrap:ai-overlap-check (car (entsel)) \"pvc\"
             '((\"width\" . 100.0)))"
  "alist 或 nil"
  "(at-wrap:ai-overlap-check (car (entsel)) \"pvc\" nil)"
  (setq k (at-wrap:normalize-kind kind))
  (cond
    ((and (stringp kind) (/= (at-wrap:trim kind) "") (null k))
     (princ "\nat-wrap:ai-overlap-check: kind 不支持(pvc/cloth/corrugated/closed-corrugated/sponge/tube)")
     nil)
    ((null (setq e (at-wrap:to-ename ent)))
     (princ "\nat-wrap:ai-overlap-check: 图元无效")
     nil)
    ((not (at-wrap:curve-p e))
     (princ "\nat-wrap:ai-overlap-check: 需要曲线图元")
     nil)
    (t
     (setq defs (if k (at-wrap:kind-defaults k) nil)
           eff (append (if (listp opts) opts nil) defs)
           r (at-wrap:overlap-impl e (at-wrap:resolve-width nil eff) eff))
     (if r
         (progn
           (setq lay (cdr (assoc "layer" r))
                 cnt (cdr (assoc "count" r)))
           (princ (strcat "\nat-wrap:ai-overlap-check: 图层 " lay
                          " 上检测到 " (itoa cnt)
                          " 个与包覆带重叠/相交的既有图元（同图层重复绘制提示）。"))
           r)
       (progn
         (princ "\nat-wrap:ai-overlap-check: 未检测到同图层重叠图元。")
         nil)))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-wrap:preview (ent kind opts / k defs eff ents res base)
  "内部：用 ui:dyndraw 动态预览包覆带与纹理（选曲线后、正式生成前）。
  ent: 曲线图元；kind: 材料类型；opts: 字符串键 alist（同 at-wrap:ai-draw）。
  说明: 先生成临时包覆图元（带边界+纹理），交由 ui:dyndraw 随光标移动，
        左键确认返回 T，右键/ESC 取消返回 nil；无论确认或取消都会删除临时
        预览图元，正式图元由调用方随后按曲线重新生成。缺少 ui:dyndraw 或
        预览生成失败时跳过预览返回 T（不阻塞生成）。
  返回: T（确认/跳过）或 nil（取消）。
  示例: (at-wrap:preview (car (entsel)) \"pvc\" nil)"
  "T 或 nil"
  "(at-wrap:preview (car (entsel)) \"pvc\" nil)"
  (setq k (at-wrap:normalize-kind kind))
  (if (null k)
      T
    (progn
      (setq defs (at-wrap:kind-defaults k)
            eff (append (if (listp opts) opts nil) defs)
            ents (vl-catch-all-apply 'at-wrap:draw-impl (list ent k eff)))
      (cond
        ((or (vl-catch-all-error-p ents) (null ents))
         (princ "\nat-wrap: 生成预览失败，跳过预览。")
         T)
        ((null ui:dyndraw)
         (foreach e ents
           (if (entget e) (vl-catch-all-apply 'entdel (list e))))
         (princ "\nat-wrap: 未加载 ui:dyndraw，跳过动态预览。")
         T)
        (t
         (setq base (vl-catch-all-apply
                     'at-wrap:point-at-dist (list ent 0.0 nil nil)))
         (if (or (vl-catch-all-error-p base) (null base))
             (setq base '(0.0 0.0 0.0)))
         (princ "\n移动光标预览带宽/纹理，左键确认生成，右键/ESC 取消。")
         (setq res (vl-catch-all-apply 'ui:dyndraw (list ents base)))
         ;; 清理临时预览图元（右键取消时 ui:dyndraw 已删除，这里兜底）
         (foreach e ents
           (if (entget e) (vl-catch-all-apply 'entdel (list e))))
         (cond
           ((vl-catch-all-error-p res)
            (princ "\nat-wrap: 动态预览不可用，跳过预览。")
            T)
           ((null res) nil)
           (t T)))))))

(defun at-wrap:cmd-draw (kind / ent w side lay intv opts res ovl ans cancelled)
  "交互入口：选择曲线 -> 输入宽度/偏移侧/图层/纹理间距 -> 动态预览确认 ->
  绘制指定材料包覆。
  kind: 材料类型（同 at-wrap:ai-draw 的 kind）。
  返回: 新建图元 ename 表或 nil。
  示例: (at-wrap:cmd-draw \"pvc\")"
  "ename 表或 nil"
  "(at-wrap:cmd-draw \"pvc\")"
  (setq ent (car (entsel
                  (strcat "\n选择包覆路径曲线("
                          (if (stringp kind) kind "") "): "))))
  (if (null ent)
      (progn (princ "\nat-wrap: 未选择曲线。") nil)
    (progn
      (setq w (getdist (strcat "\n包覆带宽度 <"
                               (rtos (at-wrap:resolve-width nil nil) 2 2)
                               ">: ")))
      (setq side (getstring "\n偏移侧 [both/left/right] <both>: "))
      (setq lay (getstring T "\n图层(回车用材料默认): "))
      (setq intv (getdist "\n纹理/波节间距(回车自动): "))
      (setq opts nil)
      (if w (setq opts (cons (cons "width" w) opts)))
      (if (and (stringp side) (/= side ""))
          (setq opts (cons (cons "side" side) opts)))
      (if (and (stringp lay) (/= lay ""))
          (setq opts (cons (cons "layer" lay) opts)))
      (if intv (setq opts (cons (cons "interval" intv) opts)))
      ;; 同图层重复绘制/碰撞检测：命中时提示并确认（回车默认继续）
      (setq ovl (at-wrap:ai-overlap-check ent kind opts)
            cancelled nil)
      (if ovl
          (progn
            (setq ans (getstring
                       (strcat "\n[包覆] 检测到同图层 "
                               (itoa (cdr (assoc "count" ovl)))
                               " 个重叠/相交图元，是否继续绘制? [Y/n] <Y>: ")))
            (if (member (strcase (at-wrap:trim (if (stringp ans) ans "")))
                        '("N" "NO"))
                (setq cancelled T))))
      (cond
        (cancelled
         (princ "\n[包覆] 已取消。")
         nil)
        ((null (at-wrap:preview ent kind opts))
         (progn (princ "\n[包覆] 已取消。") nil))
        (t
         (progn
           (setq res (at-wrap:ai-draw
                      ent kind
                      (append opts '(("check-overlap" . "off")))))
           (if res
               (princ (strcat "\n[包覆] 已生成 "
                              (itoa (length res)) " 个图元。"))
             (princ "\n[包覆] 绘制失败。"))
           res))))))

(defun at-wrap:cmd-batch-draw (kind / k ss w side lay intv opts res
                                  usage calc pt)
  "交互入口：批量包覆——一次选择多条曲线，输入一次配置（宽度/偏移侧/图层/
  纹理间距），按同一配置逐条生成包覆，并打印材料用量汇总、可选插入汇总表。
  kind: 材料类型（同 at-wrap:ai-draw）；nil 或无效时命令行提示输入（默认 pvc）。
  返回: at-wrap:ai-batch-draw 的结果 alist；取消/无曲线返回 nil。
  示例: (at-wrap:cmd-batch-draw \"pvc\")
        (at-wrap:cmd-batch-draw nil)"
  "字符串键 alist 或 nil"
  "(at-wrap:cmd-batch-draw \"pvc\")"
  (setq k (at-wrap:normalize-kind kind))
  (if (null k)
      (progn
        (setq k (getstring
                 "\n材料类型 [pvc/cloth/corrugated/closed-corrugated/sponge/tube] <pvc>: "))
        (if (or (null k) (= (at-wrap:trim k) ""))
            (setq k "pvc"))
        (setq k (at-wrap:normalize-kind k))
        (if (null k)
            (progn (princ "\n[包覆] 材料类型无效。") (setq k nil)))))
  (if (null k)
      nil
    (progn
      (princ "\n选择多条包覆路径曲线:")
      (setq ss (ssget))
      (if (null ss)
          (progn (princ "\n[包覆] 未选择曲线。") nil)
        (progn
          (setq w (getdist (strcat "\n包覆带宽度 <"
                                   (rtos (at-wrap:resolve-width nil nil) 2 2)
                                   ">: ")))
          (setq side (getstring "\n偏移侧 [both/left/right] <both>: "))
          (setq lay (getstring T "\n图层(回车用材料默认): "))
          (setq intv (getdist "\n纹理/波节间距(回车自动): "))
          (setq opts nil)
          (if w (setq opts (cons (cons "width" w) opts)))
          (if (and (stringp side) (/= side ""))
              (setq opts (cons (cons "side" side) opts)))
          (if (and (stringp lay) (/= lay ""))
              (setq opts (cons (cons "layer" lay) opts)))
          (if intv (setq opts (cons (cons "interval" intv) opts)))
          (setq res (at-wrap:ai-batch-draw ss k opts))
          (if (null res)
              (progn (princ "\n[包覆] 批量绘制失败。") nil)
            (progn
              (setq usage (cdr (assoc "usage" res)))
              (if usage
                  (foreach calc usage
                    (princ (strcat "\n[包覆] " (cdr (assoc "kind" calc))
                                   " 共 " (itoa (fix (cdr (assoc "count" calc))))
                                   " 条, 长度 "
                                   (rtos (cdr (assoc "length" calc)) 2 2)
                                   " mm, 面积 "
                                   (rtos (cdr (assoc "area" calc)) 2 4)
                                   " m², 重量 "
                                   (rtos (cdr (assoc "weight" calc)) 2 3)
                                   " kg, 金额 "
                                   (rtos (cdr (assoc "cost" calc)) 2 2)
                                   " 元")))
                (princ "\n[包覆] 没有成功生成的曲线。"))
              (setq pt (getpoint "\n材料汇总表插入点(回车不插表): "))
              (if (and pt usage)
                  (if (at-wrap:usage-table usage pt "包覆材料汇总")
                      (princ "\n[包覆] 已生成包覆材料汇总表。")
                    (princ "\n[包覆] 表格库不可用，未插入表格。")))
              res)))))))

(defun at-wrap:cmd-stats (/ ss rows pt res)
  "交互入口：包覆材料统计：选择对象 -> 打印长度汇总 -> 可选插入物料统计表。
  返回: 行 alist 表（长度汇总）或现成表格 ename；取消返回 nil。
  示例: (at-wrap:cmd-stats)"
  "alist 表 / ename / nil"
  "(at-wrap:cmd-stats)"
  (princ "\n选择包覆图元或曲线:")
  (setq ss (ssget))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq rows (at-wrap:ai-length-summary ss))
      (setq pt (getpoint "\n物料统计表插入点(回车不插表): "))
      (if pt
          (setq res (at-wrap:ai-wrap-bom-table ss pt "layer")))
      (if res
          (progn
            (princ "\n[包覆] 已生成包覆材料统计表。")
            res)
        rows))))

(princ)
