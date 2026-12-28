;;; 视图截图
;;; 用文档 GetImage 方法把当前视图/指定区域保存为位图。
;;; 支持按图框边界裁切截图区域（图框来自 temp-frames 标记或识别结果）。
;;; 注意：部分 CAD 版本不支持 GetImage 方法，此时返回 nil 并打印原因。

(vl-load-com)

(@:add-menu "通用打印" "视图截图" "(@plot:screenshot)")
(@:add-menu "通用打印" "图框截图" "(@plot:screenshot-frame)")

(defun @plot:view-window (/ view w h)
  "取当前视图窗口 (左下点 右上点)；读不到视图参数时退回图形范围。"
  "list - ((xmin ymin 0.0) (xmax ymax 0.0))；无法取得返回 nil"
  "示例: (@plot:view-window)"
  (if (setq view (getvar "view"))
      (progn
        (setq w (car (cdddr view)))
        (setq h (cadr (cdddr view)))
        (list (list (caddr view) (cadddr view) 0)
              (list (+ (caddr view) w) (+ (cadddr view) h) 0)))
      (list (getvar "extmin") (getvar "extmax"))))

(defun @plot:box->region (box / x1 y1 x2 y2)
  "把图框外框 (xmin ymin xmax ymax) 规范为截图窗口，两角按大小排序。"
  "list - ((xmin ymin 0.0) (xmax ymax 0.0))；box 无效返回 nil"
  "示例: (@plot:box->region '(0 0 420 297))"
  (if (and (listp box) (= (length box) 4)
           (numberp (car box)) (numberp (cadr box))
           (numberp (nth 2 box)) (numberp (nth 3 box)))
      (progn
        (setq x1 (car box) y1 (cadr box)
              x2 (nth 2 box) y2 (nth 3 box))
        (if (and (< x1 x2) (< y1 y2))
            (list (list x1 y1 0.0) (list x2 y2 0.0))
          (list (list (min x1 x2) (min y1 y2) 0.0)
                (list (max x1 x2) (max y1 y2) 0.0))))))

(defun @plot:region-normalize (region / b)
  "把截图区域规范为 ((xmin ymin 0.0) (xmax ymax 0.0))。
region 支持 (左下点 右上点)、图框外框 (xmin ymin xmax ymax) 或图框记录 (四点表 ...)。"
  "list - 规范化后的窗口；无效返回 nil"
  "示例: (@plot:region-normalize '((0 0) (420 297)))"
  (setq b
        (cond
          ((@plot:box->region region) region)
          ((and (listp region) (= (length region) 2)
                (listp (car region)) (listp (cadr region))
                (numberp (car (car region))) (numberp (cadr (car region)))
                (numberp (car (cadr region))) (numberp (cadr (cadr region))))
           (list (car (car region)) (cadr (car region))
                 (car (cadr region)) (cadr (cadr region))))
          ((and (listp region) (listp (car region)))
           (@plot:pts->box (car region)))
          (t nil)))
  (if b (@plot:box->region b)))

(defun @plot:frame-boxes (/ recs boxes)
  "取图框外框表：优先 temp-frames 标记，其次图框识别结果。"
  "list - ((xmin ymin xmax ymax) ...)；没有图框返回 nil"
  "示例: (@plot:frame-boxes)"
  (setq recs
        (if (member (type @plot:collect-frames) '(SUBR USUBR))
            (vl-catch-all-apply '@plot:collect-frames nil)))
  (if (vl-catch-all-error-p recs) (setq recs nil))
  (cond
    (recs
     (setq boxes (mapcar 'cdr recs)))
    ((and (boundp '@plot:*frames*) @plot:*frames*)
     (setq boxes
           (mapcar (function
                     (lambda (r)
                       (if (and (listp r) (listp (car r)))
                           (@plot:pts->box (car r)))))
                   @plot:*frames*)))
    (t
     (setq boxes nil)))
  (vl-remove nil boxes))

(defun @plot:frame-at-point (pt boxes / hit b area hit-area)
  "返回包含点 pt 的图框外框；多个图框重叠时取面积最小者，找不到返回 nil。"
  "list - 图框外框或 nil"
  "示例: (@plot:frame-at-point '(100 100) '((0 0 420 297)))"
  (setq hit nil hit-area nil)
  (foreach b boxes
    (if (and (listp pt) (>= (length pt) 2)
             (>= (car pt) (car b)) (<= (car pt) (nth 2 b))
             (>= (cadr pt) (cadr b)) (<= (cadr pt) (nth 3 b)))
        (progn
          (setq area (* (- (nth 2 b) (car b)) (- (nth 3 b) (cadr b))))
          (if (or (null hit-area) (< area hit-area))
              (setq hit b hit-area area)))))
  hit)

(defun @plot:resolve-frame (spec boxes / n)
  "把图框定位方式解析为外框 (xmin ymin xmax ymax)；失败返回 nil。
spec 可为：图框外框四点、图框序号（1 起，按左上角排序）、图框内一点 (x y)、
图框记录 (四点表 ...) 或 nil（取第一个图框）。"
  "list - 图框外框或 nil"
  "示例: (@plot:resolve-frame 1 '((0 0 420 297)))"
  (cond
    ((null spec) (car boxes))
    ((and (numberp spec) (= spec (fix spec)) (> spec 0))
     (setq n (fix spec))
     (if (<= n (length boxes)) (nth (1- n) boxes)))
    ((@plot:box->region spec) spec)
    ((and (listp spec) (= (length spec) 2)
          (numberp (car spec)) (numberp (cadr spec)))
     (@plot:frame-at-point spec boxes))
    ((and (listp spec) (listp (car spec)))
     (@plot:pts->box (car spec)))
    (t nil)))

(defun @plot:parse-resolution (resolution / s u p sep a b)
  "把分辨率参数解析为 (宽 高)；只给宽度时高为 nil，未指定或无效返回 nil。
resolution 支持：正整数像素宽度、两位表 (宽 高)、字符串 \"1920x1080\" / \"1920*1080\" / \"1920,1080\"
或纯数字字符串；宽度或高度 <= 0 视为未指定。"
  "list - (宽 [高]) 或 nil"
  "示例: (@plot:parse-resolution \"1920x1080\")"
  (cond
    ((numberp resolution)
     (if (> resolution 0) (list resolution nil)))
    ((and (listp resolution) (= (length resolution) 2)
          (numberp (car resolution)) (numberp (cadr resolution))
          (> (car resolution) 0) (> (cadr resolution) 0))
     (list (car resolution) (cadr resolution)))
    ((= (type resolution) 'STR)
     (setq s (vl-string-trim " \t" resolution))
     (if (= s "")
         nil
       (progn
         (setq u (strcase s))
         (setq sep (cond
                     ((vl-string-search "X" u) "X")
                     ((vl-string-search "*" u) "*")
                     ((vl-string-search "," u) ",")
                     (t nil)))
         (if sep
             (progn
               (setq p (vl-string-search sep u)
                     a (atof (substr u 1 p))
                     b (atof (substr u (+ p 2))))
               (if (and (> a 0) (> b 0)) (list a b)))
           (if (> (atof u) 0) (list (atof u) nil))))))
    (t nil)))

(defun @plot:units-per-inch (/ u)
  "当前图纸 INSUNITS 下，1 英寸等于多少图纸单位；无单位(0)按毫米处理。"
  "number - 每英寸图纸单位数"
  "示例: (@plot:units-per-inch)"
  (setq u (getvar "INSUNITS"))
  (cond
    ((null u) 25.4)
    ((= u 1) 1.0)
    ((= u 2) 12.0)
    ((= u 3) 63360.0)
    ((= u 4) 25.4)
    ((= u 5) 2.54)
    ((= u 6) 0.0254)
    ((= u 7) 0.0000254)
    ((= u 8) 1000000.0)
    ((= u 9) 1000.0)
    ((= u 10) 36.0)
    ((= u 11) 254000000.0)
    ((= u 12) 25400000.0)
    ((= u 13) 25400.0)
    ((= u 14) 2.54)
    (t 25.4)))

(defun @plot:image-size (w h resolution dpi / parsed pw ph upi maxdim)
  "按区域尺寸和分辨率/DPI 计算截图像素尺寸 (宽 高)。
优先使用 resolution（宽度或宽高），否则 dpi>0 时按区域实际尺寸 × dpi 计算，
否则默认宽度 1024px；结果限制在 1~20000 像素。"
  "list - (整数宽 整数高)"
  "示例: (@plot:image-size 420.0 297.0 1920 nil) => (1920 1358)"
  (if (= (type dpi) 'STR) (setq dpi (atof dpi)))
  (if (or (not (numberp w)) (<= w 0.0)) (setq w 1.0))
  (if (or (not (numberp h)) (<= h 0.0)) (setq h 1.0))
  (setq parsed (@plot:parse-resolution resolution))
  (cond
    ((and parsed (cadr parsed))
     (setq pw (car parsed) ph (cadr parsed)))
    ((and parsed (car parsed))
     (setq pw (car parsed)
           ph (* pw (/ h w))))
    ((and (numberp dpi) (> dpi 0.0))
     (setq upi (@plot:units-per-inch))
     (if (and (numberp upi) (> upi 0.0))
         (setq pw (* (/ w upi) dpi)
               ph (* (/ h upi) dpi))
       (setq pw 1024.0
             ph (* pw (/ h w)))))
    (t
     (setq pw 1024.0
           ph (* pw (/ h w)))))
  (setq pw (max 1.0 (fix (+ pw 0.5)))
        ph (max 1.0 (fix (+ ph 0.5))))
  (setq maxdim 20000.0)
  (if (> pw maxdim)
      (setq ph (max 1.0 (fix (+ (* ph (/ maxdim pw)) 0.5)))
            pw maxdim))
  (if (> ph maxdim)
      (setq pw (max 1.0 (fix (+ (* pw (/ maxdim ph)) 0.5)))
            ph maxdim))
  (list (fix pw) (fix ph)))

(defun @plot:ai-screenshot (out-file region resolution dpi / doc fmt ext w h size pw ph win res)
  "AI 调用入口：视图截图保存为图片，成功返回 t，失败返回 nil。
out-file: 输出图片完整路径（.png/.jpg/.bmp）
region: 截图窗口 (左下点 右上点) 模型坐标、图框外框 (xmin ymin xmax ymax)
        或图框记录；nil 用当前视图
resolution: 可选，分辨率：像素宽度（如 1920）、(宽 高) 或 \"1920x1080\"；
            nil/0 时按 dpi 或默认宽度 1024px
dpi: 可选，每英寸点数；resolution 未指定且 dpi>0 时按区域实际尺寸和 INSUNITS 换算像素"
  "T 或 nil"
  "示例: (@plot:ai-screenshot \"D:/shot.png\" nil 1920 nil)
         (@plot:ai-screenshot \"D:/shot.png\" nil nil 300)"
  (if (null out-file)
      (progn (princ "\n[at-plot] 截图：未指定输出文件。") nil)
      (progn
        (setq ext (strcase (vl-filename-extension out-file)))
        (setq fmt (cond
                    ((or (= ext ".JPG") (= ext ".JPEG")) "JPG")
                    ((= ext ".BMP") "BMP")
                    (t "PNG")))
        (setq doc (vla-get-activedocument (vlax-get-acad-object)))
        (if (null region)
            (setq region (@plot:view-window)))
        (setq region (@plot:region-normalize region))
        (if (null region)
            (progn (princ "\n[at-plot] 截图：无效的截图区域。") nil)
            (progn
              (setq w (- (car (cadr region)) (car (car region))))
              (setq h (- (cadr (cadr region)) (cadr (car region))))
              (if (<= w 0.0)
                  (setq w 1.0))
              (setq size (@plot:image-size w h resolution dpi))
              (setq pw (car size)
                    ph (cadr size))
              (setq win (vlax-make-variant
                         (vlax-safearray-fill
                          (vlax-make-safearray vlax-vbDouble '(0 . 3))
                          (list (car (car region)) (cadr (car region))
                                (car (cadr region)) (cadr (cadr region))))))
              (setq res (vl-catch-all-apply
                         'vlax-invoke
                         (list doc 'GetImage out-file fmt pw ph win)))
              (if (vl-catch-all-error-p res)
                  (progn
                    (princ (strcat "\n[at-plot] 截图失败（此 CAD 可能不支持 GetImage 方法）: "
                                   (vl-catch-all-error-message res)))
                    nil)
                t))))))

(defun @plot:ai-screenshot-frame (out-file frame resolution dpi / boxes box region)
  "AI 调用入口：按图框边界裁切截图区域并保存为图片，成功返回 t，失败返回 nil。
out-file: 输出图片完整路径（.png/.jpg/.bmp）
frame: 图框定位：图框外框 (xmin ymin xmax ymax)、图框序号（1 起，按左上角排序）、
       图框内一点 (x y) 或图框记录；nil 取第一个图框
resolution: 可选，像素宽度 / (宽 高) / \"1920x1080\"，nil 按 dpi 或默认 1024px
dpi: 可选，每英寸点数（resolution 未指定时按图框实际尺寸和 INSUNITS 换算像素）"
  "T 或 nil"
  "示例: (@plot:ai-screenshot-frame \"D:/shot.png\" 1 1920 nil)"
  (if (null out-file)
      (progn (princ "\n[at-plot] 截图：未指定输出文件。") nil)
      (progn
        (setq boxes (@plot:frame-boxes))
        (if (null boxes)
            (progn (princ "\n[at-plot] 截图：未找到图框，请先识别图框。") nil)
            (progn
              (setq box (@plot:resolve-frame frame boxes))
              (if (null box)
                  (progn
                    (princ "\n[at-plot] 截图：无法定位图框或图框序号超出范围。")
                    nil)
                  (progn
                    (setq region (@plot:box->region box))
                    (@plot:ai-screenshot out-file region resolution dpi))))))))

(defun @plot:screenshot (/ file res)
  "交互：把当前视图保存为图片（分辨率/DPI 取配置项）。"
  "T 或 nil"
  "示例: (@plot:screenshot)"
  (@:help "将当前视图截图保存为 PNG/JPG 图片。")
  (setq file (getfiled "选择图片保存路径"
                       (system:dir (@:get-config '@plot:export-path))
                       "png" 8))
  (if file
      (setq res (@plot:ai-screenshot
                  file nil
                  (@:get-config '@plot:screenshot-resolution)
                  (@:get-config '@plot:screenshot-dpi))))
  (princ)
  res)

(defun @plot:screenshot-frame (/ file boxes pt spec res)
  "交互：按图框边界裁切并保存截图（分辨率/DPI 取配置项）。"
  "T 或 nil"
  "示例: (@plot:screenshot-frame)"
  (@:help "选择图框，按图框边界裁切截图并保存为 PNG/JPG 图片。")
  (setq boxes (@plot:frame-boxes))
  (if (null boxes)
      (progn (princ "\n[at-plot] 未找到图框，请先识别图框。") nil)
      (progn
        (setq spec nil)
        (if (> (length boxes) 1)
            (progn
              (setq pt (getpoint "\n在图框内点取要截图的图框 <回车取第一个>: "))
              (if pt
                  (setq spec (@plot:frame-at-point pt boxes)))))
        (if (null spec)
            (setq spec (car boxes)))
        (setq file (getfiled "选择图片保存路径"
                             (system:dir (@:get-config '@plot:export-path))
                             "png" 8))
        (if file
            (setq res (@plot:ai-screenshot-frame
                        file spec
                        (@:get-config '@plot:screenshot-resolution)
                        (@:get-config '@plot:screenshot-dpi))))
        (princ)
        res)))
