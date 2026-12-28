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

(defun @plot:ai-screenshot (out-file region / doc fmt ext w h pw ph win res)
  "AI 调用入口：视图截图保存为图片，成功返回 t，失败返回 nil。
out-file: 输出图片完整路径（.png/.jpg/.bmp）
region: 截图窗口 (左下点 右上点) 模型坐标、图框外框 (xmin ymin xmax ymax)
        或图框记录；nil 用当前视图"
  "T 或 nil"
  "示例: (@plot:ai-screenshot \"D:/shot.png\" nil)"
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
              (setq pw 1024.0)
              (setq ph (max 1.0 (round (* pw (/ h w)))))
              (setq win (vlax-make-variant
                         (vlax-safearray-fill
                          (vlax-make-safearray vlax-vbDouble '(0 . 3))
                          (list (car (car region)) (cadr (car region))
                                (car (cadr region)) (cadr (cadr region))))))
              (setq res (vl-catch-all-apply
                         'vlax-invoke
                         (list doc 'GetImage out-file fmt (fix pw) (fix ph) win)))
              (if (vl-catch-all-error-p res)
                  (progn
                    (princ (strcat "\n[at-plot] 截图失败（此 CAD 可能不支持 GetImage 方法）: "
                                   (vl-catch-all-error-message res)))
                    nil)
                t))))))

(defun @plot:ai-screenshot-frame (out-file frame / boxes box region)
  "AI 调用入口：按图框边界裁切截图区域并保存为图片，成功返回 t，失败返回 nil。
out-file: 输出图片完整路径（.png/.jpg/.bmp）
frame: 图框定位：图框外框 (xmin ymin xmax ymax)、图框序号（1 起，按左上角排序）、
       图框内一点 (x y) 或图框记录；nil 取第一个图框"
  "T 或 nil"
  "示例: (@plot:ai-screenshot-frame \"D:/shot.png\" 1)"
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
                    (@plot:ai-screenshot out-file region))))))))

(defun @plot:screenshot (/ file res)
  "交互：把当前视图保存为图片。"
  "T 或 nil"
  "示例: (@plot:screenshot)"
  (@:help "将当前视图截图保存为 PNG/JPG 图片。")
  (setq file (getfiled "选择图片保存路径"
                       (system:dir (@:get-config '@plot:export-path))
                       "png" 8))
  (if file
      (setq res (@plot:ai-screenshot file nil)))
  (princ)
  res)

(defun @plot:screenshot-frame (/ file boxes pt spec res)
  "交互：按图框边界裁切并保存截图。"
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
            (setq res (@plot:ai-screenshot-frame file spec)))
        (princ)
        res)))
