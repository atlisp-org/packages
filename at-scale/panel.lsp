;; panel.lsp — 比例面板 / 视口联动 / 图框校验 / DIMSCALE 批量（SLdesign 补全）
(vl-load-com)

(defun at-scale:ai-dims (dims scale / lst e o s r n)
  "AI 入口：批量改写已有标注的 DIMSCALE（ScaleFactor），返回修改数。
dims: 标注表/选择集；scale: 比例（nil 取当前 @::draw-scale）。"
  "整数"
  "(at-scale:ai-dims (pickset:to-list (ssget)) 100)"
  (setq lst (cond
              ((= 'pickset (type dims)) (pickset:to-list dims))
              ((= 'ename (type dims)) (list dims))
              ((listp dims) dims)
              (t nil))
        s (if (numberp scale) scale (@:get-config '@::draw-scale))
        n 0)
  (if (or (null lst) (not (numberp s)) (<= s 0.0))
      (progn (princ "\n标注或比例无效。") 0)
      (progn
        (foreach e lst
          (if (= "DIMENSION" (entity:getdxf e 0))
              (progn
                (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
                (if (not (vl-catch-all-error-p o))
                    (progn
                      (setq r (vl-catch-all-apply
                                'vla-put-ScaleFactor (list o s)))
                      (if (not (vl-catch-all-error-p r))
                          (setq n (1+ n))))))))
        (princ (strcat "\n已改写 " (itoa n) " 个标注的 DIMSCALE。"))
        n)))

(defun at-scale:ai-viewport (vp scale / doc obj s r)
  "AI 入口：设置布局视口比例（vp=nil 用当前活动视口），返回 T/nil。
scale=100 表示 1:100（CustomScale=1/100）。"
  "T 或 nil"
  "(at-scale:ai-viewport nil 100)"
  (if (or (not (numberp scale)) (<= scale 0.0))
      nil
      (progn
        (setq doc (vla-get-activedocument (vlax-get-acad-object))
              obj (if vp
                      (vl-catch-all-apply 'vlax-ename->vla-object (list vp))
                      (vl-catch-all-apply 'vla-get-activepviewport (list doc))))
        (if (vl-catch-all-error-p obj)
            (progn (princ "\n当前不在布局视口。") nil)
            (progn
              (setq r (vl-catch-all-apply
                        'vla-put-CustomScale (list obj (/ 1.0 scale))))
              (if (vl-catch-all-error-p r)
                  (progn (princ "\n视口比例设置失败。") nil)
                  (progn (princ (strcat "\n视口比例设为 1:" (itoa (fix scale))))
                         t)))))))

(defun at-scale:ai-vp-get (vp / s)
  "AI 入口：读取布局视口比例 N（1:N 返回 N，2:1 返回 0.5）。
vp: 视口 ename / nil（nil=当前活动布局视口）。
返回 Real，非布局视口或参数无效返回 nil。
示例: (at-scale:ai-vp-get nil) => 100.0"
  "Real 或 nil"
  "(at-scale:ai-vp-get nil)"
  (setq s (at-scale:vp-scale vp))
  (if (numberp s)
      (progn
        (princ (strcat "\n当前视口比例 "
                       (if (>= s 1.0)
                           (strcat "1:" (at-scale:fmt s))
                           (strcat (at-scale:fmt (/ 1.0 s)) ":1"))))
        s)
      (progn (princ "\nat-scale: 当前不在布局视口内。") nil)))

(defun at-scale:ai-vp-h (mm vp / s)
  "AI 入口：在布局视口内按视口比例把打印高度(mm)换算为图面字高。
mm: 打印尺寸(mm)，nil 时取配置 @scale:dim-text；
vp: 视口 ename / nil（nil=当前活动视口，不在视口内回退全局比例；显式视口无效返回 nil）。
返回 Real 或 nil。
示例: 1:50 视口内 (at-scale:ai-vp-h 2.5 nil) => 125.0"
  "Real 或 nil"
  "(at-scale:ai-vp-h 2.5 nil)"
  (if (null mm) (setq mm (@::get-config '@scale:dim-text)))
  (setq s (at-scale:vp-scale vp))
  (cond
    ((and (numberp s) (numberp mm)) (* 1.0 mm s))
    ((and (null vp) (numberp mm)) (* 1.0 mm (at-scale:get)))
    (t (progn (princ "\nat-scale: 视口或字高参数无效。") nil))))

(defun at-scale:ai-vp-apply (vp scope / s)
  "AI 入口：视口比例联动——读取视口比例 N 并设为绘图比例应用到图面。
vp: 视口 ename / nil（nil=当前活动布局视口）；scope 同 at-scale:ai-apply。
返回实际生效比例 N（Real），不在布局视口或应用失败返回 nil。
示例: (at-scale:ai-vp-apply nil \"dim\")"
  "Real 或 nil"
  "(at-scale:ai-vp-apply nil \"dim\")"
  (if (setq s (at-scale:vp-scale vp))
      (at-scale:ai-apply s scope)
      (progn (princ "\nat-scale: 当前不在布局视口内或视口无效。") nil)))

(defun at-scale:ai-check-frame (frames / lst e attrs av actual expected res s)
  "AI 入口：检查图框比例是否与当前绘图比例一致。
frames: 图框表/选择集/nil（nil 取全图 INSERT，需 at-pm 的 @pm:get-all-frames）。
返回 ((图框 实际 期望) ...)，无图框/全部一致返回 nil。"
  "list 或 nil"
  "(at-scale:ai-check-frame nil)"
  (setq lst (cond
              ((null frames)
               (if (null block:get-attributes) (require 'block:*))
               (pickset:to-list (ssget "_X" '((0 . "INSERT")))))
              ((= 'pickset (type frames)) (pickset:to-list frames))
              ((= 'ename (type frames)) (list frames))
              ((listp frames) frames)
              (t nil))
        s (@:get-config '@::draw-scale))
  (foreach e lst
    (setq attrs (if block:get-attributes (block:get-attributes e) nil))
    (setq av (if attrs (cdr (assoc "比例" attrs)) nil))
    (setq actual (if (and (= 'str (type av)) (/= "" av))
                     (at-scale:parse-scale av)
                     (if (numberp (entity:getdxf e 41))
                         (* 100.0 (entity:getdxf e 41))
                         nil)))
    (if (and (numberp actual) (numberp s)
             (> (abs (- actual s)) 1e-6))
        (setq res (cons (list e actual s) res))))
  (if res
      (progn (princ (strcat "\n发现 " (itoa (length res))
                            " 个图框比例与当前不一致。"))
             (reverse res))
      (progn (princ "\n图框比例一致。") nil)))

(defun at-scale:panel (/ dcl-tmp fp dclid re sc)
  "DCL 比例面板：输入比例/常用比例/专业画法。"
  "T 或 nil"
  "(at-scale:panel)"
  (setq dcl-tmp (vl-filename-mktemp "scale" nil ".dcl")
        fp (open dcl-tmp "w"))
  (foreach l
           '("scale : dialog {"
             " label = \"@lisp 绘图比例\";"
             " :edit_box { key=\"scale\"; label=\"1:\"; width=12; }"
             " :row { :button{key=\"s1\";label=\"1:1\";}"
             "         :button{key=\"s50\";label=\"1:50\";}"
             "         :button{key=\"s100\";label=\"1:100\";}"
             "         :button{key=\"s200\";label=\"1:200\";} }"
             " :row { :button{key=\"arch\";label=\"建筑\";}"
             "         :button{key=\"mech\";label=\"机械\";}"
             "         :button{key=\"note\";label=\"说明\";} }"
             " ok_cancel;"
             "}")
    (write-line l fp))
  (close fp)
  (setq dclid (load_dialog dcl-tmp))
  (if (not (new_dialog "scale" dclid))
      (progn (unload_dialog dclid) (vl-file-delete dcl-tmp) nil)
      (progn
        (set_tile "scale" (at-scale:fmt (@:get-config '@::draw-scale)))
        (foreach p '(("s1" . "1") ("s50" . "50")
                     ("s100" . "100") ("s200" . "200"))
          (action_tile (car p)
                       (strcat "(set_tile \"scale\" \"" (cdr p) "\")")))
        (action_tile "arch" "(at-scale:ai-prof \"arch\") (done_dialog 0)")
        (action_tile "mech" "(at-scale:ai-prof \"mech\") (done_dialog 0)")
        (action_tile "note" "(at-scale:ai-prof \"note\") (done_dialog 0)")
        (action_tile "accept"
                     "(setq sc (atof (get_tile \"scale\"))) (done_dialog 1)")
        (action_tile "cancel" "(done_dialog 0)")
        (setq re (start_dialog))
        (unload_dialog dclid)
        (vl-file-delete dcl-tmp)
        (if (and (= re 1) (numberp sc) (> sc 0.0))
            (progn
              (at-scale:ai-set (fix sc))
              (at-scale:ai-apply (fix sc) "all")
              t)
            nil))))

(defun c:htpanel ()
  "命令入口：比例面板。"
  (at-scale:panel)
  (princ))
