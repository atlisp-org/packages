;;; ============================================================
;;; at-structure/steel-lib.lsp — 型材型号库（复现 SLdesign `css` / `xcwj`）
;;; 数据在 steel-data.lsp（396 条：工字钢/槽钢/等边与不等边角钢/H 型钢/
;;; 方矩管/圆管/圆钢/冷弯 C、Z 檩条），H 型钢带 Ix/Wx 真值，其余按几何计算。
;;; AI 入口：at-structure:ai-steel-profile / -list / -text / -draw / -double
;;; 命令：C:XCSEL（DCL 选型面板）
;;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(@:add-menu "结构工具" "型材选型面板" "(at-structure:steel-profile-select)")

;;; ---------------------------------------------------------------
;;; 查询
;;; ---------------------------------------------------------------

(defun at-structure:profile-norm (name / s)
  "内部：型号名规范化（大写、× * 统一为 x、去空格）。"
  "字符串"
  "(at-structure:profile-norm \"hw200*200\") => \"HW200X200\""
  (setq s (if (eq 'str (type name)) name ""))
  (setq s (vl-string-translate "×*" "xx" s))
  (setq s (vl-string-translate " " "" s))
  (strcase s))

(defun at-structure:profile-find (name / key hit e)
  "内部：按名称或别名查型号表，返回数据项或 nil。"
  "列表或 nil"
  "(at-structure:profile-find \"I16\")"
  (setq key (at-structure:profile-norm name))
  (foreach e at-structure:*steel-data*
    (if (null hit)
        (if (or (= key (at-structure:profile-norm (car e)))
                (and (at-structure:nth 6 e)
                     (= key (at-structure:profile-norm (at-structure:nth 6 e)))))
            (setq hit e))))
  (if (null hit) (setq hit (at-structure:profile-find-dims key)))
  hit)

(defun at-structure:profile-find-dims (key / kind nums e e2 dims ok n)
  "内部：按“类别+尺寸”匹配型号（如 H400x200x8x13 -> HN400x200）。"
  "数据项或 nil"
  "(at-structure:profile-find-dims \"H400X200X8X13\")"
  (setq kind (at-structure:spec-kind key)
        nums (at-structure:spec-nums key))
  (if (or (null nums) (not (member kind '("H" "I" "C" "L" "BOX" "PIPE" "ROUND"))))
      nil
      (progn
        (foreach e at-structure:*steel-data*
          (if (and (null e2) (= kind (cadr e)))
              (progn
                (setq dims (caddr e) ok T n 0)
                (foreach v nums
                  (if (and (< n (length dims))
                           (numberp (nth n dims))
                           (> (abs (- v (nth n dims))) 0.01))
                      (setq ok nil))
                  (setq n (1+ n)))
                (if ok (setq e2 e)))))
        e2)))

(defun at-structure:profile-kind (name / e)
  "AI 入口：取型号类别（I/C/L/H/BOX/PIPE/ROUND/CCOLD/ZCOLD/PL）。"
  "字符串"
  "(at-structure:profile-kind \"L100x10\") => \"L\""
  (setq e (at-structure:profile-find name))
  (if e (cadr e) (at-structure:spec-kind name)))

(defun at-structure:profile-spec (name / e kind dims s i)
  "内部：型号名转成 steel.lsp 能解析的规格串。"
  "字符串或 nil"
  "(at-structure:profile-spec \"I16\") => \"H160x88x6x9.8\""
  (setq e (at-structure:profile-find name))
  (cond
    (e
     (setq kind (cadr e) dims (caddr e))
     (setq s (cond
               ((= kind "H") "H")
               ((= kind "C") "C")
               ((= kind "L") "L")
               ((= kind "BOX") "BOX")
               ((= kind "PIPE") "PIPE")
               ((= kind "ROUND") "ROUND")
               ((= kind "CCOLD") "CC")
               ((= kind "QU") "QU")
               ((= kind "ZCOLD") "ZZ")
               ((= kind "PL") "PL")
               (t "H")))
     ;; 按类别截取需要的尺寸个数
     (setq dims (cond ((member kind '("H" "I" "C")) (at-structure:take dims 4))
                      ((= kind "BOX") (at-structure:take dims 3))
                      ((= kind "PIPE") (at-structure:take dims 2))
                      ((= kind "ROUND") (at-structure:take dims 1))
                      ((= kind "L") (at-structure:take dims (if (> (length dims) 3) 3 2)))
                      (t dims)))
     (setq i 0)
     (foreach d dims
       (if (numberp d)
           (setq s (strcat s (if (= i 0) "" "x") (at-structure:fmt d 2))))
       (setq i (1+ i)))
     s)
    ((and (eq 'str (type name)) (/= name "")) (strcase name))
    (t nil)))

(defun at-structure:ai-steel-profile-list (kind / res e)
  "AI 入口：列出型号库中的型号，kind 为类别（nil 列出全部）。
  kind: \"I\" \"C\" \"L\" \"H\" \"BOX\" \"PIPE\" \"ROUND\" \"CCOLD\" \"ZCOLD\"。
  示例: (at-structure:ai-steel-profile-list \"L\")"
  "字符串列表"
  "(at-structure:ai-steel-profile-list nil)"
  (setq res nil)
  (foreach e at-structure:*steel-data*
    (if (or (null kind) (= kind (cadr e)))
        (setq res (append res (list (car e))))))
  res)

(defun at-structure:ai-steel-profile (name / e spec d res A g props)
  "AI 入口：按型号取截面数据，返回关联表；未知型号返回 nil。
  name: 型号名（I16 / C20a / L100x10 / HW200x200 / HN400x200 /
        BOX100x100x4 / PIPE108x4 / ROUND20 / CC120x50x20x2.5），
        也支持直接规格（H400x200x8x13 / PL10x300）。
  返回值: ((name . ) (kind . ) (spec . ) (A . mm2) (Ix . mm4) (Iy . mm4)
           (Wx . mm3) (Wy . mm3) (ix . mm) (iy . mm) (g . kg/m)
           (dims . (...)) (source . \"table\"|\"calc\"))
  示例: (at-structure:ai-steel-profile \"I16\")"
  "关联表或 nil"
  "(at-structure:ai-steel-profile \"I16\")"
  (setq e (at-structure:profile-find name)
        spec (at-structure:profile-spec name))
  (cond
    ((null spec) (princ "at-structure: 型号无效") nil)
    ((and (null (setq d (at-structure:ai-steel-section spec)))
          (null e))
     (princ "at-structure: 该型号无法解析截面") nil)
    (t
     (setq props nil)
     (if e
         (progn
           (setq A (nth 3 e) g (nth 4 e) props (nth 5 e))
           ;; 表值 A(cm2)→mm2，特性 cm→mm
           (if (numberp A) (setq A (* 100.0 A)))
           (if (and (numberp A) (not (numberp g))) (setq g (* 0.00785 A)))
           (if props
               (setq props (list (* 10000.0 (at-structure:nth 0 props))   ; Ix
                                 (* 10000.0 (at-structure:nth 1 props))   ; Iy
                                 (* 10.0 (at-structure:nth 2 props))      ; ix
                                 (* 10.0 (at-structure:nth 3 props))      ; iy
                                 (* 1000.0 (at-structure:nth 4 props))    ; Wx
                                 (* 1000.0 (at-structure:nth 5 props)))))))  ; Wy
     (setq res (list (cons "name" (if e (car e) name))
                     (cons "kind" (if e (cadr e) (at-structure:spec-kind name)))
                     (cons "spec" spec)))
     (setq res (append res
                       (list (cons "A" (if A A (if d (cdr (assoc "A" d)) nil)))
                             (cons "Ix" (if props (nth 0 props)
                                           (if d (cdr (assoc "Ix" d)) nil)))
                             (cons "Iy" (if props (nth 1 props)
                                           (if d (cdr (assoc "Iy" d)) nil)))
                             (cons "Wx" (if props (nth 4 props)
                                           (if d (cdr (assoc "Wx" d)) nil)))
                             (cons "Wy" (if props (nth 5 props)
                                           (if d (cdr (assoc "Wy" d)) nil)))
                             (cons "ix" (if props (nth 2 props)
                                           (if d (cdr (assoc "ix" d)) nil)))
                             (cons "iy" (if props (nth 3 props)
                                           (if d (cdr (assoc "iy" d)) nil)))
                             (cons "g" (if (numberp g) g (if d (cdr (assoc "g" d)) nil))))))
     (setq res (append res (list (cons "dims" (if e (caddr e)
                                                 (at-structure:spec-nums spec))))))
     (setq res (append res (list (cons "source"
                                       (if props "table"
                                           (if (and e (= (at-structure:nth 7 e) "t"))
                                               "table" "calc"))))))
     res)))

(defun at-structure:profile-weight (spec / d e)
  "内部：取规格的单位重量(kg/m)：优先型号库表值，其次几何计算。"
  "Real 或 nil"
  "(at-structure:profile-weight \"H400x200x8x13\")"
  (setq e (at-structure:profile-find spec))
  (cond
    ((and e (numberp (at-structure:nth 4 e))) (at-structure:nth 4 e))
    (t
     (setq d (at-structure:ai-steel-section spec))
     (if d (if d (cdr (assoc "g" d)) nil) nil))))

;;; ---------------------------------------------------------------
;;; 双拼截面
;;; ---------------------------------------------------------------

(defun at-structure:ai-steel-profile-double (name gap axis / d A Ix Iy g res)
  "AI 入口：双拼截面（双角钢/双槽钢等）组合特性，返回关联表。
  name: 单个型号；gap: 两截面形心距（mm，nil 取 2×截面高度）；
  axis: \"y\" 沿 Y 方向排（缺省，竖排）/ \"x\" 沿 X 方向排。
  说明: 组合特性按平行轴定理：2A、一个方向惯性矩加 2A*(gap/2)^2。
  示例: (at-structure:ai-steel-profile-double \"L100x10\" 120 \"y\")"
  "关联表或 nil"
  "(at-structure:ai-steel-profile-double \"L100x10\" 120 \"y\")"
  (setq d (at-structure:ai-steel-profile name))
  (cond
    ((null d) nil)
    (t
     (setq A (if d (cdr (assoc "A" d)) nil)
           Ix (if d (cdr (assoc "Ix" d)) nil)
           Iy (if d (cdr (assoc "Iy" d)) nil)
           g (if d (cdr (assoc "g" d)) nil))
     (if (null gap) (setq gap (* 2.0 (cdr (assoc "h" d)))))
     (setq axis (strcase (if (eq 'str (type axis)) axis "Y")))
     (cond
       ((= axis "X")
        (setq Iy (+ (* 2.0 Iy) (* 2.0 A (expt (/ gap 2.0) 2)))))
       (t
        (setq Ix (+ (* 2.0 Ix) (* 2.0 A (expt (/ gap 2.0) 2))))))
     (list (cons "name" (strcat (cdr (assoc "name" d)) "x2"))
           (cons "kind" (cdr (assoc "kind" d)))
           (cons "A" (* 2.0 A))
           (cons "Ix" Ix)
           (cons "Iy" Iy)
           (cons "Wx" (/ Ix (sqrt (/ Ix (* 2.0 A)))))
           (cons "Wy" (/ Iy (sqrt (/ Iy (* 2.0 A)))))
           (cons "ix" (sqrt (/ Ix (* 2.0 A))))
           (cons "iy" (sqrt (/ Iy (* 2.0 A))))
           (cons "g" (* 2.0 g))
           (cons "gap" gap)
           (cons "axis" axis)))))

;;; ---------------------------------------------------------------
;;; 插入
;;; ---------------------------------------------------------------

(defun at-structure:ai-steel-profile-text (name pt h layer / d rows e res lay spec i)
  "AI 入口：在 PT 处写型材截面信息（型号/规格/A/Ix/Wx/g），返回文字表。
  name: 型号或规格；pt: 文字插入点（左上角）；h: 字高（nil 取 2.5mm×比例）；
  layer: 图层（nil 用 STEEL 层）。
  示例: (at-structure:ai-steel-profile-text \"I16\" '(0 0) nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-steel-profile-text \"I16\" '(0 0) nil nil)"
  (setq d (at-structure:ai-steel-profile name))
  (cond
    ((null d) nil)
    (t
     (setq h (if (numberp h) h (* 2.5 (at-structure:num-scale)))
           lay (at-structure:ensure-lay
                (if (and layer (/= layer "")) layer
                    (@::get-config '@structure:steel-layer)) 7)
           spec (cdr (assoc "spec" d))
           i 0
           res nil)
     (setq rows (list (strcat (cdr (assoc "kind" d)) "  "
                              (cdr (assoc "name" d)) "  " spec)
                      (strcat "A=" (at-structure:fmt (if d (cdr (assoc "A" d)) nil) 0)
                              "mm2  g=" (at-structure:fmt (if d (cdr (assoc "g" d)) nil) 2)
                              "kg/m")
                      (strcat "Ix=" (at-structure:fmt (if d (cdr (assoc "Ix" d)) nil) 0)
                              "  Wx=" (at-structure:fmt (if d (cdr (assoc "Wx" d)) nil) 0))
                      (strcat "Iy=" (at-structure:fmt (if d (cdr (assoc "Iy" d)) nil) 0)
                              "  Wy=" (at-structure:fmt (if d (cdr (assoc "Wy" d)) nil) 0))
                      (strcat "ix=" (at-structure:fmt (if d (cdr (assoc "ix" d)) nil) 1)
                              "mm  iy=" (at-structure:fmt (if d (cdr (assoc "iy" d)) nil) 1)
                              "mm")))
     (foreach s rows
       (setq e (entity:make-text s
                                 (list (car pt) (- (cadr pt) (* i 1.6 h)) 0.0)
                                 h 0 1.0 0 "LM"))
       (if e (progn (entity:putdxf e 8 lay) (setq res (cons e res))))
       (setq i (1+ i)))
     (reverse res))))

(defun at-structure:ai-steel-profile-draw (name pt ang layer / spec)
  "AI 入口：按型号画型钢截面轮廓，返回图元表。
  name: 型号或规格；pt: 截面左下角；ang: 旋转角（弧度，nil 取 0）；
  layer: 图层（nil 用 STEEL 层）。
  示例: (at-structure:ai-steel-profile-draw \"C20a\" '(0 0) 0.0 nil)"
  "ename 列表或 nil"
  "(at-structure:ai-steel-profile-draw \"C20a\" '(0 0) 0.0 nil)"
  (setq spec (at-structure:profile-spec name))
  (if (null spec)
      (progn (princ "at-structure: 型号无效") nil)
      (at-structure:ai-steel-draw spec pt ang layer)))

(defun at-structure:ai-steel-profile-double-draw (name pt gap axis layer / d spec)
  "AI 入口：画双拼截面（两个截面并排），返回图元表。
  name: 单型号；pt: 左下角；gap: 形心距（mm）；axis: \"y\" 竖排 / \"x\" 横排。
  示例: (at-structure:ai-steel-profile-double-draw \"L100x10\" '(0 0) 150 \"y\")"
  "ename 列表或 nil"
  "(at-structure:ai-steel-profile-double-draw \"L100x10\" '(0 0) 150 \"y\")"
  (setq d (at-structure:ai-steel-profile-double name gap axis))
  (if (null d)
      nil
      (progn
        (setq gap (cdr (assoc "gap" d))
              axis (cdr (assoc "axis" d)))
        (if (= axis "X")
            (append (at-structure:ai-steel-profile-draw name pt 0.0 layer)
                    (at-structure:ai-steel-profile-draw
                     name (list (+ (car pt) gap) (cadr pt)) 0.0 layer))
            (append (at-structure:ai-steel-profile-draw name pt 0.0 layer)
                    (at-structure:ai-steel-profile-draw
                     name (list (car pt) (+ (cadr pt) gap)) 0.0 layer))))))

;;; ---------------------------------------------------------------
;;; 交互入口（DCL 选型面板）
;;; ---------------------------------------------------------------

(setq at-structure:*steel-cats*
      '(("工字钢" . "I") ("槽钢" . "C") ("等边/不等边角钢" . "L")
        ("H型钢" . "H") ("方矩管" . "BOX") ("圆管" . "PIPE")
        ("圆钢" . "ROUND") ("冷弯C型钢" . "CCOLD") ("冷弯Z型钢" . "ZCOLD")))

(defun at-structure:steel-cat-index (kind / i res)
  "内部：类别对应的下拉序号（0 基）。"
  "Int"
  "(at-structure:steel-cat-index \"L\")"
  (setq i 0 res 0)
  (foreach c at-structure:*steel-cats*
    (if (= kind (cdr c)) (setq res i))
    (setq i (1+ i)))
  res)

(defun at-structure:steel-panel-fill (kind / names)
  "内部：填充型号列表框，返回型号表。"
  "字符串列表"
  "(at-structure:steel-panel-fill \"I\")"
  (setq names (at-structure:ai-steel-profile-list kind))
  (start_list "items")
  (foreach n names (add_list n))
  (end_list)
  names)

(defun at-structure:steel-profile-select (/ dcl_id cats names kind idx sel pt d)
  "交互入口：型材选型面板（DCL），选类别/型号后在图上插入截面与特性。
  DCL 不可用时退回命令行输入。"
  "ename 列表或 nil"
  "(at-structure:steel-profile-select)"
  (setq dcl_id (load_dialog "steel-panel.dcl"))
  (cond
    ((or (null dcl_id) (< dcl_id 0))
     ;; 非交互回退：只提示，不等待输入（agent 调用不会挂起）
     (princ (strcat "\nat-structure: 未找到 steel-panel.dcl（型材选型面板不可用）。"
                    "\n可用类别: I/C/L/H/BOX/PIPE/ROUND/CCOLD/ZCOLD"
                    "\n可直接用 (at-structure:ai-steel-profile-draw \"C20a\" pt 0.0 nil) 插入。"))
     nil)
    ((not (new_dialog "steel_panel" dcl_id))
     (unload_dialog dcl_id)
     (princ "\n对话框加载失败。")
     nil)
    (t
     (setq cats (mapcar 'car at-structure:*steel-cats*))
     (start_list "cat")
     (foreach c cats (add_list c))
     (end_list)
     (set_tile "cat" "0")
     (setq names (at-structure:steel-panel-fill "I"))
     (action_tile "cat"
                  "(setq idx (atoi $value))
                   (setq kind% (cdr (nth idx at-structure:*steel-cats*)))
                   (at-structure:steel-panel-fill kind%)")
     (setq ok nil)
     (action_tile "ins" "(setq ok T) (done_dialog 1)")
     (action_tile "cancel" "(done_dialog 0)")
     (setq sel (start_dialog))
     (unload_dialog dcl_id)
     (if (and (= sel 1)
              (setq idx (atoi (get_tile "items"))))
         (progn
           (setq kind (cdr (nth (atoi (get_tile "cat")) at-structure:*steel-cats*)))
           (setq names (at-structure:ai-steel-profile-list kind))
           (if (and names (< idx (length names)))
               (progn
                 (setq d (nth idx names))
                 (if (setq pt (getpoint "\n插入点: "))
                     (progn
                       (at-structure:ai-steel-profile-draw d pt 0.0 nil)
                       (at-structure:ai-steel-profile-text
                        d
                        (list (car pt)
                              (- (cadr pt) (* 12.0 (at-structure:num-scale)))
                              0.0)
                        nil nil))))))))))

(defun c:xcsel () "命令入口：型材选型面板。" (at-structure:steel-profile-select) (princ))

(princ)
