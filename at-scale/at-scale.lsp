;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @lisp 绘图比例（at-scale）
;; 复现三领设计 SLdesign 的「比例系统」（命令 HTBL）：
;;   - 全图统一绘图比例，保存到内核配置 @::draw-scale；
;;   - 按比例换算打印字高 / 符号尺寸；
;;   - 一键把比例应用到标注（DIMSCALE）、线型（LTSCALE）、填充、文字；
;;   - 专业画法：建筑短斜线 / 机械箭头 / 说明点标记。
;; 命令: C:HTBL / C:HT1-1 / C:HT1-100 / C:HTPRO
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:getdxf) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))

(@::define-config '@scale:dim-text 2.5 "标注文字打印高度(mm)，乘绘图比例后写入图面")
(@::define-config '@scale:hatch-base 1.0 "填充图案基准比例，乘绘图比例后用于新填充")

(@:add-menus
 '(("绘图比例"
    ("设置绘图比例 HTBL" "(at-scale:set-scale)")
    ("比例面板" "(at-scale:panel)")
    ("--" "--")
    ("全局按 1:1 绘图" "(at-scale:global-1-1)")
    ("全局按 1:100 绘图" "(at-scale:global-1-100)")
    ("按比例应用到标注/线型" "(at-scale:apply-all)")
    ("批量改 DIMSCALE" "(at-scale:ai-dims (pickset:to-list (ssget)) nil)")
    ("视口比例" "(at-scale:ai-viewport nil (@:get-config '@::draw-scale))")
    ("视口比例应用到图面" "(at-scale:ai-vp-apply nil \"dim\")")
    ("图框比例校验" "(at-scale:ai-check-frame nil)")
    ("--" "--")
    ("专业画法-建筑(短斜线)" "(at-scale:prof \"arch\")")
    ("专业画法-机械(箭头)" "(at-scale:prof \"mech\")")
    ("专业画法-说明(点标记)" "(at-scale:prof \"note\")"))))

;;; ---------------------------------------------------------------
;;; 基础：读取 / 设置 / 换算
;;; ---------------------------------------------------------------

(defun at-scale:get (/ s)
  "取当前绘图比例（1:100 返回 100.0）。
  返回值: Real，缺省 1.0。"
  "Real"
  "(at-scale:get) => 100.0"
  (setq s (@::get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) (* 1.0 s) 1.0))

(defun at-scale:ai-set (scale / s)
  "AI 入口：设置绘图比例（不修改图面），返回新的比例值。
  scale: 正实数，1:100 传 100；nil 时只查询。
  返回值: Real 或 nil。
  示例: (at-scale:ai-set 100)"
  "Real 或 nil"
  "(at-scale:ai-set 100) => 100.0"
  (cond
    ((null scale) (at-scale:get))
    ((not (numberp scale))
     (princ "at-scale: 比例必须是数值")
     nil)
    ((<= scale 0.0)
     (princ "at-scale: 比例必须大于 0")
     nil)
    (t
     (setq s (if (eq 'int (type scale)) (* 1.0 scale) scale))
     (@::set-config '@::draw-scale s)
     s)))

;;; ---------------------------------------------------------------
;;; 视口比例联动（布局视口内自动按视口比例换算）
;;; ---------------------------------------------------------------

(defun at-scale:vp-p (e / dat)
  "内部：判断 e 是否为有效布局视口（VIEWPORT 且 DXF 69>1，排除主视口）。"
  "T 或 nil"
  "(at-scale:vp-p (entlast))"
  (if (and (= 'ename (type e))
           (setq dat (entget e))
           (= "VIEWPORT" (cdr (assoc 0 dat)))
           (numberp (cdr (assoc 69 dat)))
           (> (cdr (assoc 69 dat)) 1))
      t
      nil))

(defun at-scale:vp-scale (vp / doc obj e r v cs dat)
  "内部：取视口比例 N（1:N，返回 N；2:1 返回 0.5），非布局视口返回 nil。
  vp: 视口 ename/nil（nil=当前活动视口，仅在布局视口内有效）。
  已加载 at-layout 时优先复用 @layout:vp-view 读取比例。"
  "Real 或 nil"
  "(at-scale:vp-scale nil)"
  (if vp
      (if (= 'ename (type vp))
          (setq e vp)
          (if (= 'vla-object (type vp))
              (progn
                (setq r (vl-catch-all-apply 'vlax-vla-object->ename (list vp)))
                (setq e (if (vl-catch-all-error-p r) nil r)))))
      (progn
        (setq doc (vl-catch-all-apply 'vla-get-activedocument
                                      (list (vlax-get-acad-object))))
        (setq obj (if (or (vl-catch-all-error-p doc) (null doc))
                      nil
                      (vl-catch-all-apply 'vla-get-activepviewport (list doc))))
        (if (and obj (not (vl-catch-all-error-p obj)))
            (progn
              (setq r (vl-catch-all-apply 'vlax-vla-object->ename (list obj)))
              (setq e (if (vl-catch-all-error-p r) nil r))))))
  (if (at-scale:vp-p e)
      (progn
        (setq cs nil)
        ;; 与 at-layout 协作：包已加载时复用其视口视图解析
        (if @layout:vp-view
            (progn
              (setq r (vl-catch-all-apply '@layout:vp-view (list e)))
              (if (and (not (vl-catch-all-error-p r))
                       (listp r)
                       (numberp (nth 4 r))
                       (> (nth 4 r) 0.0))
                  (setq cs (nth 4 r)))))
        (if (not (and (numberp cs) (> cs 0.0)))
            (progn
              (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
              (if (not (vl-catch-all-error-p obj))
                  (progn
                    (setq r (vl-catch-all-apply 'vla-get-customscale (list obj)))
                    (if (and (not (vl-catch-all-error-p r))
                             (numberp r) (> r 0.0))
                        (setq cs r))))))
        ;; 兜底：图纸空间视口高(41) / 模型视图高(45) = CustomScale
        (if (not (and (numberp cs) (> cs 0.0)))
            (progn
              (setq dat (entget e)
                    v (cdr (assoc 45 dat)))
              (if (and (numberp v) (> v 0.0)
                       (numberp (cdr (assoc 41 dat)))
                       (> (cdr (assoc 41 dat)) 0.0))
                  (setq cs (/ (cdr (assoc 41 dat)) (* 1.0 v))))))
        (if (and (numberp cs) (> cs 0.0))
            (/ 1.0 cs)
            nil))
      nil))

(defun at-scale:ai-h (mm / vs)
  "AI 入口：打印高度(mm)换算为图面字高。
  mm: 打印尺寸(mm)，nil 时取配置 @scale:dim-text。
  说明: 位于布局视口内时自动按当前视口比例 1:N 换算；否则用全局 @::draw-scale。
  返回值: Real（图面单位）。
  示例: 1:100 下 (at-scale:ai-h 2.5) => 250.0"
  "Real"
  "(at-scale:ai-h 2.5)"
  (setq vs (at-scale:vp-scale nil))
  (if (null mm) (setq mm (@::get-config '@scale:dim-text)))
  (if (numberp mm)
      (* 1.0 mm (if vs vs (at-scale:get)))
      (if vs vs (at-scale:get))))

(defun at-scale:ai-mm (len / vs)
  "AI 入口：图面长度换算为打印长度(mm)，ai-h 的逆运算。
  len: 图面长度；nil 时只返回当前比例。
  说明: 位于布局视口内时自动用当前视口比例 1:N；否则用全局 @::draw-scale。
  返回值: Real。
  示例: 1:100 下 (at-scale:ai-mm 250) => 2.5"
  "Real"
  "(at-scale:ai-mm 250)"
  (setq vs (at-scale:vp-scale nil))
  (if (numberp len)
      (/ (* 1.0 len) (if vs vs (at-scale:get)))
      (if vs vs (at-scale:get))))

;;; ---------------------------------------------------------------
;;; 应用到图面
;;; ---------------------------------------------------------------

(defun at-scale:scale-ents (ents code factor / res e v)
  "内部：把图元表中指定组码的数值乘以 factor，返回修改个数。
  ents: ename 列表；code: 组码（40 字高 / 41 填充比例）；factor: 系数。"
  "Int"
  "(at-scale:scale-ents (pickset:to-list (ssget)) 40 2.0)"
  (setq res 0)
  (foreach e ents
    (if (and (p:enamep e) (setq v (entity:getdxf e code)))
      (if (and (numberp v) (> v 0.0))
        (progn
          (entity:putdxf e code (* 1.0 v factor))
          (setq res (1+ res))))))
  res)

(defun at-scale:ai-apply (scale scope / old new factor scope% ents)
  "AI 入口：设置比例并把比例应用到图面，返回实际生效的比例。
  scale: 目标比例（1:100 传 100），nil 时只应用当前比例；
  scope: 应用范围：nil 或 \"dim\" = 标注+线型；
         \"ltype\" 仅线型；\"hatch\" 已有填充；\"text\" 已有文字；
         \"all\" 全部（会改动已有文字字高与填充比例）。
  说明: 已有填充按 新比例÷旧比例 缩放比例(41)，文字缩放字高(40)。
  返回值: Real 或 nil。
  示例: (at-scale:ai-apply 100 \"all\")"
  "Real 或 nil"
  "(at-scale:ai-apply 100 \"dim\")"
  (setq old (at-scale:get))
  (if (null (setq new (at-scale:ai-set scale)))
      nil
      (progn
        (setq factor (/ new old))
        (setq scope% (strcase (cond ((null scope) "DIM")
                                    ((eq 'str (type scope)) scope)
                                    (t "DIM"))))
        (if (member scope% '("DIM" "ALL"))
            (progn
              (setvar "DIMSCALE" new)
              (setvar "DIMTXT" (* 1.0 (@::get-config '@scale:dim-text)))))
        (if (member scope% '("DIM" "LTYPE" "ALL"))
            (progn
              (setvar "LTSCALE" new)
              (setvar "CELTSCALE" 1.0)))
        (if (and (/= 1.0 factor) (member scope% '("HATCH" "ALL")))
            (progn
              (setq ents (ssget "_X" '((0 . "HATCH"))))
              (if ents (at-scale:scale-ents (pickset:to-list ents) 41 factor))))
        (if (and (/= 1.0 factor) (member scope% '("TEXT" "ALL")))
            (progn
              (setq ents (ssget "_X" '((0 . "TEXT,MTEXT"))))
              (if ents (at-scale:scale-ents (pickset:to-list ents) 40 factor))))
        new)))

(defun at-scale:curve-len (ent / obj r)
  "内部：安全取图元长度，失败返回 0.0。"
  "Real"
  "(at-scale:curve-len (entlast))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (vl-catch-all-error-p obj)
      0.0
      (progn
        (setq r (vl-catch-all-apply 'vlax-curve-getDistAtParam
                                    (list obj (vlax-curve-getEndParam obj))))
        (if (or (vl-catch-all-error-p r) (null r)) 0.0 (* 1.0 r)))))

(defun at-scale:ai-total (ents / d)
  "AI 入口：汇总图元长度（直线/多段线/圆/弧/样条），返回实数。
  ents: ename 列表或选择集。
  返回值: Real，无有效图元返回 0.0。
  示例: (at-scale:ai-total (ssget))"
  "Real"
  "(at-scale:ai-total (ssget))"
  (setq d 0.0)
  (foreach e (if (eq 'pickset (type ents)) (pickset:to-list ents) ents)
    (if (p:enamep e) (setq d (+ d (at-scale:curve-len e)))))
  d)

;;; ---------------------------------------------------------------
;;; 专业画法（标注箭头样式）
;;; ---------------------------------------------------------------

(defun at-scale:make-block-line (name)
  "内部：创建 45 度短斜线块（标注建筑画法用，长度 2 个块单位）。"
  "块名或 nil"
  "(at-scale:make-block-line \"ARCHTICK\")"
  (if (tblsearch "block" name)
      nil
      (progn
        (entmake (list '(0 . "BLOCK") (cons 2 name) '(70 . 0)
                       '(10 0.0 0.0 0.0)))
        (entmake '((0 . "LINE") (100 . "AcDbEntity")
                   (8 . "0") (10 -1.0 -1.0 0.0) (11 1.0 1.0 0.0)))
        (entmake '((0 . "ENDBLK")))
        name)))

(defun at-scale:make-block-dot (name)
  "内部：创建实心小点块（标注说明画法用，半径 0.5 个块单位）。"
  "块名或 nil"
  "(at-scale:make-block-dot \"DIMDOT\")"
  (if (tblsearch "block" name)
      nil
      (progn
        (entmake (list '(0 . "BLOCK") (cons 2 name) '(70 . 0)
                       '(10 0.0 0.0 0.0)))
        (entmake '((0 . "SOLID") (100 . "AcDbEntity") (8 . "0")
                   (10 -0.5 0.0 0.0) (11 0.0 0.5 0.0)
                   (12 0.5 0.0 0.0) (13 0.0 -0.5 0.0)))
        (entmake '((0 . "ENDBLK")))
        name)))

(defun at-scale:ai-prof (mode / m)
  "AI 入口：切换专业画法的标注箭头样式，返回生效的模式字符串。
  mode: \"arch\" 建筑短斜线 / \"mech\" 机械实心箭头 / \"note\" 说明小圆点。
  返回值: \"ARCH\" / \"MECH\" / \"NOTE\"，参数无效返回 nil。
  示例: (at-scale:ai-prof \"arch\")"
  "字符串或 nil"
  "(at-scale:ai-prof \"arch\")"
  (setq m (strcase (if (eq 'str (type mode)) mode "")))
  (cond
    ((= m "ARCH")
     (at-scale:make-block-line "ARCHTICK")
     (setvar "DIMBLK" "ARCHTICK")
     (setvar "DIMBLK1" "ARCHTICK")
     (setvar "DIMBLK2" "ARCHTICK")
     (setvar "DIMTSZ" 0.0)
     m)
    ((= m "MECH")
     (setvar "DIMBLK" ".")
     (setvar "DIMBLK1" ".")
     (setvar "DIMBLK2" ".")
     (setvar "DIMTSZ" 0.0)
     m)
    ((= m "NOTE")
     (at-scale:make-block-dot "DIMDOT")
     (setvar "DIMBLK" "DIMDOT")
     (setvar "DIMBLK1" "DIMDOT")
     (setvar "DIMBLK2" "DIMDOT")
     (setvar "DIMTSZ" 0.0)
     m)
    (t
     (princ "at-scale: 画法只能是 arch / mech / note")
     nil)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-scale:parse-scale (str / pos num)
  "内部：解析比例字符串，支持 \"100\"、\"1:100\"、\"1：100\"，失败返回 nil。"
  "Real 或 nil"
  "(at-scale:parse-scale \"1:100\") => 100.0"
  (if (numberp str)
      (if (> str 0.0) (* 1.0 str) nil)
      (progn
        (setq str (vl-string-trim " " (if (eq 'str (type str)) str "")))
        (setq pos (vl-string-search ":" str))
        (if (null pos) (setq pos (vl-string-search "：" str)))
        (if pos (setq str (vl-string-trim " " (substr str (+ pos 2)))))
        (setq num (atof str))
        (if (> num 0.0) num nil))))

(defun at-scale:fmt (val)
  "内部：数值转简洁字符串（去掉多余小数）。"
  "字符串"
  "(at-scale:fmt 100.0) => \"100\""
  (if (numberp val)
      (if (= val (fix val))
          (itoa (fix val))
          (rtos val 2 2))
      "0"))

(defun at-scale:set-scale (/ s)
  "交互入口：输入绘图比例（1:100 输入 100 或 1:100），应用到标注/线型。"
  "Real 或 nil"
  "(at-scale:set-scale)"
  (setq s (getstring (strcat "\n绘图比例 1:<" (at-scale:fmt (at-scale:get)) ">: ")))
  (cond
    ((= s "") (at-scale:ai-apply nil "dim"))
    ((setq s (at-scale:parse-scale s)) (at-scale:ai-apply s "dim"))
    (t (princ "\n比例无效。") nil)))

(defun at-scale:apply-all (/ r)
  "交互入口：按当前比例应用到标注、线型、填充、文字（可撤销）。"
  "Real 或 nil"
  "(at-scale:apply-all)"
  (command "_.UNDO" "Begin")
  (setq r (at-scale:ai-apply nil "all"))
  (command "_.UNDO" "End")
  r)

(defun at-scale:global-1-1 (/)
  "交互入口：全局按 1:1 绘图（比例置 1 并应用到标注/线型）。"
  "Real 或 nil"
  "(at-scale:global-1-1)"
  (at-scale:ai-apply 1 "dim"))

(defun at-scale:global-1-100 (/)
  "交互入口：全局按 1:100 绘图（比例置 100 并应用到标注/线型）。"
  "Real 或 nil"
  "(at-scale:global-1-100)"
  (at-scale:ai-apply 100 "dim"))

(defun at-scale:info (/)
  "交互入口：显示当前比例、换算后的字高与填充比例。"
  "Real"
  "(at-scale:info)"
  (princ (strcat "\n当前绘图比例 1:" (at-scale:fmt (at-scale:get))
                 "  标注字高 " (at-scale:fmt (at-scale:ai-h nil)) " 图面单位"
                 "  填充基准 " (at-scale:fmt (* 1.0 (@::get-config '@scale:hatch-base)
                                              (at-scale:get)))))
  (at-scale:get))

(defun at-scale:prof (/ m)
  "交互入口：切换专业画法（建筑/机械/说明）。"
  "字符串或 nil"
  "(at-scale:prof)"
  (setq m (getstring "\n画法 [建筑(A)/机械(M)/说明(N)] <建筑>: "))
  (at-scale:ai-prof (cond ((= (strcase m) "M") "mech")
                          ((= (strcase m) "N") "note")
                          (t "arch"))))

(defun c:htbl () "命令入口：设置绘图比例。" (at-scale:set-scale) (princ))
(defun c:ht1-1 () "命令入口：全局按 1:1 绘图。" (at-scale:global-1-1) (princ))
(defun c:ht1-100 () "命令入口：全局按 1:100 绘图。" (at-scale:global-1-100) (princ))
(defun c:htpro () "命令入口：切换专业画法。" (at-scale:prof) (princ))

(princ)
