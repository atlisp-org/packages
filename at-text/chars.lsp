;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @lisp 文本 - 字符系统 chars.lsp
;; 复现三领设计 SLdesign「字符系统」「屏幕选字」「文字箭头」「选线写字符」：
;;   - 数字 / 钢筋 / 标高 / 单位 / 特殊符号字符表，AI 可直接取用并插入；
;;   - 屏幕选字：按拾取位置从已有文字中取字符；
;;   - 文字属性批量修改（字高/角度/宽度/样式）；
;;   - 沿曲线写字符；
;;   - 文字箭头。
;; 命令: C:SLCHAR / C:SLSUBSTR / C:CHTH / C:CHHANG / C:XZLINE / C:TXTJT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-text) (require 'entity:*))
(if (null entity:gettextbox) (require 'entity:*))
(if (null text:get-mtext) (require 'text:*))
(if (null string:s2l-ansi) (require 'string:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))

(@:define-config '@text:char-cats
  "num,bar,elev,sym,unit"
  "字符系统类别顺序：num 数字 / bar 钢筋 / elev 标高 / sym 符号 / unit 单位")

(@:add-menus
 '(("文本"
    ("字符系统" "(@text:char-panel)")
    ("屏幕选字" "(@text:substr-pick)")
    ("--" "--")
    ("批量改字高" "(@text:text-height)")
    ("批量改字角度" "(@text:text-angle)")
    ("批量改字宽" "(@text:text-width)")
    ("批量换文字样式" "(@text:text-style)")
    ("--" "--")
    ("选线写字符" "(@text:text-along)")
    ("文字加箭头" "(@text:text-arrow)"))))

;;; ---------------------------------------------------------------
;;; 字符表
;;; ---------------------------------------------------------------

(setq @text:*chars*
  (list
   ;; 数字
   '("num"  "0" "0") '("num"  "1" "1") '("num"  "2" "2")
   '("num"  "3" "3") '("num"  "4" "4") '("num"  "5" "5")
   '("num"  "6" "6") '("num"  "7" "7") '("num"  "8" "8")
   '("num"  "9" "9")
   ;; 钢筋（%%130~%%133 = Ⅰ~Ⅳ 级，%%c = 直径）
   '("bar"  "Ⅰ" "%%130") '("bar"  "Ⅱ" "%%131")
   '("bar"  "Ⅲ" "%%132") '("bar"  "Ⅳ" "%%133")
   '("bar"  "Φ" "%%c")   '("bar"  "⌀" "%%c")
   '("bar"  "一级" "%%130") '("bar" "二级" "%%131")
   '("bar"  "三级" "%%132") '("bar" "四级" "%%133")
   ;; 标高
   '("elev" "+/-0.000" "%%p0.000") '("elev" "+/-0.00" "%%p0.00")
   '("elev" "+/-0.100" "%%p0.100") '("elev" "+/-0.050" "%%p0.050")
   '("elev" "-0.000" "-0.000")    '("elev" "绝对" "%%p0.000")
   ;; 单位
   '("unit" "m²" "m²") '("unit" "m³" "m³") '("unit" "mm" "mm")
   '("unit" "cm" "cm") '("unit" "kg" "kg") '("unit" "kN" "kN")
   '("unit" "MPa" "MPa") '("unit" "°" "%%d") '("unit" "%" "%")
   ;; 符号
   '("sym" "±" "%%p") '("sym" "°" "%%d") '("sym" "⌀" "%%c")
   '("sym" "×" "×") '("sym" "÷" "÷") '("sym" "≈" "≈")
   '("sym" "≠" "≠") '("sym" "≥" "≥") '("sym" "≤" "≤")
   '("sym" "∽" "∽") '("sym" "⊥" "⊥") '("sym" "∥" "∥")
   '("sym" "∠" "∠") '("sym" "△" "△") '("sym" "○" "○")
   '("sym" "●" "●") '("sym" "□" "□") '("sym" "■" "■")
   '("sym" "☆" "☆") '("sym" "★" "★") '("sym" "→" "→")
   '("sym" "←" "←") '("sym" "↑" "↑") '("sym" "↓" "↓")
   '("sym" "⌒" "⌒") '("sym" "√" "√") '("sym" "∞" "∞")
   '("sym" "Σ" "Σ") '("sym" "№" "№") '("sym" "℃" "℃")
   '("sym" "①" "①") '("sym" "②" "②") '("sym" "③" "③")
   '("sym" "④" "④") '("sym" "⑤" "⑤") '("sym" "⑥" "⑥")))

(defun @text:ai-char (cat key / hit)
  "AI 入口：按类别与键取字符，返回可直接插入文字的字符串。
  cat: 类别 \"num\" \"bar\" \"elev\" \"unit\" \"sym\"；
       nil 时返回全部类别名列表。
  key: 类别内的键（字符表左侧标签，如 \"3\" \"Ⅰ\" \"+/-0.000\" \">=\"）；
       nil 时返回该类别的键列表。
  返回值: 字符串 / 键列表 / 类别列表 / nil。
  示例: (@text:ai-char \"bar\" \"三级\") => \"%%132\"
        (@text:ai-char \"sym\" nil)"
  "字符串 / 列表 / nil"
  "(@text:ai-char \"sym\" \">=\")"
  (cond
    ((null cat)
     (setq hit nil)
     (foreach r @text:*chars*
       (if (not (member (car r) hit)) (setq hit (append hit (list (car r)))))
     )
     hit)
    ((null key)
     (vl-remove nil
                (mapcar (function (lambda (r)
                                    (if (= (car r) cat) (cadr r))))
                        @text:*chars*)))
    (t
     (foreach r @text:*chars*
       (if (and (null hit) (= (car r) cat) (= (cadr r) key))
           (setq hit (caddr r))))
     (if hit hit (progn (princ "at-text: 未找到该字符") nil)))))

(defun @text:ai-char-table (/ res)
  "AI 入口：返回完整字符表，供面板/Agent 生成按钮。
  返回值: ((类别 标签 插入文本) ...)。
  示例: (@text:ai-char-table)"
  "list"
  "(@text:ai-char-table)"
  (setq res @text:*chars*)
  res)

(defun @text:ai-insert-char (pt cat key h layer / str ent)
  "AI 入口：在 pt 插入字符，返回 TEXT 图元。
  pt: 插入点；cat/key: 同 @text:ai-char；h: 字高（nil 取 2.5mmx比例）；
  layer: 图层名（nil 用当前图层）。
  示例: (@text:ai-insert-char '(0 0) \"bar\" \"三级\" nil nil)"
  "TEXT 图元或 nil"
  "(@text:ai-insert-char (getpoint) \"sym\" \">=\" 250 nil)"
  (cond
    ((null pt) (princ "@text: 插入字符 - 缺少插入点") nil)
    ((null (setq str (@text:ai-char cat key)))
     (princ "@text: 插入字符 - 字符无效") nil)
    (t
     (setq h (if (numberp h) h (@:scale 2.5)))
     (setq ent (entity:make-text str (list (car pt) (cadr pt) 0) h 0 1.0 0 "LB"))
     (if (and ent layer (/= layer ""))
         (progn
           (if (null (tblsearch "layer" layer)) (layer:make layer 7 nil nil))
           (entity:putdxf ent 8 layer)))
     ent)))

;;; ---------------------------------------------------------------
;;; 屏幕选字
;;; ---------------------------------------------------------------

(defun @text:ai-text-content (ent / typ)
  "内部：取文字内容（TEXT 用组码 1，MTEXT 去掉格式）。"
  "字符串或 nil"
  "(@text:ai-text-content (car (entsel)))"
  (setq typ (entity:getdxf ent 0))
  (cond
    ((= typ "TEXT") (entity:getdxf ent 1))
    ((= typ "MTEXT")
     (if (null text:get-mtext) (require 'text:*))
     (text:remove-fmt (text:get-mtext ent)))
    (t nil)))

(defun @text:ai-text-substr (ent start len / str n)
  "AI 入口：取文字的第 start 个字符起的 len 个字符（汉字按 1 个字符计）。
  ent: TEXT/MTEXT 图元；start: 起始位置（从 1 开始）；len: 取几个字符。
  返回值: 字符串，失败返回 nil。
  示例: (@text:ai-text-substr (car (entsel)) 2 3)"
  "字符串或 nil"
  "(@text:ai-text-substr (car (entsel)) 1 2)"
  (if (null string:s2l-ansi) (require 'string:*))
  (setq str (@text:ai-text-content ent))
  (cond
    ((or (null str) (= str "")) (princ "@text: 选字 - 文字为空") nil)
    ((not (and (numberp start) (numberp len)))
     (princ "@text: 选字 - 需要起始位置和长度") nil)
    (t
     (setq n (length (string:s2l-ansi str)))
     (if (> start n)
         (progn (princ "@text: 选字 - 起始位置超出文字长度") nil)
         (string:substr str start (min len (- (1+ n) start)))))))

(defun @text:ai-char-at (ent pt / box hl total ratio idx base)
  "AI 入口：屏幕选字——按点 pt 在文字上的横向位置取单个字符。
  ent: TEXT/MTEXT 图元；pt: 拾取点（二维/三维）。
  返回值: 单个字符字符串，失败返回 nil。
  示例: (@text:ai-char-at (car (entsel)) (getpoint))"
  "字符串或 nil"
  "(@text:ai-char-at (car (entsel)) (getpoint))"
  (if (null string:s2l-ansi) (require 'string:*))
  (setq box (vl-catch-all-apply 'textbox (list (entget ent))))
  (cond
    ((or (null pt) (vl-catch-all-error-p box) (null box))
     (princ "@text: 屏幕选字 - 无法定位文字框") nil)
    (t
     ;; textbox 返回相对插入点的偏移量，需要加上插入点
     (setq base (entity:getdxf ent 11))
     (if (or (null base) (equal base '(0.0 0.0 0.0)))
         (setq base (entity:getdxf ent 10)))
     (setq hl (- (car (cadr box)) (car (car box)))
           total (length (string:s2l-ansi (@text:ai-text-content ent))))
     (if (or (< hl 1e-9) (null base))
         (progn (princ "@text: 屏幕选字 - 文字框无效") nil)
         (progn
           (setq ratio (/ (- (car pt) (car base) (car (car box))) hl))
           (setq idx (1+ (fix (* ratio total))))
           (if (< idx 1) (setq idx 1))
           (if (> idx total) (setq idx total))
           (@text:ai-text-substr ent idx 1))))))

;;; ---------------------------------------------------------------
;;; 文字属性批量修改
;;; ---------------------------------------------------------------

(defun @text:to-ents (ents)
  "内部：选择集/单个图元/列表统一为 ename 列表。"
  "ename 列表或 nil"
  "(@text:to-ents (ssget))"
  (cond
    ((null ents) nil)
    ((eq 'pickset (type ents)) (pickset:to-list ents))
    ((p:enamep ents) (list ents))
    ((listp ents) (vl-remove-if-not 'p:enamep ents))
    (t nil)))

(defun @text:ai-text-props (ents h ang w style layer / n e typ)
  "AI 入口：批量修改文字属性，返回修改的图元个数。
  ents: 文字图元/选择集；h: 字高（nil 不改）；ang: 角度（弧度，nil 不改）；
  w: 宽度因子（nil 不改）；style: 文字样式名（nil 不改，不存在则创建）；
  layer: 图层名（nil 不改）。
  示例: (@text:ai-text-props (ssget) 250 0.0 0.8 \"Standard\" nil)"
  "Int"
  "(@text:ai-text-props (ssget) 250 nil nil nil nil)"
  (setq n 0)
  (foreach e (@text:to-ents ents)
    (setq typ (entity:getdxf e 0))
    (if (member typ '("TEXT" "MTEXT"))
        (progn
          (if (numberp h) (entity:putdxf e 40 h))
          (if (and (numberp ang) (= typ "TEXT")) (entity:putdxf e 50 ang))
          (if (and (numberp w) (= typ "TEXT")) (entity:putdxf e 41 w))
          (if (and style (/= style ""))
              (progn
                (if (null (tblsearch "style" style)) (entity:make-textstyle style))
                (entity:putdxf e 7 style)))
          (if (and layer (/= layer ""))
              (progn
                (if (null (tblsearch "layer" layer))
                    (layer:make layer 7 nil nil))
                (entity:putdxf e 8 layer)))
          (setq n (1+ n)))))
  n)

;;; ---------------------------------------------------------------
;;; 沿曲线写字符 / 文字箭头
;;; ---------------------------------------------------------------

(defun @text:ai-text-along (ent str spacing h offset / obj len i p par ang res)
  "AI 入口：沿曲线按间距写单个字符（字符随切线方向旋转），返回文字图元列表。
  ent: 曲线图元（LINE/ARC/CIRCLE/LWPOLYLINE/SPLINE/ELLIPSE）；
  str: 要写的字符串（逐字符排布）；spacing: 字符间距（图面单位）；
  h: 字高（nil 取 2.5mmx比例）；offset: 相对曲线的法向偏移（nil/0 = 在线上）。
  示例: (@text:ai-text-along (car (entsel)) \"A1A2A3\" 1000 250 300)"
  "ename 列表或 nil"
  "(@text:ai-text-along (car (entsel)) \"ABC\" 1000 250 0)"
  (if (null string:s2l-ansi) (require 'string:*))
  (setq obj (if (p:enamep ent)
                (vl-catch-all-apply 'vlax-ename->vla-object (list ent))))
  (cond
    ((or (null obj) (vl-catch-all-error-p obj))
     (princ "@text: 选线写字符 - 图元无效")
     nil)
    ((or (null str) (= str ""))
     (princ "@text: 选线写字符 - 缺少字符")
     nil)
    (t
     (setq len (vl-catch-all-apply 'vlax-curve-getDistAtParam
                                   (list obj (vlax-curve-getEndParam obj)))
           h (if (numberp h) h (@:scale 2.5))
           spacing (if (and (numberp spacing) (> spacing 0.0)) spacing (* 10.0 h))
           res nil
           i 0)
     (if (or (vl-catch-all-error-p len) (null len) (< len 1e-9))
         (progn (princ "@text: 选线写字符 - 曲线长度无效") nil)
         (progn
           (setq i 0)
           (foreach ch (string:to-list str "")
             (setq par (* i (/ spacing len)))
             (if (<= par 1.0)
                 (progn
                   (setq p (vlax-curve-getPointAtParam
                            obj
                            (+ (vlax-curve-getStartParam obj)
                               (* par (- (vlax-curve-getEndParam obj)
                                        (vlax-curve-getStartParam obj))))))
                   (setq ang (vlax-curve-getFirstDeriv
                              obj
                              (+ (vlax-curve-getStartParam obj)
                                 (* par (- (vlax-curve-getEndParam obj)
                                          (vlax-curve-getStartParam obj))))))
                   (setq ang (angle '(0 0 0) ang))
                   (if (and (numberp offset) (/= offset 0.0))
                       (setq p (polar p (+ ang (/ pi 2.0)) offset)))
                   (setq res (cons (entity:make-text ch p h ang 1.0 0 "M")
                                   res))))
             (setq i (1+ i)))
           (setq res (vl-remove nil (reverse res)))
           (if res res
               (progn (princ "@text: 选线写字符 - 未生成文字") nil)))))))

(defun @text:ai-text-arrow (ent pt len h layer / box c dir start res)
  "AI 入口：给文字加指向 pt 的箭头，返回 (箭头 引线 文字) 图元列表。
  ent: TEXT/MTEXT 图元；pt: 箭头所指位置；
  len: 引线长度（nil 由文字框到 pt 的距离决定）；h: 箭头宽度（nil 取 1.2mmx比例）；
  layer: 图层名（nil 用文字所在图层）。
  示例: (@text:ai-text-arrow (car (entsel)) '(0 0) nil nil nil)"
  "ename 列表或 nil"
  "(@text:ai-text-arrow (car (entsel)) (getpoint) nil nil nil)"
  (setq box (vl-catch-all-apply 'entity:getbox (list ent 0.0)))
  (cond
    ((or (null pt) (vl-catch-all-error-p box) (null box))
     (princ "@text: 文字加箭头 - 无法定位文字") nil)
    (t
     (setq c (point:mid (car box) (cadr box)))
     (setq dir (angle pt c))
     (setq h (if (numberp h) h (@:scale 1.2)))
     (setq start (if (and (numberp len) (> len 0.0))
                     (polar pt dir len)
                     (point:mid (car box) (cadr box))))
     (setq res (list (entity:make-arrow pt
                                        (polar pt dir (* 2.0 h))
                                        (* 0.8 h))
                     (entity:make-line pt start)))
     (setq res (vl-remove nil res))
     (if (and layer (/= layer ""))
         (foreach e res (entity:putdxf e 8 layer)))
     res)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun @text:char-panel (/ cat key pt)
  "交互入口：字符系统。选类别和键，在图上点取位置插入。"
  "TEXT 图元或 nil"
  "(@text:char-panel)"
  (setq cat (getstring "\n类别 [数字(N)/钢筋(B)/标高(E)/单位(U)/符号(S)] <S>: "))
  (setq cat (cond ((= (strcase cat) "N") "num")
                  ((= (strcase cat) "B") "bar")
                  ((= (strcase cat) "E") "elev")
                  ((= (strcase cat) "U") "unit")
                  (t "sym")))
  (princ (strcat "\n可用字符: " (string:from-list (@text:ai-char cat nil) " ")))
  (setq key (getstring T "\n输入字符键(直接输入即插入): "))
  (if (and (/= key "") (setq pt (getpoint "\n插入点: ")))
      (@text:ai-insert-char pt cat key nil (getvar "CLAYER"))))

(defun @text:substr-pick (/ ent pt res)
  "交互入口：屏幕选字。先选文字，再点取字符位置，返回该字符。"
  "字符串或 nil"
  "(@text:substr-pick)"
  (if (and (setq ent (car (entsel "\n选择文字: ")))
           (setq pt (getpoint "\n点取字符: ")))
      (progn
        (setq res (@text:ai-char-at ent pt))
        (if res (princ (strcat "\n选中字符: " res)))
        res)))

(defun @text:text-height (/ ents h)
  "交互入口：批量改字高。"
  "Int"
  "(@text:text-height)"
  (if (and (setq ents (ssget '((0 . "TEXT,MTEXT"))))
           (setq h (getdist "\n新字高: ")))
      (@text:ai-text-props ents h nil nil nil nil)))

(defun @text:text-angle (/ ents deg)
  "交互入口：批量改文字角度。"
  "Int"
  "(@text:text-angle)"
  (if (and (setq ents (ssget '((0 . "TEXT"))))
           (setq deg (getreal "\n新角度(度): ")))
      (@text:ai-text-props ents nil (* pi (/ deg 180.0)) nil nil nil)))

(defun @text:text-width (/ ents w)
  "交互入口：批量改文字宽度因子。"
  "Int"
  "(@text:text-width)"
  (if (and (setq ents (ssget '((0 . "TEXT"))))
           (setq w (getreal "\n新宽度因子 <1.0>: ")))
      (@text:ai-text-props ents nil nil w nil nil)))

(defun @text:text-style (/ ents sty)
  "交互入口：批量换文字样式。"
  "Int"
  "(@text:text-style)"
  (if (and (setq ents (ssget '((0 . "TEXT,MTEXT"))))
           (setq sty (getstring "\n文字样式名 <Standard>: ")))
      (@text:ai-text-props ents nil nil nil
                           (if (= sty "") "Standard" sty) nil)))

(defun @text:text-along (/ ent str spacing h off)
  "交互入口：选线写字符。"
  "ename 列表或 nil"
  "(@text:text-along)"
  (if (and (setq ent (car (entsel "\n选择曲线: ")))
           (setq str (getstring T "\n要写的字符: "))
           (setq spacing (getdist "\n字符间距 <10x字高>: "))
           (setq h (getdist "\n字高 <2.5mmx比例>: ")))
      (progn
        (setq off (getdist "\n法向偏移 <0>: "))
        (@text:ai-text-along ent str spacing h off))))

(defun @text:text-arrow (/ ent pt)
  "交互入口：文字加箭头。"
  "ename 列表或 nil"
  "(@text:text-arrow)"
  (if (and (setq ent (car (entsel "\n选择文字: ")))
           (setq pt (getpoint "\n箭头指向: ")))
      (@text:ai-text-arrow ent pt nil nil (entity:getdxf ent 8))))

(defun c:slchar () "命令入口：字符系统。" (@text:char-panel) (princ))
(defun c:slsubstr () "命令入口：屏幕选字。" (@text:substr-pick) (princ))
(defun c:chth () "命令入口：批量改字高。" (@text:text-height) (princ))
(defun c:chhang () "命令入口：批量改字角度。" (@text:text-angle) (princ))
(defun c:chhw () "命令入口：批量改字宽。" (@text:text-width) (princ))
(defun c:xzline () "命令入口：选线写字符。" (@text:text-along) (princ))
(defun c:txtjt () "命令入口：文字加箭头。" (@text:text-arrow) (princ))

(princ)
