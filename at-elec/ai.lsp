;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-elec AI 入口：无交互的负荷统计、设备统计、回路编号、电缆标注
;; 供 MCP eval_lisp / Agent 直接调用，不依赖 ssget/getstring/entsel。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null p:enamep) (require 'p:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:make-text) (require 'entity:*))
(if (null curve:midpoint) (require 'curve:*))
(if (null layer:make) (require 'layer:*))

;;; 选择集/图元统一转成 ename 列表
(defun @elec:sel-list (sel)
  "把选择集、单个 ename 或 ename 列表统一为 ename 列表。"
  "ename 列表或 nil"
  "(at-elec:sel-list (ssget))"
  (cond
    ((null sel) nil)
    ((p:picksetp sel) (pickset:to-list sel))
    ((p:enamep sel) (list sel))
    ((p:ename-listp sel) sel)
    (t nil)))

(defun @elec:draw-scale (/ s)
  "取当前出图比例，缺失时返回 1.0。"
  "Real"
  "(@elec:draw-scale)"
  (setq s (@:get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) s 1.0))

(defun @elec:block-attrib (blk tag / att val)
  "按标记读取普通块属性值，找不到返回 nil。"
  "字符串或 nil"
  "(@elec:block-attrib (car (entsel)) \"功率\")"
  (setq att (entnext blk))
  (while (and att (= "ATTRIB" (entity:getdxf att 0)))
    (if (= tag (entity:getdxf att 2))
        (setq val (entity:getdxf att 1)))
    (setq att (entnext att)))
  val)

(defun @elec:block-watt (blk / v)
  "读取设备块的功率：优先动态属性“功率”，其次普通块属性“功率”。"
  "Real 或 nil"
  "(at-elec:block-watt (car (entsel)))"
  (if (p:enamep blk)
      (progn
        (setq v (vl-catch-all-apply 'block:get-dynprop (list blk "功率")))
        (if (vl-catch-all-error-p v) (setq v nil))
        (if (null v) (setq v (@elec:block-attrib blk "功率")))
        (if (null v) (setq v (@elec:block-attrib blk "POWER")))
        (cond
          ((null v) nil)
          ((numberp v) v)
          ((and (stringp v) (> (strlen v) 0)) (atof v))
          (t nil)))
      nil))

(defun @elec:stat-load (ents / total count watt k)
  "统计设备块负荷，返回 ((\"count\" . n) (\"total\" . w) (\"demand\" . w) (\"factor\" . k))。"
  "点对表"
  "(at-elec:stat-load (pickset:to-list (ssget '((0 . \"INSERT\")))))"
  (setq k (@:get-config '@elec:demand-factor))
  (if (or (null k) (not (numberp k))) (setq k 0.7))
  (setq total 0.0 count 0)
  (foreach blk (if (p:ename-listp ents) ents nil)
    (if (setq watt (@elec:block-watt blk))
        (progn
          (setq total (+ total watt))
          (setq count (1+ count)))))
  (list (cons "count" count)
        (cons "total" total)
        (cons "demand" (* total k))
        (cons "factor" k)))

(defun @elec:stat-equip (ents / names)
  "按块真实名称统计设备数量，返回 ((名称 . 数量) ...)，按名称排序。"
  "点对表"
  "(at-elec:stat-equip (pickset:to-list (ssget '((0 . \"INSERT\")))))"
  (setq names (vl-remove nil
                         (mapcar 'block:get-effectivename
                                 (if (p:ename-listp ents) ents nil))))
  (if names
      (vl-sort (stat:stat names) '(lambda (a b) (< (car a) (car b))))
      nil))

(defun @elec:ai-load-stat (sel / ents)
  "AI 入口：统计设备块负荷，sel 为选择集/ename/ename 列表；nil 表示全图 INSERT。
  返回 ((\"count\" . n) (\"total\" . w) (\"demand\" . w) (\"factor\" . k))。
  示例: (@elec:ai-load-stat (ssget '((0 . \"INSERT\"))))"
  "点对表"
  "(@elec:ai-load-stat nil)"
  (setq ents
        (if (null sel)
            (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
            (@elec:sel-list sel)))
  (@elec:stat-load ents))

(defun @elec:ai-equip-stat (sel / ents)
  "AI 入口：按块名统计设备数量；sel 为 nil 时统计全图 INSERT。
  返回 ((名称 . 数量) ...)，无设备返回 nil。"
  "点对表或 nil"
  "(@elec:ai-equip-stat nil)"
  (setq ents
        (if (null sel)
            (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
            (@elec:sel-list sel)))
  (@elec:stat-equip ents))

(defun @elec:circut-norm-dir (dir / d)
  "内部：规范化编号方向，返回 \"above\"/\"below\"/\"along\"（缺省 above）。"
  "字符串"
  "(@elec:circut-norm-dir \"A\")"
  (setq d (strcase (if (stringp dir) (vl-string-trim " \t" dir) "")))
  (cond
    ((member d '("BELOW" "B" "DOWN" "下方")) "below")
    ((member d '("ALONG" "L" "LINE" "沿线")) "along")
    (t "above")))

(defun @elec:circut-ensure-layer (lay / nm)
  "内部：确保编号图层存在，返回图层名（空串表示不改图层）。"
  "字符串"
  "(@elec:circut-ensure-layer \"ELEC-CIRCUIT\")"
  (setq nm (if (stringp lay) (vl-string-trim " \t" lay) ""))
  (if (/= nm "")
      (progn
        (if (null layer:make) (require 'layer:*))
        (if (null (tblsearch "layer" nm))
            (layer:make nm 7 nil nil))
        nm)
    ""))

(defun @elec:circut-tangent (ent / pts p1 p2 pn ang)
  "内部：取曲线近起点切向角（弧度，规范化到 [-pi/2,pi/2]），失败返回 0.0。"
  "实数"
  "(@elec:circut-tangent (car (entsel)))"
  (setq pts (vl-catch-all-apply 'curve:get-points (list ent)))
  (if (vl-catch-all-error-p pts) (setq pts nil))
  (setq p1 (car pts))
  (if p1
      (foreach pn (cdr pts)
        (if (and (null p2)
                 (> (distance (list (car p1) (cadr p1))
                              (list (car pn) (cadr pn)))
                    1e-6))
            (setq p2 pn))))
  (if (and p1 p2)
      (progn
        (setq ang (angle p1 p2))
        (cond
          ((> ang (* 1.5 pi)) (setq ang (- ang (* 2 pi))))
          ((> ang (* 0.5 pi)) (setq ang (- ang pi))))
        ang)
    0.0))

(defun @elec:circut-group-free (grps name / base nm i hit)
  "内部：返回组集合中未占用的组名（重名追加 -1/-2…）。"
  "字符串"
  "(@elec:circut-group-free (vla-get-Groups (vla-get-ActiveDocument (vlax-get-acad-object))) \"WL-01\")"
  (setq base (if (and (stringp name)
                      (/= (vl-string-trim " \t" name) ""))
                 (vl-string-trim " \t" name)
               "ELEC-CIRCUIT"))
  (setq nm base
        i 1
        hit (vl-catch-all-apply 'vla-Item (list grps base)))
  (while (and (not (vl-catch-all-error-p hit)) (< i 500))
    (setq nm (strcat base "-" (itoa i))
          i (1+ i)
          hit (vl-catch-all-apply 'vla-Item (list grps nm))))
  nm)

(defun @elec:circut-group-add (ents name / doc grps grp nm arr i res)
  "内部：把回路线与编号文字编成组，成功返回组名，失败返回 nil。"
  "字符串或 nil"
  "(@elec:circut-group-add (list ename1 ename2) \"WL-01\")"
  (if (and ents (>= (length ents) 2))
      (progn
        (setq doc (vl-catch-all-apply 'vla-get-ActiveDocument
                                      (list (vlax-get-acad-object))))
        (if (vl-catch-all-error-p doc) (setq doc nil))
        (if doc
            (setq grps (vl-catch-all-apply 'vla-get-Groups (list doc))))
        (if (and grps (not (vl-catch-all-error-p grps)))
            (progn
              (setq nm (@elec:circut-group-free grps name))
              (setq arr (vlax-make-safearray
                         vlax-vbObject (cons 0 (1- (length ents))))
                    i 0)
              (foreach e ents
                (vlax-safearray-put-element
                 arr i (vlax-ename->vla-object e))
                (setq i (1+ i)))
              (setq grp (vl-catch-all-apply 'vla-Add (list grps nm)))
              (if (vl-catch-all-error-p grp)
                  nil
                (progn
                  (setq res (vl-catch-all-apply
                             'vla-AppendItems (list grp arr)))
                  (if (vl-catch-all-error-p res)
                      (progn
                        (vl-catch-all-apply 'vla-Delete (list grp))
                        nil)
                    nm))))
          nil))
    nil))

(defun @elec:circut-numbering-core
    (sel prefix start offset dir lay group-p
     / ents num pt txt style cur-off cur-dir cur-lay cur-group
       size ang place txtstr)
  "回路线编号核心：支持偏移/方向/图层/编组，返回编号数量。
  sel 为选择集/ename/ename 列表；prefix/start 为 nil 时取配置；
  offset 为 nil 时取 @elec:circut-offset（缺省 200）；
  dir 为 \"above\"/\"below\"/\"along\"，nil 时取 @elec:circut-direction；
  lay 为 nil 时取 @elec:circut-layer（空串=不改图层）；
  group-p 为 nil 时取 @elec:circut-group；编号文字与该回路线自动编组。
  示例: (@elec:circut-numbering-core (ssget '((0 . \"LINE\"))) \"WL\" 1 200 \"above\" \"ELEC-CIRCUIT\" T)"
  "整数"
  "(@elec:circut-numbering-core (ssget '((0 . \"LINE\"))) \"WL\" 1 nil nil nil nil)"
  (setq ents (@elec:sel-list sel))
  (if (null prefix) (setq prefix (@:get-config '@elec:circut-prefix)))
  (if (null start) (setq start (@:get-config '@elec:circut-start)))
  (if (null start) (setq start 1))
  (setq cur-off (if (numberp offset) offset (@:get-config '@elec:circut-offset)))
  (if (or (null cur-off) (not (numberp cur-off))) (setq cur-off 200.0))
  (if (< cur-off 0.0) (setq cur-off (- cur-off)))
  (setq cur-dir (@elec:circut-norm-dir
                 (if (null dir) (@:get-config '@elec:circut-direction) dir)))
  (setq cur-lay (@elec:circut-ensure-layer
                 (if (null lay) (@:get-config '@elec:circut-layer) lay)))
  (setq cur-group (if (null group-p) (@:get-config '@elec:circut-group) group-p))
  (if (or (null ents) (null prefix))
      (progn (princ "at-elec: 没有可编号的曲线") 0)
      (progn
        (setq num start)
        (setq style (if (tblsearch "style" "mm") "mm" (getvar "textstyle")))
        (setq size (* (@elec:draw-scale) 2.5))
        (foreach ent ents
          (if (and (p:enamep ent)
                   (member (entity:getdxf ent 0)
                           '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "SPLINE"
                             "CIRCLE" "ELLIPSE" "MLINE")))
              (progn
                (setq pt (curve:midpoint ent))
                (if pt
                    (progn
                      (setq txtstr (strcat prefix "-"
                                           (string:number-format
                                            (itoa num) 2 0 "0")))
                      (cond
                        ((= cur-dir "below")
                         (setq ang 0.0
                               place (polar pt (* 1.5 pi) cur-off)))
                        ((= cur-dir "along")
                         (setq ang (@elec:circut-tangent ent)
                               place (polar pt (+ ang (* 0.5 pi)) cur-off)))
                        (t
                         (setq ang 0.0
                               place (polar pt (* 0.5 pi) cur-off))))
                      (setq txt (entity:make-text txtstr place size
                                                  ang 0.72 0 style))
                      (if txt
                          (progn
                            (if (/= cur-lay "")
                                (entity:putdxf txt 8 cur-lay))
                            (if cur-group
                                (@elec:circut-group-add (list ent txt) txtstr))
                            (setq num (1+ num)))))))))
        (@:set-config '@elec:circut-start num)
        (- num start))))

(defun @elec:ai-circut-numbering (sel prefix start)
  "AI 入口：给曲线回路编号，返回编号数量（无交互）。
  sel 为选择集/ename/ename 列表；prefix 为 nil 时取配置；start 为 nil 时取配置。
  方向/偏移/图层/编组取配置 @elec:circut-direction / offset / layer / group，
  编号文字自动放入指定图层并与回路线编组；可用 @elec:circut-numbering-core 覆盖。
  示例: (@elec:ai-circut-numbering (ssget '((0 . \"*line\"))) \"WL\" 1)"
  "整数"
  "(@elec:ai-circut-numbering (ssget '((0 . \"*line\"))) \"WL\" 1)"
  (@elec:circut-numbering-core sel prefix start nil nil nil nil))

(defun @elec:ai-cable-label (ent cable-type / pts pt ang len txt style)
  "AI 入口：给一条曲线标注电缆型号，返回文字 ename；失败 nil。
  示例: (@elec:ai-cable-label (car (entsel)) \"YJV-3x2.5+1x1.5\")"
  "ename 或 nil"
  "(@elec:ai-cable-label (car (entsel)) \"YJV-3x2.5\")"
  (if (and (p:enamep ent) cable-type (setq pts (curve:get-points ent)))
      (progn
        (if (null (tblsearch "layer" (@:get-config '@elec:cable-layer)))
            (layer:make (@:get-config '@elec:cable-layer) 3 nil nil))
        (setq ang (if (cadr pts) (angle (car pts) (cadr pts)) 0.0))
        (setq len (if (cadr pts) (distance (car pts) (cadr pts)) 0.0))
        (setq pt (polar (car pts) ang (* 0.3 len)))
        (setq style (if (tblsearch "style" "mm") "mm" (getvar "textstyle")))
        (setq txt
              (entity:make-text cable-type pt
                                (* (@elec:draw-scale) 2.0)
                                ang 0.72 0 style))
        (if txt
            (progn
              (entity:putdxf txt 8 (@:get-config '@elec:cable-layer))
              txt)
            nil))
      (progn (princ "at-elec: 无效图元或电缆型号为空") nil)))
