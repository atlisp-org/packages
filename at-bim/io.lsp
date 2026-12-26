;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / io.lsp — M3-6 IFC 导出 / M3-4 JSON / M3-3 明细表 / M2-3 平面重绘
;; 全部从构件 LData 读取，不依赖 ACIS 几何反推。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; ---------------------------------------------------------------- 公共

;; ---- @lisp base 兼容层：老 base（无 perf/state）时安静降级 ----
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:state-save) '(SUBR USUBR)))
  (defun @:state-save (names) nil))
(if (not (member (type @:state-restore) '(SUBR USUBR)))
  (defun @:state-restore (saved) t))
(if (not (member (type @:view-save) '(SUBR USUBR)))
  (defun @:view-save () nil))
(if (not (member (type @:view-restore) '(SUBR USUBR)))
  (defun @:view-restore (saved) t))
;; ---------------------------------------------------------------------------

(defun at-bim:ifc-levels (/ raw out)
  "项目楼层转 IFC 需要的 ((ID 名称 标高) ...)；无楼层时给一层。"
  "list"
  "示例: (at-bim:ifc-levels)"
  (setq raw (at-bim:level-raw))
  (if (null raw)
      (setq raw (list (list (cons "ID" "L1") (cons "NAME" "一层") (cons "ELEV" 0.0)))))
  (setq out nil)
  (foreach l raw
    (setq out (append out (list (list (cdr (assoc "ID" l))
                                      (if (cdr (assoc "NAME" l))
                                          (cdr (assoc "NAME" l))
                                          (cdr (assoc "ID" l)))
                                      (if (cdr (assoc "ELEV" l))
                                          (cdr (assoc "ELEV" l))
                                          0.0))))))
  out)

(defun at-bim:density (mat)
  "按材质名估密度 kg/m³；未知返回 nil。"
  "实数或 nil"
  "示例: (at-bim:density \"C30\") => 2500.0"
  (cond ((null mat) nil)
        ((or (wcmatch (strcase mat) "*C[2-6]0*")
             (wcmatch (strcase mat) "*混凝土*")) 2500.0)
        ((or (wcmatch (strcase mat) "*钢*")
             (wcmatch (strcase mat) "*Q2*")
             (wcmatch (strcase mat) "*Q3*")) 7850.0)
        ((wcmatch (strcase mat) "*木*") 600.0)
        (T nil)))

(defun at-bim:qto-of (data en / cls p vol area len mat dens r d)
  "构件工程量：Area/Volume/Length/Weight，写进 PSet 供 3d-viewer 的 BOM 使用。"
  "alist"
  "示例: (at-bim:qto-of (at-bim:get-data (car (entsel))) (car (entsel)))"
  (setq cls (cdr (assoc "CLASS" data))
        p (cdr (assoc "PARAMS" data)))
  (setq area (/ (at-bim:poly-area (cdr (assoc "OUTLINE" data))) 1000000.0))
  (cond
    ;; 空间只有占位矩形，体积按面积×净高
    ((and (equal cls "SPACE") (cdr (assoc "H" p)))
     (setq vol (* area (/ (cdr (assoc "H" p)) 1000.0))))
    ;; 管线只注册了最后一段圆柱，体积按 πr²×总长
    ((equal cls "PIPE")
     (setq d (cdr (assoc "D" p)))
     (setq vol (* pi (/ d 2.0) (/ d 2.0) (at-bim:path-len (cdr (assoc "PTS" p))))))
    ;; 设备是 INSERT，按包围盒面积 × 高度
    ((equal cls "EQUIPMENT")
     (setq vol (* area (cdr (assoc "H" p)))))
    (T
     (setq vol (vl-catch-all-apply 'vla-get-Volume (list (vlax-ename->vla-object en))))
     (if (vl-catch-all-error-p vol)
         (setq vol nil)
         (setq vol (/ vol 1000000000.0)))))
  (cond ((equal cls "BEAM")
         (setq len (distance (cdr (assoc "P1" p)) (cdr (assoc "P2" p)))))
        ((equal cls "PIPE")
         (setq len (at-bim:path-len (cdr (assoc "PTS" p)))))
        ((equal cls "WALL")
         (setq len (at-bim:path-len (cdr (assoc "PTS" p))))))
  (setq mat (cdr (assoc "MATERIAL" data))
        dens (at-bim:density mat))
  (setq r (list (cons "Area" area)))
  (if vol (setq r (cons (cons "Volume" vol) r)))
  (if len (setq r (cons (cons "Length" (float len)) r)))
  (if (and vol dens) (setq r (cons (cons "Weight" (* vol dens)) r)))
  r)

(defun at-bim:ensure-asset-id (en data / id)
  "取构件资产 ID（数字孪生映射用）；没有则生成 ATBIM-<构件ID> 并回写 LData。"
  "更新后的 data"
  "示例: (at-bim:ensure-asset-id (car (entsel)) (at-bim:get-data (car (entsel))))"
  (setq id (cdr (assoc "ASSETID" data)))
  (if id
      data
      (progn
        (setq id (strcat "ATBIM-" (cdr (assoc "ID" data))))
        (setq data (cons (cons "ASSETID" id) data))
        (at-bim:set-data en data)
        data)))

(defun at-bim:pset-of (data / cls p r pset area h name asset pr)
  "构件属性集：内置 ElementId/Type/Level + 用户 PSet；SPACE 追加房间名/面积/净高。
写入前先剔除用户 PSet 里同名的键，避免 IfcPropertySet 出现重复属性名（EXPRESS 规则）。"
  "alist"
  "示例: (at-bim:pset-of (at-bim:get-data (car (entsel))))"
  (setq cls (cdr (assoc "CLASS" data))
        p (cdr (assoc "PARAMS" data)))
  (setq pset (vl-remove-if
              (function (lambda (x)
                          (member (car x) '("ElementId" "ElementType" "Level"
                                            "AssetID" "SpaceID"
                                            "RoomName" "RoomArea" "RoomHeight"
                                            "ProgressPhase" "ProgressStatus"
                                            "ProgressPercent" "ProgressStart"
                                            "ProgressEnd"))))
              (cdr (assoc "PSET" data))))
  (setq asset (cdr (assoc "ASSETID" data)))
  (setq r (append (list (cons "ElementId" (cdr (assoc "ID" data)))
                        (cons "ElementType" (cdr (assoc "TYPE" data)))
                        (cons "Level" (cdr (assoc "LEVEL" data))))
                  (if asset (list (cons "AssetID" asset)) nil)
                  pset))
  ;; 进度/4D 字段（PROGRESS 子 alist）导出为 PSet 属性
  (setq pr (cdr (assoc "PROGRESS" data)))
  (if pr
      (progn
        (if (assoc "phase" pr)
            (setq r (cons (cons "ProgressPhase" (cdr (assoc "phase" pr))) r)))
        (if (assoc "status" pr)
            (setq r (cons (cons "ProgressStatus" (cdr (assoc "status" pr))) r)))
        (if (assoc "percent" pr)
            (setq r (cons (cons "ProgressPercent" (cdr (assoc "percent" pr))) r)))
        (if (assoc "start" pr)
            (setq r (cons (cons "ProgressStart" (cdr (assoc "start" pr))) r)))
        (if (assoc "end" pr)
            (setq r (cons (cons "ProgressEnd" (cdr (assoc "end" pr))) r)))))
  (if (equal cls "SPACE")
      (progn
        (setq area (cdr (assoc "AREA" p))
              h (cdr (assoc "H" p))
              name (cdr (assoc "NAME" p)))
        (if (and area (> area 0.0))
            (setq r (cons (cons "RoomArea" (/ area 1000000.0)) r)))
        (if (and h (> h 0.0))
            (setq r (cons (cons "RoomHeight" (/ h 1000.0)) r)))
        (if (and name (/= name ""))
            (setq r (cons (cons "RoomName" name) r)))))
  r)

(defun at-bim:export-wall-openings (wall-ifc level data
                                   / params op box oid n pset fill owner)
  "把墙 LData 里的洞口导出为 IfcOpeningElement + IfcDoor/IfcWindow。
洞口的 PSet（门窗编号、防火等级等）同时挂到洞口和门窗实体。"
  "洞口数"
  (setq params (cdr (assoc "PARAMS" data)))
  (setq n 0
        owner (at-bim:ctx-get "OWNER"))
  (foreach op (cdr (assoc "OPENINGS" data))
    (setq box (at-bim:opening-box params (cdr (assoc "PT" op))
                                  (cdr (assoc "W" op)) (cdr (assoc "H" op))
                                  (cdr (assoc "SILL" op))))
    (if box
        (progn
          (setq oid (at-bim:ifc-opening level (cdr (assoc "ID" op))
                                        (car box) (cadr box)
                                        (cdr (assoc "H" op)) wall-ifc))
          (if oid
              (progn
                (setq pset (cdr (assoc "PSET" op)))
                (if (and pset (> (length pset) 0))
                    (at-bim:ifc-relpset owner oid
                                        (at-bim:ifc-pset owner "Pset_AtBim" pset)))
                (setq fill (at-bim:ifc-fill level (cdr (assoc "ID" op))
                                            (if (equal (cdr (assoc "KIND" op)) "WINDOW")
                                                "WINDOW" "DOOR")
                                            (car box) (cadr box) (cdr (assoc "H" op))
                                            (cdr (assoc "W" op)) oid
                                            (cdr (assoc "TypeMark" pset))))
                (if (and fill pset (> (length pset) 0))
                    (at-bim:ifc-relpset owner fill
                                        (at-bim:ifc-pset owner "Pset_AtBim" pset)))
                (setq n (1+ n)))))))
  n)

;;; ---------------------------------------------------------------- IFC

(defun at-bim:ifc-stair-entity (level name p1 p2 width steps rise z opts
                                / sp dir nrm run h tread prof2 i plc axis ref pt
                                prof solid shape el owner)
  "楼梯专用导出：侧面踏步轮廓沿梯段宽方向拉伸，几何是真实台阶而不是包围盒。"
  "实体 ID"
  "示例: (at-bim:ifc-stair-entity \"L1\" \"T-01\" p1 p2 1200 10 150 0 nil)"
  (setq sp (at-bim:ifc-storey-info level))
  (setq dir (at-bim:unit-vec p1 p2))
  (if (or (null sp) (null dir)) nil
      (progn
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq run (distance p1 p2)
              h (* (float rise) steps)
              tread (/ run steps))
        ;; 侧面轮廓（局部 x=沿梯段，y=向上）
        (setq prof2 (list (list 0.0 0.0) (list run 0.0) (list run h)))
        (setq i (1- steps))
        (while (>= i 0)
          (setq prof2 (append prof2 (list (list (* i tread) (* (1+ i) rise)))))
          (if (> i 0)
              (setq prof2 (append prof2 (list (list (* i tread) (* i rise))))))
          (setq i (1- i)))
        ;; 放置：原点在梯段一侧，局部 Z 指向另一侧，局部 X 沿走向
        (setq pt (at-bim:pt-add2 p1 0.0 dir (/ width 2.0) nrm))
        (setq axis (at-bim:ifc-dir (- (car nrm)) (- (cadr nrm)) 0.0))
        (setq ref (at-bim:ifc-dir (car dir) (cadr dir) 0.0))
        (setq plc (at-bim:ifc-localplacement
                   (cadr sp)
                   (at-bim:ifc-axis3d
                    (at-bim:ifc-pt (car pt) (cadr pt) (- z (caddr sp)))
                    axis ref)))
        (setq prof (at-bim:ifc-profile name prof2))
        (setq solid (at-bim:ifc-extrude prof width))
        (at-bim:ifc-style solid "STAIR")
        (setq shape (at-bim:ifc-shape solid))
        (setq owner (at-bim:ctx-get "OWNER"))
        (setq el (at-bim:ifc-w "IFCSTAIR"
                               (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                     (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                     (at-bim:ifc-r shape) "$"
                                     (at-bim:ifc-en "STRAIGHT_RUN_STAIR"))))
        (at-bim:ifc-contained-add (car sp) el)
        (if (cdr (assoc "PSET" opts))
            (at-bim:ifc-relpset owner el
                                (at-bim:ifc-pset owner "Pset_AtBim"
                                                 (cdr (assoc "PSET" opts)))))
        (at-bim:ifc-apply-qto owner el opts)
        el)))

(defun at-bim:ai-export-ifc (path / levels name data cls level out inner z h id
                             en-ifc rep refs n opens mat owner params lines t0 wlayers)
  "AI 入口：把图中全部 BIM 构件导出为 IFC4，返回校验报告字符串；失败返回 FAIL。
路径为 nil 时写到当前 DWG 同目录 <图名>.ifc。"
  "string"
  "示例: (at-bim:ai-export-ifc nil)"
  (setq t0 (@:perf-now))
  (if (null path)
      (setq path (strcat (getvar "DWGPREFIX")
                         (vl-filename-base (getvar "DWGNAME")) ".ifc")))
  (setq levels (at-bim:ifc-levels))
  (setq name (at-bim:proj-get "NAME"))
  (if (null name) (setq name (vl-filename-base (getvar "DWGNAME"))))
  ;; DXF 导入时把测量原点存进项目；导出交给 IfcSite placement 恢复大地坐标
  (setq *at-bim:ifc-origin* (at-bim:proj-get "ORIGIN"))
  (if (null (at-bim:ifc-begin path name levels))
      "FAIL: 无法创建 IFC 文件"
      (progn
        (setq n 0
              opens 0)
        (foreach e (at-bim:elems nil)
          (setq data (at-bim:ensure-asset-id e (at-bim:get-data e)))
          (setq cls (cdr (assoc "CLASS" data))
                level (cdr (assoc "LEVEL" data))
                out (cdr (assoc "OUTLINE" data))
                inner (cdr (assoc "INNER" data))
                id (cdr (assoc "ID" data)))
          (setq params (cdr (assoc "PARAMS" data)))
          (setq h (cdr (assoc "H" params)))
          (setq z (cdr (assoc "Z" params)))
          (setq *at-bim:export-last* id)
          (if (and out z h (not (equal cls "DOOR")) (not (equal cls "WINDOW")))
              (progn
                (cond
                  ((equal cls "STAIR")
                   (setq en-ifc (at-bim:ifc-stair-entity
                                 level id
                                 (cdr (assoc "P1" params))
                                 (cdr (assoc "P2" params))
                                 (cdr (assoc "WIDTH" params))
                                 (cdr (assoc "STEPS" params))
                                 (cdr (assoc "RISE" params))
                                 z (list (cons "PSET" (append (at-bim:pset-of data)
                                                               (at-bim:qto-of data e)))
                                       (cons "QTO" (at-bim:qto-of data e))))))
                  ((member cls '("PIPE" "DUCT" "CABLE" "TRAY"))
                   (setq en-ifc (at-bim:ifc-pipe-entity
                                 level id (cdr (assoc "PTS" params))
                                 (cdr (assoc "D" params))
                                 (list (cons "PSET" (append (at-bim:pset-of data)
                                                             (at-bim:qto-of data e)))
                                       (cons "QTO" (at-bim:qto-of data e)))
                                 cls)))
                  (T
                   (setq en-ifc (at-bim:ifc-element
                                 cls level id out z h
                                 (list (cons "INNER" inner)
                                       (cons "PSET" (append (at-bim:pset-of data)
                                                          (at-bim:qto-of data e)))
                                       (cons "QTO" (at-bim:qto-of data e)))))))
                (if (and en-ifc (equal cls "WALL"))
                    (setq opens (+ opens (at-bim:export-wall-openings en-ifc level data))))
                (setq mat (cdr (assoc "MATERIAL" data)))
                (if (and en-ifc mat)
                    (progn
                      (setq owner (at-bim:ctx-get "OWNER")
                            wlayers (at-bim:proj-get "WALL-LAYERS"))
                      (at-bim:ifc-relmaterial
                       owner (list en-ifc)
                       (if (equal cls "WALL")
                           (at-bim:ifc-material-layerset-custom
                            mat (cdr (assoc "TH" params)) wlayers)
                           (at-bim:ifc-material mat)))))
                (setq n (1+ n)))))
        (at-bim:ifc-end)
        (@:perf-record "at-bim:ifc-write" (- (@:perf-now) t0))
        (setq lines (at-bim:read-lines path))
        (setq rep (at-bim:ifc-validate path lines))
        (setq refs (at-bim:ifc-refs path lines))
        (@:perf-record "at-bim:ifc-export" (- (@:perf-now) t0))
        (strcat "file=" path
                " header=" (cadr rep)
                " entities=" (itoa (caddr rep))
                " footer=" (cadddr rep)
                " ascii=" (nth 4 rep)
                " elements=" (itoa n)
                " openings=" (itoa opens)
                " defs=" (itoa (car refs))
                " dangling=" (itoa (caddr refs))))))

;;; ---------------------------------------------------------------- JSON

(defun at-bim:json-str (s / out c)
  "JSON 字符串：转义引号/反斜杠，非 ASCII 转 \\uXXXX（文件保持纯 ASCII）。"
  "字符串"
  "示例: (at-bim:json-str \"墙体A\")"
  (setq out "")
  (foreach c (vl-string->list s)
    (cond ((= c 34) (setq out (strcat out "\\\"")))
          ((= c 92) (setq out (strcat out "\\\\")))
          ((< c 32) (setq out (strcat out " ")))
          ((> c 126) (setq out (strcat out "\\u" (at-bim:hex4 c))))
          (T (setq out (strcat out (chr c))))))
  (strcat "\"" out "\""))

(defun at-bim:json-enc (v / tp)
  "递归编码为 JSON：字符串/数/布尔/对象（点对表）/数组。"
  "字符串"
  "示例: (at-bim:json-enc '((\"a\" . 1)))"
  (setq tp (type v))
  (cond
    ((eq tp 'STR) (at-bim:json-str v))
    ((eq tp 'INT) (itoa v))
    ((eq tp 'REAL) (rtos v 2 6))
    ((null v) "null")
    ((eq v T) "true")
    ((listp v)
     (if (and v (consp (car v)) (stringp (car (car v))))
         (strcat "{"
                 (at-bim:join
                  (mapcar (function (lambda (p)
                                      (strcat (at-bim:json-str (car p)) ":"
                                              (at-bim:json-enc (cdr p)))))
                          v)
                  ",")
                 "}")
         (strcat "[" (at-bim:join (mapcar 'at-bim:json-enc v) ",") "]")))
    (T (at-bim:json-str (vl-princ-to-string v)))))

(defun at-bim:ai-export-json (path / fp els data obj)
  "AI 入口：把模型导出为 JSON（纯 ASCII），返回文件路径；失败 nil。"
  "文件路径或 nil"
  "示例: (at-bim:ai-export-json \"C:/tmp/model.json\")"
  (setq els nil)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (setq els (cons (list (cons "id" (cdr (assoc "ID" data)))
                          (cons "class" (cdr (assoc "CLASS" data)))
                          (cons "type" (cdr (assoc "TYPE" data)))
                          (cons "level" (cdr (assoc "LEVEL" data)))
                          (cons "params" (cdr (assoc "PARAMS" data)))
                          (cons "pset" (cdr (assoc "PSET" data)))
                          (cons "progress" (cdr (assoc "PROGRESS" data)))
                          (cons "openings" (cdr (assoc "OPENINGS" data))))
                    els)))
  (setq obj (list (cons "format" "at-bim/1")
                  (cons "units" "mm")
                  (cons "name" (if (at-bim:proj-get "NAME")
                                   (at-bim:proj-get "NAME")
                                   (vl-filename-base (getvar "DWGNAME"))))
                  (cons "levels" (at-bim:level-raw))
                  (cons "elements" (reverse els))))
  (setq fp (open path "w"))
  (if (null fp)
      (progn (princ (strcat "\nat-bim:ai-export-json: 无法写入 " path)) nil)
      (progn
        (write-line (at-bim:json-enc obj) fp)
        (close fp)
        (princ (strcat "\nJSON 已导出：" path))
        path)))

;;; ---------------------------------------------------------------- 数字孪生清单

(defun at-bim:ai-export-twin (path / els data lv obj fp n)
  "AI 入口：导出数字孪生清单 JSON（AssetID/类型/楼层/属性/工程量），返回路径。
可交给 tg306/python/tg306_twin.py 或 3d-viewer 的「孪生」面板做资产台账。"
  "文件路径或 nil"
  "示例: (at-bim:ai-export-twin \"C:/tmp/twin.json\")"
  (setq els nil
        n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:ensure-asset-id e (at-bim:get-data e)))
    (setq lv (at-bim:level-get (cdr (assoc "LEVEL" data))))
    (setq els
          (cons (list (cons "asset_id" (cdr (assoc "ASSETID" data)))
                      (cons "name" (cdr (assoc "ID" data)))
                      (cons "class" (cdr (assoc "CLASS" data)))
                      (cons "type" (cdr (assoc "TYPE" data)))
                      (cons "level" (cdr (assoc "LEVEL" data)))
                      (cons "storey" (if lv (cdr (assoc "NAME" lv)) nil))
                      (cons "elevation" (if lv (cdr (assoc "ELEV" lv)) nil))
                      (cons "space" (cdr (assoc "SPACEID" data)))
                      (cons "props" (append (at-bim:pset-of data)
                                            (at-bim:qto-of data e))))
                els))
    (setq n (1+ n)))
  (setq obj (list (cons "format" "at-bim/twin/1")
                  (cons "project" (if (at-bim:proj-get "NAME")
                                      (at-bim:proj-get "NAME")
                                      (vl-filename-base (getvar "DWGNAME"))))
                  (cons "generated" (at-bim:iso-date))
                  (cons "assets" (reverse els))))
  (setq fp (open path "w"))
  (if (null fp)
      (progn (princ (strcat "\nat-bim:ai-export-twin: 无法写入 " path)) nil)
      (progn
        (write-line (at-bim:json-enc obj) fp)
        (close fp)
        (princ (strcat "\n孪生清单已导出：" path "（" (itoa n) " 个资产）"))
        path)))

;;; ---------------------------------------------------------------- 明细表

(defun at-bim:schedule-data (/ agg data cls vol area hit opens pp)
  "汇总各类构件：((类型 数量 体积m³ 面积m²) ...)。"
  "list"
  "示例: (at-bim:schedule-data)"
  (setq agg nil
        opens 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (setq cls (cdr (assoc "CLASS" data)))
    (setq vol (vl-catch-all-apply 'vla-get-Volume (list (vlax-ename->vla-object e))))
    (if (vl-catch-all-error-p vol) (setq vol 0.0))
    (setq pp (cdr (assoc "PARAMS" data)))
    (cond
      ;; 管线只把最后一段圆柱注册成构件，体积按参数算全段
      ((equal cls "PIPE")
       (setq vol (* pi (/ (cdr (assoc "D" pp)) 2.0) (/ (cdr (assoc "D" pp)) 2.0)
                      (at-bim:path-len (cdr (assoc "PTS" pp))))))
      ;; 设备是 INSERT，按包围盒面积 × 高度估体积
      ((equal cls "EQUIPMENT")
       (setq vol (* (at-bim:poly-area (cdr (assoc "OUTLINE" data)))
                    (cdr (assoc "H" pp)))))
      ;; 空间只有占位矩形，体积/面积按参数（mm² × mm）
      ((and (equal cls "SPACE") (cdr (assoc "AREA" pp)) (cdr (assoc "H" pp)))
       (setq vol (* (cdr (assoc "AREA" pp)) (cdr (assoc "H" pp))))))
    (setq area (at-bim:poly-area (cdr (assoc "OUTLINE" data))))
    (if (cdr (assoc "INNER" data))
        (setq area (- area (at-bim:poly-area (cdr (assoc "INNER" data))))))
    (if (and (equal cls "SPACE") (cdr (assoc "AREA" pp)))
        (setq area (cdr (assoc "AREA" pp))))
    (setq hit (assoc cls agg))
    (if hit
        (setq agg (cons (list cls (1+ (cadr hit))
                              (+ (/ vol 1000000000.0) (caddr hit))
                              (+ (/ area 1000000.0) (cadddr hit)))
                        (vl-remove hit agg)))
        (setq agg (cons (list cls 1 (/ vol 1000000000.0) (/ area 1000000.0)) agg)))
    (if (equal cls "WALL")
        (setq opens (+ opens (length (cdr (assoc "OPENINGS" data)))))))
  (list (reverse agg) opens))

(defun at-bim:ai-schedule (/ d rows opens r)
  "AI 入口：构件工程量汇总，返回制表符分隔的多行文本。"
  "string"
  "示例: (at-bim:ai-schedule)"
  (setq d (at-bim:schedule-data)
        rows (car d)
        opens (cadr d))
  (setq r (strcat "类型\t数量\t体积(m3)\t面积(m2)\n"))
  (foreach row rows
    (setq r (strcat r (car row) "\t" (itoa (cadr row)) "\t"
                    (rtos (caddr row) 2 3) "\t" (rtos (cadddr row) 2 3) "\n")))
  (strcat r "洞口(门窗)\t" (itoa opens) "\n"))

(defun at-bim:ai-schedule-csv (path / d rows opens fp)
  "AI 入口：工程量明细导出 CSV，返回路径；失败 nil。"
  "文件路径或 nil"
  "示例: (at-bim:ai-schedule-csv \"C:/tmp/schedule.csv\")"
  (setq d (at-bim:schedule-data)
        rows (car d)
        opens (cadr d))
  (setq fp (open path "w"))
  (if (null fp)
      (progn (princ (strcat "\nat-bim:ai-schedule-csv: 无法写入 " path)) nil)
      (progn
        (write-line "类型,数量,体积(m3),面积(m2)" fp)
        (foreach row rows
          (write-line (strcat (car row) "," (itoa (cadr row)) ","
                              (rtos (caddr row) 2 3) ","
                              (rtos (cadddr row) 2 3))
                      fp))
        (write-line (strcat "洞口(门窗)," (itoa opens) ",,") fp)
        (close fp)
        (princ (strcat "\nCSV 已导出：" path))
        path)))

;;; ---------------------------------------------------------------- 平面重绘

(defun at-bim:plan-color (cls)
  "构件在平面图中的颜色。"
  "整数"
  "示例: (at-bim:plan-color \"WALL\")"
  (cond ((equal cls "FLOOR") 8)
        ((equal cls "WALL") 7)
        ((equal cls "COLUMN") 2)
        ((equal cls "BEAM") 3)
        ((equal cls "SLAB") 8)
        ((equal cls "STAIR") 6)
        (T 7)))

(defun at-bim:ai-plan (level / n data out inner pl)
  "AI 入口：按构件参数重绘某一层平面轮廓到 BIM-PLAN 图层，返回图元数。
不依赖 ACIS 投影，跨 CAD 结果一致。level 为 nil 时画全部。"
  "整数"
  "示例: (at-bim:ai-plan \"L1\")"
  (at-bim:ensure-layer "BIM-PLAN" 7)
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" data)) level))
        (progn
          (setq out (cdr (assoc "OUTLINE" data))
                inner (cdr (assoc "INNER" data)))
          (if out
              (progn
                (setq pl (at-bim:make-pline out 0.0))
                (if pl
                    (entmod (append (entget pl)
                                    (list (cons 8 "BIM-PLAN")
                                          (cons 62 (at-bim:plan-color
                                                    (cdr (assoc "CLASS" data))))))))
                (if inner
                    (progn
                      (setq pl (at-bim:make-pline inner 0.0))
                      (if pl
                          (entmod (append (entget pl)
                                          (list (cons 8 "BIM-PLAN")
                                                (cons 62 (at-bim:plan-color
                                                          (cdr (assoc "CLASS" data))))))))))
                (setq n (1+ n)))))))
  (princ (strcat "\n平面重绘 " (if level level "全部") "：" (itoa n) " 个轮廓。"))
  n)

(princ)
