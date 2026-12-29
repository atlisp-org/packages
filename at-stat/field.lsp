;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat 字段联动（field）
;; 统计表单元格使用 FIELD 表达式引用源对象，修改源对象后更新字段即可自动刷新。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ---------- 选项/字符串辅助 ----------

(defun at-stat:field-num-str (x)
  "数字转字段格式码中的紧凑字符串（整数不带小数点）。"
  "字符串；非数字返回空串"
  "示例: (at-stat:field-num-str 0.0001) => \"0.0001\""
  (cond
   ((null x) "")
   ((= 'str (type x)) x)
   ((numberp x)
    (if (= x (fix x))
        (itoa (fix x))
        (vl-princ-to-string x)))
   (t "")))

(defun at-stat:field-opt (opts key default / kn p res cn)
  "读取 alist 选项（支持符号/字符串键，大小写不敏感），未提供返回 default。"
  "任意值"
  "示例: (at-stat:field-opt '((area-prec . 2)) 'area-prec 4) => 2"
  (setq kn (strcase (cond ((eq 'sym (type key)) (vl-symbol-name key))
                          ((eq 'str (type key)) key)
                          (t ""))))
  (if (listp opts)
      (foreach p opts
        (if (and (consp p) (null res))
            (progn
              (setq cn (cond ((eq 'sym (type (car p))) (vl-symbol-name (car p)))
                             ((eq 'str (type (car p))) (car p))
                             (t "")))
              (if (= kn (strcase cn)) (setq res p))))))
  (if res (cdr res) default))

(defun at-stat:field-kind-normalize (kind / s)
  "规范化字段属性类型：area/length/layer/text/name/radius/custom。
  kind: 字符串或符号，支持中文别名（面积/长度/图层/内容/名称/半径）。"
  "字符串；未知返回 nil"
  "示例: (at-stat:field-kind-normalize \"面积\") => \"area\""
  (setq s (strcase (cond ((null kind) "")
                         ((eq 'str (type kind)) (at-stat:trim kind))
                         ((eq 'sym (type kind)) (vl-symbol-name kind))
                         (t ""))))
  (cond
   ((member s '("AREA" "面积" "面积值" "SIZE")) "area")
   ((member s '("LENGTH" "LEN" "长度" "周长" "PERIMETER")) "length")
   ((member s '("LAYER" "图层")) "layer")
   ((member s '("TEXT" "CONTENT" "STRING" "内容" "文字" "文字内容")) "text")
   ((member s '("NAME" "BLOCK" "块名" "名称")) "name")
   ((member s '("RADIUS" "半径")) "radius")
   ((member s '("CUSTOM" "自定义")) "custom")
   (t nil)))

;; ---------- FIELD 表达式构造（纯函数） ----------

(defun at-stat:field-fmt (prec factor / p s)
  "构造 FIELD 数值格式码：%lu2%pr<prec>（factor 非 1 时追加 %ct8[factor]）。
  prec: 小数位（nil/非法按 2）；factor: 单位换算系数（nil/1 不追加）。"
  "格式码字符串"
  "示例: (at-stat:field-fmt 4 0.0001) => \"%lu2%pr4%ct8[0.0001]\""
  (setq p (if (and (numberp prec) (>= prec 0) (<= prec 8)) (fix prec) 2))
  (setq s (strcat "%lu2%pr" (itoa p)))
  (if (and (numberp factor) (/= factor 0.0) (/= factor 1.0))
      (setq s (strcat s "%ct8[" (at-stat:field-num-str factor) "]")))
  s)

(defun at-stat:field-build (id prop fmt / ids)
  "纯函数：拼接对象属性 FIELD 表达式字符串。
  id: ObjectID 或对象 ID 字符串；prop: 属性名（如 Area/Length/Layer）；
  fmt: 格式码（如 %lu2%pr4%ct8[0.0001]，nil/空串为不指定格式）。"
  "FIELD 表达式字符串；参数无效返回 nil"
  "示例: (at-stat:field-build \"12345\" \"Area\" \"%lu2%pr4\")"
  (setq ids (cond ((null id) "")
                  ((= 'str (type id)) id)
                  ((numberp id) (if (= id (fix id)) (itoa (fix id))
                                    (at-stat:field-num-str id)))
                  (t "")))
  (if (or (= "" ids) (null prop) (/= 'str (type prop)) (= "" prop))
      nil
      (strcat "%<\\AcObjProp Object(%<\\_ObjId " ids
              ">%)." prop
              (if (and (= 'str (type fmt)) (/= "" fmt))
                  (strcat " \\f \"" fmt "\">%")
                  ">%"))))

;; ---------- 对象/属性解析 ----------

(defun at-stat:field-objid (ent / obj doc util r)
  "取图元 ObjectID 字符串（供 FIELD 表达式 \\_ObjId 引用），失败返回 nil。"
  "字符串或 nil"
  "示例: (at-stat:field-objid (car (entsel)))"
  (if (and ent (= 'ename (type ent)))
      (progn
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (vl-catch-all-error-p obj)
            nil
            (progn
              (setq doc (vl-catch-all-apply 'vla-get-activedocument
                                             (list (vlax-get-acad-object))))
              (if (not (vl-catch-all-error-p doc))
                  (progn
                    (setq util (vl-catch-all-apply 'vla-get-utility (list doc)))
                    (if (not (vl-catch-all-error-p util))
                        (setq r (vl-catch-all-apply 'vlax-invoke-method
                                    (list util 'GetObjectIdString obj :vlax-false))))))
              (if (and r (not (vl-catch-all-error-p r))
                       (= 'str (type r)) (/= "" r))
                  r
                  (progn
                    (setq r (vl-catch-all-apply 'vla-get-objectid (list obj)))
                    (if (and r (not (vl-catch-all-error-p r)))
                        (cond ((= 'str (type r)) r)
                              ((numberp r) (at-stat:field-num-str r))
                              (t nil))
                        nil))))))))

(defun at-stat:field-object-p (ent / typ)
  "判断图元是否为有效 ename。"
  "T 或 nil"
  "示例: (at-stat:field-object-p (car (entsel)))"
  (and ent (= 'ename (type ent))
       (setq typ (entity:getdxf ent 0))
       (and (= 'str (type typ)) (/= "" typ))))

(defun at-stat:field-prop-name (typ kind / t2)
  "按图元类型与字段类别选择 ActiveX/FIELD 属性名；不支持返回 nil。"
  "属性名字符串或 nil"
  "示例: (at-stat:field-prop-name \"LWPOLYLINE\" \"area\") => \"Area\""
  (setq t2 (strcase (if (= 'str (type typ)) typ "")))
  (cond
   ((= kind "area")
    (if (member t2 '("LWPOLYLINE" "POLYLINE" "CIRCLE" "ELLIPSE"
                     "REGION" "HATCH" "SPLINE"))
        "Area"
        nil))
   ((= kind "length")
    (cond
     ((member t2 '("LINE" "LWPOLYLINE" "POLYLINE" "SPLINE")) "Length")
     ((= t2 "ARC") "ArcLength")
     ((= t2 "CIRCLE") "Circumference")
     ((= t2 "ELLIPSE") "Circumference")
     (t nil)))
   ((= kind "layer") "Layer")
   ((= kind "text")
    (if (member t2 '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
        "TextString"
        nil))
   ((= kind "name")
    (if (= t2 "INSERT") "Name" nil))
   ((= kind "radius")
    (if (member t2 '("CIRCLE" "ARC")) "Radius" nil))
   (t nil)))

(defun at-stat:field-expr (ent kind opts / k typ prop fmt prec factor fmt-opt p)
  "生成引用 ent 指定属性的 FIELD 表达式字符串。
  ent: 源图元 ename；kind: area/length/layer/text/name/radius/custom（见
  field-kind-normalize，支持中文别名）；opts: alist（可 nil），支持
  area-factor(0.0001)、len-factor(1.0)、area-prec(4)、len-prec(3)、
  radius-prec(4)、radius-factor(1.0)、prop（自定义属性名）、format（格式码）。
  返回: FIELD 表达式字符串；不支持该属性或取不到 ObjectID 返回 nil。"
  "字符串或 nil"
  "示例: (at-stat:field-expr (car (entsel)) \"area\" '((area-prec . 4)))"
  (setq k (at-stat:field-kind-normalize kind))
  (if (and k (at-stat:field-object-p ent))
      (progn
        (setq typ (entity:getdxf ent 0))
        (if (= k "custom")
            (progn
              (setq p (at-stat:field-opt opts 'prop nil))
              (setq prop (if (and (= 'str (type p)) (/= "" p)) p nil)))
            (setq prop (at-stat:field-prop-name typ k)))
        (if prop
            (progn
              (setq fmt-opt (at-stat:field-opt opts 'format nil))
              (setq fmt (if (= 'str (type fmt-opt)) fmt-opt nil))
              (if (and (null fmt) (member k '("area" "length" "radius")))
                  (progn
                    (cond
                     ((= k "area")
                      (setq prec (at-stat:field-opt opts 'area-prec 4)
                            factor (at-stat:field-opt opts 'area-factor 0.0001)))
                     ((= k "length")
                      (setq prec (at-stat:field-opt opts 'len-prec 3)
                            factor (at-stat:field-opt opts 'len-factor 1.0)))
                     ((= k "radius")
                      (setq prec (at-stat:field-opt opts 'radius-prec 4)
                            factor (at-stat:field-opt opts 'radius-factor 1.0))))
                    (setq fmt (at-stat:field-fmt prec factor))))
              (at-stat:field-build (at-stat:field-objid ent) prop fmt))
            nil))
      nil))

;; ---------- 字段联动统计表 ----------

(defun at-stat:field-layer (ent / l)
  "取图元图层名（缺省返回空串）。"
  "字符串"
  "示例: (at-stat:field-layer (car (entsel)))"
  (setq l (entity:getdxf ent 8))
  (if (= 'str (type l)) l ""))

(defun at-stat:field-table-data (ents opts / data fields ent idx typ layer
                                       a l area-f len-f a-prec l-prec expr)
  "生成字段联动统计表数据：每图元一行（编号/类型/图层/面积/长度）。
  ents: 图元列表或选择集；opts: 同 field-expr（area-factor/len-factor/
  area-prec/len-prec 等）。
  返回: (展示矩阵 字段单元格表)；字段单元格表为 ((行索引 列索引 FIELD表达式) ...)，
  行列索引按数据区 0 起算（不含标题行/表头行）；无有效图元返回 nil。"
  "列表 (矩阵 字段表) 或 nil"
  "示例: (at-stat:field-table-data (at-stat:all-closed-ents) nil)"
  (setq ents (at-stat:to-ents ents))
  (setq area-f (at-stat:field-opt opts 'area-factor 0.0001)
        len-f (at-stat:field-opt opts 'len-factor 1.0)
        a-prec (at-stat:field-opt opts 'area-prec 4)
        l-prec (at-stat:field-opt opts 'len-prec 3)
        data nil fields nil idx 0)
  (foreach ent ents
    (if (at-stat:field-object-p ent)
        (progn
          (setq typ (entity:getdxf ent 0)
                layer (at-stat:field-layer ent))
          (if (setq expr (at-stat:field-expr ent "layer" opts))
              (setq fields (cons (list idx 2 expr) fields)))
          (setq a (if (at-stat:field-prop-name typ "area")
                      (at-stat:ent-area ent)
                      nil))
          (if (setq expr (at-stat:field-expr ent "area" opts))
              (setq fields (cons (list idx 3 expr) fields)))
          (setq l (if (at-stat:field-prop-name typ "length")
                      (at-stat:ent-length ent)
                      nil))
          (if (setq expr (at-stat:field-expr ent "length" opts))
              (setq fields (cons (list idx 4 expr) fields)))
          (setq data
                (cons
                 (list (itoa (1+ idx))
                       typ
                       layer
                       (if a (at-stat:fmt (* a area-f) a-prec) "")
                       (if l (at-stat:fmt (* l len-f) l-prec) ""))
                 data))
          (setq idx (1+ idx)))))
  (if data
      (list (reverse data) (reverse fields))
      nil))

(defun at-stat:field-table-draw (title header data fields pt / ent obj r n)
  "绘制统计表并把字段单元格写入 FIELD 表达式（失败保留静态数值）。
  title/header/data/pt 同 at-stat:make-table；fields 见 field-table-data。"
  "表格 ename；失败返回 nil"
  "示例: (at-stat:field-table-draw \"字段表\" '(\"编号\") '((\"1\")) nil '(0 0 0))"
  (if (null data)
      (progn (princ "\nat-stat: 无数据，未绘制字段表。") nil)
      (progn
        (setq ent (at-stat:make-table title header data pt))
        (if ent
            (progn
              (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
              (if (not (vl-catch-all-error-p obj))
                  (progn
                    (setq n 0)
                    (foreach f fields
                      (setq r (vl-catch-all-apply 'vla-settext
                                 (list obj (+ 2 (car f)) (cadr f) (caddr f))))
                      (if (not (vl-catch-all-error-p r))
                          (setq n (1+ n))))
                    (vl-catch-all-apply 'vla-regen
                                        (list (vla-get-activedocument
                                               (vlax-get-acad-object))
                                              1))
                    (if (= 0 n)
                        (princ "\nat-stat: 字段写入失败，已保留静态数值。")
                        (princ (strcat "\nat-stat: 已写入 " (itoa n) " 个字段单元格。")))))
              ent)
            nil))))

(defun at-stat:ai-field-table (ents pt opts / parsed data fields title header tbl)
  "AI 调用入口：绘制字段联动统计表（FIELD 引用源对象），无交互、不弹窗。
  ents: 选择集或 ename 列表；pt: 表格插入点；opts: alist（可 nil），支持
  title（默认 \"字段联动统计表\"）、area-factor(0.0001)、len-factor(1.0)、
  area-prec(4)、len-prec(3)。
  表格列：编号/类型/图层/面积/长度；图层/面积/长度列为 FIELD 表达式，
  修改源对象后执行 UPDATEFIELD/REGEN 自动刷新。"
  "表格 ename；未给图元/未给插入点/无有效图元/绘制表格失败时返回 nil；字段单元格写入失败仍返回表格（保留静态数值）"
  "示例: (at-stat:ai-field-table (at-stat:all-closed-ents) '(0 0 0) nil)"
  (setq ents (at-stat:to-ents ents))
  (if (or (null ents) (null pt))
      (progn (princ "\nat-stat: 缺少图元或插入点，未绘制字段表。") nil)
      (progn
        (setq parsed (at-stat:field-table-data ents opts))
        (if (null parsed)
            (progn (princ "\nat-stat: 无有效图元，未绘制字段表。") nil)
            (progn
              (setq data (car parsed)
                    fields (cadr parsed)
                    title (at-stat:field-opt opts 'title "字段联动统计表")
                    header '("编号" "类型" "图层" "面积" "长度"))
              (setq tbl (at-stat:field-table-draw title header data fields pt))
              (if tbl tbl nil))))))

(defun at-stat:field-table (/ ents af lf pt opts)
  "字段联动统计表：选择图元后按编号/类型/图层/面积/长度绘制统计表，
  单元格用 FIELD 引用源对象，修改图元后字段自动更新。"
  ""
  ""
  (setq ents (at-stat:pick-ents "选择图元: " '((0 . "*"))))
  (if ents
      (progn
        (setq af (getreal "\n面积换算系数(0.0001=mm2→m2)<0.0001>: "))
        (setq lf (getreal "\n长度换算系数<1.0>: "))
        (setq opts (list (cons "area-factor" (if af af 0.0001))
                         (cons "len-factor" (if lf lf 1.0))))
        (if (setq pt (getpoint "\n指定表格插入点: "))
            (at-stat:ai-field-table ents pt opts))))
  (princ))
