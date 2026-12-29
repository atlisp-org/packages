;;; ============================================================
;;; at-wrap/wrap-bom.lsp — 包覆长度汇总 / 物料分组 / 统计表
;;; 入口：at-wrap:ai-length-summary / ai-wrap-bom / ai-wrap-bom-table
;;; 可选 lazy require：at-stat（at-stat:make-table）、table（table:make）
;;; ============================================================
(vl-load-com)
(if (null pickset:to-list) (require 'pickset:*))

(defun at-wrap:scan-ents (ents / e i n out)
  "内部：选择集 / ename / ename 表统一规范化为 ename 表。"
  "ename 表或 nil"
  "(at-wrap:scan-ents (ssget))"
  (cond
    ((null ents) nil)
    ((= 'pickset (type ents))
     (setq i 0 n (sslength ents) out nil)
     (while (< i n)
       (setq out (cons (ssname ents i) out)
             i (1+ i)))
     (if out (reverse out) nil))
    ((= 'ENAME (type ents)) (list ents))
    ((= 'VLA-OBJECT (type ents))
     (setq e (at-wrap:to-ename ents))
     (if e (list e) nil))
    ((listp ents)
     (setq out nil)
     (foreach x ents
       (setq e (at-wrap:to-ename x))
       (if e (setq out (cons e out))))
     (if out (reverse out) nil))
    (t nil)))

(defun at-wrap:ent-layer (ent / e ed)
  "内部：取图元图层名（无则返回 \"0\"）。"
  "字符串"
  "(at-wrap:ent-layer (entlast))"
  (setq e (at-wrap:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if (and ed (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
    "0"))

(defun at-wrap:ent-linetype (ent / e ed)
  "内部：取图元线型名（无则返回 \"BYLAYER\"）。"
  "字符串"
  "(at-wrap:ent-linetype (entlast))"
  (setq e (at-wrap:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if (and ed (assoc 6 ed)) (cdr (assoc 6 ed)) "BYLAYER"))
    "BYLAYER"))

(defun at-wrap:kind-from-layer (lay / k)
  "内部：按默认图层名推断包覆材料类型。"
  "字符串或 nil"
  "(at-wrap:kind-from-layer \"WRAP-PVC\") => \"pvc\""
  (setq k (strcase (at-wrap:trim (if (stringp lay) lay ""))))
  (cond
    ((= k "WRAP-PVC") "pvc")
    ((= k "WRAP-CLOTH") "cloth")
    ((= k "WRAP-CORR") "corrugated")
    ((= k "WRAP-CORR-CLOSED") "closed-corrugated")
    ((= k "WRAP-SPONGE") "sponge")
    ((= k "WRAP-TUBE") "tube")
    (t nil)))

(defun at-wrap:ent-kind (ent / e ed pa app val kind)
  "取图元包覆材料类型：优先读 AT-WRAP xdata，其次按图层推断，最后退回 DXF 类型。
  ent: 图元 ename / VLA 对象。
  返回: 字符串（如 \"pvc\"/\"corrugated\"/\"LINE\"）；无效图元返回 \"\"。
  示例: (at-wrap:ent-kind (car (entsel)))"
  "字符串"
  "(at-wrap:ent-kind (car (entsel)))"
  (setq e (at-wrap:to-ename ent))
  (if (null e)
      ""
    (progn
      (setq ed (entget e))
      (if (null ed)
          ""
        (progn
          (setq pa (assoc -3 ed)
                kind nil)
          (if pa
              (foreach app (cdr pa)
                (if (and (null kind) (listp app)
                         (stringp (car app))
                         (= (strcase (car app)) "AT-WRAP"))
                    (setq val (assoc 1000 (cdr app)))
                    (if (and val (stringp (cdr val)))
                        (setq kind (cdr val))))))
          (if (null kind)
              (setq kind (at-wrap:kind-from-layer
                          (cdr (assoc 8 ed)))))
          (if (null kind)
              (setq kind (strcase (cdr (assoc 0 ed)))))
          (if (stringp kind) kind ""))))))

(defun at-wrap:ai-length-summary (ents
                                  / lst rows e lay typ len key found
                                    item)
  "AI 调用入口：按图层/类型汇总图元数量与曲线长度，无交互。
  ents: 选择集 / ename / ename 表。
  说明: 非曲线图元也计数，长度计 0.0；按图层+DXF 类型分组。
  返回: 行 alist 表，每行 ((\"layer\" . 层) (\"type\" . 类型)
        (\"count\" . 个数) (\"length\" . 总长))；无对象返回 nil。
  示例: (at-wrap:ai-length-summary (ssget))"
  "行 alist 表或 nil"
  "(at-wrap:ai-length-summary (ssget))"
  (setq lst (at-wrap:scan-ents ents)
        rows nil)
  (if (null lst)
      (progn (princ "\nat-wrap:ai-length-summary: 未选择对象") nil)
    (progn
      (setq e nil)
      (foreach one lst
        (setq e one
              lay (at-wrap:ent-layer e)
              typ (at-wrap:dxftype e)
              len (at-wrap:curve-length e)
              key (strcat lay "|" (if typ typ "?"))
              found (assoc key rows))
        (if found
            (setq rows (subst (list key lay
                                    (if typ typ "?")
                                    (1+ (nth 3 found))
                                    (+ (nth 4 found) (if len len 0.0)))
                              found rows))
          (setq rows (cons (list key lay (if typ typ "?") 1
                                 (if len len 0.0))
                           rows))))
      (setq rows (reverse rows))
      (foreach item rows
        (princ (strcat "\n" (nth 1 item) " / " (nth 2 item)
                       ": " (itoa (nth 3 item)) " 个, 长度 "
                       (rtos (nth 4 item) 2 2))))
      (setq item nil)
      (foreach g rows
        (setq item (cons
                    (list (cons "layer" (nth 1 g))
                          (cons "type" (nth 2 g))
                          (cons "count" (nth 3 g))
                          (cons "length" (nth 4 g)))
                    item)))
      (if item (reverse item) nil))))

(defun at-wrap:key-label (key / k)
  "内部：物料汇总键的中文列名。"
  "字符串"
  "(at-wrap:key-label \"layer\") => \"图层\""
  (setq k (strcase (at-wrap:trim (if (stringp key) key "layer"))))
  (cond
    ((= k "LAYER") "图层")
    ((= k "TYPE") "类型")
    ((= k "DXFTYPE") "DXF类型")
    ((= k "LINETYPE") "线型")
    ((= k "KIND") "材料")
    (t (if (stringp key) key "图层"))))

(defun at-wrap:bom-key-of (ent kf / k)
  "内部：按 key-field 计算单个图元的分组键字符串。"
  "字符串"
  "(at-wrap:bom-key-of (car (entsel)) \"layer\")"
  (setq k (strcase (at-wrap:trim (if (stringp kf) kf "layer"))))
  (cond
    ((member k '("LAYER" "图层")) (at-wrap:ent-layer ent))
    ((member k '("TYPE" "类型")) (at-wrap:ent-kind ent))
    ((= k "DXFTYPE") (at-wrap:dxftype ent))
    ((member k '("LINETYPE" "线型")) (at-wrap:ent-linetype ent))
    ((member k '("KIND" "材料")) (at-wrap:ent-kind ent))
    (t (at-wrap:ent-layer ent))))

(defun at-wrap:ai-wrap-bom (ents key-field / lst kf groups key found
                            pair res)
  "AI 调用入口：按 key-field 分组汇总包覆图元数量，无交互。
  ents: 选择集 / ename / ename 表；
  key-field: 分组字段，支持 \"layer\"（默认）/\"type\"/\"dxftype\"/
             \"linetype\"；中文别名 图层/类型/线型/材料 亦可。
  返回: ((值 . 计数) ...)，保持首次出现顺序；无对象返回 nil。
  示例: (at-wrap:ai-wrap-bom (ssget) \"layer\")
        (at-wrap:ai-wrap-bom (ssget) nil) => 按图层分组"
  "((值 . 整数) ...) 或 nil"
  "(at-wrap:ai-wrap-bom (ssget) \"layer\")"
  (setq lst (at-wrap:scan-ents ents))
  (if (null lst)
      (progn (princ "\nat-wrap:ai-wrap-bom: 未选择对象") nil)
    (progn
      (setq kf (if (and (stringp key-field)
                        (/= (at-wrap:trim key-field) ""))
                   (at-wrap:trim key-field)
                 "layer")
            groups nil)
      (foreach e lst
        (setq key (at-wrap:bom-key-of e kf)
              found (assoc key groups))
        (if found
            (setq groups (subst (cons key (1+ (cdr found)))
                                found groups))
          (setq groups (cons (cons key 1) groups))))
      (setq res (if groups (reverse groups) nil))
      (foreach pair res
        (princ (strcat "\n" (if (stringp (car pair))
                                (car pair)
                              (vl-princ-to-string (car pair)))
                       ": " (itoa (cdr pair)))))
      res)))

(defun at-wrap:ai-wrap-bom-table (ents pt key-field
                                  / lst kf groups data title header
                                    res pair key-str lab)
  "AI 调用入口：按 key-field 分组绘制包覆材料统计表，无交互。
  ents: 选择集 / ename / ename 表；pt: 表格插入点；
  key-field: 分组字段（默认 layer，见 at-wrap:ai-wrap-bom）。
  说明: 优先调用 at-stat:make-table，不可用时回退 table:make（lazy require）。
  返回: 表格 ename；无数据/缺少表格库/失败返回 nil并 princ。
  示例: (at-wrap:ai-wrap-bom-table (ssget) '(0 0 0) \"layer\")"
  "ename 或 nil"
  "(at-wrap:ai-wrap-bom-table (ssget) '(0 0 0) \"layer\")"
  (if (null pt)
      (progn (princ "\nat-wrap:ai-wrap-bom-table: 缺少插入点") nil)
    (progn
      (setq lst (at-wrap:scan-ents ents))
      (if (null lst)
          (progn (princ "\nat-wrap:ai-wrap-bom-table: 未选择对象") nil)
        (progn
          (setq kf (if (and (stringp key-field)
                            (/= (at-wrap:trim key-field) ""))
                       (at-wrap:trim key-field)
                     "layer")
                groups (at-wrap:ai-wrap-bom lst kf)
                data nil)
          (foreach pair groups
            (setq key-str (if (stringp (car pair))
                              (car pair)
                            (vl-princ-to-string (car pair))))
            (setq data (append data
                               (list (list key-str (itoa (cdr pair)))))))
          (if (null data)
              (progn (princ "\nat-wrap:ai-wrap-bom-table: 无数据") nil)
            (progn
              (setq lab (at-wrap:key-label kf)
                    title "包覆材料统计"
                    header (list lab "数量")
                    res nil)
              (if (null at-stat:make-table)
                  (vl-catch-all-apply 'require (list 'at-stat:*)))
              (if at-stat:make-table
                  (progn
                    (setq res (vl-catch-all-apply
                               'at-stat:make-table
                               (list title header data pt)))
                    (if (vl-catch-all-error-p res) (setq res nil))))
              (if (null res)
                  (progn
                    (if (null table:make)
                        (vl-catch-all-apply 'require (list 'table:*)))
                    (if table:make
                        (progn
                          (setq res (vl-catch-all-apply
                                     'table:make
                                     (list pt title header data)))
                          (if (vl-catch-all-error-p res) (setq res nil))))))
              (if (null res)
                  (progn
                    (princ "\nat-wrap:ai-wrap-bom-table: 绘制表格失败（缺少表格库）")
                    nil)
                res))))))))

;;; ---------------------------------------------------------------
;;; 材料用量换算（面积 / 重量 / 米数 / 金额）
;;; ---------------------------------------------------------------

(defun at-wrap:calc-usage (length width thickness pitch
                           density price price-unit
                           / len w th p dens pr unit tangent area
                             vol weight cost)
  "纯逻辑：按长度/带宽/厚度/节距/密度/单价换算材料用量，无图元依赖。
  length: 路径长度（图纸单位 mm）；width: 带宽（mm）；
  thickness: 厚度（mm）；pitch: 缠绕节距（mm，<=0 不折算）；
  density: 密度（g/cm³）；price: 单价；price-unit: \"kg\"/\"m2\"/\"m\"。
  返回: 字符串键 alist（length/tape-length/meters/area/volume/weight/cost）；
        参数无效返回 nil。
  示例: (at-wrap:calc-usage 1000.0 100.0 1.0 0.0 1.4 25.0 \"kg\")"
  "alist 或 nil"
  "(at-wrap:calc-usage 1000.0 100.0 1.0 0.0 1.4 25.0 \"kg\")"
  (if (or (not (numberp length)) (< length 0.0))
      nil
    (progn
      (setq len (float length)
            w (if (and (numberp width) (> width 0.0)) (float width) 100.0)
            th (if (and (numberp thickness) (> thickness 0.0))
                   (float thickness)
                 1.0)
            p (if (and (numberp pitch) (> pitch 0.0)) (float pitch) 0.0)
            dens (if (and (numberp density) (> density 0.0))
                     (float density)
                   1.0)
            pr (if (and (numberp price) (>= price 0.0)) (float price) 0.0)
            unit (strcase (at-wrap:trim
                           (if (stringp price-unit) price-unit "kg"))))
      (if (not (member unit '("KG" "M2" "M")))
          (setq unit "KG"))
      ;; 节距 > 0：螺旋缠绕，带材展开长度 = sqrt(L² + (L/pitch * π * width)²)
      (if (> p 0.0)
          (progn
            (setq tangent (* (/ len p) pi w))
            (setq tangent (sqrt (+ (* len len) (* tangent tangent)))))
        (setq tangent len))
      (setq area (* tangent w)          ; 面积 mm²
            vol (/ (* area th) 1000.0)  ; 体积 cm³
            weight (/ (* vol dens) 1000.0) ; 重量 kg
            cost (cond
                   ((= unit "M2") (* (/ area 1000000.0) pr))
                   ((= unit "M") (* (/ tangent 1000.0) pr))
                   (t (* weight pr))))
      (list (cons "length" len)
            (cons "tape-length" tangent)
            (cons "meters" (/ tangent 1000.0))
            (cons "width" w)
            (cons "thickness" th)
            (cons "pitch" p)
            (cons "area" (/ area 1000000.0))
            (cons "volume" vol)
            (cons "weight" weight)
            (cons "density" dens)
            (cons "price" pr)
            (cons "price-unit" unit)
            (cons "cost" cost)))))

(defun at-wrap:usage-opts (opts / w th p dens pr unit)
  "内部：解析材料用量参数（opts 优先，其次配置 @wrap:*，最后内置默认）。"
  "字符串键 alist（width/thickness/pitch/density/price/price-unit）"
  "(at-wrap:usage-opts nil)"
  (setq w (at-wrap:opt opts "width" nil))
  (if (not (and (numberp w) (> w 0.0)))
      (setq w (at-wrap:cfg '@wrap:width 100.0)))
  (if (not (and (numberp w) (> w 0.0))) (setq w 100.0))
  (setq th (at-wrap:opt opts "thickness" nil))
  (if (not (and (numberp th) (> th 0.0)))
      (setq th (at-wrap:cfg '@wrap:thickness 1.0)))
  (if (not (and (numberp th) (> th 0.0))) (setq th 1.0))
  (setq p (at-wrap:opt opts "pitch" nil))
  (if (not (numberp p)) (setq p (at-wrap:cfg '@wrap:pitch 0.0)))
  (if (not (numberp p)) (setq p 0.0))
  (if (< p 0.0) (setq p 0.0))
  (setq dens (at-wrap:opt opts "density" nil))
  (if (not (and (numberp dens) (> dens 0.0)))
      (setq dens (at-wrap:cfg '@wrap:density 1.0)))
  (if (not (and (numberp dens) (> dens 0.0))) (setq dens 1.0))
  (setq pr (at-wrap:opt opts "price" nil))
  (if (not (numberp pr)) (setq pr (at-wrap:cfg '@wrap:price 0.0)))
  (if (not (numberp pr)) (setq pr 0.0))
  (if (< pr 0.0) (setq pr 0.0))
  (setq unit (at-wrap:opt opts "price-unit" "kg"))
  (if (not (stringp unit)) (setq unit "kg"))
  (list (cons "width" (float w))
        (cons "thickness" (float th))
        (cons "pitch" (float p))
        (cons "density" (float dens))
        (cons "price" (float pr))
        (cons "price-unit" unit)))

(defun at-wrap:usage-row (kind count length opts / u calc)
  "内部：计算单个材料分组的用量，返回字符串键 alist 或 nil。"
  "alist 或 nil"
  "(at-wrap:usage-row \"pvc\" 1 1000.0 nil)"
  (setq u (at-wrap:usage-opts opts))
  (setq calc (at-wrap:calc-usage
              length
              (cdr (assoc "width" u))
              (cdr (assoc "thickness" u))
              (cdr (assoc "pitch" u))
              (cdr (assoc "density" u))
              (cdr (assoc "price" u))
              (cdr (assoc "price-unit" u))))
  (if calc
      (cons (cons "kind" kind)
            (cons (cons "count" count) calc))
    nil))

(defun at-wrap:ai-material-usage (ents opts
                                  / lst rows e kind len found total
                                    item out calc)
  "AI 调用入口：按材料类型汇总并换算包覆材料用量（米数/面积/重量/金额）。
  ents: 选择集 / ename / ename 表（建议选路径曲线或包覆边界，避免混选纹理线）；
  opts: 字符串键 alist，可含
        (\"width\" . 带宽) (\"thickness\" . 厚度) (\"pitch\" . 节距)
        (\"density\" . 密度 g/cm³) (\"price\" . 单价)
        (\"price-unit\" . \"kg\"/\"m2\"/\"m\")；
        缺省取配置 @wrap:width/@wrap:thickness/@wrap:pitch/
        @wrap:density/@wrap:price。
  返回: 每材料一行 alist：kind/count/length/tape-length/meters/area/weight/
        density/price/price-unit/cost 等；无曲线返回 nil。
  示例: (at-wrap:ai-material-usage (ssget)
            '((\"thickness\" . 1.5) (\"density\" . 1.4)
              (\"price\" . 25.0) (\"price-unit\" . \"kg\")))"
  "行 alist 表或 nil"
  "(at-wrap:ai-material-usage (ssget) nil)"
  (setq lst (at-wrap:scan-ents ents))
  (if (null lst)
      (progn (princ "\nat-wrap:ai-material-usage: 未选择对象") nil)
    (progn
      (setq rows nil)
      (foreach e lst
        (setq len (at-wrap:curve-length e))
        (if (and (numberp len) (> len 0.0))
            (progn
              (setq kind (at-wrap:ent-kind e))
              (if (not (stringp kind)) (setq kind "?"))
              (if (= kind "") (setq kind "?"))
              (setq found (assoc kind rows))
              (if found
                  (setq rows (subst (cons kind (+ (cdr found) len))
                                    found rows))
                (setq rows (cons (cons kind len) rows))))))
      (setq rows (if rows (reverse rows) nil)
            out nil)
      (foreach pair rows
        (setq item (at-wrap:usage-row (car pair) 1 (cdr pair) opts))
        (if item (setq out (cons item out))))
      (setq out (if out (reverse out) nil))
      (foreach calc out
        (princ (strcat "\n"
                       (cdr (assoc "kind" calc))
                       ": 长度 " (rtos (cdr (assoc "length" calc)) 2 2)
                       " mm, 面积 "
                       (rtos (cdr (assoc "area" calc)) 2 4)
                       " m², 重量 "
                       (rtos (cdr (assoc "weight" calc)) 2 3)
                       " kg, 金额 "
                       (rtos (cdr (assoc "cost" calc)) 2 2)
                       " 元(单价:"
                       (cdr (assoc "price-unit" calc)) ")")))
      out)))

(defun at-wrap:cmd-usage (/ ss opts w th p dens pr rows pt title
                            header data calc tmp)
  "交互入口：材料用量换算——选择图元 -> 输入带宽/厚度/节距/密度/单价 ->
  打印各材料用量汇总 -> 可选插入用量统计表。
  返回: 行 alist 表；取消/无数据返回 nil。
  示例: (at-wrap:cmd-usage)"
  "alist 表或 nil"
  "(at-wrap:cmd-usage)"
  (princ "\n选择包覆图元或路径曲线:")
  (setq ss (ssget))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq tmp (at-wrap:usage-opts nil))
      (setq opts nil)
      (setq w (getdist (strcat "\n包覆带宽度 <"
                               (rtos (cdr (assoc "width" tmp)) 2 2)
                               ">: ")))
      (if (and (numberp w) (> w 0.0))
          (setq opts (cons (cons "width" w) opts)))
      (setq th (getdist (strcat "\n材料厚度 <"
                                (rtos (cdr (assoc "thickness" tmp)) 2 2)
                                ">: ")))
      (if (and (numberp th) (> th 0.0))
          (setq opts (cons (cons "thickness" th) opts)))
      (setq p (getdist (strcat "\n缠绕节距(回车不折算) <"
                               (rtos (cdr (assoc "pitch" tmp)) 2 2)
                               ">: ")))
      (if (and (numberp p) (>= p 0.0))
          (setq opts (cons (cons "pitch" p) opts)))
      (setq dens (getreal (strcat "\n材料密度 g/cm³ <"
                                  (rtos (cdr (assoc "density" tmp)) 2 3)
                                  ">: ")))
      (if (and (numberp dens) (> dens 0.0))
          (setq opts (cons (cons "density" dens) opts)))
      (setq pr (getreal (strcat "\n材料单价(元/千克) <"
                                (rtos (cdr (assoc "price" tmp)) 2 2)
                                ">: ")))
      (if (and (numberp pr) (>= pr 0.0))
          (setq opts (cons (cons "price" pr) opts)))
      (setq rows (at-wrap:ai-material-usage ss opts))
      (if (null rows)
          (progn (princ "\n未找到可计算长度的曲线图元。") nil)
        (progn
          (setq pt (getpoint "\n用量统计表插入点(回车不插表): "))
          (if (null pt)
              rows
            (progn
              (foreach calc rows
                (setq data (append
                            data
                            (list
                             (list
                              (cdr (assoc "kind" calc))
                              (rtos (cdr (assoc "meters" calc)) 2 3)
                              (rtos (cdr (assoc "area" calc)) 2 4)
                              (rtos (cdr (assoc "weight" calc)) 2 3)
                              (rtos (cdr (assoc "cost" calc)) 2 2))))))
              (setq title "包覆材料用量换算"
                    header (list "材料" "米数" "面积(m²)" "重量(kg)" "金额")
                    tmp nil)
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
              (if tmp
                  (princ "\n[包覆] 已生成材料用量统计表。")
                (princ "\n[包覆] 表格库不可用，未插入表格。"))
              rows)))))))

(princ)
