;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / ifc-core.lsp — IFC4 模型结构（M3-5 主体）
;; 在 ifc-write.lsp 的值/行/文件基座之上，补齐：
;;   单位 / 几何上下文 / OwnerHistory / 项目-场地-建筑-多楼层 /
;;   LocalPlacement / 任意轮廓拉伸 / 构件实体 / 洞口 / 材料 / 属性集 / 关系
;; 属性个数按 IFC4 规范逐个核对（tg306 原实现多处属性位错位，这里不沿用）。
;; 坐标：内部 mm，写出转 m；构件一律"底面轮廓 + 竖向拉伸"表达。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar '*at-bim:ifc-ctx* nil
  "当前导出的上下文：FP/OWNER/CTX/SUBCTX/PROJECT/SITE/BUILDING/STOREYS/MATERIALS")

(defvar '*at-bim:ifc-origin* nil
  "导出原点 (x y) mm。DXF 导入时构件已平移到局部坐标，
导出时把测量原点写进 IfcSite placement，保持与大地坐标的对应关系。
手工建模且没有原点时保持 nil（场地在 0,0）。")

;;; ---------------------------------------------------------------- 上下文存取

(defun at-bim:ctx-get (key / p)
  "读当前 IFC 上下文的一项。"
  "值或 nil"
  "示例: (at-bim:ctx-get \"FP\")"
  (setq p (assoc key *at-bim:ifc-ctx*))
  (cdr p))

(defun at-bim:ctx-set (key val)
  "写当前 IFC 上下文的一项（覆盖）。AutoLISP 没有 setcdr，用重建 alist 的方式。"
  "val"
  "示例: (at-bim:ctx-set \"FP\" fp)"
  (setq *at-bim:ifc-ctx*
        (cons (cons key val)
              (vl-remove-if (function (lambda (p) (equal (car p) key)))
                            *at-bim:ifc-ctx*)))
  val)

(defun at-bim:ifc-w (etype args)
  "在当前文件写一条 IFC 实体（用上下文的 fp）。
形参不能叫 type：AutoLISP 动态作用域会污染会话的 (type ...)，见 AGENTS 方言限制。"
  "实体 ID"
  "示例: (at-bim:ifc-w \"IFCMATERIAL\" (list \"'C30'\" \"$\" \"$\"))"
  (at-bim:ifc-e (at-bim:ctx-get "FP") etype args))

;;; ---------------------------------------------------------------- 单位 / 上下文

(defun at-bim:ifc-siunit (unit-type prefix name)
  "IFCSIUNIT(*,.TYPE.,[.PREFIX.],.NAME.)"
  "实体 ID"
  "示例: (at-bim:ifc-siunit \"LENGTHUNIT\" nil \"METRE\")"
  (at-bim:ifc-w "IFCSIUNIT"
                (list "*"
                      (at-bim:ifc-en unit-type)
                      (if prefix (at-bim:ifc-en prefix) "$")
                      (at-bim:ifc-en name))))

(defun at-bim:ifc-units (/ ids)
  "建立长度 m / 面积 m² / 体积 m³ / 角度 rad 的单位分配。"
  "UnitAssignment 实体 ID"
  "示例: (at-bim:ifc-units)"
  (setq ids (list (at-bim:ifc-siunit "LENGTHUNIT" nil "METRE")
                  (at-bim:ifc-siunit "AREAUNIT" nil "SQUARE_METRE")
                  (at-bim:ifc-siunit "VOLUMEUNIT" nil "CUBIC_METRE")
                  (at-bim:ifc-siunit "PLANEANGLEUNIT" nil "RADIAN")))
  (at-bim:ifc-w "IFCUNITASSIGNMENT" (list (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids)))))

(defun at-bim:ifc-pt (x y z)
  "IFCCARTESIANPOINT，坐标 mm → m。"
  "实体 ID"
  "示例: (at-bim:ifc-pt 0.0 0.0 3000.0)"
  (at-bim:ifc-w "IFCCARTESIANPOINT"
                (list (at-bim:ifc-l (list (at-bim:ifc-length x)
                                          (at-bim:ifc-length y)
                                          (at-bim:ifc-length z))))))

(defun at-bim:ifc-dir (x y z)
  "IFCDIRECTION((x,y,z))，方向不转米。"
  "实体 ID"
  "示例: (at-bim:ifc-dir 0.0 0.0 1.0)"
  (at-bim:ifc-w "IFCDIRECTION"
                (list (at-bim:ifc-l (list (at-bim:ifc-real x)
                                          (at-bim:ifc-real y)
                                          (at-bim:ifc-real z))))))

(defun at-bim:ifc-axis3d (pt-id axis-id ref-id)
  "IFCAXIS2PLACEMENT3D。"
  "实体 ID"
  "示例: (at-bim:ifc-axis3d pt nil nil)"
  (at-bim:ifc-w "IFCAXIS2PLACEMENT3D"
                (list (at-bim:ifc-r pt-id)
                      (if axis-id (at-bim:ifc-r axis-id) "$")
                      (if ref-id (at-bim:ifc-r ref-id) "$"))))

(defun at-bim:ifc-axis2d (pt-id ref-id)
  "IFCAXIS2PLACEMENT2D。"
  "实体 ID"
  "示例: (at-bim:ifc-axis2d pt nil)"
  (at-bim:ifc-w "IFCAXIS2PLACEMENT2D"
                (list (at-bim:ifc-r pt-id)
                      (if ref-id (at-bim:ifc-r ref-id) "$"))))

(defun at-bim:ifc-geomctx (/ origin zdir xdir axis main sub)
  "建立几何表达上下文（Model + Body 子上下文），返回 (主上下文 ID 子上下文 ID)。"
  "list"
  "示例: (at-bim:ifc-geomctx)"
  (setq origin (at-bim:ifc-pt 0.0 0.0 0.0))
  (setq zdir (at-bim:ifc-dir 0.0 0.0 1.0))
  (setq xdir (at-bim:ifc-dir 1.0 0.0 0.0))
  (setq axis (at-bim:ifc-axis3d origin zdir xdir))
  (setq main (at-bim:ifc-w "IFCGEOMETRICREPRESENTATIONCONTEXT"
                           (list (at-bim:ifc-s "Model") (at-bim:ifc-s "Model")
                                 "3" (at-bim:ifc-real 1e-5)
                                 (at-bim:ifc-r axis) "$")))
  (setq sub (at-bim:ifc-w "IFCGEOMETRICREPRESENTATIONSUBCONTEXT"
                          (list (at-bim:ifc-s "Body") (at-bim:ifc-s "Model")
                                "*" "*" "*" "*" (at-bim:ifc-r main) "$"
                                (at-bim:ifc-en "MODEL_VIEW") "$")))
  (list main sub))

;;; ---------------------------------------------------------------- 拥有者历史

(defun at-bim:ifc-ownerhistory (/ org app person pandorg)
  "建立 Organization/Application/Person/OwnerHistory。"
  "OwnerHistory 实体 ID"
  "示例: (at-bim:ifc-ownerhistory)"
  (setq org (at-bim:ifc-w "IFCORGANIZATION"
                          (list "$" (at-bim:ifc-s "@lisp") "$" "$" "$")))
  (setq app (at-bim:ifc-w "IFCAPPLICATION"
                          (list (at-bim:ifc-r org) (at-bim:ifc-s "0.0.1")
                                (at-bim:ifc-s "at-bim") (at-bim:ifc-s "at-bim"))))
  (setq person (at-bim:ifc-w "IFCPERSON"
                             (list "$" (at-bim:ifc-s "User") "$" "$" "$" "$" "$" "$")))
  (setq pandorg (at-bim:ifc-w "IFCPERSONANDORGANIZATION"
                              (list (at-bim:ifc-r person) (at-bim:ifc-r org) "$")))
  (at-bim:ifc-w "IFCOWNERHISTORY"
                (list (at-bim:ifc-r pandorg) (at-bim:ifc-r app) "$"
                      ;; 没有 LastModifiedDate 时 ChangeAction 只能是 NOCHANGE/NOTDEFINED
                      (at-bim:ifc-en "NOCHANGE") "$" "$" "$"
                      (at-bim:ifc-int (fix (getvar "CDATE"))))))

;;; ---------------------------------------------------------------- 空间结构

(defun at-bim:ifc-localplacement (parent-id rel-id)
  "IFCLOCALPLACEMENT。"
  "实体 ID"
  "示例: (at-bim:ifc-localplacement nil axis)"
  (at-bim:ifc-w "IFCLOCALPLACEMENT"
                (list (if parent-id (at-bim:ifc-r parent-id) "$")
                      (at-bim:ifc-r rel-id))))

(defun at-bim:ifc-plc (parent-id x y z)
  "在 parent 下建立位于 (x,y,z)（mm）的 LocalPlacement。"
  "实体 ID"
  "示例: (at-bim:ifc-plc storey-plc 0.0 0.0 0.0)"
  (at-bim:ifc-localplacement parent-id
                             (at-bim:ifc-axis3d (at-bim:ifc-pt x y z) nil nil)))

(defun at-bim:ifc-project (owner units main name)
  "IFCPROJECT（9 个属性）。"
  "实体 ID"
  "示例: (at-bim:ifc-project owner units ctx \"项目\")"
  (at-bim:ifc-w "IFCPROJECT"
                (list (at-bim:ifc-s (at-bim:ifc-guid))
                      (at-bim:ifc-r owner)
                      (at-bim:ifc-s name) "$" "$" "$" "$"
                      (at-bim:ifc-l (list (at-bim:ifc-r main)))
                      (at-bim:ifc-r units))))

(defun at-bim:ifc-site (owner plc name)
  "IFCSITE（14 个属性）。"
  "实体 ID"
  "示例: (at-bim:ifc-site owner plc \"场地\")"
  (at-bim:ifc-w "IFCSITE"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc) "$" "$"
                      (at-bim:ifc-en "ELEMENT") "$" "$" "$" "$" "$")))

(defun at-bim:ifc-building (owner plc name)
  "IFCBUILDING（12 个属性）。"
  "实体 ID"
  "示例: (at-bim:ifc-building owner plc \"建筑\")"
  (at-bim:ifc-w "IFCBUILDING"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc) "$" "$"
                      (at-bim:ifc-en "ELEMENT") "$" "$" "$")))

(defun at-bim:ifc-storey (owner plc name elev)
  "IFCBUILDINGSTOREY（10 个属性），elev 为标高 mm。"
  "实体 ID"
  "示例: (at-bim:ifc-storey owner plc \"一层\" 0.0)"
  (at-bim:ifc-w "IFCBUILDINGSTOREY"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc) "$"
                      (at-bim:ifc-s name) (at-bim:ifc-en "ELEMENT")
                      (at-bim:ifc-length elev))))

(defun at-bim:ifc-relaggregates (owner relating related)
  "IFCRELAGGREGATES：relating 聚合 related。"
  "实体 ID"
  "示例: (at-bim:ifc-relaggregates owner proj (list site))"
  (at-bim:ifc-w "IFCRELAGGREGATES"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      "$" "$" (at-bim:ifc-r relating)
                      (at-bim:ifc-l (mapcar 'at-bim:ifc-r related)))))

(defun at-bim:ifc-relcontained (owner elements storey)
  "IFCRELCONTAINEDINSPATIALSTRUCTURE：elements 归属 storey。"
  "实体 ID"
  "示例: (at-bim:ifc-relcontained owner ids storey)"
  (at-bim:ifc-w "IFCRELCONTAINEDINSPATIALSTRUCTURE"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      "$" "$"
                      (at-bim:ifc-l (mapcar 'at-bim:ifc-r elements))
                      (at-bim:ifc-r storey))))

;;; ---------------------------------------------------------------- 几何

(defun at-bim:ifc-pt2 (x y)
  "二维 IFCCARTESIANPOINT（轮廓用，必须 2 维，否则 IfcArbitraryClosedProfileDef 违反 WR1）。"
  "实体 ID"
  "示例: (at-bim:ifc-pt2 1000.0 0.0)"
  (at-bim:ifc-w "IFCCARTESIANPOINT"
                (list (at-bim:ifc-l (list (at-bim:ifc-length x)
                                          (at-bim:ifc-length y))))))

(defun at-bim:ifc-polyline (pts / ids)
  "由 (x y) 点表建闭合 IFCPOLYLINE（首点重复），点用二维坐标。"
  "实体 ID"
  "示例: (at-bim:ifc-polyline '((0.0 0.0) (1000.0 0.0) (1000.0 1000.0)))"
  (setq ids (mapcar (function (lambda (p) (at-bim:ifc-pt2 (car p) (cadr p)))) pts))
  (setq ids (append ids (list (car ids))))
  (at-bim:ifc-w "IFCPOLYLINE" (list (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids)))))

(defun at-bim:ifc-profile (name pts)
  "任意闭合轮廓 IFCARBITRARYCLOSEDPROFILEDEF，pts 为二维点表。"
  "实体 ID"
  "示例: (at-bim:ifc-profile \"WALL\" '((0.0 0.0) (3000.0 0.0) (3000.0 200.0)))"
  (at-bim:ifc-w "IFCARBITRARYCLOSEDPROFILEDEF"
                (list (at-bim:ifc-en "AREA")
                      (at-bim:ifc-s name)
                      (at-bim:ifc-r (at-bim:ifc-polyline pts)))))

(defun at-bim:ifc-profile-voids (name outer inner)
  "带内环的任意轮廓 IFCARBITRARYPROFILEDEFWITHVOIDS（闭合墙环用）。"
  "实体 ID"
  "示例: (at-bim:ifc-profile-voids \"W-01\" outer inner)"
  (at-bim:ifc-w "IFCARBITRARYPROFILEDEFWITHVOIDS"
                (list (at-bim:ifc-en "AREA")
                      (at-bim:ifc-s name)
                      (at-bim:ifc-r (at-bim:ifc-polyline outer))
                      (at-bim:ifc-l
                       (list (at-bim:ifc-r (at-bim:ifc-polyline inner)))))))

(defun at-bim:ifc-rectprofile (name w d)
  "矩形轮廓 IFCRECTANGLEPROFILEDEF（Position 必填，写 2D 原点）。"
  "实体 ID"
  "示例: (at-bim:ifc-rectprofile \"C\" 400.0 400.0)"
  (at-bim:ifc-w "IFCRECTANGLEPROFILEDEF"
                (list (at-bim:ifc-en "AREA")
                      (at-bim:ifc-s name)
                      (at-bim:ifc-r (at-bim:ifc-axis2d (at-bim:ifc-pt 0.0 0.0 0.0) nil))
                      (at-bim:ifc-length w)
                      (at-bim:ifc-length d))))

(defun at-bim:ifc-extrude (profile-id depth / pos dir)
  "IFCEXTRUDEDAREASOLID：轮廓沿 +Z 拉伸 depth（mm）。"
  "实体 ID"
  "示例: (at-bim:ifc-extrude prof 3000.0)"
  (setq pos (at-bim:ifc-axis3d (at-bim:ifc-pt 0.0 0.0 0.0) nil nil))
  (setq dir (at-bim:ifc-dir 0.0 0.0 1.0))
  (at-bim:ifc-w "IFCEXTRUDEDAREASOLID"
                (list (at-bim:ifc-r profile-id) (at-bim:ifc-r pos)
                      (at-bim:ifc-r dir) (at-bim:ifc-length depth))))

(defun at-bim:ifc-shape (solid-id / rep)
  "IFCSHAPEREPRESENTATION + IFCPRODUCTDEFINITIONSHAPE，返回后者 ID。"
  "实体 ID"
  "示例: (at-bim:ifc-shape solid)"
  (setq rep (at-bim:ifc-w "IFCSHAPEREPRESENTATION"
                          (list (at-bim:ifc-r (at-bim:ctx-get "SUBCTX"))
                                (at-bim:ifc-s "Body")
                                (at-bim:ifc-s "SweptSolid")
                                (at-bim:ifc-l (list (at-bim:ifc-r solid-id))))))
  (at-bim:ifc-w "IFCPRODUCTDEFINITIONSHAPE"
                (list "$" "$" (at-bim:ifc-l (list (at-bim:ifc-r rep))))))

(defun at-bim:ifc-polyline3 (pts / ids)
  "由三维点表建 IFCPOLYLINE（不闭合），坐标 mm→m。"
  "实体 ID"
  "示例: (at-bim:ifc-polyline3 '((0 0 0) (3000 0 0)))"
  (setq ids (mapcar (function (lambda (p)
                                (at-bim:ifc-pt (car p) (cadr p) (caddr p))))
                    pts))
  (at-bim:ifc-w "IFCPOLYLINE" (list (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids)))))

(defun at-bim:ifc-sweptdisk (pts r)
  "IFCSWEPTDISKSOLID：沿三维折线扫掠半径 r 的圆（管线用）。"
  "实体 ID"
  "示例: (at-bim:ifc-sweptdisk '((0 0 0) (3000 0 0)) 50.0)"
  (at-bim:ifc-w "IFCSWEPTDISKSOLID"
                (list (at-bim:ifc-r (at-bim:ifc-polyline3 pts))
                      (at-bim:ifc-length r) "$" "$" "$")))

(defun at-bim:ifc-shape-multi (solid-ids rep-type / rep)
  "多个 representation item 合成一个 ShapeRepresentation。
rep-type 默认 SweptSolid；IfcSweptDiskSolid 必须用 AdvancedSweptSolid。"
  "实体 ID"
  "示例: (at-bim:ifc-shape-multi (list s1 s2) \"AdvancedSweptSolid\")"
  (if (null rep-type) (setq rep-type "SweptSolid"))
  (setq rep (at-bim:ifc-w "IFCSHAPEREPRESENTATION"
                          (list (at-bim:ifc-r (at-bim:ctx-get "SUBCTX"))
                                (at-bim:ifc-s "Body")
                                (at-bim:ifc-s rep-type)
                                (at-bim:ifc-l (mapcar 'at-bim:ifc-r solid-ids)))))
  (at-bim:ifc-w "IFCPRODUCTDEFINITIONSHAPE"
                (list "$" "$" (at-bim:ifc-l (list (at-bim:ifc-r rep))))))

(defun at-bim:ifc-rgb (cls)
  "构件类型 → IFC 颜色（**线性** RGB，0..1）。
IFC 的 IfcColourRgb 按线性颜色空间解释；这里存的是调色板 sRGB 值换算到线性的结果，
这样 Revit / Navisworks / 3d-viewer 显示的才是设计色。"
  "list"
  "示例: (at-bim:ifc-rgb \"WALL\")"
  (cond ((equal cls "SPACE") '(0.620 0.700 0.740))
        ((equal cls "FLOOR") '(0.740 0.700 0.560))
        ((equal cls "WALL") '(0.386 0.468 0.584))
        ((equal cls "COLUMN") '(0.745 0.371 0.098))
        ((equal cls "BEAM") '(0.212 0.434 0.141))
        ((equal cls "SLAB") '(0.672 0.624 0.423))
        ((equal cls "STAIR") '(0.462 0.266 0.468))
        ((equal cls "DOOR") '(0.332 0.147 0.05))
        ((equal cls "WINDOW") '(0.159 0.451 0.644))
        ((equal cls "PIPE") '(0.078 0.337 0.381))
        ((equal cls "DUCT") '(0.118 0.451 0.518))
        ((equal cls "CABLE") '(0.702 0.353 0.055))
        ((equal cls "TRAY") '(0.400 0.400 0.400))
        ((equal cls "LIGHT") '(0.900 0.800 0.150))
        ((equal cls "EQUIPMENT") '(0.584 0.361 0.02))
        ((equal cls "SENSOR") '(0.328 0.109 0.783))
        (T '(0.323 0.371 0.445))))

(defun at-bim:sensor-predef (kind)
  "传感器类型 → IfcSensorTypeEnum。"
  "字符串"
  "示例: (at-bim:sensor-predef \"TEMP\") => \"TEMPERATURESENSOR\""
  (cond ((equal kind "TEMP") "TEMPERATURESENSOR")
        ((equal kind "HUMIDITY") "HUMIDITYSENSOR")
        ((equal kind "CO2") "CO2SENSOR")
        ((equal kind "PM25") "IONCONCENTRATIONSENSOR")
        ((equal kind "SMOKE") "SMOKESENSOR")
        ((equal kind "MOTION") "MOVEMENTSENSOR")
        ((equal kind "WATER") "WATERSENSOR")
        ((equal kind "LIGHT") "LIGHTSENSOR")
        ((equal kind "PRESSURE") "PRESSURESENSOR")
        (T "USERDEFINED")))

(defun at-bim:ifc-style (item cls / rgb col shade style)
  "给 representation item 加按类型着色的 IfcStyledItem（IFC4 样式三元组）。"
  "StyledItem 实体 ID"
  "示例: (at-bim:ifc-style solid \"WALL\")"
  (setq rgb (at-bim:ifc-rgb cls))
  (setq col (at-bim:ifc-w "IFCCOLOURRGB"
                          (list "$" (at-bim:ifc-real (car rgb))
                                (at-bim:ifc-real (cadr rgb))
                                (at-bim:ifc-real (caddr rgb)))))
  (setq shade (at-bim:ifc-w "IFCSURFACESTYLESHADING"
                            (list (at-bim:ifc-r col) "$")))
  (setq style (at-bim:ifc-w "IFCSURFACESTYLE"
                            (list (at-bim:ifc-s (strcat "ATBIM-" cls))
                                  (at-bim:ifc-en "BOTH")
                                  (at-bim:ifc-l (list (at-bim:ifc-r shade))))))
  (at-bim:ifc-w "IFCSTYLEDITEM"
                (list (at-bim:ifc-r item)
                      (at-bim:ifc-l (list (at-bim:ifc-r style)))
                      "$")))

;;; ---------------------------------------------------------------- 材料 / 属性集

(defun at-bim:ifc-material (name / p id)
  "IFCMATERIAL，按名称缓存复用。"
  "实体 ID"
  "示例: (at-bim:ifc-material \"C30\")"
  (setq p (assoc name (at-bim:ctx-get "MATERIALS")))
  (if p
      (cdr p)
      (progn
        (setq id (at-bim:ifc-w "IFCMATERIAL" (list (at-bim:ifc-s name) "$" "$")))
        (at-bim:ctx-set "MATERIALS" (cons (cons name id) (at-bim:ctx-get "MATERIALS")))
        id)))

(defun at-bim:ifc-material-layerset (name th
                                         / key p mat layer ls usage)
  "墙体材质层：IfcMaterialLayerSet + IfcMaterialLayerSetUsage（按名称+厚度缓存）。"
  "实体 ID"
  "示例: (at-bim:ifc-material-layerset "C30" 200.0)"
  (setq key (strcat name "|" (if th (rtos th 2 1) "0")))
  (setq p (assoc key (at-bim:ctx-get "LAYERSETS")))
  (if p
      (cdr p)
      (progn
        (setq mat (at-bim:ifc-material name))
        (setq layer (at-bim:ifc-w "IFCMATERIALLAYER"
                                  (list (at-bim:ifc-r mat)
                                        (at-bim:ifc-length (if th th 200.0))
                                        "$" "$" "$" "$" "$")))
        (setq ls (at-bim:ifc-w "IFCMATERIALLAYERSET"
                               (list (at-bim:ifc-l (list (at-bim:ifc-r layer)))
                                     (at-bim:ifc-s name) "$")))
        (setq usage (at-bim:ifc-w "IFCMATERIALLAYERSETUSAGE"
                                  (list (at-bim:ifc-r ls)
                                        (at-bim:ifc-en "AXIS2")
                                        (at-bim:ifc-en "POSITIVE")
                                        (at-bim:ifc-real 0.0) "$")))
        (at-bim:ctx-set "LAYERSETS"
                        (cons (cons key usage) (at-bim:ctx-get "LAYERSETS")))
        usage)))

(defun at-bim:ifc-material-layerset-custom (name th layers
                                              / key p mat layer ls usage ids lp)
  "墙体材料层：layers 为 ((材质 . 厚度mm) ...)，nil 时退回单层 name/th。"
  "实体 ID"
  "示例: (at-bim:ifc-material-layerset-custom \"C30\" 250 '((\"C30\" . 200) (\"XPS\" . 50)))"
  (if (null layers)
      (at-bim:ifc-material-layerset name th)
      (progn
        (setq key (strcat "L:" (vl-princ-to-string layers)))
        (setq p (assoc key (at-bim:ctx-get "LAYERSETS")))
        (if p
            (cdr p)
            (progn
              (setq ids nil)
              (foreach lp layers
                (setq layer (at-bim:ifc-w "IFCMATERIALLAYER"
                                          (list (at-bim:ifc-r
                                                 (at-bim:ifc-material (car lp)))
                                                (at-bim:ifc-length (cdr lp))
                                                "$" "$" "$" "$" "$")))
                (setq ids (append ids (list layer))))
              (setq ls (at-bim:ifc-w "IFCMATERIALLAYERSET"
                                     (list (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids))
                                           (at-bim:ifc-s (if name name "WALL")) "$")))
              (setq usage (at-bim:ifc-w "IFCMATERIALLAYERSETUSAGE"
                                        (list (at-bim:ifc-r ls)
                                              (at-bim:ifc-en "AXIS2")
                                              (at-bim:ifc-en "POSITIVE")
                                              (at-bim:ifc-real 0.0) "$")))
              (at-bim:ctx-set "LAYERSETS"
                              (cons (cons key usage) (at-bim:ctx-get "LAYERSETS")))
              usage)))))

(defun at-bim:ai-set-wall-layers-spec (spec / parts out p kv)
  "解析 \"C30:200,XPS:50\" 并设置墙体材料层。"
  "list"
  "示例: (at-bim:ai-set-wall-layers-spec \"C30:200,XPS:50\")"
  (setq out nil)
  (foreach p (at-bim:dxf-split spec ",")
    (setq kv (at-bim:dxf-split p ":"))
    (if (and (car kv) (cadr kv) (> (atof (cadr kv)) 0.0))
        (setq out (cons (cons (car kv) (atof (cadr kv))) out))))
  (at-bim:ai-set-wall-layers (reverse out)))

(defun at-bim:ai-set-wall-layers (layers)
  "设置项目墙体材料层：((材质 . 厚度mm) ...)；nil 恢复单层默认。"
  "值"
  "示例: (at-bim:ai-set-wall-layers '((\"C30\" . 200) (\"XPS\" . 50)))"
  (at-bim:proj-set "WALL-LAYERS" layers))

(defun at-bim:ifc-propvalue (v / tp)
  "把 Lisp 值格式化成 IFC 单值（Label / Real / Boolean / Integer）。"
  "IFC 值串"
  "示例: (at-bim:ifc-propvalue \"2h\") => \"IFCLABEL('2h')\""
  (setq tp (type v))
  (cond ((eq tp 'STR) (strcat "IFCLABEL(" (at-bim:ifc-s v) ")"))
        ((eq tp 'INT) (strcat "IFCINTEGER(" (itoa v) ")"))
        ((eq tp 'REAL) (strcat "IFCREAL(" (at-bim:ifc-real v) ")"))
        ((eq v T) "IFCBOOLEAN(.T.)")
        ((null v) "IFCBOOLEAN(.F.)")
        (T (strcat "IFCLABEL(" (at-bim:ifc-s (vl-princ-to-string v)) ")"))))

(defun at-bim:ifc-pset (owner name props / ids)
  "建立 IFCPROPERTYSET，props 为 ((名 . 值) ...)。"
  "实体 ID"
  "示例: (at-bim:ifc-pset owner \"Pset_AtBim\" '((\"FireRating\" . \"2h\")))"
  (setq ids (mapcar (function (lambda (p)
                                (at-bim:ifc-w "IFCPROPERTYSINGLEVALUE"
                                              (list (at-bim:ifc-s (car p)) "$"
                                                    (at-bim:ifc-propvalue (cdr p)) "$"))))
                    props))
  (at-bim:ifc-w "IFCPROPERTYSET"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      (at-bim:ifc-s name) "$"
                      (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids)))))

(defun at-bim:ifc-relpset (owner element pset)
  "IFCRELDEFINESBYPROPERTIES：element 挂 pset。"
  "实体 ID"
  "示例: (at-bim:ifc-relpset owner el pset)"
  (at-bim:ifc-w "IFCRELDEFINESBYPROPERTIES"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      "$" "$" (at-bim:ifc-l (list (at-bim:ifc-r element)))
                      (at-bim:ifc-r pset))))

(defun at-bim:ifc-quantity (name val / q)
  "把一个 Qto 项写成 IfcQuantity* 实体；未知项返回 nil。"
  "实体 ID 或 nil"
  "示例: (at-bim:ifc-quantity \"Volume\" 1.25)"
  (cond
    ((equal name "Length")
     (setq q (at-bim:ifc-w "IFCQUANTITYLENGTH"
                           (list (at-bim:ifc-s "Length") "$" "$"
                                 (at-bim:ifc-real (/ (float val) 1000.0)) "$"))))
    ((equal name "Area")
     (setq q (at-bim:ifc-w "IFCQUANTITYAREA"
                           (list (at-bim:ifc-s "Area") "$" "$"
                                 (at-bim:ifc-real val) "$"))))
    ((equal name "Volume")
     (setq q (at-bim:ifc-w "IFCQUANTITYVOLUME"
                           (list (at-bim:ifc-s "Volume") "$" "$"
                                 (at-bim:ifc-real val) "$"))))
    ((equal name "Weight")
     (setq q (at-bim:ifc-w "IFCQUANTITYWEIGHT"
                           (list (at-bim:ifc-s "Weight") "$" "$"
                                 (at-bim:ifc-real val) "$"))))
    (T nil))
  q)

(defun at-bim:ifc-qto (owner name qto / ids q)
  "建立 IFCELEMENTQUANTITY，qto 为 ((Area . v) (Volume . v) ...)。"
  "实体 ID 或 nil"
  "示例: (at-bim:ifc-qto owner \"Qto_AtBimBaseQuantities\" qto)"
  (setq ids nil)
  (foreach p qto
    (setq q (at-bim:ifc-quantity (car p) (cdr p)))
    (if q (setq ids (append ids (list q)))))
  (if (null ids)
      nil
      (at-bim:ifc-w "IFCELEMENTQUANTITY"
                    (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                          (at-bim:ifc-s name) "$" "$"
                          (at-bim:ifc-l (mapcar 'at-bim:ifc-r ids))))))

(defun at-bim:ifc-relqto (owner element qto)
  "IFCRELDEFINESBYPROPERTIES：element 挂 IfcElementQuantity。"
  "实体 ID"
  "示例: (at-bim:ifc-relqto owner el qto-id)"
  (at-bim:ifc-w "IFCRELDEFINESBYPROPERTIES"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      "$" "$" (at-bim:ifc-l (list (at-bim:ifc-r element)))
                      (at-bim:ifc-r qto))))

(defun at-bim:ifc-apply-qto (owner element opts / qto q)
  "若 opts 带 QTO，则给 element 挂 IfcElementQuantity；返回 element。"
  "实体 ID"
  "示例: (at-bim:ifc-apply-qto owner el opts)"
  (setq qto (cdr (assoc "QTO" opts)))
  (if qto
      (progn
        (setq q (at-bim:ifc-qto owner "Qto_AtBimBaseQuantities" qto))
        (if q (at-bim:ifc-relqto owner element q))))
  element)

(defun at-bim:ifc-relmaterial (owner elements mat)
  "IFCRELASSOCIATESMATERIAL。"
  "实体 ID"
  "示例: (at-bim:ifc-relmaterial owner (list el) mat)"
  (at-bim:ifc-w "IFCRELASSOCIATESMATERIAL"
                (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                      "$" "$" (at-bim:ifc-l (mapcar 'at-bim:ifc-r elements))
                      (at-bim:ifc-r mat))))

;;; ---------------------------------------------------------------- 构件

(defun at-bim:ifc-contained-add (storey-id element-id / p rest)
  "把构件记到楼层待归属表，导出结束时统一写 IfcRelContainedInSpatialStructure。"
  "element-id"
  "示例: (at-bim:ifc-contained-add storey-id el)"
  (setq p (assoc storey-id (at-bim:ctx-get "CONTAINED")))
  (setq rest (vl-remove-if (function (lambda (x) (equal (car x) storey-id)))
                           (at-bim:ctx-get "CONTAINED")))
  (if p
      (at-bim:ctx-set "CONTAINED"
                      (cons (cons storey-id (cons element-id (cdr p))) rest))
      (at-bim:ctx-set "CONTAINED"
                      (cons (cons storey-id (list element-id)) rest)))
  element-id)

(defun at-bim:ifc-space-add (storey-id element-id / p rest)
  "把 IfcSpace 记到楼层的“空间聚合”表。
IfcSpace 是空间结构元素，不能走 IfcRelContainedInSpatialStructure（WR31），
结束导出时用 IfcRelAggregates 从楼层聚合。"
  "element-id"
  "示例: (at-bim:ifc-space-add storey-id space-id)"
  (setq p (assoc storey-id (at-bim:ctx-get "SPACES")))
  (setq rest (vl-remove-if (function (lambda (x) (equal (car x) storey-id)))
                           (at-bim:ctx-get "SPACES")))
  (if p
      (at-bim:ctx-set "SPACES"
                      (cons (cons storey-id (cons element-id (cdr p))) rest))
      (at-bim:ctx-set "SPACES"
                      (cons (cons storey-id (list element-id)) rest)))
  element-id)

(defun at-bim:ifc-storey-info (storey-key)
  "取楼层信息：返回 (storey-id plc elev)，无此层返回 nil。"
  "list 或 nil"
  "示例: (at-bim:ifc-storey-info \"F1\")"
  (cdr (assoc storey-key (at-bim:ctx-get "STOREYS"))))

(defun at-bim:ifc-element (class storey-key name pts z h opts
                           / sp plc prof solid shape el owner mat pset w inner stype)
  "建立一个竖向拉伸构件并归属楼层，返回实体 ID。
class: WALL/WALLSTANDARD/COLUMN/BEAM/SLAB/STAIR/DOOR/WINDOW/OPENING
pts: 底面轮廓二维点表（绝对坐标 mm）；z: 底标高 mm；h: 拉伸高 mm。
opts: ((\"MATERIAL\" . \"C30\") (\"PSET\" . ((\"k\" . v)...)) (\"WIDTH\" . 1000.0))"
  "实体 ID"
  "示例: (at-bim:ifc-element \"WALL\" \"F1\" \"W-01\" pts 0.0 3000.0 opts)"
  (setq sp (at-bim:ifc-storey-info storey-key))
  (if (null sp)
      (progn (princ (strcat "\nat-bim:ifc-element: 没有楼层 " storey-key)) nil)
      (progn
        (setq plc (at-bim:ifc-plc (cadr sp) 0.0 0.0 (- z (caddr sp))))
        (setq inner (cdr (assoc "INNER" opts)))
        (if inner
            (setq prof (at-bim:ifc-profile-voids name pts inner))
            (setq prof (at-bim:ifc-profile name pts)))
        (setq solid (at-bim:ifc-extrude prof h))
        (at-bim:ifc-style solid class)
        (setq shape (at-bim:ifc-shape solid))
        (setq owner (at-bim:ctx-get "OWNER"))
        (setq w (cdr (assoc "WIDTH" opts)))
        (if (null w) (setq w (* h 2.0)))
        (cond
          ((= class "WALL")
           (setq el (at-bim:ifc-w "IFCWALL"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "SOLIDWALL")))))
          ((= class "WALLSTANDARD")
           (setq el (at-bim:ifc-w "IFCWALLSTANDARDCASE"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "STANDARD")))))
          ((= class "COLUMN")
           (setq el (at-bim:ifc-w "IFCCOLUMN"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "COLUMN")))))
          ((= class "BEAM")
           (setq el (at-bim:ifc-w "IFCBEAM"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "BEAM")))))
          ((= class "SLAB")
           (setq el (at-bim:ifc-w "IFCSLAB"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "FLOOR")))))
          ((= class "FLOOR")
           (setq el (at-bim:ifc-w "IFCSLAB"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "FLOOR")))))
          ((= class "STAIR")
           (setq el (at-bim:ifc-w "IFCSTAIR"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "STRAIGHT_RUN_STAIR")))))
          ((= class "DOOR")
           (setq el (at-bim:ifc-w "IFCDOOR"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-length h) (at-bim:ifc-length w)
                                        (at-bim:ifc-en "DOOR") "$" "$"))))
          ((= class "SENSOR")
           (setq stype (cdr (assoc "SensorType"
                                   (cdr (assoc "PSET" opts)))))
           (setq el (at-bim:ifc-w "IFCSENSOR"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en (at-bim:sensor-predef stype))))))
          ((= class "DUCT")
           (setq el (at-bim:ifc-w "IFCDUCTSEGMENT"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "RIGIDSEGMENT")))))
          ((= class "CABLE")
           (setq el (at-bim:ifc-w "IFCCABLESEGMENT"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "CABLESEGMENT")))))
          ((= class "TRAY")
           (setq el (at-bim:ifc-w "IFCCABLECARRIERSEGMENT"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "CABLETRAY")))))
          ((= class "LIGHT")
           (setq el (at-bim:ifc-w "IFCLIGHTFIXTURE"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "POINTSOURCE")))))
          ((= class "EQUIPMENT")
           (setq el (at-bim:ifc-w "IFCFURNISHINGELEMENT"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"))))
          ((= class "WINDOW")
           (setq el (at-bim:ifc-w "IFCWINDOW"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-length h) (at-bim:ifc-length w)
                                        (at-bim:ifc-en "WINDOW") "$" "$"))))
          ((= class "SPACE")
           (setq el (at-bim:ifc-w "IFCSPACE"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "ELEMENT")
                                        (at-bim:ifc-en "INTERNAL") "$"))))
          (T
           (setq el (at-bim:ifc-w "IFCOPENINGELEMENT"
                                  (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                        (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                        (at-bim:ifc-r shape) "$"
                                        (at-bim:ifc-en "OPENING"))))))
        (if (equal class "SPACE")
            (at-bim:ifc-space-add (car sp) el)
            (at-bim:ifc-contained-add (car sp) el))
        (setq mat (cdr (assoc "MATERIAL" opts)))
        (if mat (at-bim:ifc-relmaterial owner (list el) (at-bim:ifc-material mat)))
        (setq pset (cdr (assoc "PSET" opts)))
        (if pset (at-bim:ifc-relpset owner el (at-bim:ifc-pset owner "Pset_AtBim" pset)))
        (at-bim:ifc-apply-qto owner el opts)
        el)))

(defun at-bim:ifc-door-window-type (owner kind tname / key types hit el nm)
  "取/建 IfcDoorType / IfcWindowType，按 kind+tname 缓存。"
  "实体 ID"
  "示例: (at-bim:ifc-door-window-type owner \"DOOR\" \"M0921\")"
  (setq nm (if (and tname (/= tname "")) tname
               (if (= kind "DOOR") "DOOR" "WINDOW")))
  (setq key (strcat kind "|" nm)
        types (at-bim:ctx-get "TYPES")
        hit (assoc key types))
  (if hit
      (cdr hit)
      (progn
        (setq el (if (= kind "DOOR")
                     (at-bim:ifc-w "IFCDOORTYPE"
                                   (list (at-bim:ifc-s (at-bim:ifc-guid))
                                         (at-bim:ifc-r owner) (at-bim:ifc-s nm)
                                         "$" "$" "$" "$" "$" "$"
                                         (at-bim:ifc-en "DOOR")
                                         (at-bim:ifc-en "NOTDEFINED")
                                         ".F." "$"))
                     (at-bim:ifc-w "IFCWINDOWTYPE"
                                   (list (at-bim:ifc-s (at-bim:ifc-guid))
                                         (at-bim:ifc-r owner) (at-bim:ifc-s nm)
                                         "$" "$" "$" "$" "$" "$"
                                         (at-bim:ifc-en "WINDOW")
                                         (at-bim:ifc-en "SINGLE_PANEL")
                                         ".F." "$"))))
        (at-bim:ctx-set "TYPES" (cons (cons key el) types))
        el)))

(defun at-bim:ifc-type-attach (owner el kind tname / tp)
  "给门窗挂 IfcRelDefinesByType。"
  "实体 ID"
  "示例: (at-bim:ifc-type-attach owner door \"DOOR\" \"M0921\")"
  (setq tp (at-bim:ifc-door-window-type owner kind tname))
  (if tp
      (at-bim:ifc-w "IFCRELDEFINESBYTYPE"
                    (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                          "$" "$" (at-bim:ifc-l (list (at-bim:ifc-r el)))
                          (at-bim:ifc-r tp))))
  el)

(defun at-bim:ifc-opening (storey-key name pts z h host-id / el)
  "建洞口（IfcOpeningElement）并挂到 host（IfcRelVoidsElement）。"
  "洞口实体 ID"
  "示例: (at-bim:ifc-opening \"F1\" \"O-01\" pts 900.0 2000.0 wall-id)"
  (setq el (at-bim:ifc-element "OPENING" storey-key name pts z h nil))
  (if el
      (at-bim:ifc-w "IFCRELVOIDSELEMENT"
                    (list (at-bim:ifc-s (at-bim:ifc-guid))
                          (at-bim:ifc-r (at-bim:ctx-get "OWNER"))
                          "$" "$" (at-bim:ifc-r host-id) (at-bim:ifc-r el))))
  el)

(defun at-bim:ifc-fill (storey-key name kind pts z h w opening-id type-name
                        / sp plc prof solid shape el owner)
  "为洞口建 IfcDoor/IfcWindow 并挂 IfcRelFillsElement；
type-name 非空时按 TypeMark 生成 IfcDoorType/IfcWindowType。"
  "实体 ID"
  "示例: (at-bim:ifc-fill \"F1\" \"D-01\" \"DOOR\" pts 0.0 2100.0 1000.0 op-id \"M0921\")"
  (setq sp (at-bim:ifc-storey-info storey-key))
  (if (null sp)
      nil
      (progn
        (setq owner (at-bim:ctx-get "OWNER"))
        (setq plc (at-bim:ifc-plc (cadr sp) 0.0 0.0 (- z (caddr sp))))
        (setq prof (at-bim:ifc-profile name pts))
        (setq solid (at-bim:ifc-extrude prof h))
        (at-bim:ifc-style solid kind)
        (setq shape (at-bim:ifc-shape solid))
        (setq el (at-bim:ifc-w (if (= kind "DOOR") "IFCDOOR" "IFCWINDOW")
                               (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                     (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                     (at-bim:ifc-r shape) "$"
                                     (at-bim:ifc-length h) (at-bim:ifc-length w)
                                     (at-bim:ifc-en (if (= kind "DOOR") "DOOR" "WINDOW"))
                                     "$" "$")))
        (at-bim:ifc-w "IFCRELFILLSELEMENT"
                      (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                            "$" "$" (at-bim:ifc-r opening-id) (at-bim:ifc-r el)))
        (at-bim:ifc-contained-add (car sp) el)
        (at-bim:ifc-type-attach owner el kind type-name)
        el)))

(defun at-bim:ifc-pipe-entity (storey-key name pts dia opts cls
                               / sp owner plc solids i s shape el elev
                                 etype predef)
  "线性 MEP 导出：分段 IfcSweptDiskSolid，合成一个管线/风管/电缆/桥架实体。
cls 缺省 \"PIPE\"，支持 PIPE/DUCT/CABLE/TRAY。"
  "实体 ID"
  "示例: (at-bim:ifc-pipe-entity \"L1\" \"P-01\" pts 100.0 nil \"PIPE\")"
  (if (or (null cls) (= cls "")) (setq cls "PIPE"))
  (setq sp (at-bim:ifc-storey-info storey-key))
  (if (or (null sp) (< (length pts) 2))
      nil
      (progn
        (setq owner (at-bim:ctx-get "OWNER")
              elev (caddr sp))
        (setq plc (at-bim:ifc-plc (cadr sp) 0.0 0.0 0.0))
        (setq solids nil
              i 0)
        (while (< i (1- (length pts)))
          (setq s (at-bim:ifc-sweptdisk
                   (list (list (car (nth i pts)) (cadr (nth i pts))
                               (- (caddr (nth i pts)) elev))
                         (list (car (nth (1+ i) pts)) (cadr (nth (1+ i) pts))
                               (- (caddr (nth (1+ i) pts)) elev)))
                   (/ dia 2.0)))
          (setq solids (append solids (list s)))
          (setq i (1+ i)))
        (foreach s solids (at-bim:ifc-style s cls))
        (setq shape (at-bim:ifc-shape-multi solids "AdvancedSweptSolid"))
        (setq etype (cond ((= cls "DUCT") "IFCDUCTSEGMENT")
                          ((= cls "CABLE") "IFCCABLESEGMENT")
                          ((= cls "TRAY") "IFCCABLECARRIERSEGMENT")
                          (T "IFCPIPESEGMENT"))
              predef (cond ((= cls "DUCT") "RIGIDSEGMENT")
                           ((= cls "CABLE") "CABLESEGMENT")
                           ((= cls "TRAY") "CABLETRAY")
                           (T "RIGIDSEGMENT")))
        (setq el (at-bim:ifc-w etype
                               (list (at-bim:ifc-s (at-bim:ifc-guid)) (at-bim:ifc-r owner)
                                     (at-bim:ifc-s name) "$" "$" (at-bim:ifc-r plc)
                                     (at-bim:ifc-r shape) "$"
                                     (at-bim:ifc-en predef))))
        (at-bim:ifc-contained-add (car sp) el)
        (if (cdr (assoc "PSET" opts))
            (at-bim:ifc-relpset owner el
                                (at-bim:ifc-pset owner "Pset_AtBim"
                                                 (cdr (assoc "PSET" opts)))))
        (at-bim:ifc-apply-qto owner el opts)
        el)))

;;; ---------------------------------------------------------------- 导出生命周期

(defun at-bim:ifc-begin (path project-name levels
                         / fp owner units g site-plc site bld-plc bld key item
                         storey-plc storey-id storeys)
  "开始一次导出：建单位/上下文/项目-场地-建筑-楼层，返回 T（失败 nil）。
levels: ((\"F1\" \"一层\" 0.0) (\"F2\" \"二层\" 3600.0) ...)"
  "T / nil"
  "示例: (at-bim:ifc-begin \"C:/tmp/a.ifc\" \"某办公楼\" '((\"F1\" \"一层\" 0.0)))"
  (setq fp (at-bim:ifc-open path))
  (if (null fp)
      nil
      (progn
        (setq *at-bim:ifc-ctx* nil)
        (at-bim:ctx-set "FP" fp)
        (at-bim:ctx-set "PATH" path)
        (setq owner (at-bim:ifc-ownerhistory))
        (at-bim:ctx-set "OWNER" owner)
        (setq units (at-bim:ifc-units))
        (setq g (at-bim:ifc-geomctx))
        (at-bim:ctx-set "CTX" (car g))
        (at-bim:ctx-set "SUBCTX" (cadr g))
        (at-bim:ctx-set "PROJECT"
                        (at-bim:ifc-project owner units (car g) project-name))
        ;; DXF 导入的模型已经平移到局部坐标，测量原点记在 *at-bim:ifc-origin*；
        ;; 把原点写进 IfcSite placement，模型在 IFC 里仍对得上大地坐标。
        (if *at-bim:ifc-origin*
            (setq site-plc (at-bim:ifc-plc nil (car *at-bim:ifc-origin*)
                                          (cadr *at-bim:ifc-origin*) 0.0))
            (setq site-plc (at-bim:ifc-plc nil 0.0 0.0 0.0)))
        (setq site (at-bim:ifc-site owner site-plc "场地"))
        (at-bim:ctx-set "SITE" site)
        (setq bld-plc (at-bim:ifc-plc site-plc 0.0 0.0 0.0))
        (setq bld (at-bim:ifc-building owner bld-plc project-name))
        (at-bim:ctx-set "BUILDING" bld)
        (at-bim:ifc-relaggregates owner (at-bim:ctx-get "PROJECT") (list site))
        (at-bim:ifc-relaggregates owner site (list bld))
        (setq storeys nil)
        (foreach item levels
          (setq key (car item))
          (setq storey-plc (at-bim:ifc-plc bld-plc 0.0 0.0 (caddr item)))
          (setq storey-id (at-bim:ifc-storey owner storey-plc (cadr item) (caddr item)))
          (setq storeys (cons (list key storey-id storey-plc (caddr item)) storeys)))
        (at-bim:ctx-set "STOREYS" (reverse storeys))
        (at-bim:ifc-relaggregates owner bld (mapcar 'cadr storeys))
        T)))

(defun at-bim:ifc-end (/ container storey-id ids spaces)
  "结束导出：写各楼层的空间归属/聚合关系、文件尾并关闭，返回文件路径。"
  "文件路径"
  "示例: (at-bim:ifc-end)"
  (setq container (at-bim:ctx-get "CONTAINED"))
  (foreach c container
    (setq storey-id (car c)
          ids (cdr c))
    (if ids
        (at-bim:ifc-relcontained (at-bim:ctx-get "OWNER") ids storey-id)))
  ;; IfcSpace 不能用 ContainedInSpatialStructure（WR31），改由楼层聚合
  (setq spaces (at-bim:ctx-get "SPACES"))
  (foreach c spaces
    (setq storey-id (car c)
          ids (cdr c))
    (if ids
        (at-bim:ifc-relaggregates (at-bim:ctx-get "OWNER") storey-id ids)))
  (at-bim:ifc-close (at-bim:ctx-get "FP"))
  (at-bim:ctx-get "PATH"))

;;; ---------------------------------------------------------------- 引用校验

(defun at-bim:line-refs (line / c num out on)
  "取出一行里所有 #引用 的数字串（不含 #）；用整数累加，避免逐字符 substr。"
  "字符串列表"
  "示例: (at-bim:line-refs \"#1=IFCX(#2,#3);\") => (\"2\" \"3\")"
  (setq out nil num nil on nil)
  (foreach c (vl-string->list line)
    (cond
      ((= c 35)
       (if num (setq out (cons (itoa num) out)))
       (setq num nil on T))
      ((and on (<= 48 c) (<= c 57))
       (setq num (if num (+ (* num 10) (- c 48)) (- c 48))))
      (t
       (if num (setq out (cons (itoa num) out)))
       (setq num nil on nil))))
  (if num (setq out (cons (itoa num) out)))
  (reverse out))

(defun at-bim:read-text (path / ad s)
  "用 ADODB.Stream 一次读入整个文本文件；COM 不可用时返回 nil。"
  "字符串或 nil"
  "示例: (at-bim:read-text \"C:/tmp/a.ifc\")"
  (setq ad (vl-catch-all-apply 'vlax-create-object (list "ADODB.Stream")))
  (if (vl-catch-all-error-p ad)
      nil
      (progn
        (vl-catch-all-apply 'vlax-put-property (list ad 'Type 2))
        (vl-catch-all-apply 'vlax-put-property (list ad 'Charset "utf-8"))
        (vl-catch-all-apply 'vlax-invoke (list ad 'Open))
        (vl-catch-all-apply 'vlax-invoke-method (list ad 'LoadFromFile path))
        (setq s (vl-catch-all-apply 'vlax-invoke-method (list ad 'ReadText -1)))
        (vl-catch-all-apply 'vlax-invoke-method (list ad 'Close))
        (vl-catch-all-apply 'vlax-release-object (list ad))
        (if (vl-catch-all-error-p s) nil s))))

(defun at-bim:regexp-matches (txt pat / re ms res m)
  "用 VBScript.RegExp 全局匹配，返回匹配字符串表；COM 不可用返回 nil。"
  "字符串表或 nil"
  "示例: (at-bim:regexp-matches \"#1 #22\" \"#[0-9]+\")"
  (setq re (vl-catch-all-apply 'vlax-create-object (list "Vbscript.RegExp")))
  (if (vl-catch-all-error-p re)
      nil
      (progn
        (vlax-put-property re "Global" 1)
        (vlax-put-property re "Multiline" 1)
        (vlax-put-property re "Pattern" pat)
        (setq ms (vl-catch-all-apply 'vlax-invoke-method (list re "Execute" txt)))
        (setq res nil)
        (if (not (vl-catch-all-error-p ms))
            (vlax-for m ms
              (setq res (cons (vlax-get-property m "Value") res))))
        (vlax-release-object re)
        (reverse res))))

(defun at-bim:ifc-refs-lines (lines / line i n maxdef refs bad defs sd r id)
  "按行解析的引用完整性检查（COM 不可用时的回退）。"
  "list"
  "示例: (at-bim:ifc-refs-lines (at-bim:read-lines \"C:/tmp/a.ifc\"))"
  (setq n 0 maxdef 0 refs nil defs nil bad nil)
  (foreach line lines
    (if (at-bim:string-prefix-p line "#")
        (progn
          (setq i (vl-string-search "=" line))
          (if i
              (progn
                (setq n (1+ n))
                (setq defs (cons (substr line 2 (1- i)) defs))
                (setq maxdef (max maxdef (atoi (substr line 2 (1- i)))))))
          (setq refs (append (at-bim:line-refs line) refs)))))
  (if (= n maxdef)
      (foreach r refs
        (setq id (atoi r))
        (if (or (< id 1) (> id maxdef))
            (if (null bad) (setq bad r))))
      (progn
        (setq sd (vl-sort defs (function (lambda (a b) (< (atoi a) (atoi b))))))
        (foreach r (vl-sort refs (function (lambda (a b) (< (atoi a) (atoi b)))))
          (while (and sd (< (atoi (car sd)) (atoi r)))
            (setq sd (cdr sd)))
          (if (or (null sd) (/= (atoi (car sd)) (atoi r)))
              (if (null bad) (setq bad r))))))
  (list n (length refs) (if bad 1 0) bad))

(defun at-bim:ifc-refs (path lines / txt defs refs n maxdef bad d r id)
  "检查 IFC 引用完整性：每个 #id 都有定义。
优先用 ADODB + RegExp 整文件匹配（1000 构件约 0.5s）；COM 不可用时按行回退。
at-bim 导出器的实体 ID 连续（1..N），悬空检查退化为 id 范围判断。
返回 (定义数 引用数 悬空数 第一个悬空引用)。"
  "list"
  "示例: (at-bim:ifc-refs \"C:/tmp/a.ifc\")"
  (setq txt (at-bim:read-text path))
  (if (null txt)
      (progn
        (if (null lines) (setq lines (at-bim:read-lines path)))
        (at-bim:ifc-refs-lines lines))
      (progn
        (setq defs (at-bim:regexp-matches txt "#[0-9]+=")
              refs (at-bim:regexp-matches txt "#[0-9]+"))
        (if (or (null defs) (null refs))
            (progn
              (if (null lines) (setq lines (at-bim:read-lines path)))
              (at-bim:ifc-refs-lines lines))
            (progn
              (setq n (length defs) maxdef 0 bad nil)
              (foreach d defs
                (setq id (atoi (substr d 2 (1- (strlen d)))))
                (if (> id maxdef) (setq maxdef id)))
              (if (= n maxdef)
                  (progn
                    (foreach r refs
                      (setq id (atoi (substr r 2)))
                      (if (and (or (< id 1) (> id maxdef)) (null bad))
                          (setq bad r)))
                    (list n (length refs) (if bad 1 0) bad))
                  (progn
                    (if (null lines) (setq lines (at-bim:read-lines path)))
                    (at-bim:ifc-refs-lines lines))))))))

;;; ---------------------------------------------------------------- 示例模型（验收用）

(defun at-bim:ai-ifc-demo (path / levels walls lv k z slab col beam wall door rep refs)
  "AI 入口：导出一栋两层小楼的完整 IFC（墙/板/柱/梁/门洞/PSet/材料），返回校验报告。
用于验收 IFC 链路；path 为 nil 时写到 %TEMP%/atbim-demo.ifc。"
  "string"
  "示例: (at-bim:ai-ifc-demo nil)"
  (if (null path)
      (setq path (strcat (getvar "TEMPPREFIX") "atbim-demo.ifc")))
  (setq *at-bim:ifc-origin* nil)
  (setq levels (list (list "F1" "一层" 0.0) (list "F2" "二层" 3600.0)))
  (setq walls (list
               (cons "W-S" (list (list 0.0 -100.0) (list 6000.0 -100.0)
                                 (list 6000.0 100.0) (list 0.0 100.0)))
               (cons "W-N" (list (list 0.0 3900.0) (list 6000.0 3900.0)
                                 (list 6000.0 4100.0) (list 0.0 4100.0)))
               (cons "W-W" (list (list -100.0 -100.0) (list 100.0 -100.0)
                                 (list 100.0 4100.0) (list -100.0 4100.0)))
               (cons "W-E" (list (list 5900.0 -100.0) (list 6100.0 -100.0)
                                 (list 6100.0 4100.0) (list 5900.0 4100.0)))))
  (setq slab (list (list 0.0 0.0) (list 6000.0 0.0)
                   (list 6000.0 4000.0) (list 0.0 4000.0)))
  (setq col (list (list 0.0 0.0) (list 400.0 0.0)
                  (list 400.0 400.0) (list 0.0 400.0)))
  (setq beam (list (list 0.0 3000.0) (list 6000.0 3000.0)
                   (list 6000.0 3300.0) (list 0.0 3300.0)))
  (setq door (list (list 2500.0 -150.0) (list 3500.0 -150.0)
                   (list 3500.0 150.0) (list 2500.0 150.0)))
  (if (null (at-bim:ifc-begin path "at-bim 示例楼" levels))
      "FAIL: 无法开始导出"
      (progn
        (foreach lv levels
          (setq k (car lv)
                z (caddr lv))
          (foreach w walls
            (setq wall (at-bim:ifc-element "WALL" k (car w) (cdr w) z 3000.0
                                           (list (cons "MATERIAL" "C30")
                                                 (cons "PSET" (list (cons "IsExternal" T)
                                                                    (cons "FireRating" "2h"))))))
            (if (= k "F1")
                (if (= (car w) "W-S")
                    (at-bim:ifc-opening k "O-D1" door 0.0 2100.0 wall))))
          (at-bim:ifc-element "SLAB" k "S-1" slab (- z 120.0) 120.0
                              (list (cons "MATERIAL" "C30")))
          (at-bim:ifc-element "COLUMN" k "C-1" col z 3000.0
                              (list (cons "MATERIAL" "C30")))
          (at-bim:ifc-element "BEAM" k "B-1" beam (+ z 2400.0) 600.0
                              (list (cons "MATERIAL" "C30")))
          (if (= k "F1")
              (at-bim:ifc-element "DOOR" k "D-1" door z 2100.0
                                  (list (cons "MATERIAL" "木材")
                                        (cons "WIDTH" 1000.0)))))
        (at-bim:ifc-end)
        (setq rep (at-bim:ifc-validate path nil))
        (setq refs (at-bim:ifc-refs path nil))
        (strcat "file=" path
                " header=" (cadr rep)
                " entities=" (itoa (caddr rep))
                " footer=" (cadddr rep)
                " ascii=" (nth 4 rep)
                " defs=" (itoa (car refs))
                " dangling=" (itoa (caddr refs))))))



;;; ---------------------------------------------------------------- GUID 持久化

(defun at-bim:ifc-guid-of (ent / d g)
  "取构件 LData 中已存的 IFC GUID；没有则生成并回写，保证多次导出同一个 GlobalId。
ent: ename 或 VLA 对象。"
  "22 字符 GUID"
  "示例: (at-bim:ifc-guid-of (car (entsel)))"
  (setq d (at-bim:get-data ent))
  (setq g (cdr (assoc "GUID" d)))
  (if g
      g
      (progn
        (setq g (at-bim:ifc-guid))
        (at-bim:set-data ent (cons (cons "GUID" g) d))
        g)))

(princ)
