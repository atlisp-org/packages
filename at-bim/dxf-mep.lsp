;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / dxf-mep.lsp — MEP DXF/T3 导入（给排水/暖通/电气）
;;
;; 识别 WALL 以外图层的 LINE/LWPOLYLINE/ARC：
;;   PIPE/VPIPE/VRV-PIPE     → PIPE   （圆管近似）
;;   DUCT                    → DUCT   （圆形近似，后续可换矩形风管）
;;   WIRE/CABLE              → CABLE
;;   CABLETRAY/TRAY          → TRAY
;;   EQUIP/EQ-/LIGHT         → EQUIPMENT / LIGHT
;;
;; 楼层仍按 DXF 的 Y 带分组；多图纸/多系统请配合 LEVELS / OFFSET / Z 选项。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "导入 MEP DXF" "(at-bim:mep-dxf-import-ui)")

(defun at-bim:mep-default-z (kind)
  "MEP 构件默认离楼面高度（mm）。"
  "实数"
  "示例: (at-bim:mep-default-z \\"DUCT\\")"
  (cond ((equal kind "DUCT") 2600.0)
        ((equal kind "TRAY") 2400.0)
        ((equal kind "CABLE") 2300.0)
        ((equal kind "PIPE") 2200.0)
        (T 0.0)))

(defun at-bim:mep-default-d (kind opts)
  "MEP 管线/风管近似直径（mm）。"
  "实数"
  "示例: (at-bim:mep-default-d \\"PIPE\\" nil)"
  (cond ((equal kind "DUCT") (at-bim:opt opts "DUCT-D" 400.0))
        ((equal kind "CABLE") (at-bim:opt opts "CABLE-D" 30.0))
        ((equal kind "TRAY") (at-bim:opt opts "TRAY-D" 100.0))
        (T (at-bim:opt opts "PIPE-D" 100.0))))

(defun at-bim:ai-import-dxf-mep (path opts
                                 / ana segs ins bands elevs levels origin offset
                                 dx dy b lv z zoff kind p1 p2 pt dia en made npipe
                                 nduct ncable ntray nequip nlight nfail only
                                 xs xmin lay ps lvlist has-levels project-origin
                                 band-origin)
  "AI 入口：把 MEP DXF 导入为 PIPE/DUCT/CABLE/TRAY/EQUIPMENT/LIGHT，返回报告。
opts:
  (\"LEVELS\" . ((ID 名称 标高 层高)...))  楼层表，缺省从 DXF 标高/Y 带推断
  (\"ORIGIN\" . (x y)) / (\"OFFSET\" . (dx dy))  坐标原点/平移
  (\"LEVEL\" . \"L3\")  只导入指定楼层
  (\"Z\" . 2300.0)     管线中心离楼面高度；按 kind 有默认值
  (\"PIPE-D\"/\"DUCT-D\"/\"CABLE-D\"/\"TRAY-D\") 近似直径
  (\"EQUIP-W\"/\"EQUIP-D\"/\"EQUIP-H\") 设备盒尺寸
  (\"MATERIAL\" . \"C30\") 材质
  (\"DRY\" . T) 只分析"
  "string"
  "示例: (at-bim:ai-import-dxf-mep \"C:/tmp/3-给排水.dxf\" nil)"
  (setq ana (at-bim:dxf-analyze path))
  (if (null ana)
      (strcat "FAIL: 无法读取 " path)
      (progn
        (setq segs (cdr (assoc "MEPLINES" ana))
              ins (cdr (assoc "MEPINSERTS" ana)))
        (if (and (null segs) (null ins))
            (strcat "FAIL: " path " 没有 MEP 图层几何")
            (progn
              (setq xs nil)
              (foreach s segs (setq xs (cons (cadr (cadr s)) xs)))
              (foreach pair ins (setq xs (cons (at-bim:dxf-py (cdr pair)) xs)))
              (setq bands (at-bim:dxf-bands xs))
              (if (null bands) (setq bands (list (list 0.0 1.0))))
              (setq elevs (cdr (assoc "ELEVS" ana))
                    levels (at-bim:opt opts "LEVELS" nil))
              (if (null levels)
                  (setq levels (at-bim:dxf-t3-levels bands elevs opts)))
              (setq xmin nil)
              (foreach s segs
                (if (or (null xmin) (< (car (car s)) xmin)) (setq xmin (car (car s))))
                (if (or (null xmin) (< (car (cadr s)) xmin)) (setq xmin (car (cadr s)))))
              (foreach pair ins
                (setq pt (cdr (assoc "PT" (cdr pair))))
                (if (and pt (or (null xmin) (< (car pt) xmin))) (setq xmin (car pt))))
              (if (null xmin) (setq xmin 0.0))
              (setq origin (at-bim:opt opts "ORIGIN" nil))
              (if (null origin)
                  (progn
                    (setq project-origin (at-bim:proj-get "ORIGIN"))
                    (setq origin (if project-origin project-origin
                                     (list xmin (car (car bands)))))))
              (setq offset (at-bim:opt opts "OFFSET" '(0.0 0.0))
                    dx (car offset) dy (cadr offset)
                    only (at-bim:opt opts "LEVEL" nil)
                    zoff (at-bim:opt opts "Z" nil))
              (if (at-bim:opt opts "DRY" nil)
                  (strcat "DRY MEP lines=" (itoa (length segs))
                          " inserts=" (itoa (length ins))
                          " bands=" (itoa (length bands))
                          " levels=" (at-bim:ai-level-list-from levels))
                  (progn
                    (setq has-levels (if (at-bim:level-raw) T nil))
                    (at-bim:proj-init)
                    (if has-levels
                        (foreach lv levels
                          (if (null (at-bim:level-get (car lv)))
                              (at-bim:level-add (car lv) (cadr lv)
                                                (caddr lv) (cadddr lv))))
                      (progn
                        (setq lvlist nil)
                        (foreach lv levels
                          (setq lvlist (cons (list (cons "ID" (car lv))
                                                   (cons "NAME" (cadr lv))
                                                   (cons "ELEV" (float (caddr lv)))
                                                   (cons "HEIGHT" (float (cadddr lv)))
                                                   (cons "ALIGN" (list 0.0 0.0)))
                                             lvlist)))
                        (at-bim:proj-set "LEVELS" (reverse lvlist))))
                    (if (null (at-bim:proj-get "ORIGIN"))
                        (at-bim:proj-set "ORIGIN" origin))
                    (if (null (at-bim:proj-get "NAME"))
                        (at-bim:proj-set "NAME" (vl-filename-base path)))
                    (setq made 0 npipe 0 nduct 0 ncable 0 ntray 0 nequip 0 nlight 0 nfail 0)
                    ;; 线状 MEP
                    (foreach s segs
                      (setq p1 (car s)
                            p2 (cadr s)
                            lay (caddr s)
                            kind (at-bim:mep-layer-kind lay)
                            b (at-bim:dxf-band-idx (cadr p2) bands)
                            lv (if b (nth b levels) nil))
                      (if (and lv (or (null only) (equal (car lv) only)))
                          (progn
                            (setq band-origin (list (car origin) (car (nth b bands)))
                                  z (+ (caddr lv)
                                       (if zoff zoff (at-bim:mep-default-z kind)))
                                  dia (at-bim:mep-default-d kind opts)
                                  p1 (at-bim:dxf-local (car p1) (cadr p1) band-origin)
                                  p2 (at-bim:dxf-local (car p2) (cadr p2) band-origin)
                                  p1 (list (+ (car p1) dx) (+ (cadr p1) dy) z)
                                  p2 (list (+ (car p2) dx) (+ (cadr p2) dy) z)
                                  ps (list (cons "Source" "MEP_DXF")
                                           (cons "SourceLayer" (if lay lay ""))))
                            (setq en (vl-catch-all-apply
                                      'at-bim:ai-flow
                                      (list (list p1 p2) dia z
                                            (list (cons "LEVEL" (car lv))
                                                  (cons "PSET" ps)
                                                  (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30")))
                                            kind (strcat kind "-MEP"))))
                            (if (vl-catch-all-error-p en)
                                (progn
                                  (princ (strcat "\nMEP flow error " kind ": "
                                                 (vl-catch-all-error-message en)))
                                  (setq en nil)))
                            (if en
                                (progn
                                  (setq made (1+ made))
                                  (cond ((equal kind "PIPE") (setq npipe (1+ npipe)))
                                        ((equal kind "DUCT") (setq nduct (1+ nduct)))
                                        ((equal kind "CABLE") (setq ncable (1+ ncable)))
                                        ((equal kind "TRAY") (setq ntray (1+ ntray)))))
                                (setq nfail (1+ nfail))))))
                    ;; 设备/灯具块
                    (foreach pair ins
                      (setq kind (car pair)
                            pt (cdr (assoc "PT" (cdr pair)))
                            b (at-bim:dxf-band-idx (cadr pt) bands)
                            lv (if b (nth b levels) nil))
                      (if (and lv (or (null only) (equal (car lv) only)))
                          (progn
                            (setq band-origin (list (car origin) (car (nth b bands)))
                                  p1 (at-bim:dxf-local (car pt) (cadr pt) band-origin)
                                  p1 (list (+ (car p1) dx) (+ (cadr p1) dy)
                                           (+ (caddr lv)
                                              (if (equal kind "LIGHT")
                                                  (at-bim:opt opts "LIGHT-Z" 2800.0)
                                                  (at-bim:opt opts "EQUIP-Z" 0.0)))))
                            (setq en (at-bim:ai-mep-box
                                      p1
                                      (at-bim:opt opts (if (equal kind "LIGHT") "LIGHT-W" "EQUIP-W") 600.0)
                                      (at-bim:opt opts (if (equal kind "LIGHT") "LIGHT-D" "EQUIP-D") 600.0)
                                      (at-bim:opt opts (if (equal kind "LIGHT") "LIGHT-H" "EQUIP-H") 200.0)
                                      (caddr p1) nil
                                      (if (equal kind "LIGHT") "LIGHT" "EQUIPMENT")
                                      (strcat kind "-MEP")))
                            (if en
                                (progn
                                  (setq made (1+ made))
                                  (if (equal kind "LIGHT")
                                      (setq nlight (1+ nlight))
                                      (setq nequip (1+ nequip))))
                                (setq nfail (1+ nfail))))))
                    (strcat "file=" path
                            " bands=" (itoa (length bands))
                            " pipe=" (itoa npipe)
                            " duct=" (itoa nduct)
                            " cable=" (itoa ncable)
                            " tray=" (itoa ntray)
                            " equipment=" (itoa nequip)
                            " light=" (itoa nlight)
                            " failed=" (itoa nfail)))))))))

(defun at-bim:mep-dxf-import-ui (/ path)
  "交互：选择 MEP DXF，导入给排水/暖通/电气构件。"
  "nil"
  "示例: (at-bim:mep-dxf-import-ui)"
  (@:help '("选择 MEP DXF：PIPE/DUCT/CABLE/TRAY/EQUIPMENT/LIGHT 导入当前楼层"))
  (setq path (getfiled "选择 MEP DXF" "" "dxf" 8))
  (if path
      (princ (strcat "\n" (at-bim:guard 'at-bim:ai-import-dxf-mep (list path nil)))))
  (princ))

(princ)
