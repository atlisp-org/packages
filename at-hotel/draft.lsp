;;; ============================================================
;;; at-hotel/draft.lsp — 房号标注、饰面平面表达、墙面立面展开
;;; 所有生成图元带 XDATA 应用标记，可重复生成并自动清理旧图元。
;;; ============================================================

(defun at-hotel:room-label-height (pts / box w h)
  "根据房间包围盒估算房间标注字高（mm）。"
  "实数"
  "(at-hotel:room-label-height pts)"
  (setq box (at-hotel:poly-bbox pts))
  (if (null box)
    180.0
    (progn
      (setq w (- (nth 2 box) (nth 0 box))
            h (- (nth 3 box) (nth 1 box)))
      (max 100.0 (min 280.0 (* (min w h) 0.06)))
    )
  )
)

(defun at-hotel:ai-room-label (room-no / rec ent pts cen box size e1 e2 res)
  "在房间中心生成房号 + 房型/面积标注，返回图元名表；失败 nil。
  重复调用会先删除该房间旧标注。示例: (at-hotel:ai-room-label \"L1-101\")"
  "图元名表或 nil"
  "(at-hotel:ai-room-label \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (progn
      (setq ent (at-hotel:record-get rec "ENT")
            pts (at-hotel:poly-points ent)
            cen (at-hotel:poly-centroid pts)
            box (at-hotel:poly-bbox pts)
            size (at-hotel:room-label-height pts))
      (if (or (null cen) (null box))
        (progn (princ "\nat-hotel: 房间边界无效。") nil)
        (progn
          (at-hotel:delete-room-markers room-no "AT_HOTEL_LABEL")
          (at-hotel:ensure-layer "AT-HOTEL-ANNO" 2)
          (setq e1 (at-hotel:make-text
                     (at-hotel:record-get rec "NO")
                     (list (car cen) (+ (cadr cen) (* size 0.75)))
                     (* size 1.15) "AT-HOTEL-ANNO")
                e2 (at-hotel:make-text
                     (strcat (at-hotel:record-get rec "TYPE")
                             " · "
                             (rtos (at-hotel:record-get rec "AREA") 2 2)
                             " m²")
                     (list (car cen) (- (cadr cen) (* size 0.35)))
                     (* size 0.55) "AT-HOTEL-ANNO"))
          (setq res nil)
          (if e1
            (progn
              (at-hotel:marker-set e1 "AT_HOTEL_LABEL"
                                   (at-hotel:record-get rec "NO") "ROOM")
              (setq res (append res (list e1)))))
          (if e2
            (progn
              (at-hotel:marker-set e2 "AT_HOTEL_LABEL"
                                   (at-hotel:record-get rec "NO") "ROOM")
              (setq res (append res (list e2)))))
          res
        )
      )
    )
  )
)

(defun at-hotel:ai-room-labels (/ out rooms rec res)
  "为全部房间生成/刷新房号面积标注，返回图元名表。"
  "图元名表或 nil"
  "(at-hotel:ai-room-labels)"
  (setq out nil rooms (at-hotel:ai-room-list))
  (foreach rec rooms
    (setq res (at-hotel:ai-room-label (at-hotel:record-get rec "NO")))
    (if res (setq out (append out res)))
  )
  out
)

(defun at-hotel:ai-room-label-clear (room-no / want)
  "删除房间房号标注；room-no 为空、\"*\" 时删除全部。返回删除数量。"
  "整数"
  "(at-hotel:ai-room-label-clear \"L1-101\")"
  (setq want (at-hotel:trim (at-hotel:str room-no)))
  (if (or (= want "") (= want "*"))
    (at-hotel:delete-all-markers "AT_HOTEL_LABEL")
    (at-hotel:delete-room-markers want "AT_HOTEL_LABEL")
  )
)

(defun at-hotel:ai-finish-plan (room-no / rec ent pts cen box size style h-obj
                                res e spec)
  "生成房间饰面平面表达：地面填充 + 地/墙/顶饰面编号标注，返回图元名表。
  重复调用会先删除该房间旧饰面表达。示例: (at-hotel:ai-finish-plan \"L1-101\")"
  "图元名表或 nil"
  "(at-hotel:ai-finish-plan \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (progn
      (setq ent (at-hotel:record-get rec "ENT")
            pts (at-hotel:poly-points ent)
            cen (at-hotel:poly-centroid pts)
            box (at-hotel:poly-bbox pts)
            size (at-hotel:room-label-height pts))
      (if (or (null cen) (null box))
        (progn (princ "\nat-hotel: 房间边界无效。") nil)
        (progn
          (at-hotel:delete-room-markers room-no "AT_HOTEL_FINISH")
          (at-hotel:ensure-layer "AT-HOTEL-FIN-FLOOR" 8)
          (at-hotel:ensure-layer "AT-HOTEL-FIN-WALL" 3)
          (at-hotel:ensure-layer "AT-HOTEL-FIN-CEILING" 4)
          (setq res nil
                style (at-hotel:finish-style
                        (at-hotel:room-finish-value rec "floor")))
          ;; 地面填充：按饰面编号选择图案/比例/颜色
          (setq h-obj (at-hotel:make-hatch
                        ent
                        (cdr (assoc "PATTERN" style))
                        (cdr (assoc "SCALE" style))
                        (cdr (assoc "COLOR" style))
                        "AT-HOTEL-FIN-FLOOR"
                        "AT_HOTEL_FINISH"
                        (at-hotel:record-get rec "NO")
                        "FLOOR"))
          (if h-obj (setq res (append res (list h-obj))))
          ;; 三行饰面编号标注，放在房间中心下方
          (setq size (max 70.0 (* size 0.42)))
          (foreach spec
            (list
              (list "AT-HOTEL-FIN-FLOOR" "FLOOR" "地"
                    (at-hotel:room-finish-value rec "floor") 2.35)
              (list "AT-HOTEL-FIN-WALL" "WALL" "墙"
                    (at-hotel:room-finish-value rec "wall") 2.95)
              (list "AT-HOTEL-FIN-CEILING" "CEILING" "顶"
                    (at-hotel:room-finish-value rec "ceiling") 3.55))
            (setq e (at-hotel:make-text
                      (strcat (nth 2 spec) ": " (nth 3 spec))
                      (list (car cen) (- (cadr cen) (* size (nth 4 spec))))
                      size (car spec)))
            (if e
              (progn
                (at-hotel:marker-set e "AT_HOTEL_FINISH"
                                     (at-hotel:record-get rec "NO") (cadr spec))
                (setq res (append res (list e))))))
          res
        )
      )
    )
  )
)

(defun at-hotel:ai-finish-plans (/ out rooms rec res)
  "为全部房间生成饰面平面表达，返回图元名表。"
  "图元名表或 nil"
  "(at-hotel:ai-finish-plans)"
  (setq out nil rooms (at-hotel:ai-room-list))
  (foreach rec rooms
    (setq res (at-hotel:ai-finish-plan (at-hotel:record-get rec "NO")))
    (if res (setq out (append out res)))
  )
  out
)

(defun at-hotel:ai-finish-plan-clear ()
  "删除全部饰面平面表达图元，返回删除数量。"
  "整数"
  "(at-hotel:ai-finish-plan-clear)"
  (at-hotel:delete-all-markers "AT_HOTEL_FINISH")
)

(defun at-hotel:ai-ceiling-plan (room-no / rec ent pts cen size style h-obj e res)
  "生成房间天花平面表达：按天花饰面样式创建 HATCH + 天花饰面编号，返回图元名表。"
  "图元名表或 nil"
  "(at-hotel:ai-ceiling-plan \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (progn
      (setq ent (at-hotel:record-get rec "ENT")
            pts (at-hotel:poly-points ent)
            cen (at-hotel:poly-centroid pts)
            size (at-hotel:room-label-height pts))
      (if (or (null cen) (null pts))
        (progn (princ "\nat-hotel: 房间边界无效。") nil)
        (progn
          (at-hotel:delete-room-markers room-no "AT_HOTEL_CEILING")
          (at-hotel:ensure-layer "AT-HOTEL-FIN-CEILING" 4)
          (setq style (at-hotel:finish-style
                        (at-hotel:room-finish-value rec "ceiling"))
                res nil)
          (setq h-obj (at-hotel:make-hatch
                        ent
                        (cdr (assoc "PATTERN" style))
                        (cdr (assoc "SCALE" style))
                        (cdr (assoc "COLOR" style))
                        "AT-HOTEL-FIN-CEILING"
                        "AT_HOTEL_CEILING"
                        (at-hotel:record-get rec "NO")
                        "CEILING"))
          (if h-obj (setq res (append res (list h-obj))))
          (setq e (at-hotel:make-text
                    (strcat "顶: " (at-hotel:room-finish-value rec "ceiling"))
                    (list (car cen) (cadr cen))
                    (max 80.0 (* size 0.45)) "AT-HOTEL-FIN-CEILING"))
          (if e
            (progn
              (at-hotel:marker-set e "AT_HOTEL_CEILING"
                                   (at-hotel:record-get rec "NO") "CEILING")
              (setq res (append res (list e)))))
          res
        )
      )
    )
  )
)

(defun at-hotel:ai-ceiling-plans (/ out rooms rec res)
  "为全部房间生成天花平面表达，返回图元名表。"
  "图元名表或 nil"
  "(at-hotel:ai-ceiling-plans)"
  (setq out nil rooms (at-hotel:ai-room-list))
  (foreach rec rooms
    (setq res (at-hotel:ai-ceiling-plan (at-hotel:record-get rec "NO")))
    (if res (setq out (append out res)))
  )
  out
)

(defun at-hotel:ai-ceiling-plan-clear ()
  "删除全部天花平面表达图元，返回删除数量。"
  "整数"
  "(at-hotel:ai-ceiling-plan-clear)"
  (at-hotel:delete-all-markers "AT_HOTEL_CEILING")
)

(defun at-hotel:part-label (part)
  "饰面部位代码转中文名称。"
  "字符串"
  "(at-hotel:part-label \"FLOOR\") => \"地面\""
  (cond
    ((= part "FLOOR") "地面")
    ((= part "WALL") "墙面")
    ((= part "CEILING") "天花")
    ((= part "SKIRTING") "踢脚")
    ((= part "WET") "防水")
    ((= part "TRIM") "收口")
    (t part)
  )
)

(defun at-hotel:legend-upsert (rows part code label area /
                               out hit row)
  "把房间饰面累计到图例汇总行表（按部位+编号合并）。"
  "二维表"
  "(at-hotel:legend-upsert rows \"FLOOR\" \"ST-01\" \"地面\" 31.92)"
  (setq out nil hit nil)
  (foreach row rows
    (if (and (not hit)
             (= (nth 0 row) part)
             (= (strcase (at-hotel:str (nth 1 row)))
                (strcase (at-hotel:str code))))
      (progn
        (setq out (cons (list part code label
                              (1+ (nth 3 row))
                              (+ (nth 4 row) area)) out)
              hit T)
      )
      (setq out (cons row out))
    )
  )
  (if hit
    (reverse out)
    (append rows (list (list part code label 1 area)))
  )
)

(defun at-hotel:make-text-left (str pt h layer / ent)
  "创建左中对齐文本并可选设置图层。"
  "ename 或 nil"
  "(at-hotel:make-text-left \"ST-01\" '(0 0) 140 \"AT-HOTEL-LEGEND\")"
  (setq ent (entity:make-text str pt h 0 0.8 0 "LM"))
  (if (and ent layer)
    (at-hotel:set-entity-layer ent layer)
  )
  ent
)

(defun at-hotel:ai-finish-legend (pt / rows rooms rec part code area
                                   style h-obj swatch e x y header res row)
  "在 pt 处生成饰面图例（按部位+编号汇总房间数/面积），返回图元名表。
  图例包含图案色块、编号、部位、房间数、面积。重复调用会先删除旧图例。
  示例: (at-hotel:ai-finish-legend '(0 0))"
  "图元名表或 nil"
  "(at-hotel:ai-finish-legend '(0 0))"
  (if (or (null pt) (not (numberp (car pt))) (not (numberp (cadr pt))))
    (progn (princ "\nat-hotel: 缺少有效的图例插入点。") nil)
    (progn
      (setq rows nil rooms (at-hotel:ai-room-list))
      (foreach rec rooms
        (setq area (at-hotel:record-get rec "AREA"))
        (foreach pair '(("FLOOR" . "floor") ("WALL" . "wall")
                        ("CEILING" . "ceiling") ("SKIRTING" . "skirting")
                        ("WET" . "wet") ("TRIM" . "trim"))
          (setq part (car pair)
                code (at-hotel:room-finish-value rec (cdr pair)))
          (if (/= (at-hotel:trim code) "")
            (setq rows (at-hotel:legend-upsert
                         rows part code (at-hotel:part-label part) area))
          )
        )
      )
      (if (null rows)
        (progn (princ "\nat-hotel: 没有可生成图例的饰面编号。") nil)
        (progn
          (at-hotel:delete-all-markers "AT_HOTEL_LEGEND")
          (at-hotel:ensure-layer "AT-HOTEL-LEGEND" 7)
          (setq x (car pt) y (cadr pt) res nil)
          (setq header (at-hotel:make-text-left
                         "饰面图例" (list x y) 200.0 "AT-HOTEL-LEGEND"))
          (if header
            (progn
              (at-hotel:marker-set header "AT_HOTEL_LEGEND" "LEGEND" "HEADER")
              (setq res (append res (list header)))))
          (setq y (- y 420.0))
          (foreach row rows
            (setq part (nth 0 row)
                  code (nth 1 row)
                  style (at-hotel:finish-style code))
            (setq swatch (at-hotel:make-poly
                           (list (list x (- y 120.0))
                                 (list (+ x 520.0) (- y 120.0))
                                 (list (+ x 520.0) (+ y 120.0))
                                 (list x (+ y 120.0)))
                           "AT-HOTEL-LEGEND"))
            (if swatch
              (progn
                (at-hotel:marker-set swatch "AT_HOTEL_LEGEND" "LEGEND" "SWATCH")
                (setq res (append res (list swatch)))
                (setq h-obj (at-hotel:make-hatch
                              swatch
                              (cdr (assoc "PATTERN" style))
                              (cdr (assoc "SCALE" style))
                              (cdr (assoc "COLOR" style))
                              "AT-HOTEL-LEGEND"
                              "AT_HOTEL_LEGEND" "LEGEND" "SWATCH"))
                (if h-obj (setq res (append res (list h-obj))))))
            (setq e (at-hotel:make-text-left
                      (strcat code "  ·  " (nth 2 row)
                              "  ·  " (itoa (nth 3 row)) " 间  "
                              (rtos (nth 4 row) 2 2) " m²")
                      (list (+ x 680.0) y)
                      130.0 "AT-HOTEL-LEGEND"))
            (if e
              (progn
                (at-hotel:marker-set e "AT_HOTEL_LEGEND" "LEGEND" "TEXT")
                (setq res (append res (list e)))))
            (setq y (- y 360.0))
          )
          res
        )
      )
    )
  )
)

(defun at-hotel:ai-finish-legend-clear ()
  "删除饰面图例，返回删除数量。"
  "整数"
  "(at-hotel:ai-finish-legend-clear)"
  (at-hotel:delete-all-markers "AT_HOTEL_LEGEND")
)

(defun at-hotel:ai-wall-elevation (room-no origin height panel-w /
                                   rec ent pts n i p1 p2 w x1 x2 y0 y1
                                   rect ln xcur xcur-grid th label-e res
                                   openings op ox1 ox2 oy1 oy2 orect oln otxt oth)
  "从房间边界展开四面墙立面框、饰面分格线和墙面饰面编号，返回图元名表。
  room-no: 房号；origin: 第一面墙立面左下角点；
  height: 墙高（缺省 3000）；panel-w: 饰面分格间距（缺省 1200）。
  重复调用会先删除该房间旧立面。示例: (at-hotel:ai-wall-elevation \"L1-101\" '(0 0) 3000 1200)"
  "图元名表或 nil"
  "(at-hotel:ai-wall-elevation \"L1-101\" '(0 0) 3000 1200)"
  (setq rec (at-hotel:room-find room-no))
  (cond
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((or (null origin) (not (numberp (car origin))) (not (numberp (cadr origin))))
      (princ "\nat-hotel: 缺少有效的立面插入点。") nil)
    (t
      (if (or (null height) (not (numberp height)) (<= height 0.0))
        (setq height 3000.0))
      (if (or (null panel-w) (not (numberp panel-w)) (<= panel-w 0.0))
        (setq panel-w 1200.0))
      (setq ent (at-hotel:record-get rec "ENT")
            pts (at-hotel:poly-points ent)
            n (length pts)
            i 0
            xcur (car origin)
            y0 (cadr origin)
            y1 (+ y0 height)
            res nil)
      (if (< n 3)
        (progn (princ "\nat-hotel: 房间边界点不足。") nil)
        (progn
          (at-hotel:delete-room-markers room-no "AT_HOTEL_ELEV")
          (at-hotel:ensure-layer "AT-HOTEL-ELEV" 8)
          (at-hotel:ensure-layer "AT-HOTEL-ELEV-OPEN" 1)
          (at-hotel:ensure-layer "AT-HOTEL-FIN-WALL" 3)
          (setq openings (at-hotel:ai-opening-detail-list room-no))
          (while (< i n)
            (setq p1 (nth i pts)
                  p2 (nth (rem (1+ i) n) pts)
                  w (distance p1 p2))
            (if (> w 1.0)
              (progn
                (setq x1 xcur
                      x2 (+ xcur w)
                      rect (at-hotel:make-poly
                             (list (list x1 y0) (list x2 y0)
                                   (list x2 y1) (list x1 y1))
                             "AT-HOTEL-ELEV"))
                (if rect
                  (progn
                    (at-hotel:marker-set rect "AT_HOTEL_ELEV"
                                         (at-hotel:record-get rec "NO") "FRAME")
                    (setq res (append res (list rect)))))
                ;; 踢脚线（100 高）
                (setq ln (at-hotel:make-line
                           (list x1 (+ y0 100.0)) (list x2 (+ y0 100.0))
                           "AT-HOTEL-ELEV"))
                (if ln
                  (progn
                    (at-hotel:marker-set ln "AT_HOTEL_ELEV"
                                         (at-hotel:record-get rec "NO") "SKIRT")
                    (setq res (append res (list ln)))))
                ;; 饰面分格竖线
                (setq xcur-grid (+ x1 panel-w))
                (while (< xcur-grid (- x2 1.0))
                  (setq ln (at-hotel:make-line
                             (list xcur-grid y0) (list xcur-grid y1)
                             "AT-HOTEL-ELEV"))
                  (if ln
                    (progn
                      (at-hotel:marker-set ln "AT_HOTEL_ELEV"
                                           (at-hotel:record-get rec "NO") "GRID")
                      (setq res (append res (list ln)))))
                  (setq xcur-grid (+ xcur-grid panel-w)))
                ;; 门窗洞口
                (foreach op openings
                  (if (= (car op) (1+ i))
                    (progn
                      (setq ox1 (+ x1 (nth 1 op))
                            ox2 (+ ox1 (nth 2 op))
                            oy1 (+ y0 (nth 4 op))
                            oy2 (+ oy1 (nth 3 op)))
                      (if (and (< ox1 ox2) (< oy1 oy2)
                               (<= ox1 (+ x2 1e-6)) (>= ox2 (- x1 1e-6)))
                        (progn
                          (setq orect (at-hotel:make-poly
                                        (list (list ox1 oy1) (list ox2 oy1)
                                              (list ox2 oy2) (list ox1 oy2))
                                        "AT-HOTEL-ELEV-OPEN"))
                          (if orect
                            (progn
                              (at-hotel:marker-set orect "AT_HOTEL_ELEV"
                                                   (at-hotel:record-get rec "NO")
                                                   "OPENING")
                              (setq res (append res (list orect)))))
                          ;; 洞口对角线
                          (setq oln (at-hotel:make-line
                                      (list ox1 oy1) (list ox2 oy2)
                                      "AT-HOTEL-ELEV-OPEN"))
                          (if oln
                            (progn
                              (at-hotel:marker-set oln "AT_HOTEL_ELEV"
                                                   (at-hotel:record-get rec "NO")
                                                   "OPENING")
                              (setq res (append res (list oln)))))
                          (setq oln (at-hotel:make-line
                                      (list ox2 oy1) (list ox1 oy2)
                                      "AT-HOTEL-ELEV-OPEN"))
                          (if oln
                            (progn
                              (at-hotel:marker-set oln "AT_HOTEL_ELEV"
                                                   (at-hotel:record-get rec "NO")
                                                   "OPENING")
                              (setq res (append res (list oln)))))
                          (setq oth (max 60.0 (min 110.0 (* height 0.03)))
                                otxt (at-hotel:make-text
                                       (strcat (if (/= (nth 5 op) "")
                                                 (strcat (nth 5 op) " ")
                                                 "洞口 ")
                                               (rtos (nth 2 op) 2 0) "×"
                                               (rtos (nth 3 op) 2 0))
                                       (list (/ (+ ox1 ox2) 2.0)
                                             (/ (+ oy1 oy2) 2.0))
                                       oth "AT-HOTEL-ELEV-OPEN"))
                          (if otxt
                            (progn
                              (at-hotel:marker-set otxt "AT_HOTEL_ELEV"
                                                   (at-hotel:record-get rec "NO")
                                                   "OPENING")
                              (setq res (append res (list otxt)))))
                        )
                      )
                    )
                  )
                )
                ;; 墙面饰面标注
                (setq th (max 80.0 (min 180.0 (* height 0.06)))
                      label-e (at-hotel:make-text
                                (strcat "墙" (itoa (1+ i)) "  "
                                        (at-hotel:room-finish-value rec "wall"))
                                (list (/ (+ x1 x2) 2.0) (+ y0 (* height 0.55)))
                                th "AT-HOTEL-FIN-WALL"))
                (if label-e
                  (progn
                    (at-hotel:marker-set label-e "AT_HOTEL_ELEV"
                                         (at-hotel:record-get rec "NO") "LABEL")
                    (setq res (append res (list label-e)))))
                ;; 尺寸文字
                (setq th (max 70.0 (min 120.0 (* height 0.035)))
                      label-e (at-hotel:make-text
                                (strcat "L=" (rtos w 2 0)
                                        "  H=" (rtos height 2 0))
                                (list (/ (+ x1 x2) 2.0) (- y0 180.0))
                                th "AT-HOTEL-ELEV"))
                (if label-e
                  (progn
                    (at-hotel:marker-set label-e "AT_HOTEL_ELEV"
                                         (at-hotel:record-get rec "NO") "DIM")
                    (setq res (append res (list label-e)))))
                (setq xcur (+ x2 500.0))
              )
            )
            (setq i (1+ i))
          )
          res
        )
      )
    )
  )
)

(defun at-hotel:ai-wall-elevation-clear ()
  "删除全部墙面立面展开图元，返回删除数量。"
  "整数"
  "(at-hotel:ai-wall-elevation-clear)"
  (at-hotel:delete-all-markers "AT_HOTEL_ELEV")
)

;; ============================================================
;; 交互入口
;; ============================================================

(defun at-hotel:room-label (/ no res)
  "交互命令：生成指定房间或全部房间的房号面积标注（回车=全部）。"
  "图元名表或 nil"
  "(at-hotel:room-label)"
  (setq no (getstring T "\n房号（回车=全部）: "))
  (command "_.UNDO" "Begin")
  (if (= no "")
    (setq res (at-hotel:ai-room-labels))
    (if (= no "*")
      (setq res (at-hotel:ai-room-labels))
      (setq res (at-hotel:ai-room-label no))
    )
  )
  (command "_.UNDO" "End")
  (if res
    (princ (strcat "\nat-hotel: 已生成 " (itoa (length res)) " 个标注图元。"))
  )
  res
)

(defun at-hotel:finish-plan (/ no res)
  "交互命令：生成指定房间或全部房间的饰面平面表达（回车=全部）。"
  "图元名表或 nil"
  "(at-hotel:finish-plan)"
  (setq no (getstring T "\n房号（回车=全部）: "))
  (command "_.UNDO" "Begin")
  (if (or (= no "") (= no "*"))
    (setq res (at-hotel:ai-finish-plans))
    (setq res (at-hotel:ai-finish-plan no))
  )
  (command "_.UNDO" "End")
  (if res
    (princ (strcat "\nat-hotel: 已生成 " (itoa (length res)) " 个饰面表达图元。"))
  )
  res
)

(defun at-hotel:ceiling-plan (/ no res)
  "交互命令：生成指定房间或全部房间的天花平面表达（回车=全部）。"
  "图元名表或 nil"
  "(at-hotel:ceiling-plan)"
  (setq no (getstring T "\n房号（回车=全部）: "))
  (command "_.UNDO" "Begin")
  (if (or (= no "") (= no "*"))
    (setq res (at-hotel:ai-ceiling-plans))
    (setq res (at-hotel:ai-ceiling-plan no))
  )
  (command "_.UNDO" "End")
  (if res
    (princ (strcat "\nat-hotel: 已生成 " (itoa (length res)) " 个天花表达图元。"))
  )
  res
)

(defun at-hotel:finish-legend (/ pt res)
  "交互命令：插入饰面图例。"
  "图元名表或 nil"
  "(at-hotel:finish-legend)"
  (setq pt (getpoint "\n指定图例左上角: "))
  (if pt
    (progn
      (command "_.UNDO" "Begin")
      (setq res (at-hotel:ai-finish-legend pt))
      (command "_.UNDO" "End")
      (if res
        (princ (strcat "\nat-hotel: 已生成饰面图例（" (itoa (length res)) " 个图元）。"))
      )
      res
    )
  )
)

(defun at-hotel:wall-elevation (/ no pt h pw res)
  "交互命令：展开房间四面墙立面。"
  "图元名表或 nil"
  "(at-hotel:wall-elevation)"
  (setq no (getstring T "\n房号: "))
  (if (/= no "")
    (progn
      (setq pt (getpoint "\n第一面墙立面左下角: "))
      (if pt
        (progn
          (setq h (getdist "\n墙高 <3000>: "))
          (if (null h) (setq h 3000.0))
          (setq pw (getdist "\n饰面分格间距 <1200>: "))
          (if (null pw) (setq pw 1200.0))
          (command "_.UNDO" "Begin")
          (setq res (at-hotel:ai-wall-elevation no pt h pw))
          (command "_.UNDO" "End")
          (if res
            (princ (strcat "\nat-hotel: 已生成 " (itoa (length res)) " 个立面图元。"))
          )
          res
        )
      )
    )
  )
)

(princ "\n;; at-hotel draft 已加载。\n")
(princ)
