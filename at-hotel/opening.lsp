;;; ============================================================
;;; at-hotel/opening.lsp — 墙面门窗洞口数据（供立面展开和门窗表使用）
;;; XDATA 应用名：AT_HOTEL_OPEN；房间边界图元上保存多行
;;; 基本格式："墙序号(1起)|距墙起点偏移|洞宽|洞高|窗台高"
;;; 带编号格式："墙序号|偏移|洞宽|洞高|窗台高|编号|类型"
;;; ============================================================

(defun at-hotel:opening-parse (s / parts wall off wid hgt sill code kind)
  "解析一条洞口记录，返回 (墙 偏移 洞宽 洞高 窗台 编号 类型)；非法返回 nil。"
  "列表或 nil"
  "(at-hotel:opening-parse \"1|500|900|2100|0|D-01|DOOR\")"
  (setq parts (at-hotel:split (at-hotel:str s) "|"))
  (if (or (< (length parts) 5) (> (length parts) 7))
    nil
    (progn
      (setq wall (atoi (nth 0 parts))
            off (atof (nth 1 parts))
            wid (atof (nth 2 parts))
            hgt (atof (nth 3 parts))
            sill (atof (nth 4 parts))
            code (if (>= (length parts) 6) (at-hotel:trim (nth 5 parts)) "")
            kind (if (>= (length parts) 7) (at-hotel:trim (nth 6 parts)) ""))
      (if (= kind "") (setq kind "OPEN"))
      (if (= code "") (setq code ""))
      (if (or (< wall 1) (null off) (null wid) (null hgt) (null sill)
              (= wid 0.0) (= hgt 0.0))
        nil
        (list wall off wid hgt sill code (strcase kind)))
    )
  )
)

(defun at-hotel:opening-format (wall off wid hgt sill)
  "格式化基本洞口记录字符串。"
  "字符串"
  "(at-hotel:opening-format 1 500 900 2100 0)"
  (strcat (itoa (fix wall)) "|"
          (rtos (float off) 2 3) "|"
          (rtos (float wid) 2 3) "|"
          (rtos (float hgt) 2 3) "|"
          (rtos (float sill) 2 3))
)

(defun at-hotel:opening-format-detail (wall off wid hgt sill code kind)
  "格式化带编号/类型的洞口记录字符串。"
  "字符串"
  "(at-hotel:opening-format-detail 1 500 900 2100 0 \"D-01\" \"DOOR\")"
  (strcat (at-hotel:opening-format wall off wid hgt sill)
          "|" (at-hotel:str code) "|" (at-hotel:str kind))
)

(defun at-hotel:openings-raw (room-no / rec)
  "读取房间洞口原始字符串表；找不到房间返回 nil。"
  "字符串表或 nil"
  "(at-hotel:openings-raw \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if rec
    (at-hotel:xd-get (at-hotel:record-get rec "ENT") "AT_HOTEL_OPEN")
    nil
  )
)

(defun at-hotel:ai-opening-detail-list (room-no / rec ent vals out item)
  "返回房间洞口详情表 ((墙 偏移 洞宽 洞高 窗台 编号 类型) ...)；无洞口 nil。"
  "列表或 nil"
  "(at-hotel:ai-opening-detail-list \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (progn
      (setq ent (at-hotel:record-get rec "ENT")
            vals (at-hotel:xd-get ent "AT_HOTEL_OPEN")
            out nil)
      (foreach v vals
        (setq item (at-hotel:opening-parse v))
        (if item (setq out (append out (list item))))
      )
      out
    )
  )
)

(defun at-hotel:ai-opening-list (room-no / details out it)
  "返回房间基本洞口表 ((墙 偏移 洞宽 洞高 窗台) ...)；无洞口 nil。"
  "列表或 nil"
  "(at-hotel:ai-opening-list \"L1-101\")"
  (setq details (at-hotel:ai-opening-detail-list room-no)
        out nil)
  (foreach it details
    (setq out (append out (list (list (nth 0 it) (nth 1 it) (nth 2 it)
                                      (nth 3 it) (nth 4 it)))))
  )
  out
)

(defun at-hotel:ai-door-window-list (room-no)
  "返回房间带编号/类型的门窗洞口详情表；无洞口 nil。"
  "列表或 nil"
  "(at-hotel:ai-door-window-list \"L1-101\")"
  (at-hotel:ai-opening-detail-list room-no)
)

(defun at-hotel:ai-opening-add (room-no wall-index offset width height sill /
                                rec ent pts n p1 p2 edge-len old newstr)
  "给房间某面墙添加基本洞口，返回更新后的基本洞口表；失败 nil。
  wall-index: 墙序号（按房间边界顶点顺序，1 起）；
  offset: 洞口左边距该墙起点；width/height: 洞宽/洞高；sill: 窗台高，缺省 0。
  示例: (at-hotel:ai-opening-add \"L1-101\" 1 500 900 2100 0)"
  "洞口列表或 nil"
  "(at-hotel:ai-opening-add \"L1-101\" 1 500 900 2100 0)"
  (setq rec (at-hotel:room-find room-no))
  (cond
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((or (not (numberp wall-index)) (not (numberp offset))
         (not (numberp width)) (not (numberp height)))
      (princ "\nat-hotel: 墙序号/偏移/洞宽/洞高必须是数值。") nil)
    ((or (<= width 0.0) (<= height 0.0))
      (princ "\nat-hotel: 洞宽/洞高必须大于 0。") nil)
    ((< offset 0.0)
      (princ "\nat-hotel: 洞口偏移不能为负。") nil)
    (t
      (if (null sill) (setq sill 0.0))
      (if (or (not (numberp sill)) (< sill 0.0))
        (progn (princ "\nat-hotel: 窗台高必须是非负数。") nil)
        (progn
          (setq ent (at-hotel:record-get rec "ENT")
                pts (at-hotel:poly-points ent)
                n (length pts)
                wall-index (fix wall-index))
          (if (or (< wall-index 1) (> wall-index n))
            (progn (princ "\nat-hotel: 墙序号超出范围。") nil)
            (progn
              (setq p1 (nth (1- wall-index) pts)
                    p2 (nth (rem wall-index n) pts)
                    edge-len (distance p1 p2))
              (if (> (+ offset width) (+ edge-len 1e-6))
                (progn (princ "\nat-hotel: 洞口超出墙长范围。") nil)
                (progn
                  (setq old (at-hotel:xd-get ent "AT_HOTEL_OPEN")
                        newstr (at-hotel:opening-format
                                 wall-index offset width height sill))
                  (at-hotel:xd-set ent "AT_HOTEL_OPEN" (append old (list newstr)))
                  (at-hotel:ai-opening-list room-no)
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun at-hotel:ai-door-window-add (room-no wall-index offset width height sill code kind /
                                    rec ent pts n p1 p2 edge-len old newstr c k)
  "给房间某面墙添加带编号/类型的门窗洞口，返回更新后的详情表；失败 nil。
  code: 门窗编号如 \"D-01\"；kind: DOOR/WINDOW 等，缺省 DOOR。
  示例: (at-hotel:ai-door-window-add \"L1-101\" 1 500 900 2100 0 \"D-01\" \"DOOR\")"
  "洞口详情表或 nil"
  "(at-hotel:ai-door-window-add \"L1-101\" 1 500 900 2100 0 \"D-01\" \"DOOR\")"
  (setq rec (at-hotel:room-find room-no))
  (cond
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((or (not (numberp wall-index)) (not (numberp offset))
         (not (numberp width)) (not (numberp height)))
      (princ "\nat-hotel: 墙序号/偏移/洞宽/洞高必须是数值。") nil)
    ((or (<= width 0.0) (<= height 0.0))
      (princ "\nat-hotel: 洞宽/洞高必须大于 0。") nil)
    ((< offset 0.0)
      (princ "\nat-hotel: 洞口偏移不能为负。") nil)
    (t
      (if (null sill) (setq sill 0.0))
      (if (or (not (numberp sill)) (< sill 0.0))
        (progn (princ "\nat-hotel: 窗台高必须是非负数。") nil)
        (progn
          (setq c (at-hotel:trim (at-hotel:str code))
                k (strcase (at-hotel:trim (at-hotel:str kind))))
          (if (= k "") (setq k "DOOR"))
          (if (= c "") (setq c "OPEN"))
          (setq ent (at-hotel:record-get rec "ENT")
                pts (at-hotel:poly-points ent)
                n (length pts)
                wall-index (fix wall-index))
          (if (or (< wall-index 1) (> wall-index n))
            (progn (princ "\nat-hotel: 墙序号超出范围。") nil)
            (progn
              (setq p1 (nth (1- wall-index) pts)
                    p2 (nth (rem wall-index n) pts)
                    edge-len (distance p1 p2))
              (if (> (+ offset width) (+ edge-len 1e-6))
                (progn (princ "\nat-hotel: 洞口超出墙长范围。") nil)
                (progn
                  (setq old (at-hotel:xd-get ent "AT_HOTEL_OPEN")
                        newstr (at-hotel:opening-format-detail
                                 wall-index offset width height sill c k))
                  (at-hotel:xd-set ent "AT_HOTEL_OPEN" (append old (list newstr)))
                  (at-hotel:ai-opening-detail-list room-no)
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun at-hotel:ai-opening-clear (room-no / rec ent old n)
  "清除房间全部洞口，返回清除数量。"
  "整数"
  "(at-hotel:ai-opening-clear \"L1-101\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (progn
      (setq ent (at-hotel:record-get rec "ENT")
            old (at-hotel:xd-get ent "AT_HOTEL_OPEN")
            n (length old))
      (at-hotel:xd-remove ent "AT_HOTEL_OPEN")
      n
    )
  )
)

(defun at-hotel:ai-opening-schedule (file / rows rooms rec items it code kind)
  "导出门窗/洞口表；返回二维表。file 非空时写 UTF-8 CSV。
  示例: (at-hotel:ai-opening-schedule \"d:/hotel-openings.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-opening-schedule \"d:/hotel-openings.csv\")"
  (setq rooms (at-hotel:room-list)
        rows (list
               (list "楼层" "房号" "编号" "类型" "墙序号"
                     "偏移" "洞宽" "洞高" "窗台高")))
  (foreach rec rooms
    (setq items (at-hotel:ai-opening-detail-list (at-hotel:record-get rec "NO")))
    (foreach it items
      (setq code (nth 5 it)
            kind (nth 6 it))
      (if (= code "") (setq code "—"))
      (setq rows
        (append rows
          (list
            (list
              (at-hotel:record-get rec "FLOOR")
              (at-hotel:record-get rec "NO")
              code
              kind
              (itoa (nth 0 it))
              (rtos (nth 1 it) 2 0)
              (rtos (nth 2 it) 2 0)
              (rtos (nth 3 it) 2 0)
              (rtos (nth 4 it) 2 0))))))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:str-has (s sub / up)
  "判断字符串 s 是否包含子串 sub（忽略 ASCII 大小写）。"
  "T 或 nil"
  "(at-hotel:str-has \"D-01\" \"d-\")"
  (setq up (strcase (at-hotel:str s)))
  (if (vl-string-search (strcase (at-hotel:str sub)) up) T nil)
)

(defun at-hotel:door-kind-classify (kind code / k c)
  "按类型/编号分类门窗：返回 FIRE / BATH / ROOM / WINDOW / OPEN。
  编号关键字：FM/FHM/FD/防火=防火门，BATH/WC/卫生间/浴室=卫生间门，
  WINDOW/W- 开头或 KIND=WINDOW 为窗，DOOR/D- 为房门。
  示例: (at-hotel:door-kind-classify \"DOOR\" \"FM-01\") => \"FIRE\""
  "字符串"
  "(at-hotel:door-kind-classify \"DOOR\" \"FHM-01\")"
  (setq k (strcase (at-hotel:trim (at-hotel:str kind)))
        c (strcase (at-hotel:trim (at-hotel:str code))))
  (cond
    ((or (= k "WINDOW") (= k "WIN") (= k "窗")
         (at-hotel:str-has c "WINDOW"))
      "WINDOW")
    ((or (= k "FIRE") (= k "FD") (= k "防火门")
         (at-hotel:str-has k "FIRE")
         (at-hotel:str-has c "FHM") (at-hotel:str-has c "FM")
         (at-hotel:str-has c "FD-") (at-hotel:str-has c "防火"))
      "FIRE")
    ((or (= k "BATH") (= k "WC") (= k "卫生间门")
         (at-hotel:str-has k "BATH")
         (at-hotel:str-has c "BATH") (at-hotel:str-has c "WC")
         (at-hotel:str-has c "卫生间") (at-hotel:str-has c "浴室"))
      "BATH")
    ((or (= k "DOOR") (= k "D") (= k "门")
         (at-hotel:str-has c "DOOR"))
      "ROOM")
    (t "OPEN")
  )
)

(defun at-hotel:door-spec (kind code width height /
                           cls fw leaf-w leaf-h hw label)
  "返回门窗门套与五金配置规格列表：
  (分类名称 分类码 门套宽mm 门扇宽mm 门扇高mm 五金配置)。
  房门/防火门套宽 60mm，卫生间门套宽 50mm，窗与普通洞口无门套；
  门扇尺寸 = 洞宽-2*门套宽 × 洞高-门套宽，窗取洞口尺寸。
  示例: (at-hotel:door-spec \"DOOR\" \"D-01\" 900 2100)"
  "6 元列表"
  "(at-hotel:door-spec \"DOOR\" \"D-01\" 900 2100)"
  (setq cls (at-hotel:door-kind-classify kind code))
  (cond
    ((= cls "FIRE")
      (setq label "防火门" fw 60.0
            hw "防火门锁+闭门器+防火合页x3+门吸+顺序器"))
    ((= cls "BATH")
      (setq label "卫生间门" fw 50.0
            hw "卫浴门锁+合页x3+门吸"))
    ((= cls "ROOM")
      (setq label "房门" fw 60.0
            hw "房门锁+合页x3+门吸"))
    ((= cls "WINDOW")
      (setq label "窗" fw 0.0
            hw "窗执手x2+滑撑x2+窗锁"))
    (t
      (setq label "洞口" fw 0.0 hw "—"))
  )
  (if (and (numberp width) (> width 0.0)
           (numberp height) (> height 0.0))
    (if (> fw 0.0)
      (setq leaf-w (max 0.0 (- width (* 2.0 fw)))
            leaf-h (max 0.0 (- height fw)))
      (setq leaf-w width leaf-h height))
    (setq leaf-w 0.0 leaf-h 0.0)
  )
  (list label cls fw leaf-w leaf-h hw)
)

(defun at-hotel:hardware-parse (s / out tok pos p qty name)
  "解析五金配置字符串（用 + 分隔，单项可用 xN 表示数量），
  返回 ((五金名称 数量) ...)。空串/— 返回 nil。
  示例: (at-hotel:hardware-parse \"门锁+合页x3\")"
  "二元列表或 nil"
  "(at-hotel:hardware-parse \"房门锁+合页x3\")"
  (setq out nil)
  (foreach tok (at-hotel:split (at-hotel:str s) "+")
    (setq tok (at-hotel:trim tok))
    (if (and (/= tok "") (/= tok "—"))
      (progn
        (setq pos nil)
        (foreach m '("x" "X")
          (if (null pos)
            (progn
              (setq p (vl-string-search m tok))
              (if p (setq pos p))
            )
          )
        )
        (if (and pos (> pos 0))
          (setq name (at-hotel:trim (substr tok 1 pos))
                qty (atoi (substr tok (+ pos 2))))
          (setq name tok qty 1)
        )
        (if (<= qty 0) (setq qty 1))
        (if (/= name "")
          (setq out (append out (list (list name qty))))
        )
      )
    )
  )
  out
)

(defun at-hotel:hardware-upsert (rows name qty / out hit row)
  "把一条五金数量合并进汇总行表（行格式：名称 数量 门窗数）。"
  "二维表"
  "(at-hotel:hardware-upsert nil \"合页\" 3)"
  (setq out nil hit nil)
  (foreach row rows
    (if (and (not hit) (= (car row) name))
      (setq out (cons (list name (+ (nth 1 row) qty) (1+ (nth 2 row))) out)
            hit T)
      (setq out (cons row out))
    )
  )
  (if hit
    (reverse out)
    (append rows (list (list name qty 1)))
  )
)

(defun at-hotel:ai-door-schedule (file /
                                  rooms rec items it spec code kind rows)
  "导出门套与五金表（在门窗表基础上补充分类、门套宽、门扇尺寸、五金配置）。
  分类：房门 / 卫生间门 / 防火门 / 窗 / 洞口；file 非空时写 UTF-8 CSV。
  返回二维表：楼层 房号 编号 类型 分类 洞宽mm 洞高mm 门套宽mm 门扇尺寸mm 五金配置。
  示例: (at-hotel:ai-door-schedule \"d:/hotel-doors.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-door-schedule \"d:/hotel-doors.csv\")"
  (setq rooms (at-hotel:room-list)
        rows (list
               (list "楼层" "房号" "编号" "类型" "分类"
                     "洞宽mm" "洞高mm" "门套宽mm" "门扇尺寸mm" "五金配置")))
  (foreach rec rooms
    (setq items (at-hotel:ai-opening-detail-list (at-hotel:record-get rec "NO")))
    (foreach it items
      (setq code (nth 5 it)
            kind (nth 6 it)
            spec (at-hotel:door-spec kind code (nth 2 it) (nth 3 it)))
      (if (= (at-hotel:trim code) "") (setq code "—"))
      (setq rows
        (append rows
          (list
            (list
              (at-hotel:record-get rec "FLOOR")
              (at-hotel:record-get rec "NO")
              code
              kind
              (nth 0 spec)
              (rtos (nth 2 it) 2 0)
              (rtos (nth 3 it) 2 0)
              (rtos (nth 2 spec) 2 0)
              (if (> (nth 3 spec) 0.0)
                (strcat (rtos (nth 3 spec) 2 0) "x" (rtos (nth 4 spec) 2 0))
                "—")
              (nth 5 spec)))))
    )
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:ai-hardware-summary (file /
                                     rooms rec items it spec rows hw pair)
  "汇总全部门窗的五金数量，返回二维表（五金名称 数量 门窗数）。
  file 非空时写 UTF-8 CSV。
  示例: (at-hotel:ai-hardware-summary \"d:/hotel-hardware.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-hardware-summary \"d:/hotel-hardware.csv\")"
  (setq rows nil)
  (foreach rec (at-hotel:room-list)
    (setq items (at-hotel:ai-opening-detail-list (at-hotel:record-get rec "NO")))
    (foreach it items
      (setq spec (at-hotel:door-spec (nth 6 it) (nth 5 it)
                                     (nth 2 it) (nth 3 it))
            hw (at-hotel:hardware-parse (nth 5 spec)))
      (foreach pair hw
        (setq rows (at-hotel:hardware-upsert rows (nth 0 pair) (nth 1 pair)))
      )
    )
  )
  (setq rows (append (list (list "五金名称" "数量" "门窗数")) rows))
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:doorwin-data (ent / vals room wall off wid hgt sill code kind)
  "从块参照读取门窗标记数据（XDATA AT_HOTEL_DOORWIN 优先，其次 ATTRIB）。
  返回 (房号 墙序号 偏移 洞宽 洞高 窗台 编号 类型) 或 nil。"
  "列表或 nil"
  "(at-hotel:doorwin-data ent)"
  (setq vals (at-hotel:xd-get ent "AT_HOTEL_DOORWIN"))
  (if vals
    (setq room (at-hotel:kv-get vals "ROOM")
          wall (at-hotel:to-int (at-hotel:kv-get vals "WALL") 0)
          off (at-hotel:to-real (at-hotel:kv-get vals "OFFSET") -1.0)
          wid (at-hotel:to-real (at-hotel:kv-get vals "WIDTH") 0.0)
          hgt (at-hotel:to-real (at-hotel:kv-get vals "HEIGHT") 0.0)
          sill (at-hotel:to-real (at-hotel:kv-get vals "SILL") 0.0)
          code (at-hotel:kv-get vals "CODE")
          kind (at-hotel:kv-get vals "KIND"))
    (progn
      (setq room (at-hotel:attrib-get ent "ROOM"))
      (if (= room "") (setq room (at-hotel:attrib-get ent "ROOM_NO")))
      (setq wall (at-hotel:to-int (at-hotel:attrib-get ent "WALL") 0))
      (if (= wall 0) (setq wall (at-hotel:to-int (at-hotel:attrib-get ent "WALL_INDEX") 0)))
      (setq off (at-hotel:to-real (at-hotel:attrib-get ent "OFFSET") -1.0)
            wid (at-hotel:to-real (at-hotel:attrib-get ent "WIDTH") 0.0)
            hgt (at-hotel:to-real (at-hotel:attrib-get ent "HEIGHT") 0.0)
            sill (at-hotel:to-real (at-hotel:attrib-get ent "SILL") 0.0)
            code (at-hotel:attrib-get ent "CODE"))
      (if (= code "") (setq code (at-hotel:attrib-get ent "MARK")))
      (setq kind (at-hotel:attrib-get ent "KIND"))
      (if (= kind "") (setq kind (at-hotel:attrib-get ent "TYPE")))
    )
  )
  (setq room (at-hotel:trim (at-hotel:str room))
        code (at-hotel:trim (at-hotel:str code))
        kind (strcase (at-hotel:trim (at-hotel:str kind))))
  (if (= kind "") (setq kind "DOOR"))
  (if (= code "") (setq code "OPEN"))
  (if (or (= room "") (< wall 1) (< off 0.0) (<= wid 0.0) (<= hgt 0.0) (< sill 0.0))
    nil
    (list room wall off wid hgt sill code kind)
  )
)

(defun at-hotel:ai-door-window-tag (ent room-no wall-index offset width height sill code kind /
                                    rec c k)
  "给已有门窗块参照写入 AT_HOTEL_DOORWIN 标记数据（供 ai-door-window-scan 识别）。
  返回图元名；失败 nil。
  示例: (at-hotel:ai-door-window-tag (car (entsel)) \"L1-101\" 1 300 900 2100 0 \"D-01\" \"DOOR\")"
  "ename 或 nil"
  "(at-hotel:ai-door-window-tag ent \"L1-101\" 1 300 900 2100 0 \"D-01\" \"DOOR\")"
  (setq rec (at-hotel:room-find room-no))
  (cond
    ((or (null ent) (/= "INSERT" (cdr (assoc 0 (entget ent)))))
      (princ "\nat-hotel: 请选择图块参照 (INSERT)。") nil)
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((or (not (numberp wall-index)) (not (numberp offset))
         (not (numberp width)) (not (numberp height)))
      (princ "\nat-hotel: 墙序号/偏移/洞宽/洞高必须是数值。") nil)
    ((or (<= width 0.0) (<= height 0.0) (< offset 0.0))
      (princ "\nat-hotel: 洞口尺寸或偏移无效。") nil)
    (t
      (if (null sill) (setq sill 0.0))
      (setq c (at-hotel:trim (at-hotel:str code))
            k (strcase (at-hotel:trim (at-hotel:str kind))))
      (if (= c "") (setq c "OPEN"))
      (if (= k "") (setq k "DOOR"))
      (at-hotel:xd-set ent "AT_HOTEL_DOORWIN"
        (list
          (strcat "ROOM=" (at-hotel:record-get rec "NO"))
          (strcat "WALL=" (itoa (fix wall-index)))
          (strcat "OFFSET=" (rtos (float offset) 2 3))
          (strcat "WIDTH=" (rtos (float width) 2 3))
          (strcat "HEIGHT=" (rtos (float height) 2 3))
          (strcat "SILL=" (rtos (float sill) 2 3))
          (strcat "CODE=" c)
          (strcat "KIND=" k)))
      ent
    )
  )
)

(defun at-hotel:doorwin-exists-p (details wall off wid hgt sill code kind / hit it)
  "判断详情表中是否已存在相同洞口。"
  "T 或 nil"
  "(at-hotel:doorwin-exists-p details 1 300 900 2100 0 \"D-01\" \"DOOR\")"
  (setq hit nil)
  (foreach it details
    (if (and (= (nth 0 it) wall)
             (equal (nth 1 it) off 1e-3)
             (equal (nth 2 it) wid 1e-3)
             (equal (nth 3 it) hgt 1e-3)
             (equal (nth 4 it) sill 1e-3)
             (= (strcase (nth 5 it)) (strcase code))
             (= (strcase (nth 6 it)) (strcase kind)))
      (setq hit T)
    )
  )
  hit
)

(defun at-hotel:ai-door-window-scan (/ ss i ent data room wall off wid hgt sill code kind
                                      details added)
  "扫描图形中带 AT_HOTEL_DOORWIN XDATA 或匹配 ATTRIB 的门窗块，自动写入洞口。
  返回本次新增列表 ((房号 墙 偏移 宽 高 台 编号 类型) ...)，无新增返回 nil。"
  "列表或 nil"
  "(at-hotel:ai-door-window-scan)"
  (setq ss (ssget "X" '((0 . "INSERT"))) added nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              data (at-hotel:doorwin-data ent))
        (if data
          (progn
            (setq room (nth 0 data)
                  wall (nth 1 data)
                  off (nth 2 data)
                  wid (nth 3 data)
                  hgt (nth 4 data)
                  sill (nth 5 data)
                  code (nth 6 data)
                  kind (nth 7 data))
            (if (at-hotel:room-find room)
              (progn
                (setq details (at-hotel:ai-opening-detail-list room))
                (if (not (at-hotel:doorwin-exists-p details wall off wid hgt sill code kind))
                  (progn
                    (if (at-hotel:ai-door-window-add room wall off wid hgt sill code kind)
                      (setq added (append added
                                          (list (list room wall off wid hgt sill code kind))))
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  added
)

(defun at-hotel:ai-door-window-autotag (ent room-no code kind height sill /
                                        ed pt rec pts n i p1 p2 info
                                        best-dist best-i best-off edge-len
                                        bbox minp maxp cx cy px py
                                        ux uy vmin vmax corners c
                                        width-attr height-attr sill-attr
                                        wid hgt sil ccode kk bname)
  "自动推断门窗块所在房间、墙号、偏移和宽度，并写入 AT_HOTEL_DOORWIN 标记。
  ent: INSERT 图元；room-no/code/kind/height/sill 可传 nil/空自动推断：
  房间按块中心点位判断，墙号和偏移取最近墙，宽度优先 ATTRIB[WIDTH] 否则按包围盒投影；
  高度/窗台优先形参，其次 ATTRIB，缺省 DOOR=2100/0、WINDOW=1500/900。
  返回推断结果 (房号 墙号 偏移 宽 高 窗台 编号 类型)；失败 nil。
  示例: (at-hotel:ai-door-window-autotag ent nil nil nil nil nil)"
  "列表或 nil"
  "(at-hotel:ai-door-window-autotag ent nil nil nil nil nil)"
  (if (or (null ent) (/= "INSERT" (cdr (assoc 0 (entget ent)))))
    (progn (princ "\nat-hotel: 请选择图块参照 (INSERT)。") nil)
    (progn
      (setq ed (entget ent)
            pt (cdr (assoc 10 ed))
            pt (list (car pt) (cadr pt))
            bbox (at-hotel:entity-bbox ent))
      (if bbox
        (progn
          (setq minp (car bbox) maxp (cadr bbox)
                cx (/ (+ (car minp) (car maxp)) 2.0)
                cy (/ (+ (cadr minp) (cadr maxp)) 2.0)
                pt (list cx cy)))
      )
      (setq rec (if (and room-no (/= (at-hotel:trim (at-hotel:str room-no)) ""))
                   (at-hotel:room-find room-no)
                   (at-hotel:room-at-point pt)))
      (if (null rec)
        (progn (princ "\nat-hotel: 无法判断门窗所属房间。") nil)
        (progn
          (setq pts (at-hotel:poly-points (at-hotel:record-get rec "ENT"))
                n (length pts)
                best-dist 1e99 best-i 0 best-off 0.0 i 0)
          (while (< i n)
            (setq p1 (nth i pts)
                  p2 (nth (rem (1+ i) n) pts)
                  info (at-hotel:point-seg-info pt p1 p2))
            (if (< (car info) best-dist)
              (setq best-dist (car info) best-i (1+ i) best-off (cadr info))
            )
            (setq i (1+ i))
          )
          (if (< best-i 1)
            (progn (princ "\nat-hotel: 无法推断最近墙。") nil)
            (progn
              (setq p1 (nth (1- best-i) pts)
                    p2 (nth (rem best-i n) pts)
                    edge-len (distance p1 p2)
                    bname (at-hotel:str (cdr (assoc 2 ed)))
                    width-attr (at-hotel:attrib-get ent "WIDTH")
                    height-attr (at-hotel:attrib-get ent "HEIGHT")
                    sill-attr (at-hotel:attrib-get ent "SILL"))
              ;; 类型与编号
              (setq kk (at-hotel:trim (at-hotel:str kind)))
              (if (= kk "") (setq kk (at-hotel:attrib-get ent "KIND")))
              (if (= kk "") (setq kk (at-hotel:attrib-get ent "TYPE")))
              (if (= kk "")
                (setq kk (if (or (vl-string-search "WINDOW" (strcase bname))
                                 (vl-string-search "W_" (strcase bname))
                                 (vl-string-search "W-" (strcase bname)))
                           "WINDOW" "DOOR")))
              (setq kk (strcase kk))
              (setq ccode (at-hotel:trim (at-hotel:str code)))
              (if (= ccode "") (setq ccode (at-hotel:attrib-get ent "CODE")))
              (if (= ccode "") (setq ccode (at-hotel:attrib-get ent "MARK")))
              (if (= ccode "") (setq ccode (if (= bname "") (if (= kk "WINDOW") "W-01" "D-01") bname)))
              ;; 宽度与偏移
              (setq ux 0.0 uy 0.0)
              (if (> edge-len 1e-9)
                (setq ux (/ (- (car p2) (car p1)) edge-len)
                      uy (/ (- (cadr p2) (cadr p1)) edge-len)))
              (setq corners
                (if bbox
                  (list minp maxp
                        (list (car minp) (cadr maxp))
                        (list (car maxp) (cadr minp)))
                  nil))
              (if corners
                (progn
                  (setq vmin 1e99 vmax -1e99)
                  (foreach cp corners
                    (setq px (- (car cp) (car p1))
                          py (- (cadr cp) (cadr p1))
                          c (+ (* px ux) (* py uy)))
                    (if (< c vmin) (setq vmin c))
                    (if (> c vmax) (setq vmax c))
                  )
                  (setq cx (/ (+ vmin vmax) 2.0)
                        wid (- vmax vmin))
                )
                (setq cx best-off
                      wid (if (= kk "WINDOW") 1500.0 900.0))
              )
              (if (/= (at-hotel:trim width-attr) "")
                (setq wid (at-hotel:to-real width-attr wid)))
              (if (or (null wid) (<= wid 0.0)) (setq wid 900.0))
              (if (> wid edge-len) (setq wid edge-len))
              (setq best-off (- cx (/ wid 2.0)))
              (if (< best-off 0.0) (setq best-off 0.0))
              (if (> (+ best-off wid) edge-len) (setq best-off (max 0.0 (- edge-len wid))))
              ;; 高度与窗台
              (setq hgt (if (and (numberp height) (> height 0.0)) height nil))
              (if (null hgt)
                (setq hgt (if (/= (at-hotel:trim height-attr) "")
                            (at-hotel:to-real height-attr nil)
                            nil)))
              (if (null hgt)
                (setq hgt (if (= kk "WINDOW") 1500.0 2100.0)))
              (setq sil (if (and (numberp sill) (>= sill 0.0)) sill nil))
              (if (null sil)
                (setq sil (if (/= (at-hotel:trim sill-attr) "")
                            (at-hotel:to-real sill-attr 0.0)
                            nil)))
              (if (null sil)
                (setq sil (if (= kk "WINDOW") 900.0 0.0)))
              (at-hotel:ai-door-window-tag ent (at-hotel:record-get rec "NO")
                                           best-i best-off wid hgt sil ccode kk)
              (list (at-hotel:record-get rec "NO") best-i best-off wid hgt sil ccode kk)
            )
          )
        )
      )
    )
  )
)

;; ============================================================
;; 交互入口
;; ============================================================

(defun at-hotel:opening-add (/ no wi off wid hgt sill res)
  "交互命令：给房间某面墙添加基本洞口。"
  "洞口列表或 nil"
  "(at-hotel:opening-add)"
  (setq no (getstring T "\n房号: "))
  (if (/= no "")
    (progn
      (setq wi (getint "\n墙序号 (1起，按边界顶点顺序): "))
      (setq off (getreal "\n洞口距墙起点偏移 (mm): "))
      (setq wid (getreal "\n洞宽 (mm): "))
      (setq hgt (getreal "\n洞高 (mm): "))
      (setq sill (getreal "\n窗台高 (mm) <0>: "))
      (if (null sill) (setq sill 0.0))
      (if (and wi off wid hgt)
        (progn
          (command "_.UNDO" "Begin")
          (setq res (at-hotel:ai-opening-add no wi off wid hgt sill))
          (command "_.UNDO" "End")
          (if res
            (princ (strcat "\nat-hotel: 已添加洞口，当前共 "
                           (itoa (length res)) " 个。")))
          res
        )
      )
    )
  )
)

(defun at-hotel:door-window-add (/ no wi off wid hgt sill code kind res)
  "交互命令：给房间添加带编号/类型的门窗洞口。"
  "洞口详情表或 nil"
  "(at-hotel:door-window-add)"
  (setq no (getstring T "\n房号: "))
  (if (/= no "")
    (progn
      (setq wi (getint "\n墙序号 (1起，按边界顶点顺序): "))
      (setq off (getreal "\n洞口距墙起点偏移 (mm): "))
      (setq wid (getreal "\n洞宽 (mm): "))
      (setq hgt (getreal "\n洞高 (mm): "))
      (setq sill (getreal "\n窗台高 (mm) <0>: "))
      (if (null sill) (setq sill 0.0))
      (setq code (getstring T "\n门窗编号 <D-01>: "))
      (if (= code "") (setq code "D-01"))
      (setq kind (getstring T "\n类型 [DOOR/WINDOW] <DOOR>: "))
      (if (= kind "") (setq kind "DOOR"))
      (if (and wi off wid hgt)
        (progn
          (command "_.UNDO" "Begin")
          (setq res (at-hotel:ai-door-window-add no wi off wid hgt sill code kind))
          (command "_.UNDO" "End")
          (if res
            (princ (strcat "\nat-hotel: 已添加门窗 " code "，当前共 "
                           (itoa (length res)) " 个洞口。")))
          res
        )
      )
    )
  )
)

(defun at-hotel:door-window-tag (/ ent no wi off wid hgt sill code kind res)
  "交互命令：选择门窗块参照并写入门窗标记 XDATA。"
  "ename 或 nil"
  "(at-hotel:door-window-tag)"
  (setq ent (car (entsel "\n选择门窗图块参照: ")))
  (if ent
    (progn
      (setq no (getstring T "\n房号: ")
            wi (getint "\n墙序号 (1起): ")
            off (getreal "\n偏移 (mm): ")
            wid (getreal "\n洞宽 (mm): ")
            hgt (getreal "\n洞高 (mm): "))
      (setq sill (getreal "\n窗台高 (mm) <0>: "))
      (if (null sill) (setq sill 0.0))
      (setq code (getstring T "\n门窗编号 <D-01>: "))
      (if (= code "") (setq code "D-01"))
      (setq kind (getstring T "\n类型 [DOOR/WINDOW] <DOOR>: "))
      (if (= kind "") (setq kind "DOOR"))
      (if (and (/= no "") wi off wid hgt)
        (progn
          (command "_.UNDO" "Begin")
          (setq res (at-hotel:ai-door-window-tag ent no wi off wid hgt sill code kind))
          (command "_.UNDO" "End")
          (if res (princ "\nat-hotel: 已标记门窗块。"))
          res
        )
      )
    )
  )
)

(defun at-hotel:door-window-scan (/ added)
  "交互命令：识别已标记的门窗块并写入房间洞口。"
  "新增列表或 nil"
  "(at-hotel:door-window-scan)"
  (command "_.UNDO" "Begin")
  (setq added (at-hotel:ai-door-window-scan))
  (command "_.UNDO" "End")
  (if added
    (princ (strcat "\nat-hotel: 已识别并添加 " (itoa (length added)) " 个门窗洞口。"))
    (princ "\nat-hotel: 没有发现新的门窗块标记。")
  )
  added
)

(defun at-hotel:door-window-autotag (/ ss i ent res out added)
  "交互命令：框选门窗块，自动推断房间/墙号/偏移/宽度并标记；然后自动扫描写入洞口。"
  "推断列表或 nil"
  "(at-hotel:door-window-autotag)"
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0 out nil)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              res (at-hotel:ai-door-window-autotag ent nil nil nil nil nil))
        (if res (setq out (append out (list res))))
        (setq i (1+ i))
      )
      (setq added (at-hotel:ai-door-window-scan))
      (princ (strcat "\nat-hotel: 已推断 " (itoa (length out))
                     " 个门窗块，新增 " (itoa (length added)) " 条洞口。"))
      out
    )
  )
)

(defun at-hotel:opening-list (/ no items)
  "交互命令：列出房间门窗/洞口。"
  "洞口详情表或 nil"
  "(at-hotel:opening-list)"
  (setq no (getstring T "\n房号: "))
  (setq items (at-hotel:ai-opening-detail-list no))
  (if (null items)
    (princ "\nat-hotel: 该房间没有洞口。")
    (progn
      (princ "\n--- 房间洞口 ---")
      (foreach it items
        (princ (strcat "\n" (if (= (nth 5 it) "") "—" (nth 5 it))
                       " " (nth 6 it)
                       " 墙" (itoa (nth 0 it))
                       " 偏移" (rtos (nth 1 it) 2 0)
                       " 宽" (rtos (nth 2 it) 2 0)
                       " 高" (rtos (nth 3 it) 2 0)
                       " 台" (rtos (nth 4 it) 2 0)))
      )
    )
  )
  items
)

(defun at-hotel:opening-schedule (/ file rows)
  "交互命令：导出门窗/洞口表 CSV。"
  "二维表或 nil"
  "(at-hotel:opening-schedule)"
  (setq file (getfiled "导出门窗/洞口表" "hotel-openings" "csv" 1))
  (setq rows (at-hotel:ai-opening-schedule file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 条门窗洞口。"))
  )
  rows
)

(defun at-hotel:door-schedule (/ file rows)
  "交互命令：导出门套与五金表 CSV。"
  "二维表或 nil"
  "(at-hotel:door-schedule)"
  (setq file (getfiled "导出门套与五金表" "hotel-door-hardware" "csv" 1))
  (setq rows (at-hotel:ai-door-schedule file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 条门窗门套/五金。"))
  )
  rows
)

(defun at-hotel:hardware-summary (/ file rows)
  "交互命令：导出五金汇总表 CSV。"
  "二维表或 nil"
  "(at-hotel:hardware-summary)"
  (setq file (getfiled "导出五金汇总表" "hotel-hardware-summary" "csv" 1))
  (setq rows (at-hotel:ai-hardware-summary file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 类五金汇总。"))
  )
  rows
)

(princ "\n;; at-hotel opening 已加载。\n")
(princ)
