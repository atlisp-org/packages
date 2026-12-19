;;; ============================================================
;;; at-hotel/finish.lsp — 房间饰面指定与饰面表导出
;;; 饰面部位键：floor / wall / ceiling / skirting / wet / trim
;;; ============================================================

(defun at-hotel:ai-finish-set (room-no key value / rec xkey)
  "给房间指定一个部位的饰面编号，返回更新后的房间记录；失败 nil。
  room-no: 房号；key: floor/wall/ceiling/skirting/wet/trim（支持中文）；
  value: 材料/饰面编号，如 \"ST-01\"；空串表示清空。
  示例: (at-hotel:ai-finish-set \"L1-101\" \"wall\" \"WP-01\")"
  "房间记录 alist 或 nil"
  "(at-hotel:ai-finish-set \"L1-101\" \"wall\" \"WP-01\")"
  (setq rec (at-hotel:room-find room-no)
        xkey (at-hotel:finish-xkey key))
  (cond
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((null xkey)
      (princ "\nat-hotel: 饰面部位无效，可用 floor/wall/ceiling/skirting/wet/trim。") nil)
    (t
      (at-hotel:set-kv (at-hotel:record-get rec "ENT") "AT_HOTEL"
                       xkey (at-hotel:trim (at-hotel:str value)))
      (at-hotel:room-record (at-hotel:record-get rec "ENT"))
    )
  )
)

(defun at-hotel:ai-finish-batch-set (floor rtype key value /
                                     xkey rooms rec ent n)
  "按楼层/房型批量设置饰面，返回修改数量。
  floor/rtype 为空、\"*\" 或 \"ALL\" 表示不限。
  示例: (at-hotel:ai-finish-batch-set \"L1\" \"STD-K\" \"wall\" \"WP-02\")"
  "整数"
  "(at-hotel:ai-finish-batch-set \"L1\" \"STD-K\" \"wall\" \"WP-02\")"
  (setq xkey (at-hotel:finish-xkey key))
  (if (null xkey)
    (progn (princ "\nat-hotel: 饰面部位无效。") nil)
    (progn
      (setq rooms (at-hotel:room-scan) n 0)
      (foreach rec rooms
        (if (at-hotel:room-match-p rec floor rtype)
          (progn
            (setq ent (at-hotel:record-get rec "ENT"))
            (at-hotel:set-kv ent "AT_HOTEL" xkey
                             (at-hotel:trim (at-hotel:str value)))
            (setq n (1+ n))
          )
        )
      )
      n
    )
  )
)

(defun at-hotel:ai-finish-get (room-no key / rec)
  "读取房间指定部位的饰面编号；失败返回 nil。"
  "字符串或 nil"
  "(at-hotel:ai-finish-get \"L1-101\" \"floor\")"
  (setq rec (at-hotel:room-find room-no))
  (if (null rec)
    (progn (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    (if (null (at-hotel:finish-key key))
      (progn (princ "\nat-hotel: 饰面部位无效。") nil)
      (at-hotel:room-finish-value rec key)
    )
  )
)

(defun at-hotel:ai-finish-schedule (file / rows rooms rec)
  "导出房间饰面表；返回二维表。file 非空时同时写 UTF-8 CSV。
  示例: (at-hotel:ai-finish-schedule \"d:/hotel-finish.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-finish-schedule \"d:/hotel-finish.csv\")"
  (setq rooms (at-hotel:ai-room-list)
        rows (list
               (list "楼层" "房号" "房型" "饰面方案" "面积m2"
                     "地面" "墙面" "天花" "踢脚" "防水" "收口")))
  (foreach rec rooms
    (setq rows
      (append rows
        (list
          (list
            (at-hotel:record-get rec "FLOOR")
            (at-hotel:record-get rec "NO")
            (at-hotel:record-get rec "TYPE")
            (at-hotel:record-get rec "SCHEME")
            (rtos (at-hotel:record-get rec "AREA") 2 2)
            (at-hotel:room-finish-value rec "floor")
            (at-hotel:room-finish-value rec "wall")
            (at-hotel:room-finish-value rec "ceiling")
            (at-hotel:room-finish-value rec "skirting")
            (at-hotel:room-finish-value rec "wet")
            (at-hotel:room-finish-value rec "trim")))))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:finish-set (/ no key val rec)
  "交互命令：给房间指定饰面编号。"
  "房间记录或 nil"
  "(at-hotel:finish-set)"
  (setq no (getstring T "\n房号: "))
  (setq key (getstring T "\n部位 [floor/wall/ceiling/skirting/wet/trim]: "))
  (setq val (getstring T "\n饰面/材料编号: "))
  (command "_.UNDO" "Begin")
  (setq rec (at-hotel:ai-finish-set no key val))
  (command "_.UNDO" "End")
  (if rec
    (princ (strcat "\nat-hotel: 已设置 " no " · " key " = " val))
  )
  rec
)

(defun at-hotel:finish-batch-set (/ floor rtype key val n)
  "交互命令：按楼层/房型批量设置饰面。"
  "整数"
  "(at-hotel:finish-batch-set)"
  (setq floor (getstring T "\n楼层（* = 不限）: "))
  (setq rtype (getstring T "\n房型（* = 不限）: "))
  (setq key (getstring T "\n部位 [floor/wall/ceiling/skirting/wet/trim]: "))
  (setq val (getstring T "\n饰面/材料编号: "))
  (command "_.UNDO" "Begin")
  (setq n (at-hotel:ai-finish-batch-set floor rtype key val))
  (command "_.UNDO" "End")
  (if n (princ (strcat "\nat-hotel: 已修改 " (itoa n) " 间房饰面。")))
  n
)

(defun at-hotel:finish-schedule (/ file rows)
  "交互命令：导出房间饰面表 CSV。"
  "二维表或 nil"
  "(at-hotel:finish-schedule)"
  (setq file (getfiled "导出房间饰面表" "hotel-finish-schedule" "csv" 1))
  (setq rows (at-hotel:ai-finish-schedule file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 间房饰面表。"))
  )
  rows
)

(princ "\n;; at-hotel finish 已加载。\n")
(princ)
