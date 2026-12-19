;;; ============================================================
;;; at-hotel/room.lsp — 酒店房型登记、复制、排房、镜像与示例
;;; ============================================================

(defun at-hotel:ai-room-define (ent room-no room-type floor scheme brand /
                                existing old-rec rec)
  "登记一个房间边界多段线（房号唯一）；成功返回房间记录 alist。
  ent: 闭合 LWPOLYLINE/POLYLINE 图元名；
  room-no: 房号，如 \"L1-101\"；room-type: 房型代码，如 \"STD-K\"；
  floor: 楼层，如 \"L1\"；scheme: 饰面方案，如 \"S1\"；brand: 品牌标准，缺省 \"STD\"。
  同一图元重复调用会更新登记信息并保留已有饰面。
  示例: (at-hotel:ai-room-define (car (entsel)) \"L1-101\" \"STD-K\" \"L1\" \"S1\" \"STD\")"
  "房间记录 alist 或 nil"
  "(at-hotel:ai-room-define ent \"L1-101\" \"STD-K\" \"L1\" \"S1\")"
  (setq room-no (at-hotel:trim (at-hotel:str room-no))
        room-type (at-hotel:trim (at-hotel:str room-type))
        floor (at-hotel:trim (at-hotel:str floor))
        scheme (at-hotel:trim (at-hotel:str scheme))
        brand (at-hotel:trim (at-hotel:str brand)))
  (cond
    ((null ent)
      (princ "\nat-hotel: 缺少房间边界图元。") nil)
    ((not (at-hotel:closed-poly-p ent))
      (princ "\nat-hotel: 房间边界必须是闭合多段线。") nil)
    ((= room-no "")
      (princ "\nat-hotel: 房号不能为空。") nil)
    ((= room-type "")
      (princ "\nat-hotel: 房型不能为空。") nil)
    ((= floor "")
      (princ "\nat-hotel: 楼层不能为空。") nil)
    (t
      (if (= brand "") (setq brand "STD"))
      (setq existing (at-hotel:room-find room-no))
      (if (and existing (not (equal (at-hotel:record-get existing "ENT") ent)))
        (progn
          (princ (strcat "\nat-hotel: 房号已存在且绑定其他边界: " room-no))
          nil
        )
        (progn
          (setq old-rec (at-hotel:room-record ent))
          (if old-rec
            (setq rec old-rec)
            (setq rec (list
                        (cons "ENT" ent)
                        (cons "NO" room-no)
                        (cons "TYPE" room-type)
                        (cons "FLOOR" floor)
                        (cons "SCHEME" scheme)
                        (cons "BRAND" brand)
                        (cons "AREA" (at-hotel:poly-area-m2 (at-hotel:poly-points ent)))
                        (cons "FIN_FLOOR" "")
                        (cons "FIN_WALL" "")
                        (cons "FIN_CEILING" "")
                        (cons "FIN_SKIRTING" "")
                        (cons "FIN_WET" "")
                        (cons "FIN_TRIM" "")))
          )
          (setq rec (at-hotel:record-set rec "NO" room-no))
          (setq rec (at-hotel:record-set rec "TYPE" room-type))
          (setq rec (at-hotel:record-set rec "FLOOR" floor))
          (setq rec (at-hotel:record-set rec "SCHEME" scheme))
          (setq rec (at-hotel:record-set rec "BRAND" brand))
          (setq rec (at-hotel:record-set rec "AREA"
                      (at-hotel:poly-area-m2 (at-hotel:poly-points ent))))
          (at-hotel:xd-set ent "AT_HOTEL" (at-hotel:room-vals rec))
          rec
        )
      )
    )
  )
)

(defun at-hotel:ai-room-get (room-no)
  "按房号读取房间记录；不存在返回 nil。"
  "alist 或 nil"
  "(at-hotel:ai-room-get \"L1-101\")"
  (at-hotel:room-find room-no)
)

(defun at-hotel:ai-room-list ()
  "返回当前图形全部房间记录（按楼层、房号排序）。"
  "房间记录表"
  "(at-hotel:ai-room-list)"
  (at-hotel:room-scan)
)

(defun at-hotel:ai-room-clone (src-no new-no dx dy / src rec pts new-ent ov)
  "复制房间边界及房型/饰面信息到新位置，返回新房间记录；失败 nil。
  src-no: 源房号；new-no: 新房号；dx/dy: 平移量（mm）。
  示例: (at-hotel:ai-room-clone \"L1-101\" \"L1-102\" 4500 0)"
  "alist 或 nil"
  "(at-hotel:ai-room-clone \"L1-101\" \"L1-102\" 4500 0)"
  (setq src (at-hotel:room-find src-no)
        new-no (at-hotel:trim (at-hotel:str new-no)))
  (cond
    ((null src)
      (princ (strcat "\nat-hotel: 找不到源房间: " (at-hotel:str src-no))) nil)
    ((= new-no "")
      (princ "\nat-hotel: 新房号不能为空。") nil)
    ((at-hotel:room-find new-no)
      (princ (strcat "\nat-hotel: 房号已存在: " new-no)) nil)
    ((not (and (numberp dx) (numberp dy)))
      (princ "\nat-hotel: 平移量 dx/dy 必须是数值。") nil)
    (t
      (setq pts (at-hotel:poly-points (at-hotel:record-get src "ENT")))
      (setq new-ent (at-hotel:make-poly
                      (at-hotel:points-move pts dx dy)
                      (cdr (assoc 8 (entget (at-hotel:record-get src "ENT"))))))
      (if (null new-ent)
        (progn (princ "\nat-hotel: 创建房间边界失败。") nil)
        (progn
          (setq rec (at-hotel:record-set src "NO" new-no))
          (setq rec (at-hotel:record-set rec "ENT" new-ent))
          (setq rec (at-hotel:record-set rec "AREA"
                      (at-hotel:poly-area-m2 (at-hotel:poly-points new-ent))))
          (at-hotel:xd-set new-ent "AT_HOTEL" (at-hotel:room-vals rec))
          (setq ov (at-hotel:xd-get (at-hotel:record-get src "ENT") "AT_HOTEL_OPEN"))
          (if ov (at-hotel:xd-set new-ent "AT_HOTEL_OPEN" ov))
          (at-hotel:ffe-copy-translate src-no new-no dx dy)
          rec
        )
      )
    )
  )
)

(defun at-hotel:ai-room-mirror (src-no new-no p1 p2 / src rec pts new-ent ov)
  "以直线 p1→p2 为轴镜像房间，并登记为新房间；成功返回新房间记录。
  src-no: 源房号；new-no: 新房号；p1/p2: 镜像轴上的两个点。
  示例: (at-hotel:ai-room-mirror \"L1-101\" \"L1-102\" '(0 0) '(0 10000))"
  "alist 或 nil"
  "(at-hotel:ai-room-mirror \"L1-101\" \"L1-102\" '(0 0) '(0 10000))"
  (setq src (at-hotel:room-find src-no)
        new-no (at-hotel:trim (at-hotel:str new-no)))
  (cond
    ((null src)
      (princ (strcat "\nat-hotel: 找不到源房间: " (at-hotel:str src-no))) nil)
    ((= new-no "")
      (princ "\nat-hotel: 新房号不能为空。") nil)
    ((at-hotel:room-find new-no)
      (princ (strcat "\nat-hotel: 房号已存在: " new-no)) nil)
    ((or (null p1) (null p2)
         (and (equal (car p1) (car p2) 1e-6)
              (equal (cadr p1) (cadr p2) 1e-6)))
      (princ "\nat-hotel: 镜像轴两点不能重合。") nil)
    (t
      (setq pts (at-hotel:poly-points (at-hotel:record-get src "ENT")))
      (setq new-ent (at-hotel:make-poly
                      (at-hotel:points-reflect pts p1 p2)
                      (cdr (assoc 8 (entget (at-hotel:record-get src "ENT"))))))
      (if (null new-ent)
        (progn (princ "\nat-hotel: 创建镜像房间失败。") nil)
        (progn
          (setq rec (at-hotel:record-set src "NO" new-no))
          (setq rec (at-hotel:record-set rec "ENT" new-ent))
          (setq rec (at-hotel:record-set rec "AREA"
                      (at-hotel:poly-area-m2 (at-hotel:poly-points new-ent))))
          (at-hotel:xd-set new-ent "AT_HOTEL" (at-hotel:room-vals rec))
          (setq ov (at-hotel:xd-get (at-hotel:record-get src "ENT") "AT_HOTEL_OPEN"))
          (if ov (at-hotel:xd-set new-ent "AT_HOTEL_OPEN" ov))
          (at-hotel:ffe-copy-mirror src-no new-no p1 p2)
          rec
        )
      )
    )
  )
)

(defun at-hotel:ai-room-array (src-no start-no dx dy count /
                                src i cur-no rec out)
  "以源房间为模板，按 (dx,dy) 等距复制 count 间房，返回新房间记录表。
  首间房号为 start-no，后续按末尾数字自动递增。
  示例: (at-hotel:ai-room-array \"L1-101\" \"L1-102\" 4500 0 9)"
  "房间记录表或 nil"
  "(at-hotel:ai-room-array \"L1-101\" \"L1-102\" 4500 0 9)"
  (setq src (at-hotel:room-find src-no)
        cur-no (at-hotel:trim (at-hotel:str start-no)))
  (cond
    ((null src)
      (princ (strcat "\nat-hotel: 找不到源房间: " (at-hotel:str src-no))) nil)
    ((= cur-no "")
      (princ "\nat-hotel: 起始房号不能为空。") nil)
    ((or (not (numberp dx)) (not (numberp dy)))
      (princ "\nat-hotel: 间距 dx/dy 必须是数值。") nil)
    ((or (not (numberp count)) (<= count 0))
      (princ "\nat-hotel: 复制数量必须是正整数。") nil)
    ((not (= count (fix count)))
      (princ "\nat-hotel: 复制数量必须是整数。") nil)
    (t
      (setq i 1 out nil)
      (while (<= i (fix count))
        (setq rec (at-hotel:ai-room-clone
                    src-no cur-no (* dx i) (* dy i)))
        (if rec
          (progn
            (setq out (append out (list rec)))
            (setq cur-no (at-hotel:next-room-no cur-no))
          )
          (setq i (+ (fix count) 1))
        )
        (setq i (1+ i))
      )
      out
    )
  )
)

(defun at-hotel:check-rooms (only-no / rooms rec issues no seen
                             ss i ent vals froom fcode fpt fkey
                             ffe-rooms ffe-seen want)
  "房间检查内部实现；only-no 非空时只检查一个房号。"
  "问题列表或 nil"
  "(at-hotel:check-rooms nil)"
  (setq issues nil seen nil ffe-rooms nil ffe-seen nil)
  (if (and only-no (/= (at-hotel:str only-no) ""))
    (progn
      (setq rec (at-hotel:room-find only-no))
      (if rec
        (setq rooms (list rec))
        (setq issues (list (list (at-hotel:str only-no) "NO_ROOM" "找不到该房号")))
      )
    )
    (setq rooms (at-hotel:room-scan))
  )
  ;; 扫描 FF&E：检查缺编号、孤儿房间、同位置重复、房间缺 FF&E
  (setq ss (ssget "X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
        (if vals
          (progn
            (setq froom (at-hotel:kv-get vals "ROOM")
                  fcode (at-hotel:kv-get vals "CODE"))
            (if (= (at-hotel:trim fcode) "")
              (setq issues (cons (list froom "FFE_NO_CODE" "FF&E 缺少编号") issues))
            )
            (if (or (= (at-hotel:trim froom) "")
                    (null (at-hotel:room-find froom)))
              (setq issues (cons (list froom "FFE_ORPHAN" "FF&E 所属房间不存在") issues))
              (setq ffe-rooms (cons (strcase froom) ffe-rooms))
            )
            (setq fpt (cdr (assoc 10 (entget ent)))
                  fkey (strcat (strcase froom) "|" (strcase fcode) "|"
                               (rtos (car fpt) 2 1) "|" (rtos (cadr fpt) 2 1)))
            (if (member fkey ffe-seen)
              (setq issues (cons (list froom "FFE_DUP"
                                      (strcat "FF&E 位置重复: " fcode)) issues))
              (setq ffe-seen (cons fkey ffe-seen))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (foreach rec rooms
    (setq no (at-hotel:str (at-hotel:record-get rec "NO")))
    (if (member (strcase no) seen)
      (setq issues (cons (list no "DUP_NO" "房号重复") issues))
      (setq seen (cons (strcase no) seen))
    )
    (if (= (at-hotel:trim (at-hotel:str (at-hotel:record-get rec "TYPE"))) "")
      (setq issues (cons (list no "NO_TYPE" "缺少房型") issues)))
    (if (= (at-hotel:trim (at-hotel:str (at-hotel:record-get rec "FLOOR"))) "")
      (setq issues (cons (list no "NO_FLOOR" "缺少楼层") issues)))
    (if (<= (at-hotel:record-get rec "AREA") 0.0)
      (setq issues (cons (list no "BAD_AREA" "房间面积无效") issues)))
    (foreach pair '(("FLOOR" . "地面") ("WALL" . "墙面")
                    ("CEILING" . "天花") ("SKIRTING" . "踢脚"))
      (if (= (at-hotel:trim (at-hotel:room-finish-value rec (car pair))) "")
        (setq issues (cons (list no "NO_FINISH"
                               (strcat "缺少饰面: " (cdr pair))) issues))
      )
    )
    (if (at-hotel:wet-room-p rec)
      (if (= (at-hotel:trim (at-hotel:room-finish-value rec "wet")) "")
        (setq issues (cons (list no "NO_WET" "卫生间缺少防水饰面") issues))
      )
    )
    (if (not (member (strcase no) ffe-rooms))
      (setq issues (cons (list no "NO_FFE" "房间没有布置 FF&E") issues))
    )
  )
  (if (and only-no (/= (at-hotel:str only-no) ""))
    (progn
      (setq want (strcase (at-hotel:trim (at-hotel:str only-no))))
      (setq issues
        (vl-remove-if-not
          (function (lambda (x) (= (strcase (at-hotel:str (car x))) want)))
          issues))
    )
  )
  (reverse issues)
)

(defun at-hotel:ai-room-check ()
  "检查全部房间数据完整性和重复房号，返回问题表 ((房号 代码 说明) ...)。
  示例: (at-hotel:ai-room-check)"
  "问题列表或 nil"
  "(at-hotel:ai-room-check)"
  (at-hotel:check-rooms nil)
)

(defun at-hotel:ai-room-check-one (only-no)
  "只检查指定房号的数据完整性，返回问题表；找不到房间时返回 NO_ROOM。"
  "问题列表或 nil"
  "(at-hotel:ai-room-check-one \"L1-101\")"
  (at-hotel:check-rooms only-no)
)

(defun at-hotel:wet-room-p (rec / typ)
  "判断房间是否为卫生间/湿区（按房型代码或名称）。"
  "T 或 nil"
  "(at-hotel:wet-room-p rec)"
  (setq typ (strcase (at-hotel:str (at-hotel:record-get rec "TYPE"))))
  (if (or (vl-string-search "BATH" typ)
          (vl-string-search "WC" typ)
          (vl-string-search "卫生间" typ)
          (vl-string-search "浴室" typ))
    T
    nil
  )
)

(defun at-hotel:ai-room-batch-update (floor rtype field value /
                                      fld rooms rec ent rec2 n)
  "按楼层/房型批量修改房间字段，返回修改数量。
  floor/rtype 为空、\"*\" 或 \"ALL\" 表示不限；
  field 支持 TYPE/FLOOR/SCHEME/BRAND（或 房型/楼层/方案/品牌）。
  示例: (at-hotel:ai-room-batch-update \"L1\" \"STD-K\" \"SCHEME\" \"S2\")"
  "整数"
  "(at-hotel:ai-room-batch-update \"L1\" \"STD-K\" \"SCHEME\" \"S2\")"
  (setq fld (strcase (at-hotel:trim (at-hotel:str field))))
  (setq fld (cond
              ((member fld '("TYPE" "ROOMTYPE" "房型")) "TYPE")
              ((member fld '("FLOOR" "楼层")) "FLOOR")
              ((member fld '("SCHEME" "方案" "饰面方案")) "SCHEME")
              ((member fld '("BRAND" "品牌" "品牌标准")) "BRAND")
              (t nil)))
  (if (null fld)
    (progn (princ "\nat-hotel: 字段无效，可用 TYPE/FLOOR/SCHEME/BRAND。") nil)
    (progn
      (setq rooms (at-hotel:room-scan) n 0)
      (foreach rec rooms
        (if (at-hotel:room-match-p rec floor rtype)
          (progn
            (setq ent (at-hotel:record-get rec "ENT")
                  rec2 (at-hotel:record-set rec fld (at-hotel:trim (at-hotel:str value))))
            (at-hotel:xd-set ent "AT_HOTEL" (at-hotel:room-vals rec2))
            (setq n (1+ n))
          )
        )
      )
      n
    )
  )
)

(defun at-hotel:ai-demo (pt / x y pts ent no i rec ents p item)
  "创建一间标准大床房示例（边界 + 饰面 + FF&E），返回 ((\"ROOM\" . rec) (\"FFE\" . ents))。
  pt: 房间左下角插入点；演示房号自动取 L1-101 起未占用编号。
  示例: (at-hotel:ai-demo '(0 0))"
  "alist 或 nil"
  "(at-hotel:ai-demo '(0 0))"
  (if (or (null pt) (not (numberp (car pt))) (not (numberp (cadr pt))))
    (progn (princ "\nat-hotel: 缺少有效的插入点。") nil)
    (progn
      (setq x (car pt) y (cadr pt) no "L1-101" i 0)
      (while (and (at-hotel:room-find no) (< i 99))
        (setq no (at-hotel:next-room-no no) i (1+ i))
      )
      (at-hotel:ensure-layer "AT-HOTEL-ROOM" 4)
      (setq pts (list (list x y)
                      (list (+ x 4200) y)
                      (list (+ x 4200) (+ y 7600))
                      (list x (+ y 7600))))
      (setq ent (at-hotel:make-poly pts "AT-HOTEL-ROOM"))
      (setq rec (at-hotel:ai-room-define ent no "STD-K" "L1" "S1" "STD"))
      (if (null rec)
        nil
        (progn
          (at-hotel:ai-finish-set no "floor" "ST-01")
          (at-hotel:ai-finish-set no "wall" "WP-01")
          (at-hotel:ai-finish-set no "ceiling" "PT-01")
          (at-hotel:ai-finish-set no "skirting" "SK-01")
          (at-hotel:ai-finish-set no "trim" "TR-01")
          (setq ents nil)
          (foreach item
            (list
              (list "WARDROBE" (list (+ x 2200) (+ y 6900)) 0.0)
              (list "BED-K" (list (+ x 500) (+ y 3700)) 0.0)
              (list "NIGHT" (list (+ x 300) (+ y 3350)) 0.0)
              (list "NIGHT" (list (+ x 2450) (+ y 3350)) 0.0)
              (list "DESK" (list (+ x 2800) (+ y 5000)) 1.5707963267949)
              (list "TV" (list (+ x 500) (+ y 5900)) 0.0)
              (list "MINIBAR" (list (+ x 2600) (+ y 600)) 0.0)
              (list "SOFA" (list (+ x 1400) (+ y 900)) 0.0)
              (list "VANITY" (list (+ x 2700) (+ y 1800)) 0.0)
              (list "TOILET" (list (+ x 3500) (+ y 900)) 0.0)
              (list "SHOWER" (list (+ x 2300) (+ y 700)) 0.0))
            (setq p (at-hotel:ai-ffe-place no (car item) (cadr item) (caddr item)))
            (if p (setq ents (append ents (list p))))
          )
          (list (cons "ROOM" (at-hotel:ai-room-get no))
                (cons "FFE" ents))
        )
      )
    )
  )
)

;; ============================================================
;; 交互入口
;; ============================================================

(defun at-hotel:room-define (/ ent no rtype floor scheme brand rec)
  "交互命令：选择闭合房间边界并登记房号/房型/楼层/饰面方案。"
  "房间记录或 nil"
  "(at-hotel:room-define)"
  (setq ent (car (entsel "\n选择闭合房间边界多段线: ")))
  (if ent
    (progn
      (setq no (getstring T "\n房号 <L1-101>: "))
      (if (= no "") (setq no "L1-101"))
      (setq rtype (getstring T "\n房型代码 <STD-K>: "))
      (if (= rtype "") (setq rtype "STD-K"))
      (setq floor (getstring T "\n楼层 <L1>: "))
      (if (= floor "") (setq floor "L1"))
      (setq scheme (getstring T "\n饰面方案 <S1>: "))
      (if (= scheme "") (setq scheme "S1"))
      (setq brand (getstring T "\n品牌标准 <STD>: "))
      (if (= brand "") (setq brand "STD"))
      (command "_.UNDO" "Begin")
      (setq rec (at-hotel:ai-room-define ent no rtype floor scheme brand))
      (command "_.UNDO" "End")
      (if rec
        (princ (strcat "\nat-hotel: 已登记房间 " no " · " rtype
                       " · 面积 " (rtos (at-hotel:record-get rec "AREA") 2 2)
                       " m²"))
      )
      rec
    )
  )
)

(defun at-hotel:room-list (/ rooms rec)
  "交互命令：在命令行列出所有已登记房间。"
  "房间记录表"
  "(at-hotel:room-list)"
  (setq rooms (at-hotel:ai-room-list))
  (if (null rooms)
    (princ "\nat-hotel: 当前图形没有登记房间。")
    (progn
      (princ "\n--- 酒店房间列表 ---")
      (foreach rec rooms
        (princ (strcat "\n" (at-hotel:record-get rec "FLOOR") "  "
                       (at-hotel:record-get rec "NO") "  "
                       (at-hotel:record-get rec "TYPE") "  "
                       (rtos (at-hotel:record-get rec "AREA") 2 2) " m²"))
      )
      (princ (strcat "\n共 " (itoa (length rooms)) " 间。"))
    )
  )
  rooms
)

(defun at-hotel:room-clone (/ src-no new-no p1 p2 rec)
  "交互命令：复制房间到新位置。"
  "房间记录或 nil"
  "(at-hotel:room-clone)"
  (setq src-no (getstring T "\n源房号: ")
        new-no (getstring T "\n新房号: "))
  (if (and (/= src-no "") (/= new-no ""))
    (progn
      (setq p1 (getpoint "\n源基点: "))
      (setq p2 (getpoint p1 "\n目标基点: "))
      (if (and p1 p2)
        (progn
          (command "_.UNDO" "Begin")
          (setq rec (at-hotel:ai-room-clone
                      src-no new-no (- (car p2) (car p1)) (- (cadr p2) (cadr p1))))
          (command "_.UNDO" "End")
          (if rec (princ (strcat "\nat-hotel: 已复制房间 " new-no)))
          rec
        )
      )
    )
  )
)

(defun at-hotel:room-array (/ src-no start-no p1 p2 n res)
  "交互命令：沿两点方向等距复制一排房间。"
  "房间记录表或 nil"
  "(at-hotel:room-array)"
  (setq src-no (getstring T "\n源房号: ")
        start-no (getstring T "\n起始房号: "))
  (if (and (/= src-no "") (/= start-no ""))
    (progn
      (setq p1 (getpoint "\n源基点: "))
      (setq p2 (getpoint p1 "\n目标基点: "))
      (setq n (getint "\n复制数量 <1>: "))
      (if (null n) (setq n 1))
      (if (and p1 p2 (> n 0))
        (progn
          (command "_.UNDO" "Begin")
          (setq res (at-hotel:ai-room-array
                      src-no start-no
                      (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) n))
          (command "_.UNDO" "End")
          (if res (princ (strcat "\nat-hotel: 已创建 " (itoa (length res)) " 间房。")))
          res
        )
      )
    )
  )
)

(defun at-hotel:room-mirror (/ src-no new-no p1 p2 rec)
  "交互命令：镜像房间并登记新房号。"
  "房间记录或 nil"
  "(at-hotel:room-mirror)"
  (setq src-no (getstring T "\n源房号: ")
        new-no (getstring T "\n新房号: "))
  (if (and (/= src-no "") (/= new-no ""))
    (progn
      (setq p1 (getpoint "\n镜像轴第一点: "))
      (setq p2 (getpoint p1 "\n镜像轴第二点: "))
      (if (and p1 p2)
        (progn
          (command "_.UNDO" "Begin")
          (setq rec (at-hotel:ai-room-mirror src-no new-no p1 p2))
          (command "_.UNDO" "End")
          (if rec (princ (strcat "\nat-hotel: 已镜像房间 " new-no)))
          rec
        )
      )
    )
  )
)

(defun at-hotel:room-check (/ only issues)
  "交互命令：检查房间数据并打印问题列表。"
  "问题列表或 nil"
  "(at-hotel:room-check)"
  (setq only (getstring T "\n只查房号（回车=全部）: "))
  (setq issues (if (= only "") (at-hotel:ai-room-check) (at-hotel:ai-room-check-one only)))
  (if (null issues)
    (princ "\nat-hotel: 房间检查通过，没有发现问题。")
    (progn
      (princ (strcat "\n--- 房间检查：" (itoa (length issues)) " 个问题 ---"))
      (foreach item issues
        (princ (strcat "\n  " (car item) " [" (cadr item) "] " (caddr item)))
      )
    )
  )
  issues
)

(defun at-hotel:room-batch-update (/ floor rtype field val n)
  "交互命令：按楼层/房型批量修改房间字段。"
  "整数"
  "(at-hotel:room-batch-update)"
  (setq floor (getstring T "\n楼层（* = 不限）: "))
  (setq rtype (getstring T "\n房型（* = 不限）: "))
  (setq field (getstring T "\n字段 [TYPE/FLOOR/SCHEME/BRAND]: "))
  (setq val (getstring T "\n新值: "))
  (command "_.UNDO" "Begin")
  (setq n (at-hotel:ai-room-batch-update floor rtype field val))
  (command "_.UNDO" "End")
  (if n (princ (strcat "\nat-hotel: 已修改 " (itoa n) " 间房。")))
  n
)

(defun at-hotel:room-info (/ no rec)
  "交互命令：显示指定房间的详细信息。"
  "房间记录或 nil"
  "(at-hotel:room-info)"
  (setq no (getstring T "\n房号: "))
  (setq rec (at-hotel:ai-room-get no))
  (if (null rec)
    (princ (strcat "\nat-hotel: 找不到房间 " no))
    (progn
      (princ (strcat "\n房号: " (at-hotel:record-get rec "NO")))
      (princ (strcat "\n房型: " (at-hotel:record-get rec "TYPE")))
      (princ (strcat "\n楼层: " (at-hotel:record-get rec "FLOOR")))
      (princ (strcat "\n方案: " (at-hotel:record-get rec "SCHEME")))
      (princ (strcat "\n面积: " (rtos (at-hotel:record-get rec "AREA") 2 2) " m²"))
      (princ (strcat "\n地面: " (at-hotel:room-finish-value rec "floor")))
      (princ (strcat "\n墙面: " (at-hotel:room-finish-value rec "wall")))
      (princ (strcat "\n天花: " (at-hotel:room-finish-value rec "ceiling")))
      (princ (strcat "\n踢脚: " (at-hotel:room-finish-value rec "skirting")))
      (princ (strcat "\n防水: " (at-hotel:room-finish-value rec "wet")))
      (princ (strcat "\n收口: " (at-hotel:room-finish-value rec "trim")))
    )
  )
  rec
)

(defun at-hotel:demo (/ pt res)
  "交互命令：插入一间标准大床房示例（边界 + 饰面 + FF&E）。"
  "示例结果 alist 或 nil"
  "(at-hotel:demo)"
  (setq pt (getpoint "\n指定示例房间左下角: "))
  (if pt
    (progn
      (command "_.UNDO" "Begin")
      (setq res (at-hotel:ai-demo pt))
      (command "_.UNDO" "End")
      (if res
        (progn
          (princ (strcat "\nat-hotel: 已创建示例房间 "
                         (at-hotel:record-get (cdr (assoc "ROOM" res)) "NO")))
        )
      )
      res
    )
  )
)

(princ "\n;; at-hotel room 已加载。\n")
(princ)
