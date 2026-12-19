;;; ============================================================
;;; at-hotel/ffe.lsp — 酒店 FF&E 目录、示例块、布置与清单
;;; FF&E 通过带 XDATA 的 INSERT 记录房间/编号/名称/类别/规格。
;;; ============================================================

(if (null at-hotel:*ffe-custom*) (setq at-hotel:*ffe-custom* nil))

(defun at-hotel:ffe-item (code name cat spec w h)
  "构造一个 FF&E 目录项（字符串键 alist）。"
  "alist"
  "(at-hotel:ffe-item \"BED-K\" \"双人床\" \"活动家具\" \"1800x2000\" 1800 2000)"
  (list
    (cons "CODE" code)
    (cons "NAME" name)
    (cons "CAT" cat)
    (cons "SPEC" spec)
    (cons "W" w)
    (cons "H" h)
  )
)

(defun at-hotel:ffe-catalog-builtin ()
  "返回内置酒店 FF&E 示例目录。"
  "目录项 alist 表"
  "(at-hotel:ffe-catalog-builtin)"
  (list
    (at-hotel:ffe-item "BED-K" "双人床" "活动家具" "1800x2000" 1800 2000)
    (at-hotel:ffe-item "BED-T" "单人床" "活动家具" "1200x2000" 1200 2000)
    (at-hotel:ffe-item "NIGHT" "床头柜" "活动家具" "500x450" 500 450)
    (at-hotel:ffe-item "WARDROBE" "衣柜" "固定家具" "2000x600" 2000 600)
    (at-hotel:ffe-item "DESK" "书桌" "固定家具" "1200x600" 1200 600)
    (at-hotel:ffe-item "TV" "电视/背景墙" "固定家具" "1400x120" 1400 120)
    (at-hotel:ffe-item "MINIBAR" "迷你吧" "固定家具" "900x550" 900 550)
    (at-hotel:ffe-item "SOFA" "沙发" "活动家具" "1600x800" 1600 800)
    (at-hotel:ffe-item "TABLE" "茶几" "活动家具" "800x800" 800 800)
    (at-hotel:ffe-item "CHAIR" "座椅" "活动家具" "500x500" 500 500)
    (at-hotel:ffe-item "VANITY" "洗手台" "洁具" "1200x550" 1200 550)
    (at-hotel:ffe-item "TOILET" "坐便器" "洁具" "400x700" 400 700)
    (at-hotel:ffe-item "SHOWER" "淋浴房" "洁具" "900x900" 900 900)
    (at-hotel:ffe-item "CURTAIN" "窗帘" "软装" "2000x120" 2000 120)
  )
)

(defun at-hotel:ffe-catalog ()
  "返回 FF&E 目录：自定义目录 + 内置示例目录（自定义同编号优先）。"
  "目录项 alist 表"
  "(at-hotel:ffe-catalog)"
  (append (reverse at-hotel:*ffe-custom*) (at-hotel:ffe-catalog-builtin))
)

(defun at-hotel:ai-ffe-catalog ()
  "返回 FF&E 目录（含自定义加载目录），无交互入口。"
  "目录项 alist 表"
  "(at-hotel:ai-ffe-catalog)"
  (at-hotel:ffe-catalog)
)

(defun at-hotel:ai-ffe-custom-catalog ()
  "返回当前会话已加载的自定义 FF&E 目录项。"
  "目录项 alist 表"
  "(at-hotel:ai-ffe-custom-catalog)"
  (reverse at-hotel:*ffe-custom*)
)

(defun at-hotel:ai-ffe-catalog-reset ()
  "清空当前会话加载的自定义 FF&E 目录，返回 T。"
  "T"
  "(at-hotel:ai-ffe-catalog-reset)"
  (setq at-hotel:*ffe-custom* nil)
  T
)

(defun at-hotel:ai-ffe-catalog-path (/ r)
  "读取当前图形中保存的自定义 FF&E 目录 CSV 路径；没有返回空串。"
  "字符串"
  "(at-hotel:ai-ffe-catalog-path)"
  (setq r (vl-catch-all-apply 'vlax-ldata-get
            (list "AT_HOTEL" "FFE_CATALOG_FILE")))
  (if (or (null r) (vl-catch-all-error-p r)) "" (at-hotel:str r))
)

(defun at-hotel:ai-ffe-catalog-save-path (file / s r)
  "把自定义 FF&E 目录 CSV 路径保存到当前图形字典，返回路径。"
  "字符串或 nil"
  "(at-hotel:ai-ffe-catalog-save-path \"d:/hotel-ffe.csv\")"
  (setq s (at-hotel:trim (at-hotel:str file)))
  (if (= s "")
    (progn (princ "\nat-hotel: 目录路径为空。") nil)
    (progn
      (setq r (vl-catch-all-apply 'vlax-ldata-put
                (list "AT_HOTEL" "FFE_CATALOG_FILE" s)))
      (if (or (null r) (vl-catch-all-error-p r))
        (progn (princ "\nat-hotel: 保存目录路径失败。") nil)
        s)
    )
  )
)

(defun at-hotel:ai-ffe-catalog-autoload (/ path items)
  "按当前图形保存的路径重新加载自定义 FF&E 目录，返回目录项表；无路径/失败 nil。"
  "目录项 alist 表或 nil"
  "(at-hotel:ai-ffe-catalog-autoload)"
  (setq path (at-hotel:ai-ffe-catalog-path))
  (cond
    ((= path "")
      (princ "\nat-hotel: 当前图形没有保存自定义 FF&E 目录路径。") nil)
    ((null (findfile path))
      (princ (strcat "\nat-hotel: 目录文件不存在: " path)) nil)
    (t
      (setq items (at-hotel:ai-ffe-catalog-load path))
      (if items (princ (strcat "\nat-hotel: 已重载 " (itoa (length items)) " 条 FF&E 目录。")))
      items
    )
  )
)

(defun at-hotel:ai-ffe-catalog-load (file / fp line parts code name cat spec w h blk
                                      item out rows n)
  "从 CSV 加载自定义 FF&E 目录，返回本次加载的目录项表；失败 nil。
  CSV 表头（可选）: CODE,NAME,CAT,SPEC,W,H,BLOCK
  示例: (at-hotel:ai-ffe-catalog-load \"d:/hotel-ffe.csv\")"
  "目录项 alist 表或 nil"
  "(at-hotel:ai-ffe-catalog-load \"d:/hotel-ffe.csv\")"
  (if (or (null file) (= (at-hotel:str file) ""))
    (progn (princ "\nat-hotel: 缺少 FF&E 目录 CSV 路径。") nil)
    (progn
      (setq fp (at-hotel:open-read-utf8 file))
      (if (null fp)
        (progn (princ (strcat "\nat-hotel: 无法读取 " file)) nil)
        (progn
          (setq out nil n 0)
          (while (setq line (read-line fp))
            (setq line (at-hotel:trim line))
            (if (/= line "")
              (progn
                (setq parts (at-hotel:csv-split line ","))
                (if (and (>= (length parts) 7)
                         (/= (strcase (at-hotel:trim (nth 0 parts))) "CODE"))
                  (progn
                    (setq code (at-hotel:trim (nth 0 parts))
                          name (at-hotel:trim (nth 1 parts))
                          cat (at-hotel:trim (nth 2 parts))
                          spec (at-hotel:trim (nth 3 parts))
                          w (atof (at-hotel:trim (nth 4 parts)))
                          h (atof (at-hotel:trim (nth 5 parts)))
                          blk (at-hotel:trim (nth 6 parts)))
                    (if (and (/= code "") (/= blk ""))
                      (progn
                        (setq item
                          (list
                            (cons "CODE" code)
                            (cons "NAME" name)
                            (cons "CAT" cat)
                            (cons "SPEC" spec)
                            (cons "W" w)
                            (cons "H" h)
                            (cons "BLOCK" blk)))
                        ;; 同编号后加载覆盖先加载
                        (setq at-hotel:*ffe-custom*
                          (cons item
                            (vl-remove-if
                              (function
                                (lambda (x)
                                  (= (strcase (at-hotel:str (at-hotel:record-get x "CODE")))
                                     (strcase code))))
                              at-hotel:*ffe-custom*)))
                        (setq out (append out (list item)) n (1+ n)))
                    )
                  )
                )
              )
            )
          )
          (close fp)
          (at-hotel:ai-ffe-catalog-save-path file)
          (princ (strcat "\nat-hotel: 已加载 " (itoa n) " 条自定义 FF&E 目录。"))
          out
        )
      )
    )
  )
)

(defun at-hotel:ffe-catalog-get (code / want hit item)
  "按 FF&E 编号查目录项（不区分大小写）；找不到返回 nil。"
  "alist 或 nil"
  "(at-hotel:ffe-catalog-get \"BED-K\")"
  (setq want (strcase (at-hotel:trim (at-hotel:str code))) hit nil)
  (foreach item (at-hotel:ffe-catalog)
    (if (and (not hit)
             (= (strcase (at-hotel:str (at-hotel:record-get item "CODE"))) want))
      (setq hit item)
    )
  )
  hit
)

;; ============================================================
;; 示例块：用基础图元生成占位符号，方便演示；正式项目可替换同名块
;; ============================================================

(defun at-hotel:raw-line (p1 p2)
  "在当前块定义中写入一条位于 0 图层的直线。"
  "ename 或 nil"
  "(at-hotel:raw-line '(0 0) '(100 0))"
  (entmakex
    (list
      '(0 . "LINE")
      '(8 . "0")
      (cons 10 (list (car p1) (cadr p1) 0.0))
      (cons 11 (list (car p2) (cadr p2) 0.0))
    )
  )
)

(defun at-hotel:raw-rect (x y w h)
  "在当前块定义中写入矩形轮廓（4 条直线）。"
  "图元名表"
  "(at-hotel:raw-rect 0 0 100 200)"
  (list
    (at-hotel:raw-line (list x y) (list (+ x w) y))
    (at-hotel:raw-line (list (+ x w) y) (list (+ x w) (+ y h)))
    (at-hotel:raw-line (list (+ x w) (+ y h)) (list x (+ y h)))
    (at-hotel:raw-line (list x (+ y h)) (list x y))
  )
)

(defun at-hotel:raw-circle (x y r)
  "在当前块定义中写入圆。"
  "ename 或 nil"
  "(at-hotel:raw-circle 100 100 50)"
  (entmakex
    (list
      '(0 . "CIRCLE")
      '(8 . "0")
      (cons 10 (list x y 0.0))
      (cons 40 r)
    )
  )
)

(defun at-hotel:raw-text (s x y h)
  "在当前块定义中写入文本。"
  "ename 或 nil"
  "(at-hotel:raw-text \"BED\" 100 100 80)"
  (entmakex
    (list
      '(0 . "TEXT")
      '(8 . "0")
      (cons 10 (list x y 0.0))
      (cons 40 h)
      (cons 1 s)
      (cons 7 (getvar "TEXTSTYLE"))
    )
  )
)

(defun at-hotel:draw-ffe-shape (code w h / pad th tw tx ty)
  "在块定义中绘制 FF&E 示例符号。"
  "nil"
  "(at-hotel:draw-ffe-shape \"BED-K\" 1800 2000)"
  (at-hotel:raw-rect 0 0 w h)
  (setq pad (max 60.0 (* (min w h) 0.06)))
  (if (> w (* 2 pad)) (at-hotel:raw-rect pad pad (- w (* 2 pad)) (- h (* 2 pad))))
  (cond
    ((vl-string-search "BED" code)
      (if (>= w 1500)
        (progn
          (at-hotel:raw-rect 120 (- h 420) (- (/ w 2.0) 160) 320)
          (at-hotel:raw-rect (+ (/ w 2.0) 40) (- h 420) (- (/ w 2.0) 160) 320))
        (at-hotel:raw-rect (- (/ w 2.0) 360) (- h 420) 720 320)
      )
    )
    ((= code "WARDROBE")
      (at-hotel:raw-line (list (/ w 2.0) 0) (list (/ w 2.0) h))
    )
    ((= code "TOILET")
      (at-hotel:raw-circle (/ w 2.0) (- h 220) (max 60.0 (* w 0.3)))
    )
    ((= code "SHOWER")
      (at-hotel:raw-line (list 0 0) (list w h))
      (at-hotel:raw-line (list w 0) (list 0 h))
    )
    ((= code "TV")
      (at-hotel:raw-rect 0 (- h 35) w 35)
    )
    ((= code "DESK")
      (at-hotel:raw-line (list 0 (- h 100)) (list w (- h 100)))
    )
    ((= code "VANITY")
      (at-hotel:raw-circle (/ w 2.0) (/ h 2.0) (max 60.0 (* (min w h) 0.25)))
    )
  )
  (setq th (max 80.0 (min 120.0 (* (min w h) 0.12)))
        tw (* (strlen code) th 0.62)
        tx (max 30.0 (- (/ w 2.0) (/ tw 2.0)))
        ty (max 30.0 (- (/ h 2.0) (/ th 2.0))))
  (at-hotel:raw-text code tx ty th)
  nil
)

(defun at-hotel:ensure-ffe-block (code / item bname w h)
  "确保内置 FF&E 示例块存在，返回块名；未找到目录项返回 nil。"
  "字符串或 nil"
  "(at-hotel:ensure-ffe-block \"BED-K\")"
  (setq item (at-hotel:ffe-catalog-get code))
  (if (null item)
    nil
    (progn
      (setq bname (strcat "AH-" (at-hotel:str (at-hotel:record-get item "CODE")))
            w (at-hotel:record-get item "W")
            h (at-hotel:record-get item "H"))
      (if (not (tblsearch "BLOCK" bname))
        (progn
          (entmake (list '(0 . "BLOCK")
                         (cons 2 bname)
                         '(70 . 0)
                         '(10 0.0 0.0 0.0)))
          (at-hotel:draw-ffe-shape (at-hotel:str (at-hotel:record-get item "CODE")) w h)
          (entmake '((0 . "ENDBLK")))
        )
      )
      (if (tblsearch "BLOCK" bname) bname nil)
    )
  )
)

(defun at-hotel:ai-ffe-place (room-no code pt rot / )
  "在房间中放置一个 FF&E 块，返回 INSERT 图元名；失败 nil。
  room-no: 房号；code: 目录编号，如 \"BED-K\"；pt: 插入点；
  rot: 旋转角（弧度，缺省 0）。
  示例: (at-hotel:ai-ffe-place \"L1-101\" \"BED-K\" '(1000 3000) 0)"
  "ename 或 nil"
  "(at-hotel:ai-ffe-place \"L1-101\" \"BED-K\" '(1000 3000) 0)"
  (at-hotel:ffe-place-impl room-no code pt rot nil)
)

(defun at-hotel:ai-ffe-place-block (room-no code pt rot blk)
  "在房间中放置 FF&E，可指定已存在的自定义块名 blk；返回 INSERT 图元名。"
  "ename 或 nil"
  "(at-hotel:ai-ffe-place-block \"L1-101\" \"BED-K\" '(1000 3000) 0 \"MY-BED\")"
  (at-hotel:ffe-place-impl room-no code pt rot blk)
)

(defun at-hotel:ffe-place-impl (room-no code pt rot blk /
                               rec item layer bname ent vals custom-blk)
  "FF&E 放置内部实现；优先使用传入块名，其次目录 BLOCK，否则内置示例块。"
  "ename 或 nil"
  "(at-hotel:ffe-place-impl \"L1-101\" \"BED-K\" '(1000 3000) 0 nil)"
  (setq rec (at-hotel:room-find room-no)
        item (at-hotel:ffe-catalog-get code))
  (cond
    ((null rec)
      (princ (strcat "\nat-hotel: 找不到房间: " (at-hotel:str room-no))) nil)
    ((null item)
      (princ (strcat "\nat-hotel: 未找到 FF&E 编号: " (at-hotel:str code))) nil)
    ((or (null pt) (not (numberp (car pt))) (not (numberp (cadr pt))))
      (princ "\nat-hotel: 缺少有效的插入点。") nil)
    (t
      (setq layer (at-hotel:ensure-layer "AT-HOTEL-FFE" 3)
            custom-blk (at-hotel:record-get item "BLOCK"))
      (setq bname
        (cond
          ((and (stringp blk) (/= blk "") (tblsearch "BLOCK" blk)) blk)
          ((and (stringp custom-blk) (/= custom-blk "")
                (tblsearch "BLOCK" custom-blk)) custom-blk)
          ((and (stringp custom-blk) (/= custom-blk "")) nil)
          (t (at-hotel:ensure-ffe-block (at-hotel:record-get item "CODE")))))
      (if (null bname)
        (progn (princ (strcat "\nat-hotel: 无法使用 FF&E 图块: "
                              (at-hotel:str custom-blk))) nil)
        (progn
          (setq ent
            (entmakex
              (list
                '(0 . "INSERT")
                (cons 8 layer)
                (cons 2 bname)
                (cons 10 (list (car pt) (cadr pt) 0.0))
                '(41 . 1.0)
                '(42 . 1.0)
                '(43 . 1.0)
                (cons 50 (if (numberp rot) rot 0.0))
              )))
          (if (null ent)
            (progn (princ "\nat-hotel: 创建 FF&E 图块失败。") nil)
            (progn
              (setq vals
                (list
                  (strcat "ROOM=" (at-hotel:str (at-hotel:record-get rec "NO")))
                  (strcat "CODE=" (at-hotel:str (at-hotel:record-get item "CODE")))
                  (strcat "NAME=" (at-hotel:str (at-hotel:record-get item "NAME")))
                  (strcat "CAT=" (at-hotel:str (at-hotel:record-get item "CAT")))
                  (strcat "SPEC=" (at-hotel:str (at-hotel:record-get item "SPEC")))))
              (at-hotel:xd-set ent "AT_HOTEL_FFE" vals)
              ent
            )
          )
        )
      )
    )
  )
)

(defun at-hotel:ffe-copy-insert (ent new-room new-pt new-rot /
                                 ed layer bname sx sy sz new-ent vals)
  "复制一个 FF&E INSERT 到 new-pt/new-rot，并改写 ROOM；返回新图元或 nil。"
  "ename 或 nil"
  "(at-hotel:ffe-copy-insert ent \"L1-102\" '(100 200 0.0) 0.0)"
  (setq ed (entget ent))
  (if (null ed)
    nil
    (progn
      (setq layer (if (assoc 8 ed) (cdr (assoc 8 ed)) "AT-HOTEL-FFE")
            bname (cdr (assoc 2 ed))
            sx (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
            sy (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
            sz (if (assoc 43 ed) (cdr (assoc 43 ed)) 1.0))
      (if (null bname)
        nil
        (progn
          (setq new-ent
            (entmakex
              (list
                '(0 . "INSERT")
                (cons 8 layer)
                (cons 2 bname)
                (cons 10 new-pt)
                (cons 41 sx)
                (cons 42 sy)
                (cons 43 sz)
                (cons 50 (if (numberp new-rot) new-rot 0.0)))))
          (if (null new-ent)
            nil
            (progn
              (setq vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
              (if vals
                (progn
                  (setq vals (at-hotel:kv-put vals "ROOM" new-room))
                  (at-hotel:xd-set new-ent "AT_HOTEL_FFE" vals)))
              new-ent)))
      )
    )
  )
)

(defun at-hotel:ffe-copy-translate (src-room new-room dx dy /
                                    want ss i ent vals pt rot new-pt out)
  "把 src-room 的 FF&E 全部平移 (dx,dy) 复制到 new-room，返回复制数量。"
  "整数"
  "(at-hotel:ffe-copy-translate \"L1-101\" \"L1-102\" 4500 0)"
  (setq want (strcase (at-hotel:trim (at-hotel:str src-room))) out 0)
  (if (/= want "")
    (progn
      (setq ss (ssget "X" '((0 . "INSERT"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
            (if (and vals
                     (= (strcase (at-hotel:kv-get vals "ROOM")) want))
              (progn
                (setq pt (cdr (assoc 10 (entget ent)))
                      rot (if (assoc 50 (entget ent))
                              (cdr (assoc 50 (entget ent))) 0.0)
                      new-pt (list (+ (car pt) dx) (+ (cadr pt) dy) 0.0))
                (if (at-hotel:ffe-copy-insert ent new-room new-pt rot)
                  (setq out (1+ out)))
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  out
)

(defun at-hotel:ffe-copy-mirror (src-room new-room p1 p2 /
                                 want ss i ent vals ed pt rot ang
                                 np nrot out)
  "把 src-room 的 FF&E 关于直线 p1→p2 镜像复制到 new-room，返回复制数量。"
  "整数"
  "(at-hotel:ffe-copy-mirror \"L1-101\" \"L1-102\" '(0 0) '(0 10000))"
  (setq want (strcase (at-hotel:trim (at-hotel:str src-room))) out 0)
  (if (and (/= want "") p1 p2)
    (progn
      (setq ang (angle p1 p2))
      (setq ss (ssget "X" '((0 . "INSERT"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
            (if (and vals
                     (= (strcase (at-hotel:kv-get vals "ROOM")) want))
              (progn
                (setq ed (entget ent)
                      pt (cdr (assoc 10 ed))
                      rot (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)
                      np (at-hotel:point-reflect pt p1 p2)
                      nrot (- (* 2.0 ang) rot))
                (if (at-hotel:ffe-copy-insert ent new-room
                                              (list (car np) (cadr np) 0.0) nrot)
                  (setq out (1+ out)))
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  out
)

(defun at-hotel:ai-ffe-clear (room-no / want ss i ent vals out)
  "删除指定房间的全部 FF&E 图块，返回删除数量。"
  "整数"
  "(at-hotel:ai-ffe-clear \"L1-101\")"
  (setq want (strcase (at-hotel:trim (at-hotel:str room-no))) out 0)
  (if (/= want "")
    (progn
      (setq ss (ssget "X" '((0 . "INSERT"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
            (if (and vals
                     (= (strcase (at-hotel:kv-get vals "ROOM")) want))
              (progn (entdel ent) (setq out (1+ out)))
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  out
)

(defun at-hotel:ffe-upsert (rows floor room code name cat spec /
                           out hit row)
  "把一条 FF&E 记录合并进汇总行表（按房号+编号累加数量）。"
  "二维表"
  "(at-hotel:ffe-upsert rows floor room code name cat spec)"
  (setq out nil hit nil)
  (foreach row rows
    (if (and (not hit)
             (= (at-hotel:str (nth 1 row)) (at-hotel:str room))
             (= (strcase (at-hotel:str (nth 2 row)))
                (strcase (at-hotel:str code))))
      (progn
        (setq out (cons (list (nth 0 row) (nth 1 row) (nth 2 row)
                              (nth 3 row) (nth 4 row) (nth 5 row)
                              (1+ (nth 6 row))) out)
              hit T)
      )
      (setq out (cons row out))
    )
  )
  (if hit
    (reverse out)
    (append rows (list (list floor room code name cat spec 1)))
  )
)

(defun at-hotel:ffe-schedule-rows (/ ss i ent vals rec floor rows room code name cat spec)
  "扫描当前图形全部 FF&E，返回按房间汇总的明细行表。"
  "二维表"
  "(at-hotel:ffe-schedule-rows)"
  (setq rows nil)
  (setq ss (ssget "X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              vals (at-hotel:xd-get ent "AT_HOTEL_FFE"))
        (if vals
          (progn
            (setq room (at-hotel:kv-get vals "ROOM")
                  code (at-hotel:kv-get vals "CODE")
                  name (at-hotel:kv-get vals "NAME")
                  cat (at-hotel:kv-get vals "CAT")
                  spec (at-hotel:kv-get vals "SPEC"))
            (if (and (/= room "") (/= code ""))
              (progn
                (setq rec (at-hotel:room-find room))
                (setq floor (if rec (at-hotel:record-get rec "FLOOR") ""))
                (setq rows (at-hotel:ffe-upsert rows floor room code name cat spec))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  rows
)

(defun at-hotel:ai-ffe-schedule (file / rows raw)
  "导出 FF&E 清单；返回二维表。file 非空时同时写 UTF-8 CSV。
  示例: (at-hotel:ai-ffe-schedule \"d:/hotel-ffe.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-ffe-schedule \"d:/hotel-ffe.csv\")"
  (setq raw (at-hotel:ffe-schedule-rows)
        rows (list (list "楼层" "房号" "FF&E编号" "名称" "类别" "规格" "数量")))
  (foreach row raw
    (setq rows (append rows (list row)))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

;; ============================================================
;; 交互入口
;; ============================================================

(defun at-hotel:ffe-catalog-autoload (/ items)
  "交互命令：按图形保存的路径重新加载自定义 FF&E 目录。"
  "目录项表或 nil"
  "(at-hotel:ffe-catalog-autoload)"
  (setq items (at-hotel:ai-ffe-catalog-autoload))
  items
)

(defun at-hotel:ffe-catalog-load (/ file items)
  "交互命令：从 CSV 加载自定义 FF&E 目录。"
  "目录项表或 nil"
  "(at-hotel:ffe-catalog-load)"
  (setq file (getfiled "选择 FF&E 目录 CSV" "ffe-catalog" "csv" 0))
  (if file
    (progn
      (setq items (at-hotel:ai-ffe-catalog-load file))
      (if items
        (princ (strcat "\nat-hotel: 已加载 " (itoa (length items)) " 条 FF&E 目录。")))
      items
    )
  )
)

(defun at-hotel:ffe-catalog-show (/ item)
  "交互命令：在命令行列出内置 FF&E 目录。"
  "目录项表"
  "(at-hotel:ffe-catalog-show)"
  (princ "\n--- 酒店 FF&E 示例目录 ---")
  (foreach item (at-hotel:ffe-catalog)
    (princ (strcat "\n" (at-hotel:record-get item "CODE") "  "
                   (at-hotel:record-get item "NAME") "  "
                   (at-hotel:record-get item "CAT") "  "
                   (at-hotel:record-get item "SPEC")))
  )
  (at-hotel:ffe-catalog)
)

(defun at-hotel:ffe-place (/ no code pt rot ent)
  "交互命令：在房间中放置一个 FF&E 图块。"
  "ename 或 nil"
  "(at-hotel:ffe-place)"
  (setq no (getstring T "\n房号: ")
        code (getstring T "\nFF&E 编号 [BED-K/BED-T/WARDROBE/...]: "))
  (if (and (/= no "") (/= code ""))
    (progn
      (setq pt (getpoint "\n插入点: "))
      (setq rot (getangle pt "\n旋转角 <0>: "))
      (if (null rot) (setq rot 0.0))
      (command "_.UNDO" "Begin")
      (setq ent (at-hotel:ai-ffe-place no code pt rot))
      (command "_.UNDO" "End")
      (if ent (princ "\nat-hotel: 已放置 FF&E。"))
      ent
    )
  )
)

(defun at-hotel:ffe-schedule (/ file rows)
  "交互命令：导出 FF&E 清单 CSV。"
  "二维表或 nil"
  "(at-hotel:ffe-schedule)"
  (setq file (getfiled "导出 FF&E 清单" "hotel-ffe-schedule" "csv" 1))
  (setq rows (at-hotel:ai-ffe-schedule file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 条 FF&E 明细。"))
  )
  rows
)

(princ "\n;; at-hotel ffe 已加载。\n")
(princ)
