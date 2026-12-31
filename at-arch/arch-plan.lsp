;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-arch/arch-plan.lsp — 建筑平面施工图组合（CD-P0-4A）
;;
;; 无交互组合入口 at-arch:ai-arch-plan：按参数生成轴网/墙/门窗/房间/楼梯 +
;; 轴号/尺寸链/房间名与面积/门窗编号/指北针/门窗表，所有实体写 AT_ARCH XDATA
;; 来源链接（project/sheet/source）。回读入口 at-arch:ai-arch-plan-facts 返回
;; 核心语义 facts；at-arch:ai-arch-plan-check 计算 recall/precision；
;; at-arch:ai-arch-dim-check 校验跨视图尺寸一致；at-arch:ai-arch-selftest 自测。
;;
;; XDATA 协议 APPID=AT_ARCH（组码 1000 字符串表，字段就地存放）：
;;   GRID|project|sheet|ox|oy|xspacings|yspacings
;;   AXIS|project|sheet|label|direction|coordinate
;;   WALL|project|sheet|id|thickness
;;   ROOM|project|sheet|id|name|code|area|cx|cy|width|height
;;   DOOR|project|sheet|id|code|width|height|x|y|angle
;;   WINDOW|project|sheet|id|code|width|height|x|y|angle
;;   STAIR|project|sheet|id|p1x|p1y|p2x|p2y|treads|width
;;   DIM|project|sheet|key|declared|text
;;   NORTH|project|sheet|angle|x|y
;;   TABLE|project|sheet|kind|key|name|row_count|col_count|hash|headers
;;   TROW|project|sheet|table_key|row_index|cell1|cell2|...
;;   LINK|project|sheet|role|source
;; 所有字段以 | 分隔（字符串中的 | 会被转义为 /）。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null entity:getdxf) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 基础工具 ====================

(defun at-arch:plan-sel-list (sel)
  "把选择集/ename/ename 表统一成 ename 表。"
  "ename 列表 / nil"
  "(at-arch:plan-sel-list (ssget))"
  (cond
    ((null sel) nil)
    ((and p:picksetp (p:picksetp sel)) (pickset:to-list sel))
    ((and p:enamep (p:enamep sel)) (list sel))
    ((listp sel) sel)
    (t nil)))

(defun at-arch:plan-str (v)
  "值转字符串并清理 XDATA 分隔符 |（nil -> 空串）。"
  "字符串"
  "(at-arch:plan-str 12)"
  (cond
    ((null v) "")
    ((stringp v) (vl-string-translate "|" "/" v))
    ((numberp v)
     (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    (t (vl-string-translate "|" "/" (vl-princ-to-string v)))))

(defun at-arch:plan-num (v default / n)
  "解析数值，非法返回 default。"
  "实数"
  "(at-arch:plan-num \"1.5\" 0.0)"
  (setq n (cond ((numberp v) (float v))
                ((and (stringp v) (/= (vl-string-trim " " v) ""))
                 (atof v))
                (t nil)))
  (if (numberp n) n default))

(defun at-arch:plan-split (s sep / p out)
  "按 sep 切分字符串，返回字符串表。"
  "字符串表"
  "(at-arch:plan-split \"a|b\" \"|\")"
  (if (not (stringp s))
      nil
      (progn
        (setq out nil)
        (while (setq p (vl-string-search sep s))
          (setq out (cons (substr s 1 p) out)
                s (substr s (+ p (strlen sep) 1))))
        (reverse (cons s out)))))

(defun at-arch:plan-opt (alist key default / hit)
  "读取字符串键 alist 字段，缺失返回 default。"
  "任意"
  "(at-arch:plan-opt spec \"grid\" nil)"
  (setq hit (assoc key alist))
  (if hit (cdr hit) default))

(defun at-arch:plan-flat (lst / out item)
  "递归展开 ename 嵌套列表，保持顺序。"
  "ename 表"
  "(at-arch:plan-flat (list e (list e2 e3)))"
  (setq out nil)
  (foreach item lst
    (cond
      ((null item) nil)
      ((listp item) (setq out (append out (at-arch:plan-flat item))))
      (t (setq out (append out (list item))))))
  out)

(defun at-arch:plan-join-nums (lst / out s first)
  "数值表转逗号分隔字符串。"
  "字符串"
  "(at-arch:plan-join-nums '(3600 3600))"
  (setq out "" first t)
  (foreach v lst
    (setq s (rtos (float v) 2 3))
    (if first
        (setq out s first nil)
        (setq out (strcat out "," s))))
  out)

(defun at-arch:plan-num-list (s / out item)
  "逗号分隔字符串转数值表。"
  "数值表"
  "(at-arch:plan-num-list \"3600,3600\")"
  (setq out nil)
  (foreach item (at-arch:plan-split s ",")
    (if (/= (vl-string-trim " " item) "")
        (setq out (cons (atof item) out))))
  (reverse out))

(defun at-arch:plan-regapp (/ r)
  "确保 AT_ARCH XDATA 应用名已注册。"
  "T / nil"
  "(at-arch:plan-regapp)"
  (if (null (tblsearch "APPID" "AT_ARCH"))
      (setq r (vl-catch-all-apply 'regapp (list "AT_ARCH"))))
  (if (tblsearch "APPID" "AT_ARCH") t nil))

(defun at-arch:plan-put-xdata (en vals / ed xd data appdata keep)
  "把字符串表 vals 写入图元 en 的 AT_ARCH XDATA；成功返回 en。"
  "ename / nil"
  "(at-arch:plan-put-xdata e '(\"LINK\" \"P\" \"S\" \"wall\" \"source\"))"
  (if (and en (entget en) (at-arch:plan-regapp))
      (progn
        (setq data nil)
        (foreach v vals
          (setq data (cons (cons 1000 (at-arch:plan-str v)) data)))
        (setq ed (entget en '("*"))
              keep (cdr (assoc -3 ed))
              keep (vl-remove-if
                    '(lambda (p) (= (strcase (car p)) "AT_ARCH"))
                    keep)
              keep (append keep (list (cons "AT_ARCH" (reverse data))))
              xd (cons -3 keep))
        (setq ed (vl-remove-if
                  '(lambda (p) (= -3 (car p)))
                  ed))
        (if (entmod (append ed (list xd)))
            (progn (entupd en) en)
            nil))
      nil))

(defun at-arch:plan-get-xdata (en / ed xd rest out)
  "读取图元 en 的 AT_ARCH XDATA，返回字符串表或 nil。"
  "字符串表 / nil"
  "(at-arch:plan-get-xdata e)"
  (if (and en (entget en))
      (progn
        (setq ed (vl-catch-all-apply 'entget (list en '("AT_ARCH"))))
        (if (vl-catch-all-error-p ed) (setq ed nil))
        (if ed
            (progn
              (setq xd (cdr (assoc -3 ed)))
              (if xd (setq rest (cdr (assoc "AT_ARCH" xd))))
              (foreach g rest
                (if (= 1000 (car g))
                    (setq out (cons (cdr g) out))))))
        (if out (reverse out) nil))))

(defun at-arch:plan-ensure-layer (name color / r)
  "确保图层存在并返回图层名。"
  "字符串"
  "(at-arch:plan-ensure-layer \"ROOM\" 3)"
  (setq name (if (and (stringp name) (/= name "")) name "0"))
  (if (null layer:make) (vl-catch-all-apply 'require (list 'layer:*)))
  (if (not (tblsearch "LAYER" name))
      (setq r (vl-catch-all-apply 'layer:make
                                  (list name (if (numberp color) color 7) nil nil))))
  name)

(defun at-arch:plan-source (project sheet role id)
  "构造实体来源链接字符串：project|sheet|role|id。"
  "字符串"
  "(at-arch:plan-source \"P1\" \"A-101\" \"wall\" \"W1\")"
  (strcat (at-arch:plan-str project) "|" (at-arch:plan-str sheet) "|"
          (at-arch:plan-str role) "|" (at-arch:plan-str id)))

(defun at-arch:plan-attach (ents record / out e)
  "给每个实体写入 AT_ARCH 记录（record 为字符串表），返回实体表。"
  "ename 表"
  "(at-arch:plan-attach ents '(\"LINK\" \"P\" \"S\" \"wall\" \"W1\"))"
  (foreach e ents
    (if (and e (entget e))
        (progn
          (at-arch:plan-put-xdata e record)
          (setq out (cons e out)))))
  (reverse out))

(defun at-arch:plan-unique (lst / out item)
  "列表去重（保留首次出现顺序）。"
  "列表"
  "(at-arch:plan-unique '(1 2 1))"
  (setq out nil)
  (foreach item lst
    (if (not (member item out)) (setq out (append out (list item)))))
  out)

(defun at-arch:plan-since (last0 / e res)
  "收集 last0 之后新建的实体（last0 为 nil 时从首个实体开始）。"
  "ename 表"
  "(at-arch:plan-since (entlast))"
  (setq res nil)
  (setq e (if last0 (entnext last0) (entnext)))
  (while e
    (setq res (cons e res)
          e (entnext e)))
  (reverse res))

;; ==================== 纯逻辑：门窗表与尺寸链 ====================

(defun at-arch:plan-dw-stats (doors windows / stats rows idx item code w h hit)
  "从门窗参数表统计门窗表数据，返回 ((编号 宽 高 数量) ...)。"
  "二维表"
  "(at-arch:plan-dw-stats doors windows)"
  (setq stats nil)
  (setq idx 0)
  (foreach item (append doors windows)
    (setq code (at-arch:plan-opt item "code"
                 (if (< idx (length doors))
                     (strcat "M" (itoa (1+ idx)))
                     (strcat "C" (itoa (1+ idx)))))
          w (at-arch:plan-opt item "width" nil)
          h (at-arch:plan-opt item "height" nil))
    (if (null w)
        (progn
          (if (at-arch:plan-opt item "p1" nil)
              (setq w (distance (at-arch:plan-opt item "p1" '(0 0))
                                (at-arch:plan-opt item "p2" '(0 0))))
              (setq w 0.0))))
    (if (null h)
        (progn
          (setq hit (if (at-arch:parse-win-code code)
                        (cadr (at-arch:parse-win-code code))
                        nil))
          (setq h (if hit hit (if (< idx (length doors)) 2100.0 1500.0)))))
    (setq hit nil)
    (foreach r stats
      (if (and (null hit) (= (strcase (car r)) (strcase code)))
          (setq hit r)))
    (if hit
        (setq stats (subst (list (car hit) (nth 1 hit) (nth 2 hit)
                                 (1+ (nth 3 hit)))
                           hit stats))
        (setq stats (cons (list (strcase code) w h 1) stats)))
    (setq idx (1+ idx)))
  (setq rows (vl-sort stats
                      '(lambda (a b) (< (car a) (car b)))))
  (mapcar '(lambda (r)
             (list (car r) (at-arch:plan-str (nth 1 r))
                   (at-arch:plan-str (nth 2 r)) (itoa (nth 3 r))))
          rows))

(defun at-arch:plan-dim-chain (dims spacings / out item key sumx sumy totalx totaly
                               prefix)
  "内部：尺寸链求和（X*/Y* 分段 + 总长/总宽）。"
  "alist"
  "(at-arch:plan-dim-chain nil nil)"
  (setq sumx 0.0 sumy 0.0 totalx nil totaly nil)
  (foreach item dims
    (setq key (at-arch:plan-opt item "key" ""))
    (if (equal key "总长") (setq totalx (at-arch:plan-num (at-arch:plan-opt item "measured" nil) nil)))
    (if (equal key "总宽") (setq totaly (at-arch:plan-num (at-arch:plan-opt item "measured" nil) nil)))
    (if (and (> (strlen key) 0) (= (substr key 1 1) "X")
             (/= (strcase key) "X"))
        (setq sumx (+ sumx (at-arch:plan-num (at-arch:plan-opt item "measured" 0.0) 0.0))))
    (if (and (> (strlen key) 0) (= (substr key 1 1) "Y")
             (/= (strcase key) "Y"))
        (setq sumy (+ sumy (at-arch:plan-num (at-arch:plan-opt item "measured" 0.0) 0.0)))))
  (list (cons "sum-x" sumx) (cons "total-x" totalx)
        (cons "sum-y" sumy) (cons "total-y" totaly)
        (cons "spacing-x" (apply '+ (if spacings (mapcar '(lambda (v) (float v)) spacings) '(0.0))))
        (cons "spacing-y" 0.0)))

(defun at-arch:plan-dim-consistent (dims spacings / chain ok mism sx sy tx ty idx)
  "内部：校验尺寸链与轴网间距是否一致，返回 (ok mismatches)。"
  "list"
  "(at-arch:plan-dim-consistent dims '(3600 3600))"
  (setq chain (at-arch:plan-dim-chain dims nil)
        sx (cdr (assoc "spacing-x" chain))
        sy (cdr (assoc "spacing-y" chain))
        idx 0 ok t mism nil)
  (foreach sp spacings
    (if (numberp (car sp)) (setq sx (+ sx (float (car sp))))))
  ;; 由调用方直接传入分段表时以 dims 中 X/Y 分段求和
  (setq sx (cdr (assoc "sum-x" chain))
        sy (cdr (assoc "sum-y" chain))
        tx (cdr (assoc "total-x" chain))
        ty (cdr (assoc "total-y" chain)))
  (if (and tx (> tx 0) (> sx 0) (> (abs (- sx tx)) 0.01))
      (setq ok nil mism (cons (strcat "X链合计 " (rtos sx 2 2) " ≠ 总长 " (rtos tx 2 2)) mism)))
  (if (and ty (> ty 0) (> sy 0) (> (abs (- sy ty)) 0.01))
      (setq ok nil mism (cons (strcat "Y链合计 " (rtos sy 2 2) " ≠ 总宽 " (rtos ty 2 2)) mism)))
  (list ok (reverse mism)))

;; ==================== 绘图组件 ====================

(defun at-arch:plan-dim (p1 p2 ang txtpt key project sheet / dxf e text meas)
  "创建旋转尺寸标注并写 AT_ARCH DIM 记录，返回 ename 或 nil。"
  "ename / nil"
  "(at-arch:plan-dim '(0 0) '(12000 0) 0 '(6000 -1200) \"总长\" \"P\" \"A-101\")"
  (at-arch:plan-ensure-layer "DIM" 3)
  (setq meas (distance p1 p2)
        text (rtos meas 2 0)
        dxf (list '(0 . "DIMENSION")
                   '(100 . "AcDbEntity")
                   (cons 8 "DIM")
                   '(100 . "AcDbDimension")
                   (cons 10 (list (float (car txtpt)) (float (cadr txtpt)) 0.0))
                   '(70 . 32)
                   '(1 . "")
                   '(100 . "AcDbAlignedDimension")
                   (cons 13 (list (float (car p1)) (float (cadr p1)) 0.0))
                   (cons 14 (list (float (car p2)) (float (cadr p2)) 0.0))
                   (cons 50 ang)
                   '(100 . "AcDbRotatedDimension")))
  (setq e (entmakex (vl-remove nil dxf)))
  (if e
      (progn
        (at-arch:plan-put-xdata
         e (list "DIM" project sheet key (at-arch:plan-str meas) text))
        e)
      nil))

(defun at-arch:plan-rect-pts (x y w h)
  "矩形左下角 x,y 与宽高转闭合点表（4 点）。"
  "点表"
  "(at-arch:plan-rect-pts 0 0 6000 4000)"
  (list (list x y) (list (+ x w) y)
        (list (+ x w) (+ y h)) (list x (+ y h))))

(defun at-arch:plan-grid (spec base project sheet / g origin xs ys gx gy
                         ents flat idx i x y label line circle txt)
  "绘制轴网并写 GRID/AXIS XDATA。返回 (实体表 轴网信息)。"
  "list"
  "(at-arch:plan-grid spec '(0 0) \"P\" \"A-101\")"
  (setq g (at-arch:plan-opt spec "grid" nil)
        origin (at-arch:plan-opt g "origin" '(0 0))
        xs (at-arch:plan-opt g "x" nil)
        ys (at-arch:plan-opt g "y" nil)
        gx (+ (float (car base)) (float (car origin)))
        gy (+ (float (cadr base)) (float (cadr origin))))
  (if (and (null xs) (null ys))
      (setq xs (list 6000.0) ys (list 4000.0)))
  (setq ents (at-arch:ai-axis-line (list gx gy) xs ys)
        flat (at-arch:plan-flat ents)
        idx 0)
  (if xs
      (progn
        (setq i 0 x gx)
        (foreach sp (cons 0.0 (mapcar '(lambda (v) (float v)) xs))
          (if (> i 0) (setq x (+ x (float (nth (1- i) xs)))))
          (setq label (at-arch:letter (1+ i))
                line (nth idx flat)
                circle (nth (1+ idx) flat)
                txt (nth (+ 2 idx) flat))
          (foreach e (list line circle txt)
            (if (and e (entget e))
                (at-arch:plan-put-xdata
                 e (list "AXIS" project sheet label "vertical"
                         (at-arch:plan-str x)))))
          (setq idx (+ idx 3) i (1+ i)))))
  (if ys
      (progn
        (setq i 0 y gy)
        (foreach sp (cons 0.0 (mapcar '(lambda (v) (float v)) ys))
          (if (> i 0) (setq y (+ y (float (nth (1- i) ys)))))
          (setq label (itoa (1+ i))
                line (nth idx flat)
                circle (nth (1+ idx) flat)
                txt (nth (+ 2 idx) flat))
          (foreach e (list line circle txt)
            (if (and e (entget e))
                (at-arch:plan-put-xdata
                 e (list "AXIS" project sheet label "horizontal"
                         (at-arch:plan-str y)))))
          (setq idx (+ idx 3) i (1+ i)))))
  ;; GRID 记录写在首个实体上（其 AXIS 仍保留在同轴圆圈/文字上）
  (if (and flat (car flat) (entget (car flat)))
      (at-arch:plan-put-xdata
       (car flat) (list "GRID" project sheet
                        (at-arch:plan-str gx) (at-arch:plan-str gy)
                        (at-arch:plan-join-nums xs)
                        (at-arch:plan-join-nums ys))))
  ;; 兜底：未被识别的实体也写 LINK 来源
  (foreach e flat
    (if (and e (entget e) (null (at-arch:plan-get-xdata e)))
        (at-arch:plan-put-xdata
         e (list "LINK" project sheet "axis"
                 (at-arch:plan-source project sheet "axis" "grid")))))
  (list flat
        (list (cons "origin" (list gx gy))
              (cons "x" (if xs (mapcar '(lambda (v) (float v)) xs) nil))
              (cons "y" (if ys (mapcar '(lambda (v) (float v)) ys) nil))
              (cons "tx" (apply '+ (if xs (mapcar '(lambda (v) (float v)) xs) '(0.0))))
              (cons "ty" (apply '+ (if ys (mapcar '(lambda (v) (float v)) ys) '(0.0)))))))

(defun at-arch:plan-rooms (spec base project sheet / rooms item id name code x y w h
                           area pts cx cy center e txt ents)
  "绘制房间边界、名称与面积文字并写 ROOM XDATA。返回实体表。"
  "ename 表"
  "(at-arch:plan-rooms spec '(0 0) \"P\" \"A-101\")"
  (setq ents nil)
  (at-arch:plan-ensure-layer "ROOM" 3)
  (at-arch:plan-ensure-layer "TEXT" 2)
  (foreach item (at-arch:plan-opt spec "rooms" nil)
    (setq id (at-arch:plan-opt item "id" (strcat "R" (itoa (1+ (length ents)))))
          name (at-arch:plan-opt item "name" (strcat "房间" id))
          code (at-arch:plan-opt item "code" id)
          x (+ (float (car base)) (float (at-arch:plan-opt item "x" 0.0)))
          y (+ (float (cadr base)) (float (at-arch:plan-opt item "y" 0.0)))
          w (float (at-arch:plan-opt item "w" 0.0))
          h (float (at-arch:plan-opt item "h" 0.0))
          pts (at-arch:plan-opt item "pts" nil)
          area (at-arch:plan-opt item "area" nil))
    (if pts
        (progn
          (setq pts (mapcar '(lambda (p)
                               (list (+ (float (car base)) (float (car p)))
                                     (+ (float (cadr base)) (float (cadr p)))))
                            pts))
          (setq cx (/ (apply '+ (mapcar 'car pts)) (float (length pts)))
                cy (/ (apply '+ (mapcar 'cadr pts)) (float (length pts))))
          (if (null area) (setq area 0.0)))
        (progn
          (setq pts (at-arch:plan-rect-pts x y w h)
                cx (+ x (/ w 2.0)) cy (+ y (/ h 2.0)))
          (if (null area) (setq area (/ (* w h) 1000000.0)))))
    (setq e (at-arch:pline pts 1 "ROOM")
          center (list cx cy 0.0)
          txt (at-arch:text (at-arch:plan-str name)
                            (list cx (+ cy 200.0) 0.0)
                            (at-arch:ts 300) 0 "M" "TEXT")
          id (at-arch:plan-str id)
          code (at-arch:plan-str code)
          area (if (numberp area) area 0.0))
    (foreach item2 (list e txt)
      (if item2
          (progn
            (at-arch:plan-put-xdata
             item2 (list "ROOM" project sheet id (at-arch:plan-str name) code
                         (at-arch:plan-str area) (at-arch:plan-str cx)
                         (at-arch:plan-str cy) (at-arch:plan-str w)
                         (at-arch:plan-str h)))
            (setq ents (append ents (list item2))))))
    (setq e (at-arch:text (strcat (rtos area 2 2) "㎡")
                          (list cx (- cy 250.0) 0.0)
                          (at-arch:ts 220) 0 "M" "TEXT"))
    (if e
        (progn
          (at-arch:plan-put-xdata
           e (list "ROOM" project sheet id (at-arch:plan-str name) code
                   (at-arch:plan-str area) (at-arch:plan-str cx)
                   (at-arch:plan-str cy) (at-arch:plan-str w)
                   (at-arch:plan-str h)))
          (setq ents (append ents (list e))))))
  ents)

(defun at-arch:plan-openings (spec base project sheet kind / items item idx id code
                              p1 p2 cx cy w h ang side leaves th height
                              dir ents geom txt rec role all)
  "绘制门或窗（kind=\"door\"/\"window\"）并写 DOOR/WINDOW XDATA。"
  "ename 表"
  "(at-arch:plan-openings spec '(0 0) \"P\" \"A-101\" \"door\")"
  (setq items (at-arch:plan-opt spec (if (= kind "door") "doors" "windows") nil)
        all nil idx 0 role kind)
  (foreach item items
    (setq id (at-arch:plan-opt item "id" nil)
          code (at-arch:plan-opt item "code" nil)
          p1 (at-arch:plan-opt item "p1" nil)
          p2 (at-arch:plan-opt item "p2" nil)
          cx (at-arch:plan-opt item "cx" nil)
          cy (at-arch:plan-opt item "cy" nil)
          w (at-arch:plan-opt item "width"
                (if code
                    (if (at-arch:parse-win-code code)
                        (car (at-arch:parse-win-code code))
                        (if (= kind "door") 900.0 1500.0))
                    (if (= kind "door") 900.0 1500.0)))
          ang (at-arch:plan-opt item "angle" 0.0)
          side (at-arch:plan-opt item "side" 1)
          leaves (at-arch:plan-opt item "leaves" (if (= kind "door") 1 1))
          th (at-arch:plan-opt item "th" 240.0)
          height (at-arch:plan-opt item "height" nil)
          idx (1+ idx))
    (if (null id)
        (setq id (strcat (if (= kind "door") "D" "W") (itoa idx))))
    (if (null code)
        (setq code (strcat (if (= kind "door") "M" "C")
                           (at-arch:plan-str (fix w)))))
    (if (null height)
        (progn
          (setq height (if (at-arch:parse-win-code code)
                           (cadr (at-arch:parse-win-code code))
                           (if (= kind "door") 2100.0 1500.0)))))
    (if (and (null p1) (null p2) cx cy)
        (progn
          (setq cx (float cx) cy (float cy)
                dir (list (cos ang) (sin ang))
                p1 (list (- cx (* (car dir) (/ w 2.0)))
                         (- cy (* (cadr dir) (/ w 2.0))))
                p2 (list (+ cx (* (car dir) (/ w 2.0)))
                         (+ cy (* (cadr dir) (/ w 2.0)))))))
    (if (and p1 p2)
        (progn
          (setq p1 (list (+ (float (car base)) (float (car p1)))
                         (+ (float (cadr base)) (float (cadr p1))))
                p2 (list (+ (float (car base)) (float (car p2)))
                         (+ (float (cadr base)) (float (cadr p2))))
                cx (/ (+ (car p1) (car p2)) 2.0)
                cy (/ (+ (cadr p1) (cadr p2)) 2.0)
                w (distance p1 p2)
                ang (angle p1 p2))
          (if (= kind "door")
              (setq geom (at-arch:ai-door p1 p2 th side leaves))
              (setq geom (at-arch:ai-win p1 p2 th)))
          (if geom
              (progn
                ;; 在门窗中心生成编号文字（复用 at-arch:text 标注能力）
                (setq txt (list (at-arch:text code
                                              (list cx cy 0.0)
                                              (at-arch:ts 250) 0 "M"
                                              (at-arch:ensure-layer
                                               (if (= kind "door") "DOOR" "WINDOW")
                                               (if (= kind "door") 4 5)))))
                (setq all (append all geom))
                (foreach g geom
                  (if (and g (entget g))
                      (at-arch:plan-put-xdata
                       g (list (strcase role) project sheet (at-arch:plan-str id)
                               (at-arch:plan-str code) (at-arch:plan-str w)
                               (at-arch:plan-str height) (at-arch:plan-str cx)
                               (at-arch:plan-str cy) (at-arch:plan-str ang)))))
                (foreach g txt
                  (if (and g (entget g))
                      (progn
                        (at-arch:plan-put-xdata
                         g (list (strcase role) project sheet (at-arch:plan-str id)
                                 (at-arch:plan-str code) (at-arch:plan-str w)
                                 (at-arch:plan-str height) (at-arch:plan-str cx)
                                 (at-arch:plan-str cy) (at-arch:plan-str ang)))
                        (setq all (append all (list g))))))
                (setq all (at-arch:plan-unique all)))))))
  all)

(defun at-arch:plan-schedule (spec base project sheet / stats rows model key pt
                              headers matrix e tbl last0 newents record trow idx)
  "生成门窗表并写 TABLE/TROW XDATA。返回 (表格实体表 模型)。"
  "list"
  "(at-arch:plan-schedule spec '(0 0) \"P\" \"A-101\")"
  (setq stats (at-arch:plan-dw-stats
               (at-arch:plan-opt spec "doors" nil)
               (at-arch:plan-opt spec "windows" nil)))
  (if (null stats)
      (list nil nil)
      (progn
        (setq headers (list "编号" "宽" "高" "数量")
              rows stats
              key (strcat (at-arch:plan-str project) "-door-window")
              model (at-arch:table-model-build
                     "door-window" key "门窗表" headers rows
                     (strcat "arch-plan:" (at-arch:plan-str project))
                     (at-arch:plan-str sheet) 1)
              pt (at-arch:plan-opt spec "table-pt" nil))
        (if (null pt) (setq pt (list (+ (float (car base)) 0.0)
                                     (- (float (cadr base)) 3500.0) 0.0)))
        (if (null table:make)
            (vl-catch-all-apply 'require (list 'table:*)))
        (setq tbl nil)
        (if table:make
            (setq tbl (at-arch:table-model-write model pt)))
        (if tbl
            (progn
              (at-arch:plan-put-xdata
               tbl (list "TABLE" project sheet "door-window" key "门窗表"
                         (itoa (length rows)) (itoa (length headers))
                         (at-arch:plan-str (cdr (assoc "hash" model)))
                         (at-arch:table-join headers "~")))
              (list (list tbl) model))
            (progn
              ;; 无 table:make 时降级为既有自绘文字表，仍写可回读 TROW
              (at-arch:plan-ensure-layer "TABLE" 7)
              (setvar "clayer" "TABLE")
              (setq last0 (entlast))
              (at-arch:draw-table pt "门窗表" headers rows)
              (setq newents (at-arch:plan-since last0))
              (if newents
                  (progn
                    (setq record (list "TABLE" project sheet "door-window" key
                                       "门窗表" (itoa (length rows))
                                       (itoa (length headers))
                                       (at-arch:plan-str (cdr (assoc "hash" model)))
                                       (at-arch:table-join headers "~")))
                    (foreach e newents
                      (at-arch:plan-put-xdata e record))
                    (setq idx 0)
                    (foreach row rows
                      (setq trow (append (list "TROW" project sheet key
                                               (itoa idx))
                                         (mapcar '(lambda (c)
                                                    (at-arch:plan-str c)) row)))
                      (if (nth idx newents)
                          (at-arch:plan-put-xdata (nth idx newents) trow)
                          (at-arch:plan-put-xdata (car newents) trow))
                      (setq idx (1+ idx))))
                  (setq newents nil))
              (list newents model))))))

(defun at-arch:plan-table-fallback-row (ent / xd vals typ)
  "内部：读取单个实体上的 TROW 记录列表。"
  "字符串表列表"
  "(at-arch:plan-table-fallback-row e)"
  (setq xd (at-arch:plan-get-xdata ent))
  (if (and xd (= (car xd) "TROW")) (list xd) nil))

(defun at-arch:plan-north (spec base grid project sheet / pt ents record)
  "绘制指北针并写 NORTH XDATA。返回实体表。"
  "ename 表"
  "(at-arch:plan-north spec '(0 0) nil \"P\" \"A-101\")"
  (setq pt (at-arch:plan-opt spec "north-pt" nil))
  (if (null pt)
      (setq pt (list (+ (float (car base))
                        (float (at-arch:plan-opt grid "tx" 0.0)) 2500.0)
                     (+ (float (cadr base))
                        (float (at-arch:plan-opt grid "ty" 0.0)) 2500.0)
                     0.0)))
  (setq ents (at-arch:ai-north pt)
        record (list "NORTH" project sheet "0" (at-arch:plan-str (car pt))
                     (at-arch:plan-str (cadr pt))))
  (if ents
      (progn
        (foreach e ents
          (if (and e (entget e)) (at-arch:plan-put-xdata e record)))
        ents)
      nil))

(defun at-arch:plan-walls (spec base grid project sheet / items item idx id pts th
                           ents origin x y w h)
  "绘制墙体并写 WALL XDATA。未提供 walls 时按轴网外包生成矩形外墙。"
  "ename 表"
  "(at-arch:plan-walls spec '(0 0) nil \"P\" \"A-101\")"
  (setq items (at-arch:plan-opt spec "walls" nil)
        ents nil idx 0)
  (if (null items)
      (progn
        (setq origin (at-arch:plan-opt grid "origin" base)
              x (float (car origin))
              y (float (cadr origin))
              w (float (at-arch:plan-opt grid "tx" 0.0))
              h (float (at-arch:plan-opt grid "ty" 0.0)))
        (if (<= w 0.0) (setq w 12000.0))
        (if (<= h 0.0) (setq h 8000.0))
        (setq items (list (list (cons "id" "W1")
                                (cons "pts" (at-arch:plan-rect-pts x y w h))
                                (cons "th" 240.0))))))
  (foreach item items
    (setq idx (1+ idx)
          id (at-arch:plan-opt item "id" (strcat "W" (itoa idx)))
          pts (at-arch:plan-opt item "pts" nil)
          th (at-arch:plan-opt item "th" 240.0))
    (if pts
        (progn
          (setq pts (mapcar '(lambda (p)
                               (list (+ (float (car base)) (float (car p)))
                                     (+ (float (cadr base)) (float (cadr p)))))
                            pts))
          (foreach e (at-arch:ai-wall pts th)
            (if (and e (entget e))
                (progn
                  (at-arch:plan-put-xdata
                   e (list "WALL" project sheet
                           (at-arch:plan-str id) (at-arch:plan-str th)))
                  (setq ents (append ents (list e)))))))))
  ents)

;; ==================== 图库模板复用（图框/图例/明细表/标准节点） ====================

(defun at-arch:plan-try-require (ns / res)
  "内部：尝试加载命名空间，失败返回 nil（不弹窗、不中断）。"
  "T 或 nil"
  "(at-arch:plan-try-require 'at-library:*)"
  (setq res (vl-catch-all-apply 'require (list ns)))
  (if (vl-catch-all-error-p res) nil T))

(defun at-arch:plan-tpl-degrade (kind reason / res)
  "内部：构造模板缺失/降级结果 alist（保留来源/版本字段）。"
  "alist"
  "(at-arch:plan-tpl-degrade \"frame\" \"template-missing\")"
  (list (cons "schema" "atlisp.template-result.v1")
        (cons "kind" kind)
        (cons "template_source" "none")
        (cons "template_version" "")
        (cons "source" "none")
        (cons "version" "")
        (cons "degraded" T)
        (cons "degraded_reason" reason)
        (cons "reason" reason)
        (cons "entities" nil)))

(defun at-arch:plan-templates (spec base / frame-cfg legend-cfg bom-cfg nodes
                               items item id pt scale res fpt lpt bpt results
                               degraded node-res tr)
  "内部：按 spec 可选 template/frame/legend/bom/nodes 调用 at-library 模板入口。
返回 ((templates . ((frame . res)...)) (degraded . (原因表...)))。"
  "alist"
  "(at-arch:plan-templates spec '(0 0))"
  (setq frame-cfg (at-arch:plan-opt spec "frame" nil)
        legend-cfg (at-arch:plan-opt spec "legend" nil)
        bom-cfg (at-arch:plan-opt spec "bom" nil)
        nodes (at-arch:plan-opt spec "nodes"
                (at-arch:plan-opt spec "standard-nodes" nil))
        results nil degraded nil node-res nil)
  (if (or frame-cfg legend-cfg bom-cfg nodes)
      (if (null at-library:ai-frame)
          (at-arch:plan-try-require 'at-library:*)))
  (if frame-cfg
      (if (null at-library:ai-frame)
          (progn
            (setq tr (at-arch:plan-tpl-degrade "frame" "at-library-unavailable"))
            (setq results (cons (cons "frame" tr) results)
                  degraded (cons (list (cons "kind" "frame")
                                       (cons "reason" "at-library-unavailable"))
                                 degraded)))
          (progn
            (setq fpt (if (listp frame-cfg)
                          (at-arch:plan-opt frame-cfg "pt" base) base)
                  tr (vl-catch-all-apply
                      'at-library:ai-frame
                      (list (if (listp frame-cfg)
                                (at-arch:plan-opt frame-cfg "size" "A3")
                                "A3")
                            (if (listp frame-cfg)
                                (at-arch:plan-opt frame-cfg "orient" "横")
                                "横")
                            fpt frame-cfg)))
            (if (vl-catch-all-error-p tr)
                (setq tr (at-arch:plan-tpl-degrade "frame" "template-call-failed")))
            (setq results (cons (cons "frame" tr) results))
            (if (cdr (assoc "degraded" tr))
                (setq degraded
                      (cons (list (cons "kind" "frame")
                                  (cons "reason" (at-arch:plan-str
                                                  (cdr (assoc "reason" tr)))))
                            degraded))))))
  (if legend-cfg
      (if (null at-library:ai-legend)
          (progn
            (setq tr (at-arch:plan-tpl-degrade "legend" "at-library-unavailable"))
            (setq results (cons (cons "legend" tr) results)
                  degraded (cons (list (cons "kind" "legend")
                                       (cons "reason" "at-library-unavailable"))
                                 degraded)))
          (progn
            (setq lpt (if (listp legend-cfg)
                          (at-arch:plan-opt legend-cfg "pt" base) base)
                  tr (vl-catch-all-apply 'at-library:ai-legend
                                         (list lpt legend-cfg)))
            (if (vl-catch-all-error-p tr)
                (setq tr (at-arch:plan-tpl-degrade "legend" "template-call-failed")))
            (setq results (cons (cons "legend" tr) results))
            (if (cdr (assoc "degraded" tr))
                (setq degraded
                      (cons (list (cons "kind" "legend")
                                  (cons "reason" (at-arch:plan-str
                                                  (cdr (assoc "reason" tr)))))
                            degraded))))))
  (if bom-cfg
      (if (null at-library:ai-bom)
          (progn
            (setq tr (at-arch:plan-tpl-degrade "bom" "at-library-unavailable"))
            (setq results (cons (cons "bom" tr) results)
                  degraded (cons (list (cons "kind" "bom")
                                       (cons "reason" "at-library-unavailable"))
                                 degraded)))
          (progn
            (setq bpt (if (listp bom-cfg)
                          (at-arch:plan-opt bom-cfg "pt" base) base)
                  tr (vl-catch-all-apply 'at-library:ai-bom
                                         (list bpt bom-cfg)))
            (if (vl-catch-all-error-p tr)
                (setq tr (at-arch:plan-tpl-degrade "bom" "template-call-failed")))
            (setq results (cons (cons "bom" tr) results))
            (if (cdr (assoc "degraded" tr))
                (setq degraded
                      (cons (list (cons "kind" "bom")
                                  (cons "reason" (at-arch:plan-str
                                                  (cdr (assoc "reason" tr)))))
                            degraded))))))
  (if nodes
      (progn
        (if (not (listp nodes)) (setq nodes (list nodes)))
        (if (null at-library:ai-standard-node)
            (progn
              (setq node-res
                    (list (at-arch:plan-tpl-degrade
                           "standard-node" "at-library-unavailable"))
                    degraded
                    (cons (list (cons "kind" "standard-node")
                                (cons "reason" "at-library-unavailable"))
                          degraded)))
            (progn
              (foreach item nodes
                (if (stringp item)
                    (setq id item pt base scale 1.0)
                    (progn
                      (setq id (at-arch:plan-opt item "id"
                                 (at-arch:plan-opt item "ref" nil))
                            pt (at-arch:plan-opt item "pt" base)
                            scale (at-arch:plan-opt item "scale" 1.0))))
                (if (and id (stringp id) (/= id ""))
                    (progn
                      (setq tr (vl-catch-all-apply
                                'at-library:ai-standard-node
                                (list id pt scale item)))
                      (if (vl-catch-all-error-p tr)
                          (setq tr (at-arch:plan-tpl-degrade
                                    "standard-node" "template-call-failed")))
                      (setq node-res (append node-res (list tr)))
                      (if (cdr (assoc "degraded" tr))
                          (setq degraded
                                (cons (list (cons "kind" "standard-node")
                                            (cons "id" id)
                                            (cons "reason"
                                                  (at-arch:plan-str
                                                   (cdr (assoc "reason" tr)))))
                                      degraded))))
                    (setq node-res
                          (append node-res
                                  (list (at-arch:plan-tpl-degrade
                                         "standard-node" "template-missing"))))))))
        (setq results (cons (cons "nodes" node-res) results))))
  (list (cons "templates" (reverse results))
        (cons "degraded" (reverse degraded))))

;; ==================== 组合入口 ====================

(defun at-arch:ai-arch-plan (spec pt / project sheet title base gridres grid ents
                             walls rooms doors windows stairs north tblres tbl
                             model dims dim x y tx ty ox oy cur i sp declared
                             diments gridinfo sp1 sp2 tplres tpls tpldeg tr key
                             tpl-frame tpl-legend tpl-bom tpl-nodes)
  "AI 入口：按参数生成完整建筑平面施工图（轴网/墙/门窗/房间/楼梯 + 轴号/
尺寸链/房间名与面积/门窗编号/指北针/门窗表），所有实体写 AT_ARCH XDATA。
spec 为字符串键 alist：project/sheet/title/grid/walls/rooms/doors/windows/
stairs/table-pt/north-pt。pt 为平面基点（nil 取 (0 0 0)）。
返回 alist（entities/grid/model/facts?/degraded）；spec 为空返回 nil。"
  "alist / nil"
  "(at-arch:ai-arch-plan spec '(0 0 0))"
  (if (null spec)
      (progn (princ "\n[arch] spec 为空，无法生成平面图。") nil)
      (progn
        (if (null pt) (setq pt '(0 0 0)))
        (setq project (at-arch:plan-opt spec "project" "ARCH-PLAN")
              sheet (at-arch:plan-opt spec "sheet" "A-101")
              title (at-arch:plan-opt spec "title" "一层平面图")
              base (list (float (car pt)) (float (cadr pt)))
              ents nil diments nil)
        (at-arch:plan-ensure-layer "WALL" 7)
        (at-arch:plan-ensure-layer "AXIS" 1)
        (at-arch:plan-ensure-layer "DOOR" 4)
        (at-arch:plan-ensure-layer "WINDOW" 5)
        (at-arch:plan-ensure-layer "STAIR" 6)
        (at-arch:plan-ensure-layer "SYMBOL" 7)
        ;; 轴网
        (setq gridres (at-arch:plan-grid spec base project sheet)
              gridinfo (cadr gridres)
              ents (append ents (car gridres)))
        ;; 墙
        (setq walls (at-arch:plan-walls spec base gridinfo project sheet))
        (setq ents (append ents walls))
        ;; 房间
        (setq rooms (at-arch:plan-rooms spec base project sheet))
        (setq ents (append ents rooms))
        ;; 门 / 窗
        (setq doors (at-arch:plan-openings spec base project sheet "door"))
        (setq windows (at-arch:plan-openings spec base project sheet "window"))
        (setq ents (append ents doors windows))
        ;; 楼梯
        (foreach item (at-arch:plan-opt spec "stairs" nil)
          (setq sp1 (at-arch:plan-opt item "p1" '(1000 1000))
                sp2 (at-arch:plan-opt item "p2" '(4000 1000))
                sp1 (list (+ (float (car base)) (float (car sp1)))
                          (+ (float (cadr base)) (float (cadr sp1))))
                sp2 (list (+ (float (car base)) (float (car sp2)))
                          (+ (float (cadr base)) (float (cadr sp2))))
                stairs (at-arch:ai-stair-plan
                        sp1 sp2
                        (at-arch:plan-opt item "treads" 10)
                        (at-arch:plan-opt item "width" 1000.0)))
          (if stairs
              (progn
                (setq ents (append ents stairs))
                (foreach e stairs
                  (if (and e (entget e))
                      (at-arch:plan-put-xdata
                       e (list "STAIR" project sheet
                               (at-arch:plan-str (at-arch:plan-opt item "id" "S1"))
                               (at-arch:plan-str (car sp1))
                               (at-arch:plan-str (cadr sp1))
                               (at-arch:plan-str (car sp2))
                               (at-arch:plan-str (cadr sp2))
                               (at-arch:plan-str (at-arch:plan-opt item "treads" 10))
                               (at-arch:plan-str (at-arch:plan-opt item "width" 1000.0)))))))))
        ;; 尺寸链
        (setq ox (car (at-arch:plan-opt gridinfo "origin" (list (car base) (cadr base))))
              oy (cadr (at-arch:plan-opt gridinfo "origin" (list (car base) (cadr base))))
              tx (float (at-arch:plan-opt gridinfo "tx" 0.0))
              ty (float (at-arch:plan-opt gridinfo "ty" 0.0)))
        (if (and (< tx 0.0) (> ty 0.0))
            (setq tx (float (at-arch:plan-opt gridinfo "tx" 0.0))))
        (if (and (> tx 0.0) (at-arch:plan-opt gridinfo "x" nil))
            (progn
              (setq cur 0.0 i 0)
              (foreach sp (at-arch:plan-opt gridinfo "x" nil)
                (setq i (1+ i)
                      dim (at-arch:plan-dim
                           (list (+ ox cur) oy)
                           (list (+ ox cur sp) oy)
                           0.0
                           (list (+ ox cur (/ sp 2.0)) (- oy 900.0))
                           (strcat "X" (itoa i)) project sheet))
                (if dim (setq diments (append diments (list dim))))
                (setq cur (+ cur sp)))
              (setq dim (at-arch:plan-dim
                         (list ox oy) (list (+ ox tx) oy)
                         0.0 (list (+ ox (/ tx 2.0)) (- oy 1700.0))
                         "总长" project sheet))
              (if dim (setq diments (append diments (list dim))))))
        (if (and (> ty 0.0) (at-arch:plan-opt gridinfo "y" nil))
            (progn
              (setq cur 0.0 i 0)
              (foreach sp (at-arch:plan-opt gridinfo "y" nil)
                (setq i (1+ i)
                      dim (at-arch:plan-dim
                           (list ox (+ oy cur))
                           (list ox (+ oy cur sp))
                           (/ pi 2.0)
                           (list (- ox 900.0) (+ oy cur (/ sp 2.0)))
                           (strcat "Y" (itoa i)) project sheet))
                (if dim (setq diments (append diments (list dim))))
                (setq cur (+ cur sp)))
              (setq dim (at-arch:plan-dim
                         (list ox oy) (list ox (+ oy ty))
                         (/ pi 2.0) (list (- ox 1700.0) (+ oy (/ ty 2.0)))
                         "总宽" project sheet))
              (if dim (setq diments (append diments (list dim))))))
        (setq ents (append ents diments))
        ;; 指北针
        (setq north (at-arch:plan-north spec base gridinfo project sheet))
        (setq ents (append ents north))
        ;; 门窗表
        (setq tblres (at-arch:plan-schedule spec base project sheet)
              tbl (car tblres)
              model (cadr tblres))
        (setq ents (append ents tbl))
        ;; 可选：图框 / 图例 / 明细表 / 标准节点模板复用（at-library 已有能力）
        (setq tplres (at-arch:plan-templates spec base)
              tpls (cdr (assoc "templates" tplres))
              tpldeg (cdr (assoc "degraded" tplres))
              tpl-frame (cdr (assoc "frame" tpls))
              tpl-legend (cdr (assoc "legend" tpls))
              tpl-bom (cdr (assoc "bom" tpls))
              tpl-nodes (cdr (assoc "nodes" tpls)))
        (foreach key '("frame" "legend" "bom")
          (setq tr (cdr (assoc key tpls)))
          (if tr (setq ents (append ents (cdr (assoc "entities" tr))))))
        (foreach tr tpl-nodes
          (if tr (setq ents (append ents (cdr (assoc "entities" tr))))))
        (setq ents (at-arch:plan-unique (vl-remove nil ents)))
        (list (cons "title" title)
              (cons "project" project)
              (cons "sheet" sheet)
              (cons "entities" ents)
              (cons "plan" ents)
              (cons "grid" gridinfo)
              (cons "table" (if tbl (car tbl) nil))
              (cons "table-model" model)
              (cons "dimensions" diments)
              (cons "templates" tpls)
              (cons "frame" tpl-frame)
              (cons "legend" tpl-legend)
              (cons "bom" tpl-bom)
              (cons "nodes" tpl-nodes)
              (cons "degraded" (if tpldeg T nil))
              (cons "degraded_reasons" tpldeg)))))

(defun at-arch:ai-arch-drawing (spec pt / r)
  "AI 入口：建筑平面施工图组合入口的别名（委托 ai-arch-plan）。"
  "alist / nil"
  "(at-arch:ai-arch-drawing spec '(0 0 0))"
  (at-arch:ai-arch-plan spec pt))

;; ==================== facts 回读与校验 ====================

(defun at-arch:ai-arch-plan-facts (sel / ents xd vals typ e handle layer out
                                   entities texts layers grid axes walls rooms
                                   doors windows stairs dims north tables
                                   trows tblkey tablemap item k cur summary
                                   seen key proj sheet line rec cur)
  "AI 入口：回读当前图纸 AT_ARCH 语义 facts（实体/文字/图层/轴网/房间/门窗/
尺寸/门窗表/来源链接）。sel 为 nil(全图) 或 ename 表/选择集。
返回 alist（schema/source/summary/entities/texts/layers/axes/grid/rooms/
doors/windows/stairs/dimensions/north/tables/source_links）。"
  "alist / nil"
  "(at-arch:ai-arch-plan-facts nil)"
  (vl-load-com)
  (if (null sel)
      (progn
        (setq ents (pickset:to-list (ssget "_X")))
        (if (null ents) (setq ents nil)))
      (setq ents (at-arch:plan-sel-list sel)))
  (setq entities nil texts nil layers nil grid nil axes nil walls nil rooms nil
        doors nil windows nil stairs nil dims nil north nil tables nil
        trows nil seen nil)
  (foreach e ents
    (if (and e (entget e))
        (progn
          (setq handle (cdr (assoc 5 (entget e)))
                layer (cdr (assoc 8 (entget e)))
                vals (at-arch:plan-get-xdata e)
                typ (car vals))
          (if layer (setq layers (cons layer layers)))
          (if (member (cdr (assoc 0 (entget e))) '("TEXT" "MTEXT"))
              (setq texts (cons (list (cons "content" (cdr (assoc 1 (entget e))))
                                      (cons "handle" handle)
                                      (cons "layer" layer))
                                texts)))
          (setq entities (cons (list (cons "handle" handle)
                                     (cons "type" (cdr (assoc 0 (entget e))))
                                     (cons "layer" layer)
                                     (cons "xdata" (if (and vals (> (length vals) 3))
                                                        (list (nth 1 vals) (nth 2 vals))
                                                        nil)))
                               entities))
          (if vals
              (cond
                ((= typ "GRID")
                 (if (null grid)
                     (setq grid (list (cons "project" (nth 1 vals))
                                      (cons "sheet" (nth 2 vals))
                                      (cons "origin" (list (at-arch:plan-num (nth 3 vals) 0.0)
                                                           (at-arch:plan-num (nth 4 vals) 0.0)))
                                      (cons "x" (at-arch:plan-num-list (nth 5 vals)))
                                      (cons "y" (at-arch:plan-num-list (nth 6 vals)))
                                      (cons "handle" handle)))))
                ((= typ "AXIS")
                 (setq key (strcat (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)
                                   "|" (nth 4 vals) "|" (nth 5 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq axes (cons (list (cons "label" (nth 3 vals))
                                              (cons "direction" (nth 4 vals))
                                              (cons "coordinate" (at-arch:plan-num (nth 5 vals) 0.0))
                                              (cons "project" (nth 1 vals))
                                              (cons "sheet" (nth 2 vals))
                                              (cons "handle" handle))
                                        axes)))))
                ((= typ "WALL")
                 (setq key (strcat "W|" (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq walls (cons (list (cons "id" (nth 3 vals))
                                               (cons "thickness" (at-arch:plan-num (nth 4 vals) 0.0))
                                               (cons "project" (nth 1 vals))
                                               (cons "sheet" (nth 2 vals))
                                               (cons "handle" handle))
                                         walls)))))
                ((= typ "ROOM")
                 (setq key (strcat "R|" (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq rooms (cons (list (cons "id" (nth 3 vals))
                                               (cons "name" (nth 4 vals))
                                               (cons "code" (nth 5 vals))
                                               (cons "area" (at-arch:plan-num (nth 6 vals) 0.0))
                                               (cons "cx" (at-arch:plan-num (nth 7 vals) 0.0))
                                               (cons "cy" (at-arch:plan-num (nth 8 vals) 0.0))
                                               (cons "width" (at-arch:plan-num (nth 9 vals) 0.0))
                                               (cons "height" (at-arch:plan-num (nth 10 vals) 0.0))
                                               (cons "project" (nth 1 vals))
                                               (cons "sheet" (nth 2 vals))
                                               (cons "handle" handle))
                                         rooms)))))
                ((= typ "DOOR")
                 (setq key (strcat "D|" (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq doors (cons (list (cons "id" (nth 3 vals))
                                               (cons "code" (nth 4 vals))
                                               (cons "type" (nth 4 vals))
                                               (cons "width" (at-arch:plan-num (nth 5 vals) 0.0))
                                               (cons "height" (at-arch:plan-num (nth 6 vals) 0.0))
                                               (cons "x" (at-arch:plan-num (nth 7 vals) 0.0))
                                               (cons "y" (at-arch:plan-num (nth 8 vals) 0.0))
                                               (cons "handle" handle))
                                         doors)))))
                ((= typ "WINDOW")
                 (setq key (strcat "WIN|" (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq windows (cons (list (cons "id" (nth 3 vals))
                                                 (cons "code" (nth 4 vals))
                                                 (cons "type" (nth 4 vals))
                                                 (cons "width" (at-arch:plan-num (nth 5 vals) 0.0))
                                                 (cons "height" (at-arch:plan-num (nth 6 vals) 0.0))
                                                 (cons "x" (at-arch:plan-num (nth 7 vals) 0.0))
                                                 (cons "y" (at-arch:plan-num (nth 8 vals) 0.0))
                                                 (cons "handle" handle))
                                           windows)))))
                ((= typ "STAIR")
                 (setq key (strcat "S|" (nth 1 vals) "|" (nth 2 vals) "|" (nth 3 vals)))
                 (if (not (member key seen))
                     (progn
                       (setq seen (cons key seen))
                       (setq stairs (cons (list (cons "id" (nth 3 vals))
                                                (cons "project" (nth 1 vals))
                                                (cons "sheet" (nth 2 vals))
                                                (cons "handle" handle))
                                          stairs)))))
                ((= typ "DIM")
                 (setq line (entget e)
                       item (list (cons "key" (nth 3 vals))
                                  (cons "declared" (at-arch:plan-num (nth 4 vals) 0.0))
                                  (cons "measured" (at-arch:plan-num (nth 4 vals) 0.0))
                                  (cons "text" (nth 5 vals))
                                  (cons "handle" handle)
                                  (cons "layer" layer)
                                  (cons "project" (nth 1 vals))
                                  (cons "sheet" (nth 2 vals))))
                 ;; 几何回读：优先用 DXF 13/14 计算实测值
                 (if (and (assoc 13 line) (assoc 14 line))
                     (progn
                       (setq cur (distance (cdr (assoc 13 line))
                                           (cdr (assoc 14 line))))
                       (setq item (subst (cons "measured" cur)
                                         (assoc "measured" item) item))))
                 (setq dims (cons item dims)))
                ((= typ "NORTH")
                 (if (null north)
                     (setq north (list (cons "angle" (at-arch:plan-num (nth 3 vals) 0.0))
                                       (cons "x" (at-arch:plan-num (nth 4 vals) 0.0))
                                       (cons "y" (at-arch:plan-num (nth 5 vals) 0.0))
                                       (cons "project" (nth 1 vals))
                                       (cons "sheet" (nth 2 vals))
                                       (cons "handle" handle)))))
                ((= typ "TABLE")
                 (setq key (strcat (nth 1 vals) "|" (nth 2 vals) "|" (nth 4 vals))
                       tablemap (cons (list (cons "project" (nth 1 vals))
                                            (cons "sheet" (nth 2 vals))
                                            (cons "kind" (nth 3 vals))
                                            (cons "key" (nth 4 vals))
                                            (cons "name" (nth 5 vals))
                                            (cons "row_count" (atoi (nth 6 vals)))
                                            (cons "col_count" (atoi (nth 7 vals)))
                                            (cons "hash" (nth 8 vals))
                                            (cons "headers" (at-arch:plan-split (nth 9 vals) "~"))
                                            (cons "handle" handle)
                                            (cons "ent" e)
                                            (cons "rows" nil))
                                      tablemap)))
                ((= typ "TROW")
                 (setq trows (cons (list (cons "project" (nth 1 vals))
                                         (cons "sheet" (nth 2 vals))
                                         (cons "table_key" (nth 3 vals))
                                         (cons "row_index" (atoi (nth 4 vals)))
                                         (cons "cells" (cdr (cddddr vals))))
                                   trows))))))))
  ;; 将 TROW 归入对应表格
  (setq tables nil)
  (foreach item (reverse tablemap)
    (setq tblkey (cdr (assoc "key" item))
          rec nil)
    (foreach tr (reverse trows)
      (if (and (= (cdr (assoc "table_key" tr)) tblkey)
               (= (cdr (assoc "project" tr)) (cdr (assoc "project" item)))
               (= (cdr (assoc "sheet" tr)) (cdr (assoc "sheet" item))))
          (setq rec (cons (list (cons "index" (cdr (assoc "row_index" tr)))
                                (cons "cells" (cdr (assoc "cells" tr))))
                          rec))))
    (setq rec (vl-sort rec '(lambda (a b) (< (car (cdr (assoc "index" a)))
                                              (car (cdr (assoc "index" b)))))))
    (if rec
        (setq item (subst (cons "rows" (mapcar '(lambda (x) (cdr (assoc "cells" x))) rec))
                          (assoc "rows" item) item))
      (if (and (cdr (assoc "ent" item))
               (= "ACAD_TABLE" (cdr (assoc 0 (entget (cdr (assoc "ent" item))))))
               (setq cur (at-arch:table-model-read (cdr (assoc "ent" item)))))
          (setq item (subst (cons "rows" (cdr (assoc "rows" cur)))
                            (assoc "rows" item) item))))
    (setq item (vl-remove-if '(lambda (x) (= (car x) "ent")) item))
    (setq tables (cons item tables)))
  (setq tables (reverse tables))
  (setq layers (vl-remove nil layers))
  (list (cons "schema" "atlisp.drawing-facts.v1")
        (cons "source" (list (cons "drawing" "current")
                             (cons "units" "mm")
                             (cons "extractor" "at-arch:ai-arch-plan-facts")
                             (cons "extractor_version" "1.0.0")))
        (cons "summary" (list (cons "entity_count" (length entities))
                              (cons "layer_count" (length (at-arch:plan-unique layers)))
                              (cons "text_count" (length texts))
                              (cons "dimension_count" (length dims))
                              (cons "table_count" (length tables))
                              (cons "room_count" (length rooms))
                              (cons "door_count" (length doors))
                              (cons "window_count" (length windows))
                              (cons "stair_count" (length stairs))
                              (cons "axis_count" (length axes))))
        (cons "entities" (reverse entities))
        (cons "texts" (reverse texts))
        (cons "layers" (vl-sort (at-arch:plan-unique layers) '<))
        (cons "grid" grid)
        (cons "axes" (reverse axes))
        (cons "walls" (reverse walls))
        (cons "rooms" (reverse rooms))
        (cons "doors" (reverse doors))
        (cons "windows" (reverse windows))
        (cons "stairs" (reverse stairs))
        (cons "dimensions" (reverse dims))
        (cons "north" north)
        (cons "tables" tables)
        (cons "source_links"
              (mapcar '(lambda (x)
                         (list (cons "handle" (cdr (assoc "handle" x)))
                               (cons "source" (cdr (assoc "xdata" x)))))
                      (reverse entities)))))

(defun at-arch:ai-arch-dim-check (facts / dimensions grid x y dims sumx sumy
                                  totalx totaly ok mism item key measured
                                  declared text rows w h dw tbl)
  "AI 入口：校验跨视图尺寸一致（尺寸链合计=总尺寸、轴网间距=总尺寸、
标注文字=实测值、门窗表宽高与门窗实体一致）。facts 为 nil 时自动回读全图。
返回 alist（ok/mismatches/chain-x/chain-y/total-x/total-y）。"
  "alist"
  "(at-arch:ai-arch-dim-check nil)"
  (if (null facts) (setq facts (at-arch:ai-arch-plan-facts nil)))
  (setq dimensions (cdr (assoc "dimensions" facts))
        grid (cdr (assoc "grid" facts))
        x (if grid (cdr (assoc "x" grid)) nil)
        y (if grid (cdr (assoc "y" grid)) nil)
        sumx 0.0 sumy 0.0 totalx nil totaly nil ok t mism nil)
  (foreach item dimensions
    (setq key (cdr (assoc "key" item))
          measured (cdr (assoc "measured" item))
          declared (cdr (assoc "declared" item))
          text (cdr (assoc "text" item)))
    (if (equal key "总长") (setq totalx measured))
    (if (equal key "总宽") (setq totaly measured))
    (if (and (> (strlen key) 0) (= (substr key 1 1) "X") (/= (strcase key) "X"))
        (setq sumx (+ sumx measured)))
    (if (and (> (strlen key) 0) (= (substr key 1 1) "Y") (/= (strcase key) "Y"))
        (setq sumy (+ sumy measured)))
    (if (and (numberp declared) (> declared 0)
             (> (abs (- declared measured)) 0.01))
        (setq ok nil mism (cons (strcat key ": 标注记录 " (rtos declared 2 2)
                                        " ≠ 实测 " (rtos measured 2 2)) mism)))
    (if (and (numberp declared) (> declared 0)
             (stringp text) (/= text "")
             (numberp (atof text))
             (> (abs (- (atof text) measured)) 0.01))
        (setq ok nil mism (cons (strcat key ": 显示文字 " text
                                        " ≠ 实测 " (rtos measured 2 2)) mism))))
  (if (and x (> (length x) 0))
      (progn
        (setq item (apply '+ x))
        (if (and totalx (> (abs (- item totalx)) 0.01))
            (setq ok nil mism (cons (strcat "轴网 X 合计 " (rtos item 2 2)
                                            " ≠ 总长 " (rtos totalx 2 2)) mism)))
        (if (and (> sumx 0) (> (abs (- sumx item)) 0.01))
            (setq ok nil mism (cons (strcat "X 尺寸链 " (rtos sumx 2 2)
                                            " ≠ 轴网 " (rtos item 2 2)) mism)))))
  (if (and y (> (length y) 0))
      (progn
        (setq item (apply '+ y))
        (if (and totaly (> (abs (- item totaly)) 0.01))
            (setq ok nil mism (cons (strcat "轴网 Y 合计 " (rtos item 2 2)
                                            " ≠ 总宽 " (rtos totaly 2 2)) mism)))
        (if (and (> sumy 0) (> (abs (- sumy item)) 0.01))
            (setq ok nil mism (cons (strcat "Y 尺寸链 " (rtos sumy 2 2)
                                            " ≠ 轴网 " (rtos item 2 2)) mism)))))
  ;; 门窗表宽高与实体一致
  (foreach tbl (cdr (assoc "tables" facts))
    (if (member (cdr (assoc "kind" tbl)) '("door-window" "门窗表"))
        (progn
          (setq rows (cdr (assoc "rows" tbl)))
          (foreach rec rows
            (if (>= (length rec) 4)
                (progn
                  (setq key (car rec) w (atof (nth 1 rec)) h (atof (nth 2 rec)))
                  (setq dw (append (cdr (assoc "doors" facts))
                                   (cdr (assoc "windows" facts))))
                  (setq item nil)
                  (foreach e dw
                    (if (and (null item)
                             (= (strcase (cdr (assoc "code" e))) (strcase key)))
                        (setq item e)))
                  (if item
                      (progn
                        (if (> (abs (- (cdr (assoc "width" item)) w)) 0.01)
                            (setq ok nil mism (cons (strcat key " 表宽 " (rtos w 2 2)
                                                            " ≠ 图面 " (rtos (cdr (assoc "width" item)) 2 2)) mism)))
                        (if (> (abs (- (cdr (assoc "height" item)) h)) 0.01)
                            (setq ok nil mism (cons (strcat key " 表高 " (rtos h 2 2)
                                                            " ≠ 图面 " (rtos (cdr (assoc "height" item)) 2 2)) mism)))))))))))
  (list (cons "ok" (if ok t nil))
        (cons "mismatches" (reverse mism))
        (cons "chain-x" sumx) (cons "chain-y" sumy)
        (cons "total-x" totalx) (cons "total-y" totaly)))

(defun at-arch:ai-arch-plan-check (spec facts threshold / exp-rooms exp-doors
                                   exp-windows exp-axes exp-dims pred-rooms
                                   pred-doors pred-windows pred-axes pred-dims
                                   thresholds total-m total-p hit
                                   recall precision metrics mismatches item
                                   key)
  "AI 入口：对比 spec 期望语义与 facts 回读，计算 recall/precision。
spec 为 ai-arch-plan 输入；facts nil 时自动回读全图；threshold 默认 0.9。
返回 alist（ok/recall/precision/threshold/metrics/mismatches）。"
  "alist"
  "(at-arch:ai-arch-plan-check spec nil 0.9)"
  (if (null facts) (setq facts (at-arch:ai-arch-plan-facts nil)))
  (if (null threshold) (setq threshold 0.9))
  (setq exp-rooms nil exp-doors nil exp-windows nil exp-axes nil exp-dims nil)
  (foreach item (at-arch:plan-opt spec "rooms" nil)
    (setq exp-rooms (cons (list (at-arch:plan-opt item "id" "")
                                (at-arch:plan-opt item "name" "")) exp-rooms)))
  (foreach item (at-arch:plan-opt spec "doors" nil)
    (setq exp-doors (cons (at-arch:plan-opt item "code" "") exp-doors)))
  (foreach item (at-arch:plan-opt spec "windows" nil)
    (setq exp-windows (cons (at-arch:plan-opt item "code" "") exp-windows)))
  (setq pred-rooms (mapcar '(lambda (r) (list (cdr (assoc "id" r)) (cdr (assoc "name" r))))
                           (cdr (assoc "rooms" facts)))
        pred-doors (mapcar '(lambda (r) (cdr (assoc "code" r))) (cdr (assoc "doors" facts)))
        pred-windows (mapcar '(lambda (r) (cdr (assoc "code" r))) (cdr (assoc "windows" facts))))
  ;; 通用多重集匹配
  (setq total-m 0 total-p 0 hit 0 mismatches nil metrics nil)
  (foreach pair (list (list "rooms" exp-rooms pred-rooms)
                      (list "doors" exp-doors pred-doors)
                      (list "windows" exp-windows pred-windows))
    (setq key 0)
    (setq item (reverse (cadr pair)))
    (foreach x item
      (setq rec nil)
      (foreach p (reverse (caddr pair))
        (if (and (null rec) (equal p x))
            (setq rec p)))
      (if rec (setq key (1+ key))))
    (setq hit (+ hit key)
          total-m (+ total-m (length (cadr pair)))
          total-p (+ total-p (length (caddr pair))))
    (setq metrics (cons (list (cons "name" (car pair))
                              (cons "expected" (length (cadr pair)))
                              (cons "predicted" (length (caddr pair)))
                              (cons "matched" key))
                        metrics)))
  (setq recall (if (= total-m 0) 1.0 (/ (float hit) (float total-m)))
        precision (if (= total-p 0) 1.0 (/ (float hit) (float total-p))))
  (list (cons "ok" (if (>= (min recall precision) threshold) t nil))
        (cons "recall" recall)
        (cons "precision" precision)
        (cons "threshold" threshold)
        (cons "metrics" (reverse metrics))
        (cons "mismatches" (reverse mismatches))))

(defun at-arch:ai-arch-selftest (/ spec res facts check dimchk ents ok)
  "AI 自测：生成最小建筑平面（轴网/墙/房间/门窗/楼梯/标注/门窗表），
回读 facts 校验语义 recall/precision≥0.9 与跨视图尺寸一致，最后清理图元。
返回 alist（ok/entities/recall/precision/dim_ok/rooms/doors/windows）。"
  "alist"
  "(at-arch:ai-arch-selftest)"
  (setq spec
        (list
         (cons "project" "SELFTEST")
         (cons "sheet" "A-101")
         (cons "title" "自测平面图")
         (cons "grid" (list (cons "origin" '(0 0))
                            (cons "x" '(3600 3600))
                            (cons "y" '(3300 3300))))
         (cons "rooms" (list
                        (list (cons "id" "R1") (cons "name" "办公室")
                              (cons "code" "101") (cons "x" 0) (cons "y" 0)
                              (cons "w" 7200) (cons "h" 6600))
                        (list (cons "id" "R2") (cons "name" "会议室")
                              (cons "code" "102") (cons "x" 3600) (cons "y" 0)
                              (cons "w" 3600) (cons "h" 6600))))
         (cons "doors" (list
                        (list (cons "id" "D1") (cons "code" "M1021")
                              (cons "cx" 1200) (cons "cy" 0)
                              (cons "width" 1000) (cons "height" 2100)
                              (cons "side" 1) (cons "leaves" 1))))
         (cons "windows" (list
                          (list (cons "id" "W1") (cons "code" "C1515")
                                (cons "cx" 5400) (cons "cy" 6600)
                                (cons "width" 1500) (cons "height" 1500))))
         (cons "stairs" (list
                         (list (cons "id" "S1")
                               (cons "p1" '(800 800))
                               (cons "p2" '(3800 800))
                               (cons "treads" 8) (cons "width" 1000))))
         (cons "table-pt" '(-2500 -4500 0))))
  (setq res (at-arch:ai-arch-plan spec '(0 0 0))
        ents (cdr (assoc "entities" res))
        facts (at-arch:ai-arch-plan-facts ents)
        check (at-arch:ai-arch-plan-check spec facts 0.9)
        dimchk (at-arch:ai-arch-dim-check facts)
        ok (and res facts
                (cdr (assoc "ok" check))
                (cdr (assoc "ok" dimchk))
                (>= (cdr (assoc "recall" check)) 0.9)
                (>= (cdr (assoc "precision" check)) 0.9)))
  (foreach e ents
    (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e))))
  (list (cons "ok" (if ok t nil))
        (cons "entities" (length ents))
        (cons "recall" (cdr (assoc "recall" check)))
        (cons "precision" (cdr (assoc "precision" check)))
        (cons "dim_ok" (cdr (assoc "ok" dimchk)))
        (cons "dim_mismatches" (cdr (assoc "mismatches" dimchk)))
        (cons "rooms" (length (cdr (assoc "rooms" facts))))
        (cons "doors" (length (cdr (assoc "doors" facts))))
        (cons "windows" (length (cdr (assoc "windows" facts))))
        (cons "tables" (length (cdr (assoc "tables" facts))))))

(princ)
