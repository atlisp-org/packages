;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / opening.lsp — M1-5 门窗洞口
;; 在墙上开洞：洞口体（沿墙法向贯穿 + 公差）与墙实体布尔差集，
;; 洞口参数回写墙的 LData（OPENINGS），供明细表与 IFC 导出使用。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "墙上开洞(门)" "(at-bim:opening-ui \"DOOR\")")
(@:add-menu "BIM" "墙上开洞(窗)" "(at-bim:opening-ui \"WINDOW\")")

(defvar '*at-bim:opening-clearance* 10.0 "洞口体每侧超出墙面的公差 mm，保证布尔干净")

(defun at-bim:seg-closest (pt a b / dx dy len tt cx cy d)
  "点在线段上的最近点：返回 (参数 最近点 段长 距离)，退化线段返回 nil。"
  "list 或 nil"
  "示例: (at-bim:seg-closest '(1000.0 50.0) '(0.0 0.0) '(6000.0 0.0))"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        len (+ (* dx dx) (* dy dy)))
  (if (< len 1e-9)
      nil
      (progn
        (setq tt (/ (+ (* (- (car pt) (car a)) dx)
                       (* (- (cadr pt) (cadr a)) dy))
                    len))
        (setq tt (max 0.0 (min 1.0 tt)))
        (setq cx (+ (car a) (* tt dx))
              cy (+ (cadr a) (* tt dy)))
        (setq d (sqrt (+ (* (- (car pt) cx) (- (car pt) cx))
                         (* (- (cadr pt) cy) (- (cadr pt) cy)))))
        (list tt (list cx cy) (sqrt len) d))))

(defun at-bim:wall-view (en / d cls env)
  "校验实体是 BIM 墙并返回其参数 alist；不是墙返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:wall-view (car (entsel)))"
  (setq d (at-bim:get-data en))
  (if (and d (= (cdr (assoc "CLASS" d)) "WALL"))
      d
      (progn (princ "\nat-bim:wall-view: 实体不是 BIM 墙。") nil)))

(defun at-bim:wall-hit (params pt / pts best bestd cur i n a b closed)
  "在墙中心线上找离 pt 最近的线段：返回 (段序号 段内距 段长 段起点 段终点)。
闭合墙（CLOSED）包含收尾那一段。"
  "list 或 nil"
  "示例: (at-bim:wall-hit params '(3000.0 0.0))"
  (setq pts (cdr (assoc "PTS" params)))
  (setq closed (cdr (assoc "CLOSED" params)))
  (setq n (length pts)
        i 0
        best nil
        bestd nil)
  (while (< i (if closed n (1- n)))
    (setq a (nth i pts)
          b (nth (rem (1+ i) n) pts))
    (setq cur (at-bim:seg-closest pt a b))
    (if (and cur (or (null bestd) (< (nth 3 cur) bestd)))
        (setq best (list i (* (car cur) (nth 2 cur)) (nth 2 cur) a b)
              bestd (nth 3 cur)))
    (setq i (1+ i)))
  best)

(defun at-bim:unit-vec (a b / dx dy len)
  "两点单位方向；零长度返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:unit-vec '(0 0) '(1000 0)) => (1.0 0.0)"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        len (sqrt (+ (* dx dx) (* dy dy))))
  (if (< len 1e-9) nil (list (/ dx len) (/ dy len))))

(defun at-bim:opening-box (params pt w h sill / hit dir nrm seglen along center hw hd z corners)
  "按墙参数与洞口中心点，算出洞口底面矩形与底标高：返回 (点表 标高) 或 nil。
pt 为墙中心线附近的世界坐标点；w/h/sill 为洞口宽/高/窗台高。"
  "list 或 nil"
  "示例: (at-bim:opening-box params '(3000.0 0.0) 1000.0 2100.0 0.0)"
  (setq hit (at-bim:wall-hit params pt))
  (if (null hit)
      (progn (princ "\nat-bim:opening-box: 找不到墙段。") nil)
      (progn
        (setq dir (at-bim:unit-vec (nth 3 hit) (nth 4 hit)))
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq seglen (nth 2 hit)
              along (nth 1 hit))
        ;; 段起点 + along*方向 = 洞口中心
        (setq center (list (+ (car (nth 3 hit)) (* along (car dir)))
                           (+ (cadr (nth 3 hit)) (* along (cadr dir)))))
        (if (or (< (- along (/ w 2.0)) 0.0)
                (> (+ along (/ w 2.0)) seglen)
                (> (+ (if sill sill 0.0) h) (cdr (assoc "H" params))))
            (progn
              (princ (strcat "\nat-bim:opening-box: 洞口超出墙段或墙高（段长 "
                             (rtos seglen 2 0) "，距起点 " (rtos along 2 0)
                             "，墙高 " (rtos (cdr (assoc "H" params)) 2 0) "）。"))
              nil)
            (progn
              (setq hw (/ w 2.0)
                    hd (+ (/ (cdr (assoc "TH" params)) 2.0)
                          *at-bim:opening-clearance*))
              (setq z (+ (cdr (assoc "Z" params)) sill))
              (setq corners
                    (list (at-bim:pt-add2 center (- hw) dir (- hd) nrm)
                          (at-bim:pt-add2 center hw dir (- hd) nrm)
                          (at-bim:pt-add2 center hw dir hd nrm)
                          (at-bim:pt-add2 center (- hw) dir hd nrm)))
              (list corners z))))))

(defun at-bim:ai-opening-ex (wall pt w h sill kind opts
                             / params box corners z en id level data ops op done pset)
  "AI 入口（可带属性）：在墙上开洞（门窗），返回洞口 ID；失败 nil。
opts 可带 (\"PSET\" . ((\"TypeMark\" . \"M1123\") (\"FireRating\" . \"A\"))...)，
导出 IFC 时同时挂到 IfcOpeningElement 与 IfcDoor/IfcWindow。"
  "洞口 ID 或 nil"
  "示例: (at-bim:ai-opening-ex wall '(3000.0 0.0) 1000.0 2100.0 0.0 \"DOOR\" nil)"
  (if (or (null wall) (null pt) (null w) (<= w 0.0) (null h) (<= h 0.0))
      (progn (princ "\nat-bim:ai-opening: 参数不合法。") nil)
      (progn
        (setq params (at-bim:wall-view wall))
        (if (null params)
            nil
            (progn
              (setq box (at-bim:opening-box (cdr (assoc "PARAMS" params)) pt w h
                                                 (if sill sill 0.0)))
              (if (null box)
                  nil
                  (progn
                    (setq corners (car box)
                          z (cadr box))
                    (setq en (at-bim:make-solid corners z h *at-bim:layer-wall*))
                    (if (null en)
                        (progn (princ "\nat-bim:ai-opening: 洞口体生成失败。") nil)
                        (progn
                          (setq done (at-bim:bool "SUBTRACT" wall en))
                          (if (null done)
                              (progn
                                (princ "\nat-bim:ai-opening: 布尔差集失败，洞口未生效。")
                                (vl-catch-all-apply 'entdel (list en))
                                nil)
                              (progn
                                (setq level (cdr (assoc "LEVEL" params)))
                                (setq id (at-bim:new-id "OPENING" (if level level "L1")))
                                (setq data (at-bim:get-data wall))
                                (setq ops (cdr (assoc "OPENINGS" data)))
                                (setq pset (at-bim:opt opts "PSET" nil))
                                (setq op (list (cons "ID" id)
                                               (cons "KIND" (if kind kind "DOOR"))
                                               (cons "PT" (list (car pt) (cadr pt)))
                                               (cons "W" (float w))
                                               (cons "H" (float h))
                                               (cons "SILL" (float (if sill sill 0.0)))))
                                (if pset (setq op (cons (cons "PSET" pset) op)))
                                (setq data (cons (cons "OPENINGS" (append ops (list op)))
                                                 (vl-remove-if
                                                  (function (lambda (p) (equal (car p) "OPENINGS")))
                                                  data)))
                                (at-bim:set-data wall data)
                                (princ (strcat "\n洞口 " id " 已开（"
                                               (rtos w 2 0) "×" (rtos h 2 0) "）。"))
                                id)))))))))))

(defun at-bim:ai-opening (wall pt w h sill kind)
  "AI 入口：在墙上开洞（门窗），返回洞口 ID；失败 nil。
兼容旧签名；需要写 PSet 时用 at-bim:ai-opening-ex。"
  "洞口 ID 或 nil"
  "示例: (at-bim:ai-opening wall '(3000.0 0.0) 1000.0 2100.0 0.0 \"DOOR\")"
  (at-bim:ai-opening-ex wall pt w h sill kind nil))

(defun at-bim:wall-openings (wall / data)
  "返回墙上的洞口参数表（OPENINGS）。"
  "alist 列表"
  "示例: (at-bim:wall-openings (car (entsel)))"
  (setq data (at-bim:get-data wall))
  (cdr (assoc "OPENINGS" data)))

(defun at-bim:opening-ui (kind / en p w h sill id)
  "交互开洞：选墙 → 点洞口中心 → 输入宽/高/窗台高。kind 为 \"DOOR\" 或 \"WINDOW\"。"
  "nil"
  "示例: (at-bim:opening-ui \"WINDOW\")"
  (@:help (list (if (= kind "DOOR") "为墙开门洞" "为墙开窗洞")))
  (setq en (car (entsel (if (= kind "DOOR") "\n选择要开门的墙:" "\n选择要开窗的墙:"))))
  (if (null en)
      (princ "\n已取消。")
      (if (null (at-bim:wall-view en))
          (princ "\n所选对象不是 BIM 墙。")
          (progn
            (setq p (getpoint "\n指定洞口中心点:"))
            (if (null p)
                (princ "\n已取消。")
                (progn
                  (setq p (trans p 1 0))
                  (setq w (getdist "\n洞口宽度<1000>:"))
                  (if (null w) (setq w 1000.0))
                  (setq h (getdist (if (= kind "DOOR")
                                       "\n洞口高度<2100>:"
                                       "\n洞口高度<1500>:")))
                  (if (null h) (setq h (if (= kind "DOOR") 2100.0 1500.0)))
                  (setq sill (getdist (if (= kind "DOOR")
                                          "\n窗台高<0>:"
                                          "\n窗台高<900>:")))
                  (if (null sill) (setq sill (if (= kind "DOOR") 0.0 900.0)))
                  (setq id (at-bim:ai-opening en p w h sill kind))
                  (if id
                      (princ (strcat "\n洞口 " id " 已生成。"))
                      (princ "\n开洞失败。")))))))
  (princ))

(princ)
