;; ============================================================
;; mini-arch / win.lsp — 门窗
;; 两点画门、两点画窗、墙上开门、门窗编号、门窗表
;; ============================================================

(defun at-arch:pt-seg (pt a b / v l f p)
  "点 pt 到线段 ab 的距离与最近点（投影限制在线段内）。
返回 (dist c)，c 为最近点。"
  "list"
  "(at-arch:pt-seg '(5 3) '(0 0) '(10 0))"
  (setq v (at-arch:vec a b))
  (setq l (distance '(0 0) v))
  (if (< l 1e-9)
      (list (distance pt a) (at-arch:2d a))
      (progn
        (setq f (/ (+ (* (- (car pt) (car a)) (car v))
                      (* (- (cadr pt) (cadr a)) (cadr v)))
                  l l))
        (setq f (max 0.0 (min 1.0 f)))
        (setq p (at-arch:vadd a (at-arch:vscale v f)))
        (list (distance pt p) p))))

(defun at-arch:door-geo (p1 p2 th side leaves layer / dir n W res
                                      A1 A2 B1 B2 P)
  "在门洞 p1→p2 画门（门框+门扇+开启弧）。
t: 墙厚。side: 1 朝方向左侧开启 / -1 右侧。leaves: 1 单扇 2 双扇。
返回图元 ename 列表。"
  "list"
  "(at-arch:door-geo '(0 0) '(900 0) 240 1 1 \"DOOR\")"
  (if (or (null p1) (null p2)) nil
      (progn
        (setq dir (at-arch:normal p1 p2))
        (setq n (list (- (cadr dir)) (car dir)))
        (setq W (distance p1 p2))
        (setq A1 (at-arch:vadd p1 (at-arch:vscale dir (/ th 2.0))))
        (setq A2 (at-arch:vadd p2 (at-arch:vscale dir (/ th 2.0))))
        (setq B1 (at-arch:vadd p1 (at-arch:vscale dir (- (/ th 2.0)))))
        (setq B2 (at-arch:vadd p2 (at-arch:vscale dir (- (/ th 2.0)))))
        (setq res (list (at-arch:pline (list A1 A2 B2 B1) 1 layer)))
        (if (= leaves 2)
            (progn
              (setq P (at-arch:vadd p1 (at-arch:vscale n
                       (* (/ W 2.0) side))))
              (setq res (append res
                       (list (at-arch:line p1 P layer 0)
                             (at-arch:arc p1 (/ W 2.0) P
                              (at-arch:vadd p1 (at-arch:vscale dir
                                       (/ W 2.0))) layer))))
              (setq P (at-arch:vadd p2 (at-arch:vscale n
                       (* (/ W 2.0) side))))
              (setq res (append res
                       (list (at-arch:line p2 P layer 0)
                             (at-arch:arc p2 (/ W 2.0) P
                              (at-arch:vadd p2 (at-arch:vscale dir
                                       (- (/ W 2.0))) layer))))))
            (progn
              (setq P (at-arch:vadd p1 (at-arch:vscale n (* W side))))
              (setq res (append res
                       (list (at-arch:line p1 P layer 0)
                             (at-arch:arc p1 W P
                              (at-arch:vadd p1 (at-arch:vscale dir W))
                              layer))))))
        res)))

(defun at-arch:ai-door (p1 p2 th side leaves / layer res)
  "AI 入口：两点画门（门框+门扇+开启弧）。
p1/p2: 门洞两端点（三维点自动取 XY）。
th: 墙厚（nil 取 240）。
side: 1 朝 p1→p2 方向左侧开启 / -1 右侧（nil 取 1）。
leaves: 1 单扇 / 2 双扇（nil 取 1）。"
  "返回新建门图元 ename 列表（门框多段线 + 门扇线与开启弧，单扇 3 个、双扇 5 个）；p1/p2 缺失或门洞长度小于 10 时返回 nil。"
  "(at-arch:ai-door '(0 0) '(900 0) 240 1 1)"
  (if (or (null p1) (null p2) (< (distance p1 p2) 10))
      (progn (princ "ai-door: 参数缺失或门洞过窄。") nil)
      (progn
        (if (null th) (setq th 240))
        (if (null side) (setq side 1))
        (if (null leaves) (setq leaves 1))
        (setq layer (at-arch:set-layer *at-arch:layer-door* 4))
        (setq res (at-arch:door-geo (at-arch:2d p1) (at-arch:2d p2)
                   th side leaves layer))
        (if res
            (progn
              (princ (strcat "\n画门完成，" (itoa (length res)) " 个图元。"))
              res)
            nil))))

(defun at-arch:door (/ p1 p2 th kw side leaves)
  "两点画门：输入门洞两端点、墙厚、开启方向与扇数。"
  "无"
  "示例: 运行命令后按提示输入"
  (if (setq p1 (getpoint "\n门洞起点:"))
      (if (setq p2 (getpoint p1 "\n门洞终点:"))
          (progn
            (setq th (getint "\n墙厚<240>:"))
            (if (null th) (setq th 240))
            (setq kw (getkword "\n开启方向: 左[L]/右[R]<L>:"))
            (setq side (if (eq kw "R") -1 1))
            (setq kw (getkword "\n扇数: 单[S]/双[D]<S>:"))
            (setq leaves (if (eq kw "D") 2 1))
            (command "_.UNDO" "Begin")
            (at-arch:ai-door p1 p2 th side leaves)
            (command "_.UNDO" "End"))))
  (princ))

(defun at-arch:win-geo (p1 p2 th layer / dir res A1 A2 B1 B2 m1 m2)
  "在窗洞 p1→p2 画窗（窗框+中线，三线窗符号）。
返回图元 ename 列表。"
  "list"
  "(at-arch:win-geo '(0 0) '(1500 0) 240 \"WINDOW\")"
  (if (or (null p1) (null p2)) nil
      (progn
        (setq dir (at-arch:normal p1 p2))
        (setq A1 (at-arch:vadd p1 (at-arch:vscale dir (/ th 2.0))))
        (setq A2 (at-arch:vadd p2 (at-arch:vscale dir (/ th 2.0))))
        (setq B1 (at-arch:vadd p1 (at-arch:vscale dir (- (/ th 2.0)))))
        (setq B2 (at-arch:vadd p2 (at-arch:vscale dir (- (/ th 2.0)))))
        (setq m1 (list (list (/ (+ (car A1) (car A2)) 2.0)
                           (/ (+ (cadr A1) (cadr A2)) 2.0))))
        (setq m2 (list (list (/ (+ (car B1) (car B2)) 2.0)
                           (/ (+ (cadr B1) (cadr B2)) 2.0))))
        (setq res (list (at-arch:pline (list A1 A2 B2 B1) 1 layer)
                        (at-arch:line (car m1) (car m2) layer 0)))
        res)))

(defun at-arch:ai-win (p1 p2 th / layer res)
  "AI 入口：两点画窗（窗框+中线，三线窗符号）。
p1/p2: 窗洞两端点。th: 墙厚（nil 取 240）。"
  "图元 ename 列表；参数缺失或窗洞过窄返回 nil。"
  "(at-arch:ai-win '(0 0) '(1500 0) 240)"
  (if (or (null p1) (null p2) (< (distance p1 p2) 10))
      (progn (princ "ai-win: 参数缺失或窗洞过窄。") nil)
      (progn
        (if (null th) (setq th 240))
        (setq layer (at-arch:set-layer *at-arch:layer-window* 5))
        (setq res (at-arch:win-geo (at-arch:2d p1) (at-arch:2d p2)
                   th layer))
        (if res
            (progn
              (princ (strcat "\n画窗完成，" (itoa (length res)) " 个图元。"))
              res)
            nil))))

(defun at-arch:win (/ p1 p2 th)
  "两点画窗：输入窗洞两端点与墙厚。"
  "无"
  "示例: 运行命令后按提示输入"
  (if (setq p1 (getpoint "\n窗洞起点:"))
      (if (setq p2 (getpoint p1 "\n窗洞终点:"))
          (progn
            (setq th (getint "\n墙厚<240>:"))
            (if (null th) (setq th 240))
            (command "_.UNDO" "Begin")
            (at-arch:ai-win p1 p2 th)
            (command "_.UNDO" "End"))))
  (princ))

(defun at-arch:ai-hole-door (ents pt width th side leaves / layer data
                                       d i n a b cc c best cs c-mid dir
                                       p1 p2 ext j1a j1b j2a j2b pieces
                                       res e l r)
  "AI 入口：墙上开门（在双线墙上切出洞口并画门）。
ents: 墙线（LINE/LWPOLYLINE，双线墙）ename 列表或选择集。
pt: 墙上靠近开门中心的一点。
width: 门宽（nil 取 900）。t: 墙厚（nil 取 240）。
side: 开启方向 1/-1（nil 取 1）。leaves: 1 单扇 2 双扇（nil 取 1）。"
  "图元 ename 列表（新墙线+门）；无有效墙线返回 nil。"
  "(at-arch:ai-hole-door (ssget) '(1800 1200) 900 240 1 1)"
  (if (or (null ents) (null pt))
      (progn (princ "ai-hole-door: 参数缺失。") nil)
      (progn
        (if (null th) (setq th 240))
        (if (null width) (setq width 900))
        (if (null side) (setq side 1))
        (if (null leaves) (setq leaves 1))
        (if (null entity:getdxf) (require 'entity:*))
        (setq layer (at-arch:ensure-layer *at-arch:layer-door* 4))
        (setq data nil)
        (foreach e (at-arch:ent-list ents)
          (if (and (at-arch:alive-p e) (at-arch:ent-pts e))
              (setq data (cons (list e (at-arch:ent-pts e)) data))))
        (if (null data)
            (progn (princ "ai-hole-door: 没有有效的墙线。") nil)
            (progn
              ;; 每条墙线上离 pt 最近的点（及其线段方向）
              (setq best nil)
              (setq cs nil)
              (foreach d data
                (setq i 0)
                (setq n (1- (length (cadr d))))
                (setq c nil)
                (while (< i n)
                  (setq a (nth i (cadr d)))
                  (setq b (nth (1+ i) (cadr d)))
                  (setq cc (at-arch:pt-seg pt a b))
                  (if (or (null c) (< (car cc) (car c)))
                      (setq c (list a b cc)))
                  (setq i (1+ i)))
                (if c
                    (progn
                      (setq cs (cons (cadr (caddr c)) cs))
                      (if (null best)
                          (setq best (list (car d) (car c) (cadr c)))))))
              (if (null best)
                  (progn (princ "ai-hole-door: 无法定位墙线。") nil)
                  (progn
                    (setq c-mid nil)
                    (foreach p cs
                      (if c-mid
                          (setq c-mid (at-arch:vadd c-mid p))
                          (setq c-mid (list (car p) (cadr p)))))
                    (setq c-mid (list (/ (car c-mid) (length cs))
                                       (/ (cadr c-mid) (length cs))))
                    (setq dir (at-arch:normal (cadr best) (caddr best)))
                    (setq p1 (at-arch:vadd c-mid
                            (at-arch:vscale dir (/ width -2.0))))
                    (setq p2 (at-arch:vadd c-mid
                            (at-arch:vscale dir (/ width 2.0))))
                    ;; 两条门垛切割线（垂直于墙线）
                    (setq ext (+ (/ th 2.0) 500.0))
                    (setq j1a (at-arch:vadd p1 (at-arch:vscale
                             (at-arch:normal (cadr best) (caddr best))
                             (- ext))))
                    (setq j1b (at-arch:vadd p1 (at-arch:vscale
                             (at-arch:normal (cadr best) (caddr best))
                             ext)))
                    (setq j2a (at-arch:vadd p2 (at-arch:vscale
                             (at-arch:normal (cadr best) (caddr best))
                             (- ext))))
                    (setq j2b (at-arch:vadd p2 (at-arch:vscale
                             (at-arch:normal (cadr best) (caddr best))
                             ext)))
                    (setq res nil)
                    (foreach d data
                      (if (setq pieces (at-arch:split-poly
                              (cadr d) j1a j1b j2a j2b))
                          (progn
                            (if (at-arch:alive-p (car d))
                                (entdel (car d)))
                            (if (at-arch:alive-p (car d))
                                (setq l (entity:getdxf (car d) 8))
                                (setq l nil))
                            (if l
                                (setq l (at-arch:ensure-layer l nil))
                                (setq l "0"))
                            (foreach r pieces
                              (setq res (append res
                                       (list (at-arch:pline r 0 l))))))))
                    (if (setq res (append res (at-arch:door-geo
                              (at-arch:2d p1) (at-arch:2d p2)
                              th side leaves layer)))
                        (progn
                          (princ (strcat "\n墙上开门完成，"
                                (itoa (length res)) " 个图元。"))
                          res)
                        nil))))))))

(defun at-arch:hole-door (/ ss pt w th kw side)
  "墙上开门：框选双线墙，指定开门中心点，按门宽切墙并画门。"
  "无"
  "示例: 运行命令后按提示输入"
  (if (setq ss (ssget '((0 . "LINE LWPOLYLINE"))))
      (if (setq pt (getpoint "\n开门中心(在墙上取点):"))
          (progn
            (setq w (getint "\n门宽<900>:"))
            (if (null w) (setq w 900))
            (setq th (getint "\n墙厚<240>:"))
            (if (null th) (setq th 240))
            (setq kw (getkword "\n开启方向: 左[L]/右[R]<L>:"))
            (setq side (if (eq kw "R") -1 1))
            (command "_.UNDO" "Begin")
            (at-arch:ai-hole-door ss pt w th side 1)
            (command "_.UNDO" "End"))))
  (princ))

(defun at-arch:ai-win-text (ents label / tt res i e bb center layer s
                                       prefix cnt n nm)
  "AI 入口：门窗编号。在每个选中门窗实体的中心放置编号文字。
ents: ename 列表或选择集（门窗实体）。
label: 编号字符串（如 \"M1\"）；nil 时按图层自动编号：
       DOOR 层=>M1...，WINDOW 层=>C1...，其他=>N1...。"
  "返回文字 ename 列表；未选择实体或没有有效门窗实体返回 nil。"
  "(at-arch:ai-win-text (ssget \"_X\" '((8 . \"DOOR,WINDOW\"))) nil)"
  (if (null ents)
      (progn (princ "ai-win-text: 未选择实体。") nil)
      (progn
        (if (null entity:getdxf) (require 'entity:*))
        (setq res nil)
        (setq cnt nil)
        (foreach e (at-arch:ent-list ents)
          (if (and (at-arch:alive-p e) (setq bb (at-arch:bbox (list e))))
              (progn
                (setq center (list (/ (+ (car (car bb)) (car (cadr bb)))
                                      2.0)
                                   (/ (+ (cadr (car bb))
                                         (cadr (cadr bb))) 2.0)))
                (setq layer (entity:getdxf e 8))
                (if (null layer) (setq layer "0"))
                (at-arch:del-near center (at-arch:ts 500) layer)
                (if (null label)
                    (progn
                      (setq s (strcase layer))
                      (if (or (at-arch:str-contain-p s "DOOR")
                              (at-arch:str-contain-p s "门"))
                          (setq prefix "M")
                          (if (or (at-arch:str-contain-p s "WINDOW")
                                  (at-arch:str-contain-p s "窗"))
                              (setq prefix "C")
                              (setq prefix "N")))
                      (setq cnt (if (assoc prefix cnt)
                                    cnt
                                    (cons (list prefix 0) cnt)))
                      (setq n (assoc prefix cnt))
                      (setq cnt (at-arch:setn cnt (position n cnt)
                                 (list (car n) (1+ (cadr n)))))
                      (setq nm (strcat prefix
                                 (itoa (cadr (assoc prefix cnt)))))
                    (setq nm label))
                (if (setq tt (at-arch:text nm center
                          (at-arch:ts 250) 0 "M" layer))
                    (setq res (cons tt res))))))
        (if res
            (progn
              (princ (strcat "\n门窗编号完成，" (itoa (length res))
                    " 个编号。"))
              (reverse res))
            (progn
              (princ "ai-win-text: 没有有效的门窗实体。")
              nil))))))

(defun at-arch:win-text (/ sel e s)
  "门窗编号：逐个点选门窗实体并输入编号（回车自动编号）。"
  "无"
  "示例: 运行命令后点选实体"
  (command "_.UNDO" "Begin")
  (while (setq sel (entsel "\n选择门窗实体(回车结束):"))
    (setq s (getstring T "\n输入编号(如 M1,回车自动):"))
    (if (eq s "")
        (at-arch:ai-win-text (list (car sel)) nil)
        (at-arch:ai-win-text (list (car sel)) s)))
  (command "_.UNDO" "End")
  (princ))

(defun at-arch:parse-win-code (s / s2 n)
  "从门窗编号解析宽/高（mm）：\"M0921\"=>(900 2100)，
  \"M0921-1\" 同理；C1524=>(1500 2400)。无法解析返回 nil。"
  "list/nil"
  "(at-arch:parse-win-code \"M0921\")"
  (if (and s (>= (strlen s) 5)
           (or (equal (substr (strcase s) 1 1) "M")
               (equal (substr (strcase s) 1 1) "C")))
      (progn
        (setq s2 (substr (strcase s) 2 4))
        (if (vl-every
             (function (lambda (c)
                (and (>= c 48) (<= c 57))))
             (vl-string->list s2))
          (progn
            (setq n (read s2))
            (list (* 100 (fix (/ n 100))) (* 100 (rem n 100))))
          nil))
      nil))

(defun at-arch:ai-win-list (ents / texts res e s bb c ss2 w h code r
                                       rows i p1 p2)
  "AI 入口：生成门窗表数据（统计门窗编号与尺寸）。
ents: TEXT 实体 ename 列表或选择集；nil 时自动扫描全图 M*/C* 编号。
每个编号在 2500 范围内找 DOOR/WINDOW 层门窗实体取其包围盒尺寸；
编号自带尺寸（如 M0921）时优先采用编号值。"
  "((编号 宽 高 数量) ...)；没有门窗编号返回 nil。"
  "(at-arch:ai-win-list nil)"
  (progn
    (if (null entity:getdxf) (require 'entity:*))
    (if ents
        (setq texts (at-arch:ent-list ents))
        (progn
          (setq texts nil)
          (if (setq ss (ssget "x" '((0 . "TEXT"))))
              (progn
                (setq i 0)
                (while (< i (sslength ss))
                  (setq texts (cons (ssname ss i) texts))
                  (setq i (1+ i)))))))
    (setq res nil)
    (foreach e texts
      (if (and (at-arch:alive-p e) (setq s (entity:getdxf e 1))
               (wcmatch (strcase s) "[MC]*"))
          (progn
            (setq bb (at-arch:bbox (list e)))
            (if bb
                (progn
                  (setq c (list (/ (+ (car (car bb)) (car (cadr bb)))
                                   2.0)
                                 (/ (+ (cadr (car bb)) (cadr (cadr bb)))
                                   2.0)))
                  (setq w nil)
                  (setq h nil)
                  (setq p1 (list (- (car c) 2500.0) (- (cadr c) 2500.0) 0.0)
                        p2 (list (+ (car c) 2500.0) (+ (cadr c) 2500.0) 0.0))
                  (if (setq ss2 (ssget "C" p1 p2
                            (list (cons 0 "LWPOLYLINE LINE CIRCLE")
                                  (cons 8 "DOOR,WINDOW,门*,窗*"))))
                      (progn
                        (setq bb (at-arch:bbox
                                  (at-arch:ent-list ss2)))
                        (if bb
                            (progn
                              (setq w (max (- (car (cadr bb))
                                       (car (car bb)))
                                (- (cadr (cadr bb)) (cadr (car bb)))))
                              (setq h (min (- (car (cadr bb))
                                       (car (car bb)))
                                (- (cadr (cadr bb)) (cadr (car bb)))))))))
                  (if (setq code (at-arch:parse-win-code s))
                      (progn
                        (setq w (car code))
                        (setq h (cadr code))))
                  (setq r (assoc (strcase s) res))
                  (if r
                      (setq res (at-arch:setn res
                                 (position r res)
                                 (list (car r) w h
                                       (1+ (cadddr r)))))
                      (setq res (cons (list (strcase s) w h 1) res))))))))
    (if res
        (progn
          (setq res (vl-sort res
                 (function (lambda (a b) (wcmatch (car a) (car b))))))
          (princ (strcat "\n门窗表统计完成，" (itoa (length res)) " 种。"))
          res)
        (progn
          (princ "ai-win-list: 没有找到门窗编号。")
          nil))))

(defun at-arch:win-list (/ ss rows p)
  "门窗表：扫描门窗编号文字，统计尺寸与数量，生成表格。"
  "无"
  "示例: 运行命令后框选编号文字（或不选扫描全图）"
  (setq ss (ssget '((0 . "TEXT"))))
  (if (setq rows (at-arch:ai-win-list ss))
      (if (setq p (getpoint "\n门窗表放置位置(左下角):"))
          (progn
            (command "_.UNDO" "Begin")
            (at-arch:draw-table
             p "门窗表"
             (list "编号" "宽" "高" "数量")
             (mapcar
              (function (lambda (r)
                 (list (car r)
                       (if (cadr r) (at-arch:str (cadr r)) "-")
                       (if (caddr r) (at-arch:str (caddr r)) "-")
                       (cadddr r))))
              rows)))
            (command "_.UNDO" "End")))
  (princ))

;;; ---------------------------------------------------------------
;; ---- perf 兼容层：老 base 无 perf 时安静降级 ----
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
;; ---------------------------------------------------------------------------

;;; 一键孔洞 / 洞口-孔洞切换（2026-11-30）
;;; ---------------------------------------------------------------

(@:define-config '@arch:hole-layer "A-洞口" "洞口/孔洞标识图层。")
(@:define-config '@arch:hole-hatch "ANSI31" "洞口标识填充图案。")

(defun at-arch:hole-points (pt width th shape ang / d n hw ht)
  "洞口闭合点表（矩形）；shape=CIRCLE 时返回 nil。ang 为墙方向（弧度）。"
  "点表或 nil"
  "(at-arch:hole-points '(0 0) 900 240 \"RECT\" 0.0)"
  (if (= (strcase (if shape shape "RECT")) "CIRCLE")
      nil
      (progn
        (setq ang (if (numberp ang) ang 0.0)
              d (list (cos ang) (sin ang))
              n (list (- (sin ang)) (cos ang))
              hw (/ width 2.0)
              ht (/ th 2.0))
        (list (at-arch:vadd pt (at-arch:vadd (at-arch:vscale d hw)
                                             (at-arch:vscale n ht)))
              (at-arch:vadd pt (at-arch:vadd (at-arch:vscale d (- hw))
                                             (at-arch:vscale n ht)))
              (at-arch:vadd pt (at-arch:vadd (at-arch:vscale d (- hw))
                                             (at-arch:vscale n (- ht))))
              (at-arch:vadd pt (at-arch:vadd (at-arch:vscale d hw)
                                             (at-arch:vscale n (- ht))))))))

(defun at-arch:hole-geom (ents pt / data e d i n a b cc c cs best c-mid
                                   dir nrm l)
  "由墙线求洞口中心/方向/法向/墙线数据，返回 (center dir normal data)。"
  "list 或 nil"
  "(at-arch:hole-geom (ssget) '(1800 0))"
  (setq data nil)
  (foreach e (at-arch:ent-list ents)
    (if (and (at-arch:alive-p e) (setq d (at-arch:ent-pts e)))
        (setq data (cons (list e d) data))))
  (if (null data)
      (progn (princ "\nat-arch: 没有有效墙线。") nil)
      (progn
        (setq cs nil best nil)
        (foreach d data
          (setq i 0 n (1- (length (cadr d))) c nil)
          (while (< i n)
            (setq a (nth i (cadr d))
                  b (nth (1+ i) (cadr d))
                  cc (at-arch:pt-seg pt a b))
            (if (or (null c) (< (car cc) (car c)))
                (setq c (list a b cc)))
            (setq i (1+ i)))
          (if c
              (progn
                (setq cs (cons (cadr (caddr c)) cs))
                (if (null best) (setq best (list (car d) (car c) (cadr c)))))))
        (if (null best)
            (progn (princ "\nat-arch: 无法定位墙线。") nil)
            (progn
              (setq c-mid nil)
              (foreach p cs
                (if c-mid
                    (setq c-mid (at-arch:vadd c-mid p))
                    (setq c-mid (list (car p) (cadr p)))))
              (setq c-mid (list (/ (car c-mid) (length cs))
                                 (/ (cadr c-mid) (length cs))))
              (setq l (distance (cadr best) (caddr best)))
              (setq dir (if (< l 1e-9)
                            '(1 0)
                            (at-arch:vscale (at-arch:vec (cadr best)
                                                          (caddr best))
                                            (/ 1.0 l))))
              (setq nrm (at-arch:normal (cadr best) (caddr best)))
              (list c-mid dir nrm data))))))

(defun at-arch:ai-hole-cut (ents pt width th shape
                            / geom c dir nrm data ext p1 p2 j1a j1b j2a j2b
                              pieces res d l t0)
  "AI 入口：在双线墙上切矩形/圆形洞口，返回新墙线表。
width: 洞口宽（圆为直径）；th: 墙厚；shape: RECT/CIRCLE。"
  "ename 表或 nil"
  "(at-arch:ai-hole-cut (ssget) '(1800 0) 900 240 \"RECT\")"
  (setq t0 (@:perf-now))
  (setq geom (at-arch:hole-geom ents pt))
  (if (null geom)
      nil
      (progn
        (setq c (car geom) dir (cadr geom) nrm (caddr geom)
              data (cadddr geom)
              ext (+ (/ (if (numberp th) th 240) 2.0) 500.0)
              p1 (at-arch:vadd c (at-arch:vscale dir (/ width -2.0)))
              p2 (at-arch:vadd c (at-arch:vscale dir (/ width 2.0)))
              j1a (at-arch:vadd p1 (at-arch:vscale nrm (- ext)))
              j1b (at-arch:vadd p1 (at-arch:vscale nrm ext))
              j2a (at-arch:vadd p2 (at-arch:vscale nrm (- ext)))
              j2b (at-arch:vadd p2 (at-arch:vscale nrm ext))
              res nil)
        (foreach d data
          (if (setq pieces (at-arch:split-poly (cadr d) j1a j1b j2a j2b))
              (progn
                (setq l (if (at-arch:alive-p (car d))
                            (entity:getdxf (car d) 8)
                            nil))
                (if (at-arch:alive-p (car d)) (entdel (car d)))
                (foreach p pieces
                  (setq res (append res
                                    (list (at-arch:pline p 0 (if l l "0")))))))))
        (if res
            (progn (@:perf-record "at-arch:hole-cut" (- (@:perf-now) t0))
                   (princ (strcat "\n洞口切墙完成，" (itoa (length res))
                                  " 段墙线。"))
                   res)
            (progn (princ "\nat-arch: 切墙失败。") nil)))))

(defun at-arch:ai-hole-mark (pt width th shape layer hatch-p ang
                             / lay pts b d1 d2 c r res h t0)
  "AI 入口：画洞口/孔洞标识（矩形闭合线+对角线，或圆+十字线），返回图元表。
hatch-p 为 T 时尝试加填充；ang 为矩形旋转角（弧度）。"
  "ename 表或 nil"
  "(at-arch:ai-hole-mark '(0 0) 900 240 \"RECT\" nil nil 0.0)"
  (setq t0 (@:perf-now))
  (setq shape (strcase (if shape shape "RECT"))
        lay (if (and (= 'str (type layer)) (/= layer ""))
                layer
                (@:get-config '@arch:hole-layer)))
  (if (and lay (/= lay "") (not (at-arch:layer-exists-p lay)))
      (at-arch:ensure-layer lay 7))
  (if (= shape "CIRCLE")
      (progn
        (setq r (/ width 2.0)
              c (entity:make-circle (list (car pt) (cadr pt) 0.0) r)
              d1 (entity:make-line
                   (list (- (car pt) r) (cadr pt) 0.0)
                   (list (+ (car pt) r) (cadr pt) 0.0))
              d2 (entity:make-line
                   (list (car pt) (- (cadr pt) r) 0.0)
                   (list (car pt) (+ (cadr pt) r) 0.0))
              res (list c d1 d2))
        (foreach e res (if e (entity:putdxf e 8 lay))))
      (progn
        (setq pts (at-arch:hole-points pt width th shape ang)
              b (at-arch:pline pts 1 lay)
              d1 (entity:make-line
                   (list (car (nth 0 pts)) (cadr (nth 0 pts)) 0.0)
                   (list (car (nth 2 pts)) (cadr (nth 2 pts)) 0.0))
              d2 (entity:make-line
                   (list (car (nth 1 pts)) (cadr (nth 1 pts)) 0.0)
                   (list (car (nth 3 pts)) (cadr (nth 3 pts)) 0.0))
              res (list b d1 d2))
        (foreach e (list d1 d2) (if e (entity:putdxf e 8 lay)))))
  (if (and hatch-p b)
      (progn
        (setq h (vl-catch-all-apply
                  'entity:addhatch
                  (list (list b) nil (@:get-config '@arch:hole-hatch))))
        (if (not (vl-catch-all-error-p h))
            (progn
              (vl-catch-all-apply 'vla-evaluate (list h))
              (setq res (append res (list (vlax-vla-object->ename h))))))))
  (if res
      (progn (@:perf-record "at-arch:hole-mark" (- (@:perf-now) t0))
             (princ (strcat "\n洞口标识完成，" (itoa (length res))
                            " 个图元。"))
             res)
      (progn (princ "\nat-arch: 标识创建失败。") nil)))

(defun at-arch:ai-hole (ents pt width th shape mode
                        / geom cut mark ang)
  "AI 入口：一键孔洞。mode: MARK 只标识 / CUT 只切墙 / BOTH 切墙+标识。
返回图元表；shape: RECT/CIRCLE。"
  "ename 表或 nil"
  "(at-arch:ai-hole (ssget) '(1800 0) 900 240 \"RECT\" \"BOTH\")"
  (setq mode (strcase (if mode mode "MARK")))
  (setq geom (at-arch:hole-geom ents pt))
  (setq ang (if geom
                (angle '(0 0) (cadr geom))
                0.0))
  (setq cut (if (or (= mode "CUT") (= mode "BOTH"))
                (at-arch:ai-hole-cut ents pt width th shape)))
  (setq mark (if (or (= mode "MARK") (= mode "BOTH"))
                 (at-arch:ai-hole-mark pt width th shape nil nil ang)))
  (cond
    ((and cut mark) (append cut mark))
    (cut cut)
    (mark mark)
    (t nil)))

(defun at-arch:ai-hole-toggle (ents / lst e o vis n)
  "AI 入口：切换洞口标识的可见性（可逆），返回切换个数。"
  "整数"
  "(at-arch:ai-hole-toggle (pickset:to-list (ssget)))"
  (setq lst (at-arch:ent-list ents) n 0)
  (foreach e lst
    (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
    (if (not (vl-catch-all-error-p o))
        (progn
          (setq vis (vl-catch-all-apply 'vla-get-visible (list o)))
          (if (not (vl-catch-all-error-p vis))
              (progn
                (vl-catch-all-apply
                  'vla-put-visible
                  (list o (if (= vis :vlax-true) :vlax-false :vlax-true)))
                (setq n (1+ n)))))))
  (princ (strcat "\n已切换 " (itoa n) " 个标识的可见性。"))
  n)

(defun at-arch:hole (/ ss pt w th shape mode)
  "交互入口：一键孔洞（矩形/圆形，洞口标识/孔洞切墙）。"
  "ename 表或 nil"
  "(at-arch:hole)"
  (@:prompt "一键孔洞：选双线墙，点洞口中心，输入宽/墙厚，选择表示。")
  (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE"))))
      (if (setq pt (getpoint "\n洞口中心(在墙上取点): "))
          (progn
            (setq w (getreal "\n洞口宽 <900>: "))
            (if (null w) (setq w 900.0))
            (setq th (getreal "\n墙厚 <240>: "))
            (if (null th) (setq th 240.0))
            (initget "Rect Circle")
            (setq shape (getkword "\n形状 [矩形(R)/圆形(C)] <矩形>: "))
            (if (null shape) (setq shape "Rect"))
            (initget "Mark Cut Both Toggle")
            (setq mode (getkword
                         "\n表示 [洞口(M)/孔洞(C)/两者(B)/切换(T)] <洞口>: "))
            (if (null mode) (setq mode "Mark"))
            (if (= mode "Toggle")
                (progn
                  (princ "\n请选择要切换的洞口标识。")
                  (at-arch:ai-hole-toggle (ssget))
                  nil)
                (progn
                  (command "_.UNDO" "Begin")
                  (setq ss (at-arch:ai-hole ss pt w th
                                            (strcase shape) (strcase mode)))
                  (command "_.UNDO" "End")
                  ss))))
      (progn (princ "\n未选择墙线。") nil))
  (princ))

(defun c:hole ()
  "命令入口：一键孔洞。"
  (at-arch:hole)
  (princ))
