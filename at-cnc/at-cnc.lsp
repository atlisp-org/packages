;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defpackage :@cnc
  (:use :cl)
)
(defpackage :at-cnc
  (:use :cl)
  (:export :ai-profile-section :profile-section)
  )
(@:define-config '@cnc::init 0 "首行是否加载初始化指令")
(@:define-config '@cnc::units 0.001  "加工精细度，即最小精度，单位为mm,默认为0.001 即1微米")
(@:define-config '@cnc::r  6.0  "刀具直径，生成刀路时将从成品边界偏移半个直径。")
(@:define-config '@cnc::motor-speed 4000 "主轴马达转速")
(@:define-config '@cnc::f 50  "进给速率")
(@:define-config '@cnc::f-u 1.0  "U轴进给速率，该项值可与主轴马达转速配合设置")
(@:define-config '@cnc::cutter-compensation-left 0 "刀具左补偿值")
(@:define-config '@cnc::cutter-compensation-right 0 "刀具右补偿值")
(@:define-config '@cnc::chopping 0 "工作时是否加冲程")
(@:define-config '@cnc::chopping-pause 10.0 "冲程前暂停时间")
(@:define-config '@cnc::k-thickness 0.3 "扩孔厚度")
(@:define-config '@cnc::k-times  30 "扩孔次数")
(@:define-config '@cnc::rub-times 3 "磨孔次数")
(@:define-config '@cnc::rub-f  300 "磨孔进给速率")
(@:define-config '@cnc::U-axis 1  "是否有U轴")
(@:define-config '@cnc::umotor-speed 800 "U轴马达转速")
(@:define-config '@cnc::to-origin 1  "完成后是否回库")
(@:define-config '@cnc::thickness 10.0 "要加工工件的厚度，如果设定了曲线厚度，则采用曲线厚度值")
(@:define-config '@cnc::layer-route "CNC_ROUTE" "生成的中心轴刀路曲线所在图层")
(@:define-config '@cnc::candle "" "Candle 文件路径，用于打开新生成的 nc 文件")
(@:define-config '@cnc::nc-files "CNC" "生成的NC 文件路径")
(@:define-config '@cnc::syntek 0 "SYNTEK CE系统，U轴最大行程为2.0")
(@:define-config '@cnc::post "auto" "后处理器：auto(自动: syntek=1 用 SYNTEK，否则通用)/syntek/generic/candle")
(@:define-config '@cnc::preview 1 "生成 NC 前是否用 dyndraw 预览刀路并估算加工时长")
(@:define-config '@cnc::surface-samples 24 "斜面/鼓面轮廓采样分段数（曲面加工刀路沿轮廓的采样段数）")
(@:define-config '@cnc::surface-height 5.0 "斜面/鼓面相对基准面的高度差(mm)")

;; 后处理器注册表：字符串键 alist（避免使用未引用的 :key 关键字）
;; 各后处理器可配置:
;;   init       初始化指令行
;;   approach-z 初始抬刀高度
;;   retract-z  程序结束/退刀高度
;;   u-sub      U 轴是否使用子程序 M98P1111L（SYNTEK）
;;   u-pause    换 U 轴半径时是否 M00 暂停对刀
;;   chopping   是否支持 M100/M101 冲程指令
(setq at-cnc:*posts*
  (list
   (cons "SYNTEK"
         (list (cons "label" "SYNTEK CE")
               (cons "init" "G71G94G80G90G40G49G50G69")
               (cons "approach-z" "Z0.0")
               (cons "retract-z" "Z0.0")
               (cons "u-sub" T)
               (cons "u-pause" T)
               (cons "chopping" T)))
   (cons "GENERIC"
         (list (cons "label" "通用")
               (cons "init" "G71G94G80G90G40G49G50G69")
               (cons "approach-z" "Z30.0")
               (cons "retract-z" "Z10.0")
               (cons "u-sub" nil)
               (cons "u-pause" nil)
               (cons "chopping" T)))
   (cons "CANDLE"
         (list (cons "label" "Candle")
               (cons "init" "G21 G90 G17")
               (cons "approach-z" "Z30.0")
               (cons "retract-z" "Z10.0")
               (cons "u-sub" nil)
               (cons "u-pause" nil)
               (cons "chopping" nil)))))

(defun at-cnc::post-resolve (post syntek / p)
  "根据 post 配置与旧版 syntek 开关解析后处理器名称（大写）。
post 为 nil/空/auto 时按旧版 syntek 开关：1→SYNTEK，否则 GENERIC。"
  (setq p (strcase (if (stringp post) (vl-string-trim " \t" post) "")))
  (cond
    ((= p "SYNTEK") "SYNTEK")
    ((= p "GENERIC") "GENERIC")
    ((= p "CANDLE") "CANDLE")
    ((or (= p "") (= p "AUTO"))
     (if (= 1 syntek) "SYNTEK" "GENERIC"))
    (t "GENERIC"))
  )
(defun at-cnc::post-name ()
  "返回当前生效的后处理器名称（大写）。"
  (at-cnc::post-resolve (@:get-config '@cnc::post) (@:get-config '@cnc::syntek)))
(defun at-cnc::post-spec ()
  "返回当前后处理器的配置 alist。"
  (cdr (assoc (at-cnc::post-name) at-cnc:*posts*)))
(defun at-cnc::post-get (key / v)
  "读取当前后处理器配置项 KEY（字符串）。"
  (setq v (assoc key (at-cnc::post-spec)))
  (if v (cdr v)))


;; ==================== F4 加工预览 ====================
;; 纯逻辑解析 G 代码并估算路径长度/加工时间；预览前先输出到临时文件，
;; 确认后再写入正式 NC 文件，可用 @cnc::preview=0 关闭交互预览。

(defun at-cnc::gcode-tokenize (line / i n c cur toks)
  "内部：拆分一行 G 代码为记号列表（忽略括号与分号注释）。"
  (setq i 1
        n (strlen line)
        cur ""
        toks nil)
  (while (<= i n)
    (setq c (substr line i 1))
    (cond
      ((or (= c " ") (= c "\t") (= c "\r") (= c "\n"))
       (if (/= cur "")
           (setq toks (cons cur toks)
                 cur "")))
      ((= c ";")
       (setq i n))
      ((= c "(")
       (while (and (<= i n) (/= (substr line i 1) ")"))
         (setq i (1+ i))))
      (t
       (setq cur (strcat cur c))))
    (setq i (1+ i)))
  (if (/= cur "")
      (setq toks (cons cur toks)))
  (reverse toks))

(defun at-cnc::gcode-segments (lines / segs x y f motion nx ny ti tj tr
                               tok code val new-motion tx ty seg-len
                               rad cx cy ccw ang1 ang2 sweep full h ux uy
                               mx my sign secs seg ln)
  "内部：解析 G 代码行列表为路径段表（仅 XY 平面，忽略 Z 轴位移）。
返回字符串键 alist 列表：type(rapid/line/arc)、from、to、center、radius、
length、feed、seconds、ccw、full。"
  (setq x 0.0
        y 0.0
        f 0.0
        motion nil
        segs nil)
  (foreach ln lines
    (setq nx nil
          ny nil
          ti nil
          tj nil
          tr nil
          new-motion nil)
    (foreach tok (at-cnc::gcode-tokenize ln)
      (setq code (strcase (substr tok 1 1))
            val (atof (substr tok 2)))
      (cond
        ((= code "G")
         (cond
           ((equal val 0.0 1e-9) (setq new-motion 0))
           ((equal val 1.0 1e-9) (setq new-motion 1))
           ((equal val 2.0 1e-9) (setq new-motion 2))
           ((equal val 3.0 1e-9) (setq new-motion 3))))
        ((= code "F")
         (if (> val 0.0) (setq f val)))
        ((= code "X") (setq nx val))
        ((= code "Y") (setq ny val))
        ((= code "I") (setq ti val))
        ((= code "J") (setq tj val))
        ((= code "R") (setq tr val))))
    (if new-motion (setq motion new-motion))
    (if (and motion (or nx ny))
        (progn
          (setq tx (if nx nx x)
                ty (if ny ny y)
                seg-len (sqrt (+ (* (- tx x) (- tx x))
                                 (* (- ty y) (- ty y)))))
          (cond
            ((= motion 0)
             (if (> seg-len 1e-12)
                 (setq segs
                       (cons
                        (list (cons "type" "rapid")
                              (cons "from" (list x y))
                              (cons "to" (list tx ty))
                              (cons "length" seg-len)
                              (cons "feed" f)
                              (cons "seconds" (if (> f 0.0) (* 60.0 (/ seg-len f)) 0.0)))
                        segs))))
            ((= motion 1)
             (if (> seg-len 1e-12)
                 (progn
                   (setq secs (if (> f 0.0) (* 60.0 (/ seg-len f)) 0.0))
                   (setq segs
                         (cons
                          (list (cons "type" "line")
                                (cons "from" (list x y))
                                (cons "to" (list tx ty))
                                (cons "length" seg-len)
                                (cons "feed" f)
                                (cons "seconds" secs))
                          segs)))))
            ((or (= motion 2) (= motion 3))
             (setq ccw (= motion 3)
                   cx nil
                   cy nil
                   rad nil
                   full nil)
             (cond
               ((or ti tj)
                (setq cx (+ x (if ti ti 0.0))
                      cy (+ y (if tj tj 0.0))
                      rad (sqrt (+ (* (- x cx) (- x cx))
                                   (* (- y cy) (- y cy))))))
               (tr
                (setq rad (abs tr))
                (if (< seg-len 1e-12)
                    (setq full T
                          cx x
                          cy y)
                  (progn
                    (if (> seg-len (* 2.0 rad))
                        (setq rad (/ seg-len 2.0)))
                    (setq h (sqrt (max 0.0 (- (* rad rad)
                                              (* 0.25 seg-len seg-len))))
                          mx (/ (+ x tx) 2.0)
                          my (/ (+ y ty) 2.0)
                          ux (- (/ (- ty y) seg-len))
                          uy (/ (- tx x) seg-len)
                          sign (* (if ccw 1.0 -1.0)
                                  (if (< tr 0.0) -1.0 1.0))
                          cx (+ mx (* ux h sign))
                          cy (+ my (* uy h sign)))))))
             (if (and rad (> rad 0.0))
                 (progn
                   (if (or full (< seg-len 1e-12))
                       (progn
                         (setq sweep (* 2.0 pi)
                               seg-len (* 2.0 pi rad)
                               full T)
                         ;; 完整圆：以起点作为圆心会退化，改用 (x+rad,y) 仅作占位
                         (if (null cx) (setq cx (+ x rad) cy y)))
                     (progn
                       (setq ang1 (angle (list cx cy) (list x y))
                             ang2 (angle (list cx cy) (list tx ty)))
                       (if ccw
                           (progn
                             (setq sweep (- ang2 ang1))
                             (while (< sweep 0.0) (setq sweep (+ sweep (* 2.0 pi)))))
                         (progn
                           (setq sweep (- ang1 ang2))
                           (while (< sweep 0.0) (setq sweep (+ sweep (* 2.0 pi))))))
                       (if (<= sweep 1e-12) (setq sweep (* 2.0 pi)))
                       (setq seg-len (* rad sweep))))
                   (setq secs (if (> f 0.0) (* 60.0 (/ seg-len f)) 0.0)
                         seg (list (cons "type" "arc")
                                   (cons "from" (list x y))
                                   (cons "to" (list tx ty))
                                   (cons "center" (list cx cy))
                                   (cons "radius" rad)
                                   (cons "length" seg-len)
                                   (cons "feed" f)
                                   (cons "seconds" secs)
                                   (cons "ccw" ccw)))
                   (if full (setq seg (cons (cons "full" T) seg)))
                   (setq segs (cons seg segs))))))
          (setq x tx
                y ty))))
  (reverse segs))

(defun at-cnc::gcode-stats (lines / segs dist secs moves)
  "估算 G 代码列表的切削路径长度（mm）与加工时间（秒，不含 G00 快移）。
返回字符串键 alist：length / seconds / moves。"
  (setq segs (at-cnc::gcode-segments lines)
        dist 0.0
        secs 0.0
        moves 0)
  (foreach seg segs
    (if (/= "rapid" (cdr (assoc "type" seg)))
        (setq dist (+ dist (cdr (assoc "length" seg)))
              secs (+ secs (cdr (assoc "seconds" seg)))
              moves (1+ moves))))
  (list (cons "length" dist)
        (cons "seconds" secs)
        (cons "moves" moves)))

(defun at-cnc::pad2 (n)
  "内部：整数补零到两位。"
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun at-cnc::format-duration (secs / total h m s)
  "把秒数格式化为 HH:MM:SS 字符串。"
  (if (or (not (numberp secs)) (< secs 0.0)) (setq secs 0.0))
  (setq total (fix (+ secs 0.5))
        h (/ total 3600)
        m (/ (rem total 3600) 60)
        s (rem total 60))
  (strcat (at-cnc::pad2 h) ":" (at-cnc::pad2 m) ":" (at-cnc::pad2 s)))

(defun at-cnc::gcode-read-lines (filename / fp lines ln)
  "读取文本文件为行列表，失败返回 nil。"
  (if (setq fp (open filename "r"))
      (progn
        (while (setq ln (read-line fp))
          (setq lines (cons ln lines)))
        (close fp)
        (reverse lines))))

(defun at-cnc::gcode-preview-ents (lines base / segs ents typ p1 p2 cen rad
                                    full ccw bx by e)
  "由 G 代码列表生成临时刀路图元（供 ui:dyndraw 预览），返回 ename 列表。
仅绘制 G01/G02/G03 切削段；坐标叠加 BASE 偏移，失败返回 nil。"
  (if (null entity:make-line) (require 'entity:*))
  (setq bx (if base (car base) 0.0)
        by (if base (cadr base) 0.0)
        segs (at-cnc::gcode-segments lines)
        ents nil)
  (foreach seg segs
    (setq typ (cdr (assoc "type" seg)))
    (if (or (= typ "line") (= typ "arc"))
        (progn
          (setq p1 (cdr (assoc "from" seg))
                p2 (cdr (assoc "to" seg))
                p1 (list (+ bx (car p1)) (+ by (cadr p1)) 0.0)
                p2 (list (+ bx (car p2)) (+ by (cadr p2)) 0.0)
                e nil)
          (if (= typ "line")
              (setq e (entity:make-line p1 p2))
            (progn
              (setq cen (cdr (assoc "center" seg))
                    rad (cdr (assoc "radius" seg))
                    cen (list (+ bx (car cen)) (+ by (cadr cen)) 0.0)
                    full (cdr (assoc "full" seg))
                    ccw (cdr (assoc "ccw" seg)))
              (if full
                  (setq e (entity:make-circle cen rad))
                (if ccw
                    (setq e (entity:make-arc cen rad p1 p2))
                  (setq e (entity:make-arc cen rad p2 p1))))))
          (if e
              (progn
                (entity:putdxf e 62 2)
                (setq ents (cons e ents)))))))
  (reverse ents))

(defun at-cnc::preview-gcode (lines / ents res)
  "用 ui:dyndraw 动态显示 G 代码刀路；返回非 nil 表示继续，取消返回 nil。
无切削段或缺少 ui:dyndraw 时直接返回 T（不阻塞生成）。"
  (setq ents (at-cnc::gcode-preview-ents lines '(0 0 0)))
  (cond
    ((null ents) T)
    ((null ui:dyndraw)
     (princ "\nat-cnc: 未加载 ui:dyndraw，跳过刀路预览。")
     T)
    (t
     (setq res (vl-catch-all-apply 'ui:dyndraw (list ents '(0 0 0))))
     (foreach e ents
       (if (entget e)
           (vl-catch-all-apply 'entdel (list e))))
     (if (vl-catch-all-error-p res) T res))))

;; ==================== F5 曲面 U 轴支持（斜面/鼓面） ====================
;; 曲面轮廓可用 at-3d 的「按长度分配高差」生成 3D 多段线后采样，也可直接传点表。
;; 轮廓采样点为 (x y z)，z 为曲面高度；U 轴开启时 Z 保持切削深度、U 跟随曲面高度，
;; 无 U 轴时把高度折算到 Z 轴。所有算法函数均为纯逻辑，便于离线自测。

(defun at-cnc::surface-mode (mode / m)
  "内部：归一化曲面类型：SLOPE（斜面）或 DOME（鼓面），未知返回 nil。"
  (setq m (strcase (if (stringp mode) (vl-string-trim " \t" mode) "")))
  (cond
    ((member m '("SLOPE" "LINE" "PLANE" "斜面")) "SLOPE")
    ((member m '("DOME" "ARC" "CIRCLE" "SEGMENT" "鼓面")) "DOME")
    (t nil)))

(defun at-cnc::surface-pt3 (p)
  "内部：把点规范为三维实数点 (x y z)；无效返回 nil。"
  (if (listp p)
      (list (float (if (numberp (car p)) (car p) 0.0))
            (float (if (numberp (cadr p)) (cadr p) 0.0))
            (float (if (and (cddr p) (numberp (caddr p))) (caddr p) 0.0)))))

(defun at-cnc::surface-z (mode tt z0 z1 / tt0 u h)
  "曲面轮廓高度：SLOPE 线性插值，DOME 半椭圆鼓面（两端 z0、中点 z1）。
示例: (at-cnc::surface-z "DOME" 0.5 0.0 5.0) => 5.0"
  (setq tt0 (max 0.0 (min 1.0 (if (numberp tt) (float tt) 0.0)))
        z0 (if (numberp z0) (float z0) 0.0)
        z1 (if (numberp z1) (float z1) z0)
        h (- z1 z0))
  (cond
    ((= "DOME" (at-cnc::surface-mode mode))
     (setq u (- (* 2.0 tt0) 1.0))
     (+ z0 (* h (sqrt (max 0.0 (- 1.0 (* u u)))))))
    (t
     (+ z0 (* h tt0)))))

(defun at-cnc::surface-samples (mode length n z0 z1 / i cnt res tt)
  "采样曲面轮廓为 n+1 个三维点 (x 0 z)：SLOPE 斜面线性、DOME 鼓面半椭圆。
length 为水平长度，z0/z1 为起止（斜面）或底/顶（鼓面）高度。失败返回 nil。
示例: (at-cnc::surface-samples "SLOPE" 100.0 4 0.0 10.0)"
  (if (or (not (numberp length)) (<= length 0.0))
      nil
      (progn
        (setq cnt (if (and (numberp n) (>= n 1)) (fix n) 1)
              z0 (if (numberp z0) (float z0) 0.0)
              z1 (if (numberp z1) (float z1) z0)
              i 0
              res nil)
        (while (<= i cnt)
          (setq tt (/ (float i) cnt))
          (setq res (cons (list (* (float length) tt)
                                0.0
                                (at-cnc::surface-z mode tt z0 z1))
                          res))
          (setq i (1+ i)))
        (reverse res))))

(defun at-cnc::surface-resample (pts n / qs len cnt i cum total p0 p1 dx dy
                                 seglen res k tgt seg0 p t)
  "将三维点表按水平投影长度等距重采样为 n+1 点（兼容 at-3d 曲面/3D 曲线采样结果）。
两点水平投影重合时按点数线性插值；点表不足 2 点返回 nil。
示例: (at-cnc::surface-resample '((0 0 0) (10 0 10)) 2)"
  (if (or (not (listp pts)) (< (length pts) 2))
      nil
      (progn
        (setq qs (mapcar 'at-cnc::surface-pt3 pts)
              len (length qs)
              cnt (if (and (numberp n) (>= n 1)) (fix n) 1)
              i 0
              cum (list 0.0)
              total 0.0)
        (while (< (1+ i) len)
          (setq p0 (nth i qs)
                p1 (nth (1+ i) qs)
                dx (- (car p1) (car p0))
                dy (- (cadr p1) (cadr p0))
                total (+ total (sqrt (+ (* dx dx) (* dy dy)))))
          (setq cum (append cum (list total)))
          (setq i (1+ i)))
        (setq res nil
              k 0)
        (while (<= k cnt)
          (setq tgt (* total (/ (float k) cnt)))
          (if (<= total 1e-12)
              (progn
                (setq t (/ (float k) cnt)
                      p0 (car qs)
                      p1 (car (reverse qs))
                      p (list (+ (car p0) (* (- (car p1) (car p0)) t))
                              (+ (cadr p0) (* (- (cadr p1) (cadr p0)) t))
                              (+ (caddr p0) (* (- (caddr p1) (caddr p0)) t)))))
            (progn
              (setq seg0 0)
              (while (and (< (1+ seg0) (1- len))
                          (>= tgt (nth (1+ seg0) cum)))
                (setq seg0 (1+ seg0)))
              (setq p0 (nth seg0 qs)
                    p1 (nth (1+ seg0) qs)
                    seglen (- (nth (1+ seg0) cum) (nth seg0 cum)))
              (if (> seglen 1e-12)
                  (setq t (/ (- tgt (nth seg0 cum)) seglen))
                (setq t 0.0))
              (setq p (list (+ (car p0) (* (- (car p1) (car p0)) t))
                            (+ (cadr p0) (* (- (cadr p1) (cadr p0)) t))
                            (+ (caddr p0) (* (- (caddr p1) (caddr p0)) t))))))
          (setq res (cons p res)
                k (1+ k)))
        (reverse res))))

(defun at-cnc::surface-entity-points (ent / typ pts e)
  "读取 LINE / 3D POLYLINE / LWPOLYLINE / CIRCLE / ARC 图元点表（三维）。
配合 at-3d「按长度分配高差」生成的 3D 多段线使用；失败返回 nil。"
  (if (and ent (entity:getdxf ent 0))
      (progn
        (setq typ (strcase (entity:getdxf ent 0)))
        (cond
          ((= typ "LINE")
           (list (at-cnc::surface-pt3 (entity:getdxf ent 10))
                 (at-cnc::surface-pt3 (entity:getdxf ent 11))))
          ((= typ "POLYLINE")
           (setq e (entnext ent)
                 pts nil)
           (while (and e (= "VERTEX" (strcase (entity:getdxf e 0))))
             (setq pts (cons (at-cnc::surface-pt3 (entity:getdxf e 10)) pts)
                   e (entnext e)))
           (reverse pts))
          ((member typ '("LWPOLYLINE" "CIRCLE" "ARC" "ELLIPSE" "SPLINE"))
           (if (null curve:get-points) (require 'curve:*))
           (if curve:get-points
               (mapcar 'at-cnc::surface-pt3 (curve:get-points ent))
             nil))
          (t nil)))))

(defun at-cnc::surface-sample (ent n / pts sv)
  "曲面轮廓采样：读取三维轮廓图元点表并按水平长度等距重采样为 n+1 点。
返回三维点表；图元无效或点不足返回 nil。"
  (if (not (and (numberp n) (>= n 1)))
      (progn
        (setq sv (@:get-config '@cnc::surface-samples)
              n (if (and (numberp sv) (>= sv 1)) (fix sv) 24))))
  (setq n (fix n)
        pts (at-cnc::surface-entity-points ent))
  (if pts (at-cnc::surface-resample pts n) nil))

(defun at-cnc::surface-path-lines (pts base thickness feed use-u
                                   / bx by th fd res p x y z line)
  "由曲面采样点生成 G 代码切削行表（纯逻辑，不写缓冲）。
U 轴开启时每行含 Z<切削深度> 与 U<曲面高度>；关闭时把高度折算到 Z 轴。
base 为 XY 基准偏移，thickness 为工件厚度，feed 为进给。失败返回 nil。"
  (if (or (null pts) (not (listp pts)))
      nil
      (progn
        (setq bx (if (and base (numberp (car base))) (float (car base)) 0.0)
              by (if (and base (numberp (cadr base))) (float (cadr base)) 0.0)
              th (if (and (numberp thickness) (> thickness 0.0)) (float thickness) 10.0)
              fd (if (and (numberp feed) (> feed 0.0)) (fix feed) 50)
              res nil)
        (foreach p pts
          (setq p (at-cnc::surface-pt3 p)
                x (+ bx (car p))
                y (+ by (cadr p))
                z (caddr p))
          (if use-u
              (setq line (strcat "G90 G01 X" (at-cnc::n2s x)
                                 " Y" (at-cnc::n2s y)
                                 " Z" (at-cnc::n2s (- th))
                                 " U" (at-cnc::n2s z)
                                 " F" (itoa fd) " "))
            (setq line (strcat "G90 G01 X" (at-cnc::n2s x)
                               " Y" (at-cnc::n2s y)
                               " Z" (at-cnc::n2s (- z th))
                               " F" (itoa fd) " ")))
          (setq res (cons line res)))
        (reverse res))))

(defun at-cnc::surface-profile-gcode (mode length n z0 z1 base thickness feed use-u
                                      / pts)
  "纯逻辑：按曲面类型/长度/采样数/高度生成 G 代码切削行表（斜面/鼓面）。
示例: (at-cnc::surface-profile-gcode "SLOPE" 100.0 4 0.0 10.0 '(0 0 0) 10.0 50 T)"
  (setq pts (at-cnc::surface-samples mode length n z0 z1))
  (if pts
      (at-cnc::surface-path-lines pts base thickness feed use-u)
    nil))

(defun at-cnc::surface-default-gcode (mode length base
                                     / n h z1 use-u uv th fv)
  "按当前 @cnc 配置生成斜面/鼓面 G 代码行表：采样数 surface-samples、
鼓面高度 surface-height、厚度 thickness、进给 f、U 轴开关 U-axis。"
  (setq n (@:get-config '@cnc::surface-samples)
        n (if (and (numberp n) (>= n 1)) (fix n) 24)
        h (@:get-config '@cnc::surface-height)
        z1 (if (numberp h) (float h) 5.0)
        uv (@:get-config '@cnc::U-axis)
        use-u (cond ((numberp uv) (= 1 uv)) (uv T) (t nil))
        th (@:get-config '@cnc::thickness)
        th (if (and (numberp th) (> th 0.0)) (float th) 10.0)
        fv (@:get-config '@cnc::f)
        fv (if (and (numberp fv) (> fv 0.0)) (fix fv) 50))
  (at-cnc::surface-profile-gcode mode length n 0.0 z1 base th fv use-u))

(defun at-cnc::surface2gcode (src base / pts n use-u uv th fv cnt)
  "把曲面轮廓（点表或三维轮廓图元）写入当前 G 代码缓冲区，返回切削行数，失败 nil。
点表/图元先按 @cnc::surface-samples 重采样；@cnc::U-axis=1 时输出 X/Y/Z/U 四轴刀路，
否则输出 X/Y/Z 三轴刀路。配合 at-cnc::gc-reset / gc-lines / emit 使用。
示例: (at-cnc::surface2gcode '((0 0 0) (50 0 5) (100 0 0)) '(0 0 0))"
  (setq n (@:get-config '@cnc::surface-samples))
  (if (not (and (numberp n) (>= n 1))) (setq n 24))
  (cond
    ((and (listp src) (>= (length src) 2))
     (setq pts (at-cnc::surface-resample src n)))
    ((and src (= 'ENAME (type src)))
     (setq pts (at-cnc::surface-sample src n)))
    (t (setq pts nil)))
  (if (and pts (>= (length pts) 1))
      (progn
        (setq uv (@:get-config '@cnc::U-axis)
              use-u (cond ((numberp uv) (= 1 uv)) (uv T) (t nil))
              th (@:get-config '@cnc::thickness)
              th (if (and (numberp th) (> th 0.0)) (float th) 10.0)
              fv (@:get-config '@cnc::f)
              fv (if (and (numberp fv) (> fv 0.0)) (fix fv) 50)
              cnt (length pts))
        (at-cnc::gc (strcat "G90 G00 X"
                            (at-cnc::n2s (+ (if (and base (numberp (car base))) (float (car base)) 0.0)
                                            (car (at-cnc::surface-pt3 (car pts)))))
                            " Y"
                            (at-cnc::n2s (+ (if (and base (numberp (cadr base))) (float (cadr base)) 0.0)
                                            (cadr (at-cnc::surface-pt3 (car pts)))))
                            " "))
        (foreach ln (at-cnc::surface-path-lines pts base th fv use-u)
          (at-cnc::gc ln))
        (at-cnc::gc (strcat "G90 G00 " (at-cnc::post-get "retract-z")))
        (if use-u (at-cnc::gc "G90 G00 U0.0 "))
        cnt)
    nil))

;; 向系统中添加菜单 
(@::add-menus '("@CNC"
	       ("生成G代码" (at-cnc::gen-gcode))
	       ("配置@CNC" (at-cnc::setup))
	       ("型材截面" (at-cnc:profile-section))
	       ("删除刀路" (at-cnc::remove-route))
	       ("打开Candle" (at-cnc::open-candle))
	       ("打开NC库" (at-cnc::explorer))
	       ))
(defun at-cnc::setup (/ res)
  (@:help '("配置@CNC"))
  (setq @::tmp-search-str "@CNC")
  (@::edit-config-dialog)
  )
(defun at-cnc::units-prec (/ u p)
  "内部：由配置 @cnc::units 推导小数位数（0.001→3），非法值时回退 3。"
  (setq u (@:get-config '@cnc::units))
  (cond
    ((and (numberp u) (> u 0.0) (< u 1.0))
     (max 0 (min 8 (fix (+ 0.5 (/ (log (/ 1.0 u)) (log 10.0)))))))
    ((and (numberp u) (>= u 0) (<= u 8) (= u (fix u)))
     (fix u))
    (t 3)))
(defun at-cnc::n2s (num / prec)
  "数字转字符串，一些老的CNC设备需要参数有小数点。"
  (setq prec (cond
               ((and (numberp at-cnc::units)
                     (>= at-cnc::units 0)
                     (< at-cnc::units 9)
                     (= at-cnc::units (fix at-cnc::units)))
                (fix at-cnc::units))
               (t (at-cnc::units-prec))))
  (setq num (rtos num 2 prec))
  (if (null (member (ascii ".")(vl-string->list num)))
      (strcat num ".0")
    num)
  )
;; ==================== R2 G 代码构建器 ====================
;; 内部缓冲区列表（按输出顺序保存行），所有生成函数通过 at-cnc::gc 追加，
;; 由 at-cnc::emit 一次性写盘；便于 F4 预览直接读取缓冲、F6 分组多文件输出。
(setq at-cnc:*gcode-buf* nil)

(defun at-cnc::gc-reset ()
  "清空当前 G 代码缓冲区，返回 nil。"
  (setq at-cnc:*gcode-buf* nil)
  nil)

(defun at-cnc::gc (str)
  "向当前 G 代码缓冲区追加一行 STR（字符串），返回 STR；非字符串返回 nil。"
  (if (stringp str)
      (progn
        (setq at-cnc:*gcode-buf* (cons str at-cnc:*gcode-buf*))
        str)))

(defun at-cnc::gc-lines ()
  "返回当前 G 代码缓冲区按输出顺序排列的行列表（副本）。"
  (reverse at-cnc:*gcode-buf*))

(defun at-cnc::emit (filename / fp lines n)
  "将当前 G 代码缓冲区一次性写入 FILENAME 并返回写入行数，失败返回 nil。
FILENAME 为字符串时打开/写入/关闭文件一次完成；为 nil 时若 fp-cnc 为
已打开文件句柄则写入该句柄（兼容旧调用）。"
  (setq lines (at-cnc::gc-lines))
  (cond
    ((and (stringp filename) (/= filename ""))
     (if (setq fp (open filename "w"))
         (progn
           (foreach ln lines
             (write-line ln fp))
           (close fp)
           (setq n (length lines))
           n)))
    ((= 'file (type fp-cnc))
     (foreach ln lines
       (write-line ln fp-cnc))
     (length lines))
    (t nil)))

(defun at-cnc::motor-on (speed)
  (at-cnc::gc (strcat "M3 S" (itoa(fix speed))))
  )
(defun at-cnc::motor-off ()
  (at-cnc::gc "M5 ")
  )
(defun at-cnc::umotor-on (speed)
  (at-cnc::gc (strcat "M13 S" (itoa(fix speed))))
  )
(defun at-cnc::umotor-off ()
  (at-cnc::gc "M15 ")
  )
(defun at-cnc::open-candle ()
  (@:help '("用 Candle 打开生成的nc文件进行CAM"))
  (if (= "" (@:get-config '@cnc::candle))
      (if (setq path (getfiled "Candle 文件" "D:\\" "exe" 8))
	  
	  (@:set-config '@cnc::candle path))
    )
  (if (findfile(@:get-config '@cnc::candle))
      (startapp (@:get-config '@cnc::candle)
		(strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)
			"\\@cnc.nc")
		)))
(defun at-cnc::explorer ()
  (@:help '("打开生成的 NC 所在的文件夹。"))
  (startapp (strcat "explorer /e,\""
		    (setq nc-dir
			  (vl-string-trim
			   "\\/"
			   (if (member (ascii":")(vl-string->list (@:get-config '@cnc::nc-files)))
			       (@:get-config '@cnc::nc-files)
			     (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)))))"\"")))

(defun at-cnc::remove-route ()
  (mapcar 'entdel
	  (pickset:to-list
	   (ssget "x"
		  (list
		   '(0 . "circle,lwpolyline,line")
		   (cons 8 (@:get-config '@cnc::layer-route))))))
  )

(defun at-cnc::lwpl2gcode (ent / pts bulges route cnc-f i times rub)
  (setq times (@:get-config '@cnc::k-times))
  (setq rub nil)
  (if (and (= 1 (@:get-config '@cnc::chopping)) (at-cnc::post-get "chopping"))
      (progn
	(at-cnc::gc "M100")
	(at-cnc::gc (strcat "G04X"(at-cnc::n2s (@:get-config '@cnc::chopping-pause))))
	))
  (while (>= times 0)
    (if (= 3 (entity:getdxf ent 62))
	(vla-offset (e2o ent)
		    (* -0.5 (+ (@:get-config '@cnc::r)
			       (* times
				  (/ (@:get-config '@cnc::k-thickness)
				     (@:get-config '@cnc::k-times))))
		       (if (curve:clockwisep ent) 1 -1)
		       )
		    )
      (vla-offset (e2o ent)
		  (* 0.5 (+ (@:get-config '@cnc::r)
			    (* times
			       (/ (@:get-config '@cnc::k-thickness)
				  (@:get-config '@cnc::k-times))))
		     (if (curve:clockwisep ent) 1 -1)
		     )
		  ))
    (setq route (entlast))
    (entity:putdxf route 8 (@:get-config '@cnc::layer-route))
    (entity:putdxf route 62 256)
    (repeat (if (> times 0) 1 (1+ (@:get-config '@cnc::rub-times)))
	    (if (= times 0)
		(if rub
		    (setq cnc-f (@:get-config '@cnc::rub-f))
		  (progn
		    (setq rub t)
		    (setq cnc-f (@:get-config '@cnc::f))))
	      (setq cnc-f (@:get-config '@cnc::f)))
	    (setq bulges(curve:pline-convexity route))
	    (setq pts (curve:get-points route))
	    ;; 马达
	    ;;进刀
	    (setq pt0 (mapcar '- (car pts) at-cnc::pt-base))
	    (at-cnc::gc (strcat "G90 G00 "
		     "X" (at-cnc::n2s (car pt0)) " "
		     "Y" (at-cnc::n2s (cadr pt0)) " "))
            ;; 如果原来是用U 轴铣圆的，现在换主刀
	    (if pre-circle-r
		(progn
		  (at-cnc::gc "M00 (pause for z spindle)")
		  (setq pre-circle-r nil)))
	    (at-cnc::gc (strcat "G90 G01 Z-"
				(if (and (entity:getdxf route 39)
					 (/= (entity:getdxf route 39) 0))
				    (at-cnc::n2s (abs (entity:getdxf route 39)))
				  (at-cnc::n2s (@:get-config '@cnc::thickness)))
				" F" (itoa cnc-f)" "
				))
	    (setq pre-pt pt0)
	    (foreach pt% (cdr pts)
		     (setq pt (mapcar '- pt% at-cnc::pt-base))
		     (if (= 0 (car bulges))
			 (at-cnc::gc (strcat "G90 G01 "
				  "X" (at-cnc::n2s (car pt)) " "
				  "Y" (at-cnc::n2s (cadr pt)) " "
				  "Z-"           (if (and (entity:getdxf route 39)
							  (/= (entity:getdxf route 39) 0))
						     (at-cnc::n2s (abs (entity:getdxf route 39)))
						   (at-cnc::n2s (@:get-config '@cnc::thickness)))
				  "F" (itoa cnc-f)" "
				  ))
		       (progn
			 (setq co (curve:bulge2o pre-pt pt (car bulges)))
			 (setq ij (mapcar '- co pre-pt))
			 (at-cnc::gc (strcat "G17 G90 G0"
				  (if (< (car bulges) 0) "2 " "3 ")
				  "X" (at-cnc::n2s (car pt)) " "
				  "Y" (at-cnc::n2s (cadr pt)) " "
				  "R" (if (> (abs (car bulges)) 1)"-" "")
				  (at-cnc::n2s (distance pre-pt co))" "
				  "Z-"				
				  (if (and (entity:getdxf route 39)
					   (/= (entity:getdxf route 39) 0))
				      (at-cnc::n2s (abs (entity:getdxf route 39)))
				    (at-cnc::n2s (@:get-config '@cnc::thickness)))
				  ;; "I" (at-cnc::n2s (car ij))" "
				  ;; "J" (at-cnc::n2s (cadr ij))" "
				  "F" (itoa cnc-f)" "
				  )))
		       )
		     (setq pre-pt pt)
		     (setq bulges (cdr bulges))
		     )
	    (if (= 1 (entity:getdxf route 70))
		(if (= 0 (car bulges))
		    (at-cnc::gc (strcat "G90 G01 "
			     "X" (at-cnc::n2s (car pt0)) " "
			     "Y" (at-cnc::n2s (cadr pt0)) " "
			     "Z-"
			     (if (and (entity:getdxf route 39)
				      (/= (entity:getdxf route 39) 0))
				 (at-cnc::n2s (abs (entity:getdxf route 39)))
			       (at-cnc::n2s (@:get-config '@cnc::thickness)))           
			     "F" (itoa cnc-f)" "
			     ))
		  (progn
		    (setq co (curve:bulge2o pre-pt pt0 (car bulges)))
		    (setq ij (mapcar '- co pre-pt))
		    (at-cnc::gc (strcat "G17 G90 G0"
			     (if (< (car bulges) 0) "2 " "3 ")
			     "X" (at-cnc::n2s (car pt0)) " "
			     "Y" (at-cnc::n2s (cadr pt0)) " "
			     "R" (if (> (abs (car bulges)) 1)"-" "")
			     (at-cnc::n2s (distance pre-pt co))" "
			     "Z-"
			     (if (and (entity:getdxf route 39)
				      (/= (entity:getdxf route 39) 0))
				 (at-cnc::n2s (abs (entity:getdxf route 39)))
			       (at-cnc::n2s (@:get-config '@cnc::thickness)))
			     ;; "I" (at-cnc::n2s (car ij))" "
			     ;; "J" (at-cnc::n2s (cadr ij))" "
			     "F" (itoa cnc-f)" "
			     )))
		  )
	      
	      ;; 不闭合的曲线，需要抬起后回到起点
	      (at-cnc::gc (strcat "G90 G00 " (at-cnc::post-get "retract-z")))
	      )
	    )
    (setq times (1- times)))
  (if (and (= 1 (@:get-config '@cnc::chopping)) (at-cnc::post-get "chopping"))
      (at-cnc::gc "M101"))
  ;;出刀
  (at-cnc::gc (strcat "G90 G00 " (at-cnc::post-get "retract-z")))
  )
(defun at-cnc::circle2gcode (ent / pts bulges route cnc-f i times rub kthickness u)
  (setq kthickness (@:get-config '@cnc::k-thickness))
  (if (> kthickness 2.0)(setq kthickness 2.0))
  (setq times (@:get-config '@cnc::k-times))
  (setq rub nil)
  (setq pt (mapcar '- (entity:getdxf ent 10)  at-cnc::pt-base))
  ;; 定位
  (at-cnc::gc (strcat "G90 G00 "
	   "X" (at-cnc::n2s (car pt)) " "
	   "Y" (at-cnc::n2s (cadr pt)) " "))
  ;; 开启U轴马达
  ;; (if (= 1 (@:get-config '@cnc::U-axis))
  ;;     (at-cnc::umotor-on (@:get-config '@cnc::umotor-speed)))
  
  ;; 需重新定刀
  (if (and (at-cnc::post-get "u-pause"))
      (if (> (- (entity:getdxf ent 40)
		pre-circle-r)
	     (- 2.0 (@:get-config '@cnc::k-thickness)))
	  (progn
	    (at-cnc::gc "M00 (pause for align U spindle)")
	    (setq pre-circle-r (entity:getdxf ent 40)))
	))
  ;; 半径修正因子
  (setq r-n (- (entity:getdxf ent 40)
	       pre-circle-r))

  ;; 工作面
  (at-cnc::gc (strcat "G90 G00" " Z0.0"
	   " F" (itoa (@:get-config '@cnc::rub-f))" "
	   ))
    (if (and (= 1 (@:get-config '@cnc::chopping)) (at-cnc::post-get "chopping"))
      (progn
	(at-cnc::gc "M100")
	(at-cnc::gc (strcat "G04X"(at-cnc::n2s (@:get-config '@cnc::chopping-pause))))
	))
  (if (not (at-cnc::post-get "u-sub"))
      (at-cnc::gc (strcat "G90 G01"
			  " Z-"
			  (if (and (entity:getdxf ent 39)
				   (/= (entity:getdxf ent 39) 0))
			      (at-cnc::n2s (abs(entity:getdxf ent 39)))
			    (at-cnc::n2s (@:get-config '@cnc::thickness)))
			  " F" (itoa (@:get-config '@cnc::rub-f))" "
			  )))
  (if (at-cnc::post-get "u-sub")
      (progn
	(at-cnc::umotor-on (@:get-config '@cnc::umotor-speed))
	(at-cnc::gc (strcat "M98P1111L"
			    (itoa (@:get-config '@cnc::k-times))))
	(at-cnc::umotor-off)
	)
    (while (>= times 0)
      (if(< (- (entity:getdxf ent 40) (* 0.5 (@:get-config '@cnc::r)) kthickness)
    	  0)
	(progn
    	  (@::alert "刀具直径太大。无法蹚孔。")
	  (sssetfirst nil (ssadd ent))
	  (exit)))
    (if (= 3 (entity:getdxf ent 62))
	(vla-offset (e2o ent)
		    (* -0.5 (+ (@:get-config '@cnc::r)
			       (* times
				  (/ kthickness
				     (@:get-config '@cnc::k-times))))
		       (if (curve:clockwisep ent) 1 -1)
		       )
		    )
      (progn
	;; 内径分析，刀具是否可执行
	(vla-offset (e2o ent)
		    (* 0.5 (+ (@:get-config '@cnc::r)
			      (* times
				 (/ kthickness
				    (@:get-config '@cnc::k-times))))
		       (if (curve:clockwisep ent) 1 -1)
		       )
		    )
	))
    (setq route (entlast))
    (entity:putdxf route 8 (@:get-config '@cnc::layer-route))
    (entity:putdxf route 62 256)
    (setq g41 (fix(@:get-config '@cnc::cutter-compensation-left)))
    ;; U 轴
    ;; 开启U轴马达
    (repeat (if (> times 0) 1 (1+ (@:get-config '@cnc::rub-times)))
	    (if (= times 0)
		(if rub
		    (setq cnc-f (@:get-config '@cnc::rub-f))
		  (progn
		    (setq rub t)
		    (setq cnc-f
			  (if (= 1 (@:get-config '@cnc::U-axis))
			      (@:get-config '@cnc::f-u)
			    (@:get-config '@cnc::f)
			    ))))
	      (setq cnc-f (@:get-config '@cnc::f)))
	    (if (= 1 (@:get-config '@cnc::U-axis))
		(progn
		  ;; R平面,U定位
		  (at-cnc::gc (strcat "G90 G01 U"
			   (if (at-cnc::post-get "u-sub")
			       (strcat "-" (at-cnc::n2s
					    (+ r-n
					       (* (-  (@:get-config '@cnc::k-times) times)
						  (/ kthickness (@:get-config '@cnc::k-times))))
					    ))
			     (at-cnc::n2s (entity:getdxf route 40)))
			   " F"(itoa cnc-f)
			   ))
		  )
	      (progn ;; 无U轴
		(setq pt (mapcar '- (entity:getdxf route 10)  at-cnc::pt-base))
		(setq pt-arc0 (polar pt 0 (entity:getdxf route 40)))
		(setq pt-arc1 (polar pt pi (entity:getdxf route 40)))
		(at-cnc::gc (strcat "G41 D"(itoa G41)))
		;;进刀
		(at-cnc::gc (strcat "G90 G00 "
			 "X" (at-cnc::n2s (car pt-arc0)) " "
			 "Y" (at-cnc::n2s (cadr pt-arc0)) " "))
		(at-cnc::gc (strcat "G90 G01 Z-"
				    (if (and (entity:getdxf route 39)
					     (/= (entity:getdxf route 39) 0))
					(at-cnc::n2s (abs(entity:getdxf route 39)))
				      (at-cnc::n2s (@:get-config '@cnc::thickness)))
				    " F" (itoa cnc-f)" "
				    ))
		(at-cnc::gc (strcat "G90 G02 "
			 "X" (at-cnc::n2s (car pt-arc1)) " "
			 "Y" (at-cnc::n2s (cadr pt-arc1)) " "
			 "I-"(at-cnc::n2s (entity:getdxf route 40))
			 "F" (itoa cnc-f)" "
			 ))
		(at-cnc::gc (strcat "G90 G02 "
			 "X" (at-cnc::n2s (car pt-arc0)) " "
			 "Y" (at-cnc::n2s (cadr pt-arc0)) " "
			 "I"(at-cnc::n2s (entity:getdxf route 40))
			 "F" (itoa cnc-f)" "
			 ))
		))
	    )
    (setq times (1- times))))
  (at-cnc::gc (strcat "G90 G00 " (at-cnc::post-get "retract-z")))
  (if (and (= 1 (@:get-config '@cnc::chopping)) (at-cnc::post-get "chopping"))
      (at-cnc::gc "M101"))
  (if (= 1 (@:get-config '@cnc::U-axis))
      (progn
	;; U轴回位,关电机
	(at-cnc::gc "G90 G00 U0.0 ")
	(at-cnc::umotor-off)))
  ;; 出刀
  ;; (write-line "G90 G28 U0.0" fp-cnc)
  )

(defun at-cnc::gen-gcode (/ *error* curves filename nc-dir pre-circle-r
                          lines stats cancelled)
  (defun *error* (msg)
    (@::*error* msg))
  (setq at-cnc::units (round (/ (log (/ 1.0 (@:get-config '@cnc::units)))(log 10))))
  (if (null (member (@:get-config '@cnc::layer-route)(layer:list)))
      (layer:make (@:get-config '@cnc::layer-route) 2 nil nil))
  (at-cnc::remove-route)
  (setq curves (pickset:to-list (ssget '((0 . "lwpolyline,circle")))))
  ;; 按先圆后曲排序，且圆按半径从小到大排序
  (setq curves (vl-sort curves '(lambda(x y)
				  (cond
				   ((and (= "CIRCLE" (entity:getdxf x 0))
					 (= "LWPOLYLINE" (entity:getdxf y 0)))
				    t)
				   ((and (= "CIRCLE" (entity:getdxf x 0))
					 (= "CIRCLE" (entity:getdxf y 0))
					 (< (entity:getdxf x 40)
					    (entity:getdxf y 40)))
				    t)
				   ((and (= "LWPOLYLINE" (entity:getdxf x 0))
					 (= "LWPOLYLINE" (entity:getdxf y 0)))
				    t)
				   ))))
  (if (= "CIRCLE"  (entity:getdxf (car curves) 0))
      (progn
	(if (at-cnc::post-get "u-sub")
	    (@::alert "采用调用子程序P1111的方式进刀，该方式的扩孔厚度与进刀次数有关，CAD设置中的扩孔厚度设置值无效。"))
	(setq pre-circle-r (entity:getdxf (car curves) 40))))
  (setq at-cnc::pt-base (append (car (pickset:getbox curves (+ 5 (@:get-config '@cnc::r)))) (list 0)))
  (if (member (ascii":")(vl-string->list (@:get-config '@cnc::nc-files)))
      (@::mkdir (@::path (@::get-config '@cnc::nc-files)))
    (@::mkdir (@::path (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)))))
  (setq nc-dir
	(vl-string-trim
	 "\\/"
	 (if (member (ascii":")(vl-string->list (@:get-config '@cnc::nc-files)))
	     (@:get-config '@cnc::nc-files)
	   (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)))))
  (setq filename (strcat  nc-dir "\\@cnc_"(datetime:current-time "yyyymodd-hhmmss")".nc"))
  ;; R2：全部 G 代码先写入内部缓冲列表，生成完成后一次性输出
  (at-cnc::gc-reset)

  ;; 初始化（按后处理器输出头部指令）
  (if (= 1 (@:get-config '@cnc::init))
      (if (at-cnc::post-get "init")
	  (at-cnc::gc (at-cnc::post-get "init"))))
  
  ;; 开启主轴马达
  (at-cnc::motor-on (@:get-config '@cnc::motor-speed))
  ;; (if (= 1 (@:get-config '@cnc::U-axis))
  ;;     (progn
  ;; 	;; U轴回位
  ;; 	(write-line "G90 G00 U0.0 " fp-cnc)
  ;; 	))
  ;; 抬起，开冷却
  (at-cnc::gc (strcat "G90 G00 " (at-cnc::post-get "approach-z")))
  (at-cnc::gc "M8")
  (foreach curve curves
	   (cond
	    ((= "LWPOLYLINE" (entity:getdxf curve 0))
	     (at-cnc::lwpl2gcode curve))
	    ((= "CIRCLE" (entity:getdxf curve 0))
             (at-cnc::circle2gcode curve)
	     )
	    )
	   )
  ;; 归零
  (at-cnc::motor-off)
  ;; 关冷却
  (at-cnc::gc "M9")
  (if (= 1 (@:get-config '@cnc::to-origin))
      (at-cnc::gc (strcat "G90 G00 X0.0 Y0.0 " (at-cnc::post-get "approach-z"))))
  (at-cnc::gc "M30")

  ;; F4：直接从构建器缓冲估算路径长度/加工时长，并在写盘前预览刀路
  (setq lines (at-cnc::gc-lines)
        stats (at-cnc::gcode-stats lines))
  (princ (strcat "\n加工路径: "
                 (rtos (cdr (assoc "length" stats)) 2 1)
                 " mm，预计加工时长: "
                 (at-cnc::format-duration (cdr (assoc "seconds" stats)))
                 "（" (itoa (cdr (assoc "moves" stats))) " 段切削）"))
  (setq cancelled nil)
  (if (= 1 (@:get-config '@cnc::preview))
      (if (null (at-cnc::preview-gcode lines))
          (progn
            (setq cancelled T)
            (princ "\n已取消生成 NC 文件。"))))
  (if (not cancelled)
      (progn
        ;; 确认后一次性写入正式带时间戳文件，再覆盖 @cnc.nc（保持既有契约）
        (if (findfile filename) (vl-file-delete filename))
        (if (at-cnc::emit filename)
            (progn
              (if (findfile (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)
                                    "\\@cnc.nc"))
                  (vl-file-delete
                   (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)
                           "\\@cnc.nc")))
              (vl-file-copy filename
                            (strcat (getenv "userprofile")"\\"(@:get-config '@cnc::nc-files)
                                    "\\@cnc.nc"))
              (@:prompt "生成G代码文件 @cnc.nc"))
          (princ "\n生成 NC 文件失败。"))))
  (princ)
  )
