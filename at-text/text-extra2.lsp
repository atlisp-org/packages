;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-text/text-extra2.lsp — 文字补充
;; 日期时间、随机布字、文字线、文字竖排、沿弧对齐、文字加圆、
;; 图名线、下划线、改对正。
;; AI 入口统一 @text:ai-*：全参数、无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(if (null entity:make-text) (require 'entity:*))
(if (null entity:getbox) (require 'entity:*))
(if (null entity:make-circle) (require 'entity:*))
(if (null entity:make-line) (require 'entity:*))
(if (null text:get-mtext) (require 'text:*))
(if (null string:to-list) (require 'string:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))

(@:add-menus
 '(("文本4"
    ("日期时间" "(@text:insert-datetime)")
    ("随机布字" "(@text:random-place)")
    ("文字线" "(@text:text-line)")
    ("文字竖排" "(@text:text-vertical)")
    ("沿弧对齐" "(@text:align-arc)")
    ("文字加圆" "(@text:text-circle)")
    ("图名线" "(@text:title-line)")
    ("下划线" "(@text:underline)")
    ("改对正" "(@text:menu-justify)"))))

;; ============ 公共辅助 ============

(defun @text:valid-ents (ents / res e dx)
  "过滤出有效的文字图元（TEXT/MTEXT/ATTRIB）。
   ents: 文字 ename 列表或选择集。
   返回 ename 列表，无效图元被丢弃。"
  "list"
  "(@text:valid-ents (pickset:to-list (ssget)))"
  (if (eq 'pickset (type ents)) (setq ents (pickset:to-list ents)))
  (foreach e ents
    (if (and (p:enamep e) (setq dx (entget e))
             (member (cdr (assoc 0 dx)) '("TEXT" "MTEXT" "ATTRIB")))
        (setq res (cons e res))))
  (reverse res))

(defun @text:box-local (e / dx typ box ang base minx miny maxx maxy)
  "取文字包围盒（自身坐标系：相对基准点、随文字角度旋转）。
   TEXT/ATTRIB 用 textbox；MTEXT 用世界包围盒（角度按 0 处理）。
   返回 (minx miny maxx maxy 基准点 角度)，失败返回 nil。"
  "list 或 nil"
  "(@text:box-local (car (entsel)))"
  (if (setq dx (entget e))
      (cond
        ((member (setq typ (cdr (assoc 0 dx)))
                 '("TEXT" "ATTRIB"))
         (setq box (vl-catch-all-apply 'textbox (list dx)))
         (if (or (vl-catch-all-error-p box) (null box))
             nil
             (progn
               (setq ang (if (cdr (assoc 50 dx)) (cdr (assoc 50 dx)) 0.0))
               (setq base
                     (if (or (/= 0 (if (cdr (assoc 72 dx)) (cdr (assoc 72 dx)) 0))
                             (/= 0 (if (cdr (assoc 73 dx)) (cdr (assoc 73 dx)) 0)))
                         (cdr (assoc 11 dx))
                         (cdr (assoc 10 dx))))
               (if (null base) (setq base (cdr (assoc 10 dx))))
               (setq minx (apply 'min (mapcar 'car box))
                     maxx (apply 'max (mapcar 'car box))
                     miny (apply 'min (mapcar 'cadr box))
                     maxy (apply 'max (mapcar 'cadr box)))
               (if base (list minx miny maxx maxy base ang)))))
        ((= typ "MTEXT")
         (setq box (vl-catch-all-apply 'entity:getbox (list e 0.0)))
         (if (or (vl-catch-all-error-p box) (null box))
             nil
             (list (car (car box)) (cadr (car box))
                   (car (cadr box)) (cadr (cadr box))
                   '(0.0 0.0 0.0) 0.0)))
        (t nil))
      ))

(defun @text:local-pt (base ang x y / z)
  "把文字自身坐标 (x y) 按角度 ang 旋转后平移到基准点 base。
   返回三维点。"
  "point"
  "(@text:local-pt '(0 0 0) 0.0 10 5)"
  (setq z (if (caddr base) (caddr base) 0.0))
  (list (+ (car base) (- (* x (cos ang)) (* y (sin ang))))
        (+ (cadr base) (+ (* x (sin ang)) (* y (cos ang))))
        z))

(defun @text:set-pt (e pt / dx typ)
  "把文字基准点移到 pt（TEXT/ATTRIB 同改 10/11 组码，MTEXT 只改 10）。
   返回 t，失败返回 nil。"
  "t 或 nil"
  "(@text:set-pt (car (entsel)) '(0 0 0))"
  (if (setq dx (entget e))
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((member typ '("TEXT" "ATTRIB"))
           (entity:putdxf e 10 pt)
           (entity:putdxf e 11 pt)
           t)
          ((= typ "MTEXT")
           (entity:putdxf e 10 pt)
           t)
          (t nil)))
      ))

(defun @text:layer-put (e layer)
  "把图元放到指定图层（图层不存在则创建），layer 为空不改。
   返回 t 或 nil。"
  "t 或 nil"
  "(@text:layer-put (car (entsel)) \"标注\")"
  (if (and e layer (/= layer ""))
      (progn
        (if (null (tblsearch "layer" layer)) (layer:make layer 7 nil nil))
        (entity:putdxf e 8 layer)
        t)
      ))

(defun @text:pad2 (n)
  "整数转两位字符串（不足补前导 0）。
   返回 string。"
  "string"
  "(@text:pad2 5) => \"05\""
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

;; ============ 日期时间 ============

(defun @text:str-replace-all (s key val / p)
  "把字符串 s 中的 key 全部替换为 val。
   返回新字符串。"
  "string"
  "(@text:str-replace-all \"a%b\" \"%b\" \"X\")"
  (if (and s key (/= key ""))
      (while (setq p (vl-string-search key s))
        (setq s (strcat (substr s 1 p) val
                        (substr s (+ p (strlen key) 1))))))
  s)

(defun @text:now-parts (/ cd year mon day secs frac)
  "取当前时间 (年 月 日 时 分 秒)，基于系统变量 CDATE。
   返回整数列表。"
  "list"
  "(@text:now-parts)"
  (setq cd (getvar "cdate"))
  (setq year (fix (/ cd 10000.0)))
  (setq mon (fix (/ (- cd (* year 10000.0)) 100.0)))
  (setq day (fix (- cd (* year 10000.0) (* mon 100.0))))
  (setq frac (- cd (fix cd)))
  (setq secs (fix (+ (* frac 1000000.0) 0.5)))
  (list year mon day (/ secs 10000) (/ (rem secs 10000) 100) (rem secs 100)))

(defun @text:datetime-str (fmt / p y mo d h mi s ph)
  "按 strftime 风格生成当前时间字符串，支持 %Y %m %d %H %M %S 与 %%。
   fmt: 格式串，nil/空 时用 \"%Y-%m-%d %H:%M\"。
   返回 string。"
  "string"
  "(@text:datetime-str \"%Y%m%d\")"
  (if (or (null fmt) (= fmt "")) (setq fmt "%Y-%m-%d %H:%M"))
  (setq p (@text:now-parts))
  (setq y (car p)
        mo (cadr p)
        d (caddr p)
        h (nth 3 p)
        mi (nth 4 p)
        s (nth 5 p)
        ph (chr 1))
  (setq fmt (@text:str-replace-all fmt "%%" ph))
  (setq fmt (@text:str-replace-all fmt "%Y" (itoa y)))
  (setq fmt (@text:str-replace-all fmt "%m" (@text:pad2 mo)))
  (setq fmt (@text:str-replace-all fmt "%d" (@text:pad2 d)))
  (setq fmt (@text:str-replace-all fmt "%H" (@text:pad2 h)))
  (setq fmt (@text:str-replace-all fmt "%M" (@text:pad2 mi)))
  (setq fmt (@text:str-replace-all fmt "%S" (@text:pad2 s)))
  (@text:str-replace-all fmt ph "%"))

(defun @text:ai-insert-datetime (pt height layer fmt / str h ent)
  "日期时间（AI 入口，无交互）：在 pt 插入当前日期时间文字。
   pt: 插入点；height: 字高（nil 取 2.5×出图比例）；layer: 图层（nil=当前层）；
   fmt: strftime 风格串，支持 %Y %m %d %H %M %S，nil 用 \"%Y-%m-%d %H:%M\"。
   返回 TEXT ename，失败返回 nil。
   示例: (@text:ai-insert-datetime '(0 0 0) 300 nil \"%Y年%m月%d日\")"
  "ename 或 nil"
  "(@text:ai-insert-datetime (getpoint) nil nil \"%Y%m%d\")"
  (cond
    ((null pt) (princ "@text:ai-insert-datetime: 缺少插入点") nil)
    (t
     (setq str (@text:datetime-str fmt))
     (setq h (if (and (numberp height) (> height 0.0))
                 (float height)
                 (@:scale 2.5)))
     (setq pt (list (car pt) (cadr pt) (if (caddr pt) (caddr pt) 0.0)))
     (setq ent (entity:make-text str pt h 0.0 1.0 0 "LB"))
     (if ent
         (progn
           (@text:layer-put ent layer)
           (princ (strcat "\n已插入日期时间: " str))
           ent)
         (progn (princ "@text:ai-insert-datetime: 创建文字失败") nil)))))

;; ============ 随机布字 ============

(setq @text:*rand-seed*
      (float (1+ (fix (* 1000000.0
                         (- (getvar "cdate") (fix (getvar "cdate"))))))))

(defun @text:rand ()
  "伪随机数（0~1），线性同余法，不依赖外部库。
   返回 real。"
  "real"
  "(@text:rand)"
  (setq @text:*rand-seed*
        (- (* 16807.0 @text:*rand-seed*)
           (* 2147483647.0
              (fix (/ (* 16807.0 @text:*rand-seed*) 2147483647.0)))))
  (/ @text:*rand-seed* 2147483647.0))

(defun @text:poly-box (pts / xs ys)
  "多边形点表的外接矩形。
   返回 (minx miny maxx maxy)。"
  "list"
  "(@text:poly-box '((0 0) (10 0) (10 10)))"
  (setq xs (mapcar 'car pts)
        ys (mapcar 'cadr pts))
  (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys)))

(defun @text:pt-in-poly-p (pt pts / x y n i j xi yi xj yj inside)
  "射线法判断点是否在闭合多边形内（边界附近结果不保证）。
   返回 t 或 nil。"
  "t 或 nil"
  "(@text:pt-in-poly-p '(5 5) '((0 0) (10 0) (10 10) (0 10)))"
  (setq x (car pt) y (cadr pt) n (length pts) i 0 j (1- n) inside nil)
  (while (< i n)
    (setq xi (car (nth i pts)) yi (cadr (nth i pts))
          xj (car (nth j pts)) yj (cadr (nth j pts)))
    (if (and (not (eq (> yi y) (> yj y)))
             (< x (+ xj (/ (* (- y yj) (- xi xj)) (- yi yj)))))
        (setq inside (not inside)))
    (setq j i i (1+ i)))
  inside)

(defun @text:ai-random-place (ents pts layer / infos res info e box minx miny maxx maxy
                              w h p tries)
  "随机布字（AI 入口，无交互）：把每个文字移到多边形内的随机点。
   ents: 文字 ename 列表；pts: 闭合多边形点表（≥3 点）；
   layer: 目标图层（nil=不改图层）。
   返回处理过的 ename 列表，失败返回 nil。
   示例: (@text:ai-random-place ents '((0 0) (100 0) (100 50) (0 50)) nil)"
  "list 或 nil"
  "(@text:ai-random-place (pickset:to-list (ssget)) '((0 0) (10 0) (10 10)))"
  (cond
    ((null ents) (princ "@text:ai-random-place: ents 为空") nil)
    ((or (null pts) (< (length pts) 3))
     (princ "@text:ai-random-place: 多边形至少需要 3 个点") nil)
    (t
     (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
     (if (null infos)
         (progn (princ "@text:ai-random-place: 无有效文字") nil)
         (progn
           (setq box (@text:poly-box pts))
           (setq minx (car box) miny (cadr box)
                 maxx (caddr box) maxy (cadddr box))
           (setq w (- maxx minx) h (- maxy miny))
           (if (or (<= w 0.0) (<= h 0.0))
               (progn (princ "@text:ai-random-place: 多边形范围无效") nil)
               (progn
                 (setq res nil)
                 (foreach info infos
                   (setq e (cdr (assoc 'ent info)) tries 0 p nil)
                   (while (and (null p) (< tries 300))
                     (setq p (list (+ minx (* (@text:rand) w))
                                   (+ miny (* (@text:rand) h))
                                   0.0))
                     (if (not (@text:pt-in-poly-p p pts)) (setq p nil))
                     (setq tries (1+ tries)))
                   (if (and p (@text:set-pt e p))
                       (progn
                         (@text:layer-put e layer)
                         (setq res (cons e res)))))
                 (princ (strcat "\n已随机布字 " (itoa (length res)) " 个文字"))
                 (if res (reverse res)))))))))

;; ============ 文字线 / 图名线 / 下划线 ============

(defun @text:box-line (e offset / bl minx miny maxx base ang y)
  "在文字下方画一条与文字等宽的线（随文字角度）。
   e: 文字图元；offset: 线距文字底边的距离（nil=0）。
   返回线 ename，失败返回 nil。"
  "ename 或 nil"
  "(@text:box-line (car (entsel)) 2.0)"
  (if (setq bl (@text:box-local e))
      (progn
        (setq minx (car bl) miny (cadr bl) maxx (cadddr bl)
              base (nth 4 bl) ang (nth 5 bl))
        (setq y (- miny (if (numberp offset) offset 0.0)))
        (entity:make-line (@text:local-pt base ang minx y)
                          (@text:local-pt base ang maxx y)))
      ))

(defun @text:ai-text-line (ents offset layer / infos res info e ln)
  "文字线（AI 入口，无交互）：在每个文字下方画一条与文字等宽的线。
   ents: 文字 ename 列表；offset: 线距文字底边的距离（nil=0）；
   layer: 目标图层（nil=当前层）。
   返回新线 ename 列表，失败返回 nil。
   示例: (@text:ai-text-line ents 5.0 nil)"
  "list 或 nil"
  "(@text:ai-text-line (pickset:to-list (ssget)) 3.0 nil)"
  (if (null ents)
      (progn (princ "@text:ai-text-line: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
        (if (null infos)
            (progn (princ "@text:ai-text-line: 无有效文字") nil)
            (progn
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info)))
                (if (setq ln (@text:box-line e offset))
                    (progn
                      (@text:layer-put ln layer)
                      (setq res (cons ln res)))))
              (princ (strcat "\n已画文字线 " (itoa (length res)) " 条"))
              (if res (reverse res)))))))

(defun @text:ai-title-line (ents ext layer / infos res info e ext2 first second)
  "图名线（AI 入口，无交互）：在文字下方画双线，长度与文字等宽。
   第一条线距文字底边 ext，第二条再向下 ext×0.4。
   ents: 文字 ename 列表；ext: 间距（nil 取 0.3×字高）；layer: 目标图层。
   返回新线 ename 列表，失败返回 nil。
   示例: (@text:ai-title-line ents 10.0 \"图名\")"
  "list 或 nil"
  "(@text:ai-title-line (pickset:to-list (ssget)) 10.0 nil)"
  (if (null ents)
      (progn (princ "@text:ai-title-line: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
        (if (null infos)
            (progn (princ "@text:ai-title-line: 无有效文字") nil)
            (progn
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info)))
                (setq ext2 (if (and (numberp ext) (> ext 0.0))
                               ext
                               (* 0.3 (cdr (assoc 'height info)))))
                (if (and ext2 (> ext2 0.0))
                    (progn
                      (setq first (@text:box-line e ext2))
                      (setq second (@text:box-line e (* 1.4 ext2)))
                      (foreach ln (list first second)
                        (if ln
                            (progn
                              (@text:layer-put ln layer)
                              (setq res (cons ln res))))))))
              (princ (strcat "\n已画图名线 " (itoa (length res)) " 条"))
              (if res (reverse res)))))))

(defun @text:ai-underline (ents offset layer / infos res info e ln)
  "下划线（AI 入口，无交互）：在文字下方画一条单线，长度与文字等宽。
   ents: 文字 ename 列表；offset: 线距文字底边的距离（nil=0）；
   layer: 目标图层（nil=当前层）。
   返回新线 ename 列表，失败返回 nil。
   示例: (@text:ai-underline ents 2.0 nil)"
  "list 或 nil"
  "(@text:ai-underline (pickset:to-list (ssget)) 2.0 nil)"
  (if (null ents)
      (progn (princ "@text:ai-underline: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
        (if (null infos)
            (progn (princ "@text:ai-underline: 无有效文字") nil)
            (progn
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info)))
                (if (setq ln (@text:box-line e offset))
                    (progn
                      (@text:layer-put ln layer)
                      (setq res (cons ln res)))))
              (princ (strcat "\n已画下划线 " (itoa (length res)) " 条"))
              (if res (reverse res)))))))

;; ============ 文字竖排 ============

(defun @text:ai-vertical (ents gap / infos res info e dx typ content chars h ang
                          lay sty kgb qx base step i ch p t2 made)
  "文字竖排（AI 入口，无交互）：把单行文字逐字拆成竖排，删除原文字。
   每个字一个 TEXT，沿文字自身 -Y 方向按 gap 排列（nil 取字高）。
   MTEXT 只旋转 90°（不拆字）。
   返回新文字 ename 列表，失败返回 nil。
   示例: (@text:ai-vertical ents nil)"
  "list 或 nil"
  "(@text:ai-vertical (pickset:to-list (ssget)) 300.0)"
  (if (null ents)
      (progn (princ "@text:ai-vertical: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
        (if (null infos)
            (progn (princ "@text:ai-vertical: 无有效文字") nil)
            (progn
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info))
                      typ (cdr (assoc 'type info)))
                (if (= typ "MTEXT")
                    (progn
                      (setq ang (if (cdr (assoc 'angle info))
                                    (cdr (assoc 'angle info))
                                    0.0))
                      (entity:putdxf e 50 (+ ang (/ pi 2.0)))
                      (setq res (cons e res)))
                    (progn
                      (setq dx (entget e)
                            content (cdr (assoc 1 dx))
                            h (if (cdr (assoc 40 dx)) (cdr (assoc 40 dx)) 2.5)
                            ang (if (cdr (assoc 50 dx)) (cdr (assoc 50 dx)) 0.0)
                            base (cdr (assoc 10 dx))
                            lay (if (cdr (assoc 8 dx)) (cdr (assoc 8 dx))
                                    (getvar "clayer"))
                            sty (cdr (assoc 7 dx))
                            kgb (if (cdr (assoc 41 dx)) (cdr (assoc 41 dx)) 1.0)
                            qx (if (cdr (assoc 51 dx)) (cdr (assoc 51 dx)) 0.0)
                            step (if (and (numberp gap) (> gap 0.0)) gap h)
                            chars (if content (string:to-list content ""))
                            i 0
                            made nil)
                      (foreach ch chars
                        (setq p (@text:local-pt base ang 0.0 (- (* i step))))
                        (setq t2 (entity:make-text ch p h ang kgb qx "LB"))
                        (if t2
                            (progn
                              (if lay (entity:putdxf t2 8 lay))
                              (if sty (entity:putdxf t2 7 sty))
                              (setq made (cons t2 made))))
                        (setq i (1+ i)))
                      (if made
                          (progn
                            (entdel e)
                            (setq res (append res (reverse made))))))))
              (princ (strcat "\n已竖排生成 " (itoa (length res)) " 个文字"))
              (if res (reverse res)))))))

;; ============ 沿弧对齐 ============

(defun @text:readable-angle (a)
  "把文字角度规整到可读方向（左右不超过 ±90°）。
   返回弧度。"
  "real"
  "(@text:readable-angle 4.0)"
  (setq a (rem a (* 2.0 pi)))
  (if (< a 0.0) (setq a (+ a (* 2.0 pi))))
  (cond
    ((> a (* 1.5 pi)) (- a (* 2.0 pi)))
    ((> a (/ pi 2.0)) (- a pi))
    (t a)))

(defun @text:ai-align-arc (ents curve offset / infos res info e obj len n i d p par der ang)
  "字对齐弧（AI 入口，无交互）：把文字按给定顺序沿曲线均分排布。
   ents: 文字 ename 列表（按列表顺序放置）；curve: 曲线图元；
   offset: 沿曲线法向的偏移（nil/0=在线上）。
   文字基准点落在曲线上，旋转角取切线方向并保持可读。
   返回文字 ename 列表，失败返回 nil。
   示例: (@text:ai-align-arc ents (car (entsel)) 0.0)"
  "list 或 nil"
  "(@text:ai-align-arc (pickset:to-list (ssget)) (car (entsel)) 0.0)"
  (cond
    ((null ents) (princ "@text:ai-align-arc: ents 为空") nil)
    ((null curve) (princ "@text:ai-align-arc: 缺少曲线") nil)
    (t
     (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
     (setq obj (if (p:enamep curve)
                   (vl-catch-all-apply 'vlax-ename->vla-object (list curve))
                   curve))
     (cond
       ((null infos) (princ "@text:ai-align-arc: 无有效文字") nil)
       ((or (null obj) (vl-catch-all-error-p obj))
        (princ "@text:ai-align-arc: 曲线图元无效") nil)
       (t
        (setq len (vl-catch-all-apply 'vlax-curve-getEndParam (list obj)))
        (if (vl-catch-all-error-p len)
            (progn (princ "@text:ai-align-arc: 曲线无效") nil)
            (setq len (vl-catch-all-apply 'vlax-curve-getDistAtParam
                                          (list obj len))))
        (if (or (vl-catch-all-error-p len) (null len) (< len 1e-9))
            (progn (princ "@text:ai-align-arc: 曲线长度无效") nil)
            (progn
              (setq n (length infos) i 0 res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info)))
                (setq d (* len (/ (+ i 0.5) n)))
                (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist (list obj d)))
                (if (not (vl-catch-all-error-p p))
                    (progn
                      (setq par (vl-catch-all-apply 'vlax-curve-getParamAtPoint
                                                    (list obj p)))
                      (setq der (if (vl-catch-all-error-p par)
                                    nil
                                    (vl-catch-all-apply 'vlax-curve-getFirstDeriv
                                                        (list obj par))))
                      (setq ang (if (or (null der) (vl-catch-all-error-p der))
                                    0.0
                                    (@text:readable-angle (angle '(0 0 0) der))))
                      (if (and (numberp offset) (/= 0.0 offset))
                          (setq p (polar p (+ ang (/ pi 2.0)) offset)))
                      (@text:set-pt e p)
                      (if (member (entity:getdxf e 0) '("TEXT" "MTEXT"))
                          (entity:putdxf e 50 ang))
                      (setq res (cons e res))))
                (setq i (1+ i)))
              (princ (strcat "\n已沿曲线排布 " (itoa (length res)) " 个文字"))
              (if res (reverse res)))))))))

;; ============ 文字加圆 ============

(defun @text:ai-text-circle (ents factor layer / infos res info e bl minx miny maxx maxy
                             base ang cx cy rad cpt cir)
  "文字加圆（AI 入口，无交互）：给每个文字画外接圆。
   圆心取文字包围盒中心，半径 = 半对角线长度 × factor。
   ents: 文字 ename 列表；factor: 半径系数（nil=1.0）；
   layer: 目标图层（nil=当前层）。
   返回圆 ename 列表，失败返回 nil。
   示例: (@text:ai-text-circle ents 1.2 nil)"
  "list 或 nil"
  "(@text:ai-text-circle (pickset:to-list (ssget)) 1.2 nil)"
  (if (null ents)
      (progn (princ "@text:ai-text-circle: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
        (if (null infos)
            (progn (princ "@text:ai-text-circle: 无有效文字") nil)
            (progn
              (setq factor (if (and (numberp factor) (> factor 0.0)) factor 1.0))
              (setq res nil)
              (foreach info infos
                (setq e (cdr (assoc 'ent info)))
                (if (setq bl (@text:box-local e))
                    (progn
                      (setq minx (car bl) miny (cadr bl)
                            maxx (cadddr bl) maxy (nth 3 bl)
                            base (nth 4 bl) ang (nth 5 bl))
                      (setq cx (* 0.5 (+ minx maxx))
                            cy (* 0.5 (+ miny maxy)))
                      (setq rad (* factor
                                   (sqrt (+ (expt (- maxx cx) 2)
                                            (expt (- maxy cy) 2)))))
                      (if (> rad 1e-9)
                          (progn
                            (setq cpt (@text:local-pt base ang cx cy))
                            (setq cir (entity:make-circle cpt rad))
                            (if cir
                                (progn
                                  (@text:layer-put cir layer)
                                  (setq res (cons cir res)))))))))
              (princ (strcat "\n已画文字外接圆 " (itoa (length res)) " 个"))
              (if res (reverse res)))))))

;; ============ 改对正 ============

(defun @text:just-codes (just)
  "对正代号转组码值：水平 0左/1中/2右，垂直 1下/2中/3上。
   just: \"LT\" \"LM\" \"LB\" \"MT\" \"MM\" \"MB\" \"RT\" \"RM\" \"RB\"。
   返回 (水平 . 垂直)，代号无效返回 nil。"
  "(integer . integer) 或 nil"
  "(@text:just-codes \"LB\") => (0 . 1)"
  (cond
    ((= just "LT") '(0 . 3))
    ((= just "LM") '(0 . 2))
    ((= just "LB") '(0 . 1))
    ((= just "MT") '(1 . 3))
    ((= just "MM") '(1 . 2))
    ((= just "MB") '(1 . 1))
    ((= just "RT") '(2 . 3))
    ((= just "RM") '(2 . 2))
    ((= just "RB") '(2 . 1))
    (t nil)))

(defun @text:ai-justify (ents just / tbl ha va infos res info e bl minx miny maxx maxy
                         base ang tx ty bl2 ax ay olda newa)
  "改对正（AI 入口，无交互）：改单行文字对正方式并保持显示位置。
   ents: 文字 ename 列表；just: \"LT\" \"LM\" \"LB\" \"MT\" \"MM\" \"MB\"
   \"RT\" \"RM\" \"RB\"（水平 L中R × 垂直 T中B）；MTEXT 不支持，跳过。
   通过重测文字框并平移对齐点，保持文字原来的显示位置。
   返回修改过的 ename 列表，失败返回 nil。
   示例: (@text:ai-justify ents \"MB\")"
  "list 或 nil"
  "(@text:ai-justify (pickset:to-list (ssget)) \"LB\")"
  (setq tbl (@text:just-codes (if just (strcase just))))
  (cond
    ((null tbl)
     (princ "@text:ai-justify: just 应为 LT/LM/LB/MT/MM/MB/RT/RM/RB") nil)
    ((null ents) (princ "@text:ai-justify: ents 为空") nil)
    (t
     (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
     (if (null infos)
         (progn (princ "@text:ai-justify: 无有效文字") nil)
         (progn
           (setq ha (car tbl) va (cdr tbl) res nil)
           (foreach info infos
             (setq e (cdr (assoc 'ent info)))
             (if (and (member (entity:getdxf e 0) '("TEXT" "ATTRIB"))
                      (setq bl (@text:box-local e)))
                 (progn
                   (setq minx (car bl) miny (cadr bl)
                         maxx (cadddr bl) maxy (nth 3 bl)
                         base (nth 4 bl) ang (nth 5 bl))
                   (setq tx (cond ((= ha 0) minx)
                                  ((= ha 1) (* 0.5 (+ minx maxx)))
                                  (t maxx)))
                   (setq ty (cond ((= va 1) miny)
                                  ((= va 2) (* 0.5 (+ miny maxy)))
                                  (t maxy)))
                   (setq olda (@text:local-pt base ang tx ty))
                   (entity:putdxf e 72 ha)
                   (entity:putdxf e 73 va)
                   (@text:set-pt e base)
                   (if (setq bl2 (@text:box-local e))
                       (progn
                         (setq minx (car bl2) miny (cadr bl2)
                               maxx (cadddr bl2) maxy (nth 3 bl2))
                         (setq ax (cond ((= ha 0) minx)
                                        ((= ha 1) (* 0.5 (+ minx maxx)))
                                        (t maxx)))
                         (setq ay (cond ((= va 1) miny)
                                        ((= va 2) (* 0.5 (+ miny maxy)))
                                        (t maxy)))
                         (setq newa (@text:local-pt base ang ax ay))
                         (@text:set-pt e (list (+ (car base) (- (car olda) (car newa)))
                                               (+ (cadr base) (- (cadr olda) (cadr newa)))
                                               (caddr base)))
                         (setq res (cons e res)))))))
           (princ (strcat "\n已改对正 " (itoa (length res)) " 个文字"))
           (if res (reverse res)))))))

;; ============ 交互入口 ============

(defun @text:insert-datetime (/ pt fmt)
  "插入日期时间：输入格式串（可空），点取插入点后插入当前时间。
   返回 TEXT ename 或 nil。"
  "ename 或 nil"
  "(@text:insert-datetime)"
  (setq fmt (getstring T "\n格式串 (strftime 风格，回车=默认): "))
  (if (= fmt "") (setq fmt nil))
  (if (setq pt (getpoint "\n插入点: "))
      (@text:ai-insert-datetime pt nil (getvar "clayer") fmt)
      (princ "\n取消。"))
  (princ))

(defun @text:random-place (/ ss ents pts p)
  "随机布字：先选文字，再逐点画出闭合多边形，把文字随机撒到多边形内。
   返回处理过的 ename 列表或 nil。"
  "list 或 nil"
  "(@text:random-place)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq ents (@text:infos-to-ents (@text:get-text-ents ss)))
        (setq pts nil)
        (princ "\n点取闭合多边形的角点，回车结束:")
        (while (setq p (getpoint "\n角点: "))
          (setq pts (append pts (list p))))
        (if (>= (length pts) 3)
            (@text:ai-random-place ents pts nil)
            (princ "\n至少需要 3 个角点，取消。")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:text-line (/ ss offset)
  "文字线：选文字，输入线距文字底边的距离，在下方画等宽线。
   返回线 ename 列表或 nil。"
  "list 或 nil"
  "(@text:text-line)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq offset (getdist "\n线距文字底边 <0>: "))
        (@text:ai-text-line (@text:infos-to-ents (@text:get-text-ents ss))
                            offset (getvar "clayer")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:text-vertical (/ ss gap)
  "文字竖排：选文字，输入字间距（回车=字高），逐字拆成竖排。
   返回新文字 ename 列表或 nil。"
  "list 或 nil"
  "(@text:text-vertical)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq gap (getdist "\n字间距 <字高>: "))
        (@text:ai-vertical (@text:infos-to-ents (@text:get-text-ents ss)) gap))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:align-arc (/ ss curve offset)
  "沿弧对齐：选文字，再选曲线，输入法向偏移，把文字沿曲线均分排布。
   返回文字 ename 列表或 nil。"
  "list 或 nil"
  "(@text:align-arc)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (if (setq curve (car (entsel "\n选择曲线: ")))
          (progn
            (setq offset (getdist "\n法向偏移 <0>: "))
            (@text:ai-align-arc (@text:infos-to-ents (@text:get-text-ents ss))
                                curve offset))
          (princ "\n未选择曲线，命令取消。"))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:text-circle (/ ss factor)
  "文字加圆：选文字，输入半径系数，给每个文字画外接圆。
   返回圆 ename 列表或 nil。"
  "list 或 nil"
  "(@text:text-circle)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq factor (getreal "\n半径系数 <1.0>: "))
        (@text:ai-text-circle (@text:infos-to-ents (@text:get-text-ents ss))
                              factor (getvar "clayer")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:title-line (/ ss ext)
  "图名线：选文字，输入间距，在下方画双线（第二条再下 ext×0.4）。
   返回线 ename 列表或 nil。"
  "list 或 nil"
  "(@text:title-line)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq ext (getdist "\n第一条线距文字底边 <0.3×字高>: "))
        (@text:ai-title-line (@text:infos-to-ents (@text:get-text-ents ss))
                             ext (getvar "clayer")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:underline (/ ss offset)
  "下划线：选文字，输入线距文字底边的距离，在下方画单线。
   返回线 ename 列表或 nil。"
  "list 或 nil"
  "(@text:underline)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq offset (getdist "\n线距文字底边 <0>: "))
        (@text:ai-underline (@text:infos-to-ents (@text:get-text-ents ss))
                            offset (getvar "clayer")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun @text:menu-justify (/ ss just)
  "改对正：选文字，输入对正方式代号，保持显示位置改对正。
   返回修改过的 ename 列表或 nil。"
  "list 或 nil"
  "(@text:menu-justify)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (initget "LT LM LB MT MM MB RT RM RB")
        (setq just (getkword "\n对正 [LT/LM/LB/MT/MM/MB/RT/RM/RB] <LB>: "))
        (if (null just) (setq just "LB"))
        (@text:ai-justify (@text:infos-to-ents (@text:get-text-ents ss)) just))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(princ)

;; ============ 字对齐线（补充） ============

(defun @text:ai-align-line (ents line offset / lst p1 p2 ang len n i pt e)
  "字对齐线：把文字按顺序沿直线均分排列，文字角度跟随直线。
   ents: 文字 ename 列表；line: 直线/曲线（取起终点）；offset: 法向偏移。
   返回处理过的文字表，失败返回 nil。"
  "ename 列表或 nil"
  "(@text:ai-align-line ents (car (entsel)) 3.0)"
  (setq lst (@text:valid-ents ents))
  (setq p1 (vl-catch-all-apply 'vlax-curve-getStartPoint (list line)))
  (setq p2 (vl-catch-all-apply 'vlax-curve-getEndPoint (list line)))
  (if (or (null lst) (vl-catch-all-error-p p1) (vl-catch-all-error-p p2)
          (null p1) (null p2))
      (progn (princ "@text:ai-align-line: 参数无效") nil)
      (progn
        (setq ang (angle p1 p2)
              len (distance p1 p2)
              n (length lst)
              i 0)
        (foreach e lst
          (setq pt (polar p1 ang (* len (/ (+ i 0.5) n))))
          (setq pt (polar pt (+ ang (/ pi 2.0)) (if (numberp offset) offset 0.0)))
          (entity:putdxf e 50 ang)
          (@text:set-pt e pt)
          (setq i (1+ i)))
        lst)))

(@:add-menus
 '(("文本5"
    ("字对齐线" "(at-text:align-line)"))))

(defun at-text:align-line (/ ss ln off)
  "字对齐线（交互）：选文字和一条线，按顺序沿线均分并旋转。"
  "nil"
  "(@text:align-line)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq ln (car (entsel "\n对齐基线: ")))
        (if ln
            (progn
              (setq off (getdist "\n法向偏移 <0>: "))
              (@text:ai-align-line (@text:infos-to-ents (@text:get-text-ents ss))
                                   ln (if off off 0.0)))))
      (princ "\n未选择文字"))
  (princ))

;; ============ 文字镜像 / 导入导出 / 复制并改（补充） ============

(defun @text:ai-text-mirror (ents / lst d flag res e)
  "文字镜像：翻转 TEXT/ATTRIB 的组码 71 镜像位（再执行一次恢复）。
   返回修改过的 ename 表，失败返回 nil。"
  "ename 列表或 nil"
  "(@text:ai-text-mirror (pickset:to-list (ssget '((0 . \"TEXT\")))))"
  (setq lst (@text:valid-ents ents)
        res nil)
  (foreach e lst
    (setq d (entget e))
    (if (member (cdr (assoc 0 d)) '("TEXT" "ATTRIB"))
        (progn
          (setq flag (cdr (assoc 71 d)))
          (if (null flag) (setq flag 0))
          (if (entity:putdxf e 71 (boole 6 flag 2))
              (setq res (cons e res))))))
  (if res (reverse res) nil))

(defun @text:csv-esc (s / q)
  "CSV 字段转义。"
  "字符串"
  "(@text:csv-esc \"a,b\")"
  (setq q (if (eq 'str (type s)) s ""))
  (if (or (vl-string-search "," q) (vl-string-search "\"" q))
      (strcat "\"" (vl-string-subst "\"\"" "\"" q) "\"")
      q))

(defun @text:ai-text-export (ents file / lst f i d e)
  "导出文字：把选中文字导出 CSV（序号,内容,图层,字高）。返回导出行数。"
  "整数或 nil"
  "(@text:ai-text-export (pickset:to-list (ssget)) \"C:/texts.csv\")"
  (setq lst (@text:valid-ents ents))
  (if (or (null lst) (null file))
      (progn (princ "@text:ai-text-export: 参数无效") nil)
      (if (null (setq f (open file "w")))
          (progn (princ "@text:ai-text-export: 无法写入") nil)
          (progn
            (write-line "序号,内容,图层,字高" f)
            (setq i 0)
            (foreach e lst
              (setq d (entget e))
              (if d
                  (progn
                    (setq i (1+ i))
                    (write-line (strcat (itoa i) ","
                                        (@text:csv-esc (cdr (assoc 1 d))) ","
                                        (if (eq 'str (type (cdr (assoc 8 d))))
                                            (cdr (assoc 8 d)) "")
                                        ","
                                        (rtos (if (numberp (cdr (assoc 40 d)))
                                                  (cdr (assoc 40 d)) 0.0) 2 2))
                                f))))
            (close f)
            i))))

(defun @text:ai-text-import (file height layer / f line cells i e n)
  "导入文字：按 CSV（序号,内容,图层,字高；表头可缺）在 0,0 起按列生成文字。
   返回新建文字表，失败返回 nil。"
  "ename 列表或 nil"
  "(@text:ai-text-import \"C:/texts.csv\" 3.5 \"0\")"
  (if (or (null file) (not (findfile file)))
      (progn (princ "@text:ai-text-import: 文件不存在") nil)
      (if (null (setq f (open file "r")))
          (progn (princ "@text:ai-text-import: 无法打开") nil)
          (progn
            (setq height (if (and (numberp height) (> height 0)) height 3.5)
                  i 0
                  res nil)
            (command "_.UNDO" "Begin")
            (while (setq line (read-line f))
              (setq line (vl-string-trim " \t\r" line))
              (if (/= line "")
                  (progn
                    (setq cells (string:to-list line ","))
                    (if (and cells (not (member "内容" cells)))
                        (progn
                          (setq i (1+ i))
                          (setq e (entity:make-text
                                   (nth 1 cells)
                                   (list (* i (* 10.0 height)) 0.0 0.0)
                                   height 0.0 0.8 0.0 "LB"))
                          (if e
                              (progn
                                (if layer (entity:putdxf e 8 layer))
                                (setq res (cons e res)))))))))
            (close f)
            (command "_.UNDO" "End")
            (if res (reverse res) nil)))))

(defun @text:ai-copy-modify (ents dx dy step suffix layer / lst res e n d c v)
  "复制并改：复制文字，数字内容加 step，非数字追加 suffix。
   ents: 文字表；dx/dy: 复制偏移；step: 数字增量（nil=1）；suffix: 非数字后缀。
   返回复制出的新文字表。"
  "ename 列表或 nil"
  "(@text:ai-copy-modify ents 100 0 1 \"-copy\")"
  (setq lst (@text:valid-ents ents)
        res nil)
  (command "_.UNDO" "Begin")
  (foreach e lst
    (setq d (vla-copy (e2o e)))
    (vla-move d (vlax-3d-point '(0.0 0.0 0.0))
              (vlax-3d-point (list (float dx) (float dy) 0.0)))
    (setq n (vlax-vla-object->ename d))
    (if layer (entity:putdxf n 8 layer))
    (setq c (cdr (assoc 1 (entget n))))
    (if (and (eq 'str (type c)) (string:numberp c))
        (progn
          (setq v (+ (atof c) (if (numberp step) step 1.0)))
          (if (= v (fix v))
              (@text:set-content n (itoa (fix v)))
              (@text:set-content n (rtos v 2 2))))
        (if (and (eq 'str (type suffix)) (/= suffix ""))
            (@text:set-content n (strcat c suffix))))
    (setq res (cons n res)))
  (command "_.UNDO" "End")
  (if res (reverse res) nil))

(@:add-menus
 '(("文本6"
    ("文字镜像" "(at-text:text-mirror)")
    ("导出文字" "(at-text:text-export)")
    ("导入文字" "(at-text:text-import)")
    ("复制并改" "(at-text:copy-modify)"))))

(defun at-text:text-mirror (/ ss)
  (if (setq ss (ssget '((0 . "TEXT,ATTRIB"))))
      (@text:ai-text-mirror (pickset:to-list ss)))
  (princ))

(defun at-text:text-export (/ ss f)
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
      (progn
        (setq f (getstring t "\nCSV 路径: "))
        (setq n (@text:ai-text-export (pickset:to-list ss) f))
        (if n (princ (strcat "\n已导出 " (itoa n) " 条文字")))))
  (princ))

(defun at-text:text-import (/ f h)
  (setq f (getstring t "\nCSV 路径: "))
  (setq h (getreal "\n字高 <3.5>: "))
  (setq r (@text:ai-text-import f (if h h 3.5) nil))
  (princ (strcat "\n已导入 " (itoa (if r (length r) 0)) " 条文字"))
  (princ))

(defun at-text:copy-modify (/ ss dx dy st sfx)
  (if (setq ss (ssget '((0 . "TEXT,ATTRIB"))))
      (progn
        (setq dx (getdist "\nX 偏移 <20>: "))
        (setq dy (getdist "\nY 偏移 <0>: "))
        (setq st (getreal "\n数字增量 <1>: "))
        (setq sfx (getstring t "\n非数字后缀 <-copy>: "))
        (@text:ai-copy-modify (pickset:to-list ss)
                              (if dx dx 20.0) (if dy dy 0.0)
                              (if st st 1.0)
                              (if (= sfx "") "-copy" sfx) nil)))
  (princ))

;; ============ 文字排序 / 行距 / 递增后缀 / 找相同字（补充） ============

(defun @text:ai-text-sort (ents axis gap / lst infos i p0 e pt)
  "文字排序：按 X（axis=\"x\"）或 Y 排序后沿该方向以 gap 间距重排。
   返回重排后的文字表。"
  "ename 列表或 nil"
  "(@text:ai-text-sort ents \"x\" 10.0)"
  (setq infos (@text:ents-to-infos (@text:valid-ents ents)))
  (if (or (null infos) (null gap) (<= gap 0))
      (progn (princ "@text:ai-text-sort: 参数无效") nil)
      (progn
        (setq axis (strcase (if (eq 'str (type axis)) axis "X")))
        (setq infos
              (vl-sort infos
                       (function
                        (lambda (a b)
                          (if (= axis "X")
                              (< (car (cdr (assoc 'pt a))) (car (cdr (assoc 'pt b))))
                              (> (cadr (cdr (assoc 'pt a))) (cadr (cdr (assoc 'pt b)))))))))
        (setq p0 (cdr (assoc 'pt (car infos)))
              i 0)
        (foreach info infos
          (if (= axis "X")
              (setq pt (list (+ (car p0) (* i gap)) (cadr p0) 0.0))
              (setq pt (list (car p0) (- (cadr p0) (* i gap)) 0.0)))
          (@text:set-pt (cdr (assoc 'ent info)) pt)
          (setq i (1+ i)))
        (@text:infos-to-ents infos))))

(defun @text:ai-mtext-spacing (ents factor / res e)
  "调整行距：设置 MTEXT 的行距系数（组码 44）。返回修改表。"
  "ename 列表或 nil"
  "(@text:ai-mtext-spacing (ssget '((0 . \"MTEXT\"))) 1.5)"
  (if (or (null ents) (null factor) (<= factor 0))
      (progn (princ "@text:ai-mtext-spacing: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach e (@text:valid-ents ents)
          (if (= "MTEXT" (entity:getdxf e 0))
              (if (entity:putdxf e 44 factor)
                  (setq res (cons e res)))))
        (if res (reverse res) nil))))

(defun @text:ai-suffix-increment (ents start digits / lst i e c n s res)
  "递增后缀：按顺序给文字内容追加递增编号（起点 start，补零 digits）。
   返回修改表。"
  "ename 列表或 nil"
  "(@text:ai-suffix-increment ents 1 0)"
  (setq lst (@text:valid-ents ents)
        start (if (numberp start) (fix start) 1)
        res nil
        i 0)
  (foreach e lst
    (setq c (entity:getdxf e 1))
    (if (eq 'str (type c))
        (progn
          (setq n (+ start i)
                s (itoa n))
          (while (and (numberp digits) (> digits 0) (< (strlen s) digits))
            (setq s (strcat "0" s)))
          (if (entity:putdxf e 1 (strcat c s))
              (setq res (cons e res)))))
    (setq i (1+ i)))
  (if res (reverse res) nil))

(defun @text:ai-find-same (ents / lst target res e c)
  "找相同字：返回内容与第一个文字相同的文字表。"
  "ename 列表或 nil"
  "(@text:ai-find-same (ssget '((0 . \"TEXT\"))))"
  (setq lst (@text:valid-ents ents))
  (if (null lst)
      (progn (princ "@text:ai-find-same: 无文字") nil)
      (progn
        (setq target (entity:getdxf (car lst) 1)
              res nil)
        (foreach e lst
          (setq c (entity:getdxf e 1))
          (if (and (eq 'str (type c)) (= c target))
              (setq res (cons e res))))
        (if res (reverse res) nil))))

;; ============ 多行背景（补充） ============

(defun @text:ai-mtext-background (ents color / res e d pre d2)
  "多行背景：给 MTEXT 加背景填充（DXF 90=1、45=1.0、63=颜色）。
   组码必须插在组码 1 之前，直接 append 会被 CAD 忽略。返回修改表。"
  "ename 列表或 nil"
  "(@text:ai-mtext-background (ssget '((0 . \"MTEXT\"))) 2)"
  (setq res nil)
  (foreach e (@text:valid-ents ents)
    (if (= "MTEXT" (entity:getdxf e 0))
        (progn
          (setq d (vl-remove-if '(lambda (x) (member (car x) '(90 45 63)))
                                (entget e))
                pre nil)
          (while (and d (/= 1 (car (car d))))
            (setq pre (cons (car d) pre) d (cdr d)))
          (setq d2 (append (reverse pre)
                           (list (cons 90 1) (cons 45 1.0)
                                 (cons 63 (if (numberp color) color 2)))
                           d))
          (if (entmod d2)
              (progn (entupd e) (setq res (cons e res)))))))
  (if res (reverse res) nil))

;; ============ 表格（补充） ============

(defun @text:col-w (col-w j)
  "内部：取第 j 列列宽（数值或数值表）。"
  "实数"
  "(@text:col-w 30 0)"
  (if (listp col-w) (nth j col-w) col-w))

(defun @text:row-h (row-h i)
  "内部：取第 i 行行高（数值或数值表）。"
  "实数"
  "(@text:row-h 10 0)"
  (if (listp row-h) (nth i row-h) row-h))

(defun @text:ai-table (pt rows cols row-h col-w texts layer / lay x y ents i j
                       ew eh cx cy e wsum hsum)
  "表格：pt 为左上角，画 rows×cols 网格并按 texts 填单元格文字。
   row-h/col-w 可为数值或数值表；texts 为二维表（每行一个列表）。
   返回图元表，失败 nil。"
  "ename 列表或 nil"
  "(@text:ai-table '(0 0) 3 4 10 40 '((\"项目\" \"数量\" \"单价\" \"金额\")) nil)"
  (if (or (null pt)
          (not (numberp rows)) (< rows 1)
          (not (numberp cols)) (< cols 1))
      (progn (princ "@text:ai-table: 参数无效") nil)
      (progn
        (setq lay (if (and (stringp layer) (/= layer "")) layer (getvar "clayer"))
              x (car pt) y (cadr pt)
              ents nil)
        (setq j 0 wsum 0.0)
        (while (< j cols)
          (setq ew (@text:col-w col-w j))
          (if (or (not (numberp ew)) (<= ew 0)) (setq ew 40.0))
          (setq wsum (+ wsum ew) j (1+ j)))
        (setq i 0 hsum 0.0)
        (while (< i rows)
          (setq eh (@text:row-h row-h i))
          (if (or (not (numberp eh)) (<= eh 0)) (setq eh 10.0))
          (setq hsum (+ hsum eh) i (1+ i)))
        (setq i 0 cy 0.0)
        (while (<= i rows)
          (setq e (entmakex (list '(0 . "LINE")
                                  (cons 10 (list x (- y cy) 0.0))
                                  (cons 11 (list (+ x wsum) (- y cy) 0.0))
                                  (cons 8 lay))))
          (if e (setq ents (cons e ents)))
          (setq eh (@text:row-h row-h i))
          (if (or (not (numberp eh)) (<= eh 0)) (setq eh 10.0))
          (setq cy (+ cy eh) i (1+ i)))
        (setq j 0 cx 0.0)
        (while (<= j cols)
          (setq e (entmakex (list '(0 . "LINE")
                                  (cons 10 (list (+ x cx) y 0.0))
                                  (cons 11 (list (+ x cx) (- y hsum) 0.0))
                                  (cons 8 lay))))
          (if e (setq ents (cons e ents)))
          (setq ew (@text:col-w col-w j))
          (if (or (not (numberp ew)) (<= ew 0)) (setq ew 40.0))
          (setq cx (+ cx ew) j (1+ j)))
        (setq i 0 cy 0.0)
        (foreach row texts
          (if (< i rows)
              (progn
                (setq eh (@text:row-h row-h i))
                (if (or (not (numberp eh)) (<= eh 0)) (setq eh 10.0))
                (setq j 0 cx 0.0)
                (foreach cell row
                  (if (< j cols)
                      (progn
                        (setq ew (@text:col-w col-w j))
                        (if (or (not (numberp ew)) (<= ew 0)) (setq ew 40.0))
                        (if (and cell (/= cell ""))
                            (progn
                              (setq e (entity:make-text
                                       (if (eq 'str (type cell))
                                           cell
                                           (vl-princ-to-string cell))
                                       (list (+ x cx (/ ew 2.0))
                                             (- y cy (/ eh 2.0)) 0.0)
                                       (* eh 0.45) 0.0 0.8 0 "M"))
                              (if e
                                  (progn (entity:putdxf e 8 lay)
                                         (setq ents (cons e ents))))))
                        (setq cx (+ cx ew) j (1+ j)))))
                (setq cy (+ cy eh) i (1+ i)))))
        (vl-remove nil (reverse ents)))))

(@:add-menus
 '(("文本7"
    ("表格" "(@text:table)"))))

(defun @text:table (/ p rows cols rh cw)
  (setq p (getpoint "\n表格左上角: "))
  (if p
      (progn
        (setq rows (getint "\n行数 <3>: "))
        (setq cols (getint "\n列数 <4>: "))
        (setq rh (getdist "\n行高 <10>: "))
        (setq cw (getdist "\n列宽 <40>: "))
        (@text:ai-table p (if rows rows 3) (if cols cols 4)
                        (if rh rh 10.0) (if cw cw 40.0) nil nil)))
  (princ))

;; ============ 动态竖向（AI 竖排文字，补充） ============

(defun @text:ai-vertical-text (pt str h layer / lay x y i ch e res gap)
  "动态竖向：把字符串逐字竖排（字头朝上），返回文字表。
   pt 首字中心，str 字符串，h 字高（缺省 3.5），layer 图层。
   示例: (@text:ai-vertical-text '(0 0) \"竖向文字\" 5 nil)"
  "ename 列表或 nil"
  "(@text:ai-vertical-text '(0 0) \\"竖向文字\\" 5 nil)"
  (if (or (null pt) (null str) (not (eq 'str (type str))) (= str ""))
      (progn (princ "@text:ai-vertical-text: 参数无效") nil)
      (progn
        (setq lay (if (and (eq 'str (type layer)) (/= layer ""))
                      layer
                      (getvar "clayer"))
              h (if (and (numberp h) (> h 0)) h 3.5)
              gap (* h 1.25)
              x (car pt) y (cadr pt)
              i 0 res nil)
        (while (< i (strlen str))
          (setq ch (substr str (1+ i) 1))
          (if (/= ch " ")
              (progn
                (setq e (entity:make-text
                         ch (list x (- y (* gap i)) 0.0)
                         h 0.0 0.8 0 "M"))
                (if e
                    (progn (entity:putdxf e 8 lay)
                           (setq res (cons e res))))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(@:add-menus
 '(("文本8"
    ("竖排文字" "(@text:vertical-text)"))))

(defun @text:vertical-text (/ p s h r)
  (setq p (getpoint "\n首字位置: "))
  (if p
      (progn
        (setq s (getstring t "\n文字: "))
        (setq h (getdist "\n字高 <3.5>: "))
        (setq r (@text:ai-vertical-text p s (if h h 3.5) nil))
        (princ (strcat "\n已生成 " (itoa (if r (length r) 0)) " 个字"))))
  (princ))
