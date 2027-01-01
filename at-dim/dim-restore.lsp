;;; ============================================================
;;; at-dim/dim-restore.lsp — 炸开尺寸还原
;;; 识别被 EXPLODE 的线性/对齐标注图元（LINE/SOLID/TEXT/MTEXT/
;;; 小箭头块，或 *D... 匿名块 INSERT），重组为原生 DIMENSION。
;;; AI 入口：at-dim:ai-restore-exploded-dim (ents opts)
;;; 交互入口：at-dim:restore-exploded-dim
;;; 范围：仅水平/垂直/旋转线性标注与对齐标注；角度/半径/直径/
;;; 坐标标注不在本期范围，无法识别时跳过计数且不删除原图元。
;;; ============================================================
(vl-load-com)
(if (null entity:getdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))
(if (null block:ent-list) (require 'block:*))
(if (null string:subst-all) (require 'string:*))

(@:add-menu "标注增强" "炸开尺寸还原" "(at-dim:restore-exploded-dim)")
(setq *at-dim:restore-last-skip* 0)

;;; ---------------------------------------------------------------
;;; 选项与输入规范
;;; ---------------------------------------------------------------
(defun at-dim:restore-opt (opts key default / v)
  "取 opts(字符串或符号键 alist)字段值，缺失返回 default。"
  "任意值"
  "(at-dim:restore-opt '((\"layer\" . \"D\")) \"layer\" nil)"
  (if (listp opts)
    (progn
      (setq v (assoc key opts))
      (if (null v)
        (setq v (assoc (read key) opts)))
      (if v (cdr v) default))
    default))

(defun at-dim:restore-valid-p (en / d)
  "判断 en 是否为仍有效的图元名。"
  "t 或 nil"
  "(at-dim:restore-valid-p (entlast))"
  (if (and en (= (type en) 'ename))
    (progn
      (setq d (vl-catch-all-apply 'entget (list en)))
      (if (and d (not (vl-catch-all-error-p d))) t))))

(defun at-dim:restore-ent-list (ents / lst)
  "把选择集、单个图元或图元列表规范化为有效图元列表。"
  "图元名列表 或 nil"
  "(at-dim:restore-ent-list (ssget))"
  (setq lst (cond
              ((null ents) nil)
              ((= (type ents) 'pickset) (pickset:to-list ents))
              ((listp ents) ents)
              (t (list ents))))
  (vl-remove-if-not 'at-dim:restore-valid-p lst))

;;; ---------------------------------------------------------------
;;; 坐标变换与图元解析
;;; ---------------------------------------------------------------
(defun at-dim:restore-xpt (pt xform / ins rot sx sy base sz c s x y z)
  "把点按匿名块 INSERT 变换信息 xform 变换到 WCS；xform 为 nil 补三维。"
  "三维点"
  "(at-dim:restore-xpt '(1 2) nil)"
  (if (and pt xform)
    (progn
      (setq ins (nth 0 xform)
            rot (nth 1 xform)
            sx (nth 2 xform)
            sy (nth 3 xform)
            base (nth 4 xform)
            sz (nth 5 xform)
            c (cos rot)
            s (sin rot)
            x (* (- (car pt) (car base)) sx)
            y (* (- (cadr pt) (cadr base)) sy)
            z (* (- (if (caddr pt) (caddr pt) 0.0)
                    (if (caddr base) (caddr base) 0.0)) sz))
      (list (+ (car ins) (- (* x c) (* y s)))
            (+ (cadr ins) (+ (* x s) (* y c)))
            (+ (if (caddr ins) (caddr ins) 0.0) z)))
    (at-dim:pt3 pt)))

(defun at-dim:restore-insert-xform (en / nm rec base ins rot sx sy sz)
  "读取 INSERT 的变换信息 (插入点 旋转 比例X 比例Y 块基点 比例Z)。"
  "列表"
  "(at-dim:restore-insert-xform (car (entsel)))"
  (setq nm (at-dim:dxf en 2)
        rec (if nm (tblobjname "BLOCK" nm))
        base (if (and rec (entget rec)) (cdr (assoc 10 (entget rec))))
        ins (at-dim:dxf en 10)
        rot (at-dim:dxf en 50)
        sx (at-dim:dxf en 41)
        sy (at-dim:dxf en 42)
        sz (at-dim:dxf en 43))
  (if (null base) (setq base '(0.0 0.0 0.0)))
  (if (null ins) (setq ins '(0.0 0.0 0.0)))
  (if (not (numberp rot)) (setq rot 0.0))
  (if (not (numberp sx)) (setq sx 1.0))
  (if (not (numberp sy)) (setq sy 1.0))
  (if (not (numberp sz)) (setq sz 1.0))
  (list (at-dim:pt3 ins) rot sx sy (at-dim:pt3 base) sz))

(defun at-dim:restore-ent-segs (en xform / typ d pts segs n i p1 p2)
  "提取 LINE/LWPOLYLINE 的直线段，返回 ((p1 p2 源图元) ...)。"
  "直线段列表 或 nil"
  "(at-dim:restore-ent-segs (car (entsel)) nil)"
  (setq typ (at-dim:dxf en 0))
  (cond
    ((= typ "LINE")
      (setq p1 (at-dim:dxf en 10)
            p2 (at-dim:dxf en 11))
      (if (and p1 p2 (> (distance (at-dim:pt3 p1) (at-dim:pt3 p2)) 1e-8))
        (list (list (at-dim:restore-xpt p1 xform)
                    (at-dim:restore-xpt p2 xform)
                    en))))
    ((= typ "LWPOLYLINE")
      (setq d (vl-catch-all-apply 'entget (list en))
            pts '())
      (if (and d (not (vl-catch-all-error-p d)))
        (foreach it d
          (if (= (car it) 10)
            (setq pts (cons (at-dim:restore-xpt (cdr it) xform) pts)))))
      (setq pts (reverse pts)
            n (length pts)
            i 0
            segs '())
      (while (< i (1- n))
        (setq p1 (nth i pts)
              p2 (nth (1+ i) pts))
        (if (> (distance p1 p2) 1e-8)
          (setq segs (cons (list p1 p2 en) segs)))
        (setq i (1+ i)))
      (if (and (> n 2) (= 1 (logand 1 (at-dim:dxf0 en 70))))
        (progn
          (setq p1 (nth (1- n) pts)
                p2 (nth 0 pts))
          (if (> (distance p1 p2) 1e-8)
            (setq segs (cons (list p1 p2 en) segs)))))
      (reverse segs))
    (t nil)))

(defun at-dim:restore-text-data (en xform / typ s txt num pt h)
  "读取 TEXT/MTEXT 的数值文字数据 (图元 点 字高 显示文字 数值)，非数值返回 nil。"
  "列表 或 nil"
  "(at-dim:restore-text-data (car (entsel)) nil)"
  (setq typ (at-dim:dxf en 0))
  (if (member typ '("TEXT" "MTEXT"))
    (progn
      (setq s (at-dim:dxf en 1)
            s (if (null s) "" s)
            s (if (= typ "MTEXT") (at-dim:clean-mtext s) (at-dim:strip-mtext-codes s))
            txt (vl-string-trim " \t\r\n" s)
            num (at-dim:extract-num txt))
      (if num
        (progn
          (setq pt (if (and (= typ "TEXT")
                            (at-dim:dxf en 11)
                            (or (/= 0 (at-dim:dxf0 en 72))
                                (/= 0 (at-dim:dxf0 en 73))))
                     (at-dim:dxf en 11)
                     (if (at-dim:dxf en 10)
                       (at-dim:dxf en 10)
                       (at-dim:dxf en 11))))
          (if pt
            (progn
              (setq h (at-dim:dxf en 40))
              (if (not (numberp h)) (setq h (at-dim:txt-h)))
              (if xform
                (setq h (* h (abs (nth 2 xform)))))
              (list en (at-dim:restore-xpt pt xform) h txt num))))))))

(defun at-dim:restore-fallback-box (en / d pts)
  "从组码 10-13 点估算图元包围盒，失败返回 nil。"
  "(包围盒) 或 nil"
  "(at-dim:restore-fallback-box (car (entsel)))"
  (setq d (vl-catch-all-apply 'entget (list en))
        pts '())
  (if (and d (not (vl-catch-all-error-p d)))
    (foreach it d
      (if (and (member (car it) '(10 11 12 13))
               (listp (cdr it))
               (numberp (car (cdr it))))
        (setq pts (cons (at-dim:pt3 (cdr it)) pts)))))
  (if pts
    (list (list (apply 'min (mapcar 'car pts))
                (apply 'min (mapcar 'cadr pts))
                (apply 'min (mapcar 'caddr pts)))
          (list (apply 'max (mapcar 'car pts))
                (apply 'max (mapcar 'cadr pts))
                (apply 'max (mapcar 'caddr pts))))))

(defun at-dim:restore-bbox (en / box)
  "读取图元包围盒 (minpt maxpt)，失败时按组码点回退。"
  "包围盒 或 nil"
  "(at-dim:restore-bbox (car (entsel)))"
  (setq box (vl-catch-all-apply 'entity:getbox (list en 0)))
  (if (or (null box) (vl-catch-all-error-p box))
    (setq box (at-dim:restore-fallback-box en)))
  box)

;;; ---------------------------------------------------------------
;;; 分组
;;; ---------------------------------------------------------------
(defun at-dim:restore-items (ents / items en typ box lay)
  "把散图元整理为分组项 (图元 包围盒 图层 类型)，跳过不支持的类型。"
  "分组项列表"
  "(at-dim:restore-items (pickset:to-list (ssget)))"
  (setq items '())
  (foreach en ents
    (setq typ (at-dim:dxf en 0)
          lay (at-dim:dxf en 8))
    (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE" "SOLID"
                      "TRACE" "INSERT" "TEXT" "MTEXT"))
      (progn
        (setq box (at-dim:restore-bbox en))
        (if box
          (setq items (cons (list en box (if lay lay "0") typ) items)))))
  (reverse items)))

(defun at-dim:restore-box-touch-p (b1 b2 tol)
  "判断两个包围盒在容差 tol 内是否接触或重叠。"
  "t 或 nil"
  "(at-dim:restore-box-touch-p '((0 0) (1 1)) '((2 2) (3 3)) 2.0)"
  (and b1 b2
       (<= (- (car (car b1)) tol) (car (cadr b2)))
       (<= (- (car (car b2)) tol) (car (cadr b1)))
       (<= (- (cadr (car b1)) tol) (cadr (cadr b2)))
       (<= (- (cadr (car b2)) tol) (cadr (cadr b1)))))

(defun at-dim:restore-components (items tol / comps rest cur newrest
    it changed hit)
  "按图层 + 包围盒邻近性把分组项划分为连通分组。"
  "分组列表"
  "(at-dim:restore-components items 5.0)"
  (setq comps '()
        rest items)
  (while rest
    (setq cur (list (car rest))
          rest (cdr rest)
          changed t)
    (while changed
      (setq changed nil
            newrest '())
      (foreach it rest
        (setq hit nil)
        (foreach c cur
          (if (and (= (nth 2 it) (nth 2 c))
                   (at-dim:restore-box-touch-p
                     (nth 1 it) (nth 1 c) tol))
            (setq hit t)))
        (if hit
          (progn
            (setq cur (cons it cur)
                  changed t))
          (setq newrest (cons it newrest))))
      (setq rest (reverse newrest)))
    (setq comps (cons cur comps)))
  (reverse comps))

;;; ---------------------------------------------------------------
;;; 几何识别
;;; ---------------------------------------------------------------
(defun at-dim:restore-dir-of (p1 p2 / u)
  "两点方向单位向量(二维)，零长度返回 nil。"
  "二维点 或 nil"
  "(at-dim:restore-dir-of '(0 0) '(1 0))"
  (setq u (at-dim:sub2 (at-dim:pt2d p2) (at-dim:pt2d p1)))
  (at-dim:unit u))

(defun at-dim:restore-line-int-param (a1 a2 b1 b2 / a b u v den ta tb)
  "求直线 a1a2 与 b1b2 交点，返回 (点 ta tb)；平行返回 nil。"
  "列表 或 nil"
  "(at-dim:restore-line-int-param '(0 0) '(10 0) '(5 -1) '(5 1))"
  (setq a (at-dim:pt2d a1)
        b (at-dim:pt2d b1)
        u (at-dim:sub2 (at-dim:pt2d a2) a)
        v (at-dim:sub2 (at-dim:pt2d b2) b)
        den (at-dim:cross2 u v))
  (if (and den (/= den 0.0))
    (progn
      (setq ta (/ (at-dim:cross2 (at-dim:sub2 b a) v) den)
            tb (/ (at-dim:cross2 (at-dim:sub2 b a) u) den))
      (list (list (+ (car a) (* ta (car u)))
                  (+ (cadr a) (* ta (cadr u)))
                  0.0)
            ta
            tb))))

(defun at-dim:restore-nearest-text (texts p / best bd d)
  "在数值文字列表中取距 p 最近的一项。"
  "文字数据 或 nil"
  "(at-dim:restore-nearest-text texts '(50 20 0))"
  (setq best nil
        bd nil)
  (foreach it texts
    (setq d (distance (at-dim:pt3 (cadr it)) (at-dim:pt3 p)))
    (if (or (null bd) (< d bd))
      (setq bd d
            best it)))
  best)

(defun at-dim:restore-recognize (ents xform / segs texts ten
    dim pA pB dim-en len h u1 u2 tolD cands s len1 r pt ta tb
    i j a b dist ta1 ta2 best bestpair e1 e2 txt info)
  "从一组炸开图元中识别尺寸线、两条尺寸界线与数值文字，返回 info alist 或 nil。"
  "alist 或 nil"
  "(at-dim:restore-recognize (pickset:to-list (ssget)) nil)"
  (setq segs '()
        texts '())
  (foreach en ents
    (setq segs (append segs (at-dim:restore-ent-segs en xform)))
    (if (setq ten (at-dim:restore-text-data en xform))
      (setq texts (cons ten texts))))
  (if (and segs texts)
    (progn
      (setq h (apply 'max (mapcar (function (lambda (x) (nth 2 x))) texts))
            segs (vl-sort segs
                    (function
                      (lambda (a b)
                        (> (distance (car a) (cadr a))
                           (distance (car b) (cadr b))))))
            info nil)
      (foreach dim segs
        (if (null info)
          (progn
            (setq pA (car dim)
                  pB (cadr dim)
                  dim-en (caddr dim)
                  len (distance pA pB))
            (if (> len 1e-6)
              (progn
                (setq tolD (max (* 0.25 len) (* 4.0 h))
                      u2 (at-dim:restore-dir-of pA pB)
                      cands '())
                (foreach s segs
                  (if (and (not (eq (caddr s) dim-en)) u2)
                    (progn
                      (setq len1 (distance (car s) (cadr s)))
                      (if (> len1 1e-6)
                        (progn
                          (setq u1 (at-dim:restore-dir-of (car s) (cadr s)))
                          (if (and u1 (> (abs (at-dim:cross2 u1 u2)) 0.2))
                            (progn
                              (setq r (at-dim:restore-line-int-param
                                        pA pB (car s) (cadr s)))
                              (if r
                                (progn
                                  (setq pt (car r)
                                        ta (cadr r)
                                        tb (caddr r))
                                  (if (and
                                        (>= (* ta len) (- tolD))
                                        (<= (* ta len) (+ len tolD))
                                        (>= (* tb len1)
                                            (- (max (* 0.25 len1)
                                                    (* 4.0 h))))
                                        (<= (* tb len1)
                                            (+ len1 (max (* 0.25 len1)
                                                         (* 4.0 h)))))
                                    (setq cands
                                      (cons (list pt ta u1 (caddr s))
                                            cands))))))))))))
                (setq best nil
                      bestpair nil
                      i 0)
                (while (< i (length cands))
                  (setq j (1+ i))
                  (while (< j (length cands))
                    (setq a (nth i cands)
                          b (nth j cands)
                          dist (distance (car a) (car b)))
                    (if (and (not (eq (nth 3 a) (nth 3 b)))
                             (< (abs (at-dim:cross2
                                       (nth 2 a) (nth 2 b))) 0.12)
                             (> dist (* 0.2 len))
                             (> dist (* 0.5 h))
                             (<= (min (cadr a) (cadr b)) 0.4)
                             (>= (max (cadr a) (cadr b)) 0.6)
                             (or (null best) (> dist best)))
                      (setq best dist
                            bestpair (list (car a) (car b))))
                    (setq j (1+ j)))
                  (setq i (1+ i)))
                (if bestpair
                  (progn
                    (setq txt (at-dim:restore-nearest-text texts
                                (list (/ (+ (car (car bestpair))
                                            (car (car (cdr bestpair)))) 2.0)
                                      (/ (+ (cadr (car bestpair))
                                            (cadr (car (cdr bestpair)))) 2.0)
                                      0.0)))
                    (if txt
                      (setq info
                        (list (cons 'p1 (car bestpair))
                              (cons 'p2 (cadr bestpair))
                              (cons 'txtpt (cadr txt))
                              (cons 'text (nth 3 txt))
                              (cons 'text-en (car txt)))))))
)))))
      info)))

;;; ---------------------------------------------------------------
;;; 新建标注与属性沿用
;;; ---------------------------------------------------------------
(defun at-dim:restore-make-dim (p1 p2 txtpt / a en)
  "按测量方向创建标注：近水平/垂直用旋转标注，其余对齐标注。"
  "ename 或 nil"
  "(at-dim:restore-make-dim '(0 0 0) '(100 0 0) '(50 20 0))"
  (setq a (at-dim:seg-angle p1 p2)
        en (cond
             ((= a 0)
               (vl-catch-all-apply 'at-dim:make-rotated-dim
                 (list p1 p2 txtpt 0.0)))
             ((= a 90)
               (vl-catch-all-apply 'at-dim:make-rotated-dim
                 (list p1 p2 txtpt (/ pi 2.0))))
             (t
               (vl-catch-all-apply 'at-dim:make-aligned
                 (list p1 p2 txtpt)))))
  (if (or (null en) (vl-catch-all-error-p en))
    nil
    en))

(defun at-dim:restore-meta (ents / col ltype style c l st)
  "从图元列表提取颜色/线型/文字样式(首个非 nil 组码)。"
  "alist ((color . x) (ltype . x) (style . x))"
  "(at-dim:restore-meta (pickset:to-list (ssget)))"
  (foreach en ents
    (if (null col)
      (progn
        (setq c (at-dim:dxf en 62))
        (if (numberp c) (setq col c))))
    (if (null ltype)
      (progn
        (setq l (at-dim:dxf en 6))
        (if (and (stringp l) (/= l "")) (setq ltype l))))
    (if (null style)
      (progn
        (setq st (at-dim:dxf en 7))
        (if (and (stringp st) (/= st "")) (setq style st)))))
  (list (cons 'color col)
        (cons 'ltype ltype)
        (cons 'style style)))

(defun at-dim:restore-num-only-p (s / i c ok)
  "判断字符串是否仅由数值字符组成。"
  "t 或 nil"
  "(at-dim:restore-num-only-p \"100.5\")"
  (setq i 1
        ok (and (stringp s) (> (strlen s) 0)))
  (while (and ok (<= i (strlen s)))
    (setq c (substr s i 1))
    (if (null (vl-string-search c "0123456789.-+eE"))
      (setq ok nil))
    (setq i (1+ i)))
  ok)

(defun at-dim:restore-text-same-p (txt measured / s)
  "判断原文字是否与实测值显示等价（纯格式化差异视为相同）。"
  "t 或 nil"
  "(at-dim:restore-text-same-p \"100\" 100.0)"
  (setq s (if (stringp txt) (vl-string-trim " \t\r\n" txt) ""))
  (cond
    ((= s "") t)
    ((= s (at-dim:fmt-num measured)) t)
    ((at-dim:restore-num-only-p s)
      (equal (atof s) measured 1e-6))
    (t nil)))

(defun at-dim:restore-build (info opts meta-ents layer-default
    / p1 p2 txtpt en lay meta col ltype style txt meas keep)
  "按识别结果创建 DIMENSION 并沿用图层/颜色/线型，按需保留原文字。"
  "新 DIMENSION ename 或 nil"
  "(at-dim:restore-build info nil ents \"0\")"
  (setq p1 (cdr (assoc 'p1 info))
        p2 (cdr (assoc 'p2 info))
        txtpt (cdr (assoc 'txtpt info))
        en (at-dim:restore-make-dim p1 p2 txtpt))
  (if en
    (progn
      (setq lay (at-dim:restore-opt opts "layer" nil))
      (if (or (null lay) (not (stringp lay)) (= lay ""))
        (setq lay layer-default))
      (if (and lay (stringp lay) (/= lay ""))
        (progn
          (if (null (tblsearch "LAYER" lay))
            (vl-catch-all-apply 'at-dim:ensure-layer (list lay)))
          (vl-catch-all-apply 'at-dim:set-dxf (list en 8 lay))))
      (setq meta (at-dim:restore-meta meta-ents)
            col (cdr (assoc 'color meta))
            ltype (cdr (assoc 'ltype meta))
            style (cdr (assoc 'style meta)))
      (if (numberp col)
        (vl-catch-all-apply 'at-dim:set-dxf (list en 62 col)))
      (if (and ltype (stringp ltype) (/= ltype ""))
        (vl-catch-all-apply 'at-dim:set-dxf (list en 6 ltype)))
      (if (and style (stringp style) (/= style ""))
        (vl-catch-all-apply 'at-dim:set-dxf (list en 7 style)))
      (setq keep (at-dim:restore-opt opts "keep-text" nil)
            txt (cdr (assoc 'text info))
            meas (at-dim:dxf en 42))
      (if (not (numberp meas))
        (setq meas (distance p1 p2)))
      (if (and keep (stringp txt) (/= txt "")
               (not (at-dim:restore-text-same-p txt meas)))
        (vl-catch-all-apply 'at-dim:set-dxf (list en 1 txt)))
      en)))

(defun at-dim:restore-delete (ents / en)
  "删除已消费的图元列表，单个失败不影响其余。"
  "删除个数"
  "(at-dim:restore-delete (list (entlast)))"
  (foreach en ents
    (if en
      (vl-catch-all-apply 'entdel (list en))))
  (length ents))

;;; ---------------------------------------------------------------
;;; 匿名块处理
;;; ---------------------------------------------------------------
(defun at-dim:restore-anon-p (en / nm)
  "判断图元是否为名称以 *D 开头的标注匿名块 INSERT。"
  "t 或 nil"
  "(at-dim:restore-anon-p (car (entsel)))"
  (setq nm (at-dim:dxf en 2))
  (if (and (stringp nm) (>= (strlen nm) 2)
           (= (strcase (substr nm 1 2)) "*D"))
    t))

(defun at-dim:restore-block-ents (en / nm lst)
  "读取 INSERT 所指匿名块的块定义内图元列表（不修改块定义）。"
  "图元名列表 或 nil"
  "(at-dim:restore-block-ents (car (entsel)))"
  (setq nm (at-dim:dxf en 2)
        lst (if nm (vl-catch-all-apply 'block:ent-list (list nm))))
  (if (and lst (not (vl-catch-all-error-p lst)))
    lst))

;;; ---------------------------------------------------------------
;;; 主流程
;;; ---------------------------------------------------------------
(defun at-dim:restore-run (lst opts / anon scatter items comps
    hmax tol h ents info new layer-default anon-ins bents xform meta-ents
    dims restored skipped)
  "对规范化图元列表执行识别、重建与删除，返回 (新标注列表 恢复数 跳过数)。"
  "(新标注列表 恢复数 跳过数)"
  "(at-dim:restore-run (pickset:to-list (ssget)) nil)"
  (setq anon '()
        scatter '()
        dims '()
        restored 0
        skipped 0)
  (foreach en lst
    (if (and (= (at-dim:dxf en 0) "INSERT")
             (at-dim:restore-anon-p en))
      (setq anon (cons en anon))
      (setq scatter (cons en scatter))))
  (setq scatter (reverse scatter)
        items (at-dim:restore-items scatter)
        hmax (at-dim:txt-h))
  (foreach it items
    (if (member (nth 3 it) '("TEXT" "MTEXT"))
      (progn
        (setq h (at-dim:dxf (car it) 40))
        (if (and (numberp h) (> h hmax)) (setq hmax h)))))
  (setq tol (* 3.0 hmax)
        comps (at-dim:restore-components items tol))
  (foreach comp comps
    (setq ents (mapcar 'car comp)
          info nil)
    (if (not (vl-some
               (function
                 (lambda (it)
                   (and (member (nth 3 it) '("TEXT" "MTEXT"))
                        (at-dim:restore-text-data (car it) nil))))
               comp))
      (setq skipped (1+ skipped))
      (progn
        (setq info (at-dim:restore-recognize ents nil))
        (if info
          (progn
            (setq layer-default (nth 2 (car comp))
                  new (at-dim:restore-build info opts ents layer-default))
            (if new
              (progn
                (at-dim:restore-delete ents)
                (setq dims (cons new dims)
                      restored (1+ restored)))
              (setq skipped (1+ skipped))))
          (setq skipped (1+ skipped))))))
  (foreach anon-ins (reverse anon)
    (setq bents (at-dim:restore-block-ents anon-ins)
          xform (at-dim:restore-insert-xform anon-ins)
          info (if bents
                 (at-dim:restore-recognize bents xform)))
    (if info
      (progn
        (setq layer-default (at-dim:dxf anon-ins 8)
              meta-ents (cons anon-ins bents)
              new (at-dim:restore-build info opts meta-ents layer-default))
        (if new
          (progn
            (at-dim:restore-delete (list anon-ins))
            (setq dims (cons new dims)
                  restored (1+ restored)))
          (setq skipped (1+ skipped))))
      (setq skipped (1+ skipped))))
  (list (reverse dims) restored skipped))

;;; ---------------------------------------------------------------
;;; AI 入口与交互入口
;;; ---------------------------------------------------------------
(defun at-dim:ai-restore-exploded-dim (ents opts / lst r dims restored skipped)
  "AI 入口：把炸开的线性/对齐标注图元重组为原生 DIMENSION；opts 支持 layer/keep-text。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:ai-restore-exploded-dim (pickset:to-list (ssget)) nil)"
  (setq lst (at-dim:restore-ent-list ents)
        *at-dim:restore-last-skip* 0)
  (if (null lst)
    (progn
      (princ "\n[炸开尺寸还原] 未选择有效对象，恢复 0 个，跳过 0 个。")
      nil)
    (progn
      (at-dim:undo-begin)
      (setq r (vl-catch-all-apply 'at-dim:restore-run (list lst opts)))
      (at-dim:undo-end)
      (cond
        ((vl-catch-all-error-p r)
          (princ (strcat "\n[炸开尺寸还原] 处理异常: "
                         (vl-catch-all-error-message r)
                         "，恢复 0 个。"))
          nil)
        (t
          (setq dims (nth 0 r)
                restored (nth 1 r)
                skipped (nth 2 r)
                *at-dim:restore-last-skip* skipped)
          (princ (strcat "\n[炸开尺寸还原] 恢复 "
                         (itoa (if restored restored 0))
                         " 个，跳过 "
                         (itoa (if skipped skipped 0))
                         " 个。"))
          (if dims dims nil))))))

(defun at-dim:restore-exploded-dim (/ ss res)
  "交互入口：选择炸开的标注图元(含 *D 匿名块)，重组为原生线性/对齐标注。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:restore-exploded-dim)"
  (if (setq ss (ssget
                 '((0 . "LINE,LWPOLYLINE,POLYLINE,SOLID,TRACE,INSERT,TEXT,MTEXT"))))
    (progn
      (setq res (at-dim:ai-restore-exploded-dim ss nil))
      (princ (strcat "\n[炸开尺寸还原] 交互完成：恢复 "
                     (itoa (length res))
                     " 个，跳过 "
                     (itoa (if *at-dim:restore-last-skip*
                             *at-dim:restore-last-skip* 0))
                     " 个。"))
      res)
    (progn
      (princ "\n[炸开尺寸还原] 未选择对象，恢复 0 个，跳过 0 个。")
      nil)))
