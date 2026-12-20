;;; ============================================================
;;; at-dim/node-dims.lsp — 节点长度真实尺寸标注/核对（P1）
;;; 对带长度属性（L/长度/LENGTH/节点长度）的块创建真实 DIMENSION：
;;; 有端点坐标属性（E1X/E1Y/E2X/E2Y 或 X1/Y1/X2/Y2）时按其坐标，
;;; 否则按块包围盒水平/竖直跨度（较长边）建线性/对齐标注。
;;; AI 入口：at-dim:ai-node-length-dims / at-dim:ai-node-dim-audit
;;; 交互入口：at-dim:node-length-dims / at-dim:node-dim-audit
;;; ============================================================
(vl-load-com)
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))

(@:add-menu "标注检查" "节点长度标注" "(at-dim:node-length-dims)")
(@:add-menu "标注检查" "节点长度核对" "(at-dim:node-dim-audit)")

;;; ---------------------------------------------------------------
;;; 选项与属性读取
;;; ---------------------------------------------------------------

(defun at-dim:node-opt (opts key default)
  "取字符串键 opts alist 字段值，缺省返回 default。"
  "任意值"
  "(at-dim:node-opt '(("offset" . 10)) \"offset\" nil) => 10"
  (if (and (listp opts) (assoc key opts))
      (cdr (assoc key opts))
    default))

(defun at-dim:node-num (v)
  "把属性值解析为数值（数字或含数值字符串），失败返回 nil。"
  "数值 或 nil"
  "(at-dim:node-num \"L=123.4\") => 123.4"
  (cond ((numberp v) v)
        ((stringp v) (at-dim:extract-num v))
        (t nil)))

(defun at-dim:node-handle (en / h)
  "读取图元句柄（组码 5），失败返回空串。"
  "字符串"
  "(at-dim:node-handle (car (entsel)))"
  (setq h (at-dim:dxf en 5))
  (if (stringp h) h ""))

(defun at-dim:node-length-attr (en / atts want tag v)
  "读取节点块长度属性，标签依次查 L/长度/LENGTH/节点长度，取首个含数值的值。"
  "字符串 或 nil"
  "(at-dim:node-length-attr (car (entsel)))"
  (setq atts (at-dim:audit-attribs en)
        want '("L" "长度" "LENGTH" "节点长度")
        v nil)
  (foreach tag want
    (if (null v)
        (progn
          (setq v (at-dim:audit-att-val atts tag))
          (if (and v (or (= v "") (null (at-dim:node-num v))))
              (setq v nil)))))
  v)

(defun at-dim:node-att-num (atts tag / v)
  "读取属性并解析为数值，缺失或非数值返回 nil。"
  "数值 或 nil"
  "(at-dim:node-att-num '(("E1X" . \"10\")) \"E1X\") => 10.0"
  (setq v (at-dim:audit-att-val atts tag))
  (if (and (stringp v) (/= (vl-string-trim " \t" v) ""))
      (at-dim:node-num v)
    nil))

(defun at-dim:node-att-point (atts tx ty / x y)
  "从两个数值属性读取局部二维点，缺失返回 nil。"
  "二维点 或 nil"
  "(at-dim:node-att-point atts \"E1X\" \"E1Y\")"
  (setq x (at-dim:node-att-num atts tx)
        y (at-dim:node-att-num atts ty))
  (if (and (numberp x) (numberp y)) (list x y) nil))

(defun at-dim:node-parse-pair (s / p sa sb na nb)
  "解析 \"x,y\" 或 \"(x,y)\" 点对字符串，失败返回 nil。"
  "二维点 或 nil"
  "(at-dim:node-parse-pair \"(10,-20)\") => (10.0 -20.0)"
  (if (not (stringp s))
      nil
    (progn
      (setq s (vl-string-trim " \t()" s)
            p (vl-string-search "," s))
      (if p
          (progn
            (setq sa (vl-string-trim " \t()" (substr s 1 p))
                  sb (vl-string-trim " \t()" (substr s (+ p 2)))
                  na (at-dim:extract-num sa)
                  nb (at-dim:extract-num sb))
            (if (and na nb) (list (atof sa) (atof sb)) nil))
        nil))))

(defun at-dim:node-att-ptpair (atts tag / v)
  "读取合并点对属性（如 \"(x,y)\"），失败返回 nil。"
  "二维点 或 nil"
  "(at-dim:node-att-ptpair atts \"E1\")"
  (setq v (at-dim:audit-att-val atts tag))
  (if (and (stringp v) (/= v ""))
      (at-dim:node-parse-pair v)
    nil))

(defun at-dim:node-xform (en pt / ins ang sx sy c s x y)
  "把块局部坐标点按块插入点/旋转/比例变换到 WCS（三维点）。"
  "三维点"
  "(at-dim:node-xform (car (entsel)) '(100 0))"
  (setq ins (at-dim:dxf en 10)
        ang (at-dim:dxf en 50)
        sx (at-dim:dxf en 41)
        sy (at-dim:dxf en 42))
  (if (null ins) (setq ins '(0.0 0.0 0.0)))
  (if (not (numberp ang)) (setq ang 0.0))
  (if (not (numberp sx)) (setq sx 1.0))
  (if (not (numberp sy)) (setq sy 1.0))
  (setq c (cos ang)
        s (sin ang)
        x (* (car pt) sx)
        y (* (cadr pt) sy))
  (list (+ (car ins) (- (* x c) (* y s)))
        (+ (cadr ins) (+ (* x s) (* y c)))
        0.0))

(defun at-dim:node-endpoints (en / atts p1 p2)
  "读取块端点坐标属性并变换到 WCS，返回 (p1 p2) 或 nil。
支持 E1X/E1Y+E2X/E2Y、X1/Y1+X2/Y2，及合并点对属性 E1/E2。"
  "三维点对表 或 nil"
  "(at-dim:node-endpoints (car (entsel)))"
  (setq atts (at-dim:audit-attribs en)
        p1 (at-dim:node-att-point atts "E1X" "E1Y")
        p2 (at-dim:node-att-point atts "E2X" "E2Y"))
  (if (or (null p1) (null p2))
      (setq p1 (at-dim:node-att-point atts "X1" "Y1")
            p2 (at-dim:node-att-point atts "X2" "Y2")))
  (if (or (null p1) (null p2))
      (setq p1 (at-dim:node-att-ptpair atts "E1")
            p2 (at-dim:node-att-ptpair atts "E2")))
  (if (and p1 p2 (> (distance p1 p2) 1.0e-9))
      (list (at-dim:node-xform en p1) (at-dim:node-xform en p2))
    nil))

;;; ---------------------------------------------------------------
;;; 几何跨度
;;; ---------------------------------------------------------------

(defun at-dim:node-geom (en / ends box pmin pmax xmin ymin xmax ymax
                         dx dy p1 p2)
  "取节点块几何跨度信息（alist），无有效几何返回 nil。
优先端点属性；否则用 entity:getbox 包围盒取水平/竖直较长边。
键：p1/p2/span/bbox/source（endpoints 或 bbox）。"
  "alist 或 nil"
  "(at-dim:node-geom (car (entsel)))"
  (setq ends (at-dim:node-endpoints en))
  (if ends
      (list (cons "p1" (car ends))
            (cons "p2" (cadr ends))
            (cons "span" (distance (at-dim:pt2d (car ends))
                                   (at-dim:pt2d (cadr ends))))
            (cons "bbox" nil)
            (cons "source" "endpoints"))
    (progn
      (setq box (vl-catch-all-apply 'entity:getbox (list en 0.0)))
      (if (or (vl-catch-all-error-p box) (null box)
              (null (car box)) (null (cadr box)))
          nil
        (progn
          (setq pmin (car box)
                pmax (cadr box)
                xmin (car pmin)
                ymin (cadr pmin)
                xmax (car pmax)
                ymax (cadr pmax)
                dx (abs (- xmax xmin))
                dy (abs (- ymax ymin)))
          (if (>= dx dy)
              (setq p1 (list xmin (/ (+ ymin ymax) 2.0) 0.0)
                    p2 (list xmax (/ (+ ymin ymax) 2.0) 0.0))
            (setq p1 (list (/ (+ xmin xmax) 2.0) ymin 0.0)
                  p2 (list (/ (+ xmin xmax) 2.0) ymax 0.0)))
          (if (> (distance p1 p2) 1.0e-9)
              (list (cons "p1" p1)
                    (cons "p2" p2)
                    (cons "span" (distance p1 p2))
                    (cons "bbox" (list xmin ymin xmax ymax))
                    (cons "source" "bbox"))
            nil))))))

;;; ---------------------------------------------------------------
;;; AI 入口：节点长度真实尺寸标注
;;; ---------------------------------------------------------------

(defun at-dim:node-make-dim (info offset mode use-attr layer attr
                             / dim p1 p2)
  "内部：按几何信息创建单个尺寸标注，返回 DIMENSION ename 或 nil。"
  "ename 或 nil"
  "(at-dim:node-make-dim info 10 \"auto\" nil nil \"100\")"
  (setq p1 (cdr (assoc "p1" info))
        p2 (cdr (assoc "p2" info)))
  (if (or (null p1) (null p2))
      nil
    (progn
      (setq dim (vl-catch-all-apply
                 'at-dim:make-dim-for-seg
                 (list (at-dim:pt3 p1) (at-dim:pt3 p2) offset mode)))
      (if (or (null dim) (vl-catch-all-error-p dim))
          nil
        (progn
          (if (and (stringp layer) (/= layer ""))
              (vl-catch-all-apply 'at-dim:set-dxf (list dim 8 layer)))
          (if (and use-attr (stringp attr) (/= attr ""))
              (vl-catch-all-apply 'at-dim:set-dxf (list dim 1 attr)))
          dim)))))

(defun at-dim:node-dims-core (lst offset mode use-attr layer
                              / res en attr geom dim)
  "内部：遍历块参照创建节点尺寸，返回新 DIMENSION ename 列表。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:node-dims-core ents 10 \"auto\" nil nil)"
  (setq res nil)
  (foreach en lst
    (if (and en (p:enamep en)
             (= "INSERT" (at-dim:dxf en 0))
             (not (at-dim:layer-locked-p en)))
        (progn
          (setq attr (at-dim:node-length-attr en)
                geom (at-dim:node-geom en))
          (if (and geom
                   (or attr
                       (= "endpoints" (cdr (assoc "source" geom)))))
              (progn
                (setq dim (at-dim:node-make-dim
                           geom offset mode use-attr layer attr))
                (if (and dim (not (vl-catch-all-error-p dim)))
                    (setq res (cons dim res))))))))
  (if res (reverse res) nil))

(defun at-dim:ai-node-length-dims (ents opts / lst lay mode use-attr off res)
  "AI 调用入口：为带长度属性的节点块创建真实 DIMENSION，返回新标注 ename 列表。
ents 可为选择集/图元列表/nil（全图 INSERT）。
opts 为字符串键 alist（均可省略）：
  (\"offset\" . n)      标注偏移（缺省 6 倍字高）
  (\"mode\" . \"auto\"/\"linear\"/\"aligned\")
  (\"layer\" . \"层\")   标注图层（空/nil=当前层）
  (\"use-attr\" . T/nil) 非 nil 时用属性 L 作为标注文字覆盖，否则量测真实几何
块带端点坐标属性时按其坐标建标注，否则按包围盒较长边（水平/竖直）建标注。
无有效块返回 nil；整体置于 UNDO Begin/End 中。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:ai-node-length-dims (ssget '((0 . \"INSERT\"))) '((\"offset\" . 10)))"
  (setq lst (at-dim:to-ent-list ents))
  (if (null lst)
      (setq lst (pickset:to-list (ssget "_X" '((0 . "INSERT"))))))
  (if (null lst)
      (progn
        (princ "\nat-dim:ai-node-length-dims: 没有块参照。")
        nil)
    (progn
      (setq off (at-dim:norm-offset (at-dim:node-opt opts "offset" nil))
            mode (at-dim:norm-mode (at-dim:node-opt opts "mode" "auto"))
            use-attr (at-dim:node-opt opts "use-attr" nil)
            lay (at-dim:node-opt opts "layer" nil))
      (if (and (stringp lay) (/= lay ""))
          (at-dim:ensure-layer lay))
      (vl-catch-all-apply 'at-dim:undo-begin nil)
      (setq res (vl-catch-all-apply
                 'at-dim:node-dims-core
                 (list lst off mode use-attr lay)))
      (vl-catch-all-apply 'at-dim:undo-end nil)
      (cond
        ((vl-catch-all-error-p res)
         (princ (strcat "\nat-dim:ai-node-length-dims: "
                        (vl-catch-all-error-message res)))
         nil)
        (res res)
        (t nil)))))

;;; ---------------------------------------------------------------
;;; AI 入口：节点长度核对
;;; ---------------------------------------------------------------

(defun at-dim:node-infos (lst / res en attr exp geom)
  "内部：收集带长度属性块的信息 alist 表（无有效块返回 nil）。"
  "info alist 表 或 nil"
  "(at-dim:node-infos ents)"
  (setq res nil)
  (foreach en lst
    (if (and en (p:enamep en) (= "INSERT" (at-dim:dxf en 0)))
        (progn
          (setq attr (at-dim:node-length-attr en))
          (if attr
              (progn
                (setq exp (at-dim:node-num attr)
                      geom (at-dim:node-geom en))
                (if (and (numberp exp) geom)
                    (setq res
                          (cons (list (cons "ename" en)
                                      (cons "handle" (at-dim:node-handle en))
                                      (cons "attr" attr)
                                      (cons "expected" exp)
                                      (cons "p1" (cdr (assoc "p1" geom)))
                                      (cons "p2" (cdr (assoc "p2" geom)))
                                      (cons "span" (cdr (assoc "span" geom)))
                                      (cons "bbox" (cdr (assoc "bbox" geom))))
                                res))))))))
  (if res (reverse res) nil))

(defun at-dim:node-pt-in-bbox-p (pt bbox tol / x y)
  "判断二维点是否落在四元包围盒 (xmin ymin xmax ymax) 内（含容差）。"
  "T 或 nil"
  "(at-dim:node-pt-in-bbox-p '(5 5) '(0 0 10 10) 0.001)"
  (if (null bbox)
      nil
    (progn
      (setq x (car pt) y (cadr pt))
      (if (and (>= x (- (nth 0 bbox) tol))
               (<= x (+ (nth 2 bbox) tol))
               (>= y (- (nth 1 bbox) tol))
               (<= y (+ (nth 3 bbox) tol)))
          T
        nil))))

(defun at-dim:node-dim-dist (info dims tol / p1 p2 slen bbox hit d1 d2 dlen)
  "内部：在已有标注中匹配节点几何，返回匹配标注长度（数值）或 nil。"
  "数值 或 nil"
  "(at-dim:node-dim-dist info (at-dim:audit-dims) 0.001)"
  (setq p1 (at-dim:pt2d (cdr (assoc "p1" info)))
        p2 (at-dim:pt2d (cdr (assoc "p2" info)))
        slen (distance p1 p2)
        bbox (cdr (assoc "bbox" info))
        hit nil)
  (foreach dm dims
    (if (null hit)
        (progn
          (setq d1 (car dm)
                d2 (cadr dm)
                dlen (distance d1 d2))
          (cond
            ((or (and (at-dim:audit-pt-close-p p1 d1 tol)
                      (at-dim:audit-pt-close-p p2 d2 tol))
                 (and (at-dim:audit-pt-close-p p2 d1 tol)
                      (at-dim:audit-pt-close-p p1 d2 tol)))
             (setq hit dlen))
            ((and bbox
                  (<= (abs (- dlen slen)) tol)
                  (at-dim:node-pt-in-bbox-p d1 bbox tol)
                  (at-dim:node-pt-in-bbox-p d2 bbox tol))
             (setq hit dlen))))))
  hit)

(defun at-dim:node-row (info measured)
  "内部：构造核对结果行 alist（ename/handle/attr/measured/expected）。"
  "row alist"
  "(at-dim:node-row info 100.0)"
  (list (cons "ename" (cdr (assoc "ename" info)))
        (cons "handle" (cdr (assoc "handle" info)))
        (cons "attr" (cdr (assoc "attr" info)))
        (cons "measured" measured)
        (cons "expected" (cdr (assoc "expected" info)))))

(defun at-dim:node-classify (infos dims tol / missing mismatch ok
                             info expected found meas)
  "内部：把节点信息分为 (缺标表 不一致表 一致数)。"
  "列表 (missing mismatch ok)"
  "(at-dim:node-classify infos (at-dim:audit-dims) 0.001)"
  (setq missing nil mismatch nil ok 0)
  (foreach info infos
    (setq expected (cdr (assoc "expected" info))
          found (at-dim:node-dim-dist info dims tol))
    (if found
        (if (<= (abs (- found expected)) tol)
            (setq ok (1+ ok))
          (setq mismatch
                (cons (at-dim:node-row info found) mismatch)))
      (setq meas (cdr (assoc "span" info))
            missing
            (cons (at-dim:node-row info meas) missing))))
  (list (reverse missing) (reverse mismatch) ok))

(defun at-dim:ai-node-dim-audit (ents opts / lst tol fix infos dims pass
                                 missing mismatch ok missing-ens infos2 pass2)
  "AI 调用入口：核对节点长度属性 L 与实际标注/几何跨度是否一致。
ents 可为选择集/图元列表/nil（全图 INSERT）。
opts 字符串键 alist（可省略）：
  (\"tol\" . n)  比较容差（缺省 @dim:audit-tol）
  (\"fix\" . T)  为缺标块自动调用 ai-node-length-dims 补标后再核对
返回 ((\"total\" . n) (\"missing\" . rows) (\"mismatch\" . rows) (\"ok\" . n))；
rows 每项含 ename/handle/attr/measured/expected（measured/expected 为数值）。"
  "alist"
  "(at-dim:ai-node-dim-audit nil nil)"
  (setq lst (at-dim:to-ent-list ents))
  (if (null lst)
      (setq lst (pickset:to-list (ssget "_X" '((0 . "INSERT"))))))
  (setq tol (at-dim:audit-norm-tol (at-dim:node-opt opts "tol" nil))
        fix (at-dim:node-opt opts "fix" nil)
        infos (at-dim:node-infos lst)
        dims (at-dim:audit-dims)
        pass (at-dim:node-classify infos dims tol)
        missing (nth 0 pass)
        mismatch (nth 1 pass)
        ok (nth 2 pass))
  (if (and fix missing)
      (progn
        (setq missing-ens
              (mapcar
               (function (lambda (row) (cdr (assoc "ename" row))))
               missing))
        (at-dim:ai-node-length-dims missing-ens opts)
        (setq dims (at-dim:audit-dims)
              infos2 (at-dim:node-infos missing-ens)
              pass2 (at-dim:node-classify infos2 dims tol)
              missing (nth 0 pass2)
              mismatch (append mismatch (nth 1 pass2))
              ok (+ ok (nth 2 pass2)))))
  (list (cons "total" (+ ok (length missing) (length mismatch)))
        (cons "missing" missing)
        (cons "mismatch" mismatch)
        (cons "ok" ok)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-dim:node-length-dims (/ ss ents off res)
  "交互入口：选块（回车=全图）→ 输入偏移 → 按长度属性建真实尺寸标注。
返回新 DIMENSION ename 列表，无有效块返回 nil。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:node-length-dims)"
  (setq ss (ssget '((0 . "INSERT")))
        ents (if ss (pickset:to-list ss) nil))
  (setq off (getdist "\n标注偏移距离 <默认6倍字高>: "))
  (setq res (at-dim:ai-node-length-dims
             ents (list (cons "offset" off))))
  (if res
      (princ (strcat "\n节点长度标注：已创建 " (itoa (length res)) " 个标注。"))
    (princ "\n节点长度标注：未找到有效节点块。"))
  (princ)
  res)

(defun at-dim:node-dim-audit (/ ss ents res total missing mismatch ok n)
  "交互入口：选块（回车=全图）核对节点长度属性与实际标注/几何跨度。
打印一致/缺标/不一致统计及前 10 条明细，返回核对 alist。"
  "alist"
  "(at-dim:node-dim-audit)"
  (setq ss (ssget '((0 . "INSERT")))
        ents (if ss (pickset:to-list ss) nil)
        res (at-dim:ai-node-dim-audit ents nil)
        total (cdr (assoc "total" res))
        missing (cdr (assoc "missing" res))
        mismatch (cdr (assoc "mismatch" res))
        ok (cdr (assoc "ok" res)))
  (princ (strcat "\n节点长度核对：共 " (itoa total) " 块，一致 " (itoa ok)
                 "，缺标 " (itoa (length missing))
                 "，不一致 " (itoa (length mismatch)) "。"))
  (setq n 0)
  (foreach row missing
    (if (< n 10)
        (progn
          (princ (strcat "\n  [缺标] 句柄=" (cdr (assoc "handle" row))
                         " 属性=" (cdr (assoc "attr" row))
                         " 实测=" (at-dim:fmt-num (cdr (assoc "measured" row)))
                         " 期望=" (cdr (assoc "expected" row))))
          (setq n (1+ n)))))
  (setq n 0)
  (foreach row mismatch
    (if (< n 10)
        (progn
          (princ (strcat "\n  [不一致] 句柄=" (cdr (assoc "handle" row))
                         " 属性=" (cdr (assoc "attr" row))
                         " 实测=" (at-dim:fmt-num (cdr (assoc "measured" row)))
                         " 期望=" (cdr (assoc "expected" row))))
          (setq n (1+ n)))))
  (princ)
  res)

(princ)
