;;; ============================================================
;;; at-arch/energy.lsp — 建筑节能：体形系数 / 窗墙面积比（住建局职责 2）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R1.1
;;; 限值表为参考示例，转 stable 前须按项目适用标准校核（同文件 §9 校核记录）。
;;; 入口：at-arch:energy-check（交互）/ at-arch:ai-energy-check（AI，无交互）
;;; ============================================================
(vl-load-com)
(if (null geometry:dist-pt-line) (require 'geometry:*))

(@:define-config '@arch:energy-region "hebei" "节能限值地区：gb55015/hebei/tianjin（见 at-arch:energy-limits）")
(@:define-config '@arch:energy-wall-layer "*墙*,*WALL*,Q*,*外墙*" "外墙图层（通配符，逗号分隔）")
(@:define-config '@arch:energy-window-layer "*窗*,*WINDOW*,MC*,*门窗*" "外窗图层/块名（通配符，逗号分隔）")
(@:define-config '@arch:energy-mark 1 "超限朝向的外窗标记颜色(ACI)，0=不标记")

;; 限值表："shape" = 体形系数（按层数分档），"wwr" = 单一立面窗墙面积比（按朝向）
;; 数值为参考示例（JGJ26-2018 / GB55015 居住建筑常用档），待专业校核后再发布 stable。
(setq at-arch:energy-limits
      '(("gb55015" . (("shape" . ((3 . 0.52) (8 . 0.33) (99 . 0.30)))
                      ("wwr" . (("南" . 0.45) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                      ("note" . "GB 55015-2021 居住建筑参考值（示例，待校核）")))
        ("hebei" . (("shape" . ((3 . 0.52) (8 . 0.33) (99 . 0.30)))
                    ("wwr" . (("南" . 0.45) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                    ("note" . "河北省居住建筑节能 75% 参考值（示例，待校核）")))
        ("tianjin" . (("shape" . ((3 . 0.52) (8 . 0.33) (99 . 0.30)))
                      ("wwr" . (("南" . 0.45) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                      ("note" . "天津 DB29-1 参考值（示例，待校核）")))))

(@:add-menus
 '(("@建筑节能"
    ("窗墙比/体形系数检查" "(at-arch:energy-check)")
    ("节能限值表" "(at-arch:energy-limits-show)")
    ("导入地区限值表" "(at-arch:energy-limits-import)"))))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-arch:energy-ent-list (ss / res i n)
  "内部：把选择集 / ename / ename 列表统一成 ename 列表。"
  "ename 列表或 nil"
  "(at-arch:energy-ent-list (ssget))"
  (cond
    ((null ss) nil)
    ((listp ss) ss)
    ((= (type ss) 'ENAME) (list ss))
    ((= (type ss) 'PICKSET)
     (setq res nil i 0 n (sslength ss))
     (while (< i n)
       (setq res (cons (ssname ss i) res))
       (setq i (1+ i)))
     (reverse res))
    (t nil)))

(defun at-arch:energy-closed-p (e / fl)
  "内部：LWPOLYLINE 是否闭合。"
  "T 或 nil"
  "(at-arch:energy-closed-p (car (entsel)))"
  (setq fl (entity:getdxf e 70))
  (if (and (numberp fl) (= 1 (logand 1 fl))) T nil))

(defun at-arch:energy-angle->orient (ang)
  "把弧度方向角换算为朝向（90°=北，按 CAD 世界坐标）。"
  "字符串：\"东\" / \"北\" / \"西\" / \"南\""
  "(at-arch:energy-angle->orient 0.0) => \"东\""
  (setq ang (rem (* 180.0 (/ ang pi)) 360.0))
  (if (< ang 0.0) (setq ang (+ ang 360.0)))
  (cond ((or (< ang 45.0) (>= ang 315.0)) "东")
        ((< ang 135.0) "北")
        ((< ang 225.0) "西")
        (t "南")))

(defun at-arch:energy-segments (e / typ pts n i res)
  "取图元的二维线段表（LINE / LWPOLYLINE，按顶点折线，忽略 bulge）。"
  "((p1 p2) ...) 或 nil"
  "(at-arch:energy-segments (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
    ((= typ "LINE")
     (list (list (entity:getdxf e 10) (entity:getdxf e 11))))
    ((= typ "LWPOLYLINE")
     (setq pts (entity:getdxf e 10))
     (if (not (listp pts)) (setq pts (list pts)))
     (setq n (length pts) i 0 res nil)
     (while (< i (1- n))
       (setq res (cons (list (nth i pts) (nth (1+ i) pts)) res))
       (setq i (1+ i)))
     (if (and (at-arch:energy-closed-p e) (> n 2))
         (setq res (cons (list (nth (1- n) pts) (car pts)) res)))
     (reverse res))
    (t nil)))

(defun at-arch:energy-bbox-area (e / obj minp maxp)
  "取图元轴对齐包围盒面积；取不到返回 nil。"
  "实数或 nil"
  "(at-arch:energy-bbox-area (car (entsel)))"
  (setq obj (vlax-ename->vla-object e))
  (if (and obj
           (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-getboundingbox (list obj 'minp 'maxp)))))
      (progn
        (setq minp (vlax-safearray->list minp)
              maxp (vlax-safearray->list maxp))
        (* (abs (- (car maxp) (car minp))) (abs (- (cadr maxp) (cadr minp)))))
    nil))

(defun at-arch:energy-area (e / typ obj a)
  "取外窗面积：圆按 πr²，闭合多段线按 vla-Area，其它按包围盒。"
  "实数或 nil"
  "(at-arch:energy-area (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
    ((= typ "CIRCLE")
     (setq a (entity:getdxf e 40))
     (if (numberp a) (* pi a a) nil))
    ((and (= typ "LWPOLYLINE") (at-arch:energy-closed-p e))
     (setq obj (vlax-ename->vla-object e))
     (if (and obj
              (not (vl-catch-all-error-p
                    (setq a (vl-catch-all-apply 'vla-get-Area (list obj))))))
         a
       nil))
    (t (at-arch:energy-bbox-area e))))

(defun at-arch:energy-center (e / typ obj minp maxp)
  "取图元定位点：块/文字取插入点，其它取包围盒中心。"
  "三维点或 nil"
  "(at-arch:energy-center (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (if (member typ '("INSERT" "TEXT" "MTEXT" "ATTRIB"))
      (entity:getdxf e 10)
    (progn
      (setq obj (vlax-ename->vla-object e))
      (if (and obj
               (not (vl-catch-all-error-p
                     (vl-catch-all-apply 'vla-getboundingbox (list obj 'minp 'maxp)))))
          (progn
            (setq minp (vlax-safearray->list minp)
                  maxp (vlax-safearray->list maxp))
            (list (* 0.5 (+ (car minp) (car maxp)))
                  (* 0.5 (+ (cadr minp) (cadr maxp)))
                  0.0))
        nil))))

(defun at-arch:energy-nearest-orient (pt segs / best d ori)
  "点到墙段集合中最近墙段的朝向。"
  "朝向字符串或 nil"
  "(at-arch:energy-nearest-orient '(0 0 0) (at-arch:energy-segments (car (entsel))))"
  (setq best 1e99 ori nil)
  (foreach seg segs
    (setq d (geometry:dist-pt-line pt seg))
    (if (and (numberp d) (< d best))
        (setq best d
              ori (at-arch:energy-angle->orient
                   (angle (car seg) (cadr seg))))))
  ori)

;;; ---------------------------------------------------------------
;;; 面积统计
;;; ---------------------------------------------------------------

(defun at-arch:energy-wall-areas (ss height / acc e segs d ori)
  "统计外墙各朝向面积（长度×层高），按顶点折线计算。"
  "((\"东\" . 面积) (\"北\" . 面积) (\"西\" . 面积) (\"南\" . 面积))"
  "(at-arch:energy-wall-areas (ssget) 3.0)"
  (setq acc '(("东" . 0.0) ("北" . 0.0) ("西" . 0.0) ("南" . 0.0)))
  (if (and (numberp height) (> height 0.0))
      (foreach e (at-arch:energy-ent-list ss)
        (foreach seg (at-arch:energy-segments e)
          (setq d (distance (car seg) (cadr seg)))
          (if (> d 0.0)
              (progn
                (setq ori (at-arch:energy-angle->orient
                           (angle (car seg) (cadr seg))))
                (setq acc (subst (cons ori (+ (cdr (assoc ori acc)) (* d height)))
                                 (assoc ori acc)
                                 acc)))))))
  acc)

(defun at-arch:energy-window-areas (ss segs / acc e a c ori)
  "统计外窗各朝向面积，外窗按到最近外墙段的距离归属朝向。"
  "((\"东\" . 面积) ...) 结构同墙面积"
  "(at-arch:energy-window-areas (ssget) segs)"
  (setq acc '(("东" . 0.0) ("北" . 0.0) ("西" . 0.0) ("南" . 0.0)))
  (foreach e (at-arch:energy-ent-list ss)
    (setq a (at-arch:energy-area e)
          c (at-arch:energy-center e))
    (if (and (numberp a) (> a 0.0) c)
        (progn
          (setq ori (at-arch:energy-nearest-orient c segs))
          (if ori
              (setq acc (subst (cons ori (+ (cdr (assoc ori acc)) a))
                               (assoc ori acc)
                               acc))))))
  acc)

(defun at-arch:energy-segs-of (ss / res)
  "把选择集中所有墙段拼成一个表（供窗归属使用）。"
  "((p1 p2) ...)"
  "(at-arch:energy-segs-of (ssget))"
  (setq res nil)
  (foreach e (at-arch:energy-ent-list ss)
    (setq res (append res (at-arch:energy-segments e))))
  res)

(defun at-arch:energy-perimeter (segs / s)
  "墙段总长（外墙周长）。"
  "实数"
  "(at-arch:energy-perimeter segs)"
  (setq s 0.0)
  (foreach seg segs (setq s (+ s (distance (car seg) (cadr seg)))))
  s)

(defun at-arch:energy-footprint (ss / a e obj a2)
  "闭合多段线围合面积之和（外墙占地）。无闭合外墙返回 nil。"
  "实数或 nil"
  "(at-arch:energy-footprint (ssget))"
  (setq a 0.0)
  (foreach e (at-arch:energy-ent-list ss)
    (if (and (= "LWPOLYLINE" (entity:getdxf e 0))
             (at-arch:energy-closed-p e))
        (progn
          (setq obj (vlax-ename->vla-object e))
          (if (and obj
                   (not (vl-catch-all-error-p
                         (setq a2 (vl-catch-all-apply 'vla-get-Area (list obj))))))
              (setq a (+ a a2))))))
  (if (> a 0.0) a nil))

;;; ---------------------------------------------------------------
;;; 限值与判定
;;; ---------------------------------------------------------------

(defun at-arch:energy-limits-for (region / hit)
  "按地区代号取限值表；未知地区回退 gb55015。"
  "alist：shape / wwr / note 三个字段"
  "(at-arch:energy-limits-for \"hebei\")"
  (if (null region) (setq region (@:get-config '@arch:energy-region)))
  (if (setq hit (assoc region at-arch:energy-limits))
      (cdr hit)
    (cdr (assoc "gb55015" at-arch:energy-limits))))

(defun at-arch:energy-shape-limit (storeys region / lst hit)
  "按地上层数取体形系数限值。"
  "实数或 nil"
  "(at-arch:energy-shape-limit 6 \"hebei\")"
  (setq lst (cdr (assoc "shape" (at-arch:energy-limits-for region))))
  (foreach x lst
    (if (and (null hit) (numberp storeys) (<= storeys (car x)))
        (setq hit (cdr x))))
  hit)

(defun at-arch:energy-wwr-limit (orient region / lst)
  "取某朝向的窗墙面积比限值。"
  "实数或 nil"
  "(at-arch:energy-wwr-limit \"南\" \"hebei\")"
  (setq lst (cdr (assoc "wwr" (at-arch:energy-limits-for region))))
  (cdr (assoc orient lst)))

(defun at-arch:energy-limits-valid-p (data / ok x)
  "校验一份地区限值数据：shape 为 (层数 . 值)，wwr 为 (朝向 . 值)。"
  "T 或 nil"
  "(at-arch:energy-limits-valid-p (at-arch:energy-limits-for \"hebei\"))"
  (setq ok T)
  (if (or (null data)
          (null (cdr (assoc "shape" data)))
          (null (cdr (assoc "wwr" data))))
      (setq ok nil))
  (foreach x (cdr (assoc "shape" data))
    (if (not (and (consp x) (numberp (car x)) (numberp (cdr x))))
        (setq ok nil)))
  (foreach x (cdr (assoc "wwr" data))
    (if (not (and (consp x) (= (type (car x)) 'STR) (numberp (cdr x))))
        (setq ok nil)))
  (if ok T nil))

(defun at-arch:energy-limits-set (region data / hit)
  "设置或替换某地区限值，data 结构同 at-arch:energy-limits 的单地区条目。"
  "该地区限值 alist 或 nil"
  "(at-arch:energy-limits-set \"demo\" (at-arch:energy-limits-for \"hebei\"))"
  (if (and (stringp region) (> (strlen region) 0)
           (at-arch:energy-limits-valid-p data))
      (progn
        (setq hit (assoc region at-arch:energy-limits))
        (if hit
            (setq at-arch:energy-limits
                  (subst (cons region data) hit at-arch:energy-limits))
          (setq at-arch:energy-limits
                (append at-arch:energy-limits (list (cons region data)))))
        (at-arch:energy-limits-for region))
    (progn
      (princ "\nat-arch: 限值数据格式不正确（需 shape/wwr 且数值有效）。")
      nil)))

(defun at-arch:energy-limits-file (file / res n pair)
  "从 .lsp 文件导入地区限值表（末表达式返回 ((地区 . 数据) ...)），逐个合并。"
  "成功导入的地区数，失败返回 nil"
  "(at-arch:energy-limits-file \"d:/limits.lsp\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nat-arch: 限值文件不存在 " (if file file "")))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (or (vl-catch-all-error-p res) (not (listp res)))
         (progn (princ "\nat-arch: 限值文件无效（末表达式须返回 alist）。") nil)
       (progn
         (setq n 0)
         (foreach pair res
           (if (and (consp pair) (= (type (car pair)) 'STR)
                    (at-arch:energy-limits-set (car pair) (cdr pair)))
               (setq n (1+ n))))
         (if (> n 0) n nil))))))

(defun at-arch:energy-limits-import (/ f n)
  "交互命令：选择限值文件导入并显示合并后的限值表。"
  "导入地区数或 nil"
  "(at-arch:energy-limits-import)"
  (setq f (getfiled "选择节能限值表文件（.lsp）" "" "lsp" 0))
  (setq n (if f (at-arch:energy-limits-file f) nil))
  (cond ((null n) (princ "\nat-arch: 未导入。"))
        (t (princ (strcat "\nat-arch: 已导入 " (itoa n) " 个地区限值。"))
           (at-arch:energy-limits-show)))
  n)

(defun at-arch:shape-coefficient (perimeter area height)
  "体形系数 = 外表面积/体积 = 1/高度 + 周长/面积（单一地上体量、平屋面）。"
  "实数或 nil"
  "(at-arch:shape-coefficient 60.0 200.0 3.0) => 0.6333"
  (if (and (numberp perimeter) (numberp area) (numberp height)
           (> area 0.0) (> height 0.0) (> perimeter 0.0))
      (+ (/ 1.0 height) (/ perimeter area))
    nil))

(defun at-arch:ai-shape-check (area perimeter height storeys region / s lim)
  "AI 入口：按数值直接判定体形系数（不读图）。"
  "alist：shape / shape-limit / shape-ok / violations 字段，或 nil"
  "(at-arch:ai-shape-check 200.0 60.0 3.0 5 \"hebei\")"
  (setq s (at-arch:shape-coefficient perimeter area height))
  (if (null s)
      nil
      (progn
        (setq lim (at-arch:energy-shape-limit storeys region))
        (list (cons "shape" s)
              (cons "shape-limit" lim)
              (cons "shape-ok" (if lim (<= s lim) T))
              (cons "violations"
                    (if (and lim (> s lim))
                        (list (strcat "体形系数 " (rtos s 2 3)
                                      " > 限值 " (rtos lim 2 3)))
                      nil))))))

(defun at-arch:energy-wwr (wall win / res ori w a)
  "由分朝向墙/窗面积算窗墙面积比，墙面积为 0 的朝向跳过。"
  "((\"南\" . 比值) ...)"
  "(at-arch:energy-wwr wall win)"
  (setq res nil)
  (foreach x wall
    (setq ori (car x)
          w (cdr x)
          a (cdr (assoc ori win)))
    (if (and (numberp w) (> w 0.0))
        (setq res (cons (cons ori (/ a w)) res))))
  (reverse res))

(defun at-arch:energy-wwr-violations (wwr region / res ori r lim)
  "窗墙面积比超限的朝向说明表。"
  "字符串列表或 nil"
  "(at-arch:energy-wwr-violations ((\"南\" . 0.5)) \"hebei\")"
  (setq res nil)
  (foreach x wwr
    (setq ori (car x) r (cdr x) lim (at-arch:energy-wwr-limit ori region))
    (if (and lim (> r lim))
        (setq res (cons (strcat ori "向窗墙比 " (rtos r 2 3)
                                " > 限值 " (rtos lim 2 3))
                        res))))
  (reverse res))

(defun at-arch:energy-bad-orients (wwr region / res)
  "窗墙比超限的朝向列表（供上色用）。"
  "字符串列表"
  "(at-arch:energy-bad-orients wwr \"hebei\")"
  (setq res nil)
  (foreach x wwr
    (if (and (at-arch:energy-wwr-limit (car x) region)
             (> (cdr x) (at-arch:energy-wwr-limit (car x) region)))
        (setq res (cons (car x) res))))
  res)

;;; ---------------------------------------------------------------
;;; 主入口
;;; ---------------------------------------------------------------

(defun at-arch:ai-energy-check (walls windows height storeys region
                                / segs wall win wwr shape foot peri viol lim)
  "AI 入口：按图元统计窗墙比与体形系数并判定，不取点、不弹框。
walls/windows 为选择集或 ename 列表；height 层高；storeys 地上层数；
region 地区代号（nil 取配置）。外墙无效返回 nil。"
  "alist 或 nil"
  "(at-arch:ai-energy-check (ssget) nil 3.0 6 \"hebei\")"
  (setq segs (at-arch:energy-segs-of walls))
  (if (or (null segs) (not (numberp height)) (<= height 0.0))
      (progn (princ "\nat-arch: 外墙选择为空或层高无效。") nil)
      (progn
        (setq wall (at-arch:energy-wall-areas walls height)
              win (at-arch:energy-window-areas windows segs)
              wwr (at-arch:energy-wwr wall win)
              foot (at-arch:energy-footprint walls)
              peri (at-arch:energy-perimeter segs)
              shape (if foot (at-arch:shape-coefficient peri foot height) nil)
              lim (at-arch:energy-shape-limit storeys region)
              viol (append
                    (at-arch:energy-wwr-violations wwr region)
                    (if (and shape lim (> shape lim))
                        (list (strcat "体形系数 " (rtos shape 2 3)
                                      " > 限值 " (rtos lim 2 3)))
                      nil)))
        (list (cons "region" (if region region (@:get-config '@arch:energy-region)))
              (cons "height" height)
              (cons "storeys" storeys)
              (cons "wall" wall)
              (cons "window" win)
              (cons "wwr" wwr)
              (cons "wwr-bad" (at-arch:energy-bad-orients wwr region))
              (cons "shape" shape)
              (cons "shape-limit" lim)
              (cons "shape-ok" (if (and shape lim) (<= shape lim) nil))
              (cons "violations" viol)))))

(defun at-arch:energy-set-color (e c / ed)
  "内部：修改图元颜色索引。"
  "T 或 nil"
  "(at-arch:energy-set-color (car (entsel)) 1)"
  (setq ed (entget e))
  (if ed
      (progn
        (if (assoc 62 ed)
            (setq ed (subst (cons 62 c) (assoc 62 ed) ed))
          (setq ed (append ed (list (cons 62 c)))))
        (entmod ed))
    nil))

(defun at-arch:energy-mark-bad (windows segs bad c / e p ori n)
  "把超限朝向的外窗改色。返回修改数量。"
  "整数"
  "(at-arch:energy-mark-bad win segs '(\"南\") 1)"
  (setq n 0)
  (if (and (numberp c) (> c 0))
      (foreach e (at-arch:energy-ent-list windows)
        (setq p (at-arch:energy-center e)
              ori (if p (at-arch:energy-nearest-orient p segs) nil))
        (if (and ori (member ori bad))
            (if (at-arch:energy-set-color e c) (setq n (1+ n))))))
  n)

(defun at-arch:energy-print (res / w x)
  "命令行打印节能检查结果。"
  "nil"
  "(at-arch:energy-print (at-arch:ai-energy-check ...))"
  (princ (strcat "\n=== 节能检查（地区：" (cdr (assoc "region" res))
                 "，层高 " (rtos (cdr (assoc "height" res)) 2 2)
                 "，地上 " (if (numberp (cdr (assoc "storeys" res)))
                           (itoa (cdr (assoc "storeys" res))) "?") " 层）==="))
  (foreach x (cdr (assoc "wall" res))
    (princ (strcat "\n  外墙 " (car x) "：" (rtos (cdr x) 2 2) " m²")))
  (foreach x (cdr (assoc "wwr" res))
    (princ (strcat "\n  窗墙比 " (car x) "：" (rtos (cdr x) 2 3)
                   "（限值 "
                   (if (at-arch:energy-wwr-limit (car x) (cdr (assoc "region" res)))
                       (rtos (at-arch:energy-wwr-limit
                              (car x) (cdr (assoc "region" res))) 2 2)
                     "未配置")
                   "）")))
  (if (cdr (assoc "shape" res))
      (princ (strcat "\n  体形系数：" (rtos (cdr (assoc "shape" res)) 2 3)
                     (if (cdr (assoc "shape-limit" res))
                         (strcat "（限值 " (rtos (cdr (assoc "shape-limit" res)) 2 2) "）")
                       "（无对应层数限值）")))
    (princ "\n  体形系数：未取到闭合外墙，跳过"))
  (if (cdr (assoc "violations" res))
      (progn
        (princ "\n  [不符合项]")
        (foreach x (cdr (assoc "violations" res))
          (princ (strcat "\n   - " x))))
    (princ "\n  结论：未发现超限项"))
  (princ))

(defun at-arch:energy-check (/ hgt n sw swin res bad)
  "交互命令：统计窗墙比/体形系数并标注超限朝向的外窗。"
  "结果 alist 或 nil"
  "(at-arch:energy-check)"
  (setq hgt (getreal "\n层高 <3.0>: "))
  (if (or (null hgt) (<= hgt 0.0)) (setq hgt 3.0))
  (setq n (getint "\n地上层数 <6>: "))
  (if (null n) (setq n 6))
  (princ "\n选择外墙（LINE / LWPOLYLINE，闭合多段线可算体形系数）：")
  (setq sw (ssget '((0 . "LINE,LWPOLYLINE"))))
  (princ "\n选择外窗（块 / 闭合多段线 / 圆）：")
  (setq swin (ssget))
  (setq res (at-arch:ai-energy-check sw swin hgt n
                                     (@:get-config '@arch:energy-region)))
  (if res
      (progn
        (at-arch:energy-print res)
        (setq bad (cdr (assoc "wwr-bad" res)))
        (if bad
            (princ (strcat "\n已标记 " (itoa (at-arch:energy-mark-bad
                                              swin (at-arch:energy-segs-of sw) bad
                                              (@:get-config '@arch:energy-mark)))
                           " 个超限外窗。"))))
    (princ "\n未取到有效外墙，未计算。"))
  res)

(defun at-arch:energy-limits-show (/ lst x)
  "命令行显示当前地区限值表。"
  "nil"
  "(at-arch:energy-limits-show)"
  (setq lst (at-arch:energy-limits-for (@:get-config '@arch:energy-region)))
  (princ (strcat "\n地区：" (@:get-config '@arch:energy-region)
                 "；" (cdr (assoc "note" lst))))
  (princ "\n体形系数限值（按层数）：")
  (foreach x (cdr (assoc "shape" lst))
    (princ (strcat "\n  ≤" (itoa (car x)) " 层：" (rtos (cdr x) 2 2))))
  (princ "\n窗墙面积比限值：")
  (foreach x (cdr (assoc "wwr" lst))
    (princ (strcat "\n  " (car x) "向：" (rtos (cdr x) 2 2))))
  (princ))
