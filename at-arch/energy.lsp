;;; ============================================================
;;; at-arch/energy.lsp — 建筑节能：体形系数 / 窗墙面积比（住建局职责 2）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R1.1
;;; 限值表已按 GB 55015-2021 / 河北 DB13(J)185-2020 / 天津 DB29-1-2013 校核（2026-12-27）。
;;; 入口：at-arch:energy-check（交互）/ at-arch:ai-energy-check（AI，无交互）
;;; ============================================================
(vl-load-com)
(if (null geometry:dist-pt-line) (require 'geometry:*))

(@:define-config '@arch:energy-region "hebei" "节能限值地区：gb55015/hebei/tianjin（见 at-arch:energy-limits，按居住建筑寒冷地区）")
(@:define-config '@arch:energy-wall-layer "*墙*,*WALL*,Q*,*外墙*" "外墙图层（通配符，逗号分隔）")
(@:define-config '@arch:energy-window-layer "*窗*,*WINDOW*,MC*,*门窗*" "外窗图层/块名（通配符，逗号分隔）")
(@:define-config '@arch:energy-mark 1 "超限朝向的外窗标记颜色(ACI)，0=不标记")
(@:define-config '@arch:daylight-transmittance 0.6 "采光系数估算：窗玻璃透射比 τ")
(@:define-config '@arch:daylight-obstruction 0.8 "采光系数估算：室外遮挡折减系数 θ")
(@:define-config '@arch:daylight-utilization 0.35 "采光系数估算：采光利用系数 η（含室内反射/维护折减）")
(@:define-config '@arch:daylight-mark 12 "采光系数不合规房间标记颜色(ACI)，0=不标记")

;; 限值表："shape" = 体形系数（按层数上限分档），"wwr" = 单一立面窗墙面积比（按朝向）
;; 2026-12-27 校核：居住建筑限值，按各标准寒冷地区取值。
;; GB 55015-2021 表3.1.2/3.1.4：≤3层/>3层；北0.30、东西0.35、南0.50。
;; DB13(J)185-2020（河北75%）表4.1.3/4.1.4：与国标寒冷地区一致。
;; DB29-1-2013 表4.1.3/4.1.4：≤3/4-8/9-13/≥14层；南0.30~0.70、北0.30、东西0.35；
;; 新版 DB/T29-1-2026 自 2026-09-01 实施，项目应按新版正式文本复核。
(setq at-arch:energy-limits
      '(("gb55015" . (("shape" . ((3 . 0.57) (99 . 0.33)))
                      ("wwr" . (("南" . 0.50) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                      ("note" . "GB 55015-2021 表3.1.2/3.1.4 居住建筑·寒冷地区")))
        ("hebei" . (("shape" . ((3 . 0.57) (99 . 0.33)))
                    ("wwr" . (("南" . 0.50) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                    ("note" . "DB13(J)185-2020 表4.1.3/4.1.4 居住建筑·寒冷地区（节能75%）")))
        ("tianjin" . (("shape" . ((3 . 0.52) (8 . 0.33) (13 . 0.30) (99 . 0.26)))
                      ("wwr" . (("南" . 0.70) ("北" . 0.30) ("东" . 0.35) ("西" . 0.35)))
                      ("note" . "DB29-1-2013 表4.1.3/4.1.4 居住建筑（南向0.30~0.70；新版DB/T29-1-2026按正式文本复核）")))))

(@:add-menus
 '(("@建筑节能"
    ("窗墙比/体形系数检查" "(at-arch:energy-check)")
    ("填写节能登记表" "(at-arch:energy-form)")
    ("生成节能专篇（文本）" "(at-arch:energy-brochure)")
    ("节能限值表" "(at-arch:energy-limits-show)")
    ("导入地区限值表" "(at-arch:energy-limits-import)")
    ("采光系数检查" "(at-arch:daylight-check)"))))

(setq at-arch:*energy-last* nil)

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
        (setq at-arch:*energy-last*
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
                    (cons "violations" viol))))))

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

;;; ---------------------------------------------------------------
;;; 节能登记表 / 专篇（R1.2，需求 Z3）
;;; ---------------------------------------------------------------

(defun at-arch:energy-join (lst sep / s x)
  "内部：用分隔符拼接字符串表。"
  "字符串"
  "(at-arch:energy-join '(\"a\" \"b\") \"；\") => \"a；b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (if x x "") (strcat s sep (if x x "")))))
  s)

(defun at-arch:energy-wwr-text (wwr orient / hit)
  "内部：取某朝向窗墙比的显示文本，缺失返回空串。"
  "字符串"
  "(at-arch:energy-wwr-text '((\"南\" . 0.4)) \"南\") => \"0.400\""
  (setq hit (assoc orient wwr))
  (if (and hit (numberp (cdr hit))) (rtos (cdr hit) 2 3) ""))

(defun at-arch:energy-form-values (res / wwr region)
  "把节能计算结果转成「字段 . 文本」表，供登记表属性匹配。"
  "alist 或 nil"
  "(at-arch:energy-form-values at-arch:*energy-last*)"
  (if (null res)
      nil
    (progn
      (setq wwr (cdr (assoc "wwr" res))
            region (cdr (assoc "region" res)))
      (list
       (cons "地区" (if region region ""))
       (cons "层数" (if (numberp (cdr (assoc "storeys" res)))
                        (itoa (fix (cdr (assoc "storeys" res)))) ""))
       (cons "体形系数限值" (if (numberp (cdr (assoc "shape-limit" res)))
                                 (rtos (cdr (assoc "shape-limit" res)) 2 3) ""))
       (cons "体形系数" (if (numberp (cdr (assoc "shape" res)))
                             (rtos (cdr (assoc "shape" res)) 2 3) ""))
       (cons "南向窗墙比" (at-arch:energy-wwr-text wwr "南"))
       (cons "北向窗墙比" (at-arch:energy-wwr-text wwr "北"))
       (cons "东向窗墙比" (at-arch:energy-wwr-text wwr "东"))
       (cons "西向窗墙比" (at-arch:energy-wwr-text wwr "西"))
       (cons "结论" (if (cdr (assoc "violations" res))
                        (strcat "不满足："
                                (at-arch:energy-join
                                 (cdr (assoc "violations" res)) "；"))
                      "满足"))))))

(defun at-arch:energy-tag-match (tag label)
  "内部：属性标签是否对应目标字段；只做关键词匹配，避免误填。"
  "T 或 nil"
  "(at-arch:energy-tag-match \"南向窗墙比\" \"南向窗墙比\") => T"
  (cond
    ((= label "体形系数限值")
     (or (vl-string-search "体形系数限" tag)
         (vl-string-search "体型系数限" tag)))
    ((= label "体形系数")
     (or (vl-string-search "体形系数" tag)
         (vl-string-search "体型系数" tag)))
    ((= label "南向窗墙比")
     (and (vl-string-search "南" tag) (vl-string-search "窗" tag)))
    ((= label "北向窗墙比")
     (and (vl-string-search "北" tag) (vl-string-search "窗" tag)))
    ((= label "东向窗墙比")
     (and (vl-string-search "东" tag) (vl-string-search "窗" tag)))
    ((= label "西向窗墙比")
     (and (vl-string-search "西" tag) (vl-string-search "窗" tag)))
    ((= label "层数")
     (and (vl-string-search "层" tag) (not (vl-string-search "层高" tag))))
    ((= label "地区")
     (or (vl-string-search "地区" tag)
         (vl-string-search "气候" tag)
         (vl-string-search "标准" tag)))
    ((= label "结论")
     (or (vl-string-search "结论" tag)
         (vl-string-search "判定" tag)
         (vl-string-search "审查" tag)))
    (t nil)))

(defun at-arch:energy-attrib-pairs (e / sub ed res)
  "内部：读取块参照的属性 ((标签 . ATTRIB ename) ...)。"
  "alist 或 nil"
  "(at-arch:energy-attrib-pairs (car (entsel)))"
  (setq sub (entnext e) res nil)
  (while (and sub (setq ed (entget sub))
              (/= "SEQEND" (cdr (assoc 0 ed))))
    (if (= "ATTRIB" (cdr (assoc 0 ed)))
        (setq res (cons (cons (cdr (assoc 2 ed)) sub) res)))
    (setq sub (entnext sub)))
  (reverse res))

(defun at-arch:energy-attrib-set (sub val / ed)
  "内部：写单个 ATTRIB 的值（组码 1）。"
  "T 或 nil"
  "(at-arch:energy-attrib-set attrib-ename \"0.52\")"
  (setq ed (entget sub))
  (if (and ed (assoc 1 ed) (numberp val))
      (setq val (rtos val 2 3)))
  (if (and ed (assoc 1 ed))
      (progn
        (setq ed (subst (cons 1 (if (stringp val) val (vl-princ-to-string val)))
                        (assoc 1 ed) ed))
        (if (entmod ed) T nil))
    nil))

(defun at-arch:ai-energy-form (values tmpl-block
                               / fields atts e used n missing lab hit pair)
  "AI 入口：把节能计算结果写入登记表图块属性（不取点、不弹框）。
values 为 at-arch:ai-energy-check 的结果；tmpl-block 为 INSERT 的 ename 或块名。
按属性标签关键词匹配：地区/层数/体形系数(限值)/南东北西窗墙比/结论。"
  "alist 或 nil"
  "(at-arch:ai-energy-form at-arch:*energy-last* \"节能登记表\")"
  (cond
    ((null values)
     (princ "\nat-arch: 无节能计算结果。")
     nil)
    ((= (type tmpl-block) 'ENAME) (setq e tmpl-block))
    ((stringp tmpl-block)
     (setq e (if (ssget "_X" (list (cons 0 "INSERT")
                                   (cons 2 tmpl-block)))
                 (ssname (ssget "_X" (list (cons 0 "INSERT")
                                           (cons 2 tmpl-block))) 0)
               nil)))
    (t (setq e nil)))
  (if (or (null e) (/= (entity:getdxf e 0) "INSERT"))
      (progn (princ "\nat-arch: 未找到登记表图块。") nil)
    (progn
      (setq fields (at-arch:energy-form-values values)
            atts (at-arch:energy-attrib-pairs e)
            used nil n 0 missing nil)
      (foreach lab fields
        (if (/= (cdr lab) "")
            (progn
              (setq hit nil)
              (foreach pair atts
                (if (and (null hit)
                         (not (member (car pair) used))
                         (at-arch:energy-tag-match (car pair) (car lab)))
                    (setq hit pair)))
              (if hit
                  (progn
                    (if (at-arch:energy-attrib-set (cdr hit) (cdr lab))
                        (setq n (1+ n)))
                    (setq used (cons (car hit) used)))
                (setq missing (cons (car lab) missing))))))
      (if missing
          (princ (strcat "\nat-arch: 未匹配属性："
                         (at-arch:energy-join (reverse missing) "，"))))
      (list (cons "block" e)
            (cons "written" n)
            (cons "missing" (reverse missing))))))

(defun at-arch:ai-energy-brochure (res / wwr region lines viol orient v lim)
  "AI 入口：生成节能专篇文本行（不落图），返回字符串表或 nil。"
  "字符串表或 nil"
  "(at-arch:ai-energy-brochure at-arch:*energy-last*)"
  (if (null res)
      (progn (princ "\nat-arch: 无节能计算结果。") nil)
    (progn
      (setq wwr (cdr (assoc "wwr" res))
            region (cdr (assoc "region" res))
            viol (cdr (assoc "violations" res))
            lines (list "建筑节能设计专篇（自检辅助，不代表审查结论）"
                        (strcat "一、设计参数：地区 " (if region region "")
                                "；地上层数 "
                                (if (numberp (cdr (assoc "storeys" res)))
                                    (itoa (fix (cdr (assoc "storeys" res)))) "")
                                "；层高 "
                                (if (numberp (cdr (assoc "height" res)))
                                    (strcat (rtos (cdr (assoc "height" res)) 2 2) " m")
                                  ""))
                        (strcat "二、体形系数："
                                (if (numberp (cdr (assoc "shape" res)))
                                    (rtos (cdr (assoc "shape" res)) 2 3) "未计算")
                                (if (numberp (cdr (assoc "shape-limit" res)))
                                    (strcat "；限值 "
                                            (rtos (cdr (assoc "shape-limit" res)) 2 3))
                                  "")
                                (if (cdr (assoc "shape-ok" res))
                                    "；判定：满足"
                                  (if (numberp (cdr (assoc "shape" res))) "；判定：不满足" "")))
                        "三、分朝向窗墙面积比："))
      (foreach orient '("南" "北" "东" "西")
        (setq v (assoc orient wwr)
              lim (at-arch:energy-wwr-limit orient region))
        (setq lines
              (append lines
                      (list (strcat orient "向："
                                    (if (and v (numberp (cdr v)))
                                        (rtos (cdr v) 2 3) "未计算")
                                    (if (and lim v (numberp (cdr v)))
                                        (strcat "（限值 " (rtos lim 2 3) "，"
                                                (if (<= (cdr v) lim) "满足" "超限") "）")
                                      ""))))))
      (setq lines (append lines
                          (list "四、结论："
                                (if viol
                                    (strcat "共 " (itoa (length viol)) " 项不满足："
                                            (at-arch:energy-join viol "；"))
                                  "未发现窗墙比/体形系数超限。"))))
      lines)))

(defun at-arch:energy-brochure-write (lines pt h / out i y)
  "把专篇文本行写到当前空间（单行 TEXT），返回 ename 表。"
  "ename 表或 nil"
  "(at-arch:energy-brochure-write lines '(0 0 0) 3.0)"
  (if (or (null lines) (null pt)
          (not (numberp h)) (<= h 0.0))
      (progn (princ "\nat-arch: 文本行/插入点/字高无效。") nil)
    (progn
      (setq out nil i 0)
      (foreach line lines
        (setq y (- (cadr pt) (* i h 1.8)))
        (setq out (cons (entity:make-text line
                                          (list (car pt) y (caddr pt))
                                          h 0 0.8 0 "LB")
                        out))
        (setq i (1+ i)))
      (reverse out))))

(defun at-arch:energy-form (/ res e)
  "交互命令：用最近一次节能检查结果填写登记表图块属性。"
  "填写结果 alist 或 nil"
  "(at-arch:energy-form)"
  (setq res at-arch:*energy-last*)
  (if (null res)
      (progn (princ "\nat-arch: 请先运行「窗墙比/体形系数检查」。") nil)
    (progn
      (setq e (car (entsel "\n选择节能登记表图块：")))
      (if e
          (at-arch:ai-energy-form res e)
        (princ "\nat-arch: 未选择图块。"))
      (princ))))

(defun at-arch:energy-brochure (/ res lines pt h out)
  "交互命令：用最近一次节能检查结果生成专篇文本并落图。"
  "文字 ename 表或 nil"
  "(at-arch:energy-brochure)"
  (setq res at-arch:*energy-last*)
  (if (null res)
      (progn (princ "\nat-arch: 请先运行「窗墙比/体形系数检查」。") nil)
    (progn
      (setq lines (at-arch:ai-energy-brochure res))
      (setq pt (getpoint "\n专篇插入点："))
      (if pt
          (progn
            (setq h (getreal "\n字高 <3.0>: "))
            (if (or (null h) (<= h 0.0)) (setq h 3.0))
            (setq out (at-arch:energy-brochure-write lines pt h))
            (if out
                (princ (strcat "\n已写入 " (itoa (length out)) " 行专篇文本。")))
            out)
        (progn (princ "\nat-arch: 已取消。") nil)))))


;;; ---------------------------------------------------------------
;;; R1.4 采光：采光系数估算与判定（住建局职责 2）
;;; ---------------------------------------------------------------
;; 房间用途 -> 采光系数最低要求 C_min(%)；参考 GB 50033-2013 常用档（示例，待专业校核）
(setq at-arch:*daylight-limits*
      '(("卧室,起居*" . 2.0)
        ("厨房" . 1.0)
        ("设计*,绘图*" . 3.0)
        ("办公*,会议*" . 2.0)
        ("复印*,档案*,*包间*" . 1.0)
        ("走廊,走道,楼梯*,卫*" . 0.5)))

(defun at-arch:daylight-num (v d)
  "内部：取正数配置值，无效时回退默认值 d。"
  "大于 0 的实数"
  "(at-arch:daylight-num nil 0.6) => 0.6"
  (if (and (numberp v) (> v 0.0)) v d))

(defun at-arch:daylight-space-prop (e prop)
  "内部：读取 TCH_SPACE 的 VLA 属性，失败返回 nil（委托 at-arch:space-prop）。"
  "属性值或 nil"
  "(at-arch:daylight-space-prop (car (entsel)) 'useArea)"
  (at-arch:space-prop e prop))

(defun at-arch:daylight-space-text (e code prop / info v)
  "内部：读取 TCH_SPACE 文本字段（经 at-arch:space-info，组码优先），失败返回空串。"
  "字符串"
  "(at-arch:daylight-space-text (car (entsel)) 1 'name)"
  (setq info (at-arch:space-info e))
  (setq v (cond
            ((= code 1) (cdr (assoc "name" info)))
            ((= code 2) (cdr (assoc "code" info)))
            (t (at-arch:space-dxf e code))))
  (if (or (null v) (= v ""))
      (setq v (at-arch:daylight-space-prop e prop)))
  (cond
    ((stringp v) v)
    ((numberp v) (vl-princ-to-string v))
    (t "")))

(defun at-arch:daylight-area (e prop / info v)
  "内部：读取 TCH_SPACE 面积属性并转实数（经 at-arch:space-info），失败返回 nil。"
  "实数或 nil"
  "(at-arch:daylight-area (car (entsel)) 'ExtWinArea)"
  (setq info (at-arch:space-info e)
        v (cond
            ((eq prop 'ExtWinArea) (cdr (assoc "ExtWinArea" info)))
            ((eq prop 'useArea) (cdr (assoc "useArea" info)))
            (t (at-arch:daylight-space-prop e prop))))
  (cond
    ((numberp v) v)
    ((and (stringp v) (/= v "")) (atof v))
    (t nil)))

(defun at-arch:daylight-space-list (sel / all)
  "内部：把选择集 / 图元列表 / nil(全图)统一成 TCH_SPACE 图元列表。"
  "ename 列表或 nil"
  "(at-arch:daylight-space-list nil)"
  (setq all
        (cond
          ((null sel) (pickset:to-list (ssget "x" '((0 . "TCH_SPACE")))))
          ((p:picksetp sel) (pickset:to-list sel))
          ((listp sel) sel)
          (t (list sel))))
  (vl-remove-if-not
   (function (lambda (e) (= "TCH_SPACE" (entity:getdxf e 0))))
   all))

(defun at-arch:daylight-limit (name / i hit pat)
  "按房间名称匹配采光系数最低要求 C_min(%)；未匹配返回 nil。"
  "实数(百分数)或 nil"
  "(at-arch:daylight-limit \"办公室\") => 2.0"
  (if (and (stringp name) (/= name ""))
      (progn
        (setq i 0 hit nil)
        (while (and (null hit) (nth i at-arch:*daylight-limits*))
          (setq pat (car (nth i at-arch:*daylight-limits*)))
          (if (wcmatch name pat)
              (setq hit (cdr (nth i at-arch:*daylight-limits*))))
          (setq i (1+ i)))
        hit)))

(defun at-arch:daylight-coefficient-ex (win floor tau theta util / ratio c)
  "按指定参数估算采光系数 C(%) = (A窗/A地)×τ×θ×η×100。
win 外窗面积，floor 地面面积，tau 透射比，theta 遮挡系数，util 利用系数；
tau/theta/util 传 nil 取默认 0.6/0.8/0.35。"
  "实数(百分数)或 nil"
  "(at-arch:daylight-coefficient-ex 3.0 15.0 0.6 0.8 0.35) => 3.36"
  (if (and (numberp win) (numberp floor) (>= win 0.0) (> floor 0.0))
      (progn
        (setq tau (at-arch:daylight-num tau 0.6)
              theta (at-arch:daylight-num theta 0.8)
              util (at-arch:daylight-num util 0.35)
              ratio (/ win floor)
              c (* ratio tau theta util 100.0))
        c)))

(defun at-arch:daylight-coefficient (win floor)
  "按配置参数估算采光系数 C(%)：C=(A窗/A地)×τ×θ×η×100。
τ/θ/η 取配置 @arch:daylight-transmittance / -obstruction / -utilization。"
  "实数(百分数)或 nil"
  "(at-arch:daylight-coefficient 3.0 15.0) => 3.36"
  (at-arch:daylight-coefficient-ex
   win floor
   (@::get-config '@arch:daylight-transmittance)
   (@::get-config '@arch:daylight-obstruction)
   (@::get-config '@arch:daylight-utilization)))

(defun at-arch:daylight-room-result (name win floor / ratio c lim ok verdict)
  "计算单个房间的采光结果 alist（窗地比/采光系数/限值/判定）。
win 外窗面积，floor 地面面积；无有效面积时 coefficient 为 nil，不判不合规。"
  "alist：name/window/floor/ratio/coefficient/limit/ok/verdict"
  "(at-arch:daylight-room-result \"办公室\" 3.0 15.0)"
  (setq ratio (if (and (numberp win) (numberp floor)
                       (>= win 0.0) (> floor 0.0))
                  (/ win floor)))
  (setq c (if ratio (at-arch:daylight-coefficient win floor)))
  (setq lim (at-arch:daylight-limit name))
  (setq ok (if (and c lim) (>= c lim) T))
  (setq verdict (cond
                  ((null c) "无数据")
                  ((null lim) "未匹配")
                  (ok "合规")
                  (t "不合规")))
  (list (cons "name" (if (stringp name) name ""))
        (cons "window" win)
        (cons "floor" floor)
        (cons "ratio" ratio)
        (cons "coefficient" c)
        (cons "limit" lim)
        (cons "ok" ok)
        (cons "verdict" verdict)))

(defun at-arch:ai-daylight-check (sel / spaces res e r info name code)
  "AI 入口：按 TCH_SPACE 的 ExtWinArea/useArea 估算采光系数并判定，无交互、不弹框。
sel 为选择集或图元列表，全图传 nil；τ/θ/η 取配置 @arch:daylight-transmittance /
-obstruction / -utilization；判定限值见 at-arch:*daylight-limits*。"
  "房间结果 alist 列表（code/name/window/floor/ratio/coefficient/limit/ok/verdict/entity），无房间返回 nil"
  "(at-arch:ai-daylight-check nil)"
  (setq spaces (at-arch:daylight-space-list sel)
        res nil)
  (foreach e spaces
    (setq info (at-arch:space-info e)
          name (cdr (assoc "name" info))
          code (cdr (assoc "code" info))
          r (at-arch:daylight-room-result
             (if (stringp name) name "")
             (cdr (assoc "ExtWinArea" info))
             (cdr (assoc "useArea" info))))
    (setq res (cons (append
                     (list (cons "entity" e)
                           (cons "code" (if (stringp code) code "")))
                     r)
                    res)))
  (reverse res))

(defun at-arch:daylight-fmt (v digits)
  "内部：数值格式化，非数值返回 \"—\"。"
  "字符串"
  "(at-arch:daylight-fmt 3.36 2) => \"3.36\""
  (if (numberp v) (rtos v 2 digits) "—"))

(defun at-arch:daylight-print (res / x)
  "命令行打印采光系数检查结果（估算值）。"
  "nil"
  "(at-arch:daylight-print (at-arch:ai-daylight-check nil))"
  (princ "\n=== 采光系数检查（估算，非逐点采光计算）===")
  (foreach x res
    (princ
     (strcat "\n  " (cdr (assoc "code" x)) " " (cdr (assoc "name" x))
             "：窗地比 " (at-arch:daylight-fmt (cdr (assoc "ratio" x)) 3)
             "，采光系数 " (at-arch:daylight-fmt (cdr (assoc "coefficient" x)) 2)
             "%（限值 "
             (at-arch:daylight-fmt (cdr (assoc "limit" x)) 1)
             "%）→ " (cdr (assoc "verdict" x)))))
  (princ))

(defun at-arch:daylight-check (/ ss res x bad c e)
  "交互命令：选择 TCH_SPACE 房间，估算采光系数并按房间用途判定，不合规标红。"
  "结果 alist 列表或 nil"
  "(at-arch:daylight-check)"
  (@::prompt "请选择要检查采光的房间（TCH_SPACE）:")
  (setq ss (ssget '((0 . "TCH_SPACE"))))
  (if ss
      (progn
        (setq res (at-arch:ai-daylight-check ss)
              bad 0
              c (@::get-config '@arch:daylight-mark))
        (if (not (numberp c)) (setq c 12))
        (at-arch:daylight-print res)
        (if (> c 0)
            (foreach x res
              (if (and (= "不合规" (cdr (assoc "verdict" x)))
                       (setq e (cdr (assoc "entity" x)))
                       (at-arch:energy-set-color e (fix c)))
                  (setq bad (1+ bad)))))
        (if (> bad 0)
            (princ (strcat "\n已标记 " (itoa bad) " 个不合规房间。")))
        res)
    (progn (princ "\nat-arch: 未选择房间。") nil)))
