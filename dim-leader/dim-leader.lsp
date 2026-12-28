;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; atlisp-lint: disable-file=selection_set_leak
;; AutoLISP 没有 ssset 函数，释放选择集只能把变量置 nil（使用完毕后各 ssget
;; 结果均已显式 (setq ss nil) 释放）；该规则按 ssset 计数，属误报，故豁免。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; dim-leader - 圆心引线标注
;; 对"共圆心的两个半圆弧"的中心点，用多折线引线标注其旁边的单行文本。
;; 文本自动分层、可多列横向错开、并可按需旋转 90°，使标注文字互不重叠，
;; 同时尽量缩短引线。
;;
;; 用法：加载后在命令行执行 (dim-leader:run)
;; 或从 @lisp 面板 "标注" -> "圆心引线标注" 调用
;;
;; 布局结果契约（R2，所有 9 种布局统一返回 8 元素记录表）：
;;   (圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)
;;   0 圆心      (x y) 或 (x y z)
;;   1 图元      TEXT 实体名
;;   2 锚点X     文字写入的组码 10/11 X
;;   3 锚点Y     文字写入的组码 10/11 Y
;;   4 旋转      0 或 90（度；写入组码 50 时换算为弧度）
;;   5 水平对齐  72 组码（布局 0-3 固定 0）
;;   6 垂直对齐  73 组码（布局 0-3 固定 0）
;;   7 折线点表  ((x y) ...)
;; 写图分派按布局编号显式判定：布局 0-3 调 place-text（保留文字原 72/73），
;; 布局 4-8 调 place-text-j（写入记录中的 hj/vj）；不得再靠短记录的 nil 判别。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config 'dim-leader:layer "" "引线及文字所在图层，为空时用图元原图层")
(@:define-config 'dim-leader:offset 2.0 "文本相对圆心的水平距离")
(@:define-config 'dim-leader:match-tol 0.5 "文本匹配容差")
(@:define-config 'dim-leader:arc-count 2 "圆心判定: 每个圆(同半径)所需半圆弧数，0=任意>=2")
(@:define-config 'dim-leader:radius-tol 0.01 "圆心判定: 同圆心圆弧归为同圆的半径容差")
(@:define-config 'dim-leader:gap 1.0 "标注文字分层/分列时的间隙")
(@:define-config 'dim-leader:columns 4 "允许横向错开的最大列数")
(@:define-config 'dim-leader:avoid-leader 0 "尽量使文字不压引线(1开,较慢,密集时慎用)")
(@:define-config 'dim-leader:layout 0 "布局: 0=本地错开 1=右侧表格 2=分区表格 3=二维分区 4=四向 5=分向轨道 6=芯片式左右分区 7=紧凑双侧(均衡/居中/彩色循环) 8=通道布线(四带,引线零共线重叠)")
(@:define-config 'dim-leader:zones 8 "分区表格的分带数")
(@:define-config 'dim-leader:rotate 1 "允许把部分文本旋转为竖向(90°)，1 允许 0 不允许")
(@:define-config 'dim-leader:leader-width nil "引线宽度，nil 为默认细线")
(@:define-config 'dim-leader:scope 0 "选择范围: 0=全图 1=当前空间(当前布局) 2=当前选择集(先选中再运行)")
(@:define-config 'dim-leader:dry-run 0 "试运行: 1=只计算并高亮候选，不修改图形")
(setq dim-leader:*chip-error* nil
      dim-leader:*unplaced* nil
      dim-leader:*undo-open* nil
      dim-leader:*txn-active* nil
      dim-leader:*txn-entries* nil
      dim-leader:*txn-polys* nil
      dim-leader:*saved-error* nil

;; 各布局的菜单名，下标即 dim-leader:layout 的取值；菜单与配置共用这一张表
dim-leader:*layout-names*
      '("0 本地错开" "1 右侧表格" "2 分区表格" "3 二维分区" "4 四向"
        "5 分向轨道" "6 芯片式左右分区" "7 紧凑双侧" "8 通道布线"))

;; ---------------------------------------------------------------------------
;; 工具函数
;; ---------------------------------------------------------------------------

;; 判断角度差 d 是否约为"半圆"(target 为半圆对应的角度，full 为一整圈的角度)
;; 兼容弧度(pi/2pi)与角度(180/360)两种单位，取较小夹角比较
(defun dim-leader:span-to-half (d full target tol / a)
  (setq a (rem d full))
  (if (< a 0.0) (setq a (+ a full)))
  (if (> a (/ full 2.0)) (setq a (- full a)))
  (< (abs (- a target)) tol))

;; 起始角到终止角是否构成半圆弧（兼容该 CAD 以弧度返回 ARC 角度的情况）
(defun dim-leader:half-circle-p (sa ea / d)
  (setq d (- ea sa))
  (or (dim-leader:span-to-half d (* 2.0 pi) pi 0.02)
      (dim-leader:span-to-half d 360.0 180.0 0.5)))

(defun dim-leader:arc-radius (dat / r)
  "取圆弧数据表 dat 的半径组码 40；缺失或非数字返回 0.0。"
  (setq r (cdr (assoc 40 dat)))
  (if (numberp r) r 0.0))

(defun dim-leader:sort-by-radius (items / sorted it out)
  "按 car(半径) 升序稳定插入排序 items，保留半径相同的重复项（避免 vl-sort 去重丢失）。"
  (setq sorted nil)
  (foreach it items
    (setq out nil)
    (while (and sorted (> (car (car sorted)) (car it)))
      (setq out (cons (car sorted) out)
            sorted (cdr sorted)))
    (setq sorted (append sorted (list it) (reverse out))))
  sorted)

(defun dim-leader:cluster-radii (items tol / eps sorted clusters cur cur-r it r)
  "按半径把 items=(半径 ...) 聚类，半径与组首相差不超过 tol 归为一组。
tol<=0 时用 1e-9 近似精确匹配。返回聚类表，每项为组内 items 表。"
  (setq eps (if (and (numberp tol) (> tol 0.0)) tol 1.0e-9)
        sorted (dim-leader:sort-by-radius items)
        clusters nil
        cur nil
        cur-r nil)
  (foreach it sorted
    (setq r (car it))
    (if (and cur (<= (abs (- r cur-r)) eps))
      (setq cur (cons it cur))
      (progn
        (if cur (setq clusters (cons (reverse cur) clusters)))
        (setq cur (list it)
              cur-r r))))
  (if cur (setq clusters (cons (reverse cur) clusters)))
  (reverse clusters))

(defun dim-leader:arc-count-ok-p (n expected)
  "同半径圆弧数 n 是否符合期望数 expected；expected=0 表示任意 >=2 条。"
  (if (and (numberp n) (numberp expected))
    (if (= expected 0)
      (>= n 2)
      (= n expected))
    nil))

(defun dim-leader:arc-group-valid-p (arcs expected / ok)
  "arcs 为 (半径 图元 起始角 终止角) 记录表；数量符合 expected 且每弧为半圆时返回 T。"
  (if (dim-leader:arc-count-ok-p (length arcs) expected)
    (progn
      (setq ok T)
      (foreach a arcs
        (if (not (dim-leader:half-circle-p (nth 2 a) (nth 3 a)))
          (setq ok nil)))
      ok)
    nil))

;; 生成"圆心键"字符串（坐标放大 1e4 四舍五入取整），用于把同圆心的圆弧分组
;; 旧版用 rtos 3 位小数，相距不足 0.001 的不同圆心会撞键而被误判为同一中心。
(defun dim-leader:center-key (p / kx ky)
  (setq kx (* 1.0e4 (car p))
        ky (* 1.0e4 (cadr p)))
  (strcat (itoa (fix (if (>= kx 0.0) (+ kx 0.5) (- kx 0.5))))
          ","
          (itoa (fix (if (>= ky 0.0) (+ ky 0.5) (- ky 0.5))))))

;; ---------------------------------------------------------------------------
;; 配置取值校验（N9）：非数字/越界值回退默认，避免除零、类型错误与失控循环
;; ---------------------------------------------------------------------------
(defun dim-leader:cfg-int (v default lo hi)
  "把 v 取整并钳到 [lo, hi]（hi 可为 nil）；v 非数字时用 default。"
  (if (not (numberp v)) (setq v default))
  (setq v (fix v))
  (if (< v lo) (setq v lo))
  (if (and hi (> v hi)) (setq v hi))
  v)

(defun dim-leader:cfg-positive (v default)
  "v 为 >0 的数时返回 v，否则返回 default。"
  (if (and (numberp v) (> v 0.0)) v default))

(defun dim-leader:cfg-nonneg (v default)
  "v 为 >=0 的数时返回 v，否则返回 default。"
  (if (and (numberp v) (>= v 0.0)) v default))

(defun dim-leader:cfg-gap (/ v)
  "读取并校验 dim-leader:gap：非数字或 <=0 回退 1.0。"
  (setq v (@:get-config 'dim-leader:gap))
  (dim-leader:cfg-positive v 1.0))

(defun dim-leader:cfg-columns (/ v)
  "读取并校验 dim-leader:columns：整数 0..100，非法回退 4。"
  (setq v (@:get-config 'dim-leader:columns))
  (dim-leader:cfg-int v 4 0 100))

(defun dim-leader:cfg-zones (/ v)
  "读取并校验 dim-leader:zones：整数 1..100，非法回退 8。"
  (setq v (@:get-config 'dim-leader:zones))
  (dim-leader:cfg-int v 8 1 100))

(defun dim-leader:cfg-layout (/ v)
  "读取并校验 dim-leader:layout：整数 0..8，非法回退 0。"
  (setq v (@:get-config 'dim-leader:layout))
  (dim-leader:cfg-int v 0 0 8))

(defun dim-leader:cfg-arc-count (/ v)
  "读取并校验 dim-leader:arc-count：整数 0..100，非法回退 2。"
  (setq v (@:get-config 'dim-leader:arc-count))
  (dim-leader:cfg-int v 2 0 100))

(defun dim-leader:cfg-radius-tol (/ v)
  "读取并校验 dim-leader:radius-tol：非负数，非法回退 0.01。"
  (setq v (@:get-config 'dim-leader:radius-tol))
  (dim-leader:cfg-nonneg v 0.01))

;; 修改或新增 DXF 组码
(defun dim-leader:setd (dat code val)
  (if (assoc code dat)
    (subst (cons code val) (assoc code dat) dat)
    (append dat (list (cons code val)))))

;; 矩形碰撞检测：box=(bl br bb bt)，检查是否与已放置的任一矩形相交
;; 说明：这是全表线性扫描，布局 0/4 的"找空位"循环会调它上万次，是 O(n³) 的主因。
;;      已由 dim-leader:box-hit-grid 走网格索引取代，本函数保留给只扫一遍的场合。
(defun dim-leader:box-hit-p (placed bl br bb bt / found)
  (setq found nil)
  (foreach p placed
    (if (null found)
      (if (and (> (nth 1 p) bl) (< (nth 0 p) br) (> (nth 3 p) bb) (< (nth 2 p) bt))
        (setq found t))))
  found)

;; ---------------------------------------------------------------------------
;; 均匀网格索引：把"已放置的盒"按 cw x ch 分桶，查询只看候选格。
;; 格宽取"最大文字宽+gap"、格高取"字高+gap"，使一个盒基本只落 1~2 个格，
;; 一次查询的候选数与总图元数无关。
;; 索引 = (gminx gminy nx ny cw ch rows all)
;;   rows 是 ny 行 x nx 列的桶表(桶为盒表)，all 是全部盒的平表(重建网格时用)。
;;   网格范围按 items 的包围盒外扩 50%(等比增长，插入越界只重建 O(log) 次)。
;; ---------------------------------------------------------------------------

(defun dim-leader:grid-clamp (v lo hi)
  "把 v 钳到 [lo, hi]，返回钳后的值（网格下标越界保护）。"
  (if (< v lo) (setq v lo))
  (if (> v hi) (setq v hi))
  v)

(defun dim-leader:lst-set (lst i val / out k)
  "按下标 i 把 lst 的第 i 项换成 val，返回新表。
不能用 subst：空桶都是 nil，subst 按值匹配会打到错误的位置。"
  (setq out nil k (1- (length lst)))
  (while (>= k 0)
    (setq out (cons (if (= k i) val (nth k lst)) out))
    (setq k (1- k)))
  out)

(defun dim-leader:rec-bounds (p / x0 y0 x1 y1 k x y)
  "返回已放置记录 p 的联合包围盒 (minx miny maxx maxy)：文本盒 + 两条引线端点。
p 为 4 元盒表时直接返回盒范围。网格按联合盒分桶，eval-place 才能找到
文本盒在外但引线伸入候选区的已放置项。"
  (setq x0 (nth 0 p) y0 (nth 2 p) x1 (nth 1 p) y1 (nth 3 p) k 4)
  (while (<= k 10)
    (setq x (nth k p) y (nth (1+ k) p))
    (if (and (numberp x) (numberp y))
      (progn
        (if (< x x0) (setq x0 x))
        (if (> x x1) (setq x1 x))
        (if (< y y0) (setq y0 y))
        (if (> y y1) (setq y1 y))))
    (setq k (+ k 2)))
  (list x0 y0 x1 y1))

(defun dim-leader:make-grid (items cw ch / gminx gminy maxx maxy spanx spany nx ny rows j i b g row rb)
  "用盒表/已放置记录表 items 建 cw x ch 的均匀网格索引，返回 (gminx gminy nx ny cw ch rows all)。
items 会被装入桶中(all 即 items)，之后新增的项用 dim-leader:grid-add 插入。"
  (setq cw (max 1.0e-6 cw) ch (max 1.0e-6 ch))
  (if (null items)
    (setq gminx 0.0 gminy 0.0 nx 2 ny 2)
    (progn
      (setq gminx 1.0e30 gminy 1.0e30 maxx -1.0e30 maxy -1.0e30)
      (foreach b items
        (setq rb (dim-leader:rec-bounds b))
        (if (< (nth 0 rb) gminx) (setq gminx (nth 0 rb)))
        (if (> (nth 2 rb) maxx) (setq maxx (nth 2 rb)))
        (if (< (nth 1 rb) gminy) (setq gminy (nth 1 rb)))
        (if (> (nth 3 rb) maxy) (setq maxy (nth 3 rb))))
      ;; 两侧各留 50% 余量，使后续插入多数不必重建
      (setq spanx (+ (- maxx gminx) cw)
            spany (+ (- maxy gminy) ch)
            gminx (- gminx (* 0.5 spanx))
            maxx (+ maxx (* 0.5 spanx))
            gminy (- gminy (* 0.5 spany))
            maxy (+ maxy (* 0.5 spany))
            nx (max 2 (+ 2 (fix (/ (- maxx gminx) cw))))
            ny (max 2 (+ 2 (fix (/ (- maxy gminy) ch)))))))
  (setq rows nil j 0)
  (while (< j ny)
    (setq i 0 row nil)
    (while (< i nx) (setq row (cons nil row)) (setq i (1+ i)))
    (setq rows (cons (reverse row) rows))
    (setq j (1+ j)))
  (setq g (list gminx gminy nx ny cw ch (reverse rows) nil))
  ;; 直接把 items 塞进桶（不走 grid-add，免得 all 里留下重复项）
  (foreach b items
    (setq g (dim-leader:grid-put g b)))
  (setq g (dim-leader:lst-set g 7 items))
  g)

(defun dim-leader:grid-put (g b / cw ch i0 i1 j0 j1 i j rows newrow rb)
  "把盒/记录 b 插入索引 g 的桶中（假定 b 在范围内），返回新索引。不维护 all。"
  (setq rb (dim-leader:rec-bounds b)
        cw (nth 4 g) ch (nth 5 g) rows (nth 6 g)
        i0 (dim-leader:grid-clamp (fix (/ (- (nth 0 rb) (nth 0 g)) cw)) 0 (1- (nth 2 g)))
        i1 (dim-leader:grid-clamp (fix (/ (- (nth 2 rb) (nth 0 g)) cw)) 0 (1- (nth 2 g)))
        j0 (dim-leader:grid-clamp (fix (/ (- (nth 1 rb) (nth 1 g)) ch)) 0 (1- (nth 3 g)))
        j1 (dim-leader:grid-clamp (fix (/ (- (nth 3 rb) (nth 1 g)) ch)) 0 (1- (nth 3 g)))
        j j0)
  (while (<= j j1)
    (setq newrow (nth j rows)
          i i0)
    (while (<= i i1)
      (setq newrow (dim-leader:lst-set newrow i (cons b (nth i newrow))))
      (setq i (1+ i)))
    (setq rows (dim-leader:lst-set rows j newrow))
    (setq j (1+ j)))
  (list (nth 0 g) (nth 1 g) (nth 2 g) (nth 3 g) cw ch rows (nth 7 g)))

(defun dim-leader:grid-add (g b / rb)
  "把盒/记录 b 插入索引 g；超出网格范围时按新范围重建（等比增长，只重建 O(log) 次）。
b 越界的判据是其联合包围盒超出了 [gminx, gminx+nx*cw] x [gminy, gminy+ny*ch]。
不越界时必须走 grid-put 真的塞进桶里，只 append 到 all 是不够的——
那样后续 box-hit-grid 查不到新盒，会误判成空位，布局 0/4 就会让每个标签原地落位。"
  (setq rb (dim-leader:rec-bounds b))
  (if (or (< (nth 0 rb) (nth 0 g))
          (> (nth 2 rb) (+ (nth 0 g) (* (nth 2 g) (nth 4 g))))
          (< (nth 1 rb) (nth 1 g))
          (> (nth 3 rb) (+ (nth 1 g) (* (nth 3 g) (nth 5 g)))))
    (dim-leader:make-grid (append (nth 7 g) (list b)) (nth 4 g) (nth 5 g))
    (dim-leader:lst-set (dim-leader:grid-put g b) 7 (cons b (nth 7 g)))))

(defun dim-leader:box-hit-grid (g bl br bb bt / i0 i1 j0 j1 i j p found)
  "网格版碰撞检测：只查 [bl,br] x [bb,bt] 覆盖到的格。返回 t/nil。"
  (setq found nil
        i0 (dim-leader:grid-clamp (fix (/ (- bl (nth 0 g)) (nth 4 g))) 0 (1- (nth 2 g)))
        i1 (dim-leader:grid-clamp (fix (/ (- br (nth 0 g)) (nth 4 g))) 0 (1- (nth 2 g)))
        j0 (dim-leader:grid-clamp (fix (/ (- bb (nth 1 g)) (nth 5 g))) 0 (1- (nth 3 g)))
        j1 (dim-leader:grid-clamp (fix (/ (- bt (nth 1 g)) (nth 5 g))) 0 (1- (nth 3 g)))
        i i0)
  (while (and (not found) (<= i i1))
    (setq j j0)
    (while (and (not found) (<= j j1))
      (foreach p (nth i (nth j (nth 6 g)))
        (if (and (null found)
                 (> (nth 1 p) bl) (< (nth 0 p) br)
                 (> (nth 3 p) bb) (< (nth 2 p) bt))
          (setq found t)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  found)

;; 点在矩形内（含边界）
(defun dim-leader:pt-in-rect (x y bl br bb bt)
  (and (>= x bl) (<= x br) (>= y bb) (<= y bt)))

;; 两线段是否相交（一般位置判定）
(defun dim-leader:seg-seg-hit (ax ay bx by cx cy dx dy / d1 d2 d3 d4)
  (setq d1 (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax)))
        d2 (- (* (- bx ax) (- dy ay)) (* (- by ay) (- dx ax)))
        d3 (- (* (- dx cx) (- ay cy)) (* (- dy cy) (- ax cx)))
        d4 (- (* (- dx cx) (- by cy)) (* (- dy cy) (- bx cx))))
  (and (or (and (> d1 0.0) (< d2 0.0)) (and (< d1 0.0) (> d2 0.0)))
       (or (and (> d3 0.0) (< d4 0.0)) (and (< d3 0.0) (> d4 0.0)))))

;; 线段与矩形是否相交（含端点落入）
(defun dim-leader:seg-rect-hit (x1 y1 x2 y2 bl br bb bt)
  (or (dim-leader:pt-in-rect x1 y1 bl br bb bt)
      (dim-leader:pt-in-rect x2 y2 bl br bb bt)
      (dim-leader:seg-seg-hit x1 y1 x2 y2 bl bb br bb)
      (dim-leader:seg-seg-hit x1 y1 x2 y2 br bb br bt)
      (dim-leader:seg-seg-hit x1 y1 x2 y2 br bt bl bt)
      (dim-leader:seg-seg-hit x1 y1 x2 y2 bl bt bl bb)))

;; 组装一个已放置项：文本盒 + 两条引线段 + x 范围(粗筛用)
(defun dim-leader:mk-placed (bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2)
  (list bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2
        (min bl s1x1 s1x2 s2x1 s2x2)
        (max br s1x1 s1x2 s2x1 s2x2)))

;; 评估候选放置，返回 (hit cross)：
;;   hit   = 文本盒与已放文本盒相交（硬约束，必须为 nil）
;;   cross = 候选引线穿过已放文本 或 已放引线穿过候选文本 的次数（软约束，计入代价）
(defun dim-leader:eval-place (placed bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2 / hit cross p minx maxx rb)
  (setq minx (min bl s1x1 s1x2 s2x1 s2x2)
        maxx (max br s1x1 s1x2 s2x1 s2x2)
        hit nil
        cross 0)
  (foreach p placed
    (setq rb (dim-leader:rec-bounds p))
    (if (and (> (nth 2 rb) minx) (< (nth 0 rb) maxx))
      (if (and (> (nth 1 p) bl) (< (nth 0 p) br) (> (nth 3 p) bb) (< (nth 2 p) bt))
        (setq hit t)
        (if (and (>= (length p) 12)
                 (or (dim-leader:seg-rect-hit s1x1 s1y1 s1x2 s1y2 (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p))
                     (dim-leader:seg-rect-hit s2x1 s2y1 s2x2 s2y2 (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p))
                     (dim-leader:seg-rect-hit (nth 4 p) (nth 5 p) (nth 6 p) (nth 7 p) bl br bb bt)
                     (dim-leader:seg-rect-hit (nth 8 p) (nth 9 p) (nth 10 p) (nth 11 p) bl br bb bt)))
          (setq cross (1+ cross))))))
  (list hit cross))

;; 网格版 eval-place：只扫描候选盒及其引线包围盒覆盖到的格子，
;; 逐一去重后按与原函数相同的判据计算 (hit cross)。
;; 网格按记录联合包围盒(文本盒+引线端点)分桶，故引线伸入候选区的项不会被漏掉。
(defun dim-leader:eval-place-grid (grid bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2
                                   / hit cross p minx miny maxx maxy i0 i1 j0 j1 i j seen rb)
  "网格版评估候选放置，返回 (hit cross)，语义与 dim-leader:eval-place 一致。"
  (setq minx (min bl s1x1 s1x2 s2x1 s2x2)
        maxx (max br s1x1 s1x2 s2x1 s2x2)
        miny (min bb s1y1 s1y2 s2y1 s2y2)
        maxy (max bt s1y1 s1y2 s2y1 s2y2)
        hit nil
        cross 0
        seen nil
        i0 (dim-leader:grid-clamp (fix (/ (- minx (nth 0 grid)) (nth 4 grid))) 0 (1- (nth 2 grid)))
        i1 (dim-leader:grid-clamp (fix (/ (- maxx (nth 0 grid)) (nth 4 grid))) 0 (1- (nth 2 grid)))
        j0 (dim-leader:grid-clamp (fix (/ (- miny (nth 1 grid)) (nth 5 grid))) 0 (1- (nth 3 grid)))
        j1 (dim-leader:grid-clamp (fix (/ (- maxy (nth 1 grid)) (nth 5 grid))) 0 (1- (nth 3 grid)))
        i i0)
  (while (<= i i1)
    (setq j j0)
    (while (<= j j1)
      (foreach p (nth i (nth j (nth 6 grid)))
        (if (not (member p seen))
          (progn
            (setq seen (cons p seen)
                  rb (dim-leader:rec-bounds p))
            (if (and (numberp (nth 2 rb)) (numberp (nth 0 rb))
                     (> (nth 2 rb) minx) (< (nth 0 rb) maxx))
              (if (and (> (nth 1 p) bl) (< (nth 0 p) br) (> (nth 3 p) bb) (< (nth 2 p) bt))
                (setq hit t)
                (if (and (>= (length p) 12)
                         (or (dim-leader:seg-rect-hit s1x1 s1y1 s1x2 s1y2 (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p))
                             (dim-leader:seg-rect-hit s2x1 s2y1 s2x2 s2y2 (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p))
                             (dim-leader:seg-rect-hit (nth 4 p) (nth 5 p) (nth 6 p) (nth 7 p) bl br bb bt)
                             (dim-leader:seg-rect-hit (nth 8 p) (nth 9 p) (nth 10 p) (nth 11 p) bl br bb bt)))
                  (setq cross (1+ cross))))))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (list hit cross))

;; 列表第 idx 位置设为 val
(defun dim-leader:setnth (lst idx val / res i)
  (setq res nil i 0)
  (foreach x lst
    (setq res (cons (if (= i idx) val x) res))
    (setq i (1+ i)))
  (reverse res))

;; 生成 n 个 nil 的列表
(defun dim-leader:list-nil (n / r)
  (setq r nil)
  (while (> n 0) (setq r (cons nil r) n (1- n)))
  r)

;; 累计未落位/回退标签数（*unplaced* 可能尚未初始化，按 0 起算）
(defun dim-leader:note-unplaced (n)
  "把未落位或因无空位而回退的标签数 n 累加到 dim-leader:*unplaced*。"
  (setq dim-leader:*unplaced*
        (+ (if (numberp dim-leader:*unplaced*) dim-leader:*unplaced* 0) n)))

;; 去除折线中相邻重复点
(defun dim-leader:dedupe-pts (pts / res)
  (setq res nil)
  (foreach p pts
    (if (or (null res) (> (distance (car res) p) 1.0e-6))
      (setq res (cons p res))))
  (reverse res))

;; 线段穿过的文本数（带 x 粗筛）
(defun dim-leader:seg-cross-boxes (boxes px py qx qy / c bx minx maxx)
  (setq c 0
        minx (min px qx)
        maxx (max px qx))
  (foreach bx boxes
    (if (and (> (nth 2 bx) minx) (< (nth 0 bx) maxx))
      (if (dim-leader:seg-rect-hit px py qx qy (nth 0 bx) (nth 1 bx) (nth 2 bx) (nth 3 bx))
        (setq c (1+ c)))))
  c)

;; 折线穿过的文本总数
(defun dim-leader:route-cross (boxes pts / c n i a b)
  (setq c 0 n (length pts) i 0)
  (while (< i (1- n))
    (setq a (nth i pts) b (nth (1+ i) pts))
    (setq c (+ c (dim-leader:seg-cross-boxes boxes (car a) (cadr a) (car b) (cadr b))))
    (setq i (1+ i)))
  c)

(defun dim-leader:orient (ax ay bx by cx cy / d)
  (setq d (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax))))
  (if (< d -1.0e-9)
    -1
    (if (> d 1.0e-9) 1 0)))

(defun dim-leader:seg-seg-hit2 (ax ay bx by cx cy dx dy / o1 o2 o3 o4)
  (setq o1 (dim-leader:orient ax ay bx by cx cy)
        o2 (dim-leader:orient ax ay bx by dx dy)
        o3 (dim-leader:orient cx cy dx dy ax ay)
        o4 (dim-leader:orient cx cy dx dy bx by))
  (and (<= (* o1 o2) 0)
       (<= (* o3 o4) 0)
       (<= (min ax bx) (+ (max cx dx) 1.0e-9))
       (<= (min cx dx) (+ (max ax bx) 1.0e-9))
       (<= (min ay by) (+ (max cy dy) 1.0e-9))
       (<= (min cy dy) (+ (max ay by) 1.0e-9))))

(defun dim-leader:seg-box-hit2 (x1 y1 x2 y2 bl br bb bt)
  (or (dim-leader:pt-in-rect x1 y1 bl br bb bt)
      (dim-leader:pt-in-rect x2 y2 bl br bb bt)
      (dim-leader:seg-seg-hit2 x1 y1 x2 y2 bl bb br bb)
      (dim-leader:seg-seg-hit2 x1 y1 x2 y2 br bb br bt)
      (dim-leader:seg-seg-hit2 x1 y1 x2 y2 br bt bl bt)
      (dim-leader:seg-seg-hit2 x1 y1 x2 y2 bl bt bl bb)))

(defun dim-leader:route-hit-box (route box / hit a b i n)
  (setq hit nil i 0 n (length route))
  (while (and (not hit) (< i (1- n)))
    (setq a (nth i route) b (nth (1+ i) route))
    (if (dim-leader:seg-box-hit2 (car a) (cadr a) (car b) (cadr b)
                                 (nth 0 box) (nth 1 box) (nth 2 box) (nth 3 box))
      (setq hit t))
    (setq i (1+ i)))
  hit)

(defun dim-leader:route-hit-boxes (route boxes / hit)
  (setq hit nil)
  (foreach box boxes
    (if (and (not hit) (dim-leader:route-hit-box route box))
      (setq hit t)))
  hit)

(defun dim-leader:route-hit-route (a b / hit s1 s2 sa1 sa2 i j n m)
  (setq hit nil i 0 n (length a))
  (while (and (not hit) (< i (1- n)))
    (setq s1 (nth i a) s2 (nth (1+ i) a) j 0 m (length b))
    (while (and (not hit) (< j (1- m)))
      (setq sa1 (nth j b) sa2 (nth (1+ j) b))
      (if (dim-leader:seg-seg-hit2 (car s1) (cadr s1) (car s2) (cadr s2)
                                   (car sa1) (cadr sa1) (car sa2) (cadr sa2))
        (setq hit t))
      (setq j (1+ j)))
    (setq i (1+ i)))
  hit)

(defun dim-leader:route-keepouts (route clearance / boxes a b x1 y1 x2 y2 i n)
  (setq boxes nil i 0 n (length route))
  (while (< i (1- n))
    (setq a (nth i route) b (nth (1+ i) route)
          x1 (car a) y1 (cadr a) x2 (car b) y2 (cadr b))
    (if (= x1 x2)
      (setq boxes (cons (list (- x1 clearance) (+ x1 clearance)
                              (- (min y1 y2) clearance) (+ (max y1 y2) clearance))
                        boxes))
      (setq boxes (cons (list (- (min x1 x2) clearance) (+ (max x1 x2) clearance)
                              (- y1 clearance) (+ y1 clearance))
                        boxes)))
    (setq i (1+ i)))
  (reverse boxes))

(defun dim-leader:route-safe-p (route boxes keepouts)
  (and (not (dim-leader:route-hit-boxes route boxes))
       (not (dim-leader:route-hit-boxes route keepouts))))

(defun dim-leader:route-length (route / total a b i n)
  (setq total 0.0 i 0 n (length route))
  (while (< i (1- n))
    (setq a (nth i route) b (nth (1+ i) route))
    (setq total (+ total (distance a b)))
    (setq i (1+ i)))
  total)

(defun dim-leader:route-bends (route / count a b i n)
  (setq count 0 i 1 n (length route))
  (while (< i (1- n))
    (setq a (nth (1- i) route) b (nth (1+ i) route))
    (if (and (/= (car a) (car b)) (/= (cadr a) (cadr b)))
      (setq count (1+ count)))
    (setq i (1+ i)))
  count)

(defun dim-leader:unique-nums (vals / res v eps)
  (setq res nil eps 1.0e-7)
  (foreach v (vl-sort (vl-remove-if-not (function numberp) vals)
                      (function (lambda (a b) (< a b))))
    (if (or (null res) (> (abs (- v (car res))) eps))
      (setq res (cons v res))))
  (reverse res))

(defun dim-leader:expand-nums (vals gap / res)
  (setq res nil)
  (foreach v vals
    (setq res (cons (- v gap) (cons v (cons (+ v gap) res)))))
  (dim-leader:unique-nums res))

(defun dim-leader:thin-nums (vals limit / res n i idx)
  (setq vals (dim-leader:unique-nums vals) n (length vals))
  (if (<= n limit)
    vals
    (progn
      (setq res nil i 0)
      (while (< i limit)
        (setq idx (fix (+ 0.5 (* i (/ (1- n) (1- limit))))))
        (setq res (cons (nth idx vals) res))
        (setq i (1+ i)))
      (reverse res))))

(defun dim-leader:chip-route-cost (route gap)
  (+ (dim-leader:route-length route)
     (* (dim-leader:route-bends route) gap 2.0)))

(defun dim-leader:chip-consider (route boxes keepouts gap / cost)
  (setq route (dim-leader:dedupe-pts route)
        cost nil)
  (if (and (> (length route) 1)
           (dim-leader:route-safe-p route boxes keepouts))
    (setq cost (dim-leader:chip-route-cost route gap)))
  cost)

(defun dim-leader:chip-find-route (start goal xs ys tracks boxes keepouts gap
                                   / sx sy gx gy x y cand cost best bestcost)
  (setq sx (car start) sy (cadr start)
        gx (car goal) gy (cadr goal)
        best nil bestcost nil)
  (if (or (= sx gx) (= sy gy))
    (progn
      (setq cand (list start goal)
            cost (dim-leader:chip-consider cand boxes keepouts gap))
      (if (and cost (or (null bestcost) (< cost bestcost)))
        (setq best cand bestcost cost))))
  (setq cand (list start (list sx gy) goal)
        cost (dim-leader:chip-consider cand boxes keepouts gap))
  (if (and cost (or (null bestcost) (< cost bestcost)))
    (setq best cand bestcost cost))
  (setq cand (list start (list gx sy) goal)
        cost (dim-leader:chip-consider cand boxes keepouts gap))
  (if (and cost (or (null bestcost) (< cost bestcost)))
    (setq best cand bestcost cost))
  (foreach x xs
    (setq cand (list start (list x sy) (list x gy) goal))
    (setq cost (dim-leader:chip-consider cand boxes keepouts gap))
    (if (and cost (or (null bestcost) (< cost bestcost)))
      (setq best cand bestcost cost)))
  (foreach y ys
    (setq cand (list start (list sx y) (list gx y) goal))
    (setq cost (dim-leader:chip-consider cand boxes keepouts gap))
    (if (and cost (or (null bestcost) (< cost bestcost)))
      (setq best cand bestcost cost)))
  (foreach x xs
    (foreach y tracks
      (setq cand (list start (list x sy) (list x y) (list gx y) goal))
      (setq cost (dim-leader:chip-consider cand boxes keepouts gap))
      (if (and cost (or (null bestcost) (< cost bestcost)))
        (setq best cand bestcost cost))))
  best)

(defun dim-leader:chip-route-attempt (plans boxes xs ys tracks clearance gap / out ok keepouts route)
  (setq out nil ok t keepouts nil)
  (foreach plan plans
    (setq route (dim-leader:dedupe-pts
                  (dim-leader:chip-find-route (nth 8 plan) (nth 9 plan)
                                              xs ys tracks boxes keepouts gap)))
    (if route
      (setq out (cons (append plan (list route)) out)
            keepouts (append keepouts
                             (dim-leader:route-keepouts route clearance)))
      (setq ok nil)))
  (if ok (reverse out)))

(defun dim-leader:routes-valid-p (routes boxes / ok i j)
  (setq ok t i 0)
  (while (and ok (< i (length routes)))
    (if (dim-leader:route-hit-boxes (nth i routes) boxes)
      (setq ok nil))
    (setq j (1+ i))
    (while (and ok (< j (length routes)))
      (if (dim-leader:route-hit-route (nth i routes) (nth j routes))
        (setq ok nil))
      (setq j (1+ j)))
    (setq i (1+ i)))
  ok)

(defun dim-leader:chip-side-plans (g side edge rowLo rowPitch rowCap colPitch gap
                                   / plans i n colCount rowCount col row ctr ent ax ay hj box start goal)
  (setq plans nil i 0 n (length g)
        colCount (max 1 (1+ (fix (/ (1- n) rowCap))))
        rowCount (max 1 (fix (/ (+ n colCount -1) colCount))))
  (while (< i n)
    (setq col (fix (/ i rowCount)) row (rem i rowCount))
    (setq ctr (nth 0 (nth i g)) ent (nth 1 (nth i g))
          ay (+ rowLo (* row rowPitch)))
    (if (= side 1)
      (setq ax (+ edge (* col colPitch))
            hj 0
            box (list ax (+ ax (nth 4 (nth i g)))
                      (- ay (/ (nth 5 (nth i g)) 2.0))
                      (+ ay (/ (nth 5 (nth i g)) 2.0)))
            start (list (car ctr) (cadr ctr))
            goal (list (- ax (/ gap 2.0)) ay))
      (setq ax (- edge (* col colPitch))
            hj 2
            box (list (- ax (nth 4 (nth i g))) ax
                      (- ay (/ (nth 5 (nth i g)) 2.0))
                      (+ ay (/ (nth 5 (nth i g)) 2.0)))
            start (list (car ctr) (cadr ctr))
            goal (list (+ ax (/ gap 2.0)) ay)))
    (setq plans (cons (list side ctr ent ax ay hj 2 box start goal) plans))
    (setq i (1+ i)))
  (reverse plans))

(defun dim-leader:layout-chip (matched obstacles
                               / gap maxw maxh items m ctr ent tm rx ry h w box boxes
                                 centerX minX maxX minY maxY cx cy ob rgroup lgroup
                                 margin rowPitch colPitch rowLo rowHi rowSpan rowCap
                                 rCount lCount rEdge lEdge vals xs ys tracks plans
                                 orderplans clearances clearance order routed routeplans
                                 results result k)
  (setq gap (dim-leader:cfg-gap)
        maxw 0.0 maxh 0.0 items nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          rx (nth 0 tm) ry (nth 1 tm) w (nth 2 tm) h (nth 3 tm))
    (if (null rx) (setq rx (car ctr) ry (cadr ctr)))
    (if (not (and (numberp w) (> w 0.0))) (setq w (* h 4.0)))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent rx ry w h) items)))
  (if (or (null items) (= 0.0 maxw) (= 0.0 maxh))
    (progn
      (setq dim-leader:*chip-error* "无可用文字尺寸")
      nil)
    (progn
      (setq centerX 0.0)
      (foreach m items
        (setq centerX (+ centerX (car (nth 0 m)))))
      (setq centerX (/ centerX (length items))
            rgroup nil lgroup nil)
      (foreach m items
        (if (>= (car (nth 0 m)) centerX)
          (setq rgroup (cons m rgroup))
          (setq lgroup (cons m lgroup))))
      (setq boxes nil minX 1.0e30 maxX -1.0e30 minY 1.0e30 maxY -1.0e30)
      (foreach m items
        (setq cx (car (nth 0 m)) cy (cadr (nth 0 m)))
        (if (< cx minX) (setq minX cx))
        (if (> cx maxX) (setq maxX cx))
        (if (< cy minY) (setq minY cy))
        (if (> cy maxY) (setq maxY cy)))
      (foreach ob obstacles
        (setq box (list (nth 0 ob) (nth 1 ob) (nth 2 ob) (nth 3 ob)))
        (setq boxes (cons box boxes))
        (if (< (nth 0 box) minX) (setq minX (nth 0 box)))
        (if (> (nth 1 box) maxX) (setq maxX (nth 1 box)))
        (if (< (nth 2 box) minY) (setq minY (nth 2 box)))
        (if (> (nth 3 box) maxY) (setq maxY (nth 3 box))))
      (setq margin (max (* gap 3.0) maxh)
            rowPitch (+ maxh gap)
            colPitch (+ maxw gap)
            rowLo (- (+ minY margin) (/ maxh 2.0))
            rowHi (+ (- maxY margin) (/ maxh 2.0))
            rowSpan (- rowHi rowLo)
            rowCap (max 1 (1+ (fix (/ rowSpan rowPitch))))
            rgroup (vl-sort rgroup (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b))))))
            lgroup (vl-sort lgroup (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b))))))
            rCount (length rgroup) lCount (length lgroup)
            rEdge (+ maxX margin) lEdge (- minX margin)
            plans nil)
      (if rgroup
        (setq plans (append plans
                            (dim-leader:chip-side-plans
                              rgroup 1 rEdge rowLo rowPitch rowCap
                              colPitch gap))))
      (if lgroup
        (setq plans (append plans
                            (dim-leader:chip-side-plans
                              lgroup 2 lEdge rowLo rowPitch rowCap
                              colPitch gap))))
      (setq boxes (append boxes
                          (mapcar (function (lambda (p) (nth 7 p))) plans))
            vals nil)
      (foreach p plans
        (setq vals (cons (car (nth 8 p)) (cons (car (nth 9 p)) vals))
              vals (cons (car (nth 7 p)) (cons (nth 1 (nth 7 p)) vals))))
      (foreach b boxes
        (setq vals (cons (nth 0 b) (cons (nth 1 b) vals))))
      (setq xs (dim-leader:thin-nums (dim-leader:expand-nums vals gap) 90)
            vals nil)
      (foreach p plans
        (setq vals (cons (cadr (nth 8 p)) (cons (cadr (nth 9 p)) vals))
              vals (cons (nth 2 (nth 7 p)) (cons (nth 3 (nth 7 p)) vals))))
      (foreach b boxes
        (setq vals (cons (nth 2 b) (cons (nth 3 b) vals))))
      (setq ys (dim-leader:thin-nums (dim-leader:expand-nums vals gap) 90)
            tracks nil k 0)
      (while (< k 4)
        (setq tracks (cons (- rowLo margin (* k gap)) tracks)
              tracks (cons (+ rowHi margin (* k gap)) tracks)
              k (1+ k)))
      (setq tracks (dim-leader:unique-nums tracks)
            orderplans (list plans (reverse plans))
            clearances (list (/ gap 8.0) (/ gap 20.0) 0.001)
            routed nil)
      (while (and (null routed) clearances)
        (setq clearance (max 0.001 (car clearances)))
        (foreach order orderplans
          (if (and (null routed) order)
            (setq routed (dim-leader:chip-route-attempt order boxes xs ys tracks
                                                        clearance gap))))
        (setq clearances (cdr clearances)))
      (if (null routed)
        (setq dim-leader:*chip-error* "无可用正交通道，未修改图形")
        (progn
          (setq routeplans (mapcar (function (lambda (p) (nth 10 p))) routed))
          (if (not (dim-leader:routes-valid-p routeplans boxes))
            (setq routed nil
                  dim-leader:*chip-error* "引线交叉复核未通过，未修改图形"))))
      (if routed
        (progn
          (setq results nil)
          (foreach p routed
            (setq result (list (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) 0
                               (nth 5 p) (nth 6 p) (nth 10 p)))
            (setq results (cons result results)))
          (reverse results))))))

(defun dim-leader:mtext-p (dat)
  "判断 DXF 数据表 dat 是否为 MTEXT 图元。"
  (and (listp dat) (= "MTEXT" (cdr (assoc 0 dat)))))

(defun dim-leader:mtext-raw-string (dat / s)
  "拼接 MTEXT 的组码 3 续段与组码 1 主串，返回原始字符串（可能含格式码）。"
  (setq s "")
  (foreach kv dat
    (if (and (member (car kv) '(1 3)) (stringp (cdr kv)))
      (setq s (strcat s (cdr kv)))))
  s)

(defun dim-leader:mtext-plain-text (s / n i out ch nx j)
  "把 MTEXT 原始字符串 s 转为纯文本：去花括号与格式码，将 \\P 转为换行。"
  (if (not (stringp s)) (setq s ""))
  (setq n (strlen s) i 1 out "")
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\")
       (setq i (1+ i))
       (if (<= i n)
         (progn
           (setq nx (substr s i 1))
           (cond
             ((or (= nx "\\") (= nx "{") (= nx "}"))
              (setq out (strcat out nx) i (1+ i)))
             ((= nx "P")
              (setq out (strcat out "\n") i (1+ i)))
             ((= nx "~")
              (setq out (strcat out " ") i (1+ i)))
             ((member (strcase nx)
                      '("F" "H" "C" "W" "Q" "T" "A" "D" "X" "S" "P"))
              (setq j (vl-string-search ";" s (1- i)))
              (if j
                (setq i (+ j 2))
                (setq i (1+ i))))
             ((member (strcase nx) '("L" "O" "K"))
              (setq i (1+ i)))
             (t
              (setq out (strcat out nx) i (1+ i)))))))
      ((or (= ch "{") (= ch "}"))
       (setq i (1+ i)))
      ((= ch "\r")
       (setq i (1+ i)))
      (t
       (setq out (strcat out ch) i (1+ i)))))
  out)

(defun dim-leader:split-lines (s / lines p idx)
  "按换行符 \\n 把字符串 s 拆成行表（至少返回一个元素）。"
  (if (not (stringp s)) (setq s ""))
  (setq lines nil p 0)
  (while (setq idx (vl-string-search "\n" s p))
    (setq lines (cons (substr s (1+ p) (- idx p)) lines)
          p (1+ idx)))
  (setq lines (cons (substr s (1+ p)) lines))
  (reverse lines))

(defun dim-leader:text-rotation (dat / rot dir)
  "取文本旋转角（弧度）：优先组码 50；MTEXT 缺失时按方向向量 11 反算。"
  (setq rot (cdr (assoc 50 dat)))
  (if (not (numberp rot))
    (if (and (dim-leader:mtext-p dat)
             (setq dir (cdr (assoc 11 dat)))
             (listp dir) (numberp (car dir)) (numberp (cadr dir))
             (or (/= 0.0 (car dir)) (/= 0.0 (cadr dir))))
      (setq rot (atan (cadr dir) (car dir)))
      (setq rot 0.0)))
  rot)

(defun dim-leader:text-anchor (dat / ap)
  "取文本匹配用插入点：TEXT 取组码 11（缺失回退 10），MTEXT 取组码 10（11 是方向向量）。"
  (if (dim-leader:mtext-p dat)
    (setq ap (cdr (assoc 10 dat)))
    (progn
      (setq ap (cdr (assoc 11 dat)))
      (if (null ap) (setq ap (cdr (assoc 10 dat))))))
  ap)

(defun dim-leader:text-attachment (hj vj / col row)
  "把水平/垂直对齐 (hj vj) 映射为 MTEXT 组码 71 的附着点 1..9。
hj: 0 左 / 1 中 / 2 右；vj: 0 基线与 1 底同底对齐 / 2 居中 / 3 顶对齐。"
  (if (not (numberp hj)) (setq hj 0))
  (if (not (numberp vj)) (setq vj 0))
  (setq col (cond ((= hj 1) 2) ((= hj 2) 3) (t 1))
        row (cond ((= vj 3) 1) ((= vj 2) 2) (t 3)))
  (+ (* (1- row) 3) col))

(defun dim-leader:mtext-extents (dat / txt lines ln h refw spacing lh maxw nl
                                      cnt lw w42 h43 dir att bw bh ha va x0 y0)
  "按 MTEXT 的 71(附着点)/72(绘制方向)/41(参考宽度) 与多行文本估算局部包围盒 (t1 t2)。"
  (setq h (cdr (assoc 40 dat)))
  (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))
  (setq txt (dim-leader:mtext-plain-text (dim-leader:mtext-raw-string dat))
        lines (dim-leader:split-lines txt)
        refw (cdr (assoc 41 dat)))
  (if (not (and (numberp refw) (> refw 0.0))) (setq refw 0.0))
  (setq spacing (cdr (assoc 44 dat)))
  (if (not (and (numberp spacing) (> spacing 0.0))) (setq spacing 1.0))
  (setq lh (* h 1.5 spacing)
        maxw 0.0
        nl 0)
  (foreach ln lines
    (setq lw (* (strlen ln) h 0.6))
    (if (> lw maxw) (setq maxw lw))
    (if (> refw 0.0)
      (setq cnt (max 1 (fix (1+ (/ (max 0.0 (- lw 0.001)) refw)))))
      (setq cnt 1))
    (setq nl (+ nl cnt)))
  (if (< maxw 0.001) (setq maxw h))
  (if (and (> refw 0.0) (> maxw refw)) (setq maxw refw))
  (setq w42 (cdr (assoc 42 dat))
        h43 (cdr (assoc 43 dat)))
  (if (not (and (numberp w42) (> w42 0.0))) (setq w42 maxw))
  (if (not (and (numberp h43) (> h43 0.0))) (setq h43 (* (max 1 nl) lh)))
  (setq dir (cdr (assoc 72 dat)))
  (if (not (numberp dir)) (setq dir 1))
  (if (member dir '(3 4))
    (setq bw h43 bh w42)
    (setq bw w42 bh h43))
  (setq att (cdr (assoc 71 dat)))
  (if (not (and (numberp att) (>= att 1) (<= att 9))) (setq att 1))
  (setq ha (rem (1- att) 3)
        va (fix (/ (1- att) 3))
        x0 (cond ((= ha 0) 0.0) ((= ha 1) (- (/ bw 2.0))) (t (- bw)))
        y0 (cond ((= va 0) (- bh)) ((= va 1) (- (/ bh 2.0))) (t 0.0)))
  (list (list x0 y0 0.0) (list (+ x0 bw) (+ y0 bh) 0.0)))

(defun dim-leader:text-fallback-width (dat / txt h wf w)
  (setq txt (cdr (assoc 1 dat))
        h (cdr (assoc 40 dat))
        wf (cdr (assoc 41 dat)))
  (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))
  (if (not (and (numberp wf) (> wf 0.0))) (setq wf 1.0))
  (setq w (vl-catch-all-apply 'text:gettextwidth (list txt dat)))
  (if (not (numberp w))
    (setq w (* (abs (strlen (if txt txt "m"))) h wf 0.6)))
  (if (< w 0.0) (setq w (- 0.0 w)))
  w)

;; 取文本相对组码 10 的局部包围盒两角点 (t1 t2)。
;; 优先用原生 textbox；不可用或返回畸形时，按字符数估算宽高构造 (0,0)-(w,h)。
;; 这是全包唯一的 textbox 兜底入口，text-metrics 与 text-box 都走这里。
(defun dim-leader:text-extents (dat / tb t1 t2 w h)
  "返回文本局部包围盒 (t1 t2)；MTEXT 走多行盒估算，TEXT 优先 textbox，不可用时按估算宽高构造。"
  (if (dim-leader:mtext-p dat)
    (dim-leader:mtext-extents dat)
    (progn
      (setq tb (vl-catch-all-apply 'textbox (list dat)))
      (if (and (not (vl-catch-all-error-p tb))
               (listp tb) (car tb) (cadr tb)
               (listp (car tb)) (listp (cadr tb))
               (numberp (caar tb)) (numberp (cadr (car tb)))
               (numberp (caar (cdr tb))) (numberp (cadr (cadr tb))))
        (setq t1 (car tb) t2 (cadr tb))
        (progn
          (setq h (cdr (assoc 40 dat)))
          (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))
          (setq w (dim-leader:text-fallback-width dat)
                t1 (list 0.0 0.0 0.0)
                t2 (list w h 0.0))))
      (list t1 t2))))

;; 统一取文本度量，供各布局复用，避免逐布局复制 11/10 + 40 + 41 + textbox 兜底逻辑。
;; 返回 (rx ry w h layer rot)：
;;   rx ry 锚点（组码 11，不存在回退 10），w/h 排版宽高，layer 图层，rot 组码 50(弧度)。
;; ent 非法或空实体返回 nil。
(defun dim-leader:text-metrics (ent / dat ref tm w h rot)
  "返回 TEXT/MTEXT 的度量 (rx ry w h layer rot)，失败返回 nil。
TEXT 的 h 取组码 40；MTEXT 的 w/h 取多行局部盒尺寸，锚点取组码 10。"
  (setq dat (entget ent))
  (if (null dat)
    nil
    (progn
      (setq tm (dim-leader:text-extents dat)
            w (abs (- (car (cadr tm)) (caar tm)))
            rot (dim-leader:text-rotation dat))
      (if (dim-leader:mtext-p dat)
        (setq ref (cdr (assoc 10 dat))
              h (abs (- (cadr (cadr tm)) (cadr (car tm)))))
        (progn
          (setq ref (cdr (assoc 11 dat)))
          (if (null ref) (setq ref (cdr (assoc 10 dat))))
          (setq h (cdr (assoc 40 dat)))
          (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))))
      (if (not ref) (setq ref '(0.0 0.0 0.0)))
      (if (not (numberp h)) (setq h 2.5))
      (list (car ref) (cadr ref) w h (cdr (assoc 8 dat)) rot))))

;; 计算一个文本当前的包围盒 (bl br bb bt)，用于作为障碍物
;; 采用官方 TBOX2 公式：textbox 返回相对组码 10、旋转 0 的局部盒，
;; 角点经 R(50) 旋转后再平移到组码 10，最后取轴对齐外接盒；
;; 因此支持任意旋转角及 72/73 对齐（局部盒已由 textbox 按对齐计算）。
;; 返回 (bl br bb bt)，输入非法或空实体返回 nil。
(defun dim-leader:text-box (ent / dat p0 ang sinrot cosrot ext t1 t2
                            x1 y1 x2 y2 x3 y3 x4 y4 xs ys)
  "计算 TEXT/MTEXT 的世界坐标轴对齐包围盒，返回 (bl br bb bt)，失败返回 nil。"
  (setq dat (entget ent))
  (if (null dat)
    nil
    (progn
      (setq p0 (cdr (assoc 10 dat)))
      (if (null p0) (setq p0 (list 0.0 0.0 0.0)))
      (setq ang (dim-leader:text-rotation dat))
      (setq sinrot (sin ang) cosrot (cos ang)
            ext (dim-leader:text-extents dat)
            t1 (car ext) t2 (cadr ext)
            x1 (+ (car p0) (- (* (car t1) cosrot) (* (cadr t1) sinrot)))
            y1 (+ (cadr p0) (+ (* (car t1) sinrot) (* (cadr t1) cosrot)))
            x2 (+ (car p0) (- (* (car t2) cosrot) (* (cadr t1) sinrot)))
            y2 (+ (cadr p0) (+ (* (car t2) sinrot) (* (cadr t1) cosrot)))
            x3 (+ (car p0) (- (* (car t2) cosrot) (* (cadr t2) sinrot)))
            y3 (+ (cadr p0) (+ (* (car t2) sinrot) (* (cadr t2) cosrot)))
            x4 (+ (car p0) (- (* (car t1) cosrot) (* (cadr t2) sinrot)))
            y4 (+ (cadr p0) (+ (* (car t1) sinrot) (* (cadr t2) cosrot)))
            xs (list x1 x2 x3 x4)
            ys (list y1 y2 y3 y4))
      (list (apply 'min xs) (apply 'max xs) (apply 'min ys) (apply 'max ys)))))

;; ---------------------------------------------------------------------------
;; 0. 选择范围：全图 / 当前空间 / 当前选择集
;; ---------------------------------------------------------------------------
(defun dim-leader:normalize-scope (scope / v)
  "规范化选择范围 scope：nil 时取配置 dim-leader:scope；
接受 0/1/2 或字符串 all/space/selection（也认中文“全图/当前空间/当前选择集”）。
返回 0/1/2，非法值返回 nil。"
  (setq v (if (null scope) (@:get-config 'dim-leader:scope) scope))
  (cond
    ((and (numberp v) (= 0 v)) 0)
    ((and (numberp v) (= 1 v)) 1)
    ((and (numberp v) (= 2 v)) 2)
    ((and (stringp v)
          (member (strcase v) '("ALL" "0" "全图"))) 0)
    ((and (stringp v)
          (member (strcase v) '("SPACE" "CURRENT-SPACE" "1" "当前空间"))) 1)
    ((and (stringp v)
          (member (strcase v) '("SELECTION" "SELECT" "2" "当前选择集"))) 2)
    (t nil)))

(defun dim-leader:types-filter (typ / s x)
  "把类型名或类型名表转为 ssget 组码 0 使用的逗号分隔过滤串。"
  (if (listp typ)
    (progn
      (setq s "")
      (foreach x typ
        (setq s (if (= s "") x (strcat s "," x))))
      s)
    typ))

(defun dim-leader:ss-enames (ss typ / i e dat lst ty)
  "从选择集 ss 取 DXF 类型为 typ（可为字符串或字符串表）的图元名表。
保持选择集顺序；不释放 ss，调用方负责置 nil。"
  (setq lst nil i 0)
  (if ss
    (while (< i (sslength ss))
      (setq e (ssname ss i)
            dat (entget e)
            ty (cdr (assoc 0 dat)))
      (if (if (listp typ) (member ty typ) (= typ ty))
        (setq lst (cons e lst)))
      (setq i (1+ i))))
  (reverse lst))

(defun dim-leader:scope-enames (scope typ / sc ss lst filter)
  "按选择范围 scope 收集类型 typ（字符串或字符串表）的图元名表，并释放选择集。
scope 0=全图，1=当前空间(按 CTAB 对应的布局)，2=当前预选集(ssget \"_I\")。"
  (setq sc (dim-leader:normalize-scope scope)
        filter (dim-leader:types-filter typ))
  (cond
    ((null sc) nil)
    ((= sc 1)
     (setq ss (ssget "_X" (list (cons 0 filter) (cons 410 (getvar "CTAB"))))
           lst (dim-leader:ss-enames ss typ)
           ss nil))
    ((= sc 2)
     (setq ss (ssget "_I")
           lst (dim-leader:ss-enames ss typ)
           ss nil))
    (t
     (setq ss (ssget "_X" (list (cons 0 filter)))
           lst (dim-leader:ss-enames ss typ)
           ss nil)))
  lst)

;; ---------------------------------------------------------------------------
;; 1. 查找中心点：恰好两条各跨 180° 的圆弧，且圆心相同
;; ---------------------------------------------------------------------------
(defun dim-leader:find-centers-from (ents / ent dat cen key g groups centers recs
                                          exp rtol clusters cl valid dropped)
  "从圆弧图元名表 ents 中找出共圆心半圆弧的圆心表。ents 为 nil 时返回 nil。
按半径容差(dim-leader:radius-tol)把同圆心圆弧聚成各圆，每个圆需符合弧数
(dim-leader:arc-count，0=任意>=2)且每条弧均为半圆；同心双圆(4 弧)可识别为同一圆心。"
  (setq groups nil
        centers nil
        dropped 0
        exp (dim-leader:cfg-arc-count)
        rtol (dim-leader:cfg-radius-tol))
  (foreach ent ents
    (setq dat (entget ent))
    (if (and (assoc 10 dat) (assoc 50 dat) (assoc 51 dat))
      (progn
        (setq cen (cdr (assoc 10 dat))
              key (dim-leader:center-key cen)
              recs (list (dim-leader:arc-radius dat) ent
                         (cdr (assoc 50 dat)) (cdr (assoc 51 dat))))
        (if (setq g (assoc key groups))
          (setq groups (subst (cons key (cons recs (cdr g))) g groups))
          (setq groups (cons (cons key (list recs)) groups))))))
  (foreach g groups
    (setq recs (cdr g)
          clusters (dim-leader:cluster-radii recs rtol)
          valid nil)
    (foreach cl clusters
      (if (dim-leader:arc-group-valid-p cl exp) (setq valid T)))
    (if valid
      (setq centers (cons (cdr (assoc 10 (entget (nth 1 (car recs))))) centers))
      (setq dropped (1+ dropped))))
  (if (> dropped 0)
    (princ (strcat "\n提示: " (itoa dropped)
                   " 组圆弧不满足共圆心半圆弧条件，已忽略。")))
  (reverse centers))

(defun dim-leader:find-centers (/ ents)
  "全图查找共圆心双半圆弧的圆心表（保持旧接口，等价于范围 0）。"
  (setq ents (dim-leader:scope-enames 0 "ARC"))
  (dim-leader:find-centers-from ents))

;; ---------------------------------------------------------------------------
;; 2. 匹配文本：文本参考点(11/10) 在 圆心±offset 处，一对一分配
;; ---------------------------------------------------------------------------
(defun dim-leader:match-texts-from (centers ents / offset tol ent dat ap texts cands ctr cx cy s ex dist res usedc usedt ck)
  "从文本图元名表 ents 中为圆心表 centers 一对一匹配旁侧文本。"
  (setq offset (dim-leader:cfg-nonneg (@:get-config 'dim-leader:offset) 2.0)
        tol (dim-leader:cfg-nonneg (@:get-config 'dim-leader:match-tol) 0.5)
        texts nil)
  (foreach ent ents
    (setq dat (entget ent))
    (if (and dat (member (cdr (assoc 0 dat)) '("TEXT" "MTEXT")))
      (progn
        (setq ap (dim-leader:text-anchor dat))
        (if ap (setq texts (cons (cons ent ap) texts))))))
  (setq cands nil)
  (foreach ctr centers
    (setq cx (car ctr) cy (cadr ctr))
    (foreach tpair texts
      (setq ent (car tpair) ap (cdr tpair))
      (foreach s (list 1 -1)
        (setq ex (+ cx (* s offset))
              dist (distance (list ex cy) ap))
        (if (< dist tol)
          (setq cands (cons (list dist ctr ent s) cands))))))
  (setq cands (vl-sort cands (function (lambda (a b) (< (car a) (car b)))))
        res nil usedc nil usedt nil)
  (foreach c cands
    (setq ctr (nth 1 c) ent (nth 2 c) s (nth 3 c)
          ck (dim-leader:center-key ctr))
    (if (and (not (member ck usedc)) (not (member ent usedt)))
      (setq usedc (cons ck usedc)
            usedt (cons ent usedt)
            res (cons (list ctr ent s) res))))
  (reverse res))

(defun dim-leader:match-texts (centers / ents)
  "全图匹配 TEXT/MTEXT 文本（保持旧接口，等价于范围 0）。"
  (setq ents (dim-leader:scope-enames 0 '("TEXT" "MTEXT")))
  (dim-leader:match-texts-from centers ents))

;; ---------------------------------------------------------------------------
;; 3. 布局：每个文本尝试 (旋转 0/90) × (横向第 k 列) × (竖向最近空层)，
;;    取引线最短者。列间距分别取 文本宽/高 + gap，使不同列互不重叠。
;;    返回 ((圆心 文本图元 折点X 接点Y 锚点X 锚点Y 旋转) ...)
;; ---------------------------------------------------------------------------
(defun dim-leader:layout (matched obstacles / gap levelH maxw maxh pitch0 pitch90 rotallow cols klist
                          items m ctr ent tm h w placed res it
                          base_x base_y rot k step ax found o oo oo2 ay bl br bb bt best bestcost
                          cand-cost by elbow_x attach_y anchor_x anchor_y cx cy ev cross0 avoid
                          s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2
                          boxes newres xms xm pl nx bestnx ex
                          ownboxes rs idx own others
                          grid free)
  (setq gap (dim-leader:cfg-gap)
        rotallow (= 1 (@:get-config 'dim-leader:rotate))
        avoid (= 1 (@:get-config 'dim-leader:avoid-leader))
        cols (dim-leader:cfg-columns)
        maxw 0.0 maxh 0.0 items nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent (nth 0 tm) (nth 1 tm) w h) items)))
  (setq levelH (+ maxh gap)
        pitch0 (+ maxw gap)
        pitch90 (+ maxh gap)
  ;; 处理顺序：按原始锚点 X，再按 Y
  items (vl-sort items
                (function
                  (lambda (a b)
                    (if (/= (nth 2 a) (nth 2 b))
                      (< (nth 2 a) (nth 2 b))
                      (if (/= (nth 3 a) (nth 3 b))
                        (< (nth 3 a) (nth 3 b))
                        (< (nth 4 a) (nth 4 b)))))))
  ;; 列偏移序列：0, ±1, ±2, ... ±cols
  klist (list 0) k 1)
  (while (<= k cols)
    (setq klist (append klist (list k (- k))))
    (setq k (1+ k)))
  (setq placed obstacles res nil ownboxes nil
        grid (dim-leader:make-grid placed (+ maxw gap) (+ maxh gap)))
  (foreach it items
    (setq ctr (nth 0 it) ent (nth 1 it)
          base_x (nth 2 it) base_y (nth 3 it)
          w (nth 4 it) h (nth 5 it)
          cx (car ctr) cy (cadr ctr))
    ;; 快速路径：原位(rot=0, 第0列, 第0层)且不压文本、不被引线穿过
    (setq bl base_x br (+ base_x w) bb (- base_y (/ h 2.0)) bt (+ base_y (/ h 2.0))
          s1x1 cx s1y1 cy s1x2 cx s1y2 base_y
          s2x1 cx s2y1 base_y s2x2 base_x s2y2 base_y
          best nil bestcost nil)
    (setq ev (if avoid
               (dim-leader:eval-place-grid grid bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2)
               (list (dim-leader:box-hit-grid grid bl br bb bt) 0)))
    (if (and (not (car ev)) (zerop (cadr ev)))
      (setq best (list 0 base_x base_y bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2)))
    (if (null best)
      (progn
        (foreach rot (if rotallow (list 0 90) (list 0))
          (setq step (if (= rot 90) (+ w gap) levelH))
          (foreach k klist
            (setq ax (+ base_x (* k (if (= rot 90) pitch90 pitch0))))
            (setq found nil o 0 oo nil cross0 0 free nil)
            (while (not found)
              (foreach oo2 (if (zerop o) (list 0) (list o (- o)))
                (if (not found)
                  (progn
                    (setq oo oo2
                          ay (+ base_y (* oo step)))
                    (if (= rot 0)
                      (setq bl ax br (+ ax w) bb (- ay (/ h 2.0)) bt (+ ay (/ h 2.0)))
                      (setq bl (- ax (/ h 2.0)) br (+ ax (/ h 2.0)) bb (- ay (/ w 2.0)) bt (+ ay (/ w 2.0))))
                    (if (not (dim-leader:box-hit-grid grid bl br bb bt))
                      (setq found t free t)))))
              (setq o (1+ o))
              (if (> o 400) (setq found t)))
            (if oo
              (progn
                (setq cross0 0)
                (if avoid
                  (progn
                    (if (= rot 0)
                      (setq s1x1 cx s1y1 cy s1x2 cx s1y2 ay s2x1 cx s2y1 ay s2x2 ax s2y2 ay)
                      (setq s1x1 cx s1y1 cy s1x2 cx s1y2 ay
                            s2x1 cx s2y1 ay s2x2 (- ax (/ h 2.0)) s2y2 ay))
                    (setq ev (dim-leader:eval-place-grid grid bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2)
                          cross0 (cadr ev))))
                (setq cand-cost (+ (abs (* k (if (= rot 90) pitch90 pitch0)))
                                   (abs (* oo step))
                                   (if (= rot 90) 3.0 0.0)
                                   (* cross0 8.0))))
              (setq cand-cost nil))
            ;; 只让"验证过为空位"的候选参与竞争；否则更便宜但压字的候选会顶掉它
            (if (and oo free (or (null bestcost) (< cand-cost bestcost)))
              (setq bestcost cand-cost
                    best (list rot ax ay bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2)))))))
    ;; 附近没有可用空位（或候选元组畸形）：保留原位不动，计数上报（不再静默压字）
    (if (or (null best) (not (listp best)) (< (length best) 15))
      (progn
        (dim-leader:note-unplaced 1)
        (setq best (list 0 base_x base_y
                           base_x (+ base_x w) (- base_y (/ h 2.0)) (+ base_y (/ h 2.0))
                           cx cy cx base_y cx base_y base_x base_y))))
    (setq rot (nth 0 best) ax (nth 1 best) by (nth 2 best)
          bl (nth 3 best) br (nth 4 best) bb (nth 5 best) bt (nth 6 best)
          s1x1 (nth 7 best) s1y1 (nth 8 best) s1x2 (nth 9 best) s1y2 (nth 10 best)
          s2x1 (nth 11 best) s2y1 (nth 12 best) s2x2 (nth 13 best) s2y2 (nth 14 best))
    (if (= rot 0)
      (setq elbow_x ax anchor_x ax
            attach_y by anchor_y by)
      (setq elbow_x (- ax (/ h 2.0))
            anchor_x ax
            attach_y by
            anchor_y (- by (/ w 2.0))))
    (setq placed (cons (dim-leader:mk-placed bl br bb bt s1x1 s1y1 s1x2 s1y2 s2x1 s2y1 s2x2 s2y2) placed))
    (setq grid (dim-leader:grid-add grid (car placed)))
    (setq ownboxes (cons (list bl br bb bt) ownboxes))
    (setq res (cons (list ctr ent anchor_x anchor_y rot elbow_x attach_y) res)))
  (setq newres nil)
  (if avoid
    (progn
      ;; 绕行走廊后处理：仅 avoid-leader=1 时执行。
      ;; 为每条引线在若干竖向走廊 x 中取穿越文本最少者(允许 3 段折线)；
      ;; 评分时排除本标签自身盒，避免末点在自身盒内导致每条路线恒定 +1。
      (setq boxes (mapcar (function (lambda (p) (list (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p)))) placed)
            rs (reverse res) ownboxes (reverse ownboxes) idx 0)
      (foreach r rs
        (setq ctr (nth 0 r) ent (nth 1 r) ax (nth 2 r) ay (nth 3 r) rot (nth 4 r)
              ex (nth 5 r) cx (car ctr) cy (cadr ctr)
              own (nth idx ownboxes)
              others (vl-remove own boxes))
        (setq xms (list cx ex (/ (+ cx ex) 2.0)
                        (/ (+ cx ex ex) 3.0) (/ (+ cx cx ex) 3.0))
              best nil bestnx nil)
        (foreach xm xms
          (setq pl (dim-leader:dedupe-pts (list (list cx cy) (list xm cy) (list xm ay) (list ex ay)))
                nx (dim-leader:route-cross others pl))
          (if (or (null bestnx)
                  (< nx bestnx)
                  (and (= nx bestnx) (< (length pl) (length best))))
            (setq bestnx nx best pl)))
        (setq newres (cons (list ctr ent ax ay rot 0 0 best) newres)
              idx (1+ idx))))
    (progn
      ;; avoid-leader=0：跳过走廊后处理，直接给默认最短折线（不做全表穿越评分）
      (foreach r (reverse res)
        (setq ctr (nth 0 r) ent (nth 1 r) ax (nth 2 r) ay (nth 3 r) rot (nth 4 r)
              ex (nth 5 r) cx (car ctr) cy (cadr ctr)
              pl (dim-leader:dedupe-pts (list (list cx cy) (list cx ay) (list ex ay))))
        (setq newres (cons (list ctr ent ax ay rot 0 0 pl) newres)))))
  (reverse newres))

;; ---------------------------------------------------------------------------
;; 3b. 表格布局：把所有标签排到右侧的"列×行"网格上；引线走全局行列间隙，
;;     因此不与任何文字相交（代价：标签离圆心较远）。
;;     引线: 圆心 -> (cx,间隙y) -> (列左,间隙y) -> (列左,标签y) -> 标签
;; ---------------------------------------------------------------------------
(defun dim-leader:layout-table (matched obstacles / gap maxw maxh colPitch rowPitch
                                items m ctr ent tm w h
                                 x0 yTop yBottom rows i o col row lx ly gy route res cx cy trk trkPitch)
  (setq gap (dim-leader:cfg-gap) maxw 0.0 maxh 0.0 items nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent (nth 0 tm) (nth 1 tm) w h) items)))
  (setq colPitch (+ maxw gap) rowPitch (+ maxh gap)
        x0 -1.0e30 yTop -1.0e30 yBottom 1.0e30)
  (foreach m items
    (setq cx (car (nth 0 m)) cy (cadr (nth 0 m)))
    (if (> cx x0) (setq x0 cx))
    (if (> cy yTop) (setq yTop cy))
    (if (< cy yBottom) (setq yBottom cy)))
  (foreach o obstacles
    (if (> (nth 1 o) x0) (setq x0 (nth 1 o)))
    (if (> (nth 3 o) yTop) (setq yTop (nth 3 o)))
    (if (< (nth 2 o) yBottom) (setq yBottom (nth 2 o))))
  (setq rows (max 1 (fix (/ (- yTop yBottom) rowPitch)))
        x0 (+ x0 colPitch 5.0)
        yBottom (- yBottom 2.0)
        items (vl-sort items (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b))))))
  ;; 排线：为每条引线分配独占的水平轨道（互不重叠）
  trkPitch (/ (- yTop yBottom) (max 1 (length items))))
  (if (< trkPitch 0.25) (setq trkPitch 0.25))
  (setq i 0 trk 0 res nil)
  (foreach m items
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) h (nth 5 m))
    (setq col (fix (/ i rows)) row (rem i rows))
    (setq lx (+ x0 (* col colPitch))
          ly (+ yBottom (* row rowPitch) (/ h 2.0))
          gy (+ yBottom (* trk trkPitch)))
    (setq route (dim-leader:dedupe-pts
                  (list (list cx cy) (list cx gy) (list (- lx 0.5) gy) (list (- lx 0.5) ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 0 0 route) res))
    (setq i (1+ i) trk (1+ trk)))
  (reverse res))

;; ---------------------------------------------------------------------------
;; 3c. 分区表格：按 y 把圆心分成若干带，每带的标签排到该带"局部右侧"的小表格，
;;     引线仍走全局行/列间隙 → 不压字，且引线比全图右侧大表短。
;; ---------------------------------------------------------------------------
(defun dim-leader:layout-table-zone (matched obstacles nbands
                                     / gap maxw maxh colPitch rowPitch items m ctr ent tm w h
                                     yTop yBottom x0 bandH band b0 b1 bvals bmaxx i col rr lx ly gy route res cx cy rows r0 r1)
  (setq gap (dim-leader:cfg-gap)
        nbands (dim-leader:cfg-int nbands 8 1 100)
        maxw 0.0 maxh 0.0 items nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent (nth 0 tm) (nth 1 tm) w h) items)))
  (setq colPitch (+ maxw gap) rowPitch (+ maxh gap)
        yTop -1.0e30 yBottom 1.0e30)
  (foreach m items
    (setq cy (cadr (nth 0 m)))
    (if (> cy yTop) (setq yTop cy))
    (if (< cy yBottom) (setq yBottom cy)))
  (foreach o obstacles
    (if (> (nth 3 o) yTop) (setq yTop (nth 3 o)))
    (if (< (nth 2 o) yBottom) (setq yBottom (nth 2 o))))
  (setq yBottom (- yBottom 2.0)
        bandH (/ (- yTop yBottom) nbands)
        res nil
        band 0)
  (while (< band nbands)
    (setq b0 (+ yBottom (* band bandH))
          b1 (+ b0 bandH)
          bvals nil
          bmaxx -1.0e30)
    (foreach m items
      (setq cy (cadr (nth 0 m)) cx (car (nth 0 m)))
      (if (and (>= cy b0)
               (or (< cy b1)
                   (and (= band (1- nbands)) (<= cy (+ b1 1.0e-6)))))
        (progn
          (setq bvals (cons m bvals))
          (if (> cx bmaxx) (setq bmaxx cx)))))
    (if bvals
      (progn
        (setq bvals (vl-sort bvals (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b))))))
              r0 (fix (/ (- b0 yBottom) rowPitch))
              r1 (max (1+ r0) (fix (/ (- b1 yBottom) rowPitch)))
              rows (- r1 r0)
              i 0)
        (foreach m bvals
          (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) h (nth 5 m))
          (setq col (fix (/ i rows)) rr (+ r0 (rem i rows)))
          (setq lx (+ bmaxx colPitch 3.0 (* col colPitch))
                ly (+ yBottom (* rr rowPitch) (/ h 2.0))
                gy (+ yBottom (* rr rowPitch) maxh (/ gap 2.0)))
          (setq route (dim-leader:dedupe-pts
                        (list (list cx cy) (list cx gy) (list (- lx 0.5) gy) (list (- lx 0.5) ly) (list lx ly))))
          (setq res (cons (list ctr ent lx ly 0 0 0 route) res))
          (setq i (1+ i)))))
    (setq band (1+ band)))
  (reverse res))

;; ---------------------------------------------------------------------------
;; 3d. 二维分区 + 空白区放置：先栅格化"已占"网格(避开已有文字)，把圆心按二维分区，
;;     每区的小表格放进离该区最近的一块空白矩形；引线仍走全局行/列间隙。
;; ---------------------------------------------------------------------------
(defun dim-leader:layout-zone2d (matched obstacles nz
                                 / gap maxw maxh colPitch rowPitch items m ctr ent tm rx ry w h
                                 boxlist b minX maxX minY maxY nx ny grid i j row
                                 zx0 zy0 zoneW zoneH labList nLab tabRows tabCols
                                 i0 j0 i1 j1 best bestd ii jj ok c k rr cc lx ly gy route res cx cy z cxz cyz ci1 ci2 jc kk allLab d)
  (setq gap (dim-leader:cfg-gap)
        nz (dim-leader:cfg-int nz 3 1 100)
        maxw 0.0 maxh 0.0 items nil boxlist nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          rx (nth 0 tm) ry (nth 1 tm) w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent rx ry w h) items))
    (setq boxlist (cons (list rx (+ rx w) (- ry (/ h 2.0)) (+ ry (/ h 2.0))) boxlist)))
  (foreach o obstacles
    (setq boxlist (cons (list (nth 0 o) (nth 1 o) (nth 2 o) (nth 3 o)) boxlist)))
  (setq colPitch (+ maxw gap) rowPitch (+ maxh gap)
        minX 1.0e30 maxX -1.0e30 minY 1.0e30 maxY -1.0e30)
  (foreach b boxlist
    (if (< (nth 0 b) minX) (setq minX (nth 0 b)))
    (if (> (nth 1 b) maxX) (setq maxX (nth 1 b)))
    (if (< (nth 2 b) minY) (setq minY (nth 2 b)))
    (if (> (nth 3 b) maxY) (setq maxY (nth 3 b))))
  (foreach m items
    (setq cx (car (nth 0 m)) cy (cadr (nth 0 m)))
    (if (< cx minX) (setq minX cx))
    (if (> cx maxX) (setq maxX cx))
    (if (< cy minY) (setq minY cy))
    (if (> cy maxY) (setq maxY cy)))
  (setq minX (- minX colPitch) minY (- minY rowPitch)
        maxX (+ maxX colPitch) maxY (+ maxY rowPitch)
        nx (1+ (fix (/ (- maxX minX) colPitch)))
        ny (1+ (fix (/ (- maxY minY) rowPitch)))
  ;; 占用网格
  grid nil j 0)
  (while (< j ny) (setq grid (cons (dim-leader:list-nil nx) grid)) (setq j (1+ j)))
  (setq grid (reverse grid))
  (foreach b boxlist
    (setq i (fix (/ (- (nth 0 b) minX) colPitch))
          i1 (fix (/ (- (nth 1 b) minX) colPitch))
          j (fix (/ (- (nth 2 b) minY) rowPitch))
          j1 (fix (/ (- (nth 3 b) minY) rowPitch)))
    (while (<= i i1)
      (setq j (fix (/ (- (nth 2 b) minY) rowPitch)))
      (while (<= j j1)
        (if (and (>= i 0) (< i nx) (>= j 0) (< j ny))
          (setq grid (dim-leader:setnth grid j (dim-leader:setnth (nth j grid) i t))))
        (setq j (1+ j)))
      (setq i (1+ i))))
  ;; 第一步：分区、找空白矩形、确定所有标签位置（先不改图元）
  (setq zoneW (/ (- maxX minX) nz) zoneH (/ (- maxY minY) nz)
        allLab nil z 0)
  (while (< z (* nz nz))
    (setq cxz (+ minX (* (rem z nz) zoneW))
          cyz (+ minY (* (fix (/ z nz)) zoneH))
          labList nil)
    (foreach m items
      (setq cx (car (nth 0 m)) cy (cadr (nth 0 m)))
      (if (and (>= cx cxz) (< cx (+ cxz zoneW)) (>= cy cyz) (< cy (+ cyz zoneH)))
        (setq labList (cons m labList))))
    (if labList
      (progn
        (setq nLab (length labList)
              tabRows (max 1 (fix (/ zoneH rowPitch)))
              tabCols (max 1 (1+ (fix (/ (1- nLab) tabRows))))
              best nil bestd nil j0 0)
        (while (<= j0 (- ny tabRows))
          (setq i0 0)
          (while (<= i0 (- nx tabCols))
            (setq ok t ii 0)
            (while (and ok (< ii tabCols))
              (setq jj 0)
              (while (and ok (< jj tabRows))
                (if (nth (+ i0 ii) (nth (+ j0 jj) grid)) (setq ok nil))
                (setq jj (1+ jj)))
              (setq ii (1+ ii)))
            (if ok
              (progn
                (setq c (list (+ minX (* i0 colPitch)) (+ minY (* j0 rowPitch)))
                      d (distance c (list cxz (/ (+ cyz (+ cyz zoneH)) 2.0))))
                (if (or (null bestd) (< d bestd)) (setq bestd d best (list i0 j0)))))
            (setq i0 (1+ i0)))
          (setq j0 (1+ j0)))
        (if (null best)
          (progn
            (dim-leader:note-unplaced (length labList))
            (setq best (list 0 0))))
        (setq i0 (car best) j0 (cadr best) k 0)
        (foreach m labList
          (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) h (nth 5 m) w (nth 4 m))
          (setq c (fix (/ k tabRows)) rr (rem k tabRows))
          (setq lx (+ minX (* (+ i0 c) colPitch))
                ly (+ minY (* (+ j0 rr) rowPitch) (/ h 2.0)))
          (setq allLab (cons (list ctr ent lx ly w h) allLab))
          (setq k (1+ k)))))
    (setq z (1+ z)))
  ;; 第二步：把所有已放置标签也标进占用网格，避免后面的通道压到它们
  (foreach L allLab
    (setq lx (nth 2 L) ly (nth 3 L) w (nth 4 L) h (nth 5 L))
    (setq i (fix (/ (- lx minX) colPitch)) i1 (fix (/ (- (+ lx w) minX) colPitch)))
    (while (<= i i1)
      (setq j (fix (/ (- (- ly (/ h 2.0)) minY) rowPitch))
            j1 (fix (/ (- (+ ly (/ h 2.0)) minY) rowPitch)))
      (while (<= j j1)
        (if (and (>= i 0) (< i nx) (>= j 0) (< j ny))
          (setq grid (dim-leader:setnth grid j (dim-leader:setnth (nth j grid) i t))))
        (setq j (1+ j)))
      (setq i (1+ i))))
  ;; 第三步：逐条找"无字横向通道"并布线
  (setq res nil)
  (foreach L allLab
    (setq ctr (nth 0 L) ent (nth 1 L) lx (nth 2 L) ly (nth 3 L) cx (car ctr) cy (cadr ctr))
    (setq ci1 (max 0 (fix (/ (- cx minX) colPitch)))
          ci2 (min (1- nx) (max ci1 (1- (fix (/ (- lx minX) colPitch)))))
          jc (max 0 (min (1- ny) (fix (/ (- cy minY) rowPitch))))
          gy nil kk 0)
    (while (and (null gy) (<= kk ny))
      (foreach jj (if (= kk 0) (list jc) (list (+ jc kk) (- jc kk)))
        (if (and (null gy) (>= jj 0) (< jj ny))
          (progn
            (setq ok t ii ci1)
            (while (and ok (<= ii ci2))
              (if (nth ii (nth jj grid)) (setq ok nil))
              (setq ii (1+ ii)))
            (if ok (setq gy (+ minY (* jj rowPitch) (/ rowPitch 2.0)))))))
      (setq kk (1+ kk)))
    (if (null gy)
      (progn
        (dim-leader:note-unplaced 1)
        (setq gy (+ minY (* jc rowPitch) (/ rowPitch 2.0)))))
    (setq route (dim-leader:dedupe-pts
                  (list (list cx cy) (list cx gy) (list (- lx 0.5) gy) (list (- lx 0.5) ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 0 0 route) res)))
  (reverse res))

;; ---------------------------------------------------------------------------
;; 3e. 四向本地布局：标签可放在圆心的 右/左/上/下；引线为直线，四向散开以减少交叉。
;;     返回 (圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)
;; ---------------------------------------------------------------------------
(defun dim-leader:layout-4dir (matched obstacles / gap levelH maxw maxh items m ctr ent tm w h
                               placed res cx cy off d d0 bl br bb bt best ax ay hj vj route Cx Cy n dlist
                               grid)
  (setq gap (dim-leader:cfg-gap) maxw 0.0 maxh 0.0 items nil)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq items (cons (list ctr ent (nth 0 tm) (nth 1 tm) w h) items)))
  (setq levelH (+ maxh gap)
  ;; 重心（用于按方位分组，形成四向排线束）
  Cx 0.0 Cy 0.0 n 0)
  (foreach m items
    (setq Cx (+ Cx (car (nth 0 m))) Cy (+ Cy (cadr (nth 0 m))) n (1+ n)))
  (setq Cx (/ Cx (max 1 n)) Cy (/ Cy (max 1 n))
        items (vl-sort items (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b))))))
        placed obstacles res nil
        grid (dim-leader:make-grid placed (+ maxw gap) (+ maxh gap)))
  (foreach m items
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) w (nth 4 m) h (nth 5 m))
    ;; 主方向：按相对重心的方位
    (if (>= (abs (- cx Cx)) (abs (- cy Cy)))
      (if (>= cx Cx) (setq d0 1) (setq d0 2))
      (if (>= cy Cy) (setq d0 3) (setq d0 4)))
    (setq dlist nil)
    (foreach d (list d0 1 2 3 4) (if (not (member d dlist)) (setq dlist (append dlist (list d)))))
    (setq best nil off 2.0)
    (while (and (null best) (< off 400.0))
      (foreach d dlist
        (if (null best)
          (progn
            (cond
              ((= d 1) (setq bl (+ cx off) br (+ cx off w) bb (- cy (/ h 2.0)) bt (+ cy (/ h 2.0)) ax (+ cx off) ay cy hj 0 vj 2))
              ((= d 2) (setq bl (- cx off w) br (- cx off) bb (- cy (/ h 2.0)) bt (+ cy (/ h 2.0)) ax (- cx off) ay cy hj 2 vj 2))
              ((= d 3) (setq bl (- cx (/ w 2.0)) br (+ cx (/ w 2.0)) bb (+ cy off) bt (+ cy off h) ax cx ay (+ cy off) hj 1 vj 0))
              (t       (setq bl (- cx (/ w 2.0)) br (+ cx (/ w 2.0)) bb (- cy off h) bt (- cy off) ax cx ay (- cy off) hj 1 vj 3)))
            (if (not (dim-leader:box-hit-grid grid bl br bb bt))
              (setq best (list bl br bb bt ax ay hj vj))))))
      (setq off (+ off levelH)))
    (if (null best)
      (progn
        (dim-leader:note-unplaced 1)
        (setq best (list bl br bb bt cx cy 0 2))))
    (setq bl (nth 0 best) br (nth 1 best) bb (nth 2 best) bt (nth 3 best)
          ax (nth 4 best) ay (nth 5 best) hj (nth 6 best) vj (nth 7 best))
    (setq placed (cons (list bl br bb bt) placed))
    (setq grid (dim-leader:grid-add grid (car placed)))
    (setq route (dim-leader:dedupe-pts (list (list cx cy) (list ax ay))))
    (setq res (cons (list ctr ent ax ay 0 hj vj route) res)))
  (reverse res))

;; ---------------------------------------------------------------------------
;; 3f. 分方向独立轨道：按相对重心把圆心分四向；每向标签排在该侧，按垂直轴排序；
;;     每条引线分配独占的"轨道"(竖轨道 R/L、横轨道 U/D)，故引线互不重叠。
;;     返回 (圆心 图元 锚点X 锚点Y 旋转 水平对齐 垂直对齐 折线点表)
;; ---------------------------------------------------------------------------
(defun dim-leader:layout-lanes (matched obstacles / gap levelH maxw maxh items m ctr ent tm w h
                                Cx Cy n cx cy minX maxX minY maxY XR XL YU YD
                                groups dd g rows col row lx ly lane glx gly gy route res i)
  (setq gap (dim-leader:cfg-gap) maxw 0.0 maxh 0.0 items nil
        minX 1.0e30 maxX -1.0e30 minY 1.0e30 maxY -1.0e30 Cx 0.0 Cy 0.0 n 0)
  (foreach m matched
    (setq ctr (nth 0 m) ent (nth 1 m)
          tm (dim-leader:text-metrics ent)
          w (nth 2 tm) h (nth 3 tm))
    (if (> w maxw) (setq maxw w))
    (if (> h maxh) (setq maxh h))
    (setq cx (car ctr) cy (cadr ctr))
    (if (< cx minX) (setq minX cx)) (if (> cx maxX) (setq maxX cx))
    (if (< cy minY) (setq minY cy)) (if (> cy maxY) (setq maxY cy))
    (setq Cx (+ Cx cx) Cy (+ Cy cy) n (1+ n))
    (setq items (cons (list ctr ent (nth 0 tm) (nth 1 tm) w h) items)))
  (setq Cx (/ Cx (max 1 n)) Cy (/ Cy (max 1 n)) levelH (+ maxh gap)
        XR (+ maxX (+ maxw gap) 5.0) XL (- minX (+ maxw gap) 5.0)
        YU (+ maxY (+ maxh gap) 5.0) YD (- minY (+ maxh gap) 5.0)
        groups (list nil nil nil nil))
  (foreach m items
    (setq cx (car (nth 0 m)) cy (cadr (nth 0 m)))
    (if (>= (abs (- cx Cx)) (abs (- cy Cy)))
      (if (>= cx Cx) (setq dd 1) (setq dd 2))
      (if (>= cy Cy) (setq dd 3) (setq dd 4)))
    (setq groups (dim-leader:setnth groups (1- dd) (cons m (nth (1- dd) groups)))))
  (setq rows (max 1 (fix (/ (- maxY minY) (+ maxh gap)))) res nil
  ;; ---- 右 (R): 竖轨道 ----
  g (vl-sort (nth 0 groups) (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b)))))) i 0)
  (foreach m g
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) h (nth 5 m))
    (setq col (fix (/ i rows)) row (rem i rows)
          lx (+ XR (* col (+ maxw gap))) ly (+ minY (* row (+ maxh gap)) (/ h 2.0))
          gy (+ minY (* (fix (/ (- cy minY) levelH)) levelH) maxh (/ gap 2.0))
          lane (- lx 0.5))
    (setq route (dim-leader:dedupe-pts (list (list cx cy) (list cx gy) (list lane gy) (list lane ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 0 2 route) res)) (setq i (1+ i)))
  ;; ---- 左 (L): 竖轨道, 右对齐 ----
  (setq g (vl-sort (nth 1 groups) (function (lambda (a b) (< (cadr (nth 0 a)) (cadr (nth 0 b)))))) i 0)
  (foreach m g
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) h (nth 5 m))
    (setq col (fix (/ i rows)) row (rem i rows)
          lx (- XL (* col (+ maxw gap))) ly (+ minY (* row (+ maxh gap)) (/ h 2.0))
          gy (+ minY (* (fix (/ (- cy minY) levelH)) levelH) maxh (/ gap 2.0))
          lane (+ lx 0.5))
    (setq route (dim-leader:dedupe-pts (list (list cx cy) (list cx gy) (list lane gy) (list lane ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 2 2 route) res)) (setq i (1+ i)))
  ;; ---- 上 (U): 横轨道, 底对齐 ----
  (setq g (vl-sort (nth 2 groups) (function (lambda (a b) (< (car (nth 0 a)) (car (nth 0 b)))))) i 0)
  (foreach m g
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) w (nth 4 m) h (nth 5 m))
    (setq col (fix (/ i rows)) row (rem i rows)
          ly (+ YU (* col (+ maxh gap))) lx (+ minX (* row (+ maxw gap)) (/ w 2.0))
          glx (- lx (/ w 2.0) 0.5)
          gly (+ minY (* (fix (/ (- cy minY) levelH)) levelH) maxh (/ gap 2.0)))
    (setq route (dim-leader:dedupe-pts (list (list cx cy) (list cx gly) (list glx gly) (list glx ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 1 0 route) res)) (setq i (1+ i)))
  ;; ---- 下 (D): 横轨道, 顶对齐 ----
  (setq g (vl-sort (nth 3 groups) (function (lambda (a b) (< (car (nth 0 a)) (car (nth 0 b)))))) i 0)
  (foreach m g
    (setq ctr (nth 0 m) ent (nth 1 m) cx (car ctr) cy (cadr ctr) w (nth 4 m) h (nth 5 m))
    (setq col (fix (/ i rows)) row (rem i rows)
          ly (- YD (* col (+ maxh gap))) lx (+ minX (* row (+ maxw gap)) (/ w 2.0))
          glx (- lx (/ w 2.0) 0.5)
          gly (+ minY (* (fix (/ (- cy minY) levelH)) levelH) maxh (/ gap 2.0)))
    (setq route (dim-leader:dedupe-pts (list (list cx cy) (list cx gly) (list glx gly) (list glx ly) (list lx ly))))
    (setq res (cons (list ctr ent lx ly 0 1 3 route) res)) (setq i (1+ i)))
  (reverse res))

;; ---------------------------------------------------------------------------
;; 4. 放置文本：把锚点(10/11) 移到 (ax ay)，并设置旋转角 rot
;; ---------------------------------------------------------------------------
(defun dim-leader:place-text (ent ax ay rot / dat z rad mtext dv)
  "移动文本 ent 的锚点到 (ax ay) 并设置旋转角 rot（0/90 度）。
TEXT 写 10/11/50；MTEXT 写 10/50 并同步方向向量 11，保留原 71/72/73。成功返回 ent。"
  (setq dat (entget ent))
  (if (null dat)
    nil
    (progn
      (setq z (caddr (cdr (assoc 10 dat))))
      (if (null z) (setq z 0.0))
      ;; 该 CAD 的角度组码以弧度计，90° 需写 pi/2
      (setq rad (if (= rot 90) (/ pi 2.0) 0.0)
            mtext (dim-leader:mtext-p dat)
            dv (if (= rot 90) (list 0.0 1.0 0.0) (list 1.0 0.0 0.0))
            dat (dim-leader:setd dat 10 (list ax ay z))
            dat (dim-leader:setd dat 50 rad))
      (if mtext
        (setq dat (dim-leader:setd dat 11 dv))
        (setq dat (dim-leader:setd dat 11 (list ax ay z))))
      (if (entmod dat) ent))))

;; 放置文本并指定水平/垂直对齐(72/73)，用于四向布局
(defun dim-leader:place-text-j (ent ax ay rot hj vj / dat z rad mtext dv att)
  "放置文本并设置对齐：TEXT 写 72/73；MTEXT 将 hj/vj 映射为附着点 71 并同步 11 方向向量。"
  (setq dat (entget ent))
  (if (null dat)
    nil
    (progn
      (setq z (caddr (cdr (assoc 10 dat))))
      (if (null z) (setq z 0.0))
      (setq rad (if (= rot 90) (/ pi 2.0) 0.0)
            mtext (dim-leader:mtext-p dat)
            dv (if (= rot 90) (list 0.0 1.0 0.0) (list 1.0 0.0 0.0))
            dat (dim-leader:setd dat 10 (list ax ay z))
            dat (dim-leader:setd dat 50 rad))
      (if mtext
        (progn
          (setq att (dim-leader:text-attachment hj vj)
                dat (dim-leader:setd dat 11 dv)
                dat (dim-leader:setd dat 71 att))
          (if (entmod dat) ent))
        (progn
          (setq dat (dim-leader:setd dat 11 (list ax ay z))
                dat (dim-leader:setd dat 72 hj)
                dat (dim-leader:setd dat 73 vj))
          (if (entmod dat) ent))))))

;; ---------------------------------------------------------------------------
;; 5. 创建多段线引线（点表任意段）
;; ---------------------------------------------------------------------------
(defun dim-leader:make-polyline (pts layer lw / ok)
  "按点表 pts 创建 LWPOLYLINE 引线，layer 为空时用当前图层。
先去掉相邻重复点；有效顶点少于 2 个时不创建退化折线并返回 nil。
成功返回图元名，失败返回 nil。"
  (setq pts (dim-leader:dedupe-pts pts))
  (if (< (length pts) 2)
    nil
    (progn
      (setq ok (entmake
                 (append
                   (list '(0 . "LWPOLYLINE")
                         '(100 . "AcDbEntity")
                         '(100 . "AcDbPolyline")
                         (cons 90 (length pts))
                         '(70 . 0))
                   (if (and layer (stringp layer) (/= layer "")) (list (cons 8 layer)))
                   (if (numberp lw) (list (cons 43 lw)))
                   (mapcar (function (lambda (p) (cons 10 p))) pts))))
      (if ok (entlast)))))

;; ---------------------------------------------------------------------------
;; 6. 写图事务：图层预检、原值快照、回滚、失败计数
;; ---------------------------------------------------------------------------
(defun dim-leader:layer-error (layer / rec err)
  "检查配置的引线图层 layer 是否可写（留空视为可用）。可用返回 nil，否则返回错误说明。"
  (setq err nil)
  (if (and layer (stringp layer) (/= layer ""))
    (cond
      ((null (setq rec (tblsearch "LAYER" layer)))
       (setq err (strcat "图层不存在: " layer)))
      ((and (numberp (cdr (assoc 70 rec)))
            (/= 0 (logand 4 (cdr (assoc 70 rec)))))
       (setq err (strcat "图层已锁定: " layer)))))
  err)

(defun dim-leader:snapshot-text (ent / dat snap code)
  "保存文字实体 ent 的 10/11/50/71/72/73 组码，供写入失败或异常时回滚。返回组码 alist。"
  (setq dat (entget ent) snap nil)
  (foreach code '(10 11 50 71 72 73)
    (setq snap (cons (cons code (cdr (assoc code dat))) snap)))
  (reverse snap))

(defun dim-leader:restore-text (ent snap / res dat kv code val old)
  "按快照 snap 恢复文字实体 ent 的 10/11/50/71/72/73 组码。返回 T 表示恢复成功，否则 nil。"
  (setq res (vl-catch-all-apply 'entget (list ent)))
  (if (or (null res) (vl-catch-all-error-p res))
    nil
    (progn
      (setq dat res)
      (foreach kv snap
        (setq code (car kv) val (cdr kv))
        (if val
          (setq dat (dim-leader:setd dat code val))
          (if (setq old (assoc code dat))
            (setq dat (vl-remove old dat)))))
      (setq res (vl-catch-all-apply 'entmod (list dat)))
      (if (and res (not (vl-catch-all-error-p res))) t))))

(defun dim-leader:undo-end ()
  "结束由 dim-leader 打开的 UNDO 组（若仍开启）。返回 T。"
  (if dim-leader:*undo-open*
    (progn
      (vl-catch-all-apply 'command (list "_.UNDO" "End"))
      (setq dim-leader:*undo-open* nil)))
  t)

(defun dim-leader:rollback-txn (/ n eg)
  "回滚当前事务：恢复已写入文字的原属性并删除已创建引线。返回恢复成功的文字条数。"
  (setq n 0)
  (if dim-leader:*txn-entries*
    (progn
      (foreach e dim-leader:*txn-entries*
        (if (dim-leader:restore-text (car e) (cdr e))
          (setq n (1+ n))))
      (setq dim-leader:*txn-entries* nil)))
  (if dim-leader:*txn-polys*
    (progn
      (foreach pl dim-leader:*txn-polys*
        (if pl
          (progn
            (setq eg (vl-catch-all-apply 'entget (list pl)))
            (if (and eg (not (vl-catch-all-error-p eg)))
              (vl-catch-all-apply 'entdel (list pl))))))
      (setq dim-leader:*txn-polys* nil)))
  (setq dim-leader:*txn-active* nil)
  n)

(defun dim-leader:txn-cleanup (msg / n)
  "结束 UNDO 组、回滚未提交事务并恢复原 *error*。msg 非空时提示错误。返回 nil。"
  (if dim-leader:*txn-active*
    (setq n (dim-leader:rollback-txn)))
  (dim-leader:undo-end)
  (if dim-leader:*saved-error*
    (progn
      (setq *error* dim-leader:*saved-error*
            dim-leader:*saved-error* nil)))
  (if (and msg (stringp msg) (/= msg ""))
    (princ (strcat "\n错误: " msg)))
  (princ)
  nil)

(defun dim-leader:error-handler (msg)
  "dim-leader 命令的 *error* 处理器：回滚未完成事务、关闭 UNDO 组并恢复原处理器。返回 nil。"
  (dim-leader:txn-cleanup msg))

(defun dim-leader:layout-align-p (layout)
  "契约辅助：布局 layout 是否写入 72/73 对齐组码（布局 4-8 为 T，0-3 为 nil）。"
  (and (numberp layout) (>= layout 4) (<= layout 8)))

(defun dim-leader:write-item (r layer lw pal idx layout / ent res pl pa)
  "写入一条 8 元素布局记录 r：移动文字、创建引线并按调色板着色。
layout 为布局编号（0-8），用于显式分派 place-text / place-text-j。
返回 (T . 引线图元名) 或 (nil . 错误说明)。"
  (setq ent (nth 1 r)
        res (vl-catch-all-apply
              (function
                (lambda ()
                  (if (dim-leader:layout-align-p layout)
                    (dim-leader:place-text-j ent (nth 2 r) (nth 3 r) (nth 4 r)
                                              (nth 5 r) (nth 6 r))
                    (dim-leader:place-text ent (nth 2 r) (nth 3 r) (nth 4 r)))))))
  (cond
    ((vl-catch-all-error-p res)
     (cons nil (strcat "文字位置更新异常: " (vl-catch-all-error-message res))))
    ((null res)
     (cons nil "文字位置更新失败(目标图层可能已锁定)"))
    (t
     (setq res (vl-catch-all-apply
                 'dim-leader:make-polyline
                 (list (nth 7 r) layer lw)))
     (cond
       ((vl-catch-all-error-p res)
        (cons nil (strcat "引线创建异常: " (vl-catch-all-error-message res))))
       ((null res)
        (cons nil "引线创建失败(目标图层可能不存在或已锁定)"))
       (t
        (setq pl res)
        (if (and pal pl)
          (progn
            (setq pa (vl-catch-all-apply
                       (function
                         (lambda ()
                           (entmod (dim-leader:setd (entget pl) 62
                                                    (nth (rem idx (length pal)) pal)))))))
            (if (or (vl-catch-all-error-p pa) (null pa))
              (progn
                (vl-catch-all-apply 'entdel (list pl))
                (setq pl nil)
                (cons nil "引线颜色设置失败")))))
        (if pl (cons T pl) (cons nil "引线写入失败")))))))

(defun dim-leader:commit (laid layer lw pal layout / nlead nfail ntotal r ent snap
                          res err abort pl idx)
  "提交写图事务：UNDO 组内逐条写入，单条失败回滚该条并计数，异常时整批回滚。
layout 为布局编号（0-8），传递给 write-item 做显式写图分派。返回 (成功条数 失败条数)。"
  (setq nlead 0 nfail 0 ntotal (length laid) idx 0 abort nil err nil
        dim-leader:*txn-active* t
        dim-leader:*txn-entries* nil
        dim-leader:*txn-polys* nil)
  (command "_.UNDO" "Begin")
  (setq dim-leader:*undo-open* t)
  (while (and laid (not abort))
    (setq r (car laid))
    (setq laid (cdr laid))
    (setq ent (nth 1 r))
    (setq snap (dim-leader:snapshot-text ent))
    (setq res (vl-catch-all-apply 'dim-leader:write-item
                                  (list r layer lw pal idx layout)))
    (setq idx (1+ idx))
    (cond
      ((vl-catch-all-error-p res)
       ;; 不可预期异常：整批回滚并停止
       (dim-leader:restore-text ent snap)
       (dim-leader:rollback-txn)
       (setq nlead 0 nfail ntotal abort t)
       (princ (strcat "\n错误: " (vl-catch-all-error-message res)
                      "，已回滚本次全部写入。")))
      ((or (null res) (not (car res)))
       ;; 单条写入失败：只回滚该条文字
       (if (and res (cdr res))
         (setq err (cdr res))
         (if (null err) (setq err "写入失败")))
       (dim-leader:restore-text ent snap)
       (setq nfail (1+ nfail)))
      (t
       (setq pl (cdr res)
             nlead (1+ nlead)
             dim-leader:*txn-entries* (cons (cons ent snap) dim-leader:*txn-entries*)
             dim-leader:*txn-polys* (cons pl dim-leader:*txn-polys*)))))
  (dim-leader:undo-end)
  (setq dim-leader:*txn-active* nil
        dim-leader:*txn-entries* nil
        dim-leader:*txn-polys* nil)
  (if (and err (> nfail 0))
    (princ (strcat "\n警告: " (itoa nfail) " 条标注写入失败并已回滚: " err)))
  (list nlead nfail))

;; ---------------------------------------------------------------------------
;; 主命令：算图(dim-leader:compute) → 预览/试运行 → 写图(dim-leader:commit)
;; ---------------------------------------------------------------------------
(defun dim-leader:obstacles-from (matched ents / matchedef obstacles e bx occx occy)
  "从文本图元名表 ents 中减去已匹配文本，生成既有文本障碍记录表。"
  (setq matchedef (mapcar (function (lambda (x) (nth 1 x))) matched)
        obstacles nil)
  (foreach e ents
    (if (not (member e matchedef))
      (setq bx (dim-leader:text-box e)
            occx (/ (+ (nth 0 bx) (nth 2 bx)) 2.0)
            occy (/ (+ (nth 1 bx) (nth 3 bx)) 2.0)
            obstacles
            (cons (dim-leader:mk-placed (nth 0 bx) (nth 1 bx) (nth 2 bx) (nth 3 bx)
                                        occx occy occx occy occx occy occx occy)
                  obstacles))))
  obstacles)

(defun dim-leader:compute (scope / sc ss arcents textents centers matched obstacles
                           laid layer lw pal layout zones)
  "只计算布局、不写图。scope 0=全图 1=当前空间 2=当前选择集；nil 时取配置 dim-leader:scope。
成功返回结果 alist（字符串键：scope/centers/matched/obstacles/laid/layer/leader-width/
palette/unplaced/chip-error），scope 非法返回 nil。
示例: (dim-leader:compute 1)  ; 只算当前空间"
  (setq sc (dim-leader:normalize-scope scope))
  (if (null sc)
    (progn
      (princ "\n错误: 选择范围须为 0(全图)/1(当前空间)/2(当前选择集)。")
      nil)
    (progn
      (setq dim-leader:*chip-error* nil
            dim-leader:*unplaced* nil)
      (if (= sc 2)
        (progn
          (setq ss (ssget "_I"))
          (if (null ss)
            (princ "\n提示: 选择范围为当前选择集，但当前没有预选图元。")
            (setq arcents (dim-leader:ss-enames ss "ARC")
                  textents (dim-leader:ss-enames ss '("TEXT" "MTEXT"))))
          (setq ss nil))
        (setq arcents (dim-leader:scope-enames sc "ARC")
              textents (dim-leader:scope-enames sc '("TEXT" "MTEXT"))))
      (setq centers (dim-leader:find-centers-from arcents)
            matched (if centers (dim-leader:match-texts-from centers textents) nil)
            obstacles (if matched (dim-leader:obstacles-from matched textents) nil)
            layout (dim-leader:cfg-layout)
            zones (dim-leader:cfg-zones)
            laid (if matched
                   (cond
                     ((= 1 layout)
                      (dim-leader:layout-table matched obstacles))
                     ((= 2 layout)
                      (dim-leader:layout-table-zone matched obstacles zones))
                     ((= 3 layout)
                      (dim-leader:layout-zone2d matched obstacles 3))
                     ((= 4 layout)
                      (dim-leader:layout-4dir matched obstacles))
                     ((= 5 layout)
                      (dim-leader:layout-lanes matched obstacles))
                     ((= 6 layout)
                      (dim-leader:layout-chip matched obstacles))
                     ((= 7 layout)
                      (dim-leader:layout-compact matched obstacles))
                     ((= 8 layout)
                      (dim-leader:layout-channels matched obstacles))
                     (t (dim-leader:layout matched obstacles)))
                   nil)
            layer (@:get-config 'dim-leader:layer)
            lw (dim-leader:cfg-positive (@:get-config 'dim-leader:leader-width) nil)
            pal (dim-leader:parse-colors (@:get-config 'dim-leader:leader-colors)))
      (list (cons "scope" sc)
            (cons "centers" centers)
            (cons "matched" matched)
            (cons "obstacles" obstacles)
            (cons "layout" layout)
            (cons "laid" laid)
            (cons "layer" layer)
            (cons "leader-width" lw)
            (cons "palette" pal)
            (cons "unplaced" dim-leader:*unplaced*)
            (cons "chip-error" dim-leader:*chip-error*)))))

(defun dim-leader:preview (plan / laid ss ent r pts prev vlst ok)
  "试运行预览：用选择集高亮候选文本，并用 grvecs 临时绘制引线预览；
不调用 entmod/entmake、不修改图形数据库。plan 有效返回 T，否则 nil。"
  (if (null plan)
    nil
    (progn
      (setq laid (cdr (assoc "laid" plan))
            ss (ssadd)
            vlst nil)
      (foreach r laid
        (if (setq ent (nth 1 r))
          (ssadd ent ss)))
      (if (> (sslength ss) 0)
        (progn
          (setq ok (vl-catch-all-apply 'sssetfirst (list nil ss)))
          (if (vl-catch-all-error-p ok) (setq ok nil))))
      ;; 临时向量预览引线（不创建数据库图元）
      (foreach r laid
        (setq pts (nth 7 r)
              prev nil)
        (foreach pt pts
          (if prev
            (setq vlst (cons (cadr pt)
                             (cons (car pt)
                                   (cons (cadr prev)
                                         (cons (car prev)
                                               (cons 6 vlst)))))))
          (setq prev pt)))
      (if vlst
        (progn
          (setq vlst (reverse vlst))
          (vl-catch-all-apply 'grvecs (list vlst))))
      T)))

(defun dim-leader:run-options (scope dry / plan centers matched laid layer lw pal layout
                               lerr nres nlead nfail dryrun)
  "执行一次标注：scope/dry 为 nil 时取配置。dry 非空为试运行（只计算+高亮，不写图）。
返回计划 alist 或 nil。"
  (setq plan (dim-leader:compute scope))
  (if (null plan)
    nil
    (progn
      (setq centers (cdr (assoc "centers" plan))
            matched (cdr (assoc "matched" plan))
            laid (cdr (assoc "laid" plan))
            layer (cdr (assoc "layer" plan))
            lw (cdr (assoc "leader-width" plan))
            pal (cdr (assoc "palette" plan))
            layout (cdr (assoc "layout" plan))
            dryrun (cond
                     ((null dry) (= 1 (@:get-config 'dim-leader:dry-run)))
                     ((numberp dry) (/= 0 dry))
                     (t (if dry t nil))))
      (cond
        ((null centers)
         (princ "\n未找到中心点(共圆心的两个半圆弧)。"))
        ((null matched)
         (princ (strcat "\n中心点: " (itoa (length centers)) "  未匹配到文本。")))
        (t
         (princ (strcat "\n中心点: " (itoa (length centers))
                        "  匹配文本: " (itoa (length matched))))
         (if (and (= 6 layout) (null laid))
           (princ (strcat "\n芯片式布局: "
                          (if dim-leader:*chip-error*
                            dim-leader:*chip-error*
                            "生成失败，未修改图形"))))
         (if dim-leader:*unplaced*
           (princ (strcat "\n提示: " (itoa dim-leader:*unplaced*)
                          " 个标签附近无可用空位，已保留原位(未移动)。")))
         (if dryrun
           (progn
             (dim-leader:preview plan)
             (princ (strcat "\n试运行: 计划标注 " (itoa (length laid))
                            " 个标签（已高亮候选文本，未修改图形）。")))
           (progn
             ;; 先算后写：写图前校验目标图层，图层不存在/锁定时整批不落图
             (setq lerr (dim-leader:layer-error layer))
             (if (and laid lerr)
               (progn
                 (princ (strcat "\n错误: " lerr "，未修改图形。"))
                 (setq nfail (length laid)))
               (progn
                 (setq nres (dim-leader:commit laid layer lw pal layout)
                       nlead (car nres)
                       nfail (cadr nres))
                 (princ (strcat "  生成引线: " (itoa nlead) " 条。"))
                 (if (> nfail 0)
                   (princ (strcat "  失败: " (itoa nfail) " 条。")))))))))
      plan)))

(defun dim-leader:execute (scope dry / res)
  "带 *error* 保护的执行入口：scope/dry 语义同 run-options。返回计划 alist 或 nil。"
  ;; 每次运行前一次性重置跨函数状态，布局函数只写不回零
  (setq dim-leader:*chip-error* nil
        dim-leader:*unplaced* nil
        dim-leader:*saved-error* *error*
        *error* dim-leader:error-handler
        res (vl-catch-all-apply 'dim-leader:run-options (list scope dry)))
  (if (vl-catch-all-error-p res)
    (progn (dim-leader:txn-cleanup (vl-catch-all-error-message res)) nil)
    (progn
      (dim-leader:undo-end)
      (setq *error* dim-leader:*saved-error*
            dim-leader:*saved-error* nil)
      res)))

(defun dim-leader:run (/ res)
  "圆心引线标注主入口：按配置 scope 计算布局，非试运行时以事务方式写图，返回 nil。"
  (setq res (dim-leader:execute nil nil))
  (princ)
  nil)

(defun dim-leader:ai-run (scope dry / plan)
  "AI 调用入口：执行圆心引线标注，按范围识别圆心与旁侧文本并生成引线（不弹模态框）。
参数:
  scope: 选择范围，0=全图/1=当前空间/2=当前选择集（也接受 \"all\"/\"space\"/\"selection\"），nil 时取配置
  dry: 试运行开关，非空（T/非 0 数字）为试运行（只计算+高亮，不写图），nil 时取配置"
  "存在可放置布局结果（laid 非空）时返回计划 alist（字符串键 scope/centers/matched/obstacles/layout/laid/layer/leader-width/palette/unplaced/chip-error），试运行与正式运行返回结构相同；scope 非法、无圆心/文本匹配或 laid 为空时返回 nil。"
  "(dim-leader:ai-run 1 T)"
  (setq plan (dim-leader:execute scope dry))
  (if (and plan (cdr (assoc "laid" plan))) plan nil))

(defun dim-leader:ai-compute (scope / plan)
  "AI 调用入口：只计算布局，不写图、不高亮、不弹窗。
参数:
  scope: 选择范围，0=全图/1=当前空间/2=当前选择集（也接受 \"all\"/\"space\"/\"selection\"），nil 时取配置"
  "成功返回计划 alist（字符串键 scope/centers/matched/obstacles/layout/laid/layer/leader-width/palette/unplaced/chip-error）；scope 非法、无圆心/文本匹配或没有可放置的布局结果时返回 nil。"
  "(dim-leader:ai-compute 0)"
  (setq plan (dim-leader:compute scope))
  (if (and plan (cdr (assoc "laid" plan))) plan nil))

;; ---------------------------------------------------------------------------
;; F6 标注表导出：把匹配的 (圆心, 文本) 成对结果导出为 CAD 表格或 CSV
;; ---------------------------------------------------------------------------
(defun dim-leader:annotation-header ()
  "返回标注表表头列名表（CSV 与 CAD 表格共用）。"
  '("序号" "圆心X" "圆心Y" "文本"))

(defun dim-leader:coord-str (v / s)
  "把坐标数值格式化为最多 6 位小数的字符串，去掉尾随 0，避免 DIMZIN 影响。"
  (if (not (numberp v)) (setq v 0.0))
  (setq s (rtos v 2 6))
  (if (vl-string-search "." s)
    (progn
      (while (and (> (strlen s) 0)
                  (= "0" (substr s (strlen s) 1)))
        (setq s (substr s 1 (1- (strlen s)))))
      (if (and (> (strlen s) 0)
               (= "." (substr s (strlen s) 1)))
        (setq s (substr s 1 (1- (strlen s)))))))
  s)

(defun dim-leader:text-string (ent / dat txt)
  "取 TEXT/MTEXT 图元文本字符串；MTEXT 拼接组码 3/1 并转纯文本；ent 无效返回空串。"
  (if ent
    (progn
      (setq dat (entget ent))
      (cond
        ((null dat) "")
        ((dim-leader:mtext-p dat)
         (dim-leader:mtext-plain-text (dim-leader:mtext-raw-string dat)))
        (t
         (setq txt (cdr (assoc 1 dat)))
         (if (stringp txt) txt ""))))
    ""))

(defun dim-leader:pair-row (ctr txt idx)
  "生成一条标注表数据行 (序号 圆心X 圆心Y 文本)。ctr 为圆心坐标表，txt 为文本字符串。"
  (list (itoa idx)
        (dim-leader:coord-str (if (listp ctr) (car ctr) 0.0))
        (dim-leader:coord-str (if (listp ctr) (cadr ctr) 0.0))
        (if (stringp txt) txt "")))

(defun dim-leader:annotation-rows (matched / rows idx item ctr ent)
  "从 match-texts 结果 matched 生成标注表数据行表（不含表头），保持 matched 顺序。
每行 (序号 圆心X 圆心Y 文本)。"
  (setq rows nil idx 0)
  (foreach item matched
    (setq ctr (car item)
          ent (nth 1 item)
          idx (1+ idx))
    (setq rows (cons (dim-leader:pair-row ctr (dim-leader:text-string ent) idx) rows)))
  (reverse rows))

(defun dim-leader:csv-needs-quote-p (s)
  "判断 CSV 字段 s 是否含逗号、引号或换行，需要加双引号转义。"
  (or (vl-string-search "," s)
      (vl-string-search "\"" s)
      (vl-string-search "\n" s)
      (vl-string-search "\r" s)))

(defun dim-leader:csv-escape (s / str out p idx)
  "按 CSV 规则转义单个字段：含逗号/引号/换行时用双引号包裹，内部引号翻倍。"
  (setq str (cond
              ((stringp s) s)
              ((null s) "")
              (t (vl-princ-to-string s))))
  (if (dim-leader:csv-needs-quote-p str)
    (progn
      (setq out "" p 0)
      (while (setq idx (vl-string-search "\"" str p))
        (setq out (strcat out (substr str (1+ p) (- idx p)) "\"\""))
        (setq p (1+ idx)))
      (if (< p (strlen str))
        (setq out (strcat out (substr str (1+ p)))))
      (strcat "\"" out "\""))
    str))

(defun dim-leader:csv-line (fields / out first f)
  "把字段表 fields 拼成一行 CSV（不含换行符）。"
  (setq out "" first T)
  (foreach f fields
    (if first (setq first nil) (setq out (strcat out ",")))
    (setq out (strcat out (dim-leader:csv-escape f))))
  out)

(defun dim-leader:csv-lines (rows / lines)
  "返回标注表的 CSV 文本行表：首行表头，其后每行一条记录。"
  (setq lines (list (dim-leader:csv-line (dim-leader:annotation-header))))
  (foreach r rows
    (setq lines (cons (dim-leader:csv-line r) lines)))
  (reverse lines))

(defun dim-leader:write-csv-file (lines file / fp ok line res)
  "把 CSV 文本行表 lines 写入文件 file，成功返回 T、失败返回 nil（不弹模态框）。"
  (if (and (stringp file) (/= file ""))
    (progn
      (setq fp (vl-catch-all-apply 'open (list file "w")))
      (if (or (null fp) (vl-catch-all-error-p fp))
        (progn (princ (strcat "\n错误: 无法写入 CSV 文件: " file)) nil)
        (progn
          (setq ok T)
          (foreach line lines
            (if ok
              (if (vl-catch-all-error-p
                    (vl-catch-all-apply 'write-line (list line fp)))
                (setq ok nil))))
          (setq res (vl-catch-all-apply 'close (list fp)))
          (if (or (not ok) (vl-catch-all-error-p res))
            (progn (princ (strcat "\n错误: 写入 CSV 文件失败: " file)) nil)
            T))))
    (progn (princ "\n错误: CSV 文件路径无效。") nil)))

(defun dim-leader:valid-pt-p (pt)
  "判断 pt 是否为含至少两个数值的坐标点表。"
  (and (listp pt) (numberp (car pt)) (numberp (cadr pt))))

(defun dim-leader:ensure-table-lib ()
  "懒加载 @lisp 表格库 table:*；table:make 可用返回 T，否则 nil。"
  (if (null table:make)
    (vl-catch-all-apply 'require (list 'table:*)))
  (if table:make T))

(defun dim-leader:match-pairs (scope / sc ss arcents textents centers)
  "按选择范围 scope 识别圆心并匹配旁侧文本，返回 match-texts 配对表；不计算布局、不写图。
scope 同 dim-leader:compute（nil 取配置），非法返回 nil。"
  (setq sc (dim-leader:normalize-scope scope))
  (if (null sc)
    (progn
      (princ "\n错误: 选择范围须为 0(全图)/1(当前空间)/2(当前选择集)。")
      nil)
    (progn
      (if (= sc 2)
        (progn
          (setq ss (ssget "_I"))
          (if (null ss)
            (princ "\n提示: 选择范围为当前选择集，但当前没有预选图元。")
            (setq arcents (dim-leader:ss-enames ss "ARC")
                  textents (dim-leader:ss-enames ss '("TEXT" "MTEXT"))))
          (setq ss nil))
        (setq arcents (dim-leader:scope-enames sc "ARC")
              textents (dim-leader:scope-enames sc '("TEXT" "MTEXT"))))
      (setq centers (dim-leader:find-centers-from arcents))
      (if centers (dim-leader:match-texts-from centers textents)))))

(defun dim-leader:matched->table (pt matched / rows res pt3)
  "用 table:make 在插入点 pt 创建标注表，返回表格图元 ename，失败返回 nil。
matched 为 match-texts 结果；不弹模态框，失败只 princ 原因。"
  (cond
    ((not (dim-leader:valid-pt-p pt))
     (princ "\n错误: 表格插入点须为 (x y [z]) 坐标点。") nil)
    ((null (setq rows (dim-leader:annotation-rows matched)))
     (princ "\n提示: 没有可导出的 (圆心,文本) 配对结果。") nil)
    ((null (dim-leader:ensure-table-lib))
     (princ "\n错误: 缺少 @lisp 表格库 table (table:make)。") nil)
    (t
     (setq pt3 (if (caddr pt) pt (list (car pt) (cadr pt) 0.0))
           res (vl-catch-all-apply
                 'table:make
                 (list pt3 "圆心引线标注表"
                       (dim-leader:annotation-header)
                       rows)))
     (if (vl-catch-all-error-p res)
       (progn
         (princ (strcat "\n错误: 标注表生成失败: "
                        (vl-catch-all-error-message res)))
         nil)
       res))))

(defun dim-leader:export-csv (file scope / matched rows)
  "导出 (圆心,文本) 配对结果为 CSV 文件；scope 同 dim-leader:compute（nil 取配置）。
只识别匹配，不计算布局、不写图。成功返回文件路径字符串，失败返回 nil（不弹模态框）。
示例: (dim-leader:export-csv \"C:/tmp/dim.csv\" 0)"
  (cond
    ((not (and (stringp file) (/= file "")))
     (princ "\n错误: CSV 文件路径无效。") nil)
    (t
     (setq matched (dim-leader:match-pairs scope)
           rows (dim-leader:annotation-rows matched))
     (if (null rows)
       (progn (princ "\n提示: 没有可导出的 (圆心,文本) 配对结果。") nil)
       (if (dim-leader:write-csv-file (dim-leader:csv-lines rows) file)
         (progn
           (princ (strcat "\n已导出 " (itoa (length rows))
                          " 条标注到 " file))
           file))))))

(defun dim-leader:export-table (pt scope / matched)
  "导出 (圆心,文本) 配对结果为 CAD 表格（table:make）；scope 同 dim-leader:compute。
只识别匹配，不计算布局、不写图。成功返回表格图元 ename，失败返回 nil（不弹模态框）。
示例: (dim-leader:export-table '(0 0 0) 0)"
  (setq matched (dim-leader:match-pairs scope))
  (dim-leader:matched->table pt matched))

(defun dim-leader:ai-export (scope pt csv-file / matched rows ok csv-res tbl-res)
  "AI 调用入口：导出 (圆心,文本) 标注表。scope 同 dim-leader:ai-run（nil 取配置）；
pt 为 CAD 表格插入点 (x y [z])，nil 不画表格；csv-file 为 CSV 路径，nil 不写文件。
至少指定 pt 或 csv-file 之一。只识别匹配，不计算布局、不修改已有图形；
不弹模态框。"
  "成功返回结果 alist（字符串键 count/rows/csv/table），无配对或任一指定输出失败返回 nil。"
  "(dim-leader:ai-export 0 '(0 0 0) \"C:/tmp/dim.csv\")"
  (cond
    ((and (null pt) (null csv-file))
     (princ "\n错误: 至少指定表格插入点 pt 或 CSV 路径 csv-file。") nil)
    ((and pt (not (dim-leader:valid-pt-p pt)))
     (princ "\n错误: 表格插入点须为 (x y [z]) 坐标点。") nil)
    ((and csv-file (not (and (stringp csv-file) (/= csv-file ""))))
     (princ "\n错误: CSV 文件路径无效。") nil)
    (t
     (setq matched (dim-leader:match-pairs scope)
           rows (dim-leader:annotation-rows matched))
     (if (null rows)
       (progn (princ "\n提示: 没有可导出的 (圆心,文本) 配对结果。") nil)
       (progn
         (setq ok T csv-res nil tbl-res nil)
         (if csv-file
           (if (dim-leader:write-csv-file (dim-leader:csv-lines rows) csv-file)
             (setq csv-res csv-file)
             (setq ok nil)))
         (if (and ok pt)
           (progn
             (setq tbl-res (dim-leader:matched->table pt matched))
             (if (null tbl-res) (setq ok nil))))
         (if ok
           (progn
             (if csv-res
               (princ (strcat "\n已导出 " (itoa (length rows))
                              " 条标注到 " csv-res)))
             (list (cons "count" (length rows))
                   (cons "rows" rows)
                   (cons "csv" csv-res)
                   (cons "table" tbl-res)))))))))

;; 命令行别名
(defun c:dimleader () (dim-leader:run))
(defun c:dl () (dim-leader:run))

;; ---------------------------------------------------------------------------
;; 配置对话框（F3）：按当前布局联动显隐专属配置项
;; ---------------------------------------------------------------------------

;; 配置项规格：(配置键 标签 说明 适用布局表)；适用布局表为 nil 表示通用项
(setq dim-leader:*config-specs*
  '((dim-leader:layer "layer 图层" "为空时用图元原图层" nil)
    (dim-leader:offset "offset 匹配距离" "文本相对圆心的水平距离" nil)
    (dim-leader:match-tol "match-tol 匹配容差" "文本匹配容差" nil)
    (dim-leader:arc-count "arc-count 半圆弧数" "每圆所需半圆弧数 0=任意>=2" nil)
    (dim-leader:radius-tol "radius-tol 半径容差" "同圆心圆弧按半径归组容差" nil)
    (dim-leader:gap "gap 间隙" "文字分层/分列的间隙" nil)
    (dim-leader:leader-width "leader-width 引线宽" "空为默认细线" nil)
    (dim-leader:leader-colors "leader-colors 颜色" "ACI 空格分隔，空=不配色" nil)
    (dim-leader:scope "scope 选择范围" "0全图 1当前空间 2选择集" nil)
    (dim-leader:dry-run "dry-run 试运行" "1=只计算高亮，不修改图形" nil)
    (dim-leader:columns "columns 最大列数" "横向错开的最大列数(布局0)" (0))
    (dim-leader:rotate "rotate 允许旋转" "90°竖排 1允许 0不允许(布局0)" (0))
    (dim-leader:avoid-leader "avoid-leader 避引线" "文字避引线 1开较慢(布局0)" (0))
    (dim-leader:zones "zones 分带数" "分区表格的分带数(布局2)" (2))
    (dim-leader:side-distance "side-distance 文字带距" "文字带距点群边界(布局7)" (7))
    (dim-leader:lane-gap "lane-gap 通道间距" "相邻平行引线间距(布局8)" (8))
    (dim-leader:channels-lines "channels-lines 行列数" "每带行列数 0=自动(布局8)" (8))
    (dim-leader:channels-columns "channels-columns 列位" "1保序最短 0等距(布局8)" (8))
    (dim-leader:channels-blocks "channels-blocks 分块" "分块数 0/1=不分块(布局8)" (8)))
      dim-leader:*cfg-dlg-vals* nil
      dim-leader:*cfg-dlg-keys* nil
      dim-leader:*cfg-dlg-layout* 0)

(defun dim-leader:config-tile-key (key / nm p)
  "把配置键符号转成 DCL 控件 key（如 cfg_layer）。"
  (setq nm (vl-symbol-name key)
        p (vl-string-search ":" nm)
        nm (if p (substr nm (+ p 2)) nm))
  (strcat "cfg_" (vl-string-translate "-" "_" nm)))

(defun dim-leader:config-fields (layout / lay res spec)
  "返回布局 layout 适用的配置项规格表（配置键 标签 说明），用于配置对话框按布局联动显隐。"
  (setq lay (dim-leader:cfg-int layout 0 0 8) res nil)
  (foreach spec dim-leader:*config-specs*
    (if (or (null (nth 3 spec)) (member lay (nth 3 spec)))
      (setq res (cons spec res))))
  (reverse res))

(defun dim-leader:layout-config-keys (layout / keys)
  "返回布局 layout 下配置对话框显示的配置键表（含 dim-leader:layout）。"
  (setq keys (list 'dim-leader:layout))
  (foreach spec (dim-leader:config-fields layout)
    (setq keys (append keys (list (car spec)))))
  keys)

(defun dim-leader:config-format-value (val)
  "把配置值 val 转为对话框字符串；nil 显示为空串。"
  (cond
    ((null val) "")
    ((stringp val) val)
    ((eq 'int (type val)) (itoa val))
    ((numberp val) (vl-princ-to-string val))
    (t (vl-princ-to-string val))))

(defun dim-leader:config-parse-number (s / v)
  "解析字符串为数字，空串或非法返回 nil。"
  (if (or (not (stringp s)) (= "" (vl-string-trim " \t\r\n" s)))
    nil
    (progn
      (setq v (vl-catch-all-apply 'distof (list s 2)))
      (if (vl-catch-all-error-p v) nil v))))

(defun dim-leader:config-parse-value (key str / s n)
  "按配置键 key 解析并校验对话框输入 str，返回写入配置的值。"
  (setq s (if (stringp str) (vl-string-trim " \t\r\n" str) ""))
  (cond
    ((eq key 'dim-leader:layer) (if (stringp str) str ""))
    ((eq key 'dim-leader:leader-colors) s)
    ((eq key 'dim-leader:leader-width)
     (if (= s "")
       nil
       (progn
         (setq n (dim-leader:config-parse-number s))
         (if (and n (> n 0.0)) n))))
    ((member key '(dim-leader:offset dim-leader:match-tol))
     (setq n (dim-leader:config-parse-number s))
     (dim-leader:cfg-nonneg n (if (eq key 'dim-leader:offset) 2.0 0.5)))
    ((member key '(dim-leader:gap dim-leader:side-distance dim-leader:lane-gap))
     (setq n (dim-leader:config-parse-number s))
     (dim-leader:cfg-positive n
       (if (eq key 'dim-leader:gap)
         1.0
         (if (eq key 'dim-leader:side-distance) 10.0 1.0))))
    ((eq key 'dim-leader:layout)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 0 0 8))
    ((eq key 'dim-leader:columns)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 4 0 100))
    ((eq key 'dim-leader:zones)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 8 1 100))
    ((eq key 'dim-leader:arc-count)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 2 0 100))
    ((eq key 'dim-leader:radius-tol)
     (dim-leader:cfg-nonneg (dim-leader:config-parse-number s) 0.01))
    ((eq key 'dim-leader:rotate)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 1 0 1))
    ((eq key 'dim-leader:avoid-leader)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 0 0 1))
    ((eq key 'dim-leader:scope)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 0 0 2))
    ((eq key 'dim-leader:dry-run)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 0 0 1))
    ((member key '(dim-leader:channels-lines dim-leader:channels-blocks))
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 0 0 nil))
    ((eq key 'dim-leader:channels-columns)
     (dim-leader:cfg-int (dim-leader:config-parse-number s) 1 0 1))
    (t (if (stringp str) str ""))))

(defun dim-leader:config-dialog-dcl-lines (layout / lines spec key label desc row)
  "生成布局 layout 适用配置项的 DCL 文本行表；只包含该布局可见的字段。"
  (setq lines
    (list "dimleaderconfig : dialog {"
          "  label = \"圆心引线标注 - 参数设置\";"
          "  :row {"
          "    :popup_list { key = \"layout\"; label = \"当前布局\"; edit_width = 42; }"
          "  }"
          "  :text { label = \"切换布局会联动显示/隐藏该布局的专属配置项\"; }"
          "  :boxed_column {"
          "    label = \"参数\";"))
  (foreach spec (dim-leader:config-fields layout)
    (setq key (car spec)
          label (cadr spec)
          desc (caddr spec)
          row (strcat "    :row { :edit_box { key = \""
                      (dim-leader:config-tile-key key)
                      "\"; label = \"" label "\"; edit_width = 26; }"
                      " :text { label = \"" desc "\"; width = 36; } }"))
    (setq lines (append lines (list row))))
  (append lines (list "  }" "  ok_cancel;" "}")))

(defun dim-leader:config-dialog-write-dcl (file layout / fp ln)
  "把布局 layout 适用的配置表单写入 DCL 文件 file；成功返回 T。"
  (setq fp (open file "w"))
  (if (null fp)
    nil
    (progn
      (foreach ln (dim-leader:config-dialog-dcl-lines layout)
        (write-line ln fp))
      (close fp)
      T)))

(defun dim-leader:config-dialog-initial (key / p)
  "取配置键 key 在对话框中的初始显示字符串（优先保留用户尚未保存的编辑）。"
  (setq p (assoc key dim-leader:*cfg-dlg-vals*))
  (if p
    (cdr p)
    (dim-leader:config-format-value (@:get-config key))))

(defun dim-leader:config-dialog-collect (/ keys vals key str lay)
  "收集配置对话框当前可见字段的值到 dim-leader:*cfg-dlg-vals*。"
  (setq keys dim-leader:*cfg-dlg-keys*
        vals dim-leader:*cfg-dlg-vals*
        lay (get_tile "layout"))
  (if (stringp lay)
    (setq dim-leader:*cfg-dlg-layout* (dim-leader:cfg-int (atoi lay) 0 0 8)))
  (foreach key keys
    (if (not (eq key 'dim-leader:layout))
      (setq str (get_tile (dim-leader:config-tile-key key))
            str (if (stringp str) str "")
            vals (if (assoc key vals)
                   (subst (cons key str) (assoc key vals) vals)
                   (append vals (list (cons key str)))))))
  (setq dim-leader:*cfg-dlg-vals* vals)
  vals)

(defun dim-leader:config-dialog-save (vals layout / pair key str val ok)
  "把对话框收集的 vals 与布局编号 layout 写回配置并保存。"
  (setq ok T)
  (@::set-config 'dim-leader:layout (dim-leader:cfg-int layout 0 0 8))
  (foreach pair vals
    (setq key (car pair)
          str (cdr pair)
          val (dim-leader:config-parse-value key str))
    (if (and (eq key 'dim-leader:leader-width) (null val))
      (setq val ""))
    (@::set-config key val))
  (vl-catch-all-apply '@::save-config nil)
  ok)

(defun dim-leader:setup-kernel ()
  "用内核通用配置对话框查看/编辑 dim-leader 全部配置（预过滤配置项）。"
  (setq @::tmp-search-str "dim-leader") ; atlisp-lint: disable=unused_variable
  (if @::edit-config-dialog
    (@::edit-config-dialog)
    (princ "\n当前内核不支持配置对话框。"))
  nil)

(defun dim-leader:config-dialog (/ saved-error dcl-tmp dcl-id code continue fallback
                                 keys key nm result)
  "显示按布局联动显隐的参数设置对话框；确定后保存，取消不修改。返回 T/nil。"
  (setq saved-error *error*
        dim-leader:*cfg-dlg-vals* nil
        dim-leader:*cfg-dlg-keys* nil
        dim-leader:*cfg-dlg-layout* (dim-leader:cfg-layout)
        code 0
        continue T
        fallback nil
        dcl-id nil
        dcl-tmp nil)
  (defun *error* (msg)
    "配置对话框异常退出时清理临时 DCL 并恢复 *error*。"
    (if (and dcl-id (> dcl-id 0))
      (vl-catch-all-apply 'unload_dialog (list dcl-id)))
    (if (and (stringp dcl-tmp) (findfile dcl-tmp))
      (vl-catch-all-apply 'vl-file-delete (list dcl-tmp)))
    (setq *error* saved-error)
    (if (and (stringp msg) (/= msg ""))
      (princ (strcat "\n配置对话框中断: " msg))))
  (while continue
    (setq dcl-tmp (vl-filename-mktemp nil nil ".dcl"))
    (if (null dcl-tmp)
      (progn
        (princ "\n无法创建临时对话框文件，改用内核配置对话框。")
        (setq fallback T continue nil))
      (progn
        (dim-leader:config-dialog-write-dcl dcl-tmp dim-leader:*cfg-dlg-layout*)
        (setq dcl-id (load_dialog dcl-tmp))
        (if (or (null dcl-id) (<= dcl-id 0)
                (not (new_dialog "dimleaderconfig" dcl-id)))
          (progn
            (if (and dcl-id (> dcl-id 0)) (unload_dialog dcl-id))
            (if (findfile dcl-tmp) (vl-file-delete dcl-tmp))
            (princ "\n无法打开参数设置对话框，改用内核配置对话框。")
            (setq dcl-id nil dcl-tmp nil fallback T continue nil))
          (progn
            (start_list "layout")
            (foreach nm dim-leader:*layout-names* (add_list nm))
            (end_list)
            (set_tile "layout" (itoa dim-leader:*cfg-dlg-layout*))
            (setq keys (dim-leader:layout-config-keys dim-leader:*cfg-dlg-layout*)
                  dim-leader:*cfg-dlg-keys* keys)
            (foreach key keys
              (if (not (eq key 'dim-leader:layout))
                (set_tile (dim-leader:config-tile-key key)
                          (dim-leader:config-dialog-initial key))))
            (action_tile "accept"
              "(dim-leader:config-dialog-collect) (done_dialog 1)")
            (action_tile "cancel" "(done_dialog 0)")
            (action_tile "layout"
              "(dim-leader:config-dialog-collect) (setq dim-leader:*cfg-dlg-layout* (atoi (get_tile \"layout\"))) (done_dialog 2)")
            (setq code (start_dialog))
            (unload_dialog dcl-id)
            (if (findfile dcl-tmp) (vl-file-delete dcl-tmp))
            (setq dcl-id nil dcl-tmp nil)
            (cond
              ((= code 2) (setq continue T))
              ((= code 1) (setq continue nil))
              (t (setq continue nil code 0))))))))
  (setq *error* saved-error)
  (cond
    (fallback
     (dim-leader:setup-kernel)
     nil)
    ((= code 1)
     (setq result (dim-leader:config-dialog-save dim-leader:*cfg-dlg-vals*
                                                  dim-leader:*cfg-dlg-layout*)
           dim-leader:*cfg-dlg-vals* nil
           dim-leader:*cfg-dlg-keys* nil)
     (if result (princ "\n参数已保存。"))
     result)
    (t
     (setq dim-leader:*cfg-dlg-vals* nil
           dim-leader:*cfg-dlg-keys* nil)
     (princ "\n已取消，配置未修改。")
     nil)))

(defun dim-leader:setup ()
  "打开圆心引线标注参数设置对话框；按当前布局联动显示/隐藏专属配置项，确定后保存。"
  (dim-leader:config-dialog))

;; ---------------------------------------------------------------------------
;; 菜单：按布局编号分项，免去手工改 dim-leader:layout
;; ---------------------------------------------------------------------------

(defun dim-leader:run-layout (n)
  "按布局编号 n 执行圆心引线标注，并把 dim-leader:layout 设为 n。返回 dim-leader:run 的结果。"
  (if (and (numberp n) (>= n 0) (< n (length dim-leader:*layout-names*)))
    (progn
      (@::set-config 'dim-leader:layout n)
      (dim-leader:run))
    (princ (strcat "\n布局编号需在 0-" (itoa (1- (length dim-leader:*layout-names*))) " 之间。"))))

(defun dim-leader:menu-items (/ lst i)
  "构造圆心引线标注的菜单项表，每项对应一种布局。返回 ((项名 命令) ...)。"
  (setq lst nil i 0)
  (foreach nm dim-leader:*layout-names*
    ;; 命令以列表形式交给 @:add-menu，由其转成 "(dim-leader:run-layout i)"
    (setq lst (cons (list nm (list 'dim-leader:run-layout i)) lst))
    (setq i (1+ i)))
  (reverse lst))

(defun dim-leader:add-menu (/ lst)
  "注册菜单项到 圆心引线标注 分类：9 种布局 + 分隔线 + 参数设置。返回布局项数。"
  (setq lst (dim-leader:menu-items))
  (@:add-menus
    (list
      (cons "圆心引线标注"
            (append lst
                    (list (list "--" "--")
                          (list "参数设置…" "(dim-leader:setup)"))))))
  (length lst))

(dim-leader:add-menu)
