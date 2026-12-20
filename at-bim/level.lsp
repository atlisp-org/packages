;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / level.lsp — M2-5 楼层体系与 M4-1 楼层显隐
;; 项目楼层表存在图形扩展字典（ATBIM-PROJ 的 LEVELS），构件按 LEVEL 归属。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "复制到楼层" "(at-bim:level-copy-ui)")
(@:add-menu "BIM" "定义对齐点" "(at-bim:level-align-ui)")
(@:add-menu "BIM" "自动对齐点" "(at-bim:level-align-auto-ui)")
(@:add-menu "BIM" "对齐楼层" "(at-bim:level-align-apply-ui)")
(@:add-menu "BIM" "栅格对齐楼层" "(at-bim:ai-level-align-fix nil)")

(defun at-bim:level-raw ()
  "项目楼层表原始数据（每层一个 alist）。"
  "alist 列表"
  "示例: (at-bim:level-raw)"
  (at-bim:proj-get "LEVELS"))

(defun at-bim:level-get (id / lv hit)
  "按楼层 ID 取楼层数据；没有返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:level-get \"L1\")"
  (setq lv (at-bim:level-raw))
  (foreach l lv
    (if (and (null hit) (equal (cdr (assoc "ID" l)) id))
        (setq hit l)))
  hit)

(defun at-bim:level-frame (id / l)
  "楼层 (标高 层高)；没有该层返回 (0.0 3000.0)。"
  "list"
  "示例: (at-bim:level-frame \"L1\")"
  (setq l (at-bim:level-get id))
  (if l
      (list (if (cdr (assoc "ELEV" l)) (cdr (assoc "ELEV" l)) 0.0)
            (if (cdr (assoc "HEIGHT" l)) (cdr (assoc "HEIGHT" l)) 3000.0))
      (list 0.0 3000.0)))

(defun at-bim:level-elev (id / l)
  "楼层标高；没有返回 nil。"
  "实数或 nil"
  "示例: (at-bim:level-elev \"L2\")"
  (setq l (at-bim:level-get id))
  (if l (cdr (assoc "ELEV" l)) nil))

(defun at-bim:level-align-get (id / l)
  "取某楼层的对齐点 (x y)；没有返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:level-align-get \"L1\")"
  (setq l (at-bim:level-get id))
  (if l (cdr (assoc "ALIGN" l)) nil))

(defun at-bim:level-align-set (id pt / lv l new)
  "设置某楼层的对齐点 (x y)，返回更新后的楼层表；楼层不存在返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:level-align-set \"L1\" (list 1000.0 2000.0))"
  (setq l (at-bim:level-get id))
  (if (null l)
      (progn (princ (strcat "\nat-bim:level-align-set: 没有楼层 " id "。")) nil)
      (progn
        (setq new (cons (cons "ALIGN" (list (float (car pt)) (float (cadr pt))))
                        (vl-remove-if (function (lambda (p) (equal (car p) "ALIGN"))) l)))
        (setq lv (at-bim:level-raw))
        (setq lv (mapcar (function (lambda (x)
                                     (if (equal (cdr (assoc "ID" x)) id) new x)))
                         lv))
        (at-bim:proj-set "LEVELS" lv)
        lv)))

(defun at-bim:ai-level-align-list (/ lv r a)
  "AI 入口：返回各楼层对齐点的一行式描述。"
  "string"
  "示例: (at-bim:ai-level-align-list)"
  (setq lv (at-bim:level-raw)
        r "")
  (foreach l lv
    (setq a (cdr (assoc "ALIGN" l)))
    (setq r (strcat r (if (= r "") "" " | ")
                    (cdr (assoc "ID" l)) "@"
                    (if a
                        (strcat "(" (rtos (car a) 2 0) "," (rtos (cadr a) 2 0) ")")
                        "未设"))))
  (if (= r "") "（无楼层）" r))

(defun at-bim:ai-level-align (id pt)
  "AI 入口：设置楼层对齐点 (x y)，返回点；楼层不存在返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:ai-level-align \"L1\" (list 0.0 0.0))"
  (if (and id pt (numberp (car pt)) (numberp (cadr pt)))
      (if (at-bim:level-align-set id pt) pt nil)
      (progn (princ "\nat-bim:ai-level-align: 需要楼层 ID 与 (x y)。") nil)))

(defun at-bim:level-align-apply-ui (/ p target)
  "交互：把所有楼层按各自对齐点平移到共同目标点（默认 (0 0)）。"
  "整数"
  "示例: (at-bim:level-align-apply-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n当前对齐点：" (at-bim:ai-level-align-list)))
  (setq p (getpoint "\n目标点 <0,0>:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq target (list (car p) (cadr p))))
      (setq target (list 0.0 0.0)))
  (at-bim:ai-level-align-apply target nil))

(defun at-bim:level-align-ui (/ id p)
  "交互：输入楼层 ID，在图中拾取该层的对齐点。"
  "二维点或 nil"
  "示例: (at-bim:level-align-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq id (getstring "\n楼层 ID <L1>:"))
  (if (= id "") (setq id (at-bim:default-level)))
  (setq p (getpoint "\n拾取该层对齐点（轴线交点/角点）:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq p (list (car p) (cadr p)))
        (at-bim:level-align-set id p)
        (princ (strcat "\n" id " 对齐点：" (rtos (car p) 2 0) ", " (rtos (cadr p) 2 0))))
      (princ "\n已取消。"))
  p)

(defun at-bim:align-bbox-center (els / first xmin ymin xmax ymax e d pts p)
  "一组构件的 OUTLINE 包围盒中心；没有轮廓返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:align-bbox-center (at-bim:level-elems \"L1\"))"
  (setq first T)
  (foreach e els
    (setq d (at-bim:get-data e)
          pts (cdr (assoc "OUTLINE" d)))
    (if pts
        (foreach p pts
          (if first
              (setq xmin (car p) xmax (car p) ymin (cadr p) ymax (cadr p) first nil)
              (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                    ymin (min ymin (cadr p)) ymax (max ymax (cadr p)))))))
  (if first nil (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0))))

(defun at-bim:align-filter (els classes / e out)
  "按 CLASS 过滤构件。"
  "ename 列表"
  "示例: (at-bim:align-filter els '(\"WALL\" \"COLUMN\"))"
  (setq out nil)
  (foreach e els
    (if (member (cdr (assoc "CLASS" (at-bim:get-data e))) classes)
        (setq out (cons e out))))
  (reverse out))

;;; ---------------------------------------------------------------- 跨楼层栅格对齐
;; 上下层对不齐的根因：旧逻辑「每层减本层 Y 带下限」假设各层图纸在带内的相对
;; 位置一致；实际图纸各层外轮廓/内容不同，带下限会差 5~12m。这里改用结构
;; 栅格投票：柱心（权重 3）、墙/梁轴线（2，按长度放大 1～3 倍）、门窗洞口与
;; 端点（1），对 (参考层 - 本层) 的偏移做 100mm 分箱投票，票数×吻合率达标才采用。

(defvar '*at-bim:align-bin* 100.0 "跨楼层对齐投票的偏移箱宽（mm）")
(defvar '*at-bim:align-tol* 60.0 "对齐特征吻合容差（mm）")
(defvar '*at-bim:align-min-votes* 6.0 "偏移投票最低票数（权重积）")
(defvar '*at-bim:align-min-weight* 6.0 "参与投票的最低特征总权重")
(defvar '*at-bim:align-min-ratio* 0.25 "最低吻合率（吻合权重/本层总权重）")
(defvar '*at-bim:align-max-feats* 96 "每轴参与投票的特征上限（按权重取前 N 个）")

(defun at-bim:round-int (x)
  "四舍五入到整数（fix 只截断，负数要单独处理）。"
  "整数"
  "示例: (at-bim:round-int -1.5) => -2"
  (if (>= x 0.0) (fix (+ x 0.5)) (- (fix (+ (- x) 0.5)))))

(defun at-bim:align-votes (ref mov / pairs sorted out bin sum idx)
  "一维偏移投票：ref/mov 为 ((值 . 权重) ...)，返回 (箱号 . 票数) alist。
先收集 (ref-mov) 配对再排序合并；每项带序号，避免 vl-sort 把同箱同权重的项去重。"
  "alist"
  "示例: (at-bim:align-votes '((0.0 . 3.0)) '((100.0 . 3.0)))"
  (setq pairs nil
        idx 0)
  (foreach a ref
    (foreach b mov
      (setq pairs (cons (list (at-bim:round-int (/ (- (car a) (car b))
                                                  *at-bim:align-bin*))
                             (* (cdr a) (cdr b))
                             idx)
                       pairs)
            idx (1+ idx))))
  (setq sorted (vl-sort pairs
                        (function (lambda (x y)
                                    (or (< (car x) (car y))
                                        (and (= (car x) (car y))
                                             (< (caddr x) (caddr y)))))))
        out nil
        bin nil
        sum 0.0)
  (foreach p sorted
    (if (and bin (= (car p) bin))
        (setq sum (+ sum (cadr p)))
        (progn
          (if bin (setq out (cons (cons bin sum) out)))
          (setq bin (car p)
                sum (cadr p)))))
  (if bin (setq out (cons (cons bin sum) out)))
  out)

(defun at-bim:align-limit (feats n / out idx triples sorted f)
  "只保留权重最高的 n 个特征，限制投票配对数量（结构线优先，噪声特征让位）。
排序时带序号，避免 vl-sort 把同权重的特征当重复项去掉。"
  "list"
  "示例: (at-bim:align-limit feats 80)"
  (setq idx 0
        triples nil)
  (foreach f feats
    (setq triples (cons (list (car f) (cdr f) idx) triples)
          idx (1+ idx)))
  (setq sorted (vl-sort triples
                        (function (lambda (a b)
                                    (or (> (cadr a) (cadr b))
                                        (and (= (cadr a) (cadr b))
                                             (< (caddr a) (caddr b))))))))
  (setq out nil)
  (foreach f sorted
    (if (> n 0)
        (setq out (cons (cons (car f) (cadr f)) out)
              n (1- n))))
  (reverse out))

(defun at-bim:align-best (votes prefer / best)
  "选票数最高的箱；同票时取离旧对齐偏移 prefer 最近的，避免无谓跳动。"
  "cons"
  "示例: (at-bim:align-best '((1 . 2.0) (2 . 5.0)) 0.0)"
  (setq best nil)
  (foreach p votes
    (if (or (null best)
            (> (cdr p) (cdr best))
            (and (= (cdr p) (cdr best))
                 (< (abs (- (* (car p) *at-bim:align-bin*) prefer))
                    (abs (- (* (car best) *at-bim:align-bin*) prefer)))))
        (setq best p)))
  best)

(defun at-bim:align-top-bins (votes n prefer / out b)
  "按票数取前 n 个候选箱（同票按离 prefer 近的优先），返回 (箱号 . 票数) 表。"
  "list"
  "示例: (at-bim:align-top-bins '((1 . 2.0) (2 . 5.0)) 2 0.0)"
  (setq out nil)
  (while (and (> n 0) votes)
    (setq b (at-bim:align-best votes prefer))
    (setq out (cons b out)
          votes (vl-remove-if (function (lambda (p) (= (car p) (car b)))) votes)
          n (1- n)))
  (reverse out))

(defun at-bim:align-refine (ref mov center tol / sw s)
  "在粗箱 center 附近（±tol）对所有吻合特征差加权平均，得到亚 10mm 偏移。"
  "实数"
  "示例: (at-bim:align-refine ref mov 0.0 60.0)"
  (setq sw 0.0 s 0.0)
  (foreach a ref
    (foreach b mov
      (if (<= (abs (- (- (car a) (car b)) center)) tol)
          (progn
            (setq s (+ s (* (cdr a) (cdr b) (- (car a) (car b))))
                  sw (+ sw (* (cdr a) (cdr b))))))))
  (if (> sw 0.0) (/ s sw) center))

(defun at-bim:align-near (v feats tol / hit)
  "v 是否与 feats 中某个特征值相差不超过 tol。"
  "T / nil"
  "示例: (at-bim:align-near 100.0 '((100.0 . 1.0)) 60.0)"
  (setq hit nil)
  (foreach f feats
    (if (<= (abs (- v (car f))) tol) (setq hit T)))
  hit)

(defun at-bim:align-match-weight (ref mov off tol / m tw)
  "mov 平移到 off 后与 ref 吻合的特征权重 m 与总权重 tw，返回 (m tw)。"
  "list"
  "示例: (at-bim:align-match-weight ref mov 0.0 60.0)"
  (setq m 0.0 tw 0.0)
  (foreach f mov
    (setq tw (+ tw (cdr f)))
    (if (at-bim:align-near (+ (car f) off) ref tol) (setq m (+ m (cdr f)))))
  (list m tw))

(defun at-bim:align-dedupe (feats / out hit)
  "合并完全相同坐标的特征（权重相加），减少投票配对数量。"
  "list"
  "示例: (at-bim:align-dedupe '((0.0 . 1.0) (0.0 . 2.0)))"
  (setq out nil)
  (foreach f feats
    (setq hit (assoc (car f) out))
    (if hit
        (setq out (subst (cons (car hit) (+ (cdr hit) (cdr f))) hit out))
        (setq out (cons f out))))
  out)

(defun at-bim:align-axis (ref mov prefer / votes cands b off mw ratio score best)
  "单轴栅格对齐：返回 (偏移 吻合率 综合分)；偏移加给 mov 后与 ref 对齐。
票数、吻合特征权重或吻合率不足时返回 nil（调用方退回旧对齐）。
综合票数与吻合率评分，避免少量特征时交叉配对造成的同票误判。"
  "list 或 nil"
  "示例: (at-bim:align-axis ref mov 0.0)"
  (setq ref (at-bim:align-limit (at-bim:align-dedupe ref) *at-bim:align-max-feats*)
        mov (at-bim:align-limit (at-bim:align-dedupe mov) *at-bim:align-max-feats*)
        votes (at-bim:align-votes ref mov))
  (if (null votes)
      nil
      (progn
        (setq cands (at-bim:align-top-bins votes 4 prefer)
              best nil)
        (foreach b cands
          (setq off (at-bim:align-refine ref mov (* (car b) *at-bim:align-bin*)
                                         *at-bim:align-tol*)
                mw (at-bim:align-match-weight ref mov off *at-bim:align-tol*)
                ratio (if (> (cadr mw) 0.0) (/ (car mw) (cadr mw)) 0.0)
                score (* (cdr b) ratio))
          (if (and (>= (cdr b) *at-bim:align-min-votes*)
                   (>= (car mw) *at-bim:align-min-weight*)
                   (>= ratio *at-bim:align-min-ratio*)
                   (or (null best)
                       (> score (caddr best))
                       (and (= score (caddr best))
                            (< (abs (- off prefer)) (abs (- (car best) prefer))))))
              (setq best (list off ratio score))))
        best)))

(defun at-bim:align-add-feature (feats v w)
  "向特征表加一项 (值 . 权重)；非数值忽略。"
  "list"
  "示例: (at-bim:align-add-feature nil 1000.0 3.0)"
  (if (numberp v) (cons (cons (float v) (float w)) feats) feats))

(defun at-bim:align-add-seg (fx fy a b w / dx dy len fac)
  "把线段 a→b 的轴线方向加入特征：水平线进 Y、竖直线进 X，斜线取两端点。
w 为轴线基础权重；长墙/主梁按长度放大（1～3 倍），端点权重固定 1。返回 (fx fy)。"
  "list"
  "示例: (at-bim:align-add-seg nil nil '(0 0) '(6000 0) 2.0)"
  (setq dx (abs (- (car b) (car a)))
        dy (abs (- (cadr b) (cadr a)))
        len (sqrt (+ (* dx dx) (* dy dy)))
        fac (min 3.0 (max 1.0 (/ len 3000.0))))
  (setq w (* w fac))
  (cond
    ((<= dy 1.0)
     (setq fx (at-bim:align-add-feature fx (car a) 1.0)
           fx (at-bim:align-add-feature fx (car b) 1.0)
           fy (at-bim:align-add-feature fy (cadr a) w)))
    ((<= dx 1.0)
     (setq fy (at-bim:align-add-feature fy (cadr a) 1.0)
           fy (at-bim:align-add-feature fy (cadr b) 1.0)
           fx (at-bim:align-add-feature fx (car a) w)))
    (T
     (setq fx (at-bim:align-add-feature fx (car a) 1.0)
           fx (at-bim:align-add-feature fx (car b) 1.0)
           fy (at-bim:align-add-feature fy (cadr a) 1.0)
           fy (at-bim:align-add-feature fy (cadr b) 1.0))))
  (list fx fy))

(defun at-bim:align-point-center (pts / first xmin ymin xmax ymax p)
  "点表包围盒中心；空表返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:align-point-center '((0 0) (1000 0) (1000 1000)))"
  (setq first T)
  (foreach p pts
    (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
        (if first
            (setq xmin (car p) xmax (car p) ymin (cadr p) ymax (cadr p) first nil)
            (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                  ymin (min ymin (cadr p)) ymax (max ymax (cadr p))))))
  (if first nil (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0))))

(defun at-bim:align-features (els / fx fy ncol d cls params pts i n r op)
  "从构件提取栅格对齐特征：柱心权重 3，墙/梁轴线 2，楼梯/洞口/端点 1。
返回 ((\"X\" . feats) (\"Y\" . feats) (\"COLUMNS\" . n))。"
  "alist"
  "示例: (at-bim:align-features (at-bim:level-elems \"L1\"))"
  (setq fx nil fy nil ncol 0)
  (foreach e els
    (setq d (at-bim:get-data e)
          cls (cdr (assoc "CLASS" d))
          params (cdr (assoc "PARAMS" d)))
    (cond
      ((equal cls "COLUMN")
       (setq pts (cdr (assoc "PTS" params)))
       (if pts
           (progn
             (setq r (at-bim:align-point-center pts))
             (if r
                 (setq fx (at-bim:align-add-feature fx (car r) 3.0)
                       fy (at-bim:align-add-feature fy (cadr r) 3.0)
                       ncol (1+ ncol))))))
      ((equal cls "WALL")
       (setq pts (cdr (assoc "PTS" params)))
       (if (and pts (>= (length pts) 2))
           (progn
             (setq i 0
                   n (length pts))
             (while (< i (1- n))
               (setq r (at-bim:align-add-seg fx fy (nth i pts) (nth (1+ i) pts) 2.0)
                     fx (car r) fy (cadr r) i (1+ i)))
             (if (and (cdr (assoc "CLOSED" params)) (> n 2))
                 (setq r (at-bim:align-add-seg fx fy (nth (1- n) pts) (car pts) 2.0)
                       fx (car r) fy (cadr r)))))
       (foreach op (cdr (assoc "OPENINGS" d))
         (setq r (cdr (assoc "PT" op)))
         (if r
             (setq fx (at-bim:align-add-feature fx (car r) 1.0)
                   fy (at-bim:align-add-feature fy (cadr r) 1.0)))))
      ((or (equal cls "BEAM") (equal cls "STAIR"))
       (if (and (cdr (assoc "P1" params)) (cdr (assoc "P2" params)))
           (setq r (at-bim:align-add-seg fx fy (cdr (assoc "P1" params))
                                          (cdr (assoc "P2" params))
                                          (if (equal cls "BEAM") 2.0 1.0))
                 fx (car r) fy (cadr r))))))
  (list (cons "X" fx) (cons "Y" fy) (cons "COLUMNS" ncol)))

(defun at-bim:align-pick-ref (rows / best bs score)
  "从 ((ID . feats) ...) 中选参考层：柱最多，其次特征总数最多；相同时取靠前的。"
  "cons"
  "示例: (at-bim:align-pick-ref rows)"
  (setq best nil)
  (foreach r rows
    (setq score (+ (* 1000 (cdr (assoc "COLUMNS" (cdr r))))
                   (length (cdr (assoc "X" (cdr r))))
                   (length (cdr (assoc "Y" (cdr r))))))
    (if (or (null best) (> score bs))
        (setq best r
              bs score)))
  best)

(defun at-bim:ai-level-align-grid (level / lv rows l feats ref refa ra r dx dy n by-lv e d id hit)
  "AI 入口：用结构栅格（柱心/墙轴线/门窗洞口）自动设置各楼层对齐点，返回处理层数。
level 非 nil 时只处理该层；参考层取柱最多的一层。
配合 at-bim:ai-level-align-apply 应用，或直接调用 at-bim:ai-level-align-fix。"
  "整数"
  "示例: (at-bim:ai-level-align-grid nil)"
  (setq lv (at-bim:level-raw)
        by-lv nil)
  ;; 一次遍历把构件按楼层分组，避免 sget + get-data 按层重复扫描
  (foreach e (at-bim:elems nil)
    (setq d (at-bim:get-data e)
          id (cdr (assoc "LEVEL" d)))
    (if id
        (progn
          (setq hit (assoc id by-lv))
          (if hit
              (setq by-lv (subst (cons id (cons e (cdr hit))) hit by-lv))
              (setq by-lv (cons (cons id (list e)) by-lv))))))
  (setq rows nil)
  (foreach l lv
    (setq feats (at-bim:align-features (cdr (assoc (cdr (assoc "ID" l)) by-lv))))
    (setq rows (append rows (list (cons (cdr (assoc "ID" l)) feats)))))
  (setq ref (at-bim:align-pick-ref rows))
  (if (or (null ref)
          (and (null (cdr (assoc "X" (cdr ref))))
               (null (cdr (assoc "Y" (cdr ref))))))
      (progn (princ "\nat-bim:ai-level-align-grid: 没有可对齐构件。") 0)
      (progn
        (setq refa (cdr ref)
              ra (at-bim:level-align-get (car ref))
              n 0)
        (if (null ra) (setq ra (list 0.0 0.0)))
        (foreach r rows
          (if (equal (car r) (car ref))
              (if (or (null level) (equal (car r) level))
                  (progn
                    (if (null (at-bim:level-align-get (car r)))
                        (at-bim:level-align-set (car r) ra))
                    (setq n (1+ n))))
              (if (and (or (null level) (equal (car r) level))
                       (or (cdr (assoc "X" (cdr r))) (cdr (assoc "Y" (cdr r)))))
                  (progn
                    (setq dx (at-bim:align-axis (cdr (assoc "X" refa))
                                                (cdr (assoc "X" (cdr r))) 0.0))
                    (setq dy (at-bim:align-axis (cdr (assoc "Y" refa))
                                                (cdr (assoc "Y" (cdr r))) 0.0))
                    (if (or dx dy)
                        (progn
                          (if (null dx)
                              (princ (strcat "\n  " (car r) " X 向栅格不足，只对齐 Y。")))
                          (if (null dy)
                              (princ (strcat "\n  " (car r) " Y 向栅格不足，只对齐 X。")))
                          (if (at-bim:level-align-set
                               (car r)
                               (list (- (car ra) (if dx (car dx) 0.0))
                                     (- (cadr ra) (if dy (car dy) 0.0))))
                              (setq n (1+ n))))
                        (princ (strcat "\n  " (car r)
                                       " 栅格吻合度不足，未设置对齐点。")))))))
        (princ (strcat "\n栅格对齐点：" (itoa n) " 层。"))
        n)))

(defun at-bim:ai-level-align-fix (level / n m)
  "AI 入口：栅格自动对齐并立即平移各层，返回移动的构件数。"
  "整数"
  "示例: (at-bim:ai-level-align-fix nil)"
  (setq n (at-bim:ai-level-align-grid level))
  (if (> n 0)
      (progn
        (setq m (at-bim:ai-level-align-apply nil level))
        (princ (strcat "\n栅格对齐：设置 " (itoa n) " 层，移动 " (itoa m) " 个构件。"))
        m)
      (progn (princ "\nat-bim:ai-level-align-fix: 没有可对齐的楼层。") 0)))

(defun at-bim:ai-level-align-auto (level mode / lv classes els c n m)
  "AI 入口：自动设置楼层对齐点，返回设置数量。level 为 nil 时处理所有楼层。
mode: GRID（默认，结构栅格投票）/ COLUMNS / WALLS / SPACES / ALL（旧包围盒中心）。"
  "整数"
  "示例: (at-bim:ai-level-align-auto nil \"GRID\")"
  (setq m (strcase (if mode mode "GRID")))
  (if (equal m "GRID")
      (at-bim:ai-level-align-grid level)
      (progn
        (setq classes (cond ((equal m "WALLS") '("WALL"))
                            ((equal m "SPACES") '("SPACE"))
                            ((equal m "ALL") '("WALL" "COLUMN" "SPACE"))
                            (T '("COLUMN"))))
        (setq lv (at-bim:level-raw)
              n 0)
        (foreach l lv
          (if (or (null level) (equal (cdr (assoc "ID" l)) level))
              (progn
                (setq els (at-bim:align-filter (at-bim:level-elems (cdr (assoc "ID" l)))
                                               classes))
                (setq c (at-bim:align-bbox-center els))
                (if c
                    (progn
                      (at-bim:level-align-set (cdr (assoc "ID" l)) c)
                      (setq n (1+ n)))))))
        (princ (strcat "\n自动对齐点：" (itoa n) " 层。"))
        n)))

(defun at-bim:level-align-auto-ui (/ level mode)
  "交互：选择楼层与对齐模式，自动设置对齐点。"
  "整数"
  "示例: (at-bim:level-align-auto-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq level (getstring "\n楼层 ID（回车=全部）:"))
  (if (= level "") (setq level nil))
  (setq mode (getstring "\n对齐模式 [GRID/COLUMNS/WALLS/SPACES/ALL] <GRID>:"))
  (if (= mode "") (setq mode "GRID"))
  (at-bim:ai-level-align-auto level mode))

(defun at-bim:pt-shift-xy (p dx dy)
  "二维/三维点平移 X/Y。"
  "点表"
  "示例: (at-bim:pt-shift-xy '(0 0 3000) 100.0 200.0)"
  (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
      (if (and (numberp (caddr p)))
          (list (+ (car p) dx) (+ (cadr p) dy) (caddr p))
          (list (+ (car p) dx) (+ (cadr p) dy)))
      p))

(defun at-bim:shift-xy-param (key val dx dy)
  "按参数名平移 X/Y：PTS/P1/P2/PT。"
  "值"
  "示例: (at-bim:shift-xy-param \"PT\" '(0 0) 100.0 200.0)"
  (cond ((equal key "PTS") (if (listp val) (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy))) val) val))
        ((or (equal key "P1") (equal key "P2") (equal key "PT"))
         (at-bim:pt-shift-xy val dx dy))
        (T val)))

(defun at-bim:shift-xy-data (data dx dy / params ops out)
  "平移构件 LData 中的平面坐标：PARAMS、OUTLINE/INNER、OPENINGS.PT。"
  "alist"
  "示例: (at-bim:shift-xy-data data 100.0 200.0)"
  (setq params (cdr (assoc "PARAMS" data)))
  (if params
      (setq params (mapcar (function (lambda (kv)
                                       (cons (car kv)
                                             (at-bim:shift-xy-param (car kv) (cdr kv) dx dy))))
                           params)))
  (setq out (vl-remove-if (function (lambda (p) (member (car p) '("PARAMS" "OUTLINE" "INNER" "OPENINGS")))) data))
  (setq out (cons (cons "PARAMS" params) out))
  (if (cdr (assoc "OUTLINE" data))
      (setq out (cons (cons "OUTLINE" (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy)))
                                              (cdr (assoc "OUTLINE" data))))
                      out)))
  (if (cdr (assoc "INNER" data))
      (setq out (cons (cons "INNER" (mapcar (function (lambda (p) (at-bim:pt-shift-xy p dx dy)))
                                            (cdr (assoc "INNER" data))))
                      out)))
  (if (cdr (assoc "OPENINGS" data))
      (progn
        (setq ops nil)
        (foreach op (cdr (assoc "OPENINGS" data))
          (setq ops (cons (mapcar (function (lambda (p)
                                              (if (equal (car p) "PT")
                                                  (cons "PT" (at-bim:pt-shift-xy (cdr p) dx dy))
                                                  p)))
                                  op)
                          ops)))
        (setq out (cons (cons "OPENINGS" (reverse ops)) out))))
  out)

(defun at-bim:shift-xy-ent (e dx dy / obj d r)
  "把实体和它的 LData 一起平移 X/Y；实体移动失败时不动 LData，返回 nil。"
  "T / nil"
  "示例: (at-bim:shift-xy-ent (car (entsel)) 100.0 200.0)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (vl-catch-all-error-p obj)
      nil
      (progn
        (setq r (vl-catch-all-apply 'vla-Move
                                    (list obj (vlax-3d-point 0.0 0.0 0.0)
                                          (vlax-3d-point dx dy 0.0))))
        (if (vl-catch-all-error-p r)
            nil
            (progn
              (setq d (at-bim:get-data e))
              (if d (at-bim:set-data e (at-bim:shift-xy-data d dx dy)))
              T)))))

(defun at-bim:ai-level-align-apply (target level / lv l id a dx dy c n)
  "AI 入口：把楼层按各自 ALIGN 点平移到 target（默认 (0 0)），返回移动构件数。
level 非 nil 时只处理该层，nil 处理所有楼层。
先 at-bim:ai-level-align-auto 或 level-align-set 定义对齐点，再调用本函数。"
  "整数"
  "示例: (at-bim:ai-level-align-apply '(0.0 0.0) nil)"
  (if (null target) (setq target (list 0.0 0.0)))
  (setq lv (at-bim:level-raw)
        n 0)
  (foreach l lv
    (setq id (cdr (assoc "ID" l))
          a (cdr (assoc "ALIGN" l)))
    (if (and a (or (null level) (equal id level)))
        (progn
          (setq dx (- (car target) (car a))
                dy (- (cadr target) (cadr a)))
          (if (or (> (abs dx) 0.01) (> (abs dy) 0.01))
              (progn
                (foreach e (at-bim:level-elems id)
                  (if (at-bim:shift-xy-ent e dx dy) (setq n (1+ n))))
                (at-bim:level-align-set id target)))
          (if (and (= dx 0.0) (= dy 0.0))
              (at-bim:level-align-set id target)))))
  (princ (strcat "\n按对齐点平移 " (itoa n) " 个构件。"))
  n)

(defun at-bim:level-add (id name elev height / lv new old)
  "新增或覆盖楼层（按 ID），返回更新后的楼层表。"
  "alist 列表"
  "示例: (at-bim:level-add \"L2\" \"二层\" 3600.0 3000.0)"
  (at-bim:proj-init)
  (setq lv (at-bim:level-raw))
  (setq new (list (cons "ID" id) (cons "NAME" name)
                  (cons "ELEV" (float elev)) (cons "HEIGHT" (float height))))
  (setq old (at-bim:level-get id))
  (if (and old (cdr (assoc "ALIGN" old)))
      (setq new (cons (cons "ALIGN" (cdr (assoc "ALIGN" old))) new)))
  (setq lv (cons new
                 (vl-remove-if (function (lambda (l) (equal (cdr (assoc "ID" l)) id)))
                               lv)))
  (setq lv (vl-sort lv (function (lambda (a b)
                                   (< (cdr (assoc "ELEV" a)) (cdr (assoc "ELEV" b)))))))
  (at-bim:proj-set "LEVELS" lv)
  (princ (strcat "\n楼层 " id " " name " 标高 " (rtos elev 2 0) "。"))
  lv)

(defun at-bim:ai-level-list (/ lv r)
  "AI 入口：返回楼层表的一行式描述（ID/名称/标高/层高）。"
  "string"
  "示例: (at-bim:ai-level-list)"
  (setq lv (at-bim:level-raw))
  (if (null lv)
      "（无楼层）"
      (progn
        (setq r "")
        (foreach l lv
          (setq r (strcat r (if (= r "") "" " | ")
                          (cdr (assoc "ID" l)) "/"
                          (cdr (assoc "NAME" l)) "/"
                          (rtos (cdr (assoc "ELEV" l)) 2 0) "/"
                          (rtos (cdr (assoc "HEIGHT" l)) 2 0))))
        r)))

(defun at-bim:set-visible (en flag / d)
  "设置实体可见性（不依赖 ActiveX，直接改 60 组码）。"
  "T / nil"
  "示例: (at-bim:set-visible (car (entsel)) nil)"
  (setq d (entget en))
  (setq d (vl-remove-if (function (lambda (p) (= (car p) 60))) d))
  (if (not flag) (setq d (append d (list (cons 60 1)))))
  (entmod d))

(defun at-bim:ai-level-visibility (level / n data)
  "AI 入口：只显示指定楼层的构件，其余隐藏；level 为 nil 时全部显示。返回处理数量。"
  "整数"
  "示例: (at-bim:ai-level-visibility \"L2\")"
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" data)) level))
        (progn (at-bim:set-visible e T) (setq n (1+ n)))
        (at-bim:set-visible e nil)))
  (princ (strcat "\n显示 " (if level level "全部") "：" (itoa n) " 个构件。"))
  n)

;;; ---------------------------------------------------------------- 标准层复制

(defun at-bim:shift-pt (p dz)
  "三维点沿 Z 平移 dz；二维点原样返回。"
  "点表"
  "示例: (at-bim:shift-pt '(0 0 3000) 3600.0) => (0 0 6600.0)"
  (if (and (listp p) (= (length p) 3) (numberp (caddr p)))
      (list (car p) (cadr p) (+ (caddr p) dz))
      p))

(defun at-bim:shift-param (key val dz)
  "按参数名调整标高：Z 加 dz；PTS / P1 / P2 中的三维点加 dz。"
  "调整后的值"
  "示例: (at-bim:shift-param \"Z\" 0.0 3600.0) => 3600.0"
  (cond
    ((equal key "Z") (if (numberp val) (+ val dz) val))
    ((equal key "PTS")
     (if (listp val)
         (mapcar (function (lambda (p) (at-bim:shift-pt p dz))) val)
         val))
    ((or (equal key "P1") (equal key "P2")) (at-bim:shift-pt val dz))
    (T val)))

(defun at-bim:shift-data (d id to dz / params)
  "复制构件参数表：换 ID/楼层、清 GUID、按 dz 调整 Z 向数据。"
  "新的 alist"
  "示例: (at-bim:shift-data data \"W-L2-0007\" \"L2\" 3600.0)"
  (setq params (cdr (assoc "PARAMS" d)))
  (if params
      (setq params (mapcar (function (lambda (kv)
                                       (cons (car kv)
                                             (at-bim:shift-param (car kv) (cdr kv) dz))))
                           params)))
  (setq d (vl-remove-if (function (lambda (p)
                                    (member (car p) '("PARAMS" "ID" "LEVEL" "GUID"))))
                        d))
  (cons (cons "PARAMS" params)
        (cons (cons "ID" id)
              (cons (cons "LEVEL" to) d))))

(defun at-bim:copy-ent (e dz / obj cp)
  "复制实体并沿 Z 平移 dz，返回新 ename；失败 nil。"
  "ename 或 nil"
  "示例: (at-bim:copy-ent (car (entsel)) 3600.0)"
  (setq cp nil)
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (not (vl-catch-all-error-p obj))
      (progn
        (setq cp (vl-catch-all-apply 'vla-Copy (list obj)))
        (if (not (vl-catch-all-error-p cp))
            (progn
              (vl-catch-all-apply 'vla-Move
                                  (list cp (vlax-3d-point 0.0 0.0 0.0)
                                        (vlax-3d-point 0.0 0.0 dz)))
              (setq cp (vlax-vla-object->ename cp)))
            (setq cp nil))))
  (if (null cp)
      (progn
        (command "_.copy" e "" (list 0.0 0.0 0.0) (list 0.0 0.0 dz))
        (setq cp (entlast))
        (if (equal cp e) (setq cp nil))))
  cp)

(defun at-bim:ai-level-copy (from to dz / out n e d cls id en)
  "AI 入口：把 from 楼层全部构件复制到 to 楼层，并沿 Z 平移 dz。
洞口随墙参数一起复制；新构件重新编号、清空 GUID。
返回新 ename 表；参数不合法返回 nil。"
  "ename 列表或 nil"
  "示例: (at-bim:ai-level-copy \"L1\" \"L2\" 3600.0)"
  (cond
    ((or (null from) (null to) (null dz)) (princ "\nat-bim:ai-level-copy: 楼层或标高差为空。") nil)
    ((equal from to) (princ "\nat-bim:ai-level-copy: 源楼层与目标楼层相同。") nil)
    ((zerop dz) (princ "\nat-bim:ai-level-copy: 标高差为 0。") nil)
    (T
     (setq out nil n 0)
     (foreach e (at-bim:elems nil)
       (setq d (at-bim:get-data e))
       (if (equal (cdr (assoc "LEVEL" d)) from)
           (progn
             (setq cls (cdr (assoc "CLASS" d)))
             (setq en (if cls (at-bim:copy-ent e dz)))
             (if en
                 (progn
                   (setq id (at-bim:new-id cls to))
                   (at-bim:tag en id (at-bim:class-code cls))
                   (at-bim:set-data en (at-bim:shift-data d id to dz))
                   (setq out (cons en out) n (1+ n)))))))
     (princ (strcat "\nat-bim:ai-level-copy: " from " → " to " 复制 " (itoa n) " 个构件。"))
     (reverse out))))

(defun at-bim:level-copy-ui ( / from to dz)
  "交互：把某一层的全部构件复制到另一层并抬高。"
  "ename 列表或 nil"
  "示例: (at-bim:level-copy-ui)"
  (at-bim:proj-init)
  (princ (strcat "\n现有楼层：" (at-bim:ai-level-list)))
  (setq from (getstring "\n源楼层 ID: "))
  (setq to (getstring "\n目标楼层 ID: "))
  (setq dz (getreal "\n标高差（mm）: "))
  (at-bim:guard 'at-bim:ai-level-copy (list from to dz)))

(princ)
