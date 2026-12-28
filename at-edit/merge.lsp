;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-edit/merge.lsp — 合并重线 / 合并图层字样线型
;; 复现 iMini: mini_line_union（合并重线）、mini_multimerge（合并图层/字样/线型）
;; AI 入口：at-edit:ai-line-union / at-edit:ai-multimerge
;; 交互命令：at-edit:line-union / at-edit:multimerge / C:LINEUNION / C:MULTIMERGE
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:getdxf) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))
(vl-load-com)

(@:add-menus
 '(("编辑扩展7"
    ("合并重线" "(at-edit:line-union)")
    ("合并图层字样线型" "(at-edit:multimerge)"))))

;; ============ 合并重线（mini_line_union）============

(defun at-edit:lu-policy (policy / s)
  "内部：归一化合并属性策略字符串。"
  "same / first / longest"
  "(at-edit:lu-policy \"longest\")"
  (if (null policy)
      "same"
      (progn
        (setq s (if (eq 'str (type policy))
                    policy
                    (vl-princ-to-string policy)))
        (setq s (strcase (vl-string-trim " \t" s)))
        (cond ((= s "FIRST") "first")
              ((= s "LONGEST") "longest")
              (t "same")))))

(defun at-edit:lu-unit (p1 p2 / dx dy d)
  "内部：二维单位向量 (dx dy)，退化返回 nil。"
  "list 或 nil"
  "(at-edit:lu-unit '(0 0) '(10 0))"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        d (sqrt (+ (* dx dx) (* dy dy))))
  (if (> d 1e-12)
      (list (/ dx d) (/ dy d))
      nil))

(defun at-edit:lu-perp (pt a0 d)
  "内部：点到过 a0、方向 d（单位向量）直线的垂直距离。"
  "实数"
  "(at-edit:lu-perp '(0 5) '(0 0) '(1 0))"
  (abs (- (* (- (car pt) (car a0)) (cadr d))
          (* (- (cadr pt) (cadr a0)) (car d)))))

(defun at-edit:lu-proj (a0 d pt)
  "内部：点 pt 在过 a0、方向 d（单位向量）直线上的投影参数。"
  "实数"
  "(at-edit:lu-proj '(0 0) '(1 0) '(3 4))"
  (+ (* (- (car pt) (car a0)) (car d))
     (* (- (cadr pt) (cadr a0)) (cadr d))))

(defun at-edit:lu-same-line-p (a1 b1 a2 b2 tol / d1 d2 cr)
  "内部：两线段是否共线（平行且两端点到直线距离在 tol 内）。"
  "T 或 nil"
  "(at-edit:lu-same-line-p '(0 0) '(1 0) '(2 0) '(3 0) 0.001)"
  (setq d1 (at-edit:lu-unit a1 b1))
  (if d1
      (progn
        (setq d2 (at-edit:lu-unit a2 b2))
        (if d2
            (progn
              (setq cr (- (* (car d1) (cadr d2))
                          (* (cadr d1) (car d2))))
              (if (and (< (abs cr) 1e-6)
                       (<= (at-edit:lu-perp a2 a1 d1) tol)
                       (<= (at-edit:lu-perp b2 a1 d1) tol))
                  T
                  nil))
            nil))
      nil))

(defun at-edit:lu-line-dxf (src p1 p2 / d)
  "内部：按源 LINE 的属性构造新 LINE 的 DXF 列表。"
  "DXF 列表"
  "(at-edit:lu-line-dxf (entlast) '(0 0 0) '(1 0 0))"
  (setq d (entget src))
  (vl-remove nil
    (list '(0 . "LINE")
          '(100 . "AcDbEntity")
          (assoc 8 d) (assoc 6 d) (assoc 62 d)
          (assoc 48 d) (assoc 49 d) (assoc 370 d)
          (assoc 420 d) (assoc 430 d) (assoc 440 d)
          '(100 . "AcDbLine")
          (cons 10 p1) (cons 11 p2))))

(defun at-edit:lu-cluster (lines tol / groups found newg g)
  "内部：把同属性线段按所在的无限直线分组。"
  "分组表，每组 (代表p1 代表p2 ((p1 p2 en idx) ...))"
  "(at-edit:lu-cluster nil 0.001)"
  (setq groups nil)
  (foreach ln lines
    (setq found nil newg nil)
    (foreach g groups
      (if (and (not found)
               (at-edit:lu-same-line-p
                (car g) (cadr g) (car ln) (cadr ln) tol))
          (progn
            (setq newg (cons (list (car g) (cadr g)
                                   (append (caddr g) (list ln)))
                             newg)
                  found T))
          (setq newg (cons g newg))))
    (if found
        (setq groups (reverse newg))
        (setq groups (cons (list (car ln) (cadr ln) (list ln)) groups))))
  groups)

(defun at-edit:lu-merge-lines (lines tol policy
                               / groups nmerged ndeleted g a0 d ivs i p1 p2
                                 t1 t2 tmp ivs-sorted start end
                                 merged m cover n len src best
                                 bestlen idx z p1n p2n ne)
  "内部：合并一组同属性 LINE 的重叠/相接共线线段，返回 (合并数 删除数)。"
  "list (合并数 删除数)"
  "(at-edit:lu-merge-lines nil 0.001 \"same\")"
  (setq nmerged 0 ndeleted 0
        groups (at-edit:lu-cluster lines tol))
  (foreach g groups
    (setq a0 (car (car (caddr g)))
          d (at-edit:lu-unit (car (car (caddr g))) (cadr (car (caddr g)))))
    (if d
        (progn
          (setq ivs nil i 0)
          (foreach ln (caddr g)
            (setq p1 (car ln) p2 (cadr ln)
                  t1 (at-edit:lu-proj a0 d p1)
                  t2 (at-edit:lu-proj a0 d p2))
            (if (> t1 t2)
                (setq tmp t1 t1 t2 t2 tmp))
            (setq ivs (cons (list t1 t2 (caddr ln) p1 p2 (nth 3 ln)) ivs)
                  i (1+ i)))
          (setq ivs-sorted
                (vl-sort ivs '(lambda (x y) (< (car x) (car y)))))
          (if ivs-sorted
              (progn
                (setq start (car (car ivs-sorted))
                      end (cadr (car ivs-sorted))
                      merged nil)
                (foreach iv (cdr ivs-sorted)
                  (if (<= (car iv) (+ end tol))
                      (if (> (cadr iv) end) (setq end (cadr iv)))
                      (progn
                        (setq merged (cons (list start end) merged)
                              start (car iv)
                              end (cadr iv)))))
                (setq merged (reverse (cons (list start end) merged)))
                (foreach m merged
                  (setq cover nil)
                  (foreach iv ivs-sorted
                    (if (and (>= (car iv) (- (car m) tol))
                             (<= (cadr iv) (+ (cadr m) tol)))
                        (setq cover (cons iv cover))))
                  (setq cover (reverse cover)
                        n (length cover))
                  (cond
                    ((or (null cover) (zerop n)) nil)
                    ((and (= n 1)
                          (<= (abs (- (car (car cover)) (car m))) tol)
                          (<= (abs (- (cadr (car cover)) (cadr m))) tol))
                     nil)
                    (t
                     (setq src nil best nil bestlen 0.0 idx nil)
                     (if (= policy "longest")
                         (foreach iv cover
                           (setq len (- (cadr iv) (car iv)))
                           (if (or (null src) (> len bestlen))
                               (setq src (caddr iv) bestlen len)))
                         (progn
                           (setq best 999999999)
                           (foreach iv cover
                             (if (or (null idx) (< (nth 5 iv) idx))
                                 (setq idx (nth 5 iv) src (caddr iv))))))
                     (if (and src (entget src))
                         (progn
                           (setq z (if (numberp (caddr a0)) (caddr a0) 0.0)
                                 p1n (list (+ (car a0) (* (car m) (car d)))
                                           (+ (cadr a0) (* (car m) (cadr d)))
                                           z)
                                 p2n (list (+ (car a0) (* (cadr m) (car d)))
                                           (+ (cadr a0) (* (cadr m) (cadr d)))
                                           z)
                                 ne (entmakex (at-edit:lu-line-dxf src p1n p2n)))
                           (if ne
                               (progn
                                 (foreach iv cover
                                   (if (and (caddr iv) (entget (caddr iv)))
                                       (entdel (caddr iv))))
                                 (setq nmerged (1+ nmerged)
                                       ndeleted (+ ndeleted n))))))))))))
    ) ; end if d
  )
  (list nmerged ndeleted))

(defun at-edit:lu-remove-nth (lst idx / i res)
  "内部：删除列表第 idx 个元素。"
  "list"
  "(at-edit:lu-remove-nth '(1 2 3) 1)"
  (setq i 0 res nil)
  (foreach x lst
    (if (/= i idx) (setq res (cons x res)))
    (setq i (1+ i)))
  (reverse res))

(defun at-edit:lu-collinear-p (p1 p2 p3 tol / d dot)
  "内部：p2 在线段 p1-p3 上且三点共线（p2 位于两者之间）。"
  "T 或 nil"
  "(at-edit:lu-collinear-p '(0 0) '(5 0) '(10 0) 0.001)"
  (setq d (at-edit:lu-unit p1 p3))
  (if d
      (progn
        (setq dot (+ (* (- (car p2) (car p1)) (- (car p3) (car p2)))
                     (* (- (cadr p2) (cadr p1)) (- (cadr p3) (cadr p2)))))
        (if (and (<= (at-edit:lu-perp p2 p1 d) tol)
                 (>= dot (- tol)))
            T
            nil))
      nil))

(defun at-edit:lu-clean-pl (ent tol / data pts bulges w1s w2s gw closed
                                layer color n changed i limit prev cur nxt
                                bprev bcur minn z d ne removed vary w)
  "内部：删除 LWPOLYLINE/POLYLINE 上的冗余共线顶点；返回 (删除顶点数 . 新图元)。"
  "(删除数 . 新图元) 或 nil"
  "(at-edit:lu-clean-pl (car (entsel)) 0.001)"
  (setq data (at-edit:pline-data ent))
  (if (null data)
      nil
      (progn
        (setq pts (car data)
              bulges (cadr data)
              w1s (nth 2 data)
              w2s (nth 3 data)
              gw (nth 4 data)
              closed (nth 5 data)
              layer (nth 6 data)
              color (nth 7 data)
              n (length pts)
              removed 0
              changed T
              minn (if closed 3 2)
              vary nil)
        ;; 变宽多段线若宽度表与顶点数不一致或逐段变宽则跳过，避免丢宽度
        (if w1s
            (foreach w w1s
              (if (> (abs (- w (car w1s))) 1e-9) (setq vary T))))
        (if w2s
            (foreach w w2s
              (if (> (abs (- w (car w2s))) 1e-9) (setq vary T))))
        (if (or vary
                (and w1s (/= (length w1s) n))
                (and w2s (/= (length w2s) n)))
            nil
            (progn
              (while (and changed (>= (length pts) minn)
                          (or (> (length pts) minn) changed))
                (setq changed nil
                      i (if closed 0 1)
                      limit (if closed (length pts) (1- (length pts))))
                (while (and (not changed) (< i limit))
                  (setq n (length pts)
                        prev (nth (rem (+ i (1- n)) n) pts)
                        cur (nth i pts)
                        nxt (nth (if closed (rem (1+ i) n) (1+ i)) pts)
                        bprev (nth (rem (+ i (1- n)) n) bulges)
                        bcur (nth i bulges))
                  (if (and (numberp bprev) (numberp bcur)
                           (< (abs (float bprev)) 1e-9)
                           (< (abs (float bcur)) 1e-9)
                           (at-edit:lu-collinear-p prev cur nxt tol)
                           (> (length pts) minn))
                      (progn
                        (setq pts (at-edit:lu-remove-nth pts i)
                              bulges (at-edit:lu-remove-nth bulges i)
                              w1s (if w1s (at-edit:lu-remove-nth w1s i) nil)
                              w2s (if w2s (at-edit:lu-remove-nth w2s i) nil)
                              removed (1+ removed)
                              changed T))
                      (setq i (1+ i)))))
              (if (zerop removed)
                  (list 0 ent)
                  (progn
                    (setq d (entget ent)
                          z (if (numberp (cdr (assoc 38 d)))
                                (float (cdr (assoc 38 d)))
                                0.0)
                          ne (at-edit:make-pl pts bulges w1s w2s gw closed
                                              layer color z))
                    (if ne
                        (progn
                          (foreach code '(6 48 370 420 430 440)
                            (if (cdr (assoc code d))
                                (entity:putdxf ne code (cdr (assoc code d)))))
                          (entdel ent)
                          (list removed ne))
                        nil))))))))

(defun at-edit:ai-line-union (ents tol policy
                              / lst ss e ty d p1 p2 key keys lines idx
                                nmerged ndeleted nverts npolys r)
  "AI 入口：合并重线（mini_line_union）。
   合并共线且重叠/相接的 LINE，并清理 LWPOLYLINE/POLYLINE 上冗余共线顶点。
   ents: 选择集 / 图元名 / 图元列表，nil=全图；tol: 容差（nil 用 0.001）；
   policy: 属性差异保留策略：
     nil/\"same\"=仅合并同层同色同线型（默认）；
     \"first\"=忽略属性差异合并，保留合并组最左（首条）线段的属性；
     \"longest\"=忽略属性差异合并，保留合并组最长线段的属性。
   返回 alist：((\"merged\" . 合并组数) (\"verts\" . 删除顶点数)
   (\"polylines\" . 修改多段线数) (\"deleted\" . 删除原图元数))；无图元返回 nil。
   示例: (at-edit:ai-line-union nil 0.001 \"longest\")"
  "alist 或 nil"
  "(at-edit:ai-line-union (ssget) 0.001 \"same\")"
  (if (or (null tol) (< tol 0.0))
      (setq tol 0.001))
  (setq policy (at-edit:lu-policy policy))
  (if (null ents)
      (setq ss (ssget "_X"))
      (setq ss ents))
  (if (and ss (eq (type ss) 'pickset))
      (setq lst (pickset:to-list ss))
      (setq lst (at-edit:norm-ents ss)))
  (if (null lst)
      (progn
        (princ "\nat-edit:ai-line-union: 没有有效图元。")
        nil)
      (progn
        (setq key nil keys nil lines nil idx 0
              nmerged 0 ndeleted 0 nverts 0 npolys 0)
        (foreach e lst
          (setq ty (at-edit:ent-type e)
                d (if (and ty (member ty '("LINE" "LWPOLYLINE" "POLYLINE")))
                      (entget e)
                      nil))
          (cond
            ((equal ty "LINE")
             (setq p1 (cdr (assoc 10 d))
                   p2 (cdr (assoc 11 d)))
             (if (and p1 p2 (> (distance p1 p2) 1e-12))
                 (progn
                   (if (= policy "same")
                       (setq key (list
                                  (strcase (if (cdr (assoc 8 d))
                                               (cdr (assoc 8 d))
                                               "0"))
                                  (cdr (assoc 62 d))
                                  (strcase (if (cdr (assoc 6 d))
                                               (cdr (assoc 6 d))
                                               ""))))
                       (setq key '("__ALL__")))
                   (if (not (member key keys))
                       (setq keys (cons key keys)))
                   (setq lines (cons (list key p1 p2 e idx) lines))))
             (setq idx (1+ idx)))
            ((and d (member ty '("LWPOLYLINE" "POLYLINE")))
             (if (and (= ty "POLYLINE")
                      (cdr (assoc 70 d))
                      (= 8 (logand 8 (cdr (assoc 70 d)))))
                 nil
                 (progn
                   (setq r (at-edit:lu-clean-pl e tol))
                   (if (and r (> (car r) 0))
                       (setq nverts (+ nverts (car r))
                             npolys (1+ npolys))))))
            (t nil)))
        (foreach key keys
          (setq r nil)
          (foreach ln lines
            (if (equal (car ln) key)
                (setq r (append r (list (list (cadr ln) (caddr ln)
                                              (cadddr ln) (nth 4 ln)))))))
          (if r
              (progn
                (setq r (at-edit:lu-merge-lines r tol policy))
                (setq nmerged (+ nmerged (car r))
                      ndeleted (+ ndeleted (cadr r))))))
        (setq r (list (cons "merged" nmerged)
                      (cons "verts" nverts)
                      (cons "polylines" npolys)
                      (cons "deleted" ndeleted)))
        (princ (strcat "\n合并重线完成：合并 " (itoa nmerged)
                       " 组，清理 " (itoa nverts) " 个冗余顶点。"))
        r)))

(defun at-edit:line-union (/ sel pol res)
  "交互入口：合并重线（选线段/多段线后选择属性差异合并策略）。"
  "alist 或 nil"
  "(at-edit:line-union)"
  (at-edit:ensure-libs)
  (prompt "\n选择要合并的线段/多段线（回车=全图并忽略属性差异）：")
  (setq sel (ssget))
  (if (null sel)
      (setq pol "first")
      (progn
        (initget "Same First Longest")
        (setq pol (getkword
                   "\n不同属性线段 [仅同属性(S)/保留首条(F)/保留最长(L)] <仅同属性>: "))
        (setq pol (cond ((null pol) "same")
                        ((= (strcase pol) "F") "first")
                        ((= (strcase pol) "L") "longest")
                        (t "same")))))
  (command "_.UNDO" "Begin")
  (setq res (at-edit:ai-line-union sel nil pol))
  (command "_.UNDO" "End")
  res)

(defun c:lineunion ()
  "命令入口：合并重线。"
  nil
  "(c:lineunion)"
  (at-edit:line-union)
  (princ))

;; ============ 合并图层 / 字样 / 线型（mini_multimerge）============

(defun at-edit:mm-kind (kind / s)
  "内部：归一化合并类型字符串为 LAYER/LTYPE/STYLE/ALL。"
  "字符串或 nil"
  "(at-edit:mm-kind \"layer\")"
  (if kind
      (progn
        (setq s (if (eq 'str (type kind))
                    kind
                    (vl-princ-to-string kind)))
        (setq s (strcase (vl-string-trim " \t" s)))
        (cond ((member s '("LAYER" "LAYERS" "图层")) "LAYER")
              ((member s '("LTYPE" "LINETYPE" "LINETYPES" "线型")) "LTYPE")
              ((member s '("STYLE" "TEXTSTYLE" "TEXTSTYLES" "字样" "文字样式"))
               "STYLE")
              ((member s '("ALL" "全部" "所有")) "ALL")
              (t nil)))
      nil))

(defun at-edit:mm-name-str (x / s)
  "内部：表项名转字符串并去空白。"
  "字符串或 nil"
  "(at-edit:mm-name-str \"WALL\")"
  (cond
    ((eq 'str (type x))
     (setq s (vl-string-trim " \t" x))
     (if (= s "") nil s))
    ((eq 'sym (type x)) (symbol-name x))
    (t nil)))

(defun at-edit:mm-norm-pairs (pairs / res p a b sa sb)
  "内部：归一化合并对为 ((源 . 目标) ...)。"
  "list"
  "(at-edit:mm-norm-pairs '((\"A\" . \"B\")))"
  (if (listp pairs)
      (progn
        (setq res nil)
        (foreach p pairs
          (cond
            ((and (consp p) (not (listp (cdr p))))
             (setq a (car p) b (cdr p)))
            ((listp p) (setq a (car p) b (cadr p)))
            (t (setq a nil b nil)))
          (setq sa (at-edit:mm-name-str a)
                sb (at-edit:mm-name-str b))
          (if (and sa sb (/= (strcase sa) (strcase sb)))
              (setq res (cons (cons sa sb) res))))
        (reverse res))
      nil))

(defun at-edit:mm-auto-cand-p (kind name / up)
  "内部：自动合并候选过滤（保护 0/Defpoints/Continuous/ByLayer 等）。"
  "T 或 nil"
  "(at-edit:mm-auto-cand-p \"LAYER\" \"0\")"
  (setq up (strcase name))
  (cond
    ((= kind "LAYER") (not (member up '("0" "DEFPOINTS"))))
    ((= kind "LTYPE")
     (not (member up '("BYLAYER" "BYBLOCK" "CONTINUOUS"))))
    ((= kind "STYLE") T)
    (t nil)))

(defun at-edit:mm-sig (kind d)
  "内部：表记录同属性签名，用于自动合并同属性定义。"
  "list"
  "(at-edit:mm-sig \"LAYER\" (entget (tblobjname \"LAYER\" \"0\")))"
  (cond
    ((= kind "LAYER")
     (list (cdr (assoc 62 d))
           (strcase (if (cdr (assoc 6 d)) (cdr (assoc 6 d)) ""))
           (cdr (assoc 370 d))))
    ((= kind "LTYPE")
     (vl-remove-if-not
      '(lambda (x) (member (car x) '(70 40 49 73 74 75 9 46 50 44 45)))
      d))
    ((= kind "STYLE")
     (list (cdr (assoc 3 d)) (cdr (assoc 4 d))
           (cdr (assoc 40 d)) (cdr (assoc 41 d))
           (cdr (assoc 50 d)) (cdr (assoc 71 d))))
    (t nil)))

(defun at-edit:mm-auto-pairs (kind / blk name d sig seen target pairs)
  "内部：扫描符号表，把同属性定义配到首个同签名表项。"
  "((源 . 目标) ...)"
  "(at-edit:mm-auto-pairs \"LAYER\")"
  (setq seen nil pairs nil)
  (setq blk (tblnext kind T))
  (while blk
    (setq name (cdr (assoc 2 blk))
          d (entget (tblobjname kind name)))
    (if (and name d (at-edit:mm-auto-cand-p kind name))
        (progn
          (setq sig (at-edit:mm-sig kind d)
                target nil)
          (foreach s seen
            (if (and (null target) (equal (car s) sig))
                (setq target (cdr s))))
          (if target
              (setq pairs (cons (cons name target) pairs))
              (setq seen (cons (cons sig name) seen)))))
    (setq blk (tblnext kind)))
  (reverse pairs))

(defun at-edit:mm-setdxf (en code val / d old nd found)
  "内部：设置图元 DXF 组码并 entmod，成功返回 T。"
  "T 或 nil"
  "(at-edit:mm-setdxf (entlast) 8 \"0\")"
  (setq d (entget en))
  (if d
      (progn
        (setq old (assoc code d))
        (if (and old (equal (cdr old) val))
            nil
            (progn
              (setq found nil nd nil)
              (foreach x d
                (if (and (not found) (= (car x) code))
                    (setq nd (cons (cons code val) nd) found T)
                    (setq nd (cons x nd))))
              (setq nd (reverse nd))
              (if (not found)
                  (setq nd (append nd (list (cons code val)))))
              (if (entmod nd)
                  (progn
                    (vl-catch-all-apply 'entupd (list en))
                    T)
                  nil))))))

(defun at-edit:mm-all-ents (/ ss res blk name bd e)
  "内部：收集所有布局图元与块定义内图元（去重）。"
  "ename 列表"
  "(at-edit:mm-all-ents)"
  (setq res nil)
  (if (setq ss (ssget "_X"))
      (setq res (pickset:to-list ss)))
  (setq blk (tblnext "BLOCK" T))
  (while blk
    (setq name (cdr (assoc 2 blk))
          bd (tblobjname "BLOCK" name))
    (if (and bd
             (not (member (strcase name) '("*MODEL_SPACE" "*PAPER_SPACE"))))
        (progn
          (setq e (entnext bd))
          (while (and e
                      (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
            (if (not (member e res))
                (setq res (cons e res)))
            (setq e (entnext e)))))
    (setq blk (tblnext "BLOCK")))
  res)

(defun at-edit:mm-clone-tbl (kind se dst / d nd)
  "内部：按源表项属性创建同名新表项 dst，成功返回表项 ename。"
  "ename 或 nil"
  "(at-edit:mm-clone-tbl \"LAYER\" (tblobjname \"LAYER\" \"0\") \"TMP\")"
  (setq d (entget se))
  (if d
      (progn
        (setq nd (vl-remove-if
                  '(lambda (x) (member (car x) '(-1 5 102 330 360)))
                  d))
        (setq nd (mapcar
                  '(lambda (x) (if (= (car x) 2) (cons 2 dst) x))
                  nd))
        (entmake nd)
        (tblobjname kind dst))
      nil))

(defun at-edit:mm-rewrite (kind src dst se de / n e d v code
                                   blk name ent hsrc hdst)
  "内部：把全图及块定义中对 src 的引用改写为 dst，返回改写图元数。"
  "整数"
  "(at-edit:mm-rewrite \"LAYER\" \"A\" \"B\" nil nil)"
  (setq code (cond ((= kind "LAYER") 8)
                   ((= kind "LTYPE") 6)
                   ((= kind "STYLE") 7)
                   (t nil))
        n 0)
  (if code
      (progn
        (foreach e (at-edit:mm-all-ents)
          (setq d (entget e))
          (if d
              (progn
                (setq v (cdr (assoc code d)))
                (if (and (eq 'str (type v))
                         (= (strcase v) (strcase src)))
                    (if (at-edit:mm-setdxf e code dst)
                        (setq n (1+ n)))))))
        (cond
          ((= kind "LTYPE")
           (setq blk (tblnext "LAYER" T))
           (while blk
             (setq name (cdr (assoc 2 blk))
                   ent (tblobjname "LAYER" name))
             (if ent
                 (progn
                   (setq d (entget ent)
                         v (cdr (assoc 6 d)))
                   (if (and (eq 'str (type v))
                            (= (strcase v) (strcase src)))
                       (if (at-edit:mm-setdxf ent 6 dst)
                           (setq n (1+ n))))))
             (setq blk (tblnext "LAYER"))))
          ((= kind "STYLE")
           (setq hsrc (cdr (assoc 5 (entget se)))
                 hdst (cdr (assoc 5 (entget de))))
           (if (and hsrc hdst)
               (progn
                 (setq blk (tblnext "DIMSTYLE" T))
                 (while blk
                   (setq name (cdr (assoc 2 blk))
                         ent (tblobjname "DIMSTYLE" name))
                   (if ent
                       (progn
                         (setq d (entget ent))
                         (if (equal (cdr (assoc 340 d)) hsrc)
                             (if (at-edit:mm-setdxf ent 340 hdst)
                                 (setq n (1+ n))))))
                   (setq blk (tblnext "DIMSTYLE"))))))
          (t nil))))
  n)

(defun at-edit:mm-del-tbl (kind src dst se / up r ok)
  "内部：删除源表项（保护内置表项，必要时先切换当前表项）。"
  "T 或 nil"
  "(at-edit:mm-del-tbl \"LAYER\" \"TMP\" \"0\" nil)"
  (setq up (strcase src) ok nil)
  (if (cond
        ((= kind "LAYER") (member up '("0" "DEFPOINTS")))
        ((= kind "LTYPE")
         (member up '("BYLAYER" "BYBLOCK" "CONTINUOUS")))
        ((= kind "STYLE") (= up "STANDARD"))
        (t T))
      nil
      (progn
        (if (= kind "LAYER")
            (if (= (strcase (getvar "CLAYER")) up)
                (vl-catch-all-apply 'setvar (list "CLAYER" dst))))
        (if (= kind "LTYPE")
            (if (= (strcase (getvar "CELTYPE")) up)
                (vl-catch-all-apply 'setvar (list "CELTYPE" dst))))
        (if (= kind "STYLE")
            (if (= (strcase (getvar "TEXTSTYLE")) up)
                (vl-catch-all-apply 'setvar (list "TEXTSTYLE" dst))))
        (if se
            (progn
              (setq r (vl-catch-all-apply 'vlax-ename->vla-object (list se)))
              (if (not (vl-catch-all-error-p r))
                  (progn
                    (setq r (vl-catch-all-apply 'vla-delete (list r)))
                    (if (not (vl-catch-all-error-p r))
                        (setq ok T))))
              (if (not ok)
                  (progn
                    (setq r (vl-catch-all-apply 'entdel (list se)))
                    (if (and (not (vl-catch-all-error-p r))
                             (null (tblobjname kind src)))
                        (setq ok T))))))
        ok)))

(defun at-edit:mm-apply-pair (kind src dst del / se de rw dd)
  "内部：把表项 src 合并到 dst（改写引用，可选删除源表项）。"
  "(改写数 删除数) 或 nil"
  "(at-edit:mm-apply-pair \"LAYER\" \"A\" \"B\" T)"
  (setq se (tblobjname kind src))
  (if (null se)
      (progn
        (princ (strcat "\nat-edit:ai-multimerge: 源定义不存在: " src))
        nil)
      (progn
        (setq de (tblobjname kind dst))
        (if (null de)
            (setq de (at-edit:mm-clone-tbl kind se dst)))
        (if (null de)
            (progn
              (princ (strcat "\nat-edit:ai-multimerge: 目标定义不存在且创建失败: "
                             dst))
              nil)
            (progn
              (setq rw (at-edit:mm-rewrite kind src dst se de)
                    dd 0)
              (if del
                  (if (at-edit:mm-del-tbl kind src dst se)
                      (setq dd 1)))
              (list rw dd))))))

(defun at-edit:ai-multimerge (kind pairs del
                              / k kk kinds plist p res totalrw totaldel
                                nmerged r)
  "AI 入口：合并图层 / 字样（文字样式）/ 线型（mini_multimerge）。
   把源表项定义合并到目标表项：改写全图（含块定义内）图元引用，
   必要时把源定义克隆为已有目标属性，del 非 nil 时删除源表项定义。
   kind: \"layer\" / \"ltype\" / \"style\" / \"all\"（all 自动合并三类重复定义）；
   pairs: 显式合并对 alist ((源 . 目标) ...)，nil=自动按相同属性合并；
   del: 非 nil 删除源表项（内置 0/Defpoints/Continuous/Standard 等只改写不删除）。
   返回 alist：((\"rewritten\" . 改写引用数) (\"deleted\" . 删除定义数)
   (\"merged\" . 合并对数))；类型无效返回 nil。
   示例: (at-edit:ai-multimerge \"layer\" '((\"WALL-A\" . \"WALL\")) T)"
  "alist 或 nil"
  "(at-edit:ai-multimerge \"layer\" nil T)"
  (setq k (at-edit:mm-kind kind))
  (if (null k)
      (progn
        (princ "\nat-edit:ai-multimerge: kind 应为 layer/ltype/style/all。")
        nil)
      (progn
        (setq kinds (if (= k "ALL")
                        '("LAYER" "LTYPE" "STYLE")
                        (list k))
              totalrw 0 totaldel 0 nmerged 0)
        (foreach kk kinds
          (if (= k "ALL")
              (progn
                (princ "\nat-edit:ai-multimerge: all 模式忽略 pairs，按同属性自动合并。")
                (setq plist (at-edit:mm-auto-pairs kk)))
              (setq plist (if pairs
                              (at-edit:mm-norm-pairs pairs)
                              (at-edit:mm-auto-pairs kk))))
          (foreach p plist
            (setq r (at-edit:mm-apply-pair kk (car p) (cdr p) del))
            (if r
                (setq totalrw (+ totalrw (car r))
                      totaldel (+ totaldel (cadr r))
                      nmerged (1+ nmerged)))))
        (setq res (list (cons "rewritten" totalrw)
                        (cons "deleted" totaldel)
                        (cons "merged" nmerged)))
        (princ (strcat "\n合并完成：处理 " (itoa nmerged)
                       " 对，改写 " (itoa totalrw)
                       " 个引用，删除 " (itoa totaldel) " 个定义。"))
        res)))

(defun at-edit:multimerge (/ k ks src dst pairs res)
  "交互入口：合并图层/字样/线型（可选自动同属性合并或指定源→目标）。"
  "alist 或 nil"
  "(at-edit:multimerge)"
  (at-edit:ensure-libs)
  (initget "Layer Ltype Style All")
  (setq k (getkword
           "\n合并类型 [图层(L)/线型(T)/字样(S)/全部(A)] <全部>: "))
  (setq ks (cond ((null k) "ALL")
                ((= (strcase k) "L") "LAYER")
                ((= (strcase k) "T") "LTYPE")
                ((= (strcase k) "S") "STYLE")
                (t "ALL")))
  (if (= ks "ALL")
      (setq pairs nil)
      (progn
        (setq src (getstring T "\n源名称（回车=自动合并同属性定义）: "))
        (if (= src "")
            (setq pairs nil)
            (progn
              (setq dst (getstring T "\n目标名称: "))
              (setq pairs (if (= dst "")
                              nil
                              (list (cons src dst))))))))
  (command "_.UNDO" "Begin")
  (setq res (at-edit:ai-multimerge ks pairs T))
  (command "_.UNDO" "End")
  res)

(defun c:multimerge ()
  "命令入口：合并图层/字样/线型。"
  nil
  "(c:multimerge)"
  (at-edit:multimerge)
  (princ))

(princ)
