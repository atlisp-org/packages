;;------------------------=={ 一键清理/短线清理/词典/合并重线 }==--------------;;
;;  at-purge 补充清理功能（对应 iMini: mini_purge / mini_line_clean / mini_dicts / mini_line_union）：
;;   - quick        一键清理：purge 未引用 图层/块/文字样式/线型 + 清理空块 + 合并重复块
;;   - clean-lines  清理短线、孤立点、空文字
;;   - del-dicts    删除图中常规词典（ACAD_GROUP 默认不删，需显式指定）
;;   - union-lines  合并重线：重叠共线线段合并 + 多段线删除冗余共线顶点
;;  AI 入口（无交互）：at-purge:ai-quick / ai-clean-lines / ai-del-dicts / ai-union-lines
;;----------------------------------------------------------------------;;

(vl-load-com)

;; ---- perf 兼容层：老 base 无 perf 时安静降级 ----
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
;; ---------------------------------------------------------------------------


(@:add-menu "实体" "一键清理" "(c:purge-quick)")
(@:add-menu "实体" "清理短线点空字" "(c:clean-lines)")
(@:add-menu "实体" "打断删短线" "(c:break-erase)")
(@:add-menu "实体" "删除常规词典" "(c:del-dicts)")
(@:add-menu "实体" "合并重线" "(c:union-lines)")

;;--------------------------=={ 块表工具 }==---------------------------------;;

;; 遍历每个块定义（排除 模型空间/图纸空间/布局），调用 fn(块名 块对象)

(defun @purge:each-blk (fn / blk)
  "遍历每个块定义（排除模型空间/图纸空间/布局），对每个块调用 fn(块名 块对象)"
  "nil"
  "(@purge:each-blk '(lambda (n b) (princ n)))"
  (vlax-for blk (vla-get-blocks (vla-get-ActiveDocument (vlax-get-acad-object)))
    (if (not (wcmatch (vla-get-name blk) "*Model_Space,*Paper_Space,*Layout*,*布局*"))
        (funcall fn (vla-get-name blk) blk)))
  nil)

;; 表中所有名字

(defun @purge:table-names (tname / df res)
  "列出表（layer/style/linetype 等）中所有名字"
  "字符串列表"
  "(@purge:table-names \"layer\")"
  (while (setq df (tblnext tname (not df)))
    (setq res (cons (cdr (assoc 2 df)) res)))
  (reverse res))

;; 所有块定义名（含布局块）

(defun @purge:blk-names (/ res blk)
  "所有块定义名字（含布局块）"
  "字符串列表"
  "(@purge:blk-names)"
  (vlax-for blk (vla-get-blocks (vla-get-ActiveDocument (vlax-get-acad-object)))
    (setq res (cons (vla-get-name blk) res)))
  (reverse res))

;; 引用计数 +1

(defun @purge:inc-ref (refs name / p)
  "refs:((名字 . 次数) ...) 中对 name 的计数加 1"
  "更新后的 refs"
  "(@purge:inc-ref '((\"A\" . 1)) \"A\") => ((\"A\" . 2))"
  (if (setq p (assoc name refs))
      (subst (cons name (1+ (cdr p))) p refs)
      (cons (cons name 1) refs)))

;; 块几何指纹（忽略句柄/属主等引用码）

(defun @purge:blk-fingerprint (blk / ent lst)
  "生成块定义几何指纹（忽略句柄/属主/扩展名码，图元序归一化）"
  "可比较列表，块无图元返回 nil"
  "(@purge:blk-fingerprint blkobj)"
  (setq lst nil)
  (vlax-for e (vla-items blk)
    (if (setq ent (vlax-vla-object->ename e))
        (setq lst (cons
                   (vl-remove-if-not
                    '(lambda (x) (not (member (car x) '(5 330 102 340 346 360))))
                    (entget ent))
                   lst))))
  (if lst
      (vl-sort (reverse lst)
               '(lambda (a b)
                  (< (vl-princ-to-string a) (vl-princ-to-string b))))
      nil))

;;--------------------------=={ 一键清理 }==---------------------------------;;

;; 删除空块定义（无图元且无引用）

(defun at-purge:clean-empty-blks (/ n refs ss i names)
  "删除空块定义（无图元且无引用）"
  "删除的块数"
  "(at-purge:clean-empty-blks)"
  (setq refs nil)
  (if (setq ss (ssget "_X" '((0 . "INSERT"))))
      (repeat (setq i (sslength ss))
        (setq i (1- i))
        (setq refs (@purge:inc-ref refs (cdr (assoc 2 (entget (ssname ss i))))))))
  (setq names nil)
  (@purge:each-blk
   '(lambda (nm blk)
      (if (and (= 0 (vla-get-count blk))
               (null (assoc nm refs)))
          (setq names (cons nm names)))))
  (foreach nm2 names
    (if (tblobjname "block" nm2)
        (progn
          (vlax-invoke (tblobjname "block" nm2) 'vla-delete)
          (setq n (1+ n)))))
  (if n n 0))

;; 识别重复块：几何相同的块两两比较，回调 fn(待删块名 保留块名)

(defun at-purge:find-dup-blks (fn / groups fp)
  "识别几何完全相同的块定义（按块表顺序保留前者），对每对调用 fn(待删块名 保留块名)"
  "nil"
  "(at-purge:find-dup-blks '(lambda (a b) nil))"
  (setq groups nil)
  (@purge:each-blk
   '(lambda (nm blk)
      (if (and (> (vla-get-count blk) 0)
               (setq fp (@purge:blk-fingerprint blk)))
          (if (vl-some '(lambda (g) (equal (car g) fp)) groups)
              (funcall fn nm
                       (cadr (vl-some '(lambda (g) (equal (car g) fp)) groups)))
              (setq groups (cons (cons fp nm) groups))))))
  nil)

;; 合并重复块（几何完全相同的块定义）

(defun at-purge:merge-dup-blks (/ plan pr ss i)
  "合并重复块：两个块定义几何完全相同时保留前者，所有引用替换为前者并删除后者"
  "合并删除的重复块数"
  "(at-purge:merge-dup-blks)"
  (setq plan nil)
  (at-purge:find-dup-blks
   '(lambda (nm keeper)
      (setq plan (cons (cons nm keeper) plan))))
  (foreach pr plan
    (if (setq ss (ssget "_X" (list (cons 0 "INSERT") (cons 2 (car pr)))))
        (repeat (setq i (sslength ss))
          (setq i (1- i))
          (entity:putdxf (ssname ss i) 2 (cdr pr))))
    (@purge:each-blk
     '(lambda (nm2 blk2)
        (vlax-for e2 (vla-items blk2)
          (if (and (= "AcDbBlockReference" (vlax-name e2))
                   (= (vla-get-name e2) (car pr)))
              (vla-put-name e2 (cdr pr))))))
    (if (tblobjname "block" (car pr))
        (vlax-invoke (tblobjname "block" (car pr)) 'vla-delete)
        (princ (strcat "at-purge:merge-dup-blks: 找不到块 " (car pr)))))
  (length plan))

;; 记录一个图元使用的 图层/块/线型/文字样式

(defun @purge:count-attrs (used d)
  "把图元 d 使用的 图层(8)/块(2)/线型(6)/文字样式(7) 记入 used 计数表"
  "更新后的 used"
  "(@purge:count-attrs nil (entget en))"
  (if (cdr (assoc 8 d))
      (setq used (@purge:inc-ref used (cdr (assoc 8 d)))))
  (if (wcmatch (cdr (assoc 0 d)) "INSERT")
      (setq used (@purge:inc-ref used (cdr (assoc 2 d)))))
  (if (and (cdr (assoc 6 d))
           (not (wcmatch (strcase (cdr (assoc 6 d))) "BYLAYER,BYBLOCK")))
      (setq used (@purge:inc-ref used (cdr (assoc 6 d)))))
  (if (and (wcmatch (cdr (assoc 0 d)) "TEXT,MTEXT")
           (cdr (assoc 7 d)))
      (setq used (@purge:inc-ref used (cdr (assoc 7 d)))))
  used)

;; 收集全图（含块定义内）使用的 图层/块/线型/文字样式

(defun @purge:used-attrs (/ ss i en d used blk)
  "收集全图（含块定义内）使用的 图层/块/线型/文字样式 计数表"
  "((名字 . 次数) ...)"
  "(@purge:used-attrs)"
  (setq used nil)
  (if (setq ss (ssget "_X"))
      (repeat (setq i (sslength ss))
        (setq i (1- i))
        (if (setq d (entget (ssname ss i)))
            (setq used (@purge:count-attrs used d)))))
  (@purge:each-blk
   '(lambda (nm blk2 / en2 d2)
      (vlax-for e2 (vla-items blk2)
        (if (setq en2 (vlax-vla-object->ename e2))
            (if (setq d2 (entget en2))
                (setq used (@purge:count-attrs used d2)))))))
  used)

;; 删除表中未被使用的项（keep-fn 返回 T 的名字保留）

(defun @purge:purge-tbl (tname used keep-fn / df nm n)
  "删除符号表 tname 中未被 used 引用的项（keep-fn 保护的名字不删）"
  "删除的个数"
  "(@purge:purge-tbl \"layer\" (@purge:used-attrs) '(lambda (x) (= x \"0\")))"
  (setq n 0)
  (while (setq df (tblnext tname (not df)))
    (if (and (null (assoc (cdr (assoc 2 df)) used))
             (or (null keep-fn)
                 (not (funcall keep-fn (cdr (assoc 2 df))))))
        (if (entdel (tblobjname tname (cdr (assoc 2 df))))
            (setq n (1+ n)))))
  n)

;; AI 入口：一键清理

(defun at-purge:ai-quick (what / pre post empt dups t0 res bad)
  "AI 入口：一键清理：purge 未引用的 图层/块/文字样式/线型 + 清理空块 + 合并重复块（几何相同）
   what：\"layer\"/\"blk\"/\"style\"/\"ltype\"，nil=全部类型"
  "清理统计表 ((\"layers\" . n) (\"blks\" . n) (\"styles\" . n) (\"ltypes\" . n) (\"empties\" . n) (\"dups\" . n))；未知类型返回 nil"
  "(at-purge:ai-quick nil)"
  (if (and what (not (p:stringp what)))
      (setq what (symbol-name what)))
  (if what
      (setq what (strcase (vl-string-trim " \t" what))))
  (setq t0 (@:perf-now))
  (command "_.UNDO" "Begin")
  (setq pre (list (@purge:table-names "layer")
                  (@purge:blk-names)
                  (@purge:table-names "style")
                  (@purge:table-names "linetype")))
  (cond
    ((null what)
     (command "_.-PURGE" "_A" "*" "_N"))
    ((= what "LAYER")
     (@purge:purge-tbl "layer" (@purge:used-attrs)
                       '(lambda (nm)
                          (if (wcmatch nm "0") (wcmatch nm "0") (= nm (getvar "clayer"))))))
    ((= what "BLK")
     (@purge:purge-tbl "block" (@purge:used-attrs)
                       '(lambda (nm) (wcmatch nm "*_*,ACAD_*"))))
    ((= what "STYLE")
     (@purge:purge-tbl "style" (@purge:used-attrs)
                       '(lambda (nm)
                          (wcmatch nm "Standard,*Annotation*,ACAD_*"))))
    ((= what "LTYPE")
     (@purge:purge-tbl "linetype" (@purge:used-attrs)
                       '(lambda (nm)
                          (wcmatch nm "BYLAYER,BYBLOCK,Continuous,连续"))))
    (t
     (princ (strcat "at-purge:ai-quick: 未知类型 " what))
     (setq bad t)))
  (if bad
      (progn
        (command "_.UNDO" "End")
        nil)
      (progn
        (if (or (null what) (= what "BLK"))
            (progn
              (setq empt (at-purge:clean-empty-blks))
              (setq dups (at-purge:merge-dup-blks))))
        (command "_.UNDO" "End")
        (setq post (list (@purge:table-names "layer")
                         (@purge:blk-names)
                         (@purge:table-names "style")
                         (@purge:table-names "linetype")))
        (setq res
              (list
               (cons "layers" (max 0 (- (length (nth 0 pre)) (length (nth 0 post)))))
               (cons "blks" (max 0 (- (length (nth 1 pre)) (length (nth 1 post)))))
               (cons "styles" (max 0 (- (length (nth 2 pre)) (length (nth 2 post)))))
               (cons "ltypes" (max 0 (- (length (nth 3 pre)) (length (nth 3 post)))))
               (cons "empties" (if empt empt 0))
               (cons "dups" (if dups dups 0))))
        (@:perf-record "at-purge:quick" (- (@:perf-now) t0))
        res)))

;; 交互命令：一键清理

(defun c:purge-quick (/ what res)
  "一键清理：purge 未引用的图层/块/文字样式/线型，清理空块，合并重复块"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:purge-quick)"
  (setq what (getkword "\n清理类型 [全部/图层/块/样式/线型] <全部>："))
  (if what
      (setq what (cond
                   ((wcmatch (strcase what) "ALL,全部") nil)
                   ((wcmatch (strcase what) "LAYER,图层") "layer")
                   ((wcmatch (strcase what) "BLK,BLOCK,块") "blk")
                   ((wcmatch (strcase what) "STYLE,样式") "style")
                   ((wcmatch (strcase what) "LTYPE,LTYPES,线型") "ltype")
                   (t nil))))
  (if (setq res (at-purge:ai-quick what))
      (princ (strcat "\n已清理：" (princ res))))
  (princ))

;;--------------------------=={ 清理短线点空字 }==---------------------------;;

;; 字符串是否空或全空白

(defun @purge:blank-p (s)
  "判断字符串是否为空或仅空白字符"
  "T 或 nil"
  "(@purge:blank-p \"  \") => T"
  (if (null s)
      t
      (= 0 (strlen (vl-string-trim " \t\n" s)))))

;; 多段线总长度

(defun @purge:lwpoly-length (d / pts n i total)
  "多段线（entget 列表）的总长度"
  "实数"
  "(@purge:lwpoly-length (entget en))"
  (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d))
        n (length pts)
        total 0.0)
  (if (< n 2)
      0.0
      (progn
        (setq i 0)
        (repeat (1- n)
          (setq total (+ total (distance (nth i pts) (nth (+ i 1) pts)))
                i (1+ i)))
        (if (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d)))))
            (+ total (distance (nth (1- n) pts) (car pts)))
            total))))

;; 删除多段线中长度小于 min-len 的边（收缩顶点）
;; 返回：nil=多段线整体过短应删除；0=无变化；正整数=删除的顶点数

(defun at-purge:clean-lwpoly-short (en min-len / d pts new i n closed)
  "删除多段线中短于 min-len 的边（短边中间的顶点被收缩）"
  "nil=整体过短应删除；0=无变化；正数=删除的顶点数"
  "(at-purge:clean-lwpoly-short en 10)"
  (setq d (entget en))
  (if (< (@purge:lwpoly-length d) min-len)
      nil
      (progn
        (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d))
              n (length pts))
        (if (< n 2)
            0
            (progn
              (setq closed (and (cdr (assoc 70 d))
                                (= 1 (logand 1 (cdr (assoc 70 d)))))
                    new nil)
              (if (or (not closed)
                      (>= (distance (nth (1- n) pts) (car pts)) min-len))
                  (setq new (list (car pts))))
              (setq i 0)
              (repeat (1- n)
                (setq i (1+ i))
                (if (>= (distance (nth (1- i) pts) (nth i pts)) min-len)
                    (setq new (cons (nth i pts) new))))
              (if (< (length new) 2)
                  nil
                  (if (equal (reverse new) pts)
                      0
                      (progn
                        (setq d (vl-remove-if-not '(lambda (x) (not (= (car x) 10))) d))
                        (entmod (append d (mapcar '(lambda (p) (cons 10 p)) new)))
                        (entupd en)
                        (- (length pts) (length new))))))))))

;; AI 入口：清理短线、孤立点、空文字

(defun at-purge:ai-clean-lines (min-len ss / res i en d r)
  "AI 入口：清理短线、孤立点、空文字
   min-len：短线阈值（长度小于它的线/多段线边被删除）；ss：选择集或图元列表，nil=全图"
  "清理数量关联表：(((:lines) . 删除线数) ((:polylines) . 清理的多段线数) ((:points) . 删除点数) ((:texts) . 删除空文字数))，多段线整条删除或清理了短线边均计 1；无图元（ss 为空且图中无实体）时返回 nil"
  "(at-purge:ai-clean-lines 10 nil)"
  (if (or (null min-len) (< min-len 0))
      (setq min-len 0.0))
  (if (null ss)
      (setq ss (ssget "_X"))
      (if (listp ss)
          (setq ss (pickset:from-list ss))))
  (if (null ss)
      (progn
        (princ "at-purge:ai-clean-lines: 无图元")
        nil)
      (progn
        (setq res (list (cons '(:lines) 0) (cons '(:polylines) 0)
                        (cons '(:points) 0) (cons '(:texts) 0)))
        (command "_.UNDO" "Begin")
        (repeat (setq i (sslength ss))
          (setq i (1- i))
          (if (and (setq en (ssname ss i))
                   (setq d (entget en)))
              (cond
                ((= "LINE" (cdr (assoc 0 d)))
                 (if (< (distance (cdr (assoc 10 d)) (cdr (assoc 11 d))) min-len)
                     (progn
                       (entdel en)
                       (setq res (subst (cons '(:lines) (1+ (cdr (assoc '(:lines) res))))
                                        (assoc '(:lines) res) res)))))
                ((= "LWPOLYLINE" (cdr (assoc 0 d)))
                 (if (null (setq r (at-purge:clean-lwpoly-short en min-len)))
                     (progn
                       (entdel en)
                       (setq res (subst (cons '(:polylines) (1+ (cdr (assoc '(:polylines) res))))
                                        (assoc '(:polylines) res) res)))
                     (if (> r 0)
                         (setq res (subst (cons '(:polylines) (1+ (cdr (assoc '(:polylines) res))))
                                          (assoc '(:polylines) res) res)))))
                ((= "POINT" (cdr (assoc 0 d)))
                 (entdel en)
                 (setq res (subst (cons '(:points) (1+ (cdr (assoc '(:points) res))))
                                  (assoc '(:points) res) res)))
                ((wcmatch (cdr (assoc 0 d)) "TEXT,MTEXT")
                 (if (@purge:blank-p (cdr (assoc 1 d)))
                     (progn
                       (entdel en)
                       (setq res (subst (cons '(:texts) (1+ (cdr (assoc '(:texts) res))))
                                        (assoc '(:texts) res) res))))))))
        (command "_.UNDO" "End")
        res)))

;; 交互命令：清理短线点空字

(defun c:clean-lines (/ min-len ss res)
  "清理短线、孤立点、空文字：删除短于阈值的线/多段线边、所有点、空文字"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:clean-lines)"
  (setq min-len (getreal "\n短线阈值（回车默认 10.0）："))
  (if (or (null min-len) (< min-len 0))
      (setq min-len 10.0))
  (princ "\n选择要清理的图元（回车清理全图）：")
  (setq ss (ssget))
  (if (setq res (at-purge:ai-clean-lines min-len ss))
      (princ (strcat "\n已清理：" (vl-princ-to-string res))))
  (princ))

;;--------------------------=={ 打断并删除短线 }==---------------------------;;
;; 对应 iMini: mini_break_erase（框选打断并删除短线）：
;;   先在图元相交处打断（保留断点），再删除短于阈值的线段；
;;   与 ai-clean-lines 的区别：ai-clean-lines 只删不拦，本功能会先打断。

(defun @purge:tan (x)
  "正切函数（AutoLISP 无全局 tan）"
  "实数"
  "(@purge:tan 0.5)"
  (/ (sin x) (cos x)))

(defun @purge:ang-diff (a1 a2 / d)
  "从角 a1 到 a2 的逆时针角差，归一化到 [0,2pi)"
  "实数（弧度）"
  "(@purge:ang-diff 0.0 1.5708)"
  (setq d (- a2 a1))
  (while (< d 0.0)
    (setq d (+ d (* 2.0 pi))))
  (while (>= d (* 2.0 pi))
    (setq d (- d (* 2.0 pi))))
  d)

(defun @purge:bulge2o (p1 p2 bulge / b x1 y1 x2 y2)
  "由凸度 bulge 与两点 p1 p2 求圆弧圆心（二维）"
  "二维点"
  "(@purge:bulge2o '(0 0) '(2 0) 1.0)"
  (setq b (* 0.5 (- (/ 1.0 bulge) bulge))
        x1 (car p1)
        y1 (cadr p1)
        x2 (car p2)
        y2 (cadr p2))
  (list (* 0.5 (- (+ x1 x2) (* b (- y2 y1))))
        (* 0.5 (+ (+ y1 y2) (* b (- x2 x1))))))

(defun @purge:seg-sweep (p1 p2 bulge / o a1 a2)
  "返回带符号的圆弧段扫角（正=逆时针，负=顺时针），直线返回 0"
  "实数（弧度）"
  "(@purge:seg-sweep '(0 0) '(2 0) 0.0)"
  (if (equal bulge 0.0 1e-12)
      0.0
      (progn
        (setq o (@purge:bulge2o p1 p2 bulge)
              a1 (angle o p1)
              a2 (angle o p2))
        (if (> bulge 0.0)
            (@purge:ang-diff a1 a2)
            (- (@purge:ang-diff a2 a1))))))

(defun @purge:lw-parse (d / pts bulges)
  "解析 LWPOLYLINE entget 列表为 (顶点表 凸度表)"
  "(顶点表 凸度表)"
  "(@purge:lw-parse (entget en))"
  (foreach x d
    (cond
      ((= (car x) 10)
       (setq pts (cons (list (car (cdr x)) (cadr (cdr x))) pts)
             bulges (cons 0.0 bulges)))
      ((= (car x) 42)
       (if bulges
           (setq bulges (cons (cdr x) (cdr bulges)))))))
  (list (reverse pts) (reverse bulges)))

(defun @purge:lw-seg-pt (p1 p2 bulge frac / o r a1 a2 sweep ang)
  "取线段/弧段（p1 p2 bulge）上参数 frac（0~1）处的点"
  "二维点"
  "(@purge:lw-seg-pt '(0 0) '(2 0) 0.0 0.5)"
  (if (equal bulge 0.0 1e-12)
      (list (+ (car p1) (* (- (car p2) (car p1)) frac))
            (+ (cadr p1) (* (- (cadr p2) (cadr p1)) frac)))
      (progn
        (setq o (@purge:bulge2o p1 p2 bulge)
              r (distance o p1)
              a1 (angle o p1)
              a2 (angle o p2)
              sweep (if (> bulge 0.0)
                        (@purge:ang-diff a1 a2)
                        (- (@purge:ang-diff a2 a1)))
              ang (+ a1 (* sweep frac)))
        (list (+ (car o) (* r (cos ang)))
              (+ (cadr o) (* r (sin ang)))))))

(defun @purge:lw-pt-at (pts bulges closed p / n i frac p1 p2 bulge)
  "取多段线参数 p 处的点；closed 时参数按顶点数循环"
  "二维点"
  "(@purge:lw-pt-at pts bulges nil 0.5)"
  (setq n (length pts))
  (if closed
      (progn
        (while (>= p n)
          (setq p (- p n)))
        (while (< p 0.0)
          (setq p (+ p n))))
      (progn
        (if (<= p 0.0)
            (setq p 0.0))
        (if (>= p (1- n))
            (setq p (- n 1.0)))))
  (setq i (fix (+ p 1e-9)))
  (if closed
      (if (>= i n)
          (setq i 0))
      (if (>= i (1- n))
          (setq i (- n 2))))
  (if (< i 0)
      (setq i 0))
  (setq frac (- p i))
  (if (<= frac 1e-9)
      (nth i pts)
      (progn
        (setq p1 (nth i pts)
              p2 (if closed
                     (if (= i (1- n)) (car pts) (nth (1+ i) pts))
                     (nth (1+ i) pts))
              bulge (nth i bulges))
        (if (>= frac (- 1.0 1e-9))
            p2
            (@purge:lw-seg-pt p1 p2 bulge frac)))))

(defun @purge:lw-pt-param (pts bulges closed pt tol / n nseg i res p1 p2 b
                                                       vx vy l2 tt qx qy d
                                                       o r a1 a2 ap sweep raw frac)
  "求点 pt 在多段线上的参数，返回 (参数 点) 或 nil"
  "(参数 点) 或 nil"
  "(@purge:lw-pt-param pts bulges nil '(1 0) 0.001)"
  (setq pt (list (car pt) (cadr pt))
        n (length pts)
        nseg (if closed n (1- n))
        i 0)
  (while (and (< i nseg) (null res))
    (setq p1 (nth i pts)
          p2 (if closed
                 (if (= i (1- n)) (car pts) (nth (1+ i) pts))
                 (nth (1+ i) pts))
          b (nth i bulges))
    (cond
      ((equal b 0.0 1e-12)
       (setq vx (- (car p2) (car p1))
             vy (- (cadr p2) (cadr p1))
             l2 (+ (* vx vx) (* vy vy)))
       (if (> l2 1e-20)
           (progn
             (setq tt (/ (+ (* (- (car pt) (car p1)) vx)
                            (* (- (cadr pt) (cadr p1)) vy))
                         l2))
             (if (and (>= tt -1e-9) (<= tt (+ 1.0 1e-9)))
                 (progn
                   (setq qx (+ (car p1) (* vx tt))
                         qy (+ (cadr p1) (* vy tt))
                         d (sqrt (+ (expt (- (car pt) qx) 2)
                                    (expt (- (cadr pt) qy) 2))))
                   (if (<= d tol)
                       (setq res (list (+ i (max 0.0 (min 1.0 tt))) pt))))))))
      (t
       (setq o (@purge:bulge2o p1 p2 b)
             r (distance o p1))
       (if (and (> r 1e-9)
                (<= (abs (- (distance o pt) r)) tol))
           (progn
             (setq a1 (angle o p1)
                   a2 (angle o p2)
                   ap (angle o pt))
             (if (> b 0.0)
                 (setq sweep (@purge:ang-diff a1 a2)
                       raw (@purge:ang-diff a1 ap))
                 (setq sweep (@purge:ang-diff a2 a1)
                       raw (@purge:ang-diff ap a1)))
             (if (> sweep 1e-12)
                 (progn
                   (setq frac (/ raw sweep))
                   (if (and (>= frac -1e-7) (<= frac (+ 1.0 1e-7)))
                       (progn
                         (setq frac (max 0.0 (min 1.0 frac)))
                         (setq res (list (+ i frac) pt))))))))))
    (setq i (1+ i)))
  res)

(defun @purge:lw-sub (pts bulges closed a b / n k params respts resbgs pstart pend
                                                   idx ni f1 f2 bulge sweep bseg p1 p2)
  "截取多段线参数区间 [a b] 的子段，返回 (顶点表 凸度表)"
  "(顶点表 凸度表)"
  "内部调用"
  (setq n (length pts)
        params (list a)
        k (1+ (fix (+ a 1e-9))))
  (while (< k (- b 1e-9))
    (setq params (append params (list k))
          k (1+ k)))
  (setq params (append params (list b))
        respts (list (@purge:lw-pt-at pts bulges closed a))
        resbgs nil)
  (while (cdr params)
    (setq pstart (car params)
          pend (cadr params)
          idx (fix (+ pstart 1e-9)))
    (if closed
        (setq ni (mod idx n))
        (progn
          (if (>= idx (1- n))
              (setq idx (- n 2)))
          (setq ni idx)))
    (if (< ni 0)
        (setq ni 0))
    (setq p1 (nth ni pts)
          p2 (if closed
                 (if (= ni (1- n)) (car pts) (nth (1+ ni) pts))
                 (nth (1+ ni) pts))
          bulge (nth ni bulges)
          f1 (- pstart idx)
          f2 (- pend idx))
    (if (equal bulge 0.0 1e-12)
        (setq bseg 0.0)
        (progn
          (setq sweep (@purge:seg-sweep p1 p2 bulge)
                bseg (@purge:tan (/ (* sweep (- f2 f1)) 4.0)))))
    (setq respts (append respts (list (@purge:lw-pt-at pts bulges closed pend)))
          resbgs (append resbgs (list bseg))
          params (cdr params)))
  (list respts resbgs))

(defun @purge:make-line-like (base p1 p2 / d)
  "按 base 实体的属性创建 LINE（p1 p2），返回新图元名"
  "新图元名或 nil"
  "内部调用"
  (setq d (entget base))
  (entmakex
   (vl-remove nil
              (list '(0 . "LINE")
                    '(100 . "AcDbEntity")
                    (assoc 8 d)
                    (assoc 62 d)
                    (assoc 6 d)
                    (assoc 48 d)
                    (assoc 370 d)
                    '(100 . "AcDbLine")
                    (cons 10 p1)
                    (cons 11 p2)))))

(defun @purge:make-lwpoly-like (base pts bulges / d head body i n p b)
  "按 base 实体的属性创建开放 LWPOLYLINE（pts bulges），返回新图元名"
  "新图元名或 nil"
  "内部调用"
  (setq d (entget base)
        head (vl-remove nil
                        (list '(0 . "LWPOLYLINE")
                              '(100 . "AcDbEntity")
                              (assoc 8 d)
                              (assoc 62 d)
                              (assoc 6 d)
                              (assoc 48 d)
                              (assoc 370 d)
                              '(100 . "AcDbPolyline")
                              (cons 90 (length pts))
                              '(70 . 0)
                              (assoc 38 d)
                              (assoc 43 d)))
        body nil
        i 0
        n (length pts))
  (while (< i n)
    (setq p (nth i pts)
          b (if (nth i bulges) (nth i bulges) 0.0)
          body (append body
                       (list (cons 10 (list (car p) (cadr p))))
                       (if (equal b 0.0 1e-12)
                           nil
                           (list (cons 42 b)))))
    (setq i (1+ i)))
  (entmakex (append head body)))

(defun @purge:dedup-pts (pts tol / res p)
  "点表去重（距离小于 tol 的视为同一点）"
  "点表"
  "(@purge:dedup-pts '((0 0) (0 0) (1 0)) 0.001)"
  (foreach p pts
    (if (null (vl-some '(lambda (q) (< (distance p q) tol)) res))
        (setq res (append res (list p)))))
  res)

(defun @purge:cuts-add (cuts en pts / res x)
  "向打断点表 cuts 中图元 en 的记录追加 pts"
  "更新后的 cuts"
  "内部调用"
  (foreach x cuts
    (setq res (cons (if (eq (car x) en)
                        (cons en (append (cdr x) pts))
                        x)
                    res)))
  (reverse res))

(defun @purge:cuts-get (cuts en / x p)
  "从打断点表 cuts 中取图元 en 的打断点表"
  "点列表或 nil"
  "内部调用"
  (foreach x cuts
    (if (eq (car x) en)
        (setq p (cdr x))))
  p)

(defun @purge:split-line-at (en pts tol / d p1 p2 len vx vy vz ts
                                             p t1 q1 q2 new res)
  "在 pts 处打断 LINE，删除原图元并返回新线段表；无有效打断点返回 nil"
  "新图元列表或 nil"
  "内部调用"
  (setq d (entget en)
        p1 (cdr (assoc 10 d))
        p2 (cdr (assoc 11 d))
        len (distance p1 p2))
  (if (< len 1e-12)
      nil
      (progn
        (setq vx (- (car p2) (car p1))
              vy (- (cadr p2) (cadr p1))
              vz (- (caddr p2) (caddr p1))
              q1 nil
              ts nil)
        (foreach p pts
          (setq t1 (/ (+ (* (- (car p) (car p1)) vx)
                          (* (- (cadr p) (cadr p1)) vy))
                       (* len len)))
          (if (and (> t1 (/ tol len))
                   (< t1 (- 1.0 (/ tol len))))
              (if (null (vl-some '(lambda (q) (< (abs (- q t1)) (/ tol len))) ts))
                  (setq ts (append ts (list t1))))))
        (setq ts (reverse (vl-sort ts '>))
              q1 p1)
        (foreach t1 ts
          (setq q2 (list (+ (car p1) (* vx t1))
                         (+ (cadr p1) (* vy t1))
                         (+ (caddr p1) (* vz t1))))
          (if (> (distance q1 q2) tol)
              (progn
                (if (setq new (@purge:make-line-like en q1 q2))
                    (setq res (append res (list new))))
                (setq q1 q2))))
        (if (and ts (> (distance q1 p2) tol))
            (if (setq new (@purge:make-line-like en q1 p2))
                (setq res (append res (list new)))))
        (if res
            (progn
              (entdel en)
              res)
            nil))))

(defun @purge:split-lwpoly-at (en pts tol / d data pts0 bulges closed n nseg endp
                                             cuts p r tp sorted prev a b pairs res
                                             sub new first-param)
  "在 pts 处打断 LWPOLYLINE，删除原图元并返回新多段线表；无有效打断点返回 nil"
  "新图元列表或 nil"
  "内部调用"
  (setq d (entget en)
        data (@purge:lw-parse d)
        pts0 (car data)
        bulges (cadr data)
        closed (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d)))))
        n (length pts0)
        nseg (if closed n (1- n))
        endp nseg)
  (if (< n 2)
      nil
      (progn
        (setq cuts nil)
        (foreach p pts
          (if (setq r (@purge:lw-pt-param pts0 bulges closed p tol))
              (progn
                (setq tp (car r))
                (if (and closed (>= tp (- n 1e-6)))
                    (setq tp 0.0))
                (if (and (not closed)
                         (or (<= tp 1e-6) (>= tp (- endp 1e-6))))
                    nil
                    (setq cuts (cons (cons tp p) cuts))))))
        (if (null cuts)
            nil
            (progn
              (setq sorted (vl-sort cuts '(lambda (x y) (< (car x) (car y)))))
              ;; 参数去重
              (setq cuts nil prev nil)
              (foreach c sorted
                (if (or (null prev) (> (- (car c) prev) 1e-6))
                    (setq cuts (append cuts (list c))
                          prev (car c))))
              (if (null cuts)
                  nil
                  (progn
                    (if closed
                        (progn
                          (setq a (car cuts)
                                first-param (car (car cuts))
                                cuts (cdr cuts))
                          (while cuts
                            (setq pairs (cons (list (car a) (car (car cuts))) pairs)
                                  a (car cuts)
                                  cuts (cdr cuts)))
                          (setq pairs (cons (list (car a) (+ first-param n)) pairs)
                                pairs (reverse pairs)))
                        (progn
                          (setq prev 0.0)
                          (foreach c cuts
                            (setq pairs (cons (list prev (car c)) pairs)
                                  prev (car c)))
                          (setq pairs (cons (list prev endp) pairs))
                          (setq pairs (reverse pairs))))
                    (foreach pr pairs
                      (setq sub (@purge:lw-sub pts0 bulges closed (car pr) (cadr pr)))
                      (if (>= (length (car sub)) 2)
                          (if (setq new (@purge:make-lwpoly-like en (car sub) (cadr sub)))
                              (setq res (append res (list new))))))
                    (if res
                        (progn
                          (entdel en)
                          res)
                        nil))))))))

(defun @purge:ent-length (en / d ty data pts bulges n nseg i total p1 p2 b)
  "计算 LINE/LWPOLYLINE 长度（含弧段）"
  "实数，失败返回 0.0"
  "内部调用"
  (if (setq d (entget en))
      (progn
        (setq ty (cdr (assoc 0 d)))
        (cond
          ((= ty "LINE")
           (distance (cdr (assoc 10 d)) (cdr (assoc 11 d))))
          ((= ty "LWPOLYLINE")
           (setq data (@purge:lw-parse d)
                 pts (car data)
                 bulges (cadr data)
                 n (length pts)
                 nseg (if (and (cdr (assoc 70 d))
                               (= 1 (logand 1 (cdr (assoc 70 d)))))
                          n
                          (1- n))
                 i 0
                 total 0.0)
           (while (< i nseg)
             (setq p1 (nth i pts)
                   p2 (if (= 1 (logand 1 (if (cdr (assoc 70 d)) (cdr (assoc 70 d)) 0)))
                          (if (= i (1- n)) (car pts) (nth (1+ i) pts))
                          (nth (1+ i) pts))
                   b (nth i bulges))
             (if (equal b 0.0 1e-12)
                 (setq total (+ total (distance p1 p2)))
                 (setq total (+ total (* (distance (@purge:bulge2o p1 p2 b) p1)
                                         (abs (@purge:seg-sweep p1 p2 b))))))
             (setq i (1+ i)))
           total)
          (t 0.0)))
      0.0))

(defun @purge:inters-pts (e1 e2 / o1 o2 r pts lst)
  "求两图元不延伸交点表（三维点），失败返回 nil"
  "点列表或 nil"
  "内部调用"
  (setq o1 (vlax-ename->vla-object e1)
        o2 (vlax-ename->vla-object e2))
  (setq r (vl-catch-all-apply 'vla-intersectwith (list o1 o2 0)))
  (if (not (vl-catch-all-error-p r))
      (progn
        (setq r (vl-catch-all-apply 'vlax-safearray->list
                                    (list (vlax-variant-value r))))
        (if (not (vl-catch-all-error-p r))
            (while (and r (cdr r) (cddr r))
              (setq lst (cons (list (car r) (cadr r) (caddr r)) lst)
                    r (cdddr r))))))
  lst)

;; AI 入口：打断并删除短线

(defun at-purge:ai-break-erase (ss min-len tol / ents i en d lst n e1 e2 ip
                                                        cuts x res broken work ndel e
                                                        p pieces)
  "AI 入口：框选打断并删除短线：先在图元交点处打断（保留断点），再删除短于阈值的线段
   ss：选择集或图元列表，nil=全图；min-len：短线阈值（nil/0 只打断不删）；tol：交点容差（nil 用 0.001）"
  "((:broken n) (:deleted n))，无图元返回 nil"
  "(at-purge:ai-break-erase nil 10 0.001)"
  (if (or (null min-len) (< min-len 0))
      (setq min-len 0.0))
  (if (or (null tol) (<= tol 0))
      (setq tol 0.001))
  (if (null ss)
      (setq ss (ssget "_X"))
      (if (listp ss)
          (setq ss (pickset:from-list ss))))
  (if (null ss)
      (progn
        (princ "at-purge:ai-break-erase: 无图元")
        nil)
      (progn
        (setq ents nil
              i 0)
        (repeat (sslength ss)
          (setq en (ssname ss i)
                i (1+ i))
          (if (and en
                   (setq d (entget en))
                   (member (cdr (assoc 0 d)) '("LINE" "LWPOLYLINE")))
              (setq ents (append ents (list en)))))
        (if (null ents)
            (progn
              (princ "at-purge:ai-break-erase: 无 LINE/LWPOLYLINE 图元")
              nil)
            (progn
              (command "_.UNDO" "Begin")
              ;; 1. 先全部求交，记录到每个图元的打断点
              (setq cuts (mapcar '(lambda (e) (cons e nil)) ents)
                    lst ents)
              (while lst
                (setq e1 (car lst))
                (foreach e2 (cdr lst)
                  (if (setq ip (@purge:inters-pts e1 e2))
                      (progn
                        (setq cuts (@purge:cuts-add cuts e1 ip))
                        (setq cuts (@purge:cuts-add cuts e2 ip)))))
                (setq lst (cdr lst)))
              ;; 2. 逐个图元打断（先打断落点，保留断点）
              (setq broken 0
                    work nil)
              (foreach en ents
                (setq p (@purge:cuts-get cuts en))
                (if p
                    (setq p (@purge:dedup-pts p tol)))
                (if p
                    (progn
                      (if (= "LINE" (cdr (assoc 0 (entget en))))
                          (setq pieces (@purge:split-line-at en p tol))
                          (setq pieces (@purge:split-lwpoly-at en p tol)))
                      (if pieces
                          (setq broken (1+ broken)
                                work (append work pieces))
                          (setq work (append work (list en)))))
                    (setq work (append work (list en)))))
              ;; 3. 再删除短段
              (setq ndel 0)
              (if (> min-len 0.0)
                  (foreach en work
                    (if (and (entget en)
                             (< (@purge:ent-length en) min-len))
                        (progn
                          (entdel en)
                          (setq ndel (1+ ndel))))))
              (command "_.UNDO" "End")
              (list (cons '(:broken) broken)
                    (cons '(:deleted) ndel)))))))

;; 交互命令：框选打断并删除短线

(defun c:break-erase (/ min-len ss res)
  "框选打断并删除短线：先在图元相交处打断，再删除短于阈值的线段（保留断点）"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:break-erase)"
  (setq min-len (getreal "\n短线阈值（回车默认 10.0）："))
  (if (or (null min-len) (< min-len 0))
      (setq min-len 10.0))
  (princ "\n选择要打断的图元（可框选，回车全图）：")
  (setq ss (ssget))
  (if (setq res (at-purge:ai-break-erase ss min-len 0.001))
      (princ (strcat "\n打断删除完成：" (vl-princ-to-string res))))
  (princ))

;;--------------------------=={ 删除常规词典 }==-----------------------------;;

;; 从词典中删除一个词条

(defun @purge:dict-remove (dict nm / d)
  "从词典 dict 中删除词条 nm"
  "T 或 nil"
  "(@purge:dict-remove (namedobjdict) \"ACAD_MTRANS\")"
  (if (and dict (setq d (dictget dict nm)))
      (progn
        (dictremove dict nm)
        t)
      nil))

;; AI 入口：删除图中常规词典

(defun at-purge:ai-del-dicts (names / deleted nm msp)
  "AI 入口：删除图中指定的常规词典
   names：词典名列表（字符串）或逗号分隔字符串；nil=默认（ACAD_MTRANS/ACAD_LAYER_STATES/ACAD_MLEADERSTYLE）
   注意：删除 ACAD_GROUP 会丢失组，默认不删，需显式指定"
  "已删除的词典名列表（名称为大写、按输入顺序）；没有删除任何词典或 names 参数无效时返回 nil"
  "(at-purge:ai-del-dicts nil)"
  (if (null names)
      (setq names (list "ACAD_MTRANS" "ACAD_LAYER_STATES" "ACAD_MLEADERSTYLE")))
  (if (p:stringp names)
      (setq names (at-purge:split-str (vl-string-subst "，" "," names) ",")))
  (if (and (listp names) (vl-every 'p:stringp names))
      (progn
        (setq deleted nil)
        (foreach nm (mapcar 'strcase names)
          (if (or (@purge:dict-remove (namedobjdict) nm)
                  (and (setq msp (dictget (namedobjdict) "ACAD_MODEL"))
                       (@purge:dict-remove msp nm)))
              (setq deleted (cons nm deleted))))
        (reverse deleted))
      (progn
        (princ "at-purge:ai-del-dicts: names 须为字符串列表")
        nil)))

;; 交互命令：删除常规词典

(defun c:del-dicts (/ names res)
  "删除图中常规词典（默认 ACAD_MTRANS/ACAD_LAYER_STATES/ACAD_MLEADERSTYLE；输入 ACAD_GROUP 会同时删除组）"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:del-dicts)"
  (princ "\n输入词典名（逗号分隔，回车用默认）：")
  (if (setq names (getstring t "词典名（逗号分隔）："))
      (setq names (at-purge:split-str (vl-string-subst "，" "," names) ",")))
  (if (setq res (at-purge:ai-del-dicts names))
      (if res
          (princ (strcat "\n已删除词典：" (princ res)))
          (princ "\n没有可删除的词典")))
  (princ))

;;--------------------------=={ 合并重线 }==---------------------------------;;

;; 二维点内积（忽略 z）

(defun @purge:dot (a b)
  "二维点内积（忽略 z 分量）"
  "实数"
  "(@purge:dot '(1 0 0) '(0 1 0)) => 0.0"
  (+ (* (car a) (car b)) (* (cadr a) (cadr b))))

;; 点 pt 在过 a0 方向 d（单位向量）上的投影参数

(defun @purge:proj (a0 d pt)
  "点 pt 在过 a0、方向 d（单位向量）直线上的投影参数"
  "实数"
  "(@purge:proj '(0 0 0) '(1 0) '(3 2 0)) => 3.0"
  (+ (* (- (car pt) (car a0)) (car d))
     (* (- (cadr pt) (cadr a0)) (cadr d))))

;; 单位向量

(defun @purge:unit-vec (a b / d l)
  "a 到 b 的单位向量"
  "列表 (dx dy)，退化返回 nil"
  "(@purge:unit-vec '(0 0 0) '(1 0 0)) => (0.0 1.0)"
  (setq d (list (- (cadr b) (cadr a)) (- (car b) (car a)))
        l (distance a b))
  (if (< l 1e-12)
      nil
      (list (/ (cadr d) l) (/ (car d) l))))

;; 点到过 p0 方向为 d（单位向量）的直线距离

(defun @purge:pt-line-dist (pt d p0 / tt)
  "点到过 p0、方向为 d（单位向量）的直线的距离"
  "实数"
  "(@purge:pt-line-dist '(0.5 1 0) '(1 0) '(0 0 0)) => 1.0"
  (setq tt (- (* (car d) (- (car pt) (car p0)))
              (* (cadr d) (- (cadr pt) (cadr p0)))))
  (distance pt (list (+ (car p0) (* tt (car d)))
                     (+ (cadr p0) (* tt (cadr d)))
                     0.0)))

;; 两线段是否在同一直线上（共线且偏移 < tol）

(defun @purge:same-line-p (a1 b1 a2 b2 tol / d1 d2)
  "判断两线段是否在同一直线上（平行且距离 < tol）"
  "T 或 nil"
  "(@purge:same-line-p '(0 0 0) '(1 0 0) '(0.5 0 0) '(1.5 0 0) 0.001) => T"
  (setq d1 (@purge:unit-vec a1 b1)
        d2 (@purge:unit-vec a2 b2))
  (and d1 d2
       (< (abs (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2)))) 1e-9)
       (< (@purge:pt-line-dist a2 d1 a1) tol)))

;; 共线三顶点判断

(defun at-purge:collinear-p (p1 p2 p3 tol / d1 d2 len cross)
  "判断三点是否共线（容差内）"
  "T 或 nil"
  "(at-purge:collinear-p '(0 0 0) '(1 1 0) '(2 2 0) 0.001) => T"
  (setq d1 (list (- (cadr p2) (cadr p1)) (- (car p2) (car p1)))
        len (distance p1 p2))
  (if (< len 1e-12)
      (equal p2 p3 tol)
      (progn
        (setq d2 (list (- (cadr p3) (cadr p2)) (- (car p3) (car p2)))
              cross (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2))))
        (< (abs (/ cross len)) tol))))

;; 删除多段线冗余共线顶点

(defun at-purge:rm-collinear-verts (en tol / d pts new i n closed)
  "删除多段线冗余共线顶点（连续三点共线时删除中间点）"
  "删除的顶点数；nil=图元已退化被删除；0=无变化"
  "(at-purge:rm-collinear-verts en 0.001)"
  (setq d (entget en))
  (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d))
        n (length pts))
  (if (< n 3)
      0
      (progn
        (setq closed (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d))))))
        (setq new (list (car pts)))
        (setq i 0)
        (repeat (1- n)
          (setq i (1+ i))
          (if (or (= i (1- n))
                  (not (at-purge:collinear-p
                        (car (reverse new))
                        (nth i pts)
                        (if (and closed (= i (1- n)))
                            (car pts)
                            (nth (1+ i) pts))
                        tol)))
              (setq new (cons (nth i pts) new))))
        (if (< (length new) 2)
            (progn
              (entdel en)
              nil)
            (if (equal (reverse new) pts)
                0
                (progn
                  (setq d (vl-remove-if-not '(lambda (x) (not (= (car x) 10))) d))
                  (entmod (append d (mapcar '(lambda (p) (cons 10 p)) new)))
                  (entupd en)
                  (- (length pts) (length new))))))))

;; 合并同一直线上重叠/相接的线段
;; lines:((start end ent) ...)，返回 ((p1 p2 保留ent|nil 删除ent列表) ...)

(defun @purge:union-line-group (lines tol / lgroups g s a0 d ivs merged m segs n s2 res)
  "合并同一直线上重叠/相接的线段（同一属性组内）"
  "((p1 p2 保留ent|nil 删除ent列表) ...)，保留ent 为 nil 表示需新建"
  "(@purge:union-line-group '((0 0 0) (1 0 0) en) 0.001)"
  (setq lgroups nil)
  (foreach s lines
    (setq g (vl-some
             '(lambda (x)
                (@purge:same-line-p (car x) (cadr x) (car s) (cadr s) tol))
             lgroups))
    (if g
        (setq lgroups (subst (cons s g) g lgroups))
        (setq lgroups (cons (list s) lgroups))))
  (setq res nil)
  (foreach g lgroups
    (setq a0 (caar g)
          d (@purge:unit-vec (caar g) (cadar g)))
    (if d
        (progn
          (setq ivs nil)
          (foreach s g
            (if (> (@purge:proj a0 d (car s)) (@purge:proj a0 d (cadr s)))
                (setq ivs (cons (list (@purge:proj a0 d (cadr s))
                                       (@purge:proj a0 d (car s))
                                       (caddr s))
                                ivs))
                (setq ivs (cons (list (@purge:proj a0 d (car s))
                                       (@purge:proj a0 d (cadr s))
                                       (caddr s))
                                ivs))))
          (setq ivs (vl-sort ivs '(lambda (x y) (< (car x) (car y)))))
          (setq merged nil)
          (foreach m ivs
            (if (and merged
                     (<= (car m) (+ (cadr (car merged)) tol)))
                (setq merged (cons (list (caar merged)
                                         (max (cadr (car merged)) (cadr m))
                                         (caddr (car merged)))
                                    (cdr merged)))
                (setq merged (cons (list (car m) (cadr m) (caddr m)) merged))))
          (foreach m (reverse merged)
            (setq segs (vl-remove-if-not
                        '(lambda (iv)
                           (and (>= (car iv) (- (car m) tol))
                                (<= (cadr iv) (+ (cadr m) tol))))
                        ivs))
            (setq n (length segs))
            (if (and (= n 1)
                     (= (car m) (car (car segs)))
                     (= (cadr m) (cadr (car segs))))
                (progn
                  (setq s2 (vl-some
                            '(lambda (x2) (eq (caddr x2) (caddr (car segs))))
                            g))
                  (setq res (cons (list (car s2) (cadr s2) (caddr s2) nil) res)))
                (setq res (cons
                           (list
                            (list (+ (car a0) (* (car m) (car d)))
                                  (+ (cadr a0) (* (car m) (cadr d)))
                                  0.0)
                            (list (+ (car a0) (* (cadr m) (car d)))
                                  (+ (cadr a0) (* (cadr m) (cadr d)))
                                  0.0)
                            nil
                            (mapcar 'caddr segs))
                           res)))))
        (princ (strcat "at-purge:union-lines: 退化线段已忽略 "
                       (princ (car (car g)))))))
  (reverse res))

;; 按策略从合并组的线段中选取保留属性的源图元

(defun @purge:pick-attr-ent (ents policy / best bl fd d len)
  "按属性保留策略从线段图元列表 ents 中选取提供属性的源图元
   policy：\"first\"=首条；\"longest\"=最长；其他=首条"
  "图元名或 nil"
  "(@purge:pick-attr-ent (list en1 en2) \"longest\")"
  (if (equal (strcase (if (p:stringp policy) policy "first")) "LONGEST")
      (progn
        (setq best nil bl -1.0)
        (foreach e ents
          (if (and e (setq fd (entget e)))
              (progn
                (setq d (distance (cdr (assoc 10 fd)) (cdr (assoc 11 fd))))
                (if (> d bl)
                    (setq bl d best e)))))
        (if best best (car ents)))
      (car ents)))

;; AI 入口：合并重线

(defun at-purge:ai-union-lines
  (ss tol policy / tol i en d r lines key group rv first-ent fd del n-merged n-verts n-del
                            cross same-key ent-key src)
  "AI 入口：合并重线：重叠共线的线段合并为一条 + 多段线删除冗余共线顶点
   ss：选择集或图元列表，nil=全图；tol：容差（nil 用 0.001）
   policy：属性差异保留策略：
     nil/\"same\"=仅合并同层同色同线型（默认，兼容原行为）
     \"first\"=忽略属性差异合并，保留合并组首条线段的属性
     \"longest\"=忽略属性差异合并，保留合并组最长线段的属性"
  "统计关联表 ((:merged . n) (:verts . n) (:deleted . n))：
     :merged=发生合并的线段组数，:verts=删除了冗余共线顶点的多段线数，
     :deleted=被删除的源线段总数（无图元可处理时返回 nil）"
  "(at-purge:ai-union-lines nil 0.001 \"longest\")"
  (if (or (null tol) (< tol 0))
      (setq tol 0.001))
  (if (null policy)
      (setq policy "same")
      (if (not (p:stringp policy))
          (setq policy (symbol-name policy))))
  (setq policy (strcase (vl-string-trim " \t" policy)))
  (setq cross (member policy '("FIRST" "LONGEST")))
  (if (null ss)
      (setq ss (ssget "_X"))
      (if (listp ss)
          (setq ss (pickset:from-list ss))))
  (if (null ss)
      (progn
        (princ "at-purge:ai-union-lines: 无图元")
        nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq n-merged 0 n-verts 0 n-del 0)
        ;; 1. 多段线删除冗余共线顶点
        (repeat (setq i (sslength ss))
          (setq i (1- i))
          (if (and (setq en (ssname ss i))
                   (setq d (entget en))
                   (wcmatch (cdr (assoc 0 d)) "LWPOLYLINE,POLYLINE"))
              (if (null (setq r (at-purge:rm-collinear-verts en tol)))
                  (setq n-del (1+ n-del))
                  (if (and r (> r 0))
                      (setq n-verts (1+ n-verts))))))
        ;; 2. 合并重叠共线的 LINE
        ;;    policy=first/longest 时不按属性分组（全部归入同一组），
        ;;    合并后按策略从组内线段选取属性源图元。
        (setq lines nil)
        (repeat (setq i (sslength ss))
          (setq i (1- i))
          (if (and (setq en (ssname ss i))
                   (setq d (entget en))
                   (wcmatch (cdr (assoc 0 d)) "LINE"))
              (progn
                (setq ent-key (list (cdr (assoc 8 d))
                                    (cdr (assoc 62 d))
                                    (cdr (assoc 6 d)))
                      key (if cross '("__ALL__") ent-key))
                (setq lines (cons
                             (cons key
                                   (list ent-key
                                         (cdr (assoc 10 d))
                                         (cdr (assoc 11 d))
                                         en))
                             lines)))))
        (foreach key (at-purge:uniq (mapcar 'car lines))
          (setq group (vl-remove-if-not '(lambda (x) (equal (car x) key)) lines))
          ;; group 元素：(key ent-key p1 p2 en)，传给 union-line-group 用 (p1 p2 en)
          (foreach rv (@purge:union-line-group
                       (mapcar '(lambda (x) (list (caddr x) (cadddr x) (nth 4 x))) group)
                       tol)
            (if (caddr rv)
                nil
                (progn
                  (if cross
                      (setq src (@purge:pick-attr-ent (cadddr rv) policy))
                      (setq src (car (cadddr rv))))
                  (setq first-ent (if src src (car (cadddr rv)))
                        fd (entget first-ent))
                  (foreach del (cadddr rv)
                    (entdel del))
                  (setq n-del (+ n-del (length (cadddr rv))))
                  (entmakex (vl-remove nil
                                       (list '(0 . "LINE")
                                             '(100 . "AcDbEntity")
                                             '(100 . "AcDbLine")
                                             (cons 10 (car rv))
                                             (cons 11 (cadr rv))
                                             (assoc 8 fd)
                                             (assoc 62 fd)
                                             (assoc 6 fd)
                                             (assoc 48 fd)
                                             (assoc 49 fd)
                                             (assoc 370 fd))))
                  (setq n-merged (1+ n-merged))))))
        (command "_.UNDO" "End")
        (list (cons '(:merged) n-merged)
              (cons '(:verts) n-verts)
              (cons '(:deleted) n-del)))))

;; 交互命令：合并重线

(defun c:union-lines (/ ss policy res)
  "合并重线：重叠/相接共线线段合并为一条 + 多段线删除冗余共线顶点
   选择线段后可选属性差异合并策略（仅同属性/保留首条/保留最长）；
   回车空选 = 全图忽略属性差异合并（保留合并组首条线段属性）"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:union-lines)"
  (prompt "\n选择要合并的线段（回车=全图并忽略属性差异）：")
  (setq ss (ssget))
  (if (null ss)
      (setq policy "first")
      (progn
        (setq policy (getkword "\n不同属性线段 [仅同属性(s)/保留首条(f)/保留最长(l)] <仅同属性>："))
        (setq policy (cond
                       ((null policy) "same")
                       ((= (strcase policy) "F") "first")
                       ((= (strcase policy) "L") "longest")
                       (t "same")))))
  (if (setq res (at-purge:ai-union-lines ss nil policy))
      (princ (strcat "\n合并完成：" (vl-princ-to-string res))))
  (princ))

(defun at-purge:split-str (str seps / res cur i n c)
  "按分隔符集合拆分字符串（seps 中任一字符都算分隔符），忽略空段"
  "字符串列表"
  "(at-purge:split-str \"a,b;c\" \",;\")"
  (setq res '() cur "" i 1 n (strlen str))
  (while (<= i n)
    (setq c (substr str i 1))
    (if (vl-string-search c seps)
        (progn
          (if (/= cur "") (setq res (append res (list cur))))
          (setq cur ""))
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (append res (list cur))))
  res)

(defun at-purge:uniq (lst / res x)
  "列表去重（保持首次出现顺序）"
  "新列表"
  "(at-purge:uniq '(1 2 1 3))"
  (setq res '())
  (foreach x lst
    (if (not (member x res)) (setq res (append res (list x)))))
  res)
