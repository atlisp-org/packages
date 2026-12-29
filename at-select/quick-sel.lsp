;;------------------------=={ Quick / Getsel / Chain / Touch Selection }==-----------;;
;;  at-select 补充选择功能（对应 iMini 的 quick选择易/获得选择集/链式/触碰选择）：
;;   - quick  快速选择：按过滤表达式（图层=墙,块=门*,颜色=1）快速选择
;;             支持 线型/线宽/半径/直径/样式、值内 | OR、顶层 ; OR、!= 取反
;;   - getsel 获得选择集：过滤表达式另支持 类型=LINE
;;   - chain  链式选择：从一条线出发，沿首尾相接的链递归扩展（容差参数）
;;   - touch  触碰选择：选中实体，自动选中与其相交或端点相接的所有实体（递归扩展）
;;  quick/getsel 共用过滤引擎 @select:filter-ss。
;;  AI 入口（无交互）：at-select:ai-quick / ai-getsel / ai-chain / ai-touch
;;----------------------------------------------------------------------;;

;; 排除 关闭/冻结/锁定 图层的 ssget 过滤片段

(defun @select:excl-layer-filter (/ df ex)
  "生成排除关闭/冻结/锁定图层的 ssget 过滤片段"
  "列表（可拼入 ssget 过滤），无排除图层返回 nil"
  "(@select:excl-layer-filter)"
  (while (setq df (tblnext "layer" (not df)))
    (if (or (minusp (cdr (assoc 62 df)))
            (< 0 (logand 5 (cdr (assoc 70 df)))))
        (setq ex (cons (cons 8 (@select:chain-escape-wildcards (cdr (assoc 2 df)))) ex))))
  (if ex
      (append '(-4 . "<NOT") '(-4 . "<OR") ex '(-4 . "OR>") '(-4 . "NOT>"))
      nil))

;; 图中所有曲线实体（排除关闭/冻结/锁定图层上的图元）

(defun @select:curve-entlist (/ ss res)
  "列出图中所有曲线实体（LINE/ARC/CIRCLE/LWPOLYLINE/POLYLINE/SPLINE/ELLIPSE）"
  "ename 列表，无则 nil"
  "(@select:curve-entlist)"
  (if (setq ss (ssget "_X" (append
                            (list '(-4 . "<OR")
                                  '(0 . "LINE,ARC,CIRCLE,LWPOLYLINE,POLYLINE,SPLINE,ELLIPSE")
                                  '(-4 . "OR>")))
                          (@select:excl-layer-filter)))
      (setq res (vl-remove-if-not 'vlax-curve-is-curve (pickset:to-list ss))))
  (if res res nil))

;;--------------------------=={ 过滤引擎 }==---------------------------------;;

;; 过滤键名 -> dxf 组码

(defun @select:filter-code (key / k)
  "把过滤键名映射为 dxf 组码。支持 图层/块/颜色/类型/线型/线宽(宽度)/半径/直径/样式（兼容英文，不区分大小写）"
  "组码（整数），未知键名返回 nil；直径返回伪组码 -1002"
  "(@select:filter-code \"图层\") => 8"
  (setq k (strcase (vl-string-trim " \t" key)))
  (cond
    ((member k '("图层" "层" "LAYER")) 8)
    ((member k '("块" "BLK" "BLOCK")) 2)
    ((member k '("颜色" "COLOR" "COL")) 62)
    ((member k '("类型" "TYPE")) 0)
    ((member k '("线型" "线形" "LINETYPE" "LTYPE")) 6)
    ((member k '("线宽" "宽度" "LINEWEIGHT" "WIDTH" "LW")) 370)
    ((member k '("半径" "RADIUS")) 40)
    ((member k '("直径" "DIAMETER")) -1002)
    ((member k '("样式" "文字样式" "文样" "STYLE")) 7)))

;; 解析过滤表达式为条件列表

(defun @select:parse-filter (str / parts grps gstr lst tok pos neg key code val acc last-type)
  "解析过滤表达式。
   键：图层/块/颜色/类型/线型/线宽(宽度)/半径/直径/样式（兼容英文）。
   多条件 AND 用逗号分隔；值内 OR 用 |（如 图层=墙|门）；
   顶层 OR 用分号分隔（如 图层=墙,颜色=1;类型=CIRCLE）；
   取反用 != 或 <>（或键前加 !），如 图层!=墙。
   类型/颜色 仍支持逗号续接多值。"
  "((组码 . 值) ...)，顶层 OR 时为 (\"OR\" 组1 组2 ...)，空/无有效条件返回 nil"
  "(@select:parse-filter \"图层=墙,颜色=1\") => ((8 . \"墙\") (62 . \"1\"))"
  (if (and str (/= "" (vl-string-trim " \t" str)))
      (progn
        (setq parts (at-select:split-str (vl-string-subst ";" "；" str) ";"))
        (foreach gstr parts
          (if (or (vl-string-search "=" gstr) (vl-string-search "<>" gstr))
              (progn
                (setq lst (at-select:split-str (vl-string-subst "，" "," gstr) ",")
                      acc nil
                      last-type nil)
                (foreach tok lst
                  (setq pos nil neg nil key nil val nil)
                  (cond
                    ((setq pos (vl-string-search "!=" tok))
                     (setq key (substr tok 1 pos)
                           val (substr tok (+ pos 3))
                           neg T))
                    ((setq pos (vl-string-search "<>" tok))
                     (setq key (substr tok 1 pos)
                           val (substr tok (+ pos 3))
                           neg T))
                    ((setq pos (vl-string-search "=" tok))
                     (setq key (substr tok 1 pos)
                           val (substr tok (+ pos 2)))))
                  (if key
                      (progn
                        (setq key (vl-string-trim " \t" key)
                              val (vl-string-trim " \t" val))
                        (if (and (> (strlen key) 0) (= "!" (substr key 1 1)))
                            (setq key (vl-string-trim " \t" (substr key 2))
                                  neg T))
                        (setq code (@select:filter-code key))
                        (if code
                            (progn
                              (if neg
                                  (setq acc (cons (list code val T) acc))
                                  (setq acc (cons (cons code val) acc)))
                              (setq last-type (or (= code 0) (= code 62))))
                            (setq last-type nil)))
                      (if last-type
                          (setq acc (mapcar
                                     '(lambda (x)
                                        (if (member (car x) '(0 62))
                                            (if (listp (cdr x))
                                                (list (car x) (strcat (cadr x) "," (vl-string-trim " \t" tok)) (caddr x))
                                                (cons (car x) (strcat (cdr x) "," (vl-string-trim " \t" tok))))
                                            x))
                                     acc)))))
                (if acc (setq grps (cons (reverse acc) grps))))))
        (if grps
            (progn
              (setq grps (reverse grps))
              (if (= (length grps) 1)
                  (car grps)
                  (cons "OR" grps)))
            nil))
      nil))

;; 颜色值解析：支持 "1,3,5" 与 "1/3/5"

(defun @select:color-values (str / lst res n)
  "把颜色号字符串（逗号或斜杠分隔）解析为整数表。"
  "整数表，空/非法返回 nil"
  "(@select:color-values \"1,3,5\") => (1 3 5)"
  (if (and str (/= "" (setq str (vl-string-trim " \t" str))))
      (progn
        (setq lst (at-select:split-str (vl-string-translate "/" "," str) ","))
        (foreach tok lst
          (setq n (atoi tok))
          (if (and (> n 0) (<= n 255))
              (setq res (cons n res))))
        (if res (reverse res)))))

;; 单图元颜色匹配（随层解析到图层色）

(defun @select:color-match-p (ent colors bylayerp / d c)
  "判断图元颜色是否命中：bylayerp 时只匹配随层图元；否则按实际颜色（随层解析）匹配 colors。"
  "T 或 nil"
  "(@select:color-match-p en '(1 3) nil)"
  (setq d (entget ent))
  (cond
    (bylayerp
     (null (assoc 62 d)))
    ((null colors) nil)
    (t
     (setq c (entity:get-color ent))
     (if (not (numberp c)) (setq c 7))
     (member (abs c) colors))))

;; 数值条件匹配：支持 10、>=10、>10、<=10、<10、10~20（带 1e-6 容差）

(defun @select:num-match-p (actual expr / tol s n parts a b)
  "判断数值 actual 是否满足数值表达式 expr（10 / >=10 / >10 / <=10 / <10 / 10~20）。"
  "T 或 nil"
  "(@select:num-match-p 12.0 \">=10\")"
  (if (and (numberp actual) expr (= (type expr) 'STR))
      (progn
        (setq tol 1e-6
              s (vl-string-trim " \t" expr))
        (cond
          ((= "" s) nil)
          ((and (>= (strlen s) 2) (= ">=" (substr s 1 2)))
           (>= actual (- (atof (substr s 3)) tol)))
          ((and (>= (strlen s) 2) (= "<=" (substr s 1 2)))
           (<= actual (+ (atof (substr s 3)) tol)))
          ((= ">" (substr s 1 1))
           (> actual (+ (atof (substr s 2)) tol)))
          ((= "<" (substr s 1 1))
           (< actual (- (atof (substr s 2)) tol)))
          ((= "=" (substr s 1 1))
           (setq n (atof (substr s 2)))
           (<= (abs (- actual n)) tol))
          ((vl-string-search "~" s)
           (setq parts (at-select:split-str s "~"))
           (if (= (length parts) 2)
               (progn
                 (setq a (atof (car parts))
                       b (atof (cadr parts)))
                 (if (> a b) (setq s a a b b s))
                 (and (>= actual (- a tol)) (<= actual (+ b tol))))))
          (t
           (setq n (atof s))
           (<= (abs (- actual n)) tol))))))

;; 单条件匹配（支持值内 OR 与取反）

(defun @select:cond-match-p (ent x / code val neg d act alts alt hit byp colors ctr)
  "判断单个过滤条件 x 是否匹配图元 ent（支持值内 | OR、!= 取反、数值范围）。"
  "T 或 nil"
  "(@select:cond-match-p en '(40 \">=10\"))"
  (setq code (car x)
        neg (if (listp (cdr x)) (caddr x) nil)
        val (if (listp (cdr x)) (cadr x) (cdr x))
        d (entget ent)
        alts (at-select:split-str (vl-string-translate "｜" "|" val) "|")
        hit nil)
  (foreach alt alts
    (setq alt (vl-string-trim " \t" alt))
    (if (not hit)
        (cond
          ((= code 62)
           (setq byp (wcmatch (strcase alt) "*BYLAYER*,*随层*")
                 colors (if byp nil (@select:color-values alt)))
           (if (and (not byp) colors (@select:color-match-p ent colors nil))
               (setq hit T))
           (if (and byp (@select:color-match-p ent nil T))
               (setq hit T)))
          ((= code 0)
           (setq act (cdr (assoc 0 d)))
           (if (and act (wcmatch (strcase act) (strcase alt)))
               (setq hit T)))
          ((= code 6)
           (setq act (cdr (assoc 6 d)))
           (if (null act) (setq act "BYLAYER"))
           (if (wcmatch (strcase act) (strcase alt))
               (setq hit T)))
          ((= code 370)
           (setq act (cdr (assoc 370 d)))
           (if (null act) (setq act -1))
           (setq ctr (strcase alt))
           (cond
             ((member ctr '("BYLAYER" "随层")) (setq alt "-1"))
             ((member ctr '("BYBLOCK" "随块")) (setq alt "-2"))
             ((member ctr '("DEFAULT" "默认")) (setq alt "-3")))
           (if (@select:num-match-p act alt) (setq hit T)))
          ((= code 40)
           (setq act (cdr (assoc 40 d)))
           (if (and (numberp act) (@select:num-match-p act alt))
               (setq hit T)))
          ((= code -1002)
           (setq act (cdr (assoc 40 d)))
           (if (and (numberp act) (@select:num-match-p (* 2.0 act) alt))
               (setq hit T)))
          (t
           (setq act (cdr (assoc code d)))
           (if (and act (wcmatch (strcase (if (= (type act) 'STR) act (vl-princ-to-string act)))
                                 (strcase alt)))
               (setq hit T))))))
  (if neg (not hit) hit))

;; 单图元是否满足全部过滤条件（AND，支持顶层 OR）

(defun @select:filter-match (ent conds / res hit grp)
  "判断图元是否满足过滤条件（AND；顶层 OR 组为 (\"OR\" 组1 组2)；通配符、值内 OR、取反、颜色多值与随层）"
  "T 或 nil"
  "(@select:filter-match en '((8 . \"墙\") (62 . \"1,3\")))"
  (cond
    ((null conds) T)
    ((and (listp conds) (equal (car conds) "OR"))
     (setq res nil)
     (foreach grp (cdr conds)
       (setq hit T)
       (foreach x grp
         (if (not (@select:cond-match-p ent x)) (setq hit nil)))
       (if hit (setq res T)))
     res)
    (t
     (setq hit T)
     (foreach x conds
       (if (not (@select:cond-match-p ent x)) (setq hit nil)))
     hit)))

;; 在给定选择集（nil=全图）中按过滤表达式筛选

(defun @select:filter-ss (ss filter / res en conds)
  "在给定选择集（nil 表示全图，也可传 ename 列表）中按过滤表达式筛选"
  "ename 列表，无匹配返回 nil"
  "(@select:filter-ss (ssget \"_X\") \"图层=墙,颜色=1\")"
  (if (p:picksetp ss)
      (setq ss (pickset:to-list ss)))
  (if (null ss)
      (setq ss (pickset:to-list (ssget "_X"))))
  (setq conds (@select:parse-filter filter))
  (setq res nil)
  (foreach en ss
    (if (@select:filter-match en conds)
        (setq res (cons en res))))
  (if res (reverse res) nil))

;; AI 入口：快速选择

(defun at-select:ai-quick (filter / res)
  "AI 入口：按过滤表达式快速选择。
   键：图层/块/颜色/类型/线型/线宽(宽度)/半径/直径/样式；多条件 AND，值内 OR 用 |，
   顶层 OR 用 ;，取反用 != 或 <>；通配符；颜色支持多值 1,3 与 bylayer/随层。
   filter：过滤表达式，nil 表示全图"
  "ename 列表（filter 为 nil 时返回全图图元）；无匹配图元时返回 nil"
  "(at-select:ai-quick \"图层=墙,颜色=1\")"
  (if (null filter)
      (pickset:to-list (ssget "_X"))
      (progn
        (setq res (@select:filter-ss nil filter))
        (if res res nil))))

;; AI 入口：获得选择集（支持 类型=LINE）

(defun at-select:ai-getsel (filter / res)
  "AI 入口：按过滤表达式获得选择集（同 quick 语法，类型/颜色值支持逗号续接多值）。
   filter：过滤表达式，nil 表示全图"
  "ename 列表，失败返回 nil"
  "(at-select:ai-getsel \"类型=LINE,ARC,图层=墙\")"
  (setq res (at-select:ai-quick filter))
  (if res res nil))

;; 交互命令：快速选择

(defun c:quick-sel (/ filter ss res)
  "快速选择：输入过滤表达式（图层=墙,块=门*,颜色=1|3,线型=Continuous,半径=>=10）选择匹配图元"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:quick-sel)"
  (prompt "\n输入过滤表达式（图层=墙,块=门*,颜色=1；!= 取反，| 值内 OR，; 顶层 OR）：")
  (if (setq filter (getstring t "过滤表达式："))
      (progn
        (setq ss (ssget))
        (if (null ss)
            (setq ss (ssget "_X")))
        (if (setq res (@select:filter-ss ss filter))
            (progn
              (sssetfirst nil (pickset:from-list res))
              (princ (strcat "\n已选择 " (itoa (length res)) " 个图元")))
            (princ "\n没有匹配的图元"))))
  (princ))

;; 交互命令：获得选择集

(defun c:getsel (/ filter ss res)
  "获得选择集：按过滤表达式获得选择集（支持 类型=LINE）"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:getsel)"
  (prompt "\n输入过滤表达式（图层=墙,块=门*,颜色=1,类型=LINE；!= 取反，| 值内 OR，; 顶层 OR）：")
  (if (setq filter (getstring t "过滤表达式："))
      (progn
        (setq ss (ssget))
        (if (null ss)
            (setq ss (ssget "_X")))
        (if (setq res (@select:filter-ss ss filter))
            (progn
              (sssetfirst nil (pickset:from-list res))
              (princ (strcat "\n已选择 " (itoa (length res)) " 个图元")))
            (princ "\n没有匹配的图元"))))
  (princ))

;--------------------------=={ 候选缓存与空间索引 }==---------------------;;

(setq *select:curve-cache* nil)

(defun @select:clear-curve-cache ()
  "清空会话级曲线候选缓存（图元修改后如需立即生效可手动调用）"
  "nil"
  "(@select:clear-curve-cache)"
  (setq *select:curve-cache* nil))

(defun @select:drawing-sig (/ ss)
  "生成图形身份与图元数量签名，用于判断候选缓存是否失效（增删图元/切换图纸会变化）"
  "签名列表"
  "(@select:drawing-sig)"
  (list (getvar "DWGNAME")
        (getvar "DWGPREFIX")
        (entlast)
        (getvar "HANDSEED")
        (if (setq ss (ssget "_X")) (sslength ss) 0)))

(defun @select:pts-bbox (pts / p x y mnx mny mxx mxy)
  "计算点列表的 XY 包围盒"
  "(minx miny maxx maxy)，空表返回 nil"
  "(@select:pts-bbox '((0 0 0) (1 2 0)))"
  (foreach p pts
    (setq x (car p) y (cadr p))
    (if mnx
        (setq mnx (min mnx x) mny (min mny y)
              mxx (max mxx x) mxy (max mxy y))
        (setq mnx x mny y mxx x mxy y)))
  (if mnx (list mnx mny mxx mxy) nil))

(defun @select:curve-cache (/ sig curves chain touch pts)
  "获取当前图形曲线候选缓存：曲线表、链式端点表、触碰点列表；签名变化时重建"
  "列表 (曲线表 链式端点表 触碰点表)"
  "(@select:curve-cache)"
  (setq sig (@select:drawing-sig))
  (if (and *select:curve-cache*
           (equal sig (car *select:curve-cache*)))
      (cdr *select:curve-cache*)
      (progn
        (setq curves (@select:curve-entlist))
        (foreach en curves
          (setq chain (cons (list (vlax-curve-getstartpoint en)
                                  (vlax-curve-getendpoint en)
                                  en)
                            chain)))
        (foreach en curves
          (setq pts (@select:ent-to-pts en))
          (if pts
              (setq touch (cons (list en pts (@select:pts-bbox pts)) touch))))
        (setq *select:curve-cache*
              (list sig curves (reverse chain) (reverse touch)))
        (cdr *select:curve-cache*))))

(defun @select:mod-pos (n m / r)
  "整数非负取模"
  "0..m-1"
  "(@select:mod-pos -1 8)"
  (setq r (rem n m))
  (if (< r 0) (+ r m) r))

(defun @select:cell-hash (ix iy iz / h)
  "空间分格坐标哈希到 2048 个桶之一"
  "0..2047"
  "(@select:cell-hash 1 2 0)"
  (setq h (+ (* 31 (@select:mod-pos ix 2048))
             (* 37 (@select:mod-pos iy 2048))
             (* 41 (@select:mod-pos iz 2048))))
  (@select:mod-pos h 2048))

(defun @select:pt-cell (pt cell / z)
  "把点映射到指定格宽的三维整数格坐标"
  "列表 (ix iy iz)"
  "(@select:pt-cell '(1.2 2.3 0) 1.0)"
  (setq z (if (caddr pt) (caddr pt) 0.0))
  (list (fix (/ (car pt) cell))
        (fix (/ (cadr pt) cell))
        (fix (/ z cell))))

(defun @select:tree-add (tree key item / k it l r)
  "空间哈希桶树插入（不可变二叉查找树，避免长表线性查找）"
  "更新后的树"
  "(@select:tree-add nil 3 'x)"
  (if (null tree)
      (list key (list item) nil nil)
      (progn
        (setq k (car tree)
              it (cadr tree)
              l (caddr tree)
              r (cadddr tree))
        (cond
          ((= key k) (list k (cons item it) l r))
          ((< key k) (list k it (@select:tree-add l key item) r))
          (t (list k it l (@select:tree-add r key item)))))))

(defun @select:tree-get (tree key / k)
  "取空间哈希某桶图元项列表"
  "图元项列表或 nil"
  "(@select:tree-get nil 3)"
  (if tree
      (progn
        (setq k (car tree))
        (cond
          ((= key k) (cadr tree))
          ((< key k) (@select:tree-get (caddr tree) key))
          (t (@select:tree-get (cadddr tree) key))))
      nil))

(defun @select:tree-items (tree)
  "收集空间哈希树中全部图元项"
  "图元项列表"
  "(@select:tree-items nil)"
  (if tree
      (append (cadr tree)
              (@select:tree-items (caddr tree))
              (@select:tree-items (cadddr tree)))
      nil))

(defun @select:grid-add-cell (grid ix iy iz item)
  "向哈希格树插入图元项"
  "更新后的格树"
  "(@select:grid-add-cell nil 0 0 0 'x)"
  (@select:tree-add grid (@select:cell-hash ix iy iz) item))

(defun @select:grid-add-pt (grid pt item cell / c)
  "把点所在格插入图元项"
  "更新后的格树"
  "(@select:grid-add-pt nil '(0 0 0) 'x 1.0)"
  (setq c (@select:pt-cell pt cell))
  (@select:grid-add-cell grid (car c) (cadr c) (caddr c) item))

(defun @select:grid-near (grid pt cell / c res)
  "取点容差邻域内（27 个相邻格）的全部图元项（按项去重）"
  "图元项列表"
  "(@select:grid-near nil '(0 0 0) 1.0)"
  (setq c (@select:pt-cell pt cell))
  (foreach dx '(-1 0 1)
    (foreach dy '(-1 0 1)
      (foreach dz '(-1 0 1)
        (foreach item (@select:tree-get
                       grid
                       (@select:cell-hash (+ (car c) dx)
                                          (+ (cadr c) dy)
                                          (+ (caddr c) dz)))
          (if (not (member item res))
              (setq res (cons item res)))))))
  res)

;;--------------------------=={ 链式选择 }==---------------------------------;;

(defun @select:chain-from (start-ent tol / data cands grid cell res done frontier
                           p c en other next new-ents)
  "链式选择核心：从 start-ent 两端点出发，沿端点相接（容差 tol）递归扩展整条链
   候选实体使用会话级缓存与端点空间哈希格加速（排除关闭/冻结/锁定图层）
   \"链上 ename 列表（含 start-ent），无效时 nil\"
   \"(@select:chain-from (car (entsel)) 0.001)\""
  (if (vlax-curve-is-curve start-ent)
      (progn
        (setq data (@select:curve-cache)
              cands (cadr data)
              cell (max tol 1.0)
              grid nil)
        (foreach c cands
          (setq grid (@select:grid-add-pt grid (car c) c cell))
          (setq grid (@select:grid-add-pt grid (cadr c) c cell)))
        (setq res (list start-ent)
              done (list start-ent)
              frontier (at-select:uniq
                        (list (vlax-curve-getstartpoint start-ent)
                              (vlax-curve-getendpoint start-ent))))
        (while frontier
          (setq next nil new-ents nil)
          (foreach p frontier
            (foreach c (@select:grid-near grid p cell)
              (setq en (caddr c))
              (if (and (not (member en done))
                       (or (equal (car c) p tol) (equal (cadr c) p tol)))
                  (progn
                    (setq other (if (equal (car c) p tol) (cadr c) (car c)))
                    (setq done (cons en done))
                    (setq new-ents (cons en new-ents))
                    (setq next (cons other next))))))
          (if new-ents
              (setq res (append res new-ents)
                    frontier (at-select:uniq next))
              (setq frontier nil)))
        res)
      nil))

;; AI 入口：链式选择

(defun at-select:ai-chain (start-ent tol /)
  "AI 入口：从给定实体出发，沿首尾相接的链选出整条链。
   start-ent：起始曲线实体；tol：端点容差（nil 或负数用 1e-6）"
  "链上 ename 列表（含起始实体）；start-ent 非曲线实体时返回 nil"
  "(at-select:ai-chain (car (at-select:ai-getsel \"类型=LINE\")) 0.001)"
  (if (or (null tol) (< tol 0))
      (setq tol 1e-6))
  (@select:chain-from start-ent tol))

;;--------------------------=={ 触碰选择 }==---------------------------------;;

;; 点列 -> 线段对列表

(defun @select:pt-segments (pts / res i)
  "点列转线段对列表"
  "((p1 p2) ...)"
  "(@select:pt-segments '((0 0 0) (1 0 0) (1 1 0)))"
  (setq i 0)
  (repeat (1- (length pts))
    (setq res (cons (list (nth i pts) (nth (+ i 1) pts)) res)
          i (1+ i)))
  (reverse res))

;; 点是否在线段上（容差）

(defun @select:pt-on-seg (pt p1 p2 tol / dx dy dd tt cp)
  "判断点是否在线段上（容差内）"
  "T 或 nil"
  "(@select:pt-on-seg '(0.5 0 0) '(0 0 0) '(1 0 0) 1e-6)"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        dd (+ (* dx dx) (* dy dy))
        tt (if (< dd 1e-24)
               0.0
               (/ (+ (* (- (car pt) (car p1)) dx)
                     (* (- (cadr pt) (cadr p1)) dy))
                  dd))
        cp (list (+ (car p1) (* tt dx))
                 (+ (cadr p1) (* tt dy))
                 0.0))
  (and (>= tt -0.01) (<= tt 1.01)
       (< (distance pt cp) (+ tol 1e-9))))

;; 两线段是否相交或端点相接（容差）

(defun @select:seg-intersect (p1 p2 p3 p4 tol / d1 d2 cross r s)
  "判断两线段是否相交或端点相接（容差内）"
  "T 或 nil"
  "(@select:seg-intersect '(0 0 0) '(1 0 0) '(0.5 0.5 0) '(0.5 -0.5 0) 1e-6)"
  (if (or (equal p1 p3 tol) (equal p1 p4 tol)
          (equal p2 p3 tol) (equal p2 p4 tol))
      t
      (progn
        (setq d1 (list (- (cadr p2) (cadr p1)) (- (car p2) (car p1)))
              d2 (list (- (cadr p4) (cadr p3)) (- (car p4) (car p3)))
              cross (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2))))
        (if (< (abs cross) 1e-12)
            (or (@select:pt-on-seg p1 p3 p4 tol)
                (@select:pt-on-seg p2 p3 p4 tol)
                (@select:pt-on-seg p3 p1 p2 tol)
                (@select:pt-on-seg p4 p1 p2 tol))
            (progn
              (setq r (/ (- (* (- (car p3) (car p1)) (cadr d2))
                            (* (- (cadr p3) (cadr p1)) (car d2)))
                        cross)
                    s (/ (- (* (- (car p3) (car p1)) (cadr d1))
                            (* (- (cadr p3) (cadr p1)) (car d1)))
                        cross))
              (and (> r 0.0) (< r 1.0) (> s 0.0) (< s 1.0)))))))

;; 两折线（点列）是否相交或端点相接

(defun @select:plines-intersect (pts1 pts2 tol / s1s s2s)
  "判断两折线（点列）是否相交或端点相接"
  "T 或 nil"
  "(@select:plines-intersect '((0 0 0) (1 0 0)) '((0.5 0.5 0) (0.5 -0.5 0)) 1e-6)"
  (and pts1 pts2
       (progn
         (setq s1s (@select:pt-segments pts1)
               s2s (@select:pt-segments pts2))
         (vl-some
          '(lambda (s1)
             (vl-some
              '(lambda (s2)
                 (@select:seg-intersect (car s1) (cadr s1) (car s2) (cadr s2) tol))
              s2s))
          s1s))))

;; 圆弧/圆采样为折线

(defun @select:sample-arc (c r a1 a2 closed / res i)
  "把圆弧/圆采样 16 段折线（闭环时首点追加到末尾）"
  "点列表"
  "(@select:sample-arc '(0 0 0) 10.0 0.0 pi t)"
  (repeat 16
    (setq res (cons (polar c r (+ a1 (* (/ (length res) 15.0) (- a2 a1)))) res)))
  (reverse (if closed (append res (list (car res))) res)))

;; 实体转点列（非几何实体返回 nil）

(defun @select:ent-to-pts (en / d res i e pts)
  "把实体转换为折线点列（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE），闭环折线首点追加末尾"
  "点列表，非几何实体返回 nil"
  "(@select:ent-to-pts (car (entsel)))"
  (setq i 0)
  (setq d (entget en))
  (cond
    ((= "LINE" (cdr (assoc 0 d)))
     (list (vlax-curve-getstartpoint en) (vlax-curve-getendpoint en)))
    ((= "LWPOLYLINE" (cdr (assoc 0 d)))
     (setq res (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d)))
     (if (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d)))))
         (setq res (append res (list (car res)))))
     res)
    ((= "POLYLINE" (cdr (assoc 0 d)))
     (setq res nil)
     (setq e (entnext en))
     (while (and e (wcmatch (cdr (assoc 0 (entget e))) "VERTEX"))
       (setq res (cons (cdr (assoc 10 (entget e))) res)
             e (entnext e)))
     (setq res (reverse res))
     (if (and (cdr (assoc 70 d)) (= 1 (logand 1 (cdr (assoc 70 d)))))
         (setq res (append res (list (car res)))))
     res)
    ((= "ARC" (cdr (assoc 0 d)))
     (@select:sample-arc
      (cdr (assoc 10 d)) (cdr (assoc 40 d))
      (/ (* (cdr (assoc 50 d)) pi) 180.0)
      (/ (* (cdr (assoc 51 d)) pi) 180.0) nil))
    ((= "CIRCLE" (cdr (assoc 0 d)))
     (@select:sample-arc (cdr (assoc 10 d)) (cdr (assoc 40 d)) 0.0 (* pi 2) t))
    ((wcmatch (cdr (assoc 0 d)) "SPLINE,ELLIPSE")
     (repeat 16
       (setq res (cons (vlax-curve-getPoint en (/ i 15.0)) res)
             i (1+ i)))
     (setq res (reverse res))
     (if (vlax-curve-isClosed en)
         (setq res (append res (list (car res)))))
     res)
    (t nil)))

;; 触碰候选空间哈希格：按 XY 包围盒把候选图元散列到格中

(defun @select:touch-index (maps tol / grid big cell mnx mny mxx mxy bb w h span
                            entry ix1 iy1 ix2 iy2 ix iy)
  "为触碰候选（含点列与包围盒）建立 XY 空间哈希格，超大包围盒图元放入 big 兜底表"
  "列表 (格树 big表 格宽)"
  "(@select:touch-index nil 0.001)"
  (setq grid nil big nil)
  (foreach entry maps
    (setq bb (caddr entry))
    (if bb
        (if mnx
            (setq mnx (min mnx (car bb)) mny (min mny (cadr bb))
                  mxx (max mxx (caddr bb)) mxy (max mxy (cadddr bb)))
            (setq mnx (car bb) mny (cadr bb)
                  mxx (caddr bb) mxy (cadddr bb)))))
  (if (null mnx)
      (list nil nil (max tol 1.0))
      (progn
        (setq w (- mxx mnx)
              h (- mxy mny)
              span (max w h 1e-6)
              cell (max tol (/ span 32.0) 1e-6))
        (foreach entry maps
          (setq bb (caddr entry))
          (if bb
              (progn
                (setq ix1 (fix (/ (car bb) cell))
                      iy1 (fix (/ (cadr bb) cell))
                      ix2 (fix (/ (caddr bb) cell))
                      iy2 (fix (/ (cadddr bb) cell)))
                (if (<= (* (1+ (- ix2 ix1)) (1+ (- iy2 iy1))) 16)
                    (progn
                      (setq ix ix1)
                      (while (<= ix ix2)
                        (setq iy iy1)
                        (while (<= iy iy2)
                          (setq grid (@select:grid-add-cell grid ix iy 0 entry))
                          (setq iy (1+ iy)))
                        (setq ix (1+ ix))))
                    (setq big (cons entry big))))))
        (list grid big cell))))

(defun @select:touch-query (index pts / grid big cell bb ix1 iy1 ix2 iy2
                            res seen item ix iy n)
  "查询与点列包围盒相交的触碰候选（去重）"
  "候选条目列表 (en 点列 包围盒)"
  "(@select:touch-query nil '((0 0 0) (1 0 0)))"
  (setq grid (car index)
        big (cadr index)
        cell (caddr index)
        res nil
        seen nil)
  (foreach item big
    (if (not (member (car item) seen))
        (setq seen (cons (car item) seen)
              res (cons item res))))
  (if grid
      (if (setq bb (@select:pts-bbox pts))
          (progn
            (setq ix1 (fix (/ (car bb) cell))
                  iy1 (fix (/ (cadr bb) cell))
                  ix2 (fix (/ (caddr bb) cell))
                  iy2 (fix (/ (cadddr bb) cell))
                  n (* (1+ (- ix2 ix1)) (1+ (- iy2 iy1))))
            (if (> n 256)
                (foreach item (@select:tree-items grid)
                  (if (not (member (car item) seen))
                      (setq seen (cons (car item) seen)
                            res (cons item res))))
                (progn
                  (setq ix ix1)
                  (while (<= ix ix2)
                    (setq iy iy1)
                    (while (<= iy iy2)
                      (foreach item (@select:tree-get
                                     grid (@select:cell-hash ix iy 0))
                        (if (not (member (car item) seen))
                            (setq seen (cons (car item) seen)
                                  res (cons item res))))
                      (setq iy (1+ iy)))
                    (setq ix (1+ ix))))))))
  res)

;; 触碰选择核心：递归扩展

(defun @select:touch-from (ent tol / data maps index res done frontier next fp cm)
  "触碰选择核心：从 ent 出发，递归选中与其相交或端点相接（容差 tol）的所有曲线实体
   候选实体使用会话级缓存与包围盒空间哈希格加速"
  "ename 列表（含 ent），无效实体返回 nil"
  "(@select:touch-from (car (entsel)) 0.001)"
  (if (vlax-curve-is-curve ent)
      (progn
        (setq data (@select:curve-cache)
              maps (caddr data)
              index (@select:touch-index maps tol)
              res (list ent)
              done (list ent)
              frontier (list (list ent (@select:ent-to-pts ent))))
        (while frontier
          (setq next nil)
          (foreach fp frontier
            (foreach cm (@select:touch-query index (cadr fp))
              (if (and (not (member (car cm) done))
                       (@select:plines-intersect (cadr fp) (cadr cm) tol))
                  (progn
                    (setq done (cons (car cm) done))
                    (setq next (cons cm next))))))
          (setq frontier next))
        (reverse done))
      nil))

;; AI 入口：触碰选择

(defun at-select:ai-touch (ent / tol)
  "AI 入口：选中与给定实体相交或端点相接的所有实体（递归扩展）
   ent：曲线实体；tol：容差（nil 用 0.001）"
  "ename 列表（含 ent），ent 非有效曲线实体时返回 nil"
  "(at-select:ai-touch (car (entsel)) 0.001)"
  (if (or (null tol) (< tol 0))
      (setq tol 0.001))
  (@select:touch-from ent tol))

;; 交互命令：触碰选择

(defun c:touch-sel (/ ent tol mode res)
  "触碰选择：点选一个实体，选择方式支持递归触碰(T)、沿线触碰(F)、
   沿线触碰及范围内(CP)、范围内(WP)，结果高亮并打印数量。"
  "无返回值（交互命令，结果输出到命令行）"
  "(c:touch-sel)"
  (if (setq ent (entsel "\n请选择一个实体："))
      (progn
        (initget "T F CP WP")
        (setq mode (getkword
                    "\n选择方式 [递归触碰(T)/沿线触碰(F)/沿线触碰及范围(CP)/范围内(WP)] <T>: "))
        (if (null mode)
            (setq mode "T")
            (setq mode (strcase mode)))
        (setq tol (getreal "\n触碰容差（回车默认 0.001）："))
        (if (or (null tol) (< tol 0))
            (setq tol 0.001))
        (setq res (if (= mode "T")
                      (@select:touch-from (car ent) tol)
                      (@select:fastsel-core (car ent) mode tol nil)))
        (if res
            (progn
              (sssetfirst nil (pickset:from-list res))
              (princ (strcat "\n已选择 " (itoa (length res)) " 个图元")))
            (princ "\n未找到相关实体"))))
  (princ))

(princ)

(defun at-select:split-str (str seps / res cur i n c)
  "按分隔符集合拆分字符串（seps 中任一字符都算分隔符），忽略空段"
  "字符串列表"
  "(at-select:split-str \"a,b;c\" \",;\")"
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

(defun at-select:uniq (lst / res x)
  "列表去重（保持首次出现顺序）"
  "新列表"
  "(at-select:uniq '(1 2 1 3))"
  (setq res '())
  (foreach x lst
    (if (not (member x res)) (setq res (append res (list x)))))
  res)

;;--------------------------=={ 多色选择 }==---------------------------------;;

(defun at-select:ai-quick-colors (colors sel / cs lst res en)
  "AI 入口：按一个或多个颜色号选择图元（随层色按图层色解析）。
colors：整数表或 \"1,3,5\" 字符串；sel：nil=全图，选择集或 ename 列表。
返回 ename 列表，失败 nil。"
  "ename 列表或 nil"
  "(at-select:ai-quick-colors \"1,3,5\" nil)"
  (setq cs (if (listp colors) colors (@select:color-values colors)))
  (if (null cs)
      nil
      (progn
        (cond
          ((null sel) (setq lst (pickset:to-list (ssget "_X"))))
          ((p:picksetp sel) (setq lst (pickset:to-list sel)))
          ((listp sel) (setq lst sel))
          (t (setq lst nil)))
        (foreach en lst
          (if (@select:color-match-p en cs nil)
              (setq res (cons en res))))
        (if res (reverse res)))))

(defun c:quick-colors (/ *error* undo-open colors ss res op base)
  "按多色选择：输入颜色号 → 选择范围 → 拷贝/移动/删除/仅选择。"
  "无返回值（交互命令）"
  "(c:quick-colors)"
  (defun *error* (msg)
    (if undo-open (command "_.UNDO" "End"))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*取消*")))
        (princ (strcat "\n" msg)))
    (princ))
  (setq undo-open nil)
  (setq colors (getstring t "\n颜色号（如 1,3,5）: "))
  (if (null (@select:color-values colors))
      (princ "\n颜色号无效。")
      (progn
        (prompt "\n选择范围 <全图>: ")
        (setq ss (ssget))
        (setq res (at-select:ai-quick-colors colors ss))
        (if (null res)
            (princ "\n没有匹配的图元。")
            (progn
              (sssetfirst nil (pickset:from-list res))
              (princ (strcat "\n已选择 " (itoa (length res)) " 个图元。"))
              (initget "Copy Move Delete None")
              (setq op (getkword
                         "\n操作 [拷贝(C)/移动(M)/删除(D)/仅选择(N)] <仅选择>: "))
              (cond
                ((= op "Delete")
                 (command "_.UNDO" "Begin")
                 (setq undo-open T)
                 (command "_.erase" (pickset:from-list res) "")
                 (command "_.UNDO" "End")
                 (setq undo-open nil))
                ((or (= op "Copy") (= op "Move"))
                 (setq base (getpoint "\n基点: "))
                 (if base
                     (progn
                       (command "_.UNDO" "Begin")
                       (setq undo-open T)
                       (command (if (= op "Copy") "_.copy" "_.move")
                                (pickset:from-list res) "" base pause)
                       (command "_.UNDO" "End")
                       (setq undo-open nil)))))))))
  (princ))

;;--------------------------=={ fastsel 边界选择（F/CP/WP） }==----------------;;
;; iMini mini_fastsel 选项：
;;   F  沿线触碰（栏选）：实体与边界线相交或触碰
;;   CP 沿线触碰及范围内（交叉多边形）：实体触碰边界或在边界内
;;   WP 范围内（窗口多边形）：实体完全在边界内
;; 判定统一投影到 WCS 的 XY 平面（投影判定），不受视图缩放影响。

(defun @select:proj-2d (pt)
  "把点投影到 XY 平面（去 Z），用于 fastsel 二维投影几何判定。"
  "点 (x y 0.0)"
  "(@select:proj-2d '(1 2 5)) => (1.0 2.0 0.0)"
  (list (float (car pt)) (float (cadr pt)) 0.0))

(defun @select:proj-pts (pts / res p)
  "把点列表逐个投影到 XY 平面。"
  "投影后的点列表"
  "(@select:proj-pts '((0 0 5) (1 1 5)))"
  (setq res nil)
  (foreach p pts
    (if p (setq res (cons (@select:proj-2d p) res))))
  (reverse res))

(defun @select:seg-dist (pt p1 p2 / dx dy dd tt cx cy)
  "点到线段的最近距离（投影判定：求投影参数并夹在 [0,1]）。"
  "实数距离"
  "(@select:seg-dist '(5 2 0) '(0 0 0) '(10 0 0)) => 2.0"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        dd (+ (* dx dx) (* dy dy)))
  (if (< dd 1e-24)
      (distance (@select:proj-2d pt) (@select:proj-2d p1))
      (progn
        (setq tt (/ (+ (* (- (car pt) (car p1)) dx)
                       (* (- (cadr pt) (cadr p1)) dy))
                    dd))
        (if (< tt 0.0) (setq tt 0.0))
        (if (> tt 1.0) (setq tt 1.0))
        (setq cx (+ (car p1) (* tt dx))
              cy (+ (cadr p1) (* tt dy)))
        (distance (list (car pt) (cadr pt) 0.0)
                  (list cx cy 0.0)))))

(defun @select:shape-segs (pts / segs i n p q)
  "点列转相邻线段列表（不足两点返回 nil）。"
  "((p1 p2) ...)"
  "(@select:shape-segs '((0 0 0) (1 0 0) (1 1 0)))"
  (setq n (length pts) i 0)
  (while (< (1+ i) n)
    (setq p (nth i pts)
          q (nth (1+ i) pts))
    (if (and p q) (setq segs (cons (list p q) segs)))
    (setq i (1+ i)))
  (reverse segs))

(defun @select:close-pts (pts / p1 p2)
  "闭合点列：首尾不同时把首点追加到末尾。"
  "点列表"
  "(@select:close-pts '((0 0 0) (1 0 0) (1 1 0)))"
  (if (and pts (cdr pts))
      (progn
        (setq p1 (car pts)
              p2 (car (reverse pts)))
        (if (equal (@select:proj-2d p1) (@select:proj-2d p2) 1e-9)
            pts
            (append pts (list p1))))
      pts))

(defun @select:pt-near-pts (pt pts tol / res)
  "判断点是否触碰/靠近点列（点到线段投影距离 <= tol；单点按点距）。"
  "T 或 nil"
  "(@select:pt-near-pts '(5 0 0) '((0 0 0) (10 0 0)) 1e-6)"
  (if pts
      (if (null (cdr pts))
          (if (<= (distance (@select:proj-2d pt)
                            (@select:proj-2d (car pts)))
                  tol)
              t
              nil)
          (progn
            (setq res nil)
            (foreach s (@select:shape-segs pts)
              (if (and (not res)
                       (<= (@select:seg-dist pt (car s) (cadr s)) tol))
                  (setq res t)))
            res))
      nil))

(defun @select:pt-in-poly (pt pts / x y segs inside p1 p2 y1 y2 x1 x2 xi)
  "射线法判断点是否在闭合多边形内部（不含边界，边界另行判定）。"
  "T 或 nil"
  "(@select:pt-in-poly '(5 5 0) '((0 0 0) (10 0 0) (10 10 0) (0 10 0)))"
  (setq x (car pt)
        y (cadr pt)
        inside nil
        segs (@select:shape-segs (@select:close-pts pts)))
  (foreach s segs
    (setq p1 (car s)
          p2 (cadr s)
          x1 (car p1)
          y1 (cadr p1)
          x2 (car p2)
          y2 (cadr p2))
    (if (or (and (< y1 y) (<= y y2))
            (and (< y2 y) (<= y y1)))
        (progn
          (setq xi (+ x1 (/ (* (- y y1) (- x2 x1)) (- y2 y1))))
          (if (< x xi) (setq inside (not inside))))))
  inside)

(defun @select:pt-in-shape-p (pt pts tol)
  "判断点是否在闭合形状内或边界上（容差 tol）。"
  "T 或 nil"
  "(@select:pt-in-shape-p '(5 5 0) '((0 0 0) (10 0 0) (10 10 0) (0 10 0)) 1e-6)"
  (if pts
      (if (null (cdr pts))
          (if (<= (distance (@select:proj-2d pt)
                            (@select:proj-2d (car pts)))
                  tol)
              t
              nil)
          (if (@select:pt-near-pts pt (@select:close-pts pts) tol)
              t
              (@select:pt-in-poly pt pts)))
      nil))

(defun @select:fastsel-curve-pts (en / typ sp ep res i n t0 t1 p bad)
  "取曲线实体的采样点列（按参数采样，自动处理闭合曲线）；失败回退 ent-to-pts。"
  "点列表或 nil"
  "(@select:fastsel-curve-pts (car (entsel)))"
  (setq typ (cdr (assoc 0 (entget en))))
  (if (= typ "LINE")
      (list (vlax-curve-getstartpoint en) (vlax-curve-getendpoint en))
      (progn
        (setq sp (vl-catch-all-apply 'vlax-curve-getStartParam (list en))
              ep (vl-catch-all-apply 'vlax-curve-getEndParam (list en)))
        (if (or (vl-catch-all-error-p sp)
                (vl-catch-all-error-p ep)
                (null sp) (null ep))
            (@select:ent-to-pts en)
            (progn
              (setq t0 (float sp)
                    t1 (float ep)
                    n 32
                    i 0
                    res nil
                    bad nil)
              (while (and (<= i n) (not bad))
                (setq p (vl-catch-all-apply
                         'vlax-curve-getPointAtParam
                         (list en (+ t0 (* (/ (float i) (float n)) (- t1 t0))))))
                (if (or (vl-catch-all-error-p p) (null p))
                    (setq bad t)
                    (setq res (cons p res)))
                (setq i (1+ i)))
              (if bad
                  (@select:ent-to-pts en)
                  (reverse res)))))))

(defun @select:fastsel-ent-shape (en / d typ pts)
  "取实体用于 fastsel 判定的二维投影形状 (点列 闭合标志)。
   曲线取几何采样点，其他实体取包围盒或参考点。"
  "((x y 0.0) ...) 与 T/nil；无几何返回 nil"
  "(@select:fastsel-ent-shape (car (entsel)))"
  (setq d (entget en))
  (if d
      (progn
        (setq typ (cdr (assoc 0 d)))
        (if (member typ '("LINE" "ARC" "CIRCLE" "LWPOLYLINE" "POLYLINE" "SPLINE" "ELLIPSE"))
            (if (setq pts (@select:proj-pts (@select:fastsel-curve-pts en)))
                (if (and pts (cdr pts))
                    (list pts (equal (car pts) (car (reverse pts)) 1e-6)))
                nil)
            (if (setq pts (@select:fastsel-bbox-pts en))
                (if pts (list pts t))
                (if (setq pts (@select:fastsel-ref-pts en))
                    (list pts nil)
                    nil))))))

(defun @select:fastsel-bbox-pts (en / obj res mn mx rawmn rawmx x1 y1 x2 y2)
  "用 VLA 包围盒取实体二维矩形点列（闭合点列），失败返回 nil。"
  "点列表或 nil"
  "(@select:fastsel-bbox-pts (car (entsel)))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
  (if (or (vl-catch-all-error-p obj) (null obj))
      nil
      (progn
        (setq res (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
        (if (or (vl-catch-all-error-p res) (null mn) (null mx))
            nil
            (progn
              (setq rawmn mn
                    mn (vl-catch-all-apply 'vlax-safearray->list (list rawmn)))
              (if (vl-catch-all-error-p mn)
                  (setq mn (vl-catch-all-apply
                            'vlax-safearray->list
                            (list (vl-catch-all-apply
                                   'vlax-variant-value (list rawmn))))))
              (setq rawmx mx
                    mx (vl-catch-all-apply 'vlax-safearray->list (list rawmx)))
              (if (vl-catch-all-error-p mx)
                  (setq mx (vl-catch-all-apply
                            'vlax-safearray->list
                            (list (vl-catch-all-apply
                                   'vlax-variant-value (list rawmx))))))
              (if (or (vl-catch-all-error-p mn) (vl-catch-all-error-p mx)
                      (null mn) (null mx))
                  nil
                  (progn
                    (setq x1 (float (car mn)) y1 (float (cadr mn))
                          x2 (float (car mx)) y2 (float (cadr mx)))
                    (if (and (< (abs (- x2 x1)) 1e-12)
                             (< (abs (- y2 y1)) 1e-12))
                        (list (list x1 y1 0.0))
                        (list (list x1 y1 0.0)
                              (list x2 y1 0.0)
                              (list x2 y2 0.0)
                              (list x1 y2 0.0)
                              (list x1 y1 0.0))))))))))

(defun @select:fastsel-ref-pts (en / d pts p)
  "取非曲线实体的参考点（组码 10/11），用于无包围盒时的兜底判定。"
  "点列表或 nil"
  "(@select:fastsel-ref-pts (car (entsel)))"
  (setq d (entget en)
        pts nil)
  (foreach code '(10 11)
    (if (setq p (cdr (assoc code d)))
        (if (listp p)
            (setq pts (cons (@select:proj-2d p) pts)))))
  (reverse pts))

(defun @select:shapes-touch-p (s1 s2 tol / pts1 pts2 res)
  "两个投影形状是否相交或触碰（线段相交或顶点到对方线段投影距离 <= tol）。"
  "T 或 nil"
  "(@select:shapes-touch-p '(((0 0 0) (10 0 0)) nil) '(((5 -1 0) (5 1 0)) nil) 1e-6)"
  (setq pts1 (car s1) pts2 (car s2) res nil)
  (if (and pts1 pts2)
      (progn
        (foreach a (@select:shape-segs pts1)
          (foreach b (@select:shape-segs pts2)
            (if (and (not res)
                     (@select:seg-intersect (car a) (cadr a)
                                            (car b) (cadr b) tol))
                (setq res t))))
        (if (not res)
            (foreach p pts1
              (if (and (not res) (@select:pt-near-pts p pts2 tol))
                  (setq res t))))
        (if (not res)
            (foreach p pts2
              (if (and (not res) (@select:pt-near-pts p pts1 tol))
                  (setq res t))))
        res)
      nil))

(defun @select:shape-any-inside-p (shape boundary tol / res p)
  "形状是否至少有一个顶点或中点位于闭合边界内/边界上。"
  "T 或 nil"
  "(@select:shape-any-inside-p '(((5 5 0) (6 6 0)) nil) '((0 0 0) (10 0 0) (10 10 0) (0 10 0) (0 0 0)) 1e-6)"
  (setq res nil)
  (foreach p (car shape)
    (if (and (not res)
             (@select:pt-in-shape-p p (car boundary) tol))
        (setq res t)))
  (if (not res)
      (foreach s (@select:shape-segs (car shape))
        (if (not res)
            (if (@select:pt-in-shape-p
                 (list (* 0.5 (+ (car (car s)) (car (cadr s))))
                       (* 0.5 (+ (cadr (car s)) (cadr (cadr s))))
                       0.0)
                 (car boundary) tol)
                (setq res t)))))
  res)

(defun @select:shape-fully-inside-p (shape boundary tol / res p f p1 p2)
  "形状是否完全位于闭合边界内或边界上（顶点与线段 1/4、1/2、3/4 点均在内）。"
  "T 或 nil"
  "(@select:shape-fully-inside-p '(((2 2 0) (3 2 0)) nil) '((0 0 0) (10 0 0) (10 10 0) (0 10 0) (0 0 0)) 1e-6)"
  (setq res t)
  (foreach p (car shape)
    (if (not (@select:pt-in-shape-p p (car boundary) tol))
        (setq res nil)))
  (if res
      (foreach s (@select:shape-segs (car shape))
        (if res
            (progn
              (setq p1 (car s) p2 (cadr s))
              (foreach f '(0.25 0.5 0.75)
                (if res
                    (if (not (@select:pt-in-shape-p
                              (list (+ (* (- 1.0 f) (car p1)) (* f (car p2)))
                                    (+ (* (- 1.0 f) (cadr p1)) (* f (cadr p2)))
                                    0.0)
                              (car boundary) tol))
                        (setq res nil))))))))
  res)

(defun @select:fastsel-cands (curve filter / ss ex lst)
  "列出 fastsel 候选实体（排除关闭/冻结/锁定图层与边界曲线自身）。"
  "ename 列表或 nil"
  "(@select:fastsel-cands (car (entsel)) nil)"
  (setq ex (@select:excl-layer-filter))
  (setq ss (cond
             (filter (if ex (ssget "_X" (append filter ex)) (ssget "_X" filter)))
             (ex (ssget "_X" ex))
             (t (ssget "_X"))))
  (setq lst (pickset:to-list ss))
  (if (eq 'ENAME (type curve))
      (setq lst (vl-remove-if '(lambda (x) (eq x curve)) lst)))
  (if lst lst nil))

(defun @select:fastsel-boundary (curve mode / sh pts)
  "把边界曲线 ename 或点列表规范化为投影点列；CP/WP 自动闭合。"
  "点列表或 nil"
  "(@select:fastsel-boundary (car (entsel)) \"CP\")"
  (setq pts nil)
  (cond
    ((eq 'ENAME (type curve))
     (if (setq sh (@select:fastsel-ent-shape curve))
         (setq pts (car sh))))
    ((and curve (listp curve) (listp (car curve)))
     (setq pts (@select:proj-pts curve))))
  (if (and pts (< (length pts) 2))
      (setq pts nil))
  (if pts
      (if (member mode '("CP" "WP"))
          (if (< (length pts) 3)
              nil
              (@select:close-pts pts))
          (if (member mode '("F"))
              pts
              (@select:close-pts pts)))
      nil))

(defun @select:fastsel-core (curve mode tol filter / m bnd res en sh hit)
  "fastsel 核心：按 F/CP/WP 模式与边界曲线做投影几何判定。"
  "ename 列表（不含边界曲线），无匹配返回 nil"
  "(@select:fastsel-core (car (entsel)) \"CP\" 0.001 nil)"
  (setq m (strcase (if (eq 'STR (type mode)) mode "F")))
  (cond
    ((member m '("CP" "CROSSING" "CROSS")) (setq m "CP"))
    ((member m '("WP" "WINDOW")) (setq m "WP"))
    ((member m '("F" "FENCE")) (setq m "F"))
    (t (setq m "F")))
  (if (or (null tol) (< tol 0))
      (setq tol 0.001))
  (setq bnd (@select:fastsel-boundary curve m))
  (if (null bnd)
      (progn
        (princ "\nat-select: fastsel 边界无效")
        nil)
      (progn
        (setq res nil)
        (foreach en (@select:fastsel-cands curve filter)
          (if (setq sh (@select:fastsel-ent-shape en))
              (progn
                (setq hit
                      (cond
                        ((= m "F")
                         (@select:shapes-touch-p sh (list bnd nil) tol))
                        ((= m "CP")
                         (if (@select:shapes-touch-p sh (list bnd t) tol)
                             t
                             (@select:shape-any-inside-p sh (list bnd t) tol)))
                        (t
                         (@select:shape-fully-inside-p sh (list bnd t) tol))))
                (if hit (setq res (cons en res))))))
        (if res (reverse res) nil))))

(defun at-select:ai-fastsel (curve mode tol filter / res)
  "AI 入口：fastsel 边界选择（沿线触碰 F / 沿线触碰及范围内 CP / 范围内 WP）。
   curve：边界曲线 ename 或点列表；mode：\"F\" 沿线触碰（栏选）、
   \"CP\" 交叉多边形（触碰边界或在内）、\"WP\" 窗口多边形（完全在内），
   默认 \"F\"，CP/WP 的开放边界自动闭合；
   tol：投影触碰容差（nil 用 0.001）；filter：额外 ssget 过滤表或 nil。
   几何判定投影到 WCS 的 XY 平面，不受视图缩放影响。
   返回 ename 列表（不含边界曲线本身），失败或空返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-fastsel (car (entsel)) \"CP\" 0.001 nil)"
  (setq res (@select:fastsel-core curve mode tol filter))
  (if res res nil))
