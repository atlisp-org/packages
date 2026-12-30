;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'align-all:first 用于 应用包 align-all 的 第一个配置项 first
(@:define-config 'align-all:hangju 2000.0 "排列图素时的默认行距。")
(@:define-config 'align-all:keep-indent nil "对齐后是否保留各行相对首行的 X 缩进。")
(@:define-config 'align-all:liangju 2000.0 "网格对齐时的默认列距。")
(@:define-config 'align-all:cols 0 "网格对齐时每行的列数，0 表示保留原图行列分组。")
;; (@:get-config 'align-all:first) ;; 获取配置顶的值
;; (@:set-config 'align-all:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单
(@:add-menu "创意绘图" "对齐图素" "(align-all:entity)")
(@:add-menu "创意绘图" "对齐图素(网格)" "(align-all:grid)")

(defun align-all:get-insert (dx / typ p10 p11 j72 j73)
  "返回图元的统一对齐基准点。
TEXT/ATTDEF/ATTRIB 有对齐点（组码 11）时以 11 为准；MTEXT 的 11 是方向矢量，
不是对齐点，固定取 10；其余图元取 10。缺少 10 组码时返回 nil。"
  (setq typ (cdr (assoc '0 dx))
        p10 (cdr (assoc '10 dx)))
  (if (member typ '("TEXT" "ATTDEF" "ATTRIB"))
    (progn
      (setq p11 (cdr (assoc '11 dx))
            j72 (if (assoc '72 dx) (cdr (assoc '72 dx)) 0)
            j73 (if (assoc '73 dx) (cdr (assoc '73 dx)) 0))
      (if (and p11
               (or (/= j72 0) (/= j73 0))
               (> (distance p11 '(0.0 0.0 0.0)) 0.0001))
        p11
        p10))
    p10))

;;调整行距hj 支持CAD文字、天正单行和多行文字、图块、属性字、天正标高、天正面积、CAD多重引线、cad表格、cad尺寸
;;keep-rel: nil=交互询问；t=保留各行相对首行的 X 缩进；'no=全部左对齐到首行 X
;;(setq BGhangju nil)
(defun align-all:entity (keep-rel / *error* a all b c e hangju2 keep l m n opt p snap x x0 xyz
                         xyz_new y y0 z dx)
  (defun *error* (msg)  ;错误处理函数
    (pop-var)
    ;; (if snap (setvar "osmode" snap)) ;恢复捕捉
    (if (< 18 (atoi (substr (getvar "acadver") 1 2)))  ;判断CAD版本，高版本用command-s
      (command-s "undo" "e") ;CAD高版本用
      (command "undo" "e") ;低版本用
    )
    ;;(setvar "cmdecho" 1) ;打开命令行提示
    (princ msg))
  (push-var nil)

  (if
    (setq a (ssget
              (list
                (cons 0 "*TEXT,DIMENSION,INSERT,ATTDEF,ACAD_TABLE,TCH_ELEVATION,TCH_SPACE,ACAD_MLEAD"))))
    (progn
      (setq n (sslength a))
      (setq m 0)
      (while (< m n)
        (setq dx (entget (ssname a m)))
        (if (align-all:get-insert dx)
          (setq all (append all (list dx))))
        (setq m (1+ m)))
      (setq n (length all))
      (setq l 0) ;按统一基准点的 y 坐标降序排列
      (setq m 1)
      (while (< l n)
        (setq b (nth l all))
        (while (< m n)
          (setq c (nth m all))
          (if (> (cadr (align-all:get-insert c)) (cadr (align-all:get-insert b)))
            (progn
              (setq all (subst 'aa (nth l all) all))
              (setq all (subst 'bb (nth m all) all))
              (setq all (subst c 'aa all))
              (setq all (subst b 'bb all))
              (setq b c)))
          (setq m (1+ m)))
        (setq l (1+ l))
        (setq m (1+ l)))
      (setq p (align-all:get-insert (car all)))
      ;;(setq hangju2 2000) ;默认行距为2000，自行修改
      (setvar "osmode" 16383)
      (setq hangju2 (getdist
                      (strcat
                        "\n输入行距 支持鼠标点选 <"
                        (rtos (@:get-config 'align-all:hangju) 2 2)
                        ">：")))
      (if (and (= 'real (type hangju2)) (> hangju2 0))
        (@:set-config 'align-all:hangju hangju2)
        (setq hangju2 (@:get-config 'align-all:hangju)))
      ;; F5：保留各行相对首行的 X 偏移（即各图素保持原 X，只按新行距改 Y）
      (cond
        ((eq keep-rel t) (setq keep t))
        ((eq keep-rel 'no) (setq keep nil))
        (t
          (initget "Y N")
          (setq opt (getkword
                      (strcat
                        "\n保留各行相对首行的 X 缩进? [是(Y)/否(N)] <"
                        (if (@:get-config 'align-all:keep-indent) "Y" "N")
                        ">: ")))
          (cond
            ((= opt "Y")
             (setq keep t)
             (@:set-config 'align-all:keep-indent t))
            ((= opt "N")
             (setq keep nil)
             (@:set-config 'align-all:keep-indent nil))
            (t (setq keep (@:get-config 'align-all:keep-indent))))))
      (setq x0 (car p))
      (setq y0 (cadr p))
      (setq m 0)
      (setvar "cmdecho" 0) ;关闭命令行提示
      (vl-cmdf "undo" "be") ;命令开始标记
      (setvar "osmode" 0) ;关闭捕捉
      (while (< m n)
        (setq b (nth m all))
        (setq e (cdr (assoc -1 b))) ;图原名
        (setq p (align-all:get-insert b))
        (setq z (if (caddr p) (caddr p) 0.0))
        (setq x (car p))
        (setq y (cadr p))
        (setq xyz (list x y z)) ;老坐标（统一基准点）
        (setq xyz_new (list (if keep x x0) y0 z)) ;新坐标
        (vl-cmdf "move" e "" xyz xyz_new) ;移动
        (setq y0 (- y0 hangju2))
        (setq m (1+ m)))
      ;; (setvar "osmode" snap) ;打开捕捉
      (vl-cmdf "undo" "e") ;命令结束标记
      (setvar "cmdecho" 1) ;打开命令行提示
    ))
  (pop-var)
  (princ))

;; ---------------------------------------------------------------------------
;; F3 网格对齐：按行/列双向排列图素，适合说明文字排表
;; ---------------------------------------------------------------------------
(defun align-all:grid-key-before-p (pa ia pb ib)
  "内部：网格排序比较器。Y 降序，Y 相同按 X 升序，仍相同按原序号升序。"
  (or (> (cadr pa) (cadr pb))
      (and (= (cadr pa) (cadr pb))
           (or (< (car pa) (car pb))
               (and (= (car pa) (car pb)) (< ia ib))))))

(defun align-all:grid-row-less-p (a b)
  "内部：同一行内按 X 升序、原序号升序比较两个网格项。"
  (or (< (car (cadr a)) (car (cadr b)))
      (and (= (car (cadr a)) (car (cadr b)))
           (< (caddr a) (caddr b)))))

(defun align-all:collect-grid (ss / n m e dx p res idx)
  "内部：从选择集收集可用图素，返回 ((dx pt idx) ...)，过滤无基准点的图素。"
  (setq n (if ss (sslength ss) 0)
        m 0
        idx 0)
  (while (< m n)
    (setq e (ssname ss m)
          dx (entget e)
          p (and dx (align-all:get-insert dx)))
    (if p
      (progn
        (setq res (cons (list dx p idx) res))
        (setq idx (1+ idx))))
    (setq m (1+ m)))
  (reverse res))

(defun align-all:grid-rows (items tol / rows cur row-y y)
  "内部：把已按 Y 降序的网格项按行分组（同组 Y 差不超过 tol），行内按 X 升序。
返回行列表，每行是网格项列表。"
  (foreach it items
    (setq y (cadr (cadr it)))
    (if (null cur)
      (setq row-y y cur (list it))
      (if (<= (abs (- y row-y)) tol)
        (setq cur (cons it cur))
        (progn
          (setq rows (cons (reverse cur) rows))
          (setq cur (list it) row-y y)))))
  (if cur (setq rows (cons (reverse cur) rows)))
  (setq rows (reverse rows))
  (mapcar
    (function
      (lambda (row)
        (vl-sort row (function (lambda (a b) (align-all:grid-row-less-p a b))))))
    rows))

(defun align-all:grid-layout (items rowgap colgap cols / sorted tol rows x0 y0
                              flat res r c i total newpt)
  "纯计算：计算网格排列后的新位置，无副作用。
参数 items 为 ((dx pt idx) ...)，rowgap/colgap 为正行距/列距，
cols 为正整数时按阅读顺序逐行填满 cols 列；cols 为 0 或 nil 时保留原图的行列分组。
返回 ((dx newpt) ...)，newpt 为统一基准点新坐标（保留各图素原 Z）。"
  (if (or (null items) (<= rowgap 0) (<= colgap 0))
    nil
    (progn
      (setq sorted (vl-sort
                     items
                     (function
                       (lambda (a b)
                         (align-all:grid-key-before-p
                           (cadr a) (caddr a) (cadr b) (caddr b))))))
      (setq tol (max (* rowgap 0.1) 0.0001))
      (setq rows (align-all:grid-rows sorted tol))
      (setq x0 (car (cadr (car (car rows))))
            y0 (cadr (cadr (car (car rows)))))
      (if (and (= (type cols) 'int) (> cols 0))
        (progn
          (setq flat (apply 'append rows))
          (setq total (length flat)
                i 0
                res nil)
          (while (< i total)
            (setq newpt (list (+ x0 (* (mod i cols) colgap))
                              (- y0 (* (fix (/ i cols)) rowgap))
                              (caddr (cadr (nth i flat)))))
            (setq res (cons (list (car (nth i flat)) newpt) res))
            (setq i (1+ i)))
          (reverse res))
        (progn
          (setq res nil
                r 0)
          (foreach row rows
            (setq c 0)
            (foreach it row
              (setq newpt (list (+ x0 (* c colgap))
                                (- y0 (* r rowgap))
                                (caddr (cadr it))))
              (setq res (cons (list (car it) newpt) res))
              (setq c (1+ c)))
            (setq r (1+ r)))
          (reverse res))))))

(defun align-all:grid-move (moves / e item oldpt newpt cnt)
  "内部：按 ((dx newpt) ...) 移动图素，调用方负责 undo 与系统变量。返回移动数量。"
  (setq cnt 0)
  (foreach item moves
    (setq e (cdr (assoc -1 (car item)))
          oldpt (align-all:get-insert (car item))
          newpt (cadr item))
    (if (and e oldpt newpt)
      (progn
        (vl-cmdf "move" e "" oldpt newpt)
        (setq cnt (1+ cnt)))))
  cnt)

(defun align-all:ask-dist (label cfg / v)
  "内部：交互读取间距并写入配置 cfg，输入无效时回退配置值。"
  (setvar "osmode" 16383)
  (setq v (getdist
            (strcat "\n输入" label " 支持鼠标点选 <"
                    (rtos (@:get-config cfg) 2 2) ">：")))
  (if (and (= 'real (type v)) (> v 0))
    (progn (@:set-config cfg v) v)
    (@:get-config cfg)))

(defun align-all:grid (cols / *error* a all rowgap colgap cols2 moves undo-open)
  "F3 网格对齐：选择图素后按行距+列距排成网格，适合说明文字排表。
cols 为正整数时每行填 cols 列（按从上到下、从左到右阅读顺序）；
cols 为 0 或 nil 时交互询问列数（0 保留原图行列分组）。"
  (defun *error* (msg)
    (if undo-open
      (progn
        (if (< 18 (atoi (substr (getvar "acadver") 1 2)))
          (vl-catch-all-apply 'command-s (list "undo" "e"))
          (vl-catch-all-apply 'command (list "undo" "e")))
        (setq undo-open nil)))
    (pop-var)
    (princ msg))
  (push-var nil)
  (if (setq a (ssget
                (list
                  (cons 0 "*TEXT,DIMENSION,INSERT,ATTDEF,ACAD_TABLE,TCH_ELEVATION,TCH_SPACE,ACAD_MLEAD"))))
    (progn
      (setq all (align-all:collect-grid a))
      (if all
        (progn
          (setq rowgap (align-all:ask-dist "行距" 'align-all:hangju))
          (setq colgap (align-all:ask-dist "列距" 'align-all:liangju))
          (if (and (= (type cols) 'int) (>= cols 0))
            (setq cols2 cols)
            (progn
              (setvar "osmode" 16383)
              (initget 4)
              (setq cols2 (getint
                            (strcat
                              "\n输入列数 (0=保留原行列分组) <"
                              (itoa (@:get-config 'align-all:cols))
                              ">: ")))
              (if (and (= 'int (type cols2)) (>= cols2 0))
                (@:set-config 'align-all:cols cols2)
                (setq cols2 (@:get-config 'align-all:cols)))))
          (setq moves (align-all:grid-layout all rowgap colgap cols2))
          (if moves
            (progn
              (setvar "cmdecho" 0)
              (vl-cmdf "undo" "be")
              (setq undo-open t)
              (setvar "osmode" 0)
              (align-all:grid-move moves)
              (vl-cmdf "undo" "e")
              (setq undo-open nil)
              (setvar "cmdecho" 1)))))))
  (pop-var)
  (princ))

(defun align-all:ai-grid (ss rowgap colgap cols / items moves dx e p idx n)
  "AI 调用入口：无交互网格对齐，不弹框、不等待输入。
参数:
  ss: 选择集或图元 ename 列表
  rowgap: 行距，nil 或非正数时取配置 align-all:hangju
  colgap: 列距，nil 或非正数时取配置 align-all:liangju
  cols: 每行列数，0 或 nil 时保留原行列分组"
  "实际移动的图素数量（整数，可能为 0）；ss 无效、无有效图素或无法计算排布时返回 nil。"
  "(align-all:ai-grid (ssget \"_X\" '((0 . \"TEXT\"))) 2000.0 3000.0 2)"
  (setq rowgap (if (and (= 'real (type rowgap)) (> rowgap 0))
                 rowgap
                 (@:get-config 'align-all:hangju)))
  (setq colgap (if (and (= 'real (type colgap)) (> colgap 0))
                 colgap
                 (@:get-config 'align-all:liangju)))
  (setq cols (if (and (= 'int (type cols)) (>= cols 0)) cols 0))
  (cond
    ((null ss) nil)
    ((= 'PICKSET (type ss))
     (setq items (align-all:collect-grid ss)))
    ((listp ss)
     (setq items nil idx 0)
     (foreach e ss
       (if (and (= 'ENAME (type e)) (setq dx (entget e)))
         (progn
           (setq p (align-all:get-insert dx))
           (if p
             (progn
               (setq items (cons (list dx p idx) items))
               (setq idx (1+ idx)))))))
     (setq items (reverse items)))
    (t (setq items nil)))
  (if items
    (progn
      (setq moves (align-all:grid-layout items rowgap colgap cols))
      (if moves
        (progn
          (push-var '("cmdecho" "osmode"))
          (setvar "cmdecho" 0)
          (vl-cmdf "undo" "be")
          (setvar "osmode" 0)
          (setq n (align-all:grid-move moves))
          (vl-cmdf "undo" "e")
          (pop-var)
          n)
        nil))
    nil))
