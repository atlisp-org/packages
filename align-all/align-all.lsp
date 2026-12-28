;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'align-all:first 用于 应用包 align-all 的 第一个配置项 first
(@:define-config 'align-all:hangju 2000.0 "排列图素时的默认行距。")
(@:define-config 'align-all:keep-indent nil "对齐后是否保留各行相对首行的 X 缩进。")
;; (@:get-config 'align-all:first) ;; 获取配置顶的值
;; (@:set-config 'align-all:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单
(@:add-menu "创意绘图" "对齐图素" "(align-all:entity)")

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

;;调整行距hj 支持CAD文字、天正单行和多行文字、图块、属性字、天正标高、cad表格、cad尺寸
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
                (cons 0 "*TEXT,DIMENSION,INSERT,ATTDEF,ACAD_TABLE,TCH_ELEVATION"))))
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
