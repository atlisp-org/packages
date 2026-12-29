;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; quadrilateral/backend.lsp — 四边形识别与标注
;; 识别来源：LINE、闭合/开放 LWPOLYLINE、旧式 POLYLINE 的直线段。
;; 纯识别算法见 quad-core.lsp；本文件只负责读取图元、汇总线段/顶点表并写标注。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun quadrilateral:lw-pairs (e / d rev)
  "内部：按顺序读取 LWPOLYLINE 的 (顶点 . 凸度) 表。"
  "((3D点 . 凸度) ...)"
  "(quadrilateral:lw-pairs (car (entsel)))"
  (setq d (entget e) rev nil)
  (foreach x d
    (cond
      ((= 10 (car x))
       (setq rev (cons (cons (quadrilateral:pt3 (cdr x)) 0.0) rev)))
      ((= 42 (car x))
       (if rev
           (setq rev (cons (cons (caar rev) (cdr x)) (cdr rev)))))))
  (reverse rev))

(defun quadrilateral:old-pairs (e / sub vd pairs pt bg)
  "内部：按顺序读取旧式 POLYLINE 的 VERTEX 子图元 (顶点 . 凸度) 表。"
  "((3D点 . 凸度) ...)"
  "(quadrilateral:old-pairs (car (entsel)))"
  (setq sub (entnext e) pairs nil)
  (while (and sub
              (/= "SEQEND" (cdr (assoc 0 (entget sub)))))
    (setq vd (entget sub))
    (if (= "VERTEX" (cdr (assoc 0 vd)))
        (progn
          (setq pt (cdr (assoc 10 vd))
                bg (cdr (assoc 42 vd)))
          (if (null bg) (setq bg 0.0))
          (if pt
              (setq pairs (cons (cons (quadrilateral:pt3 pt) bg) pairs)))))
    (setq sub (entnext sub)))
  (reverse pairs))

(defun quadrilateral:closed-flag (e / fl)
  "内部：取多段线的闭合标志（组码 70 位 1）。"
  "T / nil"
  "(quadrilateral:closed-flag (car (entsel)))"
  (setq fl (cdr (assoc 70 (entget e))))
  (if fl (= 1 (logand 1 fl)) nil))

(defun quadrilateral:offset-value (scale1 cfg / o)
  "内部：计算标注偏移距离 = 比例 × 偏移系数（系数缺省/非法时用 750）。"
  "数值"
  "(quadrilateral:offset-value 1.0 nil)"
  (if (not (numberp scale1)) (setq scale1 1.0))
  (setq o (cond
            ((and (numberp cfg) (> cfg 0)) (float cfg))
            ((and (stringp cfg)
                  (/= "" cfg)
                  (> (atof cfg) 0))
             (atof cfg))
            (t 750.0)))
  (* scale1 o))

(defun quadrilateral:dimstyle-name (cfg / nm)
  "内部：校验标注样式名；为空或样式表中不存在时返回 nil（沿用当前 DIMSTYLE）。"
  "样式名 / nil"
  "(quadrilateral:dimstyle-name \"\")"
  (setq nm (if (and (stringp cfg) (/= "" cfg)) cfg nil))
  (if (and nm (/= "" nm) (tblsearch "DIMSTYLE" nm))
      nm
      nil))

(defun quadrilateral:dim-one (p1 p2 off1 style1 / pt-mid en d)
  "内部：按偏移距离和标注样式创建一条对齐标注，返回图元名。"
  "图元名 / nil"
  "(quadrilateral:dim-one '(0 0 0) '(100 0 0) 750.0 nil)"
  (setq pt-mid (polar p1 (angle p1 p2) (* 0.5 (distance p1 p2))))
  (setq en (entity:dimaligned
             p1 p2
             (polar pt-mid (+ (angle p1 p2) (* 0.5 pi)) off1)))
  (if (and en (stringp style1) (/= "" style1))
      (progn
        (setq d (entget en))
        (if (assoc 3 d)
            (setq d (subst (cons 3 style1) (assoc 3 d) d))
            (setq d (append d (list (cons 3 style1)))))
        (if (not (entmod d))
            (princ (strcat "\nquadrilateral: 写入标注样式失败: " style1)))))
  en)

(defun quadrilateral:annotate-quad (pts scale1 / p0 p1 p2 p3 p4 off1 style1 cfg-style)
  "内部：标注四边形 4 条边和 2 条对角线的对齐尺寸。"
  "nil"
  "(quadrilateral:annotate-quad nil 1)"
  (setq p0 (nth 0 pts)
        p1 (nth 1 pts)
        p2 (nth 2 pts)
        p3 (nth 3 pts)
        p4 p0)
  (setq off1 (quadrilateral:offset-value
               scale1
               (@:get-config 'quadrilateral:dim-offset))
        cfg-style (@:get-config 'quadrilateral:dimstyle)
        style1 (quadrilateral:dimstyle-name cfg-style))
  (if (and cfg-style (/= cfg-style "") (null style1))
      (princ (strcat "\nquadrilateral: 标注样式不存在，改用当前样式: "
                     (vl-princ-to-string cfg-style))))
  (quadrilateral:dim-one p0 p1 off1 style1)
  (quadrilateral:dim-one p1 p2 off1 style1)
  (quadrilateral:dim-one p2 p3 off1 style1)
  (quadrilateral:dim-one p3 p4 off1 style1)
  (quadrilateral:dim-one p0 p2 off1 style1)
  (quadrilateral:dim-one p1 p3 off1 style1)
  (princ))

(defun quadrilateral:dim-backend ( / evalcode scale1 ss d typ e p1 p2 pairs closed
                                    pts segments preset quads result valid)
  "查找四边形并标注边长与对角线长度"
  ;; 检查权限；执行码无效时打印提示并取消标注，不中断当前 CAD 命令环境
  (setq evalcode (@:get-config 'quadrilateral:evalcode)
        valid T)
  (cond
    ((= evalcode "DEMO")
     (alert "当前使用的是测试版本，执行数量会有限制!\n"))
    ((/= evalcode (@:get-eval-code "quadrilateral"))
     (setq valid nil)
     (princ "\nquadrilateral: 执行码无效，已取消标注。")))
  (if valid
      (progn
  (setq scale1 (@:get-config 'quadrilateral:scale))
  (setq segments nil
        preset nil)
  (setq ss (ssget "x" '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (if ss
      (foreach e (pickset:to-list ss)
        (setq d (entget e)
              typ (cdr (assoc 0 d)))
        (cond
          ((= typ "LINE")
           (setq p1 (quadrilateral:pt3 (cdr (assoc 10 d)))
                 p2 (quadrilateral:pt3 (cdr (assoc 11 d))))
           (if (and p1 p2 (>= (distance p1 p2) 0.001))
               (setq segments (append segments (list (list p1 p2))))))
          ((= typ "LWPOLYLINE")
           (setq pairs (quadrilateral:lw-pairs e)
                 closed (quadrilateral:closed-flag e))
           (setq pairs (quadrilateral:norm-pairs pairs closed))
           (setq closed (cadr pairs)
                 pairs (car pairs))
           (if (setq pts (quadrilateral:poly-quad pairs closed))
               (setq preset (append preset (list pts)))
               (setq segments (append segments
                                      (quadrilateral:core-segments pairs closed)))))
          ((= typ "POLYLINE")
           (setq pairs (quadrilateral:old-pairs e)
                 closed (quadrilateral:closed-flag e))
           (setq pairs (quadrilateral:norm-pairs pairs closed))
           (setq closed (cadr pairs)
                 pairs (car pairs))
           (if (setq pts (quadrilateral:poly-quad pairs closed))
               (setq preset (append preset (list pts)))
               (setq segments (append segments
                                      (quadrilateral:core-segments pairs closed))))))))
  ;; 纯函数识别：输入线段端点表与直接识别的 4 点表，输出四边形顶点序列
  (setq quads (quadrilateral:find-quads segments preset))
  ;; 逐个标注；DEMO 版最多标注 6 个四边形
  (setq result nil)
  (foreach q quads
    (if (or (/= evalcode "DEMO")
            (< (length result) 6))
        (progn
          (setq result (append result (list q)))
          (quadrilateral:annotate-quad q scale1))))
  (princ)))
  (princ))
