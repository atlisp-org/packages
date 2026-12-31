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

(defun quadrilateral:quad-summary (pts / p0 p1 p2 p3)
  "内部（纯函数）：返回四边形 4 条边长与 2 条对角长 (边1 边2 边3 边4 对角1 对角2)。"
  "6 个数值 / nil"
  "(quadrilateral:quad-summary '((0 0 0) (100 0 0) (100 50 0) (0 50 0)))"
  (if (and pts (= 4 (length pts)))
      (progn
        (setq p0 (nth 0 pts)
              p1 (nth 1 pts)
              p2 (nth 2 pts)
              p3 (nth 3 pts))
        (list (distance p0 p1)
              (distance p1 p2)
              (distance p2 p3)
              (distance p3 p0)
              (distance p0 p2)
              (distance p1 p3)))
      nil))

(defun quadrilateral:collect-quads ( / ss d typ e p1 p2 pairs closed pts segments preset)
  "内部：扫描当前图纸，返回识别到的四边形顶点序列表（只读取图元，不写图元）。"
  "((p1 p2 p3 p4) ...) / nil"
  "(quadrilateral:collect-quads)"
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
  (quadrilateral:find-quads segments preset))

(defun quadrilateral:limit-quads (quads evalcode / limited i)
  "内部：按演示版上限筛选待标注四边形，返回子表（非 DEMO 原样返回）。"
  "四边形顶点表"
  "(quadrilateral:limit-quads nil \"DEMO\")"
  (setq limited nil i 0)
  (foreach q quads
    (if (or (/= evalcode "DEMO")
            (< i 6))
        (progn
          (setq limited (append limited (list q))
                i (1+ i)))))
  limited)

(defun quadrilateral:preview-quads (quads / i ls)
  "内部：打印四边形识别与边长/对角长预览（不写图元）。"
  "nil"
  "(quadrilateral:preview-quads nil)"
  (setq i 0)
  (foreach q quads
    (setq i (1+ i)
          ls (quadrilateral:quad-summary q))
    (if ls
        (princ (strcat "\n  第 " (itoa i) " 个: 边长 "
                       (rtos (nth 0 ls) 2 3) " / "
                       (rtos (nth 1 ls) 2 3) " / "
                       (rtos (nth 2 ls) 2 3) " / "
                       (rtos (nth 3 ls) 2 3)
                       "  对角 "
                       (rtos (nth 4 ls) 2 3) " / "
                       (rtos (nth 5 ls) 2 3)))))
  (princ))

(defun quadrilateral:preview ( / quads)
  "识别并打印当前图纸中的四边形预览，不写入任何图元。"
  "nil"
  "(quadrilateral:preview)"
  (setq quads (quadrilateral:collect-quads))
  (if quads
      (progn
        (princ (strcat "\nquadrilateral: 识别到 "
                       (itoa (length quads))
                       " 个四边形（预览，未写入标注）："))
        (quadrilateral:preview-quads quads))
      (princ "\nquadrilateral: 未识别到四边形。"))
  (princ))

(defun quadrilateral:annotate-quad (pts scale1 / p0 p1 p2 p3 p4 off1 style1
                                    cfg-style prs en ens)
  "内部：标注四边形 4 条边和 2 条对角线的对齐尺寸，返回本次创建的标注图元表。"
  "标注图元表 / nil"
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
  (setq prs (list (cons p0 p1) (cons p1 p2) (cons p2 p3)
                  (cons p3 p4) (cons p0 p2) (cons p1 p3))
        ens nil)
  (foreach pr prs
    (if (setq en (quadrilateral:dim-one (car pr) (cdr pr) off1 style1))
        (setq ens (cons en ens))))
  (reverse ens))

(defun quadrilateral:rollback-entities (ens / n)
  "内部：删除本次新建的标注图元，返回删除数量。"
  "整数"
  "(quadrilateral:rollback-entities nil)"
  (setq n 0)
  (foreach en ens
    (if (and en (entget en))
        (if (entdel en)
            (setq n (1+ n)))))
  n)

(defun quadrilateral:annotate-quads (quads scale1 / created ens r failed q)
  "内部：为一组四边形写标注，整体置于 UNDO 组内；任一失败则删除本次已写标注并返回 nil。"
  "标注图元表 / nil"
  "(quadrilateral:annotate-quads nil 1)"
  (setq created nil failed nil)
  (if (and quads scale1)
      (progn
        (command "_.UNDO" "Begin")
        (foreach q quads
          (if (not failed)
              (progn
                (setq r (vl-catch-all-apply 'quadrilateral:annotate-quad
                                            (list q scale1)))
                (if (vl-catch-all-error-p r)
                    (progn
                      (setq failed T)
                      (princ (strcat "\nquadrilateral: 标注出错，已回滚本次改动: "
                                     (vl-catch-all-error-message r))))
                    (progn
                      (setq ens r
                            created (append created ens))
                      (if (/= 6 (length ens))
                          (progn
                            (setq failed T)
                            (princ "\nquadrilateral: 标注未完整生成，已回滚本次改动。"))))))))
        (command "_.UNDO" "End")
        (if failed
            (progn
              (quadrilateral:rollback-entities created)
              nil)
            created))
      nil))

(defun quadrilateral:ai-find-quads ()
  "AI 调用入口：只识别不标注当前图纸中的四边形。"
  "四边形顶点序列表（每项 4 个 3D 点）；未识别返回 nil。"
  "(quadrilateral:ai-find-quads)"
  (quadrilateral:collect-quads))

(defun quadrilateral:ai-annotate (scale1 / evalcode quads limited)
  "AI 调用入口：识别并标注当前图纸中的四边形（无交互弹窗，带 UNDO 分组与失败回滚）。
参数 scale1：绘图比例，nil 时读取配置 quadrilateral:scale。"
  "已创建的标注图元表；执行码无效、未识别或失败回滚时返回 nil。"
  "(quadrilateral:ai-annotate nil)"
  (setq evalcode (@:get-config 'quadrilateral:evalcode))
  (if (and (/= evalcode "DEMO")
           (/= evalcode (@:get-eval-code "quadrilateral")))
      (progn
        (princ "\nquadrilateral: 执行码无效，已取消标注。")
        nil)
      (progn
        (if (null scale1) (setq scale1 (@:get-config 'quadrilateral:scale)))
        (setq quads (quadrilateral:collect-quads)
              limited (quadrilateral:limit-quads quads evalcode))
        (if limited
            (quadrilateral:annotate-quads limited scale1)
            nil))))

(defun quadrilateral:dim-backend ( / evalcode scale1 quads limited created valid)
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
        ;; 先识别并在命令行预览，再统一写标注（整体 UNDO 分组，失败自动回滚）
        (setq quads (quadrilateral:collect-quads))
        (if quads
            (progn
              (princ (strcat "\nquadrilateral: 识别到 "
                             (itoa (length quads))
                             " 个四边形（预览）："))
              (quadrilateral:preview-quads quads)
              (setq limited (quadrilateral:limit-quads quads evalcode))
              (if (and (= evalcode "DEMO")
                       (< (length limited) (length quads)))
                  (princ (strcat "\nquadrilateral: 演示版仅标注前 "
                                 (itoa (length limited)) " 个四边形。")))
              (setq created (quadrilateral:annotate-quads limited scale1))
              (if created
                  (princ (strcat "\nquadrilateral: 已标注 "
                                 (itoa (length limited))
                                 " 个四边形（共 "
                                 (itoa (length created))
                                 " 个标注）。"))
                  (princ "\nquadrilateral: 标注未完成，已回滚。")))
            (princ "\nquadrilateral: 未识别到四边形。"))))
  (princ))
