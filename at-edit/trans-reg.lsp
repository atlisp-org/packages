;; ============================================================
;; trans-reg.lsp — 四边形变形（mini_trans_reg）
;; 四点透视（射影）变换：把源四边形映射到目标四边形，
;; 对选中图元的几何点应用 3x3 齐次变换矩阵。
;; ============================================================

(vl-load-com)
(at-edit:ensure-libs)

(@:add-menus
 '(("编辑扩展6"
    ("四边形变形" "(at-edit:trans-reg)"))))

;; ------------------------------------------------------------
;; 内部工具：表操作 / 四点获取
;; ------------------------------------------------------------

(defun at-edit:trans-reg-list-set (lst idx val / i res x)
  "把列表 lst 第 idx 项替换为 val，返回新列表。"
  "list"
  "(at-edit:trans-reg-list-set '(1 2 3) 1 9) => (1 9 3)"
  (setq i 0 res '())
  (foreach x lst
    (setq res (cons (if (= i idx) val x) res)
          i (1+ i)))
  (reverse res))

(defun at-edit:trans-reg-get-quad (pts / d res x p ok)
  "把四点输入归一成 4 个二维点；pts 可为点表或 4 顶点多段线图元名。
   非法或顶点不足返回 nil。"
  "四点表或 nil"
  "(at-edit:trans-reg-get-quad '((0 0) (10 0) (10 10) (0 10)))"
  (setq res '())
  (cond
    ((eq (type pts) 'ename)
     (setq d (entget pts))
     (if d
       (foreach x d
         (if (and (= (car x) 10)
                  (listp (cdr x))
                  (numberp (car (cdr x)))
                  (numberp (cadr (cdr x))))
           (setq res (append res
                             (list (list (float (car (cdr x)))
                                         (float (cadr (cdr x)))))))))
       nil)
     (if (and (>= (length res) 5)
              (equal (car res) (car (reverse res)) 1e-9))
       (setq res (reverse (cdr (reverse res)))))
     (if (>= (length res) 4)
       (list (nth 0 res) (nth 1 res) (nth 2 res) (nth 3 res))
       nil))
    ((listp pts)
     (setq ok t)
     (foreach p pts
       (if (and ok
                (listp p)
                (numberp (car p))
                (numberp (cadr p)))
         (setq res (append res (list (list (float (car p)) (float (cadr p))))))
         (setq ok nil)))
     (if (and ok (>= (length res) 4))
       (list (nth 0 res) (nth 1 res) (nth 2 res) (nth 3 res))
       nil))
    (t nil)))

;; ------------------------------------------------------------
;; 透视变换矩阵求解 / 应用
;; ------------------------------------------------------------

(defun at-edit:trans-reg-solve (src dst / q1 q2 rows i p q x y u v n ok
                                piv maxv j row k prow pval vv sol sum)
  "由 4 组对应点求解透视（射影）变换矩阵，返回 9 元表 (a b c d e f g h i)（i=1）。
   映射公式：u=(a*x+b*y+c)/(g*x+h*y+i)，v=(d*x+e*y+f)/(g*x+h*y+i)。
   源/目标四点可以是点表或 4 顶点多段线图元名；退化/共线返回 nil。"
  "9 元矩阵表或 nil"
  "(at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5)))"
  (setq q1 (at-edit:trans-reg-get-quad src)
        q2 (at-edit:trans-reg-get-quad dst))
  (if (and q1 q2)
    (progn
      (setq rows '() i 0)
      (while (< i 4)
        (setq p (nth i q1)
              q (nth i q2)
              x (car p)
              y (cadr p)
              u (car q)
              v (cadr q))
        (setq rows (append rows
                    (list (list x y 1.0 0.0 0.0 0.0 (- (* x u)) (- (* y u)) u)
                          (list 0.0 0.0 0.0 x y 1.0 (- (* x v)) (- (* y v)) v))))
        (setq i (1+ i)))
      ;; 高斯消元（列主元）
      (setq n 8 ok t i 0)
      (while (and ok (< i n))
        (setq piv i maxv 0.0 j i)
        (while (< j n)
          (setq row (nth j rows)
                vv (abs (nth i row)))
          (if (> vv maxv)
            (setq maxv vv piv j))
          (setq j (1+ j)))
        (if (< maxv 1e-12)
          (setq ok nil)
          (progn
            (if (/= piv i)
              (progn
                (setq row (nth i rows))
                (setq rows (at-edit:trans-reg-list-set rows i (nth piv rows)))
                (setq rows (at-edit:trans-reg-list-set rows piv row))))
            (setq prow (nth i rows)
                  pval (nth i prow)
                  j (1+ i))
            (while (< j n)
              (setq row (nth j rows)
                    factor (/ (nth i row) pval)
                    k i)
              (if (/= factor 0.0)
                (while (<= k n)
                  (setq row (at-edit:trans-reg-list-set
                              row k (- (nth k row) (* factor (nth k prow))))
                        k (1+ k))))
              (setq rows (at-edit:trans-reg-list-set rows j row)
                    j (1+ j)))))
        (setq i (1+ i)))
      ;; 回代
      (if ok
        (progn
          (setq sol (list 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
                i (1- n))
          (while (and ok (>= i 0))
            (setq row (nth i rows)
                  sum (nth n row)
                  k (1+ i))
            (while (< k n)
              (setq sum (- sum (* (nth k row) (nth k sol)))
                    k (1+ k)))
            (setq pval (nth i row))
            (if (< (abs pval) 1e-12)
              (setq ok nil)
              (setq sol (at-edit:trans-reg-list-set sol i (/ sum pval))))
            (setq i (1- i)))
          (if ok
            (append sol (list 1.0))
            nil))
        nil))
    nil))

(defun at-edit:trans-reg-apply (mat pt / x y w a b c d e f g h)
  "用透视变换矩阵 mat 变换二维点 pt，返回二维点；齐次分母为 0 返回 nil。"
  "二维点或 nil"
  "(at-edit:trans-reg-apply (at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5))) '(10 10))"
  (if (and mat pt (listp pt) (numberp (car pt)) (numberp (cadr pt)))
    (progn
      (setq x (float (car pt))
            y (float (cadr pt))
            a (nth 0 mat)
            b (nth 1 mat)
            c (nth 2 mat)
            d (nth 3 mat)
            e (nth 4 mat)
            f (nth 5 mat)
            g (nth 6 mat)
            h (nth 7 mat)
            w (+ (* g x) (* h y) (if (nth 8 mat) (nth 8 mat) 1.0)))
      (if (< (abs w) 1e-12)
        nil
        (list (/ (+ (* a x) (* b y) c) w)
              (/ (+ (* d x) (* e y) f) w))))
    nil))

(defun at-edit:trans-reg-apply-z (mat pt / p)
  "变换点并保留原 z 坐标；二维点返回二维点。"
  "点或 nil"
  "(at-edit:trans-reg-apply-z (at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5))) '(1 1 5.0))"
  (setq p (at-edit:trans-reg-apply mat pt))
  (if p
    (if (and (listp pt) (caddr pt))
      (list (car p) (cadr p) (caddr pt))
      p)
    nil))

;; ------------------------------------------------------------
;; 图元几何点变换
;; ------------------------------------------------------------

(defun at-edit:trans-reg-entmod (ent newdata / r)
  "entmod 包装：成功返回 T，失败 nil。"
  "T 或 nil"
  "(at-edit:trans-reg-entmod (entlast) (entget (entlast)))"
  (setq r (vl-catch-all-apply 'entmod (list newdata)))
  (if (or (null r) (vl-catch-all-error-p r)) nil t))

(defun at-edit:trans-reg-ent-dxf (ent mat codes / d res x p ok cnt newd)
  "按点组码表 codes 变换图元 DXF 中的坐标，成功返回图元名。"
  "图元名或 nil"
  "(at-edit:trans-reg-ent-dxf (entlast) (at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5))) '(10 11))"
  (setq d (entget ent)
        res '()
        ok t
        cnt 0)
  (if (null d)
    nil
    (progn
      (foreach x d
        (if (and (member (car x) codes)
                 (listp (cdr x))
                 (numberp (car (cdr x)))
                 (numberp (cadr (cdr x))))
          (progn
            (setq p (at-edit:trans-reg-apply-z mat (cdr x)))
            (if p
              (setq res (cons (cons (car x) p) res)
                    cnt (1+ cnt))
              (setq ok nil res (cons x res))))
          (setq res (cons x res))))
      (setq newd (reverse res))
      (if (and ok (> cnt 0) (at-edit:trans-reg-entmod ent newd))
        ent
        nil))))

(defun at-edit:trans-reg-ent-poly (ent mat / e ok vd vty p newd)
  "变换 2D/3D 多段线顶点子图元坐标，成功返回图元名。"
  "图元名或 nil"
  "(at-edit:trans-reg-ent-poly (car (entsel)) (at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5))))"
  (setq e (entnext ent) ok t)
  (while (and ok e)
    (setq vd (entget e)
          vty (if vd (cdr (assoc 0 vd)) nil))
    (if (= vty "SEQEND")
      (setq e nil)
      (progn
        (if (and (= vty "VERTEX") (assoc 10 vd))
          (progn
            (setq p (at-edit:trans-reg-apply-z mat (cdr (assoc 10 vd))))
            (if (null p)
              (setq ok nil)
              (progn
                (setq newd (subst (cons 10 p) (assoc 10 vd) vd))
                (if (not (at-edit:trans-reg-entmod e newd))
                  (setq ok nil))))))
        (setq e (entnext e)))))
  (if ok ent nil))

(defun at-edit:trans-reg-ent (ent mat / d ty r)
  "对单个图元应用透视变换，支持 LINE/LWPOLYLINE/POLYLINE/POINT/TEXT/
   MTEXT/ATTRIB/ATTDEF/SOLID/TRACE/3DFACE；成功返回图元名，失败 nil。"
  "图元名或 nil"
  "(at-edit:trans-reg-ent (car (entsel)) (at-edit:trans-reg-solve '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5))))"
  (setq d (if (at-edit:valid-ent ent) (entget ent) nil)
        ty (if d (cdr (assoc 0 d)) nil))
  (if (null d)
    nil
    (cond
      ((= ty "LINE") (at-edit:trans-reg-ent-dxf ent mat '(10 11)))
      ((= ty "LWPOLYLINE") (at-edit:trans-reg-ent-dxf ent mat '(10)))
      ((= ty "POINT") (at-edit:trans-reg-ent-dxf ent mat '(10)))
      ((member ty '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
       (at-edit:trans-reg-ent-dxf ent mat '(10 11)))
      ((member ty '("SOLID" "TRACE" "3DFACE"))
       (at-edit:trans-reg-ent-dxf ent mat '(10 11 12 13)))
      ((= ty "POLYLINE") (at-edit:trans-reg-ent-poly ent mat))
      (t nil))))

;; ------------------------------------------------------------
;; AI 入口 / 交互入口
;; ------------------------------------------------------------

(defun at-edit:ai-trans-reg (ents src dst copy
                             / mat lst res e o c new cp)
  "AI 入口：四边形变形（四点透视变换）。把 src 四边形区域按透视映射变到 dst 四边形，
   对选中图元几何点应用变换，返回处理后的图元名表，失败返回 nil。
   ents: 图元（选择集/图元名/列表）；src/dst: 四个对应角点表（或 4 顶点多段线
   图元名），顺序一一对应；copy: 非 nil 且非 0 时保留源图元、变换副本，缺省原位变换。
   支持 LINE/LWPOLYLINE/POLYLINE/POINT/TEXT/MTEXT/ATTRIB/ATTDEF/SOLID/TRACE/
   3DFACE；其余类型跳过。示例:
   (at-edit:ai-trans-reg (pickset:to-list (ssget))
     '((0 0) (100 0) (100 100) (0 100))
     '((0 0) (120 10) (110 90) (-10 100)) nil)"
  "图元名列表或 nil"
  "(at-edit:ai-trans-reg (ssget) '((0 0) (10 0) (10 10) (0 10)) '((0 0) (20 0) (20 5) (0 5)) nil)"
  (setq mat (at-edit:trans-reg-solve src dst))
  (if (null mat)
    (progn
      (princ "\nat-edit:ai-trans-reg: 四点输入非法、共线或退化，无法解算变换矩阵。")
      nil)
    (progn
      (setq lst (at-edit:norm-ents ents)
            res '()
            cp (if (and copy (not (equal copy 0))) t nil))
      (if (null lst)
        (progn
          (princ "\nat-edit:ai-trans-reg: 没有有效图元。")
          nil)
        (progn
          (command "_.UNDO" "Begin")
          (foreach e lst
            (if cp
              (progn
                (setq o (at-edit:e2o e))
                (if o
                  (progn
                    (setq c (vl-catch-all-apply 'vla-copy (list o)))
                    (if (not (vl-catch-all-error-p c))
                      (progn
                        (setq new (vlax-vla-object->ename c))
                        (if (at-edit:trans-reg-ent new mat)
                          (setq res (append res (list new)))
                          (at-edit:del-ent new)))))))
              (if (at-edit:trans-reg-ent e mat)
                (setq res (append res (list e))))))
          (command "_.UNDO" "End")
          (if res
            (progn
              (princ (strcat "\n四边形变形完成，处理 "
                             (itoa (length res)) " 个图元。"))
              res)
            (progn
              (princ "\nat-edit:ai-trans-reg: 没有可变换的图元。")
              nil)))))))

(defun at-edit:trans-reg (/ ents src dst pts i res)
  "交互入口：四边形变形（选图元 → 依次拾取源四边形 4 角点 → 目标四边形 4 角点）。"
  "图元名列表或 nil"
  "(at-edit:trans-reg)"
  (at-edit:ensure-libs)
  (if (setq ents (at-edit:ss-ents "\n选择要变形的图元: "))
    (progn
      (setq i 1 src '())
      (while (and (<= i 4)
                  (setq pts (getpoint (strcat "\n源四边形第 " (itoa i) " 个角点: "))))
        (setq src (append src (list (list (car pts) (cadr pts))))
              i (1+ i)))
      (if (< (length src) 4)
        (progn (princ "\n源四边形角点不足 4 个。") nil)
        (progn
          (setq i 1 dst '())
          (while (and (<= i 4)
                      (setq pts (getpoint (strcat "\n目标四边形第 " (itoa i) " 个角点: "))))
            (setq dst (append dst (list (list (car pts) (cadr pts))))
                  i (1+ i)))
          (if (< (length dst) 4)
            (progn (princ "\n目标四边形角点不足 4 个。") nil)
            (progn
              (setq res (at-edit:ai-trans-reg ents src dst nil))
              res))))))
  (if res res nil))

(defun c:transreg ()
  "命令入口：四边形变形（四点透视变换）。"
  "nil"
  "(c:transreg)"
  (at-edit:trans-reg)
  (princ))

(princ)
