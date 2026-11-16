;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / rebar.lsp — M4-4 结构联动：3D 钢筋
;; 从构件的 P1/P2/B/H/Z（梁）或 PTS/W/D/H/Z（柱）生成：
;;   · 纵向钢筋：沿构件轴线的圆柱
;;   · 箍筋：等距的矩形线框
;; 钢筋参数写回构件 LData 的 REBAR，供后续明细与 IFC 使用。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "生成钢筋" "(at-bim:rebar-ui)")

(defvar '*at-bim:cover* 40.0 "钢筋保护层 mm")
(defvar '*at-bim:rebar-layer* "BIM-REBAR" "钢筋图层")

(defun at-bim:parse-rebar (s / t1)
  "解析钢筋标注：\"4C20\" → (4 20)；\"C8@100/200\" → (8 100 200)。
去掉直径符号与级别字母（C/Φ/%%132 等），再取数字。"
  "整数列表"
  "示例: (at-bim:parse-rebar \"4C20\") => (4 20)"
  (setq t1 s)
  (foreach x '("%%132" "%%c" "%%C" "Φ" "Ф" "HRB400" "HRB335" "HPB300" "C" "c")
    (setq t1 (vl-string-subst " " x t1)))
  (at-bim:parse-ints t1))

(defun at-bim:make-bar (p1 p2 r / e)
  "沿 p1→p2 生成圆柱（钢筋），返回 ename 或 nil。"
  "ename 或 nil"
  "示例: (at-bim:make-bar '(0 0 0) '(6000 0 0) 10.0)"
  (if (or (null r) (<= r 0.0) (equal p1 p2))
      nil
      (progn
        (command "_.cylinder" p1 r "A" p2)
        (setq e (entlast))
        (if (and e (equal (cdr (assoc 0 (entget e))) "3DSOLID"))
            (progn
              (entmod (append (entget e)
                              (list (cons 8 *at-bim:rebar-layer*) (cons 62 1))))
              e)
            nil))))

(defun at-bim:make-stirrup (pts / n i c)
  "按点表画箍筋线框（闭合折线的每段一条 LINE），返回段数。"
  "整数"
  "示例: (at-bim:make-stirrup '((0 0 0) (100 0 0) (100 100 0) (0 100 0)))"
  (setq n (length pts) i 0 c 0)
  (while (< i n)
    (at-bim:clip-line (nth i pts) (nth (rem (1+ i) n) pts)
                      *at-bim:rebar-layer* 1)
    (setq i (1+ i) c (1+ c)))
  c)

(defun at-bim:beam-rebar (ent top bottom stirrup
                          / data p p1 p2 b h z dir nrm cover n d i off
                          zt zb len sp ns st k zz c1 c2 c3 c4)
  "给梁生成纵向钢筋与箍筋，返回图元数。"
  "整数"
  "示例: (at-bim:beam-rebar beam \"4C20\" \"4C20\" \"C8@200\")"
  (setq data (at-bim:get-data ent))
  (setq p (cdr (assoc "PARAMS" data)))
  (setq p1 (cdr (assoc "P1" p)) p2 (cdr (assoc "P2" p)))
  (setq b (cdr (assoc "B" p)) h (cdr (assoc "H" p)) z (cdr (assoc "Z" p)))
  (setq dir (at-bim:unit-vec p1 p2))
  (if (null dir)
      (progn (princ "\nat-bim:beam-rebar: 梁轴无效。") 0)
      (progn
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq cover *at-bim:cover*)
        (setq len (distance p1 p2))
        (setq k 0)
        ;; 上/下纵向钢筋
        (foreach spec (list (cons top (- (+ z h) cover)) (cons bottom (+ z cover)))
          (setq n (car (at-bim:parse-rebar (car spec)))
                d (cadr (at-bim:parse-rebar (car spec))))
          (if (and n d)
              (progn
                (setq i 0)
                (while (< i n)
                  (if (> n 1)
                      (setq off (+ (- (/ b 2.0)) cover
                                   (* i (/ (- b (* 2.0 cover)) (1- n)))))
                      (setq off 0.0))
                  (setq zz (cdr spec))
                  (at-bim:make-bar
                   (list (+ (car p1) (* off (car nrm))) (+ (cadr p1) (* off (cadr nrm))) zz)
                   (list (+ (car p2) (* off (car nrm))) (+ (cadr p2) (* off (cadr nrm))) zz)
                   (/ d 2.0))
                  (setq k (1+ k) i (1+ i))))))
        ;; 箍筋
        (setq sp (cadr (at-bim:parse-rebar stirrup)))
        (if (and sp (> sp 0))
            (progn
              (setq ns (fix (/ len sp))
                    st 0)
              (while (<= st ns)
                (setq zz nil)
                (setq c1 (at-bim:pt-add2 p1 (* st sp) dir (- (/ b 2.0) cover) nrm))
                (setq c2 (at-bim:pt-add2 p1 (* st sp) dir (/ (- b (* 2.0 cover)) 2.0) nrm))
                (setq zz (list (list (car c1) (cadr c1) (+ z cover))
                               (list (car c2) (cadr c2) (+ z cover))
                               (list (car c2) (cadr c2) (+ z h (- cover)))
                               (list (car c1) (cadr c1) (+ z h (- cover)))))
                (setq k (+ k (at-bim:make-stirrup zz)))
                (setq st (1+ st)))))
        k)))

(defun at-bim:column-rebar (ent main stirrup
                            / data p pts w d h z cx cy cover n dia i
                            px py z0 z1 sp ns st c1 c2 c3 c4 k)
  "给柱生成主筋与箍筋，返回图元数。"
  "整数"
  "示例: (at-bim:column-rebar col \"4C20\" \"C8@200\")"
  (setq data (at-bim:get-data ent))
  (setq p (cdr (assoc "PARAMS" data)))
  (setq pts (cdr (assoc "PTS" p))
        w (cdr (assoc "W" p))
        d (cdr (assoc "D" p))
        h (cdr (assoc "H" p))
        z (cdr (assoc "Z" p)))
  (setq cx (/ (+ (apply 'min (mapcar 'car pts)) (apply 'max (mapcar 'car pts))) 2.0)
        cy (/ (+ (apply 'min (mapcar 'cadr pts)) (apply 'max (mapcar 'cadr pts))) 2.0))
  (setq cover *at-bim:cover*)
  (setq k 0)
  (setq n (car (at-bim:parse-rebar main))
        dia (cadr (at-bim:parse-rebar main)))
  (if (and n dia)
      (progn
        (setq z0 (+ z cover) z1 (+ z h (- cover)))
        (setq px (- (/ w 2.0) cover) py (- (/ d 2.0) cover))
        (foreach c1 (list (list (- cx px) (- cy py)) (list (+ cx px) (- cy py))
                          (list (+ cx px) (+ cy py)) (list (- cx px) (+ cy py)))
          (at-bim:make-bar (list (car c1) (cadr c1) z0)
                           (list (car c1) (cadr c1) z1)
                           (/ dia 2.0))
          (setq k (1+ k)))))
  (setq sp (cadr (at-bim:parse-rebar stirrup)))
  (if (and sp (> sp 0))
      (progn
        (setq ns (fix (/ h sp)) st 0)
        (while (<= st ns)
          (setq c1 (list (- cx (- (/ w 2.0) cover)) (- cy (- (/ d 2.0) cover))
                         (+ z (* st sp))))
          (setq c2 (list (+ cx (- (/ w 2.0) cover)) (- cy (- (/ d 2.0) cover))
                         (+ z (* st sp))))
          (setq c3 (list (+ cx (- (/ w 2.0) cover)) (+ cy (- (/ d 2.0) cover))
                         (+ z (* st sp))))
          (setq c4 (list (- cx (- (/ w 2.0) cover)) (+ cy (- (/ d 2.0) cover))
                         (+ z (* st sp))))
          (setq k (+ k (at-bim:make-stirrup (list c1 c2 c3 c4))))
          (setq st (1+ st)))))
  k)

(defun at-bim:ai-rebar (ent main stirrup
                        / data cls n rb)
  "AI 入口：给梁/柱生成 3D 钢筋（主筋 + 箍筋），返回图元数。
梁：main 为上下纵筋（同上），也用 main 作为底筋、top 省略；
柱：main 为主筋。stirrup 如 \"C8@200\"。"
  "整数"
  "示例: (at-bim:ai-rebar (car (entsel)) \"4C20\" \"C8@200\")"
  (setq data (at-bim:get-data ent))
  (if (null data)
      (progn (princ "\nat-bim:ai-rebar: 不是 BIM 构件。") 0)
      (progn
        (setq cls (cdr (assoc "CLASS" data)))
        (at-bim:ensure-layer *at-bim:rebar-layer* 1)
        (cond
          ((equal cls "BEAM")
           (setq n (at-bim:beam-rebar ent main main stirrup)))
          ((equal cls "COLUMN")
           (setq n (at-bim:column-rebar ent main stirrup)))
          (T (setq n 0)
             (princ (strcat "\nat-bim:ai-rebar: 暂不支持 " cls "。"))))
        (setq rb (list (cons "MAIN" main) (cons "STIRRUP" stirrup)))
        (setq data (cons (cons "REBAR" rb)
                         (vl-remove-if (function (lambda (p) (equal (car p) "REBAR"))) data)))
        (at-bim:set-data ent data)
        (princ (strcat "\n钢筋：" (itoa n) " 个图元。"))
        n)))

(defun at-bim:rebar-ui (/ e main st)
  "交互：选梁/柱 → 输入主筋/箍筋 → 生成 3D 钢筋。"
  "nil"
  "示例: (at-bim:rebar-ui)"
  (@:help '("生成钢筋：选择梁或柱，输入主筋（如 4C20）与箍筋（如 C8@200）"))
  (setq e (car (entsel "\n选择梁或柱:")))
  (if e
      (progn
        (setq main (getstring "\n主筋<4C20>:"))
        (if (= main "") (setq main "4C20"))
        (setq st (getstring "\n箍筋<C8@200>:"))
        (if (= st "") (setq st "C8@200"))
        (at-bim:ai-rebar e main st)))
  (princ))

(princ)
