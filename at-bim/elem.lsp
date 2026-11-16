;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / elem.lsp — M1-2 柱 / M1-3 梁 / M1-4 板 / M1-7 楼梯
;; 统一管线：底面轮廓 → 竖向拉伸 → 3DSOLID → XData 索引 + LData 参数。
;; 所有构件都存 OUTLINE（实体轮廓），供导出/平面重绘/碰撞检查复用。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:class-code (cls / c)
  "构件类型码（XData 1070）。"
  "整数"
  "示例: (at-bim:class-code \"WALL\") => 1"
  (setq c (cdr (assoc cls *at-bim:class-codes*)))
  (if c c 0))

(defun at-bim:register-element (en cls level params outline inner opts
                                / id data typ pset)
  "给实体写入构件身份：XData 索引 + LData 参数，返回构件 ID。"
  "构件 ID"
  "示例: (at-bim:register-element en \"COLUMN\" \"L1\" params outline nil opts)"
  (setq id (at-bim:new-id cls level))
  (at-bim:tag en id (at-bim:class-code cls))
  (setq typ (at-bim:opt opts "TYPE"
                        (strcat cls "-" (itoa (at-bim:class-code cls)))))
  (setq pset (at-bim:opt opts "PSET" nil))
  (if (at-bim:type-get typ) (setq pset (append pset (at-bim:type-get typ))))
  (setq data (list (cons "VERSION" 1)
                   (cons "ID" id)
                   (cons "CLASS" cls)
                   (cons "TYPE" typ)
                   (cons "LEVEL" level)
                   (cons "PARAMS" params)
                   (cons "OUTLINE" outline)
                   (cons "PSET" pset)))
  (if inner (setq data (cons (cons "INNER" inner) data)))
  (at-bim:set-data en data)
  id)

(defun at-bim:rect-pts (center w d / cx cy hw hd)
  "以 center 为中心的轴对齐矩形四角。"
  "二维点表"
  "示例: (at-bim:rect-pts '(0 0) 400.0 600.0)"
  (setq cx (car center) cy (cadr center)
        hw (/ w 2.0) hd (/ d 2.0))
  (list (list (- cx hw) (- cy hd))
        (list (+ cx hw) (- cy hd))
        (list (+ cx hw) (+ cy hd))
        (list (- cx hw) (+ cy hd))))

(defun at-bim:circle-pts (center r n / i a out)
  "圆的正 n 边形近似（n 默认 24）。"
  "二维点表"
  "示例: (at-bim:circle-pts '(0 0) 200.0 24)"
  (if (null n) (setq n 24))
  (setq i 0 out nil)
  (while (< i n)
    (setq a (/ (* 2.0 pi i) n))
    (setq out (append out (list (list (+ (car center) (* r (cos a)))
                                      (+ (cadr center) (* r (sin a)))))))
    (setq i (1+ i)))
  out)

(defun at-bim:ai-column (pt shape w d h z opts / pts en level ww dd typ)
  "AI 入口：创建柱（矩形/圆形/异形轮廓），返回 ename；失败 nil。
pt: 中心点；shape: \"RECT\" / \"CIRCLE\" / 异形轮廓点表；
w/d: 矩形宽/深或圆形直径；h: 柱高；z: 柱底标高。"
  "ename 或 nil"
  "示例: (at-bim:ai-column '(0 0) \"RECT\" 400 400 3000 0.0 nil)"
  (if (or (null pt) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-column: 参数不合法。") nil)
      (progn
        (setq ww (if w w 400.0)
              dd (if d d ww))
        (cond ((listp shape) (setq pts shape))
              ((= shape "CIRCLE") (setq pts (at-bim:circle-pts pt (/ ww 2.0) 24)))
              (T (setq pts (at-bim:rect-pts pt ww dd))))
        (setq en (if (equal shape "RECT")
                     (at-bim:make-box pt ww dd h z "BIM-COLUMN")
                     (at-bim:make-solid pts (float z) (float h) "BIM-COLUMN")))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (setq typ (at-bim:opt opts "TYPE"
                                    (strcat "COLUMN-" (itoa (fix ww))
                                            (if (= shape "CIRCLE") "R" ""))))
              (at-bim:register-element
               en "COLUMN" level
               (list (cons "PTS" pts) (cons "W" (float ww)) (cons "D" (float dd))
                     (cons "H" (float h)) (cons "Z" (float z)))
               pts nil
               (cons (cons "TYPE" typ) opts))
              (princ (strcat "\n柱已生成（" (itoa (length pts)) " 边，高 " (rtos h 2 0) "）。"))
              en)))))

(defun at-bim:ai-beam (p1 p2 b h z opts / dir nrm hb en level)
  "AI 入口：创建水平梁（沿 p1→p2，截面 b×h），返回 ename；失败 nil。
p1/p2: 两端点（中心线）；b: 梁宽；h: 梁高；z: 梁底标高。"
  "ename 或 nil"
  "示例: (at-bim:ai-beam '(0 0) '(6000 0) 300 600 2400.0 nil)"
  (setq dir (at-bim:unit-vec p1 p2))
  (if (or (null dir) (null b) (<= b 0.0) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-beam: 参数不合法或两端点重合。") nil)
      (progn
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq hb (/ (float b) 2.0))
        (setq en (at-bim:make-solid
                  (list (at-bim:pt-add2 p1 0.0 dir (- hb) nrm)
                        (at-bim:pt-add2 p2 0.0 dir (- hb) nrm)
                        (at-bim:pt-add2 p2 0.0 dir hb nrm)
                        (at-bim:pt-add2 p1 0.0 dir hb nrm))
                  (float z) (float h) "BIM-BEAM"))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "BEAM" level
               (list (cons "P1" p1) (cons "P2" p2)
                     (cons "B" (float b)) (cons "H" (float h)) (cons "Z" (float z)))
               (list (at-bim:pt-add2 p1 0.0 dir (- hb) nrm)
                     (at-bim:pt-add2 p2 0.0 dir (- hb) nrm)
                     (at-bim:pt-add2 p2 0.0 dir hb nrm)
                     (at-bim:pt-add2 p1 0.0 dir hb nrm))
               nil opts)
              (princ (strcat "\n梁已生成（" (rtos b 2 0) "×" (rtos h 2 0) "）。"))
              en)))))

(defun at-bim:ai-slab (pts th z opts / data p2 closed top en level)
  "AI 入口：创建板（闭合边界 + 厚度），返回 ename；失败 nil。
pts: 边界点表；th: 板厚；z: 板底标高（也可在 opts 用 (\"TOP\" . 标高) 指定板顶）。"
  "ename 或 nil"
  "示例: (at-bim:ai-slab '((0 0) (6000 0) (6000 4000) (0 4000)) 120 3480.0 nil)"
  (if (or (null pts) (< (length pts) 3) (null th) (<= th 0.0))
      (progn (princ "\nat-bim:ai-slab: 参数不合法。") nil)
      (progn
        (setq data (at-bim:closed-pts pts)
              p2 (car data)
              closed (cadr data))
        (if (and (null closed) (< (length p2) 3))
            (progn (princ "\nat-bim:ai-slab: 边界点不足。") nil)
            (progn
              (setq top (at-bim:opt opts "TOP" nil))
              (if top (setq z (- (float top) (float th))))
              (if (null z) (setq z 0.0))
              (setq en (at-bim:make-solid p2 (float z) (float th) "BIM-SLAB"))
              (if (null en)
                  nil
                  (progn
                    (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
                    (at-bim:register-element
                     en "SLAB" level
                     (list (cons "PTS" p2) (cons "TH" (float th))
                           (cons "H" (float th)) (cons "Z" (float z)))
                     p2 nil opts)
                    (princ (strcat "\n板已生成（厚 " (rtos th 2 0) "）。"))
                    en)))))))

(defun at-bim:ai-stair (p1 p2 width steps rise z opts
                        / dir nrm seg en e2 i hw hs base cur)
  "AI 入口：创建直跑楼梯（踏步实体逐级并集），返回 ename；失败 nil。
p1/p2: 梯段起止（沿走向）；width: 梯段宽；steps: 踏步数；
rise: 单级高（nil 时按 opts 的 \"TOTAL\" 均分，默认 150）。"
  "ename 或 nil"
  "示例: (at-bim:ai-stair '(0 0) '(3000 0) 1200 10 150.0 0.0 nil)"
  (setq dir (at-bim:unit-vec p1 p2))
  (if (or (null dir) (null width) (<= width 0.0) (null steps) (< steps 1))
      (progn (princ "\nat-bim:ai-stair: 参数不合法。") nil)
      (progn
        (setq seg (distance p1 p2))
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq hs (/ seg steps))
        (setq hw (/ (float width) 2.0))
        (if (null rise) (setq rise 150.0))
        (setq en nil
              i 0)
        (while (< i steps)
          (setq cur (at-bim:make-solid
                     (list (at-bim:pt-add2 p1 (* i hs) dir (- hw) nrm)
                           (at-bim:pt-add2 p1 (* (1+ i) hs) dir (- hw) nrm)
                           (at-bim:pt-add2 p1 (* (1+ i) hs) dir hw nrm)
                           (at-bim:pt-add2 p1 (* i hs) dir hw nrm))
                     (float z) (* (float rise) (1+ i)) "BIM-STAIR"))
          (cond
            ((null cur) (setq i steps))
            ((null en) (setq en cur))
            (T (if (null (at-bim:bool "UNION" en cur))
                   (progn (vl-catch-all-apply 'entdel (list cur))
                          (princ "\nat-bim:ai-stair: 踏步并集失败，保留已合并部分。")))))
          (setq i (1+ i)))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "STAIR" level
               (list (cons "P1" p1) (cons "P2" p2) (cons "WIDTH" (float width))
                     (cons "STEPS" steps) (cons "RISE" (float rise))
                     (cons "H" (* (float rise) steps)) (cons "Z" (float z)))
               (list (at-bim:pt-add2 p1 0.0 dir (- hw) nrm)
                     (at-bim:pt-add2 p2 0.0 dir (- hw) nrm)
                     (at-bim:pt-add2 p2 0.0 dir hw nrm)
                     (at-bim:pt-add2 p1 0.0 dir hw nrm))
               nil opts)
              (princ (strcat "\n楼梯已生成（" (itoa steps) " 级，总高 "
                             (rtos (* rise steps) 2 0) "）。"))
              en)))))

(princ)

;;; ---------------------------------------------------------------- 交互入口

(@:add-menu "BIM" "画柱" "(at-bim:column-ui)")
(@:add-menu "BIM" "画梁" "(at-bim:beam-ui)")
(@:add-menu "BIM" "画板" "(at-bim:slab-ui)")
(@:add-menu "BIM" "画楼梯" "(at-bim:stair-ui)")

(defun at-bim:level-z ()
  "当前默认楼层的标高（没有则 0）。"
  "实数"
  "示例: (at-bim:level-z)"
  (setq z (at-bim:level-elev (at-bim:default-level)))
  (if z z 0.0))

(defun at-bim:column-ui (/ p w d h z)
  "插入矩形柱（交互）。"
  "nil"
  "示例: (at-bim:column-ui)"
  (@:help '("插入矩形柱"))
  (setq p (getpoint "\n柱中心点:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq w (getdist "\n柱宽<400>:"))
        (if (null w) (setq w 400.0))
        (setq d (getdist (strcat "\n柱深<" (rtos w 2 0) ">:")))
        (if (null d) (setq d w))
        (setq h (getdist "\n柱高<3000>:"))
        (if (null h) (setq h 3000.0))
        (at-bim:ai-column p "RECT" w d h (at-bim:level-z) nil)))
  (princ))

(defun at-bim:beam-ui (/ p1 p2 b h z)
  "插入水平梁（交互）。"
  "nil"
  "示例: (at-bim:beam-ui)"
  (@:help '("插入水平梁"))
  (setq p1 (getpoint "\n梁起点:"))
  (if p1
      (progn
        (setq p2 (getpoint (trans p1 1 0) "\n梁终点:"))
        (if p2
            (progn
              (setq p1 (trans p1 1 0)
                    p2 (trans p2 1 0))
              (setq b (getdist "\n梁宽<300>:"))
              (if (null b) (setq b 300.0))
              (setq h (getdist "\n梁高<600>:"))
              (if (null h) (setq h 600.0))
              (setq z (getdist "\n梁底标高<2400>:"))
              (if (null z) (setq z (+ (at-bim:level-z) 2400.0)))
              (at-bim:ai-beam p1 p2 b h z nil)))))
  (princ))

(defun at-bim:slab-ui (/ pts p th)
  "插入板（交互，闭合边界）。"
  "nil"
  "示例: (at-bim:slab-ui)"
  (@:help '("插入板：拾取闭合边界，按板厚与当前层顶生成"))
  (setq p (getpoint "\n板边界起点:"))
  (if p
      (progn
        (setq pts (list (at-bim:pt-2d (trans p 1 0))))
        (while (setq p (getpoint "\n下一点(回车结束):"))
          (setq pts (append pts (list (at-bim:pt-2d (trans p 1 0))))))
        (if (< (length pts) 3)
            (princ "\n至少需要三个点。")
            (progn
              (setq th (getdist "\n板厚<120>:"))
              (if (null th) (setq th 120.0))
              (at-bim:ai-slab pts th nil
                              (list (cons "TOP" (at-bim:level-z))))))))
  (princ))

(defun at-bim:stair-ui (/ p1 p2 w steps rise z)
  "插入直跑楼梯（交互）。"
  "nil"
  "示例: (at-bim:stair-ui)"
  (@:help '("插入直跑楼梯"))
  (setq p1 (getpoint "\n梯段起点:"))
  (if p1
      (progn
        (setq p2 (getpoint (trans p1 1 0) "\n梯段终点:"))
        (if p2
            (progn
              (setq p1 (trans p1 1 0)
                    p2 (trans p2 1 0))
              (setq w (getdist "\n梯段宽<1200>:"))
              (if (null w) (setq w 1200.0))
              (setq steps (getint "\n踏步数<10>:"))
              (if (null steps) (setq steps 10))
              (setq rise (getdist "\n单级高<150>:"))
              (if (null rise) (setq rise 150.0))
              (setq z (at-bim:level-z))
              (at-bim:ai-stair p1 p2 w steps rise z nil)))))
  (princ))

(princ)
