;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / mep.lsp — M4-5 管线与设备
;; 管线：3D 点表 + 直径 → 逐段圆柱，注册为 PIPE 构件
;; 设备：插入图块 → 包围盒 → 注册为 EQUIPMENT 构件
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "画管线" "(at-bim:pipe-ui)")
(@:add-menu "BIM" "放置设备" "(at-bim:equipment-ui)")

(defvar '*at-bim:pipe-layer* "BIM-PIPE" "管线图层")
(defvar '*at-bim:equip-layer* "BIM-EQUIP" "设备图层")

(defun at-bim:make-cyl (p1 p2 r layer color / e)
  "沿 p1→p2 生成圆柱，返回 ename 或 nil。"
  "ename 或 nil"
  "示例: (at-bim:make-cyl '(0 0 0) '(3000 0 0) 50.0 \"BIM-PIPE\" 4)"
  (if (or (null r) (<= r 0.0) (equal p1 p2))
      nil
      (progn
        (command "_.cylinder" p1 r "A" p2)
        (setq e (entlast))
        (if (and e (equal (cdr (assoc 0 (entget e))) "3DSOLID"))
            (progn
              (entmod (append (entget e) (list (cons 8 layer) (cons 62 color))))
              e)
            nil))))

(defun at-bim:pts-bbox (pts r / x0 y0 z0 x1 y1 z1 p)
  "点表包围盒（外扩半径 r）：(x0 y0 z0 x1 y1 z1)。"
  "list"
  "示例: (at-bim:pts-bbox pts 50.0)"
  (setq p (car pts)
        x0 (- (car p) r) x1 (+ (car p) r)
        y0 (- (cadr p) r) y1 (+ (cadr p) r)
        z0 (- (caddr p) r) z1 (+ (caddr p) r))
  (foreach p pts
    (setq x0 (min x0 (- (car p) r)) x1 (max x1 (+ (car p) r))
          y0 (min y0 (- (cadr p) r)) y1 (max y1 (+ (cadr p) r))
          z0 (min z0 (- (caddr p) r)) z1 (max z1 (+ (caddr p) r))))
  (list x0 y0 z0 x1 y1 z1))

(defun at-bim:ai-pipe (pts dia opts / n made bb level en)
  "AI 入口：按 3D 点表生成管线（逐段圆柱），返回 ename；失败 nil。
pts: 三维点表；dia: 管径（mm）；opts: (\"LEVEL\" . \"L1\") 等。"
  "ename 或 nil"
  "示例: (at-bim:ai-pipe '((0 0 3000) (6000 0 3000) (6000 4000 3000)) 100.0 nil)"
  (if (or (null pts) (< (length pts) 2) (null dia) (<= dia 0.0))
      (progn (princ "\nat-bim:ai-pipe: 参数不合法。") nil)
      (progn
        (at-bim:ensure-layer *at-bim:pipe-layer* 4)
        (setq n 0)
        (while (< n (1- (length pts)))
          (if (at-bim:make-cyl (nth n pts) (nth (1+ n) pts) (/ dia 2.0)
                               *at-bim:pipe-layer* 4)
              nil)
          (setq n (1+ n)))
        ;; 用最后一段的圆柱作为"代表实体"，再合并成整体
        (setq en (entlast))
        (if (null en)
            nil
            (progn
              (setq bb (at-bim:pts-bbox pts (/ dia 2.0)))
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "PIPE" level
               (list (cons "PTS" pts) (cons "D" (float dia))
                     (cons "Z" (nth 2 bb)) (cons "H" (- (nth 5 bb) (nth 2 bb))))
               (list (list (nth 0 bb) (nth 1 bb))
                     (list (nth 3 bb) (nth 1 bb))
                     (list (nth 3 bb) (nth 4 bb))
                     (list (nth 0 bb) (nth 4 bb)))
               nil opts)
              (princ (strcat "\n管线已生成（" (itoa (1- (length pts)))
                             " 段，DN" (rtos dia 2 0) "）。"))
              en)))))

(defun at-bim:reclass-element (en cls typ / d id)
  "把已注册构件改到另一个 CLASS/TYPE（保留几何和 LData）。"
  "ename"
  "示例: (at-bim:reclass-element en \"DUCT\" \"DUCT-400\")"
  (setq d (at-bim:get-data en))
  (if d
      (progn
        (setq id (cdr (assoc "ID" d)))
        (setq d (cons (cons "CLASS" cls)
                      (vl-remove-if (function (lambda (p) (equal (car p) "CLASS"))) d)))
        (setq d (cons (cons "TYPE" typ)
                      (vl-remove-if (function (lambda (p) (equal (car p) "TYPE"))) d)))
        (at-bim:set-data en d)
        (if id (at-bim:tag en id (at-bim:class-code cls))))
      nil)
  en)

(defun at-bim:ai-flow (pts dia z opts cls typ
                       / p3 i en opts2)
  "AI 入口：把 2D/3D 路径生成圆形管线/风管/电缆近似实体，返回 ename。"
  "ename 或 nil"
  "示例: (at-bim:ai-flow '((0 0) (6000 0)) 100.0 2300.0 nil \"DUCT\" \"DUCT-400\")"
  (setq i 0 p3 nil)
  (foreach p pts
    (if (and (numberp (car p)) (numberp (cadr p)))
        (setq p3 (cons (list (car p) (cadr p)
                            (if (numberp (caddr p)) (caddr p) z)) p3)))
    (setq i (1+ i)))
  (setq p3 (reverse p3))
  (if (< (length p3) 2)
      nil
      (progn
        (setq opts2 (cons (cons "D" dia) opts))
        (setq en (at-bim:ai-pipe p3 dia opts2))
        (if en (at-bim:reclass-element en cls typ))
        en)))

(defun at-bim:ai-mep-box (pt w d h z opts cls typ
                          / en level pset)
  "AI 入口：用轴对齐盒体表示设备/灯具/阀门，返回 ename。"
  "ename 或 nil"
  "示例: (at-bim:ai-mep-box '(0 0) 600 600 1200 0.0 nil \"EQUIPMENT\" \"MEP-EQUIPMENT\")"
  (if (or (null pt) (null w) (null d) (null h) (<= w 0.0) (<= d 0.0) (<= h 0.0))
      nil
      (progn
        (if (null z) (setq z 0.0))
        (setq en (at-bim:make-box pt w d h z *at-bim:equip-layer*))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level))
                    pset (at-bim:opt opts "PSET" nil))
              (at-bim:register-element
               en cls level
               (list (cons "PT" pt) (cons "W" (float w)) (cons "D" (float d))
                     (cons "H" (float h)) (cons "Z" (float z))
                     (cons "NAME" (at-bim:opt opts "NAME" "")))
               (list (list (- (car pt) (/ w 2.0)) (- (cadr pt) (/ d 2.0)))
                     (list (+ (car pt) (/ w 2.0)) (- (cadr pt) (/ d 2.0)))
                     (list (+ (car pt) (/ w 2.0)) (+ (cadr pt) (/ d 2.0)))
                     (list (- (car pt) (/ w 2.0)) (+ (cadr pt) (/ d 2.0))))
               nil
               (list (cons "TYPE" typ) (cons "PSET" pset)))
              en)))))

(defun at-bim:ai-equipment (blk pt opts / en bb level z0 z1 out)
  "AI 入口：在 pt 插入设备图块并注册为 EQUIPMENT 构件，返回 ename；失败 nil。"
  "ename 或 nil"
  "示例: (at-bim:ai-equipment \"风机盘管\" '(1000 2000 0.0) nil)"
  (if (or (null blk) (null (tblsearch "BLOCK" blk)) (null pt))
      (progn (princ (strcat "\nat-bim:ai-equipment: 图块不存在或参数缺失: "
                            (vl-princ-to-string blk))) nil)
      (progn
        (setvar "ATTREQ" 0)
        (command "_.insert" blk pt 1.0 1.0 0.0)
        (setq en (entlast))
        (if (or (null en) (not (equal (cdr (assoc 0 (entget en))) "INSERT")))
            (progn (princ "\nat-bim:ai-equipment: 插入失败。") nil)
            (progn
              (entmod (append (entget en) (list (cons 8 *at-bim:equip-layer*))))
              (setq bb (at-bim:bbox en))
              (if (null bb)
                  (progn (princ "\nat-bim:ai-equipment: 图块没有有效包围盒。") nil)
                  (progn
                    (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
                    (setq z0 (caddr pt)
                          z1 (+ z0 (at-bim:opt opts "HEIGHT" 1000.0)))
                    (at-bim:register-element
                     en "EQUIPMENT" level
                     (list (cons "BLOCK" blk) (cons "Z" (float z0))
                           (cons "H" (float (- z1 z0))))
                     (list (list (nth 0 bb) (nth 1 bb))
                           (list (nth 2 bb) (nth 1 bb))
                           (list (nth 2 bb) (nth 3 bb))
                           (list (nth 0 bb) (nth 3 bb)))
                     nil opts)
                    (princ (strcat "\n设备已放置：" blk "。"))
                    en)))))))

(defun at-bim:pipe-ui (/ pts p dia)
  "交互：逐点拾取管线路径，生成 3D 管。"
  "nil"
  "示例: (at-bim:pipe-ui)"
  (@:help '("画管线：连续拾取 3D 路径点，输入管径"))
  (setq p (getpoint "\n管线起点:"))
  (if p
      (progn
        (setq pts (list (trans p 1 0)))
        (while (setq p (getpoint "\n下一点(回车结束):"))
          (setq pts (append pts (list (trans p 1 0)))))
        (if (< (length pts) 2)
            (princ "\n至少两个点。")
            (progn
              (setq dia (getdist "\n管径 DN<100>:"))
              (if (null dia) (setq dia 100.0))
              (at-bim:ai-pipe pts dia nil)))))
  (princ))

(defun at-bim:equipment-ui (/ blk p h)
  "交互：插入设备图块并注册。"
  "nil"
  "示例: (at-bim:equipment-ui)"
  (@:help '("放置设备：输入图块名，指定插入点"))
  (setq blk (getstring "\n设备图块名:"))
  (if (= blk "")
      (princ "\n已取消。")
      (progn
        (setq p (getpoint "\n插入点:"))
        (if p
            (progn
              (setq p (trans p 1 0))
              (setq h (getdist "\n设备高度<1000>:"))
              (if (null h) (setq h 1000.0))
              (at-bim:ai-equipment blk p (list (cons "HEIGHT" h)))))))
  (princ))

(princ)
