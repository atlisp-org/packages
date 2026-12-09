;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat/stat-extra.lsp — 三角网数据交换：CSV 导出 / 导入
;; 格式（两段，逗号分隔）：
;;   点号,X,Y,Z
;;   1,0.000,0.000,0.000
;;   ...
;;   面,i1,i2,i3
;;   1,1,2,3
;; 面索引从 1 开始。简化版（未 CAD 实测）：只做文本互转与 3DFACE 重建，
;; 不做坐标精度/单位换算。提供无交互 AI 入口 at-stat:ai-*，失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menus
 '(("统计2"
    ("三角网导出CSV" "(at-stat:export-tri)")
    ("三角网导入CSV" "(at-stat:import-tri)"))))

;; ============ 公共辅助 ============

(defun at-stat:tri-num-p (s / c)
  "判断字符串是否形如数字（首字符为数字、正负号或小数点）。"
  "T / nil"
  "(at-stat:tri-num-p \"1.5\") => T"
  (if (or (null s) (/= 'str (type s)) (= "" s))
      nil
      (progn
        (setq c (substr s 1 1))
        (if (or (vl-string-search c "0123456789")
                (= c "-") (= c "+") (= c "."))
            t
            nil))))

(defun at-stat:tri-num (s)
  "数值化：数字原样转实数，字符串按 atof 解析，其余返回 0.0。"
  "实数"
  "(at-stat:tri-num \"12.5\") => 12.5"
  (cond
   ((numberp s) (float s))
   ((and (stringp s) (/= "" (at-stat:trim s)))
    (atof (at-stat:trim s)))
   (t 0.0)))

(defun at-stat:tri-face (p1 p2 p3)
  "内部：按三个三维点创建 3DFACE，返回 ename 或 nil。"
  "ename / nil"
  "(at-stat:tri-face '(0 0 0) '(10 0 0) '(0 10 0))"
  (entmakex (vl-remove nil
                       (list '(0 . "3DFACE")
                             '(100 . "AcDbEntity")
                             '(100 . "AcDbFace")
                             (cons 10 p1)
                             (cons 11 p2)
                             (cons 12 p3)
                             (cons 13 p3)
                             '(70 . 0)))))

;; ============ 1. 导出三角网 CSV ============

(defun at-stat:ai-export-tri (pts faces file / fp p f i res)
  "AI 调用入口：把点表与三角面索引表导出为 CSV（点号+面 两段）。
  pts: ((x y z) ...)；faces: ((i1 i2 i3) ...)，索引从 1 开始；
  file: 输出 CSV 路径。成功返回文件路径，参数无效或无法写入返回 nil。
  示例: (at-stat:ai-export-tri '((0 0 0) (10 0 0) (0 10 0))
                               '((1 2 3)) \"d:/tri.csv\")"
  "文件路径 / nil"
  "示例: (at-stat:ai-export-tri pts faces \"d:/tri.csv\")"
  (if (or (null pts) (not (listp pts)) (null file) (/= 'str (type file)))
      (progn (princ "\nat-stat:ai-export-tri: 点表或文件路径无效") nil)
      (progn
        (setq fp (vl-catch-all-apply 'open (list file "w")))
        (if (or (null fp) (vl-catch-all-error-p fp))
            (progn
              (princ (strcat "\nat-stat:ai-export-tri: 无法写入 " file))
              nil)
            (progn
              (write-line "点号,X,Y,Z" fp)
              (setq i 0)
              (foreach p pts
                (setq i (1+ i))
                (write-line (strcat (itoa i) ","
                                    (at-stat:fmt (at-stat:tri-num (car p)) 3) ","
                                    (at-stat:fmt (at-stat:tri-num (cadr p)) 3) ","
                                    (at-stat:fmt (at-stat:tri-num (caddr p)) 3))
                            fp))
              (write-line "面,i1,i2,i3" fp)
              (setq i 0)
              (foreach f faces
                (setq i (1+ i))
                (write-line (strcat (itoa i) ","
                                    (itoa (if (numberp (car f)) (fix (car f)) 0)) ","
                                    (itoa (if (numberp (cadr f)) (fix (cadr f)) 0)) ","
                                    (itoa (if (numberp (caddr f)) (fix (caddr f)) 0)))
                            fp))
              (close fp)
              (setq res (if (findfile file) (findfile file) file))
              (princ (strcat "\n三角网已导出: " res))
              res)))))

(defun at-stat:tri-point-index (p pts / i hit n q)
  "内部：在点表中找与 p 重合（容差 1e-6）的 1 基索引，没有返回 nil。"
  "整数 / nil"
  "(at-stat:tri-point-index '(0 0 0) '((0 0 0) (10 0 0)))"
  (setq i 0 hit nil n (length pts))
  (while (and (null hit) (< i n))
    (setq q (nth i pts))
    (if (and (equal (at-stat:tri-num (car p)) (at-stat:tri-num (car q)) 1e-6)
             (equal (at-stat:tri-num (cadr p)) (at-stat:tri-num (cadr q)) 1e-6)
             (equal (at-stat:tri-num (caddr p)) (at-stat:tri-num (caddr q)) 1e-6))
        (setq hit (1+ i)))
    (setq i (1+ i)))
  hit)

(defun at-stat:tri-from-faces (ents / pts faces e d vs p idx)
  "内部：从 3DFACE 图元列表提取 (点表 . 面索引表)。"
  "(点表 . 面表) / nil"
  "(at-stat:tri-from-faces (pickset:to-list (ssget '((0 . \"3DFACE\")))))"
  (setq pts nil faces nil)
  (foreach e ents
    (setq d (entget e))
    (if (= "3DFACE" (cdr (assoc 0 d)))
        (progn
          (setq vs (list (cdr (assoc 10 d))
                         (cdr (assoc 11 d))
                         (cdr (assoc 12 d)))
                faces
                (cons
                 (mapcar
                  '(lambda (p / idx)
                     (setq idx (at-stat:tri-point-index p pts))
                     (if idx
                         idx
                         (progn
                           (setq pts (append pts (list p)))
                           (length pts))))
                  vs)
                 faces)))))
  (if faces (cons pts (reverse faces)) nil))

(defun at-stat:export-tri (/ ents tri file)
  "三角网导出CSV（交互）：选择 3DFACE，导出点表与面索引到 CSV。"
  "文件路径 / nil"
  "(at-stat:export-tri)"
  (setq ents (at-stat:to-ents (ssget '((0 . "3DFACE")))))
  (if (null ents)
      (progn (princ "\n未选择 3DFACE。") nil)
      (progn
        (setq tri (at-stat:tri-from-faces ents))
        (if (null tri)
            (progn (princ "\n没有可导出的三角面。") nil)
            (progn
              (setq file (getfiled "导出三角网 CSV" "tri.csv" "csv" 1))
              (if (null file)
                  (progn (princ "\n未指定文件。") nil)
                  (at-stat:ai-export-tri (car tri) (cdr tri) file)))))))

;; ============ 2. 导入三角网 CSV ============

(defun at-stat:ai-import-tri (file / rows cells first mode pts faces p f)
  "AI 调用入口：读取导出格式的三角网 CSV，返回 (点表 . 面表)。
  file: CSV 路径（点号,X,Y,Z 段 + 面,i1,i2,i3 段，索引从 1 开始）。
  成功返回 (点表 . 面表)，点表元素为 (x y z)、面表元素为 (i1 i2 i3)；
  文件打不开或没有有效数据返回 nil。
  示例: (at-stat:ai-import-tri \"d:/tri.csv\")"
  "(点表 . 面表) / nil"
  "示例: (at-stat:ai-import-tri \"d:/tri.csv\")"
  (setq rows (at-stat:csv-read file))
  (if (null rows)
      (progn (princ "\nat-stat:ai-import-tri: 读不到数据") nil)
      (progn
        (setq pts nil faces nil mode "pt")
        (foreach cells rows
          (setq first (at-stat:trim (if (car cells) (car cells) "")))
          (cond
           ((= first "面") (setq mode "face"))
           ((= first "点号") (setq mode "pt"))
           ((= mode "face")
            (if (at-stat:tri-num-p first)
                (progn
                  (setq f (list (fix (at-stat:tri-num (if (cadr cells) (cadr cells) "")))
                                (fix (at-stat:tri-num (if (caddr cells) (caddr cells) "")))
                                (fix (at-stat:tri-num (if (cadddr cells) (cadddr cells) "")))))
                  (setq faces (cons f faces)))))
           ((at-stat:tri-num-p first)
            (setq p (list (at-stat:tri-num (if (cadr cells) (cadr cells) ""))
                          (at-stat:tri-num (if (caddr cells) (caddr cells) ""))
                          (at-stat:tri-num (if (cadddr cells) (cadddr cells) ""))))
            (setq pts (cons p pts)))))
        (if (or (null pts) (null faces))
            (progn (princ "\nat-stat:ai-import-tri: 缺少点表或面表") nil)
            (cons (reverse pts) (reverse faces))))))

(defun at-stat:import-tri (/ file tri i p f e res)
  "三角网导入CSV（交互）：选择 CSV，重建 3DFACE 并返回新图元表。"
  "3DFACE ename 表 / nil"
  "(at-stat:import-tri)"
  (setq file (getfiled "导入三角网 CSV" "tri.csv" "csv" 0))
  (if (null file)
      (progn (princ "\n未指定文件。") nil)
      (progn
        (setq tri (at-stat:ai-import-tri file))
        (if (null tri)
            nil
            (progn
              (command "_.UNDO" "Begin")
              (setq i 0 res nil)
              (foreach f (cdr tri)
                (setq p nil)
                (foreach idx f
                  (setq p (cons (nth (1- idx) (car tri)) p)))
                (setq p (reverse p))
                (if (= 3 (length p))
                    (progn
                      (setq e (at-stat:tri-face (car p) (cadr p) (caddr p)))
                      (if e (progn
                              (setq res (cons e res))
                              (setq i (1+ i)))))))
              (command "_.UNDO" "End")
              (princ (strcat "\n导入了 " (itoa i) " 个 3DFACE，"
                             (itoa (length (car tri))) " 个点"))
              (reverse res))))))

(princ)

;; ============ 导出多段线顶点（补充） ============

(defun at-stat:ai-export-poly (pl file / d pts f i p)
  "导出多边：把多段线/直线顶点导出 CSV（序号,X,Y,Z）。
   返回导出点数，失败返回 nil。"
  "整数或 nil"
  "(at-stat:ai-export-poly (car (entsel)) \"C:/poly.csv\")"
  (setq d (entget pl))
  (if (or (null d) (null file))
      (progn (princ "at-stat:ai-export-poly: 参数无效") nil)
      (progn
        (setq pts nil)
        (cond
          ((= "LINE" (cdr (assoc 0 d)))
           (setq pts (list (cdr (assoc 10 d)) (cdr (assoc 11 d)))))
          (t
           (foreach x d
             (if (= 10 (car x)) (setq pts (cons (cdr x) pts))))
           (setq pts (reverse pts))))
        (if (or (null pts) (null (setq f (open file "w"))))
            (progn (princ "at-stat:ai-export-poly: 无顶点或无法写入") nil)
            (progn
              (write-line "序号,X,Y,Z" f)
              (setq i 0)
              (foreach p pts
                (setq i (1+ i))
                (write-line (strcat (itoa i) ","
                                    (at-stat:fmt (car p) 3) ","
                                    (at-stat:fmt (cadr p) 3) ","
                                    (at-stat:fmt (if (numberp (caddr p)) (caddr p) 0.0) 3))
                            f))
              (close f)
              i)))))

(@:add-menus
 '(("统计3"
    ("导出多边" "(at-stat:export-poly)"))))

(defun at-stat:export-poly (/ e f n)
  (if (setq e (car (entsel "\n选择多段线/直线: ")))
      (progn
        (setq f (getstring t "\nCSV 路径: "))
        (setq n (at-stat:ai-export-poly e f))
        (if n (princ (strcat "\n已导出 " (itoa n) " 个顶点")))))
  (princ))

;; ============ 编号面积 / 标注矩形（补充） ============

(defun at-stat:ai-number-areas (ents start digits layer / res e a i txt p bb)
  "编号面积：给闭合曲线编号并写「序号:面积」。返回文字表。"
  "ename 列表或 nil"
  "(at-stat:ai-number-areas (ssget) 1 0 nil)"
  (setq start (if (numberp start) (fix start) 1)
        res nil
        i 0)
  (foreach e (if (eq 'pickset (type ents)) (pickset:to-list ents) ents)
    (setq a (vl-catch-all-apply
             'vla-get-area
             (list (vl-catch-all-apply 'vlax-ename->vla-object (list e)))))
    (if (and a (not (vl-catch-all-error-p a)) (> a 0))
        (progn
          (setq bb (at-stat:ent-box e))
          (if bb
              (progn
                (setq p (list (/ (+ (car bb) (caddr bb)) 2.0)
                              (/ (+ (cadr bb) (cadddr bb)) 2.0) 0.0))
                (setq txt (strcat (itoa (+ start i)) ":" (at-stat:fmt a 2)))
                (setq e (at-stat:mk-text txt p 2.5 layer))
                (if e (setq res (cons e res)))
                (setq i (1+ i)))))))
  (if res (reverse res) nil))

(defun at-stat:ent-box (e / b)
  "取图元包围盒 (x1 y1 x2 y2)。"
  "list 或 nil"
  "(at-stat:ent-box (car (entsel)))"
  (setq b (vl-catch-all-apply 'entity:getbox (list e 0)))
  (if (or (vl-catch-all-error-p b) (null b))
      nil
      (list (car (car b)) (cadr (car b)) (car (cadr b)) (cadr (cadr b)))))

(defun at-stat:mk-text (txt p h layer / e)
  "建文字。"
  "ename 或 nil"
  "(at-stat:mk-text \"x\" '(0 0) 2.5 nil)"
  (setq e (if (null entity:make-text)
              (progn (require 'entity:*) (entity:make-text txt p h 0.0 0.8 0.0 "LB"))
              (entity:make-text txt p h 0.0 0.8 0.0 "LB")))
  (if e
      (progn (if layer (entity:putdxf e 8 layer)) e)
      nil))

(defun at-stat:ai-dim-rect (rect offset layer / bb ms p1 p2 p3 p4 tp dim res)
  "标注矩形：按包围盒加宽/高两个对齐标注。返回标注表。"
  "ename 列表或 nil"
  "(at-stat:ai-dim-rect (car (entsel)) 200 nil)"
  (setq bb (at-stat:ent-box rect))
  (if (null bb)
      (progn (princ "at-stat:ai-dim-rect: 无包围盒") nil)
      (progn
        (setq ms (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object)))
              offset (if (and (numberp offset) (/= offset 0)) offset 200.0)
              res nil
              p1 (list (car bb) (cadr bb) 0.0)
              p2 (list (caddr bb) (cadr bb) 0.0)
              p3 (list (car bb) (cadr bb) 0.0)
              p4 (list (car bb) (cadddr bb) 0.0)
              tp (list (/ (+ (car bb) (caddr bb)) 2.0)
                       (- (cadr bb) offset) 0.0))
        (setq dim (vl-catch-all-apply
                   'vla-AddDimAligned
                   (list ms (vlax-3d-point p1) (vlax-3d-point p2)
                         (vlax-3d-point tp))))
        (if (not (vl-catch-all-error-p dim))
            (progn
              (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
              (setq res (cons (vlax-vla-object->ename dim) res))))
        (setq tp (list (- (car bb) offset)
                       (/ (+ (cadr bb) (cadddr bb)) 2.0) 0.0))
        (setq dim (vl-catch-all-apply
                   'vla-AddDimAligned
                   (list ms (vlax-3d-point p3) (vlax-3d-point p4)
                         (vlax-3d-point tp))))
        (if (not (vl-catch-all-error-p dim))
            (progn
              (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
              (setq res (cons (vlax-vla-object->ename dim) res))))
        (if res (reverse res) nil))))

;; ============ 挖空面积（补充） ============

(defun at-stat:ai-area-net (curves / outer a inners res e bb ob)
  "挖空面积：第一个曲线为外轮廓，其余完全在其包围盒内的曲线面积扣除。
   返回净面积实数，失败返回 nil。"
  "实数或 nil"
  "(at-stat:ai-area-net (list outer inner1 inner2))"
  (setq curves (if (eq 'pickset (type curves)) (pickset:to-list curves) curves))
  (if (or (null curves) (< (length curves) 1))
      (progn (princ "at-stat:ai-area-net: 参数无效") nil)
      (progn
        (setq outer (car curves)
              a (vl-catch-all-apply
                 'vla-get-area
                 (list (vl-catch-all-apply 'vlax-ename->vla-object (list outer)))))
        (if (or (vl-catch-all-error-p a) (null a))
            nil
            (progn
              (setq bb (at-stat:ent-box outer) res a)
              (foreach e (cdr curves)
                (setq ob (at-stat:ent-box e))
                (if (and ob bb
                         (>= (car ob) (car bb)) (>= (cadr ob) (cadr bb))
                         (<= (caddr ob) (caddr bb)) (<= (cadddr ob) (cadddr bb)))
                    (progn
                      (setq a (vl-catch-all-apply
                               'vla-get-area
                               (list (vl-catch-all-apply
                                      'vlax-ename->vla-object (list e)))))
                      (if (and a (not (vl-catch-all-error-p a)) (> a 0))
                          (setq res (- res a))))))
              res)))))
