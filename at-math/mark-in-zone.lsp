(defun @math:mark-in-ss (ent-nums)
  (if (and (setq ent-nums (vl-remove-if-not 
			  '(lambda (x) 
			    (string:numberp 
			     (entity:getdxf x 1)))
			  ent-nums))
	   (setq ent-nums (vl-sort 
			  ent-nums
			  '(lambda (x y) 
			    (>= 
			     (atof (entity:getdxf x 1))
			     (atof (entity:getdxf y 1))))))
	   (setq ent-nums (list:group-by 
			  ent-nums
			  '(lambda (x y) 
			    (= 
			     (atof (entity:getdxf x 1))
			     (atof (entity:getdxf y 1)))))))
      (progn
	(foreach nmax (car ent-nums) 
		 (entity:putdxf 
		  (entity:make-circle 
		   (point:centroid 
		    (setq box (entity:getbox nmax 0)))
		   (* 0.5 (apply 'distance box)))
		  62
		  1))
	(foreach nmin (last ent-nums) 
		 (entity:putdxf 
		  (entity:make-circle 
		   (point:centroid 
		    (setq box (entity:getbox nmin 0)))
		   (* 0.5 (apply 'distance box)))
		  62
		  3)))))

(defun @math:mark-in-lwpl (/ ent-nums) 
  (@::prompt '("区域标数：筛分多段线区域中的最大最小数，大数用红圈，小数用绿圈。"))
  (setq zone (pickset:to-list (ssget (list '(0 . "lwpolyline")
					   (cons 8 (@:get-config '@math:layer-of-zone))))))
  (foreach
   lwpl zone
   (if (setq ent-nums (pickset:to-list 
                      (ssget "wp" (curve:get-points lwpl) '((0 . "text")))))
       (@math:mark-in-ss  ent-nums))))
(defun @math:mark-in-w ()
  (@::prompt '("筛分框选的最大最小数，大数用红圈，小数用绿圈。"))
  (if (setq ent-nums (pickset:to-list 
                      (ssget '((0 . "text")))))
      (@math:mark-in-ss ent-nums))
  )

;;; ---------------------------------------------------------------- 分级分色

(defun @math:range-split (str / lst vals res x)
  "解析阈值串 \"0,10,100,1000\" 为升序去重的实数表。"
  "实数表，空/非法返回 nil"
  "(@math:range-split \"0,10,100,1000\")"
  (if (and str (/= "" (setq str (vl-string-trim " \t" str))))
      (progn
        (setq lst (string:to-list str ","))
        (foreach s lst
          (setq s (vl-string-trim " \t" s))
          (if (and (/= "" s) (string:numberp s))
              (setq vals (cons (atof s) vals))))
        (setq vals (vl-sort vals (function (lambda (a b) (< a b)))))
        (foreach v vals
          (if (or (null res) (> (abs (- v (car res))) 1e-9))
              (setq res (cons v res))))
        (if res (reverse res)))))

(defun @math:text-num (ent / typ s)
  "取 TEXT/MTEXT/TCH_TEXT 的数值；非数字返回 nil。"
  "实数或 nil"
  "(@math:text-num (car (entsel)))"
  (setq typ (entity:getdxf ent 0)
        s (entity:getdxf ent 1))
  (cond
    ((not (member typ '("TEXT" "MTEXT" "ATTRIB")))
     (if (and typ (= "TCH_" (substr typ 1 4))
              (= 'str (type s)))
         (if (string:numberp (vl-string-trim " \t" s))
             (atof (vl-string-trim " \t" s)))
         nil))
    ((/= 'str (type s)) nil)
    ((= typ "MTEXT")
     (while (vl-string-search "\\P" s)
       (setq s (vl-string-subst " " "\\P" s)))
     (setq s (vl-string-trim " \t" (vl-string-translate "{}" "  " s)))
     (if (string:numberp s) (atof s) nil))
    (t
     (setq s (vl-string-trim " \t" s))
     (if (string:numberp s) (atof s) nil))))

(defun @math:classify-nums (ents breaks / n res i v rec)
  "按阈值表把数值文字分档，返回 ((档号 . ename表) ...)，档号从 1 开始。"
  "关联表"
  "(@math:classify-nums ents '(0 10 100 1000))"
  (setq n (length breaks))
  (foreach e ents
    (if (setq v (@math:text-num e))
        (progn
          (setq i 0)
          (while (and (< i n) (>= v (nth i breaks)))
            (setq i (1+ i)))
          (if (< i 1) (setq i 1))
          (setq rec (assoc i res))
          (if rec
              (setq res (subst (cons i (append (cdr rec) (list e)))
                               rec res))
              (setq res (append res (list (cons i (list e)))))))))
  (if res
      (vl-sort res (function (lambda (a b) (< (car a) (car b)))))))

(defun @math:ai-mark-ranges (ents breaks colors radius layer
                            / groups i clr e box cen r rad circles cnt)
  "AI 入口：按数值区间分色画圆框（无交互）。
ents: 文字图元表/选择集；breaks: 阈值表（升序）；colors: 颜色号表（循环）；
radius: 圆半径，nil 按包围盒长边×0.6；layer: 图层，nil 用 MARK-RANGE。
返回 (计数表 圆ename表)，失败 nil。"
  "list 或 nil"
  "(@math:ai-mark-ranges ents '(0 10 100 1000) '(1 3 5 7) nil nil)"
  (setq groups (@math:classify-nums
                 (if (= 'pickset (type ents)) (pickset:to-list ents) ents)
                 breaks))
  (if (null groups)
      (progn (princ "\n没有可分类的数值文字。") nil)
      (progn
        (setq layer (if layer layer "MARK-RANGE"))
        (if (not (tblsearch "LAYER" layer))
            (layer:make layer nil nil nil))
        (setq colors (if colors colors '(1 3 5 7 2 6 4 8))
              i 0)
        (foreach g groups
          (setq clr (nth (rem i (length colors)) colors))
          (foreach e (cdr g)
            (if (setq box (entity:getbox e 0))
                (progn
                  (setq cen (point:mid (car box) (cadr box))
                        r (if (numberp radius)
                              radius
                              (* 0.6 (max (- (car (cadr box)) (car (car box)))
                                          (- (cadr (cadr box)) (cadr (car box)))))))
                  (setq rad (entity:make-circle
                              (list (car cen) (cadr cen) 0.0) r))
                  (if rad
                      (progn
                        (entity:putdxf rad 62 clr)
                        (entity:putdxf rad 8 layer)
                        (setq circles (cons rad circles)))))))
          (setq cnt (cons (cons (car g) (length (cdr g))) cnt)
                i (1+ i)))
        (list (reverse cnt) (reverse circles)))))

(defun @math:range-label (i breaks / lo hi dz res)
  "生成第 i 档的区间文字（固定两位小数，不受 DIMZIN 影响）。"
  "字符串"
  "(@math:range-label 1 '(0 10 100 1000))"
  (setq lo (nth (1- i) breaks)
        hi (nth i breaks)
        dz (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq res (if hi
                (strcat (rtos lo 2 2) " ~ " (rtos hi 2 2))
                (strcat "≥ " (rtos lo 2 2))))
  (setvar "DIMZIN" dz)
  res)

(defun @math:mark-ranges (/ ss ents str breaks pt layer colors res cnt i h lo hi idx)
  "交互入口：框选或全图数值文字 → 输入阈值 → 分色圆框 + 可选图例。"
  "（计数表 圆表）或 nil"
  "(@math:mark-ranges)"
  (@::prompt '("按数值区间分色画圆框：大数红、小数绿可自定义；可插入图例。"))
  (setq ss (ssget '((0 . "TEXT,MTEXT,TCH_TEXT"))))
  (if (null ss)
      (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,TCH_TEXT")))))
  (if (null ss)
      (progn (princ "\n未找到文字。") nil)
      (progn
        (setq ents (pickset:to-list ss))
        (setq str (getstring t "\n阈值（逗号分隔，回车按 min/max 等分 4 段）: "))
        (setq breaks (@math:range-split str))
        (if (null breaks)
            (progn
              (setq i 0)
              (setq breaks nil)
              (foreach e ents
                (if (setq v (@math:text-num e))
                    (setq breaks (cons v breaks))))
              (if (< (length breaks) 2)
                  (setq breaks nil)
                  (progn
                    (setq breaks (vl-sort breaks (function (lambda (a b) (< a b)))))
                    (setq lo (car breaks)
                          hi (car (reverse breaks))
                          breaks nil)
                    (if (equal lo hi 1e-9)
                        (setq breaks (list lo))
                        (progn
                          (setq i 1)
                          (while (< i 4)
                            (setq breaks (append breaks
                                                 (list (+ lo (* i (/ (- hi lo) 4.0))))))
                            (setq i (1+ i)))))))))
        (if (null breaks)
            (progn (princ "\n阈值无效或文字数量不足。") nil)
            (progn
              (setq res (@math:ai-mark-ranges ents breaks nil nil nil))
              (setq pt (getpoint "\n图例插入点（回车不插入）: "))
              (if (and pt res)
                  (progn
                    (setq h (getvar "TEXTSIZE"))
                    (if (or (null h) (<= h 0.0)) (setq h 2.5))
                    (foreach g (car res)
                      (setq idx (car g))
                      (entity:make-circle
                        (list (+ (car pt) h) (- (cadr pt) (* idx h 3.0)) 0.0)
                        (* h 0.8))
                      (entity:putdxf (entlast) 62
                                     (nth (rem (1- idx) 8)
                                          '(1 3 5 7 2 6 4 8)))
                      (entity:make-text
                        (@math:range-label idx breaks)
                        (list (+ (car pt) (* h 2.0))
                              (- (cadr pt) (* idx h 3.0)) 0.0)
                        h 0 1.0 0 "LB"))
              res)))))))
