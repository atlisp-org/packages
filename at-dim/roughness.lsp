;; roughness.lsp — GB/T 131 表面粗糙度符号（基本/去除材料/不去除材料）
;; 交互入口 at-dim:roughness，AI 入口 at-dim:ai-roughness / at-dim:ai-roughness-edit
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null point:mid) (require 'point:*))
(if (null layer:make) (require 'layer:*))

;; 块内 Ra 文字定位点与宽度因子（单位块坐标，块内文字高度为 1）
(setq at-dim:*roughness-text-pt* '(1.6 2.0 0.0)
      at-dim:*roughness-wf* 0.8)

(defun at-dim:roughness-config (sym default / val)
  "读取粗糙度相关配置项，配置不存在时返回 default。"
  "任意值"
  "(at-dim:roughness-config '@dim:roughness-default \"Ra 6.3\")"
  (setq val (if (member '@:get-config (atoms-family 0))
              (@:get-config sym)))
  (if val val default))

(defun at-dim:roughness-mode (mode / m)
  "规范化粗糙度符号模式，返回 basic、removed 或 prohibited。"
  "字符串"
  "(at-dim:roughness-mode \"R\") => \"removed\""
  (setq m (strcase (if (stringp mode) mode "")))
  (cond
    ((member m '("REMOVED" "R")) "removed")
    ((member m '("PROHIBITED" "P")) "prohibited")
    (t "basic")))

(defun at-dim:roughness-mode-label (mode)
  "返回粗糙度符号模式的中文名称。"
  "字符串"
  "(at-dim:roughness-mode-label \"removed\") => \"去除材料\""
  (cond
    ((= (at-dim:roughness-mode mode) "removed") "去除材料")
    ((= (at-dim:roughness-mode mode) "prohibited") "不去除材料")
    (t "基本符号")))

(defun at-dim:roughness-next-mode (mode / m)
  "按 基本→去除材料→不去除材料→基本 循环切换模式。"
  "字符串"
  "(at-dim:roughness-next-mode \"basic\") => \"removed\""
  (setq m (at-dim:roughness-mode mode))
  (cond
    ((= m "basic") "removed")
    ((= m "removed") "prohibited")
    (t "basic")))

(defun at-dim:roughness-block-name (mode)
  "返回模式对应的固定块名。"
  "字符串"
  "(at-dim:roughness-block-name \"removed\") => \"AT-ROUGHNESS-REMOVED\""
  (strcat "AT-ROUGHNESS-" (strcase (at-dim:roughness-mode mode))))

(defun at-dim:roughness-points (mode / m p0 p1 p2 extra)
  "返回单位粗糙度符号几何 (p0 p1 p2 extra)。p0 为顶点，短边 1.4、方向 120°，
长边 2.8、方向 60°；extra 为 nil、(\"bar\" 起点 终点) 或 (\"circle\" 圆心 半径)。"
  "(点表) (p0 p1 p2 extra)"
  "(at-dim:roughness-points \"basic\")"
  (setq m (at-dim:roughness-mode mode)
        p0 '(0.0 0.0)
        p1 (polar p0 (* 2.0 (/ pi 3.0)) 1.4)
        p2 (polar p0 (/ pi 3.0) 2.8)
        extra nil)
  (cond
    ((= m "removed")
      (setq extra (list "bar" p1 (polar p0 (/ pi 3.0) 1.4))))
    ((= m "prohibited")
      (setq extra (list "circle" (polar p0 (/ pi 2.0) 0.7) 0.35))))
  (list p0 p1 p2 extra))

(defun at-dim:roughness-height (scale / h)
  "计算粗糙度符号文字高度：@dim:textheight × scale，配置无效时按 2.5 处理。"
  "实数"
  "(at-dim:roughness-height 1.0)"
  (setq h (at-dim:roughness-config '@dim:textheight 2.5))
  (if (not (and (numberp h) (> h 0.0))) (setq h 2.5))
  (if (not (and (numberp scale) (> scale 0.0))) (setq scale 1.0))
  (* h scale))

(defun at-dim:roughness-ra (ra / s)
  "规范化 Ra 文本：空值取 @dim:roughness-default，纯数字自动补 \"Ra \" 前缀。"
  "字符串"
  "(at-dim:roughness-ra \"3.2\") => \"Ra 3.2\""
  (setq s (if (and (stringp ra) (/= "" (vl-string-trim " \t" ra)))
            ra
            (at-dim:roughness-config '@dim:roughness-default "Ra 6.3")))
  (if (numberp s) (setq s (rtos s 2 2)))
  (if (not (stringp s)) (setq s "Ra 6.3"))
  (setq s (vl-string-trim " \t" s))
  (if (= s "") (setq s "Ra 6.3"))
  (if (distof s)
      (strcat "Ra " s)
    s))

(defun at-dim:roughness-target-layer (/ lyr)
  "返回放置图层：@dim:roughness-layer 非空则用之并确保存在，否则用当前层。"
  "字符串"
  "(at-dim:roughness-target-layer)"
  (setq lyr (at-dim:roughness-config '@dim:roughness-layer ""))
  (if (and (stringp lyr) (/= "" (vl-string-trim " \t" lyr)))
      (at-dim:ensure-layer (vl-string-trim " \t" lyr))
    (getvar "clayer")))

(defun at-dim:roughness-local (pt ang s lp / x y)
  "把块内局部点 lp 按比例 s、旋转 ang 变换到以 pt 为基点的世界坐标。"
  "三维点"
  "(at-dim:roughness-local '(0 0 0) 0.0 2.5 '(1 1 0))"
  (setq x (* s (car lp))
        y (* s (cadr lp)))
  (list (+ (car pt) (- (* x (cos ang)) (* y (sin ang))))
        (+ (cadr pt) (+ (* x (sin ang)) (* y (cos ang))))
        (caddr pt)))

(defun at-dim:roughness-line (p1 p2)
  "在块定义中创建一条 LINE（块内单位几何）。"
  "图元名 或 nil"
  "(at-dim:roughness-line '(0 0) '(1 0))"
  (entmake (list '(0 . "LINE") '(100 . "AcDbEntity") '(8 . "0")
                 '(100 . "AcDbLine")
                 (cons 10 (at-dim:pt3 p1))
                 (cons 11 (at-dim:pt3 p2)))))

(defun at-dim:roughness-circle (cen rad)
  "在块定义中创建一个 CIRCLE（块内单位几何）。"
  "图元名 或 nil"
  "(at-dim:roughness-circle '(0 0) 0.35)"
  (entmake (list '(0 . "CIRCLE") '(100 . "AcDbEntity") '(8 . "0")
                 '(100 . "AcDbCircle")
                 (cons 10 (at-dim:pt3 cen))
                 (cons 40 rad))))

(defun at-dim:roughness-attdef (/ p)
  "在块定义中创建标签 RA 的属性定义，默认值 Ra 6.3。"
  "图元名 或 nil"
  "(at-dim:roughness-attdef)"
  (setq p at-dim:*roughness-text-pt*)
  (entmake (list '(0 . "ATTDEF") '(100 . "AcDbEntity") '(8 . "0")
                 '(100 . "AcDbText")
                 (cons 10 p) '(40 . 1.0) '(1 . "Ra 6.3")
                 '(50 . 0.0) (cons 41 at-dim:*roughness-wf*)
                 '(51 . 0.0) '(7 . "Standard") '(71 . 0) '(72 . 0)
                 (cons 11 p)
                 '(100 . "AcDbAttributeDefinition")
                 '(3 . "输入表面粗糙度 Ra 值") '(2 . "RA")
                 '(70 . 0) '(73 . 0) '(74 . 0))))

(defun at-dim:roughness-make-block (mode / name m pts p0 p1 p2 extra)
  "确保模式对应的块定义存在（首次调用创建 LINE/CIRCLE + ATTDEF），返回块名。"
  "字符串 或 nil"
  "(at-dim:roughness-make-block \"basic\") => \"AT-ROUGHNESS-BASIC\""
  (setq m (at-dim:roughness-mode mode)
        name (at-dim:roughness-block-name m))
  (if (tblsearch "BLOCK" name)
      name
    (if (entmake (list '(0 . "BLOCK") '(100 . "AcDbEntity") '(8 . "0")
                       '(100 . "AcDbBlockBegin") (cons 2 name) '(70 . 0)
                       '(10 0.0 0.0 0.0) (cons 3 name) '(1 . "")))
        (progn
          (setq pts (at-dim:roughness-points m)
                p0 (car pts)
                p1 (cadr pts)
                p2 (caddr pts)
                extra (nth 3 pts))
          (at-dim:roughness-line p0 p1)
          (at-dim:roughness-line p0 p2)
          (if extra
            (cond
              ((= (car extra) "bar")
                (at-dim:roughness-line (cadr extra) (caddr extra)))
              ((= (car extra) "circle")
                (at-dim:roughness-circle (cadr extra) (caddr extra)))))
          (at-dim:roughness-attdef)
          (entmake (list '(0 . "ENDBLK") '(100 . "AcDbEntity") '(8 . "0")
                         '(100 . "AcDbBlockEnd")))
          name)
      nil)))

(defun at-dim:roughness-hex (str / i n c v)
  "把十六进制句柄字符串转换为整数，用于比较新旧句柄。"
  "整数"
  "(at-dim:roughness-hex \"1A\") => 26"
  (setq n 0
        i 1)
  (while (<= i (strlen str))
    (setq c (strcase (substr str i 1))
          v (cond
              ((and (>= c "0") (<= c "9")) (- (ascii c) 48))
              ((and (>= c "A") (<= c "F")) (- (ascii c) 55))
              (t 0))
          n (+ (* n 16) v)
          i (1+ i)))
  n)

(defun at-dim:roughness-find-insert (name pt / ss i e h hi best besth)
  "兜底查找刚创建的粗糙度 INSERT：按块名和插入点筛选，取句柄最大(最新)的一个。
仅在 entlast 未落在新 INSERT 上时调用。"
  "INSERT ename 或 nil"
  "(at-dim:roughness-find-insert \"AT-ROUGHNESS-BASIC\" '(0 0 0))"
  (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 name)))
        i 0
        best nil
        besth -1)
  (while (and ss (< i (sslength ss)))
    (setq e (ssname ss i)
          h (at-dim:dxf e 5)
          hi (at-dim:roughness-hex (if h h "0")))
    (if (and (equal (at-dim:pt3 (at-dim:dxf e 10))
                    (at-dim:pt3 pt) 1.0e-9)
             (> hi besth))
      (setq best e
            besth hi))
    (setq i (1+ i)))
  best)

(defun at-dim:roughness-insert (pt ang scale mode ra layer
                                / name h ins attp lyr)
  "按指定参数插入粗糙度块并创建 RA 属性，返回 INSERT ename（内部入口，无交互）。"
  "INSERT ename 或 nil"
  "(at-dim:roughness-insert '(0 0 0) 0.0 1.0 \"basic\" \"Ra 6.3\" \"0\")"
  (setq name (at-dim:roughness-make-block mode)
        h (at-dim:roughness-height scale)
        lyr (if (and (stringp layer) (/= "" layer)) layer (getvar "clayer"))
        pt (at-dim:pt3 pt))
  (if (and name (> h 0.0)
           (entmake (list '(0 . "INSERT") '(100 . "AcDbEntity")
                          (cons 8 lyr) '(100 . "AcDbBlockReference")
                          (cons 2 name) (cons 10 pt)
                          (cons 41 h) (cons 42 h) (cons 43 h)
                          (cons 50 ang) '(66 . 1) '(70 . 0))))
      (progn
        (setq attp (at-dim:roughness-local pt ang h
                                           at-dim:*roughness-text-pt*))
        (entmake (list '(0 . "ATTRIB") '(100 . "AcDbEntity")
                       (cons 8 lyr) '(100 . "AcDbText")
                       (cons 10 attp) (cons 40 h)
                       (cons 1 (at-dim:roughness-ra ra))
                       (cons 50 ang) (cons 41 at-dim:*roughness-wf*)
                       '(51 . 0.0) '(7 . "Standard") '(71 . 0) '(72 . 0)
                       (cons 11 attp)
                       '(100 . "AcDbAttribute")
                       '(2 . "RA") '(70 . 0) '(73 . 0) '(74 . 0)))
        (entmake (list '(0 . "SEQEND") '(100 . "AcDbEntity")
                       (cons 8 lyr) '(100 . "AcDbSequenceEnd")))
        ;; 含属性 INSERT 在 SEQEND 完成后 entlast 才稳定指向 INSERT
        (setq ins (entlast))
        (if (not (and ins (= "INSERT" (at-dim:dxf0 ins 0))
                      (= name (at-dim:dxf ins 2))))
          (setq ins (at-dim:roughness-find-insert name pt)))
        (if ins
          (progn (entupd ins) ins)
          nil))
    nil))

(defun at-dim:ai-roughness (pt ang scale mode ra / ins)
  "AI 入口：在 pt 插入粗糙度符号块。ang 为旋转弧度，scale 为文字高度倍数，
mode 为 basic/removed/prohibited，ra 为字符串或 nil；返回 INSERT ename，失败返回 nil。"
  "INSERT ename 或 nil"
  "(at-dim:ai-roughness '(0 0 0) 0.0 1.0 \"removed\" \"Ra 3.2\")"
  (setq ins nil)
  (cond
    ((not (listp pt))
      (princ "\nat-dim:ai-roughness: 插入点 pt 无效。"))
    ((not (and (numberp scale) (> scale 0.0)))
      (princ "\nat-dim:ai-roughness: 比例 scale 必须为正数。"))
    (t
      (setq ins (at-dim:roughness-insert pt
                                         (if (numberp ang) ang 0.0)
                                         scale mode ra (getvar "clayer")))
      (if (null ins)
        (princ "\nat-dim:ai-roughness: 块定义或插入创建失败。"))))
  ins)

(defun at-dim:ai-roughness-edit (ins ra / att found)
  "AI 入口：按 RA 标签修改粗糙度块属性值，返回 t/nil。"
  "t 或 nil"
  "(at-dim:ai-roughness-edit ins \"Ra 1.6\")"
  (if (= (type ins) 'VLA-OBJECT)
    (setq ins (vlax-vla-object->ename ins)))
  (setq ra (at-dim:roughness-ra ra))
  (if (and ins (= "INSERT" (at-dim:dxf0 ins 0)))
    (progn
      (setq att (entnext ins))
      (while (and att (= "ATTRIB" (at-dim:dxf0 att 0)))
        (if (= "RA" (strcase (at-dim:dxf att 2)))
          (progn
            (if (assoc 1 (entget att))
              (progn
                (entmod (subst (cons 1 ra) (assoc 1 (entget att)) (entget att)))
                (entupd att)
                (setq found t)))))
        (setq att (entnext att)))
      (if found (entupd ins))
      found)
    nil))

(defun at-dim:roughness-update (ins ang scale ra / h pt att attp)
  "更新预览块的旋转角、比例与 RA 文本，返回 t/nil。"
  "t 或 nil"
  "(at-dim:roughness-update ins 0.5 1.0 \"Ra 6.3\")"
  (if (and ins (= "INSERT" (at-dim:dxf0 ins 0)))
    (progn
      (setq h (at-dim:roughness-height scale)
            pt (at-dim:dxf ins 10))
      (at-dim:set-dxf ins 41 h)
      (at-dim:set-dxf ins 42 h)
      (at-dim:set-dxf ins 43 h)
      (at-dim:set-dxf ins 50 ang)
      (setq att (entnext ins))
      (while (and att (= "ATTRIB" (at-dim:dxf0 att 0)))
        (if (= "RA" (strcase (at-dim:dxf att 2)))
          (progn
            (setq attp (at-dim:roughness-local pt ang h
                                               at-dim:*roughness-text-pt*))
            (at-dim:set-dxf att 10 attp)
            (at-dim:set-dxf att 11 attp)
            (at-dim:set-dxf att 40 h)
            (at-dim:set-dxf att 50 ang)
            (at-dim:set-dxf att 1 ra)))
        (setq att (entnext att)))
      (entupd ins)
      t)
    nil))

(defun at-dim:roughness-set-layer (ins layer / att)
  "把粗糙度块参照及其属性、结束标记改到指定图层，返回 t/nil。"
  "t 或 nil"
  "(at-dim:roughness-set-layer ins \"DIM\")"
  (if (and ins layer (= "INSERT" (at-dim:dxf0 ins 0)))
    (progn
      (at-dim:set-dxf ins 8 layer)
      (setq att (entnext ins))
      (while (and att (= "ATTRIB" (at-dim:dxf0 att 0)))
        (at-dim:set-dxf att 8 layer)
        (setq att (entnext att)))
      (if (and att (= "SEQEND" (at-dim:dxf0 att 0)))
        (at-dim:set-dxf att 8 layer))
      t)
    nil))

(defun at-dim:roughness-delete (ins / att nxt)
  "删除粗糙度块参照及其全部属性和结束标记，返回 t/nil。"
  "t 或 nil"
  "(at-dim:roughness-delete ins)"
  (if (and ins (= "INSERT" (at-dim:dxf0 ins 0)))
    (progn
      (setq att (entnext ins))
      (while (and att (= "ATTRIB" (at-dim:dxf0 att 0)))
        (setq nxt (entnext att))
        (entdel att)
        (setq att nxt))
      (if (and att (= "SEQEND" (at-dim:dxf0 att 0)))
        (entdel att))
      (entdel ins)
      t)
    nil))

(defun at-dim:roughness (/ *error* clayer0 osmode0 undo-on preview mode ra
                          scale ang pt layer tlay gr code data key done res)
  "命令入口：动态放置 GB/T 131 表面粗糙度符号，返回放置的 INSERT ename。"
  "INSERT ename 或 nil"
  "(at-dim:roughness)"
  (defun *error* (msg)
    "出错时清理预览并恢复图层/捕捉设置。"
    "nil"
    "(*error* msg)"
    (if preview (at-dim:roughness-delete preview))
    (if undo-on (vl-catch-all-apply 'at-dim:undo-end nil))
    (if clayer0 (setvar "clayer" clayer0))
    (if osmode0 (setvar "osmode" osmode0))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*")))
      (princ (strcat "\n表面粗糙度: " msg)))
    nil)
  (setq clayer0 (getvar "clayer")
        osmode0 (getvar "osmode")
        undo-on nil
        preview nil
        scale 1.0
        ang 0.0
        done nil)
  (initget "B R P")
  (setq mode (getkword "\n选择模式 [基本(B)/去除材料(R)/不去除材料(P)] <R>: "))
  (if (null mode) (setq mode "R"))
  (setq mode (at-dim:roughness-mode mode))
  (setq ra (at-dim:roughness-ra
             (getstring T (strcat "\n输入 Ra 值 <"
                                  (at-dim:roughness-config
                                    '@dim:roughness-default "Ra 6.3")
                                  ">: "))))
  (setq pt (getpoint "\n指定被测表面的顶点: "))
  (if (null pt)
    (progn
      (princ "\n未指定顶点，已取消。")
      (setvar "clayer" clayer0)
      (setvar "osmode" osmode0)
      (princ)
      nil)
    (progn
      (at-dim:undo-begin)
      (setq undo-on t
            layer "ROUGHNESS-PREVIEW")
      (at-dim:ensure-layer layer)
      (setq preview (at-dim:roughness-insert
                      (at-dim:pt3 pt) ang scale mode ra layer))
      (if (null preview)
        (progn
          (princ "\n无法创建粗糙度符号预览。")
          (at-dim:undo-end)
          (setq undo-on nil)
          (setvar "osmode" osmode0)
          (princ)
          nil)
        (progn
          (setvar "osmode" 0)
          (princ
            (strcat "\n当前模式: " (at-dim:roughness-mode-label mode)
                    "；移动鼠标旋转，[+/-] 缩放，[M] 切换模式，"
                    "[T] 修改 Ra，左键放置，Esc 取消。"))
          (while (not done)
            (setq gr (grread t 15 0)
                  code (car gr)
                  data (cadr gr))
            (cond
              ((= code 5)
                (if (and data
                         (> (distance (at-dim:pt2d pt) (at-dim:pt2d data))
                            1.0e-9))
                  (progn
                    (setq ang (- (angle (at-dim:pt2d pt) (at-dim:pt2d data))
                                 (/ pi 2.0)))
                    (at-dim:roughness-update preview ang scale ra))))
              ((= code 3)
                (setq done t))
              ((= code 2)
                (setq key (strcase (chr data)))
                (cond
                  ((member data '(3 27))
                    (setq done 'cancel))
                  ((member key '("+" "="))
                    (setq scale (min 20.0 (* scale 1.1)))
                    (at-dim:roughness-update preview ang scale ra))
                  ((member key '("-" "_"))
                    (setq scale (max 0.05 (/ scale 1.1)))
                    (at-dim:roughness-update preview ang scale ra))
                  ((= key "M")
                    (setq mode (at-dim:roughness-next-mode mode))
                    (at-dim:roughness-delete preview)
                    (setq preview (at-dim:roughness-insert
                                    (at-dim:pt3 pt) ang scale mode ra layer))
                    (if preview
                      (princ (strcat "\n模式: "
                                     (at-dim:roughness-mode-label mode)))
                      (setq done 'cancel)))
                  ((= key "T")
                    (setq key (getstring T (strcat "\n输入 Ra 值 <" ra ">: ")))
                    (if (/= "" (vl-string-trim " \t" key))
                      (setq ra (at-dim:roughness-ra key)))
                    (at-dim:roughness-update preview ang scale ra))))
              ((member code '(11 25))
                (setq done 'cancel))))
          (setvar "osmode" osmode0)
          (if (eq done 'cancel)
            (progn
              (at-dim:roughness-delete preview)
              (setq preview nil)
              (at-dim:undo-end)
              (setq undo-on nil)
              (setvar "clayer" clayer0)
              (princ "\n已取消表面粗糙度标注。")
              (princ)
              nil)
            (progn
              (setq tlay (at-dim:roughness-target-layer))
              (at-dim:roughness-set-layer preview tlay)
              (setq res preview
                    preview nil)
              (at-dim:undo-end)
              (setq undo-on nil)
              (setvar "clayer" clayer0)
              (princ (strcat "\n已放置表面粗糙度符号: " ra))
              (princ)
              res)))))))
