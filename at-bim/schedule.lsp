;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / schedule.lsp — M3-3 BOM 工程量清单（tg306:bom-estimate 模板移植）
;; 按楼层/类别/规格/截面/材质汇总构件数量与单量/总量，支持 TSV / CSV 导出。
;; 工程量来源与 at-bim:schedule-data 一致（LData 参数 + 实体体积），不引入交互。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:--bom-num (v)
  "把参数值转成实数；非数值返回 0.0。"
  "实数"
  "示例: (at-bim:--bom-num 3) => 3.0"
  (if (numberp v) (float v) 0.0))

(defun at-bim:--bom-solid-vol (en / v)
  "读取实体体积（mm³）；非实体或读取失败返回 0.0。"
  "实数（mm³）"
  "示例: (at-bim:--bom-solid-vol (entlast))"
  (setq v (vl-catch-all-apply 'vla-get-Volume (list (at-bim:->obj en))))
  (if (vl-catch-all-error-p v) 0.0 (at-bim:--bom-num v)))

(defun at-bim:--bom-volume (data cls pp en / d l out h)
  "构件体积（m³）：管线按路径全长，设备/空间按参数，其余取 ACIS 体积。"
  "实数（m³）"
  "示例: (at-bim:--bom-volume (at-bim:get-data (entlast)) \"WALL\" nil (entlast))"
  (cond
    ((member cls '("PIPE" "DUCT" "CABLE" "TRAY"))
      (setq d (at-bim:--bom-num (cdr (assoc "D" pp)))
        l (at-bim:path-len (cdr (assoc "PTS" pp))))
      (if (and (> d 0.0) (> l 0.0))
        (* pi (/ d 2.0) (/ d 2.0) l 1e-9)
        (/ (at-bim:--bom-solid-vol en) 1000000000.0)))
    ((equal cls "EQUIPMENT")
      (setq out (cdr (assoc "OUTLINE" data))
        h (at-bim:--bom-num (cdr (assoc "H" pp))))
      (if out (/ (* (at-bim:poly-area out) h) 1000000000.0) 0.0))
    ((equal cls "SPACE")
      (/ (* (at-bim:--bom-num (cdr (assoc "AREA" pp)))
          (at-bim:--bom-num (cdr (assoc "H" pp)))) 1000000000.0))
    (T (/ (at-bim:--bom-solid-vol en) 1000000000.0))))

(defun at-bim:--bom-area (data cls pp / out inner area)
  "构件平面面积（m²）：轮廓面积扣内环，SPACE 取参数面积。"
  "实数（m²）"
  "示例: (at-bim:--bom-area (at-bim:get-data (entlast)) \"WALL\" nil)"
  (if (equal cls "SPACE")
    (/ (at-bim:--bom-num (cdr (assoc "AREA" pp))) 1000000.0)
    (progn
      (setq out (cdr (assoc "OUTLINE" data))
            inner (cdr (assoc "INNER" data))
            area  (if out (at-bim:poly-area out) 0.0))
      (if inner (setq area (- area (at-bim:poly-area inner))))
      (/ area 1000000.0))))

(defun at-bim:--bom-length (cls pp / pts p1 p2 len)
  "构件长度（m）：梁取两端点距离，管线/墙取路径全长（闭合墙含收尾段）。"
  "实数（m）"
  "示例: (at-bim:--bom-length \"BEAM\" nil)"
  (cond
    ((equal cls "BEAM")
      (setq p1 (cdr (assoc "P1" pp))
        p2 (cdr (assoc "P2" pp)))
      (if (and p1 p2) (/ (distance p1 p2) 1000.0) 0.0))
    ((member cls '("PIPE" "DUCT" "CABLE" "TRAY"))
      (/ (at-bim:path-len (cdr (assoc "PTS" pp))) 1000.0))
    ((equal cls "WALL")
      (setq pts (cdr (assoc "PTS" pp))
        len (at-bim:path-len pts))
      (if (and pts (cdr (assoc "CLOSED" pp)) (> (length pts) 1))
        (setq len (+ len (distance (car pts) (car (reverse pts))))))
      (/ len 1000.0))
    (T 0.0)))

(defun at-bim:--bom-section (cls pp len / w d h th b width steps rise name blk)
  "构件截面/长度描述，用于 BOM 的「长度/截面」列。"
  "字符串"
  "示例: (at-bim:--bom-section \"BEAM\" '((\"B\" . 300.0) (\"H\" . 600.0)) 6.0)"
  (setq w (at-bim:--bom-num (cdr (assoc "W" pp)))
        d     (at-bim:--bom-num (cdr (assoc "D" pp)))
        h     (at-bim:--bom-num (cdr (assoc "H" pp)))
        th    (at-bim:--bom-num (cdr (assoc "TH" pp)))
        b     (at-bim:--bom-num (cdr (assoc "B" pp)))
        width (at-bim:--bom-num (cdr (assoc "WIDTH" pp)))
        steps (at-bim:--bom-num (cdr (assoc "STEPS" pp)))
        rise  (at-bim:--bom-num (cdr (assoc "RISE" pp)))
        name  (cdr (assoc "NAME" pp))
        blk   (cdr (assoc "BLOCK" pp)))
  (cond
    ((equal cls "WALL")
      (strcat "厚" (rtos th 2 0) "x高" (rtos h 2 0)
        (if (cdr (assoc "CLOSED" pp)) " 环" "")))
    ((equal cls "COLUMN")
      (strcat (rtos w 2 0) "x" (rtos d 2 0) "x" (rtos h 2 0)))
    ((equal cls "BEAM")
      (strcat (rtos b 2 0) "x" (rtos h 2 0) " L=" (rtos len 2 3) "m"))
    ((member cls '("SLAB" "FLOOR"))
      (strcat "厚" (rtos th 2 0)))
    ((equal cls "STAIR")
      (strcat "宽" (rtos width 2 0) " " (itoa (fix steps))
        "级 高" (rtos rise 2 0)))
    ((member cls '("PIPE" "DUCT" "CABLE" "TRAY"))
      (strcat "DN" (rtos d 2 0)))
    ((member cls '("EQUIPMENT" "LIGHT" "SENSOR"))
      (cond
        ((and (> w 0.0) (> d 0.0) (> h 0.0))
          (strcat (rtos w 2 0) "x" (rtos d 2 0) "x" (rtos h 2 0)))
        ((and name (/= name "")) name)
        ((and blk (/= blk "")) blk)
        (T "")))
    ((equal cls "SPACE")
      (strcat "净高" (rtos h 2 0)))
    (T "")))

(defun at-bim:--bom-type (data cls / typ)
  "构件规格名：优先用户 TYPE，默认的 <CLASS>-<类型码> 退化为类名。"
  "字符串"
  "示例: (at-bim:--bom-type (at-bim:get-data (entlast)) \"BEAM\")"
  (setq typ (cdr (assoc "TYPE" data)))
  (if (or (null typ) (= typ "")
      (equal typ (strcat cls "-" (itoa (at-bim:class-code cls)))))
    cls
    typ))

(defun at-bim:--bom-class-rank (cls / codes i hit)
  "构件类别排序号（按 *at-bim:class-codes* 顺序），未知返回 99。"
  "整数"
  "示例: (at-bim:--bom-class-rank \"WALL\") => 0"
  (setq codes *at-bim:class-codes*
        i     0
        hit   99)
  (foreach c codes
    (if (and (= hit 99) (equal (car c) cls))
      (setq hit i))
    (setq i (1+ i)))
  hit)

(defun at-bim:--bom-level-rank (level / raw i hit)
  "楼层在项目楼层表中的序号；未登记返回 999。"
  "整数"
  "示例: (at-bim:--bom-level-rank \"L1\") => 0"
  (setq raw (at-bim:level-raw)
        i   0
        hit 999)
  (foreach l raw
    (if (and (= hit 999) (equal (cdr (assoc "ID" l)) level))
      (setq hit i))
    (setq i (1+ i)))
  hit)

(defun at-bim:--bom-accum (rows key vol area len weight dens pp / hit)
  "把单个构件累加进同 key 的 BOM 行，返回更新后的行表。"
  "list"
  "示例: (at-bim:--bom-accum nil '(\"L1\" \"WALL\" \"T\" \"S\" \"M\") 1.0 1.0 1.0 1.0 nil nil)"
  (setq hit (assoc key rows))
  (if hit
    (setq rows
      (subst (list key
          (1+ (nth 1 hit))
          (+ vol (nth 2 hit))
          (+ area (nth 3 hit))
          (+ len (nth 4 hit))
          (+ weight (nth 5 hit))
          (nth 6 hit)
          (nth 7 hit))
        hit rows))
    (setq rows (cons (list key 1 vol area len weight dens pp) rows)))
  rows)

(defun at-bim:--bom-format (item / key qty vol area len weight dens pp level cls spec
    section mat basis total unit note)
  "把累加行转成 8 列字符串：楼层/类别/规格/长度/截面/数量/单量/总量/备注。"
  "list"
  "示例: (at-bim:--bom-format (list '(\"L1\" \"WALL\" \"T\" \"S\" \"M\") 1 1.0 1.0 0.0 0.0 nil nil))"
  (setq key (nth 0 item)
        qty     (nth 1 item)
        vol     (nth 2 item)
        area    (nth 3 item)
        len     (nth 4 item)
        weight  (nth 5 item)
        dens    (nth 6 item)
        pp      (nth 7 item)
        level   (nth 0 key)
        cls     (nth 1 key)
        spec    (nth 2 key)
        section (nth 3 key)
        mat     (nth 4 key))
  ;; 主计量口径：管线取长度，空间取面积，钢材取重量，其余实体取体积
  (setq basis
    (cond
      ((and (member cls '("PIPE" "DUCT" "CABLE" "TRAY")) (> len 0.0)) "m")
      ((equal cls "SPACE") "m2")
      ((and (> weight 0.0) (numberp dens) (>= dens 7000.0)) "kg")
      ((> vol 0.0) "m3")
      ((> area 0.0) "m2")
      ((> len 0.0) "m")
      (T "count")))
  (setq total
    (cond
      ((= basis "m") len)
      ((= basis "m2") area)
      ((= basis "kg") weight)
      ((= basis "m3") vol)
      (T (float qty))))
  (setq unit (if (> qty 0) (/ total qty) total))
  (setq note (strcat "单位=" basis))
  (if (and mat (/= mat ""))
    (setq note (strcat note " 材质=" mat)))
  (if (and (/= basis "kg") (> weight 0.0))
    (setq note (strcat note " 重量=" (rtos weight 2 1) "kg")))
  (if (and (/= basis "m3") (> vol 0.0))
    (setq note (strcat note " 体积=" (rtos vol 2 3) "m3")))
  (if (and (/= basis "m2") (> area 0.0))
    (setq note (strcat note " 面积=" (rtos area 2 2) "m2")))
  (if (and (/= basis "m") (> len 0.0))
    (setq note (strcat note " 长度=" (rtos len 2 2) "m")))
  (list level cls spec section (itoa qty)
    (rtos unit 2 3) (rtos total 2 3) note))

(defun at-bim:bom-rows (/ rows e data cls level pp mat dens vol area len section
    spec key weight seq sortkey sorted out)
  "生成 BOM 工程量清单行（8 列字符串表：楼层 类别 规格 长度/截面 数量 单量 总量 备注）。
  按楼层、类别、规格、截面、材质分组累加；数量为构件数，单量/总量按主计量口径汇总
  （管线长度 m、空间面积 m²、钢材重量 kg、其余实体体积 m³），备注明示单位与其他量。
  返回 ((楼层 类别 规格 长度/截面 数量 单重/单量 总重/总量 备注) ...)。"
  "list"
  "示例: (at-bim:bom-rows)"
  (setq rows nil)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e))
    (if data
      (progn
        (setq cls (cdr (assoc "CLASS" data))
              level (if (cdr (assoc "LEVEL" data))
                          (cdr (assoc "LEVEL" data))
                          "?")
              pp    (cdr (assoc "PARAMS" data))
              mat   (cdr (assoc "MATERIAL" data)))
        (if (null mat) (setq mat ""))
        (setq vol (at-bim:--bom-volume data cls pp e)
              area    (at-bim:--bom-area data cls pp)
              len     (at-bim:--bom-length cls pp)
              dens    (at-bim:density (if (= mat "") nil mat))
              weight  (if (and dens (> vol 0.0)) (* vol dens) 0.0)
              section (at-bim:--bom-section cls pp len)
              spec    (at-bim:--bom-type data cls)
              key     (list level cls spec section mat))
        (setq rows (at-bim:--bom-accum rows key vol area len weight dens pp)))))
  (setq seq 0
    sorted nil)
  (foreach r rows
    (setq sortkey (+ (* (at-bim:--bom-level-rank (car (car r))) 1000)
                     (at-bim:--bom-class-rank (cadr (car r))))
          sorted  (cons (list sortkey seq r) sorted)
          seq     (1+ seq))
)
  (setq sorted (vl-sort sorted
      (function
        (lambda (a b)
          (if (= (car a) (car b))
            (< (cadr a) (cadr b))
            (< (car a) (car b)))))))
  (setq out nil)
  (foreach s sorted
    (setq out (cons (at-bim:--bom-format (caddr s)) out)))
  (reverse out))

(defun at-bim:bom-estimate ()
  "兼容 tg306:bom-estimate 的 BOM 模板入口（无交互）：返回 BOM 行表。
  同 at-bim:bom-rows；插入 CAD 表格由调用方自行处理。"
  "list"
  "示例: (at-bim:bom-estimate)"
  (at-bim:bom-rows))

(defun at-bim:ai-bom (/ rows out)
  "AI 入口：BOM 工程量清单，返回制表符分隔的多行文本（8 列，含表头）。"
  "string"
  "示例: (at-bim:ai-bom)"
  (setq rows (at-bim:bom-rows)
    out "楼层\t类别\t规格\t长度/截面\t数量\t单重/单量\t总重/总量\t备注\n")
  (foreach row rows
    (setq out (strcat out (at-bim:join row "\t") "\n")))
  out)

(defun at-bim:--bom-csv-cell (v / s)
  "BOM CSV 单元格：含逗号或引号时加双引号并转义。"
  "字符串"
  "示例: (at-bim:--bom-csv-cell \"a,b\")"
  (setq s (cond ((null v) "")
      ((stringp v) v)
      ((numberp v) (rtos v 2 3))
      (T (vl-princ-to-string v))))
  (if (or (vl-string-search "," s) (vl-string-search "\"" s))
    (strcat "\"" (vl-string-translate "\"" "\"\"" s) "\"")
    s))

(defun at-bim:ai-bom-csv (path / rows fp)
  "AI 入口：BOM 工程量清单导出 CSV，返回路径；失败 nil。
  path 为 nil 时写到当前 DWG 同目录 <图名>-BOM.csv。"
  "字符串或 nil"
  "示例: (at-bim:ai-bom-csv \"C:/tmp/bom.csv\")"
  (if (or (null path) (not (stringp path)) (= path ""))
    (setq path (strcat (getvar "DWGPREFIX")
        (vl-filename-base (getvar "DWGNAME")) "-BOM.csv")))
  (setq rows (at-bim:bom-rows)
    fp (open path "w"))
  (if (null fp)
    (progn (princ (strcat "\nat-bim:ai-bom-csv: 无法写入 " path)) nil)
    (progn
      (write-line "楼层,类别,规格,长度/截面,数量,单重/单量,总重/总量,备注" fp)
      (foreach row rows
        (write-line (at-bim:join
            (mapcar 'at-bim:--bom-csv-cell row) ",")
          fp))
      (close fp)
      (princ (strcat "\nBOM CSV 已导出：" path))
      path)))

(defun at-bim:bom-export (path)
  "导出 BOM CSV（兼容 tg306:bom-export 命名）；等同 at-bim:ai-bom-csv。"
  "字符串或 nil"
  "示例: (at-bim:bom-export \"C:/tmp/bom.csv\")"
  (at-bim:ai-bom-csv path))

(princ)
