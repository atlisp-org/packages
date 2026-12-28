;;; ============================================================
;;; at-structure/portal-frame.lsp — 门式刚架构件表（复现 iMini 门钢构件表）
;;; 专用列：编号 / 类别（柱·梁·檩条·支撑）/ 规格 / 材质 / 长度 / 数量
;;;        / 单重 / 总重 / 备注，并自动汇总合计。
;;; AI 入口：at-structure:ai-portal-frame-table
;;;          at-structure:ai-portal-frame-from-texts
;;; ============================================================

(@:add-menu "结构工具" "门钢构件表" "(at-structure:portal-frame-table)")

(defun at-structure:portal-row (item / no cat spec len qty mat note g total)
  "内部：把一条构件数据整理成表格行（编号 类别 规格 材质 长度 数量 单重 总重 备注）。
  item: (编号 类别 规格 长度 数量 材质 备注)。"
  "字符串列表"
  "(at-structure:portal-row '(\"GJ-1\" \"柱\" \"H400x200x8x13\" 6000 2 \"Q355B\" \"\"))"
  (setq no (nth 0 item) cat (nth 1 item) spec (nth 2 item)
        len (nth 3 item) qty (nth 4 item) mat (nth 5 item) note (nth 6 item))
  (setq g (at-structure:profile-weight spec))
  (setq total (if (and g len qty) (* g (/ len 1000.0) qty) 0.0))
  (list (if no no "")
        (if cat cat "")
        (if spec spec "")
        (if mat mat "")
        (if len (at-structure:fmt len 0) "")
        (if qty (at-structure:fmt qty 0) "")
        (if g (at-structure:fmt g 2) "")
        (at-structure:fmt total 2)
        (if note note "")))

(defun at-structure:ai-portal-frame-table (items pt layer
                                           / rows item total colw)
  "AI 入口：门式刚架构件表（含类别/材质列与合计），返回图元表。
  items: 构件数据表，每项 (编号 类别 规格 长度mm 数量 材质 备注)；
        类别取 \"柱\" \"梁\" \"檩条\" \"支撑\" 等；长度单位 mm。
  pt: 表格左上角；layer: 图层（nil 用当前层）。
  示例: (at-structure:ai-portal-frame-table
          '((\"GJ-1\" \"梁\" \"H400x200x8x13\" 6000 2 \"Q355B\" \"\")
            (\"GZ-1\" \"柱\" \"H400x200x8x13\" 7000 4 \"Q355B\" \"\"))
          '(0 0) nil)"
  "图元表或 nil"
  "(at-structure:ai-portal-frame-table items '(0 0) nil)"
  (if (null items)
      (progn (princ "at-structure: 没有构件数据") nil)
      (progn
        (setq rows (list (list "编号" "类别" "规格" "材质" "长度"
                               "数量" "单重" "总重" "备注")))
        (setq total 0.0)
        (foreach item items
          (setq rows (append rows (list (at-structure:portal-row item))))
          (setq total (+ total (atof (nth 7 (at-structure:portal-row item))))))
        (setq rows (append rows
                           (list (list "合计" "" "" "" "" "" ""
                                       (at-structure:fmt total 2) ""))))
        (setq colw '(800.0 700.0 2200.0 900.0 900.0 700.0 1000.0 1100.0 1600.0))
        (at-structure:ai-member-table rows pt colw nil h layer))))

(defun at-structure:ai-portal-frame-from-texts (ents pt layer / e txt toks
                                                spec len qty cat mat item items)
  "AI 入口：从图中构件文字生成门钢构件表（自动识别柱/梁/檩条/支撑与材质），返回图元表。
  ents: 文字图元表/选择集；pt: 表格左上角；layer: 图层（nil 当前层）。
  文字示例: \"GJ-1 梁 H400x200x8x13 L=6000 x2 Q355B\"。
  示例: (at-structure:ai-portal-frame-from-texts (ssget) '(0 0) nil)"
  "图元表或 nil"
  "(at-structure:ai-portal-frame-from-texts (ssget) '(0 0) nil)"
  (setq items nil)
  (foreach e (if (= (type ents) 'pickset) (pickset:to-list ents) ents)
    (setq txt (entity:getdxf e 1))
    (if (and txt (/= txt ""))
        (progn
          (setq toks (at-structure:takeoff-tokens txt))
          (setq spec (at-structure:takeoff-spec toks))
          (if spec
              (progn
                (setq len (at-structure:takeoff-length txt)
                      qty (at-structure:takeoff-qty toks)
                      cat (cond ((vl-string-search "柱" txt) "柱")
                                ((vl-string-search "梁" txt) "梁")
                                ((vl-string-search "檩" txt) "檩条")
                                ((vl-string-search "支撑" txt) "支撑")
                                (t ""))
                      mat (cond ((vl-string-search "Q355" (strcase txt)) "Q355B")
                                ((vl-string-search "Q235" (strcase txt)) "Q235B")
                                (t "")))
                (setq item (list (car toks) cat spec len qty mat ""))
                (setq items (append items (list item))))))))
  (at-structure:ai-portal-frame-table items pt layer))

(defun at-structure:portal-frame-table (/ ss pt)
  "交互：选择构件文字，生成门式刚架构件表。"
  "图元表或 nil"
  "(at-structure:portal-frame-table)"
  (prompt "\n选择构件文字: ")
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if (and ss (setq pt (getpoint "\n表格左上角: ")))
      (at-structure:ai-portal-frame-from-texts ss pt nil)
      (progn (princ "\n未选择文字或未指定位置") nil)))


(defun c:portal-frame-table () "门钢构件表。" (at-structure:portal-frame-table) (princ))
(defun c:mggl () "命令入口：门钢构件表（mggl）。" (at-structure:portal-frame-table) (princ))

(princ)
