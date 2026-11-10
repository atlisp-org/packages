;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-select 区域选择：按范围（窗选/交叉）选择指定图层
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @select:existing-layers (layers / res l)
  "过滤出图层表中实际存在的图层名（保持顺序，去重，忽略不存在的图层）。
  layers: 图层名列表。
  返回存在的图层名列表；全部不存在返回 nil。"
  "list 或 nil"
  "示例: (@select:existing-layers '(\"WALL\" \"NOPE\")) => (\"WALL\")"
  (setq res nil)
  (foreach l layers
    (if (and l (/= "" l) (tblsearch "LAYER" l))
        (if (not (member l res))
            (setq res (cons l res)))))
  (reverse res))

(defun @select:layer-filter (layers / s l)
  "构造 ssget 图层过滤串（逗号分隔，逐个转义通配符）。
  layers: 图层名列表。
  返回过滤串，layers 为空返回 nil。"
  "string 或 nil"
  "示例: (@select:layer-filter '(\"A\" \"B\")) => \"A,B\""
  (if layers
      (progn
        (setq s "")
        (foreach l layers
          (setq s (if (= "" s)
                     (@select:chain-escape-wildcards l)
                     (strcat s "," (@select:chain-escape-wildcards l)))))
        s)
      nil))

(defun at-select:ai-select-region (p1 p2 layers mode / flt lay-list ss m)
  "AI 入口：按矩形范围选择指定图层的实体（窗选/交叉），无交互。
  p1/p2: 两个角点；layers: 图层名列表（nil/空 = 全部）；
  mode: \"W\" 窗选 / \"C\" 交叉（默认 C，大小写不敏感）。
  返回 ename 列表，无匹配返回 nil；指定图层不存在时不创建图层并返回 nil。"
  "list 或 nil"
  "示例: (at-select:ai-select-region '(0 0) '(100 100) '(\"A\" \"B\") \"W\")"
  (if (or (null p1) (null p2) (not (listp p1)) (not (listp p2)))
      (progn (princ "\nat-select: 缺少两个有效角点") nil)
      (progn
        (setq m (strcase (if mode (if (= 'STR (type mode)) mode "C") "C")))
        (if (/= "W" m) (setq m "C"))
        (setq flt nil)
        (if layers
            (progn
              (setq lay-list (@select:existing-layers layers))
              (if lay-list
                  (setq flt (list (cons 8 (@select:layer-filter lay-list))))
                  (progn
                    (princ "\nat-select: 指定图层不存在")
                    (setq flt 'none)))))
        (if (eq flt 'none)
            nil
            (progn
              (setq ss (if flt
                           (ssget (strcat "_" m) p1 p2 flt)
                           (ssget (strcat "_" m) p1 p2)))
              (if ss (pickset:to-list ss) nil))))))

(defun c:sel-region-layer (/ layer-str layers mode p1 p2 res)
  "按范围选择指定图层：先输入图层清单，再窗选或交叉选范围，选中后高亮。
  返回 nil。"
  "nil"
  (setq layer-str (getstring t "\n图层(逗号分隔, 回车=当前层): "))
  (if (= "" layer-str)
      (setq layers (list (getvar "clayer")))
      (progn
        (if (null string:split) (require 'string:*))
        (setq layers (vl-remove "" (string:split layer-str '("," "，" ";"))))))
  (setq mode (getkword "\n选择方式 [窗选(W)/交叉(C)] <C>: "))
  (if (and (setq p1 (getpoint "\n第一角点: "))
           (setq p2 (getpoint p1 "\n第二角点: ")))
      (progn
        (setq res (at-select:ai-select-region p1 p2 layers mode))
        (if res
            (progn
              (sssetfirst nil (pickset:from-list res))
              (princ (strcat "\n已选择 " (itoa (length res)) " 个图元")))
            (princ "\n范围内没有指定图层的图元。"))))
  (princ))
