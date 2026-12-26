;;; at-site/stats.lsp — 场地工程量统计与 atlisp.site.v1 JSON 导出

(defun at-site:--site-ent-p (d)
  "是否本包图层图元。"
  "T / nil"
  "(at-site:--site-ent-p (entget (entlast)))"
  (and d (member (cdr (assoc 8 d))
                 (list *at-site:layer-crane* *at-site:layer-road* *at-site:layer-road-center*
                       *at-site:layer-fence* *at-site:layer-temp*))))

(defun at-site:--ents (ss / out i e)
  "取选择集/全图图元列表。"
  "list"
  "(at-site:--ents nil)"
  (setq ss (if ss ss (ssget "_X")))
  (setq out nil i 0)
  (if ss
      (while (< i (sslength ss))
        (setq e (ssname ss i))
        (setq out (cons e out) i (1+ i))))
  (reverse out))

(defun at-site:--dxf-pts (d / out)
  "从 LWPOLYLINE 的 DXF 取顶点表。"
  "点表"
  "(at-site:--dxf-pts (entget (entlast)))"
  (setq out nil)
  (foreach p d
    (if (= (car p) 10) (setq out (cons (cdr p) out))))
  (reverse out))

(defun at-site:ai-site-quantities (ss opts / ents d layer crane road fence temp c elements)
  "AI 入口：统计本包场地工程量。
ss：选择集/nil=全图。返回字符串键 alist：
((\"crane\" . n) (\"road_length\" . l) (\"fence_length\" . l)
 (\"temp_area\" . a) (\"temp_count\" . n) (\"elements\" . n))。"
  "alist"
  "(at-site:ai-site-quantities nil nil)"
  (setq ents (at-site:--ents ss) crane 0 road 0.0 fence 0.0 temp 0.0 c 0 elements 0)
  (foreach e ents
    (setq d (entget e))
    (if (at-site:--site-ent-p d)
        (progn
          (setq elements (1+ elements)
                layer (cdr (assoc 8 d)))
          (cond
            ((and (= layer *at-site:layer-crane*) (= (cdr (assoc 0 d)) "CIRCLE"))
             (setq crane (1+ crane)))
            ((= layer *at-site:layer-road-center*)
             (setq road (+ road (at-site:--poly-len (at-site:--dxf-pts d) nil))))
            ((= layer *at-site:layer-fence*)
             (setq fence (+ fence (at-site:--poly-len (at-site:--dxf-pts d) nil))))
            ((and (= layer *at-site:layer-temp*) (= (cdr (assoc 0 d)) "LWPOLYLINE"))
             (setq c (1+ c)
                   temp (+ temp (at-site:--poly-area (at-site:--dxf-pts d)))))))))
  (list (cons "crane" crane)
        (cons "road_length" road)
        (cons "fence_length" fence)
        (cons "temp_area" temp)
        (cons "temp_count" c)
        (cons "elements" elements)))

(defun at-site:--site-elements (ss / ents out d layer typ)
  "场地要素摘要列表（用于 JSON 导出）。"
  "list"
  (setq ents (at-site:--ents ss) out nil)
  (foreach e ents
    (setq d (entget e))
    (if (at-site:--site-ent-p d)
        (setq layer (cdr (assoc 8 d))
              typ (cdr (assoc 0 d)))
        (setq layer nil))
    (if layer
        (setq out (cons (list (cons "handle" (cdr (assoc 5 d)))
                              (cons "type" typ)
                              (cons "layer" layer)
                              (cons "text" (if (assoc 1 d) (cdr (assoc 1 d)) nil)))
                        out))))
  (reverse out))

(defun at-site:ai-site-export (path / rec fp)
  "AI 入口：导出场地要素与统计 JSON（schema atlisp.site.v1），返回路径或 nil。"
  "字符串或 nil"
  "(at-site:ai-site-export \"d:/out/site.json\")"
  (if (or (null path) (not (stringp path)) (= path ""))
      (progn (princ "\nat-site:ai-site-export: 路径无效。") nil)
      (progn
        (setq rec (list (cons "schema" "atlisp.site.v1")
                        (cons "generated" (at-site:--ts))
                        (cons "drawing" (getvar "DWGNAME"))
                        (cons "quantities" (at-site:ai-site-quantities nil nil))
                        (cons "elements" (at-site:--site-elements nil))))
        (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
        (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
        (if (and fp (not (vl-catch-all-error-p fp)))
            (progn (write-line (at-site:--json rec) fp) (close fp) path)
            (progn (princ (strcat "\nat-site:ai-site-export: 无法写入 " path)) nil)))))

(defun at-site:site-stats (/ r)
  "命令入口：打印场地工程量统计。"
  "alist"
  "(at-site:site-stats)"
  (setq r (at-site:ai-site-quantities nil nil))
  (princ (strcat "\n===== 施工场地统计 =====\n塔吊 " (itoa (cdr (assoc "crane" r)))
                 " 台 / 道路 " (rtos (cdr (assoc "road_length" r)) 2 0)
                 "mm / 围挡 " (rtos (cdr (assoc "fence_length" r)) 2 0)
                 "mm / 临建 " (itoa (cdr (assoc "temp_count" r)))
                 " 处 " (rtos (/ (cdr (assoc "temp_area" r)) 1000000.0) 2 2) "㎡"))
  (princ)
  r)
