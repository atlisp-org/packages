;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / check.lsp — M2-7 模型自检 / M4-3 构件碰撞（AABB 粗检）
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:elem-bbox (data / out p z h pt x0 y0 x1 y1)
  "由构件 OUTLINE + 标高/高度算轴对齐包围盒：(x0 y0 z0 x1 y1 z1)；缺数据返回 nil。"
  "list 或 nil"
  "示例: (at-bim:elem-bbox (at-bim:get-data (car (entsel))))"
  (setq out (cdr (assoc "OUTLINE" data)))
  (setq p (cdr (assoc "PARAMS" data)))
  (setq z (cdr (assoc "Z" p))
        h (cdr (assoc "H" p)))
  (if (and out z h)
      (progn
        (setq x0 (car (car out)) y0 (cadr (car out))
              x1 x0 y1 y0)
        (foreach pt out
          (setq x0 (min x0 (car pt))
                y0 (min y0 (cadr pt))
                x1 (max x1 (car pt))
                y1 (max y1 (cadr pt))))
        (list x0 y0 z x1 y1 (+ z h)))
      nil))

(defun at-bim:ai-sync (/ n bad msgs data vol typ)
  "AI 入口：模型自检（实体类型/体积/参数/索引一致性），返回报告字符串。"
  "string"
  "示例: (at-bim:ai-sync)"
  (setq n 0
        bad 0
        msgs "")
  (foreach e (at-bim:elems nil)
    (setq n (1+ n))
    (setq data (at-bim:get-data e))
    (setq typ (cdr (assoc 0 (entget e))))
    (cond
      ((not (member typ '("3DSOLID" "INSERT" "LWPOLYLINE")))
       (setq bad (1+ bad))
       (setq msgs (strcat msgs " | 非实体:" typ)))
      ((null data)
       (setq bad (1+ bad))
       (setq msgs (strcat msgs " | 无参数:" (cdr (assoc 5 (entget e))))))
      ((null (cdr (assoc "OUTLINE" data)))
       (setq bad (1+ bad))
       (setq msgs (strcat msgs " | 无轮廓:" (cdr (assoc "ID" data)))))
      ((member typ '("INSERT" "LWPOLYLINE"))
       nil)
      (T
       (setq vol (vl-catch-all-apply 'vla-get-Volume
                                     (list (vlax-ename->vla-object e))))
       (if (or (vl-catch-all-error-p vol) (<= vol 0.0))
           (progn
             (setq bad (1+ bad))
             (setq msgs (strcat msgs " | 体积异常:" (cdr (assoc "ID" data)))))))))
  (strcat "构件=" (itoa n) " 异常=" (itoa bad)
          (if (= bad 0) "（全部正常）" msgs)))

(defun at-bim:ai-clash (level / items b d n i j res r)
  "AI 入口：同层构件包围盒碰撞粗检，返回报告字符串（最多列 10 对）。"
  "string"
  "示例: (at-bim:ai-clash \"L1\")"
  (setq items nil)
  (foreach e (at-bim:elems nil)
    (setq d (at-bim:get-data e))
    (if (not (equal (cdr (assoc "CLASS" d)) "SPACE"))
        (progn
          (setq b (at-bim:elem-bbox d))
          (if (and b (or (null level)
                         (equal (cdr (assoc "LEVEL" d)) level)))
              (setq items (cons (append b (list e
                                                (cdr (assoc "ID" d))
                                                (cdr (assoc "CLASS" d))))
                                items))))))
  (setq items (vl-sort items (function (lambda (a b) (< (car a) (car b))))))
  (setq n (length items)
        i 0
        res nil)
  (while (< i n)
    (setq j (1+ i))
    (while (and (< j n) (< (car (nth j items)) (nth 3 (nth i items))))
      (if (and (< (nth 1 (nth i items)) (nth 4 (nth j items)))
               (< (nth 1 (nth j items)) (nth 4 (nth i items)))
               (< (nth 2 (nth i items)) (nth 5 (nth j items)))
               (< (nth 2 (nth j items)) (nth 5 (nth i items))))
          (setq res (cons (list (nth 7 (nth i items)) (nth 8 (nth i items))
                                (nth 7 (nth j items)) (nth 8 (nth j items)))
                          res)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (setq r (strcat "碰撞对=" (itoa (length res))
                  (if level (strcat "（楼层 " level "）") "（全部楼层）")))
  (setq i 0)
  (foreach c (reverse res)
    (if (< i 10)
        (setq r (strcat r " | " (car c) "[" (cadr c) "] × " (caddr c) "[" (cadddr c) "]"))
        )
    (setq i (1+ i)))
  r)

(princ)
