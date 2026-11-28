;; four-param.lsp — 平面四参数坐标转换（转点 / 选中集 / 全图）
;; 依赖 lib/src/geometry/four-param.lsp
(vl-load-com)
(if (null geometry:four-param-solve) (require 'geometry:*))

(defun at-edit:four-param-locked-p (en / lay rec typ)
  "判断图元是否应跳过：锁定/冻结图层、VIEWPORT、外参块。"
  "T 或 nil"
  "(at-edit:four-param-locked-p (car (entsel)))"
  (setq typ (entity:getdxf en 0)
        lay (entity:getdxf en 8)
        rec (tblsearch "LAYER" lay))
  (or (= typ "VIEWPORT")
      (and rec (/= 0 (logand 5 (if (cdr (assoc 70 rec))
                                   (cdr (assoc 70 rec))
                                   0))))
      (and (= typ "INSERT")
           (setq rec (tblsearch "BLOCK" (entity:getdxf en 2)))
           (/= 0 (logand 4 (if (cdr (assoc 70 rec))
                               (cdr (assoc 70 rec))
                               0))))))

(defun at-edit:four-param-apply-ents (ents params / lst mat o r processed skipped)
  "对图元列表应用四参数变换，返回 (处理数 跳过数)。"
  "list"
  "(at-edit:four-param-apply-ents (pickset:to-list (ssget)) params)"
  (setq lst (at-edit:norm-ents ents)
        mat (vlax-tmatrix (geometry:four-param-matrix params))
        processed 0
        skipped 0)
  (at-edit:undo-start)
  (foreach en lst
    (if (at-edit:four-param-locked-p en)
        (setq skipped (1+ skipped))
        (progn
          (setq o (at-edit:e2o en))
          (setq r (if o
                      (vl-catch-all-apply
                        'vla-TransformBy (list o mat))
                      nil))
          (if (or (null o) (vl-catch-all-error-p r))
              (setq skipped (1+ skipped))
              (setq processed (1+ processed))))))
  (at-edit:undo-end)
  (list processed skipped))

(defun at-edit:four-param-all (/ ss)
  "返回全图图元列表（模型空间 + 图纸空间）。"
  "ename 列表或 nil"
  "(at-edit:four-param-all)"
  (if (setq ss (ssget "_X"))
      (pickset:to-list ss)))

(defun at-edit:ai-four-param (ents src dst mode / params res pts)
  "AI 入口：平面四参数坐标转换。
ents: 图元列表/选择集（POINT 模式下为点或点表）；src/dst: 公共点表（至少 2 点）。
mode: \"POINT\" 只算点 / \"SELECT\" 选中集 / \"ALL\" 全图（默认 SELECT）。
返回 POINT 模式为点（或点表），其余为 (处理数 跳过数)，失败 nil。"
  "list 或 nil"
  "(at-edit:ai-four-param (pickset:to-list (ssget)) '((0 0) (100 0)) '((1000 2000) (1000 2100)) \"SELECT\")"
  (setq params (geometry:four-param-solve src dst))
  (if (null params)
      (progn
        (princ "\n四参数解算失败：公共点不足、长度不等或存在重合点。")
        nil)
      (progn
        (setq mode (strcase (if mode mode "SELECT")))
        (cond
          ((= mode "POINT")
           (cond
             ((and (listp ents) (listp (car ents)))
              (mapcar (function (lambda (p)
                                  (geometry:four-param-apply params p)))
                      ents))
             ((listp ents)
              (geometry:four-param-apply params ents))
             (t nil)))
          ((= mode "ALL")
           (setq res (at-edit:four-param-apply-ents
                       (at-edit:four-param-all) params))
           (command "_.REGEN")
           res)
          (t
           (setq res (at-edit:four-param-apply-ents ents params))
           (command "_.REGEN")
           res)))))

(defun at-edit:four-param (/ p1 p2 q1 q2 src dst mode pts res)
  "交互入口：由两对公共点解算四参数，转换点/选中集/全图。"
  "转换结果或 nil"
  "(at-edit:four-param)"
  (@:prompt "四参数坐标转换：依次拾取两个源点和两个目标点。")
  (setq p1 (getpoint "\n源点 1: "))
  (setq p2 (and p1 (getpoint p1 "\n源点 2: ")))
  (setq q1 (and p2 (getpoint "\n目标点 1: ")))
  (setq q2 (and q1 (getpoint q1 "\n目标点 2: ")))
  (if (and p1 p2 q1 q2)
      (progn
        (setq src (list (list (car p1) (cadr p1))
                        (list (car p2) (cadr p2)))
              dst (list (list (car q1) (cadr q1))
                        (list (car q2) (cadr q2))))
        (initget "Select All Point")
        (setq mode (getkword
                     "\n转换对象 [选中集(S)/全图(A)/仅点(P)] <选中集>: "))
        (if (null mode) (setq mode "Select"))
        (cond
          ((= mode "Point")
           (if (setq pts (getpoint "\n要转换的点: "))
               (setq res (at-edit:ai-four-param
                           (list (car pts) (cadr pts)) src dst "POINT"))
               (setq res nil)))
          ((= mode "All")
           (setq res (at-edit:ai-four-param nil src dst "ALL")))
          (t
           (if (setq pts (ssget))
               (setq res (at-edit:ai-four-param
                           (pickset:to-list pts) src dst "SELECT"))
               (progn (princ "\n未选择对象。") (setq res nil)))))
        (if res
            (princ (strcat "\n四参数转换完成：" (vl-princ-to-string res))))
        res)
      (progn (princ "\n未取得足够的公共点。") nil)))

(defun c:4param ()
  "命令入口：四参数坐标转换。"
  (at-edit:four-param)
  (princ))
