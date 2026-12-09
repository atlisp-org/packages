;;; ============================================================
;;; at-hatch/assoc.lsp — 关联填充（复现 iMini 填充随夹点拉伸）
;;; 原理：把填充重建为"关联填充"（HATCH 与边界多段线建立关联），
;;;       之后用夹点拉伸边界，填充会自动跟着变。
;;; AI 入口：at-hatch:ai-hatch-reassoc / at-hatch:ai-hatch-assoc
;;; ============================================================

(@:add-menu "填充工具" "填充关联边界(随夹点拉伸)" "(at-hatch:hatch-assoc)")

(defun at-hatch:try (f / r)
  "内部：安全执行无参 lambda，失败返回 nil。"
  "返回值或 nil"
  "(at-hatch:try (function (lambda () (vla-get-color src))))"
  (setq r (vl-catch-all-apply f nil))
  (if (vl-catch-all-error-p r) nil r))

(defun at-hatch:copy-props (src dst / ps pa c lay)
  "内部：把源填充的比例/角度/颜色/图层复制到目标填充（图案名在创建时给定）。"
  "T"
  "(at-hatch:copy-props srcHatch dstHatch)"
  (setq ps (at-hatch:try (function (lambda () (vla-get-patternscale src))))
        pa (at-hatch:try (function (lambda () (vla-get-patternangle src))))
        c (at-hatch:try (function (lambda () (vla-get-color src))))
        lay (at-hatch:try (function (lambda () (vla-get-layer src)))))
  (if (numberp ps)
      (at-hatch:try (function (lambda () (vla-put-patternscale dst ps)))))
  (if (numberp pa)
      (at-hatch:try (function (lambda () (vla-put-patternangle dst pa)))))
  (if (numberp c)
      (at-hatch:try (function (lambda () (vla-put-color dst c)))))
  (if (and lay (/= lay ""))
      (at-hatch:try (function (lambda () (vla-put-layer dst lay)))))
  T)

(defun at-hatch:ai-hatch-reassoc (hatch boundary / hobj bobj doc owner nh res)
  "AI 入口：把填充重建为以边界曲线为关联对象的填充（可随夹点拉伸），
  返回新填充图元或 nil。原填充会被删除。
  hatch: 填充图元；boundary: 闭合多段线/圆/椭圆/样条。
  示例: (at-hatch:ai-hatch-reassoc (car (entsel)) (car (entsel)))"
  "图元或 nil"
  "(at-hatch:ai-hatch-reassoc hatch boundary)"
  (cond
    ((or (null hatch) (null boundary)) nil)
    ((/= "HATCH" (entity:getdxf hatch 0))
     (princ "at-hatch: 第一个对象不是填充。")
     nil)
    (t
     (setq hobj (vlax-ename->vla-object hatch)
           bobj (vlax-ename->vla-object boundary)
           doc (vla-get-activedocument (vlax-get-acad-object)))
     (setq nh (at-hatch:try
               (function
                 (lambda ()
                   (vla-addhatch (vla-get-modelspace doc) 0
                                 (at-hatch:try
                                  (function (lambda () (vla-get-patternname hobj))))
                                 :vlax-true)))))
     (if (vl-catch-all-error-p nh)
         (progn (princ "at-hatch: 无法创建关联填充。") nil)
         (progn
           (at-hatch:copy-props hobj nh)
           (vl-catch-all-apply 'vla-appendouterloop
                               (list nh (vla:objarray (list bobj))))
           (vl-catch-all-apply 'vla-evaluate (list nh))
           (vl-catch-all-apply 'entdel (list hatch))
           (setq res (vlax-vla-object->ename nh))
           (princ "at-hatch: 已重建为关联填充（拉伸边界时填充跟随）。")
           res)))))

(defun at-hatch:ai-hatch-assoc (ents / sets e r res)
  "AI 入口：批量把填充与各自边界建立关联：依次从选择集中取填充与闭合曲线配对。
  ents: [填充1 边界1 填充2 边界2 ...]（图元表/选择集）。
  示例: (at-hatch:ai-hatch-assoc (pickset:to-list (ssget)))"
  "新填充图元表"
  "(at-hatch:ai-hatch-assoc ents)"
  (setq sets (if (= (type ents) 'pickset) (pickset:to-list ents) ents))
  (while (and sets (cdr sets))
    (setq e (car sets))
    (if (= "HATCH" (entity:getdxf e 0))
        (progn
          (setq r (at-hatch:ai-hatch-reassoc e (cadr sets)))
          (if r (setq res (cons r res))))
        (progn
          (setq r (at-hatch:ai-hatch-reassoc (cadr sets) e))
          (if r (setq res (cons r res)))))
    (setq sets (cddr sets)))
  (reverse res))

(defun at-hatch:hatch-assoc (/ ss res)
  "交互：先选填充，再选它的闭合边界，重建为关联填充。"
  "图元或 nil"
  "(at-hatch:hatch-assoc)"
  (setq ss (ssget '((0 . "HATCH,LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,SPLINE"))))
  (if ss
      (at-hatch:ai-hatch-assoc ss)
      (progn (princ "\n未选择对象。") nil)))


(defun c:hatch-assoc () "填充关联边界（随夹点拉伸）。" (at-hatch:hatch-assoc) (princ))

(princ)

;;; ---------------------------------------------------------------- 创建即关联

(defun at-hatch:assoc-ents (boundary / temp)
  "内部：把边界输入归一成真实图元表；点输入用 bpoly 取临时边界。"
  "ename 表或 nil"
  "(at-hatch:assoc-ents (car (entsel)))"
  (cond
    ((eq (type boundary) 'pickset) (pickset:to-list boundary))
    ((eq (type boundary) 'ename) (list boundary))
    ((and (listp boundary) (numberp (car boundary)))
     (if (setq temp (at-hatch:region-from-pt boundary)) (list temp)))
    ((listp boundary) (at-hatch:norm-ents boundary))
    (t nil)))

(defun at-hatch:assoc-closed-p (ents / e typ d)
  "内部：判断边界图元是否都是可关联的闭合曲线。"
  "T 或 nil"
  "(at-hatch:assoc-closed-p (list (car (entsel))))"
  (and ents
       (vl-every
         (function
          (lambda (e)
            (setq d (entget e)
                  typ (cdr (assoc 0 d)))
            (and (member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE"
                               "ELLIPSE" "SPLINE"))
                 (if (member typ '("LWPOLYLINE" "POLYLINE"))
                     (= 1 (logand 1 (if (cdr (assoc 70 d))
                                        (cdr (assoc 70 d))
                                        0)))
                     t))))
         ents)))

(defun at-hatch:ai-hatch-assoc-create
  (boundary pattern scale ang layer color
   / ents h doc space pname res r temp retain lay col)
  "AI 入口：由真实边界直接创建关联填充（边界移动/改顶点时填充跟随）。
boundary: 闭合图元、图元表、选择集或区域内部点；pattern 图案名；
scale/ang 可 nil；layer/color 可 nil。
返回填充 ename；非标准图案或非闭合边界退回非关联填充并在命令行说明。
示例: (at-hatch:ai-hatch-assoc-create rect \"ANSI31\" 1.0 0.0 nil nil)"
  "填充 ename 或 nil"
  "(at-hatch:ai-hatch-assoc-create (car (entsel)) \"ANSI31\" 1.0 0.0 nil nil)"
  (setq pname (if pattern pattern "ANSI31"))
  (if (and (listp boundary)
           (numberp (car boundary))
           (setq temp (at-hatch:region-from-pt boundary)))
      (setq ents (list temp))
      (setq ents (at-hatch:assoc-ents boundary)))
  (setq retain (= 1 (@:get-config '@hatch:retain-boundary)))
  (cond
    ((null ents)
     (if temp (at-hatch:del-ent temp))
     nil)
    ((not (at-hatch:std-pattern-p pname))
     (princ (strcat "\n图案 " pname " 非标准图案，退回非关联填充。"))
     (setq res (at-hatch:ai-hatch ents pname scale ang layer color))
     (if (and temp (not retain)) (at-hatch:del-ent temp))
     res)
    ((not (at-hatch:assoc-closed-p ents))
     (princ "\n边界含非闭合图元，退回非关联填充。")
     (setq res (at-hatch:ai-hatch ents pname scale ang layer color))
     (if (and temp (not retain)) (at-hatch:del-ent temp))
     res)
    (t
     (setq doc (vla-get-activedocument (vlax-get-acad-object))
           space (vla-get-block (vla-get-activelayout doc)))
     (setq h (at-hatch:try
               (function
                (lambda ()
                  (vla-addhatch space 0 pname :vlax-true)))))
     (if (null h)
         (progn
           (princ "\n无法创建关联填充，退回非关联填充。")
           (setq res (at-hatch:ai-hatch ents pname scale ang layer color))
           (if (and temp (not retain)) (at-hatch:del-ent temp))
           res)
         (progn
           (setq r (vl-catch-all-apply
                     'vla-appendouterloop
                     (list h (vla:objarray
                               (list (vlax-ename->vla-object (car ents)))))))
           (if (vl-catch-all-error-p r)
               (progn
                 (at-hatch:try (function (lambda () (vla-delete h))))
                 (princ "\n外边界关联失败，退回非关联填充。")
                 (setq res (at-hatch:ai-hatch ents pname scale ang layer color))
                 (if (and temp (not retain)) (at-hatch:del-ent temp))
                 res)
               (progn
                 (foreach e (cdr ents)
                   (vl-catch-all-apply
                     'vla-appendinnerloop
                     (list h (vla:objarray
                               (list (vlax-ename->vla-object e))))))
                 (at-hatch:try
                   (function
                    (lambda ()
                      (vla-put-patternscale h (if (numberp scale) scale 1.0)))))
                 (at-hatch:try
                   (function
                    (lambda ()
                      (vla-put-patternangle h
                                            (at-hatch:d2r (if (numberp ang) ang 0.0))))))
                 (at-hatch:try (function (lambda () (vla-evaluate h))))
                 (setq lay (if (and layer (tblsearch "LAYER" layer))
                               layer
                               (getvar "CLAYER")))
                 (at-hatch:try
                   (function (lambda () (vla-put-layer h lay))))
                 (if (and (numberp color) (> color 0))
                     (at-hatch:try
                       (function (lambda () (vla-put-color h color)))))
                 (if (and temp retain)
                     (progn
                       (at-hatch:try
                         (function (lambda () (entity:putdxf temp 8 lay))))
                       (if (and (numberp color) (> color 0))
                           (at-hatch:try
                             (function (lambda () (entity:putdxf temp 62 color)))))))
                 (if (and temp (not retain)) (at-hatch:del-ent temp))
                 (setq res (vlax-vla-object->ename h))
                 (if res
                     (progn
                       (princ "at-hatch: 已创建关联填充（拉伸边界时填充跟随）。")
                       res)
                     (progn
                       (at-hatch:try (function (lambda () (vla-delete h))))
                       nil)))))))))

(defun at-hatch:quick-hatch-assoc (pt pattern scale ang layer color)
  "快捷关联填充：点取区域内部一点，保留边界并创建关联填充。"
  "填充 ename 或 nil"
  "(at-hatch:quick-hatch-assoc '(5 5) \"ANSI31\" 1.0 0.0 nil nil)"
  (at-hatch:ai-hatch-assoc-create pt pattern scale ang layer color))

(defun at-hatch:quick-hatch-assoc-ui (/ pt pattern scale ang res)
  "交互入口：点取区域内部一点，保留边界并创建关联填充。"
  "填充 ename 或 nil"
  "(at-hatch:quick-hatch-assoc-ui)"
  (@:prompt "快捷关联填充：点取封闭区域内部一点，生成随边界拉伸的填充。")
  (at-hatch:undo-start)
  (if (setq pt (getpoint "\n点取封闭区域内部一点: "))
      (progn
        (setq pattern (at-hatch:get-pattern "ANSI31")
              scale (at-hatch:get-scale 1.0)
              ang (at-hatch:get-angle 0.0)
              res (at-hatch:quick-hatch-assoc pt pattern scale ang nil nil))
        (if res
            (princ "\n已生成关联填充。")
            (princ "\n未生成填充。")))
      (princ "\n未取点。"))
  (at-hatch:undo-end)
  res)
