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
