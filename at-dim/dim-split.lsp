;;; ============================================================
;;; at-dim/dim-split.lsp — 标注等分（复现 SLdesign `dimdf`）
;;; 1) 把已有的一整段标注等分成 n 段尺寸链
;;; 2) 直接在两点之间生成 n 段等分尺寸链
;;; AI 入口：at-dim:ai-dim-divide / at-dim:ai-dim-chain
;;; 命令：C:DIMDF
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null point:mid) (require 'point:*))
(if (null string:substr) (require 'string:*))

(@:add-menu "标注增强" "标注等分" "(at-dim:dim-divide)")

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-dim:offset-vector (p13 p14 tpt / u len tt foot)
  "内部：文字点相对 p13->p14 线段的偏移向量（保持标注线位置）。"
  "三维向量"
  "(at-dim:offset-vector '(0 0 0) '(100 0 0) '(50 20 0))"
  (setq len (distance (at-dim:pt2d p13) (at-dim:pt2d p14)))
  (if (< len 1e-9)
      '(0.0 0.0 0.0)
      (progn
        (setq u (list (/ (- (car p14) (car p13)) len)
                      (/ (- (cadr p14) (cadr p13)) len)
                      0.0)
              tt (+ (* (- (car tpt) (car p13)) (car u))
                    (* (- (cadr tpt) (cadr p13)) (cadr u)))
              foot (list (+ (car p13) (* tt (car u)))
                         (+ (cadr p13) (* tt (cadr u)))
                         0.0))
        (list (- (car tpt) (car foot))
              (- (cadr tpt) (cadr foot))
              0.0))))

(defun at-dim:make-sub-dim (p1 p2 tpt rot ang)
  "内部：按原标注类型创建子段标注（旋转标注或对齐标注）。"
  "ename 或 nil"
  "(at-dim:make-sub-dim '(0 0 0) '(10 0 0) '(5 5 0) t 0.0)"
  (if rot
      (at-dim:make-rotated-dim p1 p2 tpt ang)
      (at-dim:make-aligned p1 p2 tpt)))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-divide (dim n keep / data p13 p14 tpt u len offv i p1 p2
                             mid tpti en res rot ang)
  "AI 入口：把一整段标注等分成 n 段尺寸链，返回新标注列表。
  dim: 原标注 ename；n: 等分段数（>=2）；
  keep: 非 nil 保留原标注（缺省删除原标注）。
  示例: (at-dim:ai-dim-divide (car (entsel)) 4 nil)"
  "标注 ename 列表或 nil"
  "(at-dim:ai-dim-divide (car (entsel)) 4 nil)"
  (setq data (at-dim:get-dim-data dim))
  (cond
    ((or (null data) (not (numberp n)) (< n 2))
     (princ "at-dim: 标注等分 - 需要标注和 >=2 的段数") nil)
    (t
     (setq p13 (car data)
           p14 (cadr data)
           tpt (caddr data)
           len (distance (at-dim:pt2d p13) (at-dim:pt2d p14)))
     (if (< len 1e-9)
         (progn (princ "at-dim: 标注等分 - 原标注长度为 0") nil)
         (progn
           (setq u (list (/ (- (car p14) (car p13)) len)
                         (/ (- (cadr p14) (cadr p13)) len)
                         0.0)
                 offv (at-dim:offset-vector p13 p14 tpt)
                 rot (if (member '(100 . "AcDbRotatedDimension") (entget dim))
                         t nil)
                 ang (if rot (cdr (assoc 50 (entget dim)))
                         (angle p13 p14))
                 res nil
                 i 0)
           (while (< i (fix n))
             (setq p1 (list (+ (car p13) (* len (car u) (/ i (float n))))
                            (+ (cadr p13) (* len (cadr u) (/ i (float n))))
                            0.0)
                   p2 (list (+ (car p13) (* len (car u) (/ (1+ i) (float n))))
                            (+ (cadr p13) (* len (cadr u) (/ (1+ i) (float n))))
                            0.0)
                   mid (point:mid p1 p2)
                   tpti (list (+ (car mid) (car offv))
                              (+ (cadr mid) (cadr offv))
                              0.0)
                   en (at-dim:make-sub-dim p1 p2 tpti rot ang))
             (if en (setq res (cons en res)))
             (setq i (1+ i)))
           (if (null keep) (entdel dim))
           (reverse res))))))

(defun at-dim:ai-dim-chain (p1 p2 n offset / u len i a b en res)
  "AI 入口：在两点之间生成 n 段等分尺寸链，返回标注列表。
  p1/p2: 测量两点；n: 段数（>=2）；offset: 标注线相对测量线的偏移（图面单位）。
  示例: (at-dim:ai-dim-chain '(0 0) '(4000 0) 4 500)"
  "标注 ename 列表或 nil"
  "(at-dim:ai-dim-chain '(0 0) '(4000 0) 4 500)"
  (cond
    ((or (null p1) (null p2) (not (numberp n)) (< n 2))
     (princ "at-dim: 标注等分 - 需要两点与 >=2 的段数") nil)
    (t
     (setq len (distance (at-dim:pt2d p1) (at-dim:pt2d p2)))
     (if (< len 1e-9)
         (progn (princ "at-dim: 标注等分 - 两点重合") nil)
         (progn
           (setq u (list (/ (- (car p2) (car p1)) len)
                         (/ (- (cadr p2) (cadr p1)) len)
                         0.0)
                 res nil
                 i 0)
           (while (< i (fix n))
             (setq a (list (+ (car p1) (* len (car u) (/ i (float n))))
                           (+ (cadr p1) (* len (cadr u) (/ i (float n))))
                           0.0)
                   b (list (+ (car p1) (* len (car u) (/ (1+ i) (float n))))
                           (+ (cadr p1) (* len (cadr u) (/ (1+ i) (float n))))
                           0.0)
                   en (at-dim:make-seg-dim
                       a b
                       (if (numberp offset) offset (* 10.0 (at-dim:txt-h)))))
             (if en (setq res (cons en res)))
             (setq i (1+ i)))
           (reverse res))))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-dim:dim-divide (/ dim n k)
  "交互入口：标注等分。选一段标注，输入段数，生成尺寸链。"
  "标注 ename 列表或 nil"
  "(at-dim:dim-divide)"
  (setq dim (car (entsel "\n选择要等分的标注: ")))
  (if (and dim (= "DIMENSION" (entity:getdxf dim 0)))
      (progn
        (setq n (getint "\n等分段数 <2>: "))
        (if (or (null n) (< n 2)) (setq n 2))
        (setq k (getstring "\n保留原标注? [是(Y)/否(N)] <N>: "))
        (at-dim:ai-dim-divide dim n (= (strcase k) "Y")))))

(defun c:dimdf () "命令入口：标注等分。" (at-dim:dim-divide) (princ))

(princ)
