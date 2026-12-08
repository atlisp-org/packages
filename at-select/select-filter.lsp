;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-select/select-filter.lsp — 按内容/字高/字宽/面积/长度选择
;; 复现贱人工具箱 6.6 的选择类命令：选纯数字/纯字母/汉字、按字高字宽选、
;; 按面积选线、按长度选线。
;; AI 入口统一 at-select:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:s2l-ansi) (require 'string:*))
(if (null text:get-mtext) (require 'text:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:picksetp) (require 'p:*))
(vl-load-com)

(@:add-menus
 '(("@lisp选择2"
    ("按内容选" "(c:sel-content)")
    ("按字高选" "(c:sel-theight)")
    ("按字宽选" "(c:sel-twidth)")
    ("按面积选" "(c:sel-area)")
    ("按长度选" "(c:sel-length)"))))

;; ============ 公共辅助 ============

(defun @select:sel-ents (sel / lst)
  "把 nil/选择集/ename 列表规范化为 ename 列表；nil 表示全图。"
  "ename 列表"
  "(@select:sel-ents (ssget))"
  (setq lst (cond
              ((null sel) (pickset:to-list (ssget "_X")))
              ((p:picksetp sel) (pickset:to-list sel))
              ((listp sel) sel)
              (t nil)))
  lst)

(defun @select:text-content (en / d typ s)
  "取文字图元内容（TEXT/ATTRIB 组码 1；MTEXT 用 text:get-mtext）。"
  "string 或 nil"
  "(@select:text-content (car (entsel)))"
  (setq d (entget en))
  (if (null d)
      nil
      (progn
        (setq typ (cdr (assoc 0 d)))
        (cond
          ((member typ (list "TEXT" "ATTRIB")) (cdr (assoc 1 d)))
          ((= typ "MTEXT")
           (setq s (if (and text:get-mtext)
                       (vl-catch-all-apply 'text:get-mtext (list en))
                       (cdr (assoc 1 d))))
           (if (vl-catch-all-error-p s) nil s))
          (t nil)))))

(defun @select:char-kind (c)
  "按字符编码返回类别：digit/alpha/chinese/space/other。"
  "string"
  "(@select:char-kind 49) => \"digit\""
  (cond
    ((and (>= c 48) (<= c 57)) "digit")
    ((or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))) "alpha")
    ((> c 127) "chinese")
    ((= c 32) "space")
    (t "other")))

(defun @select:content-class (str / nd na nc no total c k)
  "判断字符串内容类别：digit/alpha/alnum/chinese/space/mixed。
   返回类别字符串，空串返回 nil。"
  "string 或 nil"
  "(@select:content-class \"123\") => \"digit\""
  (setq nd 0 na 0 nc 0 no 0)
  (foreach c (string:s2l-ansi str)
    (setq k (@select:char-kind c))
    (cond
      ((= k "digit") (setq nd (1+ nd)))
      ((= k "alpha") (setq na (1+ na)))
      ((= k "chinese") (setq nc (1+ nc)))
      ((= k "space") nil)
      (t (setq no (1+ no)))))
  (setq total (+ nd na nc no))
  (cond
    ((= total 0) nil)
    ((= nd total) "digit")
    ((= na total) "alpha")
    ((= (+ nd na) total) "alnum")
    ((= nc total) "chinese")
    ((= no total) "other")
    (t "mixed")))

(defun @select:in-range (v lo hi)
  "判断数值是否在 [lo,hi] 范围内（lo/hi 可为 nil 表示不限制）。"
  "T 或 nil"
  "(@select:in-range 5 1 10)"
  (if (null v)
      nil
      (if (and (or (null lo) (>= v lo))
               (or (null hi) (<= v hi)))
          t
          nil)))

(defun @select:text-width (en / box dx)
  "取文字显示宽度（textbox 优先，MTEXT 退回组码 41）。"
  "数字"
  "(@select:text-width (car (entsel)))"
  (if (setq box (textbox (entget en)))
      (- (apply 'max (mapcar 'car box))
         (apply 'min (mapcar 'car box)))
      (progn
        (setq dx (entget en))
        (if (and dx (cdr (assoc 41 dx)))
            (cdr (assoc 41 dx))
            0.0))))

(defun @select:curve-length (en / d)
  "取曲线长度，失败返回 nil。"
  "数字或 nil"
  "(@select:curve-length (car (entsel)))"
  (setq d (vl-catch-all-apply
           'vlax-curve-getDistAtParam
           (list en (vl-catch-all-apply 'vlax-curve-getEndParam (list en)))))
  (if (or (vl-catch-all-error-p d) (null d)) nil d))

(defun @select:ent-area (en / a)
  "取闭合曲线面积绝对值，失败返回 nil。"
  "数字或 nil"
  "(@select:ent-area (car (entsel)))"
  (setq a (vl-catch-all-apply
           'vla-get-area
           (list (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
  (if (or (vl-catch-all-error-p a) (null a)) nil (abs a)))

;; ============ 按内容选 ============

(defun @select:content-match-p (content cls / c)
  "判断文字内容是否命中类别或正则（cls 以 re: 开头时按正则）。"
  "T 或 nil"
  "(@select:content-match-p \"123\" \"digit\")"
  (cond
    ((null content) nil)
    ((and (>= (strlen cls) 3) (= "RE:" (strcase (substr cls 1 3))))
     (if (string:regexp-search content (substr cls 4) "g") t nil))
    (t
     (setq c (@select:content-class content))
     (if (and c (= (strcase c) (strcase cls))) t nil))))

(defun at-select:ai-by-content (sel cls / lst res en content)
  "按内容类别选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   cls: digit/alpha/alnum/chinese/mixed，或 re:正则。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-content nil \"digit\")"
  (if (or (null cls) (= cls ""))
      (progn (princ "at-select:ai-by-content: cls 为空") nil)
      (progn
        (setq lst (@select:sel-ents sel)
              res nil)
        (foreach en lst
          (setq content (@select:text-content en))
          (if (@select:content-match-p content cls)
              (setq res (cons en res))))
        (if res (reverse res) nil))))

;; ============ 按字高/字宽选 ============

(defun at-select:ai-by-text-height (sel lo hi / lst res en d h)
  "按文字高度范围选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；lo/hi: 字高下限/上限（可 nil）。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-text-height nil 3.0 5.0)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (member (cdr (assoc 0 d)) (list "TEXT" "MTEXT" "ATTRIB")))
        (progn
          (setq h (cdr (assoc 40 d)))
          (if (@select:in-range h lo hi)
              (setq res (cons en res))))))
  (if res (reverse res) nil))

(defun at-select:ai-by-text-width (sel lo hi / lst res en w)
  "按文字显示宽度范围选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；lo/hi: 宽度下限/上限（可 nil）。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-text-width nil 10.0 nil)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (if (member (cdr (assoc 0 (entget en))) (list "TEXT" "MTEXT" "ATTRIB"))
        (progn
          (setq w (@select:text-width en))
          (if (@select:in-range w lo hi)
              (setq res (cons en res))))))
  (if res (reverse res) nil))

;; ============ 按面积/长度选 ============

(defun at-select:ai-by-area (sel lo hi / lst res en a)
  "按闭合曲线面积范围选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；lo/hi: 面积下限/上限（可 nil）。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-area nil 100.0 nil)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (if (member (cdr (assoc 0 (entget en)))
                (list "LWPOLYLINE" "POLYLINE" "CIRCLE" "ELLIPSE" "REGION" "SPLINE"))
        (progn
          (setq a (@select:ent-area en))
          (if (and a (@select:in-range a lo hi))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

(defun @select:curve-p (en / d)
  "判断图元是否为可测长曲线（按 DXF 类型判断）。
   ZWCAD 上 vlax-curve-isCurve 不可用且 vl-catch-all-apply 兜不住，
   因此不调用它。"
  "T 或 nil"
  "(@select:curve-p (car (entsel)))"
  (setq d (entget en))
  (if (and d (member (cdr (assoc 0 d))
                     (list "LINE" "ARC" "CIRCLE" "ELLIPSE" "SPLINE"
                           "LWPOLYLINE" "POLYLINE" "HELIX")))
      t
      nil))

(defun at-select:ai-by-length (sel lo hi / lst res en l)
  "按曲线长度范围选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；lo/hi: 长度下限/上限（可 nil）。
   返回 ename 列表，失败返回 nil。"
  "ename 列表或 nil"
  "(at-select:ai-by-length nil 50.0 100.0)"
  (setq lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (if (@select:curve-p en)
        (progn
          (setq l (@select:curve-length en))
          (if (and l (@select:in-range l lo hi))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

;; ============ 交互命令 ============

(defun @select:show-result (res msg)
  "把结果设为当前选择集并提示数量（内部函数）。"
  "nil"
  "(@select:show-result res \"已选择\")"
  (if res
      (progn
        (sssetfirst nil (pickset:from-list res))
        (princ (strcat "\n" msg " " (itoa (length res)) " 个图元")))
      (princ "\n没有匹配的图元"))
  (princ))

(defun c:sel-content (/ ss cls res)
  "按内容选：按纯数字/纯字母/汉字/正则选择文字。"
  "无返回值（交互命令）"
  "(c:sel-content)"
  (prompt "\n类别: digit/alpha/alnum/chinese/mixed，或 re:正则")
  (setq cls (getstring t "\n类别 <digit>: "))
  (if (= cls "") (setq cls "digit"))
  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
  (if ss
      (progn
        (setq res (at-select:ai-by-content (pickset:to-list ss) cls))
        (@select:show-result res "已选择"))
      (princ "\n未选择文字"))
  (princ))

(defun c:sel-theight (/ ss lo hi res)
  "按字高选：按文字高度范围选择 TEXT/MTEXT。"
  "无返回值（交互命令）"
  "(c:sel-theight)"
  (setq lo (getreal "\n最小字高: "))
  (setq hi (getreal "\n最大字高 (回车不限): "))
  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
  (if ss
      (progn
        (setq res (at-select:ai-by-text-height (pickset:to-list ss) lo hi))
        (@select:show-result res "已选择"))
      (princ "\n未选择文字"))
  (princ))

(defun c:sel-twidth (/ ss lo hi res)
  "按字宽选：按文字显示宽度范围选择 TEXT/MTEXT。"
  "无返回值（交互命令）"
  "(c:sel-twidth)"
  (setq lo (getreal "\n最小宽度: "))
  (setq hi (getreal "\n最大宽度 (回车不限): "))
  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB"))))
  (if ss
      (progn
        (setq res (at-select:ai-by-text-width (pickset:to-list ss) lo hi))
        (@select:show-result res "已选择"))
      (princ "\n未选择文字"))
  (princ))

(defun c:sel-area (/ ss lo hi res)
  "按面积选：按闭合曲线面积范围选择。"
  "无返回值（交互命令）"
  "(c:sel-area)"
  (setq lo (getreal "\n最小面积: "))
  (setq hi (getreal "\n最大面积 (回车不限): "))
  (setq ss (ssget))
  (if ss
      (progn
        (setq res (at-select:ai-by-area (pickset:to-list ss) lo hi))
        (@select:show-result res "已选择"))
      (princ "\n未选择图元"))
  (princ))

(defun c:sel-length (/ ss lo hi res)
  "按长度选：按曲线长度范围选择。"
  "无返回值（交互命令）"
  "(c:sel-length)"
  (setq lo (getreal "\n最小长度: "))
  (setq hi (getreal "\n最大长度 (回车不限): "))
  (setq ss (ssget))
  (if ss
      (progn
        (setq res (at-select:ai-by-length (pickset:to-list ss) lo hi))
        (@select:show-result res "已选择"))
      (princ "\n未选择图元"))
  (princ))

(princ)
