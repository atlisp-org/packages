;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-select/select-dyn.lsp — 按动态块特性/块属性/标注替代文字选择
;; AI 入口统一 at-select:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null pickset:to-list) (require 'pickset:*))
(if (null p:picksetp) (require 'p:*))
(vl-load-com)

(@:add-menus
 '(("@lisp选择5"
    ("动态块特性选" "(c:sel-dynprop)")
    ("按块属性选" "(c:sel-attrib)")
    ("按标注文字选" "(c:sel-dimtext)"))))

;; ============ 通用辅助 ============

(defun at-select:--has-wild-p (pat)
  "判断匹配串是否含通配符 * 或 ?。"
  "T 或 nil"
  "(at-select:--has-wild-p \"T=*\")"
  (if (or (vl-string-search "*" pat) (vl-string-search "?" pat)) T nil))

(defun at-select:--wild-p (str pat / s p i j star match n m ch pc ok)
  "大小写不敏感通配符匹配（* 任意串，? 单字符）。"
  "T 或 nil"
  "(at-select:--wild-p \"A-01\" \"a-*\")"
  (setq s (strcase (if (eq 'str (type str)) str ""))
        p (strcase (if (eq 'str (type pat)) pat ""))
        i 1 j 1 star 0 match 0
        n (strlen s) m (strlen p) ok T)
  (while (and ok (<= i n))
    (setq ch (substr s i 1)
          pc (if (<= j m) (substr p j 1) ""))
    (cond
      ((and (<= j m) (or (= pc "?") (= pc ch)))
       (setq i (1+ i) j (1+ j)))
      ((and (<= j m) (= pc "*"))
       (setq star j match i j (1+ j)))
      ((> star 0)
       (setq match (1+ match) i match j (1+ star)))
      (t (setq ok nil))))
  (while (and ok (<= j m) (= (substr p j 1) "*"))
    (setq j (1+ j)))
  (if (and ok (> j m)) T nil))

(defun at-select:--val-match-p (actual expected / s d)
  "特性/属性值匹配：nil=任意；数字容差 1e-6；字符串精确或含 *? 通配。"
  "T 或 nil"
  "(at-select:--val-match-p \"A-01\" \"A-*\")"
  (cond
    ((null expected) T)
    ((numberp expected)
     (if (numberp actual)
         (equal actual expected 1e-6)
         (progn
           (setq d (if (stringp actual)
                       (vl-catch-all-apply 'distof (list actual 2))
                       nil))
           (if (and (numberp d) (equal d expected 1e-6)) T nil))))
    ((stringp expected)
     (setq s (cond
               ((stringp actual) actual)
               ((numberp actual) (rtos actual 2 6))
               ((null actual) "")
               (t (vl-princ-to-string actual))))
     (if (at-select:--has-wild-p expected)
         (at-select:--wild-p s expected)
         (if (= (strcase s) (strcase expected)) T nil)))
    (t (if (equal actual expected) T nil))))

(defun at-select:--prop-alias (s / u)
  "规范化动态特性名（可见性中英文/内部名归一为 VISIBILITY）。"
  "大写字符串"
  "(at-select:--prop-alias \"可见性\") => \"VISIBILITY\""
  (setq u (strcase (if (stringp s) s (if s (vl-princ-to-string s) ""))))
  (if (member u '("可见性" "VISIBILITY" "ACDBDYNBLOCKPROPERTYVISIBILITY"))
      "VISIBILITY"
      u))

(defun at-select:--unwrap (v / r)
  "把 ActiveX variant 解包为普通值；失败返回原值。"
  "任意值"
  "(at-select:--unwrap var)"
  (if (= 'variant (type v))
      (progn
        (setq r (vl-catch-all-apply 'vlax-variant-value (list v)))
        (if (vl-catch-all-error-p r) v r))
      v))

(defun at-select:--dyn-props (en / res props)
  "安全读取 INSERT 的动态特性 alist；非动态块/失败返回 nil。"
  "alist 或 nil"
  "(at-select:--dyn-props (car (entsel)))"
  (if (null block:get-properties) (require 'block:*))
  (setq res (vl-catch-all-apply 'block:get-properties (list en)))
  (if (or (vl-catch-all-error-p res) (null res))
      (setq res (vl-catch-all-apply
                 'block:get-dynamic-prop-cons-name-value (list en))))
  (if (or (vl-catch-all-error-p res) (null res) (not (listp res)))
      nil
      (progn
        (foreach p res
          (if (consp p)
              (setq props (cons (cons (if (stringp (car p))
                                         (car p)
                                         (vl-princ-to-string (car p)))
                                      (at-select:--unwrap (cdr p)))
                                props))))
        (if props (reverse props) nil))))

;; ============ AI 入口 ============

(defun at-select:ai-by-dynprop (sel prop value / lst res en d hit props p)
  "按动态块特性选择（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   prop: 动态特性名（大小写不敏感，可见性兼容 可见性/Visibility/内部名）；
   value: 期望值，nil=含该特性即命中；字符串支持 *? 通配，数字按 1e-6 容差。
   非动态块/ActiveX 不可用/读取失败一律跳过不抛错。
   返回命中的父 INSERT ename 列表（去重），无命中返回 nil。
   示例: (at-select:ai-by-dynprop nil \"Visibility\" \"On\")"
  "ename 列表或 nil"
  "(at-select:ai-by-dynprop nil \"Visibility\" \"On\")"
  (if (or (null prop) (= "" (if (stringp prop) prop (vl-princ-to-string prop))))
      (progn (princ "at-select:ai-by-dynprop: prop 为空") nil)
      (progn
        (setq lst (@select:sel-ents sel)
              res nil)
        (foreach en lst
          (setq d (entget en))
          (if (and d (= "INSERT" (cdr (assoc 0 d))))
              (progn
                (setq props (at-select:--dyn-props en)
                      hit nil)
                (foreach p props
                  (if (and (not hit)
                           (= (at-select:--prop-alias (car p))
                              (at-select:--prop-alias prop))
                           (at-select:--val-match-p (cdr p) value))
                      (setq hit T)))
                (if (and hit (not (member en res)))
                    (setq res (cons en res))))))
        (if res (reverse res) nil))))

(defun at-select:ai-by-attribute (sel tag value / lst res en d atts pairs p hit)
  "按块属性标记/值选择父块参照（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   tag: 属性标记（大小写不敏感精确匹配）；
   value: 期望值，nil=存在该标记即命中；字符串支持 *? 通配。
   优先 block:get-attrib-ents 取属性图元读组码 2/1，失败回退 block:get-attributes。
   返回命中的父 INSERT ename 列表（去重，不是 ATTRIB 图元），失败返回 nil。
   示例: (at-select:ai-by-attribute nil \"NO\" \"A-*\")"
  "ename 列表或 nil"
  "(at-select:ai-by-attribute nil \"NO\" \"A-*\")"
  (if (or (null tag) (= "" (if (stringp tag) tag (vl-princ-to-string tag))))
      (progn (princ "at-select:ai-by-attribute: tag 为空") nil)
      (progn
        (if (null block:get-attrib-ents) (require 'block:*))
        (setq lst (@select:sel-ents sel)
              res nil)
        (foreach en lst
          (setq d (entget en))
          (if (and d (= "INSERT" (cdr (assoc 0 d))))
              (progn
                (setq pairs nil
                      atts (vl-catch-all-apply 'block:get-attrib-ents (list en)))
                (if (and (not (vl-catch-all-error-p atts)) (listp atts))
                    (foreach a atts
                      (if (eq 'ename (type a))
                          (setq pairs (cons (cons (entity:getdxf a 2)
                                                  (entity:getdxf a 1))
                                            pairs)))))
                (if (null pairs)
                    (progn
                      (setq atts (vl-catch-all-apply 'block:get-attributes
                                                     (list en)))
                      (if (and (not (vl-catch-all-error-p atts))
                               (listp atts))
                          (setq pairs atts))))
                (setq hit nil)
                (foreach p pairs
                  (if (and (not hit)
                           (consp p)
                           (stringp (car p))
                           (= (strcase (car p)) (strcase tag))
                           (at-select:--val-match-p (cdr p) value))
                      (setq hit T)))
                (if (and hit (not (member en res)))
                    (setq res (cons en res))))))
        (if res (reverse res) nil))))

(defun at-select:ai-by-dimtext (sel text mode / lst res en d ov s md wild hit)
  "按标注替代文字选择 DIMENSION（AI 入口，无交互）。
   sel: nil(全图)/选择集/ename 列表；
   text: 期望替代文字，nil=任意非空替代文字；
   mode: \"exact\"（默认，精确比较）或 \"wild\"（*? 通配，大小写不敏感）。
   比较前用 text:remove-fmt 去除格式控制符（失败则用原文）。
   返回 DIMENSION 的 ename 列表，失败返回 nil。
   示例: (at-select:ai-by-dimtext nil \"T=*\" \"wild\")"
  "ename 列表或 nil"
  "(at-select:ai-by-dimtext nil \"T=*\" \"wild\")"
  (if (null text:remove-fmt) (require 'text:*))
  (setq md (strcase (if (eq 'str (type mode)) mode "exact"))
        wild (= md "WILD")
        lst (@select:sel-ents sel)
        res nil)
  (foreach en lst
    (setq d (entget en))
    (if (and d (= "DIMENSION" (cdr (assoc 0 d))))
        (progn
          (setq ov (cdr (assoc 1 d)))
          (if (and (stringp ov) (/= "" ov))
              (progn
                (if text:remove-fmt
                    (progn
                      (setq s (vl-catch-all-apply 'text:remove-fmt (list ov)))
                      (if (and (not (vl-catch-all-error-p s)) (stringp s))
                          (setq ov s))))
                (setq hit (cond
                            ((null text) T)
                            (wild (at-select:--wild-p ov text))
                            (t (if (= ov text) T nil))))
                (if hit (setq res (cons en res))))))))
  (if res (reverse res) nil))

;; ============ 交互命令 ============

(defun c:sel-dynprop (/ prop val res)
  "动态块特性选：输入动态特性名/值，在全图中选择匹配的动态块参照。"
  "无返回值（交互命令）"
  "(c:sel-dynprop)"
  (setq prop (getstring T "\n动态特性名 (如 可见性/Visibility): "))
  (if (or (null prop) (= prop ""))
      (princ "\n未输入特性名")
      (progn
        (setq val (getstring T "\n特性值 (回车=任意): "))
        (if (= val "") (setq val nil))
        (setq res (at-select:ai-by-dynprop nil prop val))
        (@select:show-result res "动态块特性匹配")))
  (princ))

(defun c:sel-attrib (/ tag val res)
  "按块属性选：输入属性标记/值，在全图中选择匹配的父块参照。"
  "无返回值（交互命令）"
  "(c:sel-attrib)"
  (setq tag (getstring T "\n属性标记: "))
  (if (or (null tag) (= tag ""))
      (princ "\n未输入属性标记")
      (progn
        (setq val (getstring T "\n属性值 (回车=任意): "))
        (if (= val "") (setq val nil))
        (setq res (at-select:ai-by-attribute nil tag val))
        (@select:show-result res "属性匹配")))
  (princ))

(defun c:sel-dimtext (/ txt md res)
  "按标注文字选：输入标注替代文字与匹配方式，选择匹配的 DIMENSION。"
  "无返回值（交互命令）"
  "(c:sel-dimtext)"
  (setq txt (getstring T "\n标注替代文字 (回车=任意非空): "))
  (if (= txt "") (setq txt nil))
  (initget "Exact Wild")
  (setq md (getkword "\n匹配方式 [精确(E)/通配(W)] <精确>: "))
  (if (or (null md) (= md "Exact"))
      (setq md "exact")
      (setq md "wild"))
  (setq res (at-select:ai-by-dimtext nil txt md))
  (@select:show-result res "标注替代文字匹配")
  (princ))

(princ)
