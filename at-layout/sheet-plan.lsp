;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/sheet-plan.lsp — MUCAD-P0-2 一键排图引擎
;;
;; 契约: atlisp.sheet-plan.v1
;;   - 图框/视口/图名/图号/比例识别：属性块、普通 TEXT/MTEXT、嵌套块相对位置学习
;;   - 识别结果附带 confidence/evidence（来源+命中文字/属性+handle），
;;     缺图名/缺比例/重复图号/多候选冲突/低置信写入 review_items（可选字段，旧契约兼容）
;;   - 规则: 图层状态/出图规则/图例/图号前缀/起始图号/长图名/排布方式/多布局/图纸集
;;   - 无交互入口:
;;       (@layout:ai-sheet-plan-detect spec)
;;       (@layout:ai-sheet-plan-dry-run plan-or-spec rule)
;;       (@layout:ai-sheet-plan-apply plan-or-spec rule opts)
;;       (@layout:ai-sheet-plan-export-rule rule path)
;;   - dry-run 与 apply 共用同一 ops 计划；apply 幂等（xdata 标记）、失败回滚不残留。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; PURE-BEGIN（仅纯字符串/alist 逻辑，供离线 SBCL 回归脚本提取）
(defun @layout:--sp-get (al key default / r)
  "内部：读取字符串键 alist 的值，缺失返回 default。"
  (if (listp al)
      (progn
        (setq r (assoc key al))
        (if r (cdr r) default))
      default))

(defun @layout:--sp-put (al key val / old)
  "内部：设置字符串键 alist 的值。"
  (setq old (assoc key al))
  (if old
      (subst (cons key val) old al)
      (append al (list (cons key val)))))

(defun @layout:--sp-trim (s / a b n)
  "内部：去除字符串首尾空白。"
  (if (not (stringp s))
      ""
      (progn
        (setq a 1 n (strlen s))
        (while (and (<= a n)
                    (member (substr s a 1) '(" " "\t" "\r" "\n")))
          (setq a (1+ a)))
        (setq b n)
        (while (and (>= b a)
                    (member (substr s b 1) '(" " "\t" "\r" "\n")))
          (setq b (1- b)))
        (if (> b a) (substr s a (- b a -1)) (if (= a b) (substr s a 1) "")))))

(defun @layout:--sp-clean (s / i n out ch nx)
  "内部：清理 MTEXT 控制符，把换行/\\P 统一为 |，全角冒号转半角。"
  (if (not (stringp s))
      ""
      (progn
        (setq i 1 n (strlen s) out "")
        (while (<= i n)
          (setq ch (substr s i 1)
                nx (if (< i n) (substr s (1+ i) 1) ""))
          (cond
            ((and (= ch "\\") (or (= nx "P") (= nx "p")))
             (setq out (strcat out "|") i (+ i 2)))
            ((and (= ch "\\") (member nx '("\\" "{" "}")))
             (setq i (1+ i)))
            ((member ch '("{" "}"))
             (setq i (1+ i)))
            ((or (= ch "\r") (= ch "\n"))
             (setq out (strcat out "|") i (1+ i)))
            ((= ch (chr 65306))
             (setq out (strcat out ":") i (1+ i)))
            (t
             (setq out (strcat out ch) i (1+ i)))))
        out)))

(defun @layout:--sp-split (s sep / out cur i n ch)
  "内部：按单字符 sep 拆分字符串。"
  (setq out nil cur "" i 1 n (strlen s))
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((= ch sep)
       (setq out (cons cur out) cur ""))
      (t (setq cur (strcat cur ch))))
    (setq i (1+ i)))
  (reverse (cons cur out)))

(defun @layout:--sp-num (s / i n ch ok seen-dot dot-count)
  "内部：严格解析正数；含非法字符、<=0 或 NaN 返回 nil。"
  (if (numberp s)
      (if (> s 0.0) (float s) nil)
      (if (not (stringp s))
          nil
          (progn
            (setq s (@layout:--sp-trim s) i 1 n (strlen s)
                  ok T seen-dot nil dot-count 0)
            (while (and (<= i n) ok)
              (setq ch (substr s i 1))
              (cond
                ((and (>= (ascii ch) 48) (<= (ascii ch) 57))
                 (setq ok T))
                ((and (= ch ".") (not seen-dot))
                 (setq seen-dot T dot-count (1+ dot-count)))
                (t (setq ok nil)))
              (setq i (1+ i)))
            (if (not ok)
                nil
                (progn
                  (setq i (atof s))
                  (if (and (numberp i) (> i 0.0)) (float i) nil)))))))

(defun @layout:--sp-scale (s / str parts a b na nb)
  "内部：解析比例字符串为规范 '1:N'/N:1'；0/负数/非法返回 nil。"
  (cond
    ((numberp s)
     (if (> s 0.0) (strcat "1:" (@layout:--sp-fmt-num s)) nil))
    ((not (stringp s)) nil)
    (t
     (setq str (@layout:--sp-clean s))
     (if (= str "")
         nil
         (progn
           (setq parts (@layout:--sp-split str ":"))
           (if (= (length parts) 2)
               (progn
                 (setq a (@layout:--sp-num (car parts))
                       b (@layout:--sp-num (cadr parts)))
                 (if (and a b)
                     (strcat (@layout:--sp-fmt-num a) ":" (@layout:--sp-fmt-num b))
                     nil))
               (progn
                 (setq a (@layout:--sp-num str))
                 (if a (strcat "1:" (@layout:--sp-fmt-num a)) nil))))))))

(defun @layout:--sp-fmt-num (v / n s)
  "内部：数值转简洁字符串（最多 6 位小数，去尾零）。"
  (setq n (float v))
  (if (= n (fix n))
      (itoa (fix n))
      (progn
        (setq s (rtos n 2 6))
        (if (vl-string-search "." s)
            (progn
              (while (and (> (strlen s) 1) (= (substr s (strlen s) 1) "0"))
                (setq s (substr s 1 (1- (strlen s)))))
              (if (= (substr s (strlen s) 1) ".")
                  (setq s (substr s 1 (1- (strlen s)))))))
        s)))

(defun @layout:--sp-scale-den (sc / parts a b v)
  "内部：比例字符串 -> 分母实数（1:50 -> 50.0）；非法 nil。"
  (setq parts (if (stringp sc) (@layout:--sp-split sc ":") nil))
  (if (and parts (= (length parts) 2))
      (progn
        (setq a (@layout:--sp-num (car parts))
              b (@layout:--sp-num (cadr parts)))
        (if (and a b) (/ b a) nil))
      nil))

(defun @layout:--sp-find-val (s keys / segs seg k up pos val after)
  "内部：从 '图号: ID-01|图名: ...' 文本中按关键字提取值。"
  (setq segs (@layout:--sp-split (@layout:--sp-clean s) "|") val nil)
  (foreach seg segs
    (if (null val)
        (foreach k keys
          (if (null val)
              (progn
                (setq up (strcase seg)
                      pos (vl-string-search (strcase k) up))
                (if pos
                    (progn
                      (setq after (substr seg (+ pos (strlen k) 1)))
                      (setq after (@layout:--sp-trim after))
                      (if (and (> (strlen after) 0)
                               (member (substr after 1 1) '(":" "：" "=")))
                          (setq after (@layout:--sp-trim (substr after 2))))
                      (if (> (strlen after) 0) (setq val after)))))))))
  val)

(defun @layout:--sp-has-digit (s / i n ch ok)
  (setq i 1 n (strlen s) ok nil)
  (while (and (<= i n) (not ok))
    (setq ch (substr s i 1))
    (if (and (>= (ascii ch) 48) (<= (ascii ch) 57)) (setq ok T))
    (setq i (1+ i)))
  ok)

(defun @layout:--sp-num-like (s / up)
  (setq s (@layout:--sp-trim s))
  (if (and (> (strlen s) 0)
           (<= (strlen s) 32)
           (@layout:--sp-has-digit s)
           (not (vl-string-search ":" s))
           (not (vl-string-search "图" s))
           (not (vl-string-search "名" s)))
      (if (or (vl-string-search "-" s)
              (vl-string-search "_" s)
              (vl-string-search "." s)
              (<= (strlen s) 8))
          s
          nil)
      nil))

(defun @layout:--sp-number-p (s / i n ch ok)
  "内部：字符串是否为合法图号字符（字母数字-_./）。"
  (setq i 1 n (strlen s) ok (and (> n 0) (<= n 32)))
  (while (and (<= i n) ok)
    (setq ch (substr s i 1))
    (if (null (or (and (>= (ascii ch) 48) (<= (ascii ch) 57))
                  (and (>= (ascii ch) 65) (<= (ascii ch) 90))
                  (and (>= (ascii ch) 97) (<= (ascii ch) 122))
                  (member ch '("-" "_" "." "/"))))
        (setq ok nil))
    (setq i (1+ i)))
  (if ok (and (@layout:--sp-has-digit s) T) nil))

(defun @layout:--sp-witness (value text tag via handle / w)
  "内部：构造字段命中证据（值/命中文本或属性/标签/方式/handle）。"
  (setq w (list (cons "value" value)
                (cons "text" (if (stringp text) text ""))
                (cons "via" via)))
  (if (and (stringp tag) (/= tag ""))
      (setq w (append w (list (cons "tag" tag)))))
  (if (and (stringp handle) (/= handle ""))
      (setq w (append w (list (cons "handle" handle)))))
  w)

(defun @layout:--sp-add-cand (v cands / key dup x)
  "内部：候选值去重追加（返回新列表）。"
  (if (null v)
      cands
      (progn
        (setq key (if (stringp v) (strcase v) v)
              dup nil)
        (foreach x cands
          (if (if (and (stringp key) (stringp x))
                  (= key (strcase x))
                  (= key x))
              (setq dup T)))
        (if dup cands (cons v cands)))))

(defun @layout:--sp-parse-items (items / num name scale offsets item tag s x y v parts h
                                  num-ev name-ev sc-ev num-cands name-cands sc-cands
                                  used)
  "内部：items=((tag text x y handle?) ...) -> (number name scale offsets witnesses candidates)。"
  (setq num nil name nil scale nil offsets nil
        num-ev nil name-ev nil sc-ev nil
        num-cands nil name-cands nil sc-cands nil used nil)
  (foreach item items
    (setq tag (strcase (if (stringp (car item)) (car item) ""))
          s (cadr item) x (caddr item) y (cadddr item) h (nth 4 item))
    (if (stringp s)
        (progn
          ;; 1) 属性标签/块内标签直接映射
          (cond
            ((or (vl-string-search "图号" tag)
                 (vl-string-search "编号" tag)
                 (vl-string-search "NUMBER" tag)
                 (vl-string-search "NO" tag)
                 (vl-string-search "DWGNO" tag))
             (setq v (@layout:--sp-trim s))
             (if (@layout:--sp-number-p v)
                 (progn
                   (setq num-cands (@layout:--sp-add-cand v num-cands))
                   (if (null num)
                       (setq num v
                             num-ev (@layout:--sp-witness v s tag "attribute" h))))))
            ((or (vl-string-search "图名" tag)
                 (vl-string-search "名称" tag)
                 (vl-string-search "TITLE" tag)
                 (vl-string-search "NAME" tag))
             (if (> (strlen (@layout:--sp-trim s)) 0)
                 (progn
                   (setq v (@layout:--sp-trim s)
                         name-cands (@layout:--sp-add-cand v name-cands))
                   (if (null name)
                       (setq name v
                             name-ev (@layout:--sp-witness v s tag "attribute" h))))))
            ((or (vl-string-search "比例" tag)
                 (vl-string-search "SCALE" tag)
                 (vl-string-search "SC" tag))
             (setq v (@layout:--sp-scale s))
             (if v
                 (progn
                   (setq sc-cands (@layout:--sp-add-cand v sc-cands))
                   (if (null scale)
                       (setq scale v
                             sc-ev (@layout:--sp-witness v s tag "attribute" h)))))))
          ;; 2) 文本内标签 "图号: ID-01"
          (setq v (@layout:--sp-find-val s '("图纸编号" "图号" "编号" "NUMBER" "DWGNO" "NO.")))
          (if v
              (progn
                (setq v (@layout:--sp-trim v))
                (if (@layout:--sp-number-p v)
                    (progn
                      (setq num-cands (@layout:--sp-add-cand v num-cands))
                      (if (null num)
                          (setq num v
                                num-ev (@layout:--sp-witness v s "" "label" h)))))))
          (setq v (@layout:--sp-find-val s '("图纸名称" "图名" "名称" "TITLE" "NAME")))
          (if v
              (progn
                (setq v (@layout:--sp-trim v))
                (if (> (strlen v) 0)
                    (progn
                      (setq name-cands (@layout:--sp-add-cand v name-cands))
                      (if (null name)
                          (setq name v
                                name-ev (@layout:--sp-witness v s "" "label" h)))))))
          (setq v (@layout:--sp-find-val s '("比例" "SCALE")))
          (if v
              (progn
                (setq v (@layout:--sp-scale v))
                (if v
                    (progn
                      (setq sc-cands (@layout:--sp-add-cand v sc-cands))
                      (if (null scale)
                          (setq scale v
                                sc-ev (@layout:--sp-witness v s "" "label" h)))))))
          ;; 3) 组合行 "ID-01/室内平面图/1:50"
          (if (and (null num) (vl-string-search "/" (@layout:--sp-clean s)))
              (progn
                (setq parts (@layout:--sp-split (@layout:--sp-clean s) "/"))
                (foreach p parts
                  (setq p (@layout:--sp-trim p))
                  (cond
                    ((and (null num) (@layout:--sp-number-p p))
                     (setq num p
                           num-cands (@layout:--sp-add-cand p num-cands)
                           num-ev (@layout:--sp-witness p s "" "slash" h)))
                    ((and (null scale) (vl-string-search ":" p))
                     (if (@layout:--sp-scale p)
                         (setq scale (@layout:--sp-scale p)
                               sc-cands (@layout:--sp-add-cand scale sc-cands)
                               sc-ev (@layout:--sp-witness scale s "" "slash" h))))
                    ((and (null name) (> (strlen p) 0) (not (@layout:--sp-has-digit p)))
                     (setq name p
                           name-cands (@layout:--sp-add-cand p name-cands)
                           name-ev (@layout:--sp-witness p s "" "slash" h)))))))
          ;; 4) 无标签纯文本兜底
          (if (null num)
              (progn
                (setq v (@layout:--sp-num-like s))
                (if (and v (@layout:--sp-number-p v))
                    (setq num v
                          num-cands (@layout:--sp-add-cand v num-cands)
                          num-ev (@layout:--sp-witness v s "" "bare" h)))))
          (if (and (null scale) (vl-string-search ":" (@layout:--sp-clean s)))
              (progn
                (setq v (@layout:--sp-scale (@layout:--sp-clean s)))
                (if v
                    (setq scale v
                          sc-cands (@layout:--sp-add-cand v sc-cands)
                          sc-ev (@layout:--sp-witness v s "" "scale" h))))))))
  ;; 记录识别字段的相对位置（嵌套块相对位置学习）
  (foreach item items
    (setq s (cadr item) x (caddr item) y (cadddr item))
    (if (listp item)
        (progn
          (if (and num (= (car item) "number") (numberp x) (numberp y))
              (setq offsets (cons (cons "number" (list (- x) (- y))) offsets)))
          (if (and name (= (car item) "name") (numberp x) (numberp y))
              (setq offsets (cons (cons "name" (list (- x) (- y))) offsets)))
          (if (and scale (= (car item) "scale") (numberp x) (numberp y))
              (setq offsets (cons (cons "scale" (list (- x) (- y))) offsets))))))
  (if num-ev (setq used (cons (cons "number" num-ev) used)))
  (if name-ev (setq used (cons (cons "name" name-ev) used)))
  (if sc-ev (setq used (cons (cons "scale" sc-ev) used)))
  (list num name scale (reverse offsets)
        (reverse used)
        (list (cons "number" (reverse num-cands))
              (cons "name" (reverse name-cands))
              (cons "scale" (reverse sc-cands)))))

(defun @layout:--sp-witnesses-list (wits / out k w)
  "内部：取 witnesses alist 中的证据项列表（number/name/scale 顺序）。"
  (setq out nil)
  (foreach k '("number" "name" "scale")
    (setq w (@layout:--sp-get wits k nil))
    (if w (setq out (cons w out))))
  (reverse out))

(defun @layout:--sp-strong-via-p (via)
  "内部：证据方式是否为显式属性/标签/组合行（强证据）。"
  (if (member via '("attribute" "label" "slash")) T nil))

(defun @layout:--sp-wits-strong-p (wits / ok w)
  "内部：是否存在显式标签/属性强证据。"
  (setq ok nil)
  (foreach w (@layout:--sp-witnesses-list wits)
    (if (not ok)
        (if (@layout:--sp-strong-via-p (@layout:--sp-get w "via" ""))
            (setq ok T))))
  (if ok T nil))

(defun @layout:--sp-evidence (source handle wits / handles w h k)
  "内部：构造图框识别证据（来源/主 handle/关联 handles/命中字段）。"
  (setq handles nil)
  (if (and (stringp handle) (/= handle ""))
      (setq handles (cons handle handles)))
  (foreach w (@layout:--sp-witnesses-list wits)
    (setq h (@layout:--sp-get w "handle" nil))
    (if (and (stringp h) (/= h "") (not (member h handles)))
        (setq handles (cons h handles))))
  (list (cons "source" source)
        (cons "handle" (if (stringp handle) handle ""))
        (cons "handles" (reverse handles))
        (cons "number" (@layout:--sp-get wits "number" nil))
        (cons "name" (@layout:--sp-get wits "name" nil))
        (cons "scale" (@layout:--sp-get wits "scale" nil))))

(defun @layout:--sp-confidence (source wits / score via)
  "内部：按来源与证据方式计算 0~1 置信度（可解释、确定性）。"
  (setq score (cond
                ((= source "block") 0.5)
                ((= source "text-frame") 0.45)
                ((= source "text") 0.35)
                ((= source "provided") 1.0)
                (t 0.3)))
  (foreach w (@layout:--sp-witnesses-list wits)
    (setq via (@layout:--sp-get w "via" ""))
    (cond
      ((member via '("attribute" "label")) (setq score (+ score 0.15)))
      ((member via '("slash" "scale" "bare")) (setq score (+ score 0.08)))))
  (if (> score 1.0) (setq score 1.0))
  (if (< score 0.0) (setq score 0.0))
  score)

(defun @layout:--sp-floor (conf)
  "内部：置信度下限 0.2。"
  (if (< conf 0.2) 0.2 conf))

(defun @layout:--sp-conflict-fields (cands / out field lst)
  "内部：返回存在多候选值的字段名列表。"
  (setq out nil)
  (foreach field '("number" "name" "scale")
    (setq lst (@layout:--sp-get cands field nil))
    (if (and lst (> (length lst) 1))
        (setq out (cons field out))))
  (reverse out))

(defun @layout:--sp-review (path kind handle number reason confidence suggestion / it)
  "内部：构造标准 review_item（path/kind/handle/reason/confidence/suggestion）。"
  (setq it (list (cons "path" path)
                 (cons "kind" kind)
                 (cons "handle" (if (stringp handle) handle ""))
                 (cons "reason" reason)
                 (cons "confidence" confidence)
                 (cons "suggestion" suggestion)))
  (if (and (stringp number) (/= number ""))
      (setq it (append it (list (cons "number" number)))))
  it)

(defun @layout:--sp-distinct (vals / out v)
  "内部：去重并忽略空字符串（保持顺序）。"
  (setq out nil)
  (foreach v vals
    (if (and (not (member v out))
             (or (not (stringp v)) (/= v "")))
        (setq out (cons v out))))
  (reverse out))

(defun @layout:--sp-conflict-reviews (prefix handle number source cands conf / out field lst it)
  "内部：为同一候选的多个字段候选值生成 candidate-conflict 复核项。"
  (setq out nil)
  (foreach field (@layout:--sp-conflict-fields cands)
    (setq lst (@layout:--sp-get cands field nil))
    (setq it (@layout:--sp-review
              (strcat prefix "[" (if (stringp number) number "") "]." field)
              "sheet" handle number "candidate-conflict" conf
              "同一图框存在多个候选值，已按首个识别值采用，请人工复核"))
    (setq it (@layout:--sp-put it "field" field))
    (setq it (@layout:--sp-put it "source" source))
    (setq it (@layout:--sp-put it "candidates" lst))
    (setq out (cons it out)))
  (reverse out))

(defun @layout:--sp-candidate-review (handle number source field reason conf wits / it)
  "内部：为缺图名/缺比例的候选图框生成复核项（含证据）。"
  (setq it (@layout:--sp-review
            (strcat "sheet_candidates[" (if (stringp number) number "") "]." field)
            "sheet" handle number reason conf
            (if (= reason "missing-name")
                "图框缺少图名，请补充图名属性/文字或人工复核"
                "图框缺少比例，请补充比例属性/文字或人工复核")))
  (setq it (@layout:--sp-put it "field" field))
  (setq it (@layout:--sp-put it "source" source))
  (setq it (@layout:--sp-put it "evidence" (@layout:--sp-evidence source handle wits)))
  it)

(defun @layout:--sp-first-handle (wits items / h it)
  "内部：优先取图号命中的图元 handle，否则取首个带 handle 的文本项。"
  (setq h (@layout:--sp-get (@layout:--sp-get wits "number" nil) "handle" nil))
  (if (and (stringp h) (/= h ""))
      h
      (progn
        (setq h nil)
        (foreach it items
          (if (and (null h) (stringp (nth 4 it)) (/= (nth 4 it) ""))
              (setq h (nth 4 it))))
        h)))

(defun @layout:--sp-finalize-sheets (sheets / out reviews i j a b num anum other_handles
                                     other_names other_scales dup conf pen ev h myname
                                     myscale allnames allscales it)
  "内部：对识别图框做重复图号/同号异图名比例冲突复核，并回写调整后置信度。"
  (setq out nil reviews nil i 0)
  (foreach a sheets
    (setq num (@layout:--sp-trim (@layout:--sp-get a "number" ""))
          anum (strcase num)
          myname (@layout:--sp-trim (@layout:--sp-get a "name" ""))
          myscale (@layout:--sp-get a "scale" "")
          other_handles nil other_names nil other_scales nil dup nil j 0)
    (foreach b sheets
      (if (/= i j)
          (if (= (strcase (@layout:--sp-trim (@layout:--sp-get b "number" ""))) anum)
              (progn
                (setq dup T
                      ev (@layout:--sp-get b "evidence" nil)
                      h (if ev (@layout:--sp-get ev "handle" "") "")
                      other_handles (cons h other_handles)
                      other_names (cons (@layout:--sp-trim (@layout:--sp-get b "name" "")) other_names)
                      other_scales (cons (@layout:--sp-get b "scale" "") other_scales)))))
      (setq j (1+ j)))
    (setq allnames (@layout:--sp-distinct (cons myname other_names))
          allscales (@layout:--sp-distinct (cons myscale other_scales))
          conf (@layout:--sp-get a "confidence" 1.0))
    (if (not (numberp conf)) (setq conf 1.0))
    (setq pen 0.0)
    (if dup (setq pen (+ pen 0.15)))
    (if (> (length allnames) 1) (setq pen (+ pen 0.05)))
    (if (> (length allscales) 1) (setq pen (+ pen 0.05)))
    (if (> pen 0.0) (setq conf (@layout:--sp-floor (- conf pen))))
    (setq ev (@layout:--sp-get a "evidence" nil)
          h (if ev (@layout:--sp-get ev "handle" "") ""))
    (if dup
        (progn
          (setq it (@layout:--sp-review
                    (strcat "sheets[" (if (= num "") "UNKNOWN" num) "].number")
                    "sheet" h num "duplicate-number" conf
                    "图号重复，请为重复图框分配唯一图号或复核识别结果"))
          (setq it (@layout:--sp-put it "duplicates" (reverse other_handles)))
          (setq reviews (cons it reviews))))
    (if (> (length allnames) 1)
        (progn
          (setq it (@layout:--sp-review
                    (strcat "sheets[" (if (= num "") "UNKNOWN" num) "].name")
                    "sheet" h num "candidate-conflict" conf
                    "同一图号存在多个图名候选，请复核图框识别结果"))
          (setq it (@layout:--sp-put it "field" "name"))
          (setq it (@layout:--sp-put it "candidates" allnames))
          (setq reviews (cons it reviews))))
    (if (> (length allscales) 1)
        (progn
          (setq it (@layout:--sp-review
                    (strcat "sheets[" (if (= num "") "UNKNOWN" num) "].scale")
                    "sheet" h num "candidate-conflict" conf
                    "同一图号存在多个比例候选，请复核图框识别结果"))
          (setq it (@layout:--sp-put it "field" "scale"))
          (setq it (@layout:--sp-put it "candidates" allscales))
          (setq reviews (cons it reviews))))
    (if (< conf 0.7)
        (progn
          (setq it (@layout:--sp-review
                    (strcat "sheets[" (if (= num "") "UNKNOWN" num) "].confidence")
                    "sheet" h num "low-confidence" conf
                    "识别置信度较低，请复核图框图号/图名/比例"))
          (setq reviews (cons it reviews))))
    (setq out (cons (@layout:--sp-put a "confidence" conf) out))
    (setq i (1+ i)))
  (list (reverse out) (reverse reviews)))
;; PURE-END

(defun @layout:--sp-block-items (bname insx insy depth / bd rec basex basey e ed typ
                                 p sub x y h out item)
  "内部：递归读取块定义内 TEXT/MTEXT/ATTDEF/嵌套 INSERT（相对位置学习 + handle）。"
  (setq out nil)
  (if (and bname (> depth -1) (<= depth 4))
      (progn
        (setq bd (tblsearch "BLOCK" bname))
        (if bd
            (progn
              (setq basex (cadr (assoc 10 bd))
                    basey (caddr (assoc 10 bd))
                    e (cdr (assoc -2 bd)))
              (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
                (setq ed (entget e) typ (cdr (assoc 0 ed)) h (cdr (assoc 5 ed)))
                (cond
                  ((member typ '("TEXT" "MTEXT" "ATTDEF"))
                   (setq p (assoc 10 ed)
                         x (if p (+ insx (- (cadr p) basex)) insx)
                         y (if p (+ insy (- (caddr p) basey)) insy))
                   (if (stringp (cdr (assoc 1 ed)))
                       (setq out (cons
                                  (list (if (= typ "ATTDEF")
                                            (if (assoc 2 ed) (cdr (assoc 2 ed)) "")
                                            "")
                                        (@layout:--sp-clean (cdr (assoc 1 ed)))
                                        x y h)
                                  out))))
                  ((= typ "INSERT")
                   (setq p (assoc 10 ed)
                         x (if p (+ insx (- (cadr p) basex)) insx)
                         y (if p (+ insy (- (caddr p) basey)) insy)
                         sub (@layout:--sp-block-items
                              (cdr (assoc 2 ed)) x y (1+ depth)))
                   (if sub (setq out (append sub out)))))
                (setq e (entnext e)))))
        (reverse out))))

(defun @layout:--sp-model-insert-items (e / ed typ attrs nxt item out p)
  "内部：读取模型空间 INSERT 的属性 + 块内文本。"
  (setq ed (entget e) out nil)
  (setq item (@layout:--sp-block-items (cdr (assoc 2 ed))
                                       (cadr (assoc 10 ed))
                                       (caddr (assoc 10 ed)) 0))
  (if item (setq out (append out item)))
  (if (= 1 (cdr (assoc 66 ed)))
      (progn
        (setq nxt (entnext e))
        (while (and nxt (/= "SEQEND" (cdr (assoc 0 (entget nxt)))))
          (setq ed (entget nxt))
          (if (= "ATTRIB" (cdr (assoc 0 ed)))
              (setq out (cons (list (if (assoc 2 ed) (cdr (assoc 2 ed)) "")
                                    (@layout:--sp-clean (cdr (assoc 1 ed)))
                                    (cadr (assoc 10 ed))
                                    (caddr (assoc 10 ed))
                                    (cdr (assoc 5 ed)))
                              out)))
          (setq nxt (entnext nxt)))))
  (reverse out))

(defun @layout:--sp-poly-bbox (ed / typ pts x y minx miny maxx maxy)
  "内部：LWPOLYLINE/POLYLINE 包围盒。"
  (setq typ (cdr (assoc 0 ed)) pts nil)
  (if (= typ "LWPOLYLINE")
      (foreach g ed (if (= 10 (car g)) (setq pts (cons (cdr g) pts))))
      (if (= typ "POLYLINE")
          (setq pts (@layout:--sp-vertices (entnext (cdr (assoc -1 ed)))))))
  (if pts
      (progn
        (setq minx nil miny nil maxx nil maxy nil)
        (foreach p pts
          (if (listp p)
              (progn
                (setq x (car p) y (cadr p))
                (if (numberp x)
                    (progn
                      (if (or (null minx) (< x minx)) (setq minx x))
                      (if (or (null maxx) (> x maxx)) (setq maxx x))))
                (if (numberp y)
                    (progn
                      (if (or (null miny) (< y miny)) (setq miny y))
                      (if (or (null maxy) (> y maxy)) (setq maxy y)))))))
        (if (and minx miny maxx maxy) (list minx miny maxx maxy) nil))))

(defun @layout:--sp-vertices (e / out ed)
  (setq out nil)
  (while (and e (/= "SEQEND" (cdr (assoc 0 (entget e)))))
    (setq ed (entget e))
    (if (= "VERTEX" (cdr (assoc 0 ed)))
        (setq out (cons (assoc 10 ed) out)))
    (setq e (entnext e)))
  (mapcar 'cdr (reverse out)))

(defun @layout:--sp-in-rect (x y bb / m)
  (setq m (if bb (* 0.05 (max (- (nth 2 bb) (car bb)) (- (nth 3 bb) (cadr bb)))) 10.0))
  (and (>= x (- (car bb) m)) (<= x (+ (nth 2 bb) m))
       (>= y (- (cadr bb) m)) (<= y (+ (nth 3 bb) m))))

(defun @layout:--sp-handle (e / ed)
  "内部：读取图元 handle 字符串（失败返回 nil）。"
  (if e
      (progn
        (setq ed (entget e))
        (if ed (cdr (assoc 5 ed)) nil))
      nil))

(defun @layout:--sp-sort-sheets (sheets / sorted pair)
  (setq sorted (vl-sort sheets
                        '(lambda (a b)
                           (setq a (@layout:--sp-get a "number" "")
                                 b (@layout:--sp-get b "number" ""))
                           (< (strcase a) (strcase b)))))
  sorted)

(defun @layout:--sp-default-rule ()
  '(("schema" . "atlisp.sheet-plan.v1")
    ("number_prefix" . "ID-")
    ("start_number" . 1)
    ("legend" . T)
    ("catalog" . T)
    ("layout_prefix" . "A2-")
    ("layout_mode" . "multi")
    ("arrangement" . "grid")
    ("name_max_chars" . 12)
    ("frame_block" . "A2-STD-FRAME")
    ("viewport_scale_link" . T)
    ("layer_state_link" . T)
    ("linetype_link" . T)
    ("layers" . (("frame" . "A-FRAME") ("view" . "A-VIEW")
                 ("anno" . "A-ANNO") ("legend" . "A-LEGEND")
                 ("table" . "A-TABLE")))
    ("nested_offsets" . nil)))

(defun @layout:--sp-rule (rule / base p)
  "内部：合并规则默认值。"
  (setq base (@layout:--sp-default-rule))
  (foreach p rule
    (if (and (consp p) (stringp (car p)))
        (setq base (@layout:--sp-put base (car p) (cdr p)))))
  base)

(defun @layout:--sp-layer (rule key / layers v def)
  (setq layers (@layout:--sp-get rule "layers" nil)
        def (cond ((= key "frame") "A-FRAME")
                  ((= key "view") "A-VIEW")
                  ((= key "anno") "A-ANNO")
                  ((= key "legend") "A-LEGEND")
                  ((= key "table") "A-TABLE")
                  (t "0"))
        v (@layout:--sp-get layers key nil))
  (if (and (stringp v) (/= v "")) v def))

(defun @layout:--sp-normalize-sheets (raw rule / out i n prefix start item number name scale layout err)
  (setq out nil err nil prefix (@layout:--sp-get rule "number_prefix" "ID-")
        start (if (numberp (@layout:--sp-get rule "start_number" 1))
                  (fix (@layout:--sp-get rule "start_number" 1)) 1)
        i 0)
  (foreach item raw
    (if (listp item)
        (progn
          (setq number (@layout:--sp-trim (@layout:--sp-get item "number" ""))
                name (@layout:--sp-trim (@layout:--sp-get item "name" ""))
                scale (@layout:--sp-scale (@layout:--sp-get item "scale" ""))
                layout (@layout:--sp-trim (@layout:--sp-get item "layout" "")))
          (if (= number "")
              (setq number (strcat prefix
                                   (if (< (+ start i) 10) "0" "")
                                   (itoa (+ start i)))))
          (if (= layout "")
              (setq layout (strcat (@layout:--sp-get rule "layout_prefix" "A2-") number)))
          (cond
            ((= name "") (setq err (list "error" "missing-name" "number" number)))
            ((null scale) (setq err (list "error" "invalid-scale" "number" number)))
            ((not (@layout:--sp-number-p number))
             (setq err (list "error" "invalid-number" "number" number)))
            (t
             (setq out (cons
                        (list (cons "number" number)
                              (cons "name" name)
                              (cons "scale" scale)
                              (cons "layout" layout)
                              (cons "source" (@layout:--sp-get item "source" ""))
                              (cons "confidence" 1.0)
                              (cons "evidence"
                                    (list (cons "source" "provided")
                                          (cons "handle" "")
                                          (cons "handles" nil)
                                          (cons "number" (@layout:--sp-witness number number "" "provided" nil))
                                          (cons "name" (@layout:--sp-witness name name "" "provided" nil))
                                          (cons "scale" (@layout:--sp-witness scale scale "" "provided" nil)))))
                        out)))))
    (setq i (1+ i)))
  (if err
      (list nil err)
      (list (reverse out) nil))))

(defun @layout:--sp-block-relative (items e / ed insx insy out tag s x y)
  "内部：学习块图框内图号/图名/比例相对插入点的偏移。"
  (setq ed (entget e)
        insx (cadr (assoc 10 ed)) insy (caddr (assoc 10 ed)) out nil)
  (foreach item items
    (setq tag (strcase (if (stringp (car item)) (car item) ""))
          s (@layout:--sp-clean (cadr item))
          x (caddr item) y (cadddr item))
    (cond
      ((or (vl-string-search "图号" tag) (vl-string-search "编号" tag)
           (vl-string-search "NUMBER" tag) (vl-string-search "图号" s)
           (vl-string-search "图纸编号" s))
       (if (numberp x)
           (setq out (cons (cons "number" (list (- x insx) (- y insy))) out))))
      ((or (vl-string-search "图名" tag) (vl-string-search "名称" tag)
           (vl-string-search "TITLE" tag) (vl-string-search "图名" s))
       (if (numberp x)
           (setq out (cons (cons "name" (list (- x insx) (- y insy))) out))))
      ((or (vl-string-search "比例" tag) (vl-string-search "SCALE" tag)
           (vl-string-search "比例" s) (vl-string-search ":" s))
       (if (numberp x)
           (setq out (cons (cons "scale" (list (- x insx) (- y insy))) out))))))
  (reverse out))

(defun @layout:--sp-scan-drawing (rule / ss i e ed typ items bb alltexts
                                  polys inserts ins-items res parsed offsets learned
                                  num name sc lay sheet texts found empty reviews
                                  handle wits cands cfields conf ev ins-handle p-handle)
  "内部：扫描模型空间识别图框（属性块/普通文字/嵌套块），带证据/置信度/复核项。"
  (setq ss (ssget "_X" '((410 . "Model")))
        alltexts nil polys nil inserts nil i 0 res nil learned nil reviews nil)
  (setq empty (if ss nil T))
  (if ss
      (progn
        (while (< i (sslength ss))
          (setq e (ssname ss i)
                ed (entget e)
                typ (cdr (assoc 0 ed)))
          (cond
            ((member typ '("TEXT" "MTEXT"))
             (setq alltexts (cons (list "" (@layout:--sp-clean (cdr (assoc 1 ed)))
                                        (cadr (assoc 10 ed)) (caddr (assoc 10 ed))
                                        (cdr (assoc 5 ed)))
                                  alltexts)))
            ((= typ "INSERT")
             (setq inserts (cons e inserts)))
            ((member typ '("LWPOLYLINE" "POLYLINE"))
             (setq bb (@layout:--sp-poly-bbox ed))
             (if (and bb (> (- (nth 2 bb) (car bb)) 50.0)
                        (> (- (nth 3 bb) (cadr bb)) 50.0))
                 (setq polys (cons (list e bb) polys)))))
          (setq i (1+ i)))
        ;; 1) 块图框（属性/嵌套块）
        (foreach e (reverse inserts)
          (setq ins-handle (@layout:--sp-handle e)
                ins-items (@layout:--sp-model-insert-items e)
                parsed (@layout:--sp-parse-items ins-items)
                num (nth 0 parsed) name (nth 1 parsed) sc (nth 2 parsed)
                wits (nth 4 parsed) cands (nth 5 parsed)
                cfields (@layout:--sp-conflict-fields cands)
                conf (@layout:--sp-confidence "block" wits)
                ev (@layout:--sp-evidence "block" ins-handle wits))
          (if cfields
              (setq conf (@layout:--sp-floor (- conf (* 0.1 (length cfields))))))
          (cond
            ((and num name sc)
             (setq lay (strcat (@layout:--sp-get rule "layout_prefix" "A2-") num))
             (setq offsets (@layout:--sp-block-relative ins-items e))
             (setq res (cons (list (cons "number" num)
                                   (cons "name" name)
                                   (cons "scale" sc)
                                   (cons "layout" lay)
                                   (cons "source" "block")
                                   (cons "confidence" conf)
                                   (cons "evidence" ev)
                                   (cons "offsets" offsets))
                             res))
             (if cfields
                 (setq reviews (append (@layout:--sp-conflict-reviews
                                        "sheets" ins-handle num "block" cands conf)
                                       reviews)))
             (if offsets (setq learned (append offsets learned))))
            ((and num (or (null name) (null sc)) (@layout:--sp-wits-strong-p wits))
             (if (null name)
                 (setq reviews (cons (@layout:--sp-candidate-review
                                      ins-handle num "block" "name" "missing-name" conf wits)
                                     reviews)))
             (if (null sc)
                 (setq reviews (cons (@layout:--sp-candidate-review
                                      ins-handle num "block" "scale" "missing-scale" conf wits)
                                     reviews)))
             (if cfields
                 (setq reviews (append (@layout:--sp-conflict-reviews
                                        "sheet_candidates" ins-handle num "block" cands conf)
                                       reviews))))))
        ;; 2) 普通文字图框（多段线框 + 附近 TEXT/MTEXT）
        (foreach pb (reverse polys)
          (setq items nil)
          (foreach tx alltexts
            (if (@layout:--sp-in-rect (caddr tx) (cadddr tx) (cadr pb))
                (setq items (cons tx items))))
          (if items
              (progn
                (setq p-handle (@layout:--sp-handle (car pb))
                      parsed (@layout:--sp-parse-items (reverse items))
                      num (nth 0 parsed) name (nth 1 parsed) sc (nth 2 parsed)
                      wits (nth 4 parsed) cands (nth 5 parsed)
                      cfields (@layout:--sp-conflict-fields cands)
                      conf (@layout:--sp-confidence "text-frame" wits)
                      ev (@layout:--sp-evidence "text-frame" p-handle wits))
                (if cfields
                    (setq conf (@layout:--sp-floor (- conf (* 0.1 (length cfields))))))
                (cond
                  ((and num name sc)
                   (setq lay (strcat (@layout:--sp-get rule "layout_prefix" "A2-") num))
                   (setq res (cons (list (cons "number" num)
                                         (cons "name" name)
                                         (cons "scale" sc)
                                         (cons "layout" lay)
                                         (cons "source" "text-frame")
                                         (cons "confidence" conf)
                                         (cons "evidence" ev))
                                   res))
                   (if cfields
                       (setq reviews (append (@layout:--sp-conflict-reviews
                                              "sheets" p-handle num "text-frame" cands conf)
                                             reviews))))
                  ((and num (or (null name) (null sc)) (@layout:--sp-wits-strong-p wits))
                   (if (null name)
                       (setq reviews (cons (@layout:--sp-candidate-review
                                            p-handle num "text-frame" "name" "missing-name" conf wits)
                                           reviews)))
                   (if (null sc)
                       (setq reviews (cons (@layout:--sp-candidate-review
                                            p-handle num "text-frame" "scale" "missing-scale" conf wits)
                                           reviews)))
                   (if cfields
                       (setq reviews (append (@layout:--sp-conflict-reviews
                                              "sheet_candidates" p-handle num "text-frame" cands conf)
                                             reviews)))))))
        ;; 3) 仅文字标签（无外框线但存在图号/图名/比例）兜底
        (if (null res)
            (progn
              (setq parsed (@layout:--sp-parse-items alltexts)
                    num (nth 0 parsed) name (nth 1 parsed) sc (nth 2 parsed)
                    wits (nth 4 parsed) cands (nth 5 parsed)
                    cfields (@layout:--sp-conflict-fields cands)
                    conf (@layout:--sp-confidence "text" wits)
                    handle (@layout:--sp-first-handle wits alltexts)
                    ev (@layout:--sp-evidence "text" handle wits))
              (if cfields
                  (setq conf (@layout:--sp-floor (- conf (* 0.1 (length cfields))))))
              (cond
                ((and num name sc)
                 (setq res (list (list (cons "number" num)
                                       (cons "name" name)
                                       (cons "scale" sc)
                                       (cons "layout" (strcat (@layout:--sp-get rule "layout_prefix" "A2-") num))
                                       (cons "source" "text")
                                       (cons "confidence" conf)
                                       (cons "evidence" ev))))
                 (if cfields
                     (setq reviews (append (@layout:--sp-conflict-reviews
                                            "sheets" handle num "text" cands conf)
                                           reviews))))
                ((and num (or (null name) (null sc)) (@layout:--sp-wits-strong-p wits))
                 (if (null name)
                     (setq reviews (cons (@layout:--sp-candidate-review
                                          handle num "text" "name" "missing-name" conf wits)
                                         reviews)))
                 (if (null sc)
                     (setq reviews (cons (@layout:--sp-candidate-review
                                          handle num "text" "scale" "missing-scale" conf wits)
                                         reviews)))
                 (if cfields
                     (setq reviews (append (@layout:--sp-conflict-reviews
                                            "sheet_candidates" handle num "text" cands conf)
                                           reviews))))))))))
  (list (reverse res) learned empty (reverse reviews)))

(defun @layout:ai-sheet-plan-detect (spec / rule raw sheets norm err scan res learned
                                     empty reviews fin ordered)
  "AI 调用入口：识别图框/视口/图名/图号/比例，返回 atlisp.sheet-plan.v1 计划。
  spec 可为 nil 或 alist：(\"sheets\" . (...)) 直接采用给定清单（夹具/离线计划），
  (\"rule\" . ...) 覆盖识别规则；屏幕识别支持属性块、普通 TEXT/MTEXT、嵌套块相对位置。
  每个识别图框含 confidence(0~1) 与 evidence：source=block/text-frame/text/provided、
  handle/handles、number/name/scale 命中的文字或属性(value/text/via/handle)；
  缺图名/缺比例/重复图号/多候选冲突写入顶层 review_items（path/kind/handle/reason/
  confidence/suggestion），既有字段与 dry-run/apply 行为不变。
  空图/缺图框返回 ok=nil 与 error/missing_frame，非法比例返回 invalid-scale。
  示例: (@layout:ai-sheet-plan-detect nil)"
  "alist / nil"
  "(@layout:ai-sheet-plan-detect '((\"rule\" . ((\"number_prefix\" . \"ID-\")))))"
  (setq rule (@layout:--sp-rule (if (listp spec) (@layout:--sp-get spec "rule" nil) nil))
        raw (if (listp spec) (@layout:--sp-get spec "sheets" nil) nil))
  (if raw
      (progn
        (setq norm (@layout:--sp-normalize-sheets raw rule)
              sheets (car norm) err (cadr norm))
        (cond
          (err
           (list (cons "schema" "atlisp.sheet-plan.v1")
                 (cons "ok" nil)
                 (cons "error" (car (cdr err)))
                 (cons "detail" err)
                 (cons "sheets" nil)
                 (cons "review_items" nil)))
          (t
           (setq fin (@layout:--sp-finalize-sheets sheets)
                 sheets (car fin) reviews (cadr fin))
           (list (cons "schema" "atlisp.sheet-plan.v1")
                 (cons "ok" T)
                 (cons "sheets" sheets)
                 (cons "rule" rule)
                 (cons "source" "provided")
                 (cons "review_items" reviews)))))
      (progn
        (setq scan (@layout:--sp-scan-drawing rule)
              res (nth 0 scan) learned (nth 1 scan) empty (nth 2 scan)
              reviews (nth 3 scan))
        (cond
          ((and res (> (length res) 0))
           (setq ordered (@layout:--sp-sort-sheets res)
                 fin (@layout:--sp-finalize-sheets ordered)
                 ordered (car fin)
                 reviews (append (cadr fin) reviews))
           (setq rule (@layout:--sp-put rule "nested_offsets" (reverse learned)))
           (list (cons "schema" "atlisp.sheet-plan.v1")
                 (cons "ok" T)
                 (cons "sheets" ordered)
                 (cons "rule" rule)
                 (cons "source" "drawing")
                 (cons "missing_frame" nil)
                 (cons "learned_offsets" (reverse learned))
                 (cons "review_items" reviews)))
          (empty
           (list (cons "schema" "atlisp.sheet-plan.v1")
                 (cons "ok" nil)
                 (cons "error" "empty-drawing")
                 (cons "missing_frame" T)
                 (cons "sheets" nil)
                 (cons "review_items" reviews)))
          (t
           (list (cons "schema" "atlisp.sheet-plan.v1")
                 (cons "ok" nil)
                 (cons "error" "missing-frame")
                 (cons "missing_frame" T)
                 (cons "sheets" nil)
                 (cons "review_items" reviews)))))))

(defun @layout:--sp-plan-sheets (plan-or-spec rule / p rule2 sheets norm)
  "内部：从计划/输入/当前图纸得到规范化 sheets。"
  (setq rule2 (@layout:--sp-rule rule))
  (cond
    ((and (listp plan-or-spec) (assoc "schema" plan-or-spec))
     (setq p plan-or-spec))
    ((listp plan-or-spec)
     (setq p (@layout:ai-sheet-plan-detect plan-or-spec)))
    (t (setq p (@layout:ai-sheet-plan-detect nil))))
  (if (not (@layout:--sp-get p "ok" nil))
      (list nil p rule2)
      (progn
        (setq sheets (if (assoc "sheets" p) (@layout:--sp-get p "sheets" nil) nil))
        (if (and (listp plan-or-spec) (assoc "sheets" plan-or-spec) (null (assoc "schema" plan-or-spec)))
            (progn
              (setq norm (@layout:--sp-normalize-sheets sheets rule2)
                    sheets (car norm))))
        (list sheets p rule2))))

(defun @layout:--sp-wrap (s maxch / out i n chunk)
  "内部：长图名按 maxch 字符换行（返回行表）。"
  (if (or (null (stringp s)) (<= (strlen s) maxch))
      (list s)
      (progn
        (setq out nil i 1 n (strlen s))
        (while (<= i n)
          (setq chunk (substr s i maxch))
          (setq out (cons chunk out))
          (setq i (+ i maxch)))
        (reverse out))))

(defun @layout:--sp-ops (sheets rule / ops i sheet number name scale layout)
  "内部：构造确定性操作计划（dry-run 与 apply 共用）。"
  (setq ops nil i 0)
  (foreach lname (list (@layout:--sp-layer rule "frame")
                       (@layout:--sp-layer rule "view")
                       (@layout:--sp-layer rule "anno")
                       (@layout:--sp-layer rule "legend")
                       (@layout:--sp-layer rule "table"))
    (setq ops (cons (list (cons "op" "ensure-layer") (cons "name" lname)) ops)))
  (foreach sheet sheets
    (setq number (@layout:--sp-get sheet "number" "")
          name (@layout:--sp-get sheet "name" "")
          scale (@layout:--sp-get sheet "scale" "1:1")
          layout (@layout:--sp-get sheet "layout" ""))
    (if (= layout "")
        (setq layout (strcat (@layout:--sp-get rule "layout_prefix" "A2-") number)))
    (setq ops (cons (list (cons "op" "ensure-layout")
                          (cons "layout" layout) (cons "number" number))
                    ops))
    (setq ops (cons (list (cons "op" "ensure-frame")
                          (cons "layout" layout) (cons "number" number)
                          (cons "layer" (@layout:--sp-layer rule "frame"))
                          (cons "block" (@layout:--sp-get rule "frame_block" "")))
                    ops))
    (setq ops (cons (list (cons "op" "ensure-viewport")
                          (cons "layout" layout) (cons "number" number)
                          (cons "name" (strcat "VP-" number))
                          (cons "layer" (@layout:--sp-layer rule "view"))
                          (cons "scale" scale)
                          (cons "lock" (@layout:--sp-get rule "viewport_scale_link" T)))
                    ops))
    (setq ops (cons (list (cons "op" "ensure-titleblock")
                          (cons "layout" layout) (cons "number" number)
                          (cons "name" name) (cons "scale" scale)
                          (cons "layer" (@layout:--sp-layer rule "anno"))
                          (cons "name_max_chars" (@layout:--sp-get rule "name_max_chars" 12)))
                    ops))
    (if (and (= i 0) (@layout:--sp-get rule "legend" nil))
        (setq ops (cons (list (cons "op" "ensure-legend")
                              (cons "layout" layout)
                              (cons "layer" (@layout:--sp-layer rule "legend")))
                        ops)))
    (if (and (= i 0) (@layout:--sp-get rule "catalog" nil))
        (setq ops (cons (list (cons "op" "ensure-catalog")
                              (cons "layout" layout)
                              (cons "layer" (@layout:--sp-layer rule "table"))
                              (cons "sheets" sheets))
                        ops)))
    (setq i (1+ i)))
  (reverse ops))

(defun @layout:--sp-summary (sheets rule / layers ents texts anns)
  (setq layers nil)
  (foreach k '("frame" "view" "anno" "legend" "table")
    (setq layers (cons (@layout:--sp-layer rule k) layers)))
  (setq layers (reverse layers) ents nil texts nil anns nil)
  (foreach sheet sheets
    (setq ents (cons (list (cons "kind" "frame")
                           (cons "name" (@layout:--sp-get sheet "number" ""))
                           (cons "layer" (@layout:--sp-layer rule "frame"))) ents))
    (setq ents (cons (list (cons "kind" "viewport")
                           (cons "name" (strcat "VP-" (@layout:--sp-get sheet "number" "")))
                           (cons "layer" (@layout:--sp-layer rule "view"))) ents))
    (setq texts (cons (@layout:--sp-get sheet "number" "") texts))
    (setq texts (cons (@layout:--sp-get sheet "name" "") texts))
    (setq anns (cons (list (cons "kind" "titleblock")
                           (cons "text" (strcat (@layout:--sp-get sheet "number" "") "/"
                                                (@layout:--sp-get sheet "name" "") "/"
                                                (@layout:--sp-get sheet "scale" "")))) anns)))
  (if (@layout:--sp-get rule "legend" nil)
      (setq ents (cons (list (cons "kind" "legend") (cons "name" "图例")
                             (cons "layer" (@layout:--sp-layer rule "legend"))) ents)))
  (if (@layout:--sp-get rule "catalog" nil)
      (setq ents (cons (list (cons "kind" "catalog") (cons "name" "图纸目录")
                             (cons "layer" (@layout:--sp-layer rule "table"))) ents)))
  (list layers (reverse ents) (reverse texts) (reverse anns)))

(defun @layout:ai-sheet-plan-dry-run (plan-or-spec rule / tri sheets p r ops sum ordered)
  "AI 调用入口：生成排图 dry-run 计划（不修改图纸）。
  plan-or-spec 可为 detect 返回的计划、含 sheets 的输入 alist 或 nil（扫描当前图）。
  rule 覆盖 atlisp.sheet-plan.v1 规则；非法比例/缺图框/空图返回 ok=nil。
  返回: ((\"schema\" . \"atlisp.sheet-plan.v1\") (\"ok\" . T) (\"ops\" . ...) ...)。
  示例: (@layout:ai-sheet-plan-dry-run (@layout:ai-sheet-plan-detect nil) nil)"
  "alist / nil"
  "(@layout:ai-sheet-plan-dry-run nil nil)"
  (setq tri (@layout:--sp-plan-sheets plan-or-spec rule))
  (cond
    ((null (car tri))
     (list (cons "schema" "atlisp.sheet-plan.v1")
           (cons "ok" nil)
           (cons "error" (@layout:--sp-get (cadr tri) "error" "invalid-input"))
           (cons "sheets" nil)
           (cons "ops" nil)))
    (t
     (setq sheets (car tri) p (cadr tri) r (@layout:--sp-rule rule))
     (if (and (listp p) (assoc "rule" p))
         (setq r (@layout:--sp-rule (append (@layout:--sp-get p "rule" nil) r))))
     (setq ops (@layout:--sp-ops sheets r)
           sum (@layout:--sp-summary sheets r)
           ordered (@layout:--sp-sort-sheets sheets))
     (list (cons "schema" "atlisp.sheet-plan.v1")
           (cons "ok" T)
           (cons "sheets" ordered)
           (cons "layers" (car sum))
           (cons "entities" (cadr sum))
           (cons "texts" (caddr sum))
           (cons "annotations" (cadddr sum))
           (cons "ops" ops)
           (cons "layout_mode" (@layout:--sp-get r "layout_mode" "multi"))
           (cons "arrangement" (@layout:--sp-get r "arrangement" "grid"))
           (cons "rule" r)))))

;; ---------------- apply 实体创建 / 幂等 / 回滚 ----------------

(defun @layout:--sp-regapp ()
  "内部：注册排图 xdata 应用名。"
  (if (null (tblsearch "APPID" "ATLISP_SHEET_PLAN"))
      (entmake '((0 . "APPID") (2 . "ATLISP_SHEET_PLAN"))))
  T)

(defun @layout:--sp-xdata (key)
  (list -3 (list "ATLISP_SHEET_PLAN" (cons 1000 key))))

(defun @layout:--sp-mark (e key / dat x rec)
  "内部：给实体附加排图 xdata 标记。"
  (if (and e (/= e nil))
      (progn
        (@layout:--sp-regapp)
        (setq dat (entget e '("ATLISP_SHEET_PLAN")))
        (if (null (assoc -3 dat))
            (progn
              (setq dat (append dat (list (@layout:--sp-xdata key))))
              (entmod dat)))
        e)
      nil))

(defun @layout:--sp-safe-entget (e / r)
  (if (and e (not (vl-catch-all-error-p (vl-catch-all-apply 'entget (list e '("ATLISP_SHEET_PLAN"))))))
      (vl-catch-all-apply 'entget (list e '("ATLISP_SHEET_PLAN")))
      nil))

(defun @layout:--sp-key-of (e / dat x rec out p)
  "内部：从实体 xdata 读取排图 key。"
  (setq dat (@layout:--sp-safe-entget e) out nil)
  (if dat
      (progn
        (setq x (assoc -3 dat))
        (if x
            (foreach app (cdr x)
              (if (= (car app) "ATLISP_SHEET_PLAN")
                  (foreach g (cdr app)
                    (if (= (car g) 1000) (setq out (cdr g)))))))))
  out)

(defun @layout:--sp-find-key (layout key / ss i e out)
  "内部：查找布局内带标记 key 的实体（返回第一个）。"
  (setq ss (ssget "_X" (list (cons 410 layout))) i 0 out nil)
  (if ss
      (progn
        (while (and (< i (sslength ss)) (null out))
          (setq e (ssname ss i))
          (if (equal key (@layout:--sp-key-of e)) (setq out e))
          (setq i (1+ i)))))
  out)

(defun @layout:--sp-make-layer (name / e)
  "内部：确保图层存在。"
  (if (and (stringp name) (/= name ""))
      (progn
        (if (null (tblsearch "LAYER" name))
            (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                           '(100 . "AcDbLayerTableRecord") (cons 2 name)
                           '(70 . 0) '(62 . 7) '(6 . "Continuous"))))
        (tblsearch "LAYER" name)))
  name)

(defun @layout:--sp-emake (dxf layout key / full e dat)
  "内部：带标记创建图元（失败返回 nil）。"
  (setq full (vl-remove nil dxf))
  (setq e (vl-catch-all-apply 'entmakex (list full)))
  (if (or (null e) (vl-catch-all-error-p e))
      nil
      (progn
        (@layout:--sp-regapp)
        (setq dat (entget e '("ATLISP_SHEET_PLAN")))
        (if dat (entmod (append dat (list (@layout:--sp-xdata key)))))
        (setq *@layout:--sp-created* (cons e *@layout:--sp-created*))
        e)))

(defun @layout:--sp-rect-dxf (layer x1 y1 x2 y2 / )
  (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
        '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
        (cons 10 (list x1 y1)) (cons 10 (list x2 y1))
        (cons 10 (list x2 y2)) (cons 10 (list x1 y2))))

(defun @layout:--sp-text-dxf (layer x y h s / )
  (list '(0 . "TEXT") '(100 . "AcDbEntity") (cons 8 layer)
        '(100 . "AcDbText") (cons 10 (list x y 0.0)) (cons 40 h)
        (cons 1 s) '(7 . "Standard")))

(defun @layout:--sp-update-text (e s / dat)
  "内部：幂等更新 TEXT 内容。"
  (if (and e (stringp s))
      (progn
        (setq dat (entget e))
        (if (and dat (= "TEXT" (cdr (assoc 0 dat))))
            (progn (entmod (subst (cons 1 s) (assoc 1 dat) dat)) (entupd e)))))
  e)

(defun @layout:--sp-layout-vp (layout x y w h mx my sc / doc lays cur ps vp dat ob ok)
  "内部：在当前/指定布局创建视口（通过 ActiveX）。"
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        lays (vla-get-layouts doc))
  (setq cur (getvar "CTAB"))
  (if (and layout (/= layout cur))
      (setvar "CTAB" layout))
  (setq ok nil)
  (setq vp (vl-catch-all-apply
            'vla-addpviewport
            (list (vla-get-paperspace doc)
                  (vlax-3d-point (list (float x) (float y) 0.0))
                  (float w) (float h))))
  (if (not (vl-catch-all-error-p vp))
      (progn
        (setq ob vp vp (vlax-vla-object->ename vp))
        (vl-catch-all-apply 'vla-put-customscale (list ob sc))
        (vl-catch-all-apply 'vla-put-target
                            (list ob (vlax-3d-point (list (float mx) (float my) 0.0))))
        (if vp (setq *@layout:--sp-created* (cons vp *@layout:--sp-created*)))
        (setq ok vp)))
  (if (and layout (/= layout cur))
      (vl-catch-all-apply 'setvar (list "CTAB" cur)))
  ok)

(defun @layout:--sp-create-op (op rule state / typ layout key e e2 layer x y w h sc num name
                               sheets old dat created layouts origctab block ok p)
  "内部：执行单个 op，返回新实体（或 t），失败 nil。state=((created . ...) (layouts . ...))"
  (setq typ (@layout:--sp-get op "op" "")
        layout (@layout:--sp-get op "layout" ""))
  (cond
    ((= typ "ensure-layer")
     (@layout:--sp-make-layer (@layout:--sp-get op "name" ""))
     t)
    ((= typ "ensure-layout")
     (if (not (member layout (layout:list)))
         (progn
           (vla-add (vla-get-layouts (vla-get-activedocument (vlax-get-acad-object))) layout)
           (setq *@layout:--sp-layouts* (cons layout *@layout:--sp-layouts*))))
     t)
    ((= typ "ensure-frame")
     (setq layer (@layout:--sp-get op "layer" "A-FRAME")
           num (@layout:--sp-get op "number" "")
           key (strcat "frame|" layout "|" num))
     (setq e (@layout:--sp-find-key layout key))
     (if (null e)
         (progn
           (setq old (getvar "CTAB"))
           (if (/= old layout) (setvar "CTAB" layout))
           (setq e (@layout:--sp-emake
                    (@layout:--sp-rect-dxf layer 0.0 0.0 594.0 420.0) layout key))
           (if (/= old layout) (setvar "CTAB" old))))
     e)
    ((= typ "ensure-viewport")
     (setq layer (@layout:--sp-get op "layer" "A-VIEW")
           num (@layout:--sp-get op "number" "")
           name (@layout:--sp-get op "name" (strcat "VP-" num))
           sc (@layout:--sp-scale-den (@layout:--sp-get op "scale" "1:1"))
           key (strcat "vp|" layout "|" name))
     (setq e (@layout:--sp-find-key layout key))
     (if (or (null e) (null sc))
         (if (null sc)
             nil
             (progn
               (setq old (getvar "CTAB"))
               (if (/= old layout) (setvar "CTAB" layout))
               (setq e (@layout:--sp-layout-vp layout 30.0 70.0 534.0 310.0 0.0 0.0 (/ 1.0 sc)))
               (if e
                   (progn
                     (setq dat (entget e))
                     (setq dat (@layout:--sp-putdxf dat 8 layer))
                     (entmod dat)
                     (setq dat (entget e))
                     (if (null (assoc -3 dat))
                         (progn
                           (@layout:--sp-regapp)
                           (entmod (append dat (list (@layout:--sp-xdata key))))))
                     (if (@layout:--sp-get op "lock" nil)
                         (progn
                           (setq dat (entget e))
                           (entmod (@layout:--sp-putdxf dat 90 (logior (@layout:--sp-getdxf dat 90 0) 16384)))))))
               (if (/= old layout) (setvar "CTAB" old))
               e))
         e))
    ((= typ "ensure-titleblock")
     (setq layer (@layout:--sp-get op "layer" "A-ANNO")
           num (@layout:--sp-get op "number" "")
           name (@layout:--sp-get op "name" "")
           sc (@layout:--sp-get op "scale" "1:1")
           key (strcat "tb|" layout "|" num)
           old (getvar "CTAB"))
     (if (/= old layout) (setvar "CTAB" layout))
     (setq e (@layout:--sp-find-key layout key))
     (if (null e)
         (setq e (@layout:--sp-emake
                  (@layout:--sp-text-dxf layer 40.0 40.0 3.5
                                         (strcat num "/" name "/" sc))
                  layout key))
         (@layout:--sp-update-text e (strcat num "/" name "/" sc)))
     ;; 单独图号、图名、比例文本
     (foreach pair (list (list "num" 20.0 num) (list "name" 15.0 name) (list "scale" 10.0 sc))
       (setq key (strcat "t-" (car pair) "|" layout "|" num)
             e2 (@layout:--sp-find-key layout key))
       (if (null e2)
           (setq e2 (@layout:--sp-emake
                     (@layout:--sp-text-dxf layer 360.0 (cadr pair) 3.5 (caddr pair))
                     layout key))
           (@layout:--sp-update-text e2 (caddr pair))))
     (if (/= old layout) (setvar "CTAB" old))
     e)
    ((= typ "ensure-legend")
     (setq layer (@layout:--sp-get op "layer" "A-LEGEND")
           old (getvar "CTAB"))
     (if (/= old layout) (setvar "CTAB" layout))
     (setq key (strcat "legend|" layout))
     (if (null (@layout:--sp-find-key layout key))
         (progn
           (setq e (@layout:--sp-emake (@layout:--sp-rect-dxf layer 430.0 20.0 580.0 140.0) layout key))
           (if e (setq created (cons e created)))
           (setq e2 (@layout:--sp-emake (@layout:--sp-text-dxf layer 440.0 125.0 4.0 "图例")
                                         layout (strcat "legend-t|" layout)))
           (if e2 (setq created (cons e2 created)))))
     (if (/= old layout) (setvar "CTAB" old))
     t)
    ((= typ "ensure-catalog")
     (setq layer (@layout:--sp-get op "layer" "A-TABLE")
           sheets (@layout:--sp-get op "sheets" nil)
           old (getvar "CTAB"))
     (if (/= old layout) (setvar "CTAB" layout))
     (setq key (strcat "catalog|" layout))
     (if (null (@layout:--sp-find-key layout key))
         (progn
           (setq e (@layout:--sp-emake (@layout:--sp-rect-dxf layer 430.0 160.0 580.0 400.0) layout key))
           (if e (setq created (cons e created)))
           (setq e2 (@layout:--sp-emake (@layout:--sp-text-dxf layer 440.0 380.0 4.0 "图纸目录")
                                         layout (strcat "catalog-t|" layout)))
           (if e2 (setq created (cons e2 created)))
           (setq p 0)
           (foreach sh sheets
             (setq e2 (@layout:--sp-emake
                       (@layout:--sp-text-dxf layer 440.0 (- 370.0 (* p 12.0)) 2.5
                                              (strcat (@layout:--sp-get sh "number" "")
                                                      " "
                                                      (@layout:--sp-get sh "name" "")))
                       layout (strcat "catalog-r|" layout "|" (itoa p))))
             (if e2 (setq created (cons e2 created)))
             (setq p (1+ p)))))
     (if (/= old layout) (setvar "CTAB" old))
     t)
    (t t)))

(defun @layout:--sp-putdxf (dat code val / old)
  (setq old (assoc code dat))
  (if old (subst (cons code val) old dat) (append dat (list (cons code val)))))

(defun @layout:--sp-getdxf (dat code def / old)
  (setq old (assoc code dat))
  (if old (cdr old) def))

(defun @layout:ai-sheet-plan-apply (plan-or-spec rule opts / dry sheets r ops state created
                                    layouts origctab ok res i op e failn err failed)
  "AI 调用入口：按 dry-run 计划实际排图（布局/视口/图号/图例/图框/目录）。
  plan-or-spec/rule 同 dry-run；opts 可含 (\"layout_mode\" . \"sheet-set\")
  或 (\"fail_after\" . n) 用于诊断回滚。重复执行幂等（xdata 标记复用），
  任一步失败会清理本次新建实体与布局，不残留、不调用嵌套 UNDO。
  返回: 含 ok/ops/sheets/layouts/entities/created 等 alist；失败返回 ok=nil。
  示例: (@layout:ai-sheet-plan-apply nil nil nil)"
  "alist / nil"
  "(@layout:ai-sheet-plan-apply (@layout:ai-sheet-plan-detect nil) nil nil)"
  (setq dry (@layout:ai-sheet-plan-dry-run plan-or-spec rule))
  (if (not (@layout:--sp-get dry "ok" nil))
      (progn
        (princ (strcat "\n@layout:ai-sheet-plan-apply: "
                       (@layout:--sp-get dry "error" "invalid-plan")))
        dry)
      (progn
        (setq sheets (@layout:--sp-get dry "sheets" nil)
              r (@layout:--sp-get dry "rule" nil)
              ops (@layout:--sp-get dry "ops" nil)
              origctab (getvar "CTAB")
              state nil created nil layouts nil
              *@layout:--sp-created* nil
              *@layout:--sp-layouts* nil
              failn (if (listp opts) (@layout:--sp-get opts "fail_after" nil) nil)
              i 0 ok T failed nil)
        (if (and (listp opts) (@layout:--sp-get opts "layout_mode" nil))
            (setq r (@layout:--sp-put r "layout_mode" (@layout:--sp-get opts "layout_mode" nil))))
        (foreach op ops
          (if ok
              (progn
                (if (and failn (numberp failn) (>= i failn))
                    (setq ok nil err "simulated-failure")
                    (progn
                      (setq e (@layout:--sp-create-op op r state))
                      (if (and e (vl-catch-all-error-p e)) (setq e nil))
                      (if (null e)
                          (setq ok nil
                                err (strcat "failed-op:" (@layout:--sp-get op "op" "")))
                          (setq i (1+ i))))))))
        (if (not ok)
            (progn
              ;; 回滚：先删本次新建实体，再删本次新建布局；不调用 UNDO
              (foreach en *@layout:--sp-created*
                (if en (vl-catch-all-apply 'entdel (list en))))
              (vl-catch-all-apply 'setvar (list "CTAB" origctab))
              (foreach lay *@layout:--sp-layouts*
                (if (and lay (member lay (layout:list)) (not (member lay (list origctab))))
                    (progn
                      (if (and (member lay (layout:list)) (> (length (layout:list)) 1))
                          (vl-catch-all-apply
                           'vla-delete
                           (list (vla-item (vla-get-layouts (vla-get-activedocument (vlax-get-acad-object))) lay))))
                      )))
              (vl-catch-all-apply 'setvar (list "CTAB" origctab))
              (list (cons "schema" "atlisp.sheet-plan.v1")
                    (cons "ok" nil)
                    (cons "error" (if err err "apply-failed"))
                    (cons "rolled_back" T)
                    (cons "created" 0)
                    (cons "ops" ops)
                    (cons "sheets" sheets)))
            (progn
              (vl-catch-all-apply 'setvar (list "CTAB" origctab))
              (setq res (@layout:--sp-summary sheets r))
              (list (cons "schema" "atlisp.sheet-plan.v1")
                    (cons "ok" T)
                    (cons "sheets" sheets)
                    (cons "layouts" (vl-remove-if-not
                                     '(lambda (lay) (@layout:layout-p lay))
                                     (mapcar '(lambda (s) (@layout:--sp-get s "layout" "")) sheets)))
                    (cons "ops" ops)
                    (cons "layers" (car res))
                    (cons "entities" (cadr res))
                    (cons "texts" (caddr res))
                    (cons "annotations" (cadddr res))
                    (cons "layout_mode" (@layout:--sp-get r "layout_mode" "multi"))
                    (cons "rule" r)
                    (cons "created" (length *@layout:--sp-created*))))))))

;; ---------------- JSON 导出 ----------------

(defun @layout:--sp-json (v / out p first)
  (cond
    ((null v) "null")
    ((eq v T) "true")
    ((numberp v)
     (if (= v (fix v)) (itoa (fix v)) (rtos v 2 6)))
    ((stringp v) (strcat "\"" (@layout:--sp-json-esc v) "\""))
    ((and (listp v) (consp (car v)) (stringp (car (car v))))
     (progn
       (setq out "{" first T)
       (foreach p v
         (if (and (consp p) (stringp (car p)))
             (progn
               (setq out (strcat out (if first "" ",")
                                 "\"" (@layout:--sp-json-esc (car p)) "\":"
                                 (@layout:--sp-json (cdr p))))
               (setq first nil))))
       (strcat out "}")))
    ((listp v)
     (progn
       (setq out "[" first T)
       (foreach p v
         (setq out (strcat out (if first "" ",") (@layout:--sp-json p)))
         (setq first nil))
       (strcat out "]")))
    ((symbolp v) (strcat "\"" (@layout:--sp-json-esc (vl-symbol-name v)) "\""))
    (t (strcat "\"" (@layout:--sp-json-esc (vl-princ-to-string v)) "\""))))

(defun @layout:ai-sheet-plan-export-rule (rule path / r doc json f ok)
  "AI 调用入口：导出 atlisp.sheet-plan.v1 规则 JSON（含嵌套块相对位置等学习结果）。
  rule 为规则 alist 或 nil（默认规则）；path 为输出文件路径（nil 时仅返回 JSON）。
  成功返回 ((\"ok\" . T) (\"schema\" . \"atlisp.sheet-plan.v1\") (\"json\" . ...) ...)，
  写文件失败返回 nil。
  示例: (@layout:ai-sheet-plan-export-rule nil \"d:/tmp/sheet-plan-rule.json\")"
  "alist / nil"
  "(@layout:ai-sheet-plan-export-rule nil \"d:/tmp/sheet-plan-rule.json\")"
  (setq r (@layout:--sp-rule rule))
  (setq r (@layout:--sp-put r "schema" "atlisp.sheet-plan.v1"))
  (setq json (@layout:--sp-json r) ok T)
  (if (and (stringp path) (/= path ""))
      (progn
        (setq f (vl-catch-all-apply 'open (list path "w")))
        (if (or (null f) (vl-catch-all-error-p f))
            (progn (princ "\n@layout:ai-sheet-plan-export-rule: 无法写入文件") (setq ok nil))
            (progn (write-line json f) (close f)))))
  (if ok
      (list (cons "schema" "atlisp.sheet-plan.v1")
            (cons "ok" T)
            (cons "path" path)
            (cons "json" json)
            (cons "rule" r))
      nil))


;; ---------------- MUCAD-P1-5 排图变体（复用 P0-2 引擎） ----------------

(defun @layout:sheet-plan-variant-rule (variant rule / v base map p prefix)
  "返回按排图变体合并后的规则；变体：plan/elevation/ceiling/door/detail/cabinet。
变体只预置 layout_prefix/variant 等默认值，其余规则仍由 P0-2 引擎处理。"
  "规则 alist / nil"
  "(@layout:sheet-plan-variant-rule \"elevation\" nil)"
  (setq v (strcase (if (stringp variant) variant "plan"))
        base (@layout:--sp-rule rule))
  (setq map '(("PLAN" . "A2-") ("ELEVATION" . "EL-") ("CEILING" . "CL-")
              ("DOOR" . "DR-") ("DETAIL" . "DT-") ("CABINET" . "CB-")))
  (setq p (assoc v map))
  (if p
      (progn
        (setq prefix (cdr p))
        (setq base (@layout:--sp-put base "variant" (strcase v)))
        (setq base (@layout:--sp-put base "variant_prefix" prefix))
        base)
      nil))

(defun @layout:ai-sheet-plan-variant-dry-run (variant spec rule / vrule)
  "AI 调用入口：按排图变体生成 dry-run 计划（复用 P0-2 引擎与规则）。
variant: plan/elevation/ceiling/door/detail/cabinet；spec/rule 同 dry-run。"
  "alist / nil"
  "(@layout:ai-sheet-plan-variant-dry-run \"ceiling\" spec nil)"
  (setq vrule (@layout:sheet-plan-variant-rule variant rule))
  (if (null vrule)
      (progn (princ "\n@layout:ai-sheet-plan-variant-dry-run: 未知排图变体") nil)
      (progn
        (setq r (@layout:--sp-rule rule))
        (setq r (@layout:--sp-put r "layout_prefix" (@layout:--sp-get vrule "variant_prefix" "A2-")))
        (setq r (@layout:--sp-put r "variant" (@layout:--sp-get vrule "variant" "PLAN")))
        (@layout:ai-sheet-plan-dry-run spec r))))

(defun @layout:ai-sheet-plan-variant-apply (variant spec rule opts / vrule r res)
  "AI 调用入口：按排图变体执行排图（复用 P0-2 apply：幂等/回滚不残留）。
variant: plan/elevation/ceiling/door/detail/cabinet；spec/rule/opts 同 apply。
返回 apply 结果 alist，并补 \"variant\" 字段；未知变体返回 nil。"
  "alist / nil"
  "(@layout:ai-sheet-plan-variant-apply \"elevation\" spec nil nil)"
  (setq vrule (@layout:sheet-plan-variant-rule variant rule))
  (if (null vrule)
      (progn (princ "\n@layout:ai-sheet-plan-variant-apply: 未知排图变体") nil)
      (progn
        (setq r (@layout:--sp-rule rule))
        (setq r (@layout:--sp-put r "layout_prefix" (@layout:--sp-get vrule "variant_prefix" "A2-")))
        (setq r (@layout:--sp-put r "variant" (@layout:--sp-get vrule "variant" "PLAN")))
        (setq res (@layout:ai-sheet-plan-apply spec r opts))
        (if res
            (@layout:--sp-put res "variant" (@layout:--sp-get vrule "variant" "PLAN"))
            nil))))

(princ "\n[at-layout] 一键排图引擎 sheet-plan 已加载")
(princ)
