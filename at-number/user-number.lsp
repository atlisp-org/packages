;;; ============================================================
;;; at-number/user-number.lsp — 多人绘图编号（字母起始 + 属性块）
;;; 配置：@number:user-prefix / @number:user-start-char /
;;;       @number:user-step / @number:user-id
;;; AI 入口：
;;;   at-number:ai-user-sequence (n prefix start-char step)
;;;   at-number:ai-number-user-attribs (ents tag n prefix start-char step)
;;; 说明：编号支持 A,B,...,Z,AA,AB... 字母序列，也支持字母+数字(如 A1,A2)
;;;       或纯数字(如 001,002)；只修改块上已有属性，不新增属性。
;;; ============================================================
(vl-load-com)
(if (null block:get-attributes) (require 'block:*))
(if (null block:set-attributes) (require 'block:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))

(@:define-config '@number:user-prefix ""
                 "多人绘图编号前缀（缺省空）。")
(@:define-config '@number:user-start-char "A"
                 "多人绘图编号起始字母（A-Z；超过 Z 进位 AA、AB…；也可字母+数字如 A1 或纯数字 001）。")
(@:define-config '@number:user-step 1
                 "多人绘图编号步长（正整数，缺省 1）。")
(@:define-config '@number:user-id ""
                 "当前绘图用户标识（可选，仅作配置标记/记录，不自动拼入编号）。")

(defun at-number:user-cfg (key default / v)
  "内部：安全读取编号配置；缺失或读取失败返回 default。"
  "配置值或默认值"
  "(at-number:user-cfg '@number:user-prefix \"\")"
  (setq v (vl-catch-all-apply '@::get-config (list key)))
  (if (or (vl-catch-all-error-p v) (null v)) default v))

(defun at-number:user-trim (s)
  "内部：去掉字符串首尾空白；非字符串返回空串。"
  "字符串"
  "(at-number:user-trim \"  A \") => \"A\""
  (if (stringp s) (vl-string-trim " \t\r\n" s) ""))

(defun at-number:user-digit-char-p (ch)
  "内部：单个字符是否为 0-9 数字字符。"
  "T 或 nil"
  "(at-number:user-digit-char-p \"5\") => T"
  (if (and (stringp ch) (= (strlen ch) 1)
           (vl-string-search ch "0123456789"))
      T
    nil))

(defun at-number:user-alpha-p (s / i n ok ch code)
  "内部：字符串是否全为英文字母（非空）。"
  "T 或 nil"
  "(at-number:user-alpha-p \"AB\") => T"
  (setq i 1 n (strlen s) ok (if (and (stringp s) (> n 0)) T nil))
  (while (and ok (<= i n))
    (setq ch (substr s i 1)
          code (ascii ch))
    (if (not (or (and (>= code 65) (<= code 90))
                 (and (>= code 97) (<= code 122))))
        (setq ok nil))
    (setq i (1+ i)))
  (if ok T nil))

(defun at-number:user-digits-p (s / i n ok)
  "内部：字符串是否全为数字（非空）。"
  "T 或 nil"
  "(at-number:user-digits-p \"001\") => T"
  (setq i 1 n (strlen s) ok (if (and (stringp s) (> n 0)) T nil))
  (while (and ok (<= i n))
    (if (null (at-number:user-digit-char-p (substr s i 1)))
        (setq ok nil))
    (setq i (1+ i)))
  (if ok T nil))

(defun at-number:user-col-num (s / i n total code uc)
  "内部：字母序列转序号（A->1, Z->26, AA->27），大小写不敏感；非字母返回 0。"
  "整数"
  "(at-number:user-col-num \"AA\") => 27"
  (if (null (at-number:user-alpha-p s))
      0
    (progn
      (setq i 1 n (strlen s) total 0)
      (while (<= i n)
        (setq uc (strcase (substr s i 1))
              code (ascii uc)
              total (+ (* total 26) (- code 64)))
        (setq i (1+ i)))
      total)))

(defun at-number:user-col-str (n upper / s k base nn)
  "内部：序号转字母序列（1->A/a, 26->Z/z, 27->AA/aa）。"
  "字符串"
  "(at-number:user-col-str 27 T) => \"AA\""
  (setq nn (if (and (numberp n) (> n 0)) (fix n) 1)
        s ""
        base (if upper 65 97))
  (while (> nn 0)
    (setq k (rem (1- nn) 26)
          s (strcat (chr (+ base k)) s)
          nn (fix (/ (1- nn) 26))))
  s)

(defun at-number:user-pad (n width / s)
  "内部：整数左侧补零到指定宽度。"
  "字符串"
  "(at-number:user-pad 7 3) => \"007\""
  (setq s (itoa (fix (abs n))))
  (while (< (strlen s) width)
    (setq s (strcat "0" s)))
  (if (< n 0) (strcat "-" s) s))

(defun at-number:user-split (s / i n pos ch alpha digits)
  "内部：拆分起始串为 (字母部分 数字部分)（数字部分可为 nil）。
   支持 \"A\" -> (\"A\" nil)、\"A1\" -> (\"A\" \"1\")、\"001\" -> (\"\" \"001\")。"
  "两元素表 (字母串或 \"\" 数字串或 nil)"
  "(at-number:user-split \"A1\") => (\"A\" \"1\")"
  (setq s (at-number:user-trim s)
        n (strlen s)
        i 1
        pos nil)
  (while (and (<= i n) (null pos))
    (setq ch (substr s i 1))
    (if (at-number:user-digit-char-p ch) (setq pos i))
    (setq i (1+ i)))
  (cond
    ((= n 0) (list "" nil))
    ((null pos)
     (if (at-number:user-alpha-p s) (list s nil) (list "" nil)))
    (t
     (setq alpha (substr s 1 (1- pos))
           digits (substr s pos))
     (if (and (or (= alpha "") (at-number:user-alpha-p alpha))
              (at-number:user-digits-p digits))
         (list alpha digits)
       (list "" nil)))))

(defun at-number:user-token (k start-char prefix step
                             / parts alpha digits upper base idx
                               num width)
  "内部：按起始串和第 k 个序号（从 0 开始）生成编号字符串。
   start-char: 起始串（纯字母/字母+数字/纯数字）；prefix: 前缀；
   step: 步长（正整数）。"
  "字符串"
  "(at-number:user-token 0 \"A\" \"U-\" 1) => \"U-A\""
  (setq parts (at-number:user-split start-char)
        alpha (car parts)
        digits (cadr parts)
        k (if (numberp k) (fix k) 0)
        step (if (and (numberp step) (> step 0)) (fix step) 1)
        prefix (if (stringp prefix) prefix ""))
  (cond
    ((and (/= alpha "") (null digits))
     ;; 纯字母序列：A,B,...Z,AA,AB...
     (setq upper (equal alpha (strcase alpha))
           base (at-number:user-col-num alpha)
           idx (+ base (* k step)))
     (strcat prefix (at-number:user-col-str idx upper)))
    ((and (/= alpha "") digits)
     ;; 字母固定 + 数字递增（保持数字位数补零）
     (setq num (+ (atoi digits) (* k step))
           width (strlen digits))
     (strcat prefix alpha (at-number:user-pad num width)))
    ((and (= alpha "") digits)
     ;; 纯数字（保持原位数补零）
     (setq num (+ (atoi digits) (* k step))
           width (strlen digits))
     (strcat prefix (at-number:user-pad num width)))
    (t
     ;; 无效起始串按 A 起始字母处理
     (setq base (at-number:user-col-num "A")
           idx (+ base (* k step)))
     (strcat prefix (at-number:user-col-str idx T)))))

(defun at-number:user-config ()
  "读取多人绘图编号配置，返回字符串键 alist。
  返回: ((\"prefix\" . 前缀) (\"start-char\" . 起始串)
         (\"step\" . 步长) (\"id\" . 用户标识))。
  示例: (at-number:user-config)"
  "alist"
  "(at-number:user-config)"
  (list (cons "prefix" (at-number:user-cfg '@number:user-prefix ""))
        (cons "start-char" (at-number:user-cfg '@number:user-start-char "A"))
        (cons "step" (at-number:user-cfg '@number:user-step 1))
        (cons "id" (at-number:user-cfg '@number:user-id ""))))

(defun at-number:ai-user-sequence (n prefix start-char step
                                   / cnt p sc stk i res)
  "AI 调用入口：生成 n 个多人绘图编号字符串，无交互。
  n: 生成个数（正整数，必需）；
  prefix: 前缀字符串，nil 用配置 @number:user-prefix（默认空）；
  start-char: 起始串，nil/空用配置 @number:user-start-char（默认 \"A\"）；
              支持纯字母 A→B→…→Z→AA→AB…、字母+数字（A1→A2…）、纯数字（001→002…）；
  step: 步长（正整数），nil 用配置 @number:user-step（默认 1）。
  返回: 编号字符串列表；参数无效返回 nil 并 princ。
  示例: (at-number:ai-user-sequence 5 nil nil nil) => (\"A\" \"B\" \"C\" \"D\" \"E\")
        (at-number:ai-user-sequence 3 \"U-\" \"A\" 2) => (\"U-A\" \"U-C\" \"U-E\")
        (at-number:ai-user-sequence 3 \"\" \"A1\" 1) => (\"A1\" \"A2\" \"A3\")"
  "字符串列表或 nil"
  "(at-number:ai-user-sequence 3 \"\" \"A\" 1) => (\"A\" \"B\" \"C\")"
  (setq cnt (if (and (numberp n) (> n 0)) (fix n) 0))
  (if (<= cnt 0)
      (progn (princ "\nat-number:ai-user-sequence: 数量 n 需为正整数") nil)
    (progn
      (setq p (if (stringp prefix)
                  prefix
                (at-number:user-cfg '@number:user-prefix ""))
            sc (if (and (stringp start-char)
                        (/= (at-number:user-trim start-char) ""))
                   (at-number:user-trim start-char)
                 (at-number:user-cfg '@number:user-start-char "A"))
            stk (if (and (numberp step) (> step 0))
                    (fix step)
                  (at-number:user-cfg '@number:user-step 1)))
      (if (not (stringp p)) (setq p ""))
      (if (or (not (stringp sc)) (= (at-number:user-trim sc) ""))
          (setq sc "A"))
      (if (or (not (numberp stk)) (<= stk 0)) (setq stk 1))
      (setq i 0
            res nil)
      (while (< i cnt)
        (setq res (cons (at-number:user-token i sc p stk) res)
              i (1+ i)))
      (if res (reverse res) nil))))

(defun at-number:user-ename-list (ents / out i n e)
  "内部：选择集 / ename / ename 表规范化为 ename 表。"
  "ename 表或 nil"
  "(at-number:user-ename-list (ssget))"
  (cond
    ((null ents) nil)
    ((= 'pickset (type ents))
     (setq i 0 n (sslength ents) out nil)
     (while (< i n)
       (setq out (cons (ssname ents i) out)
             i (1+ i)))
     (if out (reverse out) nil))
    ((= 'ENAME (type ents)) (list ents))
    ((listp ents)
     (setq out nil)
     (foreach x ents
       (if (= 'ENAME (type x)) (setq out (cons x out))))
     (if out (reverse out) nil))
    (t nil)))

(defun at-number:ai-number-user-attribs (ents tag n prefix start-char step
                                         / lst tg p sc stk maxn cnt res
                                           e ed attrs pair actual label r)
  "AI 调用入口：按顺序给一组属性块写入多人绘图编号，无交互。
  ents: 属性块集合（选择集 / ename / ename 表），按给定顺序处理；
  tag: 属性标签名（大小写不敏感）；
  n: 最多写入个数（nil=处理全部块；只修改带有该属性的块）；
  prefix / start-char / step: 同 at-number:ai-user-sequence，
        nil 用配置 @number:user-prefix / @number:user-start-char / @number:user-step。
  说明: 只修改块上已存在的属性，不新增属性；缺少该属性的块跳过且不占号；
        整体置于 UNDO Begin/End 中。不同用户可传入不同 prefix/start-char，
        例如用户 A 用 prefix \"A-\"/start-char \"A\"，用户 B 用 \"B-\"/\"A\"。
  返回: 成功修改的块 ename 表（长度即修改数）；无修改返回 nil。
  示例: (at-number:ai-number-user-attribs (ssget '((0 . \"INSERT\"))) \"NO\" nil \"U-\" \"A\" 1)
        (at-number:ai-number-user-attribs blks \"编号\" 10 \"\" \"B\" 1)"
  "ename 表或 nil"
  "(at-number:ai-number-user-attribs (ssget '((0 . \"INSERT\"))) \"NO\" nil nil nil nil)"
  (setq lst (at-number:user-ename-list ents)
        tg (if (stringp tag) (at-number:user-trim tag) ""))
  (cond
    ((null lst)
     (princ "\nat-number:ai-number-user-attribs: 未提供属性块") nil)
    ((= tg "")
     (princ "\nat-number:ai-number-user-attribs: 缺少属性标签 tag") nil)
    (t
     (setq p (if (stringp prefix)
                 prefix
               (at-number:user-cfg '@number:user-prefix ""))
           sc (if (and (stringp start-char)
                       (/= (at-number:user-trim start-char) ""))
                  (at-number:user-trim start-char)
                (at-number:user-cfg '@number:user-start-char "A"))
           stk (if (and (numberp step) (> step 0))
                   (fix step)
                 (at-number:user-cfg '@number:user-step 1)))
     (if (not (stringp p)) (setq p ""))
     (if (or (not (stringp sc)) (= (at-number:user-trim sc) ""))
         (setq sc "A"))
     (if (or (not (numberp stk)) (<= stk 0)) (setq stk 1))
     (setq maxn (if (and (numberp n) (> n 0)) (fix n) nil)
           cnt 0
           res nil)
     (if (null block:get-attributes)
         (vl-catch-all-apply 'require (list 'block:*)))
     (if (null block:get-attributes)
         (progn
           (princ "\nat-number:ai-number-user-attribs: 缺少 block 属性函数")
           nil)
       (progn
         (command "_.UNDO" "Begin")
         (foreach x lst
           (if (or (null maxn) (< cnt maxn))
               (progn
                 (setq e x
                       ed (entget e)
                       attrs nil)
                 (if (and ed (= "INSERT" (cdr (assoc 0 ed))))
                     (setq attrs (vl-catch-all-apply
                                  'block:get-attributes (list e))))
                 (if (and attrs (listp attrs)
                          (not (vl-catch-all-error-p attrs)))
                     (progn
                       (setq actual nil)
                       (foreach pair attrs
                         (if (and (null actual)
                                  (consp pair) (stringp (car pair))
                                  (= (strcase (car pair)) (strcase tg)))
                             (setq actual (car pair))))
                       (if actual
                           (progn
                             (setq label (at-number:user-token
                                          cnt sc p stk))
                             (setq r (vl-catch-all-apply
                                      'block:set-attributes
                                      (list e (list (cons actual label)))))
                             (if (not (vl-catch-all-error-p r))
                                 (progn
                                   (setq res (cons e res)
                                         cnt (1+ cnt)))))))))))
         (command "_.UNDO" "End")
         (setq res (if res (reverse res) nil))
         (princ (strcat "\nat-number: 多人编号已写入 "
                        (itoa cnt) " 个属性块。"))
         res)))))

(princ)
