;;; ============================================================
;;; at-number/num-start.lsp — 编号起始串（复现 SLdesign `ss-numstr+`）
;;; 起始串支持 1 / 001 / a / A / 一 / 壹（及任意前缀+数字）
;;; AI 入口：at-number:token-format / ai-number-seq
;;; 命令：C:SS-NUMSTR
;;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menu "编号工具" "编号(起始串)" "(at-number:number-seq)")

;;; ---------------------------------------------------------------
;;; 起始串格式化
;;; ---------------------------------------------------------------

(defun at-number:digits-p (str / i ch ok)
  "内部：字符串是否全为数字。"
  "T 或 nil"
  "(at-number:digits-p \"001\")"
  (setq ok t i 1)
  (while (and ok (<= i (strlen str)))
    (setq ch (substr str i 1))
    (if (null (vl-string-search ch "0123456789")) (setq ok nil))
    (setq i (1+ i)))
  (and ok (> (strlen str) 0)))

(defun at-number:pad0 (str width / s)
  "内部：左侧补 0 到指定宽度。"
  "字符串"
  "(at-number:pad0 \"5\" 3) => \"005\""
  (setq s str)
  (while (< (strlen s) width) (setq s (strcat "0" s)))
  s)

(defun at-number:letters (n upper / s k base)
  "内部：数字转字母序号（1->a/A，26->z/Z，27->aa/AA）。"
  "字符串"
  "(at-number:letters 27 nil) => \"aa\""
  (setq s "" base (if upper 65 97))
  (while (> n 0)
    (setq k (rem (1- n) 26)
          s (strcat (chr (+ base k)) s)
          n (fix (/ (1- n) 26))))
  (if (= s "") (chr base) s))

(setq at-number:*cn-digits* "零一二三四五六七八九"
      at-number:*cn-unit* "十百千")

(defun at-number:cn-lower (n / str len i d res pos)
  "内部：整数转中文小写序号（1~9999），如 15->十五、105->一百零五。"
  "字符串"
  "(at-number:cn-lower 15) => \"十五\""
  (if (< n 1)
      (itoa n)
      (progn
        (setq str (itoa (fix n))
              len (strlen str)
              i 1
              res "")
        (while (<= i len)
          (setq d (- (ascii (substr str i 1)) 48)
                pos (- len i))
          (cond
            ((= d 0)
             (if (and (< i len) (> (strlen res) 0)
                      (/= "零" (substr res (strlen res) 1)))
                 (setq res (strcat res "零"))))
            (t
             (setq res (strcat res (substr at-number:*cn-digits* (1+ d) 1)))
             (setq res (strcat res
                               (cond ((= pos 3) "千")
                                     ((= pos 2) "百")
                                     ((= pos 1) "十")
                                     (t ""))))))
          (setq i (1+ i)))
        (while (and (> (strlen res) 0) (= "零" (substr res (strlen res) 1)))
          (setq res (substr res 1 (1- (strlen res)))))
        (if (and (> (strlen res) 1) (= "一十" (substr res 1 2)))
            (setq res (substr res 2)))
        (if (= res "") "零" res))))

(defun at-number:token-format (token n / tk)
  "AI 入口：按起始串样式格式化第 n 个编号，返回字符串。
  token: 起始串样式，支持
         \"1\"      阿拉伯数字（1,2,3…）
         \"001\"    补零数字（001,002…，按 token 长度补零）
         \"a\" / \"A\"  字母（a,b…z,aa；A 为大写）
         \"一\"     中文小写（一,二…十五…）
         \"壹\"     中文大写（壹,贰…，依赖 lib string:number2chinese）
         其它      当作前缀 + 数字（如 \"M-\" -> M-1）
  n: 序号（从 1 开始）。
  示例: (at-number:token-format \"001\" 5) => \"005\"
        (at-number:token-format \"一\" 15) => \"十五\""
  "字符串"
  "(at-number:token-format \"A\" 3) => \"C\""
  (setq tk (if (eq 'str (type token)) token "1")
        n (if (numberp n) (fix n) 1))
  (cond
    ((= tk "") (itoa n))
    ((at-number:digits-p tk)
     (if (> (strlen tk) 1)
         (at-number:pad0 (itoa n) (strlen tk))
         (itoa n)))
    ((= tk "a") (at-number:letters n nil))
    ((= tk "A") (at-number:letters n t))
    ((= tk "一") (at-number:cn-lower n))
    ((= tk "壹")
     (if (null string:number2chinese) (require 'string:*))
     (if (null string:number2chinese)
         (at-number:cn-lower n)
         (vl-catch-all-apply 'string:number2chinese (list n))))
    (t (strcat tk (itoa n)))))

;;; ---------------------------------------------------------------
;;; 批量编号
;;; ---------------------------------------------------------------

(defun at-number:ai-number-seq (ents token step order pos prefix suffix
                                / lst i res en num lbl lay)
  "AI 入口：按起始串样式给对象批量编号，返回编号文字列表。
  ents: 对象（点/文字/块）或选择集；
  token: 起始串样式（见 at-number:token-format），缺省 \"1\"；
  step: 步长（缺省 1）；order: \"x\"/\"y\"/\"snake\"（缺省 \"x\"）；
  pos: 文字偏移（相对对象插入点，缺省向右）；prefix/suffix: 前后缀（可 nil）。
  示例: (at-number:ai-number-seq (ssget) \"001\" 1 \"x\" nil \"A-\" \"\")"
  "ename 列表或 nil"
  "(at-number:ai-number-seq (ssget) \"一\" 1 \"x\" nil nil nil)"
  (setq lst (cond ((null ents) nil)
                  ((eq 'pickset (type ents)) (pickset:to-list ents))
                  ((p:enamep ents) (list ents))
                  ((listp ents) (vl-remove-if-not 'p:enamep ents))))
  (cond
    ((null lst) (princ "at-number: 编号 - 未选择对象") nil)
    (t
     (setq step (if (and (numberp step) (/= step 0)) (fix step) 1)
           order (strcase (if (eq 'str (type order)) order "X"))
           prefix (if (eq 'str (type prefix)) prefix "")
           suffix (if (eq 'str (type suffix)) suffix "")
           pos (if (and pos (listp pos) (= 3 (length pos)))
                   pos
                   (at-number:default-offset)))
     (setq lst (cond ((= order "Y") (at-number:sort-by-y lst))
                     ((= order "SNAKE") (at-number:sort-by-snake lst))
                     (t (at-number:sort-by-x lst))))
     (setq lay (at-number:cfg '@number:layer "编号"))
     (if (null (tblsearch "layer" lay)) (layer:make lay 1 nil nil))
     (setq i 0
           res nil)
     (command "_.UNDO" "Begin")
     (foreach e lst
       (setq num (+ 1 (* i step)))
       (setq lbl (at-number:token-format token num))
       (setq en (entity:make-text
                 (strcat prefix lbl suffix)
                 (mapcar '+ (at-number:insertion-point e) pos)
                 (@::scale (at-number:cfg '@number:fontsize 3.5))
                 0 0.72 0 "LM"))
       (if en
           (progn
             (entity:putdxf en 8 lay)
             (setq res (cons en res))))
       (setq i (1+ i)))
     (command "_.UNDO" "End")
     (reverse res))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-number:number-seq (/ ents token step order)
  "交互入口：选对象 -> 起始串（1/001/a/A/一/壹）-> 步长 -> 排序方式，批量编号。"
  "ename 列表或 nil"
  "(at-number:number-seq)"
  (if (setq ents (ssget '((0 . "POINT,TEXT,MTEXT,INSERT,CIRCLE"))))
      (progn
        (setq token (getstring t "\n起始串 [1/001/a/A/一/壹] <1>: "))
        (if (= token "") (setq token "1"))
        (setq step (getint "\n步长 <1>: "))
        (setq order (getstring "\n排序 [X(左右)/Y(上下)/S(蛇形)] <X>: "))
        (at-number:ai-number-seq ents token (if step step 1)
                                 (if (= order "") "x" order)
                                 nil nil nil))))

(defun c:ss-numstr () "命令入口：按起始串批量编号。" (at-number:number-seq) (princ))

(princ)
