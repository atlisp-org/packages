;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-number/number-extra.lsp — 数字/中文/干支/凑数/随机
;; 复现贱人工具箱 6.6 的数字类命令：中文数字、干支编号、组合凑数、
;; 随机增减、文字批量转中文。
;; AI 入口统一 at-number:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:number2chinese) (require 'string:*))
(if (null string:hannumber2number) (require 'string:*))
(if (null string:to-list) (require 'string:*))
(if (null p:enamep) (require 'p:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:putdxf) (require 'entity:*))

(@:add-menus
 '(("编号工具1"
    ("中文数字" "(at-number:cn-convert)")
    ("干支纪年" "(at-number:ganzhi)")
    ("组合凑数" "(at-number:subset-sum)")
    ("随机增减" "(at-number:random-delta)")
    ("文字转中文" "(at-number:text-chinese)"))))

;; ============ 中文数字 ============

(defun at-number:cn-group (n / s i d zero res digits)
  "把 1~9999 转成中文小写（内部函数）。
   返回字符串。"
  "string"
  "(at-number:cn-group 105) => \"一百零五\""
  (setq digits "零一二三四五六七八九"
        s (itoa n))
  (while (< (strlen s) 4)
    (setq s (strcat "0" s)))
  (setq i 1
        res ""
        zero nil)
  (while (<= i 4)
    (setq d (- (ascii (substr s i 1)) 48))
    (if (= d 0)
        (if (/= res "") (setq zero t))
        (progn
          (if zero (setq res (strcat res "零")))
          (setq res (strcat res (substr digits (1+ d) 1)))
          (setq res (strcat res
                            (cond ((= i 1) "千")
                                  ((= i 2) "百")
                                  ((= i 3) "十")
                                  (t ""))))
          (setq zero nil)))
    (setq i (1+ i)))
  (if (and (> (strlen res) 1) (= "一十" (substr res 1 2)))
      (setq res (substr res 2)))
  res)

(defun at-number:cn-lower-n (n / neg groups restn res units i len g u isfirst need)
  "整数转中文小写，支持万亿和负数（内部函数）。
   返回字符串。"
  "string"
  "(at-number:cn-lower-n 10001) => \"一万零一\""
  (setq neg (< n 0)
        n (abs (fix n)))
  (if (= n 0)
      "零"
      (progn
        (setq groups nil
              restn n)
        (while (> restn 0)
          (setq groups (cons (rem restn 10000) groups)
                restn (fix (/ restn 10000))))
        (setq units (list "" "万" "亿" "万亿")
              len (length groups)
              i 0
              res ""
              isfirst t
              need nil)
        (while (< i len)
          (setq g (nth i groups)
                u (nth (- len 1 i) units))
          (cond
            ((= g 0)
             (if (/= res "") (setq need t)))
            (t
             (if (and (not isfirst) (or need (< g 1000)))
                 (setq res (strcat res "零")))
             (setq res (strcat res (at-number:cn-group g) u))
             (setq need nil
                   isfirst nil)))
          (setq i (1+ i)))
        (if neg (strcat "负" res) res))))

(defun at-number:cn-upper-n (n / s)
  "整数转中文大写（内部函数，基于小写逐字替换）。
   返回字符串。"
  "string"
  "(at-number:cn-upper-n 105) => \"壹佰零伍\""
  (setq s (at-number:cn-lower-n n))
  (foreach pair '(("一" . "壹") ("二" . "贰") ("三" . "叁") ("四" . "肆")
                  ("五" . "伍") ("六" . "陆") ("七" . "柒") ("八" . "捌")
                  ("九" . "玖") ("十" . "拾") ("百" . "佰") ("千" . "仟"))
    (setq s (string:subst-all (cdr pair) (car pair) s)))
  s)

(defun at-number:cn-to-number (str / r)
  "中文数字转数字，失败返回 nil。"
  "数字或 nil"
  "(at-number:cn-to-number \"一百零五\") => 105"
  (setq r (vl-catch-all-apply 'string:hannumber2number (list str)))
  (if (vl-catch-all-error-p r) nil r))

(defun at-number:name-list (ents / lst)
  "把 ename/ename 列表/选择集规范化为 ename 表（内部函数）。"
  "ename 表或 nil"
  "(at-number:name-list (ssget))"
  (setq lst (cond ((null ents) nil)
                  ((eq 'pickset (type ents)) (pickset:to-list ents))
                  ((p:enamep ents) (list ents))
                  ((listp ents) (vl-remove-if-not 'p:enamep ents))))
  lst)

(defun at-number:ai-chinese (val kind / k f)
  "数字与中文互转（AI 入口，无交互）。
   val: 数字、数字字符串或中文数字字符串；
   kind: lower(小写,默认)/upper(大写)/number(中文转数字)，
         AutoLISP 无形参缺省，不需要时传 nil。
   返回字符串（转数字时返回数字），失败返回 nil。"
  "string/number 或 nil"
  "(at-number:ai-chinese 105 \"upper\") => \"壹佰零伍\""
  (setq k (strcase (if (eq 'str (type kind)) kind "LOWER")))
  (cond
    ((null val) (princ "at-number:ai-chinese: 参数为空") nil)
    ((= k "NUMBER")
     (cond
       ((numberp val) val)
       ((and (eq 'str (type val)) (string:numberp val)) (atof val))
       (t (at-number:cn-to-number val))))
    ((numberp val)
     (if (= val (fix val))
         (if (= k "UPPER")
             (at-number:cn-upper-n (fix val))
             (at-number:cn-lower-n (fix val)))
         (progn (princ "at-number:ai-chinese: 只支持整数") nil)))
    ((and (eq 'str (type val)) (string:numberp val))
     (setq f (atof val))
     (if (= f (fix f))
         (if (= k "UPPER")
             (at-number:cn-upper-n (fix f))
             (at-number:cn-lower-n (fix f)))
         (progn (princ "at-number:ai-chinese: 只支持整数") nil)))
    (t (princ "at-number:ai-chinese: 无法识别的数字") nil)))

(defun at-number:cn-convert (/ val kind res)
  "中文数字：输入数字或中文数字，输出中文小写/大写或数字。
   返回 nil。"
  "nil"
  "(at-number:cn-convert)"
  (initget "Lower Upper Number")
  (setq kind (getkword "\n转换 [小写(L)/大写(U)/中文转数字(N)] <小写>: "))
  (if (null kind) (setq kind "Lower"))
  (setq val (getstring t "\n输入数字或中文数字: "))
  (setq res (at-number:ai-chinese val kind))
  (if res
      (princ (strcat "\n结果: " (if (eq 'str (type res)) res (rtos res 2 0))))
      (princ "\n转换失败。"))
  (princ))

;; ============ 干支纪年 ============

(defun at-number:mod (n m / r)
  "取非负余数（内部函数）。"
  "整数"
  "(at-number:mod -1 10) => 9"
  (setq r (rem n m))
  (if (< r 0) (+ r m) r))

(defun at-number:ai-ganzhi (year offset / y si bi)
  "年份转干支（AI 入口，无交互）。
   year: 年份整数；offset: 偏移（不需要时传 nil）。
   返回干支字符串，失败返回 nil。"
  "string 或 nil"
  "(at-number:ai-ganzhi 2024 nil) => \"甲辰\""
  (if (or (null year) (not (numberp year)))
      (progn (princ "at-number:ai-ganzhi: year 无效") nil)
      (progn
        (setq y (- (fix year) 4)
              y (+ y (if (numberp offset) (fix offset) 0))
              si (at-number:mod y 10)
              bi (at-number:mod y 12))
        (strcat (substr "甲乙丙丁戊己庚辛壬癸" (1+ si) 1)
                (substr "子丑寅卯辰巳午未申酉戌亥" (1+ bi) 1)))))

(defun at-number:ganzhi (/ year res)
  "干支纪年：输入年份，输出六十甲子干支。
   返回 nil。"
  "nil"
  "(at-number:ganzhi)"
  (setq year (getint "\n年份 <当前年>: "))
  (if (null year)
      (setq year (fix (atof (menucmd "M=$(edtime,$(getvar,date),YYYY)")))))
  (setq res (at-number:ai-ganzhi year nil))
  (if res
      (princ (strcat "\n" (itoa year) " 年: " res))
      (princ "\n计算失败。"))
  (princ))

;; ============ 组合凑数 ============

(defun at-number:num-list (str / lst res x)
  "把 \"1,2 3/4\" 解析为数字表（内部函数）。"
  "数字表"
  "(at-number:num-list \"1,2,3\") => (1.0 2.0 3.0)"
  (setq lst (string:to-list (vl-string-translate " /;" ",,," str) ","))
  (foreach x lst
    (if (string:numberp x)
        (setq res (cons (atof x) res))))
  (reverse res))

(defun at-number:subset-sum-1 (nums idx target tol acc / v r)
  "子集求和递归核心（内部函数）。"
  "数字表或 nil"
  "(at-number:subset-sum-1 '(1 2 3) 0 3 1e-6 nil)"
  (cond
    ((<= (abs target) tol) (reverse acc))
    ((>= idx (length nums)) nil)
    (t
     (setq v (nth idx nums))
     (setq r (at-number:subset-sum-1 nums (1+ idx) (- target v) tol (cons v acc)))
     (if r r (at-number:subset-sum-1 nums (1+ idx) target tol acc)))))

(defun at-number:ai-subset-sum (nums target tol / res)
  "组合凑数（AI 入口，无交互）。
   nums: 数字表；target: 目标和；tol: 容差（nil=1e-6）。
   返回凑出目标值的数字子集，失败返回 nil。"
  "数字表或 nil"
  "(at-number:ai-subset-sum '(1 2 3 4) 5 nil) => (1 4)"
  (cond
    ((or (null nums) (null target) (not (numberp target)))
     (princ "at-number:ai-subset-sum: 参数无效") nil)
    ((> (length nums) 24)
     (princ "at-number:ai-subset-sum: 数字过多（>24），请先精简") nil)
    (t
     (setq res (at-number:subset-sum-1 nums 0 target
                                       (if (numberp tol) tol 0.000001) nil))
     (if res res nil))))

(defun at-number:subset-sum (/ str target nums res)
  "组合凑数：输入一组数和目标值，找出相加等于目标的组合。
   返回 nil。"
  "nil"
  "(at-number:subset-sum)"
  (setq str (getstring t "\n输入一组数（逗号或空格分隔）: "))
  (setq target (getreal "\n目标值: "))
  (setq nums (at-number:num-list str))
  (setq res (at-number:ai-subset-sum nums target nil))
  (if res
      (progn
        (princ "\n组合: ")
        (foreach x res (princ (rtos x 2 4)) (princ " "))
        (princ (strcat "= " (rtos (apply '+ res) 2 4))))
      (princ "\n未找到组合。"))
  (princ))

;; ============ 随机增减 ============

(defun at-number:rand-init (/ d c)
  "计算随机初始种子（内部函数）。
   返回 1~2147483646 之间的整数。"
  "整数"
  "(at-number:rand-init)"
  (setq d (getvar "DATE"))
  (setq c (vl-catch-all-apply 'getvar (list "CPUTICKS")))
  (if (vl-catch-all-error-p c) (setq c 0))
  (setq c (if (numberp c) (fix (abs c)) 0))
  (setq d (fix (+ (* (- d (fix d)) 2147483000.0) (rem c 1000))))
  (if (< d 1) 1 d))

(defun at-number:rand (/ )
  "生成 0~1 之间的伪随机数（内部函数，Park-Miller LCG，每次调用递进）。
   不用 (getvar \"DATE\") 直接取数，避免同一秒内重复返回同一个值。
   返回实型。"
  "实型"
  "(at-number:rand) => 0.3712..."
  (if (not (numberp *at-number:seed*))
      (setq *at-number:seed* (at-number:rand-init)))
  (setq *at-number:seed*
        (fix (rem (* 16807.0 *at-number:seed*) 2147483647.0)))
  (if (< *at-number:seed* 1) (setq *at-number:seed* 1))
  (/ *at-number:seed* 2147483647.0))

(defun at-number:round (x)
  "四舍五入取整（内部函数，负数向绝对值大的一侧进位）。
   返回整数。"
  "整数"
  "(at-number:round 2.5) => 3"
  (if (>= x 0) (fix (+ x 0.5)) (fix (- x 0.5))))

(defun at-number:rand-delta (base delta / v)
  "生成 base±delta 范围内的随机数（内部函数）。"
  "数字"
  "(at-number:rand-delta 10 2)"
  (setq v (+ (- base delta) (* (at-number:rand) delta 2.0)))
  v)

(defun at-number:ai-random-delta (base delta count integer / res i v)
  "生成随机增减序列（AI 入口，无交互）。
   base: 基准值；delta: 最大偏差；count: 个数；integer: 非 nil 时取整。
   返回数字表，失败返回 nil。"
  "数字表或 nil"
  "(at-number:ai-random-delta 100 5 3 t)"
  (if (or (null base) (null delta) (null count)
          (not (numberp base)) (not (numberp delta)) (not (numberp count)))
      (progn (princ "at-number:ai-random-delta: 参数无效") nil)
      (progn
        (setq i 0
              res nil)
        (while (< i (fix count))
          (setq v (at-number:rand-delta base delta))
          (if integer
              (setq v (at-number:round v)))
          (setq res (cons v res)
                i (1+ i)))
        (reverse res))))

(defun at-number:ai-randomize-text (ents base delta integer / res en d content v new)
  "把选中文字里的数字改为随机增减后的值（AI 入口，无交互）。
   ents: 文字 ename 列表；base: 基准值（nil=用原值）；
   delta: 最大偏差；integer: 非 nil 时取整。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(at-number:ai-randomize-text ents nil 5 t)"
  (if (or (null ents) (null delta))
      (progn (princ "at-number:ai-randomize-text: 参数无效") nil)
      (progn
        (setq ents (at-number:name-list ents))
        (command "_.UNDO" "Begin")
        (setq res nil)
        (foreach en ents
          (setq d (entget en))
          (if (and d (member (cdr (assoc 0 d)) (list "TEXT" "ATTRIB")))
              (progn
                (setq content (cdr (assoc 1 d)))
                (if (string:numberp content)
                    (progn
                      (setq v (at-number:rand-delta
                               (if (numberp base) base (atof content)) delta))
                      (if integer
                          (setq v (at-number:round v)))
                      (setq new (if integer (itoa v) (rtos v 2 2)))
                      (entity:putdxf en 1 new)
                      (setq res (cons en res)))))))
        (command "_.UNDO" "End")
        (princ (strcat "\n已随机修改 " (itoa (length res)) " 个文字"))
        (if res (reverse res) nil))))

(defun at-number:random-delta (/ ss base delta integer)
  "随机增减：选择数字文字，按基准值±偏差随机改写。
   返回 nil。"
  "nil"
  "(at-number:random-delta)"
  (if (setq ss (ssget '((0 . "TEXT,ATTRIB"))))
      (progn
        (setq base (getreal "\n基准值 (回车用原值): "))
        (setq delta (getreal "\n最大偏差 <1>: "))
        (if (null delta) (setq delta 1.0))
        (initget "Integer Decimal")
        (setq integer (not (= "Decimal"
                              (getkword "\n保留小数? [整数(I)/小数(D)] <整数>: "))))
        (at-number:ai-randomize-text
         (pickset:to-list ss)
         (if base base nil) delta integer))
      (princ "\n未选择数字文字，命令取消。"))
  (princ))

;; ============ 文字批量转中文 ============

(defun at-number:ai-text-chinese (ents kind / res en d content new)
  "把选中文字里的数字转成中文（AI 入口，无交互）。
   ents: 文字 ename 列表；kind: lower/upper。
   返回修改过的 ename 列表，失败返回 nil。"
  "list 或 nil"
  "(at-number:ai-text-chinese ents \"upper\")"
  (if (null ents)
      (progn (princ "at-number:ai-text-chinese: ents 为空") nil)
      (progn
        (setq ents (at-number:name-list ents))
        (command "_.UNDO" "Begin")
        (setq res nil)
        (foreach en ents
          (setq d (entget en))
          (if (and d (member (cdr (assoc 0 d)) (list "TEXT" "ATTRIB")))
              (progn
                (setq content (cdr (assoc 1 d)))
                (if (and (string:numberp content) (string:intp content))
                    (progn
                      (setq new (at-number:ai-chinese content kind))
                      (if new
                          (progn
                            (entity:putdxf en 1 new)
                            (setq res (cons en res)))))))))
        (command "_.UNDO" "End")
        (princ (strcat "\n已转换 " (itoa (length res)) " 个文字"))
        (if res (reverse res) nil))))

(defun at-number:text-chinese (/ ss kind)
  "文字转中文：选择数字文字，把数字改写为中文小写或大写。
   返回 nil。"
  "nil"
  "(at-number:text-chinese)"
  (if (setq ss (ssget '((0 . "TEXT,ATTRIB"))))
      (progn
        (initget "Lower Upper")
        (setq kind (getkword "\n[小写(L)/大写(U)] <大写>: "))
        (if (null kind) (setq kind "Upper"))
        (at-number:ai-text-chinese (pickset:to-list ss) kind))
      (princ "\n未选择数字文字，命令取消。"))
  (princ))

(princ)

;; ============ 沿线编号 / 顶点编号（补充） ============

(defun at-number:pad-num (n digits / s)
  "整数补零到指定位数。"
  "字符串"
  "(at-number:pad-num 7 3) => \"007\""
  (setq s (itoa (fix n)))
  (while (< (strlen s) digits)
    (setq s (strcat "0" s)))
  s)

(defun at-number:ai-number-along-line (line start step digits prefix layer
                                       / len dst p ang res e txt)
  "沿线编号：沿曲线按 step 放置连续编号文字。
   line: 曲线 ename；start: 起始编号；step: 间距；digits: 补零位数（nil=不补）；
   prefix: 前缀；layer: 图层。返回文字表。"
  "ename 列表或 nil"
  "(at-number:ai-number-along-line (car (entsel)) 1 100 0 \"K\" nil)"
  (setq len (vl-catch-all-apply
             'vlax-curve-getDistAtParam
             (list line (vl-catch-all-apply 'vlax-curve-getEndParam (list line)))))
  (if (or (null len) (vl-catch-all-error-p len) (null step) (<= step 0))
      (progn (princ "at-number:ai-number-along-line: 参数无效") nil)
      (progn
        (setq start (if (numberp start) (fix start) 1)
              dst 0.0
              res nil)
        (while (<= dst len)
          (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist (list line dst)))
          (if (listp p)
              (progn
                (setq ang (vl-catch-all-apply 'vlax-curve-getFirstDeriv
                                              (list line (vl-catch-all-apply
                                                          'vlax-curve-getParamAtDist
                                                          (list line dst)))))
                (setq ang (if (and ang (not (vl-catch-all-error-p ang)))
                              (angle '(0.0 0.0 0.0) ang) 0.0))
                (setq txt (strcat (if (eq 'str (type prefix)) prefix "")
                                  (if (and (numberp digits) (> digits 0))
                                      (at-number:pad-num start digits)
                                      (itoa start))))
                (setq e (entity:make-text txt
                                          (polar p (+ ang (/ pi 2.0)) 150.0)
                                          2.5 ang 0.8 0.0 "LB"))
                (if e
                    (progn
                      (if layer (entity:putdxf e 8 layer))
                      (setq res (cons e res))))
                (setq start (1+ start))))
          (setq dst (+ dst step)))
        (if res (reverse res) nil))))

(defun at-number:pl-pts (ent / d res)
  "取多段线/直线顶点表。"
  "点表或 nil"
  "(at-number:pl-pts (car (entsel)))"
  (setq d (entget ent))
  (if (null d)
      nil
      (if (= "LINE" (cdr (assoc 0 d)))
          (list (cdr (assoc 10 d)) (cdr (assoc 11 d)))
          (progn
            (foreach x d
              (if (= 10 (car x)) (setq res (cons (cdr x) res))))
            (reverse res)))))

(defun at-number:ai-number-vertices (pl start step digits prefix layer
                                     / pts i res e txt)
  "顶点编号：在多段线每个顶点写连续编号。返回文字表。"
  "ename 列表或 nil"
  "(at-number:ai-number-vertices (car (entsel)) 1 1 0 \"N\" nil)"
  (setq pts (at-number:pl-pts pl))
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "at-number:ai-number-vertices: 需要多段线") nil)
      (progn
        (setq start (if (numberp start) (fix start) 1)
              i 0 res nil)
        (foreach p pts
          (setq txt (strcat (if (eq 'str (type prefix)) prefix "")
                            (if (and (numberp digits) (> digits 0))
                                (at-number:pad-num (+ start i) digits)
                                (itoa (+ start i)))))
          (setq e (entity:make-text txt (list (+ (car p) 5.0) (+ (cadr p) 5.0) 0.0)
                                    2.5 0.0 0.8 0.0 "LB"))
          (if e
              (progn
                (if layer (entity:putdxf e 8 layer))
                (setq res (cons e res))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(@:add-menus
 '(("编号工具2"
    ("沿线编号" "(at-number:number-along-line)")
    ("顶点编号" "(at-number:number-vertices)"))))

(defun at-number:number-along-line (/ e s st dg pfx)
  (if (setq e (car (entsel "\n编号基线: ")))
      (progn
        (setq s (getint "\n起始编号 <1>: "))
        (setq st (getdist "\n间距 <100>: "))
        (setq dg (getint "\n补零位数 <0>: "))
        (setq pfx (getstring t "\n前缀: "))
        (at-number:ai-number-along-line e (if s s 1) (if st st 100.0)
                                        (if dg dg 0) (if (= pfx "") nil pfx) nil)))
  (princ))

(defun at-number:number-vertices (/ e s dg pfx)
  (if (setq e (car (entsel "\n多段线: ")))
      (progn
        (setq s (getint "\n起始编号 <1>: "))
        (setq dg (getint "\n补零位数 <0>: "))
        (setq pfx (getstring t "\n前缀: "))
        (at-number:ai-number-vertices e (if s s 1) 1 (if dg dg 0)
                                      (if (= pfx "") nil pfx) nil)))
  (princ))
