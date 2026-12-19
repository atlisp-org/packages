;;; ============================================================
;;; at-wire/wire.lsp — 线束图纸识别、属性校验、网络建图与路径
;;; 设计参考：线束图纸常用块名/属性约定（只借鉴设计，独立实现）
;;; 块名标准：分支点、短路点、节点长度/节点长度*、连接器、虚拟连接器、
;;;           护套、电线*、附件*、管、定位点*、物料、图框
;;; 属性别名：E1/端点1/起点、E2/端点2/终点、L/长度、位置/位置号、
;;;           线号/线号1/线号2、线径、颜色、选项、编码、供应商、端子、
;;;           防水栓、孔位/孔数 等
;;; 入口：at-wire:ai-validate / at-wire:ai-path（AI，无交互）
;;;       at-wire:check / at-wire:path（交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@wire:block-rules ""
                 "线束块名规则覆盖：每行 \"类型=模式1,模式2\"；空=用内置默认规则")
(@:define-config '@wire:required-rules ""
                 "必填属性规则覆盖：每行 \"类型=字段1,字段2\"（分号或换行分隔）；空=用内置默认规则")

(@:add-menus
 '(("线束工具"
    ("校验线束属性" "(at-wire:check)")
    ("查最短路径" "(at-wire:path)")
    ("长度汇总" "(at-wire:length-summary-show)")
    ("物料分组" "(at-wire:bom)")
    ("生成物料表" "(at-wire:bom-show)")
    ("生成矩形护套" "(at-wire:housing)")
    ("BOM 规则统计" "(at-wire:bom-rules-show)")
    ("计算电线长度" "(at-wire:wire-lengths-show)")
    ("匹配补全适配属性" "(at-wire:adapter-autofill-show)")
    ("线号分析" "(at-wire:wire-number-show)")
    ("短路点分析" "(at-wire:short-point-show)"))))

;;; ---------------------------------------------------------------
;;; 基础字符串 / 数字工具
;;; ---------------------------------------------------------------

(defun at-wire:trim (s)
  "内部：去掉字符串首尾空白；非字符串返回空串。"
  "字符串"
  "(at-wire:trim \"  A \") => \"A\""
  (if (stringp s) (vl-string-trim " \t\r\n" s) ""))

(defun at-wire:norm-token (s)
  "内部：端点/位置等标识归一化（去空白 + 转大写）。"
  "字符串（大写）"
  "(at-wire:norm-token \" a1 \") => \"A1\""
  (strcase (at-wire:trim s)))

(defun at-wire:member-ci (item lst / hit)
  "内部：大小写不敏感判断字符串 item 是否在 lst 中。"
  "T 或 nil"
  "(at-wire:member-ci \"abc\" '(\"ABC\")) => T"
  (setq hit nil)
  (foreach x lst
    (if (and (null hit) (stringp x) (stringp item)
             (= (strcase x) (strcase item)))
        (setq hit T)))
  (if hit T nil))

(defun at-wire:str-split (str sep / pos out rest)
  "内部：按分隔符 sep 拆分字符串，返回子串列表。"
  "字符串列表或 nil"
  "(at-wire:str-split \"a,b\" \",\") => (\"a\" \"b\")"
  (if (or (null str) (not (stringp str)) (= str ""))
      nil
    (progn
      (setq out nil rest str)
      (while (and rest (setq pos (vl-string-search sep rest)))
        (setq out (cons (if (= pos 0) "" (substr rest 1 pos)) out)
              rest (substr rest (+ pos (strlen sep) 1))))
      (setq out (cons rest out))
      (reverse out))))

(defun at-wire:parse-number (val default / num)
  "内部：把数字或数字字符串转成实数；失败返回 default。"
  "实数"
  "(at-wire:parse-number \"12.5\" 0.0) => 12.5"
  (cond
    ((numberp val) (float val))
    ((stringp val)
     (if (= (at-wire:trim val) "")
         default
       (progn
         (setq num (vl-catch-all-apply 'atof (list (at-wire:trim val))))
         (if (vl-catch-all-error-p num) default num))))
    (t default)))

(defun at-wire:list-join (lst sep / out s)
  "内部：字符串列表用 sep 连接。"
  "字符串"
  "(at-wire:list-join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq out "")
  (foreach s lst
    (setq s (if (stringp s) s (vl-princ-to-string s)))
    (if (= out "")
        (setq out s)
      (setq out (strcat out sep s))))
  out)

(defun at-wire:alist-get-ci (alist key default / hit p)
  "内部：按字符串键从 alist 取值（大小写不敏感），找不到返回 default。
注意：键存在但值为 nil 时返回 nil，不与缺省混淆的话请配合 alist-pair-ci。"
  "任意值"
  "(at-wire:alist-get-ci '(("Width" . 10)) \"width\" 0) => 10"
  (setq hit nil)
  (if (listp alist)
      (foreach p alist
        (if (and (null hit) (listp p) (stringp (car p)) (stringp key)
                 (= (strcase (at-wire:trim (car p))) (strcase (at-wire:trim key))))
            (setq hit p))))
  (if hit (cdr hit) default))

(defun at-wire:alist-pair-ci (alist key / hit p)
  "内部：按字符串键查 alist 并返回配对（大小写不敏感），找不到返回 nil。"
  "配对或 nil"
  "(at-wire:alist-pair-ci '(("Width" . 10)) \"width\")"
  (setq hit nil)
  (if (listp alist)
      (foreach p alist
        (if (and (null hit) (listp p) (stringp (car p)) (stringp key)
                 (= (strcase (at-wire:trim (car p))) (strcase (at-wire:trim key))))
            (setq hit p))))
  hit)

(defun at-wire:false-like-p (val / s)
  "内部：判断否定/假值（nil、空串、0、N、NO、FALSE、否、不允许、不裁线 等）。"
  "T 或 nil"
  "(at-wire:false-like-p \"否\") => T"
  (cond
    ((null val) T)
    ((numberp val) (= val 0))
    ((listp val) nil)
    ((stringp val)
     (setq s (strcase (at-wire:trim val)))
     (if (or (= s "") (= s "0") (= s "N") (= s "NO") (= s "FALSE")
             (= s "否") (= s "无") (= s "NONE") (= s "OFF")
             (= s "不允许") (= s "不裁") (= s "不裁线") (= s "NO-CUT")
             (= s "NOCUT") (= s "NC") (= s "外购") (= s "成品"))
         T nil))
    (t nil)))

(defun at-wire:truthy-p (val)
  "内部：非空且非否定值返回 T，否则 nil。"
  "T 或 nil"
  "(at-wire:truthy-p \"是\") => T"
  (if (at-wire:false-like-p val) nil T))

(defun at-wire:attr-exact (attrs tags / hit p tg)
  "内部：按标签名精确读取属性值（大小写不敏感，不走别名）。"
  "字符串或 nil"
  "(at-wire:attr-exact attrs '(\"线号1\" \"LINE1\"))"
  (setq hit nil)
  (foreach p attrs
    (if (and (null hit) (listp p) (stringp (car p)))
        (foreach tg tags
          (if (and (null hit) (stringp tg)
                   (= (strcase (at-wire:trim (car p)))
                      (strcase (at-wire:trim tg))))
              (setq hit p)))))
  (if hit (cdr hit) nil))

(defun at-wire:attr-any (attrs tags / val tg)
  "内部：按 tags 顺序读取属性（先精确后别名），首个非空值返回字符串或 nil。"
  "字符串或 nil"
  "(at-wire:attr-any attrs '(\"左端余量\" \"左余量\"))"
  (setq val nil)
  (foreach tg tags
    (if (null val)
        (progn
          (setq val (at-wire:attr-exact attrs (list tg)))
          (if (and val (= (at-wire:trim val) "")) (setq val nil))
          (if (null val)
              (setq val (at-wire:attr-by-tag attrs tg)))
          (if (and val (= (at-wire:trim val) "")) (setq val nil)))))
  val)

(defun at-wire:split-tokens (str / out cur i n ch delims)
  "内部：按逗号/分号/顿号/斜杠/空白拆分为非空 token 列表。"
  "字符串列表或 nil"
  "(at-wire:split-tokens \"a,b; c\") => (\"a\" \"b\" \"c\")"
  (setq delims ",;、/ \t\r\n")
  (if (or (null str) (not (stringp str)))
      nil
    (progn
      (setq out nil cur "" i 1 n (strlen str))
      (while (<= i n)
        (setq ch (substr str i 1))
        (if (vl-string-search ch delims)
            (if (/= cur "")
                (setq out (cons cur out) cur ""))
          (setq cur (strcat cur ch)))
        (setq i (1+ i)))
      (if (/= cur "") (setq out (cons cur out)))
      (if out (reverse out) nil))))

(defun at-wire:to-list (val default / out)
  "内部：把列表/字符串（可含分隔符）统一成列表；nil 返回 default。"
  "列表"
  "(at-wire:to-list \"a,b\" nil) => (\"a\" \"b\")"
  (cond
    ((null val) default)
    ((listp val) (if val val default))
    ((stringp val)
     (setq out (at-wire:split-tokens val))
     (if out out default))
    (t default)))

(defun at-wire:num-str (x / s)
  "内部：数字格式化为字符串（去掉多余尾零），非数字原样返回。"
  "字符串"
  "(at-wire:num-str 12.50) => \"12.5\""
  (cond
    ((numberp x)
     (setq s (rtos x 2 6))
     (while (and (> (strlen s) 0) (= "0" (substr s (strlen s) 1)))
       (setq s (substr s 1 (1- (strlen s)))))
     (if (and (> (strlen s) 0) (= "." (substr s (strlen s) 1)))
         (setq s (substr s 1 (1- (strlen s)))))
     (if (= s "") "0" s))
    ((stringp x) x)
    (t (if x (vl-princ-to-string x) ""))))

(defun at-wire:round-num (x digits / p f)
  "内部：四舍五入到 digits 位小数。"
  "实数"
  "(at-wire:round-num 1.2345 2) => 1.23"
  (if (numberp x)
      (progn
        (setq p (expt 10.0 (if (numberp digits) digits 3))
              f (if (< x 0.0) -0.5 0.5))
        (/ (float (fix (+ (* x p) f))) p))
    x))

(defun at-wire:min2 (a b)
  "内部：两数取小。"
  "实数"
  "(at-wire:min2 1 2) => 1"
  (if (< a b) a b))

(defun at-wire:max2 (a b)
  "内部：两数取大。"
  "实数"
  "(at-wire:max2 1 2) => 2"
  (if (> a b) a b))

(defun at-wire:illegal-text-p (val / hit)
  "内部：属性值是否含非法控制字符（换行/回车/制表符）。"
  "T 或 nil"
  "(at-wire:illegal-text-p \"正常\") => nil"
  (if (not (stringp val))
      nil
    (progn
      (setq hit nil)
      (if (vl-string-search "\n" val) (setq hit T))
      (if (vl-string-search "\r" val) (setq hit T))
      (if (vl-string-search "\t" val) (setq hit T))
      (if hit T nil))))

;;; ---------------------------------------------------------------
;;; 通配匹配（自带实现，规避 wcmatch 跨 CAD 参数差异）
;;; ---------------------------------------------------------------

(defun at-wire:glob-run (s pat)
  "内部：通配匹配主循环（s/pat 已转大写，支持 * 与 ?）。"
  "T 或 nil"
  "(at-wire:glob-run \"DOOR-01\" \"DOOR*\")"
  (cond
    ((= pat "") (= s ""))
    ((= "*" (substr pat 1 1))
     (if (= (strlen pat) 1)
         T
       (if (at-wire:glob-run s (substr pat 2))
           T
         (if (= s "")
             nil
           (at-wire:glob-run (substr s 2) pat)))))
    ((= s "") nil)
    ((or (= "?" (substr pat 1 1))
         (= (substr s 1 1) (substr pat 1 1)))
     (at-wire:glob-run (substr s 2) (substr pat 2)))
    (t nil)))

(defun at-wire:glob-p (str pat)
  "线束块名通配匹配，支持 * 与 ?，不区分大小写。"
  "T 或 nil"
  "(at-wire:glob-p \"节点长度1\" \"节点长度*\") => T"
  (if (and (stringp str) (stringp pat))
      (at-wire:glob-run (strcase str) (strcase pat))
    nil))

;;; ---------------------------------------------------------------
;;; 块名分类规则
;;; ---------------------------------------------------------------

(defun at-wire:default-block-rules ()
  "内置线束块名规则：((类型 模式 ...) ...)。"
  "规则表"
  "(at-wire:default-block-rules)"
  '(("分支点" "分支点*")
    ("短路点" "短路点*")
    ("节点长度" "节点长度*" "长度节点*")
    ("虚拟连接器" "虚拟连接器*")
    ("连接器" "连接器*")
    ("护套" "护套*")
    ("电线" "电线*" "导线*" "线缆*")
    ("附件" "附件*")
    ("管" "管" "管*")
    ("定位点" "定位点*")
    ("物料" "物料*")
    ("图框" "图框*" "*图框*")))

(defun at-wire:block-rules (/ cfg out lines line parts typ pats p)
  "取块名分类规则（配置 @wire:block-rules 非空时覆盖默认规则）。"
  "((类型 模式 ...) ...)"
  "(at-wire:block-rules)"
  (setq cfg (@:get-config '@wire:block-rules))
  (cond
    ((and (listp cfg) cfg) cfg)
    ((and (stringp cfg) (/= (at-wire:trim cfg) ""))
     (setq out nil
           lines (at-wire:str-split cfg "\n"))
     (foreach line lines
       (setq line (at-wire:trim line))
       (if (/= line "")
           (progn
             (setq parts (at-wire:str-split line "="))
             (if (= 2 (length parts))
                 (progn
                   (setq typ (at-wire:trim (car parts))
                         pats nil)
                   (foreach p (at-wire:str-split (cadr parts) ",")
                     (setq p (at-wire:trim p))
                     (if (/= p "") (setq pats (append pats (list p)))))
                   (if (and (/= typ "") pats)
                       (setq out (cons (cons typ pats) out))))))))
     (if out (reverse out) (at-wire:default-block-rules)))
    (t (at-wire:default-block-rules))))

(defun at-wire:type-from-name (name / hit rule pat)
  "按块名分类规则判断块名对应的线束对象类型；未命中返回 \"其他\"。"
  "字符串"
  "(at-wire:type-from-name \"节点长度1\") => \"节点长度\""
  (setq hit nil)
  (if (and (stringp name) (/= name ""))
      (foreach rule (at-wire:block-rules)
        (if (and (null hit) (car rule))
            (foreach pat (cdr rule)
              (if (and (null hit) (at-wire:glob-p name pat))
                  (setq hit (car rule)))))))
  (if hit hit "其他"))

;;; ---------------------------------------------------------------
;;; 图元基础（ename / DXF / 属性）
;;; ---------------------------------------------------------------

(defun at-wire:to-ename (ent / res)
  "内部：ename / vla-object 统一成 ename；无法转换返回 nil。"
  "ename 或 nil"
  "(at-wire:to-ename (entlast))"
  (cond
    ((null ent) nil)
    ((= (type ent) 'ENAME) ent)
    ((= (type ent) 'VLA-OBJECT)
     (setq res (vl-catch-all-apply 'vlax-vla-object->ename (list ent)))
     (if (vl-catch-all-error-p res) nil res))
    (t nil)))

(defun at-wire:dxf (ent code / e ed pair)
  "内部：读取图元组码值（无则返回 nil）。"
  "任意值或 nil"
  "(at-wire:dxf (entlast) 0)"
  (setq e (at-wire:to-ename ent))
  (if e
      (progn
        (setq ed (entget e)
              pair (assoc code ed))
        (if pair (cdr pair) nil))
    nil))

(defun at-wire:attribs (ent / e sub ed res tag val typ)
  "读取图元属性，返回 ((标签 . 值) ...)（非块/无属性返回 nil）。
支持 INSERT（遍历后续 ATTRIB）与单个 ATTRIB。"
  "alist 或 nil"
  "(at-wire:attribs (car (entsel)))"
  (setq e (at-wire:to-ename ent))
  (if (null e)
      nil
    (progn
      (setq ed (entget e)
            typ (cdr (assoc 0 ed)))
      (cond
        ((= typ "ATTRIB")
         (setq tag (cdr (assoc 2 ed))
               val (cdr (assoc 1 ed)))
         (list (cons (if tag tag "") (if val val ""))))
        ((= typ "INSERT")
         (setq sub (entnext e)
               res nil)
         (while (and sub
                     (setq ed (entget sub))
                     (= "ATTRIB" (cdr (assoc 0 ed))))
           (setq tag (cdr (assoc 2 ed))
                 val (cdr (assoc 1 ed))
                 res (cons (cons (if tag tag "") (if val val "")) res))
           (setq sub (entnext sub)))
         (if res (reverse res) nil))
        (t nil)))))

(defun at-wire:tag-aliases ()
  "属性规范名 -> 常见别名标签列表。"
  "alist-like 列表 ((规范名 别名 ...) ...)"
  "(at-wire:tag-aliases)"
  '(("E1" "E1" "端点1" "起点" "端1" "START")
    ("E2" "E2" "端点2" "终点" "端2" "END")
    ("L" "L" "长度" "LENGTH" "线长")
    ("位置" "位置" "位置号" "位号" "POS" "POSITION")
    ("线号" "线号" "线号1" "线号2" "WIRE" "编号" "WIRENO")
    ("线径" "线径" "线规" "截面" "截面积")
    ("规格" "规格" "型号" "SPEC" "MODEL")
    ("名称" "名称" "NAME" "品名")
    ("数量" "数量" "用量" "QTY")
    ("颜色" "颜色" "COLOR")
    ("选项" "选项" "OPTION")
    ("编码" "编码" "代码" "CODE" "料号")
    ("供应商" "供应商" "厂商" "VENDOR")
    ("端子" "端子" "TERMINAL" "针脚")
    ("防水栓" "防水栓" "防水塞" "SEAL")
    ("孔位" "孔位" "孔数" "孔号" "HOLE" "PIN")))

(defun at-wire:alias-list (tag / hit)
  "取属性规范名的别名列表（无则返回 nil）。"
  "字符串列表或 nil"
  "(at-wire:alias-list \"E1\")"
  (setq hit nil)
  (if (stringp tag)
      (foreach grp (at-wire:tag-aliases)
        (if (and (null hit) (at-wire:member-ci tag grp))
            (setq hit grp))))
  hit)

(defun at-wire:attr-by-tag (attrs tag / hit pair stamp grp)
  "从属性 alist 中按标签读取值：大小写不敏感 + 常见别名匹配。
attrs 为 at-wire:attribs 的结果；tag 为标签或规范名。找不到返回 nil。"
  "字符串或 nil"
  "(at-wire:attr-by-tag '((\"端点1\" . \"A\")) \"E1\") => \"A\""
  (setq hit nil stamp (at-wire:trim tag))
  (foreach pair attrs
    (if (and (null hit) (stringp (car pair))
             (= (strcase (at-wire:trim (car pair))) (strcase stamp)))
        (setq hit pair)))
  (if (null hit)
      (progn
        (setq grp (at-wire:alias-list tag))
        (if grp
            (foreach pair attrs
              (if (and (null hit) (stringp (car pair))
                       (at-wire:member-ci (at-wire:trim (car pair)) grp))
                  (setq hit pair))))))
  (if hit (cdr hit) nil))

(defun at-wire:attr-or (attrs tag default / val)
  "按标签取属性值，不存在返回 default。"
  "字符串"
  "(at-wire:attr-or attrs \"E1\" \"\")"
  (setq val (at-wire:attr-by-tag attrs tag))
  (if val val default))

(defun at-wire:attrib (ent tag / attrs)
  "读取图元属性值：大小写不敏感 + 常见别名（E1/端点1/起点、L/长度 等）。
找不到属性返回 nil。"
  "字符串或 nil"
  "(at-wire:attrib (car (entsel)) \"E1\")"
  (setq attrs (at-wire:attribs ent))
  (if attrs (at-wire:attr-by-tag attrs tag) nil))

;;; ---------------------------------------------------------------
;;; 对象类型 / 信息 / 扫描
;;; ---------------------------------------------------------------

(defun at-wire:type (ent / e ed typ name)
  "返回对象类型字符串：INSERT 按块名规则分类（节点长度/连接器/电线 等），
其他图元返回 DXF 类型（如 LINE/ATTRIB），无效图元返回 \"\"。"
  "字符串"
  "(at-wire:type (car (entsel))) => \"连接器\""
  (setq e (at-wire:to-ename ent))
  (if (null e)
      ""
    (progn
      (setq ed (entget e)
            typ (cdr (assoc 0 ed)))
      (if (= typ "INSERT")
          (progn
            (setq name (cdr (assoc 2 ed)))
            (at-wire:type-from-name name))
        (if typ typ "")))))

(defun at-wire:block-name (ent / e ed)
  "取 INSERT 的块名；非 INSERT 返回 nil。"
  "字符串或 nil"
  "(at-wire:block-name (car (entsel)))"
  (setq e (at-wire:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if (= "INSERT" (cdr (assoc 0 ed)))
            (cdr (assoc 2 ed))
          nil))
    nil))

(defun at-wire:entity-info (ent / e ed typ)
  "返回对象信息 alist：字符串键 \"type\"（线束分类）、\"dxftype\"、
\"handle\"、\"name\"（块名或 DXF 类型）、\"layer\"、\"point\"、\"attrs\"。
无效图元返回 nil。"
  "alist 或 nil"
  "(at-wire:entity-info (car (entsel)))"
  (setq e (at-wire:to-ename ent))
  (if (null e)
      nil
    (progn
      (setq ed (entget e)
            typ (cdr (assoc 0 ed)))
      (list (cons "type" (at-wire:type e))
            (cons "dxftype" typ)
            (cons "handle" (cdr (assoc 5 ed)))
            (cons "name" (if (= typ "INSERT") (cdr (assoc 2 ed)) typ))
            (cons "layer" (cdr (assoc 8 ed)))
            (cons "point" (cdr (assoc 10 ed)))
            (cons "attrs" (at-wire:attribs e))))))

(defun at-wire:ss->list (ss / i n out)
  "内部：选择集转 ename 列表。"
  "ename 列表或 nil"
  "(at-wire:ss->list (ssget))"
  (if (null ss)
      nil
    (progn
      (setq i 0 n (sslength ss) out nil)
      (while (< i n)
        (setq out (cons (ssname ss i) out)
              i (1+ i)))
      (reverse out))))

(defun at-wire:scan (sel / ssl out e s)
  "扫描线束图块，返回 ename 列表。
sel 可为：选择集 / ename / ename 列表 / nil
（nil 表示扫描全图所有 INSERT）。"
  "ename 列表或 nil"
  "(at-wire:scan (ssget '((0 . \"INSERT\"))))"
  (cond
    ((null sel)
     (setq ssl (ssget "_X" '((0 . "INSERT"))))
     (if ssl (at-wire:ss->list ssl) nil))
    ((= (type sel) 'PICKSET)
     (at-wire:ss->list sel))
    ((= (type sel) 'ENAME)
     (list sel))
    ((= (type sel) 'VLA-OBJECT)
     (setq e (at-wire:to-ename sel))
     (if e (list e) nil))
    ((listp sel)
     (setq out nil)
     (foreach s sel
       (setq e (at-wire:to-ename s))
       (if e (setq out (cons e out))))
     (if out (reverse out) nil))
    (t nil)))

(defun at-wire:scan-info (sel / lst out)
  "扫描并返回对象信息 alist 列表（每项见 at-wire:entity-info）。"
  "alist 列表或 nil"
  "(at-wire:scan-info (ssget '((0 . \"INSERT\"))))"
  (setq lst (at-wire:scan sel) out nil)
  (foreach e lst
    (setq out (cons (at-wire:entity-info e) out)))
  (if out (reverse out) nil))

;;; ---------------------------------------------------------------
;;; 校验规则
;;; ---------------------------------------------------------------

(defun at-wire:default-required-rules ()
  "内置必填属性规则：((类型 字段 ...) ...)。"
  "规则表"
  "(at-wire:default-required-rules)"
  '(("节点长度" "E1" "E2" "L")
    ("短路点" "E1" "E2")
    ("电线" "位置" "线号")))

(defun at-wire:required-rules (/ cfg out lines line parts typ fields)
  "取必填属性规则（配置 @wire:required-rules 非空时覆盖默认规则）。"
  "((类型 字段 ...) ...)"
  "(at-wire:required-rules)"
  (setq cfg (@:get-config '@wire:required-rules))
  (cond
    ((and (listp cfg) cfg) cfg)
    ((and (stringp cfg) (/= (at-wire:trim cfg) ""))
     (setq out nil
           cfg (vl-string-translate ";" "\n" cfg)
           lines (at-wire:str-split cfg "\n"))
     (foreach line lines
       (setq line (at-wire:trim line))
       (if (/= line "")
           (progn
             (setq parts (at-wire:str-split line "="))
             (if (= 2 (length parts))
                 (progn
                   (setq typ (at-wire:trim (car parts))
                         fields (mapcar 'at-wire:trim
                                        (at-wire:str-split (cadr parts) ",")))
                   (if (and (/= typ "") fields)
                       (setq out (cons (cons typ fields) out))))))))
     (if out (reverse out) (at-wire:default-required-rules)))
    (t (at-wire:default-required-rules))))

(defun at-wire:rule-fields (typ rules / hit)
  "取某类型的必填字段列表。"
  "字符串列表或 nil"
  "(at-wire:rule-fields \"节点长度\" (at-wire:required-rules))"
  (setq hit nil)
  (foreach rule rules
    (if (and (null hit) (equal (car rule) typ))
        (setq hit (cdr rule))))
  hit)

(defun at-wire:validate-attrs (typ attrs / fields issues field val pair)
  "内部：按类型校验单个对象的属性 alist，返回 ((代码 说明) ...) 或 nil。
纯逻辑函数，可供自测。"
  "((字符串 字符串) ...) 或 nil"
  "(at-wire:validate-attrs \"短路点\" '((\"E1\" . \"A\")))"
  (setq issues nil
        fields (at-wire:rule-fields typ (at-wire:required-rules)))
  (foreach field fields
    (setq val (at-wire:attr-by-tag attrs field))
    (cond
      ((null val)
       (setq issues (cons (list "missing" (strcat "缺少必填属性 " field)) issues)))
      ((= (at-wire:trim val) "")
       (setq issues (cons (list "empty" (strcat "必填属性 " field " 为空")) issues)))
      ((at-wire:illegal-text-p val)
       (setq issues (cons (list "illegal" (strcat "属性 " field " 含非法字符")) issues)))))
  (if (= typ "节点长度")
      (progn
        (setq val (at-wire:attr-by-tag attrs "L"))
        (if (and val (/= (at-wire:trim val) "")
                 (<= (at-wire:parse-number val 0.0) 0.0))
            (setq issues (cons (list "bad-length" "节点长度 L 不是正数") issues)))))
  (foreach pair attrs
    (if (and (cdr pair) (at-wire:illegal-text-p (cdr pair))
             (not (at-wire:member-ci (car pair) fields)))
        (setq issues (cons (list "illegal"
                                 (strcat "属性 " (car pair) " 含非法字符")) issues))))
  (if issues (reverse issues) nil))

(defun at-wire:issue (code ent typ msg / ed pair)
  "内部：构造一条校验问题 alist（字符串键 code/ent/handle/type/msg）。"
  "alist"
  "(at-wire:issue \"missing\" ent \"节点长度\" \"缺少必填属性 L\")"
  (setq ed (if ent (entget ent) nil)
        pair (if ed (assoc 5 ed) nil))
  (list (cons "code" code)
        (cons "ent" ent)
        (cons "handle" (if pair (cdr pair) ""))
        (cons "type" (if typ typ ""))
        (cons "msg" msg)))

(defun at-wire:issues-summary (issues / out it)
  "内部：校验问题列表 -> 可读文本。"
  "字符串"
  "(at-wire:issues-summary nil)"
  (if (null issues)
      "校验通过，未发现问题。"
    (progn
      (setq out (strcat "校验发现 " (itoa (length issues)) " 个问题:"))
      (foreach it issues
        (setq out (strcat out "\n  [" (cdr (assoc "code" it)) "] "
                          (cdr (assoc "type" it)) " "
                          (cdr (assoc "msg" it)))))
      out)))

(defun at-wire:validate (ents / lst issues e typ attrs item pos key seen hole refs val
                         pair)
  "校验线束块属性，返回结构化 alist：
  ((\"ok\" . T/nil) (\"count\" . n) (\"checked\" . n)
   (\"issues\" . (((\"code\" . ..) (\"ent\" . ..) (\"handle\" . ..)
                  (\"type\" . ..) (\"msg\" . ..)) ...))
   (\"summary\" . \"可读文本\"))
检查：必填字段（可配置）、空值/非法字符、节点长度 L 正数、
重复位置号、重复孔位、电线位置号是否在节点长度/连接器属性中出现。"
  "结构化 alist"
  "(at-wire:validate (at-wire:scan nil))"
  (setq lst (at-wire:scan ents)
        issues nil)
  ;; 1) 必填字段 / 值合法性
  (foreach e lst
    (setq typ (at-wire:type e)
          attrs (at-wire:attribs e))
    (if (/= typ "其他")
        (foreach item (at-wire:validate-attrs typ attrs)
          (setq issues (cons (at-wire:issue (car item) e typ (cadr item)) issues)))))
  ;; 2) 重复位置号（连接器 / 虚拟连接器 / 护套 / 节点长度）
  (setq seen nil)
  (foreach e lst
    (setq typ (at-wire:type e)
          attrs (at-wire:attribs e))
    (if (member typ '("连接器" "虚拟连接器" "护套" "节点长度"))
        (progn
          (setq pos (at-wire:trim (at-wire:attr-or attrs "位置" "")))
          (if (/= pos "")
              (progn
                (setq key (strcase pos))
                (if (assoc key seen)
                    (setq issues (cons (at-wire:issue "duplicate-pos" e typ
                                                      (strcat "位置号重复: " pos))
                                       issues))
                  (setq seen (cons (cons key e) seen))))))))
  ;; 3) 重复孔位（连接器 / 虚拟连接器：位置|孔位）
  (setq seen nil)
  (foreach e lst
    (setq typ (at-wire:type e)
          attrs (at-wire:attribs e))
    (if (member typ '("连接器" "虚拟连接器"))
        (progn
          (setq pos (at-wire:trim (at-wire:attr-or attrs "位置" ""))
                hole (at-wire:trim (at-wire:attr-or attrs "孔位" "")))
          (if (/= hole "")
              (progn
                (setq key (strcase (strcat pos "|" hole)))
                (if (assoc key seen)
                    (setq issues (cons (at-wire:issue "duplicate-hole" e typ
                                                      (strcat "孔位重复: "
                                                              pos " " hole))
                                       issues))
                  (setq seen (cons (cons key e) seen))))))))
  ;; 4) 电线位置号需在节点长度/短路点/分支点/连接器属性值中出现
  (setq refs nil)
  (foreach e lst
    (setq typ (at-wire:type e)
          attrs (at-wire:attribs e))
    (if (member typ '("节点长度" "短路点" "分支点" "连接器" "虚拟连接器"))
        (foreach pair attrs
          (setq val (at-wire:trim (cdr pair)))
          (if (/= val "")
              (setq refs (cons (strcase val) refs))))))
  (if refs
      (foreach e lst
        (setq typ (at-wire:type e)
              attrs (at-wire:attribs e))
        (if (= typ "电线")
            (progn
              (setq pos (at-wire:trim (at-wire:attr-or attrs "位置" "")))
              (if (and (/= pos "") (null (member (strcase pos) refs)))
                  (setq issues (cons (at-wire:issue "wire-pos-ref" e typ
                                                    (strcat "电线位置号未在节点长度/连接器属性中出现: "
                                                            pos))
                                     issues)))))))
  (setq issues (reverse issues))
  (list (cons "ok" (if issues nil T))
        (cons "count" (length issues))
        (cons "checked" (length lst))
        (cons "issues" issues)
        (cons "summary" (at-wire:issues-summary issues))))

(defun at-wire:ai-validate (sel / ents res summary)
  "AI 调用入口：校验线束块属性，无交互；返回可读汇总字符串并打印。
sel 可为选择集 / ename / ename 列表 / nil（nil 扫全图 INSERT）。
示例: (at-wire:ai-validate (ssget '((0 . \"INSERT\"))))"
  "字符串"
  "(at-wire:ai-validate nil)"
  (setq ents (at-wire:scan sel)
        res (at-wire:validate ents)
        summary (strcat "线束校验: 检查 "
                        (itoa (cdr (assoc "checked" res)))
                        " 个对象, "
                        (itoa (cdr (assoc "count" res)))
                        " 个问题。\n"
                        (cdr (assoc "summary" res))))
  (princ (strcat "\n" summary))
  summary)

(defun at-wire:check (/ ss)
  "交互入口：选择线束块并执行属性校验。"
  "校验结果字符串或 nil"
  "(at-wire:check)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (at-wire:ai-validate ss)
    (progn (princ "\n未选择对象。") nil)))

;;; ---------------------------------------------------------------
;;; 网络建图 / 路径
;;; ---------------------------------------------------------------

(defun at-wire:endpoints (ent / attrs out val)
  "内部：取块属性中的端点值列表（E1/端点1/起点、E2/端点2/终点、E3...E9）。
按端点编号顺序返回非空字符串列表。"
  "字符串列表"
  "(at-wire:endpoints (car (entsel)))"
  (setq attrs (at-wire:attribs ent)
        out nil)
  (foreach tag '("E1" "E2" "E3" "E4" "E5" "E6" "E7" "E8" "E9")
    (setq val (at-wire:attr-by-tag attrs tag))
    (if (and val (/= (at-wire:trim val) ""))
        (setq out (append out (list (at-wire:trim val))))))
  out)

(defun at-wire:build-graph (ents / lst nodes edges e typ attrs eps p pos lval)
  "从线束块构造 networkx 网络图：节点长度(E1/E2/L)建带权边，
短路点/分支点/连接器建 0 权连接；返回 networkx 图结构（networkx 未加载
时 lazy require）。无可用数据时返回 nil。"
  "networkx 图结构或 nil"
  "(at-wire:build-graph (at-wire:scan nil))"
  (if (null networkx:graph-build)
      (vl-catch-all-apply 'require (list 'networkx:*)))
  (if (null networkx:graph-build)
      (progn
        (princ "\nat-wire: networkx 包未加载，无法建图。")
        nil)
    (progn
      (setq lst (at-wire:scan ents)
            nodes nil
            edges nil)
      (foreach e lst
        (setq typ (at-wire:type e)
              attrs (at-wire:attribs e)
              eps (mapcar 'at-wire:norm-token (at-wire:endpoints e)))
        (cond
          ((= typ "节点长度")
           (foreach p eps (setq nodes (cons p nodes)))
           (if (>= (length eps) 2)
               (setq lval (at-wire:parse-number
                           (at-wire:attr-or attrs "L" "") 0.0)
                     edges (cons (list (car eps) (cadr eps) lval) edges))))
          ((= typ "短路点")
           (foreach p eps (setq nodes (cons p nodes)))
           (if (>= (length eps) 2)
               (setq edges (cons (list (car eps) (cadr eps) 0.0) edges))))
          ((= typ "分支点")
           (foreach p eps (setq nodes (cons p nodes)))
           (if (>= (length eps) 2)
               (foreach p (cdr eps)
                 (setq edges (cons (list (car eps) p 0.0) edges)))))
          ((member typ '("连接器" "虚拟连接器"))
           (setq pos (at-wire:norm-token
                      (at-wire:attr-or attrs "位置" "")))
           (if (/= pos "")
               (progn
                 (setq nodes (cons pos nodes))
                 (foreach p eps
                   (setq edges (cons (list pos p 0.0) edges)
                         nodes (cons p nodes)))))
           (if (and (= pos "") (>= (length eps) 2))
               (progn
                 (foreach p eps (setq nodes (cons p nodes)))
                 (foreach p (cdr eps)
                   (setq edges (cons (list (car eps) p 0.0) edges))))))))
      (if (null edges)
          (if nodes
              (networkx:graph-build (reverse nodes) nil)
            nil)
        (networkx:graph-build (reverse nodes) (reverse edges))))))

(defun at-wire:path-str (path / out s)
  "内部：路径节点列表 -> \"A -> B -> C\" 文本。"
  "字符串"
  "(at-wire:path-str '(\"A\" \"B\")) => \"A -> B\""
  (setq out "")
  (foreach p path
    (setq s (if (stringp p) p (vl-princ-to-string p)))
    (if (= out "")
        (setq out s)
      (setq out (strcat out " -> " s))))
  out)

(defun at-wire:ai-path (ents start end waypoints
                        / g s e wps cands best bestp bestl p len w)
  "AI 调用入口：在线束网络中求最短路径（可按顺序经过必经点），
无交互；返回 (路径节点列表 长度) 或 nil。
waypoints 为必经点列表（可为 nil）；start/end 为端点或连接器位置。
示例: (at-wire:ai-path (at-wire:scan nil) \"A\" \"D\" '(\"B\"))"
  "(路径列表 实数) 或 nil"
  "(at-wire:ai-path (at-wire:scan nil) \"A\" \"D\" nil)"
  (setq g (at-wire:build-graph ents))
  (if (null g)
      nil
    (progn
      (setq s (at-wire:norm-token start)
            e (at-wire:norm-token end))
      (cond
        ((or (= s "") (= e "")) nil)
        ((null waypoints)
         (networkx:shortest-path-len g s e))
        (t
         (setq wps nil)
         (if (not (listp waypoints)) (setq waypoints (list waypoints)))
         (foreach w waypoints
           (setq w (at-wire:norm-token w))
           (if (/= w "") (setq wps (append wps (list w)))))
         (if (null wps)
             (networkx:shortest-path-len g s e)
           (progn
             (setq cands (networkx:paths-with-waypoints g s e wps 50)
                   bestp nil
                   bestl nil)
             (foreach p cands
               (setq len (networkx:path-length g p))
               (if (and len (or (null bestl) (< len bestl)))
                   (setq bestp p bestl len)))
             (if bestp (list bestp bestl) nil))))))))

(defun at-wire:path (/ ss start end waypoints res)
  "交互入口：选择线束块，输入起点/终点/必经点（逗号分隔），
打印并返回最短路径与长度。"
  "(路径列表 实数) 或 nil"
  "(at-wire:path)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq start (getstring T "\n起点端点(E1/位置): ")
            end (getstring T "\n终点端点(E1/位置): ")
            waypoints (getstring T "\n必经点（逗号分隔，可回车跳过）: "))
      (setq waypoints (if (and (stringp waypoints)
                               (/= (at-wire:trim waypoints) ""))
                          (mapcar 'at-wire:trim
                                  (at-wire:str-split waypoints ","))
                        nil))
      (setq res (at-wire:ai-path ss start end waypoints))
      (if res
          (progn
            (princ (strcat "\n路径: " (at-wire:path-str (car res))
                           "\n长度: " (rtos (cadr res) 2 2)))
            res)
        (progn (princ "\n未找到路径。") nil)))))

;;; ---------------------------------------------------------------
;;; 长度汇总
;;; ---------------------------------------------------------------

(defun at-wire:length-summary (ents / lst typ attrs counts cnt item val
                               total wire-total e)
  "统计线束块数量、节点长度 L 合计与电线长度合计。
返回 alist：\"count\"/\"types\"/\"node-length-total\"/\"wire-length-total\"/\"total\"。"
  "alist"
  "(at-wire:length-summary (at-wire:scan nil))"
  (setq lst (at-wire:scan ents)
        total 0.0
        wire-total 0.0
        counts nil
        cnt 0)
  (foreach e lst
    (setq typ (at-wire:type e)
          attrs (at-wire:attribs e))
    (if (/= typ "其他")
        (progn
          (setq cnt (1+ cnt))
          (setq item (assoc typ counts))
          (if item
              (setq counts (subst (cons typ (1+ (cdr item))) item counts))
            (setq counts (cons (cons typ 1) counts)))
          (if (= typ "节点长度")
              (progn
                (setq val (at-wire:trim (at-wire:attr-or attrs "L" "")))
                (if (and (/= val "")
                         (> (at-wire:parse-number val 0.0) 0.0))
                    (setq total (+ total (at-wire:parse-number val 0.0))))))
          (if (= typ "电线")
              (progn
                (setq val (at-wire:trim (at-wire:attr-or attrs "L" "")))
                (if (and (/= val "")
                         (> (at-wire:parse-number val 0.0) 0.0))
                    (setq wire-total (+ wire-total
                                        (at-wire:parse-number val 0.0)))))))))
  (list (cons "count" cnt)
        (cons "types" (if counts (reverse counts) nil))
        (cons "node-length-total" total)
        (cons "wire-length-total" wire-total)
        (cons "total" (+ total wire-total))))

(defun at-wire:ai-validate-lengths (ents / lst res issues e typ attrs val num
                                    summary)
  "AI 调用入口：检查节点长度 L 合法性并汇总节点长度/线长，无交互。
返回结构化 alist：ok/count/summary/issues/node-length-total/
wire-length-total/types。"
  "alist"
  "(at-wire:ai-validate-lengths (at-wire:scan nil))"
  (setq lst (at-wire:scan ents)
        issues nil)
  (foreach e lst
    (setq typ (at-wire:type e))
    (if (= typ "节点长度")
        (progn
          (setq attrs (at-wire:attribs e)
                val (at-wire:trim (at-wire:attr-or attrs "L" "")))
          (cond
            ((= val "")
             (setq issues (cons (at-wire:issue "missing-length" e typ
                                               "节点长度缺少 L 属性") issues)))
            (t
             (setq num (at-wire:parse-number val 0.0))
             (if (<= num 0.0)
                 (setq issues (cons (at-wire:issue
                                     "bad-length" e typ
                                     (strcat "节点长度 L 非法: " val))
                                    issues))))))))
  (setq issues (reverse issues)
        res (at-wire:length-summary lst)
        summary (strcat "长度汇总: 节点长度合计 "
                        (rtos (cdr (assoc "node-length-total" res)) 2 2)
                        ", 线长合计 "
                        (rtos (cdr (assoc "wire-length-total" res)) 2 2)
                        ", 非法/缺失 " (itoa (length issues))))
  (princ (strcat "\n" summary))
  (list (cons "ok" (if issues nil T))
        (cons "count" (length issues))
        (cons "summary" summary)
        (cons "issues" issues)
        (cons "node-length-total" (cdr (assoc "node-length-total" res)))
        (cons "wire-length-total" (cdr (assoc "wire-length-total" res)))
        (cons "types" (cdr (assoc "types" res)))))

(defun at-wire:length-summary-show (/ ss res)
  "交互入口：选择线束块并打印节点长度/线长汇总。"
  "汇总 alist 或 nil"
  "(at-wire:length-summary-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq res (at-wire:length-summary ss))
      (princ (strcat "\n节点长度合计: "
                     (rtos (cdr (assoc "node-length-total" res)) 2 2)
                     " 线长合计: "
                     (rtos (cdr (assoc "wire-length-total" res)) 2 2)))
      res)))
