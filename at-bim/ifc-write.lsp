;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / ifc-write.lsp — IFC4 STEP 写出基座
;; 由 private-packages/tg306/tg306-ifc.lsp 的通用部分移植、泛化而来：
;;   · 值格式化（字符串/引用/枚举/列表/实数/长度/整数）
;;   · 中文转义：非 ASCII 一律 \X2\XXXX...\X0\，文件保持纯 ASCII
;;   · 实体写出行、文件头尾、GUID
;; tg306 业务部分（钢板/螺栓/连接件）不在此文件。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar '*at-bim:ifc-id* 0 "IFC 实体 ID 计数器，每次导出前重置")
(defvar '*at-bim:ifc-entropy* nil "GUID 随机种子")

;;; ---------------------------------------------------------------- 初始化

(defun at-bim:ifc-init (/ ms)
  "开始一次导出前重置 IFC 状态（实体 ID 归零、GUID 种子初始化）。
种子先取绝对值再取模 1000003：`fix` 在 32 位整数溢出时会返回负数，
不处理会让 `substr` 收到负下标（实测报“参数值错误: 正 -40”）。"
  "nil"
  "示例: (at-bim:ifc-init)"
  (setq *at-bim:ifc-id* 0)
  (setq ms (getvar "MILLISECS"))
  (if (null ms) (setq ms 0))
  (setq *at-bim:ifc-entropy*
        (rem (abs (fix (+ (* 86400000.0 (- (getvar "CDATE")
                                           (fix (getvar "CDATE"))))
                          ms)))
             1000003))
  (princ))

(defun at-bim:ifc-next-id ()
  "分配下一个 IFC 实体 ID。"
  "整数"
  "示例: (at-bim:ifc-next-id)"
  (setq *at-bim:ifc-id* (1+ *at-bim:ifc-id*)))

(defun at-bim:ifc-guid (/ chars seed guid i)
  "生成 22 字符 IFC GlobalId。
首次生成后应由调用方回写构件 LData，保证同一构件多次导出 GUID 不变。"
  "22 字符字符串"
  "示例: (at-bim:ifc-guid)"
  (setq chars "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_$")
  (if (or (null *at-bim:ifc-entropy*) (< *at-bim:ifc-entropy* 0))
      (at-bim:ifc-init))
  (setq seed *at-bim:ifc-entropy*)
  (setq guid ""
        i 0)
  (repeat 22
    (setq i (1+ i))
    ;; 只用 32 位安全的乘法：seed 先压到 1e6 内，乘 61 + 序号扰动
    (setq seed (rem (+ (* (rem seed 1000000) 61)
                       (* i 7919)
                       *at-bim:ifc-id*)
                    1000003))
    (if (< seed 0) (setq seed (- seed)))
    (setq guid (strcat guid (substr chars (1+ (rem seed 64)) 1))))
  (setq *at-bim:ifc-entropy* (1+ seed))
  ;; IFC GlobalId 是 128 位 base64（22 字符 = 132 位），首位只能编码 2 位，
  ;; 因此首字符必须落在 0..3，否则 IfcOpenShell 报 "Guid first character must be 0-3"
  (strcat (substr "0123" (1+ (rem seed 4)) 1) (substr guid 2)))

;;; ---------------------------------------------------------------- 值格式化

(defun at-bim:hex4 (n / s)
  "整数转 4 位大写十六进制（IFC \\X2\\ 转义用）。"
  "4 字符字符串"
  "示例: (at-bim:hex4 20013) => \"4E2D\""
  (setq s "")
  (repeat 4
    (setq s (strcat (substr "0123456789ABCDEF" (1+ (rem n 16)) 1) s))
    (setq n (fix (/ n 16))))
  s)

(defun at-bim:ifc-s (str / out buf esc c)
  "IFC 字符串值：单引号括起，单引号加倍，非 ASCII 转 \\X2\\XXXX\\X0\\。
这样整个 IFC 文件只含 ASCII，绕开 CAD 按 DWGCODEPAGE(ANSI_936) 写文件的问题。"
  "带引号的 IFC 字符串，nil 返回 $"
  "示例: (at-bim:ifc-s \"墙体A\") => \"'\\X2\\5899\\4F53\\X0\\A'\""
  (if (null str)
      "$"
      (progn
        (setq out "" buf "" esc nil)
        (foreach c (vl-string->list str)
          (if (or (< c 32) (> c 126))
              (progn
                (if (not esc) (setq buf "\\X2\\" esc T))
                (setq buf (strcat buf (at-bim:hex4 c))))
              (progn
                (if esc
                    (setq out (strcat out buf "\\X0\\")
                          buf ""
                          esc nil))
                (cond ((= c 39) (setq out (strcat out "''")))
                      ((= c 92) (setq out (strcat out "\\\\")))
                      (T (setq out (strcat out (chr c))))))))
        (if esc (setq out (strcat out buf "\\X0\\")))
        (strcat "'" out "'"))))

(defun at-bim:ifc-r (id)
  "IFC 引用值 #id；nil 返回 $。"
  "字符串"
  "示例: (at-bim:ifc-r 12) => \"#12\""
  (if id (strcat "#" (itoa id)) "$"))

(defun at-bim:ifc-en (e)
  "IFC 枚举值 .E.。"
  "字符串"
  "示例: (at-bim:ifc-en \"MILLI\") => \".MILLI.\""
  (strcat "." e "."))

(defun at-bim:ifc-num (n / s)
  "IFC 实数格式化：保证带小数点。
DIMZIN≠0 时 rtos 会抑制末尾零（0.0 → \"0\"），STEP 里会被当成整数而校验失败。"
  "字符串"
  "示例: (at-bim:ifc-num 1.0) => \"1.\""
  (setq s (rtos (float n) 2 6))
  (if (vl-string-search "." s) s (strcat s ".")))

(defun at-bim:ifc-real (n)
  "IFC 实数格式化（保证带小数点）。"
  "字符串"
  "示例: (at-bim:ifc-real 1.5) => \"1.500000\""
  (at-bim:ifc-num n))

(defun at-bim:ifc-length (mm)
  "毫米转米并格式化（内部 mm，IFC 用 SI 米）。"
  "字符串"
  "示例: (at-bim:ifc-length 3000) => \"3.000000\""
  (at-bim:ifc-num (* (float mm) 0.001)))

(defun at-bim:ifc-int (n)
  "IFC 整数格式化。"
  "字符串"
  "示例: (at-bim:ifc-int 3) => \"3\""
  (itoa n))

(defun at-bim:ifc-l (items)
  "IFC 列表值 (a,b,c)。"
  "字符串"
  "示例: (at-bim:ifc-l '(\"1\" \"2\")) => \"(1,2)\""
  (strcat "(" (at-bim:join items ",") ")"))

;;; ---------------------------------------------------------------- 文件与实体

(defun at-bim:iso-date (/ s)
  "由 CDATE 生成 ISO 时间串 YYYY-MM-DDTHH:MM:SS。"
  "字符串"
  "示例: (at-bim:iso-date)"
  (setq s (rtos (getvar "CDATE") 2 6))
  (strcat (substr s 1 4) "-" (substr s 5 2) "-" (substr s 7 2)
          "T" (substr s 10 2) ":" (substr s 12 2) ":" (substr s 14 2)))

(defun at-bim:ifc-open (path / fp)
  "打开 IFC 文件并写 IFC4 头，返回文件指针；失败返回 nil。"
  "文件指针或 nil"
  "示例: (setq fp (at-bim:ifc-open \"C:/tmp/a.ifc\"))"
  (setq fp (open path "w"))
  (if fp
      (progn
        (at-bim:ifc-init)
        (princ "ISO-10303-21;\n" fp)
        (princ "HEADER;\n" fp)
        (princ (strcat "FILE_DESCRIPTION(('ViewDefinition [CoordinationView]'),'2;1');\n"
                       "FILE_NAME('" (vl-filename-base path) ".ifc','"
                       (at-bim:iso-date) "',(''),(''),'@lisp at-bim','','');\n"
                       "FILE_SCHEMA(('IFC4'));\n")
               fp)
        (princ "ENDSEC;\n" fp)
        (princ "DATA;\n" fp)
        fp)
      (progn (princ (strcat "\nat-bim:ifc-open: 无法写入 " path)) nil)))

(defun at-bim:ifc-close (fp)
  "写 IFC 尾部并关闭文件。"
  "nil"
  "示例: (at-bim:ifc-close fp)"
  (if fp
      (progn
        (princ "ENDSEC;\n" fp)
        (princ "END-ISO-10303-21;\n" fp)
        (close fp)))
  (princ))

(defun at-bim:ifc-e (fp type-name args)
  "写一条 IFC 实体记录，返回分配的实体 ID。"
  "整数"
  "示例: (at-bim:ifc-e fp \"IFCCARTESIANPOINT\" (list \"(0.,0.,0.)\"))"
  (if (null fp)
      (progn (princ "\nat-bim:ifc-e: 文件未打开。") nil)
      (progn
        (at-bim:ifc-next-id)
        (princ (strcat "#" (itoa *at-bim:ifc-id*) "=" type-name
                       "(" (at-bim:join args ",") ");\n")
               fp)
        *at-bim:ifc-id*)))

;;; ---------------------------------------------------------------- 自检

(defun at-bim:read-lines (path / fp line r)
  "读文件全部行（用于校验）。"
  "字符串列表"
  "示例: (at-bim:read-lines \"C:/tmp/a.ifc\")"
  (setq fp (open path "r") r nil)
  (if fp
      (progn
        (while (setq line (read-line fp))
          (setq r (cons line r)))
        (close fp)))
  (reverse r))

(defun at-bim:ifc-validate (path lines / n ascii header footer bad)
  "校验 IFC 文件：头/尾/实体数/是否纯 ASCII。
返回 (文件 头 实体数 尾 ascii)，ascii 为 OK 或第一个非 ASCII 行的行号。"
  "list"
  "示例: (at-bim:ifc-validate \"C:/tmp/a.ifc\")"
  (if (null lines) (setq lines (at-bim:read-lines path)))
  (setq n 0
        ascii "OK"
        header nil
        footer nil
        bad 0)
  (foreach line lines
    (setq bad (1+ bad))
    (if (and (= ascii "OK") (at-bim:line-non-ascii-p line))
        (setq ascii (strcat "BAD@" (itoa bad))))
    (cond ((= line "ISO-10303-21;") (setq header T))
          ((= line "END-ISO-10303-21;") (setq footer T))
          ((at-bim:string-prefix-p line "#") (setq n (1+ n)))))
  (list path (if header "OK" "BAD") n (if footer "OK" "BAD") ascii))

(defun at-bim:string-prefix-p (s p)
  "字符串 s 是否以 p 开头。"
  "T / nil"
  "示例: (at-bim:string-prefix-p \"#12=X\" \"#\")"
  (and (>= (strlen s) (strlen p)) (= (substr s 1 (strlen p)) p)))

(defun at-bim:line-non-ascii-p (s / r c)
  "行内是否有非 ASCII 字符（>126 或 <32 的制表符之外）。"
  "T / nil"
  "示例: (at-bim:line-non-ascii-p \"abc\")"
  (setq r nil)
  (foreach c (vl-string->list s)
    (if (or (> c 126) (and (< c 32) (/= c 9))) (setq r T)))
  r)

(defun at-bim:ai-ifc-selftest (path / fp real)
  "AI 入口：写一个最小 IFC 文件并自检（头/尾/实体数/纯 ASCII），返回报告字符串。
path 为 nil 时写到 %TEMP% 下的 atbim-selftest.ifc。"
  "string"
  "示例: (at-bim:ai-ifc-selftest nil)"
  (if (null path)
      (setq path (strcat (getvar "TEMPPREFIX") "atbim-selftest.ifc")))
  (setq fp (at-bim:ifc-open path))
  (if (null fp)
      (strcat "FAIL: 无法写入 " path)
      (progn
        (at-bim:ifc-e fp "IFCCARTESIANPOINT"
                      (list (strcat "(" (at-bim:ifc-length 0.0) ","
                                    (at-bim:ifc-length 1000.0) ","
                                    (at-bim:ifc-length 0.0) ")")))
        (at-bim:ifc-e fp "IFCBUILDINGSTOREY"
                      (list (at-bim:ifc-s (at-bim:ifc-guid)) "$"
                            (at-bim:ifc-s "F1") "$" "$"
                            (at-bim:ifc-s "It's a test")
                            (at-bim:ifc-en "ELEMENT")
                            (at-bim:ifc-length 0.0)))
        (at-bim:ifc-close fp)
        (setq real (at-bim:ifc-validate path nil))
        (strcat "file=" (car real)
                " header=" (cadr real)
                " entities=" (itoa (caddr real))
                " footer=" (cadddr real)
                " ascii=" (nth 4 real)))))

(princ)
