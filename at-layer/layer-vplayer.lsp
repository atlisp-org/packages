;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layer/layer-vplayer.lsp — 视口级图层状态（mini_vplayers 等）
;; 使用 VPLAYER 命令冻结/解冻指定视口内的图层（只影响该视口，不改图层表），
;; 并把视口的图层状态以 (图层名 . 状态) 对列表保存在视口 xdata / 内存表中，
;; 支持保存、查询、恢复、复制到其它视口。AI 入口统一 @layer:ai-*，无交互。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null std:layers) (require 'std:*))
(if (null layer:list) (require 'layer:*))
(vl-load-com)

(@:add-menus
 '(("视口图层"
    ("视口冻结图层" "(@layer:vplayer-freeze)")
    ("视口解冻图层" "(@layer:vplayer-thaw)")
    ("视口图层状态" "(@layer:vplayer)")
    ("刷视口状态" "(@layer:vplayer-match)"))))

;; ============ 公共辅助 ============

(defun @layer:vp-ename-list (vports / lst i n)
  "内部：把 nil/ename/选择集/ename 表规范化为 ename 表"
  "ename 表或 nil"
  "(@layer:vp-ename-list (ssget '((0 . \"VIEWPORT\"))))"
  (setq lst (cond
             ((null vports) nil)
             ((eq 'ename (type vports)) (list vports))
             ((eq 'pickset (type vports))
              (setq lst nil i 0 n (sslength vports))
              (while (< i n)
                (setq lst (cons (ssname vports i) lst) i (1+ i)))
              (reverse lst))
             ((listp vports) vports)
             (t nil)))
  lst)

(defun @layer:vp-p (e)
  "判断 e 是否为视口实体"
  "t / nil"
  "(@layer:vp-p (ssname (ssget \"_X\" '((0 . \"VIEWPORT\"))) 0))"
  (if (and (eq 'ename (type e))
           (setq e (entget e))
           (= "VIEWPORT" (cdr (assoc 0 e))))
      t
      nil))

(defun @layer:vp-handle (vport / k)
  "取视口句柄作为状态存储键，失败返回 nil"
  "字符串或 nil"
  "(@layer:vp-handle vport)"
  (setq k (vl-catch-all-apply 'vla-get-handle
                              (list (vlax-ename->vla-object vport))))
  (if (or (vl-catch-all-error-p k) (null k))
      nil
      (vl-princ-to-string k)))

(defun @layer:vp-join (lst sep / out x)
  "用分隔符连接字符串表"
  "字符串"
  "(@layer:vp-join '(\"A\" \"B\") \",\")"
  (if lst (setq out (car lst)) (setq out ""))
  (foreach x (cdr lst)
    (setq out (strcat out sep x)))
  out)

(defun @layer:vp-split (str sep / res cur i n c)
  "按分隔符 sep 拆分字符串，忽略空段"
  "字符串表"
  "(@layer:vp-split \"A=on|B=off\" \"|\")"
  (setq res nil cur "" i 1 n (strlen str))
  (while (<= i n)
    (setq c (substr str i 1))
    (if (= c sep)
        (progn
          (if (/= cur "") (setq res (cons cur res)))
          (setq cur ""))
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (cons cur res)))
  (reverse res))

(defun @layer:vp-layer-names (layers / lst x res)
  "内部：把图层参数规范化为已存在图层名表；nil 表示全部图层"
  "图层名表"
  "(@layer:vp-layer-names \"WALL\")"
  (setq lst (cond
             ((null layers) (layer:list))
             ((eq 'str (type layers)) (list layers))
             ((listp layers) layers)
             (t nil)))
  (foreach x lst
    (if (and (eq 'str (type x))
             (tblobjname "LAYER" x)
             (not (member x res)))
        (setq res (cons x res))))
  (reverse res))

;; ============ 状态编码/解析与存储 ============

(defun @layer:vp-encode (pairs / res p)
  "把 (图层名 . 状态) 对列表编码为 图层=状态|... 字符串"
  "字符串"
  "(@layer:vp-encode '((\"A\" . \"FREEZE\")))"
  (setq res "")
  (foreach p pairs
    (setq res (strcat res (car p) "=" (cdr p) "|")))
  res)

(defun @layer:vp-chunks (str / res cur rest i p)
  "把编码串按 | 切成每段不超过 200 字符的片段（xdata 1000 长度限制）"
  "字符串表"
  "(@layer:vp-chunks \"A=on|B=off|\")"
  (setq res nil cur "" rest str)
  (while (setq i (vl-string-search "|" rest))
    (setq p (substr rest 1 (1+ i))
          rest (substr rest (+ i 2)))
    (if (> (strlen (strcat cur p)) 200)
        (progn
          (if (/= cur "") (setq res (cons cur res)))
          (setq cur p))
        (setq cur (strcat cur p))))
  (setq cur (strcat cur rest))
  (if (/= cur "") (setq res (cons cur res)))
  (reverse res))

(defun @layer:vp-parse (str / res x kv nm st)
  "把 图层=状态|... 字符串解析为 (图层名 . 状态) 对列表"
  "对列表"
  "(@layer:vp-parse \"A=on|B=freeze|\")"
  (setq res nil)
  (foreach x (@layer:vp-split str "|")
    (if (vl-string-search "=" x)
        (progn
          (setq kv (@layer:vp-split x "="))
          (setq nm (if (car kv) (vl-string-trim " " (car kv)) nil)
                st (if (cadr kv) (vl-string-trim " " (cadr kv)) nil))
          (if (and nm st (/= nm ""))
              (setq res (cons (cons nm (strcase st)) res))))))
  (reverse res))

;; 视口状态内存兜底（ZWCAD 的 VIEWPORT 可能不接受 xdata）
(setq *layer:vp-store* nil)

(defun @layer:vp-store-put (vport str / k)
  "把编码串记到内存表（按视口句柄覆盖）"
  "t 或 nil"
  "(@layer:vp-store-put vport \"A=FREEZE|\")"
  (setq k (@layer:vp-handle vport))
  (if (null k)
      nil
      (progn
        (setq *layer:vp-store*
              (cons (cons k str)
                    (vl-remove-if (function (lambda (p) (= (car p) k)))
                                  *layer:vp-store*)))
        t)))

(defun @layer:vp-store-get (vport / k rec)
  "从内存表按视口句柄取编码串"
  "字符串或 nil"
  "(@layer:vp-store-get vport)"
  (setq k (@layer:vp-handle vport))
  (if (null k)
      nil
      (progn
        (setq rec (assoc k *layer:vp-store*))
        (if rec (cdr rec) nil))))

(defun @layer:vp-xdata-save (vport str / app old ed newx chunks oldx rest)
  "把编码串分块写入视口 xdata（APPID LAYERVP），失败静默返回 nil"
  "t 或 nil"
  "(@layer:vp-xdata-save vport \"A=FREEZE|\")"
  (setq app "LAYERVP")
  (vl-catch-all-apply 'regapp (list app))
  (setq old (vl-catch-all-apply 'entget (list vport '("*"))))
  (if (vl-catch-all-error-p old)
      nil
      (progn
        (setq ed old)
        ;; 去掉旧的 -3 中 LAYERVP 段，保留其它应用 xdata
        (if (setq oldx (assoc -3 ed))
            (progn
              (setq rest nil)
              (foreach x (cdr oldx)
                (if (/= (car x) app)
                    (setq rest (cons x rest))))
              (setq rest (reverse rest))
              (setq ed (vl-remove oldx ed))))
        (if (/= str "")
            (progn
              (setq chunks (@layer:vp-chunks str))
              (setq newx (list app))
              (foreach x chunks
                (setq newx (append newx (list (cons 1000 x)))))
              (setq rest (append rest (list newx)))))
        (if rest
            (setq ed (append ed (list (cons -3 rest)))))
        (setq newx (vl-catch-all-apply 'entmod (list ed)))
        (if (vl-catch-all-error-p newx) nil t))))

(defun @layer:vp-xdata-get (vport / app ed rec str x)
  "从视口 xdata 读取编码串"
  "字符串或 nil"
  "(@layer:vp-xdata-get vport)"
  (setq app "LAYERVP")
  (setq ed (vl-catch-all-apply 'entget (list vport '("*"))))
  (if (vl-catch-all-error-p ed)
      nil
      (progn
        (setq rec (cdr (assoc -3 ed)))
        (setq rec (assoc app rec))
        (if (null rec)
            nil
            (progn
              (setq str "")
              (foreach x (cdr rec)
                (if (= 1000 (car x))
                    (setq str (strcat str (cdr x)))))
              (if (/= str "") str nil))))))

;; ============ VPLAYER 视口冻结/解冻 ============

(defun @layer:vp-cmd (vport mode layers / layout old-ctab old-cv old-echo ss laystr r)
  "内部：调用 VPLAYER 在指定视口冻结(mode=F)/解冻(mode=T)图层"
  "t 或 nil"
  "(@layer:vp-cmd vport \"F\" '(\"WALL\"))"
  (if (or (null layers) (null (@layer:vp-p vport)))
      nil
      (progn
        (setq layout (cdr (assoc 410 (entget vport)))
              old-ctab (getvar "ctab")
              old-cv (getvar "cvport")
              laystr (@layer:vp-join layers ",")
              ss (ssadd))
        (if layout
            (progn
              (setq old-echo (getvar "cmdecho"))
              (setvar "cmdecho" 0)
              (vl-catch-all-apply 'setvar (list "ctab" layout))
              (if (/= (getvar "cvport") 1)
                  (vl-catch-all-apply 'setvar (list "cvport" 1)))
              (ssadd vport ss)
              (setq r (vl-catch-all-apply
                       'command
                       (list "_.VPLAYER" mode laystr "_S" ss "" "")))
              (if (and old-cv (/= old-cv (getvar "cvport")))
                  (vl-catch-all-apply 'setvar (list "cvport" old-cv)))
              (vl-catch-all-apply 'setvar (list "cmdecho" old-echo))
              (setq res (if (vl-catch-all-error-p r) nil t))))
        (if (and old-ctab (/= old-ctab (getvar "ctab")))
            (vl-catch-all-apply 'setvar (list "ctab" old-ctab)))
        res)))

(defun @layer:ai-vp-freeze (vport layers / lst vps res v)
  "AI 入口：在指定视口内冻结图层（VPLAYER，只影响该视口）"
  "处理成功的视口 ename 表，失败返回 nil"
  "(@layer:ai-vp-freeze vport '(\"WALL\"))"
  (setq vps (@layer:vp-ename-list vport))
  (setq lst (@layer:vp-layer-names layers))
  (if (or (null vps) (null lst))
      (progn (princ "\n@layer:ai-vp-freeze: 参数无效") nil)
      (progn
        (foreach v vps
          (if (and (@layer:vp-p v) (@layer:vp-cmd v "F" lst))
              (setq res (cons v res))))
        (princ (strcat "\n已在 " (itoa (length res))
                       " 个视口冻结 " (itoa (length lst)) " 个图层"))
        (if res (reverse res) nil))))

(defun @layer:ai-vp-thaw (vport layers / lst vps res v)
  "AI 入口：在指定视口内解冻图层（VPLAYER，只影响该视口）"
  "处理成功的视口 ename 表，失败返回 nil"
  "(@layer:ai-vp-thaw vport '(\"WALL\"))"
  (setq vps (@layer:vp-ename-list vport))
  (setq lst (@layer:vp-layer-names layers))
  (if (or (null vps) (null lst))
      (progn (princ "\n@layer:ai-vp-thaw: 参数无效") nil)
      (progn
        (foreach v vps
          (if (and (@layer:vp-p v) (@layer:vp-cmd v "T" lst))
              (setq res (cons v res))))
        (princ (strcat "\n已在 " (itoa (length res))
                       " 个视口解冻 " (itoa (length lst)) " 个图层"))
        (if res (reverse res) nil))))

;; ============ 视口图层状态保存/查询/恢复 ============

(defun @layer:vp-set-layer-on (name on / lay r obj)
  "内部：按图层名设置开关状态（失败返回 nil）"
  "图层名或 nil"
  "(@layer:vp-set-layer-on \"A\" nil)"
  (vlax-for obj (std:layers)
    (if (= (strcase (vla-get-name obj)) (strcase name))
        (setq lay obj)))
  (if lay
      (progn
        (setq r (vl-catch-all-apply
                 'vla-put-layeron
                 (list lay (if on :vlax-true :vlax-false))))
        (if (vl-catch-all-error-p r) nil name))
      nil))

(defun @layer:vp-apply-pairs (vport pairs / frz thw on off p nm st res)
  "内部：把对列表应用到视口：freeze/thaw 走 VPLAYER，on/off 改图层表"
  "已应用对列表，失败返回 nil"
  "(@layer:vp-apply-pairs vport '((\"A\" . \"FREEZE\")))"
  (if (null pairs)
      nil
      (progn
        (foreach p pairs
          (setq nm (car p) st (strcase (cdr p)))
          (cond
           ((= st "FREEZE")
            (if (tblobjname "LAYER" nm) (setq frz (cons nm frz))))
           ((= st "THAW")
            (if (tblobjname "LAYER" nm) (setq thw (cons nm thw))))
           ((= st "ON")
            (if (tblobjname "LAYER" nm) (setq on (cons nm on))))
           ((= st "OFF")
            (if (tblobjname "LAYER" nm) (setq off (cons nm off))))))
        (if frz (@layer:vp-cmd vport "F" (reverse frz)))
        (if thw (@layer:vp-cmd vport "T" (reverse thw)))
        (foreach nm (reverse on)
          (if (@layer:vp-set-layer-on nm t)
              (setq res (cons (cons nm "ON") res))))
        (foreach nm (reverse off)
          (if (@layer:vp-set-layer-on nm nil)
              (setq res (cons (cons nm "OFF") res))))
        ;; 保持输入顺序返回有效项
        (foreach p pairs
          (if (and (tblobjname "LAYER" (car p))
                   (member (strcase (cdr p)) '("ON" "OFF" "FREEZE" "THAW")))
              (setq res (cons (cons (car p) (strcase (cdr p))) res))))
        (if res (reverse res) nil))))

(defun @layer:ai-vplayer (vport layers-state / vps lst pairs x nm st v sub res enc)
  "AI 入口：设置视口图层状态并保存到视口 xdata(APPID LAYERVP)，同时立即应用。
   vport 为视口 ename（或 ename 表/选择集）；layers-state 为 (图层名 . 状态) 对列表
   或 (\"图层\" \"状态\") 两元素表，状态取 on/off/freeze/thaw。
   freeze/thaw 通过 VPLAYER 只作用于该视口；on/off 作用于图层表。
   返回已应用 (图层名 . 状态) 对列表，失败返回 nil。
   示例: (@layer:ai-vplayer vport '((\"WALL\" . \"freeze\")))"
  "已应用 (图层名 . 状态) 对列表 / nil"
  "(@layer:ai-vplayer vport '((\"WALL\" . \"freeze\")))"
  (setq vps (@layer:vp-ename-list vport))
  (if (eq 'str (type layers-state))
      (setq lst (@layer:vp-parse layers-state))
      (setq lst (if (listp layers-state) layers-state (list layers-state))))
  (setq pairs nil)
  (foreach x lst
    (setq nm (if (listp x) (car x) nil)
          st (cond ((and (listp x) (eq 'str (type (cdr x)))) (cdr x))
                   ((and (listp x) (listp (cdr x)) (cadr x)) (cadr x))
                   (t nil)))
    (if (and (eq 'str (type nm)) (eq 'str (type st))
             (tblobjname "LAYER" nm)
             (member (strcase st) '("ON" "OFF" "FREEZE" "THAW")))
        (setq pairs (cons (cons nm (strcase st)) pairs))))
  (setq pairs (reverse pairs))
  (if (or (null vps) (null pairs))
      (progn
        (princ "\n@layer:ai-vplayer: 参数无效(需要视口和 (\"图层\" . \"freeze\") 形式状态表)")
        nil)
      (progn
        (setq enc (@layer:vp-encode pairs))
        (foreach v vps
          (if (@layer:vp-p v)
              (progn
                (@layer:vp-store-put v enc)
                (@layer:vp-xdata-save v enc)
                (setq sub (@layer:vp-apply-pairs v pairs))
                (if sub (setq res (cons (cons v sub) res))))))
        (princ (strcat "\n已对视口应用 " (itoa (length pairs)) " 个图层状态"))
        (if res
            (if (cdr res)
                res
                (cdar res))
            nil))))

(defun @layer:ai-vplayer-query (vport / vps v str ed rec)
  "AI 入口：读取视口上已保存的图层状态"
  "(图层名 . 状态) 对列表 / nil"
  "(@layer:ai-vplayer-query vport)"
  (setq vps (@layer:vp-ename-list vport))
  (if (or (null vps) (not (@layer:vp-p (car vps))))
      (progn (princ "\n@layer:ai-vplayer-query: 参数不是视口") nil)
      (progn
        (setq v (car vps))
        (setq str (@layer:vp-store-get v))
        (if (null str)
            (setq str (@layer:vp-xdata-get v)))
        (if str (@layer:vp-parse str) nil))))

(defun @layer:ai-vplayer-apply (vport / vps v pairs res)
  "AI 入口：把视口上已保存的图层状态应用到该视口"
  "已应用 (图层名 . 状态) 对列表 / nil"
  "(@layer:ai-vplayer-apply vport)"
  (setq vps (@layer:vp-ename-list vport))
  (if (or (null vps) (not (@layer:vp-p (car vps))))
      (progn (princ "\n@layer:ai-vplayer-apply: 参数不是视口") nil)
      (progn
        (setq v (car vps))
        (setq pairs (@layer:ai-vplayer-query v))
        (if (null pairs)
            (progn (princ "\n该视口没有已保存的图层状态") nil)
            (progn
              (setq res (@layer:vp-apply-pairs v pairs))
              (princ (strcat "\n已应用 " (itoa (length res)) " 个图层状态"))
              res)))))

(defun @layer:ai-vplayer-match (src-vport dst-vports / src pairs vps v res)
  "AI 入口：把源视口的图层状态复制到目标视口并应用"
  "目标视口套用成功列表，失败返回 nil"
  "(@layer:ai-vplayer-match src dst)"
  (setq src (@layer:vp-ename-list src-vport))
  (setq vps (@layer:vp-ename-list dst-vports))
  (if (or (null src) (null vps) (not (@layer:vp-p (car src))))
      (progn (princ "\n@layer:ai-vplayer-match: 参数无效") nil)
      (progn
        (setq pairs (@layer:ai-vplayer-query (car src)))
        (if (null pairs)
            (progn (princ "\n源视口没有已保存的图层状态") nil)
            (progn
              (foreach v vps
                (if (and (@layer:vp-p v)
                         (not (equal v (car src))))
                    (progn
                      (@layer:vp-store-put v (@layer:vp-encode pairs))
                      (@layer:vp-xdata-save v (@layer:vp-encode pairs))
                      (if (@layer:vp-apply-pairs v pairs)
                          (setq res (cons v res))))))
              (princ (strcat "\n已刷 " (itoa (length res)) " 个视口图层状态"))
              (if res (reverse res) nil))))))

;; ============ 交互入口 ============

(defun @layer:vplayer-freeze (/ res ss vp names str)
  "交互：选择视口并输入要冻结的图层名(逗号分隔)"
  "冻结结果 / nil"
  "(@layer:vplayer-freeze)"
  (setq ss (ssget '((0 . "VIEWPORT"))))
  (if ss
      (progn
        (setq vp (ssname ss 0))
        (setq str (getstring t "\n要冻结的图层名(逗号分隔): "))
        (setq names (@layer:vp-split str ","))
        (if names
            (progn
              (command "_.UNDO" "Begin")
              (setq res (@layer:ai-vp-freeze vp names))
              (command "_.UNDO" "End")
              res)
            (princ "\n未输入图层名"))))
  (princ))

(defun @layer:vplayer-thaw (/ res ss vp names str)
  "交互：选择视口并输入要解冻的图层名(逗号分隔)"
  "解冻结果 / nil"
  "(@layer:vplayer-thaw)"
  (setq ss (ssget '((0 . "VIEWPORT"))))
  (if ss
      (progn
        (setq vp (ssname ss 0))
        (setq str (getstring t "\n要解冻的图层名(逗号分隔): "))
        (setq names (@layer:vp-split str ","))
        (if names
            (progn
              (command "_.UNDO" "Begin")
              (setq res (@layer:ai-vp-thaw vp names))
              (command "_.UNDO" "End")
              res)
            (princ "\n未输入图层名"))))
  (princ))

(defun @layer:vplayer (/ res ss vp str)
  "交互：选择视口并输入图层状态(A=freeze|B=thaw|C=off)，保存并应用到视口"
  "应用结果 / nil"
  "(@layer:vplayer)"
  (setq ss (ssget '((0 . "VIEWPORT"))))
  (if ss
      (progn
        (setq vp (ssname ss 0))
        (setq str (getstring t
                           "\n图层状态(如 A=freeze|B=thaw|C=on|D=off): "))
        (if (/= str "")
            (progn
              (command "_.UNDO" "Begin")
              (setq res (@layer:ai-vplayer vp str))
              (command "_.UNDO" "End")
              res)
            (princ "\n未输入图层状态"))))
  (princ))

(defun @layer:vplayer-match (/ res src dst)
  "交互：点选源视口，再框选目标视口，把源视口图层状态刷到目标视口"
  "目标视口列表 / nil"
  "(@layer:vplayer-match)"
  (setq src (ssget "_:S:E" '((0 . "VIEWPORT"))))
  (if src
      (progn
        (setq dst (ssget '((0 . "VIEWPORT"))))
        (if dst
            (progn
              (command "_.UNDO" "Begin")
              (setq res (@layer:ai-vplayer-match (ssname src 0) dst))
              (command "_.UNDO" "End")
              res)
            (princ "\n未选择目标视口"))))
  (princ))
