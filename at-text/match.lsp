;;; ============================================================
;;; at-text/match.lsp — 文字匹配（复现 iMini mini_match_text_* 六个命令）
;;; 单维匹配：字高 / 样式 / 内容 / 角度 / X / Y
;;; 与 painter.lsp 的"综合格式刷"互补：这里只改一个属性。
;;; AI 入口：@text:ai-match-height / -style / -content / -angle / -x / -y
;;; ============================================================

(@:add-menus
  '(("文字匹配"
     ("匹配字高" "MATCHTH")
     ("匹配样式" "MATCHTS")
     ("匹配内容" "MATCHTC")
     ("匹配角度" "MATCHTA")
     ("匹配 X" "MATCHTX")
     ("匹配 Y" "MATCHTY"))))

;;; ---------------------------------------------------------------
;;; 基础
;;; ---------------------------------------------------------------

(defun @text:match-textp (en / typ)
  "内部：是否为可匹配的文字类图元（TEXT/MTEXT/ATTRIB/ATTDEF）。"
  "T 或 nil"
  "(@text:match-textp (car (entsel)))"
  (setq typ (if en (entity:getdxf en 0) nil))
  (if (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF")) T nil))

(defun @text:match-ents (x / res)
  "内部：把 图元/图元表/选择集 规范化为图元表。"
  "图元表或 nil"
  "(@text:match-ents (ssget))"
  (cond
    ((null x) nil)
    ((= (type x) 'pickset) (pickset:to-list x))
    ((p:enamep x) (list x))
    ((listp x) x)
    (t nil)))

(defun @text:match-inspt (en / p)
  "内部：取文字插入点（有对齐点 11 时优先）。"
  "点表或 nil"
  "(@text:match-inspt (car (entsel)))"
  (setq p (entity:getdxf en 11))
  (if (and p (listp p) (> (distance p '(0.0 0.0 0.0)) 0.0001))
      p
      (entity:getdxf en 10)))

(defun @text:match-shift (en axis delta / p new)
  "内部：沿 X/Y 平移文字的 10/11 组码（保持对齐关系）。"
  "图元"
  "(@text:match-shift (car (entsel)) \"x\" 100.0)"
  (foreach code '(10 11)
    (setq p (entity:getdxf en code))
    (if (and p (listp p))
        (progn
          (setq new (if (= axis "x")
                        (list (+ (car p) delta) (cadr p) (caddr p))
                        (list (car p) (+ (cadr p) delta) (caddr p))))
          (entity:putdxf en code new))))
  en)

(defun @text:match-put (src targets code / val res)
  "内部：把源图元的 DXF 组码值复制到目标文字。"
  "图元表"
  "(@text:match-put src (ssget) 40)"
  (setq val (entity:getdxf src code))
  (setq res nil)
  (foreach en (@text:match-ents targets)
    (if (and val (@text:match-textp en))
        (progn
          (entity:putdxf en code val)
          (setq res (cons en res)))))
  (reverse res))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun @text:ai-match-height (src targets)
  "AI 入口：把目标的字高改成与源文字一致，返回被修改的图元表。
  src: 源文字；targets: 目标文字（图元/图元表/选择集）。
  示例: (@text:ai-match-height (car (entsel)) (ssget))"
  "图元表"
  "(@text:ai-match-height src (ssget))"
  (if (@text:match-textp src) (@text:match-put src targets 40) nil))

(defun @text:ai-match-style (src targets)
  "AI 入口：把目标的文字样式改成与源文字一致，返回被修改的图元表。"
  "图元表"
  "(@text:ai-match-style src (ssget))"
  (if (@text:match-textp src) (@text:match-put src targets 7) nil))

(defun @text:ai-match-content (src targets)
  "AI 入口：把目标的内容改成与源文字一致（MTEXT 含格式码），返回被修改的图元表。"
  "图元表"
  "(@text:ai-match-content src (ssget))"
  (if (@text:match-textp src) (@text:match-put src targets 1) nil))

(defun @text:ai-match-angle (src targets)
  "AI 入口：把目标的旋转角改成与源文字一致（弧度），返回被修改的图元表。"
  "图元表"
  "(@text:ai-match-angle src (ssget))"
  (if (@text:match-textp src) (@text:match-put src targets 50) nil))

(defun @text:ai-match-x (src targets / sx tx res)
  "AI 入口：把目标文字平移到与源文字相同的 X 坐标（保持 Y 与对齐），返回被修改的图元表。"
  "图元表"
  "(@text:ai-match-x src (ssget))"
  (if (null (@text:match-textp src))
      nil
      (progn
        (setq sx (car (@text:match-inspt src)))
        (foreach en (@text:match-ents targets)
          (if (and sx (@text:match-textp en))
              (progn
                (setq tx (car (@text:match-inspt en)))
                (if (and tx (/= (abs (- sx tx)) 0.0))
                    (progn
                      (@text:match-shift en "x" (- sx tx))
                      (setq res (cons en res)))))))
        (reverse res))))

(defun @text:ai-match-y (src targets / sy ty res)
  "AI 入口：把目标文字平移到与源文字相同的 Y 坐标（保持 X 与对齐），返回被修改的图元表。"
  "图元表"
  "(@text:ai-match-y src (ssget))"
  (if (null (@text:match-textp src))
      nil
      (progn
        (setq sy (cadr (@text:match-inspt src)))
        (foreach en (@text:match-ents targets)
          (if (and sy (@text:match-textp en))
              (progn
                (setq ty (cadr (@text:match-inspt en)))
                (if (and ty (/= (abs (- sy ty)) 0.0))
                    (progn
                      (@text:match-shift en "y" (- sy ty))
                      (setq res (cons en res)))))))
        (reverse res))))

;;; ---------------------------------------------------------------
;;; 交互命令
;;; ---------------------------------------------------------------

(defun @text:match-cmd (mode / src ss)
  "内部：匹配命令驱动。mode: h/s/c/a/x/y。"
  "T"
  "(@text:match-cmd \"h\")"
  (setq src (car (entsel "\n选择源文字: ")))
  (cond
    ((null src) (princ "\n未选择。"))
    ((not (@text:match-textp src)) (princ "\n源对象不是文字。"))
    (t
     (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,ATTDEF"))))
     (if ss
         (progn
           (cond
             ((= mode "h") (@text:ai-match-height src ss))
             ((= mode "s") (@text:ai-match-style src ss))
             ((= mode "c") (@text:ai-match-content src ss))
             ((= mode "a") (@text:ai-match-angle src ss))
             ((= mode "x") (@text:ai-match-x src ss))
             ((= mode "y") (@text:ai-match-y src ss)))
           (princ (strcat "\n已匹配 " (itoa (length (pickset:to-list ss))) " 个文字。"))))))
  (princ)
  T)

(defun c:matchth () "匹配字高：选源文字→选目标文字。" (@text:match-cmd "h"))
(defun c:matchts () "匹配样式：选源文字→选目标文字。" (@text:match-cmd "s"))
(defun c:matchtc () "匹配内容：选源文字→选目标文字。" (@text:match-cmd "c"))
(defun c:matchta () "匹配角度：选源文字→选目标文字。" (@text:match-cmd "a"))
(defun c:matchtx () "匹配 X 坐标：选源文字→选目标文字。" (@text:match-cmd "x"))
(defun c:matchty () "匹配 Y 坐标：选源文字→选目标文字。" (@text:match-cmd "y"))

(princ)
