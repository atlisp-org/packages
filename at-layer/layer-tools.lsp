;;; ============================================================
;;; at-layer/layer-tools.lsp — 图层"连击"命令（复现 iMini layeroff/on/frz/
;;; thaw/lck/ulk/iso/lckiso/cur 系列）
;;; 特点：命令不退出，点一个实体处理它所在的层，可连续点；ESC 结束。
;;; 选项：A 全部（关/冻/锁）、Z 反向全部（开/解冻/解锁）、S 状态切换、
;;;       Q 嵌套选择、U 撤销上一步。
;;; AI 入口：@layer:ai-freeze / ai-thaw / ai-layer-current / ai-lock-others
;;;          / ai-off-all / ai-on-all / ai-free-all
;;; ============================================================

(@:add-menus
  '(("图层连击"
     ("关层(连击)" "SLLAYOFF")
     ("开层" "SLLAYON")
     ("冻结层(连击)" "SLLAYFRZ")
     ("解冻层" "SLLAYTHW")
     ("锁层(连击)" "SLLAYLCK")
     ("解锁层(连击)" "SLLAYULK")
     ("只显示所选层" "SLLAYISO")
     ("锁定其它层" "SLLAYLCKISO")
     ("设为当前层" "SLLAYCUR")
     ("全部图层关闭" "SLLAYOFFALL")
     ("全部图层打开" "SLLAYONALL")
     ("全部解冻解锁" "SLLAYFREEALL"))))

;;; ---------------------------------------------------------------
;;; 基础：取图层对象 / 设置状态
;;; ---------------------------------------------------------------

(defun @layer:obj (name / lays)
  "内部：按名称取图层对象，不存在返回 nil。"
  "VLA 对象或 nil"
  "(@layer:obj \"0\")"
  (setq lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object))))
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-item (list lays name))))
      (vla-item lays name)
      nil))

(defun @layer:set-freeze (name frz / lay r)
  "内部：设置图层冻结状态（以图层名，失败返回 nil）。"
  "图层名或 nil"
  "(@layer:set-freeze \"WALL\" T)"
  (if (setq lay (@layer:obj name))
      (progn
        (setq r (vl-catch-all-apply 'vla-put-freeze (list lay (if frz :vlax-true :vlax-false))))
        (if (vl-catch-all-error-p r) nil name))
      nil))

(defun @layer:set-lock (name lock / lay r)
  "内部：设置图层锁定状态（以图层名，失败返回 nil）。"
  "图层名或 nil"
  "(@layer:set-lock \"WALL\" T)"
  (if (setq lay (@layer:obj name))
      (progn
        (setq r (vl-catch-all-apply 'vla-put-lock (list lay (if lock :vlax-true :vlax-false))))
        (if (vl-catch-all-error-p r) nil name))
      nil))

(defun @layer:thaw-one (name / r)
  "内部：解冻并打开一个图层。"
  "图层名或 nil"
  "(@layer:thaw-one \"WALL\")"
  (@layer:set-freeze name nil)
  (@layer:set-layer-on (@layer:obj name) T)
  name)

(defun @layer:layers-all (/ lays res)
  "内部：取图中全部图层名。"
  "图层名列表"
  "(@layer:layers-all)"
  (vlax-for lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
    (setq res (cons (vla-get-name lays) res)))
  (reverse res))

;;; ---------------------------------------------------------------
;;; 状态快照（撤销上一步用）
;;; ---------------------------------------------------------------

(defun @layer:snapshot (/ lays res lay)
  "内部：记录全部图层的 (名 开 冻结 锁定) 状态。"
  "状态表"
  "(@layer:snapshot)"
  (vlax-for lay (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
    (setq res (cons (list (vla-get-name lay)
                          (if (= :vlax-true (vla-get-layeron lay)) T nil)
                          (if (= :vlax-true (vla-get-freeze lay)) T nil)
                          (if (= :vlax-true (vla-get-lock lay)) T nil))
                    res)))
  (reverse res))

(defun @layer:restore-snapshot (snap / rec lay)
  "内部：恢复 @layer:snapshot 记录的状态。"
  "T"
  "(@layer:restore-snapshot (@layer:snapshot))"
  (foreach rec snap
    (if (setq lay (@layer:obj (car rec)))
        (progn
          (vl-catch-all-apply 'vla-put-layeron (list lay (if (cadr rec) :vlax-true :vlax-false)))
          (vl-catch-all-apply 'vla-put-freeze (list lay (if (caddr rec) :vlax-true :vlax-false)))
          (vl-catch-all-apply 'vla-put-lock (list lay (if (cadddr rec) :vlax-true :vlax-false))))))
  T)

;;; ---------------------------------------------------------------
;;; 动作
;;; ---------------------------------------------------------------

(defun @layer:apply-mode (mode ents / res en lay clay)
  "内部：对实体所在层执行动作，返回受影响的层名表。
  mode: off/on/frz/thaw/lck/ulk/cur/iso/lckiso。"
  "层名列表"
  "(@layer:apply-mode \"off\" (pickset:to-list (ssget)))"
  (setq clay (strcase (getvar "clayer")))
  (cond
    ((= mode "cur")
     (if (and ents (setq lay (cdr (assoc 8 (entget (car ents))))))
         (progn (setvar "clayer" lay) (list lay))
         nil))
    ((member mode '("iso" "lckiso"))
     (if (null ents)
         nil
         (progn
           (foreach en ents
             (setq lay (cdr (assoc 8 (entget en))))
             (if (and lay (not (member lay res))) (setq res (cons lay res))))
           (foreach lay (@layer:layers-all)
             (cond
               ((member lay res)
                (if (= mode "iso")
                    (progn (@layer:set-layer-on (@layer:obj lay) T) (@layer:set-freeze lay nil))
                    (progn (@layer:set-lock lay nil) (@layer:set-layer-on (@layer:obj lay) T))))
               ((= mode "iso")
                (if (/= (strcase lay) clay)
                    (@layer:set-layer-on (@layer:obj lay) nil)))
               (t
                (if (/= (strcase lay) clay) (@layer:set-lock lay T)))))
           (if (= mode "iso")
               (progn
                 (setvar "clayer" (car res))
                 (princ (strcat "\n其它层已关闭（当前层 " (car res) "）。"))))
           (reverse res))))
    (t
     (foreach en ents
       (setq lay (cdr (assoc 8 (entget en))))
       (if (and lay (not (member lay res)))
           (progn
             (setq res (cons lay res))
             (cond
               ((= mode "off") (@layer:set-layer-on (@layer:obj lay) nil))
               ((= mode "on") (@layer:set-layer-on (@layer:obj lay) T))
               ((= mode "frz") (@layer:set-freeze lay T))
               ((= mode "thaw") (@layer:thaw-one lay))
               ((= mode "lck") (@layer:set-lock lay T))
               ((= mode "ulk") (@layer:set-lock lay nil))))))
     (reverse res))))

(defun @layer:global-action (mode / clay res lay)
  "内部：全部图层执行动作（off/frz/lck/on/thaw/ulk）。"
  "层名列表"
  "(@layer:global-action \"off\")"
  (setq clay (strcase (getvar "clayer")))
  (foreach lay (@layer:layers-all)
    (cond
      ((= mode "off") (@layer:set-layer-on (@layer:obj lay) nil) (setq res (cons lay res)))
      ((= mode "on") (@layer:set-layer-on (@layer:obj lay) T) (setq res (cons lay res)))
      ((= mode "frz") (if (/= (strcase lay) clay)
                          (progn (@layer:set-freeze lay T) (setq res (cons lay res)))))
      ((= mode "thaw") (@layer:thaw-one lay) (setq res (cons lay res)))
      ((= mode "lck") (@layer:set-lock lay T) (setq res (cons lay res)))
      ((= mode "ulk") (@layer:set-lock lay nil) (setq res (cons lay res)))))
  (reverse res))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun @layer:ai-freeze (ents)
  "AI 入口：冻结选中实体所在的图层，返回层名表。"
  "层名列表或 nil"
  "(@layer:ai-freeze (pickset:to-list (ssget)))"
  (@layer:apply-mode "frz" (@layer:ents-ify ents)))

(defun @layer:ai-thaw (names)
  "AI 入口：解冻指定图层（层名或层名表），返回成功解冻的层名表。"
  "层名列表或 nil"
  "(@layer:ai-thaw '(\"WALL\" \"DIM\"))"
  (setq names (if (eq 'str (type names)) (list names) names))
  (vl-remove nil (mapcar (function (lambda (n) (@layer:thaw-one n))) names)))

(defun @layer:ai-layer-current (ent)
  "AI 入口：把实体所在的层设为当前层，返回层名或 nil。"
  "层名或 nil"
  "(@layer:ai-layer-current (car (entsel)))"
  (car (@layer:apply-mode "cur" (@layer:ents-ify ent))))

(defun @layer:ai-lock-others (ent)
  "AI 入口：只解锁实体所在的层，锁定其它所有层，返回层名表。"
  "层名列表或 nil"
  "(@layer:ai-lock-others (car (entsel)))"
  (@layer:apply-mode "lckiso" (@layer:ents-ify ent)))

(defun @layer:ai-off-all ()
  "AI 入口：关闭全部图层（当前层也关），返回层名表。"
  "层名列表"
  "(@layer:ai-off-all)"
  (@layer:global-action "off"))

(defun @layer:ai-on-all ()
  "AI 入口：打开全部图层，返回层名表。"
  "层名列表"
  "(@layer:ai-on-all)"
  (@layer:global-action "on"))

(defun @layer:ai-free-all (/ res)
  "AI 入口：全部解冻、解锁、打开（含视口解冻），返回层名表。"
  "层名列表"
  "(@layer:ai-free-all)"
  (setq res (@layer:global-action "thaw"))
  (@layer:global-action "ulk")
  (@layer:global-action "on")
  res)

;;; ---------------------------------------------------------------
;;; 连击命令
;;; ---------------------------------------------------------------

(setq @layer:*chain-prompts*
      '(("off" . "选择实体并关闭它所在的层")
        ("on" . "选择实体并打开它所在的层")
        ("frz" . "选择实体并冻结它所在的层")
        ("thaw" . "选择实体并解冻它所在的层")
        ("lck" . "选择实体并锁定它所在的层")
        ("ulk" . "选择实体并解锁它所在的层")
        ("cur" . "选择实体并把它的层设为当前层")
        ("iso" . "选择实体，只显示它所在的层")
        ("lckiso" . "选择实体，锁定其它所有层")))

(setq @layer:*chain-state* nil)

(defun @layer:chain (mode / done kw ent ents snap names n)
  "内部：图层连击驱动（mode 见 @layer:*chain-prompts*），返回受影响层名表。"
  "层名列表"
  "(@layer:chain \"off\")"
  (setq done nil n 0 @layer:*chain-state* nil)
  (while (not done)
    (if (member mode '("iso" "lckiso" "cur"))
        (progn
          (setq kw (entsel (strcat "\n" (cdr (assoc mode @layer:*chain-prompts*))
                                   "：<退出>")))
          (if (and kw (= (type kw) 'list))
              (progn
                (setq names (@layer:apply-mode mode (list (car kw))))
                (princ (strcat "\n已处理 " (if names (car names) "") "。"))))
          (setq done t))
        (progn
          (initget (if (> n 0) "A Z S Q U" "A Z S Q"))
          (setq kw (entsel
                    (strcat "\n" (cdr (assoc mode @layer:*chain-prompts*))
                            "[全部(A)/反向(Z)"
                            (if (member mode '("off" "frz" "lck" "on" "thaw" "ulk"))
                                "/切换(S)" "")
                            "/嵌套(Q)"
                            (if (> n 0) "/撤销(U)" "") "]：")))
          (cond
            ((null kw) (setq done t))
            ((= (type kw) 'str)
             (setq kw (strcase kw))
             (cond
               ((= kw "A") (setq names (@layer:global-action mode)))
               ((= kw "Z")
                (setq names (@layer:global-action
                             (cdr (assoc mode '(("off" . "on") ("on" . "off")
                                                ("frz" . "thaw") ("thaw" . "frz")
                                                ("lck" . "ulk") ("ulk" . "lck")))))))
               ((= kw "S")
                (setq mode (cdr (assoc mode
                                       '(("off" . "on") ("on" . "off")
                                         ("frz" . "thaw") ("thaw" . "frz")
                                         ("lck" . "ulk") ("ulk" . "lck")))))
                (princ (strcat "\n切换为：" (cdr (assoc mode @layer:*chain-prompts*))))
                (setq names nil))
               ((= kw "Q")
                (if (setq ents (ssget))
                    (progn
                      (setq snap (@layer:snapshot))
                      (setq names (@layer:apply-mode mode (pickset:to-list ents)))
                      (setq @layer:*chain-state* (cons snap @layer:*chain-state*))
                      (setq n (1+ n)))))
               ((= kw "U")
                (if @layer:*chain-state*
                    (progn
                      (@layer:restore-snapshot (car @layer:*chain-state*))
                      (setq @layer:*chain-state* (cdr @layer:*chain-state*))
                      (setq n (1- n))
                      (princ "\n已撤销上一步。")
                      (setq names nil)))))
             (if (and names (> n 0))
                 (princ (strcat "\n已处理 " (itoa (length names)) " 个层。")))
             (if (and names (= n 0) (member kw '("A" "Z")))
                 (progn (princ (strcat "\n已处理全部 " (itoa (length names)) " 个层。"))
                        (setq done t))))
            ((listp kw)
             (setq snap (@layer:snapshot))
             (setq names (@layer:apply-mode mode (list (car kw))))
             (setq @layer:*chain-state* (cons snap @layer:*chain-state*))
             (setq n (1+ n))
             (if names
                 (princ (strcat "\n层< " (car names) " >已处理。"))
                 (princ "\n该实体所在层未处理。")))
            (t (setq done t))))))
  (princ)
  T)

;; 连击命令（SL- 前缀避免与 Express Tools 的 LAYOFF/LAYFRZ 冲突）
(defun c:sllayoff () "连击关闭实体所在层。" (@layer:chain "off") (princ))
(defun c:sllayon () "连击打开实体所在层。" (@layer:chain "on") (princ))
(defun c:sllayfrz () "连击冻结实体所在层。" (@layer:chain "frz") (princ))
(defun c:sllaythw () "连击解冻实体所在层。" (@layer:chain "thaw") (princ))
(defun c:sllaylck () "连击锁定实体所在层。" (@layer:chain "lck") (princ))
(defun c:sllayulk () "连击解锁实体所在层。" (@layer:chain "ulk") (princ))
(defun c:sllaycur () "拾取实体，把它的层设为当前层。" (@layer:chain "cur") (princ))
(defun c:sllayiso () "拾取实体，只显示它所在的层。" (@layer:chain "iso") (princ))
(defun c:sllaylckiso () "拾取实体，锁定其它所有层。" (@layer:chain "lckiso") (princ))
(defun c:sllayoffall () "关闭全部图层。" (@layer:ai-off-all) (princ))
(defun c:sllayonall () "打开全部图层。" (@layer:ai-on-all) (princ))
(defun c:sllayfreeall () "全部解冻、解锁、打开。" (@layer:ai-free-all) (princ))

(princ)
