;; edit-ext.lsp — 文字互换 / 属性文字刷新 / DCL 文字输入（公众号插件合集需求）
(vl-load-com)

(@:define-config '@text:input-layer "" "DCL 文字输入图层，空=当前层。")
(@:define-config '@text:input-height 2.5 "DCL 文字输入默认字高。")

(defun @text:ai-swap-text (e1 e2 / c1 c2)
  "AI 入口：交换两个文字图元的内容（TEXT/MTEXT/ATTRIB/TCH_TEXT），返回 T/nil。"
  "T 或 nil"
  "(@text:ai-swap-text (car (entsel)) (car (entsel)))"
  (if (and e1 e2
           (setq c1 (@text:entity-content e1))
           (setq c2 (@text:entity-content e2)))
      (if (and (@text:set-content e1 c2)
               (@text:set-content e2 c1))
          (progn (princ "\n已互换两个文字的内容。") t)
          nil)
      (progn (princ "\n文字图元无效或内容为空。") nil)))

(defun @text:ai-attr-refresh (ents / lst e typ name names res r)
  "AI 入口：按块名刷新属性文字（ATTSYNC，保留已填属性值，不重置为默认值），返回处理过的块名表。
ents: 图元/选择集/nil（nil=全图 INSERT）。"
  "字符串表或 nil"
  "(@text:ai-attr-refresh (ssget '((0 . \"INSERT\"))))"
  (setq lst (cond
              ((null ents)
               (pickset:to-list (ssget "_X" '((0 . "INSERT")))))
              ((= 'pickset (type ents)) (pickset:to-list ents))
              ((= 'ename (type ents)) (list ents))
              ((listp ents) ents)
              (t nil)))
  (foreach e lst
    (setq typ (entity:getdxf e 0))
    (if (= typ "INSERT")
        (progn
          (setq name (block:get-effectivename e))
          (if (and name (not (member name names)))
              (setq names (cons name names))))))
  (foreach name (reverse names)
    (setq r (vl-catch-all-apply
              (function (lambda ()
                          (command "_.ATTSYNC" "_N" name)))))
    (if (not (vl-catch-all-error-p r))
        (setq res (cons name res))))
  (if res
      (progn
        (princ (strcat "\n已刷新 " (itoa (length res)) " 个块定义的属性。"))
        (reverse res))
      (progn (princ "\n没有可刷新的块或 ATTSYNC 不可用。") nil)))

(defun @text:ai-text-input (content pt height layer / h e lay)
  "AI 入口：在 pt 插入单行文字，返回 ename。
content: 文字；pt: 插入点；height: 字高（nil 用配置）；layer: 图层（nil 用配置）。"
  "ename 或 nil"
  "(@text:ai-text-input \"说明文字\" '(0 0) 2.5 nil)"
  (if (or (null content) (= "" content) (null pt))
      (progn (princ "\n文字或插入点为空。") nil)
      (progn
        (setq h (if (numberp height) height (@:get-config '@text:input-height))
              lay (if (and (= 'str (type layer)) (/= layer ""))
                      layer
                      (@:get-config '@text:input-layer))
              lay (if (and (= 'str (type lay)) (/= lay ""))
                      lay
                      (getvar "CLAYER")))
        (setq e (entity:make-text
                  content (list (car pt) (cadr pt) 0.0) h 0 1.0 0 "LB"))
        (if e
            (progn
              (entity:putdxf e 8 lay)
              e)
            (progn (princ "\n文字创建失败。") nil)))))

(defun @text:text-input (/ dcl-tmp fp dclid re content h pt e)
  "DCL 面板输入文字并插入当前图。"
  "ename 或 nil"
  "(@text:text-input)"
  (@:prompt "文字输入：在对话框中输入文字与字高，确定后点取插入点。")
  (setq dcl-tmp (vl-filename-mktemp "txtin" nil ".dcl")
        fp (open dcl-tmp "w"))
  (foreach l
           '("txtin : dialog {"
             " label = \"@文字输入\";"
             " :edit_box { key=\"txt\"; label=\"文字\"; width=40; }"
             " :edit_box { key=\"h\"; label=\"字高\"; width=15; }"
             " ok_cancel;"
             "}")
    (write-line l fp))
  (close fp)
  (setq dclid (load_dialog dcl-tmp))
  (if (not (new_dialog "txtin" dclid))
      (progn
        (unload_dialog dclid)
        (vl-file-delete dcl-tmp)
        (princ "\n文字输入对话框加载失败。")
        nil)
      (progn
        (set_tile "h" (rtos (@:get-config '@text:input-height) 2 2))
        (action_tile "txt" "(setq content $value)")
        (action_tile "h" "(setq h (atof $value))")
        (action_tile "accept"
                     "(progn (setq content (get_tile \"txt\") h (atof (get_tile \"h\"))) (done_dialog 1))")
        (action_tile "cancel" "(done_dialog 0)")
        (setq re (start_dialog))
        (unload_dialog dclid)
        (vl-file-delete dcl-tmp)
        (if (= re 1)
            (progn
              (if (or (null content) (= "" content))
                  (progn (princ "\n文字为空。") nil)
                  (if (setq pt (getpoint "\n插入点: "))
                      (progn
                        (setq e (@text:ai-text-input
                                  content pt
                                  (if (numberp h) h nil) nil))
                        (if e (princ "\n已插入文字。"))
                        e)
                      nil)))
            nil))))

(defun @text:swap-text (/ e1 e2 c1 c2)
  "交互入口：依次点选两个文字，交换内容。"
  "T 或 nil"
  "(@text:swap-text)"
  (if (and (setq e1 (car (entsel "\n选择第一个文字: ")))
           (setq e2 (car (entsel "\n选择第二个文字: "))))
      (progn
        (command "_.UNDO" "Begin")
        (setq c1 (@text:entity-content e1)
              c2 (@text:entity-content e2))
        (if (and c1 c2
                 (@text:set-content e1 c2)
                 (@text:set-content e2 c1))
            (progn
              (command "_.UNDO" "End")
              (princ "\n已互换两个文字的内容。")
              t)
            (progn
              (command "_.UNDO" "End")
              (princ "\n互换失败。")
              nil)))
      (progn (princ "\n未选择两个文字。") nil)))

(defun @text:attr-refresh (/ ents res)
  "交互入口：选择块，按块名刷新属性文字（ATTSYNC）。"
  "字符串表或 nil"
  "(@text:attr-refresh)"
  (if (setq ents (ssget '((0 . "INSERT"))))
      (progn
        (setq res (@text:ai-attr-refresh (pickset:to-list ents)))
        (if res (princ "\n属性文字已刷新。"))
        res)
      (progn (princ "\n未选择块。") nil)))

(defun c:tswap ()
  "命令入口：文字互换。"
  (@text:swap-text)
  (princ))

(defun c:attrref ()
  "命令入口：属性文字刷新。"
  (@text:attr-refresh)
  (princ))

(defun c:txin ()
  "命令入口：DCL 文字输入。"
  (@text:text-input)
  (princ))
