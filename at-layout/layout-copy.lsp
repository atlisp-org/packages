;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/layout-copy.lsp — MUCAD-P1-5 布局视口与排图变体补强
;;   - 跨文件布局复制（图框/文字/视口/模型图元 1:1）
;;   - 视口内定位模型 / 平移模型视图（只改 Target，不丢图元）
;;   - 视口比例匹配 / 图名块比例联动
;; 无交互入口统一 @layout:ai-*，失败返回 nil，只用 princ 提示。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(defun @layout:--lc-strip (dat / out p)
  "内部：去掉 entget 中不可 entmake 的句柄/属主/反应器组码。"
  (setq out nil)
  (foreach p dat
    (if (and (consp p)
             (not (member (car p) '(-1 5 330 360 102 67 410))))
        (setq out (cons p out))))
  (reverse out))

(defun @layout:--lc-make (dat layout / d2 e r)
  "内部：在 layout 下 entmake 一份图元 dxf（自动加 67/410）。"
  (setq d2 (append (@layout:--lc-strip dat)
                   (list (cons 67 1) (cons 410 layout))))
  (setq r (vl-catch-all-apply 'entmake (list d2)))
  (if (or (null r) (vl-catch-all-error-p r))
      nil
      (setq e (entlast))))

(defun @layout:--lc-vp-state (vp / obj r tgt state)
  "内部：读取视口完整状态（位置/比例/目标/锁定/显示/图层/xdata 状态）。"
  (setq tgt (cdr (assoc 12 (entget vp)))
        state (list (cons "center" (cdr (assoc 10 (entget vp))))
                    (cons "width" (cdr (assoc 40 (entget vp))))
                    (cons "height" (cdr (assoc 41 (entget vp))))
                    (cons "layer" (cdr (assoc 8 (entget vp))))
                    (cons "flags" (cdr (assoc 90 (entget vp))))
                    (cons "twist" (cdr (assoc 51 (entget vp))))
                    (cons "display" (cdr (assoc 70 (entget vp))))))
  (if tgt (setq state (append state (list (cons "target" tgt)))))
  (setq obj (e2o vp))
  (if obj
      (progn
        (setq r (vl-catch-all-apply 'vla-get-customscale (list obj)))
        (if (and (numberp r) (> r 0.0))
            (setq state (append state (list (cons "scale" r)))))))
  (setq r (@layout:ai-vplayer-query vp))
  (if r (setq state (append state (list (cons "vplayer" r)))))
  state)

(defun @layout:--lc-vp-apply (vp state / obj p r dat)
  "内部：把视口状态应用到新建视口（不改模型图元）。"
  (if (and vp state)
      (progn
        (setq obj (e2o vp))
        (if obj
            (progn
              (if (setq p (assoc "scale" state))
                  (vl-catch-all-apply 'vla-put-customscale (list obj (cdr p))))
              (if (setq p (assoc "target" state))
                  (vl-catch-all-apply 'vla-put-target
                                      (list obj (vlax-3d-point (cdr p)))))))
        (if (setq p (assoc "layer" state))
            (if (and (stringp (cdr p)) (/= (cdr p) ""))
                (@layout:find-layer (cdr p))))
        (if (setq p (assoc "twist" state))
            (if (numberp (cdr p))
                (setq dat (entget vp)
                      dat (@layout:set-dxf dat 51 (cdr p)))))
        (if (setq p (assoc "flags" state))
            (if (numberp (cdr p))
                (setq dat (@layout:set-dxf (if dat dat (entget vp)) 90 (cdr p)))))
        (if (setq p (assoc "display" state))
            (if (numberp (cdr p))
                (setq dat (@layout:set-dxf (if dat dat (entget vp)) 70 (cdr p)))))
        (if dat (entmod dat))
        (if (setq p (assoc "vplayer" state))
            (@layout:ai-vplayer vp (cdr p)))
        vp)
      nil))

(defun @layout:vp-transfer-props (src dst / st)
  "把源视口的比例/目标/锁定/显示/图层/图层状态复制到目标视口。"
  "目标视口 ename / nil"
  "(@layout:vp-transfer-props src dst)"
  (if (and (@layout:vp-p src) (@layout:vp-p dst))
      (progn
        (setq st (@layout:--lc-vp-state src))
        (@layout:--lc-vp-apply dst st))))


(defun @layout:vp-transfer-style (src dst / st keep p ed r)
  "把源视口的图层/锁定/显示/旋转/图层状态复制到目标视口（不改比例与模型中心）。"
  "目标视口 ename / nil"
  "(@layout:vp-transfer-style src dst)"
  (if (and (@layout:vp-p src) (@layout:vp-p dst))
      (progn
        (setq st (@layout:--lc-vp-state src) keep nil)
        (foreach k '("layer" "flags" "display" "twist" "vplayer")
          (if (setq p (assoc k st)) (setq keep (cons p keep))))
        (@layout:--lc-vp-apply dst keep))))

(defun @layout:ai-vp-locate-model (vport model-pt / obj r)
  "AI 调用入口：把视口的模型视图中心定位到模型点 model-pt（只平移视图，不删图元）。
成功返回视口 ename，失败 nil。示例: (@layout:ai-vp-locate-model vp '(1000 500 0))"
  "视口 ename / nil"
  "(@layout:ai-vp-locate-model (car (@layout:vports)) '(0 0 0))"
  (if (and (@layout:vp-p vport)
           (listp model-pt) (numberp (car model-pt)) (numberp (cadr model-pt)))
      (progn
        (setq obj (e2o vport))
        (setq r (vl-catch-all-apply
                 'vla-put-target
                 (list obj (vlax-3d-point
                            (list (float (car model-pt))
                                  (float (cadr model-pt))
                                  (if (numberp (caddr model-pt)) (float (caddr model-pt)) 0.0))))))
        (if (vl-catch-all-error-p r)
            (progn (princ "\n@layout:ai-vp-locate-model: 设置模型中心失败") nil)
            (progn (princ "\n视口模型视图已定位") vport)))
      (progn (princ "\n@layout:ai-vp-locate-model: 参数无效") nil)))

(defun @layout:ai-vp-pan-model (vport dx dy / obj tgt nt r)
  "AI 调用入口：在当前比例下按模型坐标增量 (dx dy) 平移视口内模型视图。
只修改视口 Target，不移动/删除任何图元。返回视口 ename，失败 nil。
示例: (@layout:ai-vp-pan-model vp 500 0)"
  "视口 ename / nil"
  "(@layout:ai-vp-pan-model (car (@layout:vports)) 100 0)"
  (if (and (@layout:vp-p vport) (numberp dx) (numberp dy))
      (progn
        (setq obj (e2o vport))
        (setq tgt (vl-catch-all-apply 'vla-get-target (list obj)))
        (if (or (null tgt) (vl-catch-all-error-p tgt))
            (setq tgt (vlax-3d-point '(0.0 0.0 0.0)))
            (setq tgt (vlax-safearray->list (vlax-variant-value tgt))))
        (setq nt (list (+ (car tgt) (float dx))
                       (+ (cadr tgt) (float dy))
                       (if (numberp (caddr tgt)) (caddr tgt) 0.0)))
        (setq r (vl-catch-all-apply 'vla-put-target
                                    (list obj (vlax-3d-point nt))))
        (if (vl-catch-all-error-p r)
            (progn (princ "\n@layout:ai-vp-pan-model: 平移失败") nil)
            (progn (princ (strcat "\n视口模型视图已平移 (" (rtos dx 2 2) ","
                                  (rtos dy 2 2) ")"))
                   vport)))
      (progn (princ "\n@layout:ai-vp-pan-model: 参数无效") nil)))

(defun @layout:--lc-scale-text (e / s)
  "内部：从标题块属性或 TEXT/MTEXT 读取比例字符串（1:N）。"
  (cond
    ((null e) nil)
    ((and (stringp e) (/= "" e)) e)
    ((@layout:ename-p e)
     (setq s (entget e))
     (cond
       ((= "INSERT" (cdr (assoc 0 s)))
        (setq s (vl-catch-all-apply '@layout:--lc-attrib-scale (list e))))
       ((member (cdr (assoc 0 s)) '("TEXT" "MTEXT"))
        (setq s (@layout:--sp-find-val (cdr (assoc 1 s)) '("比例" "SCALE" "SC"))))
       (t (setq s nil))))
    (t nil)))

(defun @layout:--lc-attrib-scale (ins / nxt ed tag txt res)
  "内部：读 INSERT 属性中 TAG=比例 的值。"
  (setq nxt (entnext ins))
  (while (and nxt (setq ed (entget nxt))
              (= "ATTRIB" (cdr (assoc 0 ed))))
    (setq tag (strcase (cdr (assoc 2 ed)))
          txt (cdr (assoc 1 ed)))
    (if (and (null res)
             (or (vl-string-search "比例" tag) (= tag "SCALE") (= tag "SC")))
        (setq res txt))
    (setq nxt (entnext nxt)))
  (if res res
      (@layout:--sp-find-val (cdr (assoc 1 (entget ins)))
                             '("比例" "SCALE" "SC"))))

(defun @layout:ai-vp-scale-match-title (vport title / sc n cur res)
  "AI 调用入口：按图名块/文字中的比例设置视口比例（图名块比例联动）。
vport: 视口 ename；title: 图框 INSERT ename、TEXT/MTEXT ename 或比例字符串（如 \"1:50\"）。
成功返回规范比例字符串 \"1:N\"，失败 nil；只改视口比例，不删图元。
示例: (@layout:ai-vp-scale-match-title vp title-ename)"
  "规范比例字符串 / nil"
  "(@layout:ai-vp-scale-match-title (car (@layout:vports)) \"1:50\")"
  (setq sc (@layout:--sp-scale (@layout:--lc-scale-text title)))
  (if (and (@layout:vp-p vport) sc)
      (progn
        (setq n (@layout:--sp-scale-den sc)
              cur (@layout:ai-vp-scale (list vport) n))
        (if cur
            (progn (princ (strcat "\n视口比例已匹配图名块比例 " sc)) sc)
            (progn (princ "\n@layout:ai-vp-scale-match-title: 设置比例失败") nil)))
      (progn (princ "\n@layout:ai-vp-scale-match-title: 参数或比例无效") nil)))

(defun @layout:--lc-open-doc (path / acad docs d)
  "内部：打开源 DWG（只读），返回 (doc . was-active)。"
  (setq acad (vlax-get-acad-object)
        docs (vla-get-documents acad))
  (setq d (vl-catch-all-apply 'vla-open (list docs path :vlax-true)))
  (if (vl-catch-all-error-p d) nil d))

(defun @layout:--lc-close-doc (doc / acad)
  "内部：关闭临时打开的源 DWG（不保存）。"
  (if (and doc (not (vl-catch-all-error-p doc)))
      (vl-catch-all-apply 'vla-close (list doc :vlax-false)))
  nil)

(defun @layout:ai-layout-copy-from-dwg
  (src-dwg layout-name target-name / path src target-doc acad lays lay
   layers entities vps vp state ent dxf res-ents res-vps skipped
   doc-active newlay oldctab blocks block-names ss i e dat typ bn)
  "AI 调用入口：跨文件复制布局（图框/文字/视口/模型图元 1:1）。
src-dwg: 源 DWG 完整路径；layout-name: 源布局名；
target-name: 目标布局名（nil=沿用 layout-name，重名自动加后缀）。
源布局的图纸空间实体（含图框/文字/块参照）按 DXF 克隆，视口按原位置、
原尺寸、原比例/目标/旋转/锁定/显示/图层及图层状态重建；源模型空间图元
以 1:1 块参照插入当前模型空间（已存在同名块则复用），保证视口内模型可见。
成功返回 alist：((ok . T) (layout . 名) (entities . n) (viewports . n)
(skipped . n) (model-block . ename))；失败返回 nil。"
  "alist / nil"
  "(@layout:ai-layout-copy-from-dwg \"D:/a.dwg\" \"布局1\" \"复制布局\")"
  (if (or (not (stringp src-dwg)) (null (findfile src-dwg))
          (not (stringp layout-name)) (= layout-name ""))
      (progn (princ "\n@layout:ai-layout-copy-from-dwg: 源文件或布局名无效") nil)
      (progn
        (setq path (findfile src-dwg)
              acad (vlax-get-acad-object)
              target-doc (vla-get-activedocument acad)
              oldctab (getvar "CTAB"))
        (setq src (@layout:--lc-open-doc path))
        (if (null src)
            (progn (princ "\n@layout:ai-layout-copy-from-dwg: 打开源文件失败") nil)
            (progn
              (setq lays (vla-get-layouts src))
              (setq lay (vl-catch-all-apply 'vla-item (list lays layout-name)))
              (if (vl-catch-all-error-p lay)
                  (progn
                    (@layout:--lc-close-doc src)
                    (princ (strcat "\n@layout:ai-layout-copy-from-dwg: 源布局不存在 [" layout-name "]"))
                    nil)
                  (progn
                    ;; 激活源文档以读取 ename/DXF（之后切回目标）
                    (vl-catch-all-apply 'vla-activate (list src))
                    (setq layers nil entities nil vps nil skipped 0)
                    (setq block-names nil)
                    ;; 源布局图纸空间实体
                    (setq ss (ssget "_X" (list (cons 410 layout-name))))
                    (if ss
                        (progn
                          (setq i 0)
                          (repeat (sslength ss)
                            (setq e (ssname ss i)
                                  dat (entget e)
                                  typ (cdr (assoc 0 dat)))
                            (cond
                              ((= typ "VIEWPORT")
                               (if (/= 1 (fix (if (assoc 69 dat) (cdr (assoc 69 dat)) 0)))
                                   (setq vps (cons (list dat (@layout:--lc-vp-state e)) vps))))
                              ((= typ "INSERT")
                               (if (assoc 2 dat)
                                   (setq block-names (cons (cdr (assoc 2 dat)) block-names)))
                               (setq entities (cons dat entities)))
                              (t (setq entities (cons dat entities))))
                            (setq i (1+ i)))))
                    ;; 需要的块定义 DXF（供目标文件补齐）
                    (setq block-names (vl-remove-duplicates (reverse block-names)))
                    (setq blocks nil)
                    (foreach bn block-names
                      (if (tblsearch "BLOCK" bn)
                          (setq blocks (cons (cons bn (@layout:--lc-block-dxf bn)) blocks))))
                    (@layout:--lc-close-doc src)
                    ;; 切回目标文档
                    (vl-catch-all-apply 'vla-activate (list target-doc))
                    ;; 目标布局名去重
                    (if (not (stringp target-name)) (setq target-name layout-name))
                    (if (= target-name "") (setq target-name layout-name))
                    (setq target-name (@layout:unique-name target-name))
                    (vla-add (vla-get-layouts target-doc) target-name)
                    (setvar "CTAB" target-name)
                    ;; 补齐块定义
                    (foreach bp blocks
                      (if (null (tblsearch "BLOCK" (car bp)))
                          (@layout:--lc-define-block (car bp) (cdr bp))))
                    ;; 重建非视口实体
                    (setq res-ents nil)
                    (foreach dat (reverse entities)
                      (setq e (@layout:--lc-make dat target-name))
                      (if e (setq res-ents (cons e res-ents))
                          (setq skipped (1+ skipped))))
                    ;; 重建视口
                    (setq res-vps nil)
                    (foreach item (reverse vps)
                      (setq dat (car item) state (cadr item))
                      (setq vp (@layout:--lc-vp-create dat target-name state))
                      (if vp (setq res-vps (cons vp res-vps))
                          (setq skipped (1+ skipped))))
                    ;; 导入模型图元（1:1 块参照）
                    (setq model-block nil)
                    (setq model-block (@layout:--lc-import-model target-doc path))
                    ;; 切回原布局
                    (if (member oldctab (layout:list)) (vl-catch-all-apply 'setvar (list "CTAB" oldctab)))
                    (list (cons "ok" T)
                          (cons "layout" target-name)
                          (cons "entities" (length res-ents))
                          (cons "viewports" (length res-vps))
                          (cons "skipped" skipped)
                          (cons "model-block" model-block)))))))))

(defun @layout:--lc-block-dxf (bname / e nxt dat out)
  "内部：读取源块定义内实体 DXF 列表（活动文档为源）。"
  (setq out nil e (tblobjname "BLOCK" bname))
  (if e
      (progn
        (setq nxt (entnext e))
        (while (and nxt (setq dat (entget nxt))
                    (/= "ENDBLK" (cdr (assoc 0 dat))))
          (setq out (cons dat out)
                nxt (entnext nxt)))))
  (reverse out))

(defun @layout:--lc-define-block (bname dxf-list / e)
  "内部：在目标文档创建块定义（源块实体 DXF 克隆）。"
  (if (and (stringp bname) (null (tblsearch "BLOCK" bname)))
      (progn
        (entmake (list '(0 . "BLOCK") (cons 2 bname) '(70 . 0) '(10 0.0 0.0 0.0)))
        (foreach dat dxf-list
          (entmake (@layout:--lc-strip dat)))
        (entmake '((0 . "ENDBLK")))
        t)))

(defun @layout:--lc-vp-create (dat layout state / c w h vp obj)
  "内部：按源视口 DXF（中心/宽高）与状态在 layout 重建视口。"
  (setq c (cdr (assoc 10 dat))
        w (cdr (assoc 40 dat))
        h (cdr (assoc 41 dat)))
  (if (and (listp c) (numberp w) (numberp h) (> w 0) (> h 0))
      (progn
        (setq vp (vl-catch-all-apply
                  'vla-addpviewport
                  (list (vla-get-paperspace (vla-get-activedocument (vlax-get-acad-object)))
                        (vlax-3d-point (list (float (car c)) (float (cadr c)) 0.0))
                        (float w) (float h))))
        (if (vl-catch-all-error-p vp)
            nil
            (progn
              (setq vp (vlax-vla-object->ename vp))
              (@layout:--lc-vp-apply vp state)
              (princ "\n已重建视口") vp)))))

(defun @layout:--lc-import-model (target-doc path / ms bname blk e)
  "内部：把源 DWG 模型空间以 1:1 块参照导入目标模型空间，返回块 ename。"
  (setq bname (strcat "LC_" (@layout:sanitize-name (vl-filename-base path))))
  (setq ms (vla-get-modelspace target-doc))
  (setq blk (vl-catch-all-apply
             'vla-insertblock
             (list ms (vlax-3d-point '(0.0 0.0 0.0))
                   path 1.0 1.0 1.0 0.0)))
  (if (vl-catch-all-error-p blk)
      nil
      (setq e (vlax-vla-object->ename blk))))

(princ "\n[at-layout] 布局复制/视口定位补强已加载")
(princ)
