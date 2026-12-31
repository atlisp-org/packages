;;; 按布局拆分打印
;;; 为每个布局复制当前图形、删除其它布局后另存为独立 dwg，
;;; 可选把每个布局批量打印为 PDF（打印为尽力而为，取决于打印驱动）。

(@:add-menu "通用打印" "按布局拆分" "(@plot:split-layout)")

(defun @plot:layouts-names (doc / a lst)
  "返回文档 doc 的全部布局名列表。"
  (vlax-for a (vla-get-layouts doc)
    (setq lst (cons (vla-get-name a) lst)))
  (reverse lst))

(defun @plot:delete-other-layouts (doc keep / layouts a todo)
  "删除文档 doc 中除 keep 之外的全部布局。"
  (setq layouts (vla-get-layouts doc))
  (setq todo nil)
  (vlax-for a layouts
    (if (not (= (vla-get-name a) keep))
        (setq todo (cons a todo))))
  (vla-put-activelayout doc (vla-item layouts keep))
  (foreach a todo
    (vl-catch-all-apply 'vla-Delete (list a))))

(defun @plot:safe-name (name / chars)
  "把文件名中的非法字符替换为下划线。"
  (setq chars '(92 47 60 62 58 63 33 124 42 34))
  (foreach c chars
    (setq name (vl-string-subst (chr c) "_" name)))
  name)

(defun @plot:iso-media (w h)
  "按纸幅尺寸匹配 ISO 标准 canonical media 名。"
  (cond
   ((and (equal w 1189.0 2.0) (equal h 841.0 2.0)) "ANSER-ISO-A0-1189.00x841.00-MILLIMETERS")
   ((and (equal w 841.0 2.0) (equal h 594.0 2.0)) "ANSER-ISO-A1-841.00x594.00-MILLIMETERS")
   ((and (equal w 594.0 2.0) (equal h 420.0 2.0)) "ANSER-ISO-A2-594.00x420.00-MILLIMETERS")
   ((and (equal w 420.0 2.0) (equal h 297.0 2.0)) "ANSER-ISO-A3-420.00x297.00-MILLIMETERS")
   ((and (equal w 297.0 2.0) (equal h 210.0 2.0)) "ANSER-ISO-A4-297.00x210.00-MILLIMETERS")
   (t (strcat "ANSER-ISO-" (itoa (fix w)) "x" (itoa (fix h)) "-MILLIMETERS"))))

(defun @plot:print-layout (file pdf / acad doc layout plot size media ret)
  "打开 file 并把其唯一布局整幅打印为 pdf，成功返回 t，失败 nil。"
  (setq acad (vlax-get-acad-object))
  (setq doc (vl-catch-all-apply 'vla-Open (list acad file)))
  (if (vl-catch-all-error-p doc)
      (progn
        (princ (strcat "\n[at-plot] 打开失败: " file))
        nil))
  (progn
    (setq layout (vla-get-activelayout doc))
    (setq plot (vla-get-plot doc))
    (setq size (vlax-safearray->list
                (vlax-variant-value (vla-get-size layout))))
    (setq media (@plot:iso-media (car size) (cadr size)))
    (setq ret (vl-catch-all-apply
               '(lambda ()
                  (vla-put-canonicalmedianame layout media)
                  (vla-put-plottype layout acWindow)
                  (vla-put-standardscale layout acScaleToFit)
                  (vla-put-plotrotation layout ac0degrees)
                  (vla-put-centerplot layout :vlax-false)
                  (vla-SetWindowToPlot layout
                    (vlax-make-variant
                     (vlax-safearray-fill
                      (vlax-make-safearray vlax-vbDouble '(0 . 1))
                      (list 0.0 0.0 0.0)))
                    (vlax-make-variant
                     (vlax-safearray-fill
                      (vlax-make-safearray vlax-vbDouble '(0 . 1))
                      (list (car size) (cadr size) 0.0))))
                  (vla-PlotToFile plot pdf))))
    (vl-catch-all-apply 'vla-Close (list doc :vlax-true))
    (if (vl-catch-all-error-p ret)
        (progn
          (princ (strcat "\n[at-plot] 打印失败: " (vl-catch-all-error-message ret)))
          nil)
      t)))

(defun @plot:ai-split-by-layout
  (out-dir to-pdf / i acad doc src names name copy doc2 out pdf lst
   setup queue printp res)
  "AI 调用入口：按布局把当前图形拆分为独立 dwg，返回生成的文件列表，失败返回 nil。
out-dir: 输出目录（不存在则创建）
to-pdf: T 时拆完后按打印队列统一输出 PDF（每个布局独立页面设置）；
        也可传 alist：((\"print\" . T)
                        (\"setups\" . ((\"布局名\" . ((\"media\" . 名)) ...))))
示例: (@plot:ai-split-by-layout \"D:/Layouts\" nil)"
  "list - 生成的 dwg 路径表；失败 nil"
  "示例: (@plot:ai-split-by-layout \"D:/Layouts\" T)"
  (if (null out-dir)
      (progn (princ "\n[at-plot] 请指定输出目录。") nil))
  (setq out-dir (system:dir out-dir))
  (if (null (vl-file-directory-p out-dir))
      (vl-directory-make out-dir t))
  (setq acad (vlax-get-acad-object))
  (setq doc (vla-get-activedocument acad))
  (setq src (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
  (if (null (findfile src))
      (progn
        (princ "\n[at-plot] 请先保存当前图形再拆分。")
        nil))
  (setq names (@plot:layouts-names doc))
  (if (null names)
      (progn (princ "\n[at-plot] 未找到布局。") nil))
  (setq printp (@plot:split-print-enabled-p to-pdf))
  (setq lst nil)
  (setq queue nil)
  (setq i 0)
  (foreach name names
    (progn
      (setq copy (strcat out-dir (strcat "_split_" (itoa i) ".dwg")))
      (if (vl-file-copy src copy)
          (progn
            (setq doc2 (vl-catch-all-apply 'vla-Open (list acad copy)))
            (if (vl-catch-all-error-p doc2)
                (princ (strcat "\n[at-plot] 打开失败: " copy))
              (progn
                (@plot:delete-other-layouts doc2 name)
                (setq setup (@plot:layout-setup-for
                              name (vla-get-activelayout doc2) to-pdf))
                (setq out (strcat out-dir (@plot:safe-name name) ".dwg"))
                (if (findfile out) (vl-file-delete out))
                (vla-SaveAs doc2 out)
                (vl-catch-all-apply 'vla-Close (list doc2 :vlax-true))
                (setq lst (cons out lst))
                (if printp
                    (progn
                      (setq pdf (strcat out-dir (@plot:safe-name name) ".pdf"))
                      (setq queue (@plot:plot-queue-add queue out pdf setup)))))))
          (princ (strcat "\n[at-plot] 复制失败: " copy))))
    (setq i (1+ i)))
  (vl-catch-all-apply 'vla-Activate (list doc))
  (princ (strcat "\n[at-plot] 拆分完成，共生成 " (itoa (length lst)) " 个文件。"))
  (if (and printp queue)
      (progn
        (setq res (@plot:run-plot-queue queue))
        (princ (strcat "\n[at-plot] 批量打印队列完成：成功 "
                       (itoa (length (car res)))
                       " / 失败 " (itoa (length (cadr res))) "。"))))
  (if lst (reverse lst)))

(defun @plot:split-layout (/ out-dir to-pdf)
  "交互：按布局拆分当前图形为独立 dwg。"
  (@:help "为每个布局生成一个独立 dwg 文件，可选同时打印为 PDF。")
  (setq out-dir (system:get-folder "选择拆分输出目录"))
  (if out-dir
      (progn
        (initget 0 1)
        (setq to-pdf (getint "\n是否同时打印为 PDF (0/1)<0>: "))
        (if (null to-pdf)
            (setq to-pdf 0))
        (@plot:ai-split-by-layout out-dir (= to-pdf 1))))
  (princ))

;;; ---------- 拆图后批量打印队列（每布局独立页面设置） ----------

(defun @plot:queue-opt (alist key def / pair)
  "读取 alist 中字符串键 key 的值；找不到返回 def。"
  (setq pair (if (and alist (listp alist)) (assoc key alist)))
  (if pair (cdr pair) def))

(defun @plot:merge-setup (base override / res pair key)
  "合并页面设置 alist：override 中同名键覆盖 base。"
  (setq res base)
  (if (listp override)
      (foreach pair override
        (if (and pair (listp pair) (stringp (car pair)))
            (progn
              (setq key (car pair))
              (setq res (vl-remove-if
                         (function
                           (lambda (item)
                             (and item (listp item) (stringp (car item))
                                  (= (car item) key))))
                         res))
              (setq res (append res (list pair)))))))
  res)

(defun @plot:split-print-enabled-p (to-pdf / pair)
  "判断拆图参数 to-pdf 是否启用批量打印；alist 可用 (\"print\" . nil) 关闭。"
  (if (null to-pdf)
      nil
    (if (listp to-pdf)
        (progn
          (setq pair (assoc "print" to-pdf))
          (if pair (if (cdr pair) t nil) t))
      t)))

(defun @plot:page-setup (w h / media rot long side)
  "按纸幅宽高 w/h 生成页面设置 alist；竖版换算成横向 media 并旋转 90 度。"
  (if (> h w)
      (setq long h side w rot ac90degrees)
    (setq long w side h rot ac0degrees))
  (setq media (@plot:iso-media long side))
  (list (cons "media" media)
        (cons "rotation" rot)
        (cons "width" w)
        (cons "height" h)))

(defun @plot:layout-page-setup (layout / size w h)
  "读取布局纸幅尺寸并返回页面设置 alist；无效布局返回 nil。
alist 键为字符串：\"media\"、\"rotation\"、\"width\"、\"height\"。"
  (setq size nil)
  (if layout
      (progn
        (setq size (vl-catch-all-apply
                     '(lambda ()
                        (vlax-safearray->list
                         (vlax-variant-value (vla-get-size layout))))))
        (if (or (vl-catch-all-error-p size)
                (null size) (< (length size) 2)
                (not (numberp (car size))) (not (numberp (cadr size)))
                (<= (car size) 0.0) (<= (cadr size) 0.0))
            (setq size nil))))
  (if size
      (progn
        (setq w (float (car size)) h (float (cadr size)))
        (@plot:page-setup w h))
    nil))

(defun @plot:layout-setup-for (layout-name layout to-pdf / base overrides override)
  "取布局页面设置；to-pdf 为 alist 时合并 \"setups\" 中该布局的覆盖设置。"
  (setq base (@plot:layout-page-setup layout))
  (if (and to-pdf (listp to-pdf)
           (setq overrides (cdr (assoc "setups" to-pdf)))
           (listp overrides))
      (progn
        (setq override (cdr (assoc layout-name overrides)))
        (if override
            (setq base (@plot:merge-setup base override)))))
  base)

(defun @plot:make-point-variant (pt / n)
  "把点表转换为 VLA 双精度 safearray variant；pt 无效返回 nil。"
  (if (and pt (listp pt) (>= (length pt) 2)
           (numberp (car pt)) (numberp (cadr pt)))
      (progn
        (setq n (if (> (length pt) 2) 3 2))
        (if (= n 2)
            (setq pt (list (float (car pt)) (float (cadr pt))))
          (setq pt (list (float (car pt)) (float (cadr pt)) (float (caddr pt)))))
        (vlax-make-variant
         (vlax-safearray-fill
          (vlax-make-safearray vlax-vbDouble (cons 0 (1- n)))
          pt)))
    nil))

(defun @plot:plot-close-doc (doc)
  "关闭打印临时文档（保存页面设置修改）；doc 无效时安静返回 nil。"
  (if (and doc (not (vl-catch-all-error-p doc)))
      (vl-catch-all-apply 'vla-Close (list doc :vlax-true)))
  nil)

(defun @plot:print-layout-setup (file pdf setup / acad doc layout plot size
                                  media rot w h ret)
  "按 setup 页面设置打开 file，把其唯一布局整幅打印到 pdf；成功返回 t，失败 nil。
setup 为 @plot:layout-page-setup 的 alist（nil 时按布局尺寸推导）；
setup 中的 media/rotation/width/height 覆盖项用于实现每布局不同页面设置。"
  (setq doc nil)
  (setq layout nil)
  (setq plot nil)
  (setq acad (vlax-get-acad-object))
  (setq doc (vl-catch-all-apply 'vla-Open (list acad file)))
  (if (or (null doc) (vl-catch-all-error-p doc))
      (progn
        (princ (strcat "\n[at-plot] 打开失败: " file))
        nil)
    (progn
      (setq layout (vla-get-activelayout doc)
            plot (vla-get-plot doc))
      (setq size nil)
      (setq size (vl-catch-all-apply
                   '(lambda ()
                      (vlax-safearray->list
                       (vlax-variant-value (vla-get-size layout))))))
      (if (or (vl-catch-all-error-p size)
              (null size) (< (length size) 2))
          (setq size nil))
      (if (null setup)
          (setq setup (@plot:layout-page-setup layout)))
      (if (and (null setup) size)
          (setq setup (@plot:page-setup
                        (float (car size)) (float (cadr size)))))
      (setq w (@plot:queue-opt setup "width"
                               (if size (float (car size)) nil))
            h (@plot:queue-opt setup "height"
                               (if size (float (cadr size)) nil))
            media (@plot:queue-opt setup "media" nil)
            rot (@plot:queue-opt setup "rotation" nil))
      (if (and (null media) w h (> w 0.0) (> h 0.0))
          (progn
            (setq setup (@plot:page-setup w h))
            (setq media (@plot:queue-opt setup "media" nil)
                  rot (@plot:queue-opt setup "rotation" nil))))
      (if (null rot) (setq rot ac0degrees))
      (if (or (null media) (= media "")
              (null w) (null h) (<= w 0.0) (<= h 0.0))
          (progn
            (@plot:plot-close-doc doc)
            (princ (strcat "\n[at-plot] 页面设置无效: " file))
            nil)
        (progn
          (setq ret (vl-catch-all-apply
                     '(lambda ()
                        (vl-catch-all-apply 'vla-RefreshPlotDeviceInfo
                                            (list layout))
                        (vla-put-canonicalmedianame layout media)
                        (vla-put-plottype layout acWindow)
                        (vla-put-standardscale layout acScaleToFit)
                        (vla-put-plotrotation layout rot)
                        (vla-put-centerplot layout :vlax-false)
                        (vla-SetWindowToPlot layout
                          (@plot:make-point-variant (list 0.0 0.0))
                          (@plot:make-point-variant (list w h)))
                        (vla-PlotToFile plot pdf))))
          (@plot:plot-close-doc doc)
          (if (and (not (vl-catch-all-error-p ret))
                   pdf (findfile pdf) (> (vl-file-size pdf) 0))
              t
            (progn
              (if (and pdf (findfile pdf) (zerop (vl-file-size pdf)))
                  (vl-file-delete pdf))
              (princ (strcat "\n[at-plot] 打印失败: "
                             (if (vl-catch-all-error-p ret)
                                 (vl-catch-all-error-message ret)
                               (if pdf pdf file))))
              nil)))))))

(defun @plot:plot-job (dwg pdf setup)
  "构造打印队列任务 alist（字符串键 \"dwg\"/\"pdf\"/\"setup\"）。"
  (list (cons "dwg" dwg)
        (cons "pdf" pdf)
        (cons "setup" setup)))

(defun @plot:plot-queue-add (queue dwg pdf setup)
  "向打印队列追加一个任务，返回新队列（不修改原队列）。"
  (append queue (list (@plot:plot-job dwg pdf setup))))

(defun @plot:run-plot-queue (jobs / oks fails job dwg pdf setup res reason)
  "顺序执行打印队列，逐项失败隔离；每个任务可带独立页面设置。
jobs 每项为 alist，含字符串键 \"dwg\"、\"pdf\"，可选 \"setup\"。
返回 ((成功 PDF...) (失败 (文件 . 原因)...))。"
  (setq oks nil fails nil)
  (foreach job jobs
    (setq dwg (@plot:queue-opt job "dwg" nil)
          pdf (@plot:queue-opt job "pdf" nil)
          setup (@plot:queue-opt job "setup" nil))
    (cond
     ((or (null dwg) (null pdf))
      (setq fails (cons (cons (if dwg dwg "") "任务缺少 dwg 或 pdf") fails)))
     ((null (findfile dwg))
      (setq fails (cons (cons dwg "拆图文件不存在") fails)))
     (t
      (setq res (vl-catch-all-apply
                 '@plot:print-layout-setup (list dwg pdf setup)))
      (cond
       ((and (not (vl-catch-all-error-p res)) res)
        (setq oks (append oks (list pdf))))
       (t
        (setq reason (if (vl-catch-all-error-p res)
                         (vl-catch-all-error-message res)
                       "打印失败"))
        (setq fails (cons (cons dwg reason) fails)))))))
  (list oks (reverse fails)))

(defun @plot:ai-plot-queue (jobs)
  "AI 调用入口：顺序执行批量打印队列，逐项失败隔离，每项支持独立页面设置。
jobs: 任务表，每项 alist：((\"dwg\" . 文件) (\"pdf\" . 输出) (\"setup\" . 页面设置))；
setup 可用 @plot:layout-page-setup 生成，nil 时按该 dwg 布局尺寸自动推导，
也可只给 ((\"media\" . canonical 名) (\"rotation\" . 角度)) 覆盖。"
  "list - ((成功 PDF...) (失败 (文件 . 原因)...))；空队列返回 nil"
  "示例: (@plot:ai-plot-queue (list (@plot:plot-job \"D:/a.dwg\" \"D:/a.pdf\" nil)))"
  (if (null jobs)
      (progn (princ "\n[at-plot] 打印队列为空。") nil)
    (@plot:run-plot-queue jobs)))


;;; ---------- MUCAD-P1-5 批量打印计划与实际输出核对 ----------

(defun @plot:ai-plot-plan (out-dir / doc names jobs name dwg pdf setup)
  "AI 调用入口：按当前图纸布局生成确定性批量打印计划（与按布局拆图输出一致）。
out-dir: 输出目录；每布局生成 <目录><安全布局名>.dwg 与同名 .pdf 任务，
setup 来自 @plot:layout-page-setup。返回 ((ok . T) (jobs . (...)))；无布局 nil。
示例: (@plot:ai-plot-plan \"D:/Layouts\")"
  "alist / nil"
  "(@plot:ai-plot-plan \"D:/Layouts\")"
  (if (or (not (stringp out-dir)) (= out-dir ""))
      (progn (princ "\n[at-plot] 输出目录无效。") nil)
      (progn
        (setq doc (vla-get-activedocument (vlax-get-acad-object))
              out-dir (if (vl-string-search "/" out-dir)
                          (strcat out-dir)
                          (strcat out-dir "\\"))
              names (@plot:layouts-names doc)
              jobs nil)
        (if (null names)
            (progn (princ "\n[at-plot] 未找到布局。") nil)
            (progn
              (setq out-dir (vl-string-right-trim "\\/" out-dir))
              (foreach name names
                (setq dwg (strcat out-dir "\\" (@plot:safe-name name) ".dwg")
                      pdf (strcat out-dir "\\" (@plot:safe-name name) ".pdf")
                      setup (@plot:layout-page-setup
                             (vla-item (vla-get-layouts doc) name)))
                (setq jobs (@plot:plot-queue-add jobs dwg pdf setup)))
              (list (cons "ok" T)
                    (cons "out-dir" out-dir)
                    (cons "jobs" jobs)))))))

(defun @plot:ai-plot-plan-verify (plan actual / planned actualp missing extra ok)
  "AI 调用入口：核对批量打印计划与实际输出文件是否一致。
plan: @plot:ai-plot-plan 的返回；actual: 实际生成的 PDF 路径表。
返回 ((ok . T/nil) (planned . (...)) (actual . (...)) (missing . (...)) (extra . (...)))。"
  "alist / nil"
  "(@plot:ai-plot-plan-verify plan (list \"D:/out/A.pdf\"))"
  (if (or (null plan) (not (listp plan)))
      (progn (princ "\n[at-plot] 打印计划无效。") nil)
      (progn
        (setq planned nil actualp nil ok T missing nil extra nil)
        (foreach job (@plot:queue-opt plan "jobs" nil)
          (setq planned (append planned (list (@plot:queue-opt job "pdf" nil)))))
        (if (listp actual)
            (foreach f actual
              (if (stringp f)
                  (setq actualp (append actualp (list f))))))
        (foreach p planned
          (if (not (member p actualp))
              (progn (setq ok nil missing (append missing (list p))))))
        (foreach f actualp
          (if (not (member f planned))
              (progn (setq ok nil extra (append extra (list f))))))
        (list (cons "ok" ok)
              (cons "planned" planned)
              (cons "actual" actualp)
              (cons "missing" missing)
              (cons "extra" extra)))))

(princ)
