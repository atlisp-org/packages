(defun @lab:split-dwg-run (outdir dry-run
                           / frames i frame box filename ssetObj ssetName
                             old sset count wres status detail rows
                             nok nskip nfail npreview dir-ok)
  "非交互入口：按 C-SHET-SHET 图层图框拆分当前图纸并返回结果表。
outdir: 输出目录，nil 时用 \"D:/OUT/\"；
dry-run: T 时只预演，不写文件、不改图纸。
返回结果表 ((序号 图框 输出文件 结果 说明) ...)，无图框返回 nil。
示例: (@lab:split-dwg-run \"D:/OUT/\" T)"
  (if (or (null outdir) (= outdir "")) (setq outdir "D:/OUT/"))
  (if (not (member (substr outdir (strlen outdir)) '("/" "\\")))
    (setq outdir (strcat outdir "/")))
  (setq frames
        (vl-remove-if-not
         (function (lambda (x)
                     (equal (vla-get-length (e2o x))
                            287000
                            10)))
         (pickset:to-list
          (ssget "x" '((0 . "lwpolyline") (8 . "C-SHET-SHET") (90 . 4) (70 . 1))))))
  (setq i 0
        rows nil
        nok 0
        nskip 0
        nfail 0
        npreview 0
        dir-ok (vl-file-directory-p outdir))
  (if (and (not dry-run) (not dir-ok))
    (progn
      (vl-catch-all-apply 'vl-mkdir (list outdir))
      (setq dir-ok (vl-file-directory-p outdir))))
  (princ (strcat "\n@lab:split-dwg: 找到 " (itoa (length frames)) " 个图框"
                 (if dry-run "（预演 dry-run）" "")))
  (foreach frame frames
    (if (and frame (entget frame))
      (progn
        (setq i (1+ i)
              box (entity:getbox frame 1)
              filename (strcat outdir (itoa i) ".dwg")
              status "成功"
              detail "")
        (cond
          ((null box)
           (setq status "失败"
                 detail "无法取得图框范围"))
          (t
           (setq count 0)
           (if (setq sset (ssget "w" (car box) (cadr box)))
             (setq count (sslength sset)))
           (cond
             ((<= count 3)
              (setq status "跳过"
                    detail (strcat "框内图元不足(<=3)，实际 " (itoa count) " 个")))
             (dry-run
              (setq status "预演"
                    detail (strcat "将写出 " filename "（图元 " (itoa count) " 个）"
                                   (if dir-ok "" "；目录不存在，执行时将尝试创建"))))
             ((not dir-ok)
              (setq status "失败"
                    detail "输出目录不存在且创建失败"))
             (t
              (if (findfile filename)
                (vl-file-delete filename))
              (setq ssetName (strcat "SSET" (itoa i))
                    old (vl-catch-all-apply
                         'vla-Item
                         (list (vla-get-SelectionSets *doc*) ssetName)))
              (if (not (vl-catch-all-error-p old))
                (vl-catch-all-apply 'vla-Delete (list old)))
              (setq ssetObj
                    (vl-catch-all-apply
                     'vla-Add
                     (list (vla-get-SelectionSets *doc*) ssetName)))
              (if (vl-catch-all-error-p ssetObj)
                (setq status "失败"
                      detail "无法创建选择集")
                (progn
                  (vla-Select ssetObj
                              acSelectionSetWindow
                              (point:to-ax (car box))
                              (point:to-ax (cadr box)))
                  (if (<= (vla-get-Count ssetObj) 3)
                    (setq status "跳过"
                          detail (strcat "框内图元不足(<=3)，实际 "
                                         (itoa (vla-get-Count ssetObj)) " 个"))
                    (progn
                      (setq wres (vl-catch-all-apply
                                  'vla-wblock
                                  (list *DOC* filename ssetObj)))
                      (if (and (not (vl-catch-all-error-p wres))
                               (findfile filename))
                        (setq status "成功"
                              detail "")
                        (setq status "失败"
                              detail (if (vl-catch-all-error-p wres)
                                       (strcat "写块失败："
                                               (vl-catch-all-error-message wres))
                                       "写块未生成文件")))))
                  (vl-catch-all-apply 'vla-Clear (list ssetObj))
                  (vl-catch-all-apply 'vla-Delete (list ssetObj))
                  (setq ssetObj nil)))))
           (if (and (not dry-run) box)
             (entity:make-line (car box) (cadr box)))))
        (cond
          ((= status "成功") (setq nok (1+ nok)))
          ((= status "跳过") (setq nskip (1+ nskip)))
          ((= status "预演") (setq npreview (1+ npreview)))
          (t (setq nfail (1+ nfail))))
        (setq rows
              (cons (list (itoa i)
                          (cdr (assoc 5 (entget frame)))
                          filename
                          status
                          detail)
                    rows)))))
  (setq rows (reverse rows))
  (princ (strcat "\n@lab:split-dwg: 完成 "
                 (if dry-run "预演 " "处理 ")
                 (itoa (length rows)) " 个图框：成功 " (itoa nok)
                 "，预演 " (itoa npreview)
                 "，跳过 " (itoa nskip)
                 "，失败 " (itoa nfail) "。"))
  (foreach r rows
    (if (or dry-run (not (member (nth 3 r) '("成功" "跳过"))))
      (princ (strcat "\n  " (nth 0 r) ". " (nth 3 r) " "
                     (if (/= "" (nth 4 r))
                       (nth 4 r)
                       (nth 2 r))))))
  (if rows rows nil))

(defun @lab:split-dwg (/ dry kw res pt)
  "交互入口：按图框把 C-SHET-SHET 图层中的闭合多段线拆分为 D:/OUT/*.dwg。
默认先 dry-run 预演并打印结果表，确认后执行；可把结果表插入图纸。"
  (@::prompt "按图框拆分为 D:/OUT/*.dwg，默认先预演（不写文件）。")
  (initget "是 否")
  (setq kw (getkword "\n只预演(dry-run，不写文件)? [是(Y)/否(N)] <是>: "))
  (setq dry (not (= kw "否")))
  (setq res (@lab:split-dwg-run "D:/OUT/" dry))
  (if (and res
           (progn
             (initget "是 否")
             (setq kw (getkword "\n把结果表插入图纸? [是(Y)/否(N)] <否>: "))
             (= kw "是")))
    (progn
      (setq pt (getpoint "\n结果表插入点: "))
      (if pt
        (table:make pt
                    "拆分结果"
                    '("序号" "图框" "输出文件" "结果" "说明")
                    res))))
  res)

(defun split-dwg ()
  "兼容旧入口：等价于 (@lab:split-dwg)。"
  (@lab:split-dwg))
