;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / dwg.lsp — 当前 DWG 一键转 IFC
;;
;; 流程：
;;   当前 DWG → DXFOUT 临时 DXF → 自动判断 TCH_WALL / T3 双线
;;   → 导入墙/柱/洞口/房间 → 可选逐层楼地面 → IFC4
;;
;; 说明：天正 TCH_* 是自定义对象，必须由已加载天正的环境导出 DXF；
;; 普通 T3 图（WALL 图层上的 LINE/LWPOLYLINE）可直接走本流程。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "DWG→IFC(当前图)" "(at-bim:dwg-to-ifc-ui)")
(@:add-menu "BIM" "DWG文件→IFC" "(at-bim:dwg-file-to-ifc-ui)")
(@:add-menu "BIM" "批量 DWG/DXF→IFC" "(at-bim:batch-dir-ui)")
(@:add-menu "BIM" "墙体材料层" "(at-bim:wall-layers-ui)")
(@:add-menu "BIM" "导出 IFC" "(at-bim:export-ifc-ui)")

(defun at-bim:dxf-export-current (path / old-filedia old-cmdia old-expert
                                  old-echo r ok)
  "把当前 DWG 用 DXFOUT 导出为 ASCII DXF，返回路径；失败 nil。
path 为 nil 时写到 %TEMP%/atbim-<图名>-<临时>.dxf。"
  "文件路径或 nil"
  "示例: (at-bim:dxf-export-current nil)"
  (if (null path)
      (setq path (vl-filename-mktemp "atbim" (getvar "TEMPPREFIX") ".dxf")))
  (if (findfile path) (vl-file-delete path))
  (setq old-filedia (getvar "FILEDIA")
        old-cmdia (getvar "CMDDIA")
        old-expert (getvar "EXPERT")
        old-echo (getvar "CMDECHO"))
  (setvar "FILEDIA" 0)
  (setvar "CMDDIA" 0)
  (setvar "EXPERT" 5)
  (setvar "CMDECHO" 0)
  (setq r (vl-catch-all-apply 'vl-cmdf (list "_.DXFOUT" path "16")))
  (setvar "CMDECHO" old-echo)
  (setvar "EXPERT" old-expert)
  (setvar "CMDDIA" old-cmdia)
  (setvar "FILEDIA" old-filedia)
  (setq ok (and (not (vl-catch-all-error-p r)) (findfile path)))
  (if ok
      path
      (progn
        (princ "\nat-bim:dxf-export-current: DXFOUT 失败（图层是否被锁定？）。")
        nil)))

(defun at-bim:import-opts (opts keys / out k)
  "从 opts 中复制指定键，供 DXF/T3 导入使用。"
  "alist"
  "示例: (at-bim:import-opts opts '(\"LIMIT\" \"LEVEL\"))"
  (setq out nil)
  (foreach k keys
    (if (assoc k opts) (setq out (cons (assoc k opts) out))))
  (reverse out))

(defun at-bim:dwg-import (dxf opts mode tch t3 / iopt rep)
  "执行 TCH/T3 导入；mode=BOTH 时 TCH 后再补 T3 竖向墙。"
  "string"
  "示例: (at-bim:dwg-import dxf opts \"AUTO\" tch t3)"
  (setq iopt (at-bim:import-opts
              opts '("LIMIT" "LEVEL" "LEVELS" "ORIGIN"
                     "ALIGN-MODE" "ALIGNS" "WALLS"
                     "COLUMNS" "OPENINGS" "SPACES" "ROOMS"
                     "INFER-OPENINGS" "MATERIAL")))
  (if (and (> tch 0)
           (or (equal mode "TCH") (equal mode "BOTH") (equal mode "AUTO")))
      (setq rep (at-bim:ai-import-dxf dxf iopt))
      (setq rep (at-bim:ai-import-dxf-t3 dxf iopt)))
  (if (and (equal mode "BOTH") (> tch 0) (> t3 0))
      (progn
        ;; TCH 已生成柱/洞口时，T3 不再重复导入同图 COLUMN/门窗块
        (if (and (> (length (at-bim:elems 2)) 0)
                 (null (assoc "COLUMNS" opts)))
            (setq iopt (cons (cons "COLUMNS" nil) iopt)))
        (if (and (> (at-bim:dwg-count-openings) 0)
                 (null (assoc "OPENINGS" opts)))
            (setq iopt (cons (cons "OPENINGS" nil) iopt)))
        (setq iopt (cons (cons "REFERENCE" dxf)
                         (cons (cons "MODE" "VERTICAL") iopt)))
        (setq rep (strcat rep " | " (at-bim:ai-import-dxf-t3 dxf iopt)))))
  rep)

(defun at-bim:dwg-count-openings (/ n e)
  "统计当前墙 LData 中的洞口总数。"
  "整数"
  "示例: (at-bim:dwg-count-openings)"
  (setq n 0)
  (foreach e (at-bim:elems 1)
    (setq n (+ n (length (cdr (assoc "OPENINGS" (at-bim:get-data e)))))))
  n)

(defun at-bim:level-has-floor (id / hit e)
  "该层是否已有 FLOOR 构件。"
  "T / nil"
  "示例: (at-bim:level-has-floor \"L1\")"
  (setq hit nil)
  (foreach e (at-bim:elems 12)
    (if (equal (cdr (assoc "LEVEL" (at-bim:get-data e))) id)
        (setq hit T)))
  hit)

(defun at-bim:dwg-add-floors (opts / n lv id th fm)
  "给有构件且尚无 FLOOR 的楼层生成楼地面，返回生成层数。"
  "整数"
  "示例: (at-bim:dwg-add-floors opts)"
  (setq n 0)
  (if (at-bim:opt opts "FLOORS" T)
      (progn
        (setq th (at-bim:opt opts "FLOOR-TH" 100.0)
              fm (strcase (at-bim:opt opts "FLOOR-MODE" "AUTO")))
        (foreach lv (at-bim:level-raw)
          (setq id (cdr (assoc "ID" lv)))
          (if (and (at-bim:level-bbox id)
                   (not (at-bim:level-has-floor id)))
              (progn
                (if (equal fm "ROOMS")
                    (at-bim:ai-floor-rooms id th (list (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
                    (at-bim:ai-floor id th (list (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30")))))
                (setq n (1+ n)))))))
  n)

(defun at-bim:find-accoreconsole (/ roots vers d p)
  "查找 AutoCAD AccoreConsole.exe；找不到返回 nil。"
  "文件路径或 nil"
  "示例: (at-bim:find-accoreconsole)"
  (setq roots '("C:/Program Files/Autodesk" "C:/Program Files (x86)/Autodesk")
        p nil)
  (foreach d '("2025" "2024" "2023" "2022" "2021" "2020" "2019" "2018")
    (if (null p)
        (setq p (findfile (strcat "C:/Program Files/Autodesk/AutoCAD " d
                                  "/accoreconsole.exe")))))
  (if (null p)
      (foreach root roots
        (if (null p)
            (foreach d (vl-directory-files root "AutoCAD*" 1)
              (if (null p)
                  (setq p (findfile (strcat root "/" d "/accoreconsole.exe"))))))))
  p)

(defun at-bim:run-accoreconsole (exe dwg dxf scr / sh cmd rc)
  "同步运行 AccoreConsole，把 DWG 导出为 DXF；成功返回 T。"
  "T / nil"
  "示例: (at-bim:run-accoreconsole exe dwg dxf scr)"
  (setq sh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
  (if (vl-catch-all-error-p sh)
      (progn
        (princ "\nat-bim:run-accoreconsole: 无法创建 WScript.Shell。")
        nil)
      (progn
        (setq cmd (strcat "\"" exe "\" /i \"" dwg "\" /s \"" scr "\""))
        (setq rc (vl-catch-all-apply 'vlax-invoke (list sh 'Run cmd 0 T)))
        (vlax-release-object sh)
        (and (not (vl-catch-all-error-p rc))
             (= rc 0)
             (findfile dxf)))))

(defun at-bim:dxf-export-dwg (dwg path / exe scr fp r cur)
  "用 AccoreConsole 把外部 DWG 导出为 DXF，返回路径；失败 nil。
path 为 nil 时用临时 DXF。"
  "文件路径或 nil"
  "示例: (at-bim:dxf-export-dwg \"C:/tmp/a.dwg\" nil)"
  (setq cur (if (and (getvar "DWGPREFIX") (getvar "DWGNAME"))
                (strcat (getvar "DWGPREFIX") (getvar "DWGNAME"))))
  (if (and cur (findfile dwg) (findfile cur)
           (equal (strcase (findfile dwg)) (strcase (findfile cur))))
      (at-bim:dxf-export-current path)
      (progn
        (setq exe (at-bim:find-accoreconsole))
        (if (null exe)
            (progn
              (princ "\nat-bim:dxf-export-dwg: 未找到 AccoreConsole.exe，请先打开 DWG。")
              nil)
            (progn
              (if (null path)
                  (setq path (vl-filename-mktemp "atbimdwg" (getvar "TEMPPREFIX") ".dxf")))
              (if (findfile path) (vl-file-delete path))
              (setq scr (vl-filename-mktemp "atbimscr" (getvar "TEMPPREFIX") ".scr"))
              (setq fp (open scr "w"))
              (if (null fp)
                  (progn (princ "\nat-bim:dxf-export-dwg: 无法写脚本。") nil)
                  (progn
                    (write-line "_.FILEDIA" fp)
                    (write-line "0" fp)
                    (write-line "_.DXFOUT" fp)
                    (write-line (strcat "\"" path "\"") fp)
                    (write-line "16" fp)
                    (close fp)
                    (setq r (at-bim:run-accoreconsole exe dwg path scr))
                    (if (findfile scr) (vl-file-delete scr))
                    (if r path
                        (progn
                          (princ "\nat-bim:dxf-export-dwg: AccoreConsole 导出失败。")
                          nil)))))))))

(defun at-bim:ai-clear-model (/ n e)
  "删除当前图中全部 at-bim 构件并重置项目数据；不影响源二维图元。"
  "整数"
  "示例: (at-bim:ai-clear-model)"
  (setq n 0)
  (foreach e (at-bim:elems nil)
    (if e
        (progn
          (vl-catch-all-apply 'entdel (list e))
          (setq n (1+ n)))))
  (at-bim:proj-set "LEVELS" nil)
  (at-bim:proj-set "ORIGIN" nil)
  (at-bim:proj-set "SEQ" 0)
  (at-bim:proj-set "NAME" nil)
  (at-bim:proj-init)
  n)

(defun at-bim:ai-batch-to-ifc (files opts
                               / outdir iopt f ext base ifc input a rep out)
  "AI 入口：批量把 DXF/DWG 转 IFC；每文件导完清空 at-bim 构件，不影响源图元。
opts 可带 FLOORS/MODE/LIMIT/... 和 OUTDIR（输出目录）。"
  "string"
  "示例: (at-bim:ai-batch-to-ifc '(\"a.dxf\" \"b.dwg\") '((\"OUTDIR\" . \"C:/tmp\")))"
  (setq outdir (at-bim:opt opts "OUTDIR" nil)
        out "")
  (if (and outdir (not (vl-file-directory-p outdir)))
      (vl-catch-all-apply 'vl-mkdir (list outdir)))
  (foreach f files
    (setq ext (strcase (vl-filename-extension f))
          base (vl-filename-base f)
          ifc (if outdir
                  (strcat outdir "/" base ".ifc")
                  (strcat (vl-filename-directory f) "/" base ".ifc"))
          iopt (vl-remove-if
                (function (lambda (p)
                            (member (car p) '("DWG" "DXF" "IFC" "OUTDIR"))))
                opts)
          input (if (equal ext ".DWG")
                    (list (cons "DWG" f))
                    (list (cons "DXF" f))))
    (at-bim:ai-clear-model)
    (setq a (append input (list (cons "IFC" ifc)) iopt))
    (setq rep (at-bim:guard 'at-bim:ai-dwg-to-ifc (list a)))
    (setq out (strcat out (if (= out "") "" " || ") f " => " rep)))
  (at-bim:ai-clear-model)
  out)

(defun at-bim:ai-batch-dir-to-ifc (dir opts / files f lst)
  "AI 入口：目录下所有 DXF/DWG → IFC，返回批量报告。"
  "string"
  "示例: (at-bim:ai-batch-dir-to-ifc \"C:/tmp\" '(("OUTDIR" . \"C:/tmp/ifc\")))"
  (setq files (append (vl-directory-files dir "*.dxf" 1)
                      (vl-directory-files dir "*.dwg" 1)))
  (setq lst nil)
  (foreach f files
    (setq lst (cons (strcat dir "/" f) lst)))
  (if (null lst)
      "FAIL: 目录内没有 DXF/DWG"
      (at-bim:ai-batch-to-ifc (reverse lst) opts)))

(defun at-bim:ai-dwg-to-ifc (opts
                             / ifc dxf dwg temp ana mode tch t3 rep nwall ncol nopen nspace nfloor)
  "AI 入口：当前/外部 DWG → IFC4，返回一行报告；失败返回 FAIL 原因。
opts（字符串键）：
  (\"IFC\" . path)       输出 IFC；默认当前 DWG 同目录 <图名>.ifc
  (\"DXF\" . path)       直接用已有 DXF，跳过 DXFOUT
  (\"DWG\" . path)       外部 DWG：用 AccoreConsole 导出 DXF 后导入
  (\"MODE\" . \"AUTO\")   AUTO/TCH/T3/BOTH；BOTH=TCH 主体 + T3 竖向墙
  (\"FLOORS\" . T)       导入后逐层生成楼地面（默认 T）
  (\"FLOOR-MODE\" . \"AUTO\") AUTO/ROOMS
  (\"FLOOR-TH\" . 100.0)
  (\"LIMIT\" . n) 等    透传给 DXF/T3 导入
  (\"KEEP-DXF\" . T)     保留临时 DXF
若当前图已有 at-bim 构件，则直接导出 IFC，不重复导入。"
  "string"
  "示例: (at-bim:ai-dwg-to-ifc '(("IFC" . \"C:/tmp/a.ifc\") (\"FLOORS\" . T)))"
  (cond
    ((at-bim:elems nil)
     (setq ifc (at-bim:opt opts "IFC"
                           (strcat (getvar "DWGPREFIX")
                                   (vl-filename-base (getvar "DWGNAME")) ".ifc")))
     (strcat "mode=existing | " (at-bim:ai-export-ifc ifc)))
    (T
     (setq dxf (at-bim:opt opts "DXF" nil)
           dwg (at-bim:opt opts "DWG" nil)
           temp (null dxf))
     (cond
       (dxf)
       (dwg (setq dxf (at-bim:dxf-export-dwg dwg nil)))
       (T (setq dxf (at-bim:dxf-export-current nil))))
     (cond
       ((null dxf) "FAIL: 当前 DWG 导出 DXF 失败")
       (T
        (setq ana (at-bim:dxf-analyze dxf))
        (cond
          ((null ana)
           (if temp (vl-file-delete dxf))
           (strcat "FAIL: 无法读取 DXF " dxf))
          (T
           (setq tch (length (cdr (assoc "WALLS" ana)))
                 t3 (length (cdr (assoc "LINES" ana)))
                 mode (strcase (at-bim:opt opts "MODE" "AUTO")))
           (cond
             ((and (equal mode "TCH") (<= tch 0))
              (if temp (vl-file-delete dxf))
              "FAIL: 未识别到 TCH_WALL")
             ((and (equal mode "T3") (<= t3 0))
              (if temp (vl-file-delete dxf))
              "FAIL: 未识别到 WALL 图层双线")
             ((and (equal mode "AUTO") (<= tch 0) (<= t3 0))
              (if temp (vl-file-delete dxf))
              "FAIL: 未识别到 TCH_WALL 或 WALL 图层双线")
             (T
              (setq rep (at-bim:dwg-import dxf opts mode tch t3)
                    nwall (length (at-bim:elems 1))
                    ncol (length (at-bim:elems 2))
                    nopen (at-bim:dwg-count-openings)
                    nspace (length (at-bim:elems 11))
                    nfloor (at-bim:dwg-add-floors opts)
                    ifc (at-bim:opt opts "IFC"
                                    (strcat (getvar "DWGPREFIX")
                                            (vl-filename-base (getvar "DWGNAME"))
                                            ".ifc")))
              (if temp (if (not (at-bim:opt opts "KEEP-DXF" nil))
                           (vl-file-delete dxf)))
              (strcat "mode=" mode
                      " tch=" (itoa tch)
                      " t3=" (itoa t3)
                      " walls=" (itoa nwall)
                      " columns=" (itoa ncol)
                      " openings=" (itoa nopen)
                      " spaces=" (itoa nspace)
                      " floors=" (itoa nfloor)
                      " | " rep
                      " | " (at-bim:ai-export-ifc ifc)))))))))))



(defun at-bim:wall-layers-ui (/ s)
  "交互：输入墙体材料层，如 C30:200,XPS:50。"
  "nil"
  "示例: (at-bim:wall-layers-ui)"
  (@:help '("输入墙体材料层：材质:厚度,材质:厚度（单位 mm）"))
  (setq s (getstring "\n墙体材料层 <C30:200>:"))
  (if (= s "") (setq s "C30:200"))
  (at-bim:ai-set-wall-layers-spec s)
  (princ (strcat "\n墙体材料层：" s))
  (princ))

(defun at-bim:dwg-file-to-ifc-ui (/ dwg ifc)
  "交互：选择外部 DWG，转成 IFC（需要 AccoreConsole，Windows/AutoCAD）。"
  "nil"
  "示例: (at-bim:dwg-file-to-ifc-ui)"
  (@:help '("选择外部 DWG → AccoreConsole 转 DXF → 导入 → IFC"))
  (setq dwg (getfiled "选择 DWG" "" "dwg" 0))
  (if (null dwg)
      (princ "\n已取消。")
      (progn
        (setq ifc (getfiled "保存 IFC"
                            (strcat (vl-filename-directory dwg) "/"
                                    (vl-filename-base dwg) ".ifc")
                            "ifc" 1))
        (if ifc
            (princ (strcat "\n" (at-bim:guard
                                  'at-bim:ai-dwg-to-ifc
                                  (list (list (cons "DWG" dwg)
                                              (cons "IFC" ifc)
                                              (cons "FLOORS" T))))))
            (princ "\n已取消。"))))
  (princ))


(defun at-bim:batch-dir-ui (/ dir out)
  "交互：输入源目录，批量转换目录内 DXF/DWG 为 IFC。"
  "nil"
  "示例: (at-bim:batch-dir-ui)"
  (@:help '("输入源目录，批量把目录内 DXF/DWG 转成 IFC"))
  (setq dir (getstring "\n源目录: "))
  (if (= dir "")
      (princ "\n已取消。")
      (progn
        (setq out (getstring "\n输出目录（回车=同源）: "))
        (if (= out "") (setq out dir))
        (princ (strcat "\n" (at-bim:guard
                              'at-bim:ai-batch-dir-to-ifc
                              (list dir (list (cons "OUTDIR" out)
                                              (cons "FLOORS" T))))))))
  (princ))

(defun at-bim:dwg-to-ifc-ui (/ path)
  "交互：当前 DWG → IFC（自动 TCH/T3，默认生成楼地面）。"
  "nil"
  "示例: (at-bim:dwg-to-ifc-ui)"
  (@:help '("当前 DWG → 临时 DXF → 自动导入 TCH/T3 → IFC4"))
  (setq path (getfiled "保存 IFC"
                       (strcat (getvar "DWGPREFIX")
                               (vl-filename-base (getvar "DWGNAME")) ".ifc")
                       "ifc" 1))
  (if path
      (princ (strcat "\n" (at-bim:guard
                           'at-bim:ai-dwg-to-ifc
                           (list (list (cons "IFC" path)
                                       (cons "FLOORS" T))))))
      (princ "\n已取消。"))
  (princ))

(defun at-bim:export-ifc-ui (/ path)
  "交互：把当前 at-bim 模型导出为 IFC，另存为。"
  "nil"
  "示例: (at-bim:export-ifc-ui)"
  (@:help '("把当前 BIM 构件导出为 IFC4"))
  (setq path (getfiled "保存 IFC"
                       (strcat (getvar "DWGPREFIX")
                               (vl-filename-base (getvar "DWGNAME")) ".ifc")
                       "ifc" 1))
  (if path
      (princ (strcat "\n" (at-bim:guard 'at-bim:ai-export-ifc (list path))))
      (princ "\n已取消。"))
  (princ))

(princ)
