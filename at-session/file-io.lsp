;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-session 文件输出 file-io.lsp
;; 复现三领设计 SLdesign 的：存为 DXF（sl-dxf）/ 局部存盘 jbcp / 暂存 slqsave
;; AI 入口：at-session:ai-save-dxf / at-session:ai-save-partial / at-session:ai-quick-save
;; 命令: C:SLDXF / C:JBCP / C:SLQSAVE
;;
;; 说明：导出走 ActiveX Document.Export + 临时选择集，不发命令行、不弹对话框，
;;       agent/MCP 调用不会卡在 DXFOUT/WBLOCK 的交互提示上。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:add-menus
 '(("会话管理"
    ("存为 DXF" "(at-session:save-dxf)")
    ("局部存盘(选窗导出 DXF)" "(at-session:save-partial)")
    ("暂存(备份当前图)" "(at-session:quick-save)"))))

;;; ---------------------------------------------------------------
;;; 内部工具
;;; ---------------------------------------------------------------

(defun at-session:doc ()
  "内部：当前文档对象。"
  "VLA 对象"
  "(at-session:doc)"
  (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun at-session:dxf-path (file / ext)
  "内部：补全 DXF 扩展名。"
  "字符串或 nil"
  "(at-session:dxf-path \"C:/tmp/a\") => \"C:/tmp/a.dxf\""
  (if (and (eq 'str (type file)) (/= file ""))
      (progn
        (setq ext (vl-filename-extension file))
        (if (and ext (= ".DXF" (strcase ext)))
            file
            (strcat file ".dxf")))
      nil))

(defun at-session:export-selset (ss file / doc sets selset arr i r base)
  "内部：用 ActiveX Export 把选择集导出为 DXF，返回生成的文件路径或 nil。
  说明: Export 会自动追加扩展名，这里先去掉扩展名再导出；
        不发命令行、不弹对话框；导出后删除临时选择集。"
  "字符串或 nil"
  "(at-session:export-selset (ssget \"_X\") \"C:/tmp/a.dxf\")"
  (setq doc (at-session:doc))
  (setq sets (vla-get-SelectionSets doc))
  (vl-catch-all-apply
   (function (lambda () (vla-Delete (vla-Item sets "atlisp_export")))))
  (setq selset (vl-catch-all-apply 'vla-Add (list sets "atlisp_export")))
  (if (or (null selset) (vl-catch-all-error-p selset))
      (progn (princ "at-session: 无法创建临时选择集") nil)
      (progn
        (setq arr (vlax-make-safearray vlax-vbObject
                                       (cons 0 (1- (sslength ss))))
              i 0)
        (repeat (sslength ss)
          (vlax-safearray-put-element
           arr i (vlax-ename->vla-object (ssname ss i)))
          (setq i (1+ i)))
        (vla-AddItems selset arr)
        (setq base (vl-filename-base file))
        (setq base (strcat (vl-filename-directory file) "/" base))
        (setq r (vl-catch-all-apply 'vla-Export
                                    (list doc base "DXF" selset)))
        (vl-catch-all-apply 'vla-Delete (list selset))
        (cond
          ((vl-catch-all-error-p r)
           (princ (strcat "\nat-session: 导出失败 "
                          (vl-catch-all-error-message r)))
           nil)
          ((findfile (strcat base ".dxf")) (strcat base ".dxf"))
          (t (princ "\nat-session: 导出未生成文件") nil)))))

(defun at-session:ai-save-dxf (file / ss res)
  "AI 入口：把当前图形导出为 DXF 文件，返回文件全路径，失败返回 nil。
  file: 目标文件（不带扩展名时自动补 .dxf）。
  说明: 走 ActiveX Export，不弹对话框；空图时退回 DXFOUT。
  示例: (at-session:ai-save-dxf \"C:/tmp/out.dxf\")"
  "字符串或 nil"
  "(at-session:ai-save-dxf \"C:/tmp/out.dxf\")"
  (cond
    ((null (setq file (at-session:dxf-path file)))
     (princ "at-session: 存为 DXF - 文件名无效") nil)
    (t
     (setq ss (ssget "_X"))
     (setq res (if ss (at-session:export-selset ss file)))
     (if (null res)
         ;; 空图或 Export 不可用：用 DXFOUT（FILEDIA=0 避免弹窗）
         (progn
           (setvar "FILEDIA" 0)
           (vl-cmdf "_.DXFOUT" file "")
           (setvar "FILEDIA" 1)
           (if (findfile file) file
               (progn (princ "at-session: 存为 DXF 未生成文件") nil)))
         res))))

(defun at-session:window-ss (p1 p2 / minx maxx miny maxy out box i)
  "内部：窗口内图元选择集（纯 WCS 包围盒判断）。
  说明: 部分 CAD 的 ssget \"_W\" 只认当前视图内的图元，这里改为遍历数据库
        再按包围盒过滤，保证窗口外/屏幕外图元也能正确选中。"
  "选择集或 nil"
  "(at-session:window-ss '(0 0) '(5000 5000))"
  (setq minx (min (car p1) (car p2))
        maxx (max (car p1) (car p2))
        miny (min (cadr p1) (cadr p2))
        maxy (max (cadr p1) (cadr p2))
        out (ssadd))
  (foreach e (pickset:to-list (ssget "_X"))
    (setq box (vl-catch-all-apply 'entity:getbox (list e 0.0)))
    (if (and (not (vl-catch-all-error-p box)) box
             (>= (car (car box)) (- minx 0.001))
             (<= (car (cadr box)) (+ maxx 0.001))
             (>= (cadr (car box)) (- miny 0.001))
             (<= (cadr (cadr box)) (+ maxy 0.001)))
        (ssadd e out)))
  (if (> (sslength out) 0) out nil))

(defun at-session:ai-save-partial (p1 p2 file / ss res)
  "AI 入口：把窗口内图元导出为独立 DXF（局部存盘），返回文件路径。
  p1/p2: 窗口两个角点；file: 目标文件（自动补 .dxf）。
  说明: 等价于三领的「局部存盘」，输出 DXF；如需 DWG 可在 CAD 中另存。
  示例: (at-session:ai-save-partial '(0 0) '(5000 5000) \"C:/tmp/part\")"
  "字符串或 nil"
  "(at-session:ai-save-partial (getpoint) (getpoint) \"C:/tmp/part\")"
  (cond
    ((or (null p1) (null p2))
     (princ "at-session: 局部存盘 - 缺少窗口角点") nil)
    ((null (setq file (at-session:dxf-path file)))
     (princ "at-session: 局部存盘 - 文件名无效") nil)
    (t
     (setq ss (at-session:window-ss p1 p2))
     (cond
       ((null ss)
        (princ "at-session: 局部存盘 - 窗口内没有图元") nil)
       (t
        (setq res (at-session:export-selset ss file))
        (if res
            (progn
              (princ (strcat "\n已导出 " (itoa (sslength ss)) " 个图元: " res))
              res)
            nil))))))

(defun at-session:ai-quick-save (/ src dir name dst)
  "AI 入口：暂存——把当前 DWG 复制一份带时间戳的备份，返回备份文件路径。
  备份目录: 当前图纸目录下的 backup/；失败返回 nil。
  示例: (at-session:ai-quick-save)"
  "字符串或 nil"
  "(at-session:ai-quick-save)"
  (setq src (findfile (strcat (getvar "DWGPREFIX") (getvar "DWGNAME"))))
  (cond
    ((or (null src) (not (findfile src)))
     (princ "at-session: 暂存 - 当前图纸尚未保存到磁盘") nil)
    (t
     (setq dir (strcat (getvar "DWGPREFIX") "backup\\"))
     (if (not (vl-file-directory-p dir))
         (vl-mkdir dir))
     (setq name (vl-filename-base src)
           dst (strcat dir name "-" (at-session:stamp) ".dwg"))
     (if (vl-file-copy src dst)
         (progn (princ (strcat "\n已暂存: " dst)) dst)
         (progn (princ "at-session: 暂存复制失败") nil)))))

(defun at-session:stamp (/ t1)
  "内部：时间戳字符串 yyyy-mm-dd-hhmm（月份用 mo）。"
  "字符串"
  "(at-session:stamp) => \"2026-11-17-1830\""
  (setq t1 (vl-catch-all-apply
            'menucmd
            (list "M=$(edtime,$(getvar,date),yyyy-mo-dd-hhmm)")))
  (if (or (vl-catch-all-error-p t1) (null t1) (= t1 ""))
      (itoa (fix (getvar "CDATE")))
      t1))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-session:save-dxf (/ file)
  "交互入口：当前图形另存为 DXF。"
  "字符串或 nil"
  "(at-session:save-dxf)"
  (setq file (getfiled "存为 DXF"
                       (strcat (getvar "DWGPREFIX")
                               (vl-filename-base (getvar "DWGNAME")))
                       "dxf" 1))
  (if file (at-session:ai-save-dxf file)))

(defun at-session:save-partial (/ p1 p2 file)
  "交互入口：局部存盘（窗口导出 DXF）。"
  "字符串或 nil"
  "(at-session:save-partial)"
  (if (and (setq p1 (getpoint "\n窗口第一角点: "))
           (setq p2 (getpoint p1 "\n对角点: ")))
      (progn
        (setq file (getfiled "局部存盘" (getvar "DWGPREFIX") "dxf" 1))
        (if file (at-session:ai-save-partial p1 p2 file)))))

(defun at-session:quick-save (/)
  "交互入口：暂存（备份当前图）。"
  "字符串或 nil"
  "(at-session:quick-save)"
  (at-session:ai-quick-save))

(defun c:sldxf () "命令入口：另存为 DXF。" (at-session:save-dxf) (princ))
(defun c:jbcp () "命令入口：局部存盘。" (at-session:save-partial) (princ))
(defun c:slqsave () "命令入口：暂存备份。" (at-session:quick-save) (princ))

(princ)
