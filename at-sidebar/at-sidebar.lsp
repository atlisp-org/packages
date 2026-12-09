;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'at-sidebar:first 用于 应用包 at-sidebar 的 第一个配置项 first 
;; (@:define-config 'at-sidebar:first "我是配置项 at-sidebar:first 的值" "这个配置项的用途说明。")
;; (@:get-config 'at-sidebar:first) ;; 获取配置顶的值
;; (@:set-config 'at-sidebar:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单 
(@:add-menu "@侧边栏" "加载侧边栏" "(at-sidebar:load)" )
(@:add-menu "@侧边栏" "编译侧边栏" "(at-sidebar:compile)" )

;; ---------------------------------------------------------------------------
;; 版本矩阵（借鉴 AutoCAD-CS 的 HostCompatibility）
;; AutoCAD 2021-2024 / 2025-2026 / 2027 的 .NET 运行时与 AutoCAD.NET API 不同，
;; 不能用一个 DLL 通吃。net/ 下按系列放子目录，加载器按 ACADVER 选择；找不到
;; 新布局时回退旧的 net/at-sidebar-AutoCAD.dll，保证老安装不被破坏。
;; ---------------------------------------------------------------------------
;; ---- @lisp base 兼容层：老 base（无 perf/state）时安静降级 ----
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:state-save) '(SUBR USUBR)))
  (defun @:state-save (names) nil))
(if (not (member (type @:state-restore) '(SUBR USUBR)))
  (defun @:state-restore (saved) t))
(if (not (member (type @:view-save) '(SUBR USUBR)))
  (defun @:view-save () nil))
(if (not (member (type @:view-restore) '(SUBR USUBR)))
  (defun @:view-restore (saved) t))
;; ---------------------------------------------------------------------------

(defun at-sidebar:acad-family (/ v parts major minor)
  "按 ACADVER 返回 AutoCAD 系列目录名：2021-2024 / 2025-2026 / 2027；不支持返回 nil。"
  (setq v (getvar "ACADVER"))
  (setq parts (string:to-list v "."))
  (setq major (atoi (car parts))
        minor (atoi (if (cadr parts) (cadr parts) "0")))
  (cond
    ((and (= major 24) (<= minor 3)) "2021-2024")
    ((and (= major 25) (<= minor 1)) "2025-2026")
    ((= major 26) "2027")
    (t nil)))

(defun at-sidebar:net-dll (/ base plat fam legacy)
  "返回应 NETLOAD 的 DLL 路径；不支持的版本返回 nil 并给出提示。"
  (setq base (strcat (@::package-path "at-sidebar") "net/"))
  (cond
    (is-zwcad
     (setq plat "ZWCAD" legacy (strcat base "at-sidebar-ZWCAD.dll")))
    (is-gstarcad
     (setq plat "GstarCAD" legacy (strcat base "at-sidebar-GstarCAD.dll")))
    (t
     (setq plat "AutoCAD"
           fam   (at-sidebar:acad-family)
           legacy (strcat base "at-sidebar-AutoCAD.dll"))))
  (cond
    ;; 新布局：net/<系列>/at-sidebar-AutoCAD.dll
    ((and fam (findfile (strcat base fam "/at-sidebar-AutoCAD.dll"))))
    ;; 旧布局只对 2021-2024 / ZWCAD / GStarCAD 兼容；2025+ 不能用 net48 旧 DLL
    ((and (or (null fam) (equal fam "2021-2024")) (findfile legacy)))
    (t nil)))

(defun at-sidebar:load (/ netdll new-netdll fam t0)
  (setq fam (if is-zwcad "ZWCAD"
              (if is-gstarcad "GstarCAD" (at-sidebar:acad-family))))
  (setq netdll (at-sidebar:net-dll))
  (cond
    ((null netdll)
     (cond
       ;; 2021-2024 / ZWCAD / GStarCAD 仍可走旧的 compile.bat（默认 net48）
       ((or (null fam) (member fam '("ZWCAD" "GstarCAD" "2021-2024")))
        (@::@log "INFO" "at-sidebar: no DLL found, compiling.")
        (at-sidebar:compile))
       (t
        (princ (strcat "\nat-sidebar: " fam " 模块未安装。\n"
                       "at-sidebar: 请运行 build-matrix.ps1 -Family " fam
                       " 后重新加载。\n")))))
    (t
     ;; 只有加载旧布局（net/ 根目录）时才按源码时间触发编译；
     ;; net/<系列>/ 是 build-matrix.ps1 产物，不能被默认 dotnet build 覆盖。
     (if (and (not (and fam (vl-string-search (strcat "/" fam "/") netdll)))
              (< (@::mktime1900 (vl-file-systime netdll))
                 (@::mktime1900 (vl-file-systime (strcat (@::package-path "at-sidebar") "at-sidebar.slnx")))))
         (at-sidebar:compile))
     ;; NETLOAD 会锁定 DLL；复制带时间戳的副本再加载（旧行为）
     (setq new-netdll (strcat netdll "." (@::timestamp) ".dll"))
     (vl-file-copy netdll new-netdll)
     (princ (strcat "\nat-sidebar: loading " fam " -> " new-netdll))
     (setq t0 (@:perf-now))
     (command-s "netload" (findfile new-netdll))
     (@:perf-record "at-sidebar:netload" (- (@:perf-now) t0))
     (command "@Palette"))))
(defun at-sidebar:compile ()
  (setq netdll
	(strcat (@::package-path  "at-sidebar")
		"net/at-sidebar-"
		(cond
		 (is-zwcad
		  "ZWCAD")
		 (is-gstarcad
		  "GstarCAD")
		 (t
		 "AutoCAD"))
		".dll"))
  
  (progn
    (@::@log "INFO" "编译 at-sidebar")
    (if (or (system:which "dotnet")
	    (findfile "C:\\Program Files\\dotnet\\dotnet.exe"))
	(command "start"
		 (findfile (strcat (@::package-path  "at-sidebar")
				   "compile.bat"))
		 )
      (progn
	(@::@log "WARN" "没有发现 .NET SDK开发环境,请在成功安装 .NET SDK后重试.")
	(command "start"
		 (findfile (strcat (@::package-path  "at-sidebar")
				   "install-dotnet.bat"))
		 )
	))
    ))
(defun at-sidebar:make-pattern-img ()
  "开发版本"
  (setq pat-files (vl-directory-files (strcat @::*prefix*"pattern/") "*.pat" 1))
  (setq rec
	(entity:make-rectangle '(0 0)'(200 200)))
  (setq box (entity:getbox rec 0))
  (setvar "hpscale" 75)
  (setvar "cmdecho" 0)
  (foreach
   patfile% pat-files
   (setvar "hpname" (vl-filename-base patfile%))

   (if(not (findfile (strcat @::*prefix*"pattern/"(getvar "hpname")".png")))
       (progn
	 (command "-hatch" "s" rec "" "")
	 (vla-regen *DOC* acAllViewports)
	 (command "-plot" "y" "" "PublishToWeb PNG.pc3" "200x200" 
		  "P" "n" "w" (car box)(cadr box) "f" "c" "y" (@:get-config 'base:ctb) "y" "a"
		  (strcat @::*prefix*"pattern/" (getvar "hpname")".png")  "n" "y" )
	 (mapcar 'entdel (pickset:to-list (ssget "x" '((0 . "hatch")))))
	 )))
  (setvar "cmdecho" 1)
  (entdel rec)
  (princ)
  )
(defun at-sidebar:split-acadpat ()
  (setq patfp (open (strcat @::*prefix* "acadiso.pat") "r"))
  (while (setq line (read-line patfp))
    (cond
     ((= 42 (ascii line))
      ;;关闭前一个
      (if opatfp (close opatfp))
      (setq opatfile (vl-string-trim "*" (car (string:to-list line ","))))
      (setq opatfp (open (strcat @::*prefix* opatfile".pat")"w" "utf8"))
      (write-line line opatfp))
     (t
      (write-line line opatfp))))
  (if opatfp (close opatfp))
  (if patfp (close patfp))
  )
(defun at-sidebar:make-library-img ()
  "开发版本"
  (setq pat-files (vl-directory-files (strcat @::*prefix*"standard/lib/说明/") "*.dwg" 1))
  (setq rec
	(entity:make-rectangle '(0 0)'(200 200)))
  (setq box (entity:getbox rec 0))
  (setvar "hpscale" 75)
  (setvar "cmdecho" 0)
  (foreach
   patfile% pat-files
   (setvar "hpname" (vl-filename-base patfile%))

   (if(not (findfile (strcat @::*prefix*"pattern/"(getvar "hpname")".png")))
       (progn
	 (command "-hatch" "s" rec "" "")
	 (vla-regen *DOC* acAllViewports)
	 (command "-plot" "y" "" "PublishToWeb PNG.pc3" "200x200" 
		  "P" "n" "w" (car box)(cadr box) "f" "c" "y" (@:get-config 'base:ctb) "y" "a"
		  (strcat @::*prefix*"pattern/" (getvar "hpname")".png")  "n" "y" )
	 (mapcar 'entdel (pickset:to-list (ssget "x" '((0 . "hatch")))))
	 )))
  (setvar "cmdecho" 1)
  (entdel rec)
  (princ)
  )
(defun at-sidebar:insertlib (blkname / dwgfile content)
  ;; TODO: 下载pat
  (setq dwgfile (strcat @::*prefix* "dw/" blkname".dwg"))
  (@::mkdir (@::path (vl-filename-directory dwgfile)))
  ;;比较时间
  (if (or (not (findfile dwgfile))
      	  (< (@::mktime1900(vl-file-systime dwgfile))
	     (@::get-filemtime-from-web blkname)))
      (progn
	(vl-file-delete dwgfile)
	(@::down-by-base64
	 (strcat (@::uri)"/dw/library/"blkname".dwg")
	 dwgfile
	 (@::timestamp)
	 )
	))
  
  (if (findfile dwgfile)
      (progn
	(block:insert (last (@::path blkname))
		      (@::path-os
		       (strcat (vl-filename-directory dwgfile)"/"))
		      (getpoint "请给出插入点:") 0 1)
	)
    (@::@log "WARN" "下载 图库 文件失败")
    ))
(defun at-sidebar:hatch (patname / patfile content)
  ;; TODO: 下载pat
  (setq patfile (strcat @::*prefix* patname".pat"))
  (if (and (not (findfile patfile))
	   (setq content (@::@get (strcat (@::uri)"/dw/pat/"patname".pat"))))
      (progn
	;;处理乱码
	(setq lines (string:to-list content "\n"))
	(setq patfp  (open patfile "w"))
	(write-line (strcat  "*" patname) patfp)
	(foreach line% (cdr lines)
		 (if (not (member (chr (ascii line%))'("*"";")))
		     (write-line
		      (vl-string-trim "\r" line%)
		      patfp)))
	(close patfp))
    (@::@log "WARN" "下载 pat 文件失败")
    )
  
  (if (findfile patfile)
      (progn
	(setvar "hpname" patname)
	(command "-hatch")
	)))
(defun at-sidebar:solve-self-reference ()
  "解决自参照问题"
  (if (member (setq bname (vl-filename-base(getvar "dwgname")))(block:list))
      (mapcar
       '(lambda(x)
          (vla-explode (e2o x))
          (entdel x)
          )
       (pickset:to-list (ssget "x" (list '(0 . "insert")(cons 2  bname))))))
  (vla-purgeall *DOC*)
  (vla-put-origin *ms*
                  (point:to-ax
                   (point:centroid (pickset:getbox (ssget "x")0))))
  )
(defun at-sidebar:thumbnail ()
  (if (or (= acMax(vla-get-WindowState *ACAD*))
	  (= acMin(vla-get-WindowState *ACAD*)))
      (vla-put-WindowState *ACAD* acNorm))
  (setvar "THUMBSAVE" 1)
  (vla-put-width *ACAD* 1000)(vla-put-height *ACAD* 1000)(command "zoom""e")
  )
