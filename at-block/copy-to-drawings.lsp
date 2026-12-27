;;; copy-to-drawings.lsp
;;; 将当前图纸中选定的对象复制到其他图纸文件，无需在编辑器中打开目标图纸。
;;; 支持 dwg/dwt/dws 格式，自动处理图层、线型及布局的导入。
;;; 基于 Lee Mac 的 Copy2Drawings v1.3 重构，适配 @block: 命名空间。
;;;----------------------------------------------------------------------
;;;  Author:  Lee Mac, Copyright © 2013  -  www.lee-mac.com
;;;  Refactored for @block: namespace
;;;----------------------------------------------------------------------

(defun c:copy-to-drawings ( / *error* _getitem acd app dbx doc dwl err inc lst msg sel tab var vrs )

    (defun *error* ( msg )
        (if (and (= 'vla-object (type dbx)) (not (vlax-object-released-p dbx)))
            (vlax-release-object dbx)
        )   
        (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
            (princ (strcat "\n错误: " msg))
        )
        (princ)
    )

    (defun _getitem ( col itm )
        (if (not (vl-catch-all-error-p (setq itm (vl-catch-all-apply 'vla-item (list col itm)))))
            itm
        )
    )

    (setq app (vlax-get-acad-object)
          acd (vla-get-activedocument app)
          tab (if (= 1 (getvar 'cvport)) (getvar 'ctab) "Model")
          cnt 0
    )
    (cond
        (   (not
                (and
                    (setq sel (ssget (list '(0 . "~VIEWPORT") (cons 410 tab))))
                    (setq lst (@block:copy:getfiles "选择要复制到的图纸" "" "dwg;dwt;dws"))
                )
            )
            (princ "\n*取消*")
        )
        (   (progn
                (setq dbx
                    (vl-catch-all-apply 'vla-getinterfaceobject
                        (list (setq app (vlax-get-acad-object))
                            (if (< (setq vrs (atoi (getvar 'acadver))) 16)
                                "objectdbx.axdbdocument" (strcat "objectdbx.axdbdocument." (itoa vrs))
                            )
                        )
                    )
                )
                (or (null dbx) (vl-catch-all-error-p dbx))
            )
            (prompt "\n无法连接 ObjectDBX 接口。")
        )
        (   t
            (vlax-for doc (vla-get-documents app)
                (setq dwl (cons (cons (strcase (vla-get-fullname doc)) doc) dwl))
            )
            (repeat (setq inc (sslength sel))
                (setq var (cons (vlax-ename->vla-object (ssname sel (setq inc (1- inc)))) var))
            )
            (setq var
                (vlax-make-variant
                    (vlax-safearray-fill
                        (vlax-make-safearray vlax-vbobject (cons 0 (1- (length var)))) var
                    )
                )
            )
            (foreach dwg lst
                (if
                    (or (setq doc (cdr (assoc (strcase dwg) dwl)))
                        (and (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbx dwg))))
                             (setq doc dbx)
                        )
                    )
                    (progn
                        (vla-copyobjects acd var
                            (vla-get-block
                                (cond
                                    (   (_getitem (vla-get-layouts doc) tab))
                                    (   (vla-add  (vla-get-layouts doc) tab))
                                )
                            )
                        )
                        (vla-saveas doc dwg)
                        (setq cnt (1+ cnt))
                    )
                    (princ (apply 'strcat (cons "\n无法连接文件: " (cdr (fnsplitl dwg)))))
                )
            )
            (setq msg
                (if (< 0 cnt)
                    (strcat "\n"
                        (itoa (sslength sel))
                        (if (= 1 (sslength sel))
                            " 个对象"
                            " 个对象"
                        )
                        " 复制到 " (itoa cnt)
                        (if (= 1 cnt)
                            " 张图纸。"
                            " 张图纸。"
                        )
                    )
                    ""
                )
            )
            (if (< 0 (setq err (- (length lst) cnt)))
                (setq msg
                    (strcat msg
                        "\n无法复制到 " (itoa err)
                        (if (= 1 err)
                            " 张图纸。"
                            " 张图纸。"
                        )
                    )
                )
            )
            (princ msg)
            (if (= 'vla-object (type dbx))
                (vlax-release-object dbx)
            )
        )
    )
    (princ)
)

;;------------------------=={ Get Files Dialog }==----------------------;;
;;                                                                      ;;
;;  An analog of the 'getfiled' function for multiple file selection.   ;;
;;----------------------------------------------------------------------;;
;;  Author:  Lee Mac, Copyright © 2012  -  www.lee-mac.com              ;;
;;----------------------------------------------------------------------;;
;;  Arguments:                                                          ;;
;;  msg - [str/nil] Dialog box label; 'Select Files' if nil or "".      ;;
;;  def - [str/nil] Default directory; dwgprefix if nil or "".          ;;
;;  ext - [str/nil] File extension filter (e.g. "dwg;lsp"); "*" if nil  ;;
;;----------------------------------------------------------------------;;
;;  Returns:  List of selected files, else nil                          ;;
;;----------------------------------------------------------------------;;
;;  Version 1.6    -    2016-03-21                                      ;;
;;----------------------------------------------------------------------;;

(defun @block:copy:getfiles (msg def ext)
    "文件多选面板薄包装：调用 lib 的 ui:select-files。
    行为与旧实现一致（返回按选择顺序的完整路径表；取消返回 nil）。"
    (if (null ui:select-files) (require 'ui:*))
    (if ui:select-files
        (ui:select-files msg def ext)
        (progn (princ "\n[at-block] 缺少 ui:select-files，请更新函数库（@i lib）。") nil)))


(defun @block:copy:listbox ( key lst )
    (start_list key)
    (foreach x lst (add_list x))
    (end_list)
    lst
)

(defun @block:copy:listfiles ( dir ext lst )
    (vl-remove-if '(lambda ( x ) (member (strcat dir "\\" x) lst))
        (cond
            (   (cdr (assoc dir dirdata)))
            (   (cdar
                    (setq dirdata
                        (cons
                            (cons dir
                                (append
                                    (@block:copy:sortlist (vl-remove "." (vl-directory-files dir nil -1)))
                                    (@block:copy:sort
                                        (if (member ext '(("") ("*")))
                                            (vl-directory-files dir nil 1)
                                            (vl-remove-if-not
                                                (function
                                                    (lambda ( x / e )
                                                        (and
                                                            (setq e (vl-filename-extension x))
                                                            (setq e (strcase (substr e 2)))
                                                            (vl-some '(lambda ( w ) (wcmatch e w)) ext)
                                                        )
                                                    )
                                                )
                                                (vl-directory-files dir nil 1)
                                            )
                                        )
                                    )
                                )
                            )
                            dirdata
                        )
                    )
                )
            )
        )
    )
)

(defun @block:copy:checkredirect ( dir / itm pos )
    (cond
        (   (vl-directory-files dir) dir)
        (   (and
                (=  (strcase (getenv "UserProfile"))
                    (strcase (substr dir 1 (setq pos (vl-string-position 92 dir nil t))))
                )
                (setq itm
                    (cdr
                        (assoc (substr (strcase dir t) (+ pos 2))
                           '(
                                ("my documents" . "Documents")
                                ("my pictures"  . "Pictures")
                                ("my videos"    . "Videos")
                                ("my music"     . "Music")
                            )
                        )
                    )
                )
                (vl-file-directory-p (setq itm (strcat (substr dir 1 pos) "\\" itm)))
            )
            itm
        )
        (   dir   )
    )
)

(defun @block:copy:sort ( lst )
    (apply 'append
        (mapcar '@block:copy:sortlist
            (vl-sort
                (@block:copy:groupbyfunction lst
                    (lambda ( a b / x y )
                        (and
                            (setq x (vl-filename-extension a))
                            (setq y (vl-filename-extension b))
                            (= (strcase x) (strcase y))
                        )
                    )
                )
                (function
                    (lambda ( a b / x y )
                        (and
                            (setq x (vl-filename-extension (car a)))
                            (setq y (vl-filename-extension (car b)))
                            (< (strcase x) (strcase y))
                        )
                    )
                )
            )
        )
    )
)

(defun @block:copy:sortlist ( lst )
    (mapcar (function (lambda ( n ) (nth n lst)))
        (vl-sort-i (mapcar '@block:copy:splitstring lst)
            (function
                (lambda ( a b / x y )
                    (while
                        (and
                            (setq x (car a))
                            (setq y (car b))
                            (= x y)
                        )
                        (setq a (cdr a)
                              b (cdr b)
                        )
                    )
                    (cond
                        (   (null x) b)
                        (   (null y) nil)
                        (   (and (numberp x) (numberp y)) (< x y))
                        (   (numberp x))
                        (   (numberp y) nil)
                        (   (< x y))
                    )
                )
            )
        )
    )
)

(defun @block:copy:groupbyfunction ( lst fun / tmp1 tmp2 x1 )
    (if (setq x1 (car lst))
        (progn
            (foreach x2 (cdr lst)
                (if (fun x1 x2)
                    (setq tmp1 (cons x2 tmp1))
                    (setq tmp2 (cons x2 tmp2))
                )
            )
            (cons (cons x1 (reverse tmp1)) (@block:copy:groupbyfunction (reverse tmp2) fun))
        )
    )
)

(defun @block:copy:splitstring ( str )
    (
        (lambda ( l )
            (read
                (strcat "("
                    (vl-list->string
                        (apply 'append
                            (mapcar
                                (function
                                    (lambda ( a b c )
                                        (cond
                                            (   (member b '(45 46 92))
                                                (list 32)
                                            )
                                            (   (< 47 b 58)
                                                (list b)
                                            )
                                            (   (list 32 34 b 34 32))
                                        )
                                    )
                                )
                                (cons nil l) l (append (cdr l) '(( )))
                            )
                        )
                    )
                    ")"
                )
            )
        )
        (vl-string->list (strcase str))
    )
)

(defun @block:copy:getfiled-dir ( msg dir / def p )
    "COM 不可用时的文件夹回退：用 getfiled 选目标文件夹内任一图纸，取所在目录。
msg: 对话框标题；dir: 默认目录。返回目录字符串，取消返回 nil。"
    (setq def
        (if (and (stringp dir) (/= dir "") (vl-file-directory-p (@block:copy:fixdir dir)))
            (strcat (@block:copy:fixdir dir) "\\")
            (getvar "DWGPREFIX")
        )
    )
    (princ "\n[at-block] Shell COM 不可用，请选择目标文件夹中的任一图纸以确定目录。")
    (if (setq p (getfiled (if (and msg (/= msg "")) msg "选择目标文件夹中的任一图纸")
                          def "dwg;dwt;dws" 0))
        (@block:copy:fixdir (vl-filename-directory p))
    )
)

(defun @block:copy:browseforfolder ( msg dir flg / com-fail err fld pth shl slf )
    "浏览目录：优先 Shell COM，COM 不可用时回退 getfiled 选文件取所在目录。
msg: 标题；dir: 默认目录；flg: BrowseForFolder 标志。返回目录字符串，取消返回 nil。"
    (setq err
        (vl-catch-all-apply
            (function
                (lambda ( / app hwd )
                    (setq app (vlax-get-acad-object)
                          shl (vla-getinterfaceobject app "shell.application"))
                    (if (or (null shl) (vl-catch-all-error-p shl))
                        (setq com-fail T)
                        (progn
                            (setq hwd (vl-catch-all-apply 'vla-get-hwnd (list app))
                                  fld (vlax-invoke-method shl 'browseforfolder
                                          (if (vl-catch-all-error-p hwd) 0 hwd) msg flg dir))
                            (if (and fld (not (vl-catch-all-error-p fld)))
                                (setq slf (vlax-get-property fld 'self)
                                      pth (@block:copy:fixdir (vlax-get-property slf 'path))
                                )
                            )
                        )
                    )
                )
            )
        )
    )
    (if (and slf (= 'vla-object (type slf)))
        (vl-catch-all-apply 'vlax-release-object (list slf))
    )
    (if (and fld (= 'vla-object (type fld)))
        (vl-catch-all-apply 'vlax-release-object (list fld))
    )
    (if (and shl (= 'vla-object (type shl)))
        (vl-catch-all-apply 'vlax-release-object (list shl))
    )
    (cond
        (   (and (stringp pth) (/= pth ""))
            pth
        )
        (   (or com-fail (vl-catch-all-error-p err))
            (@block:copy:getfiled-dir msg dir)
        )
    )
)

(defun @block:copy:full->relative ( dir path / p q )
    (setq dir (vl-string-right-trim "\\" dir))
    (cond
        (   (and
                (setq p (vl-string-position 58  dir))
                (setq q (vl-string-position 58 path))
                (/= (strcase (substr dir 1 p)) (strcase (substr path 1 q)))
            )
            path
        )
        (   (and
                (setq p (vl-string-position 92  dir))
                (setq q (vl-string-position 92 path))
                (= (strcase (substr dir 1 p)) (strcase (substr path 1 q)))
            )
            (@block:copy:full->relative (substr dir (+ 2 p)) (substr path (+ 2 q)))
        )
        (   (and
                (setq q (vl-string-position 92 path))
                (= (strcase dir) (strcase (substr path 1 q)))
            )
            (strcat ".\\" (substr path (+ 2 q)))
        )
        (   (= "" dir)
            path
        )
        (   (setq p (vl-string-position 92 dir))
            (@block:copy:full->relative (substr dir (+ 2 p)) (strcat "..\\" path))
        )
        (   (@block:copy:full->relative "" (strcat "..\\" path)))
    )
)

(defun @block:copy:str->lst ( str del / pos )
    (if (setq pos (vl-string-search del str))
        (cons (substr str 1 pos) (@block:copy:str->lst (substr str (+ pos 1 (strlen del))) del))
        (list str)
    )
)

(defun @block:copy:updatefilelist ( dir ext lst )
    (@block:copy:listbox "box1" (@block:copy:listfiles dir ext lst))
)

(defun @block:copy:updateselected ( dir lst )
    (@block:copy:listbox "box2" (mapcar '(lambda ( x ) (@block:copy:full->relative dir x)) lst))
    lst
)

(defun @block:copy:updir ( dir )
    (substr dir 1 (vl-string-position 92 dir nil t))
)

(defun @block:copy:fixdir ( dir )
    (vl-string-right-trim "\\" (vl-string-translate "/" "\\" dir))
)

(defun @block:copy:removeitems ( itm lst / idx )
    (setq idx -1)
    (vl-remove-if '(lambda ( x ) (member (setq idx (1+ idx)) itm)) lst)
)

;;----------------------------------------------------------------------;;

(vl-load-com)
(princ)

;;----------------------------------------------------------------------;;
;;                             End of File                              ;;
;;----------------------------------------------------------------------;;