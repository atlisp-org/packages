(@:add-menu (_ "Color") (_ "Modify color") "(at-color:change-color)")
(@:add-menu (_ "Color") (_ "Remove TrueColor") "(at-color:del-rgb)")
(@:add-menu (_ "Color") (_ "图变单色") "(at-color:one-color)")

(defun at-color:one-color (/ color obj-color ents)
  (@::prompt '("将图纸变为单一颜色" "所有图块定义均变色" "所选图元变色，如果没有选择图元，则整个dwg均变色"))
  (setq color (acad_colordlg 252 t))
  (if (null color)
      (progn (princ "\n已取消。") nil)
      (progn
	(defun chcolor (ent)
	  (cond
	    ((wcmatch (entity:getdxf ent 0) "TCH_*")
	     (vla-put-truecolor (e2o ent) obj-color))
	    (t (entity:putdxf ent 62 color))))

	(setq obj-color (vlax-create-object
			  (strcat "AutoCAD.AcCmColor." (substr (getvar "ACADVER") 1 2))))
	(vla-put-colorIndex obj-color color)
	;; 图元
	(setq ents (ssget))
	(if (null ents) (setq ents (ssget "x")))
	;; 所选图元变 252 色
	(mapcar 'chcolor (pickset:to-list ents))
	;; 块内图元变 252色
	(setq ents (mapcar
		     'block:ent-list
		     (vl-remove-if
		       '(lambda (x) (wcmatch x "*_Space*"))
		       (mapcar 'vla-get-name (block:list-blk-objs)))))
	(foreach lst-ent ents
	  (foreach ent lst-ent
	    (chcolor ent)))
	(vla-regen *DOC* :vlax-true)
	(princ))))
(defun at-color:del-rgb ()
  (@::prompt "框选要去除真彩色的图元,用索引色替换。")
  (prompt "请框选要去除真彩色的图元:")
  (entity:deldxf (ssget '((-4 . ">") (420 . 0))) 420))
;; R2: DCL 对话框数据表与生成器（不再写临时 dcl 后逐行解析）
(defun at-color:dcl-obj-colors ()
  "内部：快速改色对话框对象色按钮数据表（键字符串 . ACI 颜色号）。"
  "((key . color) ...)"
  "(at-color:dcl-obj-colors)"
  '(("1" . 1) ("2" . 2) ("3" . 3)
    ("4" . 4) ("5" . 5) ("6" . 6)
    ("7" . 7) ("8" . 8) ("9" . 9)))

(defun at-color:dcl-layer-colors ()
  "内部：快速改色对话框图层色按钮数据表（键字符串 . ACI 颜色号）。"
  "((key . color) ...)"
  "(at-color:dcl-layer-colors)"
  '(("51" . 1) ("52" . 2) ("53" . 3)
    ("54" . 4) ("55" . 5) ("56" . 6)
    ("57" . 7) ("58" . 8) ("59" . 9)))

(defun at-color:dcl-color-rows (buttons width / rows row n tile)
  "内部：把颜色按钮数据表按每行 3 个生成 :row DCL 行（width 为字符串）。"
  "DCL 行字符串列表"
  "(at-color:dcl-color-rows (at-color:dcl-obj-colors) \"5\")"
  (setq rows nil row "" n 0)
  (foreach b buttons
    (setq tile (strcat "      :image_button{key=\"" (car b)
                       "\";color=" (itoa (cdr b))
                       ";width=" width
                       ";height=1.6;horizontal_margin=none;}"))
    (setq row (strcat row tile)
          n (1+ n))
    (if (= (rem n 3) 0)
        (setq rows (append rows (list (strcat "     :row{" row "}")))
              row "")))
  (if (/= row "")
      (setq rows (append rows (list (strcat "     :row{" row "}")))))
  rows)

(defun at-color:dcl-button-row (buttons width / row tile)
  "内部：生成标签按钮（:buttonGL）:row DCL 行，buttons 为 ((key label) ...)。"
  "DCL 行字符串"
  "(at-color:dcl-button-row '((\"60\" \"其它\")) \"4\")"
  (setq row "")
  (foreach b buttons
    (setq tile (strcat "      :buttonGL{key=\"" (car b)
                       "\";label=\"" (cadr b)
                       "\";width=" width
                       ";height=1.6;horizontal_margin=none;}"))
    (setq row (strcat row tile)))
  (strcat "     :row{" row "}"))

(defun at-color:dcl-lines (/ lines x)
  "内部：由数据表程序化生成快速改色对话框 DCL 全部行。"
  "DCL 行字符串列表（首行为自定义 buttonGL 控件定义）"
  "(at-color:dcl-lines)"
  (setq lines
        (list
          "buttonGL:button{horizontal_margin=none;vertical_margin=none;} //自定义按钮"
          "  ksgs : dialog{"
          "  label=\"快速改色\";"
          "     :column{"
          "      :boxed_column{label=\"改对象颜色\";"))
  (foreach x (at-color:dcl-color-rows (at-color:dcl-obj-colors) "5")
    (setq lines (append lines (list x))))
  (setq lines (append lines
                      (list
                        (at-color:dcl-button-row
                          '(("11" "随层") ("12" "随块") ("10" "其它")) "5")
                        "    }"
                        "     :column{"
                        "      :boxed_column{label=\"改图层颜色\";")))
  (foreach x (at-color:dcl-color-rows (at-color:dcl-layer-colors) "4")
    (setq lines (append lines (list x))))
  (setq lines (append lines
                      (list
                        (at-color:dcl-button-row '(("60" "其它")) "4")
                        "    }"
                        "     cancel_button;"
                        "    }"
                        "  }"
                        "}")))
  lines)

(defun at-color:change-color (/ fname fn x dclid re)
  (setvar "cmdecho" 0)
  (vl-load-com)
  (setq fname (vl-filename-mktemp nil nil ".dcl"))
  (setq fn (open fname "w"))
  (if (null fn)
      (progn
        (princ "\nat-color: 无法创建临时 DCL 文件。")
        nil)
      (progn
        (foreach x (at-color:dcl-lines)
          (write-line x fn))
        (close fn)
        (setq dclid (load_dialog fname))
        (if (or (null dclid) (< dclid 0))
            (progn
              (vl-file-delete fname)
              (princ "\nat-color: DCL 对话框加载失败。")
              nil)
            (if (not (new_dialog "ksgs" dclid))
                (progn
                  (unload_dialog dclid)
                  (vl-file-delete fname)
                  (princ "\nat-color: DCL 对话框创建失败。")
                  nil)
                (progn
                  (foreach x (append (mapcar 'car (at-color:dcl-obj-colors))
                                     '("10" "11" "12")
                                     (mapcar 'car (at-color:dcl-layer-colors))
                                     '("60"))
                    (action_tile x (strcat "(done_dialog " x ")")))
                  (action_tile "cancel" "(done_dialog 0)")
                  (setq re (start_dialog))
                  (unload_dialog dclid)
                  (vl-file-delete fname)
                  (cond
                    ((= re 1) (GL:gs1))
                    ((= re 2) (GL:gs2))
                    ((= re 3) (GL:gs3))
                    ((= re 4) (GL:gs4))
                    ((= re 5) (GL:gs5))
                    ((= re 6) (GL:gs6))
                    ((= re 7) (GL:gs7))
                    ((= re 8) (GL:gs8))
                    ((= re 9) (GL:gs9))
                    ((= re 10) (GL:gsqt))
                    ((= re 11) (GL:gssc))
                    ((= re 12) (GL:gbyblock))
                    ((= re 51) (GL:gcs1))
                    ((= re 52) (GL:gcs2))
                    ((= re 53) (GL:gcs3))
                    ((= re 54) (GL:gcs4))
                    ((= re 55) (GL:gcs5))
                    ((= re 56) (GL:gcs6))
                    ((= re 57) (GL:gcs7))
                    ((= re 58) (GL:gcs8))
                    ((= re 59) (GL:gcs9))
                    ((= re 60) (GL:gcsqt)))
                  (princ)))))))

;;-----------------------------------------------------------------
					;改对象颜色
					;1红.2黄.3绿.4青.5蓝.6品红.7白.8灰.9浅灰.10紫色.11咖色		
(defun GL:gs1 () (GL:gdxys 1));红色
(defun GL:gs2 () (GL:gdxys 2))
(defun GL:gs3 () (GL:gdxys 3))
(defun GL:gs4 () (GL:gdxys 4))
(defun GL:gs5 () (GL:gdxys 5))
(defun GL:gs6 () (GL:gdxys 6))
(defun GL:gs7 () (GL:gdxys 7))
(defun GL:gs8 () (GL:gdxys 8))
(defun GL:gs9 () (GL:gdxys 9))
(defun GL:gs10 () (GL:gdxys 190))
(defun GL:gs11 () (GL:gdxys 15))
(defun GL:gsqt (/ yanse)
  (if (setq yanse (acad_colordlg 1))
    (GL:gdxys yanse)))

;;改颜色随层子程序
(defun GL:gssc (/ ss)
  (princ "颜色改为随层")
  (while (setq ss (ssget))
    (princ (strcat (itoa (sslength ss)) "个对象的颜色改为随层"))
    (command "change" ss "" "P" "C" "bylayer" "")) ;while
)

;;改颜色随块子程序
(defun GL:gbyblock (/ ss i)
  (princ "颜色改为随块")
  (while (setq ss (ssget ":s"))
    (setq i 0)
    (repeat (sslength ss)
      (entity:putdxf (ssname ss i) 62 0)
      (setq i (1+ i)))
    (princ (strcat (itoa (sslength ss)) "个对象的颜色改为随块")))
  (princ))

;;改对象颜色子程序
(defun GL:gdxys (dxys / en i obj ss)
  (while (setq ss (ssget ":s"))
    (princ (strcat "共改变了<" (itoa (sslength ss)) ">个对象的颜色"))
    (command "change" ss "" "p" "c" dxys "")) ;while
  (princ))

;;-----------------------------------------------------------------	
;;改图层颜色
(defun GL:gcs1 () (GL:gtcys 1))
(defun GL:gcs2 () (GL:gtcys 2))
(defun GL:gcs3 () (GL:gtcys 3))
(defun GL:gcs4 () (GL:gtcys 4))
(defun GL:gcs5 () (GL:gtcys 5))
(defun GL:gcs6 () (GL:gtcys 6))
(defun GL:gcs7 () (GL:gtcys 7))
(defun GL:gcs8 () (GL:gtcys 8))
(defun GL:gcs9 () (GL:gtcys 9))
(defun GL:gcs10 () (GL:gtcys 190))
(defun GL:gcs11 () (GL:gtcys 15))
(defun GL:gcsqt (/ yanse)
  (if (setq yanse (acad_colordlg 1))
    (GL:gtcys yanse)))
					;改图层颜色子程序
(defun GL:gtcys (yanse / acaddoc acadobj en i lay layobj obj ss vlay vlay1)
  (setq AcadObj (vlax-get-Acad-object)
        AcadDoc (vla-get-ActiveDocument AcadObj)
        LayObj  (vla-get-layers AcadDoc))
  (if (setq ss (ssget))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en   (ssname ss i) ;取图元名
              obj  (vlax-ename->vla-object en) ;转换图元
              lay  (vla-get-layer obj) ;图层名
              vlay (vla-item LayObj lay) ;转为VL图层名
        )
        (if (= (equal vlay vlay1) nil)
          (progn
            (vla-put-color vlay yanse) ;改图层颜色
            (setq vlay1 vlay)))
        (setq i (1+ i)))))
  (princ))
(defun C:shf ()
  (princ "\n图层颜色已恢复默认！cecolor")
  (setvar "cecolor" "bylayer")
  (princ));defun
