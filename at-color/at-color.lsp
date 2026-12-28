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
;; F4 自定义色库：3 组×9 色，配置存 @at-color:color-library（字符串序列化，内核可持久化）
(if @:define-config
    (@:define-config '@at-color:color-library
      "1,2,3,4,5,6,7,8,9;1,2,3,4,5,6,7,8,9;1,2,3,4,5,6,7,8,9"
      "快速改色对话框色库：3 组×9 个 ACI 颜色号，格式 组1(逗号分隔);组2;组3"))

(defun at-color:default-color-library ()
  "内部：默认色库（3 组×9 色，三组均为 1~9）。"
  "((1 ... 9) (1 ... 9) (1 ... 9))"
  "(at-color:default-color-library)"
  '((1 2 3 4 5 6 7 8 9)
    (1 2 3 4 5 6 7 8 9)
    (1 2 3 4 5 6 7 8 9)))

(defun at-color:lib-split (str sep / res cur i n c)
  "内部：按单字符 sep 拆分字符串，忽略空段。"
  "字符串列表"
  "(at-color:lib-split \"1,2\" \",\")"
  (setq res nil cur "" i 1 n (strlen str))
  (while (<= i n)
    (setq c (substr str i 1))
    (if (= c sep)
        (progn
          (if (/= cur "") (setq res (append res (list cur))))
          (setq cur ""))
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (append res (list cur))))
  res)

(defun at-color:lib-aci-str-p (s / i n c ok)
  "内部：判断字符串是否为 0~255 的整数字面量。"
  "T 或 nil"
  "(at-color:lib-aci-str-p \"190\")"
  (setq i 1 n (strlen s) ok (> n 0))
  (while (and ok (<= i n))
    (setq c (substr s i 1))
    (if (or (< c "0") (> c "9")) (setq ok nil))
    (setq i (1+ i)))
  (and ok (<= (atoi s) 255)))

(defun at-color:parse-color-group (grp default / res n x tok i)
  "内部：解析单个色库组为 9 个 ACI（0~255），不足补 default 对应位置。"
  "9 个颜色号的列表"
  "(at-color:parse-color-group \"1,2,3\" '(1 2 3 4 5 6 7 8 9))"
  (setq res nil n 0)
  (cond
    ((listp grp)
     (foreach x grp
       (if (and (< n 9) (numberp x) (>= x 0) (<= x 255))
           (setq res (append res (list (fix x)))
                 n (1+ n)))))
    ((and (= (type grp) 'STR) (/= grp ""))
     (foreach tok (at-color:lib-split grp ",")
       (setq tok (vl-string-trim " \t" tok))
       (if (and (< n 9) (at-color:lib-aci-str-p tok))
           (setq res (append res (list (atoi tok)))
                 n (1+ n))))))
  (setq i n)
  (while (< i 9)
    (setq res (append res (list (nth i default)))
          i (1+ i)))
  res)

(defun at-color:normalize-color-library (lib / groups def res g)
  "内部：把色库配置值规范化为 3 组×9 个 0~255 ACI 颜色号。"
  "3 组×9 色列表"
  "(at-color:normalize-color-library \"1,2,3,4,5,6,7,8,9\")"
  (setq def (at-color:default-color-library)
        groups nil)
  (cond
    ((and (listp lib) lib (numberp (car lib)))
     (setq groups (list lib)))
    ((listp lib)
     (setq groups lib))
    ((= (type lib) 'STR)
     (setq groups (at-color:lib-split lib ";"))))
  (setq res nil g 0)
  (while (< g 3)
    (setq res (append res (list (at-color:parse-color-group (nth g groups) (nth g def))))
          g (1+ g)))
  res)

(defun at-color:color-library->str (lib / s g grp i)
  "内部：把 3 组×9 色库序列化为配置字符串。"
  "字符串 \"组1;组2;组3\""
  "(at-color:color-library->str (at-color:default-color-library))"
  (setq s "" g 0)
  (while (< g 3)
    (if (> g 0) (setq s (strcat s ";")))
    (setq grp (nth g lib) i 0)
    (foreach x grp
      (if (> i 0) (setq s (strcat s ",")))
      (setq s (strcat s (itoa x))
            i (1+ i)))
    (setq g (1+ g)))
  s)

(defun at-color:get-color-library (/ raw)
  "读取快速改色对话框色库：3 组×9 个 ACI 颜色号（配置项 @at-color:color-library）。
   配置缺失或非法时回退默认色库（三组 1~9）。"
  "3 组×9 色列表 ((c1 ... c9) (c1 ... c9) (c1 ... c9))"
  "(at-color:get-color-library)"
  (setq raw (if @:get-config (@:get-config '@at-color:color-library)))
  (at-color:normalize-color-library raw))

(defun at-color:set-color-library (lib / norm)
  "设置快速改色对话框色库（最多 3 组×9 个 0~255 ACI 颜色号），写入配置 @at-color:color-library。
   lib 可为 3 组列表、单组列表或 \"组1;组2;组3\" 字符串；不足补默认，非法项忽略。"
  "规范化后的 3 组×9 色列表；保存失败返回 nil"
  "(at-color:set-color-library '((1 2 3 4 5 6 7 8 9) (30 40 50 60 70 80 90 100 110) (190 15 1 2 3 4 5 6 7)))"
  (setq norm (at-color:normalize-color-library lib))
  (if (and norm @:set-config)
      (progn
        (@:set-config '@at-color:color-library (at-color:color-library->str norm))
        norm)
      nil))

;; R2: DCL 对话框数据表与生成器（不再写临时 dcl 后逐行解析）
(defun at-color:dcl-obj-colors (group / lib g colors base i res)
  "内部：快速改色对话框对象色按钮数据表（键字符串 . ACI 颜色号），group 为 0~2 色库组。
   组 0 键 1~9，组 1 键 21~29，组 2 键 31~39（保持旧键位契约）。"
  "((key . color) ...)"
  "(at-color:dcl-obj-colors 0)"
  (setq lib (at-color:get-color-library)
        g (if (and (numberp group) (>= group 0) (< group 3)) (fix group) 0)
        base (cond ((= g 1) 20) ((= g 2) 30) (t 0))
        colors (nth g lib)
        i 0 res nil)
  (foreach c colors
    (setq res (append res (list (cons (itoa (+ base (1+ i))) c)))
          i (1+ i)))
  res)

(defun at-color:dcl-layer-colors (group / lib g colors base i res)
  "内部：快速改色对话框图层色按钮数据表（键字符串 . ACI 颜色号），group 为 0~2 色库组。
   组 0 键 51~59，组 1 键 61~69，组 2 键 71~79（保持旧键位契约）。"
  "((key . color) ...)"
  "(at-color:dcl-layer-colors 0)"
  (setq lib (at-color:get-color-library)
        g (if (and (numberp group) (>= group 0) (< group 3)) (fix group) 0)
        base (cond ((= g 1) 60) ((= g 2) 70) (t 50))
        colors (nth g lib)
        i 0 res nil)
  (foreach c colors
    (setq res (append res (list (cons (itoa (+ base (1+ i))) c)))
          i (1+ i)))
  res)

(defun at-color:dcl-library-row (label buttons / row tile)
  "内部：生成一行色库按钮（左侧组标签文本 + 9 个色块 image_button）。"
  "DCL :row 行字符串"
  "(at-color:dcl-library-row \"色库1\" (at-color:dcl-obj-colors 0))"
  (setq row (strcat "      :text{label=\"" label "\";width=3;}"))
  (foreach b buttons
    (setq tile (strcat "      :image_button{key=\"" (car b)
                       "\";color=" (itoa (cdr b))
                       ";width=2.4;height=1.2;horizontal_margin=none;}"))
    (setq row (strcat row tile)))
  (strcat "     :row{" row "}"))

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

(defun at-color:dcl-lines (/ lines x g)
  "内部：由数据表程序化生成快速改色对话框 DCL 全部行（含 3 组×9 色自定义色库）。"
  "DCL 行字符串列表（首行为自定义 buttonGL 控件定义）"
  "(at-color:dcl-lines)"
  (setq lines
        (list
          "buttonGL:button{horizontal_margin=none;vertical_margin=none;} //自定义按钮"
          "  ksgs : dialog{"
          "  label=\"快速改色\";"
          "     :column{"
          "      :boxed_column{label=\"改对象颜色(色库1-3组)\";"))
  (setq g 0)
  (while (< g 3)
    (setq lines (append lines
                        (list
                          (at-color:dcl-library-row
                            (strcat "色库" (itoa (1+ g)))
                            (at-color:dcl-obj-colors g)))))
    (setq g (1+ g)))
  (setq lines (append lines
                      (list
                        (at-color:dcl-button-row
                          '(("11" "随层") ("12" "随块") ("10" "其它")) "5")
                        "    }"
                        "     :column{"
                        "      :boxed_column{label=\"改图层颜色(色库1-3组)\";")))
  (setq g 0)
  (while (< g 3)
    (setq lines (append lines
                        (list
                          (at-color:dcl-library-row
                            (strcat "色库" (itoa (1+ g)))
                            (at-color:dcl-layer-colors g)))))
    (setq g (1+ g)))
  (setq lines (append lines
                      (list
                        (at-color:dcl-button-row '(("60" "其它")) "4")
                        "    }"
                        "     cancel_button;"
                        "    }"
                        "  }"
                        "}")))
  lines)

(defun at-color:change-color (/ fname fn x dclid re g obj-pick lay-pick pick obj-keys layer-keys)
  (setvar "cmdecho" 0)
  (vl-load-com)
  (setq obj-keys nil layer-keys nil g 0)
  (while (< g 3)
    (foreach x (at-color:dcl-obj-colors g)
      (setq obj-keys (append obj-keys (list (car x)))))
    (foreach x (at-color:dcl-layer-colors g)
      (setq layer-keys (append layer-keys (list (car x)))))
    (setq g (1+ g)))
  (setq obj-keys (append obj-keys '("10" "11" "12"))
        layer-keys (append layer-keys '("60")))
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
                  (foreach x obj-keys
                    (action_tile x (strcat "(done_dialog " x ")")))
                  (foreach x layer-keys
                    (action_tile x (strcat "(done_dialog " x ")")))
                  (action_tile "cancel" "(done_dialog 0)")
                  (setq re (start_dialog))
                  (unload_dialog dclid)
                  (vl-file-delete fname)
                  (cond
                    ((= re 10) (GL:gsqt))
                    ((= re 11) (GL:gssc))
                    ((= re 12) (GL:gbyblock))
                    ((= re 60) (GL:gcsqt))
                    ((or (null re) (= re 0)) nil)
                    (t
                     (setq obj-pick nil lay-pick nil g 0)
                     (while (and (< g 3) (or (null obj-pick) (null lay-pick)))
                       (if (and (null obj-pick)
                                (setq pick (assoc (itoa re) (at-color:dcl-obj-colors g))))
                           (setq obj-pick (cdr pick)))
                       (if (and (null lay-pick)
                                (setq pick (assoc (itoa re) (at-color:dcl-layer-colors g))))
                           (setq lay-pick (cdr pick)))
                       (setq g (1+ g)))
                     (cond
                       (obj-pick (GL:gdxys obj-pick))
                       (lay-pick (GL:gtcys lay-pick)))))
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
