;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @lisp 电气设计工具包
;; 功能：回路编号、电缆标注、配电箱统计、负荷计算、设备插入等
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@elec:circut-prefix "WL" "回路编号前缀")
(@:define-config '@elec:circut-start 1 "回路起始编号")
(@:define-config '@elec:circut-offset 200.0 "回路编号文字偏移距离")
(@:define-config '@elec:circut-direction "above" "回路编号方向: above 上方 / below 下方 / along 沿线")
(@:define-config '@elec:circut-layer "ELEC-CIRCUIT" "回路编号文字图层，空=当前层")
(@:define-config '@elec:circut-group T "回路编号文字是否与回路线编组")
(@:define-config '@elec:cable-layer "ELEC-CABLE" "电缆标注图层")
(@:define-config '@elec:panel-blkname "配电箱" "配电箱图块名")
(@:define-config '@elec:demand-factor 0.7 "默认负荷需要系数 Kd（未匹配分组时）")
(@:define-config '@elec:calc-factor 1.0 "默认计算系数 Pj")
(@:define-config '@elec:power-factor 0.85 "默认功率因数 cosφ")
(@:define-config '@elec:load-voltage 380.0 "负荷计算电压 U(V)")
(@:define-config '@elec:kd-lighting 0.9 "照明需要系数 Kd")
(@:define-config '@elec:pj-lighting 1.0 "照明计算系数 Pj")
(@:define-config '@elec:cos-lighting 0.9 "照明功率因数 cosφ")
(@:define-config '@elec:kd-socket 0.8 "插座需要系数 Kd")
(@:define-config '@elec:pj-socket 1.0 "插座计算系数 Pj")
(@:define-config '@elec:cos-socket 0.85 "插座功率因数 cosφ")
(@:define-config '@elec:kd-power 0.7 "动力需要系数 Kd")
(@:define-config '@elec:pj-power 1.0 "动力计算系数 Pj")
(@:define-config '@elec:cos-power 0.8 "动力功率因数 cosφ")
(@:define-config '@elec:attr-watt-tag "功率" "设备属性模板：功率属性标签")
(@:define-config '@elec:attr-circuit-tag "回路号" "设备属性模板：回路号属性标签")

(@:add-menus
 '("@电气"
   ("电气设置" (@elec:setup))
   ("---")
   ("回路编号" (@elec:circut-numbering))
   ("电缆标注" (@elec:cable-label))
   ("负荷统计" (@elec:load-stat))
   ("设备统计" (@elec:equip-stat))
   ("回路表" (@elec:circuit-table))
   ("BOM 表" (@elec:bom-table))
   ("插入设备" (@elec:menu-insert-equip))
   ("---")
   ("电气说明" (@elec:draw-readme))
   ("电气样例" (@elec:draw-plan-example))
   ))

(defun @elec:setup ()
  "电气设置对话框"
  (setq @::tmp-search-str "@elec")
  (@::edit-config-dialog))

;;; ============================================================
;;; 回路编号
;;; ============================================================
(defun @elec:circut-numbering (/ prefix start ss dir off kw lay group-p)
  "对选中的回路线进行编号（可选方向/偏移，文字入指定图层并与线编组）"
  (@:help '("选择回路线，按顺序为每个回路编号。"
            "编号格式: 前缀-序号, 如 WL-01, WL-02"
            "偏移(@elec:circut-offset)、图层(@elec:circut-layer)、"
            "编组(@elec:circut-group)可在电气设置中配置；方向在此选择。"))
  (setq prefix (@:get-config '@elec:circut-prefix))
  (setq start (@:get-config '@elec:circut-start))
  (setq dir (@elec:circut-norm-dir (@:get-config '@elec:circut-direction)))
  (initget "A B L")
  (setq kw (getkword (strcat "\n编号方向 [上方(A)/下方(B)/沿线(L)] <"
                             (cond ((= dir "below") "下方")
                                   ((= dir "along") "沿线")
                                   (t "上方"))
                             ">: ")))
  (if kw (setq dir (@elec:circut-norm-dir kw)))
  (setq off (@:get-config '@elec:circut-offset))
  (if (or (null off) (not (numberp off))) (setq off 200.0))
  (setq off (getdist (strcat "\n文字偏移距离 <" (rtos off 2 1) ">: ")))
  (if (or (null off) (not (numberp off)))
      (progn
        (setq off (@:get-config '@elec:circut-offset))
        (if (or (null off) (not (numberp off))) (setq off 200.0))))
  (setq lay (@:get-config '@elec:circut-layer))
  (setq group-p (@:get-config '@elec:circut-group))
  (@:prompt "请选择需要编号的回路线:")
  (setq ss (ssget '((0 . "*line"))))
  (if ss
      (princ (strcat "\n已编号 "
                     (itoa (@elec:circut-numbering-core
                            ss prefix start off dir lay group-p))
                     " 个回路。"))
    (@:prompt "未选中任何线。"))
  (princ))

;;; ============================================================
;;; 电缆标注
;;; ============================================================
(defun @elec:cable-label (/ ent cable-type)
  "标注电缆型号和规格"
  (@:help '("选择一条线，标注其电缆型号。"
            "如: YJV-3x2.5+1x1.5, NH-BV-4x4"))
  (setq ent (car (entsel "请选择要标注的电缆线:")))
  (if (and ent
           (setq cable-type (getstring "\n请输入电缆型号 (如 YJV-3x2.5+1x1.5): ")))
      (if (@elec:ai-cable-label ent cable-type)
          (@:prompt (strcat "已标注: " cable-type))
        (@:prompt "标注失败，请检查图元或文字样式。"))
    (@:prompt "未选中有效图元或未输入型号。"))
  (princ))

;;; ============================================================
;;; 负荷统计
;;; ============================================================
(defun @elec:load-stat (/ ss res r)
  "统计选中设备块负荷，按设备类型分组计算并输出 Pjs/Qjs/Sjs/Ijs"
  (@:help '("选择设备块，按设备类型（照明/插座/动力）分组统计负荷。"
            "块属性中需包含“功率”属性。"
            "输出: Pjs 有功、Qjs 无功、Sjs 视在、Ijs 计算电流。"
            "Kd/Pj/cosφ/电压可在电气设置中配置。"))
  (@:prompt "请选择需要统计的设备块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq res (@elec:stat-load (pickset:to-list ss)))
        (princ (strcat "\n共 " (itoa (cdr (assoc "count" res))) " 个设备"))
        (princ (strcat "\n总安装功率 Pe: "
                       (rtos (cdr (assoc "total" res)) 2 1) " W"))
        (princ (strcat "\n计算负荷 Pjs: "
                       (rtos (cdr (assoc "Pjs" res)) 2 1) " W (等效 Kd="
                       (rtos (cdr (assoc "factor" res)) 2 2) ")"))
        (princ (strcat "\n无功计算负荷 Qjs: "
                       (rtos (cdr (assoc "Qjs" res)) 2 1) " var"))
        (princ (strcat "\n视在计算负荷 Sjs: "
                       (rtos (cdr (assoc "Sjs" res)) 2 1) " VA"))
        (princ (strcat "\n计算电流 Ijs: "
                       (rtos (cdr (assoc "Ijs" res)) 2 2) " A (U="
                       (rtos (cdr (assoc "U" res)) 2 0) "V, cosφ="
                       (rtos (cdr (assoc "cos" res)) 2 2) ")"))
        (foreach r (cdr (assoc "groups" res))
          (princ (strcat "\n  [" (cdr (assoc "group" r)) "] "
                         (itoa (cdr (assoc "count" r))) " 个, Pe="
                         (rtos (cdr (assoc "total" r)) 2 1) "W, Kd="
                         (rtos (cdr (assoc "Kd" r)) 2 2) ", Pj="
                         (rtos (cdr (assoc "Pj" r)) 2 2) ", cosφ="
                         (rtos (cdr (assoc "cos" r)) 2 2) " -> Pjs="
                         (rtos (cdr (assoc "Pjs" r)) 2 1) "W Qjs="
                         (rtos (cdr (assoc "Qjs" r)) 2 1) "var Sjs="
                         (rtos (cdr (assoc "Sjs" r)) 2 1) "VA Ijs="
                         (rtos (cdr (assoc "Ijs" r)) 2 2) "A"))))
    (@:prompt "未选中任何块。"))
  (princ))

;;; ============================================================
;;; 设备统计
;;; ============================================================
(defun @elec:equip-stat (/ ss stats i)
  "统计所选设备块的型号和数量"
  (@:help '("选择设备块，按型号分类统计数量。"))
  (@:prompt "请选择需要统计的设备块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq stats (@elec:stat-equip (pickset:to-list ss)))
        (princ "\n=== 设备统计 ===")
        (setq i 0)
        (foreach s stats
          (setq i (1+ i))
          (princ (strcat "\n" (itoa i) ". " (car s) " x " (itoa (cdr s)))))
        (princ (strcat "\n共 " (itoa (length stats)) " 种设备")))
    (@:prompt "未选中任何块。"))
  (princ))

;;; ============================================================
;;; 设备插入
;;; ============================================================
(defun @elec:equip-dir (/ dir)
  "返回 at-elec 包目录（带末尾路径分隔符）；优先 @::package-path，失败退回 @:*prefix*。
  示例: (@elec:equip-dir)"
  (setq dir (vl-catch-all-apply '@::package-path (list "at-elec")))
  (if (or (vl-catch-all-error-p dir) (null dir) (not (stringp dir)))
      (strcat @:*prefix* "packages/at-elec/")
    dir))

(defun @elec:equip-file (name / local)
  "返回设备图块 dwg 的本地完整路径（F3：优先随包内置，其次已下载到包目录的文件）。
  name 为设备类型名（如 \"开关\"）；缺失返回 nil。
  示例: (@elec:equip-file \"开关\")"
  (setq local (strcat (@elec:equip-dir) name ".dwg"))
  (cond
    ((findfile local) (findfile local))
    ((findfile (strcat "packages/at-elec/" name ".dwg"))
     (findfile (strcat "packages/at-elec/" name ".dwg")))
    (t nil)))

(defun @elec:down-dwg (downfile / fullfile ret tries)
  "下载设备 dwg 并确认落盘（I4：替代固定 sleep 3 的下载竞态等待）。
  downfile 为 packages/ 下的相对路径（如 \"at-elec/开关.dwg\"）。
  流程：调用 @:down-pkg-file 后检查返回值，再每 1 秒重试 findfile，最多 10 次。
  成功返回本地完整路径，失败返回 nil（princ 提示原因）。
示例: (@elec:down-dwg \"at-elec/开关.dwg\")"
  (setq fullfile (strcat "packages/" downfile))
  (if (findfile fullfile)
      fullfile
      (progn
        (@:load-module 'pkgman)
        (setq ret (@:down-pkg-file (@:uri) downfile "stable"))
        (if (findfile fullfile)
            fullfile
            (progn
              (setq tries 0)
              (while (and (null (findfile fullfile)) (< tries 10))
                (sleep 1)
                (setq tries (1+ tries)))
              (if (findfile fullfile)
                  fullfile
                (progn
                  (princ (strcat "\n设备文件下载失败: " downfile
                                 (if (null ret)
                                     "（服务器返回 nil，请检查网络）"
                                     "（已发起下载但文件未出现，请检查目录/网络）")))
                  nil)))))))

(defun @elec:insert-equip-dyndraw (choice path / base fn res ent)
  "动态插入设备图块（I2）：兼容按“绘制函数”与按实体两种 ui:dyndraw 契约。
  当前内核 ui:dyndraw 接收已插入的图元（ename/列表）与基点，随光标移动；
  若将来/另一内核接受绘制函数 (lambda (pt) ...)，则按光标点延迟插入。
  成功返回插入的块 ename（或 dyndraw 返回值），失败返回 nil。
  choice: 图块名（不含扩展名）；path: 图块文件所在目录。
  示例: (@elec:insert-equip-dyndraw \"开关\" (@::package-path \"at-elec\"))"
  (setq base '(0 0 0))
  ;; 1) 绘制函数契约：直接传 lambda(pt) 延迟到光标处插入。
  (setq fn (lambda (pt) (block:insert choice path pt 0 1)))
  (setq res (vl-catch-all-apply 'ui:dyndraw (list fn base)))
  (if (and res (not (vl-catch-all-error-p res)))
      res
    ;; 2) 实体契约（当前实现）：先在基点插入，再由 dyndraw 随光标移动；
    ;;    右键取消时 dyndraw 会删除临时块。
    (progn
      (setq ent (block:insert choice path base 0 1))
      (if ent
          (progn
            (setq res (vl-catch-all-apply 'ui:dyndraw (list ent base)))
            (if (vl-catch-all-error-p res) nil res))
        nil))))

(defun @elec:menu-insert-equip (/ equip-list choice downfile fullfile
                                 wt cg form res specs ent)
  (@:help '("插入电气设备图块，并按属性模板填写功率/回路号。"
            "插入后设备块自动带“功率”“回路号”属性，供负荷统计与回路表使用。"))
  (@:prompt "请选择要插入的设备类型:")
  (setq equip-list
        '("开关" "插座" "灯具" "配电箱" "断路器" "电表"))
  (setq choice (ui:select "设备类型" equip-list))
  (if choice
      (progn
        (setq downfile (strcat "at-elec/" choice ".dwg"))
        ;; F3：6 类设备图块随包内置在 at-elec 目录，优先本地；
        ;; 仅当本地确实缺失时才回退服务器下载（下载后仍落 packages/at-elec/）。
        (setq fullfile (@elec:equip-file choice))
        (if (null fullfile)
            (progn
              (@:alert (strcat "正在下载所需的dwg文件, 请稍候。"))
              (setq fullfile (@elec:down-dwg downfile))))
        (if fullfile
            (progn
              ;; F6：ui:input 填写属性模板（功率/回路号），插入后写入块属性。
              (setq wt (@elec:attr-tag "watt")
                    cg (@elec:attr-tag "circuit")
                    form (list
                          (list wt
                                (@elec:attr-str (@elec:equip-default-watt choice))
                                "功率(W)")
                          (list cg "" "回路号(如 WL-01)")))
              (setq res (ui:input "设备属性模板" form))
              (if res
                  (progn
                    (setq specs (list
                                 (cons wt (@elec:attr-str (cdr (assoc wt res))))
                                 (cons cg (@elec:attr-str (cdr (assoc cg res))))))
                    (setq ent (@elec:insert-equip-dyndraw
                               choice (@elec:equip-dir)))
                    (if (and (listp ent) (not (p:enamep ent)))
                        (setq ent (car ent)))
                    (if ent
                        (@elec:equip-apply-attrs ent specs)
                      nil))
                (@:prompt "已取消设备属性输入。")))
          (@:alert (strcat "未找到设备文件: " choice ".dwg"))))
    (@:prompt "未选择设备。"))
  (princ))

;;; ============================================================
;;; 说明/样例插入
;;; ============================================================
(defun @elec:draw-readme (/ readme-elec res)
  (@:help '("插入电气设计说明。"))
  (if (findfile (strcat @:*prefix* "packages/at-elec/readme-elec.dwg"))
      (progn
        (setq readme-elec
              (block:insert
               "readme-elec"
               (strcat @:*prefix* "packages/at-elec/")
               (getpoint "请点击插入位置:")
               0 1))
        ;; I3：vla-explode 成功后块参照已被删除，不能再对原 ename 取 DXF 或删除；
        ;; 仅在块有效时炸开，失败保留块参照并提示。
        (if (and readme-elec (entget readme-elec))
            (progn
              (setq res (vl-catch-all-apply
                         'vla-explode
                         (list (vlax-ename->vla-object readme-elec))))
              (if (vl-catch-all-error-p res)
                  (@:prompt (strcat "电气说明炸开失败: "
                                    (vl-catch-all-error-message res)))
                ;; 兼容个别 CAD 的 explode 未自动删除原块参照的情况。
                (if (entget readme-elec)
                    (vl-catch-all-apply
                     'vla-delete
                     (list (vlax-ename->vla-object readme-elec))))))
          (@:prompt "未插入电气说明块。")))
    (@:prompt "未找到说明文件 readme-elec.dwg")))

(defun @elec:draw-plan-example (/ example-plan-elec)
  (@:help '("插入电气平面图样例。"))
  (if (findfile (strcat @:*prefix* "packages/at-elec/example-elec.dwg"))
      (progn
        (setq example-plan-elec
              (block:insert
               "example-plan-elec"
               (strcat @:*prefix* "packages/at-elec/")
               (getpoint "请点击插入位置:")
               0 1)))
    (@:prompt "未找到样例文件 example-elec.dwg")))
