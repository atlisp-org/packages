;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-dim/dim-layer-auto.lsp — 标注命令自动切换标注图层
;; 可开关的命令反应器：执行原生标注命令时临时切到标注层，结束后恢复原当前层。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@dim:auto-layer "" "自动标注目标层，非空时优先使用，不存在自动创建")
(@:define-config '@dim:auto-layer-suffix "-DIM" "未设显式目标层时从当前层派生：当前层+后缀")
(@:define-config '@dim:auto-layer-enabled nil "标注命令自动切换图层开关（默认关闭）")

(@:add-menu "标注" "标注换层开关" "(c:dim-auto-layer-toggle)")

(setq *at-dim:auto-reactor* nil
      *at-dim:auto-switched* nil
      *at-dim:auto-orig-layer* nil
      *at-dim:auto-cmd-names*
      '("DIMLINEAR" "DIMALIGNED" "DIMANGULAR" "DIMARC" "DIMRADIUS"
        "DIMDIAMETER" "DIMORDINATE" "DIMCENTER" "DIM" "QDIM"))

(defun at-dim:--norm-cmd (cmd / s)
  "规范化命令名：去 _./- 前缀并大写。"
  "字符串"
  "(at-dim:--norm-cmd \"_.DIMLINEAR\") => \"DIMLINEAR\""
  (setq s (if (eq 'str (type cmd)) cmd ""))
  (while (and (> (strlen s) 0)
              (member (substr s 1 1) '("_" "." "-")))
    (setq s (substr s 2)))
  (strcase s))

(defun at-dim:--auto-enabled-p (/ v)
  "当前是否启用自动换层（@:set-config 不能存 nil，关闭时写空串）。"
  "T 或 nil"
  "(at-dim:--auto-enabled-p)"
  (if *at-dim:auto-reactor*
      T
      (progn
        (setq v (@:get-config '@dim:auto-layer-enabled))
        (if (and v (not (equal v "")) (not (equal v 0))) T nil))))

(defun at-dim:--dim-cmd-p (cmd)
  "判断命令是否属于自动换层范围。"
  "T 或 nil"
  "(at-dim:--dim-cmd-p \"DIMLINEAR\") => T"
  (if (member (at-dim:--norm-cmd cmd) *at-dim:auto-cmd-names*) T nil))

(defun at-dim:--ensure-layer (name / r)
  "确保图层存在：不存在时创建；成功返回 T，失败返回 nil。"
  "T 或 nil"
  "(at-dim:--ensure-layer \"WALL-DIM\")"
  (if (or (null name) (= name ""))
      nil
      (progn
        (if (null (tblobjname "layer" name))
            (progn
              (if (null layer:make) (require 'layer:*))
              (setq r (vl-catch-all-apply 'layer:make
                                          (list name 7 "Continuous" 0)))
              (if (null (tblobjname "layer" name))
                  (vl-catch-all-apply
                   'entmakex
                   (list (list '(0 . "LAYER")
                               '(100 . "AcDbSymbolTableRecord")
                               '(100 . "AcDbLayerTableRecord")
                               (cons 2 name)
                               '(70 . 0)
                               '(62 . 7)
                               '(6 . "Continuous")))))))
        (if (tblobjname "layer" name) T nil))))

(defun at-dim:--target-layer (cur / explicit suffix n)
  "按配置计算目标标注层名；当前层已带后缀则不重复追加。"
  "字符串"
  "(at-dim:--target-layer \"WALL\") => \"WALL-DIM\""
  (setq explicit (@:get-config '@dim:auto-layer))
  (setq suffix (@:get-config '@dim:auto-layer-suffix))
  (if (null suffix) (setq suffix "-DIM"))
  (cond
    ((and (stringp explicit) (/= explicit "")) explicit)
    ((or (null suffix) (not (stringp suffix)) (= suffix "")) cur)
    (t
     (setq n (strlen suffix))
     (if (and (>= (strlen cur) n)
              (= (strcase suffix)
                 (strcase (substr cur (1+ (- (strlen cur) n))))))
         cur
         (strcat cur suffix)))))

(defun at-dim:auto-cmd-start (reactor args / cmd cur target)
  "命令开始回调：在范围内的标注命令开始时临时切换 CLAYER。"
  "nil"
  "(at-dim:auto-cmd-start nil '(\"DIMLINEAR\"))"
  (setq cmd (if (and (listp args) args) (car args) nil))
  (if (and (at-dim:--auto-enabled-p)
           (not *at-dim:auto-switched*)
           (at-dim:--dim-cmd-p cmd))
      (progn
        (setq cur (getvar "CLAYER"))
        (setq target (at-dim:--target-layer cur))
        (if (and (stringp target)
                 (/= target "")
                 (/= (strcase target) (strcase cur)))
            (if (at-dim:--ensure-layer target)
                (progn
                  (setq *at-dim:auto-orig-layer* cur)
                  (if (vl-catch-all-error-p
                       (vl-catch-all-apply 'setvar (list "CLAYER" target)))
                      (progn
                        (setq *at-dim:auto-orig-layer* nil)
                        (princ "\nat-dim: 切换当前图层失败，保持原层。"))
                      (setq *at-dim:auto-switched* T)))
                (princ (strcat "\nat-dim: 无法创建标注层 " target "，保持原层。"))))))
  (princ))

(defun at-dim:auto-cmd-end (reactor args)
  "命令结束/取消/失败回调：恢复命令开始前保存的 CLAYER。"
  "nil"
  "(at-dim:auto-cmd-end nil '(\"DIMLINEAR\"))"
  (if *at-dim:auto-switched*
      (progn
        (if *at-dim:auto-orig-layer*
            (vl-catch-all-apply 'setvar
                                (list "CLAYER" *at-dim:auto-orig-layer*)))
        (setq *at-dim:auto-switched* nil
              *at-dim:auto-orig-layer* nil)))
  (princ))

(defun @dim:auto-layer-enable (/ r)
  "启用标注命令自动换层；重复调用不重复挂反应器。"
  "T 或 nil"
  "(@dim:auto-layer-enable)"
  (if *at-dim:auto-reactor*
      (progn (@:set-config '@dim:auto-layer-enabled T) T)
      (progn
        (setq r (vl-catch-all-apply
                 'vlr-command-reactor
                 (list nil
                       '((:vlr-commandWillStart . at-dim:auto-cmd-start)
                         (:vlr-commandEnded . at-dim:auto-cmd-end)
                         (:vlr-commandCancelled . at-dim:auto-cmd-end)
                         (:vlr-commandFailed . at-dim:auto-cmd-end)))))
        (if (vl-catch-all-error-p r)
            (progn
              (setq *at-dim:auto-reactor* nil)
              (princ (strcat "\nat-dim: 无法启用标注换层反应器: "
                             (vl-catch-all-error-message r)))
              nil)
            (progn
              (setq *at-dim:auto-reactor* r)
              (@:set-config '@dim:auto-layer-enabled T)
              T)))))

(defun @dim:auto-layer-disable ()
  "关闭标注命令自动换层；若正处于切换状态则恢复原层。"
  "T"
  "(@dim:auto-layer-disable)"
  (if *at-dim:auto-reactor*
      (progn
        (vl-catch-all-apply 'vlr-remove (list *at-dim:auto-reactor*))
        (setq *at-dim:auto-reactor* nil)))
  (if *at-dim:auto-switched*
      (progn
        (if *at-dim:auto-orig-layer*
            (vl-catch-all-apply 'setvar
                                (list "CLAYER" *at-dim:auto-orig-layer*)))
        (setq *at-dim:auto-switched* nil
              *at-dim:auto-orig-layer* nil)))
  (@:set-config '@dim:auto-layer-enabled "")
  T)

(defun @dim:auto-layer-toggle ()
  "切换标注命令自动换层开关。"
  "T（启用）或 nil（关闭）"
  "(@dim:auto-layer-toggle)"
  (if (at-dim:--auto-enabled-p)
      (progn (@dim:auto-layer-disable) nil)
      (@dim:auto-layer-enable)))

(defun c:dim-auto-layer-on ()
  "命令：开启标注命令自动换层。"
  "无返回值（交互命令）"
  "(c:dim-auto-layer-on)"
  (if (@dim:auto-layer-enable)
      (princ "\n标注自动换层已开启。")
      (princ "\n标注自动换层开启失败。"))
  (princ))

(defun c:dim-auto-layer-off ()
  "命令：关闭标注命令自动换层。"
  "无返回值（交互命令）"
  "(c:dim-auto-layer-off)"
  (@dim:auto-layer-disable)
  (princ "\n标注自动换层已关闭。")
  (princ))

(defun c:dim-auto-layer-toggle ()
  "命令：切换标注命令自动换层开关。"
  "无返回值（交互命令）"
  "(c:dim-auto-layer-toggle)"
  (if (@dim:auto-layer-toggle)
      (princ "\n标注自动换层已开启。")
      (princ "\n标注自动换层已关闭。"))
  (princ))


;;; at-dim: 前缀别名（双前缀并存）
(defun at-dim:auto-layer-enable ()
  "开启标注命令自动换层（@dim:auto-layer-enable 别名）。"
  (@dim:auto-layer-enable))

(defun at-dim:auto-layer-disable ()
  "关闭标注命令自动换层（@dim:auto-layer-disable 别名）。"
  (@dim:auto-layer-disable))

(defun at-dim:auto-layer-toggle ()
  "切换标注命令自动换层开关（@dim:auto-layer-toggle 别名）。"
  (@dim:auto-layer-toggle))

(princ)
