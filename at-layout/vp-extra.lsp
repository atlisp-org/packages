;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/vp-extra.lsp — 视口图层状态反转
;; 复现贱人工具箱 6.6 的「视口内反冻」：把视口保存的图层状态整体取反。
;; 依赖 vport.lsp 的 ai-vplayer / ai-vplayer-query 与图层状态应用函数。
;; AI 入口 @layout:ai-vplayer-invert，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null layer:list) (require 'layer:*))

;; ============ 公共辅助 ============

(defun @layout:layer-state-of (name / rec on fr)
  "读图层表中一张图层的状态，返回 on/off/freeze/thaw（冻结优先）。"
  "字符串或 nil"
  "(@layout:layer-state-of \"0\")"
  (setq rec (entget (tblobjname "LAYER" name)))
  (if (null rec)
      nil
      (progn
        (setq on (not (minusp (cdr (assoc 62 rec))))
              fr (= 1 (boole 1 1 (cdr (assoc 70 rec)))))
        (cond
          (fr "freeze")
          (on "on")
          (t "off")))))

(defun @layout:layer-state-pairs (/ res name st)
  "把当前图层表状态收集为 (图层名 . 状态) 对列表。"
  "对列表"
  "(@layout:layer-state-pairs)"
  (setq res nil)
  (foreach name (layer:list)
    (setq st (@layout:layer-state-of name))
    (if st (setq res (cons (cons name st) res))))
  (reverse res))

(defun @layout:state-flip (state what / s)
  "翻转单个图层状态；what 为 on/freeze/nil(全部)。"
  "字符串"
  "(@layout:state-flip \"on\" nil) => \"off\""
  (setq s (strcase (if (eq 'str (type state)) state "")))
  (cond
    ((and (or (null what) (= (strcase what) "ON") (= (strcase what) "ALL"))
          (= s "ON")) "off")
    ((and (or (null what) (= (strcase what) "ON") (= (strcase what) "ALL"))
          (= s "OFF")) "on")
    ((and (or (null what) (= (strcase what) "FREEZE") (= (strcase what) "ALL"))
          (= s "FREEZE")) "thaw")
    ((and (or (null what) (= (strcase what) "FREEZE") (= (strcase what) "ALL"))
          (= s "THAW")) "freeze")
    (t state)))

;; ============ 视口图层状态反转 ============

(defun @layout:ai-vplayer-invert (vport what / cur pairs p)
  "反转视口的图层状态并保存+应用（AI 入口，无交互）。
   vport: 视口 ename；what: on(只反开关)/freeze(只反冻结)/nil(全部)。
   视口没有保存过状态时，以当前图层表状态为基准取反。
   返回已应用的 (图层名 . 状态) 对列表，失败返回 nil。"
  "对列表或 nil"
  "(@layout:ai-vplayer-invert (car (@layout:vports)) nil)"
  (if (not (@layout:vp-p vport))
      (progn (princ "@layout:ai-vplayer-invert: 参数不是视口") nil)
      (progn
        (setq cur (@layout:ai-vplayer-query vport))
        (if (null cur) (setq cur (@layout:layer-state-pairs)))
        (if (null cur)
            (progn (princ "@layout:ai-vplayer-invert: 读不到图层状态") nil)
            (progn
              (setq pairs nil)
              (foreach p cur
                (setq pairs (cons (cons (car p)
                                        (@layout:state-flip (cdr p) what))
                                  pairs)))
              (@layout:ai-vplayer vport (reverse pairs)))))))

(defun @layout:vplayer-invert (/ ss opt i n e dlg op)
  "视口内反冻（交互）：选择视口，把图层开关或冻结状态整体取反。
   返回 nil。"
  "nil"
  "(@layout:vplayer-invert)"
  (setq ss (ssget (list (cons 0 "VIEWPORT"))))
  (if ss
      (progn
        (setq dlg (@layout:dcl-form
                   "视口内反冻"
                   '(("popup" "what" "反转范围"
                      ("全部" "开关(on/off)" "冻结(freeze/thaw)") 0))))
        (if (not (eq dlg 'cancel))
            (progn
              (if dlg
                  (setq op (@layout:dcl-str dlg "what" "全部")
                        opt (cond
                              ((= op "开关(on/off)") "on")
                              ((= op "冻结(freeze/thaw)") "freeze")
                              (t nil)))
                  (progn
                    (initget "On Freeze All")
                    (setq opt (getkword
                               "\n反转 [开关(O)/冻结(F)/全部(A)] <全部>: "))
                    (if (or (null opt) (= opt "All")) (setq opt nil))))
              (command "_.UNDO" "Begin")
              (setq i 0
                    n (sslength ss))
              (while (< i n)
                (setq e (ssname ss i))
                (@layout:ai-vplayer-invert e opt)
                (setq i (1+ i)))
              (command "_.UNDO" "End"))))
      (princ "\n未选择视口，命令取消。"))
  (princ))

(princ)
