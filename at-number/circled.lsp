;;; 带圈数字：① ② ③ …… ㊿
;;; 支持连续插入、自动递增，适合图纸序号、索引标记、说明条目。
;;; 命令: C:CT ；AI 入口: (at-number:ai-circled pt n)
(@:define-config '@number:circled-height 3.5
                 "带圈数字字高，实际值为该值乘以@lisp绘图比例。")
(@:define-config '@number:circled-layer "number"
                 "带圈数字所在图层，为空时使用当前图层。")
(@:define-config '@number:circled-start 1
                 "带圈数字起始序号，取值范围 1~50。")
(@:add-menu "编号工具" "带圈数字" "(at-number:circled)")

(defun at-number:circled-chars ()
  "返回 1~50 的带圈数字字符表（下标 0 对应 ①）。"
  "字符串列表"
  "(at-number:circled-chars)"
  (list "①" "②" "③" "④" "⑤" "⑥" "⑦" "⑧" "⑨" "⑩"
        "⑪" "⑫" "⑬" "⑭" "⑮" "⑯" "⑰" "⑱" "⑲" "⑳"
        "㉑" "㉒" "㉓" "㉔" "㉕" "㉖" "㉗" "㉘" "㉙" "㉚"
        "㉛" "㉜" "㉝" "㉞" "㉟"
        "㊱" "㊲" "㊳" "㊴" "㊵" "㊶" "㊷" "㊸" "㊹" "㊺"
        "㊻" "㊼" "㊽" "㊾" "㊿"))

(defun at-number:circled-char (n)
  "把序号 n 转成带圈数字字符；超出 1~50 返回 nil。
   n: 整数序号。
   return: 字符串或 nil。
   示例: (at-number:circled-char 3) => \"③\""
  (if (and (numberp n) (>= n 1) (<= n 50))
      (nth (1- (fix n)) (at-number:circled-chars))
      nil))

(defun at-number:circled-height* (height)
  "内部：计算带圈数字实际字高（按绘图比例缩放）。"
  "实数"
  "(at-number:circled-height* 3.5)"
  (setq height
        (if (and (numberp height) (> height 0.0))
            height
            (@::get-config '@number:circled-height)))
  (@::scale (if (numberp height) height 3.5)))

(defun at-number:circled-layer* (layer)
  "内部：返回可用图层名，必要时创建图层；layer 为空时返回 nil。"
  "字符串或 nil"
  "(at-number:circled-layer* \"number\")"
  (if (and (stringp layer) (/= layer ""))
      (progn
        (if (null (tblsearch "layer" layer))
            (layer:make layer 7 nil nil))
        layer)
      nil))

(defun at-number:ai-circled (pt n height layer / ch lay ent)
  "AI 入口：在 pt 插入序号为 n 的带圈数字，返回文字图元；失败返回 nil。
   pt: 插入点（二维/三维点）。
   n: 序号 1~50。
   height: 字高（绘图单位，内部再乘绘图比例），nil 用配置值。
   layer: 图层名，nil/空串使用当前图层（不切换当前层）。
   示例: (at-number:ai-circled '(0 0) 1 3.5 \"number\")"
  "文字图元 ename 或 nil"
  "(at-number:ai-circled '(0 0) 1 3.5 \"number\")"
  (setq ch (at-number:circled-char n))
  (cond
    ((null ch)
     (princ "at-number: 带圈数字序号需在 1~50 之间")
     nil)
    ((or (null pt) (not (listp pt)))
     (princ "at-number: 缺少插入点")
     nil)
    (t
     (if (null entity:make-text) (require 'entity:*))
     (if (null layer:make) (require 'layer:*))
     (setq lay (at-number:circled-layer* layer))
     (setq ent (entity:make-text ch pt (at-number:circled-height* height)
                                0 1.0 0 "M"))
     (if (and ent lay) (entity:putdxf ent 8 lay))
     ent)))

(defun at-number:circled (/ p n h lay cnt)
  "交互入口：连续插入带圈数字，回车结束。
   起始序号取配置 @number:circled-start，每次插入后自动加 1。
   返回本次插入的个数。"
  "整数"
  "(at-number:circled)"
  (if (null entity:make-text) (require 'entity:*))
  (if (null layer:make) (require 'layer:*))
  (setq n (fix (or (@::get-config '@number:circled-start) 1)))
  (if (< n 1) (setq n 1))
  (setq h (@::get-config '@number:circled-height)
        lay (@::get-config '@number:circled-layer)
        cnt 0)
  (while (and (<= n 50)
              (setq p (getpoint
                       (strcat "\n插入第 " (itoa n)
                               " 个带圈数字 <回车结束>: "))))
    (if (at-number:ai-circled p n h lay)
        (setq cnt (1+ cnt)))
    (setq n (1+ n)))
  (if (> n 50)
      (princ "\n已到 50，带圈数字序列结束。"))
  (princ (strcat "\n共插入 " (itoa cnt) " 个带圈数字。"))
  cnt)

(defun c:ct ()
  "命令入口：连续插入带圈数字。"
  (at-number:circled)
  (princ))

(princ)
