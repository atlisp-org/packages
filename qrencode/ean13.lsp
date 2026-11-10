;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; qrencode EAN-13 条码（纯 LISP，不依赖外部 exe）
;; 编码规则：GB 12904 / EAN-13；起始 101 + 左 6 位 + 01010 + 右 6 位 + 101。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null entity:block) (require 'entity:*))
(if (null block:insert) (require 'block:*))

(@::define-config 'qrencode:ean13-module 1.0 "EAN-13 条码模块尺寸。")

(setq *qrencode:ean13-l*
      '("0001101" "0011001" "0010011" "0111101" "0100011"
        "0110001" "0101111" "0111011" "0110111" "0001011"))
(setq *qrencode:ean13-g*
      '("0100111" "0110011" "0011011" "0100001" "0011101"
        "0111001" "0000101" "0010001" "0001001" "0010111"))
(setq *qrencode:ean13-r*
      '("1110010" "1100110" "1101100" "1000010" "1011100"
        "1001110" "1010000" "1000100" "1001000" "1110100"))
(setq *qrencode:ean13-parity*
      '("LLLLLL" "LLGLGG" "LLGGLG" "LLGGGL" "LGLLGG"
        "LGGLLG" "LGGGLL" "LGLGLG" "LGLGGL" "LGGLGL"))

(defun qrencode:ean13-encode (digits / s i c ok sum chk)
  "EAN-13 编码：接受 12 位（自动补校验位）或 13 位（校验位必须正确）。
  digits: 数字字符串。
  返回 13 位字符串；长度/字符/校验位错误返回 nil 并 princ 原因。"
  "string 或 nil"
  "示例: (qrencode:ean13-encode \"400638133393\") => \"4006381333931\""
  (if (or (null digits) (not (= 'STR (type digits))))
      (progn (princ "\nqrencode: EAN-13 内容必须是字符串") nil)
      (progn
        (setq s digits)
        (if (not (member (strlen s) '(12 13)))
            (progn (princ "\nqrencode: EAN-13 需要 12 或 13 位数字") nil)
            (progn
              (setq ok t i 1)
              (while (and ok (<= i (strlen s)))
                (if (null (vl-string-search (substr s i 1) "0123456789"))
                    (setq ok nil))
                (setq i (1+ i)))
              (if (not ok)
                  (progn (princ "\nqrencode: EAN-13 只能包含数字") nil)
                  (progn
                    (setq sum 0 i 1)
                    (while (<= i 12)
                      (setq sum (+ sum (* (atoi (substr s i 1))
                                          (if (= 0 (rem i 2)) 3 1))))
                      (setq i (1+ i)))
                    (setq chk (rem (- 10 (rem sum 10)) 10))
                    (if (= 13 (strlen s))
                        (if (= chk (atoi (substr s 13 1)))
                            s
                            (progn
                              (princ "\nqrencode: EAN-13 校验位错误")
                              nil))
                        (strcat s (itoa chk))))))))))

(defun qrencode:ean13-bits (code / s first parity left right i d ch)
  "生成 EAN-13 的 95 位 0/1 串。
  code: 12/13 位数字。
  返回 95 位字符串；编码失败返回 nil。"
  "string 或 nil"
  "示例: (qrencode:ean13-bits \"4006381333931\")"
  (setq s (qrencode:ean13-encode code))
  (if (null s)
      nil
      (progn
        (setq first (atoi (substr s 1 1)))
        (setq parity (nth first *qrencode:ean13-parity*))
        (setq left "" right "" i 0)
        (while (< i 6)
          (setq d (atoi (substr s (+ i 2) 1)))
          (setq ch (substr parity (1+ i) 1))
          (setq left (strcat left
                             (if (= ch "G")
                                 (nth d *qrencode:ean13-g*)
                                 (nth d *qrencode:ean13-l*))))
          (setq d (atoi (substr s (+ i 8) 1)))
          (setq right (strcat right (nth d *qrencode:ean13-r*)))
          (setq i (1+ i)))
        (strcat "101" left "01010" right "101"))))

(defun qrencode:ean13-rect (x y w h / pts)
  "绘制一个闭合矩形（条码模块）。
  x/y: 左下角；w/h: 宽高。返回 ename。"
  "ename"
  "示例: (qrencode:ean13-rect 0 0 1 60)"
  (setq pts (list (list x y)
                  (list (+ x w) y)
                  (list (+ x w) (+ y h))
                  (list x (+ y h))))
  (entmakex
   (append
    (list '(0 . "LWPOLYLINE")
          '(100 . "AcDbEntity")
          '(100 . "AcDbPolyline")
          (cons 90 4)
          '(70 . 1)
          '(38 . 0.0))
    (mapcar (function (lambda (p) (cons 10 p))) pts))))

(defun qrencode:ean13-render (code pt module-h text-p / bits bar-h x y ents i txt blkname)
  "把 EAN-13 条码绘制到 pt（左下角），返回块参照 ename。
  code: 13 位编码；pt: 左下角；module-h: 模块尺寸；text-p: 非 nil 时显示数字。
  返回块参照 ename；失败 nil。"
  "ename 或 nil"
  "示例: (qrencode:ean13-render \"4006381333931\" '(0 0) 2.0 t)"
  (setq bits (qrencode:ean13-bits code))
  (if (null bits)
      nil
      (progn
        (setq bar-h (* module-h 60.0))
        (setq x (+ (car pt) (* module-h 9.0))
              y (cadr pt))
        (setq ents nil i 1)
        (while (<= i (strlen bits))
          (if (= "1" (substr bits i 1))
              (setq ents (cons (qrencode:ean13-rect x y module-h bar-h) ents)))
          (setq x (+ x module-h) i (1+ i)))
        (if text-p
            (progn
              (setq txt (entmakex
                         (list '(0 . "TEXT")
                               (cons 10 (list (+ (car pt) (* module-h 9.0))
                                              (- (cadr pt) (* module-h 10.0))
                                              0.0))
                               (cons 1 code)
                               (cons 40 (* bar-h 0.2))
                               (cons 7 (getvar "textstyle")))))
              (if txt (setq ents (cons txt ents)))))
        (setq ents (vl-remove nil ents))
        (setq blkname (strcat "EAN13-" (@::timestamp)))
        (if (entity:block ents blkname pt)
            (block:insert blkname "" pt 0 1)
            nil))))

(defun qrencode:ai-ean13 (digits pt module-h text-p / code mh tp)
  "AI 入口：绘制 EAN-13 条码，无交互、不取点、不弹框。
  digits: 12/13 位数字；pt: 左下角；module-h: 模块尺寸（nil=1.0）；
  text-p: nil=显示数字（默认），0=不显示，其他非 nil=显示。
  返回块参照 ename；失败 nil。"
  "ename 或 nil"
  "示例: (qrencode:ai-ean13 \"4006381333931\" '(0 0) 2.0 t)"
  (setq code (qrencode:ean13-encode digits))
  (if (or (null code) (null pt))
      (progn (princ "\nqrencode:ai-ean13 参数无效") nil)
      (progn
        (setq mh (if (and module-h (numberp module-h) (> module-h 0))
                     (float module-h)
                     (@::get-config 'qrencode:ean13-module)))
        (if (or (null mh) (not (numberp mh)) (<= mh 0)) (setq mh 1.0))
        (setq tp (cond ((null text-p) t)
                       ((equal text-p 0) nil)
                       (t text-p)))
        (qrencode:ean13-render code pt mh tp))))

(defun qrencode:ean13 (/ digits pt mh tp)
  "交互：输入 12/13 位数字和左下角，生成 EAN-13 条码。
  返回 nil。"
  "nil"
  (setq digits (getstring "\nEAN-13 数字(12/13 位): "))
  (if (or (null digits) (= "" digits))
      (princ "\n取消。")
      (progn
        (setq pt (getpoint "\n条码左下角: "))
        (if pt
            (progn
              (setq mh (getreal "\n模块尺寸 <1.0>: "))
              (if (null mh) (setq mh 1.0))
              (setq tp (getkword "\n显示数字? [是(Y)/否(N)] <Y>: "))
              (command "_.UNDO" "Begin")
              (if (qrencode:ai-ean13 digits pt mh (if (= tp "N") 0 t))
                  (princ "\n已生成 EAN-13 条码。")
                  (princ "\n生成失败。"))
              (command "_.UNDO" "End"))
            (princ "\n取消。"))))
  (princ))
