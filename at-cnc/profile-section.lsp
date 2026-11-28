;; profile-section.lsp — 型材截面参数化生成（复用 at-structure 型材库）
(vl-load-com)
(if (null at-structure:ai-steel-profile-draw) (require 'at-structure:*))

(defun at-cnc:ai-profile-section (name pt scale layer
                                  / ents props txt h e)
  "AI 入口：按型材型号/规格画截面轮廓 + 截面特性文字，返回图元表。
name: 型号或规格（HN400x200x8x13 / L100x10 / C20a ...）；
pt: 左下角插入点；scale: 缩放（nil=1）；layer: 图层（nil 用 STEEL）。
依赖 at-structure 包（未安装时返回 nil）。"
  "ename 表或 nil"
  "(at-cnc:ai-profile-section \"L100x10\" '(0 0) 1.0 nil)"
  (cond
    ((null at-structure:ai-steel-profile-draw)
     (princ "\nat-cnc: 未加载 at-structure 型材库，无法生成截面。")
     nil)
    ((or (null name) (= "" name) (null pt))
     (princ "\nat-cnc: 型号或插入点为空。")
     nil)
    (t
     (setq ents (at-structure:ai-steel-profile-draw name pt 0.0 layer))
     (if (null ents)
         (progn (princ "\nat-cnc: 型材型号无效。") nil)
         (progn
           (if (and (numberp scale) (/= scale 1.0))
               (foreach e ents
                 (vl-catch-all-apply
                   'vla-ScaleEntity
                   (list (vlax-ename->vla-object e)
                         (vlax-3d-point (list (car pt) (cadr pt) 0.0))
                         scale))))
           (setq props (at-structure:ai-steel-profile name))
           (setq h (* 3.5 (if (numberp scale) scale 1.0)))
           (setq txt (at-structure:ai-steel-profile-text
                       name
                       (list (car pt) (- (cadr pt) (* 8.0 h)) 0.0)
                       h layer))
           (if txt (append ents txt) ents))))))

(defun at-cnc:profile-section (/ name pt scale layer res)
  "交互入口：输入型材型号/插入点/缩放/图层，生成截面。"
  "ename 表或 nil"
  "(at-cnc:profile-section)"
  (@:prompt "型材截面：复用 at-structure 型材库（I/C/L/H/BOX/PIPE/ROUND）。")
  (setq name (getstring "\n型材型号或规格（如 L100x10）: "))
  (setq pt (getpoint "\n插入点（左下角）: "))
  (if (and name pt)
      (progn
        (setq scale (getreal "\n缩放 <1>: "))
        (setq layer (getstring "\n图层 <STEEL>: "))
        (if (= layer "") (setq layer nil))
        (setq res (at-cnc:ai-profile-section
                    name pt (if (numberp scale) scale 1.0) layer))
        (if res
            (princ (strcat "\n已生成 " (itoa (length res)) " 个图元。"))
            (princ "\n未生成截面。"))
        res)
      (progn (princ "\n型号或插入点缺失。") nil)))

(defun c:xsec ()
  "命令入口：型材截面参数化生成。"
  (at-cnc:profile-section)
  (princ))
