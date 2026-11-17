;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layer 图层合并 merge.lsp
;; 复现三领设计 SLdesign 的「删除及合并图层 slsstc」「按层删除 dellayer」：
;; 把若干图层的图元并入目标图层，并删除已空的源图层。
;; AI 入口：@layer:ai-merge / @layer:ai-erase-by-layer
;; 命令: C:SLSSTC / C:DELLAYER
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null string:to-list) (require 'string:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null layer:make) (require 'layer:*))

(@:add-menus
 '(("图层"
    ("合并/删除图层" "(@layer:merge-layers)")
    ("按层删除图元" "(@layer:erase-by-layer)"))))

(defun @layer:to-list (ents)
  "内部：把图层名统一成字符串列表。"
  "字符串列表"
  "(@layer:to-list \"A,B\")"
  (cond
    ((null ents) nil)
    ((eq 'str (type ents)) (string:to-list ents ","))
    ((listp ents) (mapcar 'vl-princ-to-string ents))))

(defun @layer:ai-merge (layers target / lay n ents e skip cur o)
  "AI 入口：把指定图层的图元合并到目标图层，并删除已空的源图层。
  layers: 源图层名列表（字符串或选择集外的列表；也可 \"A,B\" 字符串）；
  target: 目标图层名（不存在则创建）。
  说明: 跳过 0 层、Defpoints、当前层；只删除已无图元的图层。
  返回值: 移动的图元个数，参数无效返回 nil。
  示例: (@layer:ai-merge '(\"WALL-A\" \"WALL-B\") \"WALL\")"
  "Int 或 nil"
  "(@layer:ai-merge '(\"A\" \"B\") \"C\")"
  (cond
    ((or (null layers) (null target) (not (eq 'str (type target)))
         (= target ""))
     (princ "at-layer: 合并图层 - 需要源图层与目标图层名")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (if (null (tblsearch "layer" target)) (layer:make target 7 nil nil))
     (setq cur (getvar "CLAYER")
           n 0)
     (foreach lay (@layer:to-list layers)
       (setq skip (or (= (strcase lay) (strcase cur))
                      (= (strcase lay) "0")
                      (= (strcase lay) "DEFPOINTS")
                      (= (strcase lay) (strcase target))))
       (if (not skip)
           (progn
             (setq ents (ssget "_X" (list (cons 8 lay))))
             (if ents
                 (foreach e (pickset:to-list ents)
                   (if (= lay (entity:getdxf e 8))
                       (progn
                         (entity:putdxf e 8 target)
                         (setq n (1+ n))))))
             ;; 删除已空的源图层
             (if (and (null (ssget "_X" (list (cons 8 lay))))
                      (setq e (tblobjname "layer" lay)))
                 (progn
                   (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
                   (if (not (vl-catch-all-error-p o))
                       (vl-catch-all-apply 'vla-delete (list o))))))))
     (princ (strcat "\n合并完成，移动 " (itoa n) " 个图元到 " target))
     n)))

(defun @layer:ai-erase-by-layer (layers / lay n ents)
  "AI 入口：删除指定图层上的全部图元（不删除图层本身），返回删除个数。
  layers: 图层名列表或 \"A,B\" 字符串。
  示例: (@layer:ai-erase-by-layer '(\"TEMP\"))"
  "Int 或 nil"
  "(@layer:ai-erase-by-layer '(\"TEMP\"))"
  (cond
    ((null layers) (princ "at-layer: 按层删除 - 需要图层名") nil)
    (t
     (setq n 0)
     (foreach lay (@layer:to-list layers)
       (setq ents (ssget "_X" (list (cons 8 lay))))
       (if ents
           (progn
             (foreach e (pickset:to-list ents)
               (if (and (= lay (entity:getdxf e 8)) (entdel e))
                   (setq n (1+ n)))))))
     (princ (strcat "\n已删除 " (itoa n) " 个图元"))
     n)))

(defun @layer:merge-layers (/ src tgt)
  "交互入口：输入源图层（逗号分隔）与目标图层，合并图元并删除空层。"
  "Int 或 nil"
  "(@layer:merge-layers)"
  (setq src (getstring T "\n源图层(逗号分隔): "))
  (if (and (/= src "")
           (setq tgt (getstring T "\n目标图层: "))
           (/= tgt ""))
      (@layer:ai-merge (string:to-list src ",") tgt)))

(defun @layer:erase-by-layer (/ src)
  "交互入口：按图层删除图元（图层名逗号分隔）。"
  "Int 或 nil"
  "(@layer:erase-by-layer)"
  (setq src (getstring T "\n要清空的图层(逗号分隔): "))
  (if (/= src "")
      (@layer:ai-erase-by-layer (string:to-list src ","))))

(defun c:slsstc () "命令入口：合并/删除图层。" (@layer:merge-layers) (princ))
(defun c:dellayer () "命令入口：按层删除图元。" (@layer:erase-by-layer) (princ))

(princ)
