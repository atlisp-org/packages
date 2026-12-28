;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; R2 排序纯函数：block:sort-by-order（lib 候选，跨包复用）
;; 规则与 @block:set-number 的 @block:sort-order + @block:sort-fuzz 一致：
;;   order: x/X/y/Y 不重复两轴组合（小写升序、大写降序，如 "xY"）
;;   fuzz:  数值或按排序键顺序的容差列表（如 10 或 '(10 20)）
;; 支持块参照 ename（取 DXF 10 插入点）与点列表 (x y [z])；稳定排序、不丢元素。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @block:sort-keys (order / s chars)
  "把排序规则字符串解析为 ((轴序号 是否降序) ...)，非法规则回退 \"xY\"。
  order: 排序规则字符串，如 \"xY\"。
  return: 键列表，每个键为 (0/1 T/nil)；0=x、1=y，T=降序。
  示例: (@block:sort-keys \"xY\") => ((0 nil) (1 T))"
  (setq s (if (= 'str (type order)) (vl-string-trim " \t" order) ""))
  (if (not (and (= 2 (strlen s))
                (member (strcase (substr s 1 1)) '("X" "Y"))
                (member (strcase (substr s 2 1)) '("X" "Y"))
                (/= (strcase (substr s 1 1)) (strcase (substr s 2 1)))))
      (setq s "xY"))
  (setq chars (vl-string->list s))
  (mapcar
   '(lambda (c / ch)
      (setq ch (chr c))
      (list (if (= (strcase ch) "X") 0 1)
            (< c 91)))
   chars))

(defun @block:sort-fuzz-list (fuzz keys / vals res n len)
  "把 fuzz 规范化为与排序键等长的非负容差列表。
  fuzz: 数值、数值列表或 nil；keys: 排序键列表。
  return: 与 keys 等长的数值列表；列表长度不足时沿用最后一个值。
  示例: (@block:sort-fuzz-list '(10 20) '((0 nil) (1 T))) => (10.0 20.0)"
  (setq vals (cond
               ((numberp fuzz) (list (abs (float fuzz))))
               ((listp fuzz)
                (vl-remove-if-not 'numberp fuzz))
               (t nil)))
  (if (null vals) (setq vals (list 0.0)))
  (setq vals (mapcar '(lambda (v) (abs (float v))) vals)
        len (length vals)
        n 0
        res nil)
  (while (< n (length keys))
    (setq res (cons (nth (if (>= n len) (1- len) n) vals) res)
          n (1+ n)))
  (reverse res))

(defun @block:sort-coord (item axis / p)
  "取排序项的 axis 坐标(0=x,1=y,2=z)。
  item: 块参照 ename(取 DXF 10 插入点)或点列表 (x y [z])；axis: 坐标序号。
  return: 浮点数坐标；取不到返回 0.0。
  示例: (@block:sort-coord '(10 20) 1) => 20.0"
  (setq p (cond
            ((listp item)
             (if (and item (numberp (car item))) item))
            ((= 'ename (type item)) (entity:getdxf item 10))
            (t nil)))
  (if p
      (if (numberp p)
          (float p)
          (if (numberp (nth axis p)) (float (nth axis p)) 0.0))
      0.0))

(defun @block:sort-decorate (lst keys / idx res coords k)
  "给每个待排序项预计算各键坐标并附原序号，避免比较时反复取坐标。
  lst: 待排序项列表；keys: 排序键列表。
  return: ((项 (坐标...) 原序号) ...)。"
  (setq idx 0 res nil)
  (foreach it lst
           (setq coords nil)
           (foreach k keys
                    (setq coords (append coords (list (@block:sort-coord it (car k))))))
           (setq res (cons (list it coords idx) res)
                 idx (1+ idx)))
  (reverse res))

(defun @block:sort-before-p (a b keys fuzz / i done res va vb fz)
  "判断装饰项 a 是否应排在 b 之前；坐标相同时用原序号保持稳定顺序。
  a/b: 装饰项 (项 坐标列表 原序号)；keys: 排序键；fuzz: 容差列表。
  return: a 在 b 之前返回 T，否则 nil。"
  (setq i 0 done nil res nil)
  (while (and (not done) (< i (length keys)))
    (setq va (nth i (cadr a))
          vb (nth i (cadr b))
          fz (nth i fuzz))
    ;; 容差内视为相同，继续比较下一个键
    (if (not (equal va vb fz))
        (setq res (if (cadr (nth i keys)) (> va vb) (< va vb))
              done T)
        (setq i (1+ i))))
  (if done res (< (caddr a) (caddr b))))

(defun @block:sort-split (lst n / i left)
  "把列表 lst 前 n 个元素分出，返回 (left . right)。"
  (setq i 0 left nil)
  (while (and lst (< i n))
    (setq left (cons (car lst) left)
          lst (cdr lst)
          i (1+ i)))
  (cons (reverse left) lst))

(defun @block:sort-merge (lst keys fuzz / parts a b res)
  "稳定归并排序装饰项列表。
  lst: 装饰项列表；keys: 排序键；fuzz: 容差列表。
  return: 排序后的装饰项列表(不丢元素)。"
  (if (or (null lst) (null (cdr lst)))
      lst
      (progn
        (setq parts (@block:sort-split lst (/ (length lst) 2)))
        (setq a (@block:sort-merge (car parts) keys fuzz)
              b (@block:sort-merge (cdr parts) keys fuzz)
              res nil)
        (while (and a b)
          (if (@block:sort-before-p (car a) (car b) keys fuzz)
              (setq res (cons (car a) res) a (cdr a))
              (setq res (cons (car b) res) b (cdr b))))
        (while a
          (setq res (cons (car a) res) a (cdr a)))
        (while b
          (setq res (cons (car b) res) b (cdr b)))
        (reverse res))))

(defun block:sort-by-order (lst order fuzz / keys keys-fz dec)
  "跨包纯函数：按排序规则与容差稳定排序块参照/点列表（lib 候选）。
  lst: 块参照 ename 列表，或点列表 ((x y [z]) ...)；nil 返回 nil。
  order: 排序规则，xyXY 中不重复两轴组合（小写升序/大写降序，如 \"xY\"）；
         非法值回退默认 \"xY\"。
  fuzz: 数值或按排序键顺序的容差列表（如 10 或 '(10 20)）；nil 视为 0。
  return: 排序后的新列表(不修改原列表)；坐标在容差内相同则保持输入顺序。
  说明: 块参照取 DXF 10 插入点；与 pickset:sort 语义一致，但采用稳定归并排序，
        不会因坐标相同而丢失元素。
  示例: (block:sort-by-order '((30 40) (10 20)) \"xy\" 0)
          => ((10 20) (30 40))
        (block:sort-by-order blks \"xY\" '(10 10))"
  (setq keys (@block:sort-keys order)
        keys-fz (@block:sort-fuzz-list fuzz keys))
  (if (null lst)
      nil
      (progn
        (setq dec (@block:sort-decorate lst keys))
        (mapcar 'car (@block:sort-merge dec keys keys-fz)))))

(defun @block:sort-by-order (lst order fuzz)
  "按排序规则与容差稳定排序块参照/点列表（block:sort-by-order 的包内入口）。
  lst: 块参照 ename 列表，或点列表 ((x y [z]) ...)。
  order: 排序规则，如 \"xY\"、\"yX\"；非法值回退默认 \"xY\"。
  fuzz: 数值或按排序键顺序的容差列表，如 10 或 '(10 20)。
  return: 排序后的新列表；坐标在容差内相同则保持输入顺序。
  示例: (@block:sort-by-order '((30 40) (10 20)) \"xy\" 0)
          => ((10 20) (30 40))
        (@block:sort-by-order blks \"xY\" '(10 10))"
  (block:sort-by-order lst order fuzz))

(princ)
