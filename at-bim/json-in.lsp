;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / json-in.lsp — M3-4 JSON 导入（自带解析器，避免依赖服务端）
;; 导出格式见 io.lsp：纯 ASCII、非 ASCII 以 \\uXXXX 转义。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar '*bim-json-s* "" "JSON 源串")
(defvar '*bim-json-i* 1 "当前扫描位置（1 基）")

(defun at-bim:json-peek ()
  "取当前字符（越界返回空串）。"
  "单字符字符串"
  "示例: (at-bim:json-peek)"
  (if (> *bim-json-i* (strlen *bim-json-s*))
      ""
      (substr *bim-json-s* *bim-json-i* 1)))

(defun at-bim:json-adv (/ c)
  "取当前字符并前进一格（本运行时没有 prog1，分开写）。"
  "单字符字符串"
  "示例: (at-bim:json-adv)"
  (setq c (at-bim:json-peek))
  (setq *bim-json-i* (1+ *bim-json-i*))
  c)

(defun at-bim:json-ws ()
  "跳过空白。"
  "nil"
  "示例: (at-bim:json-ws)"
  (while (member (at-bim:json-peek) '(" " "\t" "\r" "\n"))
    (at-bim:json-adv)))

(defun at-bim:hex-val (s / n i c)
  "4 位十六进制串转整数。"
  "整数"
  "示例: (at-bim:hex-val \"4E2D\") => 20013"
  (setq n 0 i 1)
  (repeat (strlen s)
    (setq c (ascii (substr s i 1)))
    (setq n (+ (* n 16)
               (cond ((and (>= c 48) (<= c 57)) (- c 48))
                     ((and (>= c 65) (<= c 70)) (- c 55))
                     ((and (>= c 97) (<= c 102)) (- c 87))
                     (T 0))))
    (setq i (1+ i)))
  n)

(defun at-bim:json-string (/ out c done hex)
  "解析 JSON 字符串（支持 \\uXXXX）。"
  "字符串"
  "示例: (at-bim:json-string)"
  (at-bim:json-adv)
  (setq out "" done nil)
  (while (not done)
    (setq c (at-bim:json-adv))
    (cond
      ((= c "") (setq done T))
      ((= c "\"") (setq done T))
      ((= c "\\")
       (setq c (at-bim:json-adv))
       (cond ((= c "\"") (setq out (strcat out "\"")))
             ((= c "\\") (setq out (strcat out "\\")))
             ((= c "/") (setq out (strcat out "/")))
             ((= c "n") (setq out (strcat out (chr 10))))
             ((= c "t") (setq out (strcat out (chr 9))))
             ((= c "r") (setq out (strcat out (chr 13))))
             ((= c "b") (setq out (strcat out (chr 8))))
             ((= c "f") (setq out (strcat out (chr 12))))
             ((= c "u")
              (setq hex (strcat (at-bim:json-adv) (at-bim:json-adv)
                                (at-bim:json-adv) (at-bim:json-adv)))
              (setq out (strcat out (chr (at-bim:hex-val hex)))))
             (T (setq out (strcat out c)))))
      (T (setq out (strcat out c)))))
  out)

(defun at-bim:json-numchar-p (c)
  "是否数字字符（含 - + . e E）。"
  "T / nil"
  "示例: (at-bim:json-numchar-p \"5\")"
  (if (= c "")
      nil
      (or (and (>= (ascii c) 48) (<= (ascii c) 57))
          (member c '("-" "+" "." "e" "E")))))

(defun at-bim:json-number (/ s)
  "解析数字。"
  "整数或实数"
  "示例: (at-bim:json-number)"
  (setq s "")
  (while (at-bim:json-numchar-p (at-bim:json-peek))
    (setq s (strcat s (at-bim:json-adv))))
  (if (vl-string-search "." s) (atof s) (atoi s)))

(defun at-bim:json-value (/ c)
  "解析任意 JSON 值。"
  "值"
  "示例: (at-bim:json-value)"
  (at-bim:json-ws)
  (setq c (at-bim:json-peek))
  (cond
    ((= c "{") (at-bim:json-object))
    ((= c "[") (at-bim:json-array))
    ((= c "\"") (at-bim:json-string))
    ((= c "t") (at-bim:json-adv) (at-bim:json-adv) (at-bim:json-adv) (at-bim:json-adv) T)
    ((= c "f") (at-bim:json-adv) (at-bim:json-adv) (at-bim:json-adv)
               (at-bim:json-adv) (at-bim:json-adv) nil)
    ((= c "n") (at-bim:json-adv) (at-bim:json-adv) (at-bim:json-adv) (at-bim:json-adv) nil)
    (T (at-bim:json-number))))

(defun at-bim:json-object (/ out key done c)
  "解析 JSON 对象为 alist（字符串键）。"
  "alist"
  "示例: (at-bim:json-object)"
  (at-bim:json-adv)
  (at-bim:json-ws)
  (setq out nil)
  (if (= (at-bim:json-peek) "}")
      (at-bim:json-adv)
      (progn
        (setq done nil)
        (while (not done)
          (at-bim:json-ws)
          (setq key (at-bim:json-string))
          (at-bim:json-ws)
          (at-bim:json-adv)
          (setq out (cons (cons key (at-bim:json-value)) out))
          (at-bim:json-ws)
          (setq c (at-bim:json-adv))
          (if (= c "}") (setq done T)))))
  (reverse out))

(defun at-bim:json-array (/ out done c)
  "解析 JSON 数组为列表。"
  "list"
  "示例: (at-bim:json-array)"
  (at-bim:json-adv)
  (at-bim:json-ws)
  (setq out nil)
  (if (= (at-bim:json-peek) "]")
      (at-bim:json-adv)
      (progn
        (setq done nil)
        (while (not done)
          (setq out (append out (list (at-bim:json-value))))
          (at-bim:json-ws)
          (setq c (at-bim:json-adv))
          (if (= c "]") (setq done T)))))
  out)

(defun at-bim:json-parse (s)
  "解析 JSON 字符串。"
  "list/alist"
  "示例: (at-bim:json-parse \"{\\\"a\\\":1}\")"
  (setq *bim-json-s* s
        *bim-json-i* 1)
  (at-bim:json-value))

;;; ---------------------------------------------------------------- 导入

(defun at-bim:pget (alist key default / v)
  "从 alist 取 key，缺省 default。"
  "值"
  "示例: (at-bim:pget p \"TH\" 200.0)"
  (setq v (assoc key alist))
  (if v (cdr v) default))

(defun at-bim:import-one (el / cls p lv ps typ opts pts c1 c2 out o2)
  "按 JSON 元素重建一个构件，返回 ename 或 nil。"
  "ename 或 nil"
  "示例: (at-bim:import-one el)"
  (setq cls (at-bim:pget el "class" nil)
        p (at-bim:pget el "params" nil)
        lv (at-bim:pget el "level" "L1")
        ps (at-bim:pget el "pset" nil)
        typ (at-bim:pget el "type" cls))
  (setq opts (list (cons "LEVEL" lv) (cons "PSET" ps) (cons "TYPE" typ)))
  (cond
    ((equal cls "WALL")
     (setq pts (at-bim:pget p "PTS" nil))
     (if (at-bim:pget p "CLOSED" nil) (setq pts (append pts (list (car pts)))))
     (setq opts (cons (cons "JUSTIFY" (at-bim:pget p "JUSTIFY" "CENTER")) opts))
     (setq out (at-bim:ai-wall pts (at-bim:pget p "TH" 200.0)
                               (at-bim:pget p "H" 3000.0)
                               (at-bim:pget p "Z" 0.0) opts)))
    ((equal cls "COLUMN")
     (setq pts (at-bim:pget p "PTS" nil))
     (setq c1 (/ (+ (apply 'min (mapcar 'car pts)) (apply 'max (mapcar 'car pts))) 2.0))
     (setq c2 (/ (+ (apply 'min (mapcar 'cadr pts)) (apply 'max (mapcar 'cadr pts))) 2.0))
     (setq out (at-bim:ai-column (list c1 c2) pts
                                 (at-bim:pget p "W" 400.0)
                                 (at-bim:pget p "D" 400.0)
                                 (at-bim:pget p "H" 3000.0)
                                 (at-bim:pget p "Z" 0.0) opts)))
    ((equal cls "BEAM")
     (setq out (at-bim:ai-beam (at-bim:pget p "P1" nil) (at-bim:pget p "P2" nil)
                               (at-bim:pget p "B" 300.0) (at-bim:pget p "H" 600.0)
                               (at-bim:pget p "Z" 2400.0) opts)))
    ((equal cls "SLAB")
     (setq out (at-bim:ai-slab (at-bim:pget p "PTS" nil)
                               (at-bim:pget p "TH" 120.0)
                               (at-bim:pget p "Z" 0.0) opts)))
    ((equal cls "FLOOR")
     (setq o2 (list (cons "PSET" ps) (cons "TYPE" typ)))
     (if (at-bim:pget p "TOP" nil)
         (setq o2 (cons (cons "TOP" (at-bim:pget p "TOP" nil)) o2)))
     (if (at-bim:pget p "Z" nil)
         (setq o2 (cons (cons "BOTTOM" (at-bim:pget p "Z" nil)) o2)))
     (setq out (at-bim:ai-floor-pts (at-bim:pget p "PTS" nil) lv
                                    (at-bim:pget p "TH" 100.0) o2)))
    ((equal cls "STAIR")
     (setq out (at-bim:ai-stair (at-bim:pget p "P1" nil) (at-bim:pget p "P2" nil)
                                (at-bim:pget p "WIDTH" 1200.0)
                                (at-bim:pget p "STEPS" 10)
                                (at-bim:pget p "RISE" 150.0)
                                (at-bim:pget p "Z" 0.0) opts)))
    (T nil))
  out)

(defun at-bim:ai-import-json (path / s obj lv els made n e w id)
  "AI 入口：从 JSON 重建模型（楼层先建，再建构件与洞口），返回汇总字符串。
重复导入会叠加构件（不自动清空）。"
  "string"
  "示例: (at-bim:ai-import-json \"C:/tmp/model.json\")"
  (setq s (at-bim:join (at-bim:read-lines path) "\n"))
  (setq obj (at-bim:json-parse s))
  (if (null obj)
      "FAIL: JSON 解析失败"
      (progn
        (at-bim:proj-init)
        (foreach lv (at-bim:pget obj "levels" nil)
          (setq id (at-bim:pget lv "ID" "L1"))
          (at-bim:level-add id
                            (at-bim:pget lv "NAME" "一层")
                            (at-bim:pget lv "ELEV" 0.0)
                            (at-bim:pget lv "HEIGHT" 3000.0))
          (if (at-bim:pget lv "ALIGN" nil)
              (at-bim:level-align-set id (at-bim:pget lv "ALIGN" nil))))
        (setq made 0
              n 0)
        (foreach el (at-bim:pget obj "elements" nil)
          (setq n (1+ n))
          (setq e (at-bim:import-one el))
          (if e
              (progn
                (setq made (1+ made))
                (foreach w (at-bim:pget el "openings" nil)
                  (at-bim:ai-opening e (at-bim:pget w "PT" nil)
                                     (at-bim:pget w "W" 1000.0)
                                     (at-bim:pget w "H" 2100.0)
                                     (at-bim:pget w "SILL" 0.0)
                                     (at-bim:pget w "KIND" "DOOR"))))))
        (strcat "elements=" (itoa n) " imported=" (itoa made)))))

(princ)
