;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @lisp 填充 (at-hatch) — 预设常用填充（H）
;; 29 种常用填充预设，创建后不退出命令即可实时切换图层/颜色/角度/比例/图案/原点。
;; 复用 at-hatch 既有边界归一与填充 DXF 构造，不重写填充生成。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
;; 预设表，每行为 (key label pattern scale angle layer color)
;; layer 为 nil 表示当前图层；color 为 nil 表示随层。
(setq at-hatch:*presets*
  (list
    (list "SOLID"    "实体填充"     "SOLID"       1.0  0.0  nil 8)
    (list "ANSI31"   "钢/铁"        "ANSI31"      1.0  45.0 nil 8)
    (list "ANSI32"   "钢/铜"        "ANSI32"      1.0  45.0 nil 8)
    (list "ANSI33"   "铜/青铜"      "ANSI33"      1.0  45.0 nil 8)
    (list "ANSI34"   "塑料/橡胶"    "ANSI34"      1.0  45.0 nil 8)
    (list "ANSI35"   "防火/隔热"    "ANSI35"      1.0  45.0 nil 1)
    (list "ANSI36"   "铸铁"         "ANSI36"      1.0  45.0 nil 8)
    (list "ANSI37"   "铅/锌"        "ANSI37"      1.0  45.0 nil 8)
    (list "ANSI38"   "铝/镁"        "ANSI38"      1.0  45.0 nil 8)
    (list "INSUL"    "保温/隔音"    "INSUL"       1.0  0.0  nil 4)
    (list "STEEL"    "型钢/钢板"    "STEEL"       1.0  0.0  nil 8)
    (list "SAND"     "砂/土壤"      "SAND"        1.0  0.0  nil 2)
    (list "BRICK"    "砖墙"         "BRICK"       1.0  0.0  nil 8)
    (list "CONCRETE" "混凝土"       "CONCRETE"    1.0  0.0  nil 8)
    (list "GRID"     "玻璃/网格"    "GRID"        1.0  0.0  nil 4)
    (list "LINES"    "布/线"        "LINES"       1.0  0.0  nil 8)
    (list "DOTS"     "点/砂"        "DOTS"        1.0  0.0  nil 2)
    (list "GRASS"    "草/植被"      "GRASS"       1.0  0.0  nil 3)
    (list "CROSS"    "交叉线"       "CROSS"       1.0  0.0  nil 8)
    (list "DENSE"    "密线"         "DENSE"       1.0  0.0  nil 8)
    (list "DASHED"   "虚线"         "DASHED"      1.0  0.0  nil 8)
    (list "MARBLE"   "大理石"       "大理石1"     10.0 0.0  nil 9)
    (list "STONE"    "石纹"         "石纹2"       10.0 0.0  nil 8)
    (list "WOODFLR"  "木地板条"     "木地板条1"   5.0  0.0  nil 34)
    (list "WOOD"     "木纹面"       "木纹面1"     10.0 0.0  nil 34)
    (list "HERRING"  "人字砖面"     "人字砖面1"   20.0 0.0  nil 8)
    (list "BRICKJ"   "有缝标准砖"   "有缝标准砖"  1.0  0.0  nil 8)
    (list "PARQUET"  "拼花地板"     "PARQUET"     20.0 0.0  nil 34)
    (list "SHAKE"    "木瓦"         "ENDSHAKE"    10.0 0.0  nil 34)))

(defun at-hatch:preset-get (index / n p res)
  "按序号（1 起）、键名或名称取预设；index 为 nil 时取第 2 项（钢/铁 ANSI31）"
  "预设行 (key label pattern scale angle layer color) 或 nil"
  "(at-hatch:preset-get 2) => (\"ANSI31\" \"钢/铁\" \"ANSI31\" 1.0 45.0 nil 8)"
  (setq res nil)
  (cond
    ((null index) (nth 1 at-hatch:*presets*))
    ((numberp index)
     (setq n (fix index))
     (if (and (>= n 1) (<= n (length at-hatch:*presets*)))
       (nth (1- n) at-hatch:*presets*)
       nil))
    ((= (type index) 'STR)
     (foreach p at-hatch:*presets*
       (if (and (null res)
                (or (equal (strcase (car p) t) (strcase index t))
                    (equal (cadr p) index)))
         (setq res p)))
     res)
    (t nil)))

(defun at-hatch:preset-display (i p)
  "生成预设的选择显示文字（序号 + 名称 + 图案名）"
  "字符串"
  "(at-hatch:preset-display 2 (at-hatch:preset-get 2)) => \"02 钢/铁 [ANSI31]\""
  (strcat (if (< i 10) "0" "") (itoa i) " " (nth 1 p) " [" (nth 2 p) "]"))

(defun at-hatch:preset-labels (/ i res)
  "生成全部预设的选择显示文字表，供 ui:select 使用"
  "字符串表"
  "(length (at-hatch:preset-labels)) => 29"
  (setq i 0 res nil)
  (foreach p at-hatch:*presets*
    (setq i (1+ i))
    (setq res (append res (list (at-hatch:preset-display i p)))))
  res)

(defun at-hatch:preset-index-by-display (s / i res)
  "按选择显示文字反查预设序号（1 起）"
  "整数序号或 nil"
  "(at-hatch:preset-index-by-display \"02 钢/铁 [ANSI31]\") => 2"
  (setq i 0 res nil)
  (foreach p at-hatch:*presets*
    (setq i (1+ i))
    (if (and (null res) (equal (at-hatch:preset-display i p) s))
      (setq res i)))
  res)

(defun at-hatch:preset-ask-preset (msg / sel idx)
  "用 ui:select 选择 29 项静态预设，返回序号（1 起）；取消返回 nil"
  "整数序号或 nil"
  "(at-hatch:preset-ask-preset \"选择填充预设\")"
  (setq sel (ui:select (if msg msg "选择填充预设") (at-hatch:preset-labels)))
  (if sel (setq idx (at-hatch:preset-index-by-display sel)) nil)
  idx)

(defun at-hatch:preset-user-patterns (/ entries res)
  "读取用户图案库条目并转成预设格式行 (key label pattern scale angle layer color)。
不改动 29 项静态预设 at-hatch:*presets*。"
  "预设行表或 nil"
  "(at-hatch:preset-user-patterns)"
  (setq res nil)
  (foreach e (at-hatch:user-pattern-entries)
    (if (and (car e) (/= (at-hatch:str-trim (car e)) ""))
      (setq res (append res
                        (list (list "USER" (car e) (car e) 1.0 0.0 nil nil))))))
  res)

(defun at-hatch:preset-user-labels (/ i res)
  "用户图案的选择显示文字表（编号接在 29 项静态预设之后）"
  "字符串表"
  "(at-hatch:preset-user-labels)"
  (setq i (length at-hatch:*presets*) res nil)
  (foreach p (at-hatch:preset-user-patterns)
    (setq i (1+ i))
    (setq res (append res (list (at-hatch:preset-display i p)))))
  res)

(defun at-hatch:preset-labels-with-user (/ res)
  "29 项静态预设 + 用户图案库的全部选择显示文字（at-hatch:preset-labels 仍只含 29 项）"
  "字符串表"
  "(at-hatch:preset-labels-with-user)"
  (append (at-hatch:preset-labels)
          (at-hatch:preset-user-labels)))

(defun at-hatch:preset-resolve-display (s / idx i res)
  "按选择显示文字反查预设行（先 29 项静态预设，再用户图案），找不到返回 nil"
  "预设行或 nil"
  "(at-hatch:preset-resolve-display \"02 钢/铁 [ANSI31]\")"
  (setq idx (at-hatch:preset-index-by-display s))
  (if idx
    (at-hatch:preset-get idx)
    (progn
      (setq i (length at-hatch:*presets*) res nil)
      (foreach p (at-hatch:preset-user-patterns)
        (setq i (1+ i))
        (if (and (null res) (equal (at-hatch:preset-display i p) s))
          (setq res p)))
      res)))

(defun at-hatch:preset-ask-any (msg / sel)
  "用 ui:select 从 29 项预设 + 用户图案库选择，返回预设行；取消返回 nil"
  "预设行或 nil"
  "(at-hatch:preset-ask-any \"选择填充预设或用户图案\")"
  (setq sel (ui:select (if msg msg "选择填充预设或用户图案")
                       (at-hatch:preset-labels-with-user)))
  (if sel (at-hatch:preset-resolve-display sel) nil))

(defun at-hatch:preset-color (color)
  "把颜色输入归一为 DXF 颜色号；nil、0、256 均表示随层"
  "1-255 的整数或 nil"
  "(at-hatch:preset-color 0) => nil"
  (if (and (numberp color) (> color 0) (< color 256)) (fix color) nil))

;; 交互状态（供 *error* 清理使用）
(setq at-hatch:*preset-preview* nil)
(setq at-hatch:*preset-undo* nil)
(setq at-hatch:*preset-old-error* nil)

(defun at-hatch:preset-cleanup (msg)
  "删除预览填充、结束 UNDO 记录并恢复原 *error*（取消/异常时调用）"
  "T 或 nil"
  "(at-hatch:preset-cleanup \"Function cancelled\")"
  (if (and at-hatch:*preset-preview*
           (at-hatch:valid-ent at-hatch:*preset-preview*))
    (vl-catch-all-apply 'at-hatch:del-ent (list at-hatch:*preset-preview*)))
  (setq at-hatch:*preset-preview* nil)
  (if at-hatch:*preset-undo*
    (progn
      (vl-catch-all-apply 'command (list "_.UNDO" "End"))
      (setq at-hatch:*preset-undo* nil)))
  (if msg (princ (strcat "\n已取消预设填充：" msg)))
  (setq *error* at-hatch:*preset-old-error*)
  (princ))

(defun at-hatch:preset-error (msg)
  "预设填充的 *error* 处理器：清理预览并恢复原处理器"
  "nil"
  "(at-hatch:preset-error \"Function cancelled\")"
  (at-hatch:preset-cleanup msg)
  nil)

(defun at-hatch:preset-layers (/ d res)
  "列出图中已有图层名（只读，不修改）"
  "图层名表"
  "(member \"0\" (at-hatch:preset-layers))"
  (setq res nil d (tblnext "LAYER" t))
  (while d
    (setq res (append res (list (cdr (assoc 2 d)))))
    (setq d (tblnext "LAYER")))
  res)

(defun at-hatch:preset-join (lst limit / i res)
  "把字符串表拼成一行，最多取 limit 项"
  "字符串"
  "(at-hatch:preset-join '(\"0\" \"A\" \"B\") 2) => \"0 A\""
  (setq i 0 res "")
  (foreach s lst
    (if (< i limit)
      (setq res (strcat res (if (= i 0) "" " ") s)))
    (setq i (1+ i)))
  res)

(defun at-hatch:preset-ask-layer (cur / names s)
  "列出已有图层并读取新图层名；回车保持，图层不存在时也保持原值"
  "图层名或 nil"
  "(at-hatch:preset-ask-layer nil)"
  (setq names (at-hatch:preset-layers))
  (princ (strcat "\n已有图层(" (itoa (length names)) "): "
                 (at-hatch:preset-join names 20)
                 (if (> (length names) 20) " ..." "")))
  (setq s (getstring T (strcat "\n新图层 <"
                               (if cur cur (getvar "CLAYER")) ">: ")))
  (cond
    ((= s "") cur)
    ((tblsearch "LAYER" s) s)
    (t (princ "\n图层不存在，保持原图层。") cur)))

(defun at-hatch:preset-ask-color (cur / v)
  "读取新颜色号（1-255，0 表示随层）；回车保持"
  "整数颜色号或 nil（随层）"
  "(at-hatch:preset-ask-color 8)"
  (setq v (getint (strcat "\n颜色号 1-255，0=随层 <"
                          (if (numberp cur) (itoa cur) "随层") ">: ")))
  (cond
    ((null v) cur)
    ((= v 0) nil)
    ((and (> v 0) (< v 256)) v)
    (t (princ "\n颜色号应在 1-255（0=随层），保持原值。") cur)))

(defun at-hatch:preset-ask-angle (cur / v)
  "读取新的填充角度（度）；回车保持"
  "实数（度）"
  "(at-hatch:preset-ask-angle 45.0)"
  (setq v (getreal (strcat "\n填充角度(度) <"
                           (at-hatch:num->str cur) ">: ")))
  (if (numberp v) v cur))

(defun at-hatch:preset-ask-scale (cur / v)
  "读取新的填充比例（必须大于 0）；回车保持"
  "正实数"
  "(at-hatch:preset-ask-scale 1.0)"
  (setq v (getreal (strcat "\n填充比例 <" (at-hatch:num->str cur) ">: ")))
  (cond
    ((null v) cur)
    ((> v 0.0) v)
    (t (princ "\n比例必须大于 0，保持原值。") cur)))

(defun at-hatch:preset-ask-origin (cur / p)
  "点取新的图案原点（对齐点）；取消时保持原值"
  "三维点"
  "(at-hatch:preset-ask-origin '(0 0 0))"
  (setq p (if cur
            (getpoint cur "\n新图案原点: ")
            (getpoint "\n新图案原点: ")))
  (if p p cur))

(defun at-hatch:preset-origin (ent / stage res)
  "读取填充的图案原点（组码 98 之后的第一个 10）"
  "三维点或 nil"
  "(at-hatch:preset-origin (car (entsel)))"
  (setq stage nil res nil)
  (foreach it (entget ent)
    (cond
      ((= (car it) 98) (setq stage t))
      ((and stage (= (car it) 10) (null res))
       (setq res (cdr it)))))
  res)

(defun at-hatch:preset-dxf (d pattern scale ang layer color origin /
                            nm defs solid head tail stage seed-done res)
  "重建填充 DXF 组码表：只改图案/比例/角度/图层/颜色/原点，边界组码原样保留"
  "新的组码对表"
  "(at-hatch:preset-dxf (entget (entlast)) \"ANSI31\" 2.0 45.0 nil nil nil)"
  (setq nm (if pattern pattern "ANSI31"))
  (if (at-hatch:std-pattern-p nm)
    (setq defs nil)
    (progn
      (setq defs (at-hatch:pattern-defs nm))
      (if (null defs)
        (progn
          (princ (strcat "\n图案 " nm " 缺少 .pat 定义，已改用 ANSI31。"))
          (setq nm "ANSI31")))))
  (setq solid (= (strcase nm) "SOLID"))
  (setq head nil tail nil stage 'head seed-done nil)
  (foreach it d
    (cond
      ((eq stage 'head)
       (cond
         ((= (car it) 2) (setq head (append head (list (cons 2 nm)))))
         ((= (car it) 70)
          (setq head (append head (list (cons 70 (if solid 1 0))))))
         ((= (car it) 62) nil)
         ((= (car it) 8)
          (setq head (append head (list (cons 8
                     (if (and layer (tblsearch "LAYER" layer)) layer (cdr it)))))))
         ((= (car it) 76) (setq stage 'tail))
         (t (setq head (append head (list it))))))
      ((and (eq stage 'tail) (= (car it) 98))
       (setq stage 'seed tail (list it)))
      ((eq stage 'seed)
       (if (and (= (car it) 10) (null seed-done) origin)
         (progn
           (setq tail (append tail (list (cons 10 (at-hatch:3d origin)))))
           (setq seed-done t))
         (setq tail (append tail (list it)))))))
  (if (null tail)
    (progn (princ "\n填充组码缺少图案段，未修改。") d)
    (progn
      (setq res (append head (at-hatch:pat-tail-dxf scale ang defs solid) tail))
      ;; 颜色号插在图层组码之后；nil 写 256（随层），因为 entmod 缺组码不会删除原颜色。
      (setq head nil)
      (foreach it res
        (setq head (append head (list it)))
        (if (= (car it) 8)
          (setq head (append head (list (cons 62 (if (numberp color) color 256)))))))
      (setq res head)
      res)))

(defun at-hatch:preset-set-origin (ent pt / obj r)
  "用 ActiveX Origin 属性设置填充图案原点；不支持该属性时安全忽略"
  "T 或 nil"
  "(at-hatch:preset-set-origin (entlast) '(0 0 0))"
  (setq obj (vlax-ename->vla-object ent))
  (setq r (vl-catch-all-apply
            'vla-put-origin
            (list obj (vlax-3d-point (at-hatch:3d pt)))))
  (entupd ent)
  (if (vl-catch-all-error-p r) nil t))

(defun at-hatch:preset-update (ent pattern scale ang layer color origin /
                               d)
  "用 entmod/entupd 更新同一个 HATCH 的图案/比例/角度/图层/颜色/原点"
  "T 或 nil"
  "(at-hatch:preset-update (entlast) \"ANSI31\" 2.0 45.0 nil nil nil)"
  (if (not (at-hatch:valid-ent ent))
    nil
    (progn
      (setq d (at-hatch:preset-dxf
                (entget ent) pattern
                (if (and (numberp scale) (> scale 0.0)) scale 1.0)
                (if (numberp ang) ang 0.0)
                layer (at-hatch:preset-color color) origin))
      (if (entmod (vl-remove nil d))
        (progn
          (entupd ent)
          (if origin (at-hatch:preset-set-origin ent origin))
          t)
        (progn (princ "\n填充更新失败。") nil)))))

(defun at-hatch:preset-report (pat sc ang lay col / ls cs)
  "在命令行显示当前填充参数"
  "字符串（同时打印）"
  "(at-hatch:preset-report \"ANSI31\" 1.0 45.0 nil 8)"
  (setq ls (if lay lay (getvar "CLAYER")))
  (setq cs (if (numberp col) (itoa col) "随层"))
  (princ (strcat "\n当前: " pat " | 图层 " ls " | 颜色 " cs
                 " | 比例 " (at-hatch:num->str sc)
                 " | 角度 " (at-hatch:num->str ang))))

(defun at-hatch:preset-read ()
  "读取预设循环的一次输入（键盘/鼠标），单独封装便于测试替换"
  "grread 返回表，如 (2 76)"
  "(at-hatch:preset-read)"
  (grread t 5 0))

(defun at-hatch:preset-run (ent idx / done gr code key pat sc ang lay col org p)
  "填充预览的实时修改循环：L/C/A/S/P/R 修改，Enter 保留，Esc 取消删除预览"
  "保留时返回填充图元名，取消返回 nil"
  "(at-hatch:preset-run (entlast) 2)"
  (setq p (at-hatch:preset-get idx))
  (setq pat (nth 2 p) sc (nth 3 p) ang (nth 4 p)
        lay (nth 5 p) col (nth 6 p) org (at-hatch:preset-origin ent))
  (setq done nil)
  (while (and (null done) (at-hatch:valid-ent ent))
    (at-hatch:preset-report pat sc ang lay col)
    (princ "\n[图层 L][颜色 C][角度 A][比例 S][图案 P][原点 R]")
    (princ " Enter 保留 / Esc 取消: ")
    (setq gr (at-hatch:preset-read) code (car gr))
    (cond
      ((= code 2)
       (setq key (if (numberp (cadr gr)) (chr (cadr gr)) ""))
       (cond
         ((member (ascii key) '(13 32)) (setq done 'keep))
         ((= (ascii key) 27) (setq done 'cancel))
         ((= (strcase key) "L")
          (setq lay (at-hatch:preset-ask-layer lay))
          (at-hatch:preset-update ent pat sc ang lay col org))
         ((= (strcase key) "C")
          (setq col (at-hatch:preset-ask-color col))
          (at-hatch:preset-update ent pat sc ang lay col org))
         ((= (strcase key) "A")
          (setq ang (at-hatch:preset-ask-angle ang))
          (at-hatch:preset-update ent pat sc ang lay col org))
         ((= (strcase key) "S")
          (setq sc (at-hatch:preset-ask-scale sc))
          (at-hatch:preset-update ent pat sc ang lay col org))
         ((= (strcase key) "P")
          (if (setq p (at-hatch:preset-ask-any "选择新图案预设或用户图案"))
            (progn
              (setq pat (nth 2 p) sc (nth 3 p) ang (nth 4 p))
              (at-hatch:preset-update ent pat sc ang lay col org))))
         ((= (strcase key) "R")
          (setq org (at-hatch:preset-ask-origin org))
          (at-hatch:preset-update ent pat sc ang lay col org))
         (t (princ "\n无效按键：L/C/A/S/P/R，Enter 保留，Esc 取消。"))))
      ((member code '(11 25)) (setq done 'keep))
      ((member code '(0 3 4 5 6 7 8 9 10 12)) nil)
      (t (setq done 'cancel))))
  (if (eq done 'keep)
    ent
    (progn (at-hatch:del-ent ent) nil)))

(defun at-hatch:ai-preset-hatch (boundary index layer color scale ang /
                                 p pat lay col sc a h)
  "AI 入口：按预设创建填充，无交互，返回 HATCH 图元名。
boundary 同 at-hatch:ai-hatch；index 为预设序号(1-29)/键名/名称，nil 取 ANSI31；
layer/color/scale/ang 非 nil 时覆盖预设值，color 传 0 表示随层。"
  "HATCH 图元名或 nil"
  "(at-hatch:ai-preset-hatch (car (entsel)) 2 nil nil nil nil)"
  (setq p (at-hatch:preset-get index))
  (if (null p)
    (progn (princ "\n预设序号或键名无效。") nil)
    (progn
      (setq pat (nth 2 p)
            sc (if (and (numberp scale) (> scale 0.0)) scale (nth 3 p))
            a (if (numberp ang) ang (nth 4 p))
            lay (if layer layer (nth 5 p))
            col (at-hatch:preset-color (if (numberp color) color (nth 6 p))))
      (setq h (at-hatch:ai-hatch boundary pat sc a lay col))
      (if h
        (progn
          (princ (strcat "\n已用预设 " (nth 1 p) " 生成填充（" pat
                         "，比例 " (at-hatch:num->str sc)
                         "，角度 " (at-hatch:num->str a) "）。"))
          h)
        nil))))

(defun at-hatch:preset-hatch (/ ss pt boundary idx h res er)
  "预设填充 H：选闭合边界 → 选 29 种预设 → 生成填充后实时切图层/颜色/角度/比例/图案/原点"
  "HATCH 图元名或 nil"
  "(at-hatch:preset-hatch)"
  (setq at-hatch:*preset-preview* nil at-hatch:*preset-undo* nil)
  (setq at-hatch:*preset-old-error* *error*)
  (setq *error* at-hatch:preset-error)
  (command "_.UNDO" "Begin")
  (setq at-hatch:*preset-undo* t)
  ;; Esc 在 grread/getpoint 中会中断求值；用 catch-all 接住后统一清理预览。
  (setq er (vl-catch-all-apply
             '(lambda ()
                (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,SPLINE,LINE,ARC"))))
                (cond
                  (ss (setq boundary (pickset:to-list ss)))
                  (t (setq pt (getpoint "\n点取封闭区域内部一点: "))
                     (if pt (setq boundary pt))))
                (cond
                  ((null boundary) (princ "\n未选择边界。"))
                  ((null (setq idx (at-hatch:preset-ask-preset "选择填充预设")))
                   (princ "\n已取消。"))
                  (t
                   (setq h (at-hatch:ai-preset-hatch boundary idx nil nil nil nil))
                   (if h
                     (progn
                       (setq at-hatch:*preset-preview* h)
                       (setq res (at-hatch:preset-run h idx))
                       (setq at-hatch:*preset-preview* nil))
                     (progn (princ "\n生成填充失败。") (setq res nil)))))
                res)))
  (cond
    ((vl-catch-all-error-p er)
     (at-hatch:preset-cleanup (vl-catch-all-error-message er))
     (setq res nil))
    (t
     (setq at-hatch:*preset-preview* nil)
     (if at-hatch:*preset-undo*
       (progn
         (vl-catch-all-apply 'command (list "_.UNDO" "End"))
         (setq at-hatch:*preset-undo* nil)))
     (setq *error* at-hatch:*preset-old-error*)))
  (if res
    (progn
      (princ (strcat "\n已保留填充，句柄 "
                     (if (cdr (assoc 5 (entget res))) (cdr (assoc 5 (entget res))) "?")))
      res)
    (progn (princ "\n已取消，未保留填充。") nil)))
