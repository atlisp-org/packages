;;; nest-composing.lsp — 全能材料排版（矩形嵌套）
;;; FFD（First-Fit Decreasing）+ MaxRects（Best Short Side Fit）算法：
;;; 把一组矩形件排入多张板材，输出每件摆放坐标。
;;; 复现 iMini 的 mini_unest 核心功能（本包为纯 LISP 实现，iMini 为 C++ exe）。
;;; 注：部分 CAD（如 ZWCAD）无 startundo/endundo，统一用 UNDO Begin/End 命令实现。

(defun composing:str->nums (s / i len ch cur nums)
  "从字符串中提取所有数字（支持小数、负号），返回数字列表。"
  (setq i 1
        len (strlen s)
        nums nil
        cur "")
  (while (<= i len)
    (setq ch (substr s i 1))
    (if (or (vl-string-search ch "0123456789.")
            (and (= ch "-") (= cur "")))
        (setq cur (strcat cur ch))
      (if (/= cur "")
          (progn
            (setq nums (append nums (list (atof cur))))
            (setq cur ""))))
    (setq i (1+ i)))
  (if (/= cur "")
      (setq nums (append nums (list (atof cur)))))
  nums)

(defun composing:nest-candidate-points (placed gap / pts p x y w h)
  "生成候选摆放点：原点 + 每个已放件的右边缘、上边缘（含间距 gap）。"
  (setq pts (list (list 0.0 0.0)))
  (foreach p placed
    (setq x (car p)
          y (cadr p)
          w (caddr p)
          h (cadddr p))
    (setq pts (cons (list (+ x w gap) y) pts))
    (setq pts (cons (list x (+ y h gap)) pts)))
  pts)

(defun composing:nest-fits (x y w h placed gap sheet-w sheet-h / fits p ox oy ow oh)
  "判断矩形 (x y w h) 能否放入板材：不越界、不与已放件重叠（含间距 gap）。"
  (if (or (> (+ x w) sheet-w)
          (> (+ y h) sheet-h))
      nil
    (progn
      (setq fits T)
      (foreach p placed
        (setq ox (car p)
              oy (cadr p)
              ow (caddr p)
              oh (cadddr p))
        (if (and (< x (+ ox ow gap))
                 (< ox (+ x w gap))
                 (< y (+ oy oh gap))
                 (< oy (+ y h gap)))
            (setq fits nil)))
      fits)))

(defun composing:nest-place (w h placed gap sheet-w sheet-h rotate
                             / orients o ow oh pts pt x y p done)
  "尝试把件 (w h) 放入当前板材，返回 (x y 宽 高)，失败返回 nil。"
  "支持旋转 90°（rotate 非 nil 时先试原朝向，再试旋转）。"
  (setq orients (list (list w h)))
  (if rotate
      (setq orients (cons (list h w) orients)))
  (setq done nil)
  (foreach o orients
    (if (null done)
        (progn
          (setq ow (car o)
                oh (cadr o))
          (setq pts (composing:nest-candidate-points placed gap))
          (setq pts
                (vl-sort pts
                         (function
                          (lambda (a b)
                            (if (< (cadr a) (cadr b)) (< (cadr a) (cadr b)) (and (equal (cadr a) (cadr b) 1e-6)
                                     (< (car a) (car b))))))))
          (foreach pt pts
            (if (null done)
                (progn
                  (setq x (car pt)
                        y (cadr pt))
                  (if (composing:nest-fits x y ow oh placed gap sheet-w sheet-h)
                      (progn
                        (setq p (list x y ow oh))
                        (setq done T)))))))))
  p)

;;; ---------------------------------------------------------------------------
;;; MaxRects 剩余空间管理（FFD + Best Short Side Fit）
;;; 用「加了间隙的矩形」在 (板宽+gap, 板高+gap) 的容器内排布：
;;; 每个已放件向右/向上扩展 gap，既保证件间距不小于 gap，又允许件贴板边。
;;; ---------------------------------------------------------------------------

(defun composing:maxrects-intersects-p (a b / ax ay aw ah bx by bw bh)
  "判断两个矩形 (x y 宽 高) 是否相交（容差 1e-6）。"
  (setq ax (car a) ay (cadr a) aw (caddr a) ah (cadddr a)
        bx (car b) by (cadr b) bw (caddr b) bh (cadddr b))
  (and (< ax (+ bx bw -1e-6))
       (< bx (+ ax aw -1e-6))
       (< ay (+ by bh -1e-6))
       (< by (+ ay ah -1e-6))))

(defun composing:maxrects-contained-p (a b / ax ay aw ah bx by bw bh)
  "判断矩形 a 是否完全包含于矩形 b（容差 1e-6）。"
  (setq ax (car a) ay (cadr a) aw (caddr a) ah (cadddr a)
        bx (car b) by (cadr b) bw (caddr b) bh (cadddr b))
  (and (>= (+ ax 1e-6) bx)
       (>= (+ ay 1e-6) by)
       (<= (+ ax aw) (+ bx bw 1e-6))
       (<= (+ ay ah) (+ by bh 1e-6))))

(defun composing:maxrects-prune (rects / kept newkept r k bad)
  "去掉被其他空闲矩形完全包含的矩形，返回精简后的空闲矩形列表。"
  (setq kept nil)
  (foreach r rects
    (setq bad nil
          newkept nil)
    (foreach k kept
      (cond
        ((composing:maxrects-contained-p r k)
         (setq bad T)
         (setq newkept (cons k newkept)))
        ((composing:maxrects-contained-p k r)
         (setq newkept newkept))
        (t
         (setq newkept (cons k newkept)))))
    (if bad
        (setq kept newkept)
      (setq kept (cons r newkept))))
  (reverse kept))

(defun composing:maxrects-split (free used / ux uy uw uh out f fx fy fw fh)
  "把已占用矩形 used 从空闲矩形列表 free 中切分出来，返回新的空闲矩形列表。"
  (setq ux (car used)
        uy (cadr used)
        uw (caddr used)
        uh (cadddr used)
        out nil)
  (foreach f free
    (setq fx (car f)
          fy (cadr f)
          fw (caddr f)
          fh (cadddr f))
    (if (composing:maxrects-intersects-p f used)
        (progn
          (if (> (- ux fx) 1e-6)
              (setq out (cons (list fx fy (- ux fx) fh) out)))
          (if (> (- (+ fx fw) (+ ux uw)) 1e-6)
              (setq out (cons (list (+ ux uw) fy (- (+ fx fw) (+ ux uw)) fh) out)))
          (if (> (- uy fy) 1e-6)
              (setq out (cons (list fx fy fw (- uy fy)) out)))
          (if (> (- (+ fy fh) (+ uy uh)) 1e-6)
              (setq out (cons (list fx (+ uy uh) fw (- (+ fy fh) (+ uy uh))) out))))
      (setq out (cons f out))))
  (composing:maxrects-prune out))

(defun composing:maxrects-find (free w h gap rotate
                                / orients best o ow oh i f fx fy fw fh
                                uw uh lw lh short long area ok
                                best-short best-long best-area best-y best-x
                                best-rot)
  "在空闲矩形列表中为件 (w h) 找最优位置（Best Short Side Fit）。
返回 (x y 宽 高)，失败返回 nil；rotate 非 nil 时允许旋转 90°。"
  (setq orients (list (list w h)))
  (if rotate
      (setq orients (append orients (list (list h w)))))
  (setq best nil
        best-short nil
        best-long nil
        best-area nil
        best-y nil
        best-x nil
        best-rot nil
        i 0)
  (foreach o orients
    (setq ow (car o)
          oh (cadr o)
          uw (+ ow gap)
          uh (+ oh gap))
    (foreach f free
      (setq fx (car f)
            fy (cadr f)
            fw (caddr f)
            fh (cadddr f))
      (if (and (>= (+ fw 1e-9) uw)
               (>= (+ fh 1e-9) uh))
          (progn
            (setq lw (- fw uw)
                  lh (- fh uh)
                  short (min lw lh)
                  long (max lw lh)
                  area (- (* fw fh) (* uw uh)))
            (if (null best)
                (setq ok T)
              (cond
                ((< short (- best-short 1e-6)) (setq ok T))
                ((> short (+ best-short 1e-6)) (setq ok nil))
                ((< long (- best-long 1e-6)) (setq ok T))
                ((> long (+ best-long 1e-6)) (setq ok nil))
                ((< area (- best-area 1e-6)) (setq ok T))
                ((> area (+ best-area 1e-6)) (setq ok nil))
                ((< fy (- best-y 1e-6)) (setq ok T))
                ((> fy (+ best-y 1e-6)) (setq ok nil))
                ((< fx (- best-x 1e-6)) (setq ok T))
                ((> fx (+ best-x 1e-6)) (setq ok nil))
                ((< i best-rot) (setq ok T))
                (t (setq ok nil))))
            (if ok
                (setq best (list fx fy ow oh)
                      best-short short
                      best-long long
                      best-area area
                      best-y fy
                      best-x fx
                      best-rot i)))))
    (setq i (1+ i)))
  best)

(defun composing:nest-rects (items sheet-w sheet-h gap rotate
                             / rects rec w h n i seq placed sheet-items sheets p
                             x y pw ph rot free cw ch used)
  "FFD + MaxRects 矩形嵌套：把 items ((宽 高 数量)...) 排入多张板材。"
  "返回 ((版次 (件号 x y 宽 高 旋转) ...) ...)，件号从 1 连续编号，旋转 1 表示旋转 90°。"
  "先按面积降序（FFD），每件用 MaxRects 空闲矩形 Best Short Side Fit 选位，"
  "当前板放不下时换新板继续排。"
  (setq rects nil
        seq 0)
  (foreach rec items
    (setq w (car rec)
          h (cadr rec)
          n (caddr rec))
    (if (or (not (numberp n)) (< n 1))
        (setq n 1))
    (setq i 0)
    (while (< i n)
      (setq rects (cons (list w h seq) rects)
            seq (1+ seq))
      (setq i (1+ i))))
  ;; 用序号打破面积相同件的并列，避免 vl-sort 去重导致同尺寸件丢失
  (setq rects
        (vl-sort rects
                 (function
                  (lambda (a b)
                    (if (equal (* (car a) (cadr a)) (* (car b) (cadr b)) 1e-9)
                        (< (caddr a) (caddr b))
                      (> (* (car a) (cadr a)) (* (car b) (cadr b))))))))
  (setq placed nil
        sheet-items nil
        sheets nil
        i 1
        cw (+ sheet-w gap)
        ch (+ sheet-h gap)
        free (list (list 0.0 0.0 cw ch)))
  (foreach rec rects
    (setq w (car rec)
          h (cadr rec))
    (setq p (composing:maxrects-find free w h gap rotate))
    (if (null p)
        (progn
          (if sheet-items
              (progn
                (setq sheets (append sheets (list sheet-items)))
                (setq placed nil
                      sheet-items nil
                      free (list (list 0.0 0.0 cw ch)))
                (setq p (composing:maxrects-find free w h gap rotate))))))
    (if p
        (progn
          (setq x (car p)
                y (cadr p)
                pw (caddr p)
                ph (cadddr p))
          (setq rot (if (equal pw w 1e-6) 0 1))
          (setq placed (append placed (list (list x y pw ph))))
          (setq used (list x y (+ pw gap) (+ ph gap)))
          (setq free (composing:maxrects-split free used))
          (setq sheet-items
                (append sheet-items (list (list i x y pw ph rot))))
          (setq i (1+ i)))
      (princ (strcat "\n件 ( " (rtos w 2 0) " x " (rtos h 2 0)
                     " ) 超过板材尺寸，已跳过。"))))
  (if sheet-items
      (setq sheets (append sheets (list sheet-items))))
  sheets)

(defun composing:ai-nest (items sheet-w sheet-h gap rotate)
  "AI 调用入口：FFD + MaxRects 矩形嵌套排版，无交互，失败返回 nil。
参数: items ((宽 高 数量)...)、sheet-w/sheet-h 板尺寸、gap 件间距、
      rotate T 允许旋转 90° / nil 不允许。"
  "排版结果 ((版次 (件号 x y 宽 高 旋转) ...) ...)；参数无效或无可排之件（件清单为空、或件均超过板材尺寸）时返回 nil"
  "(composing:ai-nest '((400 300 5) (600 200 3)) 1220 2440 10 T)"
  (if (not (and (listp items)
                (numberp sheet-w)
                (numberp sheet-h)
                (> sheet-w 0)
                (> sheet-h 0)))
      (progn
        (princ "\ncomposing:ai-nest 参数错误：items/板尺寸无效。")
        nil)
    (progn
      (if (or (not (numberp gap)) (< gap 0))
          (setq gap 0))
      (composing:nest-rects items sheet-w sheet-h gap rotate))))

(defun composing:sheet-box (sheet gap / item x y w h maxx maxy)
  "计算一张板的包围盒尺寸（含件间距），返回 (宽 高)。"
  (setq maxx 0.0
        maxy 0.0)
  (foreach item sheet
    (setq x (cadr item)
          y (caddr item)
          w (cadddr item)
          h (nth 4 item))
    (if (> (+ x w) maxx)
        (setq maxx (+ x w)))
    (if (> (+ y h) maxy)
        (setq maxy (+ y h))))
  (list (+ maxx gap) (+ maxy gap)))

(defun composing:ai-nest-draw (nest gap / ents off box sw sh p0 p1 rect item
                               idx x y w h cpt txth kerf free)
  "AI 调用入口：把 ai-nest 排版结果画到 CAD，无交互。
参数: nest 为 ai-nest 返回结构 ((版次 (件号 x y 宽 高 旋转) ...) ...)、gap 为件间距。
每板绘制板框矩形、各件矩形、件号文字、切缝线及余料矩形框与\"余料\"文字。"
  "返回所绘制全部图元的 ename 列表（板框矩形、件矩形、件号文字、切缝线、余料框、\"余料\"文字）；nest 为空（无板）时返回 nil。"
  "(composing:ai-nest-draw (composing:ai-nest '((400 300 5) (600 200 3)) 1220 2440 10 T) 10)"
  (if (not (numberp gap))
      (setq gap 0))
  (setq kerf (if (and (numberp composing:*nest-kerf*)
                      (> composing:*nest-kerf* 0))
                 composing:*nest-kerf*
               0.0))
  (setq ents nil off 0.0)
  (foreach sheet nest
    (setq box (composing:sheet-box sheet gap))
    (setq sw (car box) sh (cadr box))
    (setq p0 (list off 0.0 0.0) p1 (list (+ off sw) sh 0.0))
    (setq rect (entity:make-rectangle p0 p1))
    (if rect (setq ents (cons rect ents)))
    (foreach item sheet
      (setq idx (car item) x (cadr item) y (caddr item)
            w (cadddr item) h (nth 4 item))
      (setq p0 (list (+ off x) y 0.0)
            p1 (list (+ off x w) (+ y h) 0.0))
      (setq rect (entity:make-rectangle p0 p1))
      (if rect (setq ents (cons rect ents)))
      (setq cpt (list (+ off x (/ w 2.0)) (+ y (/ h 2.0)) 0.0)
            txth (max 2.0 (min 20.0 (/ (min w h) 2.0))))
      (setq rect (entity:addtext (itoa idx) cpt txth 0 22))
      (if rect (setq ents (cons rect ents)))
      (foreach rect (composing:nest-draw-cutlines off x y w h kerf)
        (setq ents (cons rect ents))))
    (setq free (composing:nest-sheet-free-rects sheet sw sh gap))
    (foreach rect (composing:nest-draw-scrap off free)
      (setq ents (cons rect ents)))
    (setq off (+ off sw gap 50.0)))
  (reverse ents))

(defun composing:nest-sheet-usage (sheet / used cnt item w h)
  "内部：统计单板已放件面积与件数，返回 (件数 已用面积)。"
  (setq used 0.0
        cnt 0)
  (foreach item sheet
    (if (and (listp item) (>= (length item) 5))
        (progn
          (setq w (nth 3 item)
                h (nth 4 item))
          (if (and (numberp w) (numberp h) (> w 0) (> h 0))
              (setq used (+ used (* 1.0 w h))
                    cnt (1+ cnt))))))
  (list cnt used))

(defun composing:ai-nest-stats (nest sheet-w sheet-h / sheet-area total-sheets
                                total-area used-area per-sheet info
                                cnt s-used s-rem s-util s-util-pct remaining util)
  "板材利用率统计（AI 入口，无交互）：根据 ai-nest 结果计算利用率与剩余面积。
   nest: ai-nest 返回结构 ((版次 (件号 x y 宽 高 旋转) ...) ...)；
   sheet-w / sheet-h: 单张板材宽度/高度（正数）。
   返回 alist：(\"sheets\" . 张数)、(\"sheet-area\" . 单板面积)、
   (\"total-area\" . 总板面积)、(\"used-area\" . 零件面积)、
   (\"remaining-area\" . 剩余面积)、(\"utilization\" . 利用率 0~1)、
   (\"utilization-percent\" . 利用率百分比)、(\"per-sheet\" . 每板明细 alist 列表)；
   nest 为空或板材尺寸无效返回 nil。
   示例: (composing:ai-nest-stats (composing:ai-nest '((400 300 5)) 1220 2440 10 T) 1220 2440)"
  "alist 或 nil"
  "(composing:ai-nest-stats (composing:ai-nest '((400 300 5)) 1220 2440 10 T) 1220 2440)"
  (if (or (not (listp nest))
          (null nest)
          (not (numberp sheet-w))
          (not (numberp sheet-h))
          (<= sheet-w 0)
          (<= sheet-h 0))
      (progn
        (princ "\ncomposing:ai-nest-stats: nest 为空或板材尺寸无效。")
        nil)
      (progn
        (setq sheet-area (* 1.0 sheet-w sheet-h)
              total-sheets 0
              used-area 0.0
              per-sheet nil)
        (foreach sheet nest
          (if (and (listp sheet) sheet)
              (progn
                (setq total-sheets (1+ total-sheets)
                      info (composing:nest-sheet-usage sheet)
                      cnt (car info)
                      s-used (cadr info)
                      s-rem (- sheet-area s-used)
                      s-util (/ s-used sheet-area)
                      s-util-pct (* 100.0 s-util)
                      used-area (+ used-area s-used)
                      per-sheet
                      (append per-sheet
                              (list
                               (list (cons "sheet" total-sheets)
                                     (cons "parts" cnt)
                                     (cons "used-area" s-used)
                                     (cons "remaining-area" s-rem)
                                     (cons "utilization" s-util)
                                     (cons "utilization-percent" s-util-pct))))))))
        (if (<= total-sheets 0)
            (progn
              (princ "\ncomposing:ai-nest-stats: 没有有效板材记录。")
              nil)
            (progn
              (setq total-area (* sheet-area total-sheets)
                    remaining (- total-area used-area)
                    util (/ used-area total-area))
              (list (cons "sheets" total-sheets)
                    (cons "sheet-area" sheet-area)
                    (cons "total-area" total-area)
                    (cons "used-area" used-area)
                    (cons "remaining-area" remaining)
                    (cons "utilization" util)
                    (cons "utilization-percent" (* 100.0 util))
                    (cons "per-sheet" per-sheet)))))))

(defun composing:unest (/ sheet-w sheet-h gap rotate ans items ss ent nums w h n
                          txt result st)
  "交互入口：矩形嵌套排版（FFD + MaxRects 算法）。输入板尺寸、间距、旋转选项与件清单。
件清单可从选中文字读取（每字含 \"宽 高 数量\" 三个数），也可手输 \"宽 高 数量\"。"
  (@::prompt "矩形嵌套排版（FFD + MaxRects）：把一组矩形件排入多张板材。")
  (setq sheet-w (getdist "\n板材宽度:"))
  (setq sheet-h (getdist "\n板材高度:"))
  (if (not (and sheet-w sheet-h (> sheet-w 0) (> sheet-h 0)))
      (progn
        (princ "\n板材尺寸无效，已取消。")
        nil)
    (progn
      (setq gap (getdist "\n件间距 <0>:"))
      (if (null gap)
          (setq gap 0))
      (initget "是 否")
      (setq ans (getkword "\n允许旋转 [是/否] <是>:"))
      (setq rotate (if (= ans "否") nil T))
      (setq items nil)
      (princ "\n选择含 \"宽 高 数量\" 的文字（回车跳过，改手输）:")
      (setq ss (ssget '((0 . "TEXT,MTEXT"))))
      (foreach ent (pickset:to-list ss)
        (setq nums (composing:str->nums (entity:getdxf ent 1)))
        (while (>= (length nums) 2)
          (setq w (nth 0 nums)
                h (nth 1 nums)
                n (if (nth 2 nums) (fix (nth 2 nums)) 1)
                nums (cdddr nums))
          (if (and (> w 0) (> h 0) (> n 0))
              (setq items (append items (list (list w h n)))))))
      (if (null items)
          (progn
            (princ "\n手输每件 \"宽 高 数量\"，回车结束:")
            (while (and (setq txt (getstring T "\n宽 高 数量:"))
                        (/= txt ""))
              (setq nums (composing:str->nums txt))
              (if (>= (length nums) 2)
                  (progn
                    (setq w (nth 0 nums)
                          h (nth 1 nums)
                          n (if (nth 2 nums) (fix (nth 2 nums)) 1))
                    (if (and (> w 0) (> h 0) (> n 0))
                        (setq items (append items (list (list w h n))))
                      (princ "\n数据无效，跳过。")))))))
      (if (null items)
          (progn
            (princ "\n没有可排版的件。")
            nil)
        (progn
          (setq result
                (composing:nest-rects items sheet-w sheet-h gap rotate))
          (command "_.UNDO" "Begin")
          (composing:ai-nest-draw result gap)
          (command "_.UNDO" "End")
          (setq st (composing:ai-nest-stats result sheet-w sheet-h))
          (princ (strcat "\n排版完成：共 " (itoa (length result))
                         " 张板材，利用率 "
                         (if st (rtos (cdr (assoc "utilization-percent" st)) 2 2) "0.00")
                         "%，剩余面积 "
                         (if st (rtos (cdr (assoc "remaining-area" st)) 2 2) "0.00")
                         "，已绘制到模型空间原点。"))
          result)))))

;;; ---------------------------------------------------------------------------
;;; 余料 / 切缝线绘制辅助
;;; composing:*nest-kerf*: 可选的切缝宽度（默认 nil/0）；切缝线按 kerf/2 外偏。
;;; ---------------------------------------------------------------------------

(defun composing:nest-draw-cutlines (off x y w h kerf / k x0 y0 x1 y1 out p q e)
  "内部：为单个矩形件绘制切缝线（按 kerf/2 外偏的 4 条直线），返回图元名列表。"
  (setq k (/ (if (and (numberp kerf) (> kerf 0)) kerf 0.0) 2.0)
        x0 (+ off x (- k))
        y0 (- y k)
        x1 (+ off x w k)
        y1 (+ y h k)
        out nil)
  (setq p (list x0 y0 0.0) q (list x1 y0 0.0))
  (setq e (entity:make-line p q))
  (if e (setq out (cons e out)))
  (setq p (list x1 y0 0.0) q (list x1 y1 0.0))
  (setq e (entity:make-line p q))
  (if e (setq out (cons e out)))
  (setq p (list x1 y1 0.0) q (list x0 y1 0.0))
  (setq e (entity:make-line p q))
  (if e (setq out (cons e out)))
  (setq p (list x0 y1 0.0) q (list x0 y0 0.0))
  (setq e (entity:make-line p q))
  (if e (setq out (cons e out)))
  (reverse out))

(defun composing:nest-sheet-free-rects (sheet sheet-w sheet-h gap
                                        / free item x y w h used)
  "内部：按 MaxRects 切分计算一张板内剩余空闲矩形列表，返回 (x y 宽 高) 列表。"
  (if (not (numberp gap))
      (setq gap 0))
  (if (and (numberp sheet-w) (numberp sheet-h)
           (> sheet-w 0) (> sheet-h 0))
      (progn
        (setq free (list (list 0.0 0.0 sheet-w sheet-h)))
        (foreach item sheet
          (if (and (listp item) (>= (length item) 5))
              (progn
                (setq x (cadr item)
                      y (caddr item)
                      w (cadddr item)
                      h (nth 4 item))
                (if (and (numberp x) (numberp y)
                         (numberp w) (numberp h)
                         (> w 0) (> h 0))
                    (progn
                      (setq used (list x y (+ w gap) (+ h gap)))
                      (setq free (composing:maxrects-split free used)))))))
        free)
      nil))

(defun composing:nest-draw-scrap (off free / out r fx fy fw fh p0 p1 rect cpt txth e)
  "内部：绘制余料标记（余料矩形框 + \"余料\" 文字），返回图元名列表。"
  (setq out nil)
  (foreach r free
    (setq fx (car r)
          fy (cadr r)
          fw (caddr r)
          fh (cadddr r))
    (if (and (numberp fx) (numberp fy) (numberp fw) (numberp fh)
             (> fw 1e-6) (> fh 1e-6))
        (progn
          (setq p0 (list (+ off fx) fy 0.0)
                p1 (list (+ off fx fw) (+ fy fh) 0.0))
          (setq rect (entity:make-rectangle p0 p1))
          (if rect
              (setq out (cons rect out)))
          (if (>= (min fw fh) 1.0)
              (progn
                (setq cpt (list (+ off fx (/ fw 2.0))
                                (+ fy (/ fh 2.0)) 0.0))
                (setq txth (max 1.0 (min 10.0 (/ (min fw fh) 4.0))))
                (setq e (entity:addtext "余料" cpt txth 0 22))
                (if e
                    (setq out (cons e out))))))))
  (reverse out))
