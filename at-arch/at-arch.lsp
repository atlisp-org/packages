;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'at-arch:first 用于 应用包 at-arch 的 第一个配置项 first 
(@:define-config '@arch:parking-blk "车位*,*车位*,机械车位*,*机械停车*,停车位*" "车位图块名(支持通配符，多个用逗号分隔)")
(@:define-config '@arch:parking-layer "*停车位*,*车位*" "车位所在图层(支持通配符，多个用逗号分隔)；用于识别命名不规范的块")
(@:define-config '@arch:parking-size "2200,3700,4600,6200" "车位识别尺寸范围：最小宽,最大宽,最小深,最大深(单位同图纸)")
(@:define-config '@arch:parking-number-order "snake" "车位编号排序：snake=按行蛇形(推荐)；也可填 xyXY 两两组合，如 Yx")
(@:define-config '@arch:parking-number-att "*NUMBER*,*编号*,*车位号*" "车位块内用于编号的属性名(支持通配符，逗号分隔多规则)")
(@:define-config '@arch:parking-row-tol 1200 "蛇形排序：同一排的 y 容差")
(@:define-config '@arch:parking-min-row 5 "蛇形排序：一行数量达到该值才换向")
(@:define-config '@arch:room-name-rule "prefix" "房间批量命名规则：prefix=前缀+序号；floor=层号-房间号")
(@:define-config '@arch:room-name-prefix "房间" "房间批量命名的默认名称前缀(prefix 规则)")
(@:define-config '@arch:room-name-floor "1" "房间批量命名的默认层号(floor 规则)")
(@:define-config '@arch:room-name-width 2 "房间批量命名的序号位数(不足补0)")
(@:define-config '@arch:w/ua
  "卧室,起居*,厨房=1/7;设计*,绘图*=1/4;办公*,会议*=1/5;复印*,档案*,*包间*=1/6;走廊,走道,楼梯*,卫*=1/10"
  "窗地比最小限值标准表：房间通配符=限值，分号分隔；限值写 1/7 或 0.2；地方标准可整串替换")

;; (@:get-config 'at-arch:first) ;; 获取配置顶的值
;; (@:set-config 'at-arch:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单 
(@:add-menus
 '(("@建筑"
    ("建筑设置" "(at-arch:setup)" )
    ("未命名房间" "(at-arch:locate-unnamed-space)" )
    ("定位房间" "(at-arch:menu-locate-space)" )
    ("房间批量命名" "(at-arch:room-rename)" )
    ("检查窗地比" "(at-arch:w/space)")
    ("选择同形房间" "(at-arch:sel-same-space)")
    ("选择同名房间" "(at-arch:sel-same-name)")
    ("显隐房间面积" "(at-arch:onoff-spacearea)")
    ("总建筑面积" "(at-arch:sum-spacearea)")
    ("面积汇总" "(at-arch:area-summary)")
    ("导出面积CSV" "(at-arch:export-space-csv)")
    )
   ("@建筑说明"
    ("公建说明" "(at-arch:insert-block \"公建说明\")")
    ("住宅说明" "(at-arch:insert-block \"住宅说明\")")
    ("防水专篇" "(at-arch:insert-block \"防水设计-专篇\")")
    ("绿建专篇" "(at-arch:insert-block \"绿建专篇\")")
    )
   ("@建筑车库"
    ("插入车位" "(at-arch:insert-parking)" )
    ("插入无障碍车位" "(at-arch:insert-accparking)" )
    ("插入机械车位" "(at-arch:insert-machineparking)" )
    ("选择车位" "(at-arch:parking-select)" )
    ("车位编号" "(at-arch:parking-numbering)" )
    )
   ("@门窗统计"
    ("门窗统计表" "(at-arch:door-window-stat)")
    )
   ))

(defun at-arch:setup (/ res)
   (setq @::tmp-search-str "@arch")
   (@::edit-config-dialog))

(defun at-arch:parking-dwgname (dwgname)
  "归一化车位图块名，缺省为标准车位。
  dwgname: 可选图块名(字符串)；nil 或空串取 \"车位\"。
  return: 图块名字符串。
  示例: (at-arch:parking-dwgname nil) => \"车位\""
  (if (and (= 'str (type dwgname)) (/= "" dwgname))
      dwgname
      "车位"))
(defun at-arch:insert-parking-block (dwgname / name)
  "插入车位类图块模板(下载+动态预览)，缺省为标准车位。
  dwgname: 图块名(传 nil 或空串取缺省 \"车位\")；也可传 \"车位-无障碍\" / \"机械车位\"。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-parking-block nil) / (at-arch:insert-parking-block \"车位-无障碍\")"
  (setq name (at-arch:parking-dwgname dwgname))
  (at-arch:insert-block name))
(defun at-arch:insert-parking ()
  "插入标准车位图块(兼容零参入口)。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-parking)"
  (at-arch:insert-parking-block "车位"))
(defun at-arch:insert-accparking ()
  "插入无障碍车位图块(委托参数化车位插入)。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-accparking)"
  (at-arch:insert-parking-block "车位-无障碍"))
(defun at-arch:insert-machineparking ()
  "插入机械车位图块(委托参数化车位插入)。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-machineparking)"
  (at-arch:insert-parking-block "机械车位"))

(defun at-arch:string-join (lst sep / s)
  "把字符串列表用 sep 连接。"
  (if lst
      (progn
        (setq s (car lst))
        (foreach x (cdr lst) (setq s (strcat s sep x)))
        s)
      ""))
(defun at-arch:parking-name-p (ent)
  "块名是否符合车位命名规则(@arch:parking-blk)。
  ent: 图元名。
  return: 符合 T，否则 nil。
  示例: (at-arch:parking-name-p (car (entsel)))"
  (and (= 'ename (type ent))
       (= "INSERT" (entity:getdxf ent 0))
       (wcmatch (strcase (block:get-effectivename ent))
                (strcase (@::get-config '@arch:parking-blk)))))
(defun at-arch:parking-layer-p (ent / pat)
  "块所在图层是否符合车位图层规则(@arch:parking-layer)。
  ent: 图元名。
  return: 符合 T，否则 nil。
  示例: (at-arch:parking-layer-p (car (entsel)))"
  (setq pat (@::get-config '@arch:parking-layer))
  (and (= 'ename (type ent))
       (= "INSERT" (entity:getdxf ent 0))
       (= 'str (type pat))
       (/= "" pat)
       (wcmatch (strcase (entity:getdxf ent 8)) (strcase pat))))
(defun at-arch:parking-geom-p (ent / b w h sw sh sz)
  "块的外形尺寸是否在车位尺寸范围内(@arch:parking-size)。
  ent: 图元名。
  return: 符合 T，否则 nil。
  说明: 用包围盒的短边当车位宽、长边当车位深，识别命名不规范的车位块。
  示例: (at-arch:parking-geom-p (car (entsel)))"
  (setq b (vl-catch-all-apply 'entity:getbox (list ent 0)))
  (if (and b (listp b) (cadr b))
      (progn
        (setq w (- (car (cadr b)) (car (car b)))
              h (- (cadr (cadr b)) (cadr (car b))))
        (setq sw (min w h)
              sh (max w h))
        (setq sz (mapcar 'atof (string:to-list (@::get-config '@arch:parking-size) ",")))
        (and (= 4 (length sz))
             (>= sw (car sz)) (<= sw (cadr sz))
             (>= sh (caddr sz)) (<= sh (cadddr sz))))))
(defun at-arch:parking-p (ent)
  "判断图元是否为车位块。
  ent: 图元名。
  return: 是车位 T，否则 nil。
  规则: 块名匹配 @arch:parking-blk；
        或 图层匹配 @arch:parking-layer 且外形尺寸在 @arch:parking-size 范围内。
  示例: (at-arch:parking-p (car (entsel)))"
  (and (= 'ename (type ent))
       (= "INSERT" (entity:getdxf ent 0))
       (or (at-arch:parking-name-p ent)
           (and (at-arch:parking-layer-p ent)
                (at-arch:parking-geom-p ent)))))
(defun at-arch:parking-type (ent / nm b w h)
  "识别车位类型：机械车位 / 无障碍车位 / 普通车位。
  ent: 车位块图元名。
  return: 类型字符串；不是车位返回 nil。
  说明: 先按块名关键字判断，再按宽度判断(宽 >= 3300 视为无障碍车位)。
  示例: (at-arch:parking-type (car (entsel))) => \"普通车位\""
  (if (at-arch:parking-p ent)
      (progn
        (setq nm (strcase (block:get-effectivename ent)))
        (cond
         ((wcmatch nm "*机械*") "机械车位")
         ((wcmatch nm "*无障碍*") "无障碍车位")
         (t
          (setq b (entity:getbox ent 0))
          (setq w (if b (min (- (car (cadr b)) (car (car b)))
                             (- (cadr (cadr b)) (cadr (car b)))) 0))
          (if (>= w 3300.0) "无障碍车位" "普通车位"))))))
(defun at-arch:parking-number-att (ent / atts hit)
  "取车位块的编号属性名。
  ent: 车位块图元名。
  return: 属性名(字符串)；没有编号属性返回 nil。
  说明: 先精确匹配 NUMBER，再按 @arch:parking-number-att 通配符查找。
  示例: (at-arch:parking-number-att (car (entsel))) => \"NUMBER\""
  (setq atts (block:get-attributes ent))
  (if atts
      (progn
        (setq hit (vl-remove-if-not '(lambda (a) (= "NUMBER" (strcase (car a)))) atts))
        (if (null hit)
            (setq hit (vl-remove-if-not
                       '(lambda (a) (wcmatch (strcase (car a))
                                             (strcase (@::get-config '@arch:parking-number-att))))
                       atts)))
        (if hit (car (car hit))))))
(defun at-arch:parking-list (sel / all pk)
  "从选择集/图元列表/全图中筛出车位块。
  sel: 选择集 / 图元列表 / nil(全图)。
  return: (车位块列表 . 非车位块数)
  示例: (at-arch:parking-list nil)"
  (setq all (cond ((null sel) (pickset:to-list (ssget "x" '((0 . "INSERT")))))
                  ((p:picksetp sel) (pickset:to-list sel))
                  ((listp sel) sel)
                  (t (list sel))))
  (setq all (vl-remove-if-not '(lambda (e) (= "INSERT" (entity:getdxf e 0))) all))
  (setq pk (vl-remove-if-not 'at-arch:parking-p all))
  (cons pk (- (length all) (length pk))))
(defun at-arch:parking-select (/ pl pk types nm hit)
  "选择图纸中所有车位块，并打印按类型的数量统计。
  return: 车位块列表；没有车位返回 nil。
  示例: (at-arch:parking-select)"
  (@::prompt "选择全部车位")
  (setq pl (at-arch:parking-list nil))
  (setq pk (car pl))
  (if pk
      (progn
        (setq types nil)
        (foreach e pk
                 (setq nm (at-arch:parking-type e))
                 (setq hit (assoc nm types))
                 (if hit
                     (setq types (subst (cons nm (1+ (cdr hit))) hit types))
                     (setq types (cons (cons nm 1) types))))
        (sssetfirst nil (pickset:from-list pk))
        (princ (strcat "\n共 " (itoa (length pk)) " 个车位："
                       (at-arch:string-join
                        (mapcar '(lambda (x) (strcat (car x) " " (itoa (cdr x))))
                                (reverse types))
                        "、")))
        pk)
      (princ (strcat "\n未找到车位块。块名规则见配置 @arch:parking-blk："
                     (@::get-config '@arch:parking-blk)))))
(defun at-arch:parking-sort-by-row (blks rowtol minrow / items rows cur cury main loose tmp dir res)
  "按行列蛇形排序车位块（本包自带实现，不依赖库函数）。
  blks: 车位块 ename 列表；rowtol: 同一排 y 容差；minrow: 成排阈值。
  return: 排序后的 ename 列表。
  说明: 按包围盒中心分行，成排的行内按 x 排序，整排后换向形成蛇形；
        零星车位排在最后，按 x 分列从左到右、列内自上而下。
  示例: (at-arch:parking-sort-by-row blks 1200 5)"
  (setq rowtol (if (numberp rowtol) rowtol 1200.0)
        minrow (if (numberp minrow) minrow 5))
  (setq items
        (mapcar
         '(lambda (x / bx p)
            (setq bx (vl-catch-all-apply 'entity:getbox (list x 0)))
            (if (and bx (listp bx) (cadr bx))
                (list x (/ (+ (car (car bx)) (car (cadr bx))) 2.0)
                      (/ (+ (cadr (car bx)) (cadr (cadr bx))) 2.0))
                (progn
                  (setq p (entity:getdxf x 10))
                  (list x (car p) (cadr p)))))
         blks))
  (setq items (vl-sort items '(lambda (a b) (> (caddr a) (caddr b)))))
  (setq rows nil cur nil cury nil)
  (foreach it items
           (if (and cur (<= (abs (- cury (caddr it))) rowtol))
               (setq cur (cons it cur))
               (progn
                 (if cur (setq rows (cons (cons cury (reverse cur)) rows)))
                 (setq cur (list it)
                       cury (caddr it)))))
  (if cur (setq rows (cons (cons cury (reverse cur)) rows)))
  (setq rows (reverse rows))
  (setq main nil
        loose nil)
  (foreach r rows
           (if (>= (length (cdr r)) minrow)
               (setq main (cons r main))
               (setq loose (append loose (cdr r)))))
  (setq main (vl-sort main '(lambda (a b) (> (car a) (car b)))))
  (setq dir 1
        res nil)
  (foreach r main
           (setq cur (vl-sort (cdr r) '(lambda (a b) (< (cadr a) (cadr b)))))
           (if (= dir -1) (setq cur (reverse cur)))
           (setq res (append res (mapcar 'car cur)))
           (setq dir (- dir)))
  (setq tmp nil)
  (foreach it loose
           (setq tmp (cons (list (fix (/ (+ (cadr it) 50.0) 100.0))
                                 (- (caddr it))
                                 (car it))
                           tmp)))
  (setq tmp (vl-sort tmp
                     '(lambda (a b)
                        (if (= (car a) (car b))
                            (< (cadr a) (cadr b))
                            (< (car a) (car b))))))
  (append res (mapcar 'caddr tmp)))
(defun at-arch:parking-number (sel start / pl blks miss atts order n res pat)
  "给车位块按配置顺序写编号（无交互、不弹窗）。
  sel: 选择集 / 图元列表 / nil(全图)；start: 起始号(缺省 1)。
  说明: 排序按 @arch:parking-number-order（snake=按行蛇形，或 xyXY 组合）；
        没有编号属性的车位会被跳过并提示，且不占用号码。
  return: 实际编号的车位块列表(按编号顺序)。
  示例: (at-arch:parking-number nil 1)"
  (setq pl (at-arch:parking-list sel))
  (setq blks (car pl))
  (setq pat (@::get-config '@arch:parking-number-att))
  (setq miss (vl-remove-if 'at-arch:parking-number-att blks))
  (if miss
      (princ (strcat "\n[车位编号] 已跳过 " (itoa (length miss))
                     " 个没有编号属性(" pat ")的车位块。")))
  (setq blks (vl-remove-if '(lambda (e) (null (at-arch:parking-number-att e))) blks))
  (setq order (@::get-config '@arch:parking-number-order))
  (setq blks (if (member (strcase order) '("SNAKE" "S" "蛇形"))
                 (at-arch:parking-sort-by-row blks
                                             (@::get-config '@arch:parking-row-tol)
                                             (@::get-config '@arch:parking-min-row))
                 (pickset:sort-by-box blks order (mapcar '@::scale '(8 8)))))
  (setq n (if start start 1)
        res nil)
  (foreach e blks
           (setq atts (vl-remove-if-not
                       '(lambda (a) (wcmatch (strcase (car a)) (strcase pat)))
                       (block:get-attributes e)))
           (foreach a atts
                    (block:set-attributes e (list (cons (car a) (itoa n)))))
           (setq res (cons e res))
           (setq n (1+ n)))
  (reverse res))
(defun at-arch:ai-parking-number (start sel)
  "AI 调用入口：车位块按蛇形顺序连续编号，无交互、不弹窗。
  start: 起始号(缺省 1)。
  sel: 选择集 / 图元列表；**全图传 nil**（AutoLISP 实参不可省略）。
  return: 编号后的车位块列表(按编号顺序)；未找到车位返回 nil。
  说明: 块名规则见 @arch:parking-blk，编号属性见 @arch:parking-number-att，
        排序见 @arch:parking-number-order（默认 snake）。
  示例: (at-arch:ai-parking-number 1 nil)
        (at-arch:ai-parking-number 101 (ssget))"
  (at-arch:parking-number sel start))
(defun at-arch:parking-numbering (/ sel pl start res end)
  "车位编号：框选车位后按蛇形顺序连续编号（不选则全图）。"
  (@::prompt "车位编号：框选车位（不选则全图）")
  (setq sel (ssget '((0 . "INSERT"))))
  (setq pl (at-arch:parking-list sel))
  (cond
   ((null (car pl))
    (princ (strcat "\n未找到车位块。块名规则见配置 @arch:parking-blk："
                   (@::get-config '@arch:parking-blk))))
   (t
    (if (null *at-arch:parking-curr*) (setq *at-arch:parking-curr* 0))
    (setq start (getint (strcat "请输入起始号<" (itoa (1+ *at-arch:parking-curr*)) ">:")))
    (if (null start) (setq start (1+ *at-arch:parking-curr*)))
    (setq res (at-arch:parking-number (car pl) start))
    (if res
        (progn
          (setq end (+ start (1- (length res))))
          (setq *at-arch:parking-curr* end)
          (sssetfirst nil (pickset:from-list res))
          (princ (strcat "\n已编号 " (itoa (length res)) " 个车位：" (itoa start) "–" (itoa end))))
        (princ "\n没有可编号的车位（缺少编号属性）。"))))
  (princ))
;;; ============================================================
;;; F1 房间批量命名（TCH_SPACE 组码 1 名称 / 组码 2 编号）
;;; ============================================================
(defun at-arch:room-pad (n width / s)
  "把序号 n 按 width 位补零成字符串。
  示例: (at-arch:room-pad 5 2) => \"05\""
  (setq s (itoa (if (numberp n) (fix n) 0)))
  (while (< (strlen s) width)
    (setq s (strcat "0" s)))
  s)
(defun at-arch:room-name-by-rule (rule prefix n floor width / key seq nm cd)
  "按规则生成房间名称与编号，返回 (名称 . 编号)；未知规则返回 nil。
  rule: \"prefix\" 前缀+序号；\"floor\" 层号-房间号。
  prefix: 名称前缀(可为空串)；n: 序号；floor: 层号；width: 序号位数。
  示例: (at-arch:room-name-by-rule \"prefix\" \"办公室\" 3 \"1\" 2)
        => (\"办公室03\" . \"03\")"
  (setq key (strcase (if (stringp rule) rule "prefix")))
  (setq seq (at-arch:room-pad n (if (and (numberp width) (> width 0)) (fix width) 2)))
  (setq prefix (if (stringp prefix) prefix ""))
  (setq floor (if (and (stringp floor) (/= floor "")) floor "1"))
  (cond
   ((member key '("PREFIX" "P" "前缀" "前缀+序号"))
    (setq nm (strcat prefix seq)
          cd seq)
    (cons nm cd))
   ((member key '("FLOOR" "F" "层号" "层号-房间号"))
    (setq cd (strcat floor "-" seq)
          nm (if (/= prefix "") (strcat prefix seq) cd))
    (cons nm cd))
   (t nil)))
(defun at-arch:space-list (sel / all)
  "从选择集/图元列表/全图中筛出 TCH_SPACE 房间。
  sel: 选择集 / 图元列表 / nil(全图)。
  示例: (at-arch:space-list nil)"
  (setq all (cond ((null sel) (pickset:to-list (ssget "x" '((0 . "TCH_SPACE")))))
                  ((p:picksetp sel) (pickset:to-list sel))
                  ((listp sel) sel)
                  (t (list sel))))
  (vl-remove-if-not
   (function (lambda (e) (= "TCH_SPACE" (entity:getdxf e 0))))
   all))
(defun at-arch:space-sort (spaces)
  "按行列蛇形排序房间图元（复用本包车位排序逻辑，保证编号顺序稳定）。
  示例: (at-arch:space-sort (at-arch:space-list nil))"
  (at-arch:parking-sort-by-row spaces
                               (@::get-config '@arch:parking-row-tol)
                               (@::get-config '@arch:parking-min-row)))
(defun at-arch:space-dxf (ent code / r)
  "内部：安全读取图元 DXF 组码（统一容错），失败返回 nil。
ent: 图元名；code: 组码。
return: 组码值或 nil。
示例: (at-arch:space-dxf (car (entsel)) 1)"
  "组码值或 nil"
  "(at-arch:space-dxf ent 1)"
  (if (= 'ename (type ent))
      (progn
        (setq r (vl-catch-all-apply 'entity:getdxf (list ent code)))
        (if (not (vl-catch-all-error-p r)) r))))

(defun at-arch:space-prop (ent prop / obj r)
  "内部：读取 TCH_SPACE 的 VLA 属性（统一容错），失败返回 nil。
ent: 图元名；prop: 属性符号（'name/'code/'useArea/'ExtWinArea）。
return: 属性值或 nil。
示例: (at-arch:space-prop (car (entsel)) 'useArea)"
  "属性值或 nil"
  "(at-arch:space-prop ent 'useArea)"
  (if (= 'ename (type ent))
      (progn
        (setq obj (vl-catch-all-apply 'e2o (list ent)))
        (if (and obj (not (vl-catch-all-error-p obj)))
            (progn
              (setq r (vl-catch-all-apply 'vlax-get-property (list obj prop)))
              (if (not (vl-catch-all-error-p r)) r))))))

(defun at-arch:space-area-value (v)
  "内部：把房间面积字段规范为实数，无法转换返回 nil。
示例: (at-arch:space-area-value \"3.5\") => 3.5"
  "实数或 nil"
  "(at-arch:space-area-value 3.5)"
  (cond
    ((numberp v) (float v))
    ((and (stringp v) (/= v "")) (atof v))
    (t nil)))

(defun at-arch:space-info (ent / v name code use win)
  "读取 TCH_SPACE 房间字段并统一容错，返回 alist。
ent: 图元名（TCH_SPACE）。
return: alist：\"code\" 编号 / \"name\" 名称 / \"useArea\" 使用面积 /
        \"ExtWinArea\" 外窗面积；非 ename 返回 nil，单字段失败为 nil。
说明: 文本字段优先 DXF 组码 2/1，缺失时回退 VLA 属性 code/name；
      面积字段读 VLA 属性 useArea/ExtWinArea，useArea 缺失回退 DXF 组码 41。
示例: (at-arch:space-info (car (at-arch:space-list nil)))"
  "alist 或 nil"
  "(at-arch:space-info ent)"
  (if (not (= 'ename (type ent)))
      nil
      (progn
        (setq v (at-arch:space-dxf ent 1))
        (if (or (null v) (= v ""))
            (setq v (at-arch:space-prop ent 'name)))
        (setq name (cond ((stringp v) v)
                         ((numberp v) (vl-princ-to-string v))))
        (setq v (at-arch:space-dxf ent 2))
        (if (or (null v) (= v ""))
            (setq v (at-arch:space-prop ent 'code)))
        (setq code (cond ((stringp v) v)
                         ((numberp v) (vl-princ-to-string v))))
        (setq use (at-arch:space-area-value (at-arch:space-prop ent 'useArea)))
        (if (null use)
            (setq use (at-arch:space-area-value (at-arch:space-dxf ent 41))))
        (setq win (at-arch:space-area-value (at-arch:space-prop ent 'ExtWinArea)))
        (list (cons "code" code)
              (cons "name" name)
              (cons "useArea" use)
              (cons "ExtWinArea" win)))))

(defun at-arch:space-get (ent code / info v)
  "读取 TCH_SPACE 字段：code=1 名称，code=2 编号；失败返回 nil。
  示例: (at-arch:space-get (car (at-arch:space-list nil)) 1)"
  (setq info (at-arch:space-info ent)
        v (cdr (assoc (if (= code 1) "name" "code") info)))
  (if (stringp v) v))
(defun at-arch:space-put (ent code val / prop obj dxf ok)
  "写 TCH_SPACE 组码 1(名称)/2(编号)：先试 ActiveX 属性，失败回退 entmod。
  返回写入后的值，失败返回 nil。
  示例: (at-arch:space-put ent 1 \"办公室01\")"
  (setq prop (if (= code 1) 'name 'code))
  (setq obj (vl-catch-all-apply 'e2o (list ent)))
  (if (not (vl-catch-all-error-p obj))
      (vl-catch-all-apply 'vlax-put (list obj prop val)))
  (if (not (equal (at-arch:space-get ent code) val))
      (progn
        (setq dxf (entget ent '("*")))
        (if (assoc code dxf)
            (setq dxf (subst (cons code val) (assoc code dxf) dxf))
            (setq dxf (append dxf (list (cons code val)))))
        (setq ok (vl-catch-all-apply 'entmod (list dxf)))
        (if (and (not (vl-catch-all-error-p ok)) ok)
            (vl-catch-all-apply 'entupd (list ent)))))
  (if (equal (at-arch:space-get ent code) val) val))
(defun at-arch:room-batch-rename (sel rule prefix start floor width /
                                  spaces n res nm cd pair skip oldnm oldcd)
  "批量命名 TCH_SPACE 房间：写组码 1(名称)和组码 2(编号)。
  sel: 选择集/图元列表/nil(全图 TCH_SPACE)。
  rule: \"prefix\"(前缀+序号) 或 \"floor\"(层号-房间号)，nil 取配置 @arch:room-name-rule。
  prefix/floor/width/start: 缺省取配置或 1/2。
  return: 已命名房间图元列表(按编号顺序)；无房间或规则错误返回 nil。
  说明: 跳过名称含“建筑面积”的面积统计对象；写入失败时回退 entmod 并恢复原名。
  示例: (at-arch:room-batch-rename nil \"prefix\" \"办公室\" 1 nil 2)"
  (setq rule (if (and (stringp rule) (/= rule ""))
                 rule (@::get-config '@arch:room-name-rule)))
  (setq prefix (if (stringp prefix) prefix (@::get-config '@arch:room-name-prefix)))
  (setq floor (if (and (stringp floor) (/= floor ""))
                  floor (@::get-config '@arch:room-name-floor)))
  (setq width (if (and (numberp width) (> width 0))
                  (fix width) (@::get-config '@arch:room-name-width)))
  (if (not (numberp width)) (setq width 2))
  (setq n (if (and (numberp start) (> start 0)) (fix start) 1))
  (cond
   ((null (at-arch:room-name-by-rule rule prefix n floor width))
    (princ (strcat "\n[房间命名] 未知规则: " (if (stringp rule) rule "")))
    nil)
   (t
    (setq spaces (at-arch:space-sort (at-arch:space-list sel))
          res nil
          skip 0)
    (foreach e spaces
      (setq nm (at-arch:space-get e 1))
      (if (and (stringp nm) (vl-string-search "建筑面积" nm))
          (setq skip (1+ skip))
          (progn
            (setq pair (at-arch:room-name-by-rule rule prefix n floor width)
                  cd (cdr pair)
                  nm (car pair)
                  oldnm (at-arch:space-get e 1)
                  oldcd (at-arch:space-get e 2))
            (if (and (at-arch:space-put e 1 nm)
                     (at-arch:space-put e 2 cd))
                (progn
                  (setq res (cons e res))
                  (setq n (1+ n)))
                (progn
                  (if (stringp oldnm) (at-arch:space-put e 1 oldnm))
                  (if (stringp oldcd) (at-arch:space-put e 2 oldcd)))))))
    (if (> skip 0)
        (princ (strcat "\n[房间命名] 已跳过 " (itoa skip) " 个面积统计对象。")))
    (reverse res))))
(defun at-arch:ai-room-rename (sel rule prefix start floor width)
  "AI 调用入口：批量命名 TCH_SPACE 房间(组码1名称/组码2编号)，无交互、不弹窗。
  sel: 选择集/图元列表；全图传 nil。rule: \"prefix\"/\"floor\"，nil 取配置。
  prefix/start/floor/width: 缺省传 nil 取默认。
  return: 已命名房间图元列表；无房间或规则错误返回 nil。
  示例: (at-arch:ai-room-rename nil \"prefix\" \"办公室\" 1 nil 2)
        (at-arch:ai-room-rename nil \"floor\" \"\" 1 \"3\" 2)"
  (at-arch:room-batch-rename sel rule prefix start floor width))
(defun at-arch:room-rename (/ sel rule prefix start floor width res)
  "房间批量命名：框选房间(不选=全图)后按规则写名称/编号。"
  (@::help '("批量命名天正房间 TCH_SPACE：写组码1(名称)和组码2(编号)。"
             "规则 prefix=前缀+序号；floor=层号-房间号。"))
  (@::prompt "请选择要命名的房间（不选则全图）:")
  (setq sel (ssget '((0 . "TCH_SPACE"))))
  (setq rule (getstring (strcat "\n命名规则 prefix(前缀+序号)/floor(层号-房间号) <"
                                (@::get-config '@arch:room-name-rule) ">: ")))
  (if (= "" rule) (setq rule (@::get-config '@arch:room-name-rule)))
  (if (member (strcase rule) '("PREFIX" "P" "前缀" "前缀+序号"))
      (progn
        (setq prefix (getstring (strcat "\n名称前缀 <"
                                        (@::get-config '@arch:room-name-prefix) ">: ")))
        (if (= "" prefix) (setq prefix (@::get-config '@arch:room-name-prefix))))
    (progn
      (setq floor (getstring (strcat "\n层号 <"
                                     (@::get-config '@arch:room-name-floor) ">: ")))
      (if (= "" floor) (setq floor (@::get-config '@arch:room-name-floor)))))
  (setq start (getint "\n起始序号 <1>: "))
  (setq width (getint (strcat "\n序号位数 <"
                              (itoa (@::get-config '@arch:room-name-width)) ">: ")))
  (setq res (at-arch:room-batch-rename sel rule prefix start floor width))
  (if res
      (princ (strcat "\n已命名 " (itoa (length res)) " 个房间。"))
    (princ "\n没有可命名的房间。"))
  (princ))
(defun at-arch:locate-unnamed-space (/ spaces)
  (if (setq spaces (ssget "x" '((0 . "TCH_SPACE")(1 . "房间"))))
      (if(setq corner (entity:getbox (ssname spaces 0) 100))
	 (command "zoom" "w" (car corner) (cadr corner)))
      (@::prompt "没有发现未命名房间。")
      ))
(defun at-arch:locate-space (code / spaces other)
  "按房间编号(数字查组码2)或名称(查组码1)定位 TCH_SPACE，未命中时回退另一组码。
  示例: (at-arch:locate-space \"1-01\") / (at-arch:locate-space \"*办公室*\")"
  (if (string:numberp  code)
      (setq spaces (ssget "x" (list '(0 . "TCH_SPACE")(cons 2 code)))
            other 1)
      (setq spaces (ssget "x" (list '(0 . "TCH_SPACE")
				    (cons 1 code)))
            other 2))
  (if (null spaces)
      (setq spaces (ssget "x" (list '(0 . "TCH_SPACE") (cons other code)))))
  (if spaces
      (progn 
	(if(setq corner (entity:getbox (ssname spaces 0) 100))
	    (command "zoom" "w" (car corner) (cadr corner)))
	(princ (strcat "选中房间的总净面积："
		       (rtos (apply '+
				    (mapcar
			       '(lambda(x)
				  (entity:getdxf x 41))
			       (pickset:to-list spaces)))
			     2 3)
		       ))
	(sssetfirst nil spaces))
      (@::prompt "没有发现编号房间。")
      ))

(defun at-arch:menu-locate-space()
  (@::help '("当输入数字时以按定位。"
	     "当输入非数字时，按名称定位，支持*号通配符，如 *井，*电梯* 等 。"))
  (at-arch:locate-space (getstring "请输入房间编号或名称:")))
;;; ============================================================
;;; 报告公共：数值转换 / CSV 输出
;;; ============================================================
(defun at-arch:num-or-zero (v)
  "内部：把数值或数字字符串转为实数，其它返回 0.0。"
  "实数"
  "(at-arch:num-or-zero \"3.5\") => 3.5"
  (cond
    ((numberp v) (float v))
    ((and (stringp v) (/= v "")) (atof v))
    (t 0.0)))

(defun at-arch:csv-cell (v / s i out c)
  "内部：把值转成 CSV 字段，含逗号/引号/换行时加双引号并转义引号。"
  "字符串"
  "(at-arch:csv-cell \"a,b\")"
  (setq s (cond ((null v) "")
                ((stringp v) v)
                ((numberp v) (rtos v 2 3))
                (t (vl-princ-to-string v))))
  (if (or (vl-string-search "," s)
          (vl-string-search "\"" s)
          (vl-string-search "\n" s))
      (progn
        (setq out "\""
              i 1)
        (while (<= i (strlen s))
          (setq c (substr s i 1))
          (if (= c "\"")
              (setq out (strcat out "\"\""))
            (setq out (strcat out c)))
          (setq i (1+ i)))
        (strcat out "\""))
    s))

(defun at-arch:write-csv (file rows / fp row line)
  "内部：把二维表 rows 写成 CSV 文件 file，成功返回 T，失败返回 nil。"
  "T 或 nil"
  "(at-arch:write-csv \"/tmp/a.csv\" '((\"a\" \"b\")))"
  (if (and (stringp file) (/= file "")
           (setq fp (open file "w")))
      (progn
        (foreach row rows
          (if row
              (progn
                (setq line (at-arch:csv-cell (car row)))
                (foreach cell (cdr row)
                  (setq line (strcat line "," (at-arch:csv-cell cell))))
                (write-line line fp))))
        (close fp)
        T)))

(defun at-arch:trim-num (s)
  "内部：去掉小数字符串末尾多余的 0 和小数点。"
  "字符串"
  "(at-arch:trim-num \"3.600\") => \"3.6\""
  (if (and (stringp s) (vl-string-search "." s))
      (progn
        (while (and (> (strlen s) 0)
                    (= "0" (substr s (strlen s) 1)))
          (setq s (substr s 1 (1- (strlen s)))))
        (if (and (> (strlen s) 0)
                 (= "." (substr s (strlen s) 1)))
            (setq s (substr s 1 (1- (strlen s)))))
        s)
    s))

;;; ============================================================
;;; F3 窗地比报告出图
;;; ============================================================
;;; ------------------------------------------------------------
;;; I3 窗地比标准表配置化（@arch:w/ua）
;;; ------------------------------------------------------------
(defun at-arch:w/ua-split (s / res cur i n c)
  "内部：按分号/换行拆分窗地比标准表字符串。"
  "字符串列表"
  "(at-arch:w/ua-split \"办公*=1/5;走廊=1/10\")"
  (setq res nil cur "" i 1 n (strlen s))
  (while (<= i n)
    (setq c (substr s i 1))
    (if (or (= c ";") (= c "\n"))
        (progn (setq res (cons cur res) cur ""))
      (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (setq res (cons cur res))
  (reverse res))

(defun at-arch:w/ua-ratio (s / p a b)
  "解析窗地比限值，支持分数 \"1/7\" 与小数 \"0.2\"，无效返回 nil。"
  "正实数或 nil"
  "(at-arch:w/ua-ratio \"1/7\") => 0.142857"
  (cond
    ((numberp s) (if (> s 0.0) (float s) nil))
    ((and (stringp s) (/= "" (setq s (vl-string-trim " \t" s))))
     (if (setq p (vl-string-search "/" s))
         (progn
           (setq a (atof (vl-string-trim " \t" (substr s 1 p)))
                 b (atof (vl-string-trim " \t" (substr s (+ p 2)))))
           (if (and (> a 0.0) (> b 0.0)) (/ a b) nil))
       (progn
         (setq a (atof s))
         (if (> a 0.0) a nil))))
    (t nil)))

(defun at-arch:w/ua-parse (spec / out line pos pat rat)
  "解析窗地比标准表：字符串每项 通配符=限值（分号/换行分隔），也兼容 alist。
return: ((通配符 . 限值) ...) 或 nil（无有效项）。"
  "alist 或 nil"
  "(at-arch:w/ua-parse \"办公*=1/5;走廊=1/10\")"
  (cond
    ((null spec) nil)
    ((listp spec)
     (foreach x spec
       (if (and (consp x)
                (stringp (car x))
                (/= "" (vl-string-trim " \t" (car x)))
                (numberp (cdr x))
                (> (cdr x) 0.0))
           (setq out (cons (cons (vl-string-trim " \t" (car x))
                                 (float (cdr x)))
                           out))))
     (reverse out))
    ((stringp spec)
     (foreach ln (at-arch:w/ua-split spec)
       (setq line (vl-string-trim " \t\r\n" ln))
       (if (/= "" line)
           (progn
             (setq pos (vl-string-search "=" line))
             (if (null pos) (setq pos (vl-string-search ":" line)))
             (if pos
                 (progn
                   (setq pat (vl-string-trim " \t" (substr line 1 pos))
                         rat (at-arch:w/ua-ratio (substr line (+ pos 2))))
                   (if (and (/= "" pat) rat)
                       (setq out (cons (cons pat rat) out))))))))
     (reverse out))
    (t nil)))

(defun at-arch:w/ua-format (rules / parts x)
  "把窗地比标准表 alist 序列化为配置字符串（分号分隔），无效项忽略。"
  "字符串"
  "(at-arch:w/ua-format '((\"办公*\" . 0.2)))"
  (setq parts nil)
  (foreach x rules
    (if (and (consp x) (stringp (car x)) (/= "" (car x))
             (numberp (cdr x)) (> (cdr x) 0.0))
        (setq parts (cons (strcat (car x) "=" (rtos (cdr x) 2 6)) parts))))
  (at-arch:string-join (reverse parts) ";"))

(defun at-arch:w/ua-rules (/ spec parsed)
  "取当前窗地比标准表：优先配置 @arch:w/ua，非法回退默认表。
兼容旧接口：外部直接改写全局 at-arch:w/ua 时沿用该值。"
  "alist ((通配符 . 限值) ...)"
  "(at-arch:w/ua-rules)"
  (setq spec (@::get-config '@arch:w/ua)
        parsed (at-arch:w/ua-parse spec))
  (cond
    ((null parsed)
     (setq at-arch:*w/ua-last-spec* spec))
    ((not (equal spec at-arch:*w/ua-last-spec*))
     (setq at-arch:*w/ua-last-spec* spec
           at-arch:*w/ua-cache* parsed
           at-arch:w/ua parsed))
    ((and (listp at-arch:w/ua)
          at-arch:w/ua
          (not (equal at-arch:w/ua at-arch:*w/ua-cache*)))
     (setq at-arch:*w/ua-cache* at-arch:w/ua)))
  (cond
    ((and (listp at-arch:w/ua) at-arch:w/ua) at-arch:w/ua)
    (t at-arch:*w/ua-default*)))

(defun at-arch:w/ua-set (spec / parsed spec-str)
  "替换窗地比标准表（写入配置 @arch:w/ua 并同步全局表），无效输入不修改。
spec: 字符串（通配符=限值，分号分隔）或 alist。
return: 解析后的 alist；无效返回 nil。"
  "alist 或 nil"
  "(at-arch:w/ua-set \"办公*=1/4;走廊=1/12\")"
  (setq parsed (at-arch:w/ua-parse spec))
  (if parsed
      (progn
        (setq spec-str (if (stringp spec) spec (at-arch:w/ua-format parsed)))
        (@::set-config '@arch:w/ua spec-str)
        (setq at-arch:*w/ua-last-spec* (@::get-config '@arch:w/ua)
              at-arch:*w/ua-cache* parsed
              at-arch:w/ua parsed)
        parsed)
    nil))

(defun at-arch:w/ua-limit (name / w/ua i hit pat)
  "返回房间名称对应的最小窗地比限值，未匹配返回 nil。"
  "实数或 nil"
  "(at-arch:w/ua-limit \"办公室\") => 0.2"
  (setq w/ua (at-arch:w/ua-rules)
        i 0
        hit nil)
  (if (stringp name)
      (while (and (null hit) (nth i w/ua))
        (setq pat (car (nth i w/ua)))
        (if (wcmatch name pat)
            (setq hit (cdr (nth i w/ua))))
        (setq i (1+ i))))
  hit)

(defun at-arch:w/ua-result (code name ewa ua / win flo ratio lim ok)
  "计算单房间窗地比结果 alist（窗地比/限值/判定）。
code/name: 房间编号/名称；ewa/ua: 外窗面积/地面面积。"
  "alist：code/name/window/floor/ratio/limit/ok/verdict"
  "(at-arch:w/ua-result \"01\" \"办公室\" 3.0 10.0)"
  (setq code (if (stringp code) code "")
        name (if (stringp name) name "")
        win (at-arch:num-or-zero ewa)
        flo (at-arch:num-or-zero ua)
        ratio (if (> flo 0.0) (/ win flo) 0.0)
        lim (at-arch:w/ua-limit name)
        ok (at-arch:check-w/ua name ratio))
  (list (cons "code" code)
        (cons "name" name)
        (cons "window" win)
        (cons "floor" flo)
        (cons "ratio" ratio)
        (cons "limit" lim)
        (cons "ok" ok)
        (cons "verdict" (if ok "合规" "不合规"))))

(defun at-arch:w/space-spaces (sel / all)
  "内部：取 TCH_SPACE 且图层为 SPACE 的房间（与 w/space 选择规则一致）。"
  "ename 列表或 nil"
  "(at-arch:w/space-spaces nil)"
  (setq all (at-arch:space-list sel))
  (vl-remove-if-not
   (function (lambda (e) (= "SPACE" (strcase (entity:getdxf e 8)))))
   all))

(defun at-arch:w/space-data (spaces / e res info r)
  "内部：读取房间并计算窗地比结果，返回 alist 列表（含 entity）。"
  "alist 列表或 nil"
  "(at-arch:w/space-data (at-arch:w/space-spaces nil))"
  (setq res nil)
  (foreach e spaces
    (setq info (at-arch:space-info e)
          r (at-arch:w/ua-result (cdr (assoc "code" info))
                                 (cdr (assoc "name" info))
                                 (cdr (assoc "ExtWinArea" info))
                                 (cdr (assoc "useArea" info))))
    (setq res (cons (cons (cons "entity" e) r) res)))
  (reverse res))

(defun at-arch:w/space-table-rows (results / rows r)
  "内部：窗地比结果转 table:make 数据矩阵（不含表头）。"
  "二维表"
  "(at-arch:w/space-table-rows (at-arch:w/space-data nil))"
  (setq rows nil)
  (foreach r results
    (setq rows
          (cons (list (cdr (assoc "code" r))
                      (cdr (assoc "name" r))
                      (rtos (cdr (assoc "window" r)) 2 2)
                      (rtos (cdr (assoc "floor" r)) 2 2)
                      (rtos (cdr (assoc "ratio" r)) 2 3)
                      (cdr (assoc "verdict" r)))
                rows)))
  (reverse rows))

(defun at-arch:w/space-bad-results (results / res r)
  "内部：筛选不合规房间结果。"
  "alist 列表或 nil"
  "(at-arch:w/space-bad-results nil)"
  (setq res nil)
  (foreach r results
    (if (null (cdr (assoc "ok" r)))
        (setq res (cons r res))))
  (reverse res))

(defun at-arch:w/space-csv-rows (results / header out r)
  "内部：窗地比结果转 CSV 行（含表头）。"
  "二维表"
  "(at-arch:w/space-csv-rows nil)"
  (setq header (list "房间编号" "房间名称" "外窗面积" "地面面积" "窗地比" "合规性")
        out nil)
  (foreach r results
    (setq out
          (cons (list (cdr (assoc "code" r))
                      (cdr (assoc "name" r))
                      (rtos (cdr (assoc "window" r)) 2 2)
                      (rtos (cdr (assoc "floor" r)) 2 2)
                      (rtos (cdr (assoc "ratio" r)) 2 3)
                      (cdr (assoc "verdict" r)))
                out)))
  (append (list header) (reverse out)))

(defun at-arch:w/space-mark (results color / bad r e)
  "内部：按结果给房间上色（不合规用 color，合规回 ByLayer），返回不合规数。"
  "整数"
  "(at-arch:w/space-mark nil 12)"
  (setq bad 0)
  (foreach r results
    (setq e (cdr (assoc "entity" r)))
    (if (null (cdr (assoc "ok" r)))
        (progn
          (setq bad (1+ bad))
          (if (and (numberp color) (> color 0) e)
              (at-arch:energy-set-color e color)))
      (if e (at-arch:energy-set-color e 256))))
  bad)

(defun at-arch:w/space-report (results pt csvfile / bad table csv)
  "内部：由窗地比结果生成 ACAD_TABLE 与不合规清单 CSV，返回报告 alist。"
  "alist：results/bad/table/csv"
  "(at-arch:w/space-report nil '(0 0 0) nil)"
  (setq bad (length (at-arch:w/space-bad-results results))
        table nil
        csv nil)
  (if (and results pt)
      (setq table (table:make
                   pt
                   "窗地比核查表"
                   (list "房间编号" "房间名称" "外窗面积" "地面面积" "窗地比" "合规性")
                   (at-arch:w/space-table-rows results))))
  (if (and (stringp csvfile) (/= csvfile ""))
      (if (at-arch:write-csv
           csvfile
           (at-arch:w/space-csv-rows (at-arch:w/space-bad-results results)))
          (setq csv csvfile)))
  (list (cons "results" results)
        (cons "bad" bad)
        (cons "table" table)
        (cons "csv" csv)))

(defun at-arch:ai-window-floor-report (sel pt csvfile / spaces results)
  "AI 入口：窗地比检查并输出报告（ACAD_TABLE + 不合规清单 CSV），无交互、不弹框。
sel: 选择集/图元列表/nil(全图)，仅取 SPACE 图层的 TCH_SPACE；
pt: 表格插入点(nil 不出表)；csvfile: 不合规清单路径(nil 不写文件)。"
  "alist：results/bad/table/csv；无房间返回 nil"
  "(at-arch:ai-window-floor-report nil '(0 0 0) nil)"
  (setq spaces (at-arch:w/space-spaces sel))
  (if spaces
      (progn
        (setq results (at-arch:w/space-data spaces))
        (at-arch:w/space-report results pt csvfile))))

(defun at-arch:w/space (/ spaces results bad pt filepath report)
  "窗地比检查：TCH_SPACE(层 SPACE) 判定，不合规标红并生成核查表与 CSV。"
  (@::help '("检查窗地比,将不满足要求的房间标红，并生成窗地比核查表与不合规清单 CSV。"
             "天正房间信息不会自动更新，当更改窗户型号后，需重新执行搜索房间功能。"))
  (if (setq spaces (ssget '((0 . "TCH_SPACE")(8 . "SPACE"))))
      (progn
        (setq results (at-arch:w/space-data (pickset:to-list spaces)))
        (setq bad (at-arch:w/space-mark results 12))
        (princ (strcat "\n窗地比检查完成：共 " (itoa (length results))
                       " 个房间，不合规 " (itoa bad) " 个。"))
        (setq pt (getpoint "\n请选择窗地比核查表插入点: "))
        (setq filepath (getfiled "保存不合规房间清单" "" "csv" 1))
        (setq report (at-arch:w/space-report results pt filepath))
        (if (cdr (assoc "table" report))
            (princ "\n已生成窗地比核查表。"))
        (if (cdr (assoc "csv" report))
            (@:prompt (strcat "不合规清单已导出到: " (cdr (assoc "csv" report))))
          (if filepath (@:prompt "不合规清单 CSV 导出失败。")))
        report)
    (progn (@::prompt "未选择 SPACE 图层上的 TCH_SPACE 房间。") nil))
  (princ))

(setq at-arch:*w/ua-default*
      (list (cons "卧室,起居*,厨房"  (/ 1.0 7.0))
            (cons "设计*,绘图*" (/ 1 4.0))
            (cons "办公*,会议*" (/ 1 5.0))
            (cons "复印*,档案*,*包间*" (/ 1 6.0))
            (cons "走廊,走道,楼梯*,卫*" (/ 1 10.0))))
(setq at-arch:*w/ua-last-spec* nil
      at-arch:*w/ua-cache* at-arch:*w/ua-default*
      at-arch:w/ua at-arch:*w/ua-default*)
(setq at-arch:w/ua (at-arch:w/ua-rules))
(defun at-arch:check-w/ua (name res / lim)
  (setq lim (at-arch:w/ua-limit name))
  (if lim (< lim res) t))
(defun at-arch:sel-same-space (/ ent1 s1 filters)
  (@::help "选择相同面积的房间")
  (@:prompt "请点选一个图形:")
  (setq ent1 (car (pickset:to-list(ssget ":E:S" '((0 . "TCH_SPACE"))))))
  (setq filters (list
		 (cons 0
		       (entity:getdxf ent1 0))))
  (setq s1
	(vl-remove-if-not
	 '(lambda(x)
	   (and 
	    (equal
	     (entity:getdxf x 41)
	     (entity:getdxf ent1 41)
	     0.005)
	    (equal
	     (entity:getdxf x 42)
	     (entity:getdxf ent1 42)
	     10)
	    ))
	 (pickset:to-list(ssget "x" filters))))
  (sssetfirst nil (pickset:from-list s1)))

(defun at-arch:sel-same-name (/ ent1 s1 filters)
  (@::help "选择相同名称的房间")
  (@:prompt "请点选一个图形:")
  (setq ent1 (car (pickset:to-list(ssget ":E:S" '((0 . "TCH_SPACE"))))))
  (setq filters (list
		 (cons 0
		       (entity:getdxf ent1 0))
		 (cons 1 (entity:getdxf ent1 1)))
	)
  (setq s1
	(pickset:to-list(ssget "x" filters)))
  (princ (strcat "选中房间的总净面积："
		 (rtos (apply '+
			      (mapcar
			       '(lambda(x)
				  (entity:getdxf x 41))
			       s1))
		       2 3)
		 ))
  (sssetfirst nil (pickset:from-list s1)))
(defun  at-arch:onoff-spacearea ()
  (@::help "切换房间面积的显示/隐藏")
  (setq spaces (pickset:to-list (ssget "x"'((0 . "TCH_SPACE")(1 . "~*建筑面积")))))
  (mapcar
   '(lambda(x)
     (if (= "是" (vlax-get(e2o x) 'showarea ))
	 (vlax-put (e2o x) 'showarea "否")
	 (vlax-put (e2o x) 'showarea "是")))
   spaces)
  )
(defun  at-arch:sum-spacearea ()
  (@::help "求各单块建筑面积的和")
  (setq spaces (pickset:to-list (ssget "x"'((0 . "TCH_SPACE")(1 . "*建筑面积")))))
  (princ
   (setq res
	 (apply '+
		(mapcar
		 '(lambda(x)
		   (entity:getdxf x 41))
		 spaces))

	 ))
  )

;;; ============================================================
;;; 门窗统计表
;;; ============================================================
(defun at-arch:door-window-stat (/ ss doors windows stats i)
  "统计所选门窗块的型号和数量，生成统计表"
  (@:help '("选择门窗块，按型号分类统计数量，生成门窗统计表。"))
  (@:prompt "请选择需要统计的门窗块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq stats nil)
        (foreach blk (pickset:to-list ss)
          (setq bname (block:get-effectivename blk))
          (if bname
              (if (assoc bname stats)
                  (setq stats (subst (cons bname (1+ (cdr (assoc bname stats))))
                                     (assoc bname stats)
                                     stats))
                (setq stats (cons (cons bname 1) stats)))))
        ;; 排序
        (setq stats (vl-sort stats '(lambda (a b) (< (car a) (car b)))))
        ;; 输出统计
        (princ "\n=== 门窗统计 ===")
        (setq i 0)
        (foreach s stats
          (setq i (1+ i))
          (princ (strcat "\n" (itoa i) ". " (car s) " x " (itoa (cdr s)))))
        (princ (strcat "\n共 " (itoa (length stats)) " 种门窗"))
        (princ (strcat "\n总计 " (itoa (apply '+ (mapcar 'cdr stats))) " 樘"))
        ;; 生成表格
        (if (ui:confirm1 "是否在图中生成统计表?" "是-否")
            (at-arch:make-table stats)))
    (@:prompt "未选中任何块。"))
  (princ))

(defun at-arch:make-table (stats / pt0 row-height col-width i)
  "生成门窗统计表"
  (setq pt0 (getpoint "\n请选择表格插入点:"))
  (if pt0
      (progn
        (setq row-height (* (@:get-config '@::draw-scale) 8))
        (setq col-width (* (@:get-config '@::draw-scale) 40))
        ;; 表头
        (entity:make-text "序号"
                          (list (+ (car pt0) (* 0.5 col-width))
                                (- (cadr pt0) (* 0.5 row-height)) 0)
                          (* row-height 0.6) 0 0.72 0 "mm")
        (entity:make-text "门窗型号"
                          (list (+ (car pt0) (* 1.5 col-width))
                                (- (cadr pt0) (* 0.5 row-height)) 0)
                          (* row-height 0.6) 0 0.72 0 "mm")
        (entity:make-text "数量"
                          (list (+ (car pt0) (* 2.5 col-width))
                                (- (cadr pt0) (* 0.5 row-height)) 0)
                          (* row-height 0.6) 0 0.72 0 "mm")
        ;; 数据行
        (setq i 0)
        (foreach s stats
          (setq i (1+ i))
          (entity:make-text (itoa i)
                            (list (+ (car pt0) (* 0.5 col-width))
                                  (- (cadr pt0) (* (+ i 0.5) row-height)) 0)
                            (* row-height 0.6) 0 0.72 0 "mm")
          (entity:make-text (car s)
                            (list (+ (car pt0) (* 1.5 col-width))
                                  (- (cadr pt0) (* (+ i 0.5) row-height)) 0)
                            (* row-height 0.6) 0 0.72 0 "mm")
          (entity:make-text (itoa (cdr s))
                            (list (+ (car pt0) (* 2.5 col-width))
                                  (- (cadr pt0) (* (+ i 0.5) row-height)) 0)
                            (* row-height 0.6) 0 0.72 0 "mm"))
        ;; 总计行
        (entity:make-text "总计"
                          (list (+ (car pt0) (* 1.5 col-width))
                                (- (cadr pt0) (* (+ i 1.5) row-height)) 0)
                          (* row-height 0.6) 0 0.72 0 "mm")
        (entity:make-text (itoa (apply '+ (mapcar 'cdr stats)))
                          (list (+ (car pt0) (* 2.5 col-width))
                                (- (cadr pt0) (* (+ i 1.5) row-height)) 0)
                          (* row-height 0.6) 0 0.72 0 "mm"))))

;;; ============================================================
;;; 房间面积报告导出
;;; ============================================================
(defun at-arch:space-use-area (e / info)
  "内部：读取 TCH_SPACE 使用面积(useArea)，失败回退组码 41，仍无效返回 0.0。"
  "实数"
  "(at-arch:space-use-area (car (entsel)))"
  (setq info (at-arch:space-info e))
  (at-arch:num-or-zero (cdr (assoc "useArea" info))))

(defun at-arch:export-space-csv (/ ss filepath spaces rows e info)
  "将房间面积信息导出为CSV文件"
  (@:help '("选择房间，将房间编号、名称、面积导出为CSV文件。"))
  (@::prompt "请选择需要导出的房间:")
  (setq ss (ssget '((0 . "TCH_SPACE"))))
  (if ss
      (progn
        (setq spaces (pickset:to-list ss))
        (setq filepath (getfiled "保存房间面积报告" "" "csv" 1))
        (if filepath
            (progn
              (setq rows (list (list "房间编号" "房间名称" "面积(㎡)")))
              (foreach e spaces
                (setq info (at-arch:space-info e))
                (setq rows
                      (cons (list (cdr (assoc "code" info))
                                  (cdr (assoc "name" info))
                                  (rtos (at-arch:num-or-zero
                                         (cdr (assoc "useArea" info))) 2 2))
                            rows)))
              (if (at-arch:write-csv filepath (reverse rows))
                  (@:prompt (strcat "已导出到: " filepath))
                (@:prompt "CSV 写入失败。")))
          (@:prompt "未选择保存路径。")))
    (@:prompt "未选中任何房间。"))
  (princ))

;;; ============================================================
;;; F2 建筑面积汇总：按楼层分组 + ACAD_TABLE/CSV 双通道
;;; ============================================================
(defun at-arch:floor-token-p (s / c)
  "内部：判断字符串是否像楼层号（数字或 B+数字）。"
  "T 或 nil"
  "(at-arch:floor-token-p \"3\")"
  (if (or (null s) (not (stringp s)) (= s ""))
      nil
      (if (string:numberp s)
          T
          (progn
            (setq c (strcase (substr s 1 1)))
            (and (= c "B")
                 (> (strlen s) 1)
                 (string:numberp (substr s 2)))))))

(defun at-arch:floor-from-text (s / pos pre up)
  "内部：从房间编号/名称提取楼层号（如 3-07 -> 3、3层 -> 3、3F -> 3）。"
  "字符串或 nil"
  "(at-arch:floor-from-text \"3-07\") => \"3\""
  (if (and (stringp s) (/= s ""))
      (progn
        (setq pre nil)
        (if (and (setq pos (vl-string-search "-" s)) (> pos 0))
            (setq pre (substr s 1 pos)))
        (if (null pre)
            (if (and (setq pos (vl-string-search "层" s)) (> pos 0))
                (setq pre (substr s 1 pos))))
        (if (null pre)
            (progn
              (setq up (strcase s))
              (if (and (setq pos (vl-string-search "F" up)) (> pos 0))
                  (setq pre (substr s 1 pos)))))
        (if (and pre (at-arch:floor-token-p pre))
            pre))))

(defun at-arch:floor-label (name code z / s)
  "按楼层分组标识：Z 非零时取 Z，否则从编号/名称提取楼层，均无返回“未分层”。"
  "字符串"
  "(at-arch:floor-label \"办公室03\" \"3-07\" 0.0) => \"3\""
  (cond
    ((and (numberp z) (> (abs z) 1e-9))
     (at-arch:trim-num (rtos z 2 3)))
    ((setq s (at-arch:floor-from-text code)) s)
    ((setq s (at-arch:floor-from-text name)) s)
    (t "未分层")))

(defun at-arch:floor-rank (s)
  "内部：楼层排序键（数值楼层按大小，B+数字为负，未分层排最后）。"
  "实数"
  "(at-arch:floor-rank \"3\") => 3.0"
  (cond
    ((not (stringp s)) 1e20)
    ((= s "未分层") 1e20)
    ((string:numberp s) (atof s))
    ((and (> (strlen s) 1)
          (= (strcase (substr s 1 1)) "B")
          (string:numberp (substr s 2)))
     (- (atof (substr s 2))))
    (t 1e19)))

(defun at-arch:area-group (items / res it floor name area hit r)
  "内部：把 (楼层 名称 面积) 记录按楼层+名称汇总为 (楼层 名称 数量 面积) 列表。"
  "二维表（行：楼层 名称 数量 面积）"
  "(at-arch:area-group '((\"1\" \"办公室\" 10.0) (\"1\" \"办公室\" 5.0)))"
  (setq res nil)
  (foreach it items
    (setq floor (if (stringp (car it)) (car it) "未分层")
          name (if (stringp (cadr it)) (cadr it) "")
          area (at-arch:num-or-zero (caddr it))
          hit nil)
    (foreach r res
      (if (and (= (car r) floor) (= (cadr r) name))
          (setq hit T)))
    (if hit
        (setq res
              (mapcar
               (function
                 (lambda (r)
                   (if (and (= (car r) floor) (= (cadr r) name))
                       (list floor name (1+ (caddr r)) (+ (cadddr r) area))
                     r)))
               res))
      (setq res (cons (list floor name 1 area) res))))
  (vl-sort res
           (function
             (lambda (a b)
               (cond
                 ((< (at-arch:floor-rank (car a))
                     (at-arch:floor-rank (car b))) T)
                 ((> (at-arch:floor-rank (car a))
                     (at-arch:floor-rank (car b))) nil)
                 ((> (cadddr a) (cadddr b)) T)
                 ((< (cadddr a) (cadddr b)) nil)
                 (t (< (cadr a) (cadr b))))))))

(defun at-arch:area-summary-data (spaces / e info name code p z area items total res)
  "汇总 TCH_SPACE 建筑面积，按楼层（Z 或编号/名称命名）分组。
spaces: TCH_SPACE ename 列表。
return: alist：rows((楼层 名称 数量 面积)...) / total / items((楼层 名称 面积)...)。"
  "alist"
  "(at-arch:area-summary-data (at-arch:space-list nil))"
  (setq items nil
        total 0.0)
  (foreach e spaces
    (setq info (at-arch:space-info e)
          name (cdr (assoc "name" info))
          code (cdr (assoc "code" info))
          p (entity:getdxf e 10)
          z (if (and (listp p) (numberp (caddr p))) (caddr p) 0.0)
          area (at-arch:num-or-zero (cdr (assoc "useArea" info))))
    (if (null name) (setq name ""))
    (if (null code) (setq code ""))
    (setq items (cons (list (at-arch:floor-label name code z) name area) items)
          total (+ total area)))
  (setq res (at-arch:area-group (reverse items)))
  (list (cons "rows" res)
        (cons "total" total)
        (cons "items" (reverse items))))

(defun at-arch:area-report-matrix (data / rows total matrix r total-count)
  "内部：面积汇总数据转报告矩阵（明细行 + 合计行）。"
  "二维表"
  "(at-arch:area-report-matrix (at-arch:area-summary-data nil))"
  (setq rows (cdr (assoc "rows" data))
        total (at-arch:num-or-zero (cdr (assoc "total" data)))
        matrix nil
        total-count 0)
  (foreach r rows
    (setq total-count (+ total-count (caddr r)))
    (setq matrix
          (cons (list (car r)
                      (cadr r)
                      (itoa (caddr r))
                      (rtos (cadddr r) 2 2))
                matrix)))
  (setq matrix (reverse matrix))
  (if rows
      (setq matrix
            (append matrix
                    (list (list "合计" "" (itoa total-count)
                                (rtos total 2 2))))))
  matrix)

(defun at-arch:area-report-csv-rows (data / matrix)
  "内部：面积汇总数据转 CSV 行（表头 + 明细 + 合计）。"
  "二维表"
  "(at-arch:area-report-csv-rows (at-arch:area-summary-data nil))"
  (setq matrix (at-arch:area-report-matrix data))
  (append (list (list "楼层" "房间名称" "数量" "面积(㎡)")) matrix))

(defun at-arch:ai-area-summary (sel pt csvfile / spaces data matrix table csv)
  "AI 入口：汇总 TCH_SPACE 建筑面积，按楼层（Z 或编号/名称命名）分组，
生成 ACAD_TABLE 与 CSV 报告（均为可选，无交互、不弹框）。
sel: 选择集/图元列表/nil(全图)；pt: 表格插入点(nil 不出表)；
csvfile: CSV 文件路径(nil 不写文件)。"
  "alist：rows/total/table/csv；无房间返回 nil"
  "(at-arch:ai-area-summary nil '(0 0 0) \"/tmp/area.csv\")"
  (setq spaces (at-arch:space-list sel))
  (if spaces
      (progn
        (setq data (at-arch:area-summary-data spaces)
              matrix (at-arch:area-report-matrix data)
              table nil
              csv nil)
        (if pt
            (setq table (table:make
                         pt
                         "建筑面积汇总表"
                         (list "楼层" "房间名称" "数量" "面积(㎡)")
                         matrix)))
        (if (and (stringp csvfile) (/= csvfile ""))
            (if (at-arch:write-csv
                 csvfile
                 (at-arch:area-report-csv-rows data))
                (setq csv csvfile)))
        (list (cons "rows" (cdr (assoc "rows" data)))
              (cons "total" (cdr (assoc "total" data)))
              (cons "table" table)
              (cons "csv" csv)))))

(defun at-arch:area-summary (/ ss spaces total-area area-by-name
                              name area hit e info data r pt filepath report)
  "按房间名称打印并汇总建筑面积，并按楼层分组生成 ACAD_TABLE 与 CSV 报告。"
  (@:help '("选择房间，按名称分类统计建筑面积，并按楼层分组输出表格与 CSV。"))
  (@::prompt "请选择需要统计的房间:")
  (setq ss (ssget '((0 . "TCH_SPACE"))))
  (if ss
      (progn
        (setq spaces (pickset:to-list ss)
              total-area 0.0
              area-by-name nil)
        (foreach e spaces
          (setq info (at-arch:space-info e)
                name (cdr (assoc "name" info))
                area (at-arch:num-or-zero (cdr (assoc "useArea" info))))
          (if (null name) (setq name ""))
          (setq total-area (+ total-area area))
          (setq hit (assoc name area-by-name))
          (if hit
              (setq area-by-name
                    (subst (cons name (+ (cdr hit) area)) hit area-by-name))
            (setq area-by-name (cons (cons name area) area-by-name))))
        ;; 排序输出（保持原按名称汇总的命令行输出）
        (setq area-by-name
              (vl-sort area-by-name
                       (function (lambda (a b) (> (cdr a) (cdr b))))))
        (princ "\n=== 建筑面积汇总 ===")
        (foreach item area-by-name
          (princ (strcat "\n" (car item) ": "
                         (rtos (cdr item) 2 2) " ㎡")))
        (princ (strcat "\n总计: " (rtos total-area 2 2) " ㎡"))
        (setq data (at-arch:area-summary-data spaces))
        (princ "\n=== 按楼层分组 ===")
        (foreach r (cdr (assoc "rows" data))
          (princ (strcat "\n" (car r) " / " (cadr r) ": "
                         (itoa (caddr r)) " 间, "
                         (rtos (cadddr r) 2 2) " ㎡")))
        (setq pt (getpoint "\n请选择面积汇总表插入点: "))
        (setq filepath (getfiled "保存建筑面积汇总报告" "" "csv" 1))
        (setq report (at-arch:ai-area-summary spaces pt filepath))
        (if (and report (cdr (assoc "table" report)))
            (princ "\n已生成面积汇总表。"))
        (if (and report (cdr (assoc "csv" report)))
            (@:prompt (strcat "已导出到: " (cdr (assoc "csv" report))))
          (if filepath (@:prompt "CSV 导出失败。")))
        report)
    (@:prompt "未选中任何房间。"))
  (princ))
