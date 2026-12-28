(defun @lab:attxyz2csv (/ fp ss-blk filename)
  "交互入口：把块属性和坐标值导出到 D: 盘以当前时间戳命名的 csv 文件并打开。"
  (@::prompt "@实验室 > 导出块属性 \n 把块属性和坐标值导出到 D: 盘以当前时间戳为名称的csv文件。完成后打开csv文件。")
  (setq fp (open (setq filename
                       (strcat "D:/"
                               (car (string:to-list (@:timestamp) "."))
                               ".csv"))
                 "w"))
  (setq ss-blk (pickset:to-list (ssget "x" '((0 . "insert")))))
  (write-line (string:from-list
               (append (mapcar 'car (block:get-attributes (car ss-blk))) '("X" "Y" "Z"))
               ",")
              fp)
  (mapcar
   (function (lambda (x)
               (write-line (strcat
                            (string:from-list
                             (mapcar 'cdr (block:get-attributes (car ss-blk))) ",")
                            ","
                            (string:from-list
                             (mapcar '@:to-string (entity:getdxf x 10)) ","))
                           fp)))
   ss-blk)
  (close fp)
  (@:cmd "notepad" filename)
  (princ))
