(@:add-menu "结构计算工具" "小虎工具箱" "(stru:jiegou-tools \"XiaoHu\")")
(@:add-menu "结构计算工具" "结构计算STR" "(stru:jiegou-tools \"STR\")")
(@:add-menu "结构计算工具" "老董结构" "(stru:jiegou-tools \"LaoDong\")")
(@:add-menu "结构计算工具" "结构计算" "(stru:jiegou-tools \"JieGou\")")
(@:add-menu "结构计算工具" "钢结构细部" "(stru:jiegou-tools \"steel\")")

(defun stru:jiegou-tools (file-capital / app-name app-path)
  "启动结构计算外部工具，file-capital 为工具名（XiaoHu/STR/LaoDong/JieGou/steel）。
缺失时从 @lisp 服务端下载后启动。示例: (stru:jiegou-tools \"XiaoHu\")"
  (setq app-name (strcat "structure-tools/" file-capital "-tools.exe"))
  (setq app-path (findfile (strcat "packages/" app-name)))
  (if (null app-path)
      (progn
	(@:log "INFO" (strcat "没有发现 " app-name " ，正在下载...\n"))
	(@:down-pkg-file (@:uri) app-name "stable")
	(setq app-path (findfile (strcat "packages/" app-name)))))
  (if app-path
      (command "start" app-path)
      (princ (strcat "\n未找到或下载失败: " app-name "\n")))
  (princ))

  
;; Local variables:
;; coding: gb2312
;; End:
