;;; ============================================================
;;; networkx/networkx.lsp — 图/网络/路径分析包入口（兼容旧框架）
;;; 核心图算法位于 graph.lsp：graph-build / shortest-path /
;;; all-paths / paths-with-waypoints / components 等。
;;; ============================================================

;; 定义配置项 'networkx:first 用于 应用包 networkx 的 第一个配置项 first
(@:define-config 'networkx:first "我是配置项 networkx:first 的值"
                 "这个配置项的用途说明。")

;; 向系统中添加菜单
(@:add-menu "networkx" "第一个功能" "(networkx:hello)")

(defun networkx:hello (/ nx-doc)
  "示例功能（兼容旧版框架）：提示配置项 networkx:first 的值。
返回 nil（仅打印提示）。"
  "nil"
  "(networkx:hello)"
  (@:help (strcat "这里的内容用于在运行这个功能开始时，对用户进行功能提示。\n"
                  "如怎么使用，注意事项等。\n"
                  "当用户设置了学习模式时，会在命令行或弹窗进行提示。\n"))
  (setq nx-doc (strcat "networkx 的第一个功能.\n"
                       "创建了一个配置项 networkx:first .\n"
                       "这个配置项的值为: "
                       (@:get-config 'networkx:first)))
  (alert nx-doc)
  (princ))
