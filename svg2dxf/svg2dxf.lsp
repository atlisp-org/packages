(@:add-menus
 '("svg2dxf"
   ("svg转dxf" "(svg2dxf:svg2dxf)" )
   ("图片转svg" "(svg2dxf:img2svg)" )
   ))
(defun svg2dxf:hello (/ v)
  "演示入口：显示功能提示与占位配置 svg2dxf:first 的当前值。"
  (@:help (strcat "这里的内容用于在运行这个功能开始时，对用户进行功能提示。\n"
		  "如怎么使用，注意事项等。\n当用户设置了学习模式时，会在命令行或弹窗进行提示。\n"
		  ))
  ;; 以下部分为你为实现某一功能所编写的代码。
  (setq v (@:get-config 'svg2dxf:first))
  (alert (strcat "svg2dxf 的第一个功能.\n"
		 "创建了一个配置项 svg2dxf:first .\n"
		 "这个配置项的值为: " (if (null v) "<未设置>" v)
		 ))
  (princ)
  )
(defun svg2dxf:svg2dxf ()
  "SVG 转 DXF 菜单入口（开发中，依赖 Python 的 ezdxf，尚未接入 svg2dxf.py）。"
  (@::help "开发中...,该功能需要安装 Python 及 ezdxf.")
  (princ)
  )
(defun svg2dxf:img2svg ()
  "图片转 SVG 菜单入口（开发中，依赖 Rust 与 vtracer，尚未接入命令行调用）。"
  (@::help "开发中...,该功能需要安装 rust 和 vtracer.")
  (princ)
  )
