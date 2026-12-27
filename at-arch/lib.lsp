(defun at-arch:insert-block (dwgname / downfile)
  "下载(缺失时)并动态预览插入 at-arch 包内的 dwg 图块模板。
  dwgname: 不含扩展名的 dwg 文件名，同时作为图块名。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-block \"公建说明\")"
  (@::help "插入图块模板")
  (setq downfile (strcat "at-arch/" dwgname ".dwg"))
  (if (null (findfile (strcat "packages/" downfile)))
      (progn
        (@:load-module 'pkgman)
        (@:down-pkg-file (@:uri) downfile "stable")
        (@:alert (strcat "正在下载所需的dwg文件, 请稍候。"))
        (sleep 5)))
  (if (findfile (strcat "packages/" downfile))
      (ui:dyndraw
        (block:insert dwgname (@::package-path "at-arch") '(0 0 0) 0 1)
        '(0 0 0))))
