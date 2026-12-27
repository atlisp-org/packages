(defun at-arch:wait-file (path timeout step / elapsed)
  "轮询等待文件出现(下载完成)，超时返回 nil。
  path: 待检查的文件路径(字符串)。
  timeout: 最长等待秒数(缺省/非法取 60)；0 表示只检查一次。
  step: 轮询间隔秒数(缺省/非法取 0.5)。
  return: 文件存在返回 (findfile path)，超时仍缺失返回 nil。
  示例: (at-arch:wait-file \"packages/at-arch/车位.dwg\" 60 0.5)"
  (if (or (null path) (/= 'str (type path)) (= "" path))
      nil
      (progn
        (if (or (null timeout) (not (numberp timeout)) (< timeout 0))
            (setq timeout 60))
        (if (or (null step) (not (numberp step)) (<= step 0))
            (setq step 0.5))
        (setq elapsed 0)
        (while (and (null (findfile path)) (< elapsed timeout))
          (sleep step)
          (setq elapsed (+ elapsed step)))
        (findfile path))))

(defun at-arch:ensure-block-file (dwgname / downfile path)
  "确保 at-arch 包内 dwg 模板可用：缺失时下载并轮询等待，不再固定 sleep。
  dwgname: 不含扩展名的 dwg 文件名。
  return: 文件就绪返回本地路径，下载超时仍缺失返回 nil。
  示例: (at-arch:ensure-block-file \"车位\")"
  (setq downfile (strcat "at-arch/" dwgname ".dwg")
        path (strcat "packages/" downfile))
  (if (null (findfile path))
      (progn
        (@:load-module 'pkgman)
        (@:down-pkg-file (@:uri) downfile "stable")
        (princ (strcat "\n正在下载所需的dwg文件: " downfile " ..."))
        (setq path (at-arch:wait-file path 60 0.5))))
  (findfile path))

(defun at-arch:insert-block (dwgname / path)
  "下载(缺失时)并动态预览插入 at-arch 包内的 dwg 图块模板。
  dwgname: 不含扩展名的 dwg 文件名，同时作为图块名。
  return: 成功返回插入的图块 ename，缺少资源文件返回 nil。
  示例: (at-arch:insert-block \"公建说明\")"
  (@::help "插入图块模板")
  (setq path (at-arch:ensure-block-file dwgname))
  (if path
      (ui:dyndraw
        (block:insert dwgname (@::package-path "at-arch") '(0 0 0) 0 1)
        '(0 0 0))))
