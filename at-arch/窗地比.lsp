;;; 窗地比最小限值已配置化：标准表见配置项 @arch:w/ua（定义在 at-arch.lsp）。
;;; 本文件保留为兼容旧用法：加载时按当前配置刷新全局表 at-arch:w/ua。
(vl-catch-all-apply
 (function (lambda ()
             (setq at-arch:w/ua (at-arch:w/ua-rules))))
 nil)
