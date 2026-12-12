;; -*- lexical-binding: t; -*-
; 设置 bbdb 路径
(setq bbdb-file "~/org/bbdb")

; bbdb 初始窗口大小
(setq bbdb-pop-up-window-size 10)

; 设置 bbdb 默认命令
(setq bbdb-mua-update-interactive-p '(query . create))

; 显示全部地址
(setq bbdb-message-all-addresses t)

(provide 'init-bbdb)
