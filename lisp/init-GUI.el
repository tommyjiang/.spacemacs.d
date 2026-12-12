;; -*- lexical-binding: t; -*-
; 设置英文字体
(set-face-attribute
  'default nil :font "Inconsolata 24")

; 设置中文字体（保持原来的设置）
(defvar spacemacs//chinese-font-family "Hiragino Sans GB W3")

(if (display-graphic-p)
  (dolist (charset '(kana han symbol cjk-misc bopomofo))
    (set-fontset-font (frame-parameter nil 'font)
                      charset
                      (font-spec :family spacemacs//chinese-font-family))))

; company 的补全弹窗是 posframe 子框架，有自己独立的 fontset（实测是
; fontset-auto3），上面的设置不会作用到它，所以每次显示后单独设置子框架的 fontset。
(defvar spacemacs//company-childframe-fontset nil)
(defun spacemacs//company-childframe-set-chinese-font (&rest _)
  (when (bound-and-true-p company-childframe--frame)
    (let ((frame company-childframe--frame))
      (when (display-graphic-p frame)
        (let ((fontset (face-attribute 'default :fontset frame)))
          (when (and (stringp fontset)
                     (not (equal fontset spacemacs//company-childframe-fontset)))
            (dolist (charset '(kana han symbol cjk-misc bopomofo))
              (set-fontset-font fontset charset
                                (font-spec :family spacemacs//chinese-font-family)))
            (setq spacemacs//company-childframe-fontset fontset)))))))

(defun spacemacs//company-childframe-fit-to-content ()
  "把子框架收缩到内容的实际像素高度，消掉底部多余的空白。"
  (let ((frame (bound-and-true-p company-childframe--frame)))
    (when (and (frame-live-p frame)
               (window-live-p (frame-root-window frame)))
      (let* ((window (frame-root-window frame))
             (body-height (window-body-height window t))
             (content-height
              (with-current-buffer (window-buffer window)
                (cdr (window-text-pixel-size window (point-min) (point-max))))))
        (when (and body-height content-height
                   (> body-height content-height))
          (set-frame-size frame (frame-pixel-width frame)
                          content-height t))))))

(defun spacemacs//company-childframe-after-show (&rest _)
  (spacemacs//company-childframe-set-chinese-font)
  (spacemacs//company-childframe-fit-to-content))

(with-eval-after-load 'company-childframe
  (advice-add 'company-childframe-show :after
              #'spacemacs//company-childframe-after-show))

; company childframe 高度补偿：按每行实际高度（含中文 30px）换算成行数
(defun spacemacs//chinese-font-px-height ()
  "当前字号下中文字体一行的高度（像素）。"
  (let* ((px (ignore-errors
               (aref (font-info (frame-parameter nil 'font)) 2)))
         (info (and px
                    (ignore-errors
                      (font-info (format "%s:pixelsize=%d"
                                         spacemacs//chinese-font-family px))))))
    (or (and info (aref info 3))
        (default-line-height))))

(defun spacemacs//company-childframe-content-px (buffer)
  "估算 company childframe 内容的像素高度。"
  (let ((line-height (default-line-height))
        (cjk-height (spacemacs//chinese-font-px-height)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (let ((total 0))
          (while (not (eobp))
            (cl-incf total
                     (if (string-match-p "[[:multibyte:]]"
                                         (buffer-substring-no-properties
                                          (point) (line-end-position)))
                         cjk-height
                       line-height))
            (forward-line 1))
          total)))))

(defun spacemacs//company-childframe-needed-lines (buffer)
  (ceiling (/ (float (spacemacs//company-childframe-content-px buffer))
              (default-line-height))))

(defun spacemacs//company-childframe-poshandler-exact-height (args)
  "让 posframe 按内容的精确像素高度计算弹窗位置。"
  (let* ((info (car args))
         (buffer (plist-get info :posframe-buffer)))
    (when (and buffer
               (boundp 'company-childframe-buffer)
               (equal (buffer-name buffer) company-childframe-buffer))
      (let ((px (spacemacs//company-childframe-content-px buffer)))
        (when (and px (> px 0))
          (setq info (plist-put (copy-sequence info)
                                :posframe-height px)))))
    (list info)))

(with-eval-after-load 'company-childframe
  (advice-add 'company-childframe-show-at-prefix :filter-args
              #'spacemacs//company-childframe-poshandler-exact-height))

(defun spacemacs//company-childframe-adjust-height (args)
  (let ((buffer (car args)))
    (when (and (bufferp buffer)
               (boundp 'company-childframe-buffer)
               (equal (buffer-name buffer) company-childframe-buffer))
      (let* ((plist (cdr args))
             (height (plist-get plist :height)))
        (when (integerp height)
          (setq args
                (cons buffer
                      (plist-put (copy-sequence plist)
                                 :height
                                 (max height
                                      (spacemacs//company-childframe-needed-lines
                                       buffer))))))))
    args))

(with-eval-after-load 'posframe
  (advice-add 'posframe-show :filter-args
              #'spacemacs//company-childframe-adjust-height))

; Solarized
(setq solarized-scale-org-headlines nil)

(setq solarized-height-minus-1 1.0)
(setq solarized-height-plus-1 1.0)
(setq solarized-height-plus-2 1.0)
(setq solarized-height-plus-3 1.0)
(setq solarized-height-plus-4 1.0)

; 调整 epub mode(nov mode) 行高
(defun set-bigger-spacing ()
  (setq-local default-text-properties '(line-spacing 0.25 line-height 1.25)))
(add-hook 'nov-mode-hook 'set-bigger-spacing)

(custom-theme-set-faces
 'solarized-light
 ; org mode
 '(org-agenda-date
   ((t (:box nil))))
 '(org-agenda-date-today
   ((t (:foreground "#268bd2" :weight bold :box nil))))
 '(org-agenda-date-weekend
   ((t (:inherit org-agenda-date :foreground "#f47983" :weight bold))))
 '(org-agenda-structure
   ((t (:box nil))))
 '(org-agenda-calendar-event
   ((t (:foreground "#268bd2"))))
 '(org-block-begin-line
   ((t (:italic t :underline nil))))
 '(org-block-end-line
   ((t (:italic t :overline nil))))
 '(org-verbatim
   ((t (:foreground "#d33682" :inherit fixed-pitch))))
 '(org-checkbox
   ((t (:foreground "#d33682" :box nil))))
 '(org-document-title
   ((t (:foreground "#93a1a1"))))
 '(org-document-info
   ((t (:foreground "#93a1a1"))))
)

(setq theming-modifications
      '((solarized-light
         (calendar-weekend-header :foreground "#859900")
         (company-tooltip-scrollbar-thumb :background "#cb4b16")
         (company-tooltip-scrollbar-track :background "wheat")
         (org-agenda-date :box nil)
         (org-agenda-date-today :weight bold :box nil)
         (org-agenda-date-weekend :inherit org-agenda-date :weight bold :box nil)
         (org-agenda-structure :box nil)
         (org-agenda-calendar-event :foreground "#268bd2")
         (org-block-begin-line :italic t :underline nil)
         (org-block-end-line :italic t :overline nil)
         (org-link :foreground "#d33682")
         (org-verbatim :foreground "#d33682" :inherit fixed-pitch)
         (org-checkbox :foreground "#d33682" :box nil)
         (org-document-title :foreground "#93a1a1")
         (org-document-info :foreground "#93a1a1")
         (org-roam-header-line :foreground "#268bd2" :bold t)
         (org-pomodoro-mode-line :foreground "#cb4b16")
         (org-pomodoro-mode-line-break :foreground "#268bd2")
         ; eval
         (eval-sexp-fu-flash :background "#268bd2")
         ; company
         (company-tooltip-selection :foreground "#073642" :background "#268bd2")
         ; evil
         (evil-ex-substitute-replacement :foreground "#d33682" :underline t)
         ; helm
         (helm-buffer-directory :inherit default :foreground "#cb4b16")
         (helm-match :inherit default :foreground "#268bd2")
         (helm-ff-file-extension :inherit default :foreground "#cb4b16")
         ; info
         (info-double-quoted-name :foreground "#268bd2")
         )))

; 更新主题
(spacemacs/update-theme)

; hl-todo face
(setq hl-todo-keyword-faces
      '(("THEM" . "#dc8cc3")
        ("PROG" . "#7cb8bb")
        ("OKAY" . "#afd8af")
        ("DONT" . "#5f7f5f")
        ("FAIL" . "#cc5353")
        ("FURTHER" . "#cc5353")
        ("DONE" . "#afd8af")
        ("FIXME" . "#cc9393")
        ("XXX"   . "#cc5353")))

; company 中英文混排右对齐
(set-char-table-range glyphless-char-display #xfeff 'zero-width)

; 启动后全屏
(toggle-frame-maximized)

(provide 'init-GUI)
