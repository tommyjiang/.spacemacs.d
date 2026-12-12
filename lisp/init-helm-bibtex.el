;; -*- lexical-binding: t; -*-
; helm-bibtex settings
(setq bibtex-completion-bibliography '("~/CV-DL-OD-Interview/refs.bib"))
(setq bibtex-completion-cite-default-command "citerb")

; Org export
(setq org-latex-pdf-process (list "latexmk -pdflatex='pdflatex -interaction nonstopmode' -pdf -bibtex -f %f"))

; Replaced version of open pdf
(defun my/org-ref-open-pdf-at-point ()
    "Open the pdf for bibtex key under point if it exists."
    (interactive)
    (let* ((results (org-ref-get-bibtex-key-and-file))
           (key (car results))
           (pdf-file (car (bibtex-completion-find-pdf key))))
      (if (file-exists-p pdf-file)
          (org-open-file pdf-file)
        (message "No PDF found for %s" key))))

(advice-add 'org-ref-open-pdf-at-point :override #'my/org-ref-open-pdf-at-point)

(setq bibtex-completion-cite-prompt-for-optional-arguments nil)

(spacemacs/set-leader-keys-for-major-mode 'latex-mode "rb" 'helm-bibtex)

(provide 'init-helm-bibtex)
