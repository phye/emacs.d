;;; phye-init-data.el --- Data format modes  -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration for JSON, YAML, protobuf, and Dockerfile modes.

;;; Code:

(declare-function json-mode "json-mode")
(declare-function phye/prog-mode-hook "phye-init-prog")

;; {{ JavaScript/JSON
(use-package
 json-mode
 :ensure t
 :defer t
 :custom
 (js-indent-level 2)
 (json-encoding-default-indentation "  ")
 :config
 (add-to-list 'auto-mode-alist '("\\.json\\'" . json-mode))
 (add-hook 'json-mode-hook #'hs-minor-mode))
;; }}

(defun cb/pretty-print-yaml-json (beg end)
  "Parse region (BEG END) as a double-quoted string and pretty-print as JSON."
  (interactive "r")
  (let* ((input-str (buffer-substring-no-properties beg end))
         (quoted-str
          (if (eq (aref input-str 0) ?\")
              input-str
            (format "\"%s\"" input-str)))
         (unescaped-json (car (read-from-string quoted-str)))
         (json-object (json-read-from-string unescaped-json))
         (json-encoding-pretty-print t)
         (pretty-json (json-encode json-object)))
    ;; Output the result
    (with-current-buffer (get-buffer-create "*JSON Pretty Print*")
      (erase-buffer)
      (insert pretty-json)
      (json-mode) ;; Use json-mode if available for syntax highlighting
      (pop-to-buffer (current-buffer)))))

;; {{ YAML
(use-package
 yaml-mode
 :ensure t
 :defer t
 :mode (".yaml$")
 :hook (yaml-mode . display-line-numbers-mode))

;; Prefer the tree-sitter YAML mode when the grammar is available, so
;; treesit-fold (and `treesit-fold-close-same-level') drive YAML folding.
(when (and (fboundp 'treesit-language-available-p)
           (treesit-language-available-p 'yaml))
  (add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode))
  (add-hook 'yaml-ts-mode-hook #'display-line-numbers-mode)
  (add-hook 'yaml-ts-mode-hook #'treesit-fold-mode))
;; }}

;; {{ protobuf
(use-package
 protobuf-mode
 :ensure t
 :defer t
 :hook (protobuf-mode . eglot-ensure)
 :config
 (add-hook 'protobuf-mode-hook 'phye/prog-mode-hook 90)
 (with-eval-after-load 'eglot
   (add-to-list 'eglot-server-programs '(protobuf-mode . ("protobuf-lsp")))))
;; }}

;; conf
(add-to-list 'auto-mode-alist '("\\.txt\\'" . conf-mode))

;; log
(add-to-list 'auto-mode-alist '("\\.log\\'" . log-view-mode))

;; go
(add-to-list 'auto-mode-alist '("go.mod" . conf-mode))
(add-to-list 'auto-mode-alist '("go.sum" . conf-mode))

;; Dockerfile
(use-package
 dockerfile-mode
 :ensure t
 :defer t
 :config (add-to-list 'auto-mode-alist '("Dockerfile_" . dockerfile-mode)))

;; caddyfile
(use-package caddyfile-mode
  :ensure t
  :defer t
  :mode (("Caddyfile\\'" . caddyfile-mode)
         ("caddy\\.conf\\'" . caddyfile-mode)))

(provide 'phye-init-data)
;;; phye-init-data.el ends here
