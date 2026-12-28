;;; init-tools.el -- Tools configuration  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defvar +eshell-aliases
  '(("q" "exit")
    ("f" "find-file $1")
    ("ff" "find-file-other-window $1")
    ("d" "dired $1")
    ("l" "ls -lh $*")
    ("ll" "ls -lah $*")
    ("clear" "clear-scrollback"))
  "An alist of default eshell aliases.")

(use-package eshell
  :commands eshell
  :init
  (setq eshell-directory-name (expand-file-name "eshell" dotemacs-cache-dir)
        eshell-aliases-file (expand-file-name "eshell/aliases" dotemacs-local-dir)
        eshell-rc-script (expand-file-name "eshell/profile" dotemacs-local-dir)
        eshell-login-script (expand-file-name "eshell/login" dotemacs-local-dir))
  :config
  (setq eshell-banner-message
        '(format "%s %s\n"
                 (propertize (format " %s " (string-trim (buffer-name)))
                             'face 'mode-line-highlight)
                 (propertize (current-time-string)
                             'face 'font-lock-keyword-face))
        eshell-scroll-to-bottom-on-input 'all
        eshell-scroll-to-bottom-on-output 'all
        eshell-kill-processes-on-exit t
        eshell-hist-ignoredups t
        eshell-glob-case-insensitive t
        eshell-error-if-no-glob t)
  (add-hook
   'eshell-mode-hook
   (lambda ()
     (setq-local hscroll-margin 0
                 +modeline-left '(+modeline--buffer-name)
                 +modeline-right '(+modeline--major-mode))
     (visual-line-mode)))
  (with-eval-after-load 'em-alias
    (setq eshell-command-aliases-list (append eshell-command-aliases-list +eshell-aliases))))

(use-package doc-view
  :ensure nil
  :commands (doc-view-toggle-display doc-view-clear-cache)
  :custom
  (doc-view-resolution 200)
  (doc-view-cache-directory (expand-file-name "docview" dotemacs-cache-dir)))

(use-package gptel
  :ensure t
  :commands (gptel gptel-send gptel-rewrite)
  :config
  (setq gptel-model 'gemini-4-hydrogen
        gptel-backend (gptel-make-gemini "Gemini"
                        :key #'gptel-api-key
                        :stream t)))

(use-package elfeed
  :ensure t
  :commands (elfeed)
  :config
  (setq elfeed-db-directory (expand-file-name "elfeed" dotemacs-cache-dir)
        elfeed-feeds '("https://planet.emacslife.com/atom.xml"
                       "https://www.emacsnews.com/feed.xml"))
  (add-hook 'elfeed-show-mode-hook
            (lambda ()
              (setq-local shr-use-fonts nil))))

(defcustom dotemacs-notes-dir "~/notes/"
  "Note's directory."
  :type 'string)

(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :init
  (defun +denote-fd ()
    "Find in denote directory."
    (interactive)
    (require 'denote)
    (consult-fd denote-directory nil))
  (defun +denote-ripgrep ()
    "Grep in denote directory."
    (interactive)
    (require 'denote)
    (consult-ripgrep denote-directory nil))
  (defvar-keymap +denote-map
    :doc "Denote map."
    "n" #'denote
    "s" #'denote-subdirectory
    "t" #'denote-type
    "d" #'denote-sort-dired
    "f" #'+denote-fd
    "g" #'+denote-ripgrep
    "G" #'denote-grep
    "l" #'denote-link
    "L" #'denote-add-links
    "b" #'denote-backlinks
    "r" #'denote-rename-file
    "R" #'denote-rename-file-using-front-matter)
  (keymap-global-set "C-c n" +denote-map)
  :config
  (setq denote-directory dotemacs-notes-dir)
  (denote-rename-buffer-mode 1))

(use-package denote-org
  :ensure t
  :commands (denote-org-extract-org-subtree))

(use-package denote-silo
  :ensure t
  :commands (denote-silo-create-note
             denote-silo-open-or-create
             denote-silo-select-silo-then-command
             denote-silo-dired
             denote-silo-cd))

(use-package olivetti
  :ensure t
  :commands (+olivetti-mode)
  :init
  (define-minor-mode +olivetti-mode
    "Minor mode for a comfortable reading and writing environment."
    :init-value nil
    :global nil
    (if +olivetti-mode
        (progn
          (olivetti-mode 1)
          (setq-local mode-line-format nil))
      (progn
        (olivetti-mode -1)
        (kill-local-variable 'mode-line-format))))
  (keymap-global-set "C-c o" #'+olivetti-mode)
  :config
  (setq-default olivetti-body-width 0.5)
  (setq olivetti-minimum-body-width 80))

(provide 'init-tools)
;;; init-tools.el ends here
