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

(defcustom +reading-mode-width 100
  "Target content width in columns for `+reading-mode'.
Window margins are computed symmetrically so the text body stays near this width when
the window is wide enough."
  :type 'integer
  :group 'editing)

(defvar-local +reading-mode--saved-visual-line nil
  "Value of `visual-line-mode' when `+reading-mode' was enabled.")

(defvar-local +reading-mode--saved-margins nil
  "Alist of (WINDOW LEFT RIGHT) margins saved by `+reading-mode'.")

(defun +reading-mode--resize (&optional window)
  "Center the current buffer in WINDOW or all its windows.
WINDOW is passed by `window-size-change-functions'.  When called without a window, all
windows displaying the current buffer are processed.  Each window's original margins
are saved once so that disabling `+reading-mode' can restore them."
  (dolist (win (if (windowp window)
                   (list window)
                 (get-buffer-window-list (current-buffer) nil t)))
    (let ((margins (window-margins win)))
      (unless (assq win +reading-mode--saved-margins)
        (push (list win (car margins) (cdr margins)) +reading-mode--saved-margins))
      (let ((want (max 0 (/ (- (window-total-width win) +reading-mode-width) 2))))
        (when (or (/= (or (car margins) 0) want)
                  (/= (or (cdr margins) 0) want))
          (ignore-errors
            (let (window-configuration-change-hook)
              (set-window-margins win want want))))))))

(define-minor-mode +reading-mode
  "Minor mode for comfortable reading and writing.
When enabled, center the current buffer using balanced window margins around
`+reading-mode-width', hide the mode line, enable `visual-line-mode', and keep margins
updated through buffer-local `window-size-change-functions'.  When disabled, restore the
original window margins, mode line, and `visual-line-mode' state."
  :lighter " Read"
  (if +reading-mode
      (progn
        (setq +reading-mode--saved-visual-line visual-line-mode)
        (setq-local mode-line-format nil)
        (setq +reading-mode--saved-margins nil)
        (+reading-mode--resize)
        (add-hook 'window-size-change-functions #'+reading-mode--resize nil t)
        (visual-line-mode 1))
    (remove-hook 'window-size-change-functions #'+reading-mode--resize t)
    (pcase-dolist (`(,window ,left ,right) +reading-mode--saved-margins)
      (when (window-live-p window)
        (set-window-margins window left right)))
    (setq +reading-mode--saved-margins nil)
    (kill-local-variable 'mode-line-format)
    (if +reading-mode--saved-visual-line
        (visual-line-mode 1)
      (visual-line-mode -1))
    (setq +reading-mode--saved-visual-line nil)))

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

(provide 'init-tools)
;;; init-tools.el ends here
