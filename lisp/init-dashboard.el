;;; init-dashboard.el --- Dashboard  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defgroup dashboard nil
  "A minimal startup dashboard."
  :group 'applications)

(defcustom dashboard-name "*dashboard*"
  "Dashboard's buffer name."
  :type 'string
  :group 'dashboard)

(defcustom dashboard-width 60
  "Width of the dashboard content, used for centering."
  :type 'natnum
  :group 'dashboard)

(defcustom dashboard-banner
  '("███████╗███╗   ███╗ █████╗  ██████╗███████╗"
    "██╔════╝████╗ ████║██╔══██╗██╔════╝██╔════╝"
    "█████╗  ██╔████╔██║███████║██║     ███████╗"
    "██╔══╝  ██║╚██╔╝██║██╔══██║██║     ╚════██║"
    "███████╗██║ ╚═╝ ██║██║  ██║╚██████╗███████║"
    "╚══════╝╚═╝     ╚═╝╚═╝  ╚═╝ ╚═════╝╚══════╝")
  "Banner lines inserted by the `dashboard--banner' widget."
  :type '(repeat string)
  :group 'dashboard)

(defcustom dashboard-keys
  '(("r" recentf-open-files)
    ("p" project-switch-project)
    ("b" bookmark-jump))
  "Keys bound in `dashboard-mode-map'.
Each item is a list (KEY COMMAND): KEY is bound to COMMAND and
shown as a hint by the section widgets."
  :type '(repeat (list string function))
  :group 'dashboard)

(defcustom dashboard-recentf-count 10
  "Number of recent files shown by the `dashboard--recentf' widget."
  :type 'natnum
  :group 'dashboard)

(defcustom dashboard-projects-count 5
  "Number of projects shown by the `dashboard--projects' widget."
  :type 'natnum
  :group 'dashboard)

(defcustom dashboard-bookmarks-count 5
  "Number of bookmarks shown by the `dashboard--bookmarks' widget."
  :type 'natnum
  :group 'dashboard)

(defcustom dashboard-widgets
  '(dashboard--banner
    dashboard--startuptime
    dashboard--recentf
    dashboard--projects
    dashboard--bookmarks)
  "Widgets inserted when `dashboard-mode' is activated.
Each widget is a function that inserts its content at point."
  :type '(repeat function)
  :group 'dashboard)

(defun dashboard--center (len s)
  "Return S centered within LEN columns."
  (concat (make-string (ceiling (max 0 (- len (string-width s))) 2) ?\s)
          s))

(defun dashboard--banner ()
  "Insert the banner widget."
  (let ((width (apply #'max (mapcar #'string-width dashboard-banner))))
    (insert "\n")
    (let ((start (point)))
      (dolist (line dashboard-banner)
        (insert (dashboard--center
                 dashboard-width
                 (concat line (make-string (max 0 (- width (string-width line))) ?\s)))
                "\n"))
      (put-text-property start (point) 'face 'font-lock-keyword-face))))

(defun dashboard--startuptime ()
  "Insert the startup time widget."
  (insert
   "\n"
   (propertize
    (dashboard--center
     dashboard-width
     (format "Emacs loaded %d packages in %.3fs"
             (length package-activated-list)
             (float-time (time-subtract after-init-time before-init-time))))
    'face 'font-lock-builtin-face)
   "\n"))

(defun dashboard--key-for (command)
  "Return the key bound to COMMAND in `dashboard-keys'."
  (let ((item (seq-find (lambda (item) (eq (nth 1 item) command))
                        dashboard-keys)))
    (and item (nth 0 item))))

(defun dashboard--button (label handler arg)
  "Insert LABEL as a button that calls HANDLER with ARG."
  (insert-button label
                 'action (lambda (_) (funcall handler arg))
                 'follow-link t))

(defun dashboard--section (title key entries handler)
  "Insert a section titled \"TITLE: (KEY)\".
ENTRIES is a list of (LABEL . ARG) conses; LABEL is inserted as a
button calling HANDLER with ARG, indented two spaces.  Nothing is
inserted when ENTRIES is empty."
  (when entries
    (let ((hint (if key (format " (%s)" key) "")))
      (insert "\n"
              (propertize (concat title ":") 'face 'bold)
              (propertize hint 'face 'font-lock-type-face)
              "\n")
      (dolist (entry entries)
        (insert "  ")
        (dashboard--button (car entry) handler (cdr entry))
        (insert "\n")))))

(defun dashboard--recentf ()
  "Insert the recent files widget."
  (require 'recentf)
  (dashboard--section
   "Recent files"
   (dashboard--key-for #'recentf-open-files)
   (mapcar (lambda (file) (cons (abbreviate-file-name file) file))
           (seq-take recentf-list dashboard-recentf-count))
   #'find-file))

(defun dashboard--projects ()
  "Insert the projects widget."
  (require 'project)
  (dashboard--section
   "Projects"
   (dashboard--key-for #'project-switch-project)
   (mapcar (lambda (dir) (cons (abbreviate-file-name dir) dir))
           (seq-take (project-known-project-roots) dashboard-projects-count))
   #'project-switch-project))

(defun dashboard--bookmarks ()
  "Insert the bookmarks widget."
  (require 'bookmark)
  (dashboard--section
   "Bookmarks"
   (dashboard--key-for #'bookmark-jump)
   (mapcar (lambda (name) (cons name name))
           (seq-take (bookmark-all-names) dashboard-bookmarks-count))
   #'bookmark-jump))

(defun dashboard--render ()
  "Erase the current buffer and insert all widgets."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (run-hooks 'dashboard-widgets))
  (goto-char (point-min)))

(defun dashboard--resize (&optional window)
  "Center the dashboard buffer in WINDOW or its windows."
  (dolist (win (if (windowp window)
                   (list window)
                 (get-buffer-window-list dashboard-name nil t)))
    (let ((want (max 0 (/ (- (window-total-width win) dashboard-width) 2))))
      (when (/= (or (car (window-margins win)) 0) want)
        (ignore-errors
          (let (window-configuration-change-hook)
            (set-window-start win 0)
            (set-window-fringes win 0)
            (set-window-margins win want)))))))

(defun dashboard--revert (&optional _ignore-auto _noconfirm)
  "Re-render the dashboard buffer."
  (dashboard--render)
  (dashboard--resize))

(defun dashboard ()
  "Dashboard command."
  (interactive)
  (let ((buffer (get-buffer-create dashboard-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'dashboard-mode)
        (dashboard-mode)))
    (switch-to-buffer buffer)))

(define-derived-mode dashboard-mode special-mode "Dashboard"
  "Major mode for the dashboard buffer.

The `dashboard' command creates the buffer and activates this
mode, which renders the `dashboard-widgets', binds the
`dashboard-keys' keys and keeps the buffer centered in
its window.  Press `g' to re-render."
  :syntax-table nil
  :abbrev-table nil
  (setq-local truncate-lines t)
  (setq-local whitespace-style nil)
  (setq-local show-trailing-whitespace nil)
  (setq-local hscroll-margin 0)
  (setq-local tab-width 2)
  (setq-local scroll-preserve-screen-position nil)
  (setq-local auto-hscroll-mode nil)
  (setq-local display-line-numbers-type nil)
  (setq-local revert-buffer-function #'dashboard--revert)
  (add-hook 'window-size-change-functions #'dashboard--resize nil t)
  (dashboard--render)
  (dashboard--resize))

(keymap-set dashboard-mode-map "TAB" #'forward-button)
(keymap-set dashboard-mode-map "<backtab>" #'backward-button)
(dolist (item dashboard-keys)
  (keymap-set dashboard-mode-map (nth 0 item) (nth 1 item)))

(provide 'init-dashboard)
;;; init-dashboard.el ends here
