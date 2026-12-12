;;; init-modeline.el --- modeline  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(defgroup +modeline nil
  "A minimal and modern mode-line."
  :group 'mode-line)

(defgroup +modeline-faces nil
  "The faces of `+modeline'."
  :group '+modeline
  :group 'faces)

(defface +modeline-default-face
  '((t ()))
  "Default face."
  :group '+modeline-faces)

(defface +modeline-red-face
  '((((background light)) :foreground "#a60000")
    (((background dark)) :foreground "#ff5f59"))
  "Red face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-green-face
  '((((background light)) :foreground "#006800")
    (((background dark)) :foreground "#44bc44"))
  "Green face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-yellow-face
  '((((background light)) :foreground "#6f5500")
    (((background dark)) :foreground "#d0bc00"))
  "Yellow face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-blue-face
  '((((background light)) :foreground "#0031a9")
    (((background dark)) :foreground "#2fafff"))
  "Blue face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-magenta-face
  '((((background light)) :foreground "#721045")
    (((background dark)) :foreground "#feacd0"))
  "Magenta face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-cyan-face
  '((((background light)) :foreground "#005e8b")
    (((background dark)) :foreground "#00d3d0"))
  "Cyan face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-gray-face
  '((((background light)) :foreground "#595959")
    (((background dark)) :foreground "#989898"))
  "Gray face for the mode-line."
  :group '+modeline-faces)

(defface +modeline-highlight-face
  '((t :inherit (+modeline-magenta-face) :box t))
  "Face used for highlighting."
  :group '+modeline-faces)

(defface +modeline-error-face
  '((t :inherit (+modeline-red-face) :weight bold))
  "Face for errors in the mode-line."
  :group '+modeline-faces)

(defface +modeline-warning-face
  '((t :inherit (+modeline-yellow-face) :weight bold))
  "Face for warnings in the mode-line."
  :group '+modeline-faces)

(defface +modeline-info-face
  '((t :inherit (+modeline-cyan-face) :weight bold))
  "Face for infos in the mode-line."
  :group '+modeline-faces)

(defconst +modeline--default-format
  (eval (car (get 'mode-line-format 'standard-value)) t)
  "Default Emacs `mode-line-format'.")

(defvar eglot-menu)
(defvar eglot-menu-string)
(defvar eglot-server-menu)
(defvar flymake--state)
(defvar flymake-menu)

(declare-function flymake--diag-type "flymake" t t)
(declare-function flymake--handle-report "flymake")
(declare-function flymake--lookup-type-property "flymake")
(declare-function flymake--state-diags "flymake" t t)
(declare-function flymake-disabled-backends "flymake")
(declare-function flymake-reporting-backends "flymake")
(declare-function flymake-running-backends "flymake")
(declare-function mc/num-cursors "ext:multiple-cursors-core")
(declare-function warning-numeric-level "warnings")

(defun +modeline-face (&optional face &rest attrs)
  "Display FACE in the selected window, with extra face ATTRS."
  (if (mode-line-window-selected-p)
      `(:inherit (+modeline-default-face
                  ,(cond ((facep face) face)
                         (t 'mode-line-active)))
                 ,@attrs)
    `(:inherit (+modeline-default-face mode-line-inactive ,(when (facep face) face))
               ,@attrs)))

(defun +modeline--escape (text)
  "Escape %-constructs in TEXT for display in mode-line."
  (replace-regexp-in-string "%" "%%" text))

(defsubst +modeline--spc ()
  "Whitespace."
  (propertize " " 'face (+modeline-face)))

(defsubst +modeline--wspc ()
  "Wide whitespace."
  (propertize "  " 'face (+modeline-face)))

(defun +modeline--buffer-default-directory ()
  "Display `default-directory'."
  (propertize
   (abbreviate-file-name default-directory)
   'face (+modeline-face '+modeline-blue-face :weight 'bold)))

(defvar-keymap +modeline--buffers-menu
  :doc "Buffers menu in mode-line."
  :name "Buffers"
  "<list-buffers>" '(menu-item "List buffers" list-buffers)
  "<switch-to-buffer>" '(menu-item "Switch to buffer" switch-to-buffer)
  "<next-buffer>" '(menu-item "Next buffer" next-buffer)
  "<previous-buffer>" '(menu-item "Previous buffer" previous-buffer))

(defvar-keymap +modeline--buffers-menu-map
  :doc "Buffers menu map in mode-line."
  "<mode-line> <mouse-1>" +modeline--buffers-menu)

(defun +modeline--buffer-name ()
  "Buffer name in mode-line."
  (propertize
   (+modeline--escape (buffer-name))
   'face (if (and (buffer-modified-p) (not buffer-read-only))
             (+modeline-face '+modeline-warning-face)
           (+modeline-face nil :weight 'bold))
   'help-echo (format "Buffer name: %s\nmouse-1: Buffers menu"
                      (or (buffer-file-name) (buffer-name)))
   'mouse-face '+modeline-highlight-face
   'local-map +modeline--buffers-menu-map))

(defun +modeline--buffer-info ()
  "Buffer info in mode-line."
  (concat
   (+modeline--buffer-name)
   (+modeline--spc)
   (propertize "%I" 'face (+modeline-face))))

(defun +modeline--position ()
  "Position in mode-line."
  (propertize
   "%l:%c %p"
   'face (+modeline-face)
   'help-echo "Buffer position\nmouse-1: Toggle Line and Column Number Display"
   'mouse-face '+modeline-highlight-face
   'local-map mode-line-column-line-number-mode-map))

(defun +modeline--multiple-cursors ()
  "Display the number of multiple cursors."
  (when (and (bound-and-true-p multiple-cursors-mode) (mode-line-window-selected-p))
    (propertize (format "mc:%d" (mc/num-cursors))
                'face (+modeline-face '+modeline-cyan-face :slant 'italic))))

(defun +modeline--selection-info ()
  "Selection info in mode-line."
  (when (and mark-active (mode-line-window-selected-p))
    (let* ((beg (region-beginning))
           (end (region-end))
           (lines (count-lines beg end)))
      (propertize
       (concat
        (cond ((bound-and-true-p rectangle-mark-mode)
               (let ((cols (abs (- (save-excursion (goto-char end) (current-column))
                                   (save-excursion (goto-char beg) (current-column))))))
                 (format "%dx%dB" lines cols)))
              ((> lines 1)
               (format "%dC %dL" (- end beg) lines))
              (t
               (format "%dC" (- end beg))))
        (format " %dW" (count-words beg end)))
       'face (+modeline-face '+modeline-cyan-face :slant 'italic)))))

(defvar +modeline--eglot-menu-map nil)

(defun +modeline--eglot-menu-map ()
  "Return the eglot menu keymap in mode-line."
  (or +modeline--eglot-menu-map
      (setq +modeline--eglot-menu-map
            (let ((map (make-sparse-keymap)))
              (keymap-set map "<mode-line> <mouse-1>" eglot-menu)
              (keymap-set map "<mode-line> <mouse-3>" eglot-server-menu)
              map))))

(defun +modeline--eglot ()
  "Eglot in mode-line."
  (when (bound-and-true-p eglot--managed-mode)
    (propertize
     eglot-menu-string
     'face (+modeline-face '+modeline-cyan-face)
     'mouse-face '+modeline-highlight-face
     'help-echo "Eglot: Emacs LSP client\nmouse-1: Eglot menu\nmouse-3: LSP server control menu"
     'local-map (+modeline--eglot-menu-map))))

(defvar-keymap +modeline--eol-menu-map
  :doc "EOL menu in mode-line."
  "<mode-line> <mouse-1>" #'mode-line-change-eol)

(defun +modeline--buffer-encoding ()
  "Buffer encoding in mode-line."
  (concat
   (propertize
    (pcase (coding-system-eol-type buffer-file-coding-system)
      (0 "LF")
      (1 "CRLF")
      (2 "CR")
      (_ ""))
    'face (+modeline-face)
    'mouse-face '+modeline-highlight-face
    'help-echo "End-of-line style\nmouse-1: Cycle change"
    'local-map +modeline--eol-menu-map)
   (+modeline--spc)
   (let ((sys (coding-system-plist buffer-file-coding-system)))
     (propertize
      (cond ((memq (plist-get sys :category) '(coding-category-undecided coding-category-utf-8))
             "UTF-8")
            (t (upcase (symbol-name (plist-get sys :name)))))
      'face (+modeline-face)
      'mouse-face '+modeline-highlight-face
      'help-echo 'mode-line-mule-info-help-echo
      'local-map mode-line-coding-system-map))))

(defun +modeline--major-mode ()
  "Major mode in mode-line."
  (propertize
   (format-mode-line mode-name)
   'face (+modeline-face '+modeline-blue-face :weight 'bold)
   'help-echo "Major mode\nmouse-1: Display major mode menu\nmouse-2: Show help for major mode\nmouse-3: Toggle minor modes"
   'mouse-face '+modeline-highlight-face
   'local-map mode-line-major-mode-keymap))

(defun +modeline--vc-state-face (state-face)
  "Map vc STATE-FACE to a `+modeline' palette face."
  (pcase state-face
    ('vc-up-to-date-state '+modeline-green-face)
    ('vc-edited-state '+modeline-yellow-face)
    ('vc-locally-added-state '+modeline-cyan-face)
    ('vc-conflict-state '+modeline-red-face)
    ('vc-missing-state '+modeline-red-face)
    ('vc-removed-state '+modeline-gray-face)
    ('vc-ignored-state '+modeline-gray-face)
    ('vc-locked-state '+modeline-magenta-face)
    (_ '+modeline-green-face)))

(defun +modeline--vc-info ()
  "Version control info in mode-line."
  (when (and vc-mode buffer-file-name)
    (let ((mode (+modeline--escape (string-trim-left vc-mode))))
      (unless (string-empty-p mode)
        (propertize
         mode
         'face (+modeline-face
                (+modeline--vc-state-face (get-text-property 0 'face mode))
                :weight 'bold)
         'help-echo (get-text-property 0 'help-echo mode)
         'mouse-face '+modeline-highlight-face
         'local-map (get-text-property 0 'local-map mode))))))

(defvar-local +modeline--flymake nil)

(defvar +modeline--flymake-menu-map nil)

(defun +modeline--flymake-menu-map ()
  "Return the flymake menu keymap in mode-line."
  (or +modeline--flymake-menu-map
      (setq +modeline--flymake-menu-map
            (let ((map (make-sparse-keymap)))
              (keymap-set map "<mode-line> <mouse-1>" flymake-menu)
              map))))

(defun +modeline--update-flymake (&rest _)
  "Update cached flymake info in mode-line."
  (setq
   +modeline--flymake
   (let* ((known (hash-table-keys flymake--state))
          (running (flymake-running-backends))
          (disabled (flymake-disabled-backends))
          (reported (flymake-reporting-backends))
          (all-disabled (and disabled (null running)))
          (some-waiting (cl-set-difference running reported)))
     (cond
      (some-waiting 'waiting)
      ((null known) 'unknown)
      (all-disabled 'disabled)
      (t (let ((warning-level (warning-numeric-level :warning))
               (debug-level (warning-numeric-level :debug))
               (.error 0)
               (.warning 0)
               (.debug 0))
           (maphash (lambda (_b state)
                      (cl-loop
                       with diags = (flymake--state-diags state)
                       for diag in diags do
                       (let ((severity (flymake--lookup-type-property (flymake--diag-type diag) 'severity
                                                                      (warning-numeric-level :error))))
                         (cond ((> severity warning-level) (cl-incf .error))
                               ((> severity debug-level) (cl-incf .warning))
                               (t (cl-incf .debug))))))
                    flymake--state)
           (list .error .warning .debug)))))))

(defun +modeline--flymake ()
  "Flymake in mode-line."
  (when (and (bound-and-true-p flymake-mode) (bound-and-true-p flymake--state))
    (cond
     ((eq +modeline--flymake 'waiting)
      (propertize "!!" 'face (+modeline-face '+modeline-info-face)))
     ((eq +modeline--flymake 'unknown)
      (propertize "!!" 'face (+modeline-face '+modeline-gray-face)))
     ((eq +modeline--flymake 'disabled)
      (propertize "!!" 'face (+modeline-face '+modeline-warning-face)))
     ((consp +modeline--flymake)
      (let ((.error (nth 0 +modeline--flymake))
            (.warning (nth 1 +modeline--flymake))
            (.debug (nth 2 +modeline--flymake)))
        (propertize
         (concat
          (propertize "!" 'face (+modeline-face
                                 (cond ((> .error 0) '+modeline-error-face)
                                       ((> .warning 0) '+modeline-warning-face)
                                       (t '+modeline-info-face))))
          (propertize (number-to-string .error) 'face (+modeline-face '+modeline-error-face))
          "/"
          (propertize (number-to-string .warning) 'face (+modeline-face '+modeline-warning-face))
          "/"
          (propertize (number-to-string .debug) 'face (+modeline-face '+modeline-info-face)))
         'help-echo (format "Flymake\nerror:%d, warning:%d, debug:%d\nmouse-1: Flymake menu"
                            .error .warning .debug)
         'mouse-face '+modeline-highlight-face
         'local-map (+modeline--flymake-menu-map)))))))

(defcustom +modeline-left
  '(+modeline--buffer-info
    +modeline--position
    +modeline--multiple-cursors
    +modeline--selection-info)
  "List of items on the left of mode-line."
  :type '(repeat function)
  :group '+modeline)

(defcustom +modeline-right
  '(+modeline--eglot
    +modeline--buffer-encoding
    +modeline--major-mode
    +modeline--vc-info
    +modeline--flymake)
  "List of items on the right of mode-line."
  :type '(repeat function)
  :group '+modeline)

(defun +modeline--format (segments)
  "Return a string from a list of SEGMENTS."
  (mapconcat
   'identity
   (seq-remove
    (lambda (s) (or (null s) (string-empty-p s)))
    (mapcar
     (lambda (mod) (ignore-errors (funcall mod)))
     segments))
   (+modeline--wspc)))

(defun +modeline--enable ()
  "Enable +modeline."
  (setq-default mode-line-right-align-edge 'right-margin
                mode-line-format
                '((:eval (+modeline--spc))
                  (:eval (+modeline--format +modeline-left))
                  (:eval (+modeline--spc))
                  mode-line-format-right-align
                  (:eval (+modeline--spc))
                  (:eval (+modeline--format +modeline-right))
                  (:eval (+modeline--spc))))
  (advice-add #'flymake--handle-report :after #'+modeline--update-flymake))

(defun +modeline--disable ()
  "Disable +modeline."
  (setq-default mode-line-format +modeline--default-format)
  (advice-remove #'flymake--handle-report #'+modeline--update-flymake))

(define-minor-mode +modeline-mode
  "Toggle `+modeline' on or off."
  :group '+modeline
  :global t
  :lighter nil
  :keymap nil
  (if +modeline-mode
      (+modeline--enable)
    (+modeline--disable)))

(provide 'init-modeline)
;;; init-modeline.el ends here
