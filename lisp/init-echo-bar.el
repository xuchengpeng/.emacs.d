;;; init-echo-bar.el --- Display text at end of the echo area  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'timer)

(defgroup echo-bar nil
  "Display text at end of the echo area."
  :group 'applications)

(defcustom echo-bar-modules
  '(echo-bar--input-method
    echo-bar--hostname
    echo-bar--text-scale
    echo-bar--time)
  "List of items displayed in the echo bar."
  :group 'echo-bar
  :type '(list function))

(defcustom echo-bar-right-padding 0
  "Number of columns between the text and the right edge of the window."
  :group 'echo-bar
  :type 'number)

(defcustom echo-bar-minibuffer t
  "If non-nil, also display the echo bar when in the minibuffer."
  :group 'echo-bar
  :type 'boolean)

(defcustom echo-bar-update-interval 1
  "Interval in seconds between updating the echo bar contents.

If nil, don't update the echo bar automatically."
  :group 'echo-bar
  :type 'number)

(defcustom echo-bar-separator " "
  "Default string for the separator between modules."
  :group 'echo-bar
  :type 'string)

(defface echo-bar-default-face
  '((t :inherit default))
  "Echo bar default face."
  :group 'echo-bar)

(defface echo-bar-red-face
  '((((background light)) :foreground "#a60000")
    (((background dark)) :foreground "#ff5f59")
    (t :inherit echo-bar-default-face))
  "Echo bar red face."
  :group 'echo-bar)

(defface echo-bar-green-face
  '((((background light)) :foreground "#006800")
    (((background dark)) :foreground "#44bc44")
    (t :inherit echo-bar-default-face))
  "Echo bar green face."
  :group 'echo-bar)

(defface echo-bar-yellow-face
  '((((background light)) :foreground "#6f5500")
    (((background dark)) :foreground "#d0bc00")
    (t :inherit echo-bar-default-face))
  "Echo bar yellow face."
  :group 'echo-bar)

(defface echo-bar-blue-face
  '((((background light)) :foreground "#0031a9")
    (((background dark)) :foreground "#2fafff")
    (t :inherit echo-bar-default-face))
  "Echo bar blue face."
  :group 'echo-bar)

(defface echo-bar-magenta-face
  '((((background light)) :foreground "#721045")
    (((background dark)) :foreground "#feacd0")
    (t :inherit echo-bar-default-face))
  "Echo bar magenta face."
  :group 'echo-bar)

(defface echo-bar-cyan-face
  '((((background light)) :foreground "#005e8b")
    (((background dark)) :foreground "#00d3d0")
    (t :inherit echo-bar-default-face))
  "Echo bar cyan face."
  :group 'echo-bar)

(defface echo-bar-gray-face
  '((((background light)) :foreground "#595959")
    (((background dark)) :foreground "#989898")
    (t :inherit echo-bar-default-face))
  "Echo bar gray face."
  :group 'echo-bar)

(defvar text-scale-mode-lighter)

(defun echo-bar--input-method ()
  "Input method info."
  (when current-input-method-title
    (propertize current-input-method-title 'face '(:inherit (bold echo-bar-magenta-face)))))

(defun echo-bar--text-scale ()
  "Text scale info."
  (when (bound-and-true-p text-scale-mode)
    (propertize (format "(%s)" text-scale-mode-lighter) 'face 'echo-bar-gray-face)))

(defun echo-bar--hostname ()
  "Display remote hostname."
  (when buffer-file-name
    (when-let* ((host (file-remote-p buffer-file-name 'host)))
      (propertize (concat "@" host) 'face 'echo-bar-cyan-face))))

(defun echo-bar--time ()
  "Display time."
  (propertize (format-time-string "%b %d %H:%M") 'face 'echo-bar-gray-face))

(defvar echo-bar-overlays nil
  "List of overlays displaying the echo bar contents.")

(defun echo-bar--minibuffer-setup ()
  "Setup the echo bar in the minibuffer."
  (when echo-bar-minibuffer
    ;; Remove all dead overlays from the list
    (setq echo-bar-overlays (seq-filter #'overlay-buffer echo-bar-overlays))
    ;; Reuse the overlay already living in this minibuffer buffer instead of
    ;; piling up a new one on every minibuffer invocation.
    (unless (seq-find (lambda (o) (eq (overlay-buffer o) (current-buffer)))
                      echo-bar-overlays)
      (let ((new-overlay (make-overlay (point-max) (point-max) nil t t)))
        (overlay-put new-overlay 'priority 1)
        (push new-overlay echo-bar-overlays)))
    (echo-bar-update)))

(defun echo-bar--str-len (str)
  "Return the width of STR in columns, rounded up."
  ;; Measure in the minibuffer window so the correct face/font applies.
  (with-selected-window (minibuffer-window (selected-frame))
    (let ((width (frame-char-width))
          (len (string-pixel-width str)))
      (+ (/ len width)
         (if (zerop (% len width)) 0 1)))))  ; round up to whole columns

(defun echo-bar-set-text (text)
  "Set the text displayed by the echo bar to TEXT."
  (let* ((wid (+ (echo-bar--str-len text) echo-bar-right-padding
                 (if (and (display-graphic-p)
                          (> (nth 1 (window-fringes
                                     (minibuffer-window (selected-frame)))) 0)
                          (<= echo-bar-right-padding 0))
                     1
                   0)))
         ;; Right-align the text; the bar always renders in the
         ;; minibuffer window (which doubles as the echo area).
         (content (concat (propertize " " 'cursor 1 'display
                                      `(space :align-to (- right-fringe ,wid)))
                          text))
         ;; Wrap onto the next line when the overlay's own buffer content
         ;; wraps or is truncated (on continuation lines the align-to
         ;; target is measured from the logical line start, so the
         ;; padding space collapses and the bar loses its alignment), or
         ;; when its last line leaves no room for the bar.
         (max-len (- (frame-width) wid 2)))
    (dolist (o echo-bar-overlays)
      (when-let* ((buf (overlay-buffer o)))
        (overlay-put o 'after-string
                     (if (with-current-buffer buf
                           (or (> (point-max) (frame-width))
                               (> (mod (point-max) (frame-width)) max-len)))
                         (concat "\n" content)
                       content))))))

(defun echo-bar-update ()
  "Update the text in the echo bar."
  ;; Evaluate the modules in the buffer the user is working in: the
  ;; timer may fire from arbitrary contexts, and during minibuffer
  ;; activity `selected-window' is the minibuffer window itself, so
  ;; fall back to the window selected before the minibuffer was
  ;; entered.
  (let* ((pre-win (minibuffer-selected-window))
         (win (if (window-live-p pre-win) pre-win (selected-window))))
    (echo-bar-set-text
     (with-current-buffer (window-buffer win)
       (mapconcat
        #'identity
        (seq-remove
         (lambda (s) (or (null s) (string-empty-p s)))
         (mapcar (lambda (mod) (ignore-errors (funcall mod))) echo-bar-modules))
        echo-bar-separator)))))

(defun echo-bar-enable ()
  "Enable echo-bar."
  (echo-bar-disable)

  ;; Create overlays in the echo-area buffers and *Minibuf-0*.  The
  ;; latter needs a seed space: an entirely empty buffer shows no
  ;; after-string.
  (dolist (buf '(" *Echo Area 0*" " *Echo Area 1*" " *Minibuf-0*"))
    (with-current-buffer (get-buffer-create buf)
      (remove-overlays (point-min) (point-max))
      (when (and (string= (buffer-name) " *Minibuf-0*")
                 (= (point-min) (point-max)))
        (insert " "))
      (push (make-overlay (point-max) (point-max) nil t t) echo-bar-overlays)))

  ;; Start the timer to automatically update
  (when echo-bar-update-interval
    (run-with-timer 0.5 echo-bar-update-interval 'echo-bar-update))
  ;; Update immediately
  (echo-bar-update)

  ;; Add the setup function to the minibuffer hook
  (add-hook 'minibuffer-setup-hook #'echo-bar--minibuffer-setup))

(defun echo-bar-disable ()
  "Disable echo-bar."
  ;; Remove echo-bar overlays
  (mapc 'delete-overlay echo-bar-overlays)
  (setq echo-bar-overlays nil)

  ;; Cancel the update timer
  (cancel-function-timers #'echo-bar-update)

  ;; Remove the setup function from the minibuffer hook
  (remove-hook 'minibuffer-setup-hook #'echo-bar--minibuffer-setup))

(define-minor-mode echo-bar-mode
  "Display text at end of the echo area."
  :global t
  (if echo-bar-mode
      (echo-bar-enable)
    (echo-bar-disable)))

(provide 'init-echo-bar)
;;; init-echo-bar.el ends here
