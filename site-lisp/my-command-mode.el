;;; my-command-mode.el --- Minor mode for command entering  -*- lexical-binding: t; -*-

(add-hook 'after-change-major-mode-hook 'my-command-mode-if-appropriate)

(defvar my-command-exempt-major-modes
  '(Custom-mode
    Info-mode
    ag-mode
    calculator-mode
    calendar-mode
    cider-test-report-mode
    compilation-mode
    debugger-mode
    dired-mode
    edebug-mode
    ediff-mode
    eww-mode
    geben-breakpoint-list-mode
    git-commit-mode                     ; For versions prior to Magit 2.1.0
    grep-mode
    ibuffer-mode
    magit-popup-mode
    org-agenda-mode
    pdf-outline-buffer-mode
    recentf-dialog-mode
    sldb-mode
    sly-db-mode
    vc-annotate-mode
    occur-mode
    wdired-mode
    xref--xref-buffer-mode)
  "List of major modes that should not start with `my-command-mode' enabled.")

(defun my-command-mode-if-appropriate (&optional arg)
  "Toggle my-command-mode unless the buffer is excluded"
  (when (and
         (not (minibufferp))
         (not (memq major-mode my-command-exempt-major-modes))
    (my-command-mode arg))))

(defun my-command-mode-all (&optional arg)
  "Toggle `my-command-mode' in all buffers.

Toggle the mode if ARG is nil. Enable the mode If ARG is zero or a positive number. Disable the mode ARG is a negative number."
  (interactive)
  (let ((new-status
	 (cond
	  ((null arg) (if (bound-and-true-p my-command-mode) -1 1))
	  ((> 0 arg) -1)
	  (t 1))))
    (mapc (lambda (buffer)
            (with-current-buffer buffer
              (my-command-mode-if-appropriate new-status)))
          (buffer-list))))

(defvar my-command-mode-map (make-sparse-keymap))
(define-key my-command-mode-map (kbd "0") #'digit-argument)
(define-key my-command-mode-map (kbd "1") #'digit-argument)
(define-key my-command-mode-map (kbd "2") #'digit-argument)
(define-key my-command-mode-map (kbd "3") #'digit-argument)
(define-key my-command-mode-map (kbd "4") #'digit-argument)
(define-key my-command-mode-map (kbd "5") #'digit-argument)
(define-key my-command-mode-map (kbd "6") #'digit-argument)
(define-key my-command-mode-map (kbd "7") #'digit-argument)
(define-key my-command-mode-map (kbd "8") #'digit-argument)
(define-key my-command-mode-map (kbd "9") #'digit-argument)
(define-key my-command-mode-map (kbd "-") #'negative-argument)

(defvar my-command-mode-cursor-type '(box . 4)
  "`cursor-type' while `my-command-mode' is on.")

(defvar my-command-mode-insert-cursor-type 'bar
  "`cursor-type' while `my-command-mode' is off, i.e. typing text.")

(defun my-command-mode-current-cursor-type ()
  "The `cursor-type' for the current state of `my-command-mode'."
  (if my-command-mode my-command-mode-cursor-type my-command-mode-insert-cursor-type))

(defvar my-command-mode-insert-cursor-color "white"
  "Cursor color while `my-command-mode' is off.
While it is on, the cursor has its default color (the `cursor' face's spec
on GUI frames, or the terminal default via OSC 112 on TTY frames).")

(defvar my-command-mode-tty-cursor-sequence "\e[0 q"
  "DECSCUSR sequence for `my-command-mode' on TTY frames (terminal default).")

(defvar my-command-mode-tty-insert-cursor-sequence "\e[5 q"
  "DECSCUSR sequence while `my-command-mode' is off on TTY frames (blinking bar).")

(defun my-command-mode--tty-color-hex (color frame)
  "Convert COLOR to `#rrggbb' for OSC 12, falling back to COLOR itself."
  (let ((rgb (or (tty-color-standard-values color)
                 (color-values color frame))))
    (if rgb
        (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (ash c -8)) rgb))
      color)))

(defun my-command-mode--resolve-frame (&optional frame-or-window)
  "Return the frame for FRAME-OR-WINDOW, defaulting to `selected-frame'."
  (cond
   ((framep frame-or-window) frame-or-window)
   ((windowp frame-or-window) (window-frame frame-or-window))
   (t (selected-frame))))

(defun my-command-mode-update-cursor (&optional frame-or-window)
  "Update cursor appearance for `my-command-mode' in FRAME-OR-WINDOW.
On GUI frames this colors the `cursor' face; on TTY frames it sends
DECSCUSR cursor-shape and OSC 12/112 cursor-color escape sequences."
  (let* ((frame (my-command-mode--resolve-frame frame-or-window))
         (state (when (frame-live-p frame)
                  (with-current-buffer (window-buffer (frame-selected-window frame))
                    (if (bound-and-true-p my-command-mode) 'command 'insert)))))
    ;; Only touch the face or terminal on a state change, not on every window switch.
    (when (and state (not (eq state (frame-parameter frame 'my-command-mode--cursor-state))))
      (set-frame-parameter frame 'my-command-mode--cursor-state state)
      (cond
       ((display-graphic-p frame)
        (if (eq state 'insert)
            (set-face-background 'cursor my-command-mode-insert-cursor-color frame)
          ;; Back to the default: recompute the face from its theme/defface spec.
          (face-spec-recalc 'cursor frame)))
       ((and (not noninteractive) (eq (framep frame) t))
        (send-string-to-terminal
         (if (eq state 'insert)
             (concat my-command-mode-tty-insert-cursor-sequence
                     "\e]12;"
                     (my-command-mode--tty-color-hex my-command-mode-insert-cursor-color frame)
                     "\e\\")
           (concat my-command-mode-tty-cursor-sequence "\e]112\e\\"))
         frame))))))

(defun my-command-mode--tty-reset-cursor (&optional terminal)
  "Reset TTY cursor shape and color to terminal defaults on TERMINAL."
  (let ((target (or terminal (selected-frame))))
    (when (and (not noninteractive) (eq (terminal-live-p target) t))
      (when (framep target)
        (set-frame-parameter target 'my-command-mode--cursor-state nil))
      (send-string-to-terminal
       (concat my-command-mode-tty-cursor-sequence "\e]112\e\\")
       target))))

(defun my-command-mode--tty-reset-all-cursors ()
  "Reset TTY cursor shape on all live TTY terminals."
  (dolist (term (terminal-list))
    (my-command-mode--tty-reset-cursor term)))

(defun my-command-mode--tty-resume-cursor ()
  "Reapply `my-command-mode' cursor state after resuming from suspend."
  (let ((frame (selected-frame)))
    (when (frame-live-p frame)
      (set-frame-parameter frame 'my-command-mode--cursor-state nil)
      (my-command-mode-update-cursor frame))))

(add-hook 'window-selection-change-functions #'my-command-mode-update-cursor)
(add-hook 'window-buffer-change-functions #'my-command-mode-update-cursor)
(add-hook 'after-make-frame-functions #'my-command-mode-update-cursor)
(add-hook 'tty-setup-hook #'my-command-mode-update-cursor)
(add-hook 'emacs-startup-hook #'my-command-mode-update-cursor)
(add-hook 'suspend-hook #'my-command-mode--tty-reset-cursor)
(add-hook 'suspend-resume-hook #'my-command-mode--tty-resume-cursor)
(add-hook 'delete-terminal-functions #'my-command-mode--tty-reset-cursor)
(add-hook 'kill-emacs-hook #'my-command-mode--tty-reset-all-cursors)

(defvar hl-line-face)

(defun my-command-mode--hl-line-fix-eob (overlay)
  "Extend `hl-line' OVERLAY on an empty or newline-less final line.
At end-of-buffer without a trailing newline, `hl-line-move' produces a
zero-length overlay (empty line) or an overlay with no newline for
`:extend' to act on.  Attach a right-aligned `after-string' with
`hl-line-face' so the line still highlights across the window."
  (when (eq (overlay-buffer overlay) (current-buffer))
    (let ((b (overlay-start overlay))
          (e (overlay-end overlay)))
      (overlay-put
       overlay 'after-string
       (when (and b e (= e (point-max))
                  (or (= b e) (not (eq (char-before e) ?\n))))
         (propertize " "
                     'face hl-line-face
                     'cursor 1
                     'display '(space :align-to right)))))))

(with-eval-after-load 'hl-line
  (advice-add 'hl-line-move :after #'my-command-mode--hl-line-fix-eob))

;;;###autoload
(define-minor-mode my-command-mode "My command mode for modal editing"
  :lighter " Command"
  :keymap my-command-mode-map
  (if my-command-mode
      (progn
        (hl-line-mode +1)
        (overwrite-mode -1))
    (hl-line-mode -1))
  (setq-local cursor-type (my-command-mode-current-cursor-type))
  (when (eq (current-buffer) (window-buffer (selected-window)))
    (my-command-mode-update-cursor)))

(provide 'my-command-mode)
