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

(defun my-command-mode--tty-update-cursor (&optional frame-or-window)
  "Update TTY cursor shape (DECSCUSR) for `my-command-mode'."
  (let ((frame (cond ((framep frame-or-window) frame-or-window)
                     ((windowp frame-or-window) (window-frame frame-or-window))
                     (t (selected-frame)))))
    (when (and (not noninteractive) (frame-live-p frame) (eq (framep frame) t))
      (let ((state (with-current-buffer (window-buffer (frame-selected-window frame))
                     (if (bound-and-true-p my-command-mode) 'command 'insert))))
        (unless (eq state (frame-parameter frame 'my-command-mode--cursor-state))
          (set-frame-parameter frame 'my-command-mode--cursor-state state)
          (send-string-to-terminal (if (eq state 'insert) "\e[5 q" "\e[0 q") frame))))))

(defun my-command-mode--tty-reset-cursor (&optional terminal)
  "Reset TTY cursor shape to terminal default on TERMINAL (or all TTYs)."
  (unless noninteractive
    (dolist (target (if terminal (list terminal) (terminal-list)))
      (when (eq (terminal-live-p target) t)
        (send-string-to-terminal "\e[0 q" target)))))

(dolist (hook '(window-selection-change-functions
                window-buffer-change-functions
                after-make-frame-functions
                tty-setup-hook
                emacs-startup-hook))
  (add-hook hook #'my-command-mode--tty-update-cursor))
(add-hook 'suspend-resume-hook
          (lambda ()
            (set-frame-parameter (selected-frame) 'my-command-mode--cursor-state nil)
            (my-command-mode--tty-update-cursor)))
(dolist (hook '(suspend-hook delete-terminal-functions kill-emacs-hook))
  (add-hook hook #'my-command-mode--tty-reset-cursor))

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
    (my-command-mode--tty-update-cursor)))

(provide 'my-command-mode)
