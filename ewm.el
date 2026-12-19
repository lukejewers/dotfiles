;;; ewm.el --- EWM (Emacs Wayland Manager) configuration -*- lexical-binding: t; -*-

(use-package ewm
  :ensure nil
  :load-path "~/opt/ewm/lisp"
  :demand t
  :preface
  (defun my-ewm--emacs-buffer-p (buf)
    (and (buffer-live-p buf)
         (not (ewm-surface-buffer-p buf))
         (not (string-prefix-p " " (buffer-name buf)))))
  (defun my-ewm--app-buffers (pattern)
    (let ((case-fold-search t))
      (seq-filter
       (lambda (buf)
         (and (ewm-surface-buffer-p buf)
              (string-match-p pattern (or (buffer-local-value 'ewm-surface-app buf) ""))))
       (buffer-list))))
  (defun my-ewm-focus-emacs ()
    "Focus an Emacs buffer, preferring one visible on the current frame."
    (interactive)
    (unless (my-ewm--emacs-buffer-p (current-buffer))
      (if-let* ((win (seq-find (lambda (w) (my-ewm--emacs-buffer-p (window-buffer w)))
                               (window-list nil 'no-minibuf))))
          (select-window win)
        (switch-to-buffer
         (or (seq-find #'my-ewm--emacs-buffer-p (buffer-list))
             (get-buffer-create "*scratch*"))))))
  (defun my-ewm-focus-or-launch (pattern command)
    "Focus an EWM surface matching PATTERN, or launch COMMAND."
    (let ((bufs (my-ewm--app-buffers pattern))
          (cur (current-buffer)))
      (cond
       ((memq cur bufs)
        (when-let* ((other (cadr (member cur (append bufs bufs)))))
          (unless (eq other cur)
            (if-let* ((win (get-buffer-window other)))
                (select-window win)
              (switch-to-buffer other)))))
       ((seq-some (lambda (buf)
                    (when-let* ((win (get-buffer-window buf)))
                      (select-window win)
                      t))
                  bufs))
       (bufs
        (switch-to-buffer (car bufs)))
       (t
        (let ((ewm-launch-hint
               (list :frame-surface-id (frame-parameter nil 'ewm-surface-id))))
          (start-process command nil command))))))
  (defun my-ewm-focus-firefox ()
    "Focus Firefox or launch it."
    (interactive)
    (my-ewm-focus-or-launch "firefox" "firefox"))
  (defun my-ewm-focus-ghostty ()
    "Focus Ghostty or launch it."
    (interactive)
    (my-ewm-focus-or-launch "ghostty" "ghostty"))
  (defun my-ewm-kill ()
    "Close the focused Wayland surface, split window, or frame."
    (interactive)
    (cond
     ((ewm-surface-buffer-p (current-buffer)) (kill-current-buffer))
     ((not (one-window-p)) (delete-window))
     (t (ewm-frame-close))))
  (defun my-ewm-workspace-select ()
    "Select workspace (frame) N from the digit key pressed, creating one if needed."
    (interactive)
    (let* ((key (event-basic-type last-command-event))
           (n (and (integerp key) (<= ?1 key ?9) (- key ?0)))
           (output (and n (ewm--frame-output (ewm--focused-frame))))
           (count (length (and output (ewm-get-strip-frame-ids output)))))
      (when n
        (if (<= n count)
            (ewm-action-module (list 'focus-nth-frame :n n))
          (ewm-frame-new)))))
  (defun my-ewm-lock ()
    (interactive)
    (start-process "swaylock" nil "swaylock"))
  (defun my-ewm-fuzzel ()
    (interactive)
    (start-process "fuzzel" nil "fuzzel"))
  (defun my-ewm-screenshot ()
    (interactive)
    (let ((file (expand-file-name
                 (format-time-string "screenshot-%Y%m%d-%H%M%S.png")
                 "~/Screenshots")))
      (make-directory (file-name-directory file) t)
      (start-process "grim" nil "grim" file)))
  (defun my-ewm-screenshot-region ()
    (interactive)
    (let ((file (expand-file-name
                 (format-time-string "screenshot-%Y%m%d-%H%M%S.png")
                 "~/Screenshots")))
      (make-directory (file-name-directory file) t)
      (start-process-shell-command
       "grim-region" nil
       (format "grim -g \"$(slurp)\" %s" (shell-quote-argument file)))))
  :custom
  (ewm-input-config
   '((keyboard :xkb-layouts "gb"
               :xkb-variants "mac"
               :xkb-options "altwin:meta_alt"
               :repeat-rate 36
               :repeat-delay 225)
     (touchpad :tap t
               :natural-scroll t
               :middle-emulation t
               :click-method "clickfinger")
     ("PS/2 Logitech Mouse" :accel-profile "flat"
                            :accel-speed 1.0
                            :scroll-method "on-button-down")))
  :config
  (define-keymap :keymap ewm-mode-map
    ;; Emacs intercepts (C-x, M-x, C-h, C-u are already intercepted by default)
    "M-o"         (ewm-key :intercept)
    "C-."         (ewm-key :intercept)
    ;; Sway $hyper (C-s-) mirrors: focus
    "C-s-<left>"  (ewm-key #'ewm-focus-left :repeat)
    "C-s-<right>" (ewm-key #'ewm-focus-right :repeat)
    "C-s-<up>"    (ewm-key #'ewm-focus-up :repeat)
    "C-s-<down>"  (ewm-key #'ewm-focus-down :repeat)
    ;; Sway $hyper mirrors: apps
    "C-s-j"       (ewm-key #'my-ewm-focus-emacs :fullscreen)
    "C-s-k"       (ewm-key #'my-ewm-focus-firefox :fullscreen)
    "C-s-l"       (ewm-key #'my-ewm-focus-ghostty :fullscreen)
    "C-s-SPC"     (ewm-key #'my-ewm-fuzzel :fullscreen)
    ;; Compositor actions (splits/windows use standard Emacs C-x 0/1/2/3)
    "C-s-f"       (ewm-key #'ewm-toggle-fullscreen :fullscreen)
    "C-s-w"       (ewm-key #'my-ewm-kill :fullscreen)
    "C-s-d"       #'ewm-floating-toggle
    ;; Workspaces (frames on the strip)
    "C-s-1"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-2"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-3"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-4"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-5"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-6"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-7"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    "C-s-8"       (ewm-key #'my-ewm-workspace-select :fullscreen)
    ;; Lock & screenshots
    "s-l"         (ewm-key #'my-ewm-lock :fullscreen)
    "<Print>"     (ewm-key #'my-ewm-screenshot :fullscreen)
    "C-s-s"       (ewm-key #'my-ewm-screenshot-region :fullscreen)))

;; Optional machine-specific overrides (e.g. ewm-output-config)
(load (expand-file-name "~/.config/ewm/config.local.el") t t)
