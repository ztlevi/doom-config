;;; autoload/prog.el -*- lexical-binding: t; -*-

(defun my/realgud-eval-nth-name-forward (n)
  (interactive "p")
  (save-excursion
    (let (name)
      (while (and (> n 0) (< (point) (point-max)))
        (let ((p (point)))
          (if (not (c-forward-name))
              (progn
                (c-forward-token-2)
                (when (= (point) p) (forward-char 1)))
            (setq name (buffer-substring-no-properties p (point)))
            (cl-decf n 1))))
      (when name
        (realgud:cmd-eval name)
        nil))))

(defun my/realgud-eval-nth-name-backward (n)
  (interactive "p")
  (save-excursion
    (let (name)
      (while (and (> n 0) (> (point) (point-min)))
        (let ((p (point)))
          (c-backward-token-2)
          (when (= (point) p) (backward-char 1))
          (setq p (point))
          (when (c-forward-name)
            (setq name (buffer-substring-no-properties p (point)))
            (goto-char p)
            (cl-decf n 1))))
      (when name
        (realgud:cmd-eval name)
        nil))))

(defun my/realgud-eval-region-or-word-at-point ()
  (interactive)
  (when-let*
      ((cmdbuf (realgud-get-cmdbuf))
       (process (get-buffer-process cmdbuf))
       (expr
        (if (evil-visual-state-p)
            (let ((range (evil-visual-range)))
              (buffer-substring-no-properties (evil-range-beginning range)
                                              (evil-range-end range)))
          (word-at-point)
          )))
    (with-current-buffer cmdbuf
      (setq realgud:process-filter-save (process-filter process))
      (set-process-filter process 'realgud:eval-process-output))
    (realgud:cmd-eval expr)
    ))

(defun +my//realtime-elisp-doc-function ()
  (-when-let* ((w (selected-window))
               (s (intern-soft (current-word))))
    (describe-symbol s)
    (select-window w)))

;;;###autoload
(defun +my/realtime-elisp-doc ()
  (interactive)
  (when (eq major-mode 'emacs-lisp-mode)
    (if (advice-function-member-p #'+my//realtime-elisp-doc-function eldoc-documentation-function)
        (remove-function (local 'eldoc-documentation-function) #'+my//realtime-elisp-doc-function)
      (add-function :after-while (local 'eldoc-documentation-function) #'+my//realtime-elisp-doc-function))))

;;;###autoload
(defun +my/realgud-eval-nth-name-forward (n)
  (interactive "p")
  (save-excursion
    (let (name)
      (while (and (> n 0) (< (point) (point-max)))
        (let ((p (point)))
          (if (not (c-forward-name))
              (progn
                (c-forward-token-2)
                (when (= (point) p) (forward-char 1)))
            (setq name (buffer-substring-no-properties p (point)))
            (cl-decf n 1))))
      (when name
        (realgud:cmd-eval name)))))

;;;###autoload
(defun +my/realgud-eval-nth-name-backward (n)
  (interactive "p")
  (save-excursion
    (let (name)
      (while (and (> n 0) (> (point) (point-min)))
        (let ((p (point)))
          (c-backward-token-2)
          (when (= (point) p) (backward-char 1))
          (setq p (point))
          (when (c-forward-name)
            (setq name (buffer-substring-no-properties p (point)))
            (goto-char p)
            (cl-decf n 1))))
      (when name
        (realgud:cmd-eval name)))))

;;;###autoload
(defun async-shell-command-no-window (command)
  "Requisite Documentation"
  (interactive)
  (let
      ((display-buffer-alist
        (list
         (cons
          "\\*Async Shell Command\\*.*"
          (cons #'display-buffer-no-window nil)))))
    ;; Auto-confirm prompts (e.g. "A command is running... kill it?")
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (async-shell-command
       command nil nil))))

;;;###autoload
(defun +my/run-command-in-term (name command &optional directory)
  "Run COMMAND in a new `ghostel-mode' buffer named after NAME, return the buffer.
DIRECTORY is the working directory, and defaults to `default-directory'.
Unlike `async-shell-command', the buffer is a real terminal, so COMMAND
can prompt for input (y/n questions, TUI menus, arrow keys, ...).  The
buffer is displayed before COMMAND starts, so the terminal is created at
its final size (a resize right after launch makes TUIs repaint badly).
The buffer is kept after COMMAND exits, so its output stays readable, and
evil is switched to normal state."
  (require 'ghostel)
  (let ((buffer (generate-new-buffer (format "*%s*" name))))
    (with-current-buffer buffer
      (setq default-directory
            (file-name-as-directory (expand-file-name (or directory default-directory)))))
    (pop-to-buffer buffer)
    (ghostel-exec buffer shell-file-name (list shell-command-switch command))
    ;; `ghostel-exec' resets the buffer's local variables, so set these after.
    (with-current-buffer buffer
      (setq-local ghostel-kill-buffer-on-exit nil)
      (add-hook 'ghostel-exit-functions
                (lambda (buf _event)
                  (when (buffer-live-p buf)
                    (with-current-buffer buf
                      (when (bound-and-true-p evil-local-mode)
                        (evil-normal-state)))))
                nil t))
    buffer))

;;;###autoload
(defun display-which-function ()
  (interactive)
  (message (which-function)))

;;;###autoload
(defun +cc/copy-lldb-breakpoint-of-current-line ()
  "Copy a pdb like breakpoint on the current line."
  (interactive)
  (kill-new
   (concat "b " (file-name-nondirectory (buffer-file-name))
           " : " (number-to-string (line-number-at-pos)))))

;;;###autoload
(defun +go/copy-go-test-run-cmd ()
  "Run single test at point."
  (interactive)
  (if (string-match "_test\\.go" buffer-file-name)
      (save-excursion
        (re-search-backward "^func[ ]+\\(([[:alnum:]]*?[ ]?[*]?[[:alnum:]]+)[ ]+\\)?\\(Test[[:alnum:]_]+\\)(.*)")
        (let ((cmd (concat "go test "
                           "./" (file-relative-name (file-name-directory (buffer-file-name)) (doom-project-root))
                           " -test.v " "-run" "='^\\Q" (match-string-no-properties 2) "\\E$'")))
          (message cmd)
          (kill-new cmd)))
    (error "Must be in a _test.go file")))

;;;###autoload
(defun +go/copy-go-test-dlv-cmd ()
  "Copy go test cmd."
  (interactive)
  (if (string-match "_test\\.go" buffer-file-name)
      (save-excursion
        (re-search-backward "^func[ \t]+\\(\\(\\w\\|\\s_\\)+\\)")
        (let ((cmd (concat "dlv test --init=breakpoints.dlv "
                           "./" (file-relative-name (file-name-directory (buffer-file-name)) (doom-project-root))
                           " -- -test.v -test.run "
                           "\"^" (match-string 1) "$\""
                           )))
          (message cmd)
          (kill-new cmd)))
    (error "Must be in a _test.go file")))

;;;###autoload
(defun +go/copy-go-breakpoint ()
  "Copy go breakpoint."
  (interactive)
  (let ((cmd (concat "b " (file-relative-name (buffer-file-name) (doom-project-root))
                     ":" (number-to-string (line-number-at-pos)))))
    (message cmd)
    (kill-new cmd)))

;;;###autoload
(defun +go/insert-go-breakpoint ()
  "Insert go breakpoint to breakpoints.dlv."
  (interactive)
  (let ((breakpoint-file (concat (doom-project-root) "breakpoints.dlv"))
        (cmd (concat "b " (file-relative-name (buffer-file-name) (doom-project-root))
                     ":" (number-to-string (line-number-at-pos)) "\n")))
    (with-temp-buffer
      (unless (file-exists-p breakpoint-file)
        (insert "continue")
        (write-file breakpoint-file))
      (find-file breakpoint-file)
      (goto-char (point-min))
      (insert cmd)
      (save-buffer)
      (kill-buffer))))

;; modified from `dape-breakpoint-save'
;;;###autoload
(defun +go/write-project-breakpoints ()
  "Write dape breakpoints to breakpoints.dlv file in project root."
  (interactive)
  (when (eq major-mode 'go-ts-mode)
    (let ((project-root (doom-project-root))
          (breakpoint-file (concat (doom-project-root) "breakpoints.dlv"))
          (result ""))
      (cl-loop for breakpoint in dape--breakpoints
               for path = (dape--breakpoint-file-name breakpoint)
               for line = (dape--breakpoint-line breakpoint)
               for condition = (dape--breakpoint-value breakpoint)
               when (and path (string-prefix-p project-root path))
               do (setq result (concat result "b "
                                       (file-relative-name path project-root)
                                       ":"
                                       (number-to-string line)
                                       (if condition (concat " " condition) "")
                                       "\n")))
      (with-temp-buffer
        (insert result)
        (insert "continue")
        (write-file breakpoint-file)))))

;;;###autoload
(defun +ai/copy-current-line (&optional full-path)
  "Copy the context of current line.
With prefix argument FULL-PATH, use the full file path instead of
the project-relative path."
  (interactive "P")
  (let* ((path (if full-path
                   (buffer-file-name)
                 (file-relative-name (buffer-file-name) (doom-project-root))))
         (cmd (concat "Given `" path
                      "` line " (number-to-string (line-number-at-pos)) " as context.\n")))
    (message cmd)
    (kill-new cmd)))

;;;###autoload
(defun +ai/copy-current-function (&optional full-path)
  "Copy the context of current function.
With prefix argument FULL-PATH, use the full file path instead of
the project-relative path."
  (interactive "P")
  (let* ((path (if full-path
                   (buffer-file-name)
                 (file-relative-name (buffer-file-name) (doom-project-root))))
         (cmd (concat "Given `" path
                      "` line " (number-to-string
                                 (save-excursion (beginning-of-defun) (line-number-at-pos))) " as context.\n")))
    (message cmd)
    (kill-new cmd)))

;;;###autoload
(defun +ai/start-claude-bg-session (&optional plan)
  "Pop up a buffer to edit an input, then start claude on it in the background.
Claude runs as a detached herdr-core terminal (`hc run --bg'), not as a
`claude --bg' job.  The herdr-app Agents panel lists it; opening it there, or
stepping to it with Cmd-] / Cmd-[, attaches it to a tab of that machine's
\"Agents\" space.  When Emacs runs on a remote host (or in a TRAMP buffer),
the terminal is started on that host's core, so it lands in that host's space.
With prefix argument PLAN, start claude in plan mode (`--permission-mode plan').
Confirm with \\[read-string-from-buffer-edit-done] (C-c C-c), abort with C-c C-k."
  (interactive "P")
  (let ((input (read-string-from-buffer
                (if plan "Claude prompt (Plan Mode)" "Claude prompt") "")))
    (unless (string-empty-p (string-trim input))
      (let* ((dir (or (vc-git-root default-directory) default-directory))
             (title (truncate-string-to-width
                     (car (split-string (string-trim input) "\n")) 60 nil nil "…"))
             (hc (or (executable-find "hc" (file-remote-p default-directory)) "hc"))
             ;; A login+interactive shell gives claude the normal environment.
             ;; When claude exits the terminal stays and becomes that shell, so its
             ;; tab does not close; the label is flipped to `ended' so the herdr
             ;; Agents panel stops listing the terminal as a Claude agent.
             (args (append
                    (list "run" "--bg" "--json" "--keep" "--no-parent"
                          "--label" "acario.agent=claude"
                          "--label" (concat "acario.title=" title)
                          "--cwd" (file-local-name (expand-file-name dir))
                          "--" "sh" "-c"
                          "exec \"${SHELL:-/bin/zsh}\" -lic 'claude \"$@\"; hc label \"$HC_TERMINAL_ID\" acario.agent=ended >/dev/null 2>&1; exec \"${SHELL:-/bin/zsh}\" -li' claude \"$@\""
                          "sh")
                    (when plan (list "--permission-mode" "plan"))
                    (list input)))
             (errfile (make-temp-file "claude-bg-err")))
        (unwind-protect
            (with-temp-buffer
              (let ((default-directory dir))
                (if (zerop (apply #'process-file hc nil (list t errfile) nil args))
                    (message "Claude started (%s): open it from the Agents panel"
                             (or (ignore-errors
                                   (alist-get 'address
                                              (json-parse-string
                                               (buffer-string) :object-type 'alist)))
                                 "?"))
                  (user-error "hc run failed: %s"
                              (string-trim
                               (with-temp-buffer
                                 (insert-file-contents errfile)
                                 (buffer-string)))))))
          (delete-file errfile))))))

;;;###autoload
(defun +ai/start-pi-bg-session ()
  "Pop up a buffer to edit an input, then start a pi session on it in the background.
Like `+ai/start-claude-bg-session', but runs `pi' with the input as its first
message in a detached herdr-core terminal (`hc run --bg'), in the project root.
When Emacs runs on a remote host (or in a TRAMP buffer), the terminal is started
on that host's core.  Attach with `hc'.
Confirm with \\[read-string-from-buffer-edit-done] (C-c C-c), abort with C-c C-k."
  (interactive)
  (let ((input (read-string-from-buffer "Pi prompt" "")))
    (unless (string-empty-p (string-trim input))
      (let* ((dir (or (vc-git-root default-directory) default-directory))
             (title (truncate-string-to-width
                     (car (split-string (string-trim input) "\n")) 60 nil nil "…"))
             (hc (or (executable-find "hc" (file-remote-p default-directory)) "hc"))
             ;; A login+interactive shell gives pi the normal environment.  When pi
             ;; exits the terminal stays and becomes that shell.
             (args (list "run" "--bg" "--json" "--keep" "--no-parent"
                         "--label" "acario.agent=pi"
                         "--label" (concat "acario.title=" title)
                         "--cwd" (file-local-name (expand-file-name dir))
                         "--" "sh" "-c"
                         "exec \"${SHELL:-/bin/zsh}\" -lic 'pi \"$@\"; hc label \"$HC_TERMINAL_ID\" acario.agent=ended >/dev/null 2>&1; exec \"${SHELL:-/bin/zsh}\" -li' pi \"$@\""
                         "sh" input))
             (errfile (make-temp-file "pi-bg-err")))
        (unwind-protect
            (with-temp-buffer
              (let ((default-directory dir))
                (if (zerop (apply #'process-file hc nil (list t errfile) nil args))
                    (message "Pi started (%s): attach with `hc'"
                             (or (ignore-errors
                                   (alist-get 'address
                                              (json-parse-string
                                               (buffer-string) :object-type 'alist)))
                                 "?"))
                  (user-error "hc run failed: %s"
                              (string-trim
                               (with-temp-buffer
                                 (insert-file-contents errfile)
                                 (buffer-string)))))))
          (delete-file errfile))))))

;;;###autoload
(defun +java/copy-java-class-path ()
  "Copy the fully qualified Java class name to clipboard."
  (interactive)
  (unless (or (eq major-mode 'java-mode)
              (eq major-mode 'java-ts-mode))
    (user-error "Not in a Java buffer"))
  (let* ((package (save-excursion
                    (goto-char (point-min))
                    (when (re-search-forward "^package \\([^;]+\\);" nil t)
                      (match-string 1))))
         (class (save-excursion
                  (goto-char (point-min))
                  (when (re-search-forward "^public \\(?:class\\|interface\\|enum\\) \\([A-Za-z0-9_]+\\)" nil t)
                    (match-string 1))))
         (fqn (if (and package class)
                  (concat package "." class)
                class)))
    (when fqn
      (kill-new fqn)
      (message "Copied: %s" fqn))))
