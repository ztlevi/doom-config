;;; +git.el -*- lexical-binding: t; -*-

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; GIT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(after! git-link
  (setq git-link-open-in-browser nil
        git-link-use-commit t)

  (add-to-list 'git-link-remote-alist
               '("git\\.amazon\\.com" git-link-amazon-code))
  (add-to-list 'git-link-commit-remote-alist
               '("git\\.amazon\\.com" git-link-commit-amazon-code))
  (add-to-list 'git-link-remote-alist
               '("amazonaws\\.com" git-link-aws-codecommit))
  (add-to-list 'git-link-commit-remote-alist
               '("amazonaws\\.com" git-link-commit-aws-codecommit))

  ;; For some company still uses http git server
  ;; (add-to-list 'git-link-remote-alist
  ;;              '("git\\.dummy\\.com" git-link-github-http))
  ;; (add-to-list 'git-link-commit-remote-alist
  ;;              '("git\\.dummy\\.com" git-link-commit-github-http))

  ;; OVERRIDE
  (advice-add #'git-link--select-remote :override #'git-link--read-remote))

;; git's credential-cache helper leaves `git credential-cache--daemon' running
;; in the background (holding the process pipes open), so Emacs asks "Active
;; processes exist; kill them and exit anyway?" on quit. Don't query for git
;; processes. `confirm-kill-emacs' does not cover this prompt.
(defadvice! +git-no-query-on-exit-a (&rest _)
  :before #'save-buffers-kill-emacs
  (dolist (proc (process-list))
    (when (and (process-live-p proc)
               (string= "git" (file-name-nondirectory
                               (or (car-safe (process-command proc)) ""))))
      (set-process-query-on-exit-flag proc nil))))

(after! magit
  (setq magit-save-repository-buffers nil
        magit-diff-visit-prefer-worktree t
        git-commit-style-convention-checks nil
        magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)

  ;; Add git-credential-manager-core support
  (add-hook 'magit-process-prompt-functions
            'magit-process-git-credential-manager-core)

  ;; fix magit prompt for midway auth
  (cl-callf2 append '("Kerberos authentication failed.  Password:")
             magit-process-password-prompt-regexps)

  (magit-wip-mode t))


(after! forge
  ;; (push '("git.dummy.com" "git.dummy.com/api/v3" "git.dummy.com" forge-github-repository)
  ;;       forge-alist)

  ;; TEMP
  ;; (setq ghub-use-workaround-for-emacs-bug 'force)

  ;; Only show issues and pullreqs assigned to me. Toggle it off here.
  ;; (+my/forge-toggle-all-issues-and-pullreqs)
  )

;; delta uses bat for output. Making magit clean by changing the BAT style to minimal
(setenv "BAT_STYLE" "changes")
(use-package! magit-delta
  :after magit
  :init
  (when (executable-find "delta")
    (add-hook! magit-mode #'magit-delta-mode))
  :config
  (setq magit-delta-default-light-theme "GitHub")
  (setq magit-delta-default-dark-theme "OneHalfDark")
  )

(after! magit-todos
  (setq magit-todos-exclude-globs '("third-party/*" "third_party/*")))


;; magit-todos uses hl-todo-keywords
(custom-theme-set-faces! doom-theme
  `(hl-todo :foreground ,(doom-color 'bg)))
(after! hl-todo
  (setq hl-todo-color-background t
        hl-todo-keyword-faces
        `(("TODO"  . ,(doom-color 'orange))
          ("HACK"  . ,(doom-color 'orange))
          ("TEMP"  . ,(doom-color 'orange))
          ("DONE"  . ,(doom-color 'green))
          ("NOTE"  . ,(doom-color 'green))
          ("DONT"  . ,(doom-color 'red))
          ("DEBUG"  . ,(doom-color 'red))
          ("FAIL"  . ,(doom-color 'red))
          ("FIXME" . ,(doom-color 'red))
          ("XXX"   . ,(doom-color 'blue))
          ("XXXX"  . ,(doom-color 'blue)))))

(defun +git/kiro-commit ()
  "Use kiro-cli to generate a commit message from staged changes and commit."
  (interactive)
  (let ((default-directory (magit-toplevel)))
    (unless default-directory
      (user-error "Not in a git repository"))
    (async-shell-command
     (concat "echo 'create commit message based on git staged changes. "
             "Do not put Assist by AI at the end. "
             "DO NOT touch unstaged changes. "
             "Then create a git commit with that commit message with `git commit -m`. "
             "Then exit.' | kiro-cli chat --classic --agent kiro_default --trust-tools shell --model claude-sonnet-4.6-1m")
     "*kiro-commit*")
    (pop-to-buffer "*kiro-commit*")))

(defun +git/claude-commit ()
  "Use claude-code to generate a commit message from staged changes and commit."
  (interactive)
  (let ((default-directory (magit-toplevel)))
    (unless default-directory
      (user-error "Not in a git repository"))
    (async-shell-command
     (concat "claude -p 'Create a commit message based on git staged changes. "
             "Do not put Assist by AI at the end. "
             "DO NOT touch unstaged changes. "
             "Then create a git commit with that commit message with `git commit -m`. "
             "Then exit.' --allowedTools 'Bash(git diff:*)' 'Bash(git status:*)' 'Bash(git log:*)' 'Bash(git commit:*)'")
     "*claude-commit*")
    (pop-to-buffer "*claude-commit*")))
