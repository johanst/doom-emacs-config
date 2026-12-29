;;; my-config/utils.el -*- lexical-binding: t; -*-

(defun env-alist-from-key-value-file(file)
  "Given a file containing lines like KEY=value, produce a corresponding alist
like ((\"KEY1\" . \"value1\") (\"KEY2\" . \"value2\"))"
  (interactive "f.env file: ")
  (and
   (file-exists-p file)
   (with-temp-buffer
     (insert-file-contents file)
     (let ((alist '()))
       (while (re-search-forward "^\\([^#\n][^=\n]+\\)=\"?\\([^\"\n]+\\)\"?$" nil t)
         (push `(,(match-string 1) . ,(match-string 2)) alist))
       alist))))

(defun env-plist-from-alist(alist &optional include-keys)
  "Given an alist with KEY/VALUE elements, produce a plist like
(:KEY1 \"value\" :KEY2 \"value2\"). It happens to be just what eglot and
dape wants for use in its jsonrpc requests.

'include-keys' is a list of strings that specifies which keys
from the alist that should be used. may be used to filter only
specific keys. nil means every key is accepted."
  (interactive "xgimme an alist: ")
  (let ((plist '()))
    (dolist (item alist)
      (let ((key (car item))
            (value (cdr item)))
        (when (or (not include-keys) (member key include-keys))
          (setq plist (append plist (list (intern (concat ":" key)) value))))))
    plist))

(defun env-add-to-key-value-list-from-alist(alist &optional include-keys env-init)
  "Helper function."
  (interactive)
  (let ((env env-init))
    (dolist (item alist)
      (let ((key (car item))
            (value (cdr item)))
        (when (or (not include-keys) (member key include-keys))
          (progn
            (setq env
                  (cl-remove-if
                   (lambda(x) (string-prefix-p (concat key "=") x)) env))
            (push (concat key "=" value) env)))))
    env))

(defun env-get-process-environment-from-alist(alist &optional include-keys)
  "Given an alist with KEY/VALUE elements, combine the existing
process-environment with the alist so that the alist values adds
or replaces lines like 'KEY=VALUE' that can later on be used to
set the process-environment.

'include-keys' is a list of strings that specifies which keys
from the alist that should be used. may be used to filter only
specific keys. nil means every key is accepted."
  (interactive "xgimme an alist: ")
  (env-add-to-key-value-list-from-alist
   alist include-keys (copy-sequence process-environment)))

(defun env-key-value-list-from-alist(alist &optional include-keys)
  "Given an alist with KEY/VALUE elements, produce a list with KEY=VALUE elements.
Same format as `process-environment'.

'include-keys' is a list of strings that specifies which keys
from the alist that should be used. may be used to filter only
specific keys. nil means every key is accepted."
  (interactive "xgimme an alist: ")
  (env-add-to-key-value-list-from-alist
   alist include-keys nil))

(defconst my-wsl-p
  (and (eq system-type 'gnu/linux)
       (file-readable-p "/proc/sys/kernel/osrelease")
       (with-temp-buffer
         (insert-file-contents "/proc/sys/kernel/osrelease")
         (let ((case-fold-search t))
           (not (null (search-forward "microsoft" nil t))))))
  "Whether Emacs is running under WSL.")

(defvar my-worktree-setup-hook nil
  "Hook run in the new worktree's Dired buffer after creation.")

(defun my-create-worktree ()
  "Create a Git worktree under <main-worktree>.worktrees and open it."
  (interactive)
  (require 'magit)
  (let ((main (car (magit-list-worktrees))))
    (unless (and main (not (nth 3 main)))
      (user-error "No main Git worktree found"))
    (let* ((parent (concat (directory-file-name (car main)) ".worktrees"))
           (name (string-trim
                  (read-string (format "Worktree name in %s: "
                                       (abbreviate-file-name parent))))))
      (when (or (member name '("" "." ".."))
                (string-match-p "[/\\\\]" name))
        (user-error "Enter a worktree name, not a path"))
      (let ((directory (file-name-concat parent name)))
        (when (or (file-exists-p directory) (file-symlink-p directory))
          (user-error "Worktree path already exists: %s" directory))
        (let ((buffer (vc-add-working-tree 'Git directory)))
          (with-current-buffer buffer
            (run-hooks 'my-worktree-setup-hook)))))))

(defun my-worktree-buffers (directory)
  "Return the live file and non-file buffers belonging to DIRECTORY."
  (let ((fallback (when-let* ((name (bound-and-true-p doom-fallback-buffer-name)))
                    (get-buffer name))))
    (seq-filter
     (lambda (buffer)
       ;; Shared UI buffers can inherit the last project's directory.
       (unless (or (eq buffer fallback) (minibufferp buffer))
         (with-current-buffer (or (buffer-base-buffer buffer) buffer)
           (when-let* ((path (or buffer-file-name default-directory)))
             (and (equal (file-remote-p path) (file-remote-p directory))
                  (or (string-prefix-p directory (expand-file-name path))
                      (file-in-directory-p path directory)))))))
     (buffer-list))))

(defun my-worktree-git (directory &rest args)
  "Run Git with ARGS in DIRECTORY, returning output or reporting an error."
  (let ((default-directory directory))
    (with-temp-buffer
      (unless (eq 0 (apply #'magit-process-git '(t t) args))
        (user-error "Git: %s" (string-trim (buffer-string))))
      (buffer-string))))

(defun my-delete-worktree ()
  "Confirm and delete the current linked worktree and its local branch.
Warn about unsaved buffers, uncommitted work, and commits not in the
primary checkout."
  (interactive)
  (require 'magit)
  (require 'project)
  (let* ((directory (or (magit-toplevel) (user-error "Not in a Git worktree")))
         (worktrees (magit-list-worktrees))
         (primary (caar worktrees))
         (worktree (seq-find (lambda (entry)
                               (file-equal-p (car entry) directory))
                             (cdr worktrees))))
    (unless (and worktree primary (not (nth 3 (car worktrees))))
      (user-error "Only linked worktrees with a primary checkout can be deleted"))
    (when (nth 5 worktree)
      (user-error "Worktree is locked: %s" directory))
    (when (seq-some (lambda (entry)
                      (and (not (eq entry worktree))
                           (file-in-directory-p (car entry) directory)))
                    worktrees)
      (user-error "Another worktree is inside %s" directory))
    (let* ((status-args '("status" "--porcelain=v1" "-z" "--untracked-files=all"))
           (status (apply #'my-worktree-git directory status-args))
           (dirty (not (string-empty-p status)))
           (head (or (magit-rev-parse-safe "HEAD") (user-error "No worktree HEAD")))
           (branch (magit-get-current-branch))
           (primary-directory (file-name-as-directory primary))
           (base (let ((default-directory primary-directory))
                   (magit-rev-parse-safe "HEAD")))
           (base-name (let ((default-directory primary-directory))
                        (or (magit-get-current-branch) "the primary checkout")))
           (buffers (my-worktree-buffers directory))
           (shells (seq-filter (lambda (buffer)
                                 (with-current-buffer buffer
                                   (derived-mode-p 'agent-shell-mode)))
                               buffers))
           (unsaved (seq-count (lambda (buffer)
                                 (with-current-buffer buffer
                                   (and buffer-file-name (buffer-modified-p))))
                               buffers)))
      (when (and branch (seq-some (lambda (entry)
                                    (and (not (eq entry worktree))
                                         (equal branch (nth 2 entry))))
                                  worktrees))
        (user-error "Branch %s is also checked out in another worktree" branch))
      (unless (yes-or-no-p
               (concat (format "Delete worktree %s%s?\n"
                               (abbreviate-file-name directory)
                               (if branch (format " and local branch %s" branch) ""))
                       (when dirty "Uncommitted or untracked files will be lost.\n")
                       (when (or (not base) (not (magit-rev-ancestor-p head base)))
                         (format "This checkout has commits not in %s.\n" base-name))
                       (when (> unsaved 0)
                         (format "%d file buffer(s) have unsaved edits.\n" unsaved))
                       (when shells "Agent Shell sessions will close, including unsent prompts.\n")))
        (user-error "Worktree deletion cancelled"))
      ;; Let Agent Shell close its own viewports and diffs before other buffers.
      (dolist (buffer (append shells buffers))
        (when (buffer-live-p buffer)
          (kill-buffer buffer)
          (when (buffer-live-p buffer)
            (user-error "Worktree kept: could not close %s (%s)"
                        (buffer-name buffer)
                        (buffer-local-value 'major-mode buffer)))))
      (unless (and (let ((default-directory directory))
                     (and (equal head (magit-rev-parse-safe "HEAD"))
                          (equal branch (magit-get-current-branch))))
                   (equal base (let ((default-directory primary-directory))
                                 (magit-rev-parse-safe "HEAD")))
                   (equal status (apply #'my-worktree-git directory status-args))
                   (not (my-worktree-buffers directory)))
        (user-error "Worktree or its buffers changed; review before trying again"))
      (apply #'my-worktree-git primary-directory "worktree" "remove"
             (append (when dirty '("--force")) (list "--" (file-local-name directory))))
      (unwind-protect
          (when branch
            (let ((default-directory primary-directory))
              (unless (equal head (magit-rev-parse-safe (concat "refs/heads/" branch)))
                (user-error "Worktree removed, but branch %s no longer points at the confirmed commit"
                            branch))
              (condition-case err
                  ;; Ancestry was checked against the primary checkout above.
                  (my-worktree-git primary-directory "branch" "-D" "--" branch)
                (user-error (user-error "Worktree removed, but branch %s was not deleted: %s"
                                        branch (error-message-string err))))))
        (project-forget-project directory)
        (dired primary-directory)))))

(provide 'my-utils)
