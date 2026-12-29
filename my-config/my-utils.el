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

(provide 'my-utils)
