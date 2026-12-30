;;; my-config/my-llm.el -*- lexical-binding: t; -*-
(require 'doom-lib)

(declare-function gptel-make-anthropic gptel)
(declare-function gptel-make-gh-copilot gptel)
(defvar gptel-org-branching-context)

(declare-function gptel-quick gptel-quick)
(defvar gptel-quick-use-context)
(defvar gptel-quick-system-message)

;; (declare-function minuet-set-optional-options minuet)

(defvar my-gptel-backend-copilot nil)

(defun my-gptel-backend-copilot()
  "Return the GPTel backend for Copilot endpoint."
  (interactive)
  (or my-gptel-backend-copilot
      (setq my-gptel-backend-copilot (gptel-make-gh-copilot "Copilot"))))

(defun my-gptel-use-copilot ()
  "Use copilot as the backend for gptel."
  (interactive)
  (require 'gptel)
  (setq
   gptel-model 'gpt-4.1
   gptel-backend (my-gptel-backend-copilot)))

(after! gptel
  (require 'gptel-integrations) ;; for mcp
  (use-package! mcp
    ;; Don't defer as then tools are not available from gptel until we explicitly call
    ;; something from mcp.
    ;;
    ;;:defer t
    )
  (setq mcp-hub-servers
        `(("filesystem" . (:command "npx"
                           :args
                           ("-y" "@modelcontextprotocol/server-filesystem" "~/mcp-testing")))))
  (setq
   gptel-default-mode 'org-mode
   gptel-org-branching-context t
   )
  (my-gptel-use-copilot)
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "@user\n")
  (setf (alist-get 'org-mode gptel-response-prefix-alist) "@assistant\n")
  )

(defvar my-gptel-backend-claude nil)

(defun my-gptel-backend-claude()
  "Return the GPTel backend for Claude endpoint."
  (interactive)
  (or my-gptel-backend-claude
      (setq my-gptel-backend-claude
            (gptel-make-anthropic "Claude"
              :stream t
              :key (nth 0 (process-lines "pass" "show" "anthropic/apikey"))))))

(defun my-gptel-use-claude ()
  "Use claude as the backend for gptel."
  (interactive)
  (require 'gptel)
  (setq
   gptel-model 'claude-3-5-sonnet-20241022
   gptel-backend (my-gptel-backend-claude)))

(defun my-gptel-quick-toggle-context ()
  (interactive)
  (setq gptel-quick-use-context (not gptel-quick-use-context))
  (if gptel-quick-use-context
      (message "gptel-quick: Enable use of context")
    (message "gptel-quick: Disable use of context")))

(defun my-gptel-quick-with-context ()
  (let ((old-context gptel-quick-use-context))
    (setq gptel-quick-use-context t)
    (unwind-protect
        (call-interactively #'gptel-quick)
      (setq gptel-quick-use-context old-context))))

(defvar my-gptel-default-quick-system-message nil
  "A variable that holds the default system message from gptel.")

(defvar my-gptel-skånska-quick-system-message
  (lambda (count)
    (concat (format "Explain in %d words or fewer. " count )
            "Use swedish colloquial language and spelling with accent skånska. "
            "Try to use as much skånska as possible without losing clarity."))
  "A variable that holds the skånska system message from gptel.")

(defvar my-gptel-skånska nil
  "Whether gptel should talk skånska.")

(defun my-gptel-toggle-skånska ()
    "Toggle skånska"
    (interactive)
    (if my-gptel-skånska
        (progn
          (setq my-gptel-skånska nil)
          (message "Being international now.")
          (when my-gptel-default-quick-system-message
            (setq gptel-quick-system-message my-gptel-default-quick-system-message)))
      (progn
          (setq my-gptel-skånska t)
          (message "Förklarar nu på redig skånska.")
          (when my-gptel-default-quick-system-message
            (setq gptel-quick-system-message my-gptel-skånska-quick-system-message)))))

(after! gptel-quick
  (setq
   gptel-quick-timeout 120 ;; 2 minutes, but why would i ever want a timeout ?
   ;; gptel-quick-word-count 30 ;; I would rarely want less than 30 words in an explanation
   my-gptel-default-quick-system-message gptel-quick-system-message
   )
  (when my-gptel-skånska
    (setq gptel-quick-system-message my-gptel-skånska-quick-system-message))
  )

;; (defun my-mistral-endpoint-set-default ()
;;   "Set the mistral endpoint to the default mistral cloud hosted endpoint.
;; Also configure the API-key from `pass show mistral/apikey'."
;;   (interactive)
;;   (plist-put minuet-codestral-options :end-point "https://api.mistral.ai/v1/fim/completions")
;;   (plist-put minuet-codestral-options :model "codestral-latest")
;;   (setq my-mistral-api-key (nth 0 (process-lines "pass" "show" "mistral/apikey"))))

;; (defvar my-mistral-api-key nil
;;   "A variable that holds the mistral api-key.")
;; (defun my-mistral-api-key ()
;;   "Return the mistral api-key from the variable `my-mistral-api-key'.
;; If the variable `my-mistral-api-key' is not set, it will be set to the output of
;; the command `pass show mistral/apikey'."
;;   (interactive)
;;   (when (not my-mistral-api-key)
;;     (my-mistral-endpoint-set-default))
;;   my-mistral-api-key)

;; (use-package! plz)
;; (use-package! minuet
;;   :defer t

;;   :bind
;;   (("M-y" . #'minuet-complete-with-minibuffer) ;; use minibuffer for completion
;;    ("M-i" . #'minuet-show-suggestion) ;; use overlay for completion
;;    ("C-c a" . #'minuet-auto-suggestion-mode) ;; toggle auto suggestion)
;;    :map minuet-active-mode-map
;;    ;; These keymaps activate only when a minuet suggestion is displayed in the current buffer
;;    ("M-p" . #'minuet-previous-suggestion) ;; invoke completion or cycle to next completion
;;    ("M-n" . #'minuet-next-suggestion) ;; invoke completion or cycle to previous completion
;;    ("M-a" . #'minuet-accept-suggestion) ;; accept whole completion
;;    ;; Accept the first line of completion, or N lines with a numeric-prefix:
;;    ;; e.g. C-u 2 M-A will accepts 2 lines of completion.
;;    ("M-A" . #'minuet-accept-suggestion-line)
;;    ("M-e" . #'minuet-dismiss-suggestion)
;;    ;; HACK: We assume corfu is used as completion UI
;;    ("C-M-e" . #'corfu-quit) ;; remove corfu completions if it is hiding the minuet completion suggestion)
;;    )

;;   :init
;;   ;; if you want to enable auto suggestion.
;;   ;; Note that you can manually invoke completions without enable minuet-auto-suggestion-mode
;;   (add-hook 'prog-mode-hook #'minuet-auto-suggestion-mode)

;;   :config
;;   (setq minuet-provider 'codestral)
;;   (plist-put minuet-codestral-options :api-key #'my-mistral-api-key)
;;   (plist-put minuet-codestral-options :end-point "https://api.mistral.ai/v1/fim/completions")
;;   (minuet-set-optional-options minuet-codestral-options :max_tokens 64)
;;   (minuet-set-optional-options minuet-codestral-options :temperature 0)
;;   )

(use-package! gptel-aibo
  :after (gptel flycheck))

(defun my-agent-shell-fit-output (buffer)
  "Fill BUFFER's windows that are still following the live prompt."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (derived-mode-p 'agent-shell-mode)
                 comint-scroll-show-maximum-output)
        (save-restriction
          (widen)
          (let* ((prompt (car comint-last-prompt))
                 (prompt-start (or (and (markerp prompt) (marker-position prompt))
                                   (point-max))))
            (dolist (window (get-buffer-window-list buffer nil t))
              (when (and (>= (window-point window) prompt-start)
                         (pos-visible-in-window-p (point-max) window))
                (with-selected-window window
                  (save-excursion
                    (comint-show-maximum-output)))))))))))

(defun my-agent-shell-schedule-fit-output ()
  "Refit the visible Agent Shell output after the turn's layout settles."
  (when (derived-mode-p 'agent-shell-mode)
    ;; Agent Shell's chat labels are also redrawn on a zero-delay timer.
    (run-at-time 0 nil #'my-agent-shell-fit-output (current-buffer))))

(use-package! agent-shell
  :commands (agent-shell agent-shell-switch-buffer)
  :config
  ;; Reuse another window, or split if the source window is the only one.
  (setq agent-shell-display-action
        '(display-buffer-use-least-recent-window (window-min-width . 0)))
  (add-hook 'shell-maker-finish-output-hook #'my-agent-shell-schedule-fit-output 90)
  (when my-wsl-p
    (setq agent-shell-inhibit-system-sleep nil)))

(defun my-agent-shell (arg)
  "Run `agent-shell' with ARG and refocus a source window when hiding it."
  (interactive "P")
  (let ((window (selected-window))
        (buffer (current-buffer))
        (in-agent-shell (derived-mode-p 'agent-shell-mode
                                        'agent-shell-viewport-view-mode
                                        'agent-shell-viewport-edit-mode)))
    (agent-shell arg)
    ;; Hiding a shell can leave focus in its pane if there is no recorded origin.
    (when (and (not arg)
               in-agent-shell
               (eq (selected-window) window)
               (not (eq (window-buffer window) buffer)))
      (when-let* ((other-window (get-mru-window nil nil t t)))
        (select-window other-window)))))

(defvar agent-shell--state)
(defvar agent-shell-mode-hook)
(defvar agent-shell-session-restore-verbosity)

(defun my-agent-shell-reload-full-history ()
  "Reload the current Agent Shell session with full history once."
  (interactive)
  (require 'agent-shell)
  (let* ((shell (or (agent-shell--current-shell)
                    (user-error "Not in a shell or viewport buffer")))
         (session-id
          (or (agent-shell-session-id :shell-buffer shell)
              (map-elt (buffer-local-value 'agent-shell--state shell)
                       :resume-session-id)
              (user-error "No active session to reload")))
         (agent-shell-mode-hook
          (cons (lambda ()
                  (when (equal session-id
                               (map-elt agent-shell--state :resume-session-id))
                    ;; Replay happens asynchronously in the replacement buffer.
                    (let ((previous-local
                           (local-variable-p 'agent-shell-session-restore-verbosity))
                          (previous-value agent-shell-session-restore-verbosity)
                          subscription)
                      (setq-local agent-shell-session-restore-verbosity 'full)
                      (setq subscription
                            (agent-shell-subscribe-to
                             :shell-buffer (current-buffer)
                             :event 'init-finished
                             :on-event
                             (lambda (_event)
                               (if previous-local
                                   (setq-local agent-shell-session-restore-verbosity previous-value)
                                 (kill-local-variable 'agent-shell-session-restore-verbosity))
                               (agent-shell-unsubscribe :subscription subscription)))))))
                agent-shell-mode-hook)))
    (agent-shell-reload)))

(defun my-agent-shell-opencode-post (program path data)
  "Send DATA to OpenCode's local API at PATH using PROGRAM."
  (with-temp-buffer
    (unless (eq 0 (process-file program nil '(t t) nil
                                "api" "--standalone" "POST" path "--data" data))
      (user-error "OpenCode: %s" (string-trim (buffer-string))))
    (goto-char (point-min))
    (unless (eobp)
      (json-parse-buffer :object-type 'alist))))

(defun my-agent-shell-fork-opencode (program session-id directory)
  "Fork OpenCode SESSION-ID and move the fork to DIRECTORY."
  (let* ((path (concat "/api/session/" session-id "/fork"))
         (result (my-agent-shell-opencode-post program path "{}"))
         (fork-id (or (map-nested-elt result '(data id))
                      (user-error "OpenCode did not return a fork ID"))))
    ;; OpenCode's fork inherits the source directory.
    (condition-case err
        (my-agent-shell-opencode-post
         program (concat "/api/session/" fork-id "/move")
         (json-serialize `((directory . ,directory))))
      (error (user-error "OpenCode fork %s was created but not moved: %s"
                         fork-id (error-message-string err))))
    fork-id))

(defun my-agent-shell-fork-copilot (program session-id directory)
  "Fork Copilot SESSION-ID and move the fork to DIRECTORY."
  (require 'jsonrpc)
  ;; Copilot supports forking over its SDK connection, not over ACP.
  (let* ((name (generate-new-buffer-name "Copilot worktree fork"))
         (process (make-process
                   :name name :connection-type 'pipe :noquery t
                   :command (list program "--headless" "--stdio" "--no-auto-update")
                   :stderr (get-buffer-create (format "*%s stderr*" name))))
         (connection (make-instance 'jsonrpc-process-connection
                                    :name name :process process
                                    :events-buffer-config '(:size 0))))
    (unwind-protect
        (let* ((result (jsonrpc-request connection 'sessions.fork
                                        `(:sessionId ,session-id) :timeout 20))
               (fork-id (or (plist-get result :sessionId)
                            (user-error "Copilot did not return a fork ID")))
               (params `(:sessionId ,fork-id :workingDirectory ,directory)))
          (condition-case err
              (progn
                (jsonrpc-request connection 'session.resume params :timeout 20)
                (jsonrpc-request connection 'session.metadata.setWorkingDirectory
                                 params :timeout 20))
            (error (user-error "Copilot fork %s was created but not moved: %s"
                               fork-id (error-message-string err))))
          fork-id)
      (when (process-live-p process)
        (process-send-eof process))
      (jsonrpc-shutdown connection t))))

(defun my-agent-shell-fork-here ()
  "Fork a running OpenCode or Copilot session into this Git worktree."
  (interactive)
  (require 'agent-shell)
  (require 'magit)
  (let* ((directory (or (magit-toplevel) (user-error "Not in a Git worktree")))
         (gitdir (magit-gitdir directory t))
         (shells (seq-filter
                  (lambda (shell)
                    (with-current-buffer shell
                      (and (agent-shell-session-id)
                           (memq (map-elt (agent-shell-get-config shell) :identifier)
                                 '(opencode copilot))
                           (equal gitdir (magit-gitdir default-directory t)))))
                  (agent-shell-buffers)))
         (source (agent-shell--read-shell-buffer
                  :prompt "Fork session here: "
                  :buffers (or shells (user-error "No OpenCode or Copilot sessions in this repository"))))
         (session-id (agent-shell-session-id :shell-buffer source))
         (config (agent-shell-get-config source))
         (backend (map-elt config :identifier))
         (client (map-elt (buffer-local-value 'agent-shell--state source) :client))
         (program (map-elt client :command))
         (default-directory directory)
         (process-environment (append (map-elt client :environment-variables)
                                      process-environment)))
    (unless (and (not (file-remote-p directory))
                 (stringp program)
                 (equal (file-name-base program) (symbol-name backend))
                 (executable-find program))
      (user-error "Fork session here needs a local %s CLI" backend))
    (let ((fork-id (if (eq backend 'opencode)
                       (my-agent-shell-fork-opencode program session-id directory)
                     (my-agent-shell-fork-copilot program session-id directory))))
      (agent-shell--start :config config :cwd directory :session-id fork-id
                          :launch-cookie (agent-shell-launch-cookie source)
                          :session-strategy 'new :new-session t))))

(provide 'my-llm)
