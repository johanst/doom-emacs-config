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

(use-package! agent-shell
  :commands (agent-shell agent-shell-switch-buffer)
  :config
  ;; Reuse another window, or split if the source window is the only one.
  (setq agent-shell-display-action
        '(display-buffer-use-least-recent-window (window-min-width . 0)))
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

(provide 'my-llm)
