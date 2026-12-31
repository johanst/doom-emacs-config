;;; my-config/my-llm.el -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'doom-lib)

(declare-function gptel-make-gh-copilot gptel)
(declare-function gptel-make-openai-oauth gptel-openai-oauth)
(declare-function gptel--openai-oauth-header "gptel-openai-oauth")
(declare-function gptel--process-models "gptel-request")
(declare-function gptel--json-read "gptel-request")
(declare-function url-retrieve-synchronously "url")
(declare-function agent-shell--shell-buffer "agent-shell")
(declare-function agent-shell--get-files-context "agent-shell")
(declare-function agent-shell--save-clipboard-image "agent-shell")
(declare-function agent-shell--dot-subdir "agent-shell")
(declare-function agent-shell-cwd "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-yank-dwim "agent-shell")
(defvar gptel-backend)
(defvar gptel-org-branching-context)
(defvar gptel--openai-media-mime-types)
(defvar gptel--openai-oauth-token-file)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-mime-accept-string)
(defvar url-request-extra-headers)
(defvar url-request-method)

(declare-function gptel-quick gptel-quick)
(defvar gptel-quick-use-context)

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

(defconst my-gptel-openai-oauth-client-version "0.180.0"
  "Codex client version used to query available ChatGPT models.")

(defcustom my-gptel-chatgpt-model-preference '("-luna\\'" "-sol\\'")
  "Regexps used to choose the default ChatGPT model, in priority order.
The account's models are listed newest first, so the first match among
models matching an earlier regexp wins.  Fall back to the first model
when none match."
  :type '(repeat regexp)
  :group 'gptel)

(defun my-gptel--chatgpt-models (backend)
  "Return models available to ChatGPT OAuth BACKEND, in priority order."
  (when (and gptel--openai-oauth-token-file
             (file-exists-p gptel--openai-oauth-token-file))
    (condition-case nil
        (let* ((gptel-backend backend)
               (headers (gptel--openai-oauth-header nil))
               (url (format "%s://%s/backend-api/codex/models?client_version=%s"
                            (gptel-backend-protocol backend)
                            (gptel-backend-host backend)
                            my-gptel-openai-oauth-client-version))
               (url-request-method "GET")
               (url-request-extra-headers
                `(("content-type" . "application/json") ,@headers))
               (url-mime-accept-string "application/json")
               (buffer (url-retrieve-synchronously url 'silent nil 5)))
          (when (buffer-live-p buffer)
            (unwind-protect
                (with-current-buffer buffer
                  (when (and url-http-end-of-headers
                             (equal url-http-response-status 200))
                    (goto-char url-http-end-of-headers)
                    (let ((models
                           (append
                            (plist-get (gptel--json-read) :models)
                            nil)))
                      (sort
                       (cl-loop
                        for model in models
                        when (and (equal (plist-get model :visibility) "list")
                                  (eq t (plist-get model :supported_in_api)))
                        collect model)
                       (lambda (a b)
                         (< (or (plist-get a :priority) most-positive-fixnum)
                            (or (plist-get b :priority) most-positive-fixnum)))))))
              (when (buffer-live-p buffer)
                (kill-buffer buffer)))))
      (error nil))))

(defun my-gptel--chatgpt-model-spec (model)
  "Convert ChatGPT API MODEL metadata to a GPTel model specification."
  (let* ((slug (intern (plist-get model :slug)))
         (media (member "image"
                        (append (plist-get model :input_modalities) nil))))
    (list slug
          :description (plist-get model :display_name)
          :capabilities (if media
                            '(media tool-use json url responses-api)
                          '(tool-use json url responses-api))
          :mime-types (and media gptel--openai-media-mime-types))))

(defun my-gptel--chatgpt-default-model (models)
  "Return the preferred default model from ChatGPT MODELS."
  (or (seq-some
       (lambda (pattern)
         (seq-find (lambda (model)
                     (string-match-p
                      pattern (or (plist-get model :slug) "")))
                   models))
       my-gptel-chatgpt-model-preference)
      (car models)))

(defun my-gptel-default-to-chatgpt ()
  "Use ChatGPT OAuth if no GPTel backend has been selected."
  (unless (default-value 'gptel-backend)
    (require 'gptel-openai-oauth)
    (let* ((backend (gptel-make-openai-oauth "ChatGPT"))
           (models (my-gptel--chatgpt-models backend))
           (default (my-gptel--chatgpt-default-model models)))
      (when models
        (setq backend
              (gptel-make-openai-oauth
               "ChatGPT"
               :models (mapcar #'my-gptel--chatgpt-model-spec models))))
      (setq-default gptel-backend backend
                    gptel-model (if default
                                    (intern (plist-get default :slug))
                                  (car (gptel-backend-models backend)))))))

(after! gptel
  (require 'gptel-integrations)
  (setq gptel-org-branching-context t)
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "@user\n")
  (setf (alist-get 'org-mode gptel-response-prefix-alist) "@assistant\n"))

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

(after! gptel-quick
  (setq gptel-quick-timeout 120))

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

(defun my-agent-shell--valid-png-p (file)
  "Return non-nil if FILE is a nonempty PNG image."
  (and (file-exists-p file)
       (>= (or (file-attribute-size (file-attributes file)) 0) 8)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 8)
         (equal (buffer-string)
                (unibyte-string 137 80 78 71 13 10 26 10)))))

(defun my-agent-shell-save-windows-clipboard-image (file)
  "Write the Windows clipboard image to FILE as PNG from WSL."
  (when (file-exists-p file)
    (delete-file file))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; Stream the PNG instead of asking Windows to write a WSL pathname.
    (let ((status
           (call-process
            "powershell.exe" nil '(t nil) nil
            "-NoLogo" "-NoProfile" "-NonInteractive" "-STA" "-Command"
            (concat "$ErrorActionPreference = 'Stop'; "
                    "Add-Type -AssemblyName System.Windows.Forms; "
                    "Add-Type -AssemblyName System.Drawing; "
                    "$image = $null; "
                    "try { "
                    "$image = Get-Clipboard -Format Image; "
                    "if ($null -eq $image) { "
                    "$extensions = @('.png','.jpg','.jpeg','.jpe','.jfif',"
                    "'.gif','.bmp','.dib','.tif','.tiff','.ico','.wmf','.emf'); "
                    "$files = Get-Clipboard -Format FileDropList "
                    "-ErrorAction SilentlyContinue; "
                    "foreach ($file in $files) { "
                    "$path = if ($file -is [System.IO.FileSystemInfo]) "
                    "{ $file.FullName } else { [string]$file }; "
                    "if ($path -and [System.IO.File]::Exists($path) -and "
                    "($extensions -contains "
                    "[System.IO.Path]::GetExtension($path).ToLowerInvariant())) { "
                    "try { $image = [System.Drawing.Image]::FromFile($path); break } "
                    "catch { $image = $null } } } }; "
                    "if ($null -eq $image) { exit 3 }; "
                    "$stream = New-Object System.IO.MemoryStream; "
                    "try { "
                    "$image.Save($stream, [System.Drawing.Imaging.ImageFormat]::Png); "
                    "[Console]::Write([Convert]::ToBase64String($stream.ToArray())) "
                    "} finally { $stream.Dispose() } "
                    "} finally { if ($null -ne $image) { $image.Dispose() } }"))))
      (cond ((eq status 3)
             (user-error "No image or image file on the Windows clipboard"))
            ((not (eq status 0))
             (user-error "Could not read the Windows clipboard (%s)" status)))
      (base64-decode-region (point-min) (point-max))
      (let ((end (+ (point-min) 8)))
        (unless (and (<= end (point-max))
                     (equal (buffer-substring-no-properties (point-min) end)
                            (unibyte-string 137 80 78 71 13 10 26 10)))
          (user-error "The Windows clipboard image could not be decoded as PNG")))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (point-min) (point-max) file nil 'silent)))))

(defun my-agent-shell-save-wsl-clipboard-image (file)
  "Save a clipboard image to FILE, falling back to the Windows clipboard."
  (when (file-exists-p file)
    (delete-file file))
  (let ((saved
         (seq-some
          (lambda (handler)
            (let ((command (map-elt handler :command))
                  (save (map-elt handler :save)))
              (when (and command save
                         (not (eq save #'my-agent-shell-save-wsl-clipboard-image))
                         (executable-find command))
                (when (file-exists-p file)
                  (delete-file file))
                (when (and (ignore-errors (funcall save file) t)
                           (my-agent-shell--valid-png-p file))
                  t))))
          agent-shell-clipboard-image-handlers)))
    (unless saved
      (my-agent-shell-save-windows-clipboard-image file))))

(defun my-agent-shell--windows-clipboard-files ()
  "Return readable WSL paths for files copied to the Windows clipboard."
  (when (and (executable-find "powershell.exe")
             (executable-find "wslpath"))
    (let ((coding-system-for-read 'utf-8))
      (with-temp-buffer
        (when (eq 0
                  (call-process
                   "powershell.exe" nil '(t nil) nil
                   "-NoLogo" "-NoProfile" "-NonInteractive" "-STA" "-Command"
                   (concat "$ErrorActionPreference = 'Ignore'; "
                           "$files = Get-Clipboard -Format FileDropList; "
                           "foreach ($file in $files) { "
                           "$path = if ($file -is [System.IO.FileSystemInfo]) "
                           "{ $file.FullName } else { [string]$file }; "
                           "if ($path -and [System.IO.File]::Exists($path)) { "
                           "$bytes = [System.Text.Encoding]::UTF8.GetBytes($path); "
                           "[Console]::WriteLine([Convert]::ToBase64String($bytes)) } }")))
          (delq nil
                (mapcar
                 (lambda (encoded)
                   (let* ((coding-system-for-read 'utf-8)
                          (windows-path
                           (decode-coding-string
                            (base64-decode-string encoded) 'utf-8))
                          (wsl-path
                           (with-temp-buffer
                             (when (eq 0
                                       (call-process
                                        "wslpath" nil '(t nil) nil
                                        "-u" windows-path))
                               (string-trim (buffer-string))))))
                     (and wsl-path
                          (file-regular-p wsl-path)
                          (file-readable-p wsl-path)
                          wsl-path)))
                 (split-string (buffer-string) "[\r\n]+" t))))))))

(defun my-agent-shell--clipboard-command-output (program args)
  "Return stdout from PROGRAM invoked with ARGS as unibyte string, or nil."
  (when (executable-find program)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary))
        (when (eq 0
                  (apply #'call-process program nil '(t nil) nil args))
          (buffer-string))))))

(defun my-agent-shell--clipboard-text-output (program args)
  "Return nonempty UTF-8 stdout from PROGRAM with ARGS, or nil."
  (when-let* ((bytes (my-agent-shell--clipboard-command-output program args))
              (text (string-trim (decode-coding-string bytes 'utf-8))))
    (unless (string-empty-p text)
      text)))

(defun my-agent-shell--linux-clipboard-readers ()
  "Return clipboard readers for active Wayland and X11 sessions."
  (append
   (when (and (getenv "WAYLAND_DISPLAY")
              (executable-find "wl-paste"))
     (list (lambda (type)
             (my-agent-shell--clipboard-command-output
              "wl-paste" (list "--type" type)))))
   (when (and (getenv "DISPLAY")
              (executable-find "xclip"))
     (list (lambda (type)
             (my-agent-shell--clipboard-command-output
              "xclip" (list "-selection" "clipboard"
                            "-t" type "-o")))))))

(defun my-agent-shell--linux-clipboard-types ()
  "Return clipboard target types advertised by Wayland or X11."
  (append
   (when (and (getenv "WAYLAND_DISPLAY")
              (executable-find "wl-paste"))
     (split-string
      (or (my-agent-shell--clipboard-command-output
           "wl-paste" '("--list-types"))
          "")
      "[\r\n]+" t))
   (when (and (getenv "DISPLAY")
              (executable-find "xclip"))
     (split-string
      (or (my-agent-shell--clipboard-command-output
           "xclip" '("-selection" "clipboard"
                     "-t" "TARGETS" "-o"))
          "")
      "[\r\n]+" t))))

(defun my-agent-shell--valid-png-bytes-p (bytes)
  "Return non-nil if BYTES starts with a PNG signature."
  (and (stringp bytes)
       (>= (length bytes) 8)
       (string-prefix-p
        (unibyte-string 137 80 78 71 13 10 26 10) bytes)))

(defun my-agent-shell--write-png-bytes (bytes file)
  "Write PNG BYTES to FILE.  Return non-nil on success."
  (when (my-agent-shell--valid-png-bytes-p bytes)
    (let ((coding-system-for-write 'no-conversion))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert bytes)
        (write-region (point-min) (point-max) file nil 'silent)))
    t))

(defun my-agent-shell--convert-image-bytes (bytes type file)
  "Convert image BYTES of MIME TYPE to PNG at FILE using ImageMagick."
  (when (and (stringp bytes)
             (string-prefix-p "image/" type))
    (when-let* ((converter (or (executable-find "magick")
                               (executable-find "convert")))
                (extension (car (last (split-string type "/"))))
                (raw (make-temp-file
                      "my-clipboard-image-" nil (concat "." extension))))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'no-conversion))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert bytes)
                (write-region (point-min) (point-max) raw nil 'silent)))
            (when (eq 0 (call-process converter nil nil nil raw file))
              (my-agent-shell--valid-png-p file)))
        (when (file-exists-p raw)
          (delete-file raw))))))

(defun my-agent-shell-save-linux-clipboard-image (file)
  "Save the Linux clipboard image to FILE as PNG."
  (when (file-exists-p file)
    (delete-file file))
  (let* ((readers (my-agent-shell--linux-clipboard-readers))
         (types (my-agent-shell--linux-clipboard-types))
         (saved
          (or (cl-loop for reader in readers
                       for output = (funcall reader "image/png")
                       when (and output
                                 (my-agent-shell--write-png-bytes output file))
                       return t)
              (let ((type (seq-find
                           (lambda (target)
                             (and (string-prefix-p "image/" target)
                                  (not (equal target "image/png"))))
                           types)))
                (when type
                  (cl-loop for reader in readers
                           for output = (funcall reader type)
                           when (and output
                                     (my-agent-shell--convert-image-bytes
                                      output type file))
                           return t))))))
    (unless saved
      (when (file-exists-p file)
        (delete-file file)))
    saved))

(defun my-agent-shell--file-uri-to-path (uri)
  "Return local path from file URI, or nil if URI is not a file URI."
  (when (string-prefix-p "file://" uri)
    (let ((encoded (string-remove-prefix "file://" uri)))
      (when (string-prefix-p "localhost/" encoded)
        (setq encoded (concat "/"
                              (string-remove-prefix "localhost/" encoded))))
      (decode-coding-string (url-unhex-string encoded) 'utf-8))))

(defun my-agent-shell--linux-clipboard-files ()
  "Return readable local files copied to the Wayland or X11 clipboard."
  (when-let* ((uri-list
               (or (when (and (getenv "WAYLAND_DISPLAY")
                              (executable-find "wl-paste"))
                     (my-agent-shell--clipboard-text-output
                      "wl-paste" '("--type" "text/uri-list")))
                   (when (and (getenv "DISPLAY")
                              (executable-find "xclip"))
                     (my-agent-shell--clipboard-text-output
                      "xclip" '("-selection" "clipboard"
                                "-t" "text/uri-list" "-o"))))))
    (delq nil
          (mapcar
           (lambda (line)
             (let ((path (my-agent-shell--file-uri-to-path
                          (string-trim line))))
               (and path
                    (file-regular-p path)
                    (file-readable-p path)
                    path)))
           (split-string uri-list "[\r\n]+" t)))))

(defun my-agent-shell--attach-files (files)
  "Attach FILES to the current agent shell.  Return non-nil if attached."
  (when-let* ((files files)
              (shell-buffer (agent-shell--shell-buffer)))
    (agent-shell-insert
     :text (agent-shell--get-files-context
            :files files
            :agent-cwd (with-current-buffer shell-buffer
                         (agent-shell-cwd)))
     :shell-buffer shell-buffer)
    t))

(defun my-agent-shell--attach-clipboard-image ()
  "Attach a clipboard image to the current agent shell.
Return non-nil when an image was attached."
  (when-let* ((shell-buffer (agent-shell--shell-buffer))
              (image-path (agent-shell--save-clipboard-image
                           :destination-dir
                           (with-current-buffer shell-buffer
                             (agent-shell--dot-subdir "screenshots"))
                           :no-error t)))
    (agent-shell-insert
     :text (agent-shell--get-files-context :files (list image-path))
     :shell-buffer shell-buffer)
    t))

(defun my-agent-shell-yank-wsl (orig &optional arg)
  "Attach Windows clipboard files or images, else call yank command ORIG."
  (if (and (derived-mode-p 'agent-shell-mode
                           'agent-shell-viewport-edit-mode)
           (or (my-agent-shell--attach-files
                (my-agent-shell--windows-clipboard-files))
               (and (not (window-system))
                    (my-agent-shell--attach-clipboard-image))))
      nil
    (funcall orig arg)))

(defun my-agent-shell-yank-linux (orig &optional arg)
  "Attach Linux clipboard files or images, else call yank command ORIG."
  (if (and (derived-mode-p 'agent-shell-mode
                           'agent-shell-viewport-edit-mode)
           (or (my-agent-shell--attach-files
                (my-agent-shell--linux-clipboard-files))
               (and (not (window-system))
                    (my-agent-shell--attach-clipboard-image))))
      nil
    (funcall orig arg)))

(defun my-agent-shell-replace-ghostel-window (buffer _alist)
  "Show BUFFER where a dedicated Ghostel window was, keeping the source.
Only handle a frame with exactly two windows: the selected source window
and a dedicated Ghostel window.  Doom dedicates Ghostel popup windows, so
`display-buffer-use-least-recent-window' would split the source instead."
  (let* ((source (selected-window))
         (windows (window-list (selected-frame)))
         (other (and (= (length windows) 2)
                     (car (delq source windows)))))
    (when (and other
               (not (window-dedicated-p source))
               (window-dedicated-p other)
               (with-current-buffer (window-buffer other)
                 (derived-mode-p 'ghostel-mode)))
      (let* ((source-edges (window-edges source))
             (other-edges (window-edges other))
             (side (if (/= (car source-edges) (car other-edges))
                       (if (< (car other-edges) (car source-edges))
                           'left 'right)
                     (if (< (cadr other-edges) (cadr source-edges))
                         'above 'below))))
        (delete-window other)
        (let ((window (split-window source nil side)))
          (set-window-buffer window buffer)
          window)))))

(use-package! agent-shell
  :commands (agent-shell agent-shell-switch-buffer)
  :config
  ;; Reuse another window.  If Ghostel occupies the only other (dedicated)
  ;; window, replace its pane rather than splitting the source into three.
  (setq agent-shell-display-action
        '((my-agent-shell-replace-ghostel-window
           display-buffer-use-least-recent-window)
          (window-min-width . 0)))
  (add-hook 'shell-maker-finish-output-hook #'my-agent-shell-schedule-fit-output 90)
  (when my-wsl-p
    (setq agent-shell-inhibit-system-sleep nil)
    (setq agent-shell-clipboard-image-handlers
          (cons '((:command . "powershell.exe")
                  (:save . my-agent-shell-save-wsl-clipboard-image))
                (seq-remove (lambda (handler)
                              (eq (map-elt handler :save)
                                  #'my-agent-shell-save-wsl-clipboard-image))
                            agent-shell-clipboard-image-handlers)))
    (unless (advice-member-p #'my-agent-shell-yank-wsl
                             'agent-shell-yank-dwim)
      (advice-add 'agent-shell-yank-dwim :around #'my-agent-shell-yank-wsl)))
  (when (and (eq system-type 'gnu/linux) (not my-wsl-p))
    (setq agent-shell-clipboard-image-handlers
          (append
           '(((:command . "wl-paste")
              (:save . my-agent-shell-save-linux-clipboard-image))
             ((:command . "xclip")
              (:save . my-agent-shell-save-linux-clipboard-image)))
           (seq-remove (lambda (handler)
                         (eq (map-elt handler :save)
                             #'my-agent-shell-save-linux-clipboard-image))
                       agent-shell-clipboard-image-handlers)))
    (unless (advice-member-p #'my-agent-shell-yank-linux
                             'agent-shell-yank-dwim)
      (advice-add 'agent-shell-yank-dwim :around #'my-agent-shell-yank-linux))))

(use-package! agent-shell-attention
  :after agent-shell
  :config
  (agent-shell-attention-mode 1))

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
