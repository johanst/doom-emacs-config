;;; my-config/my-term.el --- Terminal emulator appearance -*- lexical-binding: t; -*-
;;; Commentary:
;; Align Emacs terminal ANSI palettes with WezTerm's Gruvbox (Gogh) scheme so
;; prompts like powerlevel10k look the same inside Emacs and WezTerm.
;;; Code:

(defconst my-term-nerd-font "FiraCode Nerd Font Mono"
  "Nerd Font family used in terminal buffers for prompt icons.")

(defconst my-term-ansi-palette
  '(("black"          . "#fbf1c7")
    ("red"            . "#cc241d")
    ("green"          . "#98971a")
    ("yellow"         . "#d79921")
    ("blue"           . "#458588")
    ("magenta"        . "#b16286")
    ("cyan"           . "#689d6a")
    ("white"          . "#7c6f64")
    ("bright-black"   . "#928374")
    ("bright-red"     . "#9d0006")
    ("bright-green"   . "#79740e")
    ("bright-yellow"  . "#b57614")
    ("bright-blue"    . "#076678")
    ("bright-magenta" . "#8f3f71")
    ("bright-cyan"    . "#427b58")
    ("bright-white"   . "#3c3836"))
  "ANSI palette matching WezTerm's `Gruvbox (Gogh)' color scheme.")

(defun my-term-apply-palette (prefix)
  "Apply `my-term-ansi-palette' to faces named PREFIX-color-*."
  (dolist (entry my-term-ansi-palette)
    (set-face-attribute
     (intern (format "%s-color-%s" prefix (car entry)))
     nil :foreground (cdr entry))))

(defun my-term-ghostel-font-h ()
  "Use a Nerd Font for the whole Ghostel cell, not just prompt glyphs."
  (when (and (display-graphic-p)
             (find-font (font-spec :family my-term-nerd-font)))
    ;; Doom's solaire-mode also remaps `default', so setting only the
    ;; `ghostel-default' face leaves the actual cell font at DejaVu Sans Mono.
    ;; Ghostel then shrinks the fallback Nerd Font glyphs to fit those cells.
    (face-remap-add-relative
     'default `(:family ,my-term-nerd-font))))

(with-eval-after-load 'ghostel-faces
  (my-term-apply-palette "ghostel")
  (when (fboundp 'ghostel-sync-theme)
    (ghostel-sync-theme)))

(with-eval-after-load 'ghostel
  (add-hook 'ghostel-mode-hook #'my-term-ghostel-font-h))

(with-eval-after-load 'vterm
  (my-term-apply-palette "vterm"))

(provide 'my-term)
;;; my-config/my-term.el ends here
