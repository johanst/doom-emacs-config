# Working on this Doom Emacs configuration

This is a personal Doom Emacs configuration written in Emacs Lisp. `init.el`
selects Doom modules, `packages.el` declares extra packages, and `config.el`
loads local config and defines user keybindings. Put feature-specific logic in
the relevant `my-config/` file; Agent Shell and GPTel logic belong in
`my-config/my-llm.el`.

## Changes and keybindings

- Prefer built-in Emacs, Doom, or package commands and settings. Check the
  installed package's source or docstrings before adding a wrapper or assuming
  a dependency. If asked to comment out a feature, preserve it in comments and
  check which package declarations and helpers are used only by that feature.
- Put new personal Evil leader bindings under `SPC j`. Leave other top-level
  leader keys available for Doom. Keep `map!` `:desc` labels short and put the
  distinguishing words first because which-key crops long labels. Check for
  conflicts, and share a keymap when two prefixes expose the same commands.
- Keep source visible when opening Agent Shell. Reuse another window when
  possible; split if necessary. Hiding the shell should return focus to the
  source so reopening doesn't swap panes.

## Agent Shell clipboard workarounds

- WSL and terminal Agent Shell attachment support lives in
  `my-config/my-llm.el`. Agent Shell's built-in `agent-shell-yank-dwim` only
  saves clipboard images when `window-system` is non-nil and expects local OS
  clipboard tools. WSL terminal Emacs has no GUI `window-system`, and the
  Windows clipboard is separate from Linux. Our wrappers attach Windows
  `FileDropList` entries as `@path` mentions using PowerShell and `wslpath`,
  and save Windows clipboard bitmaps or copied image files as PNG when needed.
  Native Linux uses analogous `wl-paste`/`xclip` helpers for `text/uri-list`
  files and clipboard images, including in terminal Emacs. Keep these paths
  gated by `my-wsl-p` versus native Linux so regular Ubuntu never invokes
  PowerShell.
- Revisit this workaround whenever Agent Shell, shell-maker,
  evil-collection, WSL/WSLg, or WezTerm changes clipboard handling. If upstream
  Agent Shell or the environment natively supports files/images from the
  Windows clipboard (or terminal `gp` attachment) in WSL, remove the advice and
  PowerShell helpers and return to built-in behavior. Before modifying the
  wrappers, check whether `agent-shell-yank-dwim`,
  `agent-shell-clipboard-image-handlers`, `agent-shell--save-clipboard-image`,
  or `agent-shell--get-files-context` changed.

## Verification and commits

- Run `git diff --check`. For keybindings, verify that the actual key sequence
  resolves to an interactive command in the relevant Evil state. For window
  changes, test one window, an existing split, and open → hide → reopen.
- A running Emacs may still have an older version of a feature loaded through
  `require`. If a new binding fails with `wrong-type-argument commandp`, check
  the live binding and command definition before changing the code again.
  Prefer evaluating just the changed forms over restarting the session.
- Changes to module or package declarations call for `doom sync`; ordinary
  settings or keybinding changes do not. Report what you actually verified.
- Preserve unrelated edits. Commit when asked, using a short imperative
  subject. Amend only when requested and the changes belong in that commit.
