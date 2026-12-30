# smallwat3r's Emacs

Personal configuration in vanilla elisp, for Emacs 30 or later. Many of its
keybindings and workflows come from years of using
[Doom Emacs](https://github.com/doomemacs/doomemacs).

![Emacs screenshot](images/emacs.png)

## Installation

```sh
git clone https://github.com/smallwat3r/emacs.git
cd emacs
make link  # symlinks this directory to ~/.emacs.d
```

The first start installs the packages, at the versions pinned in
`elpaca-lock.el`. Some features need more:

- **Search:** `rg` and `fd`
- **Languages:** their tree-sitter grammars, `M-x sw-treesit-install-grammars`
  compiles those that are missing, and the LSP servers listed in
  `lisp/sw-eglot.el`
- **Icons:** `M-x nerd-icons-install-fonts`

Emacs keeps the packages, `custom.el`, the grammars and its history out of this
repository, in `~/.local/share/emacs`.

## Finding your way

The leader key is `SPC`, or `C-SPC` outside normal state, and which-key shows
what can follow it. `SPC m` holds the keys of the current mode.

`init.el` loads the modules of `lisp/`, one for each area, and most keys are in
`lisp/sw-keybindings.el`.

## Maintenance

[elpaca](https://github.com/progfolio/elpaca) manages the packages. To update
them, run `M-x elpaca-update-all`, then `M-x elpaca-write-lock-file` to pin the
new versions.

`make` lists the available commands. CI runs `make test`, `make compile` and
`make check`.

## Claude Code

Claude Code runs in terminal buffers, inside the Docker sandbox of
[claude-airlock](https://github.com/smallwat3r/claude-airlock), found on the
`PATH` or at `~/code/claude-airlock`.

| Key       | Action                                                         |
| --------- | -------------------------------------------------------------- |
| `SPC r c` | Start a session in the project                                 |
| `SPC r t` | Show or hide the session                                       |
| `SPC r s` | Switch to a session of any project                             |
| `SPC r k` | End the session, after the checks of the sandbox               |
| `SPC r g` | Commit the changes, `SPC r G` signs them after a review        |
| `SPC r S` | Menu: options, worktrees, shell, trace, image, egress filter   |

When tmux is installed, a session outlives its buffer once detached (`D` in the
menu), and `claude-airlock --attach` reaches it from another terminal.

The commentary of `lisp/sw-claude.el` describes how it all fits together.
