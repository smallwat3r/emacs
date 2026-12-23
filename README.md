# smallwat3r's Emacs

Personal Emacs configuration in vanilla elisp. Requires Emacs 30+.

![Emacs screenshot](images/emacs.png)

After years of using [Doom Emacs](https://github.com/doomemacs/doomemacs), many
keybindings and workflows here are influenced by it.

## Installation

Clone or symlink to `~/.emacs.d` and start Emacs. Packages install automatically
on first run.

## Package management

Packages are managed with [elpaca](https://github.com/progfolio/elpaca), which
provides async installation and version locking. Packages install automatically
when Emacs starts. The lockfile `elpaca-lock.el` is version-controlled for
reproducible installs.

Common commands (run in Emacs after startup):

- `M-x elpaca-update-all` - update all packages
- `M-x elpaca-write-lock-file` - save current versions to lockfile

Run `make` to see available commands:

```
$ make
  help       Show this help
  link       Symlink this directory to ~/.emacs.d
  check      Smoke test: load config, its deferred modes and its leader keys
  test       Run the ERT tests in batch, without loading the config
  compile    Byte-compile each file on its own, fail on unknown sw- symbols
  clean      Remove all installed packages
```

## Claude Code sandbox

Claude Code runs inside a Docker container for sandboxing. The wrapper script
and image live in their own repository,
[claude-airlock](https://github.com/smallwat3r/claude-airlock), checked out at
`~/code/claude-airlock` (see its README for what the sandbox does). `lisp/sw-claude-core.el` finds
`claude-airlock` on the `PATH`, falling back to that checkout. The integration is split into
`lisp/sw-claude*.el` modules, `lisp/sw-claude.el` lists what each one holds.

The launcher's features are on `SPC r`, and all of them in one menu on
`SPC r S` (`sw-claude-airlock-menu`): sessions with options of their own, a
shell in the sandbox, the trace of a session, the image and the egress filter.

Ending a session, with `SPC r k` or by killing its buffer, does not kill the
launcher: it is told to end, stops the container and runs its checks (files
that can run commands on the host, what the session reached on the network).
The buffer goes once it is done, and what it reports is kept in
`*claude-airlock*`. Killing the buffer a second time forces it.

Each session runs in a tmux of its own on the host (`sw-claude-tmux`, on when
tmux is installed, `no-tmux` in the session options turns it off for one), so
`claude-airlock --attach` reaches it from another terminal, over SSH from the
phone or the laptop. Ending it works as above, and `sw-claude-detach` (`D` in
the menu) closes its buffer and leaves it running. `SPC r s` lists the
sessions of every project, those in tmux that no buffer shows too, each said to
be in tmux or not, and picking one of those attaches it in a new buffer. A
project with several sessions offers them all the same way wherever Claude asks
which one, and the one session of a project with no buffer is attached by
`SPC r t`. The sandbox shell and `SPC r g` never run in tmux.

To upgrade the pinned versions of the image, then rebuild it:

```
M-x sw-claude-upgrade-sandbox
M-x sw-claude-rebuild-sandbox
```
