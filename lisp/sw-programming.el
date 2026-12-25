;;; sw-programming.el --- Programming language support -*- lexical-binding: t -*-

;;; Commentary:
;; Language modes, formatting, and syntax support.

;;; Code:

(require 'pcase)
(require 'seq)
(require 'sw-lib)

(defvar treesit-font-lock-settings)
(defvar treesit-font-lock-feature-list)
(defvar treesit-language-source-alist)
(defvar python-shell-interpreter)
(declare-function treesit-install-language-grammar "treesit"
                  (lang &optional out-dir))
(declare-function treesit-font-lock-rules "treesit" (&rest query-specs))
(declare-function treesit-font-lock-recompute-features "treesit"
                  (&optional add-list remove-list language))
(declare-function treesit-language-at "treesit" (position))
(declare-function python-shell-get-process-name "python" (dedicated))
(declare-function run-python "python" (&optional cmd dedicated show))
(declare-function pet-executable-find "pet" (executable &optional search-globally))
(declare-function apheleia-format-buffer "apheleia"
                  (formatter &optional success-callback &rest keys))
(declare-function sql-find-sqli-buffer "sql" (&optional product connection))
(declare-function sql-product-interactive "sql" (&optional product new-name))

;; Enable ANSI colors in compilation buffers
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;;; Tree-sitter

(defun sw-treesit-promote-font-lock-features ()
  "Promote select features to level 2 in all tree-sitter modes.
Runs after `treesit-major-mode-setup'."
  (when-let* ((flist treesit-font-lock-feature-list)
              (upper (apply #'append (nthcdr 2 flist)))
              (hit (seq-intersection
                    '(escape-sequence string-interpolation number literal)
                    upper)))
    (setq-local treesit-font-lock-feature-list
                (mapcar (lambda (l)
                          (seq-difference l hit))
                        flist))
    (setf (nth 1 treesit-font-lock-feature-list)
          (append (nth 1 treesit-font-lock-feature-list) hit))
    (treesit-font-lock-recompute-features)))

;; Each at the last release that a tree-sitter library without version 15 of
;; the format loads, as that of Emacs 30 can be
(defconst sw-treesit-grammars
  '((bash "https://github.com/tree-sitter/tree-sitter-bash" "v0.23.3")
    (c "https://github.com/tree-sitter/tree-sitter-c" "v0.23.6")
    (cpp "https://github.com/tree-sitter/tree-sitter-cpp" "v0.23.4")
    (css "https://github.com/tree-sitter/tree-sitter-css" "v0.23.2")
    (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile"
                "v0.2.0")
    (go "https://github.com/tree-sitter/tree-sitter-go" "v0.23.4")
    (gomod "https://github.com/camdencheek/tree-sitter-go-mod" "v1.1.0")
    (java "https://github.com/tree-sitter/tree-sitter-java" "v0.23.5")
    (javascript "https://github.com/tree-sitter/tree-sitter-javascript"
                "v0.23.1")
    (json "https://github.com/tree-sitter/tree-sitter-json" "v0.24.8")
    (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua" "v0.3.0")
    (python "https://github.com/tree-sitter/tree-sitter-python" "v0.23.6")
    (ruby "https://github.com/tree-sitter/tree-sitter-ruby" "v0.23.1")
    (rust "https://github.com/tree-sitter/tree-sitter-rust" "v0.23.3")
    (toml "https://github.com/tree-sitter-grammars/tree-sitter-toml" "v0.7.0")
    (tsx "https://github.com/tree-sitter/tree-sitter-typescript"
         "v0.23.2" "tsx/src")
    (typescript "https://github.com/tree-sitter/tree-sitter-typescript"
                "v0.23.2" "typescript/src")
    (typst "https://github.com/uben0/tree-sitter-typst" "v0.11.0")
    (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "v0.7.2"))
  "The grammars of the modes used here, as `treesit-language-source-alist'.")

(defconst sw-treesit-remaps
  '((c-mode c-ts-mode c)
    (c++-mode c++-ts-mode cpp)
    (c-or-c++-mode c-or-c++-ts-mode c cpp)
    (css-mode css-ts-mode css)
    (java-mode java-ts-mode java)
    (js-mode js-ts-mode javascript)
    ;; An alias of `js-mode', but the one `auto-mode-alist' names, and
    ;; remapping does not resolve aliases
    (javascript-mode js-ts-mode javascript)
    (js-json-mode json-ts-mode json)
    (python-mode python-ts-mode python)
    (ruby-mode ruby-ts-mode ruby)
    (sh-mode bash-ts-mode bash)
    (conf-toml-mode toml-ts-mode toml))
  "The modes to replace, each as (MODE TREE-SITTER-MODE GRAMMAR...).
Only built-in modes can be, the other tree-sitter modes register their
own `auto-mode-alist' entries.")

(defun sw-treesit--missing (languages)
  "Return those of LANGUAGES that have no grammar here."
  (if (treesit-available-p)
      (seq-remove #'treesit-language-available-p languages)
    languages))

(defun sw-treesit-remap-modes ()
  "Replace the modes of `sw-treesit-remaps' whose grammars are there.
Without its grammar a tree-sitter mode has no colours, nor any of what
the mode it replaces does without one."
  (setq major-mode-remap-alist
        (seq-keep (pcase-lambda (`(,mode ,ts-mode . ,languages))
                    (unless (sw-treesit--missing languages)
                      (cons mode ts-mode)))
                  sw-treesit-remaps)))

(defvar sw-treesit--warned nil
  "The grammars a warning has already said are missing.")

(defun sw-treesit-warn-missing-grammar ()
  "Warn that the grammar of the mode of this file is missing, once for each.
For the hooks of the modes of `sw-treesit-remaps'."
  (when-let* ((buffer-file-name)
              (missing (seq-difference
                        (sw-treesit--missing
                         (cddr (assq major-mode sw-treesit-remaps)))
                        sw-treesit--warned)))
    (setq sw-treesit--warned (append missing sw-treesit--warned))
    (display-warning
     'sw-treesit
     (format-message "No grammar of %s, `sw-treesit-install-grammars' installs it"
                     (mapconcat #'symbol-name missing ", ")))))

(defun sw-treesit-install-grammars ()
  "Install the grammars of `sw-treesit-grammars' that are missing.
They are compiled here, which takes git and a C and C++ compiler.  Files
opened after that are in the modes that need them."
  (interactive)
  (unless (treesit-available-p)
    (user-error "This Emacs was built without tree-sitter"))
  (require 'treesit)
  (let ((missing (sw-treesit--missing (mapcar #'car sw-treesit-grammars)))
        (treesit-language-source-alist sw-treesit-grammars))
    ;; One that fails warns, the others are still installed
    (mapc #'treesit-install-language-grammar missing)
    (sw-treesit-remap-modes)
    (let ((failed (sw-treesit--missing missing)))
      (message "Installed %d grammar(s)%s"
               (- (length missing) (length failed))
               (if failed
                   (format ", failed: %s" (mapconcat #'symbol-name failed ", "))
                 "")))))

(use-package treesit
  :ensure nil
  :custom
  (treesit-font-lock-level 2)
  :init
  ;; Not in :custom, which leaves out a variable that is no user option and
  ;; not defined yet
  (setq treesit-language-source-alist sw-treesit-grammars)
  ;; Eagerly, so that the very first file opened remaps; treesit itself loads
  ;; on demand when a ts mode starts
  (sw-treesit-remap-modes)
  (dolist (remap sw-treesit-remaps)
    (add-hook (intern (format "%s-hook" (car remap)))
              #'sw-treesit-warn-missing-grammar))
  :config
  (advice-add 'treesit-major-mode-setup :after
              #'sw-treesit-promote-font-lock-features))

;;; Formatting

(defconst sw-prettier-js-flags
  '("--print-width=120" "--config-precedence=file-override")
  "Flags of prettier for JavaScript: 120 columns, unless the project says other.
Without the second, they would go before the config of the project.")

(defconst sw-shfmt-flags '("-i" "2" "-ci" "-bn")
  "Flags of shfmt: 2 spaces, switch cases indented, operators first on a line.")

(use-package apheleia
  :commands apheleia-format-buffer
  :config
  ;; The flags are those of `sw-region-formatters' too
  (setf (alist-get 'shfmt apheleia-formatters)
        `("shfmt" ,@sw-shfmt-flags "-"))
  (setf (alist-get 'prettier-javascript apheleia-formatters)
        (append (alist-get 'prettier-javascript apheleia-formatters)
                sw-prettier-js-flags))

  ;; Mode associations
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff))
  (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff))
  (setf (alist-get 'bash-ts-mode apheleia-mode-alist) 'shfmt)
  (setf (alist-get 'sh-mode apheleia-mode-alist) 'shfmt))

;; Region formatters by mode, those of the apheleia config above
(defvar sw-region-formatters
  (let (alist)
    (dolist (entry
             `(((python-mode python-ts-mode)
                "ruff" "format" "-")
               ((go-mode go-ts-mode)
                "gofmt")
               ((sh-mode bash-ts-mode)
                "shfmt" ,@sw-shfmt-flags "-")
               ((js-mode js-ts-mode)
                "prettier" "--stdin-filepath" "file.js" ,@sw-prettier-js-flags)
               ((typescript-ts-mode)
                "prettier" "--stdin-filepath" "file.ts")
               ((tsx-ts-mode)
                "prettier" "--stdin-filepath" "file.tsx")
               ((c-mode c-ts-mode c++-mode c++-ts-mode)
                "clang-format")
               ((html-mode html-ts-mode web-mode)
                "prettier" "--stdin-filepath" "file.html")))
      (let ((cmd (cdr entry)))
        (dolist (mode (car entry))
          (push (cons mode cmd) alist))))
    (nreverse alist))
  "Alist mapping major modes to region formatter commands.
Each value is a list where car is the command and cdr is the arguments.")

(defun sw-format-region ()
  "Format the current region using language-specific tools or eglot.
For Python, handles indented code by dedenting before formatting."
  (interactive)
  (unless (use-region-p)
    (user-error "No region selected"))
  (let* ((beg (region-beginning))
         (end (region-end))
         (formatter (alist-get major-mode sw-region-formatters)))
    (cond
     ((derived-mode-p 'emacs-lisp-mode 'lisp-mode)
      (indent-region beg end)
      (message "Formatted region (indent-region)"))
     ((and formatter (not (executable-find (car formatter))))
      (message "%s not found in PATH" (car formatter)))
     (formatter
      (let* ((cmd (car formatter))
             (args (cdr formatter))
             ;; Not the indentation of a line the region stops short of
             (end (save-excursion
                    (goto-char end)
                    (skip-chars-backward " \t" beg)
                    (if (bolp) (point) end)))
             (input (buffer-substring-no-properties beg end))
             (indent (sw-string-common-indent input))
             (dedented (sw-string-reindent input indent ""))
             (err-file (make-temp-file "fmt-err"))
             (exit-code nil)
             output err-msg)
        (unwind-protect
            (progn
              (setq output
                    (with-temp-buffer
                      (insert dedented)
                      (setq exit-code
                            (apply #'call-process-region
                                   (point-min) (point-max)
                                   cmd t
                                   (list t err-file) nil args))
                      (when (zerop exit-code)
                        (buffer-string))))
              (setq err-msg
                    (unless (zerop exit-code)
                      (with-temp-buffer
                        (insert-file-contents err-file)
                        (string-trim (buffer-string))))))
          (ignore-errors (delete-file err-file)))
        (if output
            (save-excursion
              (delete-region beg end)
              (goto-char beg)
              ;; Formatters end their output with a newline, even when
              ;; the region has none
              (insert (sw-string-reindent
                       (if (string-suffix-p "\n" input)
                           output
                         (string-remove-suffix "\n" output))
                       "" indent))
              (message "Formatted region (%s)" cmd))
          (message "%s failed: %s" cmd (or err-msg "unknown error")))))
     ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
      (eglot-format beg end)
      (message "Formatted region (eglot)"))
     (t
      (message "No region formatter available")))))

;;; Python

(defun sw-python-font-lock-setup ()
  "Add font-lock rules for f-string interpolations."
  (setq-local treesit-font-lock-settings
              (append
               treesit-font-lock-settings
               (treesit-font-lock-rules
                :language 'python
                :feature 'string-interpolation
                :override t
                '((interpolation "{" @font-lock-bracket-face)
                  (interpolation "}" @font-lock-bracket-face)
                  (interpolation (identifier)
                                 @font-lock-variable-use-face)))))
  (treesit-font-lock-recompute-features))

(defun sw-python--string-start ()
  "Return where the opening quotes of the string at point start, or nil.
For a triple-quoted string, `syntax-ppss' may give the last of its
three quotes, the first is returned."
  (let ((ppss (syntax-ppss)))
    (when (nth 3 ppss)
      (let* ((start (nth 8 ppss))
             (delimiter (char-after start)))
        (if (and (memq delimiter '(?\" ?'))
                 (> start 2)
                 (eq (char-before start) delimiter)
                 (eq (char-before (1- start)) delimiter))
            (- start 2)
          start)))))

(defun sw-python-toggle-fstring ()
  "Toggle the f prefix of the Python string literal at point.
An f or F in its prefix is removed, else an f is added before its
quotes, so that r becomes rf.  A bytes, unicode or template string
cannot be an f-string, and a word before the quotes that is no prefix,
as in return\"text\", is left alone."
  (interactive)
  (let ((quote-start (or (sw-python--string-start)
                         (user-error "Not in a string"))))
    (save-excursion
      (goto-char quote-start)
      (skip-syntax-backward "w_")
      (let ((prefix (buffer-substring-no-properties (point) quote-start))
            (case-fold-search nil))
        (cond
         ((not (string-match-p "\\`[rRbBuUfFtT]\\{0,2\\}\\'" prefix))
          (user-error "Not a string prefix: %s" prefix))
         ((string-match "[fF]" prefix)
          (delete-region (+ (point) (match-beginning 0))
                         (+ (point) (match-end 0))))
         ((string-match-p "[bBuUtT]" prefix)
          (user-error "A %s string cannot be an f-string" prefix))
         (t
          (goto-char quote-start)
          (insert "f")))))))

(defun sw-python-repl-toggle ()
  "Toggle a project-scoped Python REPL using the venv."
  (interactive)
  (let* ((python
          (or (and (fboundp 'pet-executable-find)
                   (pet-executable-find "python"))
              python-shell-interpreter))
         (python-shell-interpreter python)
         (proc-name
          (python-shell-get-process-name 'project)))
    (sw-toggle-window (get-buffer (format "*%s*" proc-name))
                      (lambda () (run-python nil 'project t)))))

(defun sw-python-sort-imports ()
  "Sort imports in the current buffer with ruff."
  (interactive)
  (apheleia-format-buffer 'ruff-isort))

(use-package python
  :ensure nil
  :custom
  (python-indent-offset 4)
  (python-shell-interpreter "python3")
  (python-shell-completion-native-enable nil)
  :config
  (add-hook 'python-ts-mode-hook #'sw-python-font-lock-setup))

;; Pytest integration
(use-package python-pytest
  :commands (python-pytest
             python-pytest-file
             python-pytest-file-dwim
             python-pytest-run-def-or-class-at-point
             python-pytest-repeat
             python-pytest-dispatch))

;; Virtual environment detection
(use-package pet
  :custom
  ;; Only the project root and the parents of the file.  The default then
  ;; searches the whole project with fd and git, and as pet does not cache
  ;; what it did not find, it does so again for every tool it looks up.
  (pet-find-file-functions '(pet-find-file-from-project-root
                             pet-locate-dominating-file))
  ;; :init, not :config: with `use-package-always-defer' nothing loads
  ;; pet, so a :config add-hook would never be installed. The hook's
  ;; call to the autoloaded `pet-mode' is what pulls the package in.
  :init
  ;; pet probes the filesystem and spawns executables to locate the venv and
  ;; tools. Over Tramp each probe is a remote round-trip, which makes opening
  ;; even tiny remote Python files slow, so skip it on remote buffers (same
  ;; treatment as eglot).
  (add-hook 'python-base-mode-hook
            (lambda ()
              (unless (file-remote-p default-directory)
                (pet-mode)))))

;; Poetry lock files are TOML
(add-to-list 'auto-mode-alist '("poetry\\.lock\\'" . conf-toml-mode))

;;; Go

(use-package go-ts-mode
  :ensure nil
  ;; go.mod would open in the mode of Modula-2
  :mode ("\\.go\\'" ("/go\\.mod\\'" . go-mod-ts-mode))
  :custom
  (go-ts-mode-indent-offset 4)
  :hook (go-ts-mode . (lambda () (setq-local indent-tabs-mode t))))

;; Go test integration
(use-package gotest
  :commands (go-test-current-test
             go-test-current-file
             go-test-current-project
             go-run))

;;; Rust

(use-package rust-ts-mode
  :ensure nil
  :mode "\\.rs\\'")

(use-package cargo
  :hook (rust-ts-mode . cargo-minor-mode))

;;; JavaScript/TypeScript

(defun sw-js-font-lock-setup ()
  "Add font-lock rules for template literal interpolations.
Works for both JS and TypeScript tree-sitter modes."
  (let ((lang (treesit-language-at (point-min))))
    (unless (seq-some
             (lambda (level)
               (memq 'string-interpolation level))
             treesit-font-lock-feature-list)
      ;; Mutate a buffer-local copy, not the shared global list, so
      ;; the first JS/TS buffer does not alter defaults session-wide.
      (let ((flist (copy-tree treesit-font-lock-feature-list)))
        (setf (nth 1 flist)
              (append (nth 1 flist) '(string-interpolation)))
        (setq-local treesit-font-lock-feature-list flist)))
    (setq-local treesit-font-lock-settings
                (append
                 treesit-font-lock-settings
                 (treesit-font-lock-rules
                  :language lang
                  :feature 'string-interpolation
                  :override t
                  '((template_substitution
                     (identifier)
                     @font-lock-variable-use-face)))))
    (treesit-font-lock-recompute-features)))

(use-package js
  :ensure nil
  ;; Replaced by `js-ts-mode' as those of the others are
  :mode ("\\.[cm]js\\'" . js-mode)
  :custom
  (js-indent-level 2)
  :config
  (add-hook 'js-ts-mode-hook #'sw-js-font-lock-setup))

(use-package typescript-ts-mode
  :ensure nil
  :mode ("\\.ts\\'" ("\\.tsx\\'" . tsx-ts-mode))
  :custom
  (typescript-ts-mode-indent-offset 2)
  :config
  (add-hook 'typescript-ts-mode-hook #'sw-js-font-lock-setup)
  (add-hook 'tsx-ts-mode-hook #'sw-js-font-lock-setup))

;;; Web

(use-package web-mode
  :mode ("\\.html?\\'" "\\.vue\\'" "\\.svelte\\'")
  :custom
  (web-mode-markup-indent-offset 2)
  (web-mode-css-indent-offset 2)
  (web-mode-code-indent-offset 2)
  (web-mode-script-padding 2)
  (web-mode-style-padding 2)
  (web-mode-enable-auto-pairing nil))

;;; JSON/YAML

;; Emacs opens .json files in `js-json-mode', see `sw-treesit-remaps'
(use-package json-ts-mode
  :ensure nil
  :hook (json-ts-mode . (lambda () (setq-local tab-width 2))))

(use-package yaml-ts-mode
  :ensure nil
  :mode "\\.ya?ml\\'")

;;; Markdown
;; Extensions are registered by the package autoloads, no :mode needed

(use-package markdown-mode
  :custom
  (markdown-fontify-code-blocks-natively t)
  (markdown-command "pandoc"))

;;; Shell

(use-package sh-script
  :ensure nil
  :custom
  (sh-basic-offset 2))

;;; SQL

(defun sw-sql-repl-toggle ()
  "Toggle a SQL REPL window."
  (interactive)
  (sw-toggle-window (sql-find-sqli-buffer) #'sql-product-interactive))

(use-package sql
  :ensure nil
  :mode (("\\.sql\\'"   . sql-mode)
         ("\\.mysql\\'" . sql-mode)
         ("\\.pgsql\\'" . sql-mode)))

;;; Emacs Lisp

(defun sw-ielm-toggle ()
  "Toggle an IELM (Emacs Lisp REPL) window."
  (interactive)
  (sw-toggle-window (get-buffer "*ielm*") #'ielm))

(use-package package-lint
  :commands package-lint-current-buffer)

;;; Other file types
;; These packages register their extensions through autoloads, only
;; web-mode below needs an explicit :mode

(use-package dockerfile-ts-mode
  :ensure nil
  :mode "\\(?:Dockerfile\\(?:\\..*\\)?\\|\\.[Dd]ockerfile\\)\\'")

(use-package docker
  :commands docker)

(use-package terraform-mode)

(use-package lua-ts-mode
  :ensure nil
  :mode "\\.lua\\'")

(use-package nginx-mode)

(use-package scad-mode)

(use-package typst-ts-mode
  :ensure (:host codeberg :repo "meow_king/typst-ts-mode"))

(use-package make-mode
  :ensure nil
  ;; Makefile.dev and the like, Emacs knows the plain names
  :mode ("/Makefile\\.[^/]*\\'" . makefile-gmake-mode))

;; ROS file support (messages, services, actions, launch)
(use-package ros-face
  :ensure (:host github :repo "smallwat3r/emacs-ros-face"))

;; Conky config files are Lua
(add-to-list 'auto-mode-alist '("conky\\.conf\\'" . lua-ts-mode))

;; Djot (use markdown-mode as syntax is similar)
(add-to-list 'auto-mode-alist '("\\.dj\\'" . markdown-mode))

;;; Editorconfig

(use-package editorconfig
  :ensure nil
  :hook (sw-first-file . editorconfig-mode))

(provide 'sw-programming)
;;; sw-programming.el ends here
