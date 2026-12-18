# ⚡ Lightemacs - Emacs, at the speed of thought

- Author: [James Cherti](https://www.jamescherti.com/)
- License: GPL 3.0 or later

<p align="center">
<img src="https://jamescherti.com/misc/lightemacs-m.png" width="40%" />
</p>

[**Lightemacs**](https://github.com/jamescherti/lightemacs) is a fast, lightweight Emacs configuration that works out of the box: start Emacs, and a modern editing environment is already there (completion, search, persistent undo, code folding, and responsiveness tuning included), without a framework, a DSL, or a CLI to maintain.

- **Fast:** Built on the optimized init files of [minimal-emacs.d](https://github.com/jamescherti/minimal-emacs.d). Your entire Lightemacs configuration is byte-compiled and natively compiled, most packages remain deferred until triggered by hooks, keybindings, or file associations, and built-in and third-party settings are tuned so input feels instant.
- **Lightweight:** Load only the modules you need. Passing an empty module list reduces the configuration directly to a base minimal-emacs.d setup, and you can even add a module on the fly in a running session with `M-x lightemacs-load-module`, no restart required.
- **No lock-in:** Configuration is plain Emacs Lisp, and changes take effect the next time you start Emacs, with no custom DSL and no CLI tool to run after every edit. Choose between `package.el`, `straight.el`, or `elpaca`, and treat evil-mode and other tools as optional modules.

## Why choose Lightemacs?

Doom Emacs and Spacemacs provide opinionated, batteries-included environments built around custom configuration DSLs, CLI tools, and deep evil-mode integration. Lightemacs takes the opposite approach: it starts from a `minimal-emacs.d` foundation and stays close to standard Emacs Lisp, so the configuration that makes Emacs fast and modern remains *your* configuration, not a framework's.

If you have kept vanilla Emacs precisely because you did not want to learn a distribution's macro system or give up `package.el`, but still want the startup speed and completion stack of a distribution, Lightemacs was made for you.

| Feature                 | Lightemacs                                                                                   | Doom Emacs                                                                                               | Spacemacs                                                                                          |
|-------------------------|----------------------------------------------------------------------------------------------|----------------------------------------------------------------------------------------------------------|----------------------------------------------------------------------------------------------------|
| **Core Philosophy**     | Minimalist base that scales up by adding Lightemacs modules.                                 | Curated, opinionated IDE focused on speed and Vim ergonomics.                                            | Batteries-included distribution focused on discoverability and layers.                             |
| **Baseline Footprint**  | Equivalent to `minimal-emacs.d` when no modules are enabled.                                 | Ships with its own custom CLI (`doom`), macro DSL (`package!`, `use-package!`), and heavy core defaults. | Heavy core with extensive abstraction layers, custom keybinding schemes, and pre-bundled packages. |
| **Configuration Style** | Standard Emacs Lisp: `config.el`. There is no need to run any CLI tool after making changes. | Custom declarative DSL (`init.el`, `config.el`, `packages.el`) requiring `doom sync` after changes.      | Layer-based configuration inside a `.spacemacs` dotfile.                                           |
| **Package Management**  | Supports `package.el`, `straight.el`, and `elpaca`.                                          | Custom wrapper around `straight.el`.                                                                     | Built primarily around `package.el` with custom layer recipes.                                     |
| **Keybindings**         | Standard Emacs bindings by default (`evil-mode` is **optional**).                            | `evil-mode` (Vim) is central and deeply integrated across all modules.                                   | Holy (Emacs) or Evil (Vim) modes.                                                                  |

## Quick Start

You need Emacs 29.1 or newer and Git.

Step 1: Clone the repository into `~/.emacs.d`:

```sh
git clone --depth 1 https://github.com/jamescherti/lightemacs ~/.emacs.d
```

Step 2: Start Emacs and wait for the initial package installation to complete. By default, it will configure the [le-flavor-dev](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-dev.el) flavor.

Step 3: Open your user configuration with `M-x lightemacs-edit-config` and add the following to your `~/.emacs.d/lisp/local/config.el`:

```elisp
;;; config.el --- Lightemacs Configuration -*- lexical-binding: t; -*-

;;; Code:

(setq lightemacs-theme-name 'modus-vivendi)
(setq lightemacs-theme-default-font "DejaVu Sans Mono")

;; le-flavor-dev: A development and writing environment that includes
;; completion, search, formatting, Flymake, snippets, and more:
;; https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-dev.el
;;
;; All built-in Lightemacs modules are available here:
;; https://github.com/jamescherti/lightemacs/tree/main/lisp/lightemacs/modules/
(setq lightemacs-modules '(le-flavor-dev

                           ;; Uncomment `le-group-evil' to configure Vim Keybindings (evil + evil-collection)
                           ;; le-group-evil
                           ))

;;; config.el ends here
```

You can customize Emacs by adding ready-to-use modules to the `lightemacs-modules` list (see below). Lightemacs ships with **108 built-in modules** in the [lisp/lightemacs/modules/](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/) directory.

## Features:

- **Optimized startup:** Fast initialization times through carefully tuned default settings. (Based on the optimized init files [minimal-emacs.d](https://github.com/jamescherti/minimal-emacs.d))
- **Minimalist user interface:** Provides a clean, distraction-free environment focused entirely on your buffer content.
- **Modular architecture:** Offers a set of configurable modules that can be toggled individually to match your workflow.
- **Lazy evaluation:** The majority of packages remain completely inactive until explicitly triggered by specific hooks, key mappings, or file associations. This minimizes memory usage and keeps the runtime footprint small.
- **Preconfigured performance enhancements:** Improves the responsiveness of built-in and third-party packages out of the box. Adjustments to tools like *consult* or *show-paren* eliminate perceived input lag and ensure a highly efficient editing experience.
- *Native compilation:* Developed with native compilation in mind. Every component, including initialization files and modules containing use-package declarations, can be natively compiled to maximize execution speed.
- Reduced clutter: A `var/` directory (e.g., `~/.emacs.d/var/`) is used to store all files that Emacs normally places in the base directory (e.g., `~/.emacs.d`). By default, Emacs stores configuration files, caches, backups, and other data within `~/.emacs.d`, which can accumulate over time and complicate management.

![](https://www.jamescherti.com/misc/screenshot-minimal-emacs-2.png)

Lightemacs is built directly on [minimal-emacs.d](https://github.com/jamescherti/minimal-emacs.d), inheriting its fast startup and highly optimized defaults. While minimal-emacs.d offers a bare foundation that requires manual setup, Lightemacs works out of the box. It automatically enables modern features like advanced completion, persistent undo, and performance optimizations, all while retaining full compatibility with minimal-emacs.d's configuration structure.

## Install Lightemacs

- **Important:** Ensure that the `~/.emacs` and `~/.emacs.el` files do not exist. These files cause Emacs to ignore `~/.emacs.d/init.el`. ([more information](https://www.gnu.org/software/emacs/manual/html_node/emacs/Find-Init.html#Find-Init)).
- **Debug:** If a package or any other functionality is not working as expected, start Emacs with `emacs --debug-init` to enable debug mode and obtain the backtrace.

### Install method 1: Install Lightemacs into ~/.emacs.d (preferred)

Execute the following command install this repository into `~/.emacs.d`:
```
git clone --depth 1 https://github.com/jamescherti/lightemacs ~/.emacs.d
```

Start Emacs and wait for the initial package installation to complete. Open your user configuration with `M-x lightemacs-edit-config` to start configuring Lightemacs.

### Install method 2: Install Lightemacs into ~/.lightemacs.d

To install *Lightemacs* in a non-default directory, use the `--init-directory` Emacs option to specify your desired configuration path. For example, to install *Lightemacs* in `~/.lightemacs.d/`, follow these steps:

Step 1: Clone the repository into `~/.lightemacs.d/` using:

```
git clone --depth 1 https://github.com/jamescherti/lightemacs ~/.lightemacs.d
```

Step 2: Start Emacs with the new configuration directory:

```
emacs --init-directory ~/.lightemacs.d
```

Open your user configuration with `M-x lightemacs-edit-config` to start configuring Lightemacs.

## Update Lightemacs

To update your Lightemacs configuration and its submodules, run the following commands:
```
git -C ~/.emacs.d pull
```

## Example configurations

The `~/.emacs.d/lisp/local/config.el` file serves as the primary configuration for Lightemacs, allowing settings to be adjusted and additional packages to be installed. (If the configuration directory is changed, for example to `~/.lightemacs.d/`, the main configuration file will then be located at `~/.lightemacs.d/lisp/local/config.el`.)

(The `lightemacs-modules` list specifies which modules Lightemacs loads. If the list is empty, no modules load, resulting in a configuration identical to minimal-emacs.d. The Lightemacs framework is minimalist, allowing you to choose exactly what you need for your configuration.)

### Example 1

Here is an example of `~/.emacs.d/lisp/local/config.el` based on **le-flavor-dev**:

```elisp
;;; config.el --- Lightemacs Configuration -*- lexical-binding: t; -*-

;;; Code:

;; Configure le-theme
(setq lightemacs-theme-name 'modus-vivendi)

;; Alternative theme
;; (setq lightemacs-theme-name 'ef-melissa-light)
;; (setq lightemacs-theme-package 'ef-themes)

(setq lightemacs-frame-title-format "%b - Lightemacs")
(setq lightemacs-theme-default-font "DejaVu Sans Mono")
(setq lightemacs-theme-variable-font "Deja Vu Sans") ; optional
;; (setq lightemacs-reduce-messages t)

;; (setq corfu-auto t) ; Auto completion (Disabled by default)
;; (setq-default display-line-numbers-type 'relative)

;; For users who like features such as the menu bar and dialog boxes:
;; (setq lightemacs-ui-features '(dialogs menu-bar tooltips context-menu))

;; (add-hook 'python-mode-hook #'eglot-ensure)
;; (add-hook 'python-ts-mode-hook #'eglot-ensure)

;; Modules that are enabled:
(setq lightemacs-modules '(le-flavor-dev
                           le-display-line-numbers

                           ;; These modules are not included in le-flavor-dev and can be uncommented
                           ;; if you need them:

                           ;; NOTE: le-group-evil configures Vim Keybindings (evil + evil-collection):
                           ;; le-group-evil
                           ;; le-evil-commentary
                           ;; le-evil-surround
                           ;; le-evil-visualstar

                           ;; le-vim-tab-bar
                           ;; le-easysession  ;; Persist and restore session
                           ;; le-buffer-terminator
                           ;; le-buffer-guardian  ;; Auto save buffers
                           ;; le-apheleia
                           ;; le-diff-hl
                           ;; le-xclip
                           ;; le-quick-sdcv
                           ;; le-which-key
                           ;; le-indent-bars
                           ;; le-evil-matchit
                           ;; le-paredit
                           ;; le-enhanced-evil-paredit
                           ;; le-inhibit-mouse
                           ;; le-winner
                           ;; le-ace-window
                           ;; le-magit
                           ;; le-server
                           ;; le-rainbow-delimiters
                           ;; le-package-lint-flymake
                           ))

;;; config.el ends here
```

The **le-flavor-dev** flavor provides a complete setup for software development and prose writing. It integrates a modern completion and search stack (Vertico, Consult, Embark, Orderless, Marginalia, Corfu, and Cape), persistent undo history via undo-fu-session, and performance optimizations through byte-compilation and gcmh. For coding, it adds automatic code formatting (Apheleia), on-the-fly syntax checking (Flymake), snippets (YASnippet), jump-to-definition (dumb-jump), automatic indentation detection (dtrt-indent), and comprehensive code folding. It also includes dedicated major modes for Markdown, YAML, CSV, and Git configurations, full support for Emacs Lisp development with Paredit and formatting tools, and fast navigation utilities such as Avy and Expand Region. (See the [le-flavor-dev](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-dev.el) source for the full package list).

Notes:
- Uncomment le-group-evil if you need evil keybindings.

### Example 2

This `~/.emacs.d/lisp/local/config.el` configuration is based on [le-flavor-base](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-base.el):

```elisp
;;; config.el --- Lightemacs Configuration -*- lexical-binding: t; -*-

;; Configure le-theme
(setq lightemacs-theme-name 'modus-vivendi)

;; Alternative theme
;; (setq lightemacs-theme-name 'ef-melissa-light)
;; (setq lightemacs-theme-package 'ef-themes)

(setq lightemacs-frame-title-format "%b - Lightemacs")
(setq lightemacs-theme-default-font "DejaVu Sans Mono")
(setq lightemacs-theme-variable-font "Deja Vu Sans") ; optional
;; (setq lightemacs-reduce-messages t)

;; (setq corfu-auto t) ; Auto completion (Disabled by default)
;; (setq-default display-line-numbers-type 'relative)

;; For users who like features such as the menu bar and dialog boxes:
;; (setq lightemacs-ui-features '(dialogs menu-bar tooltips context-menu))

;; (add-hook 'python-mode-hook #'eglot-ensure)
;; (add-hook 'python-ts-mode-hook #'eglot-ensure)

;; le-flavor-base includes:
;; -----------------------------
(setq lightemacs-modules '(;; le-flavor-base enables:
                           ;;   le-theme le-default-settings le-dired le-savehist
                           ;;   le-elec-pair le-paren le-recentf le-saveplace
                           ;;   le-autorevert
                           le-flavor-base
                           le-display-line-numbers

                           ;; NOTE: le-group-evil configures Vim Keybindings (evil + evil-collection):
                           ;; le-group-evil
                           ;; le-evil-commentary
                           ;; le-evil-surround
                           ;; le-evil-visualstar

                           ;; le-vim-tab-bar
                           ;; le-easysession  ;; Persist and restore session
                           ;; le-buffer-terminator
                           ;; le-buffer-guardian  ;; Auto save buffers
                           ;; le-apheleia
                           ;; le-diff-hl
                           ;; le-xclip
                           ;; le-quick-sdcv
                           ;; le-which-key
                           ;; le-indent-bars
                           ;; le-evil-matchit
                           ;; le-paredit
                           ;; le-enhanced-evil-paredit
                           ;; le-inhibit-mouse
                           ;; le-winner
                           ;; le-ace-window
                           ;; le-magit
                           ;; le-server
                           ;; le-rainbow-delimiters
                           ;; le-package-lint-flymake

                           le-so-long

                           ;; Auto compile all .el files
                           le-compile-angel

                           ;; Import environment variables like $PATH from a login shell
                           le-exec-path-from-shell

                           ;; The Garbage Collector Magic Hack
                           le-gcmh

                           ;; The undo-fu package is a lightweight wrapper around Emacs' built-in undo
                           ;; system, providing more convenient undo/redo functionality while preserving
                           ;; access to the full undo history.
                           le-undo-fu

                           ;; The undo-fu-session package complements undo-fu by enabling the saving and
                           ;; restoration of undo history across Emacs sessions, even after restarting.
                           le-undo-fu-session

                           ;; `dired': Filter dotfiles, omit files, and files listed in .gitignore
                           le-dired-filter

                           ;; Corfu enhances in-buffer completion by displaying a compact popup with
                           ;; current candidates, positioned either below or above the point. Candidates
                           ;; can be selected by navigating up or down.
                           le-corfu
                           le-corfu-popupinfo

                           ;; (Cape integrates with corfu)
                           ;;
                           ;; Cape, or Completion At Point Extensions, extends the capabilities of
                           ;; in-buffer completion. It integrates with Corfu or the default completion
                           ;; UI, by providing additional backends through
                           ;; completion-at-point-functions.
                           le-cape

                           ;; (Vertico, Consult, and Embark collectively enhance Emacs' completion and
                           ;; navigation capabilities.)
                           ;;
                           ;; Vertico provides a vertical completion interface, making it easier to
                           ;; navigate and select from completion candidates (e.g., when M-x is
                           ;; pressed).
                           le-vertico

                           ;; (Vertico, Consult, and Embark collectively enhance Emacs' completion and
                           ;; navigation capabilities.)
                           ;;
                           ;; Consult offers a suite of commands for efficient searching, previewing,
                           ;; and interacting with buffers, file contents, and more, improving various
                           ;; tasks.
                           le-consult

                           ;; (Vertico, Consult, and Embark collectively enhance Emacs' completion and
                           ;; navigation capabilities.)
                           ;;
                           ;; Embark integrates with these tools to provide context-sensitive actions
                           ;; and quick access to commands based on the current selection, further
                           ;; improving user efficiency and workflow within Emacs. Together, they create
                           ;; a cohesive and powerful environment for managing completions and
                           ;; interactions.
                           le-embark

                           ;; Integration between Embark and Consult
                           le-embark-consult

                           ;; Enable flexible, unordered matching (Orderless) for Vertico. This allows
                           ;; typing multiple parts of a candidate in any order, making it easier to
                           ;; find functions, variables, or files even if you only remember fragments.
                           ;;
                           ;; Example in Vertico:
                           ;; - Typing "main test" matches "test_main.py"
                           ;; - Typing "read me" matches "README.md"
                           le-orderless

                           ;; Marginalia enriches minibuffer completions with contextual annotations. It
                           ;; Enhances Vertico by adding rich annotations to completion candidates, such
                           ;; as file sizes, documentation, or metadata.
                           le-marginalia

                           ;; prescient.el is a library for sorting and
                           ;; filtering lists of candidates, such as those
                           ;; presented by packages like Vertico or Corfu.
                           le-prescient
                           le-vertico-prescient
                           le-corfu-prescient

                           ;; Filetypes
                           le-csv-mode
                           le-markdown-mode
                           le-maybe-yaml-ts
                           le-git-modes

                           ;; The persist-text-scale Emacs package provides
                           ;; `persist-text-scale-mode', which ensures that all
                           ;; adjustments made with `text-scale-increase' and
                           ;; `text-scale-decrease' are persisted and restored
                           ;; across sessions.
                           le-persist-text-scale

                           ;; This package provides functions to detects the
                           ;; indentation offset used in existing source code
                           ;; files and automatically adjusts Emacs settings
                           ;; accordingly, thereby simplifying the editing of
                           ;; files created in external environments.
                           le-dtrt-indent

                           ;; Development
                           le-apheleia
                           le-yasnippet
                           le-yasnippet-snippets
                           le-dumb-jump
                           le-flymake

                           ;; Code Folding
                           ;; Includes:
                           ;;   le-outline-indent
                           ;;   le-hideshow le-treesit-fold le-kirigami
                           le-group-code-folding

                           ;; Development: Elisp
                           ;; le-group-emacs-lisp includes:
                           ;;   le-highlight-defined le-aggressive-indent
                           ;;   le-easy-escape
                           le-group-emacs-lisp
                           le-elisp-autofmt
                           le-page-break-lines

                           ;; The bufferfile package provides helper functions
                           ;; to delete, rename, or copy buffer files.
                           le-bufferfile

                           ;; Misc
                           le-helpful
                           le-avy
                           le-expand-region
                           le-org-appear
                           le-stripspace))

;;; config.el ends here
```

## Modules

Lightemacs is assembled from *modules*: self-contained Emacs Lisp files that configure a package or a related set of features (for example, `le-evil.el` configures Evil). Modules live in one of these directories:

- `~/.emacs.d/lisp/lightemacs/modules/`: modules bundled with Lightemacs.
- `~/.emacs.d/lisp/local/modules/`: your personal modules.

Both directories are added to the `load-path`, and modules are loaded in order from the `lightemacs-modules` list, which you set in `~/.emacs.d/lisp/local/config.el`. `init.el` loads them at the end of initialization with `lightemacs-load-module`.

### Loading modules before and after init

A module usually does not enable its minor modes when the file is loaded. Instead, it registers the mode functions on target hooks (with `lightemacs-module-hooks`), such as `lightemacs-after-init-hook`, `lightemacs-emacs-startup-hook`, `lightemacs-on-first-buffer-hook`, or `lightemacs-on-first-input-hook`. These startup hooks run exactly once, shortly after initialization.

This makes the loading time matter:

- **Before or during init** (the normal case): the modes are enabled when the target hooks run.
- **After init** (e.g., a module installed at runtime): the startup hooks have already run and will never fire again. To avoid dead modules, `lightemacs-module-hooks` detects this case and enables the modes immediately instead of adding them to hooks that can no longer run.

This is what makes it possible to load a module on the fly in a running Emacs session, without restarting:

```
M-x lightemacs-load-module
```

This command lists all modules that are available (not loaded yet) in both module directories, lets you choose one interactively, and loads it. Its modes take effect right away. To make a module permanent, add its name to the `lightemacs-modules` list in `~/.emacs.d/lisp/local/config.el`.

## Your own module

You can define your own modules to extend the configuration. For instance, create a new file named `~/.emacs.d/lisp/local/modules/my-first-module.el`:
```elisp
;;; my-first-module.el --- my-first-module -*- lexical-binding: t -*-

;; Author: Your name <name@domain.com>
;; URL: https://github.com/jamescherti/lightemacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.9.9
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; My first module.

;;; Code:

;; Display of line numbers in the buffer:
(setq-default display-line-numbers-type 'relative)
(dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook))
  (add-hook hook #'display-line-numbers-mode))

(provide 'my-first-module)

;; Local variables:
;; byte-compile-warnings: (not free-vars)
;; End:

;;; my-first-module.el ends here
```

Next, register the module in your `~/.emacs.d/lisp/local/config.el` file by appending it to the `lightemacs-modules` list:

```elisp
;;; config.el --- Lightemacs Config -*- lexical-binding: t; -*-

(setq lightemacs-modules '(le-flavor-base

                           ;; My module
                           my-first-module

                           ;; Vim keybindings
                           le-group-evil))
```

## All the flavors

- [le-flavor-core](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-core.el): A minimal setup that includes the default theme and font, improved default settings, and Dired. Always include *le-flavor-core* when creating your own flavor.
- [le-flavor-base](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-base.el): Everyday essentials built on `le-flavor-core`, adding minibuffer history, automatic delimiter pairing, which-key, and a recent-files list.
- [le-flavor-dev](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-dev.el): A complete setup for software development and prose writing, including a modern completion and search stack, code formatting, Flymake, snippets, code folding, and dedicated major modes.
- [le-flavor-dev-plus](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/le-flavor-dev-plus.el): The most comprehensive setup. Everything in `le-flavor-dev`, plus prescient-ranked completion, Git tooling (Magit and diff-hl), compile-angel, and other productivity extras.

## Modules that are part of le-flavor-core

- **le-default-settings**: Configure enhanced default settings, including improved defaults, backup files, warnings to ignore, a minibuffer depth indicator, scrolling, window behavior... *This is one of the most important modules. Keep it enabled.* This also enables default keybindings, such as "C--" (text-scale-decrease), "C-+" text-scale-increase, and "C-0" (text-scale-adjust).

- **le-dired**: Configures Dired to display directories before files and to omit specified files and directories (e.g., `.git`, `*.pyc`, `*.o`). The parent directory entry (`..`) can be hidden by setting the variable `lightemacs-dired-omit-parent-directory` to `t`. (The `..` entry is redundant since pressing the `-` key navigates to the parent directory.) The variable `lightemacs-dired-hide-details-mode`, enabled by default, hides file details such as permissions, sizes, and modification dates.

- **le-theme**: Loads the default theme and font. It can be configured via the `lightemacs-theme-name` variable. To customize this theme and font, add the following to the `~/.emacs.d/lisp/local/config.el` file:

```emacs-lisp
;; Theme
(setq lightemacs-theme-name 'modus-vivendi)
;; (setq lightemacs-theme-name 'modus-operandi)

;; Font
(setq lightemacs-theme-default-font "Monospace")
```

## Modules that are part of le-flavor-base

- **le-flavor-core**: Includes le-theme, le-default-settings, and le-dired.

- **le-savehist**: Configures savehist, a built-in Emacs feature that preserves the minibuffer history between sessions. It saves the history of inputs in the minibuffer, such as commands, search strings, and other prompts, to a file. This allows users to retain their minibuffer history across Emacs restarts.

- **le-elec-pair**: Automatically insert matching delimiters (), {}...

- **le-which-key**: The built-in which-key package dynamically displays available keybindings in a popup or dedicated buffer as a key sequence is entered. It facilitates discovery and retention of key combinations by presenting context-sensitive completions, thereby enhancing navigation through complex or highly customized keymaps.

- **le-paren**: `show-paren-mode` allows one to see matching pairs of parentheses and other characters. When point is on the opening character of one of the paired characters, the other is highlighted. When the point is after the closing character of one of the paired characters, the other is highlighted.

- **le-recentf**: Recentf maintains a list of recently accessed files, making it easier to reopen files you have worked on recently. In addition to its built-in capabilities, the **le-recentf** module provides the following enhancements: Inserts the current file at the beginning of the recent files list upon buffer switch, Cleans up the recent files list when quitting Emacs, prior to its automatic saving, Cleans up and saves the recentf list every `lightemacs-recentf--auto-save-timer-interval` seconds (default: 550), Decrease recentf-mode verbosity by restricting its messages to the `*Messages*` buffer, preventing display in the minibuffer. Key mapping: Use `C-f` to invoke `recentf`.

- **le-saveplace**: Enables `save-place-mode`, which makes Emacs remember the last location within a file when reopened. This facilitates resuming work exactly where it was left off. (When `scroll-conservatively` is set to 101 or higher, Emacs may position the point near the bottom of the window, which can be disorienting. The **le-saveplace** module addresses this by automatically recentering the window after `save-place` restores the cursor position, ensuring that the point is more centrally located even when `scroll-conservatively` is high.)

- **le-autorevert**: Auto-revert is a feature that automatically updates the contents of a buffer to reflect changes made to the underlying file on disk.

## Other modules

- **le-dired-filter**: Uses `dired-filter` to hide files, including dotfiles, omitted files, and files ignored by Git. By default, the **le-dired-filter** module only enables `dired-filter-by-omit`:
  ```emacs-lisp
  ;; By default, `dired-filter-by-omit' excludes "."
  (setq lightemacs-dired-filter-setup-hook '(dired-filter-by-omit))
  ```

- **le-easysession**: Configures [easysession](https://github.com/jamescherti/easysession.el), a comprehensive session management for Emacs. It is capable of persisting and restoring file-visiting buffers, indirect buffers (clones), buffer narrowing, Dired buffers, window configurations, the built-in tab-bar (including tabs, their buffers, and associated windows), as well as entire Emacs frames (frame name, size, position, etc.). This package is a robust desktop.el replacement.

- **le-vertico**: Configures [Vertico](https://github.com/minad/vertico), a vertical completion interface, making it easier to navigate and select from completion candidates (e.g., when `M-x` is pressed).

- **le-consult**: Configures [Consult](https://github.com/minad/consult), a suite of commands for efficient searching, previewing, and interacting with buffers, file contents, and more, improving various tasks. *(Try `M-x consult-rg` to search your project using ripgrep, or `M-x consult-fd` to quickly locate files in your workspace.)* This module configures: consult, consult-xref, and consult-imenu. This module also provides improved default settings for `consult-fd`, `consult-find`, `consult-grep`, and `consult-ripgrep`, enhancing file and text search performance and usability.

- **le-embark**: Configures [Embark](https://github.com/oantolin/embark), a tool that provides context-sensitive actions and quick access to commands based on the current selection, further improving user efficiency and workflow within Emacs. Together, they create a cohesive environment for managing completions and interactions. *(While searching with `M-x consult-rg` or `M-x consult-fd`, you can use `M-x embark-export` to act on the search results. This allows you to export the matches to another buffer, perform batch operations, or open multiple files at once, providing an excellent way to manipulate and navigate large sets of results.)*

- **le-embark-consult**: Integrates [Embark](https://github.com/oantolin/embark) with [Consult](https://github.com/minad/consult), so that consult commands (such as `consult-rg` or `consult-fd`) can be acted on directly with Embark actions (for example, via `embark-export`). This binds the completion and search stack into a cohesive workflow for acting on result lists.

- **le-marginalia**: Configures [Marginalia](https://github.com/minad/marginalia), a package that enriches minibuffer completions with contextual annotations. It enhances Vertico by adding rich annotations to completion candidates, such as file sizes, documentation, or metadata.

- **le-orderless**: Enable flexible, unordered matching (Orderless) for Vertico. This allows you to type multiple parts of a candidate in any order, making it easier to find functions, variables, or files even if you only remember fragments. It speeds up navigation by removing the need to type exact prefixes. For example, typing "main test" matches "test_main.py", "read me" matches "README.md".

- **le-consult-dir**: Configures the [consult-dir](https://github.com/karthink/consult-dir) package which extends the Consult framework by providing convenient ways to quickly switch to and insert directory paths. It supports switching to recent directories, project roots (if available), bookmarks, or TRAMP hosts. Similar to tools like *autojump* or *fasd*, it enables fast directory-jumping in Emacs. The command `M-x consult-dir` is globally available on `C-x C-d`, and is also bound within the minibuffer completion map to allow directory switching while completing file paths. Additionally, `consult-dir-jump-file` is bound to `C-x C-j` in the minibuffer, enabling direct navigation to files within a chosen directory, thereby extending the file-jumping workflow directly from minibuffer-based commands. (By default, this module also integrates with `fasd`, providing directory candidates from it when `fasd` is installed.)

- **le-corfu**: [Corfu](https://github.com/minad/corfu) enhances in-buffer completion by displaying a compact popup with current candidates, positioned either below or above the point. Candidates can be selected by navigating up or down. By default, Corfu shows completions automatically without requiring the user to press Tab.

- **le-corfu-popupinfo**: Configures [corfu-popupinfo](https://github.com/minad/corfu), which displays a side window with extra details when you select a completion candidate. For example, when completing a function name like `find-file`, the popup automatically shows its docstring or the file path where the function is defined. (Requirement: corfu)

- **le-nerd-icons-corfu**: Configures [nerd-icons-corfu](https://github.com/LuigiPiucco/nerd-icons-corfu), which adds a column of metadata icons to the left or right of candidates in the popup menu. Instead of plain text items, candidates appear with visual markers indicating their type (functions, variables, faces, keywords, modules...).

- **le-nerd-icons-dired**: Configures [nerd-icons-dired](https://github.com/rainstormstudio/nerd-icons-dired), which adds Nerd Font icons to file and folder listings in Dired. It displays icons beside their names to help identify file types at a glance.

- **le-nerd-icons**: Configures [nerd-icons](https://github.com/rainstormstudio/nerd-icons.el), an icon library that provides glyphs and symbols from Nerd Fonts across Emacs buffers, modes, and completion interfaces. After enabling this module, run `M-x nerd-icons-install-fonts` to install the required font files.

- **le-cape**: Configures [Cape](https://github.com/minad/cape), or Completion At Point Extensions, extends the capabilities of in-buffer completion. It integrates with Corfu or the default completion UI, by providing additional backends through completion-at-point-functions.

- **le-prescient**: Configures [prescient.el](https://github.com/radian-software/prescient.el) is a library for sorting and filtering lists of candidates, such as those presented by packages like Vertico or Corfu. The main benefit of *prescient.el* is that it adaptively orders candidates based on both frequency and recency of selection, making frequently used options appear first without sacrificing predictable filtering results. Additional prescient modules:
  - **le-vertico-prescient**: When prescient.el is used with Vertico, prescient.el enhances minibuffer completion by dynamically reordering candidates based on frequency and recency, making it faster to select commonly used options while preserving consistent, predictable filtering. **Example:** When running `M-x` and repeatedly selecting the command `compile`, prescient.el will place `compile` near the top of the Vertico minibuffer list in future sessions, reducing the need to type its full name.

- **le-corfu-prescient**: When prescient.el is used with Corfu, prescient.el improves both in-buffer completions and pop-up completion menus by making candidate ordering more predictable and adaptive to recent usage, thus speeding up repeated selections. **Example:** If you frequently choose the completion `printf` when editing C code, prescient.el will gradually move `printf` toward the top of the list whenever similar candidates are offered, reducing the number of keystrokes needed to select it.

- **le-undo-fu**: Configures [undo-fu](https://codeberg.org/ideasman42/emacs-undo-fu), a lightweight wrapper around Emacs' built-in undo system, providing more convenient undo/redo functionality while preserving access to the full undo history. (If you use Evil mode, the `le-undo-fu` module will replace Evil's undo system with `undo-fu`.)

- **le-undo-fu-session**: Configures [undo-fu-session](https://codeberg.org/ideasman42/emacs-undo-fu-session), which complements undo-fu by enabling the saving and restoration of undo history across Emacs sessions, even after restarting. The default undo system in Emacs has two main issues that undo-fu fixes:
  1. **Redo requires two steps**: To redo an action after undoing, you need to press a key twice, which can be annoying and inefficient.
  2. **Accidental over-redo**: When redoing, it's easy to go too far back, past the point where you started the undo, which makes it hard to return to the exact state you wanted to restore.

- **le-outline-indent**: The `le-outline-indent` module configures the [outline-indent](https://github.com/jamescherti/outline-indent.el) package, which provides `outline-indent-minor-mode`, a minor mode that enables code folding according to indentation levels. In addition to code folding, *outline-indent* allows: Moving indented blocks up and down, indenting/unindenting to adjust indentation levels, inserting a new line with the same indentation level as the current line, move backward/forward to the indentation level of the current line, and other features. The `le-outline-indent` module can be enabled using `M-x outline-indent-minor-mode`.

- **le-persist-text-scale**: Configures the [persist-text-scale](https://github.com/jamescherti/persist-text-scale.el) package, which ensures that all adjustments made with `text-scale-increase` and `text-scale-decrease` are persisted and restored across sessions. As a result, the text size in each buffer remains consistent, even after restarting Emacs. The text scale can be adjusted by pressing **Ctrl** together with `+` to increase it (`text-scale-increase`) or `-` to decrease it (`text-scale-decrease`). The le-persist-text-scale module.

- **le-evil-matchit**: Configures [evil-matchit](https://github.com/redguardtoo/evil-matchit), which enables jumping between language-specific matching tags and control structures (such as HTML/XML tags, if/else/fi, def/end, and loop blocks). It provides out-of-the-box support for a wide array of syntaxes, ranging from Python indentation blocks and Bash shell scripting constructs to Git merge conflicts. **Note: Despite its name, the *evil-matchit* package is fully compatible with vanilla Emacs and does NOT require `evil-mode`.**

- **le-bufferfile**: configures [bufferfile](https://github.com/jamescherti/bufferfile.el), package that provides helper functions to delete, rename, or copy buffer files: `M-x bufferfile-rename`: Renames the file visited by the current buffer, ensures that the destination directory exists, and updates the buffer name for all associated buffers, including clones/indirect buffers. It also ensures that buffer-local features referencing the file, such as Eglot or dired buffers, are correctly updated to reflect the new file name, `M-x bufferfile-delete`: Delete the file associated with a buffer and kill all buffers visiting the file, including clones/indirect buffers, `M-x bufferfile-copy`: Ensures that the destination directory exists and copies the file visited by the current buffer to a new file.

- The **le-dtrt-indent** module configures the [dtrt-indent](https://github.com/jscheid/dtrt-indent) package, which provides functions to automatically detect the indentation offset, defined as the number of spaces or the tab width used for code indentation.

- **le-flymake**: Configures Flymake, a built-in on-the-fly syntax checking tool that analyzes source code buffers in the background and highlights errors or warnings as you type. It invokes external syntax checkers or compilers asynchronously and annotates the buffer with diagnostic messages, which can be navigated using dedicated commands. Unlike language servers, Flymake itself does not perform analysis but provides a flexible framework that integrates with various backends, making it lightweight, extensible, and adaptable across different programming languages. By default, the **le-flymake** module enables Flymake automatically in `prog-mode` and `text-mode`. The **le-flymake** defines the following keybindings for navigating Flymake diagnostics: `M-g n`: Move to the **next** error or warning in the current buffer, `M-g p`: Move to the **previous** error or warning in the current buffer. These keys are bound in `flymake-mode-map`, so they are active only when `flymake-mode` is enabled. The mnemonic follows Emacs' convention: `M-g` is the **goto** prefix, and `n`/`p` indicate **next** and **previous** respectively. (Additionally, the **le-flymake** module enhances Flymake for Emacs Lisp by ensuring that `elisp-flymake-byte-compile-load-path` includes all directories in the current `load-path`. This allows Flymake to locate and check all installed Emacs Lisp files during on-the-fly byte-compilation, improving accuracy of syntax checking in Emacs Lisp buffers.)

- **le-kirigami**: Configure the [kirigami](https://github.com/jamescherti/kirigami.el) package, which unifies text folding across diverse Emacs modes (outline, outline-indent, org, markdown, hideshow, treesit, etc.), enabling a single configuration for fold operations. It also improves folding logic in `outline`, `markdown-mode`, and `org-mode` (handling deep folds, content-based closing, and sibling visibility) while fixing upstream issues.

- **le-hideshow**: Enables `hs-minor-mode` (Hideshow). This ensures consistent code-folding capabilities across various programming, web, and scripting modes.

- **le-treesit-fold**: Configures [treesit-fold](https://github.com/emacs-tree-sitter/treesit-fold), which provides intelligent code folding by leveraging the structural understanding of the built-in tree-sitter parser (available in Emacs 29+). Unlike traditional folding methods that rely on regular expressions or indentation, treesit-fold uses the actual syntax tree of the code to accurately identify foldable regions such as functions, classes, comments, and documentation strings. This allows for faster and more precise folding behavior that respects the grammar of the programming language, ensuring that fold boundaries are always syntactically correct even in complex or nested code structures.

- **le-group-code-folding**: A convenience group that configures code folding across several modes (such as Python, YAML, and Haskell). It enables `outline-indent` based folding and works alongside the `hideshow`, `treesit-fold`, and `kirigami` modules, providing consistent folding behavior across languages. When Tree-sitter folding is unavailable, it falls back to `outline-indent`-based folding.

- **le-vim-tab-bar**: Enhances Emacs' built-in tab bar with a minimalist, Vim-inspired design that automatically adapts to the current Emacs theme.

- **le-wgrep**: The [wgrep](https://github.com/mhayashi1120/Emacs-wgrep) (Writable Grep) package enables you to convert a grep, consult-ripgrep, or Embark Export buffers into an editable interface. It allows in-place modification of matched lines within the results buffer, which can then be propagated back to the corresponding files upon confirmation. This facilitates precise, bulk edits across multiple files efficiently, eliminating the need to open each file individually, and effectively transforms the grep results buffer into a controlled, multi-file editing environment.

- **le-org-appear**: Org-appear temporarily reveals normally hidden elements (such as emphasis markers, links, or entities) when the cursor enters them, and hides them again when the cursor leaves.

- **le-group-evil**: Enables Vim Keybindings ([evil-mode](https://github.com/emacs-evil/evil)). The `le-group-evil` group of modules includes: le-evil, le-evil-collection, and le-goto-chg.

- **le-evil** and **le-evil-collection**: Vim keybindings (evil and evil-collection). This module also extends Evil with several improvements: it resolves an Eldoc issue where help text would persist after deleting with Evil, synchronizes `evil-shift-width` with `tab-width`, provides refined Evil defaults, enables opening a Dired buffer for the current file's directory with the file preselected by pressing the `-` key, and includes additional enhancements.

- **le-evil-commentary**: Configures [evil-commentary](https://github.com/linktohack/evil-commentary/), which allows commenting or uncommenting text in Normal or Visual mode by pressing `gc`.

- **le-evil-surround**: Configures [evil-surround](https://github.com/emacs-evil/evil-surround/), which enables text surrounding in visual state using `S<textobject>` or `gS<textobject>`. For example, selecting text and pressing `S"` will wrap it in double quotes.

- **le-goto-chg**: Configures [goto-chg](https://github.com/emacs-evil/goto-chg), which allows navigating to the most recent edit in the buffer using `goto-last-change` or `goto-last-change-reverse`. Commonly used in `evil-mode` for the motions `g;` and `g,`, as well as for the last-change register `.`.

- The **le-stripspace** module configures the [stripspace](https://github.com/jamescherti/stripspace.el) Emacs package, which automatically removes trailing whitespace and blank lines at the end of the buffer when saving. Here is an example you could place in `~/.emacs.d/lisp/local/config.el` to configure Stripspace for `prog-mode`, `text-mode` and `conf-mode`:
  ```emacs-lisp
  (setq lightemacs-stripspace-target-hooks '(prog-mode-hook
                                             text-mode-hook
                                             conf-mode-hook))
  ```

- **le-treesit-auto**: Automatically installs and enables Tree-sitter major modes in Emacs 29 and later. If the Tree-sitter parser is unavailable or incompatible, it falls back to the original major mode. Tree-sitter is an incremental parsing system introduced in Emacs 29 that delivers precise, high-performance syntax highlighting. It supports a wide range of programming languages, including Bash, C, C++, C#, CMake, CSS, Dockerfile, Go, Java, JavaScript, JSON, Python, Rust, TOML, TypeScript, YAML, Elisp, Lua, and many others.

- The **le-apheleia** module configures, [Apheleia](https://github.com/radian-software/apheleia), a package that runs code formatters asynchronously without disrupting the cursor position. Code formatters like Shfmt, Black and Prettier ensure consistency and improve collaboration by automating formatting, but running them on save can introduce latency (e.g., Black takes around 200ms on an empty file) and unpredictably move the cursor when modifying nearby text. Apheleia solves both problems across all languages, replacing language-specific packages like Blacken and prettier-js. It does this by invoking formatters in an `after-save-hook`, ensuring changes are applied only if the buffer remains unmodified. To maintain cursor stability, Apheleia generates an RCS patch, applies it selectively, and employs a dynamic programming algorithm to reposition the cursor if necessary. If the formatting alters the vertical position of the cursor in the window, Apheleia adjusts the scroll position to preserve visual continuity across all displayed instances of the buffer. This allows enjoying automated code formatting without sacrificing editor responsiveness or usability. The **mod-apheleia** loads *apheleia* in a deferred manner and remains inactive until explicitly enabled, which helps minimize startup time and resource usage. Here is an example you could place in `~/.emacs.d/lisp/local/config.el` to configure Apheleia for Bash/sh, Python, and Emacs Lisp:
  ```emacs-lisp
  ;; By default, `lightemacs-apheleia-mode-target-hooks' is set to `prog-mode-hook'.
  (setq lightemacs-apheleia-local-target-hooks '(;; Python
                                                 python-mode-hook
                                                 python-ts-mode-hook
                                                 ;; Bash/sh
                                                 sh-mode-hook
                                                 bash-ts-mode-hook
                                                 ;; Elisp
                                                 emacs-lisp-mode-hook))
  ```

- **le-yasnippet**: Configures [yasnippet](https://github.com/joaotavora/yasnippet), a package that provides a template system that enhances text editing by enabling users to define and use snippets, which are predefined templates of code or text. The user triggers snippet expansion by pressing the Tab key after typing an abbreviation, such as `if`. Upon pressing Tab, YASnippet replaces the abbreviation with the corresponding full template, allowing the user to fill in placeholders or fields within the expanded snippet.

- **le-yasnippet-snippets**: Configures the [yasnippet-snippets](https://github.com/AndreaCrotti/yasnippet-snippets) package, which provides a comprehensive collection of bundled templates for numerous programming and markup languages, including C, C++, C#, Perl, Python, Ruby, SQL, LaTeX, HTML, CSS...

- **le-vterm**: Configures [vterm](https://github.com/akermu/emacs-libvterm), an Emacs terminal emulator that provides a fully interactive shell experience within Emacs, supporting features such as color, cursor movement, and advanced terminal capabilities. Unlike simpler Emacs terminal modes, `vterm` leverages the underlying libvterm C library for high-performance, accurate terminal emulation, allowing users to run shell programs, text-based applications, and REPLs. **You can launch `vterm` using:** `M-x vterm`.

- **le-highlight-defined**: Configures [highlight-defined](https://github.com/Fanael/highlight-defined), a minor mode that highlights defined Emacs Lisp symbols. To enable the module, add the following to `~/.emacs.d/lisp/local/config.el`:

- **le-page-break-lines**: Configures [page-break-lines-mode](https://github.com/purcell/page-break-lines), a minor mode that visually replaces ASCII form-feed characters (typically `^L`) with horizontal lines to make page breaks easier to see, without altering the underlying text. To enable the module, add the following to `~/.emacs.d/lisp/local/config.el`:

- **le-aggressive-indent**: Configures [aggressive-indent](https://github.com/Malabarba/aggressive-indent-mode), a minor mode that ensures Elisp code remains consistently indented. It automatically reindents after every modification, providing greater reliability than `electric-indent-mode`. (The **le-aggressive-indent** module enables `aggressive-indent-mode` whenever `emacs-lisp-mode-hook` or `scheme-mode-hook` are triggered.)

  Here is an example you could place in `~/.emacs.d/lisp/local/config.el` to configure aggressive-indent for Emacs Lisp:
  ```emacs-lisp
  ;; By default, `lightemacs-aggressive-indent-mode-target-hooks' is set to `prog-mode-hook'.
  (setq lightemacs-aggressive-indent-local-target-hooks '(emacs-lisp-mode-hook))
  ```

- **le-elisp-autofmt**: Configures [elisp-autofmt](https://codeberg.org/ideasman42/emacs-elisp-autofmt), which provides an automatic code formatter for Emacs Lisp. It includes the `elisp-autofmt-mode` minor mode, along with `elisp-autofmt-buffer` and `elisp-autofmt-region` commands to format the entire buffer or selection.

- **le-easy-escape**: Configures [easy-escape](https://github.com/cpitclaudel/easy-escape) improves the readability of Emacs Lisp regular expressions through syntax highlighting and character composition. Specifically, it hides double backslashes before regexp special characters `()|`, renders other doubled backslashes as single ones, and highlights them with a distinct face. These transformations affect only the visual presentation; the underlying buffer text remains unchanged. (The **le-easy-escape** module enables `easy-escape-minor-mode` whenever `emacs-lisp-mode-hook` is triggered.)

- **le-elisp-refs**: Configures [elisp-refs](https://github.com/Wilfred/elisp-refs), an advanced code search for Emacs Lisp. It identifies references to functions, macros, variables, specials, and symbols by parsing the code instead of relying on plain text search. This guarantees precise results, eliminating false matches from comments or from identifiers that merely share the same name. The following commands are available: `elisp-refs-function`, `elisp-refs-macro`, `elisp-refs-variable`, `elisp-refs-special`, and `elisp-refs-symbol`.

- **le-group-emacs-lisp**: A convenience group that bundles Emacs Lisp editing improvements: it enables `le-highlight-defined` (highlighting defined Elisp symbols), `le-aggressive-indent` (keeping indentation consistent), and `le-easy-escape` (improving the readability of regular expressions by rendering and highlighting escaped characters).

- The **le-indent-bars** configures the [indent-bars](https://github.com/jdtsmith/indent-bars) packages, which enhances code readability by providing visual indentation guides, optimized for speed and customization. (Useful for Yaml or Python files.) It supports both space and tab-based indentation and offers optional tree-sitter integration, which includes features like scope focus. The appearance of the guide bars is highly customizable, allowing you to adjust their color, blending, width, position, and even apply a zigzag pattern. It can be enabled interactively with `M-x indent-bars-mode` or set to load automatically. For instance, add the following to your `~/.emacs.d/lisp/local/config.el` to enable it for Python and YAML files. (By default, Lightemacs sets `indent-bars-prefer-character` to `t` because it is more reliable and compatible with a wider range of configurations. If [stipples](https://github.com/jdtsmith/indent-bars?tab=readme-ov-file#stipples) render correctly on your system, you can set `indent-bars-prefer-character` to `nil`.)
  ```emacs-lisp
  ;; Enable indent-bars-mode automatically for Python files and Yaml files
  (add-hook 'yaml-ts-mode-hook #'indent-bars-mode)
  (add-hook 'yaml-mode-hook #'indent-bars-mode)
  (add-hook 'python-mode-hook #'indent-bars-mode)
  (add-hook 'python-ts-mode-hook #'indent-bars-mode)
  ```

- The **le-expand-region** module configures the [expand-region](https://github.com/magnars/expand-region.el) package, which allows you to progressively enlarge your text selection. Pressing `C-=` (`Control` + `=`) initially selects a small unit, such as a word. Subsequent presses expand the selection to increasingly larger syntactic units-first the containing sentence, then the paragraph, and potentially the entire function. Continue pressing `C-=` until the selection encompasses exactly the text you want.
Here are a few other modules disabled by default:

- **le-winner**: Track changes in the window configuration, allowing undoing actions such as closing windows using `winner-undo`.

- **le-buffer-guardian**: Enables [buffer-guardian](https://github.com/jamescherti/buffer-guardian.el), a global mode that automatically saves buffers without requiring manual intervention. By default, `buffer-guardian-mode` saves file-visiting buffers when: Switching to another buffer, Switching to another window or frame, The window configuration changes (e.g., window splits), The minibuffer is opened, Emacs loses focus.

- **le-server**: Enables the built-in Emacs server, which allows external programs such as `emacsclient` to connect to a single running instance of Emacs. This makes it possible to open files in an existing session rather than starting a new Emacs process each time. Once the server is running, the `emacsclient` command can be used in the terminal to open files in the active Emacs session. For example, running `emacsclient -n filename.txt` opens the file in the existing Emacs frame without blocking the terminal process.

- **le-buffer-terminator**: Configures the [buffer-terminator](https://github.com/jamescherti/buffer-terminator.el) package, which automatically kills inactive buffers to maintain a clean workspace and optimize performance. The `buffer-terminator-mode` kills buffers inactive for `buffer-terminator-inactivity-timeout` (default: 30 mins) every `buffer-terminator-interval` (default: 10 minutes). It safely preserves special buffers, unsaved modified files, visible buffers, buffers with running processes.

- **le-rainbow-delimiters**: Configures [rainbow-delimiters](https://github.com/Fanael/rainbow-delimiters) is a minor mode that highlights parentheses, brackets, and braces according to their nesting depth, with each level displayed in a distinct color. This makes it easier to identify matching delimiters, navigate code structure, and understand which statements are at a given depth. Here is an example you could place in `~/.emacs.d/lisp/local/config.el` to configure rainbow-delimiters for Emacs Lisp:
  ```emacs-lisp
  ;; By default, `lightemacs-rainbow-delimiters-target-hooks' is set to '(emacs-lisp-mode-hook)
  (setq lightemacs-rainbow-delimiters-target-hooks '(emacs-lisp-mode-hook))
  ```

- **le-dumb-jump**: Configures [dumb-jump](https://github.com/jacktasia/dumb-jump), a go to definition functionality for 50+ programming languages without requiring a language server. It works by using simple heuristics and regular expression searches to locate the definitions of functions, variables, and symbols across project files. Unlike more sophisticated language-aware tools, `dumb-jump` does not parse code semantically, which makes it lightweight and fast, but sometimes less precise (For greater precision, install a language server and enable Eglot; it will replace dumb-jump in the buffers where it is active.). It integrates with popular navigation packages like `xref`, allowing implementations with minimal configuration. users to jump to definitions or references.

- **le-avy**: Configures [Avy](https://github.com/abo-abo/avy), an Emacs package that provides a fast and efficient method for navigating to visible text in a buffer by jumping directly to characters, words, or lines. It allows the user to type a sequence of characters or select from highlighted targets to move the cursor instantly, reducing the need for repetitive cursor motions or scrolling. `C-:` is set to `avy-goto-char`, allowing the cursor to jump directly to any single character visible in the buffer. `C-'` is bound to `avy-goto-char-2`, enabling jumps to a specific sequence of two characters for more precise targeting. `M-g j` is assigned to `avy-goto-char-timer`, which interactively highlights characters and lets the user type keys over time to select a target, useful for dynamic or ongoing navigation. Finally, `M-g w` is bound to `avy-goto-word-1`, allowing rapid jumps to the first character of any visible word. Together, these bindings provide a flexible, keyboard-driven system for efficiently moving around text.

- **le-gcmh**: [Gcmh](https://gitlab.com/koral/gcmh) (Garbage Collector Magic Hack) optimizes Emacs' garbage collection behavior by adjusting the garbage collection threshold dynamically. During active use, it raises the threshold to reduce the frequency of garbage collections and minimize interruptions. When Emacs becomes idle, it lowers the threshold and triggers a collection, reclaiming memory at a convenient time. This improves perceived responsiveness while keeping memory usage under control.

- **le-package-lint**: Configures [package-lint](https://github.com/purcell/package-lint), a static analysis tool that validates Emacs Lisp package metadata and structural conventions (headers, dependencies, naming, keybindings). It catches issues that could prevent installation or cause incompatibilities, and is particularly useful for package maintainers. (For real-time linting integrated with Flymake, see **le-package-lint-flymake**.)

- **le-package-lint-flymake**: Configures [package-lint-flymake](https://github.com/purcell/package-lint) to integrate with Flymake, providing real-time evaluation of Emacs Lisp package metadata and formatting. It assists in identifying packaging errors, verifying required headers, and ensuring adherence to standard archive guidelines directly within the buffer. The **le-package-lint-flymake** module activates automatically for `emacs-lisp-mode`.

- **le-flymake-ansible-lint**: Configures [flymake-ansible-lint](https://github.com/jamescherti/flymake-ansible-lint.el), a package that provides a Flymake backend for ansible-lint, enabling real-time syntax and style checking for Ansible playbooks and roles within Emacs.

- **le-magit**: Configures [Magit](https://github.com/magit/magit/) provides a comprehensive interface to the Git version control system. **Usage:** Press `C-x g`.

- **le-exec-path-from-shell**: Configures [exec-path-from-shell](https://github.com/purcell/exec-path-from-shell) to import environment variables, such as `PATH`, from a login shell into Emacs. This allows the editor to locate shell-configured executables when launched from a desktop environment.

- **le-csv-mode**: Configures [csv-mode](https://elpa.gnu.org/packages/csv-mode.html), which provides a major mode that enhances the experience of editing Comma-Separated Value. Its most impactful feature is the ability to align fields into visually distinct, vertically synchronized columns, which instantly renders dense, delimited text into a readable table format. Beyond mere visualization, the package provides tools for structural editing, allowing users to sort rows based on specific fields, transpose columns, and perform rectangular operations such as killing or yanking specific vertical slices of data.

- **le-git-modes**: Configures [git-modes](https://github.com/magit/git-modes), an Emacs major modes for managing Git configuration files, such as `.gitattributes`, `.gitconfig`, and `.gitignore`.

- **le-diff-hl**: Configures the *diff-hl* package, which highlights uncommitted changes in the window margin, enabling navigation between them. Also known as source control gutter indicators, it displays added, modified, and deleted lines in real time. In Git-controlled buffers, changes can be staged and unstaged directly, providing a clear view of version-control changes without running `git diff`. By default, the module does not start `diff-hl-mode` automatically. To enable it in specific modes:
  ```emacs-lisp
  (add-hook 'prog-mode-hook #'diff-hl-mode)
  ```

- **le-display-line-numbers**: Enables the built-in `display-line-numbers-mode` line numbers in the buffer's display, showing the current line number next to each line. It updates dynamically as lines are added, removed, or scroll lines, but they don't change the actual text.

- **le-ace-window**: Configures [ace-window](https://github.com/abo-abo/ace-window) provides a fast and efficient method for switching between windows in a frame. Instead of cycling through windows sequentially or using more cumbersome key sequences, Ace Window displays a single-letter label on each visible window, allowing the user to jump directly to a target window by pressing the corresponding key. The `other-window` keybinding is remapped to `ace-window`, which provides a faster and more visual method for switching between windows (default `C-x o`).

- **le-helpful**: Configures [helpful](https://github.com/Wilfred/helpful), an enhanced alternative to the built-in help system that provides richer, context-aware information about symbols, functions, variables, and macros. In contrast to the default describe-* commands, Helpful presents a unified, navigable buffer that integrates documentation strings, source code, keybindings, references, and even interactive examples, thereby offering a more comprehensive and efficient environment for exploring Emacs internals.

- **le-compile-angel**: Configures [compile-angel](https://github.com/jamescherti/compile-angel.el/), a package that speeds up Emacs by ensuring that all Elisp libraries are both byte-compiled and native-compiled.

- **le-quick-fasd**: Configures [quick-fasd](https://github.com/jamescherti/quick-fasd.el), a package that integrates the `fasd` command-line utility into Emacs, which tracks frequently and recently accessed files and directories, ranking them by frecency (frequency and recency). Instead of navigating through directory hierarchies or typing full paths, `quick-fasd` can quickly find previously accessed files and directories. The main advantage of `quick-fasd` is that it allows Emacs and the terminal to share the same Fasd navigation history. For example, a directory frequently visited from the terminal can be quickly accessed from Emacs, and files opened in Emacs become available for navigation from the terminal.

- **le-eat**: Eat (Emulate A Terminal) is a terminal emulator implemented entirely in Emacs Lisp. It supports full-screen terminal applications such as Emacs itself and offers high performance, operating over three times faster than Term. Eat provides advanced features like Sixel graphics, complete mouse support, shell integration, and reduced screen flicker for smoother performance.

- **le-edit-indirect**: Enables [edit-indirect](https://github.com/Fanael/edit-indirect), which lets you edit individual fenced code blocks within a Markdown buffer in separate, isolated buffers. When editing a code block, it opens it in a buffer with the appropriate major mode (for example, `python-mode` for Python), giving full syntax highlighting, indentation, and language-specific features without disturbing the surrounding Markdown.

- **le-markdown-mode**: Provides [markdown-mode](https://github.com/jrblevin/markdown-mode), a major mode for editing Markdown with syntax highlighting, editing commands, and preview support. It supports core Markdown and GitHub Flavored Markdown (GFM) extensions, natively fontifies code blocks, and is enabled for `*.md`, `*.markdown`, `*.mdx`, and `README.md` files.

- **le-markdown-toc**: Provides [markdown-toc](https://github.com/ardumont/markdown-toc) for generating and updating a table of contents in Markdown files.

- **le-markdown-ts-mode**: Enables the built-in `markdown-ts-mode` (Tree-sitter) for editing Markdown documents with accurate syntax highlighting, improved parsing, and navigation. Available on Emacs 32 and later.

- **le-maybe-markdown-ts**: Automatically uses `markdown-ts-mode` (Tree-sitter) when available on Emacs 32 or later, and otherwise falls back to the third-party `markdown-mode`. This is the Markdown equivalent of **le-maybe-yaml-ts**, giving consistent Markdown behavior regardless of whether Tree-sitter is present.

- **le-yaml-mode**: Provides [yaml-mode](https://github.com/yoshiki/yaml-mode), a major mode for editing YAML files with syntax highlighting and indentation rules, enabled for `*.yaml` and `*.yml` files. For more advanced syntax support, use `yaml-ts-mode` via **le-yaml-ts-mode** or **le-maybe-yaml-ts**.

- **le-yaml-ts-mode**: Enables Tree-sitter's `yaml-ts-mode` for YAML editing, providing more advanced syntax support than `yaml-mode`, and fixes `comment-start-skip` so that `comment-or-uncomment-region` works correctly with indented YAML sections.

- **le-maybe-yaml-ts**: Configures `yaml-ts-mode` if available; otherwise, it configures [yaml-mode](https://github.com/yoshiki/yaml-mode). The variable `lightemacs-yaml-prefer-treesitter` defaults to `t`, indicating a preference for Tree-sitter. Setting this variable to `nil` forces `yaml-mode` to load even if Tree-sitter is available. This module also ensures that indentation adheres to the YAML standard by using two spaces and no tabs.

- **le-paredit**: Configures [Paredit](https://paredit.org/), a package that assists in editing Lisp code by enforcing the structural integrity of s-expressions. Instead of treating parentheses as ordinary characters, Paredit ensures that every edit operation, such as inserting, deleting, or moving expressions, preserves balanced parentheses and valid Lisp syntax. It provides structured editing commands for navigating, wrapping, splicing, or reformatting code, making it significantly easier to manipulate nested expressions without introducing syntactic errors. (The **le-paredit** module activates `paredit-mode` when any of the following hooks is triggered: `emacs-lisp-mode-hook`, `lisp-interaction-mode-hook`, `ielm-mode-hook`, `lisp-mode-hook`, `eval-expression-minibuffer-setup-hook`, `cider-repl-mode-hook`, `clojure-mode-hook`, `geiser-repl-mode-hook`, `racket-mode-hook`, `racket-repl-mode-hook`, `scheme-mode-hook`, or `slime-repl-mode-hook`.)

- **le-enhanced-evil-paredit**: (Only for Evil and Paredit users) This module configures the [enhanced-evil-paredit](https://github.com/jamescherti/enhanced-evil-paredit.el) package, which prevents parenthesis imbalance when using *evil-mode* with *paredit*. It intercepts *evil-mode* commands such as delete, change, and paste, blocking any operation that would break the parenthetical structure. This ensures Lisp code remains syntactically correct while retaining the editing capabilities of *evil-mode*. This module automatically enables `enhanced-evil-paredit-mode` whenever `paredit-mode` is activated.

- **le-evil-snipe**: Provides two-character motions for rapid navigation within text, similar to Evil's built-in `f`/`F`/`t`/`T` commands, but with incremental highlighting of potential targets as you type. By default, `s` (forward) and `S` (backward) are bound to `evil-snipe-s` and `evil-snipe-S`, respectively. **Usage:** Pressing `s` in normal mode prompts you to type two characters, then jumps the cursor to the nearest matching occurrence while highlighting all matches incrementally.

- **le-inhibit-mouse**: Enables the [inhibit-mouse](https://github.com/jamescherti/inhibit-mouse.el) package that disables of mouse input.

- **le-diminish**: Diminish reduces clutter in the mode line by hiding or shortening the names of minor modes you rarely need to see. This makes the interface cleaner and allows you to focus only on the information that is actually useful.

- **le-xclip**: This module integrates the [xclip](https://elpa.gnu.org/packages/xclip.html) package, enabling copy and paste between Emacs running in a terminal and the system GUI clipboard. (IMPORTANT: The le-xclip package only activates the xclip package when Emacs is executed in a terminal.) The xclip package relies on external command-line tools depending on the platform: `xclip` or `xsel` for X11, `pbpaste`/`pbcopy` for macOS, `getclip`/`putclip` for Cygwin, `wl-clipboard` for Wayland, and `termux-clipboard-get`/`termux-clipboard-set` for Termux.

- **le-pathaction**: Configures [pathaction.el](https://github.com/jamescherti/pathaction.el), a package that integrates the [pathaction CLI](https://github.com/jamescherti/pathaction), allowing execution of `.pathaction.yaml` rules directly from Emacs. Pathaction acts as a universal Makefile for all files in the filesystem, mapping files or directories to commands defined in YAML with optional Jinja2 templating and tags for multiple actions per file type. The tool targets developers working across many projects and ecosystems and provides a single consistent command to run the appropriate action for any file.

- **le-quick-sdcv**: Configures the [quick-sdcv](https://github.com/jamescherti/quick-sdcv.el) package, which enables Emacs to function as an offline dictionary, allowing searching for words and translations directly within the editor using local dictionary files. It is a lightweight interface for the `sdcv` command-line tool.

- **le-evil-visualstar**: Enables [evil-visualstar](https://github.com/bling/evil-visualstar), which allows searching for the current visual selection using `*` or `#`. **Usage:** Create a visual selection with `v` or `V`, then press `*` to search forward or `#` to search backward. When `evil-visualstar/persistent` is non-nil, visual state remains active, enabling repeated searches without reselecting the text.

- **le-so-long**: Configures the built-in *so-long* package, which helps Emacs reduce performance degradation and unresponsiveness when opening files with exceptionally long lines, such as minified source code or large datasets. It detects such files and disables various minor modes and font-locking features that are known to cause performance issues in these situations.

## The hierarchy of Lightemacs files

If you install Lightemacs in `~/.emacs.d/`, the directory structure is as follows:

### Files that must not be modified:

- `~/.emacs.d/var/`: Contains all files generated dynamically by Emacs and its plugins. Lightemacs redirects such files here to prevent cluttering `~/.emacs.d/`.
- `~/.emacs.d/lisp/lightemacs/`: Contains the modules and libraries used by Lightemacs (do not modify these files).
- `~/.emacs.d/early-init.el` and `~/.emacs.d/init.el`: Initialization files (do not modify these files).

### Files and directories you may edit:

- `~/.emacs.d/lisp/local/config.el`: The main configuration file, where you may adjust settings or install packages.
- `~/.emacs.d/lisp/local/modules/`: A directory for your personal modules.

*(Files and directories intended for user modification, such as `~/.emacs.d/lisp/local/config.el` or any files within `~/.emacs.d/lisp/local/`, are not tracked by Git.)*

## Customizations

### Inhibiting module defaults, keybindings, and target hooks

Modules install their configuration through Lightemacs macros, which automatically define customization variables. A module may expose:

- `lightemacs-<name>-inhibit-defaults`: When non-nil, skip the default settings installed by the module (use this to configure the package yourself).
- `lightemacs-<name>-inhibit-keybindings`: When non-nil, skip the keybindings installed by the module (use this to define your own bindings).
- `lightemacs-<name>-target-hooks`: The list of hooks where the module enables its minor mode. Setting this variable replaces the default list of hooks.

The `<name>` component is the name used in the module source (usually the package name, such as `consult`). To find the variables provided by a module, look at its file in the [lisp/lightemacs/modules/](https://github.com/jamescherti/lightemacs/blob/main/lisp/lightemacs/modules/) directory, or inspect the candidate variable name with `C-h v` after the module is loaded.

Set these variables in `~/.emacs.d/lisp/local/config.el`, which is loaded before any module, so the values you set there take precedence. For example:

```elisp
;; Skip the default settings installed for consult, then configure it manually
(setq lightemacs-consult-inhibit-defaults t)
(setq consult-async-min-input 5)
```

### Package manager selection

Lightemacs allows choosing the package manager through the `lightemacs-package-manager` variable. This variable determines the underlying system used for installation, dependency resolution, and configuration of packages.

By default, `lightemacs-package-manager` is set to `'builtin-package`, which uses the built-in `package.el` together with `use-package`.

#### Supported package managers

- **`'builtin-package`** (default): Uses Emacs' native `package.el` and the `use-package` macro. This backend is suitable for users who prefer relying on the standard Emacs ecosystem, without additional package management layers. To update all packages, run `M-x package-upgrade-all`

- **`'straight`**: Uses `straight.el`, providing fully reproducible builds, precise control over package recipes, and integration with `use-package` via the `:straight` keyword. This is ideal for users who need deterministic environments or advanced package customization. To update all packages, run `M-x straight-pull-all`; to rebuild all packages, run `M-x straight-rebuild-all`.

- **`'elpaca`**: Leverages `elpaca` for asynchronous, dependency-aware package management. Elpaca simplifies recipe handling and integrates with `use-package` through the `:elpaca` keyword.

#### Configuration example for the package manager

Add the following to `~/.emacs.d/lisp/local/config.el`:

```elisp
(setq lightemacs-package-manager 'builtin-package)
```

This guarantees that the built-in `package.el` will manage package installation, loading, and configuration according to the semantics of the selected package manager.

### How to enable the menu-bar, the tool-bar, dialogs, the contextual menu, and tooltips?

The Lightemacs project is based on the [minimal-emacs.d](https://github.com/jamescherti/minimal-emacs.d) initialization files, which means it can be configured in exactly the same way as minimal-emacs.d.

**Note:** Enabling the tool-bar or menu-bar may slightly increase your startup time.

To customize your Emacs setup to include various user interface elements, you can use the following settings in your ``~/.emacs.d/pre-early-init.el``:

``` emacs-lisp
(setq minimal-emacs-ui-features '(context-menu tool-bar menu-bar dialogs tooltips))
```

These settings control the visibility of dialogs, context menus, toolbars, menu bars, and tooltips.

## Useful variables, functions, and macros

### Useful variables

#### Ellipsis

Change the default Ellipsis using the `lightemacs-ellipsis` variable, which defaults to `" ▼"`. This string used to indicate folded sections in `org-mode`, `outline-mode`, `outline-minor-mode`... This ellipsis appears at the end of a heading or section that has been collapsed. Modify the variable in your `~/.emacs.d/lisp/local/config.el` as follows:

```emacs-lisp
(setq lightemacs-ellipsis " ▼")
```

#### Cycling

The `lightemacs-cycle` variable controls whether cycling through completion candidates is enabled.

- If non-nil (default), navigating past the last candidate wraps around to the first, and vice versa. This applies to Vertico minibuffer completions, Corfu code completions, and Evil search candidates.
- If nil, selection stops at the first or last candidate without wrapping.

To disable cycling (default: enabled), add the following to your `~/.emacs.d/lisp/local/config.el`:

```emacs-lisp
;; Disable cycling
;;
;; Navigating past the last candidate stops at the first or last candidate
;; without wrapping. This applies to Vertico minibuffer completions, Corfu code
;; completions, and Evil search candidates.
(setq lightemacs-cycle nil)
```

To enable cycling (default: enabled), add the following to your `~/.emacs.d/lisp/local/config.el`:

```emacs-lisp
;; Enable cycling
;;
;; Navigating past the last candidate wraps around to the first, and vice versa.
;; This applies to Vertico minibuffer completions, Corfu code completions, and
;; Evil search candidates.
(setq lightemacs-cycle t)
```

#### Other variables

- `lightemacs-verbose`: Enable displaying verbose messages in the `*Messages*` buffer.

- `lightemacs-fringe-width`: Configure fringe width automatically (`auto`), use a fixed width in pixels (integer), or disable automatic configuration (`nil`).

- `lightemacs-package-manager`: Specifies which package manager to use in Lightemacs. Choices are: `'builtin-package`, `'straight`, or `'elpaca`. This variable controls how `lightemacs-module` handles installation and configuration of packages.

### Useful functions and macros

- `lightemacs-load-module` (interactive): List the modules that are available (not loaded yet) in the Lightemacs module directories, choose one interactively, and load it. When run after init, the module's modes are enabled immediately (see [Loading modules before and after init](#loading-modules-before-and-after-init)).
- `lightemacs-save-window-scroll` (macro): Execute BODY while preserving the `window-hscroll` and `window-vscroll`.
- `lightemacs-save-window-start` (macro): Execute BODY while preserving and restoring `window-start` relative to the lines above the cursor. This macro saves the first visible line in the selected window. After BODY executes, the window is restored so that the same lines remain visible above the cursor, maintaining the relative vertical position of the cursor within the window. To also restore the mark, this macro can be combined with `save-mark-and-excursion`. For preservation of horizontal scroll only (hscroll), consider using the `lightemacs-save-window-hscroll` macro.

## Author and license

The *Lightemacs* project has been written by James Cherti and is distributed under terms of the GNU General Public License version 3, or, at your choice, any later version.

Copyright (C) 2025-2026 James Cherti

This program is free software: you can redistribute it and/or modify it under the terms of the GNU General Public License as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.

You should have received a copy of the GNU General Public License along with this program (in the .LICENSE file).

## Links

- [Lightemacs @GitHub](https://github.com/jamescherti/lightemacs)

Other Emacs projects by the same author:
- [minimal-emacs.d](https://github.com/jamescherti/minimal-emacs.d): The Lightemacs project is based on the minimal-emacs.d, an optimized Emacs base (init.el and early-init.el) that gives you full control over your configuration. It provides better defaults, an optimized startup, and a clean foundation for building your own vanilla Emacs setup. Building the minimal-emacs.d init.el and early-init.el was the result of extensive research and testing to fine-tune the best parameters and optimizations for an Emacs configuration.
- [compile-angel.el](https://github.com/jamescherti/compile-angel.el): **Speed up Emacs!** This package guarantees that all .el files are both byte-compiled and native-compiled, which significantly speeds up Emacs.
- [outline-indent.el](https://github.com/jamescherti/outline-indent.el): An Emacs package that provides a minor mode that enables code folding and outlining based on indentation levels for various indentation-based text files, such as YAML, Python, and other indented text files.
- [easysession.el](https://github.com/jamescherti/easysession.el): Easysession is lightweight Emacs session manager that can persist and restore file editing buffers, indirect buffers/clones, Dired buffers, the tab-bar, and the Emacs frames (with or without the Emacs frames size, width, and height).
- [vim-tab-bar.el](https://github.com/jamescherti/vim-tab-bar.el): Make the Emacs tab-bar Look Like Vim's Tab Bar.
- [elispcomp](https://github.com/jamescherti/elispcomp): A command line tool that allows compiling Elisp code directly from the terminal or from a shell script. It facilitates the generation of optimized .elc (byte-compiled) and .eln (native-compiled) files.
- [tomorrow-night-deepblue-theme.el](https://github.com/jamescherti/tomorrow-night-deepblue-theme.el): The Tomorrow Night Deepblue Emacs theme is a beautiful deep blue variant of the Tomorrow Night theme, which is renowned for its elegant color palette that is pleasing to the eyes. It features a deep blue background color that creates a calming atmosphere. The theme is also a great choice for those who miss the blue themes that were trendy a few years ago.
- [Ultyas](https://github.com/jamescherti/ultyas/): A command-line tool designed to simplify the process of converting code snippets from UltiSnips to YASnippet format.
- [dir-config.el](https://github.com/jamescherti/dir-config.el): Automatically find and evaluate .dir-config.el Elisp files to configure directory-specific settings.
- [flymake-bashate.el](https://github.com/jamescherti/flymake-bashate.el): A package that provides a Flymake backend for the bashate Bash script style checker.
- [flymake-ansible-lint.el](https://github.com/jamescherti/flymake-ansible-lint.el): An Emacs package that offers a Flymake backend for ansible-lint.
- [inhibit-mouse.el](https://github.com/jamescherti/inhibit-mouse.el): A package that disables mouse input in Emacs, offering a simpler and faster alternative to the disable-mouse package.
- [quick-sdcv.el](https://github.com/jamescherti/quick-sdcv.el): This package enables Emacs to function as an offline dictionary by using the sdcv command-line tool directly within Emacs.
- [enhanced-evil-paredit.el](https://github.com/jamescherti/enhanced-evil-paredit.el): An Emacs package that prevents parenthesis imbalance when using *evil-mode* with *paredit*. It intercepts *evil-mode* commands such as delete, change, and paste, blocking their execution if they would break the parenthetical structure.
- [stripspace.el](https://github.com/jamescherti/stripspace.el): Ensure Emacs Automatically removes trailing whitespace before saving a buffer, with an option to preserve the cursor column.
- [persist-text-scale.el](https://github.com/jamescherti/persist-text-scale.el): Ensure that all adjustments made with text-scale-increase and text-scale-decrease are persisted and restored across sessions.
- [pathaction.el](https://github.com/jamescherti/pathaction.el): Execute the pathaction command-line tool from Emacs. The pathaction command-line tool enables the execution of specific commands on targeted files or directories. Its key advantage lies in its flexibility, allowing users to handle various types of files simply by passing the file or directory as an argument to the pathaction tool. The tool uses a .pathaction.yaml rule-set file to determine which command to execute. Additionally, Jinja2 templating can be employed in the rule-set file to further customize the commands.
- [kirigami.el](https://github.com/jamescherti/kirigami.el): The *kirigami* Emacs package offers a unified interface for opening and closing folds across a diverse set of major and minor modes in Emacs, including `outline-mode`, `outline-minor-mode`, `outline-indent-minor-mode`, `org-mode`, `markdown-mode`, `vdiff-mode`, `vdiff-3way-mode`, `hs-minor-mode`, `hide-ifdef-mode`, `origami-mode`, `yafolding-mode`, `folding-mode`, and `treesit-fold-mode`. With Kirigami, folding key bindings only need to be configured **once**. After that, the same keys work consistently across all supported major and minor modes, providing a unified and predictable folding experience.
- [buffer-guardian.el](https://github.com/jamescherti/buffer-guardian.el): Automatically saves Emacs buffers without requiring manual intervention. By default, it triggers a save when the user switches to another buffer, switches to another window or frame, Emacs loses focus, or the minibuffer is opened. Beyond standard file buffers, *buffer-guardian* also manages specialized editing buffers such as *org-src* and *edit-indirect*. Additional features, disabled by default, include periodic or idle-time saving of all buffers, automatic exclusion of remote, nonexistent, or large files, and support for custom exclusion rules via regular expressions or predicate functions.
