;;; le-savehist.el --- le-savehist -*- lexical-binding: t -*-

;; Author: James Cherti <https://www.jamescherti.com/contact/>
;; URL: https://github.com/jamescherti/lightemacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.9.9
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Savehist is an Emacs feature that preserves the minibuffer history between
;; sessions. It saves the history of inputs in the minibuffer, such as commands,
;; search strings, and other prompts, to a file. This allows users to retain
;; their minibuffer history across Emacs restarts.

;;; Code:

(require 'lightemacs)
(require 'use-package)

(defvar lightemacs-savehist-autosave-idle-interval 60
  "Number of seconds Emacs must remain idle before autosaving `savehist'.
If nil, disable idle autosaving.")

(defvar lightemacs--savehist-idle-timer nil)

(use-package savehist
  :ensure nil
  :commands (savehist-mode
             savehist-autosave
             savehist-save)

  :preface
  (defun lightemacs--savehist-cancel-timer ()
    "Cancel the active idle timer for saving `savehist' history."
    (when (timerp lightemacs--savehist-idle-timer)
      (cancel-timer lightemacs--savehist-idle-timer))
    (setq lightemacs--savehist-idle-timer nil))

  (defun lightemacs--savehist-setup-timer ()
    "Set up, reset, or cancel the idle timer for saving history.
When `savehist-mode' is enabled and `lightemacs-savehist-autosave-idle-interval'
is non-nil, start a repeating idle timer that runs `savehist-autosave'.
Otherwise, cancel the active timer."
    (lightemacs--savehist-cancel-timer)
    (when (and (bound-and-true-p savehist-mode)
               lightemacs-savehist-autosave-idle-interval)
      (setq lightemacs--savehist-idle-timer
            (run-with-idle-timer
             lightemacs-savehist-autosave-idle-interval
             lightemacs-savehist-autosave-idle-interval
             #'savehist-autosave))))

  :init
  ;; Use idle timer to prevent noticeable delays during save with large
  ;; histories.
  (lightemacs-module-setq-maybe savehist
    savehist-autosave-interval nil)

  (add-hook 'savehist-mode-hook #'lightemacs--savehist-setup-timer)

  (lightemacs-module-hooks savehist
    savehist-mode
    '(lightemacs-after-init-hook))

  :config
  (lightemacs--savehist-setup-timer)

  ;; Do not persist Tree-sitter grammar installation directory history. This
  ;; prevents installation failures caused by reusing temporary, outdated, or
  ;; invalid directories that may point to locations without writable access or
  ;; where compiled Tree-sitter grammar libraries (.so files) should not be
  ;; installed.
  ;; TODO Emacs bug report?
  (add-to-list 'savehist-ignored-variables
               'treesit--install-language-grammar-out-dir-history))

(provide 'le-savehist)

;;; le-savehist.el ends here
