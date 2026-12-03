;;; le-recentf.el --- le-recentf -*- lexical-binding: t -*-

;; Author: James Cherti <https://www.jamescherti.com/contact/>
;; URL: https://github.com/jamescherti/lightemacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.9.9
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Recentf maintains a list of recently accessed files, making it easier to
;; reopen files you have worked on recently.
;;
;; In addition to its built-in capabilities, the le-recentf module provides the
;; following enhancements:
;; - Inserts the current file at the beginning of the recent files list upon
;;   buffer switch.
;; - Cleans up the recent files list when quitting Emacs, prior to its automatic
;;   saving.
;; - Decrease recentf-mode verbosity by restricting its messages to the
;;   *Messages* buffer, preventing display in the minibuffer

;;; Code:

(require 'lightemacs)
(require 'use-package)

;; Global variables

(defvar lightemacs-recentf-cleanup-and-save-idle-interval 550
  "Number of seconds Emacs must remain idle before cleanup and autosaving.
If nil, disable idle cleanup and autosaving.")

(defvar lightemacs-recentf-quiet lightemacs-reduce-messages
  "Non-nil means suppress messages during recentf cleanup and save operations.")

;; Local variables
(defvar lightemacs-recentf--auto-save-timer nil)

(use-package recentf
  :ensure nil
  :commands (recentf-mode
             recentf
             recentf-cleanup
             recentf-save-list)

  :preface
  (defun lightemacs-recentf--cancel-auto-save-timer ()
    "Cancel the active idle timer for Recentf cleanup and saving."
    (when (timerp lightemacs-recentf--auto-save-timer)
      (cancel-timer lightemacs-recentf--auto-save-timer))

    (setq lightemacs-recentf--auto-save-timer nil))

  (defun lightemacs-recentf--setup-auto-save-timer ()
    "Set up or cancel the idle timer for Recentf cleanup and saving.
When `recentf-mode' is enabled and
`lightemacs-recentf-cleanup-and-save-idle-interval' is non-nil, start a
repeating idle timer. Otherwise, cancel the active timer."
    (lightemacs-recentf--cancel-auto-save-timer)

    (when (and (bound-and-true-p recentf-mode)
               lightemacs-recentf-cleanup-and-save-idle-interval)
      (setq lightemacs-recentf--auto-save-timer
            (run-with-idle-timer
             lightemacs-recentf-cleanup-and-save-idle-interval
             lightemacs-recentf-cleanup-and-save-idle-interval
             #'lightemacs-recentf--cleanup-and-save))))

  (defun lightemacs-recentf--cleanup ()
    "Run `recentf-cleanup' if `recentf-mode' is enabled."
    (when (and (fboundp 'recentf-cleanup)
               (bound-and-true-p recentf-mode))
      (let ((inhibit-message lightemacs-recentf-quiet))
        (ignore-errors
          (recentf-cleanup)))))

  (defun lightemacs-recentf--save ()
    "Run `recentf-save-list' if `recentf-mode' is enabled."
    (when (and (fboundp 'recentf-save-list)
               (bound-and-true-p recentf-mode))
      (let ((inhibit-message lightemacs-recentf-quiet))
        (recentf-save-list))))

  (defun lightemacs-recentf--cleanup-and-save ()
    "Run `recentf-cleanup' and `recentf-save-list' if `recentf-mode' is enabled."
    ;; Save first to ensure data is written even if cleanup hangs on unreachable
    ;; files
    (lightemacs-recentf--save)

    ;; Cleanup
    (let ((previous-recentf-list-length (if (boundp 'recentf-list)
                                            (length recentf-list)
                                          0)))
      (lightemacs-recentf--cleanup)
      (when (> previous-recentf-list-length (if (boundp 'recentf-list)
                                                (length recentf-list)
                                              0))
        ;; Save again to persist the cleaned list
        (lightemacs-recentf--save))))

  (defun lightemacs-recentf--enable ()
    "Enable `recentf'."
    ;; Mode
    (unless (bound-and-true-p recentf-mode)
      (let ((inhibit-message lightemacs-recentf-quiet))
        (recentf-mode 1)))

    ;; Replace `recentf-save-list' with a quiet version that cleans up and saves
    ;; the recentf list
    (remove-hook 'kill-emacs-hook 'recentf-save-list)
    (add-hook 'kill-emacs-hook #'lightemacs-recentf--cleanup-and-save)

    ;; Set up the idle timer if Recentf was already enabled.
    (when (and (bound-and-true-p recentf-mode)
               (not (timerp lightemacs-recentf--auto-save-timer)))
      (lightemacs-recentf--setup-auto-save-timer)))

  (defun lightemacs-recentf--disable ()
    "Disable `recentf' and cancel the idle timer."
    (recentf-mode -1))

  :init
  (lightemacs-module-bind recentf
    (keymap-global-set "C-c f" #'recentf))

  (lightemacs-module-setq-maybe recentf
    ;; Settings
    recentf-max-menu-items 10
    recentf-max-saved-items 750
    recentf-exclude (list
                     ;; Exclude transient Git files
                     "MERGE_MSG\\'"
                     "git-rebase-todo\\'"
                     "COMMIT_EDITMSG\\'")
    recentf-auto-cleanup 'never)  ; Managed by this module

  ;; Update the idle timer when `recentf-mode' is enabled or disabled.
  (add-hook 'recentf-mode-hook
            #'lightemacs-recentf--setup-auto-save-timer)

  ;; Enable
  (add-hook 'lightemacs-on-first-buffer-hook #'lightemacs-recentf--enable))

(provide 'le-recentf)

;;; le-recentf.el ends here
