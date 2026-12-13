;;; le-markdown-mode.el --- le-markdown-mode -*- lexical-binding: t -*-

;; Author: James Cherti <https://www.jamescherti.com/contact/>
;; URL: https://github.com/jamescherti/lightemacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.9.9
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The markdown-mode package provides a major mode for Emacs for syntax
;; highlighting, editing commands, and preview support for Markdown documents.
;; It supports core Markdown syntax as well as extensions like GitHub Flavored
;; Markdown (GFM).
;;
;; URL: https://github.com/jrblevin/markdown-mode

;;; Code:

(require 'lightemacs)
(require 'use-package)

(use-package markdown-mode
  :commands (gfm-mode
             gfm-view-mode
             markdown-mode
             markdown-view-mode
             markdown-do)

  :mode (("\\.m\\(?:ark\\)?down\\'" . markdown-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.mdx\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode))

  :init
  (lightemacs-module-bind markdown-mode
    (with-eval-after-load 'markdown-mode
      (define-key markdown-mode-map (kbd "C-c C-e") #'markdown-do)))

  (lightemacs-module-setq-maybe markdown-mode
    markdown-fontify-code-blocks-natively t

    ;; Extra languages made available when inserting GFM code blocks.
    ;; Language strings must have be trimmed of whitespace and not
    ;; contain any curly braces. They may be of arbitrary
    ;; capitalization, though.
    markdown-gfm-additional-languages '("sh"))

  (with-eval-after-load 'org-src
    ;; TODO add this to markdown-ts-mode as well
    (if (boundp 'org-src-lang-modes)
        (add-to-list 'org-src-lang-modes '("md" . markdown))
      (error "Undefined: org-src-lang-modes"))))

(provide 'le-markdown-mode)

;;; le-markdown-mode.el ends here
