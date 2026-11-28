;;; poporg-ruby.el --- Edit Ruby heredocs with Poporg -*- lexical-binding: t; -*-

;; Copyright (c) 2017 Aaron Bieber
;; Portions adapted from fence-edit.el.
;; Distributed under the GNU General Public License, version 3 or later.
;; See LICENSE for details.

;;; Commentary:

;; Ruby-specific heredoc detection. Shared editing lives in poporg.el.
;; Delimiters identify boundaries only.  `poporg-dwim' edits bodies in Org mode.

;;; Code:

(require 'poporg)

(declare-function treesit-node-at "treesit.c" (pos &optional parser-or-lang named))
(declare-function treesit-node-type "treesit.c" (node))
(declare-function treesit-node-start "treesit.c" (node))

(defun poporg--ruby-ts-heredoc-opener-p (pos)
  "Return non-nil if Ruby's syntax tree identifies a heredoc opener at POS."
  (let ((node (treesit-node-at pos 'ruby)))
    (and node
         (= pos (treesit-node-start node))
         (equal (treesit-node-type node) "heredoc_beginning"))))

(defun poporg--ruby-expression-start-p (pos)
  "Whether POS is an unambiguous supported Ruby expression start.
Bare command arguments and variable left shifts are deliberately excluded."
  (save-excursion
    (goto-char pos)
    (skip-chars-backward " \t")
    (or (bolp) (memq (char-before) '(?= ?\( ?\[ ?{ ?,)))))

(defun poporg-find-ruby-heredoc ()
  "Find a Ruby heredoc body at point in `ruby-mode' or `ruby-ts-mode'.
Support plain, dash and squiggly heredocs, with bare or quoted delimiters,
including multiple bodies on one statement.  Only unambiguous expression
starts (assignment, opening bracket, comma or beginning of line) are
accepted.  Bare command arguments are not supported.  In `ruby-ts-mode',
the syntax tree identifies openers.  Incomplete groups
are ignored.  Common indentation is hidden while editing and restored
on write-back, including for <<~; relative indentation is preserved.
Point on a terminator selects its body, allowing empty bodies to be edited.
Return (heredoc BEG END TERMINATOR-REGEXP), or nil if none is found.
The delimiter only marks boundaries; `poporg-dwim' uses Org mode."
  (when (derived-mode-p 'ruby-mode 'ruby-ts-mode)
    (save-excursion
      (save-match-data
        (let ((pos (point))
              (case-fold-search nil)
              (opener (concat "<<\\([-~]\\)?\\(?:"
                              "\\([A-Za-z_][A-Za-z_0-9]*\\)"
                              "\\|\"\\([^\"\n]+\\)\""
                              "\\|'\\([^'\n]+\\)'"
                              "\\|`\\([^`\n]+\\)`\\)")))
          (goto-char (point-min))
          (catch 'found
            (while (not (eobp))
              (let ((line-end (line-end-position))
                    pending invalid result)
                (while (re-search-forward opener line-end t)
                  (let ((start (match-beginning 0))
                        (indent (match-string-no-properties 1))
                        (name (or (match-string-no-properties 2)
                                  (match-string-no-properties 3)
                                  (match-string-no-properties 4)
                                  (match-string-no-properties 5))))
                    (when (if (derived-mode-p 'ruby-ts-mode)
                              (poporg--ruby-ts-heredoc-opener-p start)
                            (not (nth 8 (save-excursion (syntax-ppss start)))))
                      (if (poporg--ruby-expression-start-p start)
                          (push (cons name (concat "^" (if indent "[ \t]*" "")
                                                   (regexp-quote name) "$")) pending)
                        (setq invalid t)))))
                (forward-line 1)
                (when pending
                  (dolist (entry (nreverse pending))
                    (let ((beg (point)))
                      (unless (re-search-forward (cdr entry) nil t)
                        (throw 'found nil))
                      (let ((end (line-beginning-position)))
                        (when (and (<= beg pos) (<= pos (line-end-position)))
                          (setq result (list 'heredoc beg end (cdr entry)))))
                      (forward-line 1)))
                  (when (and result (not invalid))
                    (throw 'found result)))))))))))

(provide 'poporg-ruby)
;;; poporg-ruby.el ends here
