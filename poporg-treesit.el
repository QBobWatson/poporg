;;; poporg-treesit.el --- Multiline string adapters for Poporg -*- lexical-binding: t; -*-

;; Distributed under the GNU General Public License, version 3 or later.
;; See LICENSE for details.

;;; Commentary:
;; Tree-sitter adapters for Python triple-quoted strings, PHP heredoc/nowdoc,
;; Perl, Bash, Crystal, and Elixir heredocs. Parsing never evaluates the source text. Grammars are
;; optional and must be installed separately; older Emacs can still use Poporg.

;;; Code:
(require 'poporg)
(require 'treesit nil t)
(defvar sh-shell)

(defun poporg--treesit-ready (language modes)
  "Return non-nil when LANGUAGE is available and the buffer matches MODES."
  (and (apply #'derived-mode-p modes)
       (fboundp 'treesit-available-p)
       (treesit-available-p)
       (treesit-language-available-p language)
       (treesit-parser-create language)))

(defun poporg--treesit-enclosing (language types)
  "Find an ancestor at point in LANGUAGE whose type belongs to TYPES."
  (let ((node (treesit-node-at (point) language)))
    (while (and node (not (member (treesit-node-type node) types)))
      (setq node (treesit-node-parent node)))
    node))

(defun poporg--treesit-child (node type)
  "Return NODE's first direct child of TYPE, including anonymous children."
  (let ((index 0) child)
    (while (and (< index (treesit-node-child-count node)) (not child))
      (let ((candidate (treesit-node-child node index)))
        (when (equal (treesit-node-type candidate) type)
          (setq child candidate)))
      (setq index (1+ index)))
    child))

(defun poporg--treesit-complete-p (node)
  "Return non-nil for a nonempty NODE without missing tokens or parse errors."
  (and node (< (treesit-node-start node) (treesit-node-end node))
       (not (treesit-node-check node 'has-error))))

(defun poporg--python-validate (opening closing body)
  "Check that OPENING, BODY and CLOSING form exactly one Python string."
  (with-temp-buffer
    (insert opening body closing)
    (treesit-parser-create 'python)
    (goto-char 1)
    (let ((node (poporg--treesit-enclosing 'python '("string"))))
      (unless (and (poporg--treesit-complete-p node)
                   (= (treesit-node-start node) (point-min))
                   (= (treesit-node-end node) (point-max))
                   (let ((end (poporg--treesit-child node "string_end")))
                     (and end (= (treesit-node-start end)
                                 (- (point-max) (length closing))))))
        (user-error "Edited Python string changes its delimiters or is incomplete")))))

;;;###autoload
(defun poporg-find-python-string ()
  "Find a complete Python triple-quoted string body at point.
Preserve prefixes, escapes and interpolation as source text. Require the
Python tree-sitter grammar, in either `python-mode' or `python-ts-mode'."
  (when (poporg--treesit-ready 'python '(python-mode python-ts-mode))
    (let* ((node (poporg--treesit-enclosing 'python '("string")))
           (start (and node (poporg--treesit-child node "string_start")))
           (end (and node (poporg--treesit-child node "string_end"))))
      (when (and (poporg--treesit-complete-p node) start end
                 (= (length (treesit-node-text end t)) 3)
                 (<= (treesit-node-end start) (point))
                 (<= (point) (treesit-node-start end)))
        (let ((opening (treesit-node-text start t))
              (closing (treesit-node-text end t)))
          (list 'heredoc (treesit-node-end start) (treesit-node-start end)
                (lambda (body) (poporg--python-validate opening closing body))))))))

(defun poporg--validate-indented-body (body indent)
  "Require nonblank lines in BODY to begin with the closing-line INDENT."
  (dolist (line (split-string body "\n"))
    (unless (or (string-match-p "\\`[ \t]*\\'" line)
                (string-prefix-p indent line))
      (user-error "Body indentation is less than the closing delimiter"))))

;;;###autoload
(defun poporg-find-php-heredoc ()
  "Find a PHP heredoc or nowdoc body using the PHP tree-sitter grammar.
Support `php-mode' and `php-ts-mode'. Preserve closing indentation and
punctuation. Reject delimiter collisions and invalid body indentation."
  (when (poporg--treesit-ready 'php '(php-mode php-ts-mode))
    (let* ((node (poporg--treesit-enclosing 'php '("heredoc" "nowdoc")))
           (end (and node (treesit-node-child-by-field-name node "end_tag"))))
      (when (and (poporg--treesit-complete-p node)
                 (poporg--treesit-complete-p end))
        (let* ((beg (save-excursion (goto-char (treesit-node-start node))
                                    (forward-line 1) (point)))
               (finish (save-excursion (goto-char (treesit-node-start end))
                                       (line-beginning-position)))
               (indent (buffer-substring-no-properties finish (treesit-node-start end)))
               (name (treesit-node-text end t))
               ;; Conservatively reject a label at the start of any body line,
               ;; including labels followed by punctuation or more text.
               (terminator (concat "^[ \t]*" (regexp-quote name))))
          (when (and (<= beg (point)) (<= (point) (treesit-node-end end)))
            (when (and (string-match-p " " indent) (string-match-p "\t" indent))
              (user-error "Mixed PHP closing indentation is unsupported"))
            (list 'heredoc beg finish
                  (lambda (body)
                    (poporg--validate-heredoc terminator body)
                    (poporg--validate-indented-body body indent)
                    (when (> (length indent) 0)
                      (let ((other (if (eq (aref indent 0) ?\s) "\t" " ")))
                        (dolist (line (split-string body "\n"))
                          (when (and (string-match "\\`[ \t]+" line)
                                     (string-match-p other (match-string 0 line)))
                            (user-error "Mixed PHP body indentation")))))))))))))

;;;###autoload
(defun poporg-find-perl-heredoc ()
  "Find a Perl heredoc body using the ganezdragon tree-sitter-perl grammar.
Support `perl-mode', `cperl-mode' and `perl-ts-mode'. Preserve interpolation
and quoting as source text, including multiple and indented heredocs."
  (when (poporg--treesit-ready 'perl '(perl-mode cperl-mode perl-ts-mode))
    (let* ((node (poporg--treesit-enclosing 'perl '("heredoc_body_statement")))
           (end (and node (poporg--treesit-child node "heredoc_end_identifier"))))
      (when (and (poporg--treesit-complete-p node)
                 (poporg--treesit-complete-p end))
        (let* ((beg (save-excursion (goto-char (treesit-node-start node))
                                    (forward-line 1) (point)))
               (finish (save-excursion (goto-char (treesit-node-start end))
                                       (line-beginning-position)))
               (closing (buffer-substring-no-properties finish (treesit-node-end end)))
               (indent (progn (string-match "\\`[ \t]*" closing)
                              (match-string 0 closing)))
               (name (substring closing (length indent)))
               (terminator (concat "^[ \t]*" (regexp-quote name) "$")))
          (when (and (> (length name) 0) (<= beg (point))
                     (<= (point) (treesit-node-end end)))
            (list 'heredoc beg finish
                  (lambda (body)
                    (poporg--validate-heredoc terminator body)
                    (poporg--validate-indented-body body indent)))))))))

(defun poporg--bash-delimiter (word)
  "Decode a simple shell delimiter WORD as (TEXT . QUOTED).
Support literal, single/double-quoted and backslash-escaped words, including
concatenated quoting. Reject dollar quoting rather than guessing escapes."
  (let ((index 0) (result "") quote quoted)
    (when (string-match-p "\\$['\"]" word)
      (user-error "Dollar-quoted Bash heredoc delimiters are unsupported"))
    (while (< index (length word))
      (let ((char (aref word index)))
        (cond
         ((and quote (= char quote)) (setq quote nil quoted t))
         ((and (not quote) (memq char '(?\' ?\")))
          (setq quote char quoted t))
         ((and (= char ?\\) (not (eq quote ?\')))
          (setq quoted t index (1+ index))
          (when (>= index (length word)) (user-error "Incomplete shell delimiter"))
          (let ((next (aref word index)))
            (when (and (eq quote ?\") (not (memq next '(?$ ?` ?\" ?\\))))
              (setq result (concat result "\\")))
            (setq result (concat result (char-to-string next)))))
         (t (setq result (concat result (char-to-string char))))))
      (setq index (1+ index)))
    (when (or quote (equal result ""))
      (user-error "Empty or incomplete shell heredoc delimiter"))
    (cons result quoted)))

(defun poporg--bash-continued-p (line)
  "Return non-nil if LINE ends in an odd number of backslashes."
  (let ((index (1- (length line))) (count 0))
    (while (and (>= index 0) (= (aref line index) ?\\))
      (setq count (1+ count) index (1- index)))
    (= (% count 2) 1)))

(defun poporg--bash-validate (name tabs quoted body)
  "Validate Bash BODY against NAME, tab stripping TABS and QUOTED status."
  (poporg--validate-heredoc
   (concat "^" (if tabs "\t*" "") (regexp-quote name) "$") body)
  (unless quoted
    (let ((logical ""))
      (dolist (line (butlast (split-string body "\n")))
        (when tabs (setq line (replace-regexp-in-string "\\`\t+" "" line)))
        (if (poporg--bash-continued-p line)
            (setq logical (concat logical (substring line 0 -1)))
          (setq logical (concat logical line))
          (when (equal logical name)
            (user-error "Joined shell lines form the heredoc terminator"))
          (setq logical "")))
      ;; Even an empty joined prefix can escape the real closing delimiter.
      (when (and (> (length body) 0)
                 (poporg--bash-continued-p (car (last (butlast (split-string body "\n"))))))
        (user-error "Final backslash would escape the closing delimiter")))))

;;;###autoload
(defun poporg-find-bash-heredoc ()
  "Find a Bash heredoc, using tree-sitter to identify redirection openers.
Support << and <<-, quoted/escaped delimiters, and multiple heredocs.
Continued opening command lines and split terminators are unsupported.
Shell expansions remain source text; no shell command is executed."
  (when (and (or (derived-mode-p 'bash-ts-mode)
                 (and (derived-mode-p 'sh-mode)
                      (boundp 'sh-shell) (memq sh-shell '(sh bash))))
             (poporg--treesit-ready 'bash '(sh-mode bash-ts-mode)))
    (save-excursion
      (let ((pos (point)) (case-fold-search nil))
        (goto-char (point-min))
        (catch 'found
          (while (not (eobp))
            (let ((line-end (line-end-position)) pending result)
              (while (re-search-forward "<<-?" line-end t)
                (let* ((start (match-beginning 0))
                       (tabs (equal (match-string 0) "<<-"))
                       (node (save-excursion
                               (goto-char start)
                               (poporg--treesit-enclosing 'bash '("heredoc_redirect"))))
                       (word (and node (poporg--treesit-child node "heredoc_start"))))
                  (when (and word
                             (let ((operator (poporg--treesit-child node (if tabs "<<-" "<<"))))
                               (and operator (= start (treesit-node-start operator)))))
                    (let ((decoded (poporg--bash-delimiter (treesit-node-text word t))))
                      (push (list (car decoded) tabs (cdr decoded)) pending))
                    (goto-char (treesit-node-end word)))))
              (when (and pending
                         (poporg--bash-continued-p
                          (buffer-substring-no-properties (line-beginning-position) line-end)))
                (throw 'found nil))
              (forward-line 1)
              (dolist (spec (nreverse pending))
                (let ((beg (point)) (name (nth 0 spec)) (tabs (nth 1 spec))
                      (quoted (nth 2 spec)) (logical "") joined found)
                  (while (and (not (eobp)) (not found))
                    (let* ((end (point))
                           (line (buffer-substring-no-properties (point) (line-end-position))))
                      (when tabs (setq line (replace-regexp-in-string "\\`\t+" "" line)))
                      (if (and (not quoted) (poporg--bash-continued-p line))
                          (setq logical (concat logical (substring line 0 -1)) joined t)
                        (when (equal (concat logical line) name)
                          (when joined (throw 'found nil))
                          (setq found t)
                          (when (and (<= beg pos) (<= pos (line-end-position)))
                            (setq result
                                  (list 'heredoc beg end
                                        (lambda (body)
                                          (poporg--bash-validate name tabs quoted body))))))
                        (setq logical "" joined nil))
                      (forward-line 1)))
                  (unless found (throw 'found nil))))
              (when result (throw 'found result)))))))))

;;;###autoload
(defun poporg-find-crystal-heredoc ()
  "Find a Crystal <<- heredoc using crystal-lang-tools/tree-sitter-crystal.
Support quoted delimiters and multiple bodies, preserving closing indentation."
  (when (poporg--treesit-ready 'crystal '(crystal-mode crystal-ts-mode))
    (let* ((node (poporg--treesit-enclosing 'crystal '("heredoc_body")))
           (end (and node (poporg--treesit-child node "heredoc_end"))))
      (when (and (poporg--treesit-complete-p node)
                 (poporg--treesit-complete-p end))
        (let* ((beg (treesit-node-start node))
               (finish (save-excursion (goto-char (treesit-node-start end))
                                       (line-beginning-position)))
               (indent (buffer-substring-no-properties finish (treesit-node-start end)))
               (terminator (concat "^[ \t]*" (regexp-quote (treesit-node-text end t)) "$")))
          (when (and (<= beg (point)) (<= (point) (treesit-node-end end)))
            (list 'heredoc beg finish
                  (lambda (body)
                    (poporg--validate-heredoc terminator body)
                    (poporg--validate-indented-body body indent)))))))))

(defun poporg--elixir-heredoc-quotes (node)
  "Return the two direct triple-quote delimiter nodes of NODE, or nil."
  (let (quotes)
    (dotimes (index (treesit-node-child-count node))
      (let ((child (treesit-node-child node index)))
        (when (member (treesit-node-type child) '("\"\"\"" "'''"))
          (push child quotes))))
    (when (= (length quotes) 2) (nreverse quotes))))

(defun poporg--elixir-validate (opening closing kind body)
  "Validate BODY between OPENING and CLOSING as an Elixir literal of KIND."
  (unless (or (equal body "") (string-suffix-p "\n" body))
    (user-error "A nonempty Elixir heredoc body must end with a newline"))
  (with-temp-buffer
    (insert opening body closing)
    (treesit-parser-create 'elixir)
    (goto-char 1)
    (let* ((node (poporg--treesit-enclosing 'elixir (list kind)))
           (quotes (and node (poporg--elixir-heredoc-quotes node))))
      (unless (and (poporg--treesit-complete-p node) quotes
                   (= (treesit-node-start node) (point-min))
                   (= (treesit-node-end node) (point-max))
                   ;; Keep the closing delimiter on its original logical line.
                   (= (save-excursion (goto-char (treesit-node-start (cadr quotes)))
                                      (line-beginning-position))
                      (+ 1 (length opening) (length body))))
        (user-error "Edited Elixir heredoc changes delimiters or interpolation")))))

;;;###autoload
(defun poporg-find-elixir-heredoc ()
  "Find an Elixir heredoc string, charlist, or triple-quoted sigil at point.
Use the Elixir tree-sitter grammar in `elixir-mode' or `elixir-ts-mode'.
Preserve the opening newline, closing indentation, sigil name and modifiers.
Write-back reparses the literal without executing code or invoking sigils."
  (when (poporg--treesit-ready 'elixir '(elixir-mode elixir-ts-mode))
    (let* ((node (poporg--treesit-enclosing 'elixir '("string" "charlist" "sigil")))
           (quotes (and node (poporg--elixir-heredoc-quotes node))))
      (when (and (poporg--treesit-complete-p node) quotes)
        (let* ((start (car quotes)) (end (cadr quotes))
               (beg (save-excursion (goto-char (treesit-node-end start))
                                    (forward-line 1) (point)))
               (finish (save-excursion (goto-char (treesit-node-start end))
                                       (line-beginning-position))))
          (when (and (<= beg finish) (<= beg (point))
                     (<= (point) (treesit-node-end end))
                     (string-match-p "\\`[ \t]*\n\\'"
                                     (buffer-substring-no-properties
                                      (treesit-node-end start) beg))
                     (string-match-p "\\`[ \t]*\\'"
                                     (buffer-substring-no-properties
                                      finish (treesit-node-start end))))
            (let ((opening (buffer-substring-no-properties (treesit-node-start node) beg))
                  (closing (buffer-substring-no-properties finish (treesit-node-end node)))
                  (kind (treesit-node-type node)))
              (list 'heredoc beg finish
                    (lambda (body)
                      (poporg--elixir-validate opening closing kind body))))))))))

(provide 'poporg-treesit)
;;; poporg-treesit.el ends here
