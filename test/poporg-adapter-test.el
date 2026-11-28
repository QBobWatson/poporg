;;; poporg-adapter-test.el --- Language adapter tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'poporg-treesit)
(load (expand-file-name "poporg-test.el" (file-name-directory load-file-name)) nil t)

(defun poporg-test-adapter-mode (language)
  "Use a real LANGUAGE parser without depending on external major modes."
  (fundamental-mode)
  (setq major-mode (intern (concat (symbol-name language) "-mode")))
  (treesit-parser-create language))

(defun poporg-test-grammar (language)
  (unless (and (fboundp 'treesit-available-p) (treesit-available-p)
               (treesit-language-available-p language))
    (ert-skip (format "Missing %s grammar" language))))

(ert-deftest poporg-python-literal-forms ()
  (poporg-test-grammar 'python)
  (dolist (prefix '("" "r" "b" "f" "fr" "u"))
    (dolist (quote '("\"\"\"" "'''"))
      (let* ((source (concat "x = " prefix quote "\n  body {name}  \n" quote "\n"))
             (poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'python))))
        (poporg-test-edit source
          (should (eq major-mode 'org-mode))
          (set-buffer-modified-p t)
          (poporg-update nil)
          (should (equal (with-current-buffer source-buffer (buffer-string)) source))))))
  (dolist (body '("" "inline" "one\ntwo"))
    (with-temp-buffer
      (insert "x = \"\"\"" body "\"\"\"\n")
      (poporg-test-adapter-mode 'python)
      (goto-char 8)
      (let ((region (poporg-find-region)))
        (should (equal (buffer-substring (nth 1 region) (nth 2 region)) body))))))

(ert-deftest poporg-python-write-and-invalid-delimiters ()
  (poporg-test-grammar 'python)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'python))))
    (poporg-test-edit "x = f\"\"\"\nbody {name}\n\"\"\"\n"
      (dolist (bad '("bad\"\"\" trailing" "unterminated {name" "trailing\\"))
        (erase-buffer) (insert bad)
        (should-error (poporg-update nil) :type 'user-error)
        (should (overlay-get (cadar poporg-data) 'read-only)))
      (erase-buffer) (insert "inline {name}")
      (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "x = f\"\"\"inline {name}\"\"\"\n")))))

(ert-deftest poporg-python-rejects-comments-and-incomplete-strings ()
  (poporg-test-grammar 'python)
  (dolist (source '("# '''comment'''" "x = 'ordinary'" "x = '''incomplete"))
    (with-temp-buffer
      (insert source) (poporg-test-adapter-mode 'python)
      (goto-char (- (point-max) 2))
      (should-not (poporg-find-python-string)))))

(ert-deftest poporg-php-forms-and-write-back ()
  (poporg-test-grammar 'php)
  (dolist (opener '("DOC" "\"DOC\"" "'DOC'"))
    (let* ((source (concat "<?php $x = <<<" opener "\n  body $name  \n\n  DOC;\n"))
           (poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'php))))
      (poporg-test-edit source
        (set-buffer-modified-p t) (poporg-update nil)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source)))
      (poporg-test-edit source
        (erase-buffer) (insert "* Edited $name\n")
        (poporg-edit-exit)
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       (concat "<?php $x = <<<" opener "\n  * Edited $name\n  DOC;\n")))))))

(ert-deftest poporg-php-invalid-edits ()
  (poporg-test-grammar 'php)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'php))))
    (poporg-test-edit "<?php $x = <<<DOC\n  body\n  DOC;\n"
      (dolist (bad '("DOC;\n" "DOC other\n" "no newline" "\twrong indent\n"))
        (erase-buffer) (insert bad)
        (should-error (poporg-update nil) :type 'user-error)
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       "<?php $x = <<<DOC\n  body\n  DOC;\n"))))))

(ert-deftest poporg-perl-forms-and-write-back ()
  (poporg-test-grammar 'perl)
  (dolist (opener '("DOC" "'DOC'" "\"DOC\"" "`DOC`" "~DOC" "~'DOC'"))
    (let* ((indented (string-prefix-p "~" opener))
           (ending (if indented "  DOC\n" "DOC\n"))
           (source (concat "my $x = <<" opener ";\n  body $name  \n" ending))
           (poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'perl))))
      (poporg-test-edit source
        (set-buffer-modified-p t) (poporg-update nil)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source))) )))

(ert-deftest poporg-perl-multiple-and-empty ()
  (poporg-test-grammar 'perl)
  (with-temp-buffer
    (insert "print <<A, <<'B';\none\nA\ntwo\nB\n")
    (poporg-test-adapter-mode 'perl)
    (goto-char (point-min)) (search-forward "two")
    (let ((region (poporg-find-region)))
      (should (equal (buffer-substring (nth 1 region) (nth 2 region)) "two\n"))))
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'perl))))
    (poporg-test-edit "my $x = <<DOC;\nDOC\n"
      (insert "new\n") (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "my $x = <<DOC;\nnew\nDOC\n")))))

(ert-deftest poporg-perl-invalid-edits ()
  (poporg-test-grammar 'perl)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'perl))))
    (poporg-test-edit "my $x = <<~DOC;\n  body\n  DOC\n"
      (dolist (bad '("DOC\n" "no newline"))
        (erase-buffer) (insert bad)
        (should-error (poporg-update nil) :type 'user-error)))))

(ert-deftest poporg-php-perl-incomplete-and-false-positives ()
  (dolist (spec '((php "<?php $x = <<<DOC\nmissing\n")
                  (php "<?php // <<<DOC\nbody\nDOC;\n")
                  (perl "my $x = <<DOC;\nmissing\n")
                  (perl "# <<DOC\nbody\nDOC\n")
                  (perl "my $x = 1 << 3;\nbody\nDOC\n")))
    (poporg-test-grammar (car spec))
    (with-temp-buffer
      (insert (cadr spec)) (poporg-test-adapter-mode (car spec))
      (goto-char (point-min)) (forward-line 1)
      (should-not (poporg-find-region)))))

(ert-deftest poporg-php-empty-and-multiple ()
  (poporg-test-grammar 'php)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'php))))
    (poporg-test-edit "<?php $x = <<<'DOC'\nDOC;\n"
      (insert "new\n") (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "<?php $x = <<<'DOC'\nnew\nDOC;\n"))))
  (with-temp-buffer
    (insert "<?php $xs = [<<<A\none\nA, <<<'B'\ntwo\nB];\n")
    (poporg-test-adapter-mode 'php)
    (goto-char (point-min)) (search-forward "two")
    (let ((region (poporg-find-region)))
      (should (equal (buffer-substring (nth 1 region) (nth 2 region)) "two\n")))))

(ert-deftest poporg-adapters-without-grammar ()
  (cl-letf (((symbol-function 'treesit-language-available-p) (lambda (&rest _) nil)))
    (dolist (mode '(python-mode php-mode cperl-mode))
      (with-temp-buffer
        (setq major-mode mode)
        (should-not (poporg-find-python-string))
        (should-not (poporg-find-php-heredoc))
        (should-not (poporg-find-perl-heredoc))))))

(defun poporg-test-bash-mode ()
  (poporg-test-adapter-mode 'bash)
  (setq major-mode 'bash-ts-mode))

(ert-deftest poporg-bash-forms-and-round-trips ()
  (poporg-test-grammar 'bash)
  (dolist (opener '("<<DOC" "3<<DOC" "<<'DOC'" "<<\"DOC\"" "<<\\DOC" "<<D'O'C" "<<-DOC" "<<-'DOC'"))
    (let* ((tabs (string-prefix-p "<<-" opener))
           (source (concat "cat " opener "\n\tbody $name $(command)  \n\n"
                           (if tabs "\tDOC\n" "DOC\n")))
           (poporg-test-ruby-mode #'poporg-test-bash-mode))
      (poporg-test-edit source
        (set-buffer-modified-p t) (poporg-update nil)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source)))
      (poporg-test-edit source
        (erase-buffer) (insert "* edited\n") (poporg-edit-exit)
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       (concat "cat " opener "\n\t* edited\n" (if tabs "\tDOC\n" "DOC\n"))))))))

(ert-deftest poporg-bash-multiple-and-empty ()
  (poporg-test-grammar 'bash)
  (with-temp-buffer
    (insert "cat <<A <<B\none\nA\ntwo\nB\n")
    (poporg-test-bash-mode)
    (goto-char (point-min)) (search-forward "two")
    (let ((region (poporg-find-region)))
      (should (equal (buffer-substring (nth 1 region) (nth 2 region)) "two\n"))))
  (let ((poporg-test-ruby-mode #'poporg-test-bash-mode))
    (poporg-test-edit "cat <<DOC\nDOC\n"
      (insert "new\n") (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "cat <<DOC\nnew\nDOC\n")))))

(ert-deftest poporg-bash-collisions-and-continuations ()
  (poporg-test-grammar 'bash)
  (let ((poporg-test-ruby-mode #'poporg-test-bash-mode))
    (poporg-test-edit "cat <<-DOC\nbody\nDOC\n"
      (dolist (bad '("DOC\n" "\tDOC\n" "DO\\\nC\n" "last\\\n" "missing newline"))
        (erase-buffer) (insert bad)
        (should-error (poporg-update nil) :type 'user-error)
        (should (overlay-get (cadar poporg-data) 'read-only))))
    (poporg-test-edit "cat <<'DOC'\nbody\nDOC\n"
      (erase-buffer) (insert "DO\\\nC\nlast\\\n")
      (poporg-update nil)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "cat <<'DOC'\nDO\\\nC\nlast\\\nDOC\n")))))

(ert-deftest poporg-bash-false-positives-and-incomplete ()
  (poporg-test-grammar 'bash)
  (dolist (source '("# cat <<DOC\nbody\nDOC\n" "echo '<<DOC'\nbody\nDOC\n"
                    "echo $((1 << 2))\nbody\nDOC\n" "cat <<<DOC\nbody\nDOC\n"
                    "cat <<DOC\nmissing\n" "cat <<DOC \\\ncontinued\nbody\nDOC\n"))
    (with-temp-buffer
      (insert source) (poporg-test-bash-mode)
      (goto-char (point-min)) (forward-line 1)
      (should-not (poporg-find-bash-heredoc)))))

(ert-deftest poporg-crystal-round-trips-and-edits ()
  (poporg-test-grammar 'crystal)
  (dolist (opener '("DOC" "'DOC'"))
    (let* ((source (concat "x = <<-" opener "\n  body #{name}  \n\n  DOC\n"))
           (poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'crystal))))
      (poporg-test-edit source
        (set-buffer-modified-p t) (poporg-update nil)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source)))
      (poporg-test-edit source
        (erase-buffer) (insert "* edited\n") (poporg-edit-exit)
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       (concat "x = <<-" opener "\n  * edited\n  DOC\n")))))))

(ert-deftest poporg-crystal-multiple-empty-and-validation ()
  (poporg-test-grammar 'crystal)
  (with-temp-buffer
    (insert "f(<<-A, <<-B)\none\nA\ntwo\nB\n")
    (poporg-test-adapter-mode 'crystal)
    (goto-char (point-min)) (search-forward "two")
    (let ((region (poporg-find-region)))
      (should (equal (buffer-substring (nth 1 region) (nth 2 region)) "two\n"))))
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'crystal))))
    (poporg-test-edit "x = <<-DOC\nDOC\n"
      (insert "DOC\n") (should-error (poporg-update nil) :type 'user-error)
      (erase-buffer) (insert "new\n") (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "x = <<-DOC\nnew\nDOC\n")))))

(ert-deftest poporg-crystal-false-positives-and-incomplete ()
  (poporg-test-grammar 'crystal)
  (dolist (source '("# <<-DOC\nbody\nDOC\n" "x = \"<<-DOC\"\nbody\nDOC\n"
                    "x = 1 << 2\nbody\nDOC\n" "x = <<-DOC\nmissing\n"))
    (with-temp-buffer
      (insert source) (poporg-test-adapter-mode 'crystal)
      (goto-char (point-min)) (forward-line 1)
      (should-not (poporg-find-crystal-heredoc)))))

(ert-deftest poporg-bash-sh-mode-and-literal-tab-rules ()
  (poporg-test-grammar 'bash)
  (require 'sh-script)
  (with-temp-buffer
    (insert "cat <<DOC\n\tDOC\nbody\nDOC\n")
    (sh-mode)
    (setq-local sh-shell 'bash)
    (goto-char (point-min)) (forward-line 1)
    (let ((region (poporg-find-region)))
      (should (equal (buffer-substring (nth 1 region) (nth 2 region))
                     "\tDOC\nbody\n"))))
  (let ((poporg-test-ruby-mode #'poporg-test-bash-mode))
    (poporg-test-edit "cat <<DOC\nbody\nDOC\n"
      (erase-buffer) (insert "last\\\\\n")
      (poporg-update nil))))

(ert-deftest poporg-elixir-round-trips-and-write-back ()
  (poporg-test-grammar 'elixir)
  (dolist (spec '(("@doc " "\"\"\"" "") ("x = " "'''" "")
                  ("@doc ~S" "\"\"\"" "") ("x = ~s" "\"\"\"" "")
                  ("x = ~w" "\"\"\"" "a") ("x = ~c" "'''" "")
                  ("x = ~CUSTOM" "\"\"\"" "abc")))
    (let* ((opening (concat (nth 0 spec) (nth 1 spec) "\n"))
           (closing (concat "  " (nth 1 spec) (nth 2 spec) "\n"))
           (source (concat opening "  body #{name}  \n\n" closing))
           (poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'elixir))))
      (poporg-test-edit source
        (should (eq major-mode 'org-mode))
        (set-buffer-modified-p t) (poporg-update nil)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source)))
      (poporg-test-edit source
        (erase-buffer) (insert "* edited #{name}\n") (poporg-edit-exit)
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       (concat opening "  * edited #{name}\n" closing)))))))

(ert-deftest poporg-elixir-empty-and-invalid-edits ()
  (poporg-test-grammar 'elixir)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'elixir))))
    (poporg-test-edit "@doc \"\"\"\n\"\"\"\n"
      (dolist (bad '("\"\"\"\n" "body #{name\n" "no newline"))
        (erase-buffer) (insert bad)
        (should-error (poporg-update nil) :type 'user-error)
        (should (overlay-get (cadar poporg-data) 'read-only))
        (should (equal (with-current-buffer source-buffer (buffer-string))
                       "@doc \"\"\"\n\"\"\"\n")))
      (erase-buffer) (insert "new\n") (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "@doc \"\"\"\nnew\n\"\"\"\n")))))

(ert-deftest poporg-elixir-literal-sigil-and-escaped-quotes ()
  (poporg-test-grammar 'elixir)
  (let ((poporg-test-ruby-mode (lambda () (poporg-test-adapter-mode 'elixir))))
    (poporg-test-edit "@doc ~S\"\"\"\nbody\n\"\"\"\n"
      (erase-buffer) (insert "literal #{unfinished\n") (poporg-update nil)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "@doc ~S\"\"\"\nliteral #{unfinished\n\"\"\"\n")))
    (poporg-test-edit "@doc \"\"\"\nbody\n\"\"\"\n"
      (erase-buffer) (insert "escaped \\\"\"\"\n") (poporg-update nil))))

(ert-deftest poporg-elixir-false-positives-and-boundaries ()
  (poporg-test-grammar 'elixir)
  (dolist (source '("# \"\"\"comment\"\"\"" "x = \"ordinary\""
                    "x = ~S(ordinary)" "x = \"\"\"\nmissing\n"))
    (with-temp-buffer
      (insert source) (poporg-test-adapter-mode 'elixir)
      (goto-char (max (point-min) (- (point-max) 2)))
      (should-not (poporg-find-elixir-heredoc))))
  (with-temp-buffer
    (insert "@doc \"\"\"\nbody\n\"\"\"\nafter\n")
    (poporg-test-adapter-mode 'elixir)
    (goto-char (point-min)) (should-not (poporg-find-elixir-heredoc))
    (forward-line 2) (should (poporg-find-elixir-heredoc))
    (forward-line 1) (should-not (poporg-find-elixir-heredoc))))
