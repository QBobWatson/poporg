;;; poporg-test.el --- Poporg regression tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'ruby-mode)
(require 'poporg-ruby)

(defvar poporg-test-ruby-mode 'ruby-mode)

(defmacro poporg-test-source (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (funcall poporg-test-ruby-mode)
     (goto-char (point-min))
     ,@body))

(ert-deftest poporg-ruby-detection ()
  (dolist (op '("<<DOC" "<<-DOC" "<<~DOC" "<<'DOC'" "<<-\"DOC\"" "<<~`DOC`"))
    (poporg-test-source (concat "x = " op "\n  * Heading\nDOC\n")
      (forward-line 1)
      (let ((block (poporg-find-ruby-heredoc)))
        (should (eq (car block) 'heredoc))
        (should (equal (buffer-substring (nth 1 block) (nth 2 block))
                       "  * Heading\n"))))))

(ert-deftest poporg-ruby-multiple-and-boundaries ()
  (poporg-test-source "f(<<A, <<~'B')\nfirst\nA\n  second\n  B\nafter\n"
    (should-not (poporg-find-ruby-heredoc))
    (forward-line 1)
    (should (equal (buffer-substring (nth 1 (poporg-find-ruby-heredoc))
                                    (nth 2 (poporg-find-ruby-heredoc))) "first\n"))
    (forward-line 2)
    (should (equal (buffer-substring (nth 1 (poporg-find-ruby-heredoc))
                                    (nth 2 (poporg-find-ruby-heredoc))) "  second\n"))
    (forward-line 1)
    (should (poporg-find-ruby-heredoc))
    (forward-line 1)
    (should-not (poporg-find-ruby-heredoc))))

(ert-deftest poporg-ruby-false-positives ()
  (dolist (source '("x <<DOC\ntext\nDOC\n" "# x = <<DOC\ntext\nDOC\n"
                    "x = \"<<DOC\"\ntext\nDOC\n" "x = <<DOC\ntext\n"
                    "f(<<A, <<B)\ntext\nA\nmissing\n"))
    (poporg-test-source source
      (forward-line 1)
      (should-not (poporg-find-ruby-heredoc)))))

(defmacro poporg-test-edit (source &rest body)
  (declare (indent 1))
  `(save-window-excursion
     (let ((source-buffer (generate-new-buffer " *poporg-test*"))
           (poporg-data nil) edit-buffer)
       (unwind-protect
           (progn
             (switch-to-buffer source-buffer)
             (insert ,source)
             (funcall poporg-test-ruby-mode)
             (goto-char (point-min))
             (forward-line 1)
             (poporg-dwim)
             (setq edit-buffer (current-buffer))
             ,@body)
         (when (buffer-live-p edit-buffer)
           (with-current-buffer edit-buffer
             (set-buffer-modified-p nil))
           (kill-buffer edit-buffer))
         (when (buffer-live-p source-buffer) (kill-buffer source-buffer))))))

(ert-deftest poporg-ruby-round-trip-whitespace ()
  (dolist (body '("  * Head\n    nested #{name}  \n \t \n" "\t* Head\n\t  nested\n"
                  "\n \t \n" "" "unindented\n  nested\n"))
    (let ((source (concat "x = <<~DOC\n" body "DOC\n")))
      (poporg-test-edit source
        (should (eq major-mode 'org-mode))
        ;; Force write-back to exercise both whitespace transformations.
        (set-buffer-modified-p t)
        (poporg-edit-exit)
        (should (equal (with-current-buffer source-buffer (buffer-string)) source))))))

(ert-deftest poporg-heredoc-fill-column ()
  (dolist (case '(("    " 8 36) ("\t" 8 32) (" \t  " 4 34) ("" 8 40)))
    (let* ((prefix (nth 0 case))
           (mode poporg-test-ruby-mode)
           (poporg-test-ruby-mode
            (lambda ()
              (funcall mode)
              (setq-local fill-column 40)
              (setq-local tab-width (nth 1 case))))
           (poporg-adjust-fill-column t))
      (poporg-test-edit
          (concat "x = <<~DOC\n" prefix
                  "one two three four five six seven eight nine ten eleven twelve\nDOC\n")
        (should (= fill-column (nth 2 case)))
        (should (local-variable-p 'fill-column))
        (goto-char (point-min))
        (fill-paragraph)
        (should (> (count-lines (point-min) (point-max)) 1))
        (poporg-update nil)
        (with-current-buffer source-buffer
          (should (= fill-column 40))
          (goto-char (point-min))
          (forward-line 1)
          (while (not (looking-at "DOC$"))
            (should (looking-at (regexp-quote prefix)))
            (end-of-line)
            (should (<= (current-column) 40))
            (forward-line 1)))))))

(ert-deftest poporg-heredoc-fill-column-disabled ()
  (let ((poporg-adjust-fill-column nil)
        (org-mode-hook (list (lambda () (setq-local fill-column 57)))))
    (poporg-test-edit "x = <<~DOC\n    text\nDOC\n"
      (should (= fill-column 57)))))

(ert-deftest poporg-ruby-edit-and-repeat-update ()
  (poporg-test-edit "x = <<~DOC\n  * Old\nDOC\nafter\n"
    (erase-buffer)
    (insert "* New\n  detail #{name}  \n\n")
    (poporg-update nil)
    (goto-char (point-min))
    (insert "intro\n")
    (poporg-edit-exit)
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<~DOC\n  intro\n  * New\n    detail #{name}  \n\nDOC\nafter\n"))))

(ert-deftest poporg-ruby-invalid-edit-protects-source ()
  (dolist (replacement '("DOC\n" "  DOC\n" "no final newline"))
    (poporg-test-edit "x = <<~DOC\n  original\nDOC\n"
      (erase-buffer)
      (insert replacement)
      (should-error (poporg-update nil) :type 'user-error)
      (should (overlay-get (cadar poporg-data) 'read-only))
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "x = <<~DOC\n  original\nDOC\n")))))

(ert-deftest poporg-ruby-abort ()
  (poporg-test-edit "x = <<DOC\noriginal\nDOC\n"
    (insert "discard")
    (set-buffer-modified-p nil)
    (kill-buffer edit-buffer)
    (should-not poporg-data)
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<DOC\noriginal\nDOC\n"))))

(ert-deftest poporg-existing-comment-and-string ()
  (dolist (source '("# first\n# second\n" "\"first\nsecond\"\n"))
    (poporg-test-edit source
      (should-not (eq (nth 3 (car poporg-data)) 'heredoc))
      (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string)) source)))))

(ert-deftest poporg-ruby-empty-body-write-back ()
  (poporg-test-edit "x = <<DOC\nDOC\n"
    (insert "new\n")
    (poporg-update nil)
    (goto-char (point-max))
    (insert "more\n")
    (poporg-edit-exit)
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<DOC\nnew\nmore\nDOC\n"))))

(ert-deftest poporg-ruby-always-org ()
  (let ((poporg-edit-hook '(text-mode)))
    (poporg-test-edit "x = <<SQL\nselect\nSQL\n"
      (should (eq major-mode 'org-mode)))))

(ert-deftest poporg-ruby-unmodified-exit ()
  (poporg-test-edit "x = <<-DOC\n  text  \n\nDOC\n"
    (should-not (buffer-modified-p))
    (poporg-edit-exit)
    (should-not poporg-data)
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<-DOC\n  text  \n\nDOC\n"))))

(ert-deftest poporg-ruby-plain-versus-indented-terminators ()
  (poporg-test-source "x = <<DOC\n  DOC\nbody\nDOC\n"
    (forward-line 1)
    (let ((block (poporg-find-ruby-heredoc)))
      (should (equal (buffer-substring (nth 1 block) (nth 2 block))
                     "  DOC\nbody\n"))))
  (poporg-test-source "x = <<~'END OF TEXT'\n  body\n  END OF TEXT\n"
    (forward-line 1)
    (should (poporg-find-ruby-heredoc))))

(ert-deftest poporg-ruby-explicit-region-precedence ()
  (save-window-excursion
    (let ((source-buffer (generate-new-buffer " *poporg-region-test*"))
          (poporg-data nil) edit-buffer)
      (unwind-protect
          (progn
            (switch-to-buffer source-buffer)
            (insert "x = <<DOC\nfirst\nsecond\nDOC\n")
            (funcall poporg-test-ruby-mode)
            (goto-char (point-min))
            (forward-line 1)
            (set-mark (point))
            (forward-line 2)
            (let ((transient-mark-mode t) (mark-active t)) (poporg-dwim))
            (setq edit-buffer (current-buffer))
            (should (eq (nth 3 (car poporg-data)) 'region))
            (should (equal (buffer-string) "first\nsecond\n")))
        (when (buffer-live-p edit-buffer)
          (with-current-buffer edit-buffer (set-buffer-modified-p nil))
          (kill-buffer edit-buffer))
        (kill-buffer source-buffer)))))

(ert-deftest poporg-ruby-ts-opener-classification ()
  (skip-unless (and (require 'ruby-ts-mode nil t)
                    (treesit-language-available-p 'ruby)))
  (let ((poporg-test-ruby-mode 'ruby-ts-mode))
    (dolist (source '("x = %q{<<DOC}\nbody\nDOC\n"
                      "x = /<<DOC/\nbody\nDOC\n"
                      "x = []\nx <<DOC\nbody\nDOC\n"
                      "x << DOC\nbody\nDOC\n"))
      (poporg-test-source source
        (search-forward "body")
        (should-not (poporg-find-ruby-heredoc))))))

(ert-deftest poporg-update-key-keeps-edit-open ()
  (poporg-test-edit "x = <<DOC\noriginal\nDOC\n"
    (erase-buffer)
    (insert "updated\n")
    (let* ((binding (key-binding (kbd "C-c C-c")))
           (command (or (command-remapping binding) binding)))
      (call-interactively command))
    (should (eq (current-buffer) edit-buffer))
    (should (buffer-live-p edit-buffer))
    (should (assq edit-buffer poporg-data))
    (should-not (buffer-modified-p))
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<DOC\nupdated\nDOC\n"))
    (poporg-dwim)
    (should-not (buffer-live-p edit-buffer))))

(ert-deftest poporg-abort-discards-only-pending-changes ()
  (poporg-test-edit "x = <<DOC\noriginal\nDOC\n"
    (erase-buffer)
    (insert "saved\n")
    (poporg-update nil)
    (insert "discard\n")
    (let ((overlay (cadar poporg-data))
          (temp-file (buffer-file-name)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (call-interactively #'poporg-edit-abort))
      (should (eq (current-buffer) edit-buffer))
      (should (overlay-buffer overlay))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (call-interactively #'poporg-edit-abort))
      (should-not (buffer-live-p edit-buffer))
      (should-not (overlay-buffer overlay))
      (should-not (file-exists-p temp-file))
      (should-not poporg-data)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "x = <<DOC\nsaved\nDOC\n")))))

(ert-deftest poporg-finish-key-writes-and-closes ()
  (poporg-test-edit "x = <<DOC\noriginal\nDOC\n"
    (erase-buffer)
    (insert "finished\n")
    (call-interactively (key-binding (kbd "C-x C-s")))
    (should-not (buffer-live-p edit-buffer))
    (should-not poporg-data)
    (should (equal (with-current-buffer source-buffer (buffer-string))
                   "x = <<DOC\nfinished\nDOC\n"))))

(ert-deftest poporg-language-independent-heredoc-edit ()
  (let ((poporg-test-ruby-mode 'fundamental-mode)
        (poporg-region-finders
         (list (lambda ()
                 (when (derived-mode-p 'fundamental-mode)
                   (save-excursion
                     (goto-char (point-min))
                     (forward-line 1)
                     (let ((beg (point)))
                       (search-forward "END")
                       (list 'heredoc beg (line-beginning-position)
                             (lambda (body)
                               (when (string-match-p "FORBIDDEN" body)
                                 (user-error "Invalid body")))))))))))
    (poporg-test-edit "BEGIN\n  original\nEND\n"
      (should (eq major-mode 'org-mode))
      (erase-buffer)
      (insert "FORBIDDEN\n")
      (should-error (poporg-update nil) :type 'user-error)
      (erase-buffer)
      (insert "edited\n")
      (poporg-edit-exit)
      (should (equal (with-current-buffer source-buffer (buffer-string))
                     "BEGIN\n  edited\nEND\n")))))

(ert-deftest poporg-finders-preserve-state-and-local-hooks ()
  (with-temp-buffer
    (insert "sample")
    (goto-char 2)
    (string-match "a" "abc")
    (let* ((original-match (match-data))
          (poporg-region-finders
           (list (lambda ()
                   (should (= (point) 2))
                   (should (equal (match-data) original-match))
                   '(heredoc 1 2 "^END$")))))
      (add-hook 'poporg-region-finders
                (lambda () (goto-char (point-max)) (string-match "z" "z") nil)
                nil t)
      (should (equal (poporg-find-region) '(heredoc 1 2 "^END$")))
      (should (= (point) 2))
      (should (equal (match-data) original-match)))))
