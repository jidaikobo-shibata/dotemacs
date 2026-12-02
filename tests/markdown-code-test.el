;;; markdown-code-test.el --- Markdown fontification regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'markdown.init)

(defmacro my-md-test-buffer (source &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,source)
     (setq buffer-file-name "/tmp/example.md")
     (normal-mode)
     (font-lock-ensure)
     ,@body))

(defun my-md-test-face (text)
  (goto-char (point-min))
  (search-forward text)
  (get-text-property (match-beginning 0) 'face))

(ert-deftest my-md-inline-boundaries ()
  (my-md-test-buffer "\\`escaped\n\n``a ` b\n**inner** [x](y)`` **outer**"
    (should-not (my-md-test-face "escaped"))
    (dolist (text '("a `" "inner" "[x]"))
      (should (eq (my-md-test-face text) 'my-md-inline-code-face)))
    (should (eq (my-md-test-face "outer") 'font-lock-warning-face))))

(ert-deftest my-md-fence-boundaries ()
  (dolist (fence '("  ~~~~" "````"))
    (my-md-test-buffer (concat fence "md\n```\n~~~\n# inside\n" fence "\n# outside")
      (should (eq (my-md-test-face "inside") 'my-md-code-block-face))
      (should (eq (my-md-test-face "outside") 'font-lock-function-name-face)))))

(ert-deftest my-md-edit-closing-fence ()
  (my-md-test-buffer "```\ncode\n```\n# title"
    (goto-char (point-min))
    (forward-line 2)
    (delete-char 1)
    (font-lock-ensure)
    (should (eq (my-md-test-face "title") 'my-md-code-block-face))
    (goto-char (point-min))
    (forward-line 2)
    (insert "`")
    (font-lock-ensure)
    (should (eq (my-md-test-face "title") 'font-lock-function-name-face))))

(ert-deftest my-md-editing-bindings-and-toggle ()
  (my-md-test-buffer "title `code`"
    (should md-mode)
    (should (eq major-mode 'fundamental-mode))
    (should (eq (key-binding (kbd "RET")) 'newline))
    (should (eq (key-binding (kbd "TAB")) 'indent-for-tab-command))
    (goto-char (point-min))
    (call-interactively (key-binding (kbd "s-M-1")))
    (should (string-prefix-p "# title" (buffer-string)))
    (md-mode -1)
    (font-lock-ensure)
    (should-not (my-md-test-face "code"))
    (md-mode 1)
    (font-lock-ensure)
    (should (eq (my-md-test-face "code") 'my-md-inline-code-face))))

(ert-deftest my-md-default-for-new-notes ()
  (require 'editor-tabs.init)
  (save-window-excursion
    (dolist (open (list #'my/editor-tabs-new
                        (lambda () (switch-to-buffer (generate-new-buffer-name "memo")))))
      (funcall open)
      (unwind-protect
          (progn
            (should md-mode)
            (call-interactively (key-binding (kbd "s-M-2")))
            (should (equal (buffer-string) "## ")))
        (set-buffer-modified-p nil)
        (kill-buffer (current-buffer))))))

(ert-deftest my-md-default-by-file ()
  (let ((dir (make-temp-file "md-note-" t)))
    (unwind-protect
        (dolist (case '(("memo.txt" t) ("memo" t) ("memo.md" t)
                        ("page.html" nil) ("code.php" nil) ("app.js" nil)
                        ("init.el" nil) ("Makefile" nil) ("data" nil)))
          (let ((file (expand-file-name (car case) dir)))
            (with-temp-file file
              (insert (if (equal (car case) "data") "x\0y" "# title\n`code`")))
            (with-current-buffer (find-file-noselect file)
              (unwind-protect
                  (progn
                    (should (eq (and md-mode t) (cadr case)))
                    (when md-mode
                      (font-lock-ensure)
                      (should (eq (my-md-test-face "title") 'font-lock-function-name-face))
                      (should (eq (my-md-test-face "code") 'my-md-inline-code-face))))
                (kill-buffer (current-buffer))))))
      (delete-directory dir t))))

(ert-deftest my-md-scratch-note ()
  ;; Use the same initialization path as a newly created scratch buffer.
  (with-current-buffer (get-buffer-create "*scratch*")
    (set-buffer-major-mode (current-buffer))
    (should (eq major-mode 'text-mode))
    (should md-mode)
    (should-not buffer-file-name)
    (should (eq (key-binding (kbd "s-M-2")) 'my-insert-markdown-h2))
    (save-excursion
      (goto-char (point-max))
      (let ((start (point)))
        (unwind-protect
            (progn
              (insert "\n# Scratch heading\n`scratch code`")
              (font-lock-ensure start (point-max))
              (should (eq (get-text-property (1- (point-max)) 'face)
                          'my-md-inline-code-face)))
          (delete-region start (point-max)))))))

(ert-deftest my-quote-depth-and-code-precedence ()
  (require 'modes.init)
  (dolist (mode '(text-mode mail-mode md-mode))
    (with-temp-buffer
      (funcall mode)
      (insert ">one\n>> two\n>>>three\n>>>> four\n")
      (font-lock-ensure)
      (dolist (entry '(("one" . font-lock-keyword-face)
                       ("two" . font-lock-type-face)
                       ("three" . font-lock-string-face)
                       ("four" . font-lock-string-face)))
        (should (eq (my-md-test-face (car entry)) (cdr entry))))))
  (dolist (mode '(text-mode fundamental-mode))
    (with-temp-buffer
      (funcall mode)
      (md-mode 1)
      (insert "> `inline` quote\n```\n>> block\n```")
      (font-lock-ensure)
      (should (eq (my-md-test-face "inline") 'my-md-inline-code-face))
      (should (eq (my-md-test-face "quote") 'font-lock-keyword-face))
      (should (eq (my-md-test-face "block") 'my-md-code-block-face)))))
