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
