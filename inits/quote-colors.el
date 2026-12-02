;;; quote-colors.el --- Shared quotation colors -*- lexical-binding: t; -*-

(defconst my-quote-keywords
  '(("^\\(>+\\).*"
     (0 (pcase (- (match-end 1) (match-beginning 1))
          (1 'font-lock-keyword-face)
          (2 'font-lock-type-face)
          (_ 'font-lock-string-face))
        t))))

(defun my-enable-quote-colors ()
  "Color lines beginning with consecutive quotation marks by depth."
  (font-lock-add-keywords nil my-quote-keywords 'append))

(provide 'quote-colors)
;;; quote-colors.el ends here
